{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StrictData          #-}
-- | Transfer account sync blobs with the account home (custom file kind,
-- SHA-256 file ID). We store blobs on disk by hex ID and only accept requested
-- blobs if the hash matches.
module Tox.Client.Blobs
  ( Report (..)
  , Blobs
  , newBlobs
  , blobKind
  , pathOf
  , store
  , storeFile
  , want
  , unwant
  , located
  , serve
  , offered
  , has
  , requested
  , received
  , cancelled
  , friendGone
  , close
  , flush
  ) where

import           Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_,
                                          newMVar, readMVar)
import           Control.Exception       (IOException, catch, try)
import           Control.Monad           (forM_, join, void)
import qualified Crypto.Hash.SHA256      as SHA256
import qualified Data.ByteString         as BS
import qualified Data.ByteString.Base16  as Base16
import qualified Data.ByteString.Char8   as Char8
import           Data.Map.Strict         (Map)
import qualified Data.Map.Strict         as Map
import           Data.Maybe              (fromMaybe)
import           Data.Sequence           (Seq, ViewL (..), viewl, (|>))
import qualified Data.Sequence           as Seq
import           Data.Word               (Word32, Word64)
import           System.Directory        (copyFile, createDirectoryIfMissing,
                                          doesFileExist, getFileSize,
                                          removeFile, renameFile)
import           System.FilePath         ((</>))
import           System.IO               (Handle, IOMode (..), SeekMode (..),
                                          hSeek, openBinaryFile, withBinaryFile)
import           System.Posix.Files      (createLink)
import qualified Tox.Client.Toxcore      as Tox
import           Tox.Crypto.Core.Key     (PublicKey)

import qualified Tox.Client.Avatars      as Avatars
import           Tox.Client.Files        (closed)

data Report
  = Arrived BS.ByteString FilePath (Maybe BS.ByteString)
    -- ^ Saved at the path. Includes the bytes if small enough to be an avatar.
  | Missing BS.ByteString
    -- ^ Transfer arrived out of order, truncated, or with a mismatched hash.
  deriving (Eq, Show)

data Transfer
  = Sending FilePath (Seq (Word64, Int))
    -- ^ File path and queued chunks deferred by a full send queue, in order.
  | Taking BS.ByteString Word64 Handle SHA256.Ctx Word64
    -- ^ Blob ID, total size, file handle, running hash state, and current byte
    -- count.

data Blobs = Blobs
  { blobsDir       :: FilePath
  , blobsTransfers :: MVar (Map (PublicKey, Tox.FileRef) Transfer)
  , blobsWanted    :: MVar (Map (PublicKey, BS.ByteString) (Maybe FilePath))
    -- ^ Optional destination path (defaults to the blobs directory).
  }

newBlobs :: FilePath -> IO Blobs
newBlobs dir = do
  createDirectoryIfMissing True dir
  Blobs dir <$> newMVar Map.empty <*> newMVar Map.empty

blobKind :: Word32
blobKind = 176

pathOf :: Blobs -> BS.ByteString -> FilePath
pathOf blobs blob = blobsDir blobs </> Char8.unpack (Base16.encode blob)

-- | Store a blob. Return the blob ID.
store :: Blobs -> BS.ByteString -> IO BS.ByteString
store blobs bytes = blob <$ BS.writeFile (pathOf blobs blob) bytes
  where blob = SHA256.hash bytes

-- | Store a copy of a file. Return the blob ID.
storeFile :: Blobs -> FilePath -> IO BS.ByteString
storeFile blobs path = do
  blob <- withBinaryFile path ReadMode $ \h ->
    let go ctx = BS.hGetSome h chunkSize >>= \bytes ->
          if BS.null bytes then pure (SHA256.finalize ctx) else go (SHA256.update ctx bytes)
    in go SHA256.init
  blob <$ keepAs path (pathOf blobs blob)
  where chunkSize = 64 * 1024

-- | Register a wanted blob for automatic acceptance.
want :: Blobs -> PublicKey -> BS.ByteString -> Maybe FilePath -> IO ()
want blobs pk blob target = modifyMVar_ (blobsWanted blobs) (pure . Map.insert (pk, blob) target)

-- | Stop fetching a blob.
unwant :: Tox.Tox -> Blobs -> PublicKey -> BS.ByteString -> IO ()
unwant tox blobs pk blob = do
  modifyMVar_ (blobsWanted blobs) (pure . Map.delete (pk, blob))
  taken <- Map.keys . Map.filterWithKey wanted <$> readMVar (blobsTransfers blobs)
  forM_ taken $ \(_, ref) -> Tox.fileControl tox pk ref Tox.FileCancel >> cancelled blobs pk ref
  where
    wanted (who, _) = \case
      Taking found _ _ _ _ -> who == pk && found == blob
      Sending _ _          -> False

-- | Get the path if we have the blob. Copy it to the target if it's only in the
-- blobs directory.
located :: Blobs -> BS.ByteString -> Maybe FilePath -> IO (Maybe FilePath)
located blobs blob target = do
  let kept = pathOf blobs blob
  there <- maybe (pure False) doesFileExist target
  ours <- doesFileExist kept
  case target of
    Just path | there -> pure (Just path)
              | ours -> Just path <$ keepAs kept path
    Nothing | ours -> pure (Just kept)
    _ -> pure Nothing

serve :: Tox.Tox -> Blobs -> PublicKey -> BS.ByteString -> IO Bool
serve tox blobs pk blob = doesFileExist path >>= \case
  False -> pure False
  True -> do
    size <- getFileSize path
    Tox.fileSend tox pk blobKind (fromIntegral size) (Just blob) (Base16.encode blob) >>= \case
      Right n -> True <$ modifyMVar_ (blobsTransfers blobs) (pure . Map.insert (pk, Tox.Outgoing n) (Sending path Seq.empty))
      Left _ -> pure False
  where path = pathOf blobs blob

offered :: Tox.Tox -> Blobs -> PublicKey -> Word64 -> Word64 -> BS.ByteString -> IO ()
offered tox blobs pk n size blob = do
  asked <- Map.member (pk, blob) <$> readMVar (blobsWanted blobs)
  if not asked then void $ Tox.fileControl tox pk ref Tox.FileCancel else do
    h <- openBinaryFile (partOf blobs blob) WriteMode
    modifyMVar_ (blobsTransfers blobs) (pure . Map.insert (pk, ref) (Taking blob size h SHA256.init 0))
    void $ Tox.fileControl tox pk ref Tox.FileResume
  where ref = Tox.Incoming n

partOf :: Blobs -> BS.ByteString -> FilePath
partOf blobs blob = pathOf blobs blob <> ".part"

has :: Blobs -> PublicKey -> Tox.FileRef -> IO Bool
has blobs pk ref = Map.member (pk, ref) <$> readMVar (blobsTransfers blobs)

-- | Send the requested file chunk to a friend. A zero length signals transfer
-- completion.
requested :: Tox.Tox -> Blobs -> PublicKey -> Word64 -> Word64 -> Int -> IO ()
requested tox blobs pk n position len
  | len == 0 = modifyMVar_ (blobsTransfers blobs) (pure . Map.delete key)
  | otherwise = do
      modifyMVar_ (blobsTransfers blobs) $ pure . Map.adjust (\case
        Sending path unsent -> Sending path (unsent |> (position, len))
        other -> other) key
      flushOne tox blobs key
  where key = (pk, Tox.Outgoing n)

-- | Handle an incoming chunk. When complete, return 'Arrived' (including the
-- bytes if small enough to be an avatar), or 'Missing' if the size or hash
-- doesn't match.
received :: Tox.Tox -> Blobs -> PublicKey -> Word64 -> Word64 -> BS.ByteString -> IO [Report]
received tox blobs pk n position bytes = modifyMVar (blobsTransfers blobs) $ \known -> case Map.lookup key known of
  Just (Taking blob size h ctx got)
    | BS.null bytes -> do
        saved <- closed [h]
        let whole = saved && got == size && SHA256.finalize ctx == blob
        events <- if not whole then [Missing blob] <$ removeQuietly (partOf blobs blob) else do
          target <- modifyMVar (blobsWanted blobs) $ \wanted ->
            pure (Map.delete (pk, blob) wanted, join (Map.lookup (pk, blob) wanted))
          let path = fromMaybe (pathOf blobs blob) target
          renameFile (partOf blobs blob) path
          small <- if size <= fromIntegral Avatars.maxSize then Just <$> BS.readFile path else pure Nothing
          pure [Arrived blob path small]
        pure (Map.delete key known, events)
    | position == got && got + fromIntegral (BS.length bytes) <= size -> do
        BS.hPut h bytes
        pure (Map.insert key (Taking blob size h (SHA256.update ctx bytes) (got + fromIntegral (BS.length bytes))) known, [])
    | otherwise -> do
        void (closed [h])
        removeQuietly (partOf blobs blob)
        void $ Tox.fileControl tox pk (Tox.Incoming n) Tox.FileCancel
        pure (Map.delete key known, [Missing blob])
  _ -> pure (known, [])
  where key = (pk, Tox.Incoming n)

cancelled :: Blobs -> PublicKey -> Tox.FileRef -> IO ()
cancelled blobs pk ref = modifyMVar_ (blobsTransfers blobs) $ \known -> do
  mapM_ (dropped blobs) (Map.lookup (pk, ref) known)
  pure (Map.delete (pk, ref) known)

-- | Drop active transfers for an offline friend, because Tox cancels them.
-- Re-request missing blobs in the next session.
friendGone :: Blobs -> PublicKey -> IO ()
friendGone blobs pk = do
  modifyMVar_ (blobsTransfers blobs) $ \known -> do
    let (gone, kept) = Map.partitionWithKey (\(p, _) _ -> p == pk) known
    mapM_ (dropped blobs) gone
    pure kept
  modifyMVar_ (blobsWanted blobs) (pure . Map.filterWithKey (\(p, _) _ -> p /= pk))

-- | Drop all transfers, so we can start again in the same process.
close :: Blobs -> IO ()
close blobs = modifyMVar_ (blobsTransfers blobs) $ \known -> Map.empty <$ mapM_ (dropped blobs) known

dropped :: Blobs -> Transfer -> IO ()
dropped blobs = \case
  Taking blob _ h _ _ -> closed [h] >> removeQuietly (partOf blobs blob)
  Sending _ _ -> pure ()

keepAs :: FilePath -> FilePath -> IO ()
keepAs from to = doesFileExist to >>= \case
  True -> pure ()
  False -> createLink from to `catch` \(_ :: IOException) -> copyFile from to

removeQuietly :: FilePath -> IO ()
removeQuietly path = void (try (removeFile path) :: IO (Either IOException ()))

-- | Retry chunks deferred by a full send queue.
flush :: Tox.Tox -> Blobs -> IO ()
flush tox blobs = do
  waiting <- Map.keys . Map.filter (\case Sending _ unsent -> not (Seq.null unsent); _ -> False) <$> readMVar (blobsTransfers blobs)
  mapM_ (flushOne tox blobs) waiting

flushOne :: Tox.Tox -> Blobs -> (PublicKey, Tox.FileRef) -> IO ()
flushOne tox blobs key@(pk, ref) = modifyMVar_ (blobsTransfers blobs) $ \known -> case (Map.lookup key known, ref) of
  (Just (Sending path unsent), Tox.Outgoing n) -> do
    left <- go n path unsent
    pure (Map.insert key (Sending path left) known)
  _ -> pure known
  where
    go n path unsent = case viewl unsent of
      EmptyL -> pure unsent
      (position, len) :< rest -> do
        chunk <- withBinaryFile path ReadMode $ \h -> hSeek h AbsoluteSeek (fromIntegral position) >> BS.hGet h len
        Tox.fileSendChunk tox pk n position chunk >>= \case
          Left Tox.FileSendQueueFull -> pure unsent
          _ -> go n path rest
