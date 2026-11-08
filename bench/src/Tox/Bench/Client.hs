{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | A simple Tox client for all libraries. It works on simulated and real
-- networks. We accept all files and remember when things arrive.
module Tox.Bench.Client
  ( Library (..)
  , libraries
  , Client
  , clientTox
  , newClient
  , answer
    -- * Actions
  , remember
  , connected
  , say
  , heard
  , sendFile
  , fileSoFar
  , found
  , invite
  , write
  , members
  , sound
  , Sound (..)
  , sounds
  , onLossless
  , sendLossless
  ) where

import           Control.Monad           (forM_, unless, void, when)
import qualified Data.ByteString         as BS
import qualified Data.ByteString.Char8   as BS8
import           Data.IORef              (IORef, modifyIORef', newIORef,
                                          readIORef, writeIORef)
import           Data.Map.Strict         (Map)
import qualified Data.Map.Strict         as Map
import           Data.Sequence           (Seq, ViewL (..), viewl, (|>))
import qualified Data.Sequence           as Seq
import           Data.Word               (Word32, Word64)
import           Tox.Client.Toxcore
import           Tox.Client.Toxcore.C    (cToxcore)
import           Tox.Client.Toxcore.Hs   (hsToxcore)
import           Tox.Client.Toxcore.Lean (leanToxcore)
import           Tox.Simulation.Line     (Time, ms)

data Library = Library
  { libraryName   :: String
  , libraryEngine :: Engine
  }

libraries :: [Library]
libraries = [Library "c" cToxcore, Library "hs" hsToxcore, Library "lean" leanToxcore]

data Client = Client
  { clientTox    :: Tox
  , clientNow    :: IO Time
  , clientLater  :: Time -> IO () -> IO ()
    -- ^ Do something with the library after this time.
  , clientLinks  :: IORef (Map PublicKey ConnectionStatus)
  , clientUnread :: IORef (Map (PublicKey, Word32) BS.ByteString)
    -- ^ Messages we sent that have no receipt yet.
  , clientHeard  :: IORef (Map BS.ByteString Time)
    -- ^ When each message arrived first.
  , clientFiles  :: IORef (Map (PublicKey, Word64) File)
  , clientOwed   :: IORef (Seq (PublicKey, Word64, Word64, Int))
    -- ^ Chunks we couldn't send yet because the send queue was full. There can
    -- be thousands.
  , clientSounds :: IORef [Sound]
  , clientGroup      :: IORef (Maybe ChatId)
    -- ^ Set when we have joined a group.
  , clientOnLossless :: IORef (PublicKey -> BS.ByteString -> IO ())
  , clientFrames     :: IORef (Seq (PublicKey, BS.ByteString))
    -- ^ Lossless custom packets waiting for room in the send queue.
  }

-- | An incoming file.
data File = File
  { fileSize :: Word64
  , fileHave :: Word64
  , fileDone :: Maybe Time
  }

-- | Send and arrival times for a sound of a call.
data Sound = Sound
  { soundLeft    :: Time
  , soundArrived :: Time
  }

newClient :: Tox -> IO Time -> (Time -> IO () -> IO ()) -> IO Client
newClient tox now later = Client tox now later <$> newIORef Map.empty <*> newIORef Map.empty <*> newIORef Map.empty <*> newIORef Map.empty <*> newIORef Seq.empty <*> newIORef [] <*> newIORef Nothing <*> newIORef (\_ _ -> pure ()) <*> newIORef Seq.empty

-- | Handle an event.
answer :: Client -> Event -> IO ()
answer client = \case
  FriendConnectionChanged friend status -> do
    before <- connected client friend
    modifyIORef' (clientLinks client) (Map.insert friend status)
    -- The library forgets messages when a friend goes offline.
    when (before == NotConnected && status /= NotConnected) $ do
      (ours, others) <- Map.partitionWithKey (\(to, _) _ -> to == friend) <$> readIORef (clientUnread client)
      writeIORef (clientUnread client) others
      mapM_ (say client friend) (Map.elems ours)
  FriendReadReceipt friend receipt -> modifyIORef' (clientUnread client) (Map.delete (friend, receipt))
  FriendMessage _ _ text -> note text
  GroupInvite friend bytes _ -> groupInviteAccept tox friend bytes "somebody" "" >>= either (fail . ("can't join a group: " <>) . show) (const (pure ()))
  GroupSelfJoin group -> writeIORef (clientGroup client) (Just group)
  GroupMessage _ _ _ text _ -> note text
  FileReceive friend number _ size _ _ -> do
    modifyIORef' (clientFiles client) (Map.insert (friend, number) (File size 0 Nothing))
    fileControl tox friend (Incoming number) FileResume >>= \result -> unless (result == Right ()) $ fail ("can't take a file: " <> show result)
  FileReceiveChunk friend number position bytes -> Map.lookup (friend, number) <$> readIORef (clientFiles client) >>= mapM_ (\file -> do
    when (position /= fileHave file) $ fail ("a file has a hole at " <> show (fileHave file))
    unless (BS.all (== filling position) (BS.take 1 bytes <> BS.takeEnd 1 bytes)) $ fail ("a file has wrong bytes at " <> show position)
    t <- clientNow client
    let have = position + fromIntegral (BS.length bytes)
        done = if BS.null bytes && have == fileSize file then Just t else Nothing
    modifyIORef' (clientFiles client) (Map.insert (friend, number) file { fileHave = have, fileDone = done }))
  FileChunkRequest friend number position size | size > 0 -> do
    modifyIORef' (clientOwed client) (|> (friend, number, position, size))
    give
  FriendLossyPacket _ packet -> do
    t <- clientNow client
    forM_ (BS8.readInt (BS.drop 1 packet)) $ \(left, _) -> modifyIORef' (clientSounds client) (Sound left t :)
  FriendLosslessPacket friend packet -> do
    cb <- readIORef (clientOnLossless client)
    cb friend packet
  _ -> pure ()
  where
    tox = clientTox client
    note text = clientNow client >>= \t -> modifyIORef' (clientHeard client) (Map.insertWith (\_ old -> old) text t)
    give = viewl <$> readIORef (clientOwed client) >>= \case
      EmptyL -> pure ()
      (friend, number, position, size) :< rest -> fileSendChunk tox friend number position (BS.replicate size (filling position)) >>= \case
        -- Try again soon if there's no room.
        Left FileSendQueueFull -> clientLater client (ms 10) give
        _ -> writeIORef (clientOwed client) rest >> give

-- | We fill each chunk with a single byte value.
filling :: Integral a => Word64 -> a
filling position = fromIntegral (position `div` 1371 `mod` 251)

-- | Add a friend without asking them.
remember :: Client -> PublicKey -> IO ()
remember client friend = friendAddNoRequest (clientTox client) friend >>= \result -> unless (result == Right ()) $ fail ("can't add a friend: " <> show result)

connected :: Client -> PublicKey -> IO ConnectionStatus
connected client friend = Map.findWithDefault NotConnected friend <$> readIORef (clientLinks client)

-- | Send a message. Returns False if the library didn't accept it. We send it
-- again when the friend comes back online without a receipt.
say :: Client -> PublicKey -> BS.ByteString -> IO Bool
say client friend text = friendSendMessage (clientTox client) friend MessageNormal text >>= \case
  Left _        -> pure False
  Right receipt -> True <$ modifyIORef' (clientUnread client) (Map.insert (friend, receipt) text)

-- | When a message arrived.
heard :: Client -> BS.ByteString -> IO (Maybe Time)
heard client text = Map.lookup text <$> readIORef (clientHeard client)

-- | Send a file of this many bytes.
sendFile :: Client -> PublicKey -> Int -> IO ()
sendFile client friend size =
  fileSend (clientTox client) friend fileKindData (fromIntegral size) Nothing "photo.jpg" >>= either (fail . ("can't send a file: " <>) . show) (void . pure)

-- | The files from this friend: how many bytes have arrived, and when we had all.
fileSoFar :: Client -> PublicKey -> IO [(Int, Maybe Time)]
fileSoFar client friend = map (\file -> (fromIntegral (fileHave file), fileDone file)) . Map.elems . Map.filterWithKey (\(key, _) _ -> key == friend) <$> readIORef (clientFiles client)

-- | Start a private group.
found :: Client -> IO ()
found client = groupNew (clientTox client) True "friends" "somebody" >>= maybe (fail "can't start a group") (writeIORef (clientGroup client) . Just)

-- | Invite a friend to the group.
invite :: Client -> PublicKey -> IO ()
invite client friend = readIORef (clientGroup client) >>= mapM_ (\group -> groupInviteFriend (clientTox client) group friend)

-- | Send a message to the group. Returns False if the library didn't accept it.
write :: Client -> BS.ByteString -> IO Bool
write client text = readIORef (clientGroup client) >>= maybe (pure False) (\group -> either (const False) (const True) <$> groupSendMessage (clientTox client) group MessageNormal text)

-- | Get the number of other members in the group.
members :: Client -> IO Int
members client = readIORef (clientGroup client) >>= maybe (pure 0) (fmap length . groupPeers (clientTox client))

-- | Send the sound of the next 20 milliseconds of a call.
sound :: Client -> PublicKey -> IO ()
sound client friend = clientNow client >>= \t ->
  friendQueueLossyPacket (clientTox client) friend (BS.take size (BS.cons 200 (BS8.pack (show t <> " ")) <> BS.replicate size 0))
  -- Opus with 32 kbit/s and the header of ToxAV.
  where size = 161

-- | Get all received sounds (newest first).
sounds :: Client -> IO [Sound]
sounds = readIORef . clientSounds

-- | Register a callback for incoming lossless custom packets.
onLossless :: Client -> (PublicKey -> BS.ByteString -> IO ()) -> IO ()
onLossless client cb = writeIORef (clientOnLossless client) cb

-- | Queue a lossless custom packet to a friend with SENDQ back-pressure.
sendLossless :: Client -> PublicKey -> BS.ByteString -> IO ()
sendLossless client friend packet = do
  wasEmpty <- Seq.null <$> readIORef (clientFrames client)
  modifyIORef' (clientFrames client) (|> (friend, packet))
  when wasEmpty drain
  where
    drain = viewl <$> readIORef (clientFrames client) >>= \case
      EmptyL -> pure ()
      (to, pkt) :< rest -> friendSendLosslessPacket (clientTox client) to pkt >>= \case
        Left CustomSendQueueFull -> clientLater client (ms 10) drain
        _                        -> writeIORef (clientFrames client) rest >> drain
