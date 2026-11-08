{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Bridge between Tox and the client. Translate Tox events into client events
-- and run commands.
module Tox.Client.Network
  ( Network
  , Clock (..)
  , systemClock
  , start
  , identityOf
  , run
  , runOnce
  , looping
  , stop
  , perform
  , pullAudio
  , dueVideo
  , sendAudio
  , sendVideo
  , measure
  , constructor
  ) where

import           Control.Concurrent        (MVar, ThreadId, forkIO, modifyMVar,
                                            modifyMVar_, newEmptyMVar, newMVar,
                                            readMVar, takeMVar, threadDelay,
                                            tryPutMVar, tryTakeMVar)
import           Control.Concurrent.STM    (TQueue, atomically, flushTQueue,
                                            newTQueueIO, readTQueue,
                                            writeTQueue)
import           Control.Exception         (IOException,
                                            SomeAsyncException (..),
                                            displayException, fromException,
                                            try)
import           Control.Monad             (filterM, forM, forM_, replicateM_,
                                            unless, void, when, (>=>))
import qualified Crypto.Saltine.Class      as Sodium
import           Crypto.Saltine.Core.Utils (randomByteString)
import qualified Data.ByteString           as BS
import qualified Data.ByteString.Base16    as Base16
import           Data.Char                 (isDigit)
import           Data.IORef                (IORef, atomicModifyIORef',
                                            modifyIORef', newIORef, readIORef)
import           Data.List                 (find, nub, partition, sortOn)
import           Data.Map.Strict           (Map)
import qualified Data.Map.Strict           as Map
import           Data.Maybe                (fromMaybe, isJust, isNothing,
                                            listToMaybe)
import           Data.Set                  (Set)
import qualified Data.Set                  as Set
import qualified Data.Text                 as Text
import qualified Data.Text.Encoding        as Text
import           Data.Time                 (UTCTime, diffUTCTime,
                                            getCurrentTime)
import           Data.Time.Clock.POSIX     (posixSecondsToUTCTime,
                                            utcTimeToPOSIXSeconds)
import qualified Data.Vector.Storable      as V
import           Data.Word                 (Word32, Word64, Word8)
import           GHC.Clock                 (getMonotonicTime)
import           GHC.Conc                  (labelThread, myThreadId)
import           System.Directory          (removeFile)
import           System.FilePath           (takeDirectory, (</>))
import           System.IO                 (IOMode (..), SeekMode (..),
                                            hFileSize, hSeek, withBinaryFile)
import           System.Random             (initStdGen)
import qualified Tox.Application.Lanes     as Lanes
import           Tox.Application.Lanes     (Lanes)
import           Tox.Application.Tox       (parseAddress)
import qualified Tox.AV                    as AV
import           Tox.AV                    (BitRates (..), Pcm, Picture)
import qualified Tox.AV.MSI                as MSI
import qualified Tox.AV.Playout            as Playout
import           Tox.AV.Playout            (Playout)
import qualified Tox.Client.Avatars        as Avatars
import qualified Tox.Client.Blobs          as Blobs
import qualified Tox.Client.Debug          as Debug
import qualified Tox.Client.Files          as Files
import           Tox.Client.Messages       (parts)
import           Tox.Client.Nodes          (Node (..), bootstrapFrom, ownNodes,
                                            usable)
import qualified Tox.Client.Outgoing       as Outgoing
import qualified Tox.Client.Recall         as Recall
import           Tox.Client.Recall         (Asked, settling)
import qualified Tox.Client.Toxcore        as Tox
import           Tox.Client.Toxcore.Saved  (savedMember)
import           Tox.Client.Types
import           Tox.Client.Update         (Command (..), Event (..),
                                            Recollection (..), Refusal (..),
                                            historyPage)
import           Tox.Core.Log              (LogLevel (..))
import           Tox.Crypto.Core.Key       (PublicKey)
import qualified Tox.Share                 as Share
import           Tox.Share                 (Share)
import qualified Tox.Share.History         as History
import qualified Tox.Share.Info            as Info
import qualified Tox.Share.Packet          as Packet
import qualified Tox.Share.Stats           as Stats
import qualified Tox.Sync.Frame            as Frame

-- | Clock for timestamps and timeouts.
data Clock = Clock
  { clockNow     :: IO UTCTime
  , clockSeconds :: IO Double
    -- ^ Monotonic time.
  }

systemClock :: Clock
systemClock = Clock getCurrentTime getMonotonicTime

-- | When we last ran, and the last time from when to when we didn't.
data Ran = Ran UTCTime (Maybe (UTCTime, UTCTime))

data Network = Network
  { networkTox         :: Tox.Tox
  , networkClock       :: Clock
  , networkRan         :: IORef Ran
  , networkOutgoing    :: Outgoing.Outgoing
  , networkFiles       :: Files.Transfers
  , networkAvatars     :: Avatars.Avatars
  , networkBlobs       :: Blobs.Blobs
  , networkReceived    :: FilePath
    -- ^ Directory for friend files.
  , networkAV          :: AV.ToxAV PublicKey
  , networkPlayouts    :: MVar (Map PublicKey Playout)
  , networkRelays      :: MVar (Map PublicKey PublicKey)
    -- ^ Bidirectional map between friend and linked device keys for active
    -- relayed calls.
  , networkNodes       :: [Node]
  , networkOwnNodes    :: [Node]
    -- ^ Nodes from the settings.
  , networkProxied     :: Bool
    -- ^ With a proxy, we must not look up host names outside it.
  , networkGroups      :: IORef (Set Tox.ChatId)
    -- ^ Active NGC groups of this Tox run.
  , networkJoined      :: IORef (Map Tox.ChatId Double)
    -- ^ Time when we joined each group.
  , networkSaying      :: MVar [(Tox.ChatId, GroupId, MessageId, Tox.MessageType, Text.Text)]
    -- ^ Queue of group messages we can't send yet. Lock while sending to keep
    -- the order.
  , networkConferences :: IORef (Set Tox.ConferenceId)
  , networkSync        :: MVar (Map PublicKey [BS.ByteString])
    -- ^ Per-friend queue of pending sync packets (Tox rejects packets when the
    -- send queue is full). Lock while sending because concurrent threads must
    -- not reorder packets.
  , networkFull        :: MVar ()
    -- ^ Filled when Tox reports a full send queue, until the next retry.
  , networkShares      :: MVar (Map Tox.ChatId (Share PublicKey))
    -- ^ Map group chat IDs to shared files and history.
  , networkGroupFiles  :: IORef (Map BS.ByteString (Info.Info, Maybe FilePath, Word64))
    -- ^ Known shared group files: metadata, optional download path, and bytes
    -- received.
  , networkAsking      :: MVar [(Double, Tox.ChatId, PublicKey, History.Range)]
    -- ^ Queue of history requests with the time to send them.
  , networkAsked       :: IORef (Map (Tox.ChatId, PublicKey) Asked)
    -- ^ The last request for each group member that we put into this queue.
  , networkHashing     :: TQueue (GroupId, MessageId, FilePath, Text.Text)
    -- ^ Background queue for hashing local files before sharing in groups
    -- (large files are slow to hash).
  , networkLanes       :: Lanes
  , networkLog         :: Text.Text -> IO ()
    -- ^ For warnings and failures.
  }

currentTime :: Network -> IO UTCTime
currentTime = clockNow . networkClock

-- | Remember that we run now. Phones stop apps in the background, and computers
-- go to sleep. Messages wait in the socket in the meantime.
awake :: Network -> IO ()
awake network = do
  now <- currentTime network
  modifyIORef' (networkRan network) $ \(Ran ran stopped) -> Ran now (if diffUTCTime now ran > 5 then Just (ran, now) else stopped)

-- | Kbit/s we send in calls.
audioRate, videoRate :: Word32
audioRate = 48
videoRate = 1000

-- | Microseconds between bootstraps while offline.
bootstrapInterval :: Int
bootstrapInterval = 30000000

shuffled :: [a] -> IO [a]
shuffled xs = do
  keys <- BS.unpack <$> randomByteString (4 * length xs)
  pure . map snd . sortOn fst $ zip (chunks keys) xs
  where
    chunks bytes = case splitAt 4 bytes of
      ([], _)   -> []
      (k, rest) -> k : chunks rest

-- | Nodes per bootstrap.
bootstrapCount :: Int
bootstrapCount = 8

-- | Start Tox with a saved or new identity.
start :: (Text.Text -> IO ()) -> Lanes -> Clock -> Tox.Engine -> Maybe Identity -> DeviceSettings -> [(GroupKind, BS.ByteString)] -> FilePath -> [Node]
      -> IO (Either Tox.StartError Network)
start logs lanes clock engine known device saved received known' = Tox.engineStart engine options saved >>= \case
  Left err -> pure (Left err)
  Right started -> do
    full <- newEmptyMVar
    let tox = Tox.whenFull (void (tryPutMVar full ())) started
    forM_ known (Tox.selfSetNospam tox . identityNospam)
    outgoing <- Outgoing.newOutgoing
    files <- Files.newTransfers
    avatars <- Avatars.newAvatars
    -- Store blobs by hash for all profiles.
    blobs <- Blobs.newBlobs (takeDirectory received </> "blobs")
    av <- AV.new AV.Transport
      { AV.sendLossless = Tox.friendQueueLosslessPacket tox
      , AV.sendLossy = Tox.friendQueueLossyPacket tox
      }
    playouts <- newMVar Map.empty
    relays <- newMVar Map.empty
    groups <- newIORef Set.empty
    joined <- newIORef Map.empty
    saying <- newMVar []
    conferences <- newIORef Set.empty
    sync <- newMVar Map.empty
    shares <- newMVar Map.empty
    groupFiles <- newIORef Map.empty
    asking <- newMVar []
    asked <- newIORef Map.empty
    ran <- clockNow clock >>= newIORef . (`Ran` Nothing)
    hashing <- newTQueueIO
    pure (Right (Network tox clock ran outgoing files avatars blobs received av playouts relays known' (ownNodes (settingNodes device)) (isJust (settingProxy device)) groups joined saying conferences sync full shares groupFiles asking asked hashing lanes logs))
  where
    options = Tox.defaultOptions
      { Tox.optSaveData = maybe Tox.NoSaveData Tox.SecretKey
          (Sodium.decode . identitySecretKey =<< known)
      , Tox.optLogger = logged
      -- Disable UDP when using a proxy. Proxies require TCP.
      , Tox.optUdpEnabled = settingUdp device && isNothing (settingProxy device)
      , Tox.optIpv6Enabled = settingIpv6 device
      , Tox.optLocalDiscovery = settingLan device && isNothing (settingProxy device)
      , Tox.optProxy = settingProxy device
      }
    logged level message = when (level >= LevelWarn) (logs message)

-- | Bootstrap from the user's own nodes and a shuffled subset of the others. Shuffling prevents offline nodes
-- from filling all bootstrap slots.
bootstrap :: Network -> IO ()
bootstrap network = do
  chosen <- take bootstrapCount . usable . filter reachable <$> shuffled (networkNodes network)
  mapM_ (bootstrapFrom (networkTox network)) (filter reachable (networkOwnNodes network) ++ chosen)
  where
    -- With a proxy, only use IPv4 address literals so Tox won't resolve host
    -- names outside the proxy.
    reachable n = not (networkProxied network) || isAddress (nodeHost n)
    isAddress host = let octets = dotted host in
      length octets == 4 && all (\p -> not (null p) && length p <= 3 && all isDigit p && read p < (256 :: Int)) octets
    dotted s = case break (== '.') s of
      (part, _ : rest) -> part : dotted rest
      (part, [])       -> [part]

-- | Stop Tox and close all files. The background loops exit when it stops.
stop :: Network -> IO ()
stop network = do
  Tox.kill (networkTox network)
  Files.close (networkFiles network)
  Blobs.close (networkBlobs network)

identityOf :: Network -> IO Identity
identityOf network =
  Identity . Sodium.encode <$> Tox.selfSecretKey tox <*> Tox.selfGetNospam tox
  where tox = networkTox network

run :: Network -> (Event -> IO ()) -> IO [ThreadId]
run network report = do
  Tox.selfAddress tox >>= report . Started . hex
  sequence
    -- Keep going while offline. Tox drops nodes and relays it can't reach,
    -- and may have none left after an outage.
    [ looping network "Bootstrap" $ do
        status <- Tox.selfConnectionStatus tox
        when (status == Tox.NotConnected) $ bootstrap network
        threadDelay bootstrapInterval
    , looping network "Tox events" $ Tox.nextEvent tox >>= (\e -> awake network >> timed ("Tox event " <> constructor e) (translate network e)) >>= mapM_ report
    , looping network "Call events" $ AV.nextEvent (networkAV network) >>= (\e -> timed ("Call event " <> constructor e) (called network e)) >>= mapM_ report
    -- Retry queued sends after Tox reports a full send queue. The queue frees
    -- space once Tox transmits packets.
    , looping network "Sending" $
        takeMVar (networkFull network) >> threadDelay Files.retryInterval >> sendWaiting network report
    , looping network "Group files" $ do
        shareFiles network report
        busy <- any Share.busy <$> readMVar (networkShares network)
        threadDelay (if busy then 5000 else 1000000)
    , looping network "Group file hashing" $ atomically (readTQueue (networkHashing network)) >>= offering network >>= mapM_ report
    ]
  where
    tox = networkTox network
    timed = Lanes.timed (networkLanes network)

-- | Do the work of all 'run' threads once. This is for tests on a simulated
-- network.
runOnce :: Network -> (Event -> IO ()) -> [Tox.Event] -> IO ()
runOnce network report events = do
  awake network
  mapM_ (translate network >=> mapM_ report) events
  calls <- AV.waitingEvents (networkAV network)
  replicateM_ calls (AV.nextEvent (networkAV network) >>= called network >>= mapM_ report)
  tryTakeMVar (networkFull network) >>= mapM_ (const (sendWaiting network report))
  atomically (flushTQueue (networkHashing network)) >>= mapM_ (offering network >=> mapM_ report)
  shareFiles network report

-- | Retry everything Tox rejected because of a full send queue.
sendWaiting :: Network -> (Event -> IO ()) -> IO ()
sendWaiting network report = do
  Files.flush tox (networkFiles network) >>= mapM_ (report . fromFiles)
  Avatars.flush tox (networkAvatars network)
  Blobs.flush tox (networkBlobs network)
  Outgoing.flush tox (networkOutgoing network) >>= mapM_ (report . fromOutgoing)
  flushSync network
  where tox = networkTox network

-- | Send queued group messages if there are other members. Tox accepts messages
-- without any members, but then nobody receives them.
sayWaiting :: Network -> IO [Event]
sayWaiting network = modifyMVar (networkSaying network) $ \waiting -> do
  t <- clockSeconds (networkClock network)
  joined <- readIORef (networkJoined network)
  let settled g = maybe False (\since -> t >= since + settling) (Map.lookup g joined)
  ready <- filterM (fmap (not . null) . Tox.groupPeers tox) . filter settled $ nub [g | (g, _, _, _, _) <- waiting]
  let (due, later) = partition (\(g, _, _, _, _) -> g `elem` ready) waiting
  (,) later . concat <$> forM due (\(g, gid, i, kind, message) -> do
    sent <- mapM (Tox.groupSendMessage tox g kind) (parts message)
    case sequence sent of
      Right toxIds -> pure [GroupSent gid i (listToMaybe toxIds)]
      Left refusal -> [] <$ networkLog network ("Group message refused: " <> Text.pack (show refusal)))
  where tox = networkTox network

-- | Continue file transfers in all groups. This also sends queued messages and
-- history requests.
shareFiles :: Network -> (Event -> IO ()) -> IO ()
shareFiles network report = do
  awake network
  sayWaiting network >>= mapM_ report
  t <- clockSeconds (networkClock network)
  due <- modifyMVar (networkAsking network) (pure . partition (\(at, _, _, _) -> at > t))
  joined <- readIORef (networkGroups network)
  forM_ due $ \(_, g, pk, range) -> when (Set.member g joined) . void $ withShare network g (const (Share.requestHistory pk range))
  groups <- Map.keys <$> readMVar (networkShares network)
  mapM_ (\g -> withShare network g Share.tick >>= mapM_ report) groups

-- | Ask a group member for history after this many seconds, if the function
-- chooses a range. It gets the current time and our last request.
askHistory :: Network -> Double -> Tox.ChatId -> PublicKey -> (UTCTime -> Maybe Asked -> (Maybe History.Range, Maybe Asked)) -> IO ()
askHistory network wait g pk choose = do
  now <- currentTime network
  range <- atomicModifyIORef' (networkAsked network) $ \asked ->
    let (range, new) = choose now (Map.lookup (g, pk) asked) in (Map.alter (const new) (g, pk) asked, range)
  t <- clockSeconds (networkClock network)
  modifyMVar_ (networkAsking network) (pure . (++ [(t + wait, g, pk, r) | Just r <- [range]]))

-- | Maximum payload size for group lossy custom packets minus the 4-byte FT1
-- header.
shareData :: Int
shareData = 1373 - 4

-- | Run a group sharing step and execute the resulting outputs.
withShare :: Network -> Tox.ChatId -> (Double -> Share PublicKey -> (Share PublicKey, [Share.Output PublicKey])) -> IO [Event]
withShare network chat step = do
  t <- clockSeconds (networkClock network)
  outs <- modifyMVar (networkShares network) $ \shares -> do
    s <- maybe (Share.new t shareData <$> initStdGen) pure (Map.lookup chat shares)
    let (s', outs) = step t s
    pure (Map.insert chat s' shares, outs)
  concat <$> mapM (fromShare network chat) outs

fromShare :: Network -> Tox.ChatId -> Share.Output PublicKey -> IO [Event]
fromShare network chat o = Set.member chat <$> readIORef (networkGroups network) >>= \case
  False -> pure []
  True -> let gid = groupIdOf chat in case o of
    Share.Send pk packet -> [] <$ Tox.groupSendCustomPrivatePacket tox chat pk (Packet.lossless packet) (Packet.encode packet)
    Share.SendAll packet -> [] <$ Tox.groupSendCustomPacket tox chat True (Packet.encode packet)
    -- Fetch metadata immediately and download file data on request. Ignore
    -- announcements from muted group members.
    Share.Shared pk mid fid -> Tox.groupPeerCanSpeak tox chat pk >>= \case
      False -> pure []
      True -> do
        now <- currentTime network
        (GroupFileShared gid now (memberKeyOf pk) mid fid :) <$> withShare network chat (const (\s -> (Share.learn pk fid s, [])))
    Share.Learned fid inf -> do
      modifyIORef' (networkGroupFiles network) (Map.insertWith (\_ old -> old) fid (inf, Nothing, 0))
      pure [GroupFileLearned gid fid inf]
    Share.Chunk fid n bytes -> Map.lookup fid <$> readIORef (networkGroupFiles network) >>= \case
      Just (inf, Just path, done) -> writing (withBinaryFile path ReadWriteMode $ \h ->
        hSeek h AbsoluteSeek (fromIntegral n * fromIntegral (Info.chunkSize inf)) >> BS.hPut h bytes) >>= \case
          -- The user can continue the download later.
          Left _ -> (GroupFileEnded gid fid False :) <$> withShare network chat (const (\s -> (Share.lost fid n s, [])))
          Right () -> do
            let done' = done + fromIntegral (BS.length bytes)
            modifyIORef' (networkGroupFiles network) (Map.insert fid (inf, Just path, done'))
            t <- clockSeconds (networkClock network)
            rate <- maybe 0 (Stats.rateDown . Share.stats t fid) . Map.lookup chat <$> readMVar (networkShares network)
            pure [GroupFileMoved gid fid path done' rate]
      _ -> pure []
    -- Load the requested chunk from the local file (already on disk).
    Share.ChunkWanted pk fid i -> Map.lookup fid <$> readIORef (networkGroupFiles network) >>= \case
      Just (inf, Just path, _) -> do
        bytes <- withBinaryFile path ReadMode $ \h -> hSeek h AbsoluteSeek (fromIntegral i * fromIntegral (Info.chunkSize inf)) >> BS.hGet h (Info.chunkLength inf i)
        withShare network chat (\t -> Share.sendChunk t pk fid i bytes)
      _ -> pure []
    -- We got all chunks, but maybe couldn't save the last one.
    Share.Finished fid -> (\files -> [GroupFileEnded gid fid True | Just (inf, _, done) <- [Map.lookup fid files], done >= Info.size inf])
      <$> readIORef (networkGroupFiles network)
    Share.FileWanted pk fid -> pure [GroupFileWanted gid (memberKeyOf pk) fid]
    Share.HistoryWanted pk range -> do
      askHistory network 0 chat pk (`Recall.wanted` range)
      pure [GroupHistoryWanted gid (memberKeyOf pk) range]
    Share.History pk entries -> do
      self <- fmap memberKeyOf <$> Tox.groupSelfPublicKey tox chat
      now <- currentTime network
      let recalled (History.Entry ts key mid body) =
            (posixSecondsToUTCTime (fromIntegral ts / 10), if Just (hex key) == self then Nothing else Just (hex key), mid, body)
          messages = map recalled entries
          rest = if length messages < historyPage then Nothing else Just (minimum [time | (time, _, _, _) <- messages])
      modifyIORef' (networkAsked network) (Map.adjust (Recall.answered now) (chat, pk))
      Ran _ stopped <- readIORef (networkRan network)
      pure [GroupRecalled gid (Recollection now (memberKeyOf pk) rest stopped Map.empty [] messages)]
  where tox = networkTox network

-- | Write to a file. This fails e.g. if the disk is full.
writing :: IO () -> IO (Either IOException ())
writing = try

activeGroup :: Network -> GroupId -> IO (Maybe Tox.ChatId)
activeGroup network gid = case chatIdOf gid of
  Nothing -> pure Nothing
  Just chat -> (\active -> if Set.member chat active then Just chat else Nothing) <$> readIORef (networkGroups network)

activeConference :: Network -> GroupId -> IO (Maybe Tox.ConferenceId)
activeConference network gid = case conferenceIdOf gid of
  Nothing -> pure Nothing
  Just cid -> (\active -> if Set.member cid active then Just cid else Nothing) <$> readIORef (networkConferences network)

-- | Hash our file and share it in the group.
offering :: Network -> (GroupId, MessageId, FilePath, Text.Text) -> IO [Event]
offering network (gid, i, path, name) = activeGroup network gid >>= \case
  Nothing -> pure [GroupFileOffered gid i Nothing]
  Just chat -> (try (withBinaryFile path ReadMode hashed) :: IO (Either IOException Info.Info)) >>= \case
    Left _ -> pure [GroupFileOffered gid i Nothing]
    Right inf -> do
      mid <- BS.foldr (\b n -> n * 256 + fromIntegral b) 0 <$> randomByteString 4
      modifyIORef' (networkGroupFiles network) (Map.insert (Info.hash inf) (inf, Just path, Info.size inf))
      (GroupFileOffered gid i (Just (inf, mid)) :) <$> withShare network chat (const (Share.share mid inf))
  where
    hashed h = do
      size <- fromIntegral <$> hFileSize h
      let chunk = Info.chunkSizeFor size
          next = do
            bytes <- BS.hGet h (fromIntegral chunk)
            if BS.null bytes then pure [] else (Info.sha1 bytes :) <$> next
      Info.Info (Text.encodeUtf8 name) size chunk . BS.concat <$> next

-- | Return the constructor name of a value using lazy derived 'Show' without
-- evaluating fields.
constructor :: Show a => a -> Text.Text
constructor = Text.pack . takeWhile (/= ' ') . show

-- | Collect debug metrics excluding the application model.
measure :: Network -> IO Debug.Report
measure network = do
  rt <- Debug.runtime
  ts <- Debug.threads
  app <- fmap (\l -> Tox.Lane (Lanes.laneCount l) (Lanes.laneTotal l) (Lanes.laneWorst l)) <$> Lanes.lanes (networkLanes network)
  loop <- Tox.timings (networkTox network)
  sizes <- Tox.sizes (networkTox network)
  counted <- Tox.traffic (networkTox network)
  calls <- AV.waitingEvents (networkAV network)
  playouts <- readMVar (networkPlayouts network)
  inCall <- forM (Map.toList playouts) $ \(pk, p) ->
    Debug.Call (Text.take 8 (Text.decodeUtf8 (Base16.encode (Sodium.encode pk)))) (Playout.stats p)
      <$> AV.videoStats (networkAV network) pk
      <*> (fmap Text.pack <$> AV.videoEncoderName (networkAV network) pk)
  pure Debug.Report
    { Debug.reportRuntime = rt
    , Debug.reportThreads = ts
    , Debug.reportApp     = app
    , Debug.reportTox     = loop
    , Debug.reportSizes   = sizes ++ [Tox.Size "Pending call events" calls Nothing]
    , Debug.reportTraffic = counted
    , Debug.reportCalls   = inCall
    }

queueSync :: Network -> PublicKey -> [BS.ByteString] -> IO ()
queueSync network pk packets = do
  modifyMVar_ (networkSync network) (pure . Map.insertWith (flip (++)) pk packets)
  flushSync network

-- | Send queued sync packets in order until the send queue is full, keeping
-- the rest for later. Drop remaining packets on any other error.
flushSync :: Network -> IO ()
flushSync network = modifyMVar_ (networkSync network) (Map.traverseMaybeWithKey send)
  where
    send _ [] = pure Nothing
    send pk (packet : rest) = Tox.friendSendLosslessPacket (networkTox network) pk packet >>= \case
      Right () -> send pk rest
      Left Tox.CustomSendQueueFull -> pure (Just (packet : rest))
      Left err -> Nothing <$ networkLog network ("Sync packets dropped: " <> Text.pack (show err))

-- | Run an action repeatedly in a background thread. Log and recover from
-- synchronous exceptions. Exit when Tox stops or on async exceptions.
looping :: Network -> Text.Text -> IO () -> IO ThreadId
looping network name action = forkIO ((myThreadId >>= (`labelThread` Text.unpack (Text.toLower name))) >> go)
  where
    go = try action >>= \case
      Right () -> go
      Left failure
        | Just Tox.ToxStopped <- fromException failure -> networkLog network (name <> ": Tox stopped")
        -- Exit silently when cancelled during account changes.
        | Just (SomeAsyncException _) <- fromException failure -> pure ()
        | otherwise -> networkLog network (name <> ": " <> Text.pack (displayException failure)) >> go

-- | Handle a friend that went offline or was deleted. A sync session starts
-- again on the next connection.
friendGone :: Network -> PublicKey -> IO ()
friendGone network pk = do
  Files.friendGone (networkFiles network) pk
  Avatars.friendGone (networkAvatars network) pk
  Blobs.friendGone (networkBlobs network) pk
  Outgoing.friendGone (networkOutgoing network) pk
  modifyMVar_ (networkSync network) (pure . Map.delete pk)

fromFiles :: Files.Report -> Event
fromFiles = \case
  Files.Moved cid ref done   -> FileMoved cid ref done
  Files.Ended cid ref whole  -> FileEnded cid ref whole

fromAvatars :: Avatars.Report -> Event
fromAvatars (Avatars.Avatar cid png) = FriendAvatar cid png

fromOutgoing :: Outgoing.Report -> Event
fromOutgoing = \case
  Outgoing.Delivering cid i delivery -> Delivering cid i delivery
  Outgoing.Confirmed cid i n time    -> Confirmed cid i n time

fromBlobs :: Blobs.Report -> Event
fromBlobs = \case
  Blobs.Arrived blob path small -> BlobArrived blob path small
  Blobs.Missing blob            -> BlobMissing blob

translate :: Network -> Tox.Event -> IO [Event]
translate network = \case
  Tox.SelfConnectionChanged status -> do
    networkLog network ("Tox connection: " <> Text.pack (show status))
    pure [Connected (connection status)]
  Tox.FriendConnectionChanged pk status -> do
    when (status == Tox.NotConnected) $ friendGone network pk
    AV.friendConnection (networkAV network) pk (status /= Tox.NotConnected)
    pure [FriendOnline (contactId pk) (status /= Tox.NotConnected)]
  Tox.FriendName pk name -> pure [FriendNamed (contactId pk) (utf8 name)]
  Tox.FriendStatusMessage pk message -> pure [FriendStatusMessage (contactId pk) (utf8 message)]
  Tox.FriendStatus pk status -> pure [FriendStatus (contactId pk) status]
  Tox.FriendTyping pk typing -> pure [FriendTyping (contactId pk) typing]
  Tox.FriendMessage pk kind message -> do
    now <- currentTime network
    pure [Received (contactId pk) now kind message]
  Tox.FriendReadReceipt pk receipt -> currentTime network >>= \now -> map fromOutgoing <$> Outgoing.receipt (networkOutgoing network) now pk receipt
  Tox.FriendRequest pk message -> pure [Requested (contactId pk) (utf8 message)]
  Tox.FileReceive pk n kind size fileId name
    | kind == Tox.fileKindAvatar -> map fromAvatars <$> Avatars.offered tox avatars (contactId pk) pk n size fileId
    | kind == Blobs.blobKind -> [] <$ Blobs.offered tox blobs pk n size fileId
    | otherwise -> do
        now <- currentTime network
        let cid = contactId pk
            shown = plainName (utf8 name)
        path <- Files.offered tox files (networkReceived network) now cid pk n kind size shown
        pure [FileOffered cid (Receiving n) now shown size p fileId | Just p <- [path]]
  Tox.FileReceiveChunk pk n position bytes -> transferOf pk (Tox.Incoming n)
    (map fromAvatars <$> Avatars.received tox avatars pk n position bytes)
    (map fromBlobs <$> Blobs.received tox blobs pk n position bytes)
    (map fromFiles <$> Files.received tox files pk n position bytes)
  Tox.FileChunkRequest pk n position len -> transferOf pk (Tox.Outgoing n)
    ([] <$ Avatars.requested tox avatars pk n position len) ([] <$ Blobs.requested tox blobs pk n position len)
    (map fromFiles <$> Files.requested tox files pk n position len)
  Tox.FileControlChanged pk ref control -> transferOf pk ref
    ([] <$ when (control == Tox.FileCancel) (Avatars.cancelled avatars pk ref))
    ([] <$ when (control == Tox.FileCancel) (Blobs.cancelled blobs pk ref))
    (map fromFiles <$> Files.controlled files pk ref control)
  Tox.FriendLosslessPacket pk packet
    | BS.take 1 packet == BS.singleton Frame.packetId -> (\now -> [SyncReceived (contactId pk) now packet]) <$> currentTime network
    | otherwise -> [] <$ forward AV.losslessIds pk packet
  Tox.FriendLossyPacket pk packet -> [] <$ forward AV.lossyIds pk packet
  -- Invite data starts with the chat ID.
  Tox.GroupInvite pk invite name ->
    pure [Invited (contactId pk) (GroupId (hex (BS.take chatIdLength invite))) NgcGroup (utf8 name) invite]
  -- Skip 3 bytes (conference number and type) to get the ID.
  Tox.ConferenceInvite pk kind cookie ->
    pure [ Invited (contactId pk) (GroupId (hex (BS.drop 3 cookie)))
             (if kind == audioConference then AudioConference else TextConference) "" cookie ]
  Tox.ConferenceConnected g -> ofConference g $ \gid -> do
    now <- currentTime network
    title <- Tox.conferenceTitle tox g
    (++) ([GroupNamed gid (utf8 t) | Just t <- [title], not (BS.null t)] ++ [GroupConnected gid now])
      <$> conferencePeers g gid
  Tox.ConferenceTitle g _ title -> ofConference g $ \gid ->
    (GroupNamed gid (utf8 title) :) <$> savedConference tox g gid
  Tox.ConferencePeerName g pk name -> ofConference g $ \gid ->
    (MemberNamed gid (memberKeyOf pk) (utf8 name) :) <$> savedConference tox g gid
  Tox.ConferencePeerListChanged g -> ofConference g (conferencePeers g)
  Tox.ConferenceMessage g pk kind message -> ofConference g $ \gid -> do
    now <- currentTime network
    pure [GroupReceived gid now (memberKeyOf pk) kind (utf8 message) Nothing]
  Tox.GroupSelfJoin g -> ofGroup g $ \gid -> do
    clockSeconds (networkClock network) >>= modifyIORef' (networkJoined network) . Map.insert g
    name <- Tox.groupName tox g
    topic <- Tox.groupTopic tox g
    now <- currentTime network
    (++ [GroupNamed gid (utf8 n) | Just n <- [name]] ++ [TopicChanged gid now Nothing (utf8 t) | Just t <- [topic]]
         ++ [GroupConnected gid now]) <$> groupStanding tox g gid
  Tox.GroupJoinFail g why -> ofGroup g $ \gid ->
    [GroupRefused gid why] <$ modifyIORef' (networkJoined network) (Map.delete g)
  Tox.GroupPeerJoin g pk -> ofGroup g $ \gid -> do
    now <- currentTime network
    name <- maybe "" (utf8 . Tox.groupPeerName) . find ((== pk) . Tox.groupPeerKey) <$> Tox.groupPeers tox g
    -- Tox persists group peers in savedata and reconnects to them
    -- automatically.
    joined <- withShare network g Share.joined
    (MemberJoined gid now (Member (memberKeyOf pk) name) :) . (<> joined) <$> groupStanding tox g gid
  Tox.GroupPeerExit g pk how _ _ -> ofGroup g $ \gid -> do
    now <- currentTime network
    -- Forget a member if we already remember many others, because anybody can join
    -- a public group. We ask for both days if it comes back.
    modifyIORef' (networkAsked network) $ \asked ->
      Map.update (if Map.size asked > 1000 then const Nothing else Just . Recall.gone now) (g, pk) asked
    (MemberLeft gid now (memberKeyOf pk) how :) <$> withShare network g (const (Share.leave pk))
  Tox.GroupCustomPacket g pk bytes -> withShare network g (\t -> Share.receive t pk Packet.Public bytes)
  Tox.GroupCustomPrivatePacket g pk bytes -> withShare network g (\t -> Share.receive t pk Packet.Private bytes)
  Tox.GroupPeerName g pk name -> ofGroup g $ \gid -> pure [MemberNamed gid (memberKeyOf pk) (utf8 name)]
  Tox.GroupPeerStatus g pk status -> ofGroup g $ \gid -> pure [MemberStatus gid (memberKeyOf pk) s | Just s <- [userStatus status]]
  Tox.GroupMessage g pk kind message mid -> ofGroup g $ \gid -> do
    now <- currentTime network
    pure [GroupReceived gid now (memberKeyOf pk) kind (utf8 message) (Just mid)]
  -- These change the saved group.
  Tox.GroupTopic g setter topic -> ofGroup g $ \gid -> do
    now <- currentTime network
    (TopicChanged gid now (memberKeyOf <$> setter) (utf8 topic) :) <$> saved g gid
  Tox.GroupModeration g setter target what -> ofGroup g $ \gid -> do
    now <- currentTime network
    (GroupModerated gid now (memberKeyOf <$> setter) (memberKeyOf <$> target) what :) <$> groupStanding tox g gid
  Tox.GroupRolesChanged g -> ofGroup g (groupStanding tox g)
  Tox.GroupPrivateMessage g pk kind message _ -> ofGroup g $ \gid -> do
    now <- currentTime network
    pure [PrivateReceived gid now (memberKeyOf pk) kind (utf8 message)]
  Tox.GroupPrivacy g _ -> ofGroup g (groupStanding tox g)
  Tox.GroupPeerLimit g _ -> ofGroup g (groupStanding tox g)
  Tox.GroupPassword g _ -> ofGroup g (groupStanding tox g)
  Tox.GroupTopicLock g _ -> ofGroup g (groupStanding tox g)
  Tox.GroupVoiceState g _ -> ofGroup g (groupStanding tox g)
  where
    tox = networkTox network
    files = networkFiles network
    avatars = networkAvatars network
    blobs = networkBlobs network
    transferOf pk ref forAvatar forBlob forFile = do
      avatar <- Avatars.has avatars pk ref
      blob <- Blobs.has blobs pk ref
      if avatar then forAvatar else if blob then forBlob else forFile
    connection = \case
      Tox.NotConnected -> Offline
      Tox.ConnectedTcp -> ViaTcp
      Tox.ConnectedUdp -> ViaUdp
    forward ids pk packet = forM_ (BS.uncons packet) $ \(ident, _) ->
      when (ident `elem` ids) $ Lanes.timed (networkLanes network) "Call packet in" (AV.receivePacket (networkAV network) pk packet)
    ofGroup g f = Set.member g <$> readIORef (networkGroups network) >>= \active -> if active then f (groupIdOf g) else pure []
    ofConference g f = Set.member g <$> readIORef (networkConferences network) >>= \active -> if active then f (conferenceGroupId g) else pure []
    conferencePeers g gid = do
      now <- currentTime network
      peers <- Tox.conferencePeers tox g
      let others = [ Member (memberKeyOf (Tox.conferencePeerPublicKey p)) (utf8 (Tox.conferencePeerName p))
                   | p <- peers, Tox.conferencePeerPublicKey p /= Tox.selfPublicKey tox ]
      (MembersListed gid now others :) <$> savedConference tox g gid
    audioConference = 1
    saved = savedGroup tox
    chatIdLength = 32

-- | Handle a call event. Route media directly to call playout or to the relayed
-- peer instead of the model.
called :: Network -> AV.Event PublicKey -> IO [Event]
called network = \case
  AV.Invited pk caps -> do
    now <- currentTime network
    pure [CallInvited (contactId pk) now (AV.sendsVideo caps)]
  AV.PeerChanged pk caps -> do
    -- Forward video to the relayed peer whenever the remote peer enables video.
    relayed pk >>= mapM_ (\peer -> AV.setBitRate av peer AV.Video (if AV.sendsVideo caps then fromIntegral videoRate else 0))
    now <- currentTime network
    pure [CallPeer (contactId pk) now (AV.sendsVideo caps)]
  AV.Ended pk end -> do
    networkLog network ("Call ended: " <> Text.pack (show end))
    modifyMVar_ (networkPlayouts network) (pure . Map.delete pk)
    -- A relayed call ends at both ends.
    unrelayed network pk >>= mapM_ (\other -> AV.control av other AV.Cancel)
    now <- currentTime network
    -- Both ends called at once (either end may notice).
    pure $ if end `elem` [AV.Failed MSI.InvalidState, AV.PeerFailed MSI.InvalidState]
      then [CallGlared (contactId pk) now]
      else [CallEnded (contactId pk) now]
  AV.AudioReceived pk number captured frame -> [] <$ (relayed pk >>= \case
    Just peer -> AV.clock >>= \now -> void (AV.sendAudio av peer now frame)
    Nothing -> playout pk (Playout.audio <$> AV.clock <*> pure number <*> pure captured <*> pure frame))
  AV.VideoReceived pk captured picture -> [] <$ (relayed pk >>= \case
    Just peer -> AV.clock >>= \now -> void (AV.sendVideo av peer now picture)
    Nothing -> playout pk (Playout.picture <$> AV.clock <*> pure captured <*> pure picture))
  where
    av = networkAV network
    relayed pk = Map.lookup pk <$> readMVar (networkRelays network)
    playout pk came = came >>= \add -> modifyMVar_ (networkPlayouts network) (pure . Map.alter (Just . add . fromMaybe Playout.empty) pk)

-- | Stop relaying the call and return the remote peer.
unrelayed :: Network -> PublicKey -> IO (Maybe PublicKey)
unrelayed network pk = modifyMVar (networkRelays network) $ \known -> pure $ case Map.lookup pk known of
  Just other -> (Map.delete other (Map.delete pk known), Just other)
  Nothing    -> (known, Nothing)

perform :: Network -> Command -> IO [Event]
perform network = \case
  SetProfile profile -> do
    named <- Tox.selfSetName tox (Text.encodeUtf8 (profileNickname profile))
    stated <- Tox.selfSetStatusMessage tox (Text.encodeUtf8 (profileStatus profile))
    unless (named && stated) $ networkLog network "Failed to set nickname or status message"
    Tox.selfSetStatus tox (profileAway profile)
    -- Update nick and status per group because groups store separate copies.
    groups <- Set.toList <$> readIORef (networkGroups network)
    [] <$ forM_ groups (\g -> do
      void $ Tox.groupSetNick tox g (Text.encodeUtf8 (groupNick profile))
      Tox.groupSetStatus tox g (profileAway profile))
  SetGroupStatus gid away -> [] <$ (activeGroup network gid >>= mapM_ (\g -> Tox.groupSetStatus tox g away))
  Befriend cid -> [] <$ forM_ (key cid) (Tox.friendAddNoRequest tox)
  SetTyping cid typing -> [] <$ forM_ (key cid) (\pk -> Tox.friendSetTyping tox pk typing)
  SendSync cid packets -> [] <$ forM_ (key cid) (\pk -> queueSync network pk packets)
  -- Apps with storage handle these commands before calling 'perform'.
  ReadSync {} -> pure []
  ReadPage {} -> pure []
  ReadThread {} -> pure []
  ReadHistory {} -> pure []
  FindGroupFile {} -> pure []
  ReadAccount {} -> pure []
  FetchBlob cid blob packets name -> do
    -- Prefix the filename with the blob ID to prevent file collisions.
    let target = (\n -> networkReceived network </> Files.fitted (take 8 (Text.unpack (hex blob)) <> "-") (Files.safeName n)) <$> name
    Blobs.located (networkBlobs network) blob target >>= \case
      Just path -> do
        small <- if isNothing name then Just <$> BS.readFile path else pure Nothing
        pure [BlobArrived blob path small]
      Nothing -> [] <$ forM_ (key cid) (\pk -> unless (null packets) $ do
        Blobs.want (networkBlobs network) pk blob target
        queueSync network pk packets)
  DropBlob cid blob -> [] <$ forM_ (key cid) (\pk -> Blobs.unwant tox (networkBlobs network) pk blob)
  ServeBlob cid blob missing -> [] <$ forM_ (key cid) (\pk -> do
    served <- Blobs.serve tox (networkBlobs network) pk blob
    unless served $ queueSync network pk missing)
  StoreBlob bytes -> [] <$ Blobs.store (networkBlobs network) bytes
  ShareFile chat path name size -> do
    blob <- Blobs.storeFile (networkBlobs network) path
    now <- currentTime network
    pure [FileShared chat now name size blob path]
  -- Skip missing files. Linked devices will see the transfer end without a
  -- blob.
  HoldFile cid i path -> (try (Blobs.storeFile (networkBlobs network) path) :: IO (Either IOException BS.ByteString)) >>= \case
    Right blob -> pure [FileHeld cid i blob]
    Left _ -> pure []
  WakeDevice {} -> pure []
  RegisterPush -> pure []
  MeasureDebug -> pure . Measured <$> measure network
  Unfriend cid -> [] <$ forM_ (key cid) (\pk -> friendGone network pk >> Tox.friendDelete tox pk)
  SendAvatar cid png -> [] <$ forM_ (key cid) (\pk -> Avatars.send tox (networkAvatars network) pk png)
  RequestFriend address message -> do
    let adding = Tox.friendAdd tox (unhex address) (Text.encodeUtf8 message)
    added <- adding >>= \case
      -- Delete and re-add the friend because Tox refuses to send requests to
      -- existing friends (e.g. if they deleted us).
      Left (Just Tox.AlreadyFriend) | Just (pk, _) <- parseAddress (unhex address) ->
        Tox.friendDelete tox pk >> adding
      result -> pure result
    pure [AddFailed address err | Left err <- [added]]
  SendMessage cid i kind message confirmed -> case key cid of
    Nothing -> pure []
    Just pk -> map fromOutgoing <$> Outgoing.send tox (networkOutgoing network) cid pk i kind message confirmed
  SendFile cid i path name size fileId -> case key cid of
    Nothing -> pure []
    Just pk -> do
      started <- Files.offer tox files cid pk path name size fileId
      pure [FileStarted cid i ref | Just ref <- [started]]
  AcceptFile cid ref path -> maybe (pure []) (\pk -> map fromFiles <$> Files.accept tox files pk ref path) (key cid)
  CancelFile cid ref -> [] <$ forM_ (key cid) (\pk -> Files.cancel tox files pk ref)
  ForgetFile path -> [] <$ (try (removeFile path) :: IO (Either IOException ()))
  CallFriend cid camera -> calling cid (\pk -> AV.call av pk (rates camera))
  AnswerFriend cid camera -> calling cid (\pk -> AV.answer av pk (rates camera))
  -- Also hang up the other end of a relayed call.
  HangUpCall cid -> [] <$ forM_ (key cid) (\pk ->
    unrelayed network pk >>= mapM_ (\other -> AV.control av other AV.Cancel) . (pk :) . maybe [] pure)
  RelayCall friend device video -> case (key friend, key device) of
    (Just f, Just d) -> AV.call av d (rates video) >>= \case
      Right () -> [] <$ modifyMVar_ (networkRelays network) (pure . Map.insert f d . Map.insert d f)
      Left refusal -> networkLog network ("Couldn't call the device: " <> Text.pack (show refusal)) >> ended device
    _ -> pure []
  CameraCall cid camera ->
    [] <$ forM_ (key cid) (\pk -> AV.setBitRate av pk AV.Video (if camera then fromIntegral videoRate else 0))
  JoinGroup cid gid invite nick password -> case key cid of
    Nothing -> pure []
    Just pk -> Tox.groupInviteAccept tox pk invite (Text.encodeUtf8 nick) (Text.encodeUtf8 password) >>= \case
      -- This group refused us before, so we still have our key there. We only need
      -- the password.
      Left Tox.AcceptAlreadyJoined -> do
        joined <- readIORef (networkJoined network)
        group <- activeGroup network gid
        if any (`Map.member` joined) group then pure [] else joinById gid nick password
      result -> joining gid "Group invite" result
  JoinConference cid gid cookie -> case key cid of
    Nothing -> pure []
    Just pk -> Tox.conferenceJoin tox pk cookie >>= \case
      Right g -> [] <$ modifyIORef' (networkConferences network) (Set.insert g)
      Left Tox.JoinAlreadyJoined -> pure []
      Left refusal -> do
        networkLog network ("Conference invite refused: " <> Text.pack (show refusal))
        pure [GroupRefused gid Tox.JoinFailUnknown]
  -- Keep the saved state if Tox can't read it. It contains our keys, and a newer
  -- version may be able to read it.
  RestoreGroup NgcGroup gid bytes -> Tox.groupRestore tox bytes >>= \case
    Just g -> do
      modifyIORef' (networkGroups network) (Set.insert g)
      if savedMember bytes then groupStanding tox g gid else pure []
    Nothing -> [] <$ networkLog network "Failed to restore group from saved state"
  -- Emit GroupConnected right away because restored conferences rejoin
  -- silently.
  RestoreGroup _ gid bytes -> Tox.conferenceRestore tox bytes >>= \case
    Just g -> do
      modifyIORef' (networkConferences network) (Set.insert g)
      now <- currentTime network
      pure [GroupConnected gid now]
    Nothing -> [] <$ networkLog network "Failed to restore conference from saved state"
  SendGroupMessage gid i kind message -> activeGroup network gid >>= \case
    Just g -> do
      modifyMVar_ (networkSaying network) $ \waiting -> pure $
        if any (\(_, _, j, _, _) -> j == i) waiting then waiting else waiting ++ [(g, gid, i, kind, message)]
      sayWaiting network
    Nothing -> activeConference network gid >>= \case
      Nothing -> pure []
      -- Queue the message until conference peers join.
      Just g -> do
        sent <- mapM (Tox.conferenceSendMessage tox g kind) (parts message)
        pure [GroupSent gid i Nothing | and sent]
  FetchGroupFile gid inf -> activeGroup network gid >>= \case
    Just g -> Map.lookup fid <$> readIORef (networkGroupFiles network) >>= \case
      -- Resume a paused download using existing partial data.
      Just (_, Just path, done) -> (GroupFileMoved gid fid path done 0 :) <$> withShare network g (const (\s -> (Share.fetch inf s, [])))
      _ -> do
        let path = networkReceived network </> Files.fitted (Text.unpack (Text.take 8 (hex fid)) <> "-") (Files.safeName (utf8 (Info.name inf)))
        writing (BS.writeFile path BS.empty) >>= \case
          Left _ -> pure [GroupFileEnded gid fid False]
          Right () -> do
            modifyIORef' (networkGroupFiles network) (Map.insert fid (inf, Just path, 0))
            (GroupFileMoved gid fid path 0 0 :) <$> withShare network g (const (\s -> (Share.fetch inf s, [])))
    Nothing -> pure [GroupFileEnded gid fid False]
    where fid = Info.hash inf
  PauseGroupDownload gid fid -> activeGroup network gid >>= \case
    Just g  -> withShare network g (const (\s -> (Share.pause fid s, [])))
    Nothing -> pure []
  LearnGroupFile gid k fid -> case memberPublicKey k of
    Nothing -> pure []
    Just pk -> activeGroup network gid >>= \case
      Just g  -> withShare network g (const (\s -> (Share.learn pk fid s, [])))
      Nothing -> pure []
  ShareGroupFile gid i path name -> [] <$ atomically (writeTQueue (networkHashing network) (gid, i, path, name))
  SeedGroupFiles gid whole -> activeGroup network gid >>= \case
    Just g -> do
      mapM_ seeded whole
      withShare network g (const (\s -> (foldr (Share.seed . fst) s whole, [])))
    Nothing -> pure []
  ServeGroupFile gid k inf path -> activeGroup network gid >>= \case
    Just g | Just pk <- memberPublicKey k -> seeded (inf, path) >> withShare network g (const (Share.found pk inf))
    _ -> pure []
  -- Wait 5 seconds before requesting history (like other clients) because newly
  -- joined peers may drop early packets.
  AskHistory gid k before -> case memberPublicKey k of
    Nothing -> pure []
    Just pk -> activeGroup network gid >>= \case
      Just g  -> [] <$ case before of
        Nothing   -> askHistory network settling g pk (\now -> both . Recall.joined now)
        Just time -> askHistory network 0 g pk (\now -> maybe (Nothing, Nothing) (both . Recall.rest now time))
      Nothing -> pure []
  AnswerHistory gid k range recalled -> case memberPublicKey k of
    Nothing -> pure []
    Just pk -> activeGroup network gid >>= \case
      Just g -> Tox.groupSelfPublicKey tox g >>= \self -> withShare network g $ \t -> Share.answerHistory t pk range
        [ History.Entry (floor (utcTimeToPOSIXSeconds time * 10)) ppk mid body
        | (time, sender, mid, body) <- recalled, Just ppk <- [maybe (Sodium.encode <$> self) (Just . unhex) sender] ]
      Nothing -> pure []
  SetGroupTopic gid topic -> activeGroup network gid >>= \case
    Nothing -> pure []
    Just g -> Tox.groupSetTopic tox g (Text.encodeUtf8 topic) >>= \case
      False -> pure [ToxRefused (TopicRefused gid)]
      True -> do
        now <- currentTime network
        (TopicSetByUs gid now topic :) <$> savedGroup tox g gid
  FoundGroup NewConference name _ -> Tox.conferenceNew tox >>= \case
    Nothing -> pure [ToxRefused (FoundingRefused NewConference)]
    Just g -> do
      void $ Tox.conferenceSetTitle tox g (Text.encodeUtf8 name)
      let gid = conferenceGroupId g
      modifyIORef' (networkConferences network) (Set.insert g)
      now <- currentTime network
      (GroupCreated gid TextConference name now :) <$> savedConference tox g gid
  FoundGroup founding name nick ->
    Tox.groupNew tox (founding == PrivateGroup) (Text.encodeUtf8 name) (Text.encodeUtf8 nick) >>= \case
      Nothing -> pure [ToxRefused (FoundingRefused founding)]
      Just g -> do
        let gid = groupIdOf g
        modifyIORef' (networkGroups network) (Set.insert g)
        modifyIORef' (networkJoined network) (Map.insert g 0)
        now <- currentTime network
        (GroupCreated gid NgcGroup name now :) <$> groupStanding tox g gid
  JoinPublicGroup gid nick password -> joinById gid nick password
  -- We can only invite online friends to a connected group.
  InviteToGroup gid cid -> case key cid of
    Nothing -> pure []
    Just pk -> do
      group <- activeGroup network gid
      invited <- case group of
        Just g -> Tox.groupInviteFriend tox g pk
        Nothing -> activeConference network gid >>= maybe (pure False) (Tox.conferenceInvite tox pk)
      -- Save the invite with the group.
      if invited
        then (InviteSent gid cid :) . concat <$> mapM (\g -> savedGroup tox g gid) group
        else pure [ToxRefused (InviteRefused gid cid)]
  SendPrivate gid i k kind message -> case memberPublicKey k of
    Nothing -> pure []
    Just pk -> activeGroup network gid >>= \case
      Nothing -> pure []
      Just g -> do
        sent <- mapM (Tox.groupSendPrivateMessage tox g pk kind) (parts message)
        case sequence sent of
          Right _ -> pure [GroupSent gid i Nothing]
          Left refusal -> [] <$ networkLog network ("Private message refused: " <> Text.pack (show refusal))
  -- Tox returns local moderation results directly without emitting an event.
  ModerateMember gid k permission -> case memberPublicKey k of
    Nothing -> pure []
    Just pk -> activeGroup network gid >>= \case
      Nothing -> pure []
      Just g -> do
        done <- case permission of
          Kick          -> Tox.groupKickPeer tox g pk
          MakeModerator -> Tox.groupSetRole tox g pk Tox.Moderator
          MakeUser      -> Tox.groupSetRole tox g pk Tox.User
          MakeObserver  -> Tox.groupSetRole tox g pk Tox.Observer
        now <- currentTime network
        case done of
          Left refusal -> pure [ToxRefused (ModerationRefused gid k refusal)]
          Right () -> (\standing -> GroupModerated gid now Nothing (Just k) (moderation permission)
                                     : [MemberLeft gid now k Tox.ExitKicked | permission == Kick] ++ standing)
                        <$> groupStanding tox g gid
  -- Send only changed settings (updates broadcast to all peers).
  SetGroupSettings gid wanted -> activeGroup network gid >>= \case
    Nothing -> pure []
    Just g -> Tox.groupSettings tox g >>= \case
      Nothing -> pure []
      Just now -> do
        let changes =
              [ Tox.groupSetPrivacy tox g (Tox.groupPrivate wanted) | Tox.groupPrivate wanted /= Tox.groupPrivate now ]
              ++ [ Tox.groupSetPassword tox g (Tox.groupPassword wanted) | Tox.groupPassword wanted /= Tox.groupPassword now ]
              ++ [ Tox.groupSetPeerLimit tox g (Tox.groupPeerLimit wanted) | Tox.groupPeerLimit wanted /= Tox.groupPeerLimit now ]
              ++ [ Tox.groupSetTopicLock tox g (Tox.groupTopicLock wanted) | Tox.groupTopicLock wanted /= Tox.groupTopicLock now ]
              ++ [ Tox.groupSetVoice tox g (Tox.groupVoice wanted) | Tox.groupVoice wanted /= Tox.groupVoice now ]
        taken <- and <$> sequence changes
        (++) [ToxRefused (SettingRefused gid) | not taken] <$> groupStanding tox g gid
  QuitGroup gid -> activeGroup network gid >>= \case
    Just g -> do
      modifyIORef' (networkGroups network) (Set.delete g)
      modifyIORef' (networkJoined network) (Map.delete g)
      modifyMVar_ (networkSaying network) (pure . filter (\(h, _, _, _, _) -> h /= g))
      modifyMVar_ (networkShares network) (pure . Map.delete g)
      modifyIORef' (networkAsked network) (Map.filterWithKey (\(h, _) _ -> h /= g))
      [] <$ Tox.groupLeave tox g ""
    Nothing -> activeConference network gid >>= \case
      Nothing -> pure []
      Just g -> do
        modifyIORef' (networkConferences network) (Set.delete g)
        [] <$ Tox.conferenceDelete tox g
  where
    av = networkAV network
    joinById gid@(GroupId chat) nick password =
      Tox.groupJoin tox (unhex chat) (Text.encodeUtf8 nick) (Text.encodeUtf8 password) >>= joining gid "Group"
    joining gid what = \case
      -- Save the group before it connects, because we may restart until then.
      Right g -> modifyIORef' (networkGroups network) (Set.insert g) >> savedGroup tox g gid
      Left refusal -> do
        networkLog network (what <> " refused: " <> Text.pack (show refusal))
        pure [GroupRefused gid Tox.JoinFailUnknown]
    both (range, asked) = (Just range, Just asked)
    -- Read the chunks of our file from this path.
    seeded (inf, path) = modifyIORef' (networkGroupFiles network) (Map.insert (Info.hash inf) (inf, Just path, Info.size inf))
    rates camera = BitRates audioRate (if camera then videoRate else 0)
    -- End refused calls immediately unless the friend already initiated a call
    -- invite.
    calling cid begin = case key cid of
      Nothing -> ended cid
      Just pk -> begin pk >>= \case
        Left AV.AlreadyInCall -> [] <$ networkLog network "Call refused: already in a call with this friend"
        Left refusal -> networkLog network ("Call refused: " <> Text.pack (show refusal)) >> ended cid
        Right () -> pure []
    ended cid = (\now -> [CallEnded cid now]) <$> currentTime network
    tox = networkTox network
    files = networkFiles network
    key = contactKey

savedGroup :: Tox.Tox -> Tox.ChatId -> GroupId -> IO [Event]
savedGroup tox g gid = maybe [] (pure . GroupSaved gid) <$> Tox.groupSave tox g

-- | Fetch our key and role, member roles, founder settings, topic permission,
-- and the saved group state.
groupStanding :: Tox.Tox -> Tox.ChatId -> GroupId -> IO [Event]
groupStanding tox g gid = do
  key <- fmap memberKeyOf <$> Tox.groupSelfPublicKey tox g
  self <- Tox.groupSelfRole tox g
  peers <- Tox.groupPeers tox g
  settings <- Tox.groupSettings tox g
  allowed <- Tox.groupMayTopic tox g
  (++) ([RolesKnown gid key self [(memberKeyOf (Tox.groupPeerKey p), Tox.groupPeerRole p) | p <- peers], TopicAllowed gid allowed]
        ++ [MemberStatus gid (memberKeyOf (Tox.groupPeerKey p)) st | p <- peers, Just st <- [userStatus (Tox.groupPeerStatus p)]]
        ++ [SettingsKnown gid s | Just s <- [settings]])
    <$> savedGroup tox g gid

userStatus :: Word8 -> Maybe Tox.UserStatus
userStatus n
  | n <= fromIntegral (fromEnum (maxBound :: Tox.UserStatus)) = Just (toEnum (fromIntegral n))
  | otherwise = Nothing

moderation :: MemberAction -> Tox.Moderation
moderation = \case
  Kick          -> Tox.ModKick
  MakeModerator -> Tox.ModModerator
  MakeUser      -> Tox.ModUser
  MakeObserver  -> Tox.ModObserver

savedConference :: Tox.Tox -> Tox.ConferenceId -> GroupId -> IO [Event]
savedConference tox g gid = maybe [] (pure . GroupSaved gid) <$> Tox.conferenceSave tox g

-- | Pull the next 10 ms of call audio, scheduled for @ahead@ ms from now.
pullAudio :: Network -> ContactId -> Int -> IO (Maybe AV.AudioFrame)
pullAudio network cid ahead = playing network cid $ \now -> Playout.pull now (AV.later ahead now)

-- | Return the call video frame due up to @ahead@ ms from now, if a new one is
-- ready.
dueVideo :: Network -> ContactId -> Int -> IO (Maybe Picture)
dueVideo network cid ahead = playing network cid $ \now -> Playout.pictureAt now (AV.later ahead now)

playing :: Network -> ContactId -> (AV.MediaTime -> Playout -> (Maybe (AV.MediaTime, a), Playout)) -> IO (Maybe a)
playing network cid step = case contactKey cid of
  Nothing -> pure Nothing
  Just pk -> AV.clock >>= \now -> modifyMVar (networkPlayouts network) $ \playouts ->
    pure $ case Map.lookup pk playouts of
      Nothing -> (playouts, Nothing)
      Just p  -> let (due, p') = step now p in (Map.insert pk p' playouts, snd <$> due)

sendAudio :: Network -> ContactId -> Int -> Int -> Pcm -> IO ()
sendAudio network cid rate channels pcm = forM_ (contactKey cid) $ \pk -> recorded <$> AV.clock >>= \captured ->
  void . Lanes.timed (networkLanes network) "Call audio out" $ AV.sendAudio (networkAV network) pk captured (AV.AudioFrame rate channels pcm)
  where
    -- Timestamp of the first sample (subtract frame duration from now).
    recorded = AV.later (negate (V.length pcm `div` channels * 1000 `div` rate))

sendVideo :: Network -> ContactId -> Picture -> IO ()
sendVideo network cid picture = forM_ (contactKey cid) $ \pk -> AV.clock >>= \captured ->
  void . Lanes.timed (networkLanes network) "Call video out" $ AV.sendVideo (networkAV network) pk captured picture

groupIdOf :: Tox.ChatId -> GroupId
groupIdOf = GroupId . hex . Tox.chatIdBytes

conferenceGroupId :: Tox.ConferenceId -> GroupId
conferenceGroupId = GroupId . hex . Tox.conferenceIdBytes

chatIdOf :: GroupId -> Maybe Tox.ChatId
chatIdOf (GroupId text) = let bs = unhex text in if BS.length bs == 32 then Just (Tox.ChatId bs) else Nothing

conferenceIdOf :: GroupId -> Maybe Tox.ConferenceId
conferenceIdOf (GroupId text) = let bs = unhex text in if BS.length bs == 32 then Just (Tox.ConferenceId bs) else Nothing

memberKeyOf :: PublicKey -> Text.Text
memberKeyOf = hex . Sodium.encode

memberPublicKey :: Text.Text -> Maybe PublicKey
memberPublicKey = publicKey . Text.encodeUtf8

contactKey :: ContactId -> Maybe PublicKey
contactKey (ContactId text) = publicKey (Text.encodeUtf8 text)

publicKey :: BS.ByteString -> Maybe PublicKey
publicKey = either (const Nothing) Sodium.decode . Base16.decode

contactId :: PublicKey -> ContactId
contactId = ContactId . hex . Sodium.encode

hex :: BS.ByteString -> Text.Text
hex = Text.toUpper . Text.decodeUtf8 . Base16.encode

utf8 :: BS.ByteString -> Text.Text
utf8 = Text.decodeUtf8Lenient
