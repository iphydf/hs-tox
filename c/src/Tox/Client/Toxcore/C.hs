{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
{-# LANGUAGE TypeApplications  #-}
-- | Tox backend using c-toxcore. A single thread owns the C instance and runs
-- queued operations between iterations because c-toxcore is not thread-safe.
module Tox.Client.Toxcore.C
  ( cToxcore
  , savedGroup
  , chatIdOf
  ) where

import           Control.Concurrent             (forkIO)
import           Control.Concurrent.MVar        (newEmptyMVar, putMVar,
                                                 takeMVar, tryPutMVar)
import           Control.Concurrent.STM         (STM, TMVar, TQueue, TVar,
                                                 atomically, check, flushTQueue,
                                                 newEmptyTMVarIO, newTQueueIO,
                                                 newTVarIO, orElse, putTMVar,
                                                 readTMVar, readTQueue,
                                                 readTVar, readTVarIO,
                                                 tryReadTMVar, writeTQueue,
                                                 writeTVar)
import           Control.Exception              (SomeException, finally,
                                                 throwIO, toException, try)
import           Control.Monad                  (forM_, void)
import qualified Crypto.Saltine.Class           as Sodium
import qualified Crypto.Saltine.Core.Hash       as Hash
import           Data.Bifunctor                 (bimap, first)
import qualified Data.Binary                    as Binary
import           Data.Bits                      (shiftL, shiftR)
import qualified Data.ByteString                as BS
import qualified Data.ByteString.Lazy           as LBS
import           Data.Either                    (isRight)
import           Data.IORef                     (IORef, modifyIORef', newIORef,
                                                 readIORef, writeIORef)
import           Data.List                      (find)
import qualified Data.Map.Strict                as Map
import           Data.Maybe                     (catMaybes, fromMaybe)
import qualified Data.Text                      as Text
import           Data.Word                      (Word32, Word64, Word8)
import           GHC.Clock                      (getMonotonicTime)
import qualified Network.Tox.C.Conference       as C
import qualified Network.Tox.C.Events           as C
import qualified Network.Tox.C.File             as C
import qualified Network.Tox.C.Friend           as C
import qualified Network.Tox.C.Group            as C
import qualified Network.Tox.C.Lifecycle        as C
import qualified Network.Tox.C.Machine          as C
import           Network.Tox.C.Marshal          (FixedBytes (..), fromBytes)
import qualified Network.Tox.C.Options          as C
import qualified Network.Tox.C.Tox              as C
import qualified Network.Tox.C.Types            as C
import           System.Timeout                 (timeout)
import qualified Tox.Application.Tox            as Hs
import           Tox.Client.Toxcore
import           Tox.Client.Toxcore.Saved
import qualified Tox.Core.Log                   as Log
import qualified Tox.Core.Time                  as Time
import qualified Tox.Network.Core.HostAddress   as Host
import           Tox.Network.Core.NodeInfo      (NodeInfo (NodeInfo))
import           Tox.Network.Core.PortNumber    (PortNumber (..))
import           Tox.Network.Core.SocketAddress (SocketAddress (..))
import           Tox.Network.Core.TransportProtocol (TransportProtocol (UDP))
import qualified Tox.Persistence.Conferences    as PC

cToxcore :: Engine
cToxcore = Engine CToxcore start (Just machine)

-- | Action executed on the C-instance thread. Receives 'Nothing' after
-- shutdown.
type Job = Maybe C.Tox -> IO ()

data Loop = Loop
  { loopJobs   :: TQueue Job
  , loopEvents :: TQueue Event
  , loopStop   :: TVar Bool
  , loopEnded  :: TMVar ()
  , loopPeers  :: IORef Peers
    -- ^ Use exclusively from the owning thread.
  }

-- | Track group and conference keys and peers locally because c-toxcore uses
-- numeric IDs and cannot list group peers.
data Peers = Peers
  { peersGroups      :: Map.Map C.GroupNumber ChatId
  , peersActive      :: Map.Map C.GroupNumber (Map.Map C.GroupPeerNumber PublicKey)
  , peersSeen        :: Map.Map C.GroupNumber (Map.Map C.GroupPeerNumber PublicKey)
  , peersConferences :: Map.Map C.ConferenceNumber ConferenceId
  }

emptyPeers :: Peers
emptyPeers = Peers Map.empty Map.empty Map.empty Map.empty

start :: Options -> [(GroupKind, BS.ByteString)] -> IO (Either StartError Tox)
start options kept = fmap snd <$> launch
  (\cOptions -> C.withToxLogging cOptions (logged (optLogger options)))
  (\loop -> running loop (optLogger options)) options kept

-- | Create a C instance with the first function, and run it with the second on
-- the thread that owns it.
launch :: (C.Options -> (C.Tox -> IO ()) -> IO (Either C.ErrNew ())) -> (Loop -> C.Tox -> IO ())
       -> Options -> [(GroupKind, BS.ByteString)] -> IO (Either StartError (Loop, Tox))
launch create serve options kept = C.defaultOptions >>= \case
  Left _ -> pure (Left NoMemory)
  Right defaults -> either (pure . Left) begin (configured defaults <$> traverse proxied (optProxy options))
  where
    configured defaults proxy = loaded defaults
      { C.ipv6Enabled = optIpv6Enabled options
      , C.udpEnabled = optUdpEnabled options
      , C.localDiscoveryEnabled = optLocalDiscovery options
      , C.proxyType = maybe C.OptionsProxyTypeNone fst proxy
      , C.proxyHost = maybe "" (proxyHost . snd) proxy
      , C.proxyPort = C.Port (maybe 0 (proxyPort . snd) proxy)
      , C.startPort = C.Port (fst (optUdpPorts options))
      , C.endPort = C.Port (snd (optUdpPorts options))
      , C.tcpPort = C.Port (fromMaybe 0 (optTcpPort options))
      , C.experimentalGroupsPersistence = True
      }
    proxied p = case proxyType p of
      HttpProxy    -> Right (C.OptionsProxyTypeHttp, p)
      Socks5Proxy  -> Right (C.OptionsProxyTypeSocks5, p)
      GatewayProxy -> Left BadProxy
    loaded o = case optSaveData options of
      NoSaveData   -> o { C.savedataType = C.OptionsSavedataTypeNone }
      ToxSave save -> o { C.savedataType = C.OptionsSavedataTypeToxSave, C.savedata = save }
      SecretKey sk -> o { C.savedataType = C.OptionsSavedataTypeToxSave, C.savedata = toxSave sk kept }
    begin cOptions = do
      loop <- Loop <$> newTQueueIO <*> newTQueueIO <*> newTVarIO False <*> newEmptyTMVarIO <*> newIORef emptyPeers
      started <- newEmptyMVar
      void . forkIO $ do
        result <- try @SomeException (create cOptions (\tox -> do
          keys <- (,) <$> C.toxSelfGetPublicKey tox <*> C.toxSelfGetSecretKey tox
          loadKnown tox (loopPeers loop)
          putMVar started (Right (Right keys))
          serve loop tox))
          `finally` (atomically (putTMVar (loopEnded loop) () >> flushTQueue (loopJobs loop)) >>= mapM_ ($ Nothing))
        let failed e = optLogger options Log.LevelError ("Tox stopped: " <> Text.pack (show e)) >> void (tryPutMVar started (Left e))
        either failed (either (void . tryPutMVar started . Right . Left . refused) pure) result
      takeMVar started >>= either throwIO (\case
        Left err -> pure (Left err)
        Right (pk, sk) -> pure . maybe (Left BadSaveData) (Right . (,) loop . instance' loop) $
          (,) <$> fromC pk <*> Sodium.decode (toBytes sk))
    refused = \case
      C.ErrNewPortAlloc     -> PortInUse
      C.ErrNewProxyBadType  -> BadProxy
      C.ErrNewProxyBadHost  -> BadProxy
      C.ErrNewProxyBadPort  -> BadProxy
      C.ErrNewProxyNotFound -> BadProxy
      C.ErrNewLoadEncrypted -> BadSaveData
      C.ErrNewLoadBadFormat -> BadSaveData
      C.ErrNewMalloc        -> NoMemory
      C.ErrNewNull          -> NoMemory

logged :: (Log.LogLevel -> Text.Text -> IO ()) -> C.LogCallback
logged logger level file line function message =
  logger (levelOf level) (Text.pack (file <> ":" <> show line <> " " <> function <> ": " <> message))
  where
    levelOf = \case
      C.LogLevelTrace   -> Log.LevelDebug
      C.LogLevelDebug   -> Log.LevelDebug
      C.LogLevelInfo    -> Log.LevelInfo
      C.LogLevelWarning -> Log.LevelWarn
      C.LogLevelError   -> Log.LevelError

-- | Iterate when c-toxcore is due and run queued jobs in between. If decoding
-- an event batch fails, we log and drop that batch instead of stopping Tox.
running :: Loop -> (Log.LogLevel -> Text.Text -> IO ()) -> C.Tox -> IO ()
running loop logger tox = go =<< due
  where
    due = (+) <$> getMonotonicTime <*> ((/ 1000) . fromIntegral <$> C.toxIterationInterval tox)
    -- Run due iterations before jobs to prevent job streams from starving Tox.
    go deadline = getMonotonicTime >>= \now -> if now >= deadline
      then iterateTox loop logger tox >> (go =<< due)
      else do
        -- The timeout can fire just after the transaction dequeues a job, so
        -- keep the result inside the transaction instead of relying on
        -- 'timeout' returning it.
        taken <- newTVarIO Nothing
        _ <- timeout (ceiling ((deadline - now) * 1000000)) (atomically (nextJob loop >>= writeTVar taken . Just))
        readTVarIO taken >>= \case
          Nothing         -> go deadline
          Just Nothing    -> pure ()
          Just (Just job) -> job (Just tox) >> go deadline

-- | The next job, or 'Nothing' once we should stop.
nextJob :: Loop -> STM (Maybe Job)
nextJob loop = (Nothing <$ (readTVar (loopStop loop) >>= check)) `orElse` (Just <$> readTQueue (loopJobs loop))

iterateTox :: Loop -> (Log.LogLevel -> Text.Text -> IO ()) -> C.Tox -> IO ()
iterateTox loop logger tox = try @SomeException (C.toxEventsIterate tox >>= mapM_ (\events ->
  mapM (translate tox (loopPeers loop)) events >>= atomically . mapM_ (writeTQueue (loopEvents loop)) . concat))
  >>= either (logger Log.LevelError . ("Events lost: " <>) . Text.pack . show) pure

-- | Start without sockets or a clock. The machine and the test number streams
-- differently, so we need to map between the two.
machine :: Options -> [(GroupKind, BS.ByteString)] -> Wires -> IO (Either StartError Machine)
machine options kept wires = do
  started <- wireNow wires
  due <- newIORef started
  created <- newEmptyMVar
  drawn <- newIORef (0 :: Int)
  streams <- newIORef Map.empty
  let millis = (`div` 1000) . Time.timestampToMicroseconds
      wired stream act = readIORef streams >>= mapM_ act . Map.keys . Map.filter (== stream)
      callbacks = C.MachineCallbacks
        { C.machineRandom = \size -> do
            n <- readIORef drawn
            modifyIORef' drawn (+ 1)
            let block i = Hash.hash (BS.pack (map (fromIntegral . fromEnum) (show (optSeed options, n, i :: Int))))
            pure (BS.take size (BS.concat (map block [0 .. size `div` 64])))
        , C.machineSend = \ip port packet -> wireSend wires (addressOf ip port) packet
        , C.machineOpen = \stream ip port -> do
            number <- wireOpen wires (addressOf ip port)
            modifyIORef' streams (Map.insert number stream)
        , C.machineWrite = \stream bytes -> wired stream (\number -> wireWrite wires number bytes)
        , C.machineClose = \stream -> wired stream $ \number -> do
            modifyIORef' streams (Map.delete number)
            wireShut wires number
        }
      create cOptions act = C.withToxMachine callbacks (millis started) cOptions (logged (optLogger options)) $ \m tox ->
        putMVar created m >> act tox
      serve loop tox = atomically (nextJob loop) >>= mapM_ (\job -> job (Just tox) >> serve loop tox)
  launch create serve options kept >>= \case
    Left err -> pure (Left err)
    Right (loop, tox) -> do
      m <- takeMVar created
      key <- call loop C.toxSelfGetDhtId >>= maybe (fail "invalid DHT key") pure . fromC
      -- Tests don't lock their network. Wait until the packet has left.
      let settled = call loop (const (pure ()))
      pure . Right $ Machine
        { machineTox = tox
            { friendQueueLosslessPacket = \friend packet -> friendQueueLosslessPacket tox friend packet >> settled
            , friendQueueLossyPacket = \friend packet -> friendQueueLossyPacket tox friend packet >> settled
            }
        , machineNode = NodeInfo UDP (wireAddress wires) key
        , machineDeliver = \packets -> call loop $ \_ ->
            forM_ packets $ \(SocketAddress host (PortNumber port), packet) ->
              forM_ (ipOf host) $ \ip -> C.toxMachineReceive m ip (C.Port port) packet
        , machineStream = \number flow -> call loop $ \_ -> do
            known <- Map.lookup number <$> readIORef streams
            case (flow, known) of
              (Accepted, _)              -> C.toxMachineAccept m >>= modifyIORef' streams . Map.insert number
              (Arrived bytes, Just stream) -> C.toxMachineRead m stream bytes
              (Shut, Just stream)        -> modifyIORef' streams (Map.delete number) >> C.toxMachineClosed m stream
              _                          -> pure ()
        , machineTick = call loop $ \t -> do
            now <- wireNow wires
            C.toxMachineSetTime m (millis now)
            iterateTox loop (optLogger options) t
            wait <- C.toxIterationInterval t
            writeIORef due (Time.addTime now (Time.milliseconds (fromIntegral wait)))
        , machineDue = Just <$> readIORef due
        , machineEvents = atomically (flushTQueue (loopEvents loop))
        }
  where
    mapped = BS.replicate 10 0 <> BS.pack [0xff, 0xff]
    ipOf = \case
      Host.IPv4 a -> let (b1, b2, b3, b4) = Host.hostAddressToTuple a in fromBytes (mapped <> BS.pack [b1, b2, b3, b4])
      Host.IPv6 a -> fromBytes (LBS.toStrict (Binary.encode a))
    addressOf ip (C.Port port) = SocketAddress host (PortNumber port)
      where
        host = case BS.unpack <$> BS.stripPrefix mapped (toBytes ip) of
          Just [b1, b2, b3, b4] -> Host.IPv4 (Host.tupleToHostAddress (b1, b2, b3, b4))
          _                     -> Host.IPv6 (Binary.decode (LBS.fromStrict (toBytes ip)))

-- | Run a job on the owning thread and wait for it.
call :: Loop -> (C.Tox -> IO a) -> IO a
call loop f = do
  answer <- newEmptyMVar
  queued <- atomically $ tryReadTMVar (loopEnded loop) >>= \case
    Just () -> pure False
    Nothing -> True <$ writeTQueue (loopJobs loop) (\case
      Just tox -> try (f tox) >>= putMVar answer
      Nothing  -> putMVar answer (Left (toException ToxStopped)))
  if queued then takeMVar answer >>= either throwIO pure else throwIO ToxStopped

-- | Run a job on the owning thread without waiting.
cast :: Loop -> (C.Tox -> IO ()) -> IO ()
cast loop f = atomically $ tryReadTMVar (loopEnded loop) >>= \case
  Just () -> pure ()
  Nothing -> writeTQueue (loopJobs loop) (mapM_ (void . try @SomeException . f))

instance' :: Loop -> (PublicKey, SecretKey) -> Tox
instance' loop (pk, sk) = Tox
  { kill = atomically (writeTVar (loopStop loop) True) >> atomically (readTMVar (loopEnded loop))
  , nextEvent = atomically ((Just <$> readTQueue (loopEvents loop)) `orElse` (Nothing <$ readTMVar (loopEnded loop)))
      >>= maybe (throwIO ToxStopped) pure
  , bootstrap = \n -> ask $ \t -> void (atNode (C.toxBootstrap t) n)
  , addTcpRelay = \n -> ask $ \t -> void (atNode (C.toxAddTcpRelay t) n)
  , selfConnectionStatus = ask (fmap connection . C.toxSelfGetConnectionStatus)
  , selfPublicKey = pk
  , selfSecretKey = pure sk
  , selfAddress = ask (fmap toBytes . C.toxSelfGetAddress)
  , selfGetNospam = ask C.toxSelfGetNospam
  , selfSetNospam = \n -> ask (`C.toxSelfSetNospam` n)
  , selfSetName = \name -> ask $ \t -> isRight <$> C.toxSelfSetName t name
  , selfSetStatusMessage = \message -> ask $ \t -> isRight <$> C.toxSelfSetStatusMessage t message
  , selfSetStatus = \status -> ask $ \t -> C.toxSelfSetStatus t (userStatusC status)
  , friendAdd = \address message -> case Hs.parseAddress address of
      Nothing -> pure (Left Nothing)
      Just (friend, _) -> maybe (pure (Left Nothing)) (\a -> ask $ \t -> bimap added (const friend) <$> C.toxFriendAdd t (Just a) message)
        (fromBytes address)
  , friendAddNoRequest = \friend -> ask $ \t -> bimap noRequest (const ()) <$> C.toxFriendAddNorequest t (cKey friend)
  , friendDelete = \friend -> ask $ \t -> friendly t friend False (fmap isRight . C.toxFriendDelete t)
  , friendSendMessage = \friend kind message -> ask $ \t -> friendly t friend (Left SendFriendNotFound) $ \f ->
      bimap sendError (\(C.FriendMessageId i) -> i) <$> C.toxFriendSendMessage t f (messageTypeC kind) message
  , friendSetTyping = \friend typing -> ask $ \t -> friendly t friend False (\f -> isRight <$> C.toxSelfSetTyping t f typing)
  , friendSendLosslessPacket = \friend packet -> ask $ \t -> friendly t friend (Left CustomFriendNotFound) $ \f ->
      first packetError <$> C.toxFriendSendLosslessPacket t f packet
  , friendQueueLosslessPacket = \friend packet -> tell $ \t -> friendly t friend () (void . flip (C.toxFriendSendLosslessPacket t) packet)
  , friendQueueLossyPacket = \friend packet -> tell $ \t -> friendly t friend () (void . flip (C.toxFriendSendLossyPacket t) packet)
  , fileSend = \friend kind size fileId name -> ask $ \t -> friendly t friend (Left FileFriendNotFound) $ \f ->
      bimap fileSendError (\(C.FileNumber n) -> fromIntegral n) <$> C.toxFileSend t f (C.FileKind kind) size (fromBytes =<< fileId) name
  , fileControl = \friend ref control -> ask $ \t -> friendly t friend (Left FileFriendNotFound) $ \f ->
      withFile ref $ \fn -> first fileControlError <$> C.toxFileControl t f fn (fileControlC control)
  , fileSeek = \friend n position -> ask $ \t -> friendly t friend (Left FileFriendNotFound) $ \f ->
      withFile (Incoming n) $ \fn -> first fileSeekError <$> C.toxFileSeek t f fn position
  , fileSendChunk = \friend n position bytes -> ask $ \t -> friendly t friend (Left FileFriendNotFound) $ \f ->
      withFile (Outgoing n) $ \fn -> first fileChunkError <$> C.toxFileSendChunk t f fn position bytes
  , conferenceNew = ask $ \t -> C.toxConferenceNew t >>= either (const (pure Nothing)) (rememberConf t (loopPeers loop))
  , conferenceInvite = \friend cid -> ask $ \t -> friendly t friend False (\f -> withConf t cid False (fmap isRight . C.toxConferenceInvite t f))
  , conferenceJoin = \friend cookie -> ask $ \t -> friendly t friend (Left JoinFriendNotConnected) $ \f ->
      C.toxConferenceJoin t f cookie >>= \case
        Left err -> pure (Left (joinError err))
        Right c  -> maybe (Left JoinBadCookie) Right <$> rememberConf t (loopPeers loop) c
  , conferenceDelete = \cid -> ask $ \t -> withConf t cid False $ \c -> do
      deleted <- isRight <$> C.toxConferenceDelete t c
      deleted <$ if deleted then forgetConf (loopPeers loop) c else pure ()
  , conferenceSendMessage = \cid kind message -> ask $ \t -> withConf t cid False $ \c ->
      isRight <$> C.toxConferenceSendMessage t c (messageTypeC kind) message
  , conferenceSetTitle = \cid title -> ask $ \t -> withConf t cid False $ \c -> isRight <$> C.toxConferenceSetTitle t c title
  , conferenceTitle = \cid -> ask $ \t -> withConf t cid Nothing $ \c -> hush <$> C.toxConferenceGetTitle t c
  , conferencePeers = \cid -> ask $ \t -> withConf t cid [] $ \c -> C.toxConferencePeerCount t c >>= \case
      Left _ -> pure []
      Right count -> catMaybes <$> mapM (conferencePeer t c) (takeWhile (< count) [0 ..])
  , conferenceSave = \cid -> ask $ \t -> withConf t cid Nothing $ \c -> C.toxConferenceGetId t c >>= \case
      Nothing -> pure Nothing
      Just raw -> savedConference (toBytes raw) <$> C.toxGetSavedata t
  , conferenceRestore = \saved -> ask $ \t -> case decoded saved of
      Nothing -> pure Nothing
      Just c -> C.toxConferenceById t (cKey (PC.conferenceId c)) >>= either (const (pure Nothing)) (rememberConf t (loopPeers loop))
  , groupNew = \private name nick -> ask $ \t ->
      C.toxGroupNew t (privacyC private) name nick >>= either (const (pure Nothing)) (rememberGroup t (loopPeers loop) True)
  , groupInviteFriend = \chat friend -> ask $ \t -> friendly t friend False (\f -> withGroup t chat False (\g -> isRight <$> C.toxGroupInviteFriend t g f))
  -- c-toxcore connects again to a group that we already have.
  , groupJoin = \chatId nick password -> ask $ \t -> case fromBytes chatId of
      Nothing -> pure (Left AcceptBadInvite)
      Just chat -> C.toxGroupJoin t (Just chat) nick password >>= \case
        Left err -> pure (Left (groupJoinError err))
        Right g  -> maybe (Left AcceptFailed) Right <$> rememberGroup t (loopPeers loop) True g
  , groupInviteAccept = \friend invite nick password -> ask $ \t -> unlessJoined t (BS.take chatIdSize invite) $
      friendly t friend (Left AcceptFailed) $ \f -> C.toxGroupInviteAccept t f invite nick password >>= \case
        Left err -> pure (Left (acceptError err))
        Right g  -> maybe (Left AcceptFailed) Right <$> rememberGroup t (loopPeers loop) True g
  , groupSendMessage = \chat kind message -> ask $ \t -> withGroup t chat (Left GroupSendNoGroup) $ \g ->
      bimap groupSendError (\(C.GroupMessageId i) -> i) <$> C.toxGroupSendMessage t g (messageTypeC kind) message
  , groupSendPrivateMessage = \chat peer kind message -> ask $ \t ->
      withGroupPeer t (loopPeers loop) chat peer (Left GroupSendNoGroup) (Left GroupSendNoPeer) $ \g n ->
        bimap privateSendError (\(C.GroupMessageId i) -> i) <$> C.toxGroupSendPrivateMessage t g n (messageTypeC kind) message
  , groupSendCustomPacket = \chat lossless packet -> ask $ \t -> withGroup t chat (Left GroupSendNoGroup) $ \g ->
      first customSendError <$> C.toxGroupSendCustomPacket t g lossless packet
  , groupSendCustomPrivatePacket = \chat peer lossless packet -> ask $ \t ->
      withGroupPeer t (loopPeers loop) chat peer (Left GroupSendNoGroup) (Left GroupSendNoPeer) $ \g n ->
        first customPrivateSendError <$> C.toxGroupSendCustomPrivatePacket t g n lossless packet
  , groupSetTopic = \chat topic -> ask $ \t -> withGroup t chat False $ \g -> isRight <$> C.toxGroupSetTopic t g topic
  , groupMayTopic = \chat -> ask $ \t -> withGroup t chat False $ \g -> do
      role <- C.toxGroupSelfGetRole t g
      lock <- C.toxGroupGetTopicLock t g
      pure . fromMaybe False $ mayTopic . (== C.GroupTopicLockEnabled) <$> hush lock <*> (roleOf <$> hush role)
  , groupSelfRole = \chat -> ask $ \t -> withGroup t chat Nothing $ \g -> hush . fmap roleOf <$> C.toxGroupSelfGetRole t g
  , groupSelfPublicKey = \chat -> ask $ \t -> withGroup t chat Nothing $ \g -> (fromC =<<) . hush <$> C.toxGroupSelfGetPublicKey t g
  , groupPeerCanSpeak = \chat peer -> ask $ \t ->
      withGroupPeer t (loopPeers loop) chat peer False False $ \g n -> do
        role <- C.toxGroupPeerGetRole t g n
        voice <- C.toxGroupGetVoiceState t g
        pure . fromMaybe False $ canSpeak . voiceOf <$> hush voice <*> (roleOf <$> hush role)
  , groupSettings = \chat -> ask $ \t -> withGroup t chat Nothing $ \g -> do
      private <- C.toxGroupGetPrivacyState t g
      password <- C.toxGroupGetPassword t g
      limit <- C.toxGroupGetPeerLimit t g
      lock <- C.toxGroupGetTopicLock t g
      voice <- C.toxGroupGetVoiceState t g
      pure . hush $ GroupSettings <$> fmap (== C.GroupPrivacyStatePrivate) private <*> password <*> limit
        <*> fmap (== C.GroupTopicLockEnabled) lock <*> fmap voiceOf voice
  , groupTopic = \chat -> ask $ \t -> withGroup t chat Nothing $ \g -> hush <$> C.toxGroupGetTopic t g
  , groupName = \chat -> ask $ \t -> withGroup t chat Nothing $ \g -> hush <$> C.toxGroupGetName t g
  , groupSetNick = \chat nick -> ask $ \t -> withGroup t chat False $ \g -> isRight <$> C.toxGroupSelfSetName t g nick
  , groupSetStatus = \chat status -> ask $ \t -> withGroup t chat False $ \g -> isRight <$> C.toxGroupSelfSetStatus t g (userStatusC status)
  , groupPeers = \chat -> ask $ \t -> withGroup t chat [] $ \g -> do
      known <- Map.findWithDefault Map.empty g . peersActive <$> readIORef (loopPeers loop)
      catMaybes <$> mapM (uncurry (groupPeer t g)) (Map.toList known)
  , groupLeave = \chat part -> ask $ \t -> withGroup t chat False $ \g -> do
      forgetGroup (loopPeers loop) g
      isRight <$> C.toxGroupLeave t g part
  , groupSave = \chat -> ask $ \t -> withGroup t chat Nothing $ \g -> C.toxGroupGetChatId t g >>= \case
      Left _ -> pure Nothing
      Right raw -> savedGroup (toBytes raw) <$> C.toxGetSavedata t
  , groupRestore = \saved -> ask $ \t -> case savedChatId saved >>= fromBytes of
      Just chat -> C.toxGroupById t chat >>= either (const (pure Nothing)) (rememberGroup t (loopPeers loop) False)
      Nothing -> pure Nothing
  , groupKickPeer = \chat peer -> ask $ \t ->
      withGroupPeer t (loopPeers loop) chat peer (Left ModNoGroup) (Left ModNoPeer) $ \g n ->
        first kickError <$> C.toxGroupKickPeer t g n
  , groupSetRole = \chat peer role -> ask $ \t ->
      withGroupPeer t (loopPeers loop) chat peer (Left ModNoGroup) (Left ModNoPeer) $ \g n ->
        first roleError <$> C.toxGroupSetRole t g n (roleC role)
  , groupSetPassword = \chat password -> ask $ \t -> withGroup t chat False $ \g -> isRight <$> C.toxGroupSetPassword t g password
  , groupSetPeerLimit = \chat limit -> ask $ \t -> withGroup t chat False $ \g -> isRight <$> C.toxGroupSetPeerLimit t g limit
  , groupSetPrivacy = \chat private -> ask $ \t -> withGroup t chat False $ \g -> isRight <$> C.toxGroupSetPrivacyState t g (privacyC private)
  , groupSetTopicLock = \chat locked -> ask $ \t -> withGroup t chat False $ \g ->
      isRight <$> C.toxGroupSetTopicLock t g (if locked then C.GroupTopicLockEnabled else C.GroupTopicLockDisabled)
  , groupSetVoice = \chat voice -> ask $ \t -> withGroup t chat False $ \g -> isRight <$> C.toxGroupSetVoiceState t g (voiceC voice)
  -- c-toxcore doesn't expose these metrics.
  , sizes = pure []
  , timings = pure Map.empty
  , traffic = pure []
  }
  where
    ask :: (C.Tox -> IO a) -> IO a
    ask = call loop
    tell = cast loop
    withFile ref f = maybe (pure (Left FileNotFound)) f (fileNumber ref)

-- | Populate group and conference IDs restored from savedata at startup.
loadKnown :: C.Tox -> IORef Peers -> IO ()
loadKnown tox peers = do
  C.toxGroupGetGroupList tox >>= mapM_ (rememberGroup tox peers False)
  C.toxConferenceGetChatlist tox >>= mapM_ (rememberConf tox peers)

rememberGroup :: C.Tox -> IORef Peers -> Bool -> C.GroupNumber -> IO (Maybe ChatId)
rememberGroup tox peers reset g = C.toxGroupGetChatId tox g >>= \case
  Left _ -> pure Nothing
  Right raw -> do
    let chat = ChatId (toBytes raw)
    modifyIORef' peers $ \p -> p
      { peersGroups = Map.insert g chat (peersGroups p)
      , peersActive = if reset then Map.delete g (peersActive p) else peersActive p
      , peersSeen = if reset then Map.delete g (peersSeen p) else peersSeen p
      }
    pure (Just chat)

forgetGroup :: IORef Peers -> C.GroupNumber -> IO ()
forgetGroup peers g = modifyIORef' peers $ \p -> p
  { peersGroups = Map.delete g (peersGroups p)
  , peersActive = Map.delete g (peersActive p)
  , peersSeen = Map.delete g (peersSeen p)
  }

rememberConf :: C.Tox -> IORef Peers -> C.ConferenceNumber -> IO (Maybe ConferenceId)
rememberConf tox peers c = C.toxConferenceGetId tox c >>= \case
  Nothing -> pure Nothing
  Just raw -> do
    let cid = ConferenceId (toBytes raw)
    modifyIORef' peers $ \p -> p { peersConferences = Map.insert c cid (peersConferences p) }
    pure (Just cid)

forgetConf :: IORef Peers -> C.ConferenceNumber -> IO ()
forgetConf peers c = modifyIORef' peers $ \p -> p { peersConferences = Map.delete c (peersConferences p) }

withGroup :: C.Tox -> ChatId -> a -> (C.GroupNumber -> IO a) -> IO a
withGroup tox chat none f = case fromBytes (chatIdBytes chat) of
  Nothing  -> pure none
  Just raw -> C.toxGroupById tox raw >>= either (const (pure none)) f

withGroupPeer :: C.Tox -> IORef Peers -> ChatId -> PublicKey -> a -> a -> (C.GroupNumber -> C.GroupPeerNumber -> IO a) -> IO a
withGroupPeer tox peers chat pk noneGroup nonePeer f = withGroup tox chat noneGroup $ \g -> do
  active <- Map.findWithDefault Map.empty g . peersActive <$> readIORef peers
  maybe (pure nonePeer) (f g . fst) (find ((== pk) . snd) (Map.toList active))

withConf :: C.Tox -> ConferenceId -> a -> (C.ConferenceNumber -> IO a) -> IO a
withConf tox cid none f = case fromBytes (conferenceIdBytes cid) of
  Nothing  -> pure none
  Just raw -> C.toxConferenceById tox raw >>= either (const (pure none)) f

-- | Translate an event to the key-based 'Event' form.
translate :: C.Tox -> IORef Peers -> C.Event -> IO [Event]
translate t peers = \case
  C.SelfConnectionStatus e -> pure [SelfConnectionChanged (connection (C.selfConnectionStatus e))]
  C.FriendRequest e -> pure [FriendRequest pk (C.friendRequestMessage e) | Just pk <- [fromC (C.friendRequestPublicKey e)]]
  C.FriendConnectionStatus e ->
    friend (C.friendConnectionStatusFriendNumber e) (`FriendConnectionChanged` connection (C.friendConnectionStatus e))
  C.FriendLossyPacket e -> friend (C.friendLossyPacketFriendNumber e) (`FriendLossyPacket` C.friendLossyPacketData e)
  C.FriendLosslessPacket e -> friend (C.friendLosslessPacketFriendNumber e) (`FriendLosslessPacket` C.friendLosslessPacketData e)
  C.FriendName e -> friend (C.friendNameFriendNumber e) (`FriendName` C.friendName e)
  C.FriendStatus e -> friend (C.friendStatusFriendNumber e) (`FriendStatus` userStatusOf (C.friendStatus e))
  C.FriendStatusMessage e -> friend (C.friendStatusMessageFriendNumber e) (`FriendStatusMessage` C.friendStatusMessage e)
  C.FriendMessage e -> friend (C.friendMessageFriendNumber e) $ \pk ->
    FriendMessage pk (messageTypeOf (C.friendMessageType e)) (C.friendMessage e)
  C.FriendReadReceipt e -> friend (C.friendReadReceiptFriendNumber e) $ \pk ->
    let C.FriendMessageId i = C.friendReadReceiptMessageId e in FriendReadReceipt pk i
  C.FriendTyping e -> friend (C.friendTypingFriendNumber e) (`FriendTyping` C.friendTyping e)
  C.FileChunkRequest e -> friend (C.fileChunkRequestFriendNumber e) $ \pk ->
    FileChunkRequest pk (fileIndex (C.fileChunkRequestFileNumber e)) (C.fileChunkRequestPosition e) (C.fileChunkRequestLength e)
  -- Fetch the file ID separately (not in FileRecv).
  C.FileRecv e -> do
    fileId <- either (const BS.empty) toBytes <$> C.toxFileGetFileId t (C.fileRecvFriendNumber e) (C.fileRecvFileNumber e)
    friend (C.fileRecvFriendNumber e) $ \pk -> FileReceive pk (fileIndex (C.fileRecvFileNumber e)) (fileKind (C.fileRecvKind e))
      (C.fileRecvFileSize e) fileId (C.fileRecvFilename e)
  C.FileRecvChunk e -> friend (C.fileRecvChunkFriendNumber e) $ \pk ->
    FileReceiveChunk pk (fileIndex (C.fileRecvChunkFileNumber e)) (C.fileRecvChunkPosition e) (C.fileRecvChunkData e)
  C.FileRecvControl e -> friend (C.fileRecvControlFriendNumber e) $ \pk ->
    FileControlChanged pk (fileRef (C.fileRecvControlFileNumber e)) (fileControlOf (C.fileRecvControl e))
  C.ConferenceInvite e -> friend (C.conferenceInviteFriendNumber e) $ \pk ->
    ConferenceInvite pk (fromIntegral (fromEnum (C.conferenceInviteType e))) (C.conferenceInviteCookie e)
  C.ConferenceConnected e -> inConf (C.conferenceConnectedConferenceNumber e) (pure . pure . ConferenceConnected)
  C.ConferencePeerListChanged e ->
    inConf (C.conferencePeerListChangedConferenceNumber e) (pure . pure . ConferencePeerListChanged)
  -- Use the key from the event. The peer number can belong to somebody else by
  -- now.
  C.ConferencePeerName e -> inConf (C.conferencePeerNameConferenceNumber e) $ \cid ->
    pure [ConferencePeerName cid pk (C.conferencePeerName e) | Just pk <- [fromC (C.conferencePeerNamePeerPublicKey e)]]
  -- The initial title received while joining has no peer.
  C.ConferenceTitle e -> inConf (C.conferenceTitleConferenceNumber e) $ \cid -> do
    let setter = if C.conferenceTitlePeerNumber e == C.ConferencePeerNumber maxBound
          then Nothing
          else fromC (C.conferenceTitlePeerPublicKey e)
    pure [ConferenceTitle cid setter (C.conferenceTitle e)]
  C.ConferenceMessage e -> inConf (C.conferenceMessageConferenceNumber e) $ \cid -> do
    -- Ignore our own messages because conferences echo them back.
    let from = C.conferenceMessagePeerPublicKey e
    self <- C.toxSelfGetPublicKey t
    pure [ ConferenceMessage cid pk (messageTypeOf (C.conferenceMessageType e)) (C.conferenceMessage e)
         | from /= self, Just pk <- [fromC from] ]
  C.GroupPeerName e -> inGroupPeer (C.groupPeerNameGroupNumber e) (C.groupPeerNamePeerNumber e) $ \chat pk ->
    GroupPeerName chat pk (C.groupPeerName e)
  C.GroupPeerStatus e -> inGroupPeer (C.groupPeerStatusGroupNumber e) (C.groupPeerStatusPeerNumber e) $ \chat pk ->
    GroupPeerStatus chat pk (fromIntegral (fromEnum (C.groupPeerStatus e)))
  C.GroupTopic e -> do
    let g = C.groupTopicGroupNumber e
    inGroup g $ \chat -> resolveGroupPeer g (C.groupTopicPeerNumber e) >>= \case
      Nothing -> pure []
      Just by -> pure [GroupTopic chat by (C.groupTopic e)]
  C.GroupPrivacyState e -> inGroup (C.groupPrivacyStateGroupNumber e) $ \chat ->
    pure [GroupPrivacy chat (C.groupPrivacyState e == C.GroupPrivacyStatePrivate)]
  C.GroupVoiceState e -> inGroup (C.groupVoiceStateGroupNumber e) $ \chat ->
    pure [GroupVoiceState chat (voiceOf (C.groupVoiceState e))]
  C.GroupTopicLock e -> inGroup (C.groupTopicLockGroupNumber e) $ \chat ->
    pure [GroupTopicLock chat (C.groupTopicLock e == C.GroupTopicLockEnabled)]
  C.GroupPeerLimit e -> inGroup (C.groupPeerLimitGroupNumber e) $ \chat ->
    pure [GroupPeerLimit chat (fromIntegral (C.groupPeerLimit e))]
  C.GroupPassword e -> inGroup (C.groupPasswordGroupNumber e) $ \chat ->
    pure [GroupPassword chat (C.groupPassword e)]
  C.GroupMessage e -> inGroupPeer (C.groupMessageGroupNumber e) (C.groupMessagePeerNumber e) $ \chat pk ->
    GroupMessage chat pk (messageTypeOf (C.groupMessageMessageType e)) (C.groupMessage e)
      (let C.GroupMessageId i = C.groupMessageMessageId e in i)
  C.GroupPrivateMessage e -> inGroupPeer (C.groupPrivateMessageGroupNumber e) (C.groupPrivateMessagePeerNumber e) $ \chat pk ->
    GroupPrivateMessage chat pk (messageTypeOf (C.groupPrivateMessageMessageType e)) (C.groupPrivateMessage e)
      (let C.GroupMessageId i = C.groupPrivateMessageMessageId e in i)
  C.GroupCustomPacket e -> inGroupPeer (C.groupCustomPacketGroupNumber e) (C.groupCustomPacketPeerNumber e) $ \chat pk ->
    GroupCustomPacket chat pk (C.groupCustomPacketData e)
  C.GroupCustomPrivatePacket e -> inGroupPeer (C.groupCustomPrivatePacketGroupNumber e) (C.groupCustomPrivatePacketPeerNumber e) $ \chat pk ->
    GroupCustomPrivatePacket chat pk (C.groupCustomPrivatePacketData e)
  C.GroupInvite e -> friend (C.groupInviteFriendNumber e) $ \pk -> GroupInvite pk (C.groupInviteInviteData e) (C.groupInviteGroupName e)
  C.GroupPeerJoin e -> do
    let g = C.groupPeerJoinGroupNumber e
        n = C.groupPeerJoinPeerNumber e
    key <- C.toxGroupPeerGetPublicKey t g n
    case fromC =<< hush key of
      Nothing -> pure []
      Just pk -> do
        modifyIORef' peers $ \p -> p
          { peersActive = Map.insertWith Map.union g (Map.singleton n pk) (peersActive p)
          , peersSeen = Map.insertWith Map.union g (Map.singleton n pk) (peersSeen p)
          }
        inGroup g (\chat -> pure [GroupPeerJoin chat pk])
  C.GroupPeerExit e -> do
    let g = C.groupPeerExitGroupNumber e
        n = C.groupPeerExitPeerNumber e
        how = exitOf (C.groupPeerExitExitType e)
    found <- lookupPeerKey g n
    modifyIORef' peers $ \p -> p
      { peersActive = if how == ExitSelfDisconnected then Map.delete g (peersActive p) else Map.adjust (Map.delete n) g (peersActive p) }
    case found of
      Nothing -> pure []
      Just pk -> inGroup g (\chat -> pure [GroupPeerExit chat pk how (C.groupPeerExitName e) (C.groupPeerExitPartMessage e)])
  C.GroupSelfJoin e -> inGroup (C.groupSelfJoinGroupNumber e) (pure . pure . GroupSelfJoin)
  C.GroupJoinFail e -> inGroup (C.groupJoinFailGroupNumber e) (\chat -> pure [GroupJoinFail chat (joinFailOf (C.groupJoinFailFailType e))])
  -- c-toxcore uses GC_INVALID_PEER_ID_VALUE (-1) on mod-list and sanctions sync.
  C.GroupModeration e
    | C.groupModerationSourcePeerNumber e == invalidPeer || C.groupModerationTargetPeerNumber e == invalidPeer ->
        inGroup (C.groupModerationGroupNumber e) (pure . pure . GroupRolesChanged)
    | otherwise -> do
        let g = C.groupModerationGroupNumber e
        inGroup g $ \chat -> (,) <$> resolveGroupPeer g (C.groupModerationSourcePeerNumber e)
          <*> resolveGroupPeer g (C.groupModerationTargetPeerNumber e) >>= \case
            (Just by, Just to) -> pure [GroupModeration chat by to (moderationOf (C.groupModerationModType e))]
            _                  -> pure []
  C.DhtNodesResponse _ -> pure []
  where
    invalidPeer = C.GroupPeerNumber maxBound
    friend n f = either (const []) (maybe [] (pure . f) . fromC) <$> C.toxFriendGetPublicKey t n
    inGroup g f = (Map.lookup g . peersGroups <$> readIORef peers) >>= \case
      Just chat -> f chat
      Nothing   -> rememberGroup t peers False g >>= maybe (pure []) f
    inGroupPeer g n f = inGroup g $ \chat -> lookupPeerKey g n >>= maybe (pure []) (pure . pure . f chat)
    lookupPeerKey g n = ((Map.lookup n =<<) . Map.lookup g . peersSeen <$> readIORef peers) >>= \case
      Just pk -> pure (Just pk)
      Nothing -> C.toxGroupPeerGetPublicKey t g n >>= \case
        Right raw | Just pk <- fromC raw -> do
          modifyIORef' peers $ \p -> p { peersSeen = Map.insertWith Map.union g (Map.singleton n pk) (peersSeen p) }
          pure (Just pk)
        _ -> pure Nothing
    -- Map our own peer number to 'Just Nothing', another peer to 'Just (Just pk)',
    -- or 'Nothing' if the peer key is unknown.
    resolveGroupPeer g n = C.toxGroupSelfGetPeerNumber t g >>= \case
      Right self | self == n -> pure (Just Nothing)
      _                      -> fmap Just <$> lookupPeerKey g n
    inConf c f = (Map.lookup c . peersConferences <$> readIORef peers) >>= \case
      Just cid -> f cid
      Nothing  -> rememberConf t peers c >>= maybe (pure []) f

conferencePeer :: C.Tox -> C.ConferenceNumber -> Word32 -> IO (Maybe ConferencePeer)
conferencePeer t c n = do
  name <- C.toxConferencePeerGetName t c (C.ConferencePeerNumber n)
  key <- C.toxConferencePeerGetPublicKey t c (C.ConferencePeerNumber n)
  pure $ ConferencePeer <$> (fromC =<< hush key) <*> hush name

groupPeer :: C.Tox -> C.GroupNumber -> C.GroupPeerNumber -> PublicKey -> IO (Maybe GroupPeer)
groupPeer t g n pk = do
  name <- C.toxGroupPeerGetName t g n
  status <- C.toxGroupPeerGetStatus t g n
  role <- C.toxGroupPeerGetRole t g n
  pure $ GroupPeer pk <$> hush name <*> (fromIntegral . fromEnum <$> hush status) <*> (roleOf <$> hush role)

-- | Run an action with the friend number for a key, or return the default if
-- the key is not a friend.
friendly :: C.Tox -> PublicKey -> a -> (C.FriendNumber -> IO a) -> IO a
friendly t pk none f = C.toxFriendByPublicKey t (cKey pk) >>= either (const (pure none)) f

-- | Accept an invite. Fail with 'AcceptAlreadyJoined' if we already have the
-- group.
unlessJoined :: C.Tox -> BS.ByteString -> IO (Either AcceptError ChatId) -> IO (Either AcceptError ChatId)
unlessJoined t chatId accept = case fromBytes chatId of
  Nothing -> pure (Left AcceptBadInvite)
  Just chat -> C.toxGroupById t chat >>= either (const accept) (const (pure (Left AcceptAlreadyJoined)))

atNode :: (Maybe String -> C.Port -> Maybe C.DhtId -> IO a) -> NodeInfo -> IO a
atNode f (NodeInfo _ (SocketAddress host (PortNumber port)) key) = f (Just (Host.showAddress host)) (C.Port port) (Just (cKey key))

fromC :: FixedBytes k => k -> Maybe PublicKey
fromC = Sodium.decode . toBytes

-- | Convert a public key. hs-toxcore keys have the same size as C keys.
cKey :: FixedBytes k => PublicKey -> k
cKey = unsafeFromBytes . Sodium.encode

-- | Convert a c-toxcore file number to a 'FileRef'. Incoming transfers are
-- numbered starting at @1 << 16@.
fileRef :: C.FileNumber -> FileRef
fileRef (C.FileNumber n)
  | n >= 1 `shiftL` 16 = Incoming (fromIntegral ((n `shiftR` 16) - 1))
  | otherwise = Outgoing (fromIntegral n)

fileKind :: C.FileKind -> Word32
fileKind (C.FileKind k) = k

fileIndex :: C.FileNumber -> Word64
fileIndex n = case fileRef n of
  Incoming i -> i
  Outgoing i -> i

fileNumber :: FileRef -> Maybe C.FileNumber
fileNumber = \case
  Outgoing n | n <= maxSlot -> Just (C.FileNumber (fromIntegral n))
  Incoming n | n <= maxSlot -> Just (C.FileNumber ((fromIntegral n + 1) `shiftL` 16))
  _ -> Nothing
  where maxSlot = fromIntegral (maxBound :: Word8)

connection :: C.Connection -> ConnectionStatus
connection = \case
  C.ConnectionNone -> NotConnected
  C.ConnectionTcp  -> ConnectedTcp
  C.ConnectionUdp  -> ConnectedUdp

userStatusOf :: C.UserStatus -> UserStatus
userStatusOf = \case
  C.UserStatusNone -> Online
  C.UserStatusAway -> Away
  C.UserStatusBusy -> Busy

userStatusC :: UserStatus -> C.UserStatus
userStatusC = \case
  Online -> C.UserStatusNone
  Away   -> C.UserStatusAway
  Busy   -> C.UserStatusBusy

messageTypeOf :: C.MessageType -> MessageType
messageTypeOf = \case
  C.MessageTypeNormal -> MessageNormal
  C.MessageTypeAction -> MessageAction

messageTypeC :: MessageType -> C.MessageType
messageTypeC = \case
  MessageNormal -> C.MessageTypeNormal
  MessageAction -> C.MessageTypeAction

fileControlOf :: C.FileControl -> FileControl
fileControlOf = \case
  C.FileControlResume -> FileResume
  C.FileControlPause  -> FilePause
  C.FileControlCancel -> FileCancel

fileControlC :: FileControl -> C.FileControl
fileControlC = \case
  FileResume -> C.FileControlResume
  FilePause  -> C.FileControlPause
  FileCancel -> C.FileControlCancel

roleOf :: C.GroupRole -> Role
roleOf = \case
  C.GroupRoleFounder   -> Founder
  C.GroupRoleModerator -> Moderator
  C.GroupRoleUser      -> User
  C.GroupRoleObserver  -> Observer

roleC :: Role -> C.GroupRole
roleC = \case
  Founder   -> C.GroupRoleFounder
  Moderator -> C.GroupRoleModerator
  User      -> C.GroupRoleUser
  Observer  -> C.GroupRoleObserver

voiceOf :: C.GroupVoiceState -> Voice
voiceOf = \case
  C.GroupVoiceStateAll       -> VoiceAll
  C.GroupVoiceStateModerator -> VoiceModerators
  C.GroupVoiceStateFounder   -> VoiceFounder

voiceC :: Voice -> C.GroupVoiceState
voiceC = \case
  VoiceAll        -> C.GroupVoiceStateAll
  VoiceModerators -> C.GroupVoiceStateModerator
  VoiceFounder    -> C.GroupVoiceStateFounder

privacyC :: Bool -> C.GroupPrivacyState
privacyC private = if private then C.GroupPrivacyStatePrivate else C.GroupPrivacyStatePublic

exitOf :: C.GroupExitType -> ExitType
exitOf = \case
  C.GroupExitTypeQuit             -> ExitQuit
  C.GroupExitTypeTimeout          -> ExitTimeout
  C.GroupExitTypeDisconnected     -> ExitDisconnected
  C.GroupExitTypeSelfDisconnected -> ExitSelfDisconnected
  C.GroupExitTypeKick             -> ExitKicked
  C.GroupExitTypeSyncError        -> ExitSyncError

joinFailOf :: C.GroupJoinFail -> JoinFail
joinFailOf = \case
  C.GroupJoinFailPeerLimit       -> JoinFailFull
  C.GroupJoinFailInvalidPassword -> JoinFailBadPassword
  C.GroupJoinFailUnknown         -> JoinFailUnknown

moderationOf :: C.GroupModEvent -> Moderation
moderationOf = \case
  C.GroupModEventKick      -> ModKick
  C.GroupModEventObserver  -> ModObserver
  C.GroupModEventUser      -> ModUser
  C.GroupModEventModerator -> ModModerator

-- | Convert a friend-add error. Returns 'Nothing' for invalid addresses or
-- unmapped C errors.
added :: C.ErrFriendAdd -> Maybe AddFriendError
added = \case
  C.ErrFriendAddTooLong      -> Just MessageTooLong
  C.ErrFriendAddNoMessage    -> Just MessageEmpty
  C.ErrFriendAddOwnKey       -> Just OwnKey
  C.ErrFriendAddAlreadySent  -> Just AlreadyFriend
  C.ErrFriendAddSetNewNospam -> Just AlreadyFriend
  C.ErrFriendAddBadChecksum  -> Nothing
  C.ErrFriendAddNull         -> Nothing
  C.ErrFriendAddMalloc       -> Nothing

noRequest :: C.ErrFriendAdd -> AddFriendError
noRequest = \case
  C.ErrFriendAddOwnKey -> OwnKey
  _                    -> AlreadyFriend

sendError :: C.ErrFriendSendMessage -> SendMessageError
sendError = \case
  C.ErrFriendSendMessageFriendNotFound     -> SendFriendNotFound
  C.ErrFriendSendMessageFriendNotConnected -> SendFriendNotConnected
  C.ErrFriendSendMessageSendq              -> SendQueueFull
  C.ErrFriendSendMessageTooLong            -> SendTooLong
  C.ErrFriendSendMessageEmpty              -> SendEmpty
  C.ErrFriendSendMessageNull               -> SendEmpty

packetError :: C.ErrFriendCustomPacket -> CustomPacketError
packetError = \case
  C.ErrFriendCustomPacketFriendNotFound     -> CustomFriendNotFound
  C.ErrFriendCustomPacketFriendNotConnected -> CustomFriendNotConnected
  C.ErrFriendCustomPacketInvalid            -> CustomInvalid
  C.ErrFriendCustomPacketEmpty              -> CustomEmpty
  C.ErrFriendCustomPacketNull               -> CustomEmpty
  C.ErrFriendCustomPacketTooLong            -> CustomTooLong
  C.ErrFriendCustomPacketSendq              -> CustomSendQueueFull

fileSendError :: C.ErrFileSend -> FileError
fileSendError = \case
  C.ErrFileSendFriendNotFound     -> FileFriendNotFound
  C.ErrFileSendFriendNotConnected -> FileFriendNotConnected
  C.ErrFileSendNameTooLong        -> FileNameTooLong
  C.ErrFileSendTooMany            -> FileTooMany
  C.ErrFileSendNull               -> FileNameTooLong

fileControlError :: C.ErrFileControl -> FileError
fileControlError = \case
  C.ErrFileControlFriendNotFound     -> FileFriendNotFound
  C.ErrFileControlFriendNotConnected -> FileFriendNotConnected
  C.ErrFileControlNotFound           -> FileNotFound
  C.ErrFileControlSendq              -> FileSendQueueFull
  C.ErrFileControlNotPaused          -> FileBadState
  C.ErrFileControlDenied             -> FileBadState
  C.ErrFileControlAlreadyPaused      -> FileBadState

fileSeekError :: C.ErrFileSeek -> FileError
fileSeekError = \case
  C.ErrFileSeekFriendNotFound     -> FileFriendNotFound
  C.ErrFileSeekFriendNotConnected -> FileFriendNotConnected
  C.ErrFileSeekNotFound           -> FileNotFound
  C.ErrFileSeekSendq              -> FileSendQueueFull
  C.ErrFileSeekDenied             -> FileBadState
  C.ErrFileSeekInvalidPosition    -> FileBadChunk

fileChunkError :: C.ErrFileSendChunk -> FileError
fileChunkError = \case
  C.ErrFileSendChunkFriendNotFound     -> FileFriendNotFound
  C.ErrFileSendChunkFriendNotConnected -> FileFriendNotConnected
  C.ErrFileSendChunkNotFound           -> FileNotFound
  C.ErrFileSendChunkSendq              -> FileSendQueueFull
  C.ErrFileSendChunkNotTransferring    -> FileBadState
  C.ErrFileSendChunkInvalidLength      -> FileBadChunk
  C.ErrFileSendChunkWrongPosition      -> FileBadChunk
  C.ErrFileSendChunkNull               -> FileBadChunk

joinError :: C.ErrConferenceJoin -> JoinError
joinError = \case
  C.ErrConferenceJoinInvalidLength   -> JoinBadCookie
  C.ErrConferenceJoinNull            -> JoinBadCookie
  C.ErrConferenceJoinWrongType       -> JoinWrongType
  C.ErrConferenceJoinFriendNotFound  -> JoinFriendNotConnected
  C.ErrConferenceJoinFailSend        -> JoinFriendNotConnected
  C.ErrConferenceJoinDuplicate       -> JoinAlreadyJoined
  C.ErrConferenceJoinInitFail        -> JoinTooMany

groupJoinError :: C.ErrGroupJoin -> AcceptError
groupJoinError = \case
  C.ErrGroupJoinBadChatId -> AcceptBadInvite
  C.ErrGroupJoinEmpty     -> AcceptBadNick
  C.ErrGroupJoinTooLong   -> AcceptBadNick
  C.ErrGroupJoinInit      -> AcceptFailed
  C.ErrGroupJoinPassword  -> AcceptFailed
  C.ErrGroupJoinCore      -> AcceptFailed

acceptError :: C.ErrGroupInviteAccept -> AcceptError
acceptError = \case
  C.ErrGroupInviteAcceptBadInvite       -> AcceptBadInvite
  C.ErrGroupInviteAcceptNull            -> AcceptBadInvite
  C.ErrGroupInviteAcceptTooLong         -> AcceptBadNick
  C.ErrGroupInviteAcceptEmpty           -> AcceptBadNick
  C.ErrGroupInviteAcceptInitFailed      -> AcceptFailed
  C.ErrGroupInviteAcceptPassword        -> AcceptFailed
  C.ErrGroupInviteAcceptFriendNotFound  -> AcceptFailed
  C.ErrGroupInviteAcceptFailSend        -> AcceptFailed

groupSendError :: C.ErrGroupSendMessage -> GroupSendError
groupSendError = \case
  C.ErrGroupSendMessageGroupNotFound -> GroupSendNoGroup
  C.ErrGroupSendMessageTooLong       -> GroupSendTooLong
  C.ErrGroupSendMessageEmpty         -> GroupSendEmpty
  C.ErrGroupSendMessageBadType       -> GroupSendEmpty
  C.ErrGroupSendMessagePermissions   -> GroupSendNoVoice
  C.ErrGroupSendMessageFailSend      -> GroupSendNotConnected
  C.ErrGroupSendMessageDisconnected  -> GroupSendNotConnected

privateSendError :: C.ErrGroupSendPrivateMessage -> GroupSendError
privateSendError = \case
  C.ErrGroupSendPrivateMessageGroupNotFound -> GroupSendNoGroup
  C.ErrGroupSendPrivateMessagePeerNotFound  -> GroupSendNoPeer
  C.ErrGroupSendPrivateMessageTooLong       -> GroupSendTooLong
  C.ErrGroupSendPrivateMessageEmpty         -> GroupSendEmpty
  C.ErrGroupSendPrivateMessageBadType       -> GroupSendEmpty
  C.ErrGroupSendPrivateMessagePermissions   -> GroupSendNoVoice
  C.ErrGroupSendPrivateMessageFailSend      -> GroupSendNotConnected
  C.ErrGroupSendPrivateMessageDisconnected  -> GroupSendNotConnected

customSendError :: C.ErrGroupSendCustomPacket -> GroupSendError
customSendError = \case
  C.ErrGroupSendCustomPacketGroupNotFound -> GroupSendNoGroup
  C.ErrGroupSendCustomPacketTooLong       -> GroupSendTooLong
  C.ErrGroupSendCustomPacketEmpty         -> GroupSendEmpty
  C.ErrGroupSendCustomPacketDisconnected  -> GroupSendNotConnected
  C.ErrGroupSendCustomPacketFailSend      -> GroupSendNotConnected

customPrivateSendError :: C.ErrGroupSendCustomPrivatePacket -> GroupSendError
customPrivateSendError = \case
  C.ErrGroupSendCustomPrivatePacketGroupNotFound -> GroupSendNoGroup
  C.ErrGroupSendCustomPrivatePacketTooLong       -> GroupSendTooLong
  C.ErrGroupSendCustomPrivatePacketEmpty         -> GroupSendEmpty
  C.ErrGroupSendCustomPrivatePacketPeerNotFound  -> GroupSendNoPeer
  C.ErrGroupSendCustomPrivatePacketFailSend      -> GroupSendNotConnected
  C.ErrGroupSendCustomPrivatePacketDisconnected  -> GroupSendNotConnected

kickError :: C.ErrGroupKickPeer -> ModError
kickError = \case
  C.ErrGroupKickPeerGroupNotFound -> ModNoGroup
  C.ErrGroupKickPeerPeerNotFound  -> ModNoPeer
  C.ErrGroupKickPeerPermissions   -> ModNotAllowed
  C.ErrGroupKickPeerSelf          -> ModNotAllowed
  C.ErrGroupKickPeerFailAction    -> ModFailed
  C.ErrGroupKickPeerFailSend      -> ModFailed

roleError :: C.ErrGroupSetRole -> ModError
roleError = \case
  C.ErrGroupSetRoleGroupNotFound -> ModNoGroup
  C.ErrGroupSetRolePeerNotFound  -> ModNoPeer
  C.ErrGroupSetRolePermissions   -> ModNotAllowed
  C.ErrGroupSetRoleSelf          -> ModNotAllowed
  C.ErrGroupSetRoleAssignment    -> ModNoChange
  C.ErrGroupSetRoleFailAction    -> ModFailed
