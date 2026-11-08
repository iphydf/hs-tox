{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms   #-}
{-# LANGUAGE StrictData        #-}
{-# LANGUAGE TupleSections     #-}
{-# LANGUAGE TypeApplications  #-}
{-# LANGUAGE ViewPatterns      #-}
-- | Tox backend using lean-toxcore. The engine is a state machine without
-- sockets or a clock. A "Tox.Application.Worker" feeds it incoming data and the
-- current time, and handles the returned outputs.
module Tox.Client.Toxcore.Lean
  ( leanToxcore
  ) where

import           Control.Concurrent                 (ThreadId, forkIO,
                                                     forkIOWithUnmask,
                                                     killThread, threadDelay)
import           Control.Concurrent.MVar            (MVar, modifyMVar,
                                                     modifyMVar_, newMVar)
import           Control.Concurrent.STM             (STM, TQueue, TVar,
                                                     atomically, flushTQueue,
                                                     modifyTVar',
                                                     newEmptyTMVarIO,
                                                     newTQueueIO, newTVarIO,
                                                     orElse, putTMVar,
                                                     readTQueue, readTVar,
                                                     readTVarIO, retry,
                                                     stateTVar, takeTMVar,
                                                     writeTQueue, writeTVar)
import           Control.Exception                  (IOException, SomeException,
                                                     evaluate, mask, throwIO,
                                                     toException, try)
import           Control.Monad                      (forM, forM_, forever,
                                                     guard, unless, void, when)
import qualified Crypto.Saltine.Class               as Sodium
import qualified Crypto.Saltine.Core.Hash           as Hash
import           Crypto.Saltine.Core.Utils          (randomByteString)
import           Data.Bifunctor                     (bimap)
import           Data.Bits                          (shiftL, shiftR, (.|.))
import qualified Data.ByteString                    as BS
import qualified Data.ByteString.Lazy               as LBS
import           Data.Either                        (partitionEithers, rights)
import           Data.Foldable                      (toList)
import           Data.IORef                         (IORef, atomicModifyIORef',
                                                     modifyIORef', newIORef,
                                                     readIORef, writeIORef)
import           Data.List                          (nub)
import qualified Data.Map.Strict                    as Map
import           Data.Maybe                         (fromMaybe, isJust,
                                                     isNothing, mapMaybe)
import qualified Data.MessagePack                   as MsgPack
import           Data.MessagePack.Types             (Object (..))
import qualified Data.Text                          as Text
import qualified Data.Text.Encoding                 as Text
import           Data.Text.Encoding.Error           (lenientDecode)
import           Data.Time.Clock.POSIX              (getPOSIXTime)
import qualified Data.Vector                        as Vector
import           Data.Word                          (Word16, Word32, Word64,
                                                     Word8)
import           System.IO.Unsafe                   (unsafePerformIO)
import           System.Timeout                     (timeout)
import qualified Tox.Application.Lanes              as Lanes
import qualified Tox.Application.Sockets            as Sockets
import qualified Tox.Application.Tox                as Hs
import           Tox.Application.Transport          (Arrival (..),
                                                     Datagrams (..),
                                                     Listener (..),
                                                     Sleeper (..), Stream (..),
                                                     closeQuietly,
                                                     streamSendTime, withReader)
import qualified Tox.Application.Worker             as Worker
import           Tox.Application.Worker             (Duties (..))
import           Tox.Client.Toxcore
import qualified Tox.Client.Toxcore.Lean.FFI        as FFI
import           Tox.Client.Toxcore.Saved
import qualified Tox.Core.Log                       as Log
import qualified Tox.Core.Time                      as Time
import qualified Tox.Network.Core.HostAddress       as Host
import           Tox.Network.Core.NodeInfo          (NodeInfo (NodeInfo))
import           Tox.Network.Core.PortNumber        (PortNumber (..))
import           Tox.Network.Core.SocketAddress     (SocketAddress (..))
import           Tox.Network.Core.TransportProtocol (TransportProtocol (..))
import qualified Tox.Persistence.Conferences        as PC

leanToxcore :: Engine
leanToxcore = Engine LeanToxcore start (Just machine)

-- | Engine protocol version expected by this backend (see @tox_engine.h@).
expectedVersion :: Word32
expectedVersion = 1

-- | Engine step opcodes (see @tox_engine.h@).
opTick, opDatagram, opBootstrap, opAddRelay :: Word64
opTick = 0
opDatagram = 1
opBootstrap = 2
opAddRelay = 3

opStreamAccepted, opStreamData, opStreamClosed, opStreamRoom :: Word64
opStreamAccepted = 4
opStreamData = 5
opStreamClosed = 6
opStreamRoom = 7

opClientRoom :: Word64
opClientRoom = 8

opConferenceSaveOne, opGroupSaveOne :: Word64
opConferenceSaveOne = 20
opGroupSaveOne = 54

opAddress, opNospam, opSetNospam, opConnectionStatus :: Word64
opAddress = 60
opNospam = 61
opSetNospam = 62
opConnectionStatus = 63

opSetName, opSetStatusMessage, opSetStatus :: Word64
opSetName = 64
opSetStatusMessage = 65
opSetStatus = 66

opFriendAdd, opFriendAddNoRequest, opFriendDelete, opFriendSendMessage :: Word64
opFriendAdd = 70
opFriendAddNoRequest = 71
opFriendDelete = 72
opFriendSendMessage = 73

opFriendSetTyping :: Word64
opFriendSetTyping = 74

opFriendSendLossless, opFriendSendLossy :: Word64
opFriendSendLossless = 77
opFriendSendLossy = 78

opFileSend, opFileControl, opFileSendChunk :: Word64
opFileSend = 85
opFileControl = 86
opFileSendChunk = 87

opSizes, opMeasures, opExportSecretKey :: Word64
opSizes = 92
opMeasures = 93
opExportSecretKey = 94

-- | Something to do with the engine. It receives 'Nothing' after shutdown.
type Job = Maybe FFI.Engine -> IO ()

-- | TCP stream identifier. The 'Bool' is 'True' for an accepted stream (host
-- ID) and 'False' for an outgoing stream requested by the engine.
type StreamId = (Bool, Word64)

-- | Write side of a TCP stream: queued outgoing chunks ('Nothing' closes the
-- stream), buffered byte count, and whether the stream is marked blocked.
data Writing = Writing (TQueue (Maybe BS.ByteString)) (TVar (Int, Bool))

-- | Flow control for events. If the client is slow, the engine holds them back, and
-- our friends have to wait.
data Room = Room
  { roomWaiting :: Int
    -- ^ Number of events that the client hasn't taken yet.
  , roomKnown   :: Int
    -- ^ Number of events that the engine may still return.
  }

data Loop = Loop
  { loopRun       :: Job -> IO Bool
    -- ^ Run a job. 'False' if Tox has stopped.
  , loopEvents    :: TQueue Event
  , loopRoom      :: TVar Room
  , loopNews      :: IORef [[Event]]
    -- ^ We give these to the client later. The newest come first.
  , loopEnded     :: STM ()
    -- ^ Block until Tox stops.
  , loopKill      :: MVar (IO ())
  , loopLogger    :: Log.LogLevel -> Text.Text -> IO ()
  , loopClock     :: IO (FFI.Now, FFI.UnixTime)
  , loopSeed      :: IO FFI.Seed
    -- ^ The randomness for one step of the engine.
  , loopSelf      :: BS.ByteString
    -- ^ Cached local identity public key bytes.
  , loopDue       :: IORef (Maybe FFI.Now)
    -- ^ Next monotonic deadline in microseconds. Only use this in a 'Job' (same
    -- for 'loopNews', 'loopNames' and 'loopStreams').
  , loopDatagrams :: Maybe Datagrams
  , loopProxy     :: Maybe Proxy
  , loopNames     :: IORef Names
  , loopStreams   :: IORef (Map.Map StreamId Writing)
  , loopWires     :: Maybe Wires
    -- ^ The network of a test, in place of sockets.
  , loopWired     :: IORef (Map.Map StreamId Int, Map.Map Int StreamId)
    -- ^ Streams on a simulated network, indexed by stream ID and test number.
  , loopLanes     :: Lanes.Lanes
  }

-- | Cached local per-group member keys and 33-byte engine conference IDs
-- (1-byte conference type prefix + 32-byte 'ConferenceId').
data Names = Names
  { nameGroupSelf   :: Map.Map BS.ByteString BS.ByteString
  , nameConferences :: Map.Map ConferenceId BS.ByteString
  }

emptyNames :: Names
emptyNames = Names Map.empty Map.empty

-- | Whether the Lean runtime has been initialised in this process.
runtime :: MVar Bool
runtime = unsafePerformIO (newMVar False)
{-# NOINLINE runtime #-}

-- | Delay (in microseconds) after a failed TCP accept, so a lasting failure does
-- not spin.
acceptRetryDelay :: Int
acceptRetryDelay = 1000000

-- | Backpressure watermarks for buffered TCP writes (in bytes). Once pending
-- bytes reach 'highWater', we mark the stream blocked until it drops below
-- 'lowWater'.
highWater, lowWater :: Int
highWater = 256 * 1024
lowWater = 64 * 1024

start :: Options -> [(GroupKind, BS.ByteString)] -> IO (Either StartError Tox)
start options kept = fmap (\(loop, keys, _) -> instance' loop keys) <$> launch Nothing options kept

-- | A lean-toxcore instance on a network and a clock that a test makes up. It
-- has no threads.
machine :: Options -> [(GroupKind, BS.ByteString)] -> Wires -> IO (Either StartError Machine)
machine options kept wires = fmap driven <$> launch (Just wires) options kept
  where
    driven (loop, keys, dht) = Machine
      { machineTox = instance' loop keys
      , machineNode = NodeInfo UDP (wireAddress wires) dht
      , machineDeliver = \packets -> call loop $ \engine -> receiveBatch loop engine packets
      , machineStream = \number flow -> call loop $ \engine -> do
          known <- Map.lookup number . snd <$> readIORef (loopWired loop)
          case (flow, known) of
            -- An accepted stream has the test's number at the engine too.
            (Accepted, _) -> do
              let stream = (True, fromIntegral number)
              modifyIORef' (loopWired loop) (bimap (Map.insert stream number) (Map.insert number stream))
              stepped loop engine opStreamAccepted [ObjectWord (snd stream)]
            (Arrived bytes, Just (accepted, n)) ->
              stepped loop engine opStreamData [ObjectBool accepted, ObjectWord n, ObjectBin bytes]
            (Shut, Just stream@(accepted, n)) -> do
              modifyIORef' (loopWired loop) (bimap (Map.delete stream) (Map.delete number))
              stepped loop engine opStreamClosed [ObjectBool accepted, ObjectWord n]
            _ -> pure ()
      , machineTick = call loop $ \engine -> stepped loop engine opTick []
      , machineDue = fmap dueTimestamp <$> readIORef (loopDue loop)
      , machineEvents = do
          emit loop
          (events, hasRoom) <- atomically $ flushTQueue (loopEvents loop) >>= \events ->
            (,) events <$> took loop (length events)
          events <$ when hasRoom (enqueue loop (tellRoom loop))
      }

-- | Round a microsecond deadline up to whole milliseconds so a test clock
-- never wakes the engine early and spins.
dueTimestamp :: FFI.Now -> Time.Timestamp
dueTimestamp us = Time.fromMillis ((toInteger us + 999) `div` 1000)

-- | Encode startup options as the 12-element MessagePack array expected by
-- @tox_engine_start@.
encodeOptions :: Options -> Bool -> Bool -> [(GroupKind, BS.ByteString)] -> BS.ByteString
encodeOptions options udp ipv6 kept = packArray
  [ word expectedVersion
  , ObjectBool udp
  , ObjectBool ipv6
  , ObjectBool (optLocalDiscovery options)
  , ObjectBool host
  , ObjectBool (udp || host)
  , ObjectBool True
  , ObjectBool True
  , ObjectWord handshake
  , saveObj
  , secretObj
  , word Hs.maxWaitingEvents
  ]
  where
    host = isJust (optTcpPort options)
    handshake = case optHandshakeMode options of
      LegacyOnly     -> 0
      NoiseAndLegacy -> 1
      NoiseOnly      -> 2
    (saveObj, secretObj) = case optSaveData options of
      NoSaveData      -> (ObjectNil, ObjectNil)
      ToxSave saved   -> (ObjectBin saved, ObjectNil)
      SecretKey sk
        | null kept -> (ObjectNil, ObjectBin (Sodium.encode sk))
        | otherwise -> (ObjectBin (toxSave sk kept), ObjectNil)

-- | Decode the 4-element startup reply from @tox_engine_start@.
decodeStart :: BS.ByteString -> Maybe (BS.ByteString, PublicKey, PublicKey, Maybe FFI.Now, [Object])
decodeStart reply = case MsgPack.unpack (LBS.fromStrict reply) of
  Just (ObjectArray parts)
    | [ObjectBin pkBytes, ObjectBin dhtBytes, dueObj, ObjectArray outputs] <- Vector.toList parts -> do
        pk <- Sodium.decode pkBytes
        dht <- Sodium.decode dhtBytes
        due <- decodeOptWord dueObj
        pure (pkBytes, pk, dht, due, Vector.toList outputs)
  _ -> Nothing

decodeOptWord :: Object -> Maybe (Maybe Word64)
decodeOptWord = \case
  ObjectNil -> Just Nothing
  Number n  -> Just (Just n)
  _         -> Nothing

-- | Start the engine with sockets, a clock and timers of our own. A test can
-- supply them instead.
launch :: Maybe Wires -> Options -> [(GroupKind, BS.ByteString)] -> IO (Either StartError (Loop, (PublicKey, Maybe SecretKey), PublicKey))
launch wires options kept = case optProxy options of
  Just (Proxy GatewayProxy _ _) -> pure (Left BadProxy)
  proxy -> do
    let logger = optLogger options
    ready <- modifyMVar runtime $ \started -> if started then pure (True, True) else do
      inited <- FFI.initRuntime
      pure (inited, inited)
    if not ready
      then Left NoMemory <$ logger Log.LevelError "lean-toxcore runtime failed to initialise"
      else do
        ver <- FFI.version
        if ver /= expectedVersion
          then Left BadSaveData <$ logger Log.LevelError
            ("lean-toxcore protocol version mismatch: got " <> Text.pack (show ver)
              <> ", expected " <> Text.pack (show expectedVersion))
          else launchReady wires options kept proxy

launchReady :: Maybe Wires -> Options -> [(GroupKind, BS.ByteString)] -> Maybe Proxy
            -> IO (Either StartError (Loop, (PublicKey, Maybe SecretKey), PublicKey))
launchReady wires options kept proxy = do
  let udp = optUdpEnabled options && isNothing proxy
      -- Ask the engine for the secret key only when a caller needs it.
      given = case optSaveData options of
        SecretKey sk -> Just sk
        _            -> Nothing
      (firstPort, lastPort) = optUdpPorts options
      logger = optLogger options
      openSockets = do
        openedUdp <- case wires of
          Just w | udp, SocketAddress _ (PortNumber port) <- wireAddress w ->
            -- Nothing reads from the socket: the test delivers incoming packets.
            pure (Just (Just (Datagrams port (wireSend w) (pure Nothing) (Blocking (pure ())) (pure ())), optIpv6Enabled options))
          Just _ -> pure (Just (Nothing, optIpv6Enabled options))
          Nothing | udp -> fmap (\(dg, v6) -> (Just dg, v6))
            <$> Sockets.openDatagrams (optIpv6Enabled options) (if firstPort == 0 then [0] else [firstPort .. lastPort])
          Nothing -> pure (Just (Nothing, optIpv6Enabled options))
        case openedUdp of
          Nothing -> pure Nothing
          Just (datagrams, ipv6) -> case (wires, optTcpPort options) of
            (Nothing, Just tcpPort) -> try @IOException (Sockets.listen ipv6 tcpPort) >>= \case
              Right listener -> pure (Just (datagrams, ipv6, Just listener))
              Left _         -> Nothing <$ mapM_ datagramsClose datagrams
            _ -> pure (Just (datagrams, ipv6, Nothing))
  openSockets >>= \case
    Nothing -> pure (Left PortInUse)
    Just (datagrams, ipv6, listener) -> do
      let closeSockets = mapM_ listenerClose listener >> mapM_ datagramsClose datagrams
          clock = case wires of
            Just w -> do
              us <- Time.timestampToMicroseconds <$> wireNow w
              pure (us, us `div` 1000000)
            Nothing -> do
              nowUs <- Time.timestampToMicroseconds <$> Time.getTime
              unixS <- fromInteger . max 0 . floor <$> getPOSIXTime
              pure (nowUs, unixS)
      -- Return deterministic randomness for each test run.
      seeds <- case wires of
        Just _ -> do
          count <- newIORef (0 :: Word64)
          pure $ do
            n <- atomicModifyIORef' count (\k -> (k + 1, k))
            pure (BS.take 32 (Hash.hash (BS.pack (map (fromIntegral . fromEnum) (show (optSeed options, n))))))
        Nothing -> pure FFI.newSeed
      (now, unix) <- clock
      seed <- seeds
      FFI.start (encodeOptions options udp ipv6 kept) now unix seed >>= \case
        Nothing -> Left BadSaveData <$ closeSockets
        Just (engine, reply) -> case decodeStart reply of
          Nothing -> do
            void (FFI.stop engine 0 0 BS.empty)
            closeSockets
            logger Log.LevelError "lean-toxcore returned an unreadable startup response"
            pure (Left BadSaveData)
          Just (pkBytes, pk, dht, due, initialOutputs) -> do
            let newLoop run over = Loop run <$> newTQueueIO <*> newTVarIO (Room 0 Hs.maxWaitingEvents) <*> newIORef [] <*> pure over <*> newMVar (pure ())
                  <*> pure logger <*> pure clock <*> pure seeds <*> pure pkBytes <*> newIORef due
                  <*> pure datagrams <*> pure proxy <*> newIORef emptyNames <*> newIORef Map.empty
                  <*> pure wires <*> newIORef (Map.empty, Map.empty) <*> Lanes.newLanes
                begin loop = dispatch loop (Just engine) initialOutputs
                finish loop = do
                  shutdown loop engine
                  emit loop
                  readIORef (loopStreams loop) >>= mapM_ (\(Writing queue _) -> atomically (writeTQueue queue Nothing))
                  closeSockets
            loop <- if isJust wires
              then do
                alive <- newIORef True
                loop <- newLoop (\job -> readIORef alive >>= \is -> is <$ when is (job (Just engine))) retry
                begin loop
                loop <$ modifyMVar_ (loopKill loop) (\_ -> pure (writeIORef alive False >> finish loop))
              else do
                sleeper <- Sockets.newSleeper datagrams
                worker <- Worker.newWorker sleeper
                loop <- newLoop (Worker.submit worker . Right) (Worker.ended worker)
                _ <- Worker.submit worker (Right (const (begin loop)))
                thread <- Worker.start worker Duties
                  { dutyRun    = work loop engine . partitionEithers
                  , dutyTake   = maybe (pure Nothing) (receive loop) datagrams
                  , dutyTick   = stepped loop engine opTick []
                  , dutyDue    = fmap Time.fromMicroseconds <$> readIORef (loopDue loop)
                  , dutyEnd    = emit loop
                  , dutyFailed = \e -> logger Log.LevelError ("lean-toxcore had to stop: " <> Text.pack (show e))
                  }
                acceptor <- mapM (listening loop) listener
                -- The engine only uses our own relay if a friend does. We can't
                -- reach it through a proxy.
                forM_ (guard (isNothing proxy) >> optTcpPort options) $ \port -> enqueue loop $ \e ->
                  stepped loop e opAddRelay [ObjectBin (BS.pack [127, 0, 0, 1]), word port, ObjectBin (Sodium.encode dht)]
                loop <$ modifyMVar_ (loopKill loop) (\_ -> pure $ do
                  mapM_ killThread acceptor
                  rest <- Worker.stop worker thread
                  finish loop
                  sleeperClose sleeper
                  mapM_ ($ Nothing) (rights rest))
            pure (Right (loop, (pk, given), dht))
  where
    -- Keep going after a failed read (some systems report one for an
    -- unreachable peer).
    receive loop datagrams = try @IOException (datagramsTake datagrams) >>= \case
      Right taken -> pure (Left <$> taken)
      Left e      -> Nothing <$ loopLogger loop Log.LevelDebug ("Receiving failed: " <> Text.pack (show e))
    work loop engine (datagrams, jobs) = do
      unless (null datagrams) $
        tried (\e -> receiveBatch loop e datagrams) (Just engine)
      mapM_ ($ Just engine) jobs

-- | One step for all datagrams takes much less time than one for each.
receiveBatch :: Foldable f => Loop -> FFI.Engine -> f (SocketAddress, BS.ByteString) -> IO ()
receiveBatch loop engine packets = stepped loop engine opDatagram (concatMap arguments packets)
  where
    arguments (SocketAddress host (PortNumber port), datagram) =
      [ObjectBin (hostBytes host), word port, ObjectBin datagram]

-- | Give the client all new events at once. This wakes it, so we do it last.
emit :: Loop -> IO ()
emit loop = readIORef (loopNews loop) >>= \news -> unless (null news) $ do
  writeIORef (loopNews loop) []
  atomically (mapM_ (mapM_ (writeTQueue (loopEvents loop))) (reverse news))

-- | Note down that the client took some events. Returns whether to tell the engine. We
-- don't do that for each event.
took :: Loop -> Int -> STM Bool
took loop n = do
  old <- readTVar (loopRoom loop)
  let waiting = roomWaiting old - n
      room = Hs.maxWaitingEvents - waiting
      hasRoom = room - roomKnown old >= Hs.maxWaitingEvents `div` 2
  hasRoom <$ writeTVar (loopRoom loop) (Room waiting (if hasRoom then room else roomKnown old))

-- | Tell the engine how many events the client can take now.
tellRoom :: Loop -> FFI.Engine -> IO ()
tellRoom loop engine = do
  room <- atomically . stateTVar (loopRoom loop) $ \(Room waiting _) ->
    let room = max 0 (Hs.maxWaitingEvents - waiting) in (room, Room waiting room)
  stepped loop engine opClientRoom [word room]

-- | Stop the engine and flush its shutdown outputs before sockets are closed.
shutdown :: Loop -> FFI.Engine -> IO ()
shutdown loop engine = do
  inputs <- try @SomeException ((,) <$> loopClock loop <*> loopSeed loop)
  stopped <- case inputs of
    Right ((now, unix), seed) -> FFI.stop engine now unix seed
    Left _                    -> FFI.stop engine 0 0 BS.empty
  case stopped >>= MsgPack.unpack . LBS.fromStrict of
    Just (ObjectArray outputs) -> void . try @SomeException $ dispatch loop Nothing (Vector.toList outputs)
    _ -> pure ()

-- | Accept connections on the TCP relay listener and register each one as an
-- engine stream with a host-assigned ID. Close the stream if the engine loop
-- has already stopped or shuts down before handling the job.
listening :: Loop -> Listener -> IO ThreadId
listening loop listener = forkIO . void . try @SomeException $ do
  counter <- newIORef (0 :: Word64)
  forever $ mask $ \restore ->
    try @IOException (restore (listenerAccept listener)) >>= \case
      Left e -> do
        loopLogger loop Log.LevelWarn ("Accepting failed: " <> Text.pack (show e))
        restore (threadDelay acceptRetryDelay)
      Right stream -> do
        n <- atomicModifyIORef' counter (\k -> (k + 1, k))
        queued <- loopRun loop $ \case
          Just engine -> void . try @SomeException $ do
            opened loop (True, n) stream
            stepped loop engine opStreamAccepted [ObjectWord n]
          Nothing -> closeQuietly stream
        unless queued $ closeQuietly stream

-- | Do something with the engine unless Tox has stopped. If somebody else uses it
-- now, this happens later.
enqueue :: Loop -> (FFI.Engine -> IO ()) -> IO ()
enqueue loop = void . loopRun loop . tried

-- | The same, but wait until it has happened, or Tox has stopped. Somebody can kill the
-- thread meanwhile.
enqueueWaiting :: Loop -> (FFI.Engine -> IO ()) -> IO ()
enqueueWaiting loop f = do
  done <- newEmptyTMVarIO
  running <- loopRun loop $ \engine -> tried f engine >> atomically (putTMVar done ())
  when running $ atomically (takeTMVar done `orElse` loopEnded loop)

-- | Errors in one job don't stop the others.
tried :: (FFI.Engine -> IO ()) -> Job
tried f = mapM_ (void . try @SomeException . f)

-- | Start a thread. It doesn't inherit the masked exceptions of a job.
fork :: IO () -> IO ()
fork act = void $ forkIOWithUnmask (\unmask -> unmask act)

packArray :: [Object] -> BS.ByteString
packArray = LBS.toStrict . MsgPack.pack . ObjectArray . Vector.fromList

stepOomMessage :: String
stepOomMessage = "lean-toxcore ran out of memory allocating a step reply after advancing state"

-- | Ask the engine for the identity secret key. We read it straight from the
-- borrowed C reply buffer, so no Haskell copy of the whole reply exists.
-- 'Sodium.decode' copies the key into an unpinned 'ShortByteString', and we
-- force it (and the deadline and outputs) before 'FFI.withStep' zeroes and frees
-- the buffer.
exportSecretKey :: Loop -> FFI.Engine -> IO SecretKey
exportSecretKey loop engine = do
  (now, unix) <- loopClock loop
  seed <- loopSeed loop
  result <- Lanes.timed (loopLanes loop) "API call" $
    FFI.withStep engine now unix seed (packArray [ObjectWord opExportSecretKey]) $ \reply ->
      case MsgPack.unpack (LBS.fromStrict reply) of
        Just (ObjectArray parts)
          | [ObjectBin skBytes, dueObj, ObjectArray outputs] <- Vector.toList parts
          , Just due <- decodeOptWord dueObj
          , Just sk <- Sodium.decode skBytes -> do
              sk' <- evaluate sk
              mapM_ evaluate due
              copied <- mapM copyObject (Vector.toList outputs)
              pure (Just (sk', due, copied))
        _ -> pure Nothing
  case result of
    Left FFI.OutOfMemory -> failed stepOomMessage
    Left FFI.BadInput    -> failed "lean-toxcore rejected secret key export"
    Right Nothing        -> failed "lean-toxcore returned an unreadable secret key"
    Right (Just (sk, due, outputs)) -> do
      writeIORef (loopDue loop) due
      dispatch loop (Just engine) outputs
      pure sk
  where
    failed message = do
      loopLogger loop Log.LevelError (Text.pack message)
      throwIO (userError message)

-- | Deep-copy a MessagePack object so no slice aliases a borrowed C buffer.
copyObject :: Object -> IO Object
copyObject = \case
  ObjectBin b    -> ObjectBin <$> evaluate (BS.copy b)
  ObjectExt t b  -> ObjectExt t <$> evaluate (BS.copy b)
  ObjectStr s    -> ObjectStr <$> evaluate (Text.copy s)
  ObjectArray xs -> ObjectArray <$> Vector.mapM copyObject xs
  ObjectMap xs   -> ObjectMap <$> Vector.mapM (\(k, v) -> (,) <$> copyObject k <*> copyObject v) xs
  other          -> evaluate other

-- | Map an engine opcode to a timing lane name matching hs-toxcore.
laneName :: Word64 -> [Object] -> Text.Text
laneName operation arguments
  | operation == opTick = "Periodic work"
  | operation == opDatagram = case arguments of
      _ : _ : ObjectBin bs : _ -> "UDP " <> maybe "unknown" (kindName . fst) (BS.uncons bs)
      _                        -> "UDP unknown"
  | operation == opStreamAccepted = "Our relay: new client"
  | operation == opStreamData = streamLane "data"
  | operation == opStreamClosed = streamLane "closed"
  | operation == opStreamRoom = case arguments of
      [_, _, ObjectBool True] -> streamLane "writable"
      _                       -> streamLane "busy"
  | otherwise = "API call"
  where
    streamLane what = case arguments of
      ObjectBool True : _ -> "Our relay: client " <> what
      _                   -> "TCP relay " <> what

-- | Execute one engine step and update 'loopDue' without dispatching outputs.
rawStep :: Loop -> FFI.Engine -> Word64 -> [Object] -> IO (Object, [Object])
rawStep loop engine operation arguments = do
  (now, unix) <- loopClock loop
  seed <- loopSeed loop
  result <- Lanes.timed (loopLanes loop) (laneName operation arguments) $
    FFI.step engine now unix seed (packArray (ObjectWord operation : arguments))
  case result of
    Left FFI.OutOfMemory -> do
      loopLogger loop Log.LevelError (Text.pack stepOomMessage)
      throwIO (userError stepOomMessage)
    Left FFI.BadInput ->
      (ObjectNil, []) <$ loopLogger loop Log.LevelError "lean-toxcore rejected a step request"
    Right bytes -> case MsgPack.unpack (LBS.fromStrict bytes) of
      Just (ObjectArray parts)
        | [value, dueObj, ObjectArray outputs] <- Vector.toList parts
        , Just due <- decodeOptWord dueObj -> do
            writeIORef (loopDue loop) due
            pure (value, Vector.toList outputs)
      _ -> (ObjectNil, []) <$ loopLogger loop Log.LevelError "lean-toxcore returned an unreadable response"

-- | Run one engine step, dispatch its outputs, and return the result value.
request :: Loop -> FFI.Engine -> Word64 -> [Object] -> IO Object
request loop engine operation arguments = do
  (value, outputs) <- rawStep loop engine operation arguments
  dispatch loop (Just engine) outputs
  pure value

stepped :: Loop -> FFI.Engine -> Word64 -> [Object] -> IO ()
stepped loop engine operation arguments = void (request loop engine operation arguments)

-- | Dispatch a batch of engine outputs without calling the engine from inside
-- the output pass. Pass 'Nothing' during shutdown when the engine is already
-- freed. Missing per-group local keys are queried beforehand, and follow-up
-- outputs are dispatched once after this batch to preserve order and avoid
-- recursion.
dispatch :: Loop -> Maybe FFI.Engine -> [Object] -> IO ()
dispatch loop mEngine = go mEngine
  where
    alive = isJust mEngine
    go _ [] = pure ()
    go query outputs = do
      extra <- case query of
        Nothing     -> pure []
        Just engine -> prefetchGroupSelf loop engine outputs
      events <- concat <$> mapM (output loop alive) outputs
      let returned = length (filter isEvent outputs)
      when (returned > 0) $ do
        modifyIORef' (loopNews loop) (events :)
        atomically . modifyTVar' (loopRoom loop) $ \(Room waiting known) ->
          Room (waiting + length events) (known - returned)
      go Nothing extra

-- | Fetch and cache local per-group keys needed by topic or moderation events.
prefetchGroupSelf :: Loop -> FFI.Engine -> [Object] -> IO [Object]
prefetchGroupSelf loop engine outputs = do
  cached <- nameGroupSelf <$> readIORef (loopNames loop)
  let needed = nub [g | Just g <- map needsGroupSelf outputs, BS.length g == chatIdSize, Map.notMember g cached]
  fmap concat . forM needed $ \chat -> do
    (value, extra) <- rawStep loop engine 52 [ObjectBin chat]
    forM_ (decodeInfo value) (rememberGroupSelf (loopNames loop) chat . infoSelf)
    pure extra
  where
    needsGroupSelf = \case
      ObjectArray parts -> case Vector.toList parts of
        [Number 34, ObjectBin g, ObjectBin _, _]              -> Just g
        [Number 39, ObjectBin g, ObjectBin _, ObjectBin _, _] -> Just g
        _                                                     -> Nothing
      _ -> Nothing

-- | Do something with the engine and wait for the result.
call :: Loop -> (FFI.Engine -> IO a) -> IO a
call loop f = do
  answer <- newEmptyTMVarIO
  let answered = atomically . putTMVar answer
  running <- loopRun loop $ \case
    Just engine -> try (f engine) >>= answered
    Nothing     -> answered (Left (toException ToxStopped))
  unless running $ throwIO ToxStopped
  atomically (takeTMVar answer `orElse` (Left (toException ToxStopped) <$ loopEnded loop)) >>= either throwIO pure

-- | Check if this output takes some room of the client. The others are for the network
-- and the log.
isEvent :: Object -> Bool
isEvent = \case
  ObjectArray parts | Just (Number kind) <- parts Vector.!? 0 -> kind `notElem` [0, 16, 17, 18, 19, 46]
  _ -> False

-- | Handle one engine output and return any resulting events. This never calls
-- into the engine directly; stream backpressure updates are new jobs.
output :: Loop -> Bool -> Object -> IO [Event]
output loop alive = \case
  ObjectArray parts -> case Vector.toList parts of
    [Number 0, ObjectBin ip, Number port, ObjectBin datagram] -> [] <$ sendTo ip (fromIntegral port) datagram
    [Number 16, Number n, ObjectBin ip, Number port] ->
      [] <$ when alive (mapM_ (maybe (connecting loop n) (wiring n) (loopWires loop)) (addressOf ip (fromIntegral port)))
    [Number 17, ObjectBool accepted, Number n, ObjectBin bytes] ->
      [] <$ maybe (written (accepted, n) bytes) (wired (accepted, n) (\wires number -> wireWrite wires number bytes)) (loopWires loop)
    [Number 18, ObjectBool accepted, Number n] ->
      [] <$ maybe (closed (accepted, n)) (unwired (accepted, n)) (loopWires loop)
    [Number 19, Number port, ObjectBin datagram] ->
      [] <$ sendTo (BS.pack [255, 255, 255, 255]) (fromIntegral port) datagram
    [Number 46, Number level, _, ObjectBin message] ->
      [] <$ mapM_ (\lvl -> loopLogger loop lvl (decodeUtf8 message)) (enumerated level)
    Number kind : fields -> event loop kind fields
    _ -> pure []
  _ -> pure []
  where
    -- On a test's network, a stream is a number that the test gave us.
    wiring n wires to = do
      number <- wireOpen wires to
      modifyIORef' (loopWired loop) (bimap (Map.insert (False, n) number) (Map.insert number (False, n)))
    wired stream act wires = Map.lookup stream . fst <$> readIORef (loopWired loop) >>= mapM_ (act wires)
    unwired stream wires = Map.lookup stream . fst <$> readIORef (loopWired loop) >>= mapM_ (\number -> do
      wireShut wires number
      modifyIORef' (loopWired loop) (bimap (Map.delete stream) (Map.delete number)))
    sendTo ip port datagram = case (loopDatagrams loop, addressOf ip port) of
      (Just datagrams, Just to) -> void (try @SomeException (datagramsSend datagrams to datagram))
      _                         -> pure ()
    written stream@(accepted, n) bytes = Map.lookup stream <$> readIORef (loopStreams loop) >>= mapM_ (\(Writing queue pending) -> do
      full <- atomically $ do
        writeTQueue queue (Just bytes)
        (waiting, blocked) <- readTVar pending
        let waiting' = waiting + BS.length bytes
            block = alive && not blocked && waiting' >= highWater
            blocked' = blocked || block
        waiting' `seq` blocked' `seq` writeTVar pending (waiting', blocked')
        pure block
      when full . enqueue loop $ \engine -> stepped loop engine opStreamRoom [ObjectBool accepted, ObjectWord n, ObjectBool False])
    closed stream = do
      Map.lookup stream <$> readIORef (loopStreams loop) >>= mapM_ (\(Writing queue _) -> atomically (writeTQueue queue Nothing))
      modifyIORef' (loopStreams loop) (Map.delete stream)

-- | Open an outgoing TCP connection requested by the engine. We notify the
-- engine when the stream closes, including if connecting fails.
connecting :: Loop -> Word64 -> SocketAddress -> IO ()
connecting loop n to = do
  writing <- register loop (False, n)
  fork $ try @SomeException (Sockets.connect (hsProxy <$> loopProxy loop) to) >>= \case
    Left _       -> ended loop (False, n)
    Right stream -> streaming loop (False, n) writing stream

-- | The proxy as hs-toxcore's sockets take it.
hsProxy :: Proxy -> Hs.Proxy
hsProxy p = Hs.Proxy
  { Hs.proxyType = case proxyType p of
      HttpProxy    -> Hs.HttpProxy
      Socks5Proxy  -> Hs.Socks5Proxy
      GatewayProxy -> Hs.GatewayProxy
  , Hs.proxyHost = proxyHost p
  , Hs.proxyPort = proxyPort p
  }

-- | Register and start serving an accepted TCP connection.
opened :: Loop -> StreamId -> Stream -> IO ()
opened loop stream socket = do
  writing <- register loop stream
  fork $ streaming loop stream writing socket

register :: Loop -> StreamId -> IO Writing
register loop stream = do
  writing <- Writing <$> newTQueueIO <*> newTVarIO (0, False)
  writing <$ modifyIORef' (loopStreams loop) (Map.insert stream writing)

-- | Forward bytes in both directions until either side closes the stream.
streaming :: Loop -> StreamId -> Writing -> Stream -> IO ()
streaming loop stream@(accepted, n) (Writing queue pending) socket =
  withReader (\act -> forkIOWithUnmask ($ act)) socket reader writer >> ended loop stream
  where
    -- We only read more when the engine has the last bytes. Until then, the system keeps
    -- the rest, so a peer can't fill the queue for everybody.
    reader = try @IOException (streamReceive socket) >>= \case
      Right bytes | not (BS.null bytes) -> do
        enqueueWaiting loop $ \engine -> stepped loop engine opStreamData [ObjectBool accepted, ObjectWord n, ObjectBin bytes]
        reader
      _ -> atomically (writeTQueue queue Nothing) >> ended loop stream
    writer = atomically (readTQueue queue) >>= \case
      Nothing -> pure ()
      Just bytes -> try @SomeException (timeout streamSendTime (streamSend socket bytes)) >>= \case
        Left _ -> pure ()
        Right Nothing -> pure ()
        Right (Just ()) -> do
          hasRoom <- atomically $ do
            (waiting, blocked) <- readTVar pending
            let waiting' = waiting - BS.length bytes
                unblock = blocked && waiting' < lowWater
                blocked' = blocked && not unblock
            waiting' `seq` blocked' `seq` writeTVar pending (waiting', blocked')
            pure unblock
          when hasRoom . enqueue loop $ \engine -> stepped loop engine opStreamRoom [ObjectBool accepted, ObjectWord n, ObjectBool True]
          writer

ended :: Loop -> StreamId -> IO ()
ended loop stream@(accepted, n) = enqueue loop $ \engine -> do
  known <- Map.member stream <$> readIORef (loopStreams loop)
  when known $ do
    modifyIORef' (loopStreams loop) (Map.delete stream)
    stepped loop engine opStreamClosed [ObjectBool accepted, ObjectWord n]

-- | Extract a non-negative integer from a MessagePack object.
pattern' :: Object -> Maybe Word64
pattern' = \case
  ObjectWord n          -> Just n
  ObjectInt n | n >= 0  -> Just (fromIntegral n)
  _                     -> Nothing

pattern Number :: Word64 -> Object
pattern Number n <- (pattern' -> Just n)

-- | Translate an engine event into an hs-toxcore 'Event'.
event :: Loop -> Word64 -> [Object] -> IO [Event]
event loop kind fields = case (kind, fields) of
  (1, [Number status]) -> pure [SelfConnectionChanged (connection status)]
  (2, [Key pk, Number status]) -> pure [FriendConnectionChanged pk (connection status)]
  (3, [Key pk, ObjectBin message]) -> pure [FriendRequest pk message]
  (4, [Key pk, ObjectBool action, ObjectBin message]) -> pure [FriendMessage pk (messageType action) message]
  (5, [Key pk, Number n]) -> pure [FriendReadReceipt pk (fromIntegral n)]
  (6, [Key pk, ObjectBin name]) -> pure [FriendName pk name]
  (7, [Key pk, ObjectBin message]) -> pure [FriendStatusMessage pk message]
  (8, [Key pk, Number status]) -> pure [FriendStatus pk s | Just s <- [enumerated status]]
  (9, [Key pk, ObjectBool typing]) -> pure [FriendTyping pk typing]
  (10, [Key pk, Number fid, Number fileKind, Number size, ObjectBin fileId, ObjectBin name]) ->
    pure [FileReceive pk fid (fromIntegral fileKind) size fileId name]
  (11, [Key pk, Number fid, Number position, ObjectBin chunk]) ->
    pure [FileReceiveChunk pk fid position chunk]
  (12, [Key pk, Number fid, Number position, Number size]) ->
    pure [FileChunkRequest pk fid position (fromIntegral size)]
  (13, [Key pk, ObjectBool incoming, Number fid, Number control]) ->
    pure [FileControlChanged pk ((if incoming then Incoming else Outgoing) fid) c | Just c <- [enumerated control]]
  (14, [Key pk, ObjectBin packet]) -> pure [FriendLosslessPacket pk packet]
  (15, [Key pk, ObjectBin packet]) -> pure [FriendLossyPacket pk packet]
  (20, [Key pk, Number conferenceType, ObjectBin cookie]) -> pure [ConferenceInvite pk (fromIntegral conferenceType) cookie]
  (21, [ObjectBin c]) -> rememberConference names c >>= \cid -> pure [ConferenceConnected cid]
  (22, [ObjectBin c, ObjectBin k, ObjectBool action, ObjectBin message]) -> do
    cid <- rememberConference names c
    -- Ignore our own messages because conferences echo them back.
    pure [ConferenceMessage cid pk (messageType action) message | k /= loopSelf loop, Just pk <- [Sodium.decode k]]
  (23, [ObjectBin c, Key pk, ObjectBin name]) -> rememberConference names c >>= \cid -> pure [ConferencePeerName cid pk name]
  (24, [ObjectBin c]) -> rememberConference names c >>= \cid -> pure [ConferencePeerListChanged cid]
  (25, [ObjectBin c, by, ObjectBin title]) -> do
    cid <- rememberConference names c
    pure [ConferenceTitle cid (keyOf by) title]
  (27, [Key pk, ObjectBin invite, ObjectBin name]) -> pure [GroupInvite pk invite name]
  (28, [ObjectBin g]) -> pure [GroupSelfJoin (ChatId g)]
  (29, [ObjectBin g, Number reason]) -> pure [GroupJoinFail (ChatId g) (fromMaybe JoinFailUnknown (enumerated reason))]
  (30, [ObjectBin g, Key pk]) -> pure [GroupPeerJoin (ChatId g) pk]
  (31, [ObjectBin g, Key pk, Number reason, ObjectBin nick, ObjectBin message]) ->
    pure [GroupPeerExit (ChatId g) pk how nick message | Just how <- [enumerated reason]]
  (32, [ObjectBin g, Key pk, ObjectBin nick]) -> pure [GroupPeerName (ChatId g) pk nick]
  (33, [ObjectBin g, Key pk, Number status]) -> pure [GroupPeerStatus (ChatId g) pk (fromIntegral status)]
  (34, [ObjectBin g, by, ObjectBin topic]) -> other g by >>= \p -> pure [GroupTopic (ChatId g) p topic]
  (35, [ObjectBin g, Key pk, ObjectBool action, ObjectBin message, Number messageId]) ->
    pure [GroupMessage (ChatId g) pk (messageType action) message (fromIntegral messageId)]
  (36, [ObjectBin g, Key pk, ObjectBool action, ObjectBin message, Number messageId]) ->
    pure [GroupPrivateMessage (ChatId g) pk (messageType action) message (fromIntegral messageId)]
  (37, [ObjectBin g, Key pk, ObjectBin packet]) -> pure [GroupCustomPacket (ChatId g) pk packet]
  (38, [ObjectBin g, Key pk, ObjectBin packet]) -> pure [GroupCustomPrivatePacket (ChatId g) pk packet]
  (39, [ObjectBin g, source@(ObjectBin _), target@(ObjectBin _), Number action]) -> do
    by <- other g source
    to <- other g target
    pure [GroupModeration (ChatId g) by to how | Just how <- [enumerated action]]
  (40, [ObjectBin g, Number limit]) -> pure [GroupPeerLimit (ChatId g) (fromIntegral limit)]
  (41, [ObjectBin g, ObjectBool private]) -> pure [GroupPrivacy (ChatId g) private]
  (42, [ObjectBin g, ObjectBin password]) -> pure [GroupPassword (ChatId g) password]
  (43, [ObjectBin g, ObjectBool locked]) -> pure [GroupTopicLock (ChatId g) locked]
  (44, [ObjectBin g, Number voice]) -> pure [GroupVoiceState (ChatId g) v | Just v <- [enumerated voice]]
  (45, [ObjectBin g]) -> [] <$ modifyIORef' names (\known -> known { nameGroupSelf = Map.delete g (nameGroupSelf known) })
  -- 'Event' has no friend send-room constructor yet.
  (47, _) -> pure []
  (48, [ObjectBin g]) -> pure [GroupRolesChanged (ChatId g)]
  _ -> pure []
  where
    names = loopNames loop
    -- Map another group member to 'Just pk', or 'Nothing' for ourselves or
    -- when no key is given.
    other g = \case
      ObjectBin k -> do
        self <- Map.lookup g . nameGroupSelf <$> readIORef names
        pure $ if Just k == self then Nothing else Sodium.decode k
      _ -> pure Nothing

pattern Key :: PublicKey -> Object
pattern Key pk <- (keyOf -> Just pk)

keyOf :: Object -> Maybe PublicKey
keyOf = \case
  ObjectBin k -> Sodium.decode k
  _           -> Nothing

rememberGroupSelf :: IORef Names -> BS.ByteString -> BS.ByteString -> IO ()
rememberGroupSelf names g self = modifyIORef' names $ \n ->
  n { nameGroupSelf = Map.insert g self (nameGroupSelf n) }

rememberConference :: IORef Names -> BS.ByteString -> IO ConferenceId
rememberConference names raw = do
  let cid = ConferenceId (BS.drop 1 raw)
  modifyIORef' names $ \n -> n { nameConferences = Map.insert cid raw (nameConferences n) }
  pure cid

-- | Group metadata returned by the engine when we are in the group.
data Info = Info
  { infoName     :: BS.ByteString
  , infoTopic    :: BS.ByteString
  , infoSettings :: GroupSettings
  , infoSelf     :: BS.ByteString
  , infoRole     :: Role
  }

decodeInfo :: Object -> Maybe Info
decodeInfo = \case
  ObjectArray fields | [ObjectBin name, ObjectBin topic, ObjectBool private, Number limit, Number voice, ObjectBool locked
                       , ObjectBin password, ObjectBin self, ObjectBin _, Number role, Number _, ObjectBool _] <- Vector.toList fields ->
    Info name topic <$> (GroupSettings private password (fromIntegral limit) locked <$> enumerated voice) <*> pure self
      <*> enumerated role
  _ -> Nothing

info :: Loop -> FFI.Engine -> BS.ByteString -> IO (Maybe Info)
info loop engine chat = do
  parsed <- decodeInfo <$> request loop engine 52 [ObjectBin chat]
  forM_ parsed (rememberGroupSelf (loopNames loop) chat . infoSelf)
  pure parsed

-- | Other members of a group (key, nick, status, and role).
members :: Loop -> FFI.Engine -> BS.ByteString -> IO [(BS.ByteString, BS.ByteString, Word8, Role)]
members loop engine chat = request loop engine 53 [ObjectBin chat] >>= \case
  ObjectArray rows -> pure . flip mapMaybe (Vector.toList rows) $ \case
    ObjectArray row | [ObjectBin k, ObjectBin nick, Number role, Number status] <- Vector.toList row ->
      (k, nick, fromIntegral status,) <$> enumerated role
    _ -> Nothing
  _ -> pure []

-- | Decode collection sizes returned by opcode 92, ignoring the byte count.
decodeSizes :: Object -> [Size]
decodeSizes = \case
  ObjectArray rows -> mapMaybe decodeRow (Vector.toList rows)
  _                -> []
  where
    decodeRow = \case
      ObjectArray fields
        | [ObjectBin name, Number count, limitObj, _] <- Vector.toList fields
        , Just limit <- decodeOptWord limitObj ->
            Just (Size (decodeUtf8 name) (saturateInt count) (saturateInt <$> limit))
      _ -> Nothing
    saturateInt :: Word64 -> Int
    saturateInt n = fromIntegral (min n (fromIntegral (maxBound :: Int)))

-- | Decode UDP datagram counters from opcode 93. Layer counts are skipped
-- because they combine sent and received packets.
decodeTraffic :: Object -> [(Counted, Count)]
decodeTraffic = \case
  ObjectArray fields
    | [_, _, _, ObjectArray incoming, ObjectArray outgoing, _] <- Vector.toList fields ->
        mapMaybe (decodeEntry Sent) (Vector.toList outgoing)
          ++ mapMaybe (decodeEntry Received) (Vector.toList incoming)
  _ -> []
  where
    decodeEntry way = \case
      ObjectArray row
        | [Number kind, Number packets, Number bytes] <- Vector.toList row
        , kind <= fromIntegral (maxBound :: Word8)
        , packets > 0 ->
            Just (Packets way Udp (fromIntegral kind), Count packets bytes)
      _ -> Nothing

instance' :: Loop -> (PublicKey, Maybe SecretKey) -> Tox
instance' loop (pk, given) = Tox
  { kill = modifyMVar_ (loopKill loop) (\end -> pure () <$ end)
  , nextEvent = atomically ((Just <$> ((,) <$> readTQueue (loopEvents loop) <*> took loop 1)) `orElse` (Nothing <$ loopEnded loop))
      >>= maybe (throwIO ToxStopped) (\(taken, hasRoom) -> taken <$ when hasRoom (enqueue loop (tellRoom loop)))
  , bootstrap = \n -> ask $ \e -> atNode n (\ip port k -> step e opBootstrap [ObjectBin ip, word port, ObjectBin k])
  , addTcpRelay = \n -> ask $ \e -> atNode n (\ip port k -> step e opAddRelay [ObjectBin ip, word port, ObjectBin k])
  , selfConnectionStatus = ask $ \e -> ask' e opConnectionStatus [] >>= \case
      Number n -> pure (connection n)
      _        -> pure NotConnected
  , selfPublicKey = pk
  , selfSecretKey = maybe (ask (exportSecretKey loop)) pure given
  , selfAddress = ask $ \e -> asBin <$> ask' e opAddress []
  , selfGetNospam = ask $ \e -> BS.foldl' (\n b -> n `shiftL` 8 .|. fromIntegral b) 0 . asBin <$> ask' e opNospam []
  , selfSetNospam = \n -> ask $ \e ->
      step e opSetNospam [ObjectBin (BS.pack [fromIntegral (n `shiftR` s) | s <- [24, 16, 8, 0]])]
  , selfSetName = \name -> ask $ \e -> isOk <$> ask' e opSetName [ObjectBin name]
  , selfSetStatusMessage = \message -> ask $ \e -> isOk <$> ask' e opSetStatusMessage [ObjectBin message]
  , selfSetStatus = \status -> ask $ \e -> step e opSetStatus [word (fromEnum status)]
  , friendAdd = \address message -> ask $ \e ->
      decodeResult addError Nothing keyOf <$> ask' e opFriendAdd [ObjectBin address, ObjectBin message]
  , friendAddNoRequest = \friend -> ask $ \e ->
      decodeUnit addNoRequestError AlreadyFriend <$> ask' e opFriendAddNoRequest [key friend]
  , friendDelete = \friend -> ask $ \e -> isTrue <$> ask' e opFriendDelete [key friend]
  , friendSendMessage = \friend kind message -> ask $ \e ->
      decodeResult sendError SendQueueFull (fmap fromIntegral . pattern')
        <$> ask' e opFriendSendMessage [key friend, ObjectBool (kind == MessageAction), ObjectBin message]
  , friendSetTyping = \friend typing -> ask $ \e -> isTrue <$> ask' e opFriendSetTyping [key friend, ObjectBool typing]
  , friendSendLosslessPacket = \friend packet -> ask $ \e ->
      decodeUnit customError CustomSendQueueFull <$> ask' e opFriendSendLossless [key friend, ObjectBin packet]
  , friendQueueLosslessPacket = \friend packet -> tell $ \e -> step e opFriendSendLossless [key friend, ObjectBin packet]
  , friendQueueLossyPacket = \friend packet -> tell $ \e -> step e opFriendSendLossy [key friend, ObjectBin packet]
  , fileSend = \friend fileKind size fileId name -> ask $ \e -> do
      chosen <- maybe (randomByteString 32) pure fileId
      if BS.length chosen /= 32 then pure (Left FileBadState) else
        decodeResult fileSendError FileBadState pattern'
          <$> ask' e opFileSend [key friend, word fileKind, ObjectWord size, ObjectBin chosen, ObjectBin name]
  , fileControl = \friend ref control -> ask $ \e ->
      let (incoming, fid) = case ref of
            Incoming i -> (True, i)
            Outgoing i -> (False, i)
      in decodeUnit fileControlError FileBadState
        <$> ask' e opFileControl [key friend, ObjectBool incoming, ObjectWord fid, word (fromEnum control), ObjectWord 0]
  , fileSeek = \friend fid position -> ask $ \e ->
      decodeUnit fileControlError FileBadState
        <$> ask' e opFileControl [key friend, ObjectBool True, ObjectWord fid, ObjectWord 3, ObjectWord position]
  , fileSendChunk = \friend fid position chunk -> ask $ \e ->
      decodeUnit chunkError FileBadState
        <$> ask' e opFileSendChunk [key friend, ObjectWord fid, ObjectWord position, ObjectBin chunk]
  , conferenceNew = ask $ \e -> ask' e 10 [ObjectBool False] >>= traverse (rememberConference names) . okBin
  , conferenceInvite = \friend c -> ask $ \e -> inConference c False $ \cid -> isOk <$> ask' e 11 [ObjectBin cid, key friend]
  , conferenceJoin = \friend cookie -> ask $ \e ->
      ask' e 12 [key friend, ObjectBin cookie]
        >>= traverse (rememberConference names) . decodeResult joinError JoinFriendNotConnected asOptBin
  , conferenceDelete = \c -> ask $ \e -> inConference c False $ \cid -> do
      gone <- isOk <$> ask' e 13 [ObjectBin cid, ObjectBool True]
      gone <$ modifyIORef' names (\n -> n { nameConferences = Map.delete c (nameConferences n) })
  , conferenceSendMessage = \c kind message -> ask $ \e -> inConference c False $ \cid ->
      isOk <$> ask' e 14 [ObjectBin cid, ObjectBool (kind == MessageAction), ObjectBin message]
  , conferenceSetTitle = \c title -> ask $ \e -> inConference c False $ \cid -> isOk <$> ask' e 15 [ObjectBin cid, ObjectBin title]
  , conferenceTitle = \c -> ask $ \e -> inConference c Nothing $ \cid -> ask' e 18 [ObjectBin cid] >>= \case
      ObjectBin title -> pure (Just title)
      _               -> pure Nothing
  , conferencePeers = \c -> ask $ \e -> inConference c [] $ \cid -> ask' e 17 [ObjectBin cid] >>= \case
      ObjectArray rows -> pure . flip mapMaybe (Vector.toList rows) $ \case
        ObjectArray row | [ObjectBin k, ObjectBin name, ObjectBool _] <- Vector.toList row, Just peerKey <- Sodium.decode k ->
          Just (ConferencePeer peerKey name)
        _ -> Nothing
      _ -> pure []
  , conferenceSave = \c -> ask $ \e -> inConference c Nothing $ \cid ->
      asOptBin <$> ask' e opConferenceSaveOne [ObjectBin cid]
  , conferenceRestore = \bytes -> ask $ \e -> case decoded bytes of
      Nothing -> pure Nothing
      Just c -> ask' e 19 [] >>= \case
        ObjectArray ids | Just cid <- lookupId (Sodium.encode (PC.conferenceId c)) ids -> Just <$> rememberConference names cid
        _ -> pure Nothing
  , groupNew = \private name nick -> ask $ \e ->
      ask' e 30 [ObjectBool private, ObjectBin name, ObjectBin nick] >>= traverse (enterGroup e) . okBin
  , groupInviteFriend = \g friend -> ask $ \e -> isOk <$> ask' e 33 [ObjectBin (chatIdBytes g), key friend]
  , groupJoin = \chat nick password -> ask $ \e -> do
      let attempt operation name = decodeUnit acceptError AcceptFailed <$> ask' e operation [ObjectBin chat, ObjectBin name, ObjectBin password]
      joined <- attempt 31 nick
      -- Without a nick, we keep the old one.
      result <- if joined == Left AcceptAlreadyJoined then attempt 55 BS.empty else pure joined
      traverse (\() -> enterGroup e chat) result
  , groupInviteAccept = \friend invite nick password -> ask $ \e ->
      ask' e 32 [key friend, ObjectBin invite, ObjectBin nick, ObjectBin password]
        >>= traverse (enterGroup e) . decodeResult acceptError AcceptFailed asOptBin
  , groupSendMessage = \g kind message -> ask $ \e ->
      decodeResult groupSendError GroupSendNotConnected (fmap fromIntegral . pattern')
        <$> ask' e 36 [ObjectBin (chatIdBytes g), ObjectBool (kind == MessageAction), ObjectBin message]
  , groupSendPrivateMessage = \g p kind message -> ask $ \e ->
      decodeResult groupSendError GroupSendNotConnected (fmap fromIntegral . pattern')
        <$> ask' e 37 [ObjectBin (chatIdBytes g), key p, ObjectBool (kind == MessageAction), ObjectBin message]
  , groupSendCustomPacket = \g lossless packet -> ask $ \e ->
      decodeUnit groupSendError GroupSendNotConnected
        <$> ask' e 38 [ObjectBin (chatIdBytes g), ObjectBool lossless, ObjectBin packet]
  , groupSendCustomPrivatePacket = \g p lossless packet -> ask $ \e ->
      decodeUnit groupSendError GroupSendNotConnected
        <$> ask' e 39 [ObjectBin (chatIdBytes g), key p, ObjectBool lossless, ObjectBin packet]
  , groupSetTopic = \g topic -> setting g 42 [ObjectBin topic]
  , groupMayTopic = \g -> about g False $ \i -> mayTopic (groupTopicLock (infoSettings i)) (infoRole i)
  , groupSelfRole = \g -> about g Nothing (Just . infoRole)
  , groupSelfPublicKey = \g -> about g Nothing (Sodium.decode . infoSelf)
  , groupPeerCanSpeak = \g p -> ask $ \e -> do
      voice <- fmap (groupVoice . infoSettings) <$> info loop e (chatIdBytes g)
      role <- lookup (bytesOf p) . map (\(peerKey, _, _, r) -> (peerKey, r)) <$> members loop e (chatIdBytes g)
      pure (fromMaybe False (canSpeak <$> voice <*> role))
  , groupSettings = \g -> about g Nothing (Just . infoSettings)
  , groupTopic = \g -> about g Nothing (Just . infoTopic)
  , groupName = \g -> about g Nothing (Just . infoName)
  , groupSetNick = \g nick -> setting g 40 [ObjectBin nick]
  , groupSetStatus = \g status -> setting g 41 [word (fromEnum status)]
  , groupPeers = \g -> ask $ \e ->
      (\ms -> [GroupPeer peerKey nick status role | (k, nick, status, role) <- ms, Just peerKey <- [Sodium.decode k]])
        <$> members loop e (chatIdBytes g)
  , groupLeave = \g part -> setting g 34 [ObjectBin part]
  , groupSave = \g -> ask $ \e -> asOptBin <$> ask' e opGroupSaveOne [ObjectBin (chatIdBytes g)]
  , groupRestore = \saved -> ask $ \e -> ask' e 51 [] >>= \case
      ObjectArray ids | Just chat <- savedChatId saved >>= (`lookupId` ids) -> Just <$> enterGroup e chat
      _ -> pure Nothing
  , groupKickPeer = \g p -> moderating g p 45 []
  , groupSetRole = \g p role -> moderating g p 44 [word (fromEnum role)]
  , groupSetPassword = \g password -> setting g 48 [ObjectBin password]
  , groupSetPeerLimit = \g limit -> setting g 46 [word limit]
  , groupSetPrivacy = \g private -> setting g 47 [ObjectBool private]
  , groupSetTopicLock = \g locked -> setting g 50 [ObjectBool locked]
  , groupSetVoice = \g voice -> setting g 49 [word (fromEnum voice)]
  , sizes = ask $ \e -> do
      waiting <- roomWaiting <$> readTVarIO (loopRoom loop)
      -- One step can return more events than the client has room for.
      (Size "Events not taken yet" waiting (Just (2 * Hs.maxWaitingEvents)) :) . decodeSizes <$> ask' e opSizes []
  , timings = fmap lane <$> Lanes.lanes (loopLanes loop)
  , traffic = ask $ \e -> decodeTraffic <$> ask' e opMeasures []
  }
  where
    names = loopNames loop
    ask :: (FFI.Engine -> IO a) -> IO a
    ask = call loop
    tell = enqueue loop
    step = stepped loop
    ask' = request loop
    lane l = Lane (Lanes.laneCount l) (Lanes.laneTotal l) (Lanes.laneWorst l)
    -- Cache the local member key for later topic and moderation events.
    enterGroup e chat = ChatId chat <$ info loop e chat
    key = ObjectBin . bytesOf
    inConference :: ConferenceId -> a -> (BS.ByteString -> IO a) -> IO a
    inConference c none f = (Map.lookup c . nameConferences <$> readIORef names) >>= maybe (pure none) f
    -- Update a group setting and return whether the request succeeded.
    setting g operation arguments = ask $ \e -> isOk <$> ask' e operation (ObjectBin (chatIdBytes g) : arguments)
    moderating g p operation arguments = ask $ \e ->
      decodeUnit modError ModFailed <$> ask' e operation (ObjectBin (chatIdBytes g) : key p : arguments)
    about :: ChatId -> a -> (Info -> a) -> IO a
    about g none f = ask $ \e -> maybe none f <$> info loop e (chatIdBytes g)

-- | Find an engine ID ending with these bytes. Conference IDs have a 1-byte
-- type prefix.
lookupId :: BS.ByteString -> Vector.Vector Object -> Maybe BS.ByteString
lookupId wanted ids = case [i | ObjectBin i <- toList ids, wanted `BS.isSuffixOf` i, BS.length i - BS.length wanted <= 1] of
  i : _ -> Just i
  []    -> Nothing

word :: Integral a => a -> Object
word = ObjectWord . fromIntegral

asBin :: Object -> BS.ByteString
asBin = fromMaybe BS.empty . asOptBin

asOptBin :: Object -> Maybe BS.ByteString
asOptBin = \case
  ObjectBin b -> Just b
  _           -> Nothing

decodeUtf8 :: BS.ByteString -> Text.Text
decodeUtf8 = Text.decodeUtf8With lenientDecode

isTrue :: Object -> Bool
isTrue = (== ObjectBool True)

-- | Whether an engine result reply is @[true, _]@.
isOk :: Object -> Bool
isOk = \case
  ObjectArray parts | [ObjectBool True, _] <- Vector.toList parts -> True
  _                                                               -> False

-- | Decode an engine result reply (@[true, val]@ or @[false, code]@).
decodeResult :: (Word64 -> e) -> e -> (Object -> Maybe a) -> Object -> Either e a
decodeResult onError fallback decode = \case
  ObjectArray parts -> case Vector.toList parts of
    [ObjectBool True, value]        -> maybe (Left fallback) Right (decode value)
    [ObjectBool False, Number code] -> Left (onError code)
    _                               -> Left fallback
  _ -> Left fallback

decodeUnit :: (Word64 -> e) -> e -> Object -> Either e ()
decodeUnit onError fallback = decodeResult onError fallback (const (Just ()))

okBin :: Object -> Maybe BS.ByteString
okBin = hush . decodeResult (const ()) () asOptBin

addError :: Word64 -> Maybe AddFriendError
addError = \case
  0 -> Just MessageTooLong
  1 -> Just MessageEmpty
  2 -> Just OwnKey
  3 -> Just AlreadyFriend
  4 -> Just AlreadyFriend
  _ -> Nothing

addNoRequestError :: Word64 -> AddFriendError
addNoRequestError = \case
  2 -> OwnKey
  _ -> AlreadyFriend

sendError :: Word64 -> SendMessageError
sendError = \case
  0 -> SendFriendNotFound
  1 -> SendFriendNotConnected
  2 -> SendEmpty
  3 -> SendTooLong
  _ -> SendQueueFull

customError :: Word64 -> CustomPacketError
customError = \case
  0 -> CustomFriendNotFound
  1 -> CustomFriendNotConnected
  2 -> CustomEmpty
  3 -> CustomTooLong
  4 -> CustomInvalid
  _ -> CustomSendQueueFull

fileSendError :: Word64 -> FileError
fileSendError = \case
  0 -> FileFriendNotFound
  1 -> FileFriendNotConnected
  2 -> FileNameTooLong
  3 -> FileTooMany
  _ -> FileSendQueueFull

fileControlError :: Word64 -> FileError
fileControlError = \case
  0 -> FileFriendNotFound
  1 -> FileFriendNotConnected
  2 -> FileNotFound
  3 -> FileBadState
  4 -> FileBadChunk
  _ -> FileSendQueueFull

chunkError :: Word64 -> FileError
chunkError = \case
  0 -> FileFriendNotFound
  1 -> FileFriendNotConnected
  2 -> FileNotFound
  3 -> FileBadState
  4 -> FileBadChunk
  5 -> FileBadChunk
  _ -> FileSendQueueFull

joinError :: Word64 -> JoinError
joinError = \case
  3  -> JoinBadCookie
  4  -> JoinAlreadyJoined
  5  -> JoinTooMany
  10 -> JoinWrongType
  _  -> JoinFriendNotConnected

acceptError :: Word64 -> AcceptError
acceptError = \case
  6  -> AcceptBadNick
  8  -> AcceptBadInvite
  9  -> AcceptAlreadyJoined
  14 -> AcceptTooMany
  _  -> AcceptFailed

groupSendError :: Word64 -> GroupSendError
groupSendError = \case
  0  -> GroupSendNoGroup
  1  -> GroupSendNoPeer
  4  -> GroupSendEmpty
  5  -> GroupSendTooLong
  10 -> GroupSendNoVoice
  11 -> GroupSendNoVoice
  _  -> GroupSendNotConnected

modError :: Word64 -> ModError
modError = \case
  0  -> ModNoGroup
  1  -> ModNoPeer
  10 -> ModNotAllowed
  12 -> ModNoChange
  _  -> ModFailed

bytesOf :: PublicKey -> BS.ByteString
bytesOf = Sodium.encode

messageType :: Bool -> MessageType
messageType action = if action then MessageAction else MessageNormal

connection :: Word64 -> ConnectionStatus
connection = \case
  0 -> NotConnected
  1 -> ConnectedTcp
  _ -> ConnectedUdp

-- | Convert a numeric tag to an enum value. This assumes the engine uses the
-- same constructor order.
enumerated :: (Enum a, Bounded a) => Word64 -> Maybe a
enumerated n = result
  where
    result = if n <= fromIntegral (fromEnum (maxBound `asTypeOf` unwrap result)) then Just (toEnum (fromIntegral n)) else Nothing
    unwrap = fromMaybe minBound

atNode :: NodeInfo -> (BS.ByteString -> Word16 -> BS.ByteString -> IO a) -> IO a
atNode (NodeInfo _ (SocketAddress host (PortNumber port)) nodeKey) f = f (hostBytes host) port (bytesOf nodeKey)

-- | Encode an IP address as 4 (IPv4) or 16 (IPv6) bytes for the engine.
hostBytes :: Host.HostAddress -> BS.ByteString
hostBytes = \case
  Host.IPv4 a -> let (b1, b2, b3, b4) = Host.hostAddressToTuple a in BS.pack [b1, b2, b3, b4]
  Host.IPv6 (w1, w2, w3, w4) -> BS.pack [fromIntegral (w `shiftR` s) | w <- [w1, w2, w3, w4], s <- [24, 16, 8, 0]]

addressOf :: BS.ByteString -> Word16 -> Maybe SocketAddress
addressOf ip port = (`SocketAddress` PortNumber port) <$> case BS.unpack ip of
  [b1, b2, b3, b4] -> Just (Host.IPv4 (Host.tupleToHostAddress (b1, b2, b3, b4)))
  octets | length octets == 16, [w1, w2, w3, w4] <- words32 octets -> Just (Host.IPv6 (w1, w2, w3, w4))
  _ -> Nothing
  where
    words32 :: [Word8] -> [Word32]
    words32 [] = []
    words32 octets = foldl (\w b -> w `shiftL` 8 .|. fromIntegral b) 0 (take 4 octets) : words32 (drop 4 octets)
