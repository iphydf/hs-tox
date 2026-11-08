{-# LANGUAGE LambdaCase    #-}
{-# LANGUAGE StrictData    #-}
{-# LANGUAGE TupleSections #-}
-- | A network and a clock that a test makes up, for the laws of the 'Tox'
-- interface. Its nodes are 'Machine's: nothing in it runs on a thread, waits on
-- a socket or reads the time of day, so a scenario runs the same way each time
-- and as fast as the machine computes.
module Tox.Client.Toxcore.World
  ( simulated
  ) where

import           Control.Monad                      (forM, forM_, unless, when)
import qualified Data.ByteString                    as BS
import           Data.IORef                         (IORef, atomicModifyIORef',
                                                     modifyIORef', newIORef,
                                                     readIORef, writeIORef)
import           Data.List                          (partition, sortOn)
import qualified Data.Map.Strict                    as Map
import           Data.Maybe                         (catMaybes, isNothing)
import qualified Data.Set                           as Set
import           Data.Word                          (Word8)
import           Tox.Client.Toxcore
import           Tox.Client.Toxcore.Laws            (Harm, Peer (..),
                                                     World (..), harmed)
import qualified Tox.Core.Time                      as Time
import           Tox.Core.Time                      (Timestamp)
import           Tox.Network.Core.HostAddress       (HostAddress (..),
                                                     tupleToHostAddress)
import qualified Tox.Network.Core.NodeInfo          as NodeInfo
import           Tox.Network.Core.SocketAddress     (SocketAddress (..))
import           Tox.Network.Core.TransportProtocol (TransportProtocol (..))

data Net = Net
  { netClock   :: IORef Timestamp
  , netWire    :: IORef [(Timestamp, SocketAddress, Arrival)]
    -- ^ What is on its way, the next one first: when each arrives, and where.
  , netNodes   :: IORef (Map.Map SocketAddress Machine)
  , netNext    :: IORef Int
    -- ^ The number of the next node.
  , netKeys    :: IORef (Map.Map PublicKey SocketAddress)
    -- ^ Where the node of each key is.
  , netHarm    :: IORef [Waiting]
  , netHarmed  :: IORef Int
    -- ^ How many datagrams came to harm so far.
  , netCut     :: IORef (Set.Set (SocketAddress, SocketAddress))
    -- ^ The links that carry nothing, each in both directions.
  , netFrozen  :: IORef (Set.Set SocketAddress)
    -- ^ The nodes that don't run at the moment.
  , netWoken   :: IORef (Map.Map SocketAddress Int)
    -- ^ How many times each node woke up by itself.
  , netRelays  :: IORef (Set.Set SocketAddress)
    -- ^ The nodes that take streams.
  , netEnds    :: IORef (Map.Map Int End)
    -- ^ The ends of the streams that are open, by number.
  , netEnd     :: IORef Int
    -- ^ The number of the next end of a stream.
  , netCrashed :: IORef (Set.Set SocketAddress)
    -- ^ The nodes that crashed. No packet from them arrives.
  }

-- | What arrives at a node.
data Arrival
  = Packet SocketAddress BS.ByteString
    -- ^ A datagram from this address.
  | Flowing Int Flow
    -- ^ News of the stream with this number.

-- | One end of a stream: whose it is, and the other end if somebody took the
-- stream.
data End = End SocketAddress (Maybe (SocketAddress, Int))

-- | Harm that waits for its datagram: from where to where, of which kind if it
-- matters, and how many such datagrams still pass before it.
data Waiting = Waiting SocketAddress SocketAddress (Maybe Word8) Int Harm

-- | An address in a range that no library treats as a local network.
at :: Int -> SocketAddress
at n = SocketAddress (IPv4 $ tupleToHostAddress (198, 18, fromIntegral (n `div` 256), fromIntegral n)) 33445

-- | How long a datagram takes.
delay :: Time.TimeDiff
delay = Time.milliseconds 20

-- | How many datagrams wait in the socket of a node that doesn't run. The
-- others are lost.
socketRoom :: Int
socketRoom = 250

-- | How many nodes the network has before a scenario adds its own. Friends
-- find each other through nodes that are neither of them. Each of these nodes
-- is a relay as well.
bystanders :: Int
bystanders = 3

-- | A world for this many scenarios. Its nodes all know each other from the
-- start. The libraries take turns to run the nodes that only stand by.
simulated :: Int -> [Engine] -> IO World
simulated cases engines = do
  net <- Net <$> newIORef (Time.fromSeconds 1000) <*> newIORef [] <*> newIORef Map.empty <*> newIORef 1
    <*> newIORef Map.empty <*> newIORef [] <*> newIORef 0 <*> newIORef Set.empty <*> newIORef Set.empty <*> newIORef Map.empty <*> newIORef Set.empty <*> newIORef Map.empty <*> newIORef 0 <*> newIORef Set.empty
  relays <- forM (take bystanders (cycle engines)) (spawn net True NoSaveData [])
  pure World
    { worldCases = cases
    , worldSpawn = fmap fst . spawn net False NoSaveData []
    , worldRelays = map snd relays
    , worldPass = pass net . Time.milliseconds . fromIntegral
    , worldHarmed = readIORef (netHarmed net)
    , worldHarm = Just $ \from to kind nth harm -> between net from to $ \a b ->
        modifyIORef' (netHarm net) (Waiting a b kind (nth - 1) harm :)
    , worldCut = Just $ \one other cut -> between net one other $ \a b ->
        modifyIORef' (netCut net) (\links -> foldr (if cut then Set.insert else Set.delete) links [(a, b), (b, a)])
    , worldFreeze = Just $ \tox frozen -> between net tox tox $ \a _ -> do
        modifyIORef' (netFrozen net) ((if frozen then Set.insert else Set.delete) a)
        -- Read the socket first. The timers run later.
        unless frozen $ do
          now <- readIORef (netClock net)
          (waiting, wire) <- partition (\(t, to, _) -> to == a && t <= now) <$> readIORef (netWire net)
          writeIORef (netWire net) wire
          let (packets, streams) = partition (\(_, _, arriving) -> case arriving of Packet {} -> True; Flowing {} -> False) waiting
          forM_ (take socketRoom packets ++ streams) $ \(_, to, arriving) -> arrive net to arriving
    , worldWoken = Just $ \tox -> do
        keys <- readIORef (netKeys net)
        woken <- readIORef (netWoken net)
        pure (maybe 0 (\addr -> Map.findWithDefault 0 addr woken) (Map.lookup (selfPublicKey tox) keys))
    , worldStart = Just $ \saved kept -> fmap fst . spawn net False saved kept
    , worldRestart = Just $ \engine tox kept -> do
        secret <- selfSecretKey tox
        keys <- readIORef (netKeys net)
        forM_ (Map.lookup (selfPublicKey tox) keys) $ \addr -> modifyIORef' (netCrashed net) (Set.insert addr)
        kill tox
        fst <$> spawn net False (SecretKey secret) kept engine
    }

-- | Run with the addresses of two nodes.
between :: Net -> Tox -> Tox -> (SocketAddress -> SocketAddress -> IO ()) -> IO ()
between net one other act = do
  keys <- readIORef (netKeys net)
  forM_ ((,) <$> Map.lookup (selfPublicKey one) keys <*> Map.lookup (selfPublicKey other) keys) (uncurry act)

-- | Start a node, as a relay or not, with an identity and saved groups, and
-- return it with what another node needs to use it as a relay.
spawn :: Net -> Bool -> SaveData -> [(GroupKind, BS.ByteString)] -> Engine -> IO (Peer, NodeInfo)
spawn net relay saved kept engine = do
  n <- readIORef (netNext net)
  writeIORef (netNext net) (n + 1)
  start <- maybe (fail "this library can't run as a machine") pure (engineMachine engine)
  let wires = Wires
        { wireNow = readIORef (netClock net)
        , wireAddress = at n
        , wireSend = \to bytes -> do
            now <- readIORef (netClock net)
            harm <- atomicModifyIORef' (netHarm net) (meeting (at n) to bytes)
            cut <- severed net (at n) to
            forM_ harm $ \_ -> modifyIORef' (netHarmed net) (+ 1)
            unless cut . forM_ (maybe [(0, bytes)] (`harmed` bytes) harm) $ \(late, arriving) ->
              modifyIORef' (netWire net) . queued $
                (Time.addTime now (delay + Time.milliseconds (fromIntegral late)), to, Packet (at n) arriving)
        , wireOpen = \to -> do
            taken <- (&&) <$> (Set.member to <$> readIORef (netRelays net)) <*> (not <$> severed net (at n) to)
            ours <- number net
            if taken
              then do
                theirs <- number net
                modifyIORef' (netEnds net) (Map.insert ours (End (at n) (Just (to, theirs))) . Map.insert theirs (End to (Just (at n, ours))))
                later net to (Flowing theirs Accepted)
              else do
                modifyIORef' (netEnds net) (Map.insert ours (End (at n) Nothing))
                later net (at n) (Flowing ours Shut)
            pure ours
        , wireWrite = \ours bytes -> Map.lookup ours <$> readIORef (netEnds net) >>= \case
            Just (End _ (Just (to, theirs))) -> do
              cut <- severed net (at n) to
              unless cut $ later net to (Flowing theirs (Arrived bytes))
            _ -> pure ()
        , wireShut = \ours -> Map.lookup ours <$> readIORef (netEnds net) >>= \case
            Just (End _ other) -> do
              modifyIORef' (netEnds net) (Map.delete ours)
              forM_ other $ \(to, theirs) -> later net to (Flowing theirs Shut)
            Nothing -> pure ()
        }
      options = defaultOptions { optLocalDiscovery = False, optIpv6Enabled = False, optSeed = Just n
        , optTcpPort = if relay then Just 33445 else Nothing, optSaveData = saved }
  machine <- start options kept wires >>= either (fail . ("a machine didn't start: " <>) . show) pure
  others <- readIORef (netNodes net)
  forM_ (Map.elems others) $ \other -> do
    bootstrap (machineTox machine) (machineNode other)
    bootstrap (machineTox other) (machineNode machine)
  modifyIORef' (netNodes net) (Map.insert (at n) machine)
  modifyIORef' (netKeys net) (Map.insert (selfPublicKey (machineTox machine)) (at n))
  when relay $ modifyIORef' (netRelays net) (Set.insert (at n))
  -- A node that was stopped is gone from the network, and so are its streams.
  let tox = machineTox machine
      gone = tox { kill = do
        kill tox
        modifyIORef' (netNodes net) (Map.delete (at n))
        ends <- readIORef (netEnds net)
        forM_ (Map.toList ends) $ \case
          (ours, End owner other) | owner == at n -> do
            modifyIORef' (netEnds net) (Map.delete ours)
            forM_ other $ \(to, theirs) -> later net to (Flowing theirs Shut)
          _ -> pure () }
  pure (Peer gone (machineEvents machine), (machineNode machine) { NodeInfo.protocol = TCP })

-- | Put it behind everything that arrives no later, so that what is sent
-- first arrives first.
queued :: (Timestamp, SocketAddress, Arrival) -> [(Timestamp, SocketAddress, Arrival)] -> [(Timestamp, SocketAddress, Arrival)]
queued new wire = sooner ++ new : rest
  where
    (sooner, rest) = span ((<= arrival new) . arrival) wire
    arrival (time, _, _) = time

-- | Whether the link between two nodes is cut, or the first crashed.
severed :: Net -> SocketAddress -> SocketAddress -> IO Bool
severed net from to = (||) <$> (Set.member (from, to) <$> readIORef (netCut net)) <*> (Set.member from <$> readIORef (netCrashed net))

-- | A number for a new end of a stream. No two ends share one.
number :: Net -> IO Int
number net = atomicModifyIORef' (netEnd net) (\n -> (n + 1, n))

-- | Put something on its way to a node.
later :: Net -> SocketAddress -> Arrival -> IO ()
later net to arriving = do
  now <- readIORef (netClock net)
  modifyIORef' (netWire net) (queued (Time.addTime now delay, to, arriving))

-- | Count a datagram against the harm that waits for one like it, and return
-- the harm that it meets. Harm is used up when it happens.
meeting :: SocketAddress -> SocketAddress -> BS.ByteString -> [Waiting] -> ([Waiting], Maybe Harm)
meeting from to bytes = foldr count ([], Nothing)
  where
    count waiting@(Waiting a b kind left harm) (kept, met)
      | (a, b) /= (from, to) || maybe False ((/= fmap fst (BS.uncons bytes)) . Just) kind = (waiting : kept, met)
      | left == 0 && isNothing met = (kept, Just harm)
      | otherwise = (Waiting a b kind (max 0 (left - 1)) harm : kept, met)

-- | Let this much time pass: deliver each datagram and wake each node when its
-- time has come, in order.
pass :: Net -> Time.TimeDiff -> IO ()
pass net time = do
  end <- (`Time.addTime` time) <$> readIORef (netClock net)
  let go = do
        frozen <- readIORef (netFrozen net)
        (held, wire) <- break (\(_, to, _) -> Set.notMember to frozen) <$> readIORef (netWire net)
        nodes <- (`Map.withoutKeys` frozen) <$> readIORef (netNodes net)
        dues <- fmap catMaybes . forM (Map.toList nodes) $ \(addr, machine) -> fmap (, Left addr) <$> machineDue machine
        let arrivals = [ (t, Right (to, arriving)) | (t, to, arriving) <- take 1 wire ]
        case sortOn fst (arrivals ++ dues) of
          (t, next) : _ | t <= end -> do
            now <- readIORef (netClock net)
            when (t > now) $ writeIORef (netClock net) t
            case next of
              Left addr -> do
                modifyIORef' (netWoken net) (Map.insertWith (+) addr 1)
                mapM_ machineTick (Map.lookup addr nodes)
              Right (to, arriving) -> writeIORef (netWire net) (held ++ drop 1 wire) >> arrive net to arriving
            go
          _ -> do
            now <- readIORef (netClock net)
            unless (end < now) $ writeIORef (netClock net) end
  go

-- | Deliver a datagram or the news of a stream to a node.
arrive :: Net -> SocketAddress -> Arrival -> IO ()
arrive net to arriving = do
  nodes <- readIORef (netNodes net)
  forM_ (Map.lookup to nodes) $ \machine -> case arriving of
    Packet from bytes -> machineDeliver machine from bytes
    Flowing stream flow -> do
      -- A stream that was shut meanwhile has no news.
      open <- Map.member stream <$> readIORef (netEnds net)
      when open $ do
        when (flow == Shut) $ modifyIORef' (netEnds net) (Map.delete stream)
        machineStream machine stream flow
