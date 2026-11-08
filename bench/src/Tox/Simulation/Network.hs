{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE StrictData #-}
-- | Run Tox nodes in a simulated network with lines and NATs. This works with
-- all libraries. We never wait for real time, and runs with the same seed are
-- identical.
module Tox.Simulation.Network
  ( Network
  , newNetwork
  , networkClock
  , time
  , pass
    -- * Places
  , Access (..)
  , Nat (..)
  , server
  , Place
  , newPlace
  , setAccess
  , placeQueue
  , across
    -- * Nodes
  , Node
  , nodeTox
  , nodeInfo
  , nodeInside
  , StartNode (..)
  , startNode
  , stopNode
  , gone
  , move
  , renumber
  , using
  , answering
  , readEvery
    -- * Resource usage
  , Usage (..)
  , usage
    -- * Other people
  , upload
  , download
    -- * Watching
  , Seen (..)
  , watch
  ) where

import           Control.Monad                      (forM_, unless, when)
import qualified Data.ByteString                    as BS
import qualified Data.IntMap.Strict                 as IntMap
import           Data.IORef                         (IORef, modifyIORef',
                                                     newIORef, readIORef,
                                                     writeIORef)
import           Data.List.NonEmpty                 (NonEmpty (..))
import           Data.Map.Strict                    (Map)
import qualified Data.Map.Strict                    as Map
import           Data.Maybe                         (fromMaybe, listToMaybe)
import           Data.Sequence                      (Seq, ViewL (..), viewl,
                                                     (<|), (|>))
import qualified Data.Sequence                      as Seq
import           Data.Word                          (Word64, Word8)
import           System.CPUTime                     (getCPUTime)
import qualified Tox.Client.Toxcore                 as Stream (Flow (..))
import           Tox.Client.Toxcore                 hiding (Flow (..))
import qualified Tox.Core.Time                      as Tox
import           Tox.Network.Core.HostAddress       (HostAddress (..),
                                                     tupleToHostAddress)
import qualified Tox.Network.Core.NodeInfo          as NodeInfo
import           Tox.Network.Core.PortNumber        (PortNumber)
import           Tox.Network.Core.SocketAddress     (SocketAddress (..))
import           Tox.Network.Core.TransportProtocol (TransportProtocol (..))
import           Tox.Simulation.Clock
import           Tox.Simulation.Flow
import           Tox.Simulation.Line                (Fate (..), Line, Queue,
                                                     Time, dice, emptyQueue,
                                                     offer, perfect, sec,
                                                     waiting)

data Network = Network
  { networkClock   :: Clock
  , networkSeed    :: Word64
  , networkNodes   :: IORef (Map HostAddress Node)
    -- ^ Nodes by public address.
  , networkCount   :: IORef Int
    -- ^ Counter for places and streams.
  , networkStreams :: IORef (IntMap.IntMap Stream)
    -- ^ The open ends of streams.
  , networkWatch   :: IORef (Seen -> IO ())
  }

newNetwork :: Word64 -> IO Network
newNetwork seed = Network <$> newClock <*> pure seed <*> newIORef Map.empty <*> newIORef 0 <*> newIORef IntMap.empty <*> newIORef (const (pure ()))

time :: Network -> IO Time
time = now . networkClock

-- | Let time pass until the condition is true or the time is over.
pass :: Network -> Time -> IO Bool -> IO ()
pass network wait done = time network >>= \t -> passUntil (networkClock network) (t + wait) done

count :: Network -> IO Int
count network = do
  n <- readIORef (networkCount network)
  writeIORef (networkCount network) $! n + 1
  pure n

--------------------------------------------------------------------------------

-- | Internet access at home or on a phone.
data Access = Access
  { accessUp   :: Line
  , accessDown :: Line
  , accessNat  :: Nat
  }

data Nat
  = Open
    -- ^ A public address.
  | Cone
    -- ^ A home router. It uses the same port for all targets and only accepts
    -- replies.
  | Symmetric
    -- ^ Common in mobile networks. It uses a new port for each target.
  | NoUdp
    -- ^ A firewall that drops all datagrams.
  deriving (Eq, Show)

-- | The access of a server.
server :: Access
server = Access perfect perfect Open

-- | Timeout for unused ports.
natTimeout :: Nat -> Time
natTimeout nat = if nat == Symmetric then sec 60 else sec 120

data Pipe = Pipe
  { pipeSeed  :: Word64
  , pipeLine  :: IORef Line
  , pipeQueue :: IORef Queue
  }

-- | An internet connection that several people can share.
data Place = Place
  { placeNat  :: Nat
  , placeHost :: HostAddress
  , placeUp   :: Pipe
  , placeDown :: Pipe
  , placePort :: IORef (Map PortNumber (Map SocketAddress Time))
    -- ^ NAT ports with the last send time for each target.
  }

newPlace :: Network -> Access -> IO Place
newPlace network (Access up down nat) = do
  n <- count network
  let pipe k line = Pipe (2 * (networkSeed network * 1000003 + fromIntegral n) + k) <$> newIORef line <*> newIORef emptyQueue
  Place nat (host 19 n) <$> pipe 0 up <*> pipe 1 down <*> newIORef Map.empty

-- | An address in a range that no library takes for a local network.
host :: Word8 -> Int -> HostAddress
host range n = IPv4 (tupleToHostAddress (198, range, fromIntegral (n `div` 256), fromIntegral n))

-- | Change the lines of a place (e.g. for a tunnel). This doesn't change the
-- NAT.
setAccess :: Place -> Access -> IO ()
setAccess place access = do
  writeIORef (pipeLine (placeUp place)) (accessUp access)
  writeIORef (pipeLine (placeDown place)) (accessDown access)

-- | Get the waiting time for a new packet.
placeQueue :: Network -> Place -> IO Time
placeQueue network place = waiting <$> time network <*> readIORef (pipeQueue (placeUp place))

-- | Send a packet through a line and run the action if it arrives.
through :: Network -> Pipe -> Carry
through network pipe size act = do
  t <- time network
  line <- readIORef (pipeLine pipe)
  (fate, queue) <- offer (pipeSeed pipe) line t size <$> readIORef (pipeQueue pipe)
  writeIORef (pipeQueue pipe) queue
  case fate of
    Arrives later -> at (networkClock network) later act
    _             -> pure ()

-- | Send a packet from one place to another without a node.
across :: Network -> Place -> Place -> Carry
across network from to size = through network (placeUp from) size . through network (placeDown to) size

--------------------------------------------------------------------------------

-- | A Tox instance somewhere.
data Node = Node
  { nodeMachine :: Machine
  , nodeInfo    :: NodeInfo
    -- ^ Info for bootstrapping from this node.
  , nodeInside  :: SocketAddress
  , nodeAhead   :: Time
    -- ^ Real machines start at different times. We add this to the simulated time.
  , nodePlace   :: IORef Place
  , nodeRelay   :: Bool
  , nodeOut     :: IORef [Node -> IO ()]
    -- ^ Packets that the library sent during the current call (newest first).
  , nodeAlarm   :: Alarm
  , nodeAnswer  :: IORef (Event -> IO ())
  , nodeUsage   :: IORef Usage
  , nodeLast    :: IORef (Maybe Time)
    -- ^ The time of the last packet, if any.
  , nodeReads   :: IORef (Maybe (Time, Int))
    -- ^ Read interval and batch limit. Normally we deliver immediately.
  , nodeInbox   :: IORef (Map Time [Datagram])
    -- ^ Datagrams waiting for each read, newest first.
  , nodeGone    :: IORef Bool
  }

nodeTox :: Node -> Tox
nodeTox = machineTox . nodeMachine

-- | Resource usage of a node.
data Usage = Usage
  { usageWakes     :: Int
    -- ^ Timer firings, not operating system wake-ups.
  , usageSent      :: Int
  , usageReceived  :: Int
    -- ^ Packets.
  , usageBytesOut  :: Int
  , usageBytesIn   :: Int
    -- ^ This includes headers of IP, UDP, and TCP.
  , usageRadio     :: Time
    -- ^ Modelled radio time up to the instant of the snapshot.
  , usageWork      :: Double
    -- ^ Seconds of CPU time in the backend and client callbacks.
  , usageDatagrams :: Int
  , usageBatches   :: Int
    -- ^ UDP datagrams and calls that delivered them to the backend.
  } deriving (Eq, Show)

-- | The stored counter ends at the last packet. Include just the part of its
-- tail that has elapsed, so subtracting two snapshots counts neither the time
-- before the first snapshot nor the time after the second.
usage :: Network -> Node -> IO Usage
usage network node = do
  t <- time network
  lastPacket <- readIORef (nodeLast node)
  u <- readIORef (nodeUsage node)
  let elapsed = maybe 0 (min radioTail . (t -)) lastPacket
  pure u { usageRadio = usageRadio u + elapsed }

-- | Mobile radios stay active for a while after a packet.
radioTail :: Time
radioTail = sec 10

data Direction = Out | In

tally :: Network -> Node -> Direction -> Int -> IO ()
tally network node direction size = do
  u <- usage network node
  time network >>= writeIORef (nodeLast node) . Just
  writeIORef (nodeUsage node) $! case direction of
    Out -> u { usageSent = usageSent u + 1, usageBytesOut = usageBytesOut u + size }
    In  -> u { usageReceived = usageReceived u + 1, usageBytesIn = usageBytesIn u + size }

data StartNode = StartNode
  { startEngine :: Engine
  , startSave   :: SaveData
  , startRelay  :: Bool
    -- ^ Run a TCP relay.
  , startSeed   :: Int
    -- ^ Used to generate keys.
  }

startNode :: Network -> Place -> StartNode -> IO Node
startNode network place (StartNode engine save relay seed) = do
  n <- count network
  nodes <- readIORef (networkNodes network)
  when (Map.member (placeHost place) nodes) $ fail "only one node fits in a place"
  start <- maybe (fail "this library can't run without sockets") pure (engineMachine engine)
  out <- newIORef []
  let ahead = floor (dice (networkSeed network) 20 seed * fromIntegral (sec 100))
      inside = SocketAddress (if placeNat place == Open then placeHost place else host 18 n) 33445
      options = defaultOptions
        { optLocalDiscovery = False, optIpv6Enabled = False, optSeed = Just seed, optSaveData = save
        , optTcpPort = if relay then Just 33445 else Nothing }
      later act = modifyIORef' out (act :)
      wires = Wires
        { wireNow = stamp ahead <$> time network
        , wireAddress = inside
        , wireSend = \to bytes -> later (\node -> datagram network node to bytes)
        , wireOpen = \to -> count network >>= \stream -> stream <$ later (\node -> openStream network node stream to)
        , wireWrite = \stream bytes -> later (\_ -> readIORef (networkStreams network) >>= mapM_ (`streamWrite` bytes) . IntMap.lookup stream)
        , wireShut = \stream -> later (\_ -> closeStream network stream)
        }
  machine <- start options [] wires >>= either (fail . ("a node didn't start: " <>) . show) pure
  node <- Node machine ((machineNode machine) { NodeInfo.address = SocketAddress (placeHost place) 33445 }) inside ahead <$> newIORef place <*> pure relay
    <*> pure out <*> newAlarm <*> newIORef (const (pure ())) <*> newIORef (Usage 0 0 0 0 0 0 0 0 0)
    <*> newIORef Nothing <*> newIORef Nothing <*> newIORef Map.empty <*> newIORef False
  modifyIORef' (networkNodes network) (Map.insert (placeHost place) node)
  settle network node
  pure node

-- | Convert the simulated time to the time of a machine. It doesn't start at 0.
stamp :: Time -> Time -> Tox.Timestamp
stamp ahead t = Tox.addTime origin (fromIntegral ((ahead + t) * 1000))

origin :: Tox.Timestamp
origin = Tox.fromSeconds 1000

-- | Convert back and round up. Otherwise, a node could wake up too early.
unstamp :: Time -> Tox.Timestamp -> Time
unstamp ahead t = if stamp ahead whole < t then whole + 1 else whole
  where whole = fromIntegral (Tox.timestampToMicroseconds t) - fromIntegral (Tox.timestampToMicroseconds origin) - ahead

-- | Stop a node without telling anybody. Phones do this when they kill an app.
stopNode :: Network -> Node -> IO ()
stopNode network node = do
  writeIORef (nodeGone node) True
  writeIORef (nodeInbox node) Map.empty
  place <- readIORef (nodePlace node)
  modifyIORef' (networkNodes network) (Map.delete (placeHost place))
  setAlarm (networkClock network) (nodeAlarm node) Nothing (pure ())
  streamsOf network node >>= mapM_ (closeStream network)
  kill (nodeTox node)

-- | Check whether we stopped the node.
gone :: Node -> IO Bool
gone = readIORef . nodeGone

-- | Set the event handler of the client.
answering :: Node -> (Event -> IO ()) -> IO ()
answering node = writeIORef (nodeAnswer node)

-- | Call the library from the client.
using :: Network -> Node -> (Tox -> IO a) -> IO a
using network node act = calling node (act (nodeTox node)) >>= \result -> result <$ settle network node

-- | Time the endpoint call, not the subsequent trip through the network.
calling :: Node -> IO a -> IO a
calling node act = do
  begins <- getCPUTime
  result <- act
  ends <- getCPUTime
  modifyIORef' (nodeUsage node) (\u -> u { usageWork = usageWork u + fromIntegral (ends - begins) / 1e12 })
  result <$ collect node

collect :: Node -> IO ()
collect node = do
  out <- readIORef (nodeOut node)
  unless (null out) $ writeIORef (nodeOut node) [] >> mapM_ ($ node) (reverse out)

-- | Handle new events and set the timer for the next wake-up. We do this after
-- every call to the library.
settle :: Network -> Node -> IO ()
settle network node = gone node >>= \over -> unless over events
  where
    events = collect node >> calling node (machineEvents (nodeMachine node)) >>= \case
      [] -> do
        due <- machineDue (nodeMachine node)
        setAlarm (networkClock network) (nodeAlarm node) (unstamp (nodeAhead node) <$> due) $ do
          modifyIORef' (nodeUsage node) (\u -> u { usageWakes = usageWakes u + 1 })
          calling node (machineTick (nodeMachine node))
          settle network node
      news -> do
        answer <- readIORef (nodeAnswer node)
        calling node (mapM_ answer news)
        events

-- | Move a node to another place. The system closes its streams. Relays don't
-- notice this.
move :: Network -> Node -> Place -> IO ()
move network node place = do
  renumber network node place
  streamsOf network node >>= mapM_ (\stream -> hear network node stream Stream.Shut)
  settle network node

-- | Give the router of a node a new address. This is like 'move', but the node doesn't
-- notice it either. All packets on its old streams get lost.
renumber :: Network -> Node -> Place -> IO ()
renumber network node place = do
  old <- readIORef (nodePlace node)
  modifyIORef' (networkNodes network) (Map.insert (placeHost place) node . Map.delete (placeHost old))
  writeIORef (nodePlace node) place
  writeIORef (nodeInbox node) Map.empty

--------------------------------------------------------------------------------

-- | An outgoing datagram.
data Seen = Seen
  { seenAt     :: Time
  , seenFrom   :: SocketAddress
  , seenTo     :: SocketAddress
  , seenPacket :: BS.ByteString
  }

-- | Call a function for each outgoing datagram.
watch :: Network -> (Seen -> IO ()) -> IO ()
watch network = writeIORef (networkWatch network)

datagram :: Network -> Node -> SocketAddress -> BS.ByteString -> IO ()
datagram network node to bytes = do
  t <- time network
  readIORef (networkWatch network) >>= \look -> look (Seen t (nodeInside node) to bytes)
  place <- readIORef (nodePlace node)
  leaving t place to >>= mapM_ (\source -> do
    tally network node Out size
    through network (placeUp place) size $
      Map.lookup target <$> readIORef (networkNodes network) >>= mapM_ (\other -> do
        there <- readIORef (nodePlace other)
        later <- time network
        inside <- entering later there source to
        when inside . through network (placeDown there) size $ do
          moved <- (/= placeHost there) . placeHost <$> readIORef (nodePlace other)
          over <- gone other
          unless (moved || over) $ do
            tally network other In size
            receive network other (source, bytes)))
  where
    SocketAddress target _ = to
    -- With the headers of IPv4 and UDP.
    size = BS.length bytes + 28

type Datagram = (SocketAddress, BS.ByteString)

-- | Read UDP on fixed clock boundaries, passing at most this many datagrams
-- to the backend at once. A limit of one models the same reads without batching.
readEvery :: Node -> Time -> Int -> IO ()
readEvery node interval limit
  | interval <= 0 || limit <= 0 = fail "the read interval and batch size must be positive"
  | otherwise = writeIORef (nodeReads node) (Just (interval, limit))

receive :: Network -> Node -> Datagram -> IO ()
receive network node packet = readIORef (nodeReads node) >>= \case
  Nothing -> deliver (pure packet)
  Just (interval, limit) -> do
    t <- time network
    -- An arrival exactly on a boundary belongs to the next read, even if
    -- the clock happens to run the arrival before the previous read.
    let ready = (t `div` interval + 1) * interval
    pendingReads <- readIORef inbox
    writeIORef inbox $! Map.insertWith (++) ready [packet] pendingReads
    unless (Map.member ready pendingReads) $ at (networkClock network) ready $ do
      queued <- readIORef inbox
      writeIORef inbox $! Map.delete ready queued
      batches limit (reverse (Map.findWithDefault [] ready queued))
  where
    inbox = nodeInbox node
    batches _ [] = pure ()
    batches limit (first : rest) = do
      let (more, later) = splitAt (limit - 1) rest
      deliver (first :| more)
      batches limit later
    deliver packets = do
      modifyIORef' (nodeUsage node) $ \u -> u
        { usageDatagrams = usageDatagrams u + length packets
        , usageBatches = usageBatches u + 1 }
      calling node (machineDeliver (nodeMachine node) packets)
      settle network node

-- | Get the public source address for a datagram. Returns nothing if the
-- firewall drops it.
leaving :: Time -> Place -> SocketAddress -> IO (Maybe SocketAddress)
leaving t place to = case placeNat place of
  Open      -> pure (Just (SocketAddress (placeHost place) 33445))
  NoUdp     -> pure Nothing
  Cone      -> mapped (const True)
  Symmetric -> mapped (Map.member to)
  where
    mapped fits = do
      ports <- usable t place
      let port = fromMaybe (maybe 20000 ((+ 1) . fst) (Map.lookupMax ports)) (listToMaybe [ p | (p, targets) <- Map.toList ports, fits targets ])
      writeIORef (placePort place) (Map.insertWith Map.union port (Map.singleton to t) ports)
      pure (Just (SocketAddress (placeHost place) port))

-- | Get all NAT ports that didn't time out.
usable :: Time -> Place -> IO (Map PortNumber (Map SocketAddress Time))
usable t place = Map.filter (not . Map.null) . Map.map (Map.filter (> t - natTimeout (placeNat place))) <$> readIORef (placePort place)

-- | Check whether the NAT accepts a datagram.
entering :: Time -> Place -> SocketAddress -> SocketAddress -> IO Bool
entering t place source (SocketAddress _ port) = case placeNat place of
  Open  -> pure (port == 33445)
  NoUdp -> pure False
  _     -> maybe False (Map.member source) . Map.lookup port <$> usable t place

--------------------------------------------------------------------------------

-- | One end of a TCP connection.
data Stream = Stream
  { streamNode  :: Node
  , streamWrite :: BS.ByteString -> IO ()
  , streamEnd   :: IO ()
    -- ^ Close the stream after sending all data.
  }

streamsOf :: Network -> Node -> IO [Int]
streamsOf network node = map fst . filter ((== nodeInside node) . nodeInside . streamNode . snd) . IntMap.toList <$> readIORef (networkStreams network)

-- | Close a stream. We don't tell the node about it.
closeStream :: Network -> Int -> IO ()
closeStream network number = do
  streams <- readIORef (networkStreams network)
  writeIORef (networkStreams network) (IntMap.delete number streams)
  mapM_ streamEnd (IntMap.lookup number streams)

-- | Tell a node about its stream. We ignore this for closed streams.
hear :: Network -> Node -> Int -> Stream.Flow -> IO ()
hear network node number news = do
  open <- IntMap.member number <$> readIORef (networkStreams network)
  when open $ do
    when (news == Stream.Shut) $ modifyIORef' (networkStreams network) (IntMap.delete number)
    calling node (machineStream (nodeMachine node) number news)
    settle network node

-- | Size of the packets to open or close a connection.
control :: Int
control = 60

-- | Open a stream to a relay. We try again without a reply and give up after a
-- minute.
openStream :: Network -> Node -> Int -> SocketAddress -> IO ()
openStream network node ours (SocketAddress target _) = do
  theirs <- count network
  nodes <- readIORef (networkNodes network)
  answered <- newIORef False
  over <- newIORef False
  early <- newIORef Seq.empty
  here <- readIORef (nodePlace node)
  case Map.lookup target nodes of
    Just relay | nodeRelay relay -> do
      there <- between network node relay
      back <- between network relay node
      (write, end) <- half network there back (hear network relay theirs)
      (writeBack, endBack) <- half network back there (hear network node ours)
      accepted <- newIORef False
      let knock tries = readIORef answered >>= \known -> readIORef over >>= \closed -> unless (known || closed) $
            if tries > (5 :: Int) then hear network node ours Stream.Shut else do
              there control $ do
                new <- not <$> readIORef accepted
                when new $ do
                  writeIORef accepted True
                  modifyIORef' (networkStreams network) (IntMap.insert theirs (Stream relay writeBack endBack))
                  hear network relay theirs Stream.Accepted
                back control $ readIORef answered >>= \again -> unless again $ do
                  writeIORef answered True
                  readIORef early >>= mapM_ write
              after (networkClock network) (sec (2 ^ tries)) (knock (tries + 1))
          stream = Stream node
            (\bytes -> readIORef answered >>= \known -> if known then write bytes else modifyIORef' early (|> bytes))
            (writeIORef over True >> end)
      modifyIORef' (networkStreams network) (IntMap.insert ours stream)
      knock 0
    _ -> do
      modifyIORef' (networkStreams network) (IntMap.insert ours (Stream node (const (pure ())) (pure ())))
      -- The other system refuses the connection because there's no relay.
      through network (placeUp here) control . through network (placeDown here) control $ hear network node ours Stream.Shut

-- | Create one direction of a stream. Returns functions to write to it and to
-- close it.
half :: Network -> Carry -> Carry -> (Stream.Flow -> IO ()) -> IO (BS.ByteString -> IO (), IO ())
half network there back tell = do
  waits <- newIORef Seq.empty
  ends <- newIORef False
  flow <- newFlow (networkClock network) there back $ \n -> do
    (come, rest) <- splitBytes n <$> readIORef waits
    writeIORef waits rest
    tell (Stream.Arrived come)
    ending <- readIORef ends
    when (ending && Seq.null rest) $ tell Stream.Shut
  let write bytes = unless (BS.null bytes) $ modifyIORef' waits (|> bytes) >> push flow (BS.length bytes)
      end = do
        writeIORef ends True
        nothing <- Seq.null <$> readIORef waits
        when nothing $ there control (tell Stream.Shut)
  pure (write, end)

-- | Take the given number of bytes from the front.
splitBytes :: Int -> Seq BS.ByteString -> (BS.ByteString, Seq BS.ByteString)
splitBytes = go []
  where
    go taken n waits = case viewl waits of
      bytes :< rest
        | n <= 0 -> (BS.concat (reverse taken), waits)
        | BS.length bytes <= n -> go (bytes : taken) (n - BS.length bytes) rest
        | (a, b) <- BS.splitAt n bytes -> (BS.concat (reverse (a : taken)), b <| rest)
      EmptyL -> (BS.concat (reverse taken), waits)

-- | Connect two nodes for a stream. All packets get lost after one of them has
-- moved.
between :: Network -> Node -> Node -> IO Carry
between network from to = do
  here <- readIORef (nodePlace from)
  there <- readIORef (nodePlace to)
  let still node place = (\over current -> not over && placeHost current == placeHost place) <$> gone node <*> readIORef (nodePlace node)
  pure $ \size act -> still from here >>= \leaves -> when leaves $ do
    tally network from Out size
    across network here there size $
      still to there >>= \arrives -> when arrives $ tally network to In size >> act

--------------------------------------------------------------------------------

-- | Start an endless upload by somebody else (e.g. a backup). Returns an action
-- to get the number of bytes that arrived.
upload :: Network -> Place -> IO (IO Int)
upload network place = do
  arrived <- newIORef 0
  flow <- newFlow (networkClock network) (through network (placeUp place)) (through network (placeDown place)) (\n -> modifyIORef' arrived (+ n))
  push flow (10 ^ (15 :: Int))
  pure (readIORef arrived)

-- | Start a video stream for somebody else with the given speed in Mbit/s. It
-- loads four seconds at a time.
download :: Network -> Place -> Double -> IO ()
download network place speed = do
  flow <- newFlow (networkClock network) (through network (placeDown place)) (through network (placeUp place)) (const (pure ()))
  let piece = push flow (round (speed * 1000000 / 8 * 4)) >> after (networkClock network) (sec 4) piece
  piece
