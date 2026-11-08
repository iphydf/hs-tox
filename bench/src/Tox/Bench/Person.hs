{-# LANGUAGE StrictData #-}
-- | People with a Tox client on the simulated network.
module Tox.Bench.Person
  ( Stage
  , newStage
  , serverCount
  , stageNetwork
  , stageServers
  , Person
  , personNode
  , personClient
  , personKey
  , newPerson
  , restart
  , befriend
  , add
  , does
  , acts
  , talk
  ) where

import           Control.Monad                      (forM_, unless, when)
import           Data.List                          (tails)
import           Data.Word                          (Word64)
import           Tox.Bench.Client
import           Tox.Client.Toxcore
import           Tox.Client.Toxcore.C               (cToxcore)
import qualified Tox.Network.Core.NodeInfo          as NodeInfo
import           Tox.Network.Core.TransportProtocol (TransportProtocol (..))
import           Tox.Simulation.Clock               (after)
import           Tox.Simulation.Line                (Time, ms, sec)
import           Tox.Simulation.Network

-- | A network with the public nodes that everybody starts from.
data Stage = Stage
  { stageNetwork :: Network
  , stageServers :: [Node]
  , stageRelays  :: [Node]
  }

-- | The public nodes of the real network run c-toxcore, so these do as well.
--
-- We need enough of them. A node announces itself to 12 others and keeps
-- searching if it can't find that many. With only 5 servers, everybody had ten
-- times as much traffic.
newStage :: Word64 -> IO Stage
newStage seed = do
  network <- newNetwork seed
  servers <- mapM (\n -> newPlace network server >>= \place -> startNode network place (StartNode cToxcore NoSaveData (n <= relays) n)) [1 .. serverCount]
  forM_ [ (a, b) | a : others <- tails servers, b <- others ] $ \(a, b) -> do
    using network a (`bootstrap` nodeInfo b)
    using network b (`bootstrap` nodeInfo a)
  pure (Stage network servers (take relays servers))
  where relays = 2

serverCount :: Int
serverCount = 20

data Person = Person
  { personStage  :: Stage
  , personNode   :: Node
  , personSecret :: SecretKey
  , personClient :: Client
  }

newPerson :: Stage -> Place -> Library -> Int -> IO Person
newPerson stage place library seed = begin stage place (StartNode (libraryEngine library) NoSaveData False (1000 + seed))

-- | Start the client again with the same identity, on the same or on another
-- library. The person before must have stopped.
restart :: Person -> Place -> Library -> IO Person
restart person place library = begin (personStage person) place (StartNode (libraryEngine library) (SecretKey (personSecret person)) False 77)

begin :: Stage -> Place -> StartNode -> IO Person
begin stage place setup = do
  node <- startNode network place setup
  let tox = nodeTox node
      later wait act = after (networkClock network) wait (using network node (const act))
  person <- Person stage node <$> selfSecretKey tox <*> newClient tox (time network) later
  answering node (answer (personClient person))
  using network node start
  after (networkClock network) (sec 30) (again node)
  pure person
  where
    network = stageNetwork stage
    start tox = do
      forM_ (stageServers stage) (bootstrap tox . nodeInfo)
      forM_ (stageRelays stage) $ \relay -> addTcpRelay tox (nodeInfo relay) { NodeInfo.protocol = TCP }
    -- Libraries might forget unreachable servers. Clients should bootstrap
    -- again while they are offline.
    again node = gone node >>= \over -> unless over $ do
      using network node $ \tox -> selfConnectionStatus tox >>= \status -> when (status == NotConnected) (start tox)
      after (networkClock network) (sec 30) (again node)

personKey :: Person -> PublicKey
personKey = selfPublicKey . nodeTox . personNode

-- | Make two people friends. Both add the other by themselves.
befriend :: Person -> Person -> IO ()
befriend a b = add a b >> add b a

add :: Person -> Person -> IO ()
add person friend = does person friend remember

-- | Run an action for a friend.
does :: Person -> Person -> (Client -> PublicKey -> IO a) -> IO a
does person friend act = acts person (`act` personKey friend)

-- | Run an action in the client.
acts :: Person -> (Client -> IO a) -> IO a
acts person act = using (stageNetwork (personStage person)) (personNode person) (\_ -> act (personClient person))

-- | Send the sound of a call for so long.
talk :: Person -> Person -> Time -> IO ()
talk person friend long = time network >>= \begins -> go (begins + long)
  where
    network = stageNetwork (personStage person)
    go end = time network >>= \t -> when (t < end) $ do
      does person friend sound
      after (networkClock network) (ms 20) (go end)
