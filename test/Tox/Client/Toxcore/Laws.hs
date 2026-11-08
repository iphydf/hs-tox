{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | What every Tox library must do for a client, as properties on the 'Tox'
-- interface alone. A test suite runs each of the 'laws' on its libraries in a
-- 'World' of its own.
--
-- A property runs a generated script on a few nodes, each on a library that the
-- generator picks, and compares what the nodes report with a small model. It
-- never compares one library with another.
module Tox.Client.Toxcore.Laws
  ( World (..)
  , Peer (..)
  , Scenario (..)
  , Command (..)
  , Fault (..)
  , Harm (..)
  , harmed
  , Outcome (..)
  , Gathering (..)
  , Assembly (..)
  , Outage (..)
  , Step (..)
  , Course (..)
  , laws
  , simulatedLaws
  , keeping
  , expected
  , observed
  ) where

import           Control.Monad                       (forM, forM_, join, void,
                                                      zipWithM_)
import qualified Data.ByteString                     as BS
import           Data.IORef                          (newIORef, readIORef,
                                                      writeIORef)
import           Data.List                           (nub, sort)
import qualified Data.Map.Strict                     as Map
import           Data.Maybe                          (isJust)
import           Test.QuickCheck
import           Test.QuickCheck.Monadic             (PropertyM, assert,
                                                      monadicIO, monitor, run)
import           Tox.Client.Toxcore
import           Tox.Client.Toxcore.Laws.Conferences
import           Tox.Client.Toxcore.Laws.Files
import           Tox.Client.Toxcore.Laws.Friends
import           Tox.Client.Toxcore.Laws.Groups
import           Tox.Client.Toxcore.Laws.Support

data Command
  = Befriend Node Node
    -- ^ Each adds the other.
  | Send Node Node BS.ByteString
    -- ^ A message from the first to the second, who are friends.
  deriving (Eq, Show)

data Scenario = Scenario
  { scenarioNodes  :: [Int]
    -- ^ For each node, which of the libraries it runs on.
  , scenarioFaults :: [Fault]
  , scenarioScript :: [Command]
  } deriving (Eq, Show)

-- | What the nodes of a scenario report in the end.
data Outcome = Outcome
  { outcomeOnline   :: [(Node, Node)]
    -- ^ The first sees the second online.
  , outcomeReceived :: Map.Map (Node, Node) [BS.ByteString]
    -- ^ What the first got from the second, in the order it came.
  } deriving (Eq, Show)

-- | Friends see each other online, and each gets what the other sent it: all
-- of it, once, in order.
expected :: Scenario -> Outcome
expected (Scenario _ _ script) = Outcome
  { outcomeOnline = nub (concat [[(a, b), (b, a)] | Befriend a b <- script])
  , outcomeReceived = Map.fromListWith (flip (++)) [((to, from), [message]) | Send from to message <- script]
  }

-- | Scripts in which nodes befriend each other before they send.
instance Arbitrary Scenario where
  arbitrary = sized $ \size -> do
    count <- choose (2, 3)
    nodes <- vectorOf count (choose (0, 59))
    pairs <- sublistOf [(a, b) | a <- [0 .. count - 1], b <- [a + 1 .. count - 1]] `suchThat` (not . null)
    sends <- listOf1 . resize (1 + size `div` 4) $ do
      (a, b) <- elements pairs
      forwards <- arbitrary
      message <- BS.pack <$> (listOf1 (choose (32, 126)) `suchThat` ((<= 60) . length))
      pure (if forwards then Send a b message else Send b a message)
    faults <- resize 3 . listOf $ do
      (a, b) <- elements pairs
      forwards <- arbitrary
      kind <- oneof [pure Nothing, Just <$> elements connectionKinds]
      nth <- choose (1, 6)
      (if forwards then Fault a b else Fault b a) kind nth <$> arbitrary
    pure (Scenario nodes faults (map (uncurry Befriend) pairs ++ take 12 sends))

  shrink (Scenario nodes faults script) =
    [ Scenario nodes fewer script | fewer <- shrinkList (const []) faults ] ++
    [ Scenario nodes faults shorter | shorter <- shrinkList (const []) script, sound shorter, any isSend shorter ]
    where
      isSend = \case { Send {} -> True; _ -> False }
      sound cs = and [ (a, b) `elem` friends || (b, a) `elem` friends | Send a b _ <- cs ]
        where friends = [(a, b) | Befriend a b <- cs]

-- | Run the script and return what the nodes report once nothing more is
-- expected, or when the bounds are over.
observed :: World -> [Engine] -> Scenario -> IO Outcome
observed world engines = fmap fst . observedAfter (const (pure ())) world engines

-- | The same, with something done to the nodes before the script, and with how
-- each node reaches each friend it sees in the end.
observedAfter :: ([Tox] -> IO ()) -> World -> [Engine] -> Scenario -> IO (Outcome, [ConnectionStatus])
observedAfter prepare world engines scenario@(Scenario picks faults script) =
  withPeers world engines picks $ \peers -> do
    seen <- forM peers $ \_ -> newIORef unseen
    prepare (map peerTox peers)
    let nodes = map peerTox peers
        key n = selfPublicKey (nodes !! n)
        look = zipWithM_ watch seen peers
        sees a b = look >> Map.findWithDefault False (key b) . seenOnline <$> readIORef (seen !! a)
        got a b = reverse . Map.findWithDefault [] (key b) . seenReceived <$> readIORef (seen !! a)
        outcome = do
          look
          online <- fmap concat . forM (outcomeOnline wanted) $ \(a, b) -> (\yes -> [(a, b) | yes]) <$> sees a b
          received <- fmap Map.fromList . forM (Map.keys (outcomeReceived wanted)) $ \(a, b) -> (,) (a, b) <$> got a b
          pure (Outcome online (Map.filter (not . null) received))
    forM_ (worldHarm world) $ \harm ->
      forM_ faults $ \(Fault a b kind nth how) -> harm (nodes !! a) (nodes !! b) kind nth how
    forM_ script $ \case
      Befriend a b -> do
        void (friendAddNoRequest (nodes !! a) (key b))
        void (friendAddNoRequest (nodes !! b) (key a))
      Send a b message -> do
        -- A library takes a message only for a friend that is there.
        eventually world meetBound (sees a b)
        void (friendSendMessage (nodes !! a) (key b) MessageNormal message)
    eventually world meetBound ((== outcomeOnline wanted) . outcomeOnline <$> outcome)
    eventually world arriveBound ((== wanted) <$> outcome)
    (,) <$> outcome <*> forM (outcomeOnline wanted) (\(a, b) ->
      Map.findWithDefault NotConnected (key b) . seenStatus <$> readIORef (seen !! a))
  where
    wanted = expected scenario

-- | Friends whose links are cut and healed again, one after the other.
data Outage = Outage
  { outageNodes   :: [Int]
    -- ^ For each node, which of the libraries it runs on.
  , outageFriends :: [(Node, Node)]
  , outageSteps   :: [Step]
    -- ^ Each waits for the nodes to notice the one before.
  } deriving (Eq, Show)

data Step
  = Cut Node Node
    -- ^ Nothing gets from one to the other any more.
  | Heal Node Node
  deriving (Eq, Show)

-- | What the friends of an outage report.
data Course = Course
  { courseSeen    :: Map.Map (Node, Node) [Bool]
    -- ^ Each time the first saw the second come online or go offline, in order.
  , courseArrived :: [(Node, Node)]
    -- ^ The first got the message that the second sent it in the end.
  } deriving (Eq, Show)

-- | A node sees a friend go offline when their link is cut and come back when
-- it heals, and never otherwise. Friends with a link in the end can talk.
course :: Outage -> Course
course (Outage _ friends steps) = Course
  { courseSeen = Map.fromList [ (pair, True : concatMap (turn pair) steps) | pair <- both ]
  , courseArrived = sort [ pair | pair <- both, even (length (concatMap (turn pair) steps)) ]
  }
  where
    both = concat [ [(a, b), (b, a)] | (a, b) <- friends ]
    turn (a, b) = \case
      Cut x y | (x, y) `elem` [(a, b), (b, a)] -> [False]
      Heal x y | (x, y) `elem` [(a, b), (b, a)] -> [True]
      _ -> []

-- | Outages that cut links that are there and heal links that are cut.
instance Arbitrary Outage where
  arbitrary = do
    count <- choose (2, 3)
    nodes <- vectorOf count (choose (0, 59))
    friends <- sublistOf [(a, b) | a <- [0 .. count - 1], b <- [a + 1 .. count - 1]] `suchThat` (not . null)
    steps <- choose (1, 3) >>= go friends []
    pure (Outage nodes friends steps)
    where
      go _ _ 0 = pure []
      go friends cut n = do
        pair@(a, b) <- elements friends
        if pair `elem` cut
          then (Heal a b :) <$> go friends (filter (/= pair) cut) (n - 1 :: Int)
          else (Cut a b :) <$> go friends (pair : cut) (n - 1)

  -- A script that stops early is still sound.
  shrink outage = [ outage { outageSteps = take n (outageSteps outage) } | n <- [1 .. length (outageSteps outage) - 1] ]

-- | Run the outage and return what the friends report once nothing more is
-- expected, or when the bounds are over.
weathered :: World -> (Tox -> Tox -> Bool -> IO ()) -> [Engine] -> Outage -> IO Course
weathered world cut engines outage@(Outage picks friends steps) =
  withPeers world engines picks $ \peers -> do
    seen <- forM peers $ \_ -> newIORef unseen
    let nodes = map peerTox peers
        key n = selfPublicKey (nodes !! n)
        wanted = course outage
        pairs = Map.keys (courseSeen wanted)
        history = do
          zipWithM_ watch seen peers
          fmap Map.fromList . forM pairs $ \(a, b) ->
            (,) (a, b) . reverse . Map.findWithDefault [] (key b) . seenHistory <$> readIORef (seen !! a)
        ping a = BS.pack [112, 48 + fromIntegral a]
        arrived = do
          zipWithM_ watch seen peers
          fmap concat . forM pairs $ \(a, b) ->
            (\got -> [ (a, b) | ping b `elem` got ]) . Map.findWithDefault [] (key b) . seenReceived <$> readIORef (seen !! a)
        after n = courseSeen (course outage { outageSteps = take n steps })
    forM_ friends $ \(a, b) -> do
      void (friendAddNoRequest (nodes !! a) (key b))
      void (friendAddNoRequest (nodes !! b) (key a))
    eventually world meetBound ((== after 0) <$> history)
    forM_ (zip [1 ..] steps) $ \(n, step) -> case step of
      Cut a b -> cut (nodes !! a) (nodes !! b) True >> eventually world missBound ((== after n) <$> history)
      Heal a b -> cut (nodes !! a) (nodes !! b) False >> eventually world meetBound ((== after n) <$> history)
    forM_ (courseArrived wanted) $ \(a, b) -> void (friendSendMessage (nodes !! b) (key a) MessageNormal (ping b))
    eventually world arriveBound ((== courseArrived wanted) <$> arrived)
    Course <$> history <*> arrived

-- | The laws by name. Each holds for these libraries in the given world.
laws :: [(String, World -> [(String, Engine)] -> Property)]
laws =
  [ ("friends find each other, and get each other's messages once and in order", friendship)
  , ("friend requests match the current nospam, ignore stale addresses, and stop after deletion", introduction)
  , ("friends see each other's profile, status, typing, message kinds, and read receipts", presence)
  , ("friends exchange lossless and lossy custom packets, and reject invalid ones", customPackets)
  , ("friends transfer files with seek, pause, cancel, and slot reuse", transfers)
  , ("conference members see the title, peers, and messages once in order without echo", conferences)
  , ("members of a group all see each other, and hear what each says once and in order", membership)
  , ("a peer joins a public group by chat ID and password alone, and talks", groupPublic)
  , ("a peer hears that its password for a public group is wrong, stays out, and joins with the right one", groupRefusal)
  , ("group profiles, private and custom messages, topics, roles, voice, kicks, and leaves work", groupModeration)
  , ("group privacy and peer limits control who can join", groupAccess)
  , (handshakeLaw, handshake)
  ]

-- | The laws that need a world that the test makes up: one in which links can
-- be cut and wake-ups counted.
simulatedLaws :: [(String, World -> [(String, Engine)] -> Property)]
simulatedLaws =
  [ ("friends go offline when their link is cut and only then, and come back when it heals", connection)
  , ("a node with nothing to do sleeps most of the time, and keeps its friends", rest)
  , ("friends without a link between them talk through relays", detour)
  , ("a friend reached through a relay is reported as such", report)
  , ("a friend reached directly is reported as such, and never as reached through a relay", direct)
  , (reroutedLaw, rerouted)
  , ("a node that crashes and starts again finds its friends again, and they talk", restart)
  , (rejoinLaw, rejoin)
  , (earlyCrashLaw, earlyCrash)
  , (lateAnswerLaw, lateAnswer)
  , (missedPasswordLaw, missedPassword)
  , (floodLaw, flood)
  , ("a friend that stood still for some seconds soon gets everything it missed", pause)
  , ("all messages that a group takes arrive, however many we write at once", crowding)
  , ("a message to a group that gets lost comes again within a second", losing)
  , ("a conference member that crashes and starts again rejoins and talks", conferenceRejoin)
  , ("a node that switches library keeps its friends, group, and conference", migration)
  , ("group members without a direct link connect and talk through relays", groupDetour)
  ]

handshakeLaw :: String
handshakeLaw = "handshake modes connect when compatible and reject incompatible peers"

reroutedLaw :: String
reroutedLaw = "a friend is reported as reached through a relay while the link is cut, and directly once it heals"

rejoinLaw :: String
rejoinLaw = "a member that crashes and starts again takes its group back, and everyone hears what each says once and in order"

earlyCrashLaw :: String
earlyCrashLaw = "a node that crashes before its group connects takes the group back and gets in"

missedPasswordLaw :: String
missedPasswordLaw = "a member that missed a new password is back with its key and role once it enters it"

lateAnswerLaw :: String
lateAnswerLaw = "an invite still counts when the inviter crashes and starts again before its friend answers"

floodLaw :: String
floodLaw = "a client that is busy doesn't get all messages of a friend at once, but all of them later"

-- | The laws that each library doesn't keep yet. Each entry says why.
gaps :: [(String, Toxcore, String)]
gaps =
  [ (reroutedLaw, HsToxcore, "hs-toxcore tries a friend's direct address again while its DHT still lists the friend, and stays offline instead of using a relay")
  , (earlyCrashLaw, CToxcore, "c-toxcore only saves a group once it has the group's settings")
  , (lateAnswerLaw, CToxcore, "c-toxcore doesn't save whom it invited")
  , (floodLaw, CToxcore, "c-toxcore can't hold events back")
  , (handshakeLaw, CToxcore, "c-toxcore ignores optHandshakeMode")
  ]

-- | Split the libraries into those that keep the law and those that don't yet.
-- A test holds the first to the law and reports the reasons for the others as
-- pending.
keeping :: String -> [(String, Engine)] -> ([(String, Engine)], [String])
keeping name named =
  ( [ library | library@(_, engine) <- named, engineToxcore engine `notElem` lacking ]
  , nub [ why | (law, toxcore, why) <- gaps, law == name, toxcore `elem` map (engineToxcore . snd) named ] )
  where
    lacking = [ toxcore | (law, toxcore, _) <- gaps, law == name ]

-- | A scenario in which no datagram gets from a node to a friend, and each node
-- uses one of the world's relays.
data Detour = Detour
  { detourScenario :: Scenario
  , detourRelays   :: [Int]
    -- ^ For each node, which of the relays it uses.
  } deriving (Eq, Show)

instance Arbitrary Detour where
  arbitrary = do
    scenario <- arbitrary
    Detour scenario { scenarioFaults = [] } <$> vectorOf (length (scenarioNodes scenario)) (choose (0, 59))
  shrink (Detour scenario relays) = [ Detour shorter relays | shorter <- shrink scenario ]

detour :: World -> [(String, Engine)] -> Property
detour world named = withMaxSuccess (worldCases world) . property $ \generated -> monadicIO $ do
  (outcome, _) <- detoured world named generated
  let scenario = detourScenario generated
  monitor (counterexample ("expected: " <> show (expected scenario) <> "\nobserved: " <> show outcome))
  assert (outcome == expected scenario)

report :: World -> [(String, Engine)] -> Property
report world named = withMaxSuccess (worldCases world) . property $ \(Detour scenario picks) -> monadicIO $ do
  -- Only who is a friend of whom matters here.
  let meeting = scenario { scenarioScript = [ command | command@(Befriend _ _) <- scenarioScript scenario ] }
  (outcome, statuses) <- detoured world named (Detour meeting picks)
  monitor (counterexample ("online: " <> show (outcomeOnline outcome) <> "\nreached by: " <> show statuses))
  assert (outcome == expected meeting && all (== ConnectedTcp) statuses)

-- | Run a detour and return what the nodes report, and how each reaches each
-- friend it sees.
detoured :: World -> [(String, Engine)] -> Detour -> PropertyM IO (Outcome, [ConnectionStatus])
detoured world named (Detour scenario picks) = do
  let libraries = [fst (named !! (n `mod` length named)) | n <- scenarioNodes scenario]
      relays = worldRelays world
      count = length (scenarioNodes scenario)
  monitor (counterexample ("libraries: " <> show libraries))
  monitor (tabulate "libraries of a detour" [unwords (sort (nub libraries))])
  cut <- maybe (fail "this world can't cut a link") pure (worldCut world)
  let prepare nodes = do
        sequence_ [ cut (nodes !! a) (nodes !! b) True | a <- [0 .. count - 1], b <- [a + 1 .. count - 1] ]
        zipWithM_ (\node pick -> addTcpRelay node (relays !! (pick `mod` length relays))) nodes picks
  run (observedAfter prepare world (map snd named) scenario)

-- | Nodes with friendships between some pairs of them.
data Company = Company
  { companyNodes   :: [Int]
    -- ^ For each node, which of the libraries it runs on.
  , companyFriends :: [(Node, Node)]
  } deriving (Eq, Show)

instance Arbitrary Company where
  arbitrary = do
    count <- choose (2, 3)
    nodes <- vectorOf count (choose (0, 59))
    Company nodes <$> sublistOf [(a, b) | a <- [0 .. count - 1], b <- [a + 1 .. count - 1]] `suchThat` (not . null)

-- | Befriend the pairs and wait until each reaches the other directly. Return
-- every way that each reached the other, in order.
met :: World -> [Engine] -> Company -> IO [[ConnectionStatus]]
met world engines (Company picks friends) =
  withPeers world engines picks $ \peers -> do
    seen <- forM peers $ \_ -> newIORef unseen
    let nodes = map peerTox peers
        key n = selfPublicKey (nodes !! n)
        ways = do
          zipWithM_ watch seen peers
          forM (concat [ [(a, b), (b, a)] | (a, b) <- friends ]) $ \(a, b) ->
            reverse . Map.findWithDefault [] (key b) . seenRoutes <$> readIORef (seen !! a)
    forM_ friends $ \(a, b) -> do
      void (friendAddNoRequest (nodes !! a) (key b))
      void (friendAddNoRequest (nodes !! b) (key a))
    eventually world meetBound (all ((== [ConnectedUdp]) . take 1 . reverse) <$> ways)
    ways

direct :: World -> [(String, Engine)] -> Property
direct world named = withMaxSuccess (worldCases world) . property $ \company -> monadicIO $ do
  let libraries = [fst (named !! (n `mod` length named)) | n <- companyNodes company]
  monitor (counterexample ("libraries: " <> show libraries))
  monitor (tabulate "libraries of a meeting" [unwords (sort (nub libraries))])
  ways <- run (met world (map snd named) company)
  monitor (counterexample ("reached by, in order: " <> show ways))
  assert (all (== [ConnectedUdp]) ways)

-- | Compute how each friend reaches the other before an outage and after each
-- of its steps. A friend goes through a relay while the link is cut, and
-- directly while the link is there.
routes :: Outage -> [Map.Map (Node, Node) ConnectionStatus]
routes (Outage _ friends steps) = map reached (scanl apply [] steps)
  where
    link (a, b) = (min a b, max a b)
    apply down = \case
      Cut a b  -> link (a, b) : down
      Heal a b -> filter (/= link (a, b)) down
    reached down = Map.fromList
      [ (pair, if link pair `elem` down then ConnectedTcp else ConnectedUdp)
      | (a, b) <- friends, pair <- [(a, b), (b, a)] ]

-- | Run the outage while every node has a relay. Return how each friend
-- reaches the other before the first step and after each step, once the links
-- settle or the bounds are over.
rerouting :: World -> (Tox -> Tox -> Bool -> IO ()) -> [Engine] -> Outage -> IO [Map.Map (Node, Node) ConnectionStatus]
rerouting world cut engines outage@(Outage picks friends steps) =
  withPeers world engines picks $ \peers -> do
    seen <- forM peers $ \_ -> newIORef unseen
    let nodes = map peerTox peers
        relays = worldRelays world
        key n = selfPublicKey (nodes !! n)
        reached = do
          zipWithM_ watch seen peers
          fmap Map.fromList . forM (concat [ [(a, b), (b, a)] | (a, b) <- friends ]) $ \(a, b) ->
            (,) (a, b) . Map.findWithDefault NotConnected (key b) . seenStatus <$> readIORef (seen !! a)
        settled wanted = eventually world meetBound ((== wanted) <$> reached) >> reached
    zipWithM_ (\node pick -> addTcpRelay node (relays !! (pick `mod` length relays))) nodes picks
    forM_ friends $ \(a, b) -> do
      void (friendAddNoRequest (nodes !! a) (key b))
      void (friendAddNoRequest (nodes !! b) (key a))
    forM (zip (Nothing : map Just steps) (routes outage)) $ \(step, after) -> do
      forM_ step $ \case
        Cut a b  -> cut (nodes !! a) (nodes !! b) True
        Heal a b -> cut (nodes !! a) (nodes !! b) False
      settled after

rerouted :: World -> [(String, Engine)] -> Property
rerouted world named = withMaxSuccess (worldCases world) . property $ \outage -> monadicIO $ do
  let libraries = [fst (named !! (n `mod` length named)) | n <- outageNodes outage]
  monitor (counterexample ("libraries: " <> show libraries))
  monitor (tabulate "libraries of a reroute" [unwords (sort (nub libraries))])
  cut <- maybe (fail "this world can't cut a link") pure (worldCut world)
  reports <- run (rerouting world cut (map snd named) outage)
  monitor (counterexample ("expected: " <> show (routes outage) <> "\nobserved: " <> show reports))
  assert (reports == routes outage)

-- | Some friends, and the nodes that crash and start again in turn.
data Restart = Restart
  { restartCompany :: Company
  , restartNodes   :: [Node]
  } deriving (Eq, Show)

instance Arbitrary Restart where
  arbitrary = do
    company <- arbitrary
    let befriended = nub (concat [ [a, b] | (a, b) <- companyFriends company ])
    Restart company <$> (choose (1, 2) >>= (`vectorOf` elements befriended))
  shrink (Restart company crashes) = [ Restart company (take n crashes) | n <- [1 .. length crashes - 1] ]

-- | Crash and restart the nodes in turn. For each restart, return which
-- friends met the restarted node again and swapped a message with it.
restarted :: World -> (Engine -> Tox -> [(GroupKind, BS.ByteString)] -> IO Peer) -> [Engine] -> Restart -> IO [[(Node, Bool)]]
restarted world restartNode engines (Restart (Company picks friends) crashes) =
  withPeerList world engines picks $ \ref -> do
    seen <- readIORef ref >>= mapM (\_ -> newIORef unseen)
    let node n = peerTox . (!! n) <$> readIORef ref
        key n = selfPublicKey <$> node n
        look = readIORef ref >>= zipWithM_ watch seen
        sees a b = look >> key b >>= \k -> Map.findWithDefault False k . seenOnline <$> readIORef (seen !! a)
        got a b message = look >> key b >>= \k -> elem message . Map.findWithDefault [] k . seenReceived <$> readIORef (seen !! a)
        befriend a b = do
          na <- node a
          kb <- key b
          void (friendAddNoRequest na kb)
    forM_ friends $ \(a, b) -> befriend a b >> befriend b a
    eventually world meetBound (and <$> sequence [ (&&) <$> sees a b <*> sees b a | (a, b) <- friends ])
    forM (zip [0 :: Int ..] crashes) $ \(round', n) -> do
      peer <- node n >>= \old -> restartNode (picked engines (picks !! n)) old []
      replaced ref n peer
      writeIORef (seen !! n) unseen
      forM_ (friendsOf friends n) (befriend n)
      forM (friendsOf friends n) $ \m -> do
        let hello from = BS.pack [104, fromIntegral round', fromIntegral from]
        -- The friend needs to notice the crash first.
        eventually world (missBound + meetBound) ((&&) <$> sees n m <*> sees m n)
        nodeN <- node n
        nodeM <- node m
        keyN <- key n
        keyM <- key m
        void (friendSendMessage nodeN keyM MessageNormal (hello n))
        void (friendSendMessage nodeM keyN MessageNormal (hello m))
        eventually world arriveBound ((&&) <$> got m n (hello n) <*> got n m (hello m))
        (,) m <$> ((&&) <$> got m n (hello n) <*> got n m (hello m))

restart :: World -> [(String, Engine)] -> Property
restart world named = withMaxSuccess (worldCases world) . property $ \generated -> monadicIO $ do
  let picks = companyNodes (restartCompany generated)
      libraries = [fst (named !! (n `mod` length named)) | n <- picks]
  monitor (counterexample ("libraries: " <> show libraries))
  monitor (tabulate "libraries of a restart" [unwords (sort (nub libraries))])
  restartNode <- maybe (fail "this world can't restart a node") pure (worldRestart world)
  talked <- run (restarted world restartNode (map snd named) generated)
  monitor (counterexample ("met again and talked, after each restart: " <> show talked))
  assert (all (all snd) talked)

-- | Restart a node onto another library with saved group and conference state.
-- This checks that friends, group, and conference reconnect and exchange
-- messages.
migration :: World -> [(String, Engine)] -> Property
migration world named = withMaxSuccess (worldCases world) . forAll gen $ \(stay, from, to) -> monadicIO $ do
  let engines = map snd named
      libName n = fst (named !! (n `mod` length named))
  monitor (counterexample ("stay: " <> libName stay <> ", migrate: " <> libName from <> " -> " <> libName to))
  monitor (tabulate "migration" [libName from <> " -> " <> libName to])
  restartNode <- maybe (fail "this world can't restart a node") pure (worldRestart world)
  res <- run . withPeerList world engines [stay, from] $ \ref -> do
    peers <- readIORef ref
    seen <- forM peers $ \_ -> newIORef unseen
    let node n = peerTox . (!! n) <$> readIORef ref
        key n = selfPublicKey <$> node n
        look = readIORef ref >>= zipWithM_ watch seen
        sees a b = look >> key b >>= \k -> Map.findWithDefault False k . seenOnline <$> readIORef (seen !! a)
    befriendAll world peers seen [(0, 1)]
    -- Set up both a group and a conference before migrating node 1.
    n0 <- node 0
    n1 <- node 1
    k0 <- key 0
    k1 <- key 1
    Just g0 <- groupNew n0 True "migrate" "stay"
    void (groupInviteFriend n0 g0 k1)
    eventually world arriveBound (look >> Map.member k0 . seenInvites <$> readIORef (seen !! 1))
    Just gInv <- Map.lookup k0 . seenInvites <$> readIORef (seen !! 1)
    Right g1 <- groupInviteAccept n1 k0 gInv "mover" BS.empty
    eventually world joinBound $ do
      look
      c0 <- length <$> groupPeers n0 g0
      c1 <- length <$> groupPeers n1 g1
      pure (c0 == 1 && c1 == 1)
    Just cf0 <- conferenceNew n0
    void (conferenceInvite n0 k1 cf0)
    eventually world arriveBound (look >> not . null . Map.findWithDefault [] k0 . seenConferenceInvites <$> readIORef (seen !! 1))
    (_, cookie) : _ <- Map.findWithDefault [] k0 . seenConferenceInvites <$> readIORef (seen !! 1)
    Right cf1 <- conferenceJoin n1 k0 cookie
    eventually world joinBound $ do
      look
      p0 <- length <$> conferencePeers n0 cf0
      p1 <- length <$> conferencePeers n1 cf1
      pure (p0 == 2 && p1 == 2)
    savedG <- groupSave n1 g1
    savedCf <- conferenceSave n1 cf1
    let kept = [(NgcGroup, g) | Just g <- [savedG]] ++ [(TextConference, c) | Just c <- [savedCf]]
    peer' <- restartNode (picked engines to) n1 kept
    replaced ref 1 peer'
    writeIORef (seen !! 1) unseen
    let n1' = peerTox peer'
    void (friendAddNoRequest n1' k0)
    restoredG <- join <$> traverse (groupRestore n1') savedG
    restoredCf <- join <$> traverse (conferenceRestore n1') savedCf
    -- Wait for friend, group, and conference to reconnect.
    eventually world (missBound + meetBound) ((&&) <$> sees 0 1 <*> sees 1 0)
    eventually world joinBound $ do
      look
      gOk <- case restoredG of
        Just g -> (&&) <$> ((== 1) . length <$> groupPeers n0 g0) <*> ((== 1) . length <$> groupPeers n1' g)
        Nothing -> pure False
      cfOk <- case restoredCf of
        Just c -> (&&) <$> ((== 2) . length <$> conferencePeers n0 cf0) <*> ((== 2) . length <$> conferencePeers n1' c)
        Nothing -> pure False
      pure (gOk && cfOk)
    -- Exchange one message on each channel after migration.
    void (friendSendMessage n1' k0 MessageNormal "hi-friend")
    forM_ restoredG $ \g -> void (groupSendMessage n1' g MessageNormal "hi-group")
    forM_ restoredCf $ \c -> eventually world arriveBound (conferenceSendMessage n1' c MessageNormal "hi-conf")
    let heardAll = do
          look
          s0 <- readIORef (seen !! 0)
          let fOk = "hi-friend" `elem` Map.findWithDefault [] k1 (seenReceived s0)
              gOk = "hi-group" `elem` map snd (seenSaid s0)
              cOk = any (\(_, _, m) -> m == "hi-conf") (Map.findWithDefault [] cf0 (seenConferenceSaid s0))
          pure (fOk, gOk, cOk)
    eventually world arriveBound ((\(a, b, c) -> a && b && c) <$> heardAll)
    (fOk, gOk, cOk) <- heardAll
    pure (restoredG == Just g1, restoredCf == Just cf1, fOk, gOk, cOk)
  monitor (counterexample ("(restoredGroup, restoredConf, friendMsg, groupMsg, confMsg): " <> show res))
  assert (res == (True, True, True, True, True))
  where
    nLibs = length named
    gen = do
      stay <- choose (0, nLibs - 1)
      from <- choose (0, nLibs - 1)
      to <- if nLibs > 1 then choose (0, nLibs - 1) `suchThat` (/= from) else pure from
      pure (stay, from, to)

-- | How long the nodes are left alone, in milliseconds, and how many times one
-- of them may wake up by itself in that time. A client of c-toxcore calls it
-- every 50 milliseconds. We allow that, and one more each second for a timer
-- that falls in between.
restTime, restWakes :: Int
restTime = 60000
restWakes = restTime `div` 50 + restTime `div` 1000

-- | Nodes that are friends or alone, and have nothing to do.
data Rest = Rest
  { restNodes   :: [Int]
    -- ^ For each node, which of the libraries it runs on.
  , restFriends :: [(Node, Node)]
  } deriving (Eq, Show)

instance Arbitrary Rest where
  arbitrary = do
    count <- choose (1, 3)
    Rest <$> vectorOf count (choose (0, 59)) <*> sublistOf [(a, b) | a <- [0 .. count - 1], b <- [a + 1 .. count - 1]]

-- | Let the nodes rest and return how many times each woke up, and whether
-- each pair of friends saw each other online all the time.
rested :: World -> (Tox -> IO Int) -> [Engine] -> Rest -> IO ([Int], Bool)
rested world woken engines (Rest picks friends) =
  withPeers world engines picks $ \peers -> do
    seen <- forM peers $ \_ -> newIORef unseen
    let nodes = map peerTox peers
        key n = selfPublicKey (nodes !! n)
        history = do
          zipWithM_ watch seen peers
          forM (concat [ [(a, b), (b, a)] | (a, b) <- friends ]) $ \(a, b) ->
            Map.findWithDefault [] (key b) . seenHistory <$> readIORef (seen !! a)
        together = all (== [True]) <$> history
    forM_ friends $ \(a, b) -> do
      void (friendAddNoRequest (nodes !! a) (key b))
      void (friendAddNoRequest (nodes !! b) (key a))
    eventually world meetBound together
    before <- mapM woken nodes
    worldPass world restTime
    after <- mapM woken nodes
    (,) (zipWith (-) after before) <$> together

rest :: World -> [(String, Engine)] -> Property
rest world named = withMaxSuccess (worldCases world) . property $ \resting -> monadicIO $ do
  let libraries = [fst (named !! (n `mod` length named)) | n <- restNodes resting]
  monitor (counterexample ("libraries: " <> show libraries))
  woken <- maybe (fail "this world can't count wake-ups") pure (worldWoken world)
  (wakes, together) <- run (rested world woken (map snd named) resting)
  monitor (tabulate "wake-ups in a second" [ library <> ": " <> show (n * 1000 `div` restTime) | (library, n) <- zip libraries wakes ])
  monitor (counterexample ("wake-ups: " <> show wakes <> ", friends online all the time: " <> show together))
  assert (together && all (<= restWakes) wakes)

connection :: World -> [(String, Engine)] -> Property
connection world named = withMaxSuccess (worldCases world) . property $ \outage -> monadicIO $ do
  let libraries = [fst (named !! (n `mod` length named)) | n <- outageNodes outage]
  monitor (counterexample ("libraries: " <> show libraries))
  monitor (tabulate "libraries of an outage" [unwords (sort (nub libraries))])
  cut <- maybe (fail "this world can't cut a link") pure (worldCut world)
  weather <- run (weathered world cut (map snd named) outage)
  monitor (counterexample ("expected: " <> show (course outage) <> "\nobserved: " <> show weather))
  assert (weather == course outage)

friendship :: World -> [(String, Engine)] -> Property
friendship world named = withMaxSuccess (worldCases world) . property $ \generated -> monadicIO $ do
  let scenario = if isJust (worldHarm world) then generated else generated { scenarioFaults = [] }
  let libraries = [fst (named !! (n `mod` length named)) | n <- scenarioNodes scenario]
  monitor (counterexample ("libraries: " <> show libraries))
  -- Say how the scenarios were spread over the libraries.
  monitor (tabulate "libraries of a scenario" [unwords (sort (nub libraries))])
  before <- run (worldHarmed world)
  outcome <- run (observed world (map snd named) scenario)
  hit <- subtract before <$> run (worldHarmed world)
  monitor (tabulate "datagrams harmed in a scenario" [show hit])
  monitor (counterexample ("expected: " <> show (expected scenario) <> "\nobserved: " <> show outcome))
  assert (outcome == expected scenario)
