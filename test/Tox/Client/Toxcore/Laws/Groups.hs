{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
{-# LANGUAGE TupleSections     #-}
-- | Laws for NGC groups: private invites, public join by chat ID and password,
-- moderation, topics, private and custom packets, relay-only groups, and crash
-- rejoin.
module Tox.Client.Toxcore.Laws.Groups
  ( Gathering (..)
  , Assembly (..)
  , assembled
  , gathered
  , gatheredWith
  , membership
  , Rejoin (..)
  , rejoin
  , EarlyCrash (..)
  , earlyCrash
  , lateAnswer
  , missedPassword
  , crowding
  , losing
  , PublicGroup (..)
  , groupPublic
  , groupRefusal
  , GroupGovernance (..)
  , groupModeration
  , groupAccess
  , GroupDetour (..)
  , groupDetour
  ) where

import           Control.Monad                   (forM, forM_, join, unless,
                                                  void, when, zipWithM_)
import qualified Data.ByteString                 as BS
import qualified Data.ByteString.Char8           as BC
import           Data.Either                     (rights)
import           Data.IORef                      (modifyIORef', newIORef,
                                                  readIORef, writeIORef)
import           Data.List                       (find, nub, sort)
import qualified Data.Map.Strict                 as Map
import           Data.Maybe                      (isJust)
import           Test.QuickCheck
import           Test.QuickCheck.Monadic         (assert, monadicIO, monitor,
                                                  run)
import           Tox.Client.Toxcore
import           Tox.Client.Toxcore.Laws.Support

-- | A group: the first node founds it, each other node is invited by a member
-- that is its friend, and then members say things.
data Gathering = Gathering
  { gatheringNodes   :: [Int]
    -- ^ For each node, which of the libraries it runs on.
  , gatheringFaults  :: [Fault]
    -- ^ Counted from when the friends are online, so that they hit the group.
  , gatheringInvites :: [(Node, Node)]
    -- ^ Who invites whom, in order.
  , gatheringSaid    :: [(Node, BS.ByteString)]
  } deriving (Eq, Show)

-- | What the members of a group report in the end.
data Assembly = Assembly
  { assemblyMembers :: [[Node]]
    -- ^ For each node, the others it sees in the group.
  , assemblyHeard   :: [Map.Map Node [BS.ByteString]]
    -- ^ For each node, what it heard from each other node, in order.
  } deriving (Eq, Show)

-- | Every member sees all the others, and hears what each of them said: all
-- of it, once, in the order it was said.
assembled :: Gathering -> Assembly
assembled (Gathering picks _ _ said) = Assembly
  { assemblyMembers = [ filter (/= n) nodes | n <- nodes ]
  , assemblyHeard = [ Map.fromListWith (flip (++)) [ (who, [message]) | (who, message) <- said, who /= n ] | n <- nodes ]
  }
  where nodes = [0 .. length picks - 1]

instance Arbitrary Gathering where
  arbitrary = sized $ \size -> do
    count <- choose (2, 3)
    nodes <- vectorOf count (choose (0, 59))
    invites <- forM [1 .. count - 1] $ \invitee -> (, invitee) <$> choose (0, invitee - 1)
    said <- listOf1 . resize (1 + size `div` 4) $
      (,) <$> choose (0, count - 1) <*> asciiText 1 60
    faults <- genFaults count
    pure (Gathering nodes faults invites (take 8 said))

  shrink g =
    [ g { gatheringFaults = fewer } | fewer <- shrinkList (const []) (gatheringFaults g) ] ++
    [ g { gatheringSaid = fewer } | fewer <- shrinkList (const []) (gatheringSaid g), not (null fewer) ]

-- | Run the gathering and return what its members report once nothing more is
-- expected, or when the bounds are over.
gathered :: World -> [Engine] -> Gathering -> IO Assembly
gathered world engines = gatheredWith world engines (const (pure ())) Nothing

-- | Run the gathering. An optional preparation action runs before befriending
-- (used to cut direct links and configure relays). If a crash is given, that
-- member crashes once this many others were invited, and restores from a save.
gatheredWith :: World
             -> [Engine]
             -> ([Tox] -> IO ())
             -> Maybe (Engine -> Tox -> [(GroupKind, BS.ByteString)] -> IO Peer, Node, Int)
             -> Gathering
             -> IO Assembly
gatheredWith world engines prepare crash gathering@(Gathering picks faults invites said) =
  withPeerList world engines picks $ \ref -> do
    readIORef ref >>= prepare . map peerTox
    seen <- readIORef ref >>= mapM (\_ -> newIORef unseen)
    groups <- newIORef Map.empty
    let count = length picks
        node n = peerTox . (!! n) <$> readIORef ref
        key n = selfPublicKey <$> node n
        look = readIORef ref >>= zipWithM_ watch seen
        sees a b = look >> key b >>= \k -> Map.findWithDefault False k . seenOnline <$> readIORef (seen !! a)
        group n = Map.lookup n <$> readIORef groups
        inGroup n f = group n >>= maybe (pure Nothing) (\g -> node n >>= \tox -> Just <$> f tox g)
        befriend a b = node a >>= \tox -> key b >>= void . friendAddNoRequest tox
        faces = fmap (Map.fromList . concat) . forM [0 .. count - 1] $ \n ->
          maybe [] (\k -> [(k, n)]) . join <$> inGroup n groupSelfPublicKey
        assembly = do
          look
          who <- faces
          views <- forM [0 .. count - 1] $ \n -> do
            peers' <- maybe [] id <$> inGroup n groupPeers
            let member p = Map.findWithDefault (-1) (groupPeerKey p) who
            heard <- reverse . seenSaid <$> readIORef (seen !! n)
            pure ( sort (map member peers')
                 , Map.fromListWith (flip (++)) [ (Map.findWithDefault (-1) pk who, [message]) | (pk, message) <- heard ] )
          pure (Assembly (map fst views) (map snd views))
        allSee present = all (\(n, others) -> n `notElem` present || sort (filter (`elem` present) others) == sort (filter (/= n) present))
          . zip [0 ..] . assemblyMembers <$> assembly
        crashAfter done = forM_ crash $ \(restartNode, n, after) -> when (after == done) $ do
          saved <- join <$> inGroup n groupSave
          peer <- node n >>= \old -> restartNode (picked engines (picks !! n)) old [ (NgcGroup, g) | Just g <- [saved] ]
          replaced ref n peer
          writeIORef (seen !! n) unseen
          modifyIORef' groups (Map.delete n)
          forM_ (friendsOf invites n) (befriend n)
          restored <- maybe (pure Nothing) (groupRestore (peerTox peer)) saved
          forM_ restored $ \g -> modifyIORef' groups (Map.insert n g)
          eventually world joinBound (allSee [0 .. done])
          forM_ (friendsOf invites n) $ \friend -> eventually world meetBound (sees n friend)
    forM_ invites $ \(a, b) -> befriend a b >> befriend b a
    forM_ invites $ \(a, b) -> eventually world meetBound ((&&) <$> sees a b <*> sees b a)
    forM_ (worldHarm world) $ \harm -> forM_ faults $ \(Fault a b kind nth how) -> do
      from <- node a
      to <- node b
      harm from to kind nth how
    founder <- node 0
    groupNew founder True "gathering" "0" >>= mapM_ (\g -> modifyIORef' groups (Map.insert 0 g))
    crashAfter 0
    forM_ (zip [1 ..] invites) $ \(done, (a, b)) -> do
      eventually world joinBound $
        key b >>= \k -> maybe False id <$> inGroup a (\tox g -> groupInviteFriend tox g k)
      eventually world arriveBound (look >> key a >>= \k -> Map.member k . seenInvites <$> readIORef (seen !! b))
      invite <- key a >>= \k -> Map.lookup k . seenInvites <$> readIORef (seen !! b)
      forM_ invite $ \data' -> do
        invitee <- node b
        inviter <- key a
        groupInviteAccept invitee inviter data' (BS.pack [48 + fromIntegral b]) BS.empty
          >>= either (const (pure ())) (\g -> modifyIORef' groups (Map.insert b g))
      eventually world joinBound (allSee [0 .. done])
      crashAfter done
    forM_ said $ \(n, message) -> void (inGroup n (\tox g -> groupSendMessage tox g MessageNormal message))
    eventually world arriveBound ((== assembled gathering) <$> assembly)
    assembly

membership :: World -> [(String, Engine)] -> Property
membership world named = withMaxSuccess (worldCases world) . property $ \generated -> monadicIO $ do
  let gathering = if isJust (worldHarm world) then generated else generated { gatheringFaults = [] }
      libraries = [fst (named !! (n `mod` length named)) | n <- gatheringNodes gathering]
  monitor (counterexample ("libraries: " <> show libraries))
  monitor (tabulate "libraries of a group" [unwords (sort (nub libraries))])
  before <- run (worldHarmed world)
  assembly <- run (gathered world (map snd named) gathering)
  hit <- subtract before <$> run (worldHarmed world)
  monitor (tabulate "datagrams harmed in a group" [show hit])
  monitor (counterexample ("expected: " <> show (assembled gathering) <> "\nobserved: " <> show assembly))
  assert (assembly == assembled gathering)

-- | A group, and the member that crashes and starts again once this many others
-- were invited. A founder can be alone then.
data Rejoin = Rejoin Gathering Node Int
  deriving (Eq, Show)

instance Arbitrary Rejoin where
  arbitrary = do
    gathering <- arbitrary
    invited <- choose (0, length (gatheringInvites gathering))
    Rejoin gathering { gatheringFaults = [] } <$> choose (0, invited) <*> pure invited

rejoin :: World -> [(String, Engine)] -> Property
rejoin world named = withMaxSuccess (worldCases world) . property $ \(Rejoin gathering n invited) -> monadicIO $ do
  let libraries = [fst (named !! (k `mod` length named)) | k <- gatheringNodes gathering]
  monitor (counterexample ("libraries: " <> show libraries <> ", crashes: " <> show n <> ", after " <> show invited <> " invites"))
  monitor (tabulate "libraries of a rejoin" [unwords (sort (nub libraries))])
  restartNode <- maybe (fail "this world can't restart a node") pure (worldRestart world)
  assembly <- run (gatheredWith world (map snd named) (const (pure ())) (Just (restartNode, n, invited)) gathering)
  monitor (counterexample ("expected: " <> show (assembled gathering) <> "\nobserved: " <> show assembly))
  assert (assembly == assembled gathering)

-- | Crash right after joining a group.
data EarlyCrash = EarlyCrash
  { ecNodes    :: [Int]
  , ecInvited  :: Bool
    -- ^ Whether it has an invite. It joins by chat ID otherwise.
  , ecPassword :: BS.ByteString
  } deriving (Eq, Show)

instance Arbitrary EarlyCrash where
  arbitrary = EarlyCrash
    <$> vectorOf 2 (choose (0, 59))
    <*> arbitrary
    <*> oneof [pure BS.empty, asciiText 1 12]

-- | Check that an early crash doesn't lose the group.
earlyCrash :: World -> [(String, Engine)] -> Property
earlyCrash world named = withMaxSuccess (worldCases world) . property $ \(EarlyCrash picks invited password) -> monadicIO $ do
  let libraries = [fst (named !! (n `mod` length named)) | n <- picks]
      engines = map snd named
  monitor (counterexample ("libraries: " <> show libraries))
  monitor (tabulate "libraries of an early crash" [unwords (sort (nub libraries))])
  restartNode <- maybe (fail "this world can't restart a node") pure (worldRestart world)
  got <- run . withPeerList world engines picks $ \ref -> do
    peers <- readIORef ref
    seen <- forM peers $ \_ -> newIORef unseen
    let (founder, joiner) = (peerTox (peers !! 0), peerTox (peers !! 1))
        look = readIORef ref >>= zipWithM_ watch seen
    when invited $ befriendAll world peers seen [(0, 1)]
    Just g <- groupNew founder invited "group" "founder"
    void (groupSetPassword founder g password)
    joined <- if invited
      then do
        let invite = look >> Map.lookup (selfPublicKey founder) . seenInvites <$> readIORef (seen !! 1)
        void (groupInviteFriend founder g (selfPublicKey joiner))
        eventually world arriveBound (isJust <$> invite)
        invite >>= maybe (pure (Left AcceptBadInvite)) (\i -> groupInviteAccept joiner (selfPublicKey founder) i "joiner" password)
      else groupJoin joiner (chatIdBytes g) "joiner" password
    saved <- either (const (pure Nothing)) (groupSave joiner) joined
    peer <- restartNode (picked engines (picks !! 1)) joiner [ (NgcGroup, s) | Just s <- [saved] ]
    replaced ref 1 peer
    when invited . void $ friendAddNoRequest (peerTox peer) (selfPublicKey founder)
    restored <- maybe (pure Nothing) (groupRestore (peerTox peer)) saved
    let together = and <$> sequence [ (== 1) . length <$> groupPeers tox g | tox <- [founder, peerTox peer] ]
    eventually world joinBound together
    (,) (restored == Just g) <$> together
  monitor (counterexample ("took its group back, got in: " <> show got))
  assert (got == (True, True))

-- | Check that an invite still counts if the inviter crashes before the friend
-- answers.
lateAnswer :: World -> [(String, Engine)] -> Property
lateAnswer world named = withMaxSuccess (worldCases world) . property $ \(EarlyCrash picks _ password) -> monadicIO $ do
  let libraries = [fst (named !! (n `mod` length named)) | n <- picks]
      engines = map snd named
  monitor (counterexample ("libraries: " <> show libraries))
  monitor (tabulate "libraries of a late answer" [unwords (sort (nub libraries))])
  restartNode <- maybe (fail "this world can't restart a node") pure (worldRestart world)
  together <- run . withPeerList world engines picks $ \ref -> do
    peers <- readIORef ref
    seen <- forM peers $ \_ -> newIORef unseen
    let (founder, joiner) = (peerTox (peers !! 0), peerTox (peers !! 1))
        look = readIORef ref >>= zipWithM_ watch seen
        invite = look >> Map.lookup (selfPublicKey founder) . seenInvites <$> readIORef (seen !! 1)
    befriendAll world peers seen [(0, 1)]
    Just g <- groupNew founder True "group" "founder"
    void (groupSetPassword founder g password)
    void (groupInviteFriend founder g (selfPublicKey joiner))
    eventually world arriveBound (isJust <$> invite)
    Just data' <- invite
    saved <- groupSave founder g
    peer <- restartNode (picked engines (picks !! 0)) founder [ (NgcGroup, s) | Just s <- [saved] ]
    replaced ref 0 peer
    void (friendAddNoRequest (peerTox peer) (selfPublicKey joiner))
    void (maybe (pure Nothing) (groupRestore (peerTox peer)) saved)
    void (groupInviteAccept joiner (selfPublicKey founder) data' "joiner" password)
    let bothSee = and <$> sequence [ (== 1) . length <$> groupPeers tox g | tox <- [peerTox peer, joiner] ]
    eventually world joinBound bothSee
    bothSee
  assert together

-- | Run with a founder and a friend that it invited to a group. This also gives the
-- messages that the friend has heard so far.
withMember :: World -> [(String, Engine)] -> Int -> Int -> (Tox -> Tox -> ChatId -> IO [BS.ByteString] -> IO a) -> IO a
withMember world named ours theirs act = withPeers world (map snd named) [ours, theirs] $ \peers -> do
  seen <- forM peers $ \_ -> newIORef unseen
  let (founder, member) = (peerTox (peers !! 0), peerTox (peers !! 1))
      look = zipWithM_ watch seen peers
      invite = look >> Map.lookup (selfPublicKey founder) . seenInvites <$> readIORef (seen !! 1)
  befriendAll world peers seen [(0, 1)]
  Just g <- groupNew founder True "group" "founder"
  void (groupInviteFriend founder g (selfPublicKey member))
  eventually world arriveBound (isJust <$> invite)
  Just data' <- invite
  void (groupInviteAccept member (selfPublicKey founder) data' "member" "")
  eventually world joinBound (look >> (== [1, 1]) <$> mapM (fmap length . (`groupPeers` g)) [founder, member])
  act founder member g (look >> reverse . map snd . seenSaid <$> readIORef (seen !! 1))

-- | Write more messages at once than a group has room for. All that it takes arrive.
crowding :: World -> [(String, Engine)] -> Property
crowding world named = onEach world named $ \ours theirs -> do
  (taken, arrived) <- run . withMember world named ours theirs $ \founder _ g said -> do
    sent <- forM texts $ \text -> fmap (const text) <$> groupSendMessage founder g MessageNormal text
    eventually world arriveBound ((== length (rights sent)) . length <$> said)
    (,) (rights sent) <$> said
  monitor (counterexample ("taken: " <> show (length taken) <> ", arrived: " <> show (length arrived)))
  assert (arrived == taken)
  where texts = [ BC.pack (show n) | n <- [1 .. 2100 :: Int] ]

-- | Write a message every 0.2 seconds. One of them gets lost, but a second later, all of
-- them are there.
losing :: World -> [(String, Engine)] -> Property
losing world named = onEach world named $ \ours theirs -> do
  arrived <- run . withMember world named ours theirs $ \founder member g said -> do
    forM_ texts $ \text -> do
      when (text == "8") . forM_ (worldHarm world) $ \harm -> harm founder member (Just 0x5b) 1 Lost
      void (groupSendMessage founder g MessageNormal text)
      worldPass world 200 >> said
    worldPass world 400 >> said
  monitor (counterexample ("arrived: " <> show arrived))
  assert (arrived == texts)
  where texts = [ BC.pack (show n) | n <- [1 .. 10 :: Int] ]

-- | Check that a member who missed a password change is refused until it enters
-- the new password. The key and the role stay the same.
missedPassword :: World -> [(String, Engine)] -> Property
missedPassword world named = withMaxSuccess (worldCases world) . forAll (vectorOf 3 (choose (0, 59))) $ \picks -> monadicIO $ do
  let libraries = [fst (named !! (n `mod` length named)) | n <- picks]
      engines = map snd named
  monitor (counterexample ("libraries: " <> show libraries))
  monitor (tabulate "libraries of a missed password" [unwords (sort (nub libraries))])
  restartNode <- maybe (fail "this world can't restart a node") pure (worldRestart world)
  cut <- maybe (fail "this world can't cut a link") pure (worldCut world)
  got <- run . withPeerList world engines picks $ \ref -> do
    peers <- readIORef ref
    seen <- forM peers $ \_ -> newIORef unseen
    let nodes = map peerTox peers
        founder = nodes !! 0
        away = nodes !! 1
        others = [founder, nodes !! 2]
        look = readIORef ref >>= zipWithM_ watch seen
        inviteOf n = look >> Map.lookup (selfPublicKey founder) . seenInvites <$> readIORef (seen !! n)
        counts g = mapM (fmap length . (`groupPeers` g))
    befriendAll world peers seen [(0, 1), (0, 2)]
    Just g <- groupNew founder True "group" "founder"
    void (groupSetPassword founder g "old")
    forM_ [1, 2] $ \n -> do
      eventually world joinBound (groupInviteFriend founder g (selfPublicKey (nodes !! n)))
      eventually world arriveBound (isJust <$> inviteOf n)
      Just invite <- inviteOf n
      void (groupInviteAccept (nodes !! n) (selfPublicKey founder) invite "member" "old")
      eventually world joinBound ((>= 1) . length <$> groupPeers (nodes !! n) g)
    eventually world joinBound (look >> (== [2, 2, 2]) <$> counts g nodes)
    Just key <- groupSelfPublicKey away g
    void (groupSetRole founder g key Moderator)
    eventually world arriveBound (look >> (== Just Moderator) <$> groupSelfRole away g)
    saved <- groupSave away g
    -- The others must notice that it's gone, or the password can't change.
    forM_ others $ \node -> cut away node True
    eventually world (2 * missBound) (look >> (== [1, 1]) <$> counts g others)
    eventually world joinBound (look >> groupSetPassword founder g "new")
    eventually world arriveBound (look >> (== Just "new") . fmap groupPassword <$> groupSettings (nodes !! 2) g)
    forM_ others $ \node -> cut away node False
    peer <- restartNode (picked engines (picks !! 1)) away [ (NgcGroup, s) | Just s <- [saved] ]
    replaced ref 1 peer
    let back = peerTox peer
        refused = look >> elem (NoteJoinFail g JoinFailBadPassword) . seenGroupNotes <$> readIORef (seen !! 1)
        inside = look >> (== [2, 2, 2]) <$> counts g [founder, back, nodes !! 2]
        attempt start = do
          void start
          eventually world joinBound ((||) <$> refused <*> inside)
          result <- (,) <$> refused <*> inside
          -- More than one member can refuse us.
          worldPass world 5000
          look >> writeIORef (seen !! 1) unseen
          pure result
    void (friendAddNoRequest back (selfPublicKey founder))
    results <- sequence
      [ attempt (maybe (pure Nothing) (groupRestore back) saved)
      , attempt (groupJoin back (chatIdBytes g) "member" "wrong")
      , attempt (groupJoin back (chatIdBytes g) "member" "new") ]
    eventually world arriveBound (look >> (== Just Moderator) <$> groupSelfRole back g)
    same <- (== Just key) <$> groupSelfPublicKey back g
    role <- groupSelfRole back g
    pure (results, same, role)
  monitor (counterexample ("refused and inside after each attempt, same key, role: " <> show got))
  assert (got == ([(True, False), (True, False), (False, True)], True, Just Moderator))

-- | A public group found by chat ID alone (no friendship between founder and
-- joiner), with an optional password.
data PublicGroup = PublicGroup
  { pgNodes    :: [Int]
  , pgPassword :: BS.ByteString
  , pgMessage  :: BS.ByteString
  , pgApart    :: Int
    -- ^ Time without a link in milliseconds. This decides who makes the first
    -- contact.
  } deriving (Eq, Show)

instance Arbitrary PublicGroup where
  arbitrary = PublicGroup
    <$> vectorOf 2 (choose (0, 59))
    <*> oneof [pure BS.empty, asciiText 1 12]
    <*> asciiText 1 40
    <*> oneof [pure 0, choose (0, 20000)]

-- | Result of an attempt to join.
data PublicOutcome = PublicOutcome
  { pgoJoinError :: Maybe AcceptError
  , pgoRefused   :: Bool
    -- ^ True if the password was wrong.
  , pgoJoined    :: Bool
  , pgoHeard     :: Bool
  } deriving (Eq, Show)

-- | Join once per ending. We add the ending to the password.
runPublicGroup :: World -> [Engine] -> [BS.ByteString] -> PublicGroup -> IO [PublicOutcome]
runPublicGroup world engines endings (PublicGroup picks pw msg apart) =
  withPeers world engines picks $ \peers -> do
    seen <- forM peers $ \_ -> newIORef unseen
    let nodes = map peerTox peers
        look = zipWithM_ watch seen peers
    -- Wait until both nodes have reached the DHT so onion announcements work.
    eventually world meetBound $ do
      look
      s0 <- selfConnectionStatus (nodes !! 0)
      s1 <- selfConnectionStatus (nodes !! 1)
      pure (s0 /= NotConnected && s1 /= NotConnected)
    Just g0 <- groupNew (nodes !! 0) False "public" "founder"
    unless (BS.null pw) $ void (groupSetPassword (nodes !! 0) g0 pw)
    forM endings $ \ending -> do
      look >> forM_ seen (`writeIORef` unseen)
      forM_ (worldCut world) $ \cut -> cut (nodes !! 0) (nodes !! 1) True
      attempt <- groupJoin (nodes !! 1) (chatIdBytes g0) "joiner" (pw <> ending)
      forM_ (worldCut world) $ \cut -> worldPass world apart >> cut (nodes !! 0) (nodes !! 1) False
      case attempt of
        Left err -> pure (PublicOutcome (Just err) False False False)
        Right g1 -> do
          let refused = look >> elem (NoteJoinFail g1 JoinFailBadPassword) . seenGroupNotes <$> readIORef (seen !! 1)
              heard = look >> elem msg . map snd . seenSaid <$> readIORef (seen !! 0)
              bothSee = do
                look
                p0 <- groupPeers (nodes !! 0) g0
                p1 <- groupPeers (nodes !! 1) g1
                pure (length p0 == 1 && length p1 == 1)
          eventually world joinBound ((||) <$> refused <*> bothSee)
          joined <- bothSee
          when joined $ void (groupSendMessage (nodes !! 1) g1 MessageNormal msg)
          eventually world arriveBound heard
          outcome <- PublicOutcome Nothing <$> refused <*> bothSee <*> heard
          outcome <$ groupLeave (nodes !! 1) g1 BS.empty

-- | A peer joins a public group by chat ID alone and exchanges messages.
groupPublic :: World -> [(String, Engine)] -> Property
groupPublic = publicly arbitrary [(BS.empty, PublicOutcome Nothing False True True)]

-- | Check that a wrong password fails and the right one works.
groupRefusal :: World -> [(String, Engine)] -> Property
groupRefusal = publicly (arbitrary `suchThat` (not . BS.null . pgPassword))
  [("x", PublicOutcome Nothing True False False), (BS.empty, PublicOutcome Nothing False True True)]

publicly :: Gen PublicGroup -> [(BS.ByteString, PublicOutcome)] -> World -> [(String, Engine)] -> Property
publicly groups attempts world named = withMaxSuccess (worldCases world) . forAll groups $ \pg -> monadicIO $ do
  let libraries = [fst (named !! (n `mod` length named)) | n <- pgNodes pg]
  monitor (counterexample ("libraries: " <> show libraries))
  monitor (tabulate "libraries of a public group" [unwords (sort (nub libraries))])
  got <- run (runPublicGroup world (map snd named) (map fst attempts) pg)
  monitor (counterexample ("observed: " <> show got))
  assert (got == map snd attempts)

-- | A three-member private group exercising nicks, statuses, private messages,
-- custom packets, topics and topic locks, roles, voice states, kicks, and
-- leaving.
data GroupGovernance = GroupGovernance
  { govNodes       :: [Int]
  , govTopic1      :: BS.ByteString
  , govTopic2      :: BS.ByteString
  , govPrivMsg     :: BS.ByteString
  , govCustom      :: BS.ByteString
  , govLossyCustom :: BS.ByteString
  , govPrivPkt     :: BS.ByteString
  , govLossyPriv   :: BS.ByteString
  , govPartMsg     :: BS.ByteString
  } deriving (Eq, Show)

instance Arbitrary GroupGovernance where
  arbitrary = GroupGovernance
    <$> vectorOf 3 (choose (0, 59))
    <*> asciiText 1 24
    <*> asciiText 1 24
    <*> asciiText 1 30
    <*> asciiText 1 30
    <*> asciiText 1 30
    <*> asciiText 1 30
    <*> asciiText 1 30
    <*> asciiText 1 24

data GovOutcome = GovOutcome
  { govProfileOk :: Bool
  , govPrivateOk :: Bool
  , govCustomOk  :: Bool
  , govTopicOk   :: Bool
  , govRolesOk   :: Bool
  , govVoiceOk   :: Bool
  , govKickOk    :: Bool
  , govLeaveOk   :: Bool
  } deriving (Eq, Show)

runGovernance :: World -> [Engine] -> GroupGovernance -> IO GovOutcome
runGovernance world engines (GroupGovernance picks topic1 topic2 privMsg customPkt lossyCustom privPkt lossyPriv partMsg) =
  withPeers world engines picks $ \peers -> do
    seen <- forM peers $ \_ -> newIORef unseen
    let nodes = map peerTox peers
        key n = selfPublicKey (nodes !! n)
        look = zipWithM_ watch seen peers
        peerByKey tox g wanted = find ((== wanted) . groupPeerKey) <$> groupPeers tox g
    befriendAll world peers seen [(0, 1), (0, 2)]
    Just g0 <- groupNew (nodes !! 0) True "gov" "zero"
    let inviteJoin n nick = do
          eventually world joinBound (groupInviteFriend (nodes !! 0) g0 (key n))
          eventually world arriveBound (look >> Map.member (key 0) . seenInvites <$> readIORef (seen !! n))
          Just inv <- Map.lookup (key 0) . seenInvites <$> readIORef (seen !! n)
          Right gn <- groupInviteAccept (nodes !! n) (key 0) inv nick BS.empty
          pure gn
    g1 <- inviteJoin 1 "one"
    eventually world joinBound $ do
      look
      p0 <- groupPeers (nodes !! 0) g0
      p1 <- groupPeers (nodes !! 1) g1
      pure (length p0 == 1 && length p1 == 1)
    g2 <- inviteJoin 2 "two"
    let allJoined = do
          look
          c0 <- length <$> groupPeers (nodes !! 0) g0
          c1 <- length <$> groupPeers (nodes !! 1) g1
          c2 <- length <$> groupPeers (nodes !! 2) g2
          pure (c0 == 2 && c1 == 2 && c2 == 2)
    eventually world joinBound allJoined
    Just k0 <- groupSelfPublicKey (nodes !! 0) g0
    Just k1 <- groupSelfPublicKey (nodes !! 1) g1
    Just k2 <- groupSelfPublicKey (nodes !! 2) g2

    -- Nick and status updates propagate to peers.
    void (groupSetNick (nodes !! 1) g1 "uno")
    void (groupSetStatus (nodes !! 1) g1 Away)
    let profileSynced = do
          look
          p0 <- peerByKey (nodes !! 0) g0 k1
          p2 <- peerByKey (nodes !! 2) g2 k1
          let ok = maybe False (\p -> groupPeerName p == "uno" && groupPeerStatus p == fromIntegral (fromEnum Away))
          pure (ok p0 && ok p2)
    eventually world arriveBound profileSynced
    profileOk <- profileSynced

    -- Private message (1 -> 2) and lossless/lossy custom packets (1 -> all, 2 -> 0).
    let lossyPub = if lossyCustom == customPkt then lossyCustom <> "!" else lossyCustom
        lossyPrv = if lossyPriv == privPkt then lossyPriv <> "!" else lossyPriv
    void (groupSendPrivateMessage (nodes !! 1) g1 k2 MessageNormal privMsg)
    void (groupSendCustomPacket (nodes !! 1) g1 True customPkt)
    void (groupSendCustomPacket (nodes !! 1) g1 False lossyPub)
    void (groupSendCustomPrivatePacket (nodes !! 2) g2 k0 True privPkt)
    void (groupSendCustomPrivatePacket (nodes !! 2) g2 k0 False lossyPrv)
    let gotPrivAndCustom = do
          look
          n0 <- seenGroupNotes <$> readIORef (seen !! 0)
          n1 <- seenGroupNotes <$> readIORef (seen !! 1)
          n2 <- seenGroupNotes <$> readIORef (seen !! 2)
          let hasPriv = any (\case { NotePrivate _ _ MessageNormal m -> m == privMsg; _ -> False }) n2
              noLeakPriv = not (any (\case { NotePrivate _ _ _ m -> m == privMsg; _ -> False }) n0)
              hasCust0 = any (\case { NoteCustom _ _ p -> p == customPkt; _ -> False }) n0
              hasCust2 = any (\case { NoteCustom _ _ p -> p == customPkt; _ -> False }) n2
              hasLossy0 = any (\case { NoteCustom _ _ p -> p == lossyPub; _ -> False }) n0
              hasLossy2 = any (\case { NoteCustom _ _ p -> p == lossyPub; _ -> False }) n2
              hasCustPriv = any (\case { NoteCustomPrivate _ _ p -> p == privPkt; _ -> False }) n0
              hasLossyPriv = any (\case { NoteCustomPrivate _ _ p -> p == lossyPrv; _ -> False }) n0
              noLeakCustPriv = not (any (\case { NoteCustomPrivate _ _ p -> p == privPkt || p == lossyPrv; _ -> False }) n1)
          pure (hasPriv && noLeakPriv, hasCust0 && hasCust2 && hasLossy0 && hasLossy2 && hasCustPriv && hasLossyPriv && noLeakCustPriv)
    eventually world arriveBound ((\(a, b) -> a && b) <$> gotPrivAndCustom)
    (privateOk, customOk) <- gotPrivAndCustom

    -- Topic, unlock for users, then re-lock.
    let t2 = if topic2 == topic1 then topic2 <> "!" else topic2
    void (groupSetTopic (nodes !! 0) g0 topic1)
    eventually world arriveBound $ do
      look
      t1' <- groupTopic (nodes !! 1) g1
      t2' <- groupTopic (nodes !! 2) g2
      pure (t1' == Just topic1 && t2' == Just topic1)
    void (groupSetTopicLock (nodes !! 0) g0 False)
    eventually world arriveBound (look >> groupMayTopic (nodes !! 1) g1)
    setByUser <- groupSetTopic (nodes !! 1) g1 t2
    eventually world arriveBound $ do
      look
      a <- groupTopic (nodes !! 0) g0
      c <- groupTopic (nodes !! 2) g2
      pure (a == Just t2 && c == Just t2)
    void (groupSetTopicLock (nodes !! 0) g0 True)
    eventually world arriveBound (look >> not <$> groupMayTopic (nodes !! 2) g2)
    refusedWhenLocked <- not <$> groupSetTopic (nodes !! 2) g2 "nope"
    t0Final <- groupTopic (nodes !! 0) g0
    t2Final <- groupTopic (nodes !! 2) g2
    let topicOk = setByUser && refusedWhenLocked && t0Final == Just t2 && t2Final == Just t2

    -- Roles: promote 1 to Moderator, demote 2 to Observer (muted), then back to User.
    rMod <- groupSetRole (nodes !! 0) g0 k1 Moderator
    rObs <- groupSetRole (nodes !! 0) g0 k2 Observer
    eventually world arriveBound $ do
      look
      role1 <- groupSelfRole (nodes !! 1) g1
      role2 <- groupSelfRole (nodes !! 2) g2
      pure (role1 == Just Moderator && role2 == Just Observer)
    obsSend <- groupSendMessage (nodes !! 2) g2 MessageNormal "muted"
    rUser <- groupSetRole (nodes !! 0) g0 k2 User
    eventually world arriveBound (look >> (== Just User) <$> groupSelfRole (nodes !! 2) g2)
    role1Now <- groupSelfRole (nodes !! 1) g1
    role2Now <- groupSelfRole (nodes !! 2) g2
    let rolesOk = rMod == Right () && rObs == Right () && obsSend == Left GroupSendNoVoice
          && rUser == Right () && role1Now == Just Moderator && role2Now == Just User

    -- Check voice states: VoiceModerators blocks User (2), and VoiceFounder
    -- also blocks Moderator (1).
    void (groupSetVoice (nodes !! 0) g0 VoiceModerators)
    eventually world arriveBound $ do
      look
      st2 <- groupSettings (nodes !! 2) g2
      st1 <- groupSettings (nodes !! 1) g1
      pure (fmap groupVoice st2 == Just VoiceModerators && fmap groupVoice st1 == Just VoiceModerators)
    canSpeakMod <- groupPeerCanSpeak (nodes !! 0) g0 k1
    canSpeakUser <- groupPeerCanSpeak (nodes !! 0) g0 k2
    userVoiceErr <- groupSendMessage (nodes !! 2) g2 MessageNormal "silenced"
    modVoiceRes <- groupSendMessage (nodes !! 1) g1 MessageNormal "mod-speaks"
    eventually world arriveBound $ do
      look
      h0 <- map snd . seenSaid <$> readIORef (seen !! 0)
      h2 <- map snd . seenSaid <$> readIORef (seen !! 2)
      pure ("mod-speaks" `elem` h0 && "mod-speaks" `elem` h2)
    look
    h0 <- map snd . seenSaid <$> readIORef (seen !! 0)
    h2 <- map snd . seenSaid <$> readIORef (seen !! 2)
    void (groupSetVoice (nodes !! 0) g0 VoiceFounder)
    eventually world arriveBound $ do
      look
      st1 <- groupSettings (nodes !! 1) g1
      pure (fmap groupVoice st1 == Just VoiceFounder)
    modFounderErr <- groupSendMessage (nodes !! 1) g1 MessageNormal "founder-only"
    canSpeakModFounder <- groupPeerCanSpeak (nodes !! 0) g0 k1
    void (groupSetVoice (nodes !! 0) g0 VoiceAll)
    let voiceOk = canSpeakMod && not canSpeakUser && not canSpeakModFounder
          && userVoiceErr == Left GroupSendNoVoice && isRight modVoiceRes
          && modFounderErr == Left GroupSendNoVoice
          && "mod-speaks" `elem` h0 && "mod-speaks" `elem` h2

    -- Kick 2 from the group, then 1 leaves with a part message.
    kickRes <- groupKickPeer (nodes !! 0) g0 k2
    eventually world arriveBound $ do
      look
      gone0 <- (== Nothing) <$> peerByKey (nodes !! 0) g0 k2
      gone1 <- (== Nothing) <$> peerByKey (nodes !! 1) g1 k2
      n2 <- seenGroupNotes <$> readIORef (seen !! 2)
      let selfKicked = any (\case { NoteModeration _ _ Nothing ModKick -> True; _ -> False }) n2
      pure (gone0 && gone1 && selfKicked)
    look
    gone0 <- (== Nothing) <$> peerByKey (nodes !! 0) g0 k2
    gone1 <- (== Nothing) <$> peerByKey (nodes !! 1) g1 k2
    n2 <- seenGroupNotes <$> readIORef (seen !! 2)
    let kickOk = kickRes == Right () && gone0 && gone1
          && any (\case { NoteModeration _ _ Nothing ModKick -> True; _ -> False }) n2

    left1 <- groupLeave (nodes !! 1) g1 partMsg
    eventually world arriveBound $ do
      look
      empty0 <- null <$> groupPeers (nodes !! 0) g0
      n0 <- seenGroupNotes <$> readIORef (seen !! 0)
      let sawPart = any (\case { NotePeerExit _ _ ExitQuit p -> p == partMsg; _ -> False }) n0
      pure (empty0 && sawPart)
    look
    empty0 <- null <$> groupPeers (nodes !! 0) g0
    n0 <- seenGroupNotes <$> readIORef (seen !! 0)
    let leaveOk = left1 && empty0 && any (\case { NotePeerExit _ _ ExitQuit p -> p == partMsg; _ -> False }) n0
    pure (GovOutcome profileOk privateOk customOk topicOk rolesOk voiceOk kickOk leaveOk)
  where
    isRight (Right _) = True
    isRight _         = False

-- | Group nicks, statuses, private messages, custom packets, topics and locks,
-- roles, voice states, kicks, and part messages work consistently.
groupModeration :: World -> [(String, Engine)] -> Property
groupModeration world named = withMaxSuccess (worldCases world) . property $ \gov -> monadicIO $ do
  let libraries = [fst (named !! (n `mod` length named)) | n <- govNodes gov]
  monitor (counterexample ("libraries: " <> show libraries))
  monitor (tabulate "libraries of group governance" [unwords (sort (nub libraries))])
  got <- run (runGovernance world (map snd named) gov)
  monitor (counterexample ("observed: " <> show got))
  assert (got == GovOutcome True True True True True True True True)

-- | Group peer limits reject extra joins with JoinFailFull until raised, and
-- privacy changes propagate to members.
groupAccess :: World -> [(String, Engine)] -> Property
groupAccess world named = withMaxSuccess (worldCases world) . forAll (vectorOf 3 (choose (0, 59))) $ \picks -> monadicIO $ do
  let libraries = [fst (named !! (n `mod` length named)) | n <- picks]
  monitor (counterexample ("libraries: " <> show libraries))
  monitor (tabulate "libraries of group access" [unwords (sort (nub libraries))])
  got <- run . withPeers world (map snd named) picks $ \peers -> do
    seen <- forM peers $ \_ -> newIORef unseen
    let nodes = map peerTox peers
        look = zipWithM_ watch seen peers
    eventually world meetBound $ do
      look
      ss <- mapM selfConnectionStatus nodes
      pure (all (/= NotConnected) ss)
    Just g0 <- groupNew (nodes !! 0) False "access" "zero"
    Right g1 <- groupJoin (nodes !! 1) (chatIdBytes g0) "one" BS.empty
    eventually world joinBound $ do
      look
      c0 <- length <$> groupPeers (nodes !! 0) g0
      c1 <- length <$> groupPeers (nodes !! 1) g1
      pure (c0 == 1 && c1 == 1)

    -- Cap the group at 2 peers; node 2 must be refused with JoinFailFull.
    lim2 <- groupSetPeerLimit (nodes !! 0) g0 2
    eventually world arriveBound $ do
      look
      st1 <- groupSettings (nodes !! 1) g1
      pure (fmap groupPeerLimit st1 == Just 2)
    Right g2a <- groupJoin (nodes !! 2) (chatIdBytes g0) "two" BS.empty
    let refusedFull = look >> elem (NoteJoinFail g2a JoinFailFull) . seenGroupNotes <$> readIORef (seen !! 2)
        joined2 g = look >> (== 2) . length <$> groupPeers (nodes !! 2) g
    eventually world joinBound ((||) <$> refusedFull <*> joined2 g2a)
    wasFull <- refusedFull
    notInYet <- not <$> joined2 g2a
    void (groupLeave (nodes !! 2) g2a BS.empty)
    writeIORef (seen !! 2) unseen

    -- Raise the limit to 3; node 2 can now join.
    lim3 <- groupSetPeerLimit (nodes !! 0) g0 3
    eventually world arriveBound $ do
      look
      st1 <- groupSettings (nodes !! 1) g1
      pure (fmap groupPeerLimit st1 == Just 3)
    Right g2b <- groupJoin (nodes !! 2) (chatIdBytes g0) "two" BS.empty
    eventually world joinBound (joined2 g2b)
    gotIn <- joined2 g2b

    -- Toggle privacy to private and back to public; members observe both.
    privOn <- groupSetPrivacy (nodes !! 0) g0 True
    eventually world arriveBound $ do
      look
      s1 <- groupSettings (nodes !! 1) g1
      s2 <- groupSettings (nodes !! 2) g2b
      pure (fmap groupPrivate s1 == Just True && fmap groupPrivate s2 == Just True)
    sawPriv <- (&&) <$> ((== Just True) . fmap groupPrivate <$> groupSettings (nodes !! 1) g1)
                    <*> ((== Just True) . fmap groupPrivate <$> groupSettings (nodes !! 2) g2b)
    privOff <- groupSetPrivacy (nodes !! 0) g0 False
    eventually world arriveBound $ do
      look
      s1 <- groupSettings (nodes !! 1) g1
      s2 <- groupSettings (nodes !! 2) g2b
      pure (fmap groupPrivate s1 == Just False && fmap groupPrivate s2 == Just False)
    sawPub <- (&&) <$> ((== Just False) . fmap groupPrivate <$> groupSettings (nodes !! 1) g1)
                   <*> ((== Just False) . fmap groupPrivate <$> groupSettings (nodes !! 2) g2b)
    pure (lim2 && wasFull && notInYet && lim3 && gotIn, privOn && sawPriv && privOff && sawPub)
  monitor (counterexample ("(peerLimitOk, privacyOk): " <> show got))
  assert (got == (True, True))

-- | A group whose members have no direct UDP links and reach each other through
-- TCP relays alone.
data GroupDetour = GroupDetour
  { gdGathering :: Gathering
  , gdRelays    :: [Int]
  } deriving (Eq, Show)

instance Arbitrary GroupDetour where
  arbitrary = do
    g <- arbitrary
    GroupDetour g { gatheringFaults = [] } <$> vectorOf (length (gatheringNodes g)) (choose (0, 59))
  shrink (GroupDetour g rs) = [ GroupDetour shorter rs | shorter <- shrink g ]

-- | Group members without direct links connect and talk through TCP relays.
groupDetour :: World -> [(String, Engine)] -> Property
groupDetour world named = withMaxSuccess (worldCases world) . property $ \(GroupDetour gathering picks) -> monadicIO $ do
  let libraries = [fst (named !! (n `mod` length named)) | n <- gatheringNodes gathering]
      relays = worldRelays world
      count = length (gatheringNodes gathering)
  monitor (counterexample ("libraries: " <> show libraries))
  monitor (tabulate "libraries of a relayed group" [unwords (sort (nub libraries))])
  cut <- maybe (fail "this world can't cut a link") pure (worldCut world)
  let prepare nodes = do
        sequence_ [ cut (nodes !! a) (nodes !! b) True | a <- [0 .. count - 1], b <- [a + 1 .. count - 1] ]
        zipWithM_ (\n pick -> addTcpRelay n (relays !! (pick `mod` length relays))) nodes picks
  assembly <- run (gatheredWith world (map snd named) prepare Nothing gathering)
  monitor (counterexample ("expected: " <> show (assembled gathering) <> "\nobserved: " <> show assembly))
  assert (assembly == assembled gathering)
