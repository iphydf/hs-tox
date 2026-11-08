{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
{-# LANGUAGE TupleSections     #-}
-- | Laws for conferences: creating, inviting, titles, peer lists, messages
-- without self-echo, leaving, and restoring after a crash.
module Tox.Client.Toxcore.Laws.Conferences
  ( Meeting (..)
  , MeetingResult (..)
  , conferences
  , ConferenceRejoin (..)
  , conferenceRejoin
  ) where

import           Control.Monad                   (forM, forM_, void, zipWithM_)
import qualified Data.ByteString                 as BS
import           Data.IORef                      (modifyIORef', newIORef,
                                                  readIORef, writeIORef)
import           Data.List                       (nub, sort)
import qualified Data.Map.Strict                 as Map
import           Data.Maybe                      (isJust, listToMaybe)
import           Test.QuickCheck
import           Test.QuickCheck.Monadic         (assert, monadicIO, monitor,
                                                  run)
import           Tox.Client.Toxcore
import           Tox.Client.Toxcore.Laws.Support

-- | A conference: node 0 creates it, invites friends in a tree, sets a title,
-- and members exchange messages.
data Meeting = Meeting
  { meetingNodes   :: [Int]
  , meetingFaults  :: [Fault]
  , meetingInvites :: [(Node, Node)]
  , meetingTitle   :: BS.ByteString
  , meetingSaid    :: [(Node, MessageType, BS.ByteString)]
  } deriving (Eq, Show)

instance Arbitrary Meeting where
  arbitrary = sized $ \size -> do
    count <- choose (2, 3)
    nodes <- vectorOf count (choose (0, 59))
    invites <- forM [1 .. count - 1] $ \invitee -> (, invitee) <$> choose (0, invitee - 1)
    title <- asciiText 1 30
    said <- listOf1 . resize (1 + size `div` 4) $
      (,,) <$> choose (0, count - 1) <*> elements [MessageNormal, MessageAction] <*> asciiText 1 40
    faults <- genFaults count
    pure (Meeting nodes faults invites title (take 6 said))

  shrink m =
    [ m { meetingFaults = fewer } | fewer <- shrinkList (const []) (meetingFaults m) ] ++
    [ m { meetingSaid = fewer } | fewer <- shrinkList (const []) (meetingSaid m), not (null fewer) ]

data MeetingResult = MeetingResult
  { mrPeers  :: [[Node]]
  , mrIds    :: Bool
    -- ^ Check that each conference has the ID from the invite.
  , mrTitles :: [Maybe BS.ByteString]
  , mrHeard  :: [Map.Map Node [(MessageType, BS.ByteString)]]
  , mrBye    :: [Maybe Node]
    -- ^ The author of the last message on all other nodes.
  } deriving (Eq, Show)

expectedMeeting :: Meeting -> MeetingResult
expectedMeeting (Meeting picks _ _ title said) = MeetingResult
  { mrPeers = [ nodes | _ <- nodes ]
  , mrIds = True
  , mrTitles = [ Just title | _ <- nodes ]
  , mrHeard = [ Map.fromListWith (flip (++)) [ (who, [(kind, msg)]) | (who, kind, msg) <- said, who /= n ] | n <- nodes ]
  , mrBye = [ Just (last nodes) | _ <- init nodes ]
  }
  where nodes = [0 .. length picks - 1]

runMeeting :: World
           -> [Engine]
           -> Maybe (Engine -> Tox -> [(GroupKind, BS.ByteString)] -> IO Peer, Node)
           -> Meeting
           -> IO MeetingResult
runMeeting world engines crash meeting@(Meeting picks faults invites title said) =
  withPeerList world engines picks $ \ref -> do
    seen <- readIORef ref >>= mapM (\_ -> newIORef unseen)
    confs <- newIORef (Map.empty :: Map.Map Node ConferenceId)
    sameIds <- newIORef True
    let count = length picks
        node n = peerTox . (!! n) <$> readIORef ref
        key n = selfPublicKey <$> node n
        look = readIORef ref >>= zipWithM_ watch seen
        sees a b = look >> key b >>= \k -> Map.findWithDefault False k . seenOnline <$> readIORef (seen !! a)
        conf n = Map.lookup n <$> readIORef confs
        inConf n f = conf n >>= maybe (pure Nothing) (\c -> node n >>= \tox -> Just <$> f tox c)
        befriend a b = node a >>= \tox -> key b >>= void . friendAddNoRequest tox
        faces = Map.fromList <$> forM [0 .. count - 1] (\n -> (, n) <$> key n)
        snapshot = do
          look
          who <- faces
          views <- forM [0 .. count - 1] $ \n -> do
            peers' <- maybe [] id <$> inConf n conferencePeers
            gotTitle <- maybe Nothing id <$> inConf n conferenceTitle
            let member p = Map.findWithDefault (-1) (conferencePeerPublicKey p) who
            c <- conf n
            heard <- case c of
              Nothing -> pure []
              Just cn -> reverse . Map.findWithDefault [] cn . seenConferenceSaid <$> readIORef (seen !! n)
            pure
              ( sort (nub (map member peers'))
              , gotTitle
              , Map.fromListWith (flip (++)) [ (Map.findWithDefault (-1) pk who, [(kind, msg)]) | (pk, kind, msg) <- heard ]
              )
          ids <- readIORef sameIds
          pure (MeetingResult (map (\(a, _, _) -> a) views) ids (map (\(_, b, _) -> b) views) (map (\(_, _, c) -> c) views) [])
        allSee present = all (\(n, others) -> n `notElem` present || sort (filter (`elem` present) others) == sort present)
          . zip [0 ..] . mrPeers <$> snapshot
    forM_ [0 .. count - 1] $ \n -> node n >>= \tox -> void (selfSetName tox (BS.pack [48 + fromIntegral n]))
    forM_ invites $ \(a, b) -> befriend a b >> befriend b a
    forM_ invites $ \(a, b) -> eventually world meetBound ((&&) <$> sees a b <*> sees b a)
    forM_ (worldHarm world) $ \harm -> forM_ faults $ \(Fault a b kind nth how) -> do
      from <- node a
      to <- node b
      harm from to kind nth how
    founder <- node 0
    conferenceNew founder >>= mapM_ (\c -> modifyIORef' confs (Map.insert 0 c) >> void (conferenceSetTitle founder c title))
    forM_ invites $ \(a, b) -> do
      eventually world joinBound $
        key b >>= \k -> maybe False id <$> inConf a (\tox c -> conferenceInvite tox k c)
      eventually world arriveBound $ do
        look
        ka <- key a
        not . null . Map.findWithDefault [] ka . seenConferenceInvites <$> readIORef (seen !! b)
      ka <- key a
      invs <- Map.findWithDefault [] ka . seenConferenceInvites <$> readIORef (seen !! b)
      case invs of
        (_, cookie) : _ -> do
          invitee <- node b
          conferenceJoin invitee ka cookie >>= either (const (pure ())) (\c -> do
            modifyIORef' sameIds (&& conferenceIdBytes c == BS.drop 3 cookie)
            modifyIORef' confs (Map.insert b c))
        [] -> pure ()
      let present = nub (0 : concat [ [x, y] | (x, y) <- takeWhile (/= (a, b)) invites ] ++ [a, b])
      eventually world joinBound $ do
        seenAll <- allSee present
        joined <- conf b >>= \case
          Nothing -> pure False
          Just cb -> elem cb . seenConferenceUp <$> readIORef (seen !! b)
        pure (seenAll && joined)
    eventually world arriveBound ((== mrTitles (expectedMeeting meeting)) . mrTitles <$> snapshot)
    forM_ crash $ \(restartNode, n) -> do
      saved <- maybe Nothing id <$> inConf n conferenceSave
      peer <- node n >>= \old -> restartNode (picked engines (picks !! n)) old [ (TextConference, c) | Just c <- [saved] ]
      replaced ref n peer
      writeIORef (seen !! n) unseen
      modifyIORef' confs (Map.delete n)
      forM_ (friendsOf invites n) (befriend n)
      restored <- maybe (pure Nothing) (conferenceRestore (peerTox peer)) saved
      forM_ restored $ \c -> modifyIORef' confs (Map.insert n c)
      eventually world joinBound $ do
        seenAll <- allSee [0 .. count - 1]
        titlesOk <- (== mrTitles (expectedMeeting meeting)) . mrTitles <$> snapshot
        pure (seenAll && titlesOk)
    forM_ said $ \(n, kind, msg) ->
      eventually world arriveBound (maybe False id <$> inConf n (\tox c -> conferenceSendMessage tox c kind msg))
    let bye = "bye bye"
        -- Get the author of the last message on all other nodes.
        farewells = do
          look
          who <- faces
          forM [0 .. count - 2] $ \n -> do
            c <- conf n
            heard <- maybe (pure []) (\cn -> Map.findWithDefault [] cn . seenConferenceSaid <$> readIORef (seen !! n)) c
            pure (listToMaybe [ Map.findWithDefault (-1) pk who | (pk, _, msg) <- heard, msg == bye ])
        wanted = expectedMeeting meeting
    eventually world arriveBound ((== wanted { mrBye = [] }) <$> snapshot)
    res <- snapshot
    -- The last node says something and leaves at once.
    void . inConf (count - 1) $ \tox c -> conferenceSendMessage tox c MessageNormal bye >> conferenceDelete tox c
    eventually world arriveBound ((== mrBye wanted) <$> farewells)
    (\heard -> res { mrBye = heard }) <$> farewells

-- | Conference members see the title, peers, and each other's messages once
-- and in order, with no self-echo.
conferences :: World -> [(String, Engine)] -> Property
conferences world named = withMaxSuccess (worldCases world) . property $ \generated -> monadicIO $ do
  let meeting = if isJust (worldHarm world) then generated else generated { meetingFaults = [] }
      libraries = [fst (named !! (n `mod` length named)) | n <- meetingNodes meeting]
  monitor (counterexample ("libraries: " <> show libraries))
  monitor (tabulate "libraries of a conference" [unwords (sort (nub libraries))])
  before <- run (worldHarmed world)
  got <- run (runMeeting world (map snd named) Nothing meeting)
  hit <- subtract before <$> run (worldHarmed world)
  monitor (tabulate "datagrams harmed in a conference" [show hit])
  let want = expectedMeeting meeting
  monitor (counterexample ("expected: " <> show want <> "\nobserved: " <> show got))
  assert (got == want)

data ConferenceRejoin = ConferenceRejoin Meeting Node
  deriving (Eq, Show)

instance Arbitrary ConferenceRejoin where
  arbitrary = do
    meeting <- arbitrary
    ConferenceRejoin meeting { meetingFaults = [] } <$> choose (0, length (meetingNodes meeting) - 1)

-- | A conference member that crashes and restores its saved conference sees
-- the other members again and exchanges messages with them.
conferenceRejoin :: World -> [(String, Engine)] -> Property
conferenceRejoin world named = withMaxSuccess (worldCases world) . property $ \(ConferenceRejoin meeting n) -> monadicIO $ do
  let libraries = [fst (named !! (k `mod` length named)) | k <- meetingNodes meeting]
  monitor (counterexample ("libraries: " <> show libraries <> ", crashes: " <> show n))
  monitor (tabulate "libraries of a conference rejoin" [unwords (sort (nub libraries))])
  restartNode <- maybe (fail "this world can't restart a node") pure (worldRestart world)
  got <- run (runMeeting world (map snd named) (Just (restartNode, n)) meeting)
  let want = expectedMeeting meeting
  monitor (counterexample ("expected: " <> show want <> "\nobserved: " <> show got))
  assert (got == want)
