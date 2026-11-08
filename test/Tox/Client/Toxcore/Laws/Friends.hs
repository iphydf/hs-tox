{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Laws for friend requests, nospam, friend deletion, profile and presence
-- updates, read receipts, and custom friend packets.
module Tox.Client.Toxcore.Laws.Friends
  ( Introduction (..)
  , introduction
  , Presence (..)
  , presence
  , CustomTraffic (..)
  , customPackets
  , handshake
  , flood
  , pause
  ) where

import           Control.Monad                   (forM, forM_, replicateM,
                                                  replicateM_, unless, void,
                                                  when, zipWithM_)
import qualified Data.ByteString                 as BS
import qualified Data.ByteString.Char8           as BC
import           Data.IORef                      (modifyIORef', newIORef,
                                                  readIORef)
import           Data.List                       (nub, sort)
import qualified Data.Map.Strict                 as Map
import           Data.Maybe                      (isJust)
import           Data.Word                       (Word32, Word8)
import           Test.QuickCheck
import           Test.QuickCheck.Monadic         (assert, monadicIO, monitor,
                                                  run)
import           Tox.Client.Toxcore
import           Tox.Client.Toxcore.Laws.Support

-- | A target node that changes its nospam, one requester using the current
-- address, and one using the old address.
data Introduction = Introduction
  { introNodes   :: [Int]
  , introNospam  :: Word32
  , introGoodMsg :: BS.ByteString
  , introOldMsg  :: BS.ByteString
  , introReply   :: BS.ByteString
  } deriving (Eq, Show)

instance Arbitrary Introduction where
  arbitrary = Introduction
    <$> vectorOf 3 (choose (0, 59))
    <*> arbitrary
    <*> asciiText 1 40
    <*> asciiText 1 40
    <*> asciiText 1 40

data IntroResult = IntroResult
  { introNospamMatches :: Bool
  , introGoodAddOk     :: Bool
  , introOldAddOk      :: Bool
  , introGotGood       :: [BS.ByteString]
  , introGotOld        :: [BS.ByteString]
  , introBothOnline    :: Bool
  , introGotReply      :: Bool
  , introDeleted       :: Bool
  , introSendAfterDel  :: Either SendMessageError Word32
  , introAsksAgain     :: Bool
  } deriving (Eq, Show)

runIntroduction :: World -> [Engine] -> Introduction -> IO IntroResult
runIntroduction world engines (Introduction picks wantedNospam goodMsg oldMsg replyMsg) =
  withPeers world engines picks $ \peers -> do
    seen <- forM peers $ \_ -> newIORef unseen
    let nodes = map peerTox peers
        key n = selfPublicKey (nodes !! n)
        look = zipWithM_ watch seen peers
        sees a b = look >> Map.findWithDefault False (key b) . seenOnline <$> readIORef (seen !! a)
    oldNospam <- selfGetNospam (nodes !! 0)
    let newNospam = if wantedNospam == oldNospam then oldNospam + 1 else wantedNospam
    staleAddr <- selfAddress (nodes !! 0)
    selfSetNospam (nodes !! 0) newNospam
    gotNospam <- selfGetNospam (nodes !! 0)
    freshAddr <- selfAddress (nodes !! 0)
    goodAdd <- friendAdd (nodes !! 1) freshAddr goodMsg
    oldAdd <- friendAdd (nodes !! 2) staleAddr oldMsg
    eventually world meetBound $ do
      look
      reqs <- Map.findWithDefault [] (key 1) . seenRequests <$> readIORef (seen !! 0)
      pure (goodMsg `elem` reqs)
    void (friendAddNoRequest (nodes !! 0) (key 1))
    eventually world meetBound ((&&) <$> sees 0 1 <*> sees 1 0)
    online <- (&&) <$> sees 0 1 <*> sees 1 0
    void (friendSendMessage (nodes !! 0) (key 1) MessageNormal replyMsg)
    eventually world arriveBound $ do
      look
      got <- Map.findWithDefault [] (key 0) . seenReceived <$> readIORef (seen !! 1)
      pure (replyMsg `elem` got)
    look
    s0 <- readIORef (seen !! 0)
    s1 <- readIORef (seen !! 1)
    deleted <- friendDelete (nodes !! 0) (key 1)
    afterDel <- friendSendMessage (nodes !! 0) (key 1) MessageNormal "after"
    void (friendDelete (nodes !! 1) (key 0))
    void (friendAdd (nodes !! 1) freshAddr "again")
    let askedAgain = look >> elem "again" . Map.findWithDefault [] (key 1) . seenRequests <$> readIORef (seen !! 0)
    eventually world meetBound askedAgain
    asked <- askedAgain
    pure IntroResult
      { introNospamMatches = gotNospam == newNospam
      , introGoodAddOk = goodAdd == Right (key 0)
      , introOldAddOk = oldAdd == Right (key 0)
      , introGotGood = reverse (Map.findWithDefault [] (key 1) (seenRequests s0))
      , introGotOld = reverse (Map.findWithDefault [] (key 2) (seenRequests s0))
      , introBothOnline = online
      , introGotReply = replyMsg `elem` Map.findWithDefault [] (key 0) (seenReceived s1)
      , introDeleted = deleted
      , introSendAfterDel = afterDel
      , introAsksAgain = asked
      }

-- | Friend requests match the current nospam, ignore stale addresses, connect
-- once accepted, and stop once the friend is deleted. A deleted friend can send
-- another request.
introduction :: World -> [(String, Engine)] -> Property
introduction world named = withMaxSuccess (worldCases world) . property $ \intro -> monadicIO $ do
  let libraries = [fst (named !! (n `mod` length named)) | n <- introNodes intro]
  monitor (counterexample ("libraries: " <> show libraries))
  monitor (tabulate "libraries of an introduction" [unwords (sort (nub libraries))])
  res <- run (runIntroduction world (map snd named) intro)
  monitor (counterexample ("result: " <> show res))
  assert $
    introNospamMatches res
      && introGoodAddOk res
      && introOldAddOk res
      && introGotGood res == [introGoodMsg intro]
      && null (introGotOld res)
      && introBothOnline res
      && introGotReply res
      && introDeleted res
      && introSendAfterDel res == Left SendFriendNotFound
      && introAsksAgain res

-- | Profile updates, typing changes, and typed messages between two friends.
data Presence = Presence
  { presNodes     :: [Int]
  , presFaults    :: [Fault]
  , presName      :: BS.ByteString
  , presStatusMsg :: BS.ByteString
  , presStatus    :: UserStatus
  , presTypingEnd :: Bool
  , presMessages  :: [(Node, MessageType, BS.ByteString)]
  } deriving (Eq, Show)

instance Arbitrary Presence where
  arbitrary = do
    nodes <- vectorOf 2 (choose (0, 59))
    faults <- genFaults 2
    name <- asciiText 1 32
    statusMsg <- asciiText 1 40
    status <- elements [Away, Busy]
    typingEnd <- arbitrary
    msgs <- listOf1 $ (,,) <$> elements [0, 1] <*> elements [MessageNormal, MessageAction] <*> asciiText 1 50
    pure (Presence nodes faults name statusMsg status typingEnd (take 6 msgs))

  shrink p =
    [ p { presFaults = fewer } | fewer <- shrinkList (const []) (presFaults p) ] ++
    [ p { presMessages = fewer } | fewer <- shrinkList (const []) (presMessages p), not (null fewer) ]

data PresenceOutcome = PresenceOutcome
  { poName          :: Maybe BS.ByteString
  , poStatusMsg     :: Maybe BS.ByteString
  , poStatus        :: Maybe UserStatus
  , poTypingSawTrue :: Bool
  , poTypingFinal   :: Maybe Bool
  , poMessages      :: Map.Map (Node, Node) [(MessageType, BS.ByteString)]
  , poReceiptsOk    :: Bool
  } deriving (Eq, Show)

expectedPresence :: Presence -> PresenceOutcome
expectedPresence p = PresenceOutcome
  { poName = Just (presName p)
  , poStatusMsg = Just (presStatusMsg p)
  , poStatus = Just (presStatus p)
  , poTypingSawTrue = True
  , poTypingFinal = Just (presTypingEnd p)
  , poMessages = Map.fromListWith (flip (++))
      [ ((1 - from, from), [(kind, body)]) | (from, kind, body) <- presMessages p ]
  , poReceiptsOk = True
  }

runPresence :: World -> [Engine] -> Presence -> IO PresenceOutcome
runPresence world engines pres@(Presence picks faults name statusMsg status typingEnd msgs) =
  withPeers world engines picks $ \peers -> do
    seen <- forM peers $ \_ -> newIORef unseen
    let nodes = map peerTox peers
        key n = selfPublicKey (nodes !! n)
        look = zipWithM_ watch seen peers
    befriendAll world peers seen [(0, 1)]
    forM_ (worldHarm world) $ \harm ->
      forM_ faults $ \(Fault a b kind nth how) -> harm (nodes !! a) (nodes !! b) kind nth how
    void (selfSetName (nodes !! 0) name)
    void (selfSetStatusMessage (nodes !! 0) statusMsg)
    selfSetStatus (nodes !! 0) status
    void (friendSetTyping (nodes !! 0) (key 1) True)
    eventually world arriveBound $ do
      look
      s1 <- readIORef (seen !! 1)
      pure (Map.lookup (key 0) (seenTyping s1) == Just True)
    look
    sawTrue <- (== Just True) . Map.lookup (key 0) . seenTyping <$> readIORef (seen !! 1)
    unless typingEnd $ void (friendSetTyping (nodes !! 0) (key 1) False)
    sentIds <- newIORef (Map.empty :: Map.Map Node [Word32])
    forM_ msgs $ \(from, kind, body) -> do
      let to = 1 - from
      res <- friendSendMessage (nodes !! from) (key to) kind body
      forM_ res $ \mid -> modifyIORef' sentIds (Map.insertWith (++) from [mid])
    let observe = do
          look
          s0 <- readIORef (seen !! 0)
          s1 <- readIORef (seen !! 1)
          wantedIds <- readIORef sentIds
          let gotMsgs = Map.filter (not . null) $ Map.fromList
                [ ((1, 0), reverse (Map.findWithDefault [] (key 0) (seenTypedMessages s1)))
                , ((0, 1), reverse (Map.findWithDefault [] (key 1) (seenTypedMessages s0)))
                ]
              receiptsOk = all (\(from, expectedIds) ->
                let gotIds = Map.findWithDefault [] (key (1 - from)) . seenReceipts $ if from == 0 then s0 else s1
                in sort gotIds == sort expectedIds) (Map.toList wantedIds)
                && sum (map length (Map.elems wantedIds)) == length msgs
          pure PresenceOutcome
            { poName = Map.lookup (key 0) (seenNames s1)
            , poStatusMsg = Map.lookup (key 0) (seenStatusMessages s1)
            , poStatus = Map.lookup (key 0) (seenUserStatuses s1)
            , poTypingSawTrue = sawTrue
            , poTypingFinal = Map.lookup (key 0) (seenTyping s1)
            , poMessages = gotMsgs
            , poReceiptsOk = receiptsOk
            }
    eventually world arriveBound ((== expectedPresence pres) <$> observe)
    observe

-- | Friends see each other's name, status message, user status, typing state,
-- message kinds, and read receipts.
presence :: World -> [(String, Engine)] -> Property
presence world named = withMaxSuccess (worldCases world) . property $ \generated -> monadicIO $ do
  let pres = if isJust (worldHarm world) then generated else generated { presFaults = [] }
      libraries = [fst (named !! (n `mod` length named)) | n <- presNodes pres]
  monitor (counterexample ("libraries: " <> show libraries))
  monitor (tabulate "libraries of presence" [unwords (sort (nub libraries))])
  before <- run (worldHarmed world)
  got <- run (runPresence world (map snd named) pres)
  hit <- subtract before <$> run (worldHarmed world)
  monitor (tabulate "datagrams harmed in presence" [show hit])
  let want = expectedPresence pres
  monitor (counterexample ("expected: " <> show want <> "\nobserved: " <> show got))
  assert (got == want)

-- | Lossless and lossy custom packets between two friends.
data CustomTraffic = CustomTraffic
  { ctNodes    :: [Int]
  , ctFaults   :: [Fault]
  , ctLossless :: [(Node, BS.ByteString)]
  , ctLossy    :: [(Node, BS.ByteString)]
  } deriving (Eq, Show)

instance Arbitrary CustomTraffic where
  arbitrary = do
    nodes <- vectorOf 2 (choose (0, 59))
    faults <- genFaults 2
    let genPkt lo hi = do
          from <- elements [0, 1]
          pid <- choose (lo :: Word8, hi)
          body <- asciiText 1 60
          pure (from, BS.cons pid body)
    lossless <- take 6 <$> listOf1 (genPkt 160 191)
    lossy <- take 4 <$> listOf1 (genPkt 200 254)
    pure (CustomTraffic nodes faults lossless lossy)

  shrink c =
    [ c { ctFaults = fewer } | fewer <- shrinkList (const []) (ctFaults c) ] ++
    [ c { ctLossless = fewer } | fewer <- shrinkList (const []) (ctLossless c), not (null fewer) ] ++
    [ c { ctLossy = fewer } | fewer <- shrinkList (const []) (ctLossy c), not (null fewer) ]

data CustomOutcome = CustomOutcome
  { coErrorsOk :: Bool
  , coLossless :: Map.Map (Node, Node) [BS.ByteString]
  , coLossy    :: Map.Map (Node, Node) [BS.ByteString]
  } deriving (Eq, Show)

runCustom :: World -> [Engine] -> CustomTraffic -> IO CustomOutcome
runCustom world engines (CustomTraffic picks faults lossless lossy) =
  withPeers world engines picks $ \peers -> do
    seen <- forM peers $ \_ -> newIORef unseen
    let nodes = map peerTox peers
        key n = selfPublicKey (nodes !! n)
        look = zipWithM_ watch seen peers
    befriendAll world peers seen [(0, 1)]
    -- Invalid, empty, and oversized custom packets are rejected before sending.
    eEmpty <- friendSendLosslessPacket (nodes !! 0) (key 1) BS.empty
    eBadLo <- friendSendLosslessPacket (nodes !! 0) (key 1) (BS.pack [159, 1])
    eBadHi <- friendSendLosslessPacket (nodes !! 0) (key 1) (BS.pack [192, 1])
    eTooLong <- friendSendLosslessPacket (nodes !! 0) (key 1) (BS.cons 160 (BS.replicate maxMessageLength 65 <> "x"))
    let errorsOk = eEmpty == Left CustomEmpty
          && eBadLo == Left CustomInvalid
          && eBadHi == Left CustomInvalid
          && eTooLong == Left CustomTooLong
    forM_ (worldHarm world) $ \harm ->
      forM_ faults $ \(Fault a b kind nth how) -> harm (nodes !! a) (nodes !! b) kind nth how
    forM_ lossless $ \(from, pkt) -> sendRetry world (nodes !! from) (key (1 - from)) pkt
    forM_ lossy $ \(from, pkt) -> friendQueueLossyPacket (nodes !! from) (key (1 - from)) pkt
    let wantLossless = Map.fromListWith (flip (++)) [ ((1 - from, from), [pkt]) | (from, pkt) <- lossless ]
        wantLossy = Map.fromListWith (flip (++)) [ ((1 - from, from), [pkt]) | (from, pkt) <- lossy ]
        observe = do
          look
          s0 <- readIORef (seen !! 0)
          s1 <- readIORef (seen !! 1)
          let gotL = Map.filter (not . null) $ Map.fromList
                [ ((1, 0), reverse (Map.findWithDefault [] (key 0) (seenLossless s1)))
                , ((0, 1), reverse (Map.findWithDefault [] (key 1) (seenLossless s0)))
                ]
              gotY = Map.filter (not . null) $ Map.fromList
                [ ((1, 0), reverse (Map.findWithDefault [] (key 0) (seenLossy s1)))
                , ((0, 1), reverse (Map.findWithDefault [] (key 1) (seenLossy s0)))
                ]
          pure (CustomOutcome errorsOk gotL gotY)
        done o = coLossless o == wantLossless && (not (null faults) || coLossy o == wantLossy)
    eventually world arriveBound (done <$> observe)
    observe
  where
    sendRetry w tox pk pkt = go (50 :: Int)
      where
        go 0 = pure ()
        go left = friendSendLosslessPacket tox pk pkt >>= \case
          Left CustomSendQueueFull -> worldPass w 100 >> go (left - 1)
          _                        -> pure ()

-- | Friends exchange lossless custom packets once in order, deliver lossy
-- custom packets without corruption, and reject invalid packets.
customPackets :: World -> [(String, Engine)] -> Property
customPackets world named = withMaxSuccess (worldCases world) . property $ \generated -> monadicIO $ do
  let ct = if isJust (worldHarm world) then generated else generated { ctFaults = [] }
      libraries = [fst (named !! (n `mod` length named)) | n <- ctNodes ct]
      wantLossless = Map.fromListWith (flip (++)) [ ((1 - from, from), [pkt]) | (from, pkt) <- ctLossless ct ]
      wantLossy = Map.fromListWith (flip (++)) [ ((1 - from, from), [pkt]) | (from, pkt) <- ctLossy ct ]
  monitor (counterexample ("libraries: " <> show libraries))
  monitor (tabulate "libraries of custom packets" [unwords (sort (nub libraries))])
  before <- run (worldHarmed world)
  got <- run (runCustom world (map snd named) ct)
  hit <- subtract before <$> run (worldHarmed world)
  monitor (tabulate "datagrams harmed in custom packets" [show hit])
  monitor (counterexample ("expected lossless: " <> show wantLossless <> "\nobserved: " <> show got))
  let lossyOk = if null (ctFaults ct)
        then coLossy got == wantLossy
        else all (\(pair, pkts) -> all (`elem` Map.findWithDefault [] pair wantLossy) pkts) (Map.toList (coLossy got))
  assert (coErrorsOk got && coLossless got == wantLossless && lossyOk)

-- | Override the handshake mode for an engine.
withHandshake :: HandshakeMode -> Engine -> Engine
withHandshake mode engine = engine
  { engineStart = \opts -> engineStart engine opts { optHandshakeMode = mode }
  , engineMachine = fmap (\start opts -> start opts { optHandshakeMode = mode }) (engineMachine engine)
  }

-- | Compatible handshake modes connect and exchange messages; NoiseOnly and
-- LegacyOnly must not connect.
handshake :: World -> [(String, Engine)] -> Property
handshake world named = withMaxSuccess (worldCases world) . forAll gen $ \(a, b, modes, msg) -> monadicIO $ do
  let engines = map snd named
      left = picked engines a
      right = picked engines b
      pairName = unwords (sort (nub [fst (named !! (a `mod` length named)), fst (named !! (b `mod` length named))]))
  monitor (counterexample ("libraries: " <> pairName <> ", modes: " <> show modes))
  monitor (tabulate "libraries of a handshake" [pairName])
  ok <- run $ case modes of
    (NoiseOnly, LegacyOnly) -> withPeers world [withHandshake NoiseOnly left, withHandshake LegacyOnly right] [0, 1] $ \peers -> do
      seen <- forM peers $ \_ -> newIORef unseen
      let nodes = map peerTox peers
          key n = selfPublicKey (nodes !! n)
          look = zipWithM_ watch seen peers
      void (friendAddNoRequest (nodes !! 0) (key 1))
      void (friendAddNoRequest (nodes !! 1) (key 0))
      worldPass world 30000
      look
      s0 <- selfConnectionStatus (nodes !! 0)
      s1 <- selfConnectionStatus (nodes !! 1)
      o0 <- Map.findWithDefault False (key 1) . seenOnline <$> readIORef (seen !! 0)
      o1 <- Map.findWithDefault False (key 0) . seenOnline <$> readIORef (seen !! 1)
      pure (s0 /= NotConnected && s1 /= NotConnected && not o0 && not o1)
    (m1, m2) -> withPeers world [withHandshake m1 left, withHandshake m2 right] [0, 1] $ \peers -> do
      seen <- forM peers $ \_ -> newIORef unseen
      let nodes = map peerTox peers
          key n = selfPublicKey (nodes !! n)
          look = zipWithM_ watch seen peers
          sees x y = look >> Map.findWithDefault False (key y) . seenOnline <$> readIORef (seen !! x)
          got x y = look >> elem msg . Map.findWithDefault [] (key y) . seenReceived <$> readIORef (seen !! x)
      void (friendAddNoRequest (nodes !! 0) (key 1))
      void (friendAddNoRequest (nodes !! 1) (key 0))
      eventually world meetBound ((&&) <$> sees 0 1 <*> sees 1 0)
      up <- (&&) <$> sees 0 1 <*> sees 1 0
      when up $ do
        void (friendSendMessage (nodes !! 0) (key 1) MessageNormal msg)
        void (friendSendMessage (nodes !! 1) (key 0) MessageNormal msg)
        eventually world arriveBound ((&&) <$> got 1 0 <*> got 0 1)
      (&&) <$> got 1 0 <*> got 0 1
  assert ok
  where
    modePairs = [(NoiseOnly, NoiseAndLegacy), (LegacyOnly, NoiseAndLegacy), (NoiseOnly, NoiseOnly), (NoiseOnly, LegacyOnly)]
    gen = (,,,) <$> choose (0, 59) <*> choose (0, 59) <*> elements modePairs <*> asciiText 1 40

-- | A friend sends many messages while our client doesn't take any events. Some of them
-- wait in memory, and all of them arrive later.
flood :: World -> [(String, Engine)] -> Property
flood world named = onEach world named $ \ours theirs -> do
  let texts = [ BC.pack (show n) | n <- [1 .. 3000 :: Int] ]
  (early, late) <- run . withPeers world (map snd named) [theirs, ours] $ \peers -> do
    seen <- forM peers $ \_ -> newIORef unseen
    befriendAll world peers seen [(0, 1)]
    let sender = peers !! 0
        receiver = peers !! 1
        taken = peerEvents receiver >>= \events -> pure [ text | FriendMessage _ _ text <- events ]
    forM_ texts $ friendSendMessage (peerTox sender) (selfPublicKey (peerTox receiver)) MessageNormal
    replicateM_ 50 (worldPass world 100 >> peerEvents sender)
    early <- taken
    late <- replicateM 50 (worldPass world 100 >> peerEvents sender >> taken)
    pure (early, concat late)
  monitor (counterexample ("waiting: " <> show (length early) <> ", later: " <> show (length late)))
  assert (length early <= 2048 && early <> late == texts)

-- | A friend's phone sleeps for some seconds while we send a lot. After that, it soon
-- gets everything.
pause :: World -> [(String, Engine)] -> Property
pause world named = onEach world named $ \ours theirs -> do
  (early, late) <- run . withPeers world (map snd named) [ours, theirs] $ \peers -> do
    seen <- forM peers $ \_ -> newIORef unseen
    befriendAll world peers seen [(0, 1)]
    let sender = peers !! 0
        receiver = peers !! 1
        freeze on = forM_ (worldFreeze world) $ \act -> act (peerTox receiver) on
        passing = worldPass world 50 >> peerEvents sender
        sending part = forM_ part $ friendSendMessage (peerTox sender) (selfPublicKey (peerTox receiver)) MessageNormal
        taken = peerEvents receiver >>= \events -> pure [ text | FriendMessage _ _ text <- events ]
        (before, during) = splitAt 5 parts
    early <- forM before $ \part -> sending part >> passing >> taken
    freeze True
    mapM_ (\part -> sending part >> passing) during
    replicateM_ 60 passing
    freeze False
    late <- replicateM 120 (passing >> taken)
    pure (concat early, concat late)
  monitor (counterexample ("arrived before: " <> show (length early) <> ", after: " <> show (length late)))
  assert (early <> late == concat parts)
  where
    -- The friend misses more messages than one report can ask for.
    parts = [ [ BC.pack (show (150 * part + n)) | n <- [1 .. 150] ] | part <- [0 .. 17 :: Int] ]
