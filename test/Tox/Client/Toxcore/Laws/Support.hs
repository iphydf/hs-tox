{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Shared types, event watchers, bounds and helpers for the 'Tox' interface
-- laws.
module Tox.Client.Toxcore.Laws.Support
  ( World (..)
  , Peer (..)
  , Node
  , Fault (..)
  , Harm (..)
  , harmed
  , connectionKinds
  , Seen (..)
  , FileOffer (..)
  , GroupNote (..)
  , unseen
  , watch
  , meetBound
  , arriveBound
  , joinBound
  , missBound
  , eventually
  , onEach
  , withPeers
  , withPeerList
  , picked
  , replaced
  , friendsOf
  , befriendAll
  , asciiText
  , genFaults
  ) where

import           Control.Exception       (SomeException, bracket, try)
import           Control.Monad           (forM_, unless, void, zipWithM_)
import           Data.Bits               (xor)
import qualified Data.ByteString         as BS
import           Data.IORef              (IORef, modifyIORef', newIORef,
                                          readIORef)
import qualified Data.Map.Strict         as Map
import           Data.Word               (Word16, Word32, Word64, Word8)
import           Test.QuickCheck
import           Test.QuickCheck.Monadic (PropertyM, monadicIO, monitor)
import           Tox.Client.Toxcore

-- | Where the nodes of a scenario live.
data World = World
  { worldCases   :: Int
    -- ^ How many scenarios to try. A world with real time affords few.
  , worldSpawn   :: Engine -> IO Peer
    -- ^ Start a node that can find the other nodes of this world.
  , worldRelays  :: [NodeInfo]
    -- ^ The relays that a node of this world can use.
  , worldPass    :: Int -> IO ()
    -- ^ Let this many milliseconds pass.
  , worldHarm    :: Maybe (Tox -> Tox -> Maybe Word8 -> Int -> Harm -> IO ())
    -- ^ Harm one datagram on its way from the first node to the second: the
    -- n-th from now, of this kind if one is given. A world that can't do this
    -- gets scenarios without faults.
  , worldHarmed  :: IO Int
    -- ^ How many datagrams the world has harmed so far.
  , worldCut     :: Maybe (Tox -> Tox -> Bool -> IO ())
    -- ^ Cut the link between two nodes, so that nothing gets from one to the
    -- other, or heal it again. Only the 'simulatedLaws' need this.
  , worldFreeze  :: Maybe (Tox -> Bool -> IO ())
    -- ^ Stop running a node, or run it again. Some of what arrives meanwhile
    -- waits for it.
  , worldWoken   :: Maybe (Tox -> IO Int)
    -- ^ How many times the node has woken up by itself so far, with nothing
    -- from the network to wake it. Only the 'simulatedLaws' need this.
  , worldStart   :: Maybe (SaveData -> [(GroupKind, BS.ByteString)] -> Engine -> IO Peer)
    -- ^ Start a node with save data and saved groups.
  , worldRestart :: Maybe (Engine -> Tox -> [(GroupKind, BS.ByteString)] -> IO Peer)
    -- ^ Crash the node and start the same identity again on the library. The
    -- library gets the saved groups at start. Nothing that the node sent on the
    -- way out arrives. Only the 'simulatedLaws' need this.
  }

-- | A node as a world hands it out.
data Peer = Peer
  { peerTox    :: Tox
  , peerEvents :: IO [Event]
    -- ^ Take the events since the last call.
  }

-- | A node of a scenario, by its place in the node list.
type Node = Int

-- | Something that goes wrong on the network, at a place the scenario names.
-- Random loss almost never hits the moments that matter.
data Fault
  = Fault Node Node (Maybe Word8) Int Harm
    -- ^ The n-th datagram from the first node to the second comes to harm,
    -- counting only those of this kind if one is given.
  deriving (Eq, Show)

-- | What a network may do to a datagram. Nothing here needs a key: anybody on
-- the way can do it.
data Harm
  = Lost
  | Twice
    -- ^ It arrives two times.
  | Late Int
    -- ^ It arrives this many milliseconds late, after datagrams sent later.
  | Flipped Int Word8
    -- ^ A copy with one byte changed arrives as well.
  | Short Int
    -- ^ A copy that is cut off arrives as well.
  | Noise [Word8]
    -- ^ Made-up bytes of the same kind arrive as well.
  deriving (Eq, Show)

-- | What arrives of a datagram that comes to harm, and how many milliseconds
-- late.
harmed :: Harm -> BS.ByteString -> [(Int, BS.ByteString)]
harmed harm bytes = case harm of
  Lost -> []
  Twice -> [(0, bytes), (0, bytes)]
  Late by -> [(by, bytes)]
  Flipped at with -> [(0, bytes), (0, BS.pack (zipWith (\i b -> if i == at `mod` size then b `xor` with else b) [0 ..] (BS.unpack bytes)))]
  Short keep -> [(0, bytes), (0, BS.take (keep `mod` size) bytes)]
  Noise noise -> [(0, bytes), (0, BS.take 1 bytes <> BS.pack noise)]
  where size = max 1 (BS.length bytes)

instance Arbitrary Harm where
  arbitrary = frequency
    [ (3, pure Lost)
    , (2, pure Twice)
    , (2, Late <$> choose (1, 3000))
    , (2, Flipped <$> choose (0, 2000) <*> choose (1, 255))
    , (1, Short <$> choose (0, 2000))
    , (1, Noise <$> resize 100 arbitrary)
    ]

-- | The kinds of datagram that make and carry a connection between friends,
-- and those of a group. A datagram's first byte is its kind.
connectionKinds :: [Word8]
connectionKinds = [0x18, 0x19, 0x1a, 0x1b, 0x5a, 0x5b, 0x5c]

-- | An incoming file offer recorded from a 'FileReceive' event.
data FileOffer = FileOffer
  { offerNumber :: Word64
  , offerKind   :: Word32
  , offerSize   :: Word64
  , offerFileId :: BS.ByteString
  , offerName   :: BS.ByteString
  } deriving (Eq, Show)

-- | Group events recorded for a single node.
data GroupNote
  = NoteSelfJoin ChatId
  | NoteJoinFail ChatId JoinFail
  | NotePrivate ChatId PublicKey MessageType BS.ByteString
  | NoteCustom ChatId PublicKey BS.ByteString
  | NoteCustomPrivate ChatId PublicKey BS.ByteString
  | NoteTopic ChatId BS.ByteString
  | NoteModeration ChatId (Maybe PublicKey) (Maybe PublicKey) Moderation
  | NoteRolesChanged ChatId
  | NotePeerExit ChatId PublicKey ExitType BS.ByteString
  | NotePeerName ChatId PublicKey BS.ByteString
  | NotePeerStatus ChatId PublicKey Word8
  | NoteTopicLock ChatId Bool
  | NoteVoice ChatId Voice
  | NotePassword ChatId BS.ByteString
  | NotePrivacy ChatId Bool
  | NotePeerLimit ChatId Word16
  deriving (Eq, Show)

-- | What one node has seen so far.
data Seen = Seen
  { seenOnline            :: Map.Map PublicKey Bool
  , seenStatus            :: Map.Map PublicKey ConnectionStatus
  , seenHistory           :: Map.Map PublicKey [Bool]
    -- ^ Each change between online and offline, newest first.
  , seenRoutes            :: Map.Map PublicKey [ConnectionStatus]
    -- ^ Each change of how a friend is reached while online, newest first.
  , seenRequests          :: Map.Map PublicKey [BS.ByteString]
    -- ^ Friend request messages from each sender, newest first.
  , seenReceived          :: Map.Map PublicKey [BS.ByteString]
    -- ^ Friend message payloads, newest first.
  , seenTypedMessages     :: Map.Map PublicKey [(MessageType, BS.ByteString)]
    -- ^ Friend messages with their kind, newest first.
  , seenReceipts          :: Map.Map PublicKey [Word32]
    -- ^ Read receipts received from each friend, newest first.
  , seenNames             :: Map.Map PublicKey BS.ByteString
  , seenStatusMessages    :: Map.Map PublicKey BS.ByteString
  , seenUserStatuses      :: Map.Map PublicKey UserStatus
  , seenTyping            :: Map.Map PublicKey Bool
  , seenLossless          :: Map.Map PublicKey [BS.ByteString]
    -- ^ Custom lossless packets from each friend, newest first.
  , seenLossy             :: Map.Map PublicKey [BS.ByteString]
    -- ^ Custom lossy packets from each friend, newest first.
  , seenFileOffers        :: Map.Map PublicKey [FileOffer]
    -- ^ Incoming file offers from each friend, newest first.
  , seenFileChunks        :: Map.Map (PublicKey, Word64) [(Word64, BS.ByteString)]
    -- ^ Incoming file chunks (position, data), newest first.
  , seenFileRequests      :: [(PublicKey, Word64, Word64, Int)]
    -- ^ Outgoing chunk requests, newest first.
  , seenFileControls      :: Map.Map (PublicKey, FileRef) [FileControl]
    -- ^ File control events, newest first.
  , seenConferenceInvites :: Map.Map PublicKey [(Word8, BS.ByteString)]
    -- ^ Conference invites from each friend, newest first.
  , seenConferenceUp      :: [ConferenceId]
  , seenConferenceSaid    :: Map.Map ConferenceId [(PublicKey, MessageType, BS.ByteString)]
    -- ^ Conference messages, newest first.
  , seenConferenceTitles  :: Map.Map ConferenceId BS.ByteString
  , seenInvites           :: Map.Map PublicKey BS.ByteString
    -- ^ The newest group invite from each friend.
  , seenSaid              :: [(PublicKey, BS.ByteString)]
    -- ^ Group messages, newest first.
  , seenGroupNotes        :: [GroupNote]
    -- ^ Other group events, newest first.
  }

unseen :: Seen
unseen = Seen
  Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty
  Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty
  [] Map.empty Map.empty [] Map.empty Map.empty Map.empty [] []

-- | Take in what a node reports.
watch :: IORef Seen -> Peer -> IO ()
watch seen peer = peerEvents peer >>= \events -> modifyIORef' seen (\s -> foldl see s events)
  where
    see s = \case
      FriendConnectionChanged pk status -> let online = status /= NotConnected in s
        { seenOnline = Map.insert pk online (seenOnline s)
        , seenStatus = Map.insert pk status (seenStatus s)
        , seenHistory = Map.alter (Just . changed online . maybe [] id) pk (seenHistory s)
        , seenRoutes = if online then Map.alter (Just . changed status . maybe [] id) pk (seenRoutes s) else seenRoutes s
        }
      FriendRequest pk message -> s { seenRequests = Map.insertWith (++) pk [message] (seenRequests s) }
      FriendMessage pk kind message -> s
        { seenReceived = Map.insertWith (++) pk [message] (seenReceived s)
        , seenTypedMessages = Map.insertWith (++) pk [(kind, message)] (seenTypedMessages s)
        }
      FriendReadReceipt pk msgId -> s { seenReceipts = Map.insertWith (++) pk [msgId] (seenReceipts s) }
      FriendName pk name -> s { seenNames = Map.insert pk name (seenNames s) }
      FriendStatusMessage pk message -> s { seenStatusMessages = Map.insert pk message (seenStatusMessages s) }
      FriendStatus pk status -> s { seenUserStatuses = Map.insert pk status (seenUserStatuses s) }
      FriendTyping pk typing -> s { seenTyping = Map.insert pk typing (seenTyping s) }
      FriendLosslessPacket pk packet -> s { seenLossless = Map.insertWith (++) pk [packet] (seenLossless s) }
      FriendLossyPacket pk packet -> s { seenLossy = Map.insertWith (++) pk [packet] (seenLossy s) }
      FileReceive pk n kind size fid name ->
        s { seenFileOffers = Map.insertWith (++) pk [FileOffer n kind size fid name] (seenFileOffers s) }
      FileReceiveChunk pk n pos chunk ->
        s { seenFileChunks = Map.insertWith (++) (pk, n) [(pos, chunk)] (seenFileChunks s) }
      FileChunkRequest pk n pos len ->
        s { seenFileRequests = (pk, n, pos, len) : seenFileRequests s }
      FileControlChanged pk ref ctl ->
        s { seenFileControls = Map.insertWith (++) (pk, ref) [ctl] (seenFileControls s) }
      ConferenceInvite pk kind cookie ->
        s { seenConferenceInvites = Map.insertWith (++) pk [(kind, cookie)] (seenConferenceInvites s) }
      ConferenceConnected c -> s { seenConferenceUp = c : seenConferenceUp s }
      ConferenceMessage c from kind message ->
        s { seenConferenceSaid = Map.insertWith (++) c [(from, kind, message)] (seenConferenceSaid s) }
      ConferenceTitle c _ title -> s { seenConferenceTitles = Map.insert c title (seenConferenceTitles s) }
      GroupInvite pk invite _ -> s { seenInvites = Map.insert pk invite (seenInvites s) }
      GroupMessage _ from _ message _ -> s { seenSaid = (from, message) : seenSaid s }
      GroupSelfJoin g -> note s (NoteSelfJoin g)
      GroupJoinFail g why -> note s (NoteJoinFail g why)
      GroupPrivateMessage g from kind msg _ -> note s (NotePrivate g from kind msg)
      GroupCustomPacket g from pkt -> note s (NoteCustom g from pkt)
      GroupCustomPrivatePacket g from pkt -> note s (NoteCustomPrivate g from pkt)
      GroupTopic g _ topic -> note s (NoteTopic g topic)
      GroupModeration g setter target action -> note s (NoteModeration g setter target action)
      GroupRolesChanged g -> note s (NoteRolesChanged g)
      GroupPeerExit g from how _ part -> note s (NotePeerExit g from how part)
      GroupPeerName g from nick -> note s (NotePeerName g from nick)
      GroupPeerStatus g from status -> note s (NotePeerStatus g from status)
      GroupTopicLock g locked -> note s (NoteTopicLock g locked)
      GroupVoiceState g voice -> note s (NoteVoice g voice)
      GroupPassword g pw -> note s (NotePassword g pw)
      GroupPrivacy g priv -> note s (NotePrivacy g priv)
      GroupPeerLimit g lim -> note s (NotePeerLimit g lim)
      _ -> s

    note s ev = s { seenGroupNotes = ev : seenGroupNotes s }

    -- Only a change counts: a friend that goes from one way of being online to
    -- another has not changed whether it is online.
    changed :: Eq a => a -> [a] -> [a]
    changed now = \case
      was : earlier | was == now -> was : earlier
      history -> now : history

-- | How long friends may take to find each other, a message to arrive, a
-- member to get into a group, and a node to notice that a friend is gone, in
-- milliseconds.
meetBound, arriveBound, joinBound, missBound :: Int
meetBound = 90000
arriveBound = 30000
joinBound = 120000
missBound = 60000

-- | Test each library once, together with any other one. The check gets the picks for
-- both.
onEach :: World -> [(String, Engine)] -> (Int -> Int -> PropertyM IO ()) -> Property
onEach world named check = withMaxSuccess (max 1 (worldCases world `div` 5)) $ conjoin
  [ forAll (choose (0, 59)) $ \other -> monadicIO $ do
      monitor (counterexample (name <> " with " <> fst (named !! (other `mod` length named))))
      check pick other
  | (pick, (name, _)) <- zip [0 ..] named ]

-- | Wait until it holds, but no longer than the bound.
eventually :: World -> Int -> IO Bool -> IO ()
eventually world bound holds = go bound
  where
    go left = holds >>= \yes -> unless (yes || left <= 0) $ worldPass world step >> go (left - step)
    step = 100

-- | Run with a node for each of the picks, and stop them all in the end.
withPeers :: World -> [Engine] -> [Int] -> ([Peer] -> IO a) -> IO a
withPeers world engines picks act = withPeerList world engines picks (\ref -> readIORef ref >>= act)

-- | Run with the nodes in a list that a restart can change.
withPeerList :: World -> [Engine] -> [Int] -> (IORef [Peer] -> IO a) -> IO a
withPeerList world engines picks =
  bracket (mapM (worldSpawn world . picked engines) picks >>= newIORef) (\ref -> readIORef ref >>= mapM_ (try' . kill . peerTox))
  where
    try' :: IO a -> IO (Either SomeException a)
    try' = try

-- | The library of a pick.
picked :: [Engine] -> Int -> Engine
picked engines n = engines !! (n `mod` length engines)

-- | Put a node in the place of another.
replaced :: IORef [Peer] -> Node -> Peer -> IO ()
replaced ref n peer = modifyIORef' ref (\ps -> take n ps ++ peer : drop (n + 1) ps)

-- | Find the friends of a node in a list of pairs.
friendsOf :: [(Node, Node)] -> Node -> [Node]
friendsOf pairs n = [ if a == n then b else a | (a, b) <- pairs, n `elem` [a, b] ]

-- | Befriend every pair and wait until every pair is mutually online.
befriendAll :: World -> [Peer] -> [IORef Seen] -> [(Node, Node)] -> IO ()
befriendAll world peers seen pairs = do
  let nodes = map peerTox peers
      key n = selfPublicKey (nodes !! n)
      look = zipWithM_ watch seen peers
      sees a b = look >> Map.findWithDefault False (key b) . seenOnline <$> readIORef (seen !! a)
  forM_ pairs $ \(a, b) -> do
    void (friendAddNoRequest (nodes !! a) (key b))
    void (friendAddNoRequest (nodes !! b) (key a))
  eventually world meetBound (and <$> sequence [ (&&) <$> sees a b <*> sees b a | (a, b) <- pairs ])

-- | Printable ASCII bytes with length in @[lo, hi]@.
asciiText :: Int -> Int -> Gen BS.ByteString
asciiText lo hi = choose (lo, hi) >>= \n -> BS.pack <$> vectorOf n (choose (33, 126))

-- | Generate up to 3 faults between distinct nodes in @[0 .. count - 1]@.
genFaults :: Int -> Gen [Fault]
genFaults count = resize 3 . listOf $ do
  a <- choose (0, count - 1)
  b <- choose (0, count - 1) `suchThat` (/= a)
  Fault a b <$> oneof [pure Nothing, Just <$> elements connectionKinds] <*> choose (1, 6) <*> arbitrary
