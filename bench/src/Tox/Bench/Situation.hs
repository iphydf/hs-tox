{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Everyday situations where people have to wait for Tox.
module Tox.Bench.Situation
  ( Situation (..)
  , Pair (..)
  , situations
  , Number (..)
  , Better (..)
  ) where

import           Control.Monad          (forM, forM_, unless, when)
import qualified Data.ByteString        as BS
import qualified Data.ByteString.Char8  as BS8
import           Data.IORef             (modifyIORef', newIORef, readIORef,
                                         writeIORef)
import           Data.List              (foldl', sort)
import           Data.Maybe             (catMaybes, fromMaybe, isJust)
import qualified Data.Text              as Text
import           Data.Word              (Word64, Word8)
import           Tox.Bench.Client
import           Tox.Bench.Person
import           Tox.Bench.Road
import           Tox.Client.Toxcore     (ConnectionStatus (..))
import           Tox.Simulation.Clock   (after)
import           Tox.Simulation.Flow    (newFlow, push)
import           Tox.Simulation.Line    (Time, dice, ms, sec)
import           Tox.Simulation.Network
import qualified Tox.Sync.Event         as SyncEvent
import qualified Tox.Sync.Fact          as SyncFact
import qualified Tox.Sync.Frame         as SyncFrame
import qualified Tox.Sync.Id            as SyncId
import qualified Tox.Sync.Protocol      as SyncProto
import qualified Tox.Sync.Replica       as SyncReplica
import qualified Tox.Sync.Session       as SyncSession
import qualified Tox.Sync.Setting       as SyncSetting
import qualified Tox.Sync.Store         as SyncStore

-- | The libraries of both people. We can also compare them with other
-- transfers.
data Pair
  = Pair Library Library
  | Tcp
    -- ^ An ordinary TCP connection straight to the friend, such as a download
    -- from a website.
  | Best
    -- ^ A loss-free reference with no queue limit.

data Better = Less | More | Descriptive
  deriving (Eq, Show)

-- | A number that a situation measures.
data Number = Number
  { numberName   :: String
  , numberUnit   :: String
  , numberBetter :: Better
  , numberMost   :: Double
    -- ^ We use this value if we gave up waiting.
  }

data Situation = Situation
  { situationName    :: String
  , situationWhat    :: String
  , situationRoads   :: [String]
    -- ^ The roads on which this makes sense.
  , situationNumbers :: [Number]
  , situationPlay    :: Word64 -> Road -> Pair -> IO [Maybe Double]
    -- ^ Run it with the given seed. Returns one value for each number. The list
    -- is empty if the pair doesn't support this situation.
  }

situations :: [Situation]
situations =
  [ writing, photo, sharing, gathering
  , video "video" "Deliver each datagram as it arrives." Nothing
  , video "video-read" "Read every millisecond, delivering one datagram at a time." (Just 1)
  , video "video-batch" "Read every millisecond, delivering up to 16 datagrams at a time." (Just 16)
  , chat, call, busy, tunnel, leaving, walking, router, opening, group, pocket, syncPair
  ]

everywhere :: [String]
everywhere = map roadName roads

--------------------------------------------------------------------------------

-- | Start two friends and wait until everything has calmed down.
friends :: Word64 -> Road -> Library -> Library -> IO (Stage, Place, Place, Person, Person)
friends seed road from to = do
  stage <- newStage seed
  let network = stageNetwork stage
  here <- newPlace network (roadFrom road)
  there <- newPlace network (roadTo road)
  alice <- newPerson stage here from 1
  bob <- newPerson stage there to 2
  befriend alice bob
  -- Once they are connected directly, they stay so. Not all roads allow that.
  meet network alice bob
  pass network (sec 15) (pure False)
  pure (stage, here, there, alice, bob)

meet :: Network -> Person -> Person -> IO ()
meet network alice bob = do
  pass network (sec 60) (both (/= NotConnected))
  pass network (sec 15) (both (== ConnectedUdp))
  ok <- both (/= NotConnected)
  when (not ok) $ fail "the friends never found each other"
  where both good = (\a b -> good a && good b) <$> sees alice bob <*> sees bob alice

sees :: Person -> Person -> IO ConnectionStatus
sees person friend = connected (personClient person) (personKey friend)

files :: Person -> Person -> IO [(Int, Maybe Time)]
files person friend = fileSoFar (personClient person) (personKey friend)

sends :: Person -> Person -> Int -> IO ()
sends person friend size = does person friend (\client key -> sendFile client key size)

says :: Person -> Person -> BS8.ByteString -> IO Bool
says person friend text = does person friend (\client key -> say client key text)

-- | Try again until the library accepts the message. Real clients do this as
-- well.
keeps :: Network -> Person -> Person -> BS8.ByteString -> IO ()
keeps network person friend text = says person friend text >>= \ok -> unless ok $ after (networkClock network) (sec 0.1) (keeps network person friend text)

hears :: Person -> BS8.ByteString -> IO (Maybe Time)
hears = heard . personClient

seconds :: Time -> Double
seconds t = fromIntegral t / 1000000

-- | Wait for something. Returns the time in seconds.
wait :: Network -> Time -> IO Bool -> IO (Maybe Double)
wait network most done = do
  begins <- time network
  pass network most done
  ok <- done
  ends <- time network
  pure (if ok then Just (seconds (ends - begins)) else Nothing)

-- | Send bytes without Tox. We can use TCP or ignore all limits except the
-- speed.
plainly :: Bool -> Word64 -> Road -> Int -> Time -> IO (Maybe Double)
plainly tcp seed road size most = do
  network <- newNetwork seed
  -- Count up like 'friends' does. The lines get their seeds from the number of
  -- the place.
  sequence_ [ newPlace network server | _ <- [1 .. serverCount * 2] ]
  here <- newPlace network (if tcp then roadFrom road else without (roadFrom road))
  there <- newPlace network (if tcp then roadTo road else without (roadTo road))
  pass network (sec 30) (pure False)
  got <- newIORef 0
  let go act = act >> wait network most ((>= size) <$> readIORef got)
  if tcp
    then do
      flow <- newFlow (networkClock network) (across network here there) (across network there here) (\n -> modifyIORef' got (+ n))
      -- Open the connection first.
      go . across network here there 60 . across network there here 60 $ push flow size
    else go . across network there here 100 . forM_ [0, payload .. size - 1] $ \_ -> across network here there packet (modifyIORef' got (+ payload))
  where
    payload = 1371
    packet = 1428

writing :: Situation
writing = Situation "writing" "Write to each other every 12 seconds and do nothing else. How long until the friend can read a message?" everywhere
  [Number "half within" "ms" Less 60000, Number "95% within" "ms" Less 60000, Number "all within" "ms" Less 60000] $ \seed road pair -> case pair of
    Pair from to -> do
      (stage, _, _, alice, bob) <- friends seed road from to
      let network = stageNetwork stage
          texts = [ (n, writer, reader, "line " <> BS8.pack (show n)) | n <- [0 .. 24 :: Int], let (writer, reader) = if even n then (alice, bob) else (bob, alice) ]
      sent <- newIORef []
      forM_ texts $ \(n, writer, reader, text) -> after (networkClock network) (sec (12 * (fromIntegral n + dice seed 102 n))) $ do
        t <- time network
        keeps network writer reader text
        modifyIORef' sent ((reader, text, t) :)
      pass network (sec 330) (pure False)
      written <- readIORef sent
      takes <- forM written $ \(reader, text, t) -> fmap (\t' -> 1000 * seconds (t' - t)) <$> hears reader text
      pure (spread takes ++ [maximum <$> sequence takes])
    _ -> pure []

-- | Size of a typical photo from a phone.
photoSize :: Int
photoSize = 3000000

photo :: Situation
photo = Situation "photo" "Send a photo of 3 MB. How long until the friend has it?" everywhere
  [Number "takes" "s" Less 120] $ \seed road pair -> case pair of
  Pair from to -> do
    (stage, _, _, alice, bob) <- friends seed road from to
    sends alice bob photoSize
    pure <$> wait (stageNetwork stage) (sec 120) (any (isJust . snd) <$> files bob alice)
  Tcp  -> pure <$> plainly True seed road photoSize (sec 120)
  Best -> pure <$> plainly False seed road photoSize (sec 120)

sharing :: Situation
sharing = Situation "sharing" "Send a photo to five friends at once. How long until all of them have it? How long do messages to one of them take meanwhile?" slowLines severalNumbers $
  \seed road pair -> case pair of
    Pair from to -> several (,) seed road from to
    _            -> pure []

gathering :: Situation
gathering = Situation "gathering" "Five friends send you a photo at once. How long until you have all of them? How long do messages from one of them take meanwhile?" slowLines severalNumbers $
  \seed road pair -> case pair of
    Pair from to -> several (flip (,)) seed road to from
    _            -> pure []

-- | Roads on which several photos at once fill the line.
slowLines :: [String]
slowLines = ["home", "weak-wifi", "dsl", "from-phone", "from-car", "slow-mobile"]

severalNumbers :: [Number]
severalNumbers = [Number "takes" "s" Less 600, Number "half of the messages within" "ms" Less 60000, Number "95% within" "ms" Less 60000]

-- | Send a photo between somebody and each of five friends. The function says who is
-- the sender and who is the receiver.
several :: (Person -> Person -> (Person, Person)) -> Word64 -> Road -> Library -> Library -> IO [Maybe Double]
several direction seed road mine theirs = do
  stage <- newStage seed
  let network = stageNetwork stage
  here <- newPlace network (roadFrom road)
  alice <- newPerson stage here mine 1
  others <- forM [2 .. 6] $ \n -> newPlace network (roadTo road) >>= \place -> newPerson stage place theirs n
  forM_ others $ \friend -> befriend alice friend >> meet network alice friend
  pass network (sec 15) (pure False)
  transfers@((writer, reader) : _) <- pure (map (direction alice) others)
  forM_ transfers $ \(sender, receiver) -> sends sender receiver photoSize
  let done = and <$> mapM (\(sender, receiver) -> any (isJust . snd) <$> files receiver sender) transfers
      text n = "message " <> BS8.pack (show n)
  sent <- newIORef []
  -- Write every half second until all photos have arrived.
  let writes n = done >>= \over -> unless (over || n > (100 :: Int)) $ do
        t <- time network
        keeps network writer reader (text n)
        modifyIORef' sent ((n, t) :)
        after (networkClock network) (sec 0.5) (writes (n + 1))
  after (networkClock network) (sec 0.25) (writes 1)
  takes <- wait network (sec 600) done
  pass network (sec 5) (pure False)
  written <- readIORef sent
  times <- forM written $ \(n, t) -> fmap (\t' -> 1000 * seconds (t' - t)) <$> hears reader (text n)
  pure (takes : spread times)

-- | Only the receiver's UDP reads change, and only during the transfer.
-- Compare the two scheduled reads with each other to isolate batching.
video :: String -> String -> Maybe Int -> Situation
video name how limit = Situation name ("Send a long video. " ++ how) routes numbers play
  where
    -- The read experiment needs a direct UDP connection.
    routes = case limit of
      Nothing -> everywhere
      Just _  -> ["home", "same-home", "weak-wifi", "from-phone"]
    numbers =
      [ Number "takes" "times as long as the loss-free reference" Less 20
      , Number "sender" "ms of CPU time per MB" Less 1000
      , Number "receiver" "ms of CPU time per MB" Less 1000
      , Number "both endpoints" "ms of CPU time per MB" Less 2000
      , Number "UDP deliveries to receiver" "calls" Descriptive 0
      , Number "mean batch size" "datagrams per call" Descriptive 0 ]
    play seed road pair = do
      size <- videoSize seed road
      best <- plainly False seed road size (sec 300) >>= maybe (fail "no reference transfer time") pure
      let compared = fmap (/ best)
      case pair of
        Pair from to -> do
          (stage, _, _, alice, bob) <- friends seed road from to
          let network = stageNetwork stage
              receiver = personNode bob
              complete = any (\(n, end) -> n == size && isJust end) <$> files bob alice
          forM_ limit $ \n -> do
            direct <- sees bob alice
            unless (direct == ConnectedUdp) $ fail "the read experiment needs UDP"
            readEvery receiver (ms 1) n
          before <- usage network (personNode alice)
          initial <- usage network receiver
          sends alice bob size
          takes <- wait network (sec 300) complete
          afterSend <- usage network (personNode alice)
          final <- usage network receiver
          let cost a b = 1000 * (usageWork b - usageWork a) / (fromIntegral size / 1000000)
              sent = cost before afterSend
              received = cost initial final
              calls = fromIntegral (usageBatches final - usageBatches initial)
              packets = fromIntegral (usageDatagrams final - usageDatagrams initial)
          pure $ case takes of
            Nothing -> replicate (length numbers) Nothing
            Just t  -> map Just ([t / best, sent, received, sent + received, calls] ++ [packets / calls | calls > 0])
        Tcp  -> pure . compared <$> plainly True seed road size (sec 300)
        Best -> pure [Just 1]

-- | Pick a size that takes 10 to 20 seconds at full speed. We never send more
-- than 40 MB.
videoSize :: Word64 -> Road -> IO Int
videoSize seed road = do
  whole <- plainly False seed road 40000000 (sec 20)
  case whole of
    Just _  -> pure 40000000
    Nothing -> bySize 40000000
  where
    -- Try half the size until it fits.
    bySize n | n < 2 = fail "not even one byte fits in the video time budget"
    bySize n = plainly False seed road (n `div` 2) (sec 20) >>= maybe (bySize (n `div` 2)) (const (pure (n `div` 2)))

-- | Get the median and the 95th percentile. This includes messages that never
-- arrived.
spread :: [Maybe Double] -> [Maybe Double]
spread takes = [pick 0.5, pick 0.95]
  where
    known = sort (catMaybes takes)
    pick :: Double -> Maybe Double
    pick q = let n = ceiling (q * fromIntegral (length takes)) - 1 in if n < length known then Just (known !! max 0 n) else Nothing

chat :: Situation
chat = Situation "chat" "Write 20 messages while a big file is on its way. How long until the friend can read them?" everywhere
  [Number "half within" "ms" Less 60000, Number "95% within" "ms" Less 60000] $ \seed road pair -> case pair of
    Pair from to -> do
      (stage, _, _, alice, bob) <- friends seed road from to
      let network = stageNetwork stage
      sends alice bob 400000000
      pass network (sec 2) (pure False)
      sent <- newIORef []
      forM_ [1 .. 20] $ \n -> after (networkClock network) (sec (fromIntegral n * 0.5)) $ do
        t <- time network
        keeps network alice bob (message n)
        modifyIORef' sent ((n, t) :)
      pass network (sec 10.1) (pure False)
      let read' = all isJust <$> mapM (hears bob . message) [1 .. 20]
      pass network (sec 60) read'
      written <- readIORef sent
      spread <$> forM written (\(n, t) -> fmap (\t' -> 1000 * seconds (t' - t)) <$> hears bob (message n))
    _ -> pure []
  where
    message :: Int -> BS8.ByteString
    message n = "message " <> BS8.pack (show n)

call :: Situation
call = Situation "call" "Talk to a friend and send a big file to them at the same time. How late is the sound?" everywhere
  [Number "half within" "ms" Less 5000, Number "95% within" "ms" Less 5000, Number "lost" "%" Less 100, Number "file" "MB" More 0] $ \seed road pair -> case pair of
    Pair from to -> do
      (stage, _, _, alice, bob) <- friends seed road from to
      let network = stageNetwork stage
          long = sec 14
      talk alice bob long
      talk bob alice long
      pass network (sec 3) (pure False)
      sends alice bob 400000000
      -- Measure from the start of the file.
      begins <- time network
      pass network (sec 10) (pure False)
      ends <- time network
      file <- sum . map fst <$> files bob alice
      pass network (sec 5) (pure False)
      heardSounds <- filter (\s -> soundLeft s >= begins && soundLeft s < ends) <$> sounds (personClient bob)
      let all' = (ends - begins) `div` ms 20
          late = sort [ seconds (soundArrived s - soundLeft s) * 1000 | s <- heardSounds ]
          at' q = if null late then Nothing else Just (late !! (ceiling (q * fromIntegral (length late) :: Double) - 1))
      pure [at' 0.5, at' 0.95, Just (max 0 (100 * (1 - fromIntegral (length heardSounds) / fromIntegral all'))), Just (fromIntegral file / 1000000)]
    _ -> pure []

busy :: Situation
busy = Situation "busy" "Send a photo while somebody else at home uploads a backup. How long does it take, and how much of the line does the other one get?" everywhere
  [Number "takes" "s" Less 240, Number "other" "Mbit/s" More 0] $ \seed road pair -> case pair of
    Pair from to -> do
      (stage, here, _, alice, bob) <- friends seed road from to
      let network = stageNetwork stage
      arrived <- upload network here
      pass network (sec 5) (pure False)
      before <- arrived
      begins <- time network
      sends alice bob photoSize
      takes <- wait network (sec 240) (any (isJust . snd) <$> files bob alice)
      ends <- time network
      later <- arrived
      pure [takes, Just (fromIntegral (later - before) * 8 / 1000000 / seconds (ends - begins))]
    _ -> pure []

tunnel :: Situation
tunnel = Situation "tunnel" "Lose the signal for 1 to 15 seconds while a big file is on its way. How long after that until the file goes on? How fast is it in the first 10 seconds, compared with before?" everywhere
  [Number "goes on after" "s" Less 120, Number "as fast" "%" More 0] $ \seed road pair -> case pair of
    Pair from to -> do
      (stage, here, _, alice, bob) <- friends seed road from to
      let network = stageNetwork stage
          so = sum . map fst <$> files bob alice
      sends alice bob 400000000
      pass network (sec 5) (pure False)
      early <- so
      pass network (sec 5) (pure False)
      before <- subtract early <$> so
      setAccess here (dead (roadFrom road))
      pass network (sec (1 + 14 * dice seed 101 0)) (pure False)
      setAccess here (roadFrom road)
      had <- so
      begins <- time network
      again <- wait network (sec 120) ((> had + 20000) <$> so)
      now <- time network
      pass network (max 0 (begins + sec 10 - now)) (pure False)
      later <- subtract had <$> so
      pure [again, Just (50 * fromIntegral later / fromIntegral (max 1 before))]
    _ -> pure []

leaving :: Situation
leaving = Situation "leaving" "Leave the Wi-Fi with a phone that then uses the mobile network. How long until messages get through again?" ["home", "wifi", "weak-wifi", "dsl", "overseas", "hotel"]
  [Number "to the friend" "s" Less 120, Number "from the friend" "s" Less 120] $ \seed road pair -> case pair of
    Pair from to -> do
      (stage, _, _, alice, bob) <- friends seed road from to
      let network = stageNetwork stage
      outside <- newPlace network (roadFrom (named "from-phone"))
      move network (personNode alice) outside
      begins <- time network
      pass network (sec 1) (pure False)
      keeps network alice bob "I'm outside"
      keeps network bob alice "Where are you?"
      pass network (sec 120) ((\a b -> isJust a && isJust b) <$> hears bob "I'm outside" <*> hears alice "Where are you?")
      forM [(bob, "I'm outside"), (alice, "Where are you?")] $ \(who, text) -> fmap (\t -> seconds (t - begins)) <$> hears who text
    _ -> pure []

walking :: Situation
walking = Situation "walking" "Leave the Wi-Fi during a call. How long is the sound gone?" ["home", "wifi", "weak-wifi", "dsl", "overseas", "hotel"]
  [Number "at the friend" "s" Less 60, Number "on the phone" "s" Less 60] $ \seed road pair -> case pair of
    Pair from to -> do
      (stage, _, _, alice, bob) <- friends seed road from to
      let network = stageNetwork stage
      outside <- newPlace network (roadFrom (named "from-phone"))
      talk alice bob (sec 70)
      talk bob alice (sec 70)
      pass network (sec 5) (pure False)
      move network (personNode alice) outside
      moved <- time network
      pass network (sec 62) (pure False)
      -- The longest time without sound around the move.
      forM [bob, alice] $ \listener -> do
        times <- filter (> moved - sec 2) . sort . map soundArrived <$> sounds (personClient listener)
        let gaps = zipWith (-) (drop 1 times) times
            back = case times of { [] -> False; _ -> maximum times > moved + sec 1 }
        pure (if back then Just (seconds (maximum gaps)) else Nothing)
    _ -> pure []

router :: Situation
router = Situation "router" "Write to each other while a router connects to the internet again. It's gone for 2 to 20 seconds. Then it has a new address, but the computer doesn't know that. How long until all messages have arrived?" ["home", "wifi", "weak-wifi", "dsl", "overseas", "from-phone", "relay", "hotel"]
  [Number "to the friend" "s" Less 120, Number "from the friend" "s" Less 120] $ \seed road pair -> case pair of
    Pair from to -> do
      (stage, here, _, alice, bob) <- friends seed road from to
      let network = stageNetwork stage
          outage = 2 + 18 * dice seed 101 0
          -- Write every two seconds.
          texts = [ (2 * fromIntegral n, "line " <> BS8.pack (show n)) | n <- [0 .. floor (outage / 2) :: Int] ]
      setAccess here (dead (roadFrom road))
      forM_ texts $ \(t, text) -> after (networkClock network) (sec t) $
        keeps network alice bob text >> keeps network bob alice text
      pass network (sec outage) (pure False)
      again <- newPlace network (roadFrom road)
      renumber network (personNode alice) again
      begins <- time network
      let arrived person = sequence <$> mapM (hears person . snd) texts
      pass network (sec 120) ((\a b -> isJust a && isJust b) <$> arrived bob <*> arrived alice)
      forM [bob, alice] $ fmap (fmap (\ts -> seconds (maximum ts - begins))) . arrived
    _ -> pure []

named :: String -> Road
named name = case filter ((== name) . roadName) roads of
  road : _ -> road
  []       -> error ("no road " <> name)

opening :: Situation
opening = Situation "opening" "Open the app after ten minutes. How long until a friend who is online gets a message?" ["home", "weak-wifi", "from-phone", "from-car", "overseas", "hotel"]
  [Number "gets through after" "s" Less 120] $ \seed road pair -> case pair of
    Pair from to -> do
      (stage, here, _, alice, bob) <- friends seed road from to
      let network = stageNetwork stage
      stopNode network (personNode alice)
      pass network (sec 600) (pure False)
      again <- restart alice here from
      begins <- time network
      add again bob
      keeps network again bob "Hello again"
      pass network (sec 120) (isJust <$> hears bob "Hello again")
      pure . fmap (\t -> seconds (t - begins)) <$> hears bob "Hello again"
    _ -> pure []

group :: Situation
group = Situation "group" "Chat in a group of six people in different places. How long until the others can read a message?" ["home"]
  [Number "half within" "ms" Less 60000, Number "95% within" "ms" Less 60000, Number "lost" "%" Less 100] $ \seed _ pair -> case pair of
    Pair from to -> do
      stage <- newStage seed
      let network = stageNetwork stage
          places = map (roadFrom . named) ["home", "wifi", "weak-wifi", "dsl", "from-phone", "satellite"]
      people@(founder : guests) <- forM (zip3 [1 ..] places (cycle [from, to])) $ \(n, access, library) -> newPlace network access >>= \place -> newPerson stage place library n
      acts founder found
      forM_ guests $ \guest -> do
        befriend founder guest
        meet network founder guest
        does founder guest invite
      pass network (sec 120) (all (== 5) <$> mapM (members . personClient) people)
      pass network (sec 20) (pure False)
      sent <- newIORef []
      -- Everybody writes 10 messages at random times within 3 minutes.
      let texts = [ (n, i, "member " <> BS8.pack (show n) <> " message " <> BS8.pack (show i)) | n <- [0 .. 5], i <- [1 .. 10 :: Int] ]
      forM_ texts $ \(n, i, text) -> after (networkClock network) (sec (180 * dice seed 100 (100 * n + i))) $ do
        t <- time network
        let writes = acts (people !! n) (`write` text) >>= \ok -> unless ok $ after (networkClock network) (sec 0.1) writes
        writes
        modifyIORef' sent ((n, text, t) :)
      pass network (sec 240) (pure False)
      written <- readIORef sent
      takes <- concat <$> forM written (\(n, text, t) -> forM [ p | (k, p) <- zip [0 ..] people, k /= n ] $ \person -> fmap (\t' -> 1000 * seconds (t' - t)) <$> hears person text)
      pure (spread takes ++ [Just (100 * fromIntegral (length (filter (== Nothing) takes)) / fromIntegral (length takes))])
    _ -> pure []

pocket :: Situation
pocket = Situation "pocket" "Carry a phone in the pocket for ten minutes, with four friends online and ten offline. What does that cost?" ["from-phone"]
  [ Number "data" "kB per hour" Less 100000
  , Number "packets" "per minute" Less 10000
  , Number "timer firings" "per minute" Less 10000
  , Number "modelled radio on" "% of the time" Less 100
  , Number "phone endpoint" "ms of CPU time per minute" Less 60000 ] $ \seed road pair -> case pair of
    Pair from to -> do
      stage <- newStage seed
      let network = stageNetwork stage
      here <- newPlace network (roadFrom road)
      alice <- newPerson stage here from 1
      friends' <- forM [2 .. 15] $ \n -> newPlace network (roadTo road) >>= \place -> newPerson stage place to n
      mapM_ (befriend alice) friends'
      pass network (sec 60) (pure False)
      forM_ (drop 4 friends') $ \friend -> stopNode network (personNode friend)
      -- Wait until everything has calmed down.
      pass network (sec 300) (pure False)
      let minutes = 10
          checkFriends = do
            (online, offline) <- splitAt 4 <$> mapM (sees alice) friends'
            unless (all (/= NotConnected) online && all (== NotConnected) offline) $
              fail "expected four friends online and ten offline in pocket"
      checkFriends
      before <- usage network (personNode alice)
      pass network (sec (60 * minutes)) (pure False)
      later <- usage network (personNode alice)
      checkFriends
      let used what = fromIntegral (what later - what before)
      pure
        [ Just ((used usageBytesOut + used usageBytesIn) / 1000 * 60 / minutes)
        , Just ((used usageSent + used usageReceived) / minutes)
        , Just (used usageWakes / minutes)
        , Just (100 * seconds (usageRadio later - usageRadio before) / (60 * minutes))
        , Just (1000 * (usageWork later - usageWork before) / minutes) ]
    _ -> pure []

syncPair :: Situation
syncPair = Situation "sync-pair" "Pair a fresh device with a home holding 200 account events and 40 chats of 80 messages. How long until the contact list and all chats catch up?" everywhere
  [ Number "account ready" "s" Less 120
  , Number "caught up" "s" Less 120
  , Number "data" "kB" Less 10000 ] $ \seed road pair -> case pair of
    Pair from to -> do
      (stage, _, _, home, device) <- friends seed road from to
      let network = stageNetwork stage
          homePk = SyncId.PublicKey (BS.replicate 32 0x01)
          devPk = SyncId.PublicKey (BS.replicate 32 0x02)
          acctG = SyncId.accountGraph homePk
          key32 :: Word8 -> Int -> BS.ByteString
          key32 tag n = BS.pack (tag : fromIntegral (n `div` 256) : fromIntegral (n `mod` 256) : replicate 29 0)
          atMs i = fromMaybe (error "bad time") (SyncSetting.time (fromIntegral i))
          homeStore0 =
            let addAcct st i =
                  let c = case i `mod` 3 of
                        0 -> SyncEvent.FactContent SyncFact.AccountSubject (SyncFact.Name ("User " <> Text.pack (show i)))
                        1 -> SyncEvent.FactContent (SyncFact.FriendSubject (SyncId.PublicKey (key32 0x10 (i `mod` 40)))) (SyncFact.Name ("Friend " <> Text.pack (show i)))
                        _ -> SyncEvent.ReadUpTo (SyncId.friendGraph homePk (SyncId.PublicKey (key32 0x10 (i `mod` 40)))) (SyncId.EventId (key32 0x40 i)) (fromIntegral i)
                      (_, _, st') = SyncStore.create acctG homePk (atMs (i + 1)) c st
                  in st'
                withAcct = foldl' addAcct SyncStore.emptyStore [0 .. 199]
                addChat st cIdx =
                  let fPk = SyncId.PublicKey (key32 0x10 cIdx)
                      g = SyncId.friendGraph homePk fPk
                      step s mIdx =
                        let who = if even mIdx then homePk else fPk
                            msg = BS8.pack ("chat-" <> show cIdx <> "-msg-" <> show mIdx <> "-payload")
                            content' = if even mIdx then SyncEvent.Send "Me" msg SyncEvent.Normal else SyncEvent.Received Nothing "Friend" msg SyncEvent.Normal
                            (_, _, s') = SyncStore.create g who (atMs (1000 + cIdx * 1000 + mIdx)) content' s
                        in s'
                  in foldl' step st [0 .. 79]
            in foldl' addChat withAcct [0 .. 39]
          expectedAcct = SyncStore.countIn acctG homeStore0
      homeStoreRef <- newIORef homeStore0
      homeReasmRef <- newIORef SyncFrame.reassembler
      repRef <- newIORef (SyncReplica.newReplica devPk homePk SyncStore.emptyStore)
      devReasmRef <- newIORef SyncFrame.reassembler
      acctDoneRef <- newIORef Nothing
      caughtDoneRef <- newIORef Nothing
      let sendMsgs sender receiver msgs =
            forM_ msgs $ \m ->
              forM_ (SyncFrame.frames (SyncProto.encodeMessage m)) $ \pkt ->
                does sender receiver (\c k -> sendLossless c k pkt)
      acts home $ \c -> onLossless c $ \_ pkt -> do
        r <- readIORef homeReasmRef
        case SyncFrame.push pkt r of
          Right (Just raw, r') -> do
            writeIORef homeReasmRef r'
            case SyncProto.decodeMessage raw of
              Right (Just msg) -> do
                st <- readIORef homeStoreRef
                case msg of
                  SyncProto.Events es ->
                    writeIORef homeStoreRef (foldl' (\s b -> either (const s) snd (SyncStore.insert b s)) st es)
                  _ -> sendMsgs home device (SyncSession.answer st msg)
              _ -> pure ()
          Right (Nothing, r') -> writeIORef homeReasmRef r'
          Left (_, r')        -> writeIORef homeReasmRef r'
      acts device $ \c -> onLossless c $ \_ pkt -> do
        r <- readIORef devReasmRef
        case SyncFrame.push pkt r of
          Right (Just raw, r') -> do
            writeIORef devReasmRef r'
            case SyncProto.decodeMessage raw of
              Right (Just msg) -> do
                rep <- readIORef repRef
                let (replies, rep') = SyncReplica.received msg rep
                writeIORef repRef rep'
                tNow <- time network
                when (maybe 0 (SyncStore.countIn acctG) (SyncReplica.replicaKept rep') >= expectedAcct) $
                  modifyIORef' acctDoneRef (\cur -> if isJust cur then cur else Just tNow)
                when (SyncReplica.caughtUp rep') $
                  modifyIORef' caughtDoneRef (\cur -> if isJust cur then cur else Just tNow)
                sendMsgs device home replies
              _ -> pure ()
          Right (Nothing, r') -> writeIORef devReasmRef r'
          Left (_, r')        -> writeIORef devReasmRef r'
      before <- usage network (personNode device)
      start <- time network
      sendMsgs home device [SyncProto.hello, SyncSession.summary homeStore0]
      pass network (sec 120) (isJust <$> readIORef caughtDoneRef)
      later <- usage network (personNode device)
      acctT <- readIORef acctDoneRef
      caughtT <- readIORef caughtDoneRef
      let bytes = fromIntegral (usageBytesOut later - usageBytesOut before + usageBytesIn later - usageBytesIn before) / 1000
      pure
        [ fmap (\t -> seconds (t - start)) acctT
        , fmap (\t -> seconds (t - start)) caughtT
        , Just bytes ]
    _ -> pure []
