{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Run whole clients on a simulated network. This includes the client state,
-- Tox and the storage. The clock is simulated as well.
module Tox.Client.People
  ( People
  , Person
  , Storage (..)
  , Linking
  , inMemory
  , stopped
  , withPeople
  , withPeopleOn
  , withFiles
  , client
  , whole
  , scrollBack
  , network
  , toxOf
  , contactOf
  , does
  , now
  , pass
  , soon
  , agree
  , befriend
  , sees
  , device
  , groupOf
  , together
  , tells
  , cut
  , freeze
  , restart
  , switch
  , hears
  , watches
  ) where

import           Control.Concurrent       (threadDelay)
import           Control.Exception        (bracket)
import           Control.Monad            (filterM, foldM, forM_, replicateM,
                                           replicateM_, unless, (>=>))
import qualified Crypto.Saltine.Class     as Sodium
import qualified Data.ByteString          as BS
import qualified Data.ByteString.Base16   as Base16
import           Data.IORef               (IORef, atomicModifyIORef',
                                           modifyIORef', newIORef, readIORef,
                                           writeIORef)
import qualified Data.Map.Strict          as Map
import           Data.Maybe               (isNothing, listToMaybe)
import qualified Data.Set                 as Set
import qualified Data.Text                as Text
import qualified Data.Text.Encoding       as Text
import           Data.Time                (UTCTime, addUTCTime, diffUTCTime)
import qualified Data.Vector.Storable     as V
import           GHC.Stack                (HasCallStack)
import           System.Directory         (createDirectoryIfMissing,
                                           getTemporaryDirectory, removeFile,
                                           removePathForcibly)
import           System.FilePath          (takeFileName, (</>))
import           System.IO                (hClose, openTempFile)
import           Test.Hspec               (expectationFailure, shouldBe)
import qualified Tox.Application.Lanes    as Lanes
import qualified Tox.AV                   as AV
import           Tox.Client
import qualified Tox.Client.Home          as Home
import qualified Tox.Client.Linked        as Linked
import qualified Tox.Client.Network       as Network
import           Tox.Client.Sample        (at, unseen)
import qualified Tox.Client.Toxcore       as Tox
import           Tox.Client.Toxcore       (Engine (..), Options (..))
import           Tox.Client.Toxcore.Hs    (hsToxcore)
import           Tox.Client.Toxcore.Laws  (Peer (..), World (..))
import           Tox.Client.Toxcore.World (simulated)
import           Tox.Client.Types
import           Tox.Client.Update
import qualified Tox.Crypto.Core.KeyPair  as KeyPair
import qualified Tox.Sync.Store           as Sync

data People = People
  { peopleWorld   :: World
  , peopleClock   :: IORef UTCTime
  , peopleDir     :: FilePath
  , peopleStorage :: FilePath -> Linking -> IO Storage
  , peopleViewing :: Viewing
  , peopleEngine  :: IORef Engine
  , peopleAll     :: IORef [Person]
  }

data Person = Person
  { personClient  :: IORef Client
  , personRunning :: IORef (Network.Network, Peer)
  , personDir     :: FilePath
  , personStorage :: Storage
  , personViewing :: Viewing
  , personFrozen  :: IORef Bool
  }

-- | Home address, pairing message and current time. This is only set for linked
-- devices.
type Linking = Maybe (Text.Text, Text.Text, UTCTime)

-- | Storage for a client.
data Storage = Storage
  { storageIdentity     :: IO (Maybe Identity)
  , storageSaveIdentity :: Identity -> IO ()
  , storageLoad         :: IO Client
  , storageSave         :: Client -> Client -> IO ()
    -- ^ Save the new state. The first argument is the old state.
  , storageRead         :: Client -> Command -> IO (Maybe ([Event], [Command]))
    -- ^ Run a command that reads from the storage. Returns 'Nothing' for all
    -- other commands.
  , storageOlder        :: Chat -> MessageId -> IO Event
    -- ^ Load the page before this message or group entry.
  , storageRecalled     :: Event -> IO Event
    -- ^ Compare group history from a member with the stored messages.
  }

-- | Store a client with this name in memory.
inMemory :: Text.Text -> Linking -> IO Storage
inMemory name linking = do
  pair <- KeyPair.newKeyPair
  let new = Identity (Sodium.encode (KeyPair.secretKey pair)) 0
      link (home, pairing, time) = Linked.newLinked home (Just pairing) time
        (Linked.homeKeyOf (Text.decodeUtf8 (Base16.encode (Sodium.encode (KeyPair.publicKey pair))))) Sync.emptyStore
  identity <- newIORef (new <$ linking)
  kept <- newIORef initialClient
    { clientProfile = (clientProfile initialClient) { profileNickname = name }
    , clientIds = Ids (Text.encodeUtf8 name) 0
    , clientLinked = link <$> linking }
  pure Storage
    { storageIdentity = readIORef identity
    , storageSaveIdentity = writeIORef identity . Just
    , storageLoad = resumed unseen . stopped <$> readIORef kept
    , storageSave = const (writeIORef kept)
    , storageRead = \c -> pure . \case
        ReadSync cid r      -> Just ([], [SendSync cid (readInMemory c r)])
        ReadPage g before n -> Just ([pageInMemory c g before n], [])
        ReadThread g n      -> Just ([threadInMemory c g n], [])
        ReadAccount g       -> Just ([accountInMemory c g], [])
        ReadHistory gid k r -> Just ([], [AnswerHistory gid k r (historyInMemory c gid k r)])
        FindGroupFile gid k fid -> Just ([], [ServeGroupFile gid k inf path | Just (inf, path) <- [fileInMemory c gid fid]])
        _                   -> Nothing
    , storageOlder = \chat _ -> pure $ case chat of
        FriendChat cid -> EarlierMessages cid []
        GroupChat gid  -> EarlierEntries gid []
    , storageRecalled = pure
    }

-- | Reset all state that isn't stored.
stopped :: Client -> Client
stopped c = c
  { clientContacts = (\k -> k { contactOnline = False, contactStatus = Tox.Online, contactMessages = map (if isNothing (clientLinked c) then interrupted else id) (contactMessages k) })
      <$> clientContacts c
  , clientTransfers = Map.empty
  -- Linked devices get this from the home.
  , clientGroups = (\g -> if groupPhase g == InGroup && isNothing (clientLinked c) then g { groupPhase = Joining } else g) <$> clientGroups c
  , clientHome = (\h -> Home.newHome (Home.homeAccount h) (Home.homeRead h) (Home.homeStore h)) <$> clientHome c
  , clientLinked = Linked.homeOffline <$> clientLinked c
  }

-- | Run a test with new clients. They aren't friends yet.
withPeople :: Int -> (People -> [Person] -> IO a) -> IO a
withPeople = withPeopleOn (inMemory . Text.pack . takeFileName) (viewingPage unseen)

-- | Similar to 'withPeople' but takes the storage to use, and how many messages
-- of each chat stay in memory.
withPeopleOn :: (FilePath -> Linking -> IO Storage) -> Int -> Int -> (People -> [Person] -> IO a) -> IO a
withPeopleOn storage page count act = withFiles $ \dir -> do
  people <- People <$> simulated 1 [hsToxcore] <*> newIORef (at 3 9 0) <*> pure dir <*> pure storage <*> pure unseen { viewingPage = page }
    <*> newIORef hsToxcore <*> newIORef []
  replicateM count (join people Nothing) >>= act people

-- | Run a test with an empty directory.
withFiles :: (FilePath -> IO a) -> IO a
withFiles = bracket new removePathForcibly
  where
    new = do
      (path, h) <- getTemporaryDirectory >>= (`openTempFile` "people")
      hClose h >> removeFile path >> createDirectoryIfMissing True path
      pure path

-- | Start a new client.
join :: People -> Linking -> IO Person
join people linking = do
  n <- length <$> readIORef (peopleAll people)
  let dir = peopleDir people </> "person" <> show (n + 1)
  createDirectoryIfMissing True dir
  storage <- peopleStorage people dir linking
  c <- storageLoad storage
  person <- Person <$> newIORef c <*> (running people dir storage c >>= newIORef) <*> pure dir <*> pure storage <*> pure (peopleViewing people) <*> newIORef False
  modifyIORef' (peopleAll people) (++ [person])
  person <$ started person

-- | Start Tox for a client.
running :: People -> FilePath -> Storage -> Client -> IO (Network.Network, Peer)
running people dir storage c = do
  begin <- maybe (fail "this world can't start nodes") pure (worldStart (peopleWorld people))
  engine <- readIORef (peopleEngine people)
  peer <- newIORef Nothing
  lanes <- Lanes.newLanes
  identity <- storageIdentity storage
  createDirectoryIfMissing True (dir </> "received")
  let here = engine { engineStart = \options saved -> do
        new <- begin (optSaveData options) saved engine
        writeIORef peer (Just new)
        Right <$> busy (peerTox new) }
      clock = readIORef (peopleClock people)
      time = Network.Clock clock (realToFrac . (`diffUTCTime` at 3 9 0) <$> clock)
  net <- Network.start (const (pure ())) lanes time here identity (clientDevice c) [(kind, saved) | (kind, _, saved) <- rejoining c] (dir </> "received") []
    >>= either (fail . show) pure
  Network.identityOf net >>= storageSaveIdentity storage
  readIORef peer >>= maybe (fail "Tox didn't start") (pure . (,) net)

-- | Return an error for every third file chunk or sync packet to test whether we
-- send it again.
busy :: Tox.Tox -> IO Tox.Tox
busy tox = do
  sends <- newIORef (0 :: Int)
  let sending full send = do
        n <- atomicModifyIORef' sends (\k -> (k + 1, k + 1))
        if n `mod` 3 == 0 then pure (Left full) else send
  pure tox
    { Tox.friendSendLosslessPacket = \pk packet -> sending Tox.CustomSendQueueFull (Tox.friendSendLosslessPacket tox pk packet)
    , Tox.fileSendChunk = \pk n position chunk -> sending Tox.FileSendQueueFull (Tox.fileSendChunk tox pk n position chunk)
    }

-- | Report the Tox ID to the client.
started :: Person -> IO ()
started person = do
  (_, peer) <- readIORef (personRunning person)
  address <- Tox.selfAddress (peerTox peer)
  does person [Started (Text.toUpper (Text.decodeUtf8 (Base16.encode address)))]

client :: Person -> IO Client
client = readIORef . personClient

-- | Get a client with all messages from its storage. This scrolls back to the
-- start of each chat.
whole :: Person -> IO Client
whole person = client person >>= \c -> foldM (\done chat -> with chat done <$> scrolled c chat) c
  ([FriendChat cid | cid <- Map.keys (clientContacts c)] ++ [GroupChat gid | gid <- Map.keys (clientGroups c)])
  where
    -- Linked devices only keep older messages of the open chat.
    with chat done c = case chat of
      FriendChat cid -> done { clientContacts = Map.union (Map.restrictKeys (clientContacts c) (Set.singleton cid)) (clientContacts done) }
      GroupChat gid  -> done { clientGroups = Map.union (Map.restrictKeys (clientGroups c) (Set.singleton gid)) (clientGroups done) }
    scrolled c chat = case oldest c chat of
      Nothing -> pure c
      Just i  -> do
        c' <- run chat c . (: []) =<< if isNothing (clientLinked c) then storageOlder (personStorage person) chat i else pure (WantEarlier chat)
        if oldest c' chat == Just i then pure c' else scrolled c' chat
    run _ c [] = pure c
    run chat c (event : events) = do
      let (c', commands) = update (personViewing person) { viewingChat = Just chat, viewingEnd = False } event c
      found <- mapM (storageRead (personStorage person) c') commands
      run chat c' (events ++ concatMap (maybe [] fst) found)
    oldest c = \case
      FriendChat cid -> do
        contact <- Map.lookup cid (clientContacts c)
        messageId <$> if contactEarlier contact then listToMaybe (contactMessages contact) else Nothing
      GroupChat gid -> do
        g <- Map.lookup gid (clientGroups c)
        entryId <$> if groupEarlier g then listToMaybe (groupEntries g) else Nothing

-- | Load all messages of a client. They stay loaded until the next message.
scrollBack :: Person -> IO ()
scrollBack person = whole person >>= writeIORef (personClient person)

network :: Person -> IO Network.Network
network = fmap fst . readIORef . personRunning

toxOf :: Person -> IO Tox.Tox
toxOf = fmap (peerTox . snd) . readIORef . personRunning

-- | Get the contact ID that friends use for this client.
contactOf :: Person -> IO ContactId
contactOf person = do
  (_, peer) <- readIORef (personRunning person)
  ContactId . Text.take 64 . Text.toUpper . Text.decodeUtf8 . Base16.encode <$> Tox.selfAddress (peerTox peer)

-- | Process events and run the resulting commands in order.
does :: Person -> [Event] -> IO ()
does person = go . map Left
  where
    go [] = pure ()
    go (Left event : rest) = do
      old <- client person
      let (new, commands) = update (personViewing person) event old
      storageSave (personStorage person) old new
      writeIORef (personClient person) new
      go (rest ++ map Right commands)
    go (Right command : rest) = do
      c <- client person
      (events, commands) <- storageRead (personStorage person) c command
        >>= maybe (network person >>= \net -> flip (,) [] <$> Network.perform net command) pure
      go (map Left events ++ rest ++ map Right commands)

now :: People -> IO UTCTime
now = readIORef . peopleClock

-- | Advance the clock by this many milliseconds and process all Tox events.
pass :: People -> Int -> IO ()
pass people time = replicateM_ (time `div` tick) $ do
  worldPass (peopleWorld people) tick
  modifyIORef' (peopleClock people) (addUTCTime (fromIntegral tick / 1000))
  readIORef (peopleAll people) >>= filterM (fmap not . readIORef . personFrozen) >>= mapM_ (\person -> do
    (net, peer) <- readIORef (personRunning person)
    peerEvents peer >>= Network.runOnce net (storageRecalled (personStorage person) >=> does person . (: [])))
  where tick = 50

-- | Wait until the condition is true. Fails after 2 minutes.
soon :: HasCallStack => People -> IO Bool -> IO ()
soon people check = waiting people check >>= \done -> unless done (expectationFailure "didn't happen in time")

-- | Wait until both values are equal. Fails after 2 minutes.
agree :: (HasCallStack, Eq a, Show a) => People -> IO a -> IO a -> IO ()
agree people one other = do
  done <- waiting people ((==) <$> one <*> other)
  unless done $ (,) <$> one <*> other >>= uncurry shouldBe

waiting :: People -> IO Bool -> IO Bool
waiting people check = go (120000 :: Int)
  where go left = check >>= \done -> if done || left <= 0 then pure done else pass people 100 >> go (left - 100)

-- | Send and accept a friend request. Wait until both are online.
befriend :: HasCallStack => People -> Person -> Person -> IO ()
befriend people a b = do
  address <- profileToxId . clientProfile <$> client b
  does a [AddFriend address "It's me"]
  asked <- contactOf a
  soon people $ Map.member asked . clientRequests <$> client b
  does b [AcceptRequest asked]
  soon people $ (&&) <$> sees a b <*> sees b a

-- | Check whether the first client sees the second one online.
sees :: Person -> Person -> IO Bool
sees a b = contactOf b >>= \cid -> maybe False contactOnline . Map.lookup cid . clientContacts <$> client a

-- | Start a new client and link it to this one. Wait until both are in sync.
device :: HasCallStack => People -> Person -> IO Person
device people home = do
  time <- now people
  address <- profileToxId . clientProfile <$> client home
  does home [Pair code "home" time]
  new <- join people (Just (address, "pair:" <> code, time))
  soon people $ maybe False Linked.inSession . clientLinked <$> client new
  pure new
  where code = Text.replicate 32 "0"

-- | Get the last group.
groupOf :: Person -> IO (GroupId, Group)
groupOf a = Map.lookupMax . clientGroups <$> client a >>= maybe (fail "not in a group") pure

-- | Create a group and invite the guests. Wait until everyone has joined.
together :: HasCallStack => People -> Founding -> Person -> [Person] -> IO GroupId
together people kind founder guests = do
  does founder [Found kind "the group"]
  (gid, _) <- groupOf founder
  forM_ guests $ \guest -> do
    befriend people founder guest
    from <- contactOf founder
    to <- contactOf guest
    does founder [InviteFriend gid to]
    soon people $ Map.member (from, gid) . clientInvites <$> client guest
    does guest [AnswerInvite from gid (Just "")]
  soon people $ all ((== length guests) . Map.size . groupMembers . snd) <$> mapM groupOf (founder : guests)
  -- We don't send messages right after joining.
  gid <$ pass people 6000

-- | Say something in the last group.
tells :: People -> Person -> Text.Text -> IO ()
tells people a text = do
  (gid, _) <- groupOf a
  time <- now people
  does a [SetDraft (GroupChat gid) text, Send (GroupChat gid) time]

-- | Cut or restore the connection between two clients.
cut :: People -> Person -> Person -> Bool -> IO ()
cut people a b gone = do
  one <- peerTox . snd <$> readIORef (personRunning a)
  other <- peerTox . snd <$> readIORef (personRunning b)
  forM_ (worldCut (peopleWorld people)) $ \act -> act one other gone

-- | Stop running a client, or run it again. Phones do this with apps in the
-- background.
freeze :: People -> Person -> Bool -> IO ()
freeze people person frozen = do
  tox <- toxOf person
  forM_ (worldFreeze (peopleWorld people)) $ \act -> act tox frozen
  writeIORef (personFrozen person) frozen

-- | Stop a client and load it again.
restart :: People -> Person -> IO ()
restart people person = do
  (net, _) <- readIORef (personRunning person)
  Network.stop net
  c <- storageLoad (personStorage person)
  writeIORef (personClient person) c
  running people (personDir person) (personStorage person) c >>= writeIORef (personRunning person)
  started person

-- | Switch to another Tox library. Clients use it when they start or restart.
switch :: People -> Engine -> IO ()
switch = writeIORef . peopleEngine

-- | Send a tone in a call and check that the other client plays it. Each client
-- is followed by the contact on the other end of the call.
hears :: HasCallStack => People -> Person -> ContactId -> Person -> ContactId -> IO ()
hears people from to by via = do
  net <- network from
  other <- network by
  loudest <- newIORef (0 :: Int)
  let tone = V.generate 960 (\i -> round (10000 * sin (fromIntegral i / 960 * 2 * pi * 10 :: Double))) :: AV.Pcm
  replicateM_ 25 $ do
    Network.sendAudio net to 48000 1 tone
    pass people 50
    -- Calls use the real clock.
    threadDelay 20000
    replicateM_ 2 $ Network.pullAudio other via 0 >>= mapM_ (\(AV.AudioFrame _ _ pcm) ->
      modifyIORef' loudest (max (V.foldl' (\m s -> max m (abs (fromIntegral s))) 0 pcm)))
  volume <- readIORef loudest
  unless (volume > 3000) $ expectationFailure ("heard nothing (" <> show volume <> ")")

-- | Similar to 'hears' but sends a picture.
watches :: HasCallStack => People -> Person -> ContactId -> Person -> ContactId -> IO ()
watches people from to by via = do
  net <- network from
  other <- network by
  let picture = AV.Picture 64 48 (BS.replicate (64 * 48) 200) (BS.replicate (32 * 24) 100) (BS.replicate (32 * 24) 100)
      go left
        | left <= (0 :: Int) = expectationFailure "saw nothing"
        | otherwise = do
            Network.sendVideo net to picture
            pass people 50
            threadDelay 30000
            shown <- Network.dueVideo other via 0
            unless (fmap ((,) <$> AV.pictureWidth <*> AV.pictureHeight) shown == Just (64, 48)) $ go (left - 1)
  go 60
