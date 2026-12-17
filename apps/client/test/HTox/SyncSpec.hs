{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Tests for syncing between a home and a linked device backed by separate
-- databases. Both sides save updates, notify the user and read from the store
-- just like the app.
module HTox.SyncSpec (spec) where

import           Control.Monad          (foldM, forM_, unless, void)
import qualified Data.ByteString        as BS
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Char8  as BS8
import           Data.IORef             (IORef, modifyIORef', newIORef,
                                         readIORef, writeIORef)
import           Data.List              (nub)
import qualified Data.Map.Strict        as Map
import qualified Data.Text              as Text
import qualified Data.Text.Encoding     as Text
import           Data.Time              (UTCTime, addUTCTime)
import qualified Database.SQLite.Simple as SQLite
import           Hatter.Notification    (Notification (..))
import           Test.Hspec

import           Tox.Client
import qualified Tox.Client.Linked      as Linked
import           Tox.Client.Thread      (threadOrder)
import qualified Tox.Client.Toxcore     as Tox
import           Tox.Client.Types
import           Tox.Client.Update
import qualified Tox.Sync.Id            as Sync
import qualified Tox.Sync.Replica       as Replica

import           HTox.Model             (Model (..), chatPage)
import           HTox.Notices           (Change (..), notices, renotified)
import           HTox.Sample            (alice, at, sample)
import           HTox.Store

-- | One side of a sync session (a database and its client state).
data End = End
  { endConnection :: SQLite.Connection
  , endDatabase   :: Database
  , endStore      :: Store
  , endClient     :: IORef Client
  , endViewing    :: Viewing
  , endNotified   :: IORef [Change]
    -- ^ The notification changes so far (oldest first).
  }

code :: Text.Text
code = "00112233445566778899aabbccddeeff"

homeAddress :: Text.Text
homeAddress = profileToxId (clientProfile (modelClient sample))

homeId :: ContactId
homeId = ContactId (Text.take 64 homeAddress)

-- | Viewing state with Alice's chat open and scrolled to the bottom.
withAlice :: Text.Text -> Viewing
withAlice = Viewing (Just (FriendChat alice)) True True 20 (at 1 0 0)

-- | Viewing state on the chat list, so incoming messages stay unread.
away :: Text.Text -> Viewing
away = Viewing Nothing True True 20 (at 1 0 0)

-- | Create a new in-memory database containing the sample profile.
newHome :: IO End
newHome = do
  db <- SQLite.open ":memory:"
  database <- opened "" db
  store <- profileStore database <$> activeProfile database
  save store initialClient (modelClient sample)
  End db database store <$> newIORef (modelClient sample) <*> pure (withAlice "Home") <*> newIORef []

-- | Create a new linked profile in its own in-memory database.
newDevice :: Viewing -> IO End
newDevice viewing = do
  db <- SQLite.open ":memory:"
  database <- opened "" db
  pid <- newLinkedProfile database homeAddress ("pair:" <> code) (at 3 9 0)
  let store = profileStore database pid
  client <- modelClient <$> load store
  End db database store <$> newIORef client <*> pure viewing <*> newIORef []

-- | Return the public key of the device. The home uses this as the contact ID.
deviceId :: End -> IO ContactId
deviceId device = do
  client <- readIORef (endClient device)
  case clientLinked client of
    Just l -> let Sync.PublicKey k = Replica.replicaDevice (Linked.linkedReplica l)
              in pure (ContactId (Text.toUpper (Text.decodeUtf8 (Base16.encode k))))
    Nothing -> fail "not a linked profile"

-- | Apply and save each event, notify the user, and return the resulting
-- commands.
feed :: End -> [Event] -> IO [Command]
feed end = foldM step []
  where
    step acc e = do
      old <- readIORef (endClient end)
      let (new, commands) = update (endViewing end) e old
      save (endStore end) old new
      let told = notices (at 3 13 0) False (ProfileId 1)
      modifyIORef' (endNotified end) (++ renotified False (told old) (told new))
      writeIORef (endClient end) new
      pure (acc ++ commands)

-- | Run commands (serving reads from the database) and collect outgoing peer
-- packets and local events. When @twice@ is 'True', each outgoing message is
-- sent twice to simulate overlapping replies (Tox never repeats packets).
route :: Bool -> End -> [Command] -> IO (Map.Map ContactId [BS.ByteString], [Event])
route twice end commands = do
  out <- newIORef Map.empty
  back <- newIORef []
  let send to ps = modifyIORef' out (Map.insertWith (flip (++)) to (if twice then ps ++ ps else ps))
  forM_ commands $ \case
    SendSync to ps -> send to ps
    ReadSync to r -> asking (endStore end) to r (send to)
    ReadPage g from n -> paging (endStore end) g from n (\e -> modifyIORef' back (++ [e]))
    ReadThread g n -> paging (endStore end) g Nothing n (\e -> modifyIORef' back (++ [asThreadRead e]))
    ReadAccount g -> folding (endStore end) g (\e -> modifyIORef' back (++ [e]))
    _ -> pure ()
  readsWaiting (endDatabase end)
  (,) <$> readIORef out <*> readIORef back

-- | Simulated network state containing the home, the linked devices, and the
-- pending commands for each.
type Net = ((End, [Command]), [(ContactId, End, [Command])])

-- | Deliver packets until no endpoint has work left, or for at most the given
-- number of rounds. Returns the network with any remaining commands.
settle :: Bool -> Int -> Net -> IO Net
settle twice = go
  where
    go 0 net = pure net
    go n net@((home, hs), devices) = do
      (fromHome, homeBack) <- route twice home hs
      routed <- mapM (\(i, d, ds) -> (\r -> (i, d, r)) <$> route twice d ds) devices
      let toHome = [(i, p) | (i, _, (out, _)) <- routed, p <- Map.findWithDefault [] homeId out]
          quiet = Map.null fromHome && null homeBack && all (\(_, _, (out, back)) -> Map.null out && null back) routed
      if quiet then pure net else do
        hs' <- feed home (map (\(i, p) -> SyncReceived i (at 3 9 0) p) toHome ++ homeBack)
        devices' <- mapM (\(i, d, (_, back)) -> (\ds' -> (i, d, ds'))
                      <$> feed d (map (SyncReceived homeId (at 3 9 0)) (Map.findWithDefault [] i fromHome) ++ back)) routed
        go (n - 1) ((home, hs'), devices')

-- | Deliver packets between the home and one device until both are idle.
between :: Bool -> End -> [Command] -> End -> [Command] -> IO ()
between twice home hs device ds = do
  i <- deviceId device
  void (settle twice 1000 ((home, hs), [(i, device, ds)]))

-- | Pair a new device with the home and return the initial pending commands.
paired :: Viewing -> End -> IO (End, Net)
paired viewing home = do
  device <- newDevice viewing
  tablet <- deviceId device
  hs <- feed home [Pair code "Home (hTox)" (at 3 9 0), Requested tablet ("pair:" <> code), FriendOnline tablet True]
  ds <- feed device [Started "", FriendOnline homeId True]
  pure (device, ((home, hs), [(tablet, device, ds)]))

-- | Pair a new device with the home and let them sync.
pairing :: Bool -> Text.Text -> End -> IO End
pairing twice name home = do
  (device, net) <- paired (withAlice name) home
  device <$ settle twice 1000 net

-- | Return the message texts in Alice's chat, oldest first.
texts :: End -> IO [Text.Text]
texts end = map messageText . maybe [] contactMessages . Map.lookup alice . clientContacts <$> readIORef (endClient end)

unread :: End -> IO Int
unread end = maybe 0 contactUnread . Map.lookup alice . clientContacts <$> readIORef (endClient end)

-- | Get how many events of the chat with Alice a device has in memory.
inMemory :: End -> IO Int
inMemory end = maybe 0 (maximum . map (Map.size . threadOrder) . Map.elems . Linked.linkedThreads) . clientLinked <$> readIORef (endClient end)

-- | Scroll back to the start of the chat with Alice.
scrolledBack :: Bool -> End -> End -> IO ()
scrolledBack twice home device = go (200 :: Int)
  where
    go 0 = pure ()
    go n = do
      earlier <- texts device
      ds <- feed device [WantEarlier (FriendChat alice)]
      between twice home [] device ds
      later <- texts device
      unless (length later == length earlier) (go (n - 1))

-- | Restart an endpoint by flushing and reloading it from the database.
restarted :: End -> IO End
restarted end = do
  flush (endDatabase end)
  client <- modelClient <$> load (endStore end)
  (\c notified -> end { endClient = c, endNotified = notified }) <$> newIORef client <*> newIORef []

-- | Restart the device from the database and reconnect to the home.
started :: End -> End -> IO End
started home end = do
  device <- restarted end
  i <- deviceId device
  hs <- feed home [FriendOnline i False, FriendOnline i True]
  ds <- feed device [Started "", FriendOnline homeId True]
  device <$ between False home hs device ds

-- | Generate @n@ incoming messages from Alice starting after the given time.
fromAlice :: Int -> UTCTime -> [Event]
fromAlice n t = [Received alice (addUTCTime (fromIntegral k) t) Tox.MessageNormal (BS8.pack ("From Alice " <> show k)) | k <- [1 .. n]]

rows :: SQLite.Query -> End -> IO Int
rows q end = do
  flush (endDatabase end)
  [SQLite.Only n] <- SQLite.query_ (endConnection end) q
  pure n

spec :: Spec
spec = describe "home and linked device sync" $ do
  it "catches up on home history even after restarting halfway" $ do
    home <- newHome
    _ <- feed home (fromAlice 300 (at 3 8 0))
    (device, start) <- paired (withAlice "Tablet") home
    -- Stop as soon as the device has received some events, then restart it.
    let syncing net = do
          early <- rows "SELECT count(*) FROM sync_events" device
          if early > 0 then pure early else settle False 1 net >>= syncing
    early <- syncing start
    device' <- started home device
    scrolledBack False home device'
    shown <- texts device'
    atHome <- texts home
    shown `shouldBe` atHome
    length (nub shown) `shouldBe` length shown
    final <- rows "SELECT count(*) FROM sync_events" device'
    (early, final) `shouldSatisfy` (\(e, n) -> e > 0 && n > e)

  it "deduplicates events that arrive twice" $ do
    once <- newHome
    _ <- feed once (fromAlice 120 (at 3 8 0))
    single <- pairing False "Tablet" once
    scrolledBack False once single
    again <- newHome
    _ <- feed again (fromAlice 120 (at 3 8 0))
    double <- pairing True "Tablet" again
    scrolledBack True again double
    texts double `shouldReturnSame` texts single
    unread double `shouldReturnSame` unread single
    n <- rows "SELECT count(*) FROM sync_events" double
    rows "SELECT count(DISTINCT id) FROM sync_events" double `shouldReturn` n
    rows "SELECT count(*) FROM sync_events" single `shouldReturn` n

  it "merges offline writes into the same order on every device" $ do
    home <- newHome
    tablet <- pairing False "Tablet" home
    phone <- pairing False "Phone" home
    tabletId <- deviceId tablet
    phoneId <- deviceId phone
    _ <- feed home [FriendOnline tabletId False, FriendOnline phoneId False]
    _ <- feed tablet [FriendOnline homeId False]
    _ <- feed phone [FriendOnline homeId False]
    let sending what t = [SetDraft (FriendChat alice) what, Send (FriendChat alice) t]
    _ <- feed home (fromAlice 3 (at 3 10 0))
    _ <- feed tablet (concat [sending ("From the tablet " <> Text.pack (show k)) (at 3 10 k) | k <- [1 .. 3]])
    -- The phone's clock is two hours behind.
    _ <- feed phone (concat [sending ("From the phone " <> Text.pack (show k)) (at 3 8 k) | k <- [1 .. 3]])
    _ <- feed home (sending "From the home" (at 3 10 2))
    hs <- feed home [FriendOnline tabletId True, FriendOnline phoneId True]
    ts <- feed tablet [FriendOnline homeId True]
    ps <- feed phone [FriendOnline homeId True]
    void (settle False 1000 ((home, hs), [(tabletId, tablet, ts), (phoneId, phone, ps)]))
    onTablet <- texts tablet
    texts phone `shouldReturn` onTablet
    atHome <- texts home
    let wrote = "From the home" : "From Alice 3" : [d <> Text.pack (show k) | d <- ["From the tablet ", "From the phone "], k <- [1 .. 3 :: Int]]
    filter (`elem` wrote) onTablet `shouldSatisfy` ((== 8) . length)
    filter (`elem` wrote) atHome `shouldSatisfy` ((== 8) . length)
    -- The home sent each message to Alice only once.
    length (nub atHome) `shouldBe` length atHome
    -- Both devices must still agree after restarting.
    forM_ [tablet, phone] $ \device -> do
      device' <- restarted device
      _ <- feed device' [Started ""]
      texts device' `shouldReturn` onTablet

  it "keeps nicknames on a device after a restart" $ do
    home <- newHome
    phone <- pairing False "Phone" home
    _ <- feed phone [NicknameFriend alice "Al", ToggleHideAfterZero alice]
    phone' <- restarted phone
    contact <- Map.lookup alice . clientContacts <$> readIORef (endClient phone')
    (contactNickname <$> contact, contactHideAfterZero <$> contact) `shouldBe` (Just "Al", Just True)

  it "counts unread messages since pairing, including after a restart" $ do
    home <- (\end -> end { endViewing = away "Home" }) <$> newHome
    -- Receive messages from Alice before pairing.
    _ <- feed home (fromAlice 150 (at 3 6 0))
    (device, net) <- paired (away "Tablet") home
    void (settle False 1000 net)
    unread device `shouldReturn` 0
    let later n t end = feed home (fromAlice n t) >>= \hs -> between False home hs end []
    -- Send more than a page so unread messages extend past the initial window.
    let many = chatPage + 20
    later many (at 3 10 0) device
    unread device `shouldReturn` many
    (restarted device >>= inMemory) `shouldReturn` chatPage
    device' <- started home device
    unread device' `shouldReturn` many
    -- Mark the chat as read on the device, then receive more messages.
    ds <- feed device' { endViewing = withAlice "Tablet" } [MarkRead (FriendChat alice)]
    between False home [] device' ds
    unread device' `shouldReturn` 0
    -- The device remembers this without asking the home.
    offline <- restarted device'
    unread offline `shouldReturn` 0
    inMemory offline `shouldReturn` chatPage
    later many (at 3 13 0) device'
    unread device' `shouldReturn` many
    (started home device' >>= unread) `shouldReturn` many

  it "alerts the user once for each message" $ do
    home <- (\end -> end { endViewing = away "Home" }) <$> newHome
    (device, net) <- paired (away "Phone") home
    void (settle False 1000 net)
    let shown end = (\changes -> [notificationLines n | Show n <- changes, notificationChannel n == "Messages"]) <$> readIORef (endNotified end)
        updated end = (\changes -> [notificationLines n | Update n <- changes]) <$> readIORef (endNotified end)
    hs <- feed home (fromAlice 1 (at 3 10 0))
    between False home hs device []
    shown device `shouldReturn` [["From Alice 1"]]
    -- Turn the device off, answer from home, and receive another message.
    tablet <- deviceId device
    _ <- feed home [FriendOnline tablet False]
    _ <- feed home { endViewing = withAlice "Home" }
      [MarkRead (FriendChat alice), SetDraft (FriendChat alice) "Hello", Send (FriendChat alice) (at 3 11 0)]
    _ <- feed home (fromAlice 1 (at 3 12 0))
    -- The home sends the read mark before the new message.
    device' <- started home device
    unread device' `shouldReturn` 1
    shown device' `shouldReturn` [["From Alice 1"]]
    updated device' `shouldReturn` []

  it "keeps a message unread while the chat is scrolled up, and doesn't alert the user again" $ do
    home <- (\end -> end { endViewing = away "Home" }) <$> newHome
    (device, net) <- paired (away "Phone") home
    void (settle False 1000 net)
    hs <- feed home (fromAlice 1 (at 3 10 0))
    between False home hs device []
    let opening atEnd = feed device { endViewing = Viewing (Just (FriendChat alice)) True atEnd 20 (at 1 0 0) "Phone" } [MarkRead (FriendChat alice)]
    _ <- opening False
    unread device `shouldReturn` 1
    busy <- feed home [FriendStatus alice Tox.Busy]
    between False home busy device []
    alerts <- (\changes -> [notificationLines n | Show n <- changes, notificationChannel n == "Messages"]) <$> readIORef (endNotified device)
    alerts `shouldBe` [["From Alice 1"]]
    _ <- opening True
    unread device `shouldReturn` 0

shouldReturnSame :: (Show a, Eq a) => IO a -> IO a -> Expectation
shouldReturnSame a b = do
  x <- a
  y <- b
  x `shouldBe` y
