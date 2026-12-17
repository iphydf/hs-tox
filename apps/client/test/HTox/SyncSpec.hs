{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Test syncing between a home and linked device backed by separate databases.
-- Both sides persist updates and read from storage just like the app.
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
import           Test.Hspec

import qualified Tox.Application.Tox    as Tox
import           Tox.Client
import qualified Tox.Client.Linked      as Linked
import           Tox.Client.Types
import           Tox.Client.Update
import qualified Tox.Sync.Id            as Sync
import qualified Tox.Sync.Replica       as Replica

import           HTox.Model             (Model (..), chatPage)
import           HTox.Sample            (alice, at, sample)
import           HTox.Store

-- | Sync endpoint pairing a database with a client.
data End = End
  { endConnection :: SQLite.Connection
  , endDatabase   :: Database
  , endStore      :: Store
  , endClient     :: IORef Client
  , endViewing    :: Viewing
  }

code :: Text.Text
code = "00112233445566778899aabbccddeeff"

homeAddress :: Text.Text
homeAddress = profileToxId (clientProfile (modelClient sample))

homeId :: ContactId
homeId = ContactId (Text.take 64 homeAddress)

-- | Show the chat with Alice, scrolled to the newest messages.
withAlice :: Text.Text -> Viewing
withAlice = Viewing (Just (FriendChat alice)) True True 20

-- | Display the chat list so messages remain unread.
away :: Text.Text -> Viewing
away = Viewing Nothing True True 20

-- | Save the sample profile in a new database.
newHome :: IO End
newHome = do
  db <- SQLite.open ":memory:"
  database <- opened db
  store <- profileStore database <$> activeProfile database
  save store initialClient (modelClient sample)
  End db database store <$> newIORef (modelClient sample) <*> pure (withAlice "Home")

-- | Make a new profile in a new database, linking to the home.
newDevice :: Viewing -> IO End
newDevice viewing = do
  db <- SQLite.open ":memory:"
  database <- opened db
  pid <- newLinkedProfile database homeAddress ("pair:" <> code) (at 3 9 0)
  let store = profileStore database pid
  client <- modelClient <$> load store
  End db database store <$> newIORef client <*> pure viewing

-- | Get the key of the device. The home uses it as the device's Tox ID.
deviceId :: End -> IO ContactId
deviceId device = do
  client <- readIORef (endClient device)
  case clientLinked client of
    Just l -> let Sync.PublicKey k = Replica.replicaDevice (Linked.linkedReplica l)
              in pure (ContactId (Text.toUpper (Text.decodeUtf8 (Base16.encode k))))
    Nothing -> fail "not a linked profile"

-- | Run events through the update, saving each, and give the commands.
feed :: End -> [Event] -> IO [Command]
feed end = foldM step []
  where
    step acc e = do
      old <- readIORef (endClient end)
      let (new, commands) = update (endViewing end) e old
      save (endStore end) old new
      writeIORef (endClient end) new
      pure (acc ++ commands)

-- | Execute commands to collect outgoing peer packets and local events while
-- serving reads from the database. Setting 'twice' duplicates every outgoing
-- message to simulate overlapping responses (Tox never repeats packets).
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

-- | Simulated network state pairing home and device endpoints with pending
-- commands.
type Net = ((End, [Command]), [(ContactId, End, [Command])])

-- | Deliver packets until all are quiet, or for this many rounds. Gives
-- the commands still to run.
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

-- | Deliver between one device and the home until they're quiet.
between :: Bool -> End -> [Command] -> End -> [Command] -> IO ()
between twice home hs device ds = do
  i <- deviceId device
  void (settle twice 1000 ((home, hs), [(i, device, ds)]))

-- | Pair a new device with the home. The commands are still to be run.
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

-- | Return message texts from Alice in oldest-first order.
texts :: End -> IO [Text.Text]
texts end = map messageText . maybe [] contactMessages . Map.lookup alice . clientContacts <$> readIORef (endClient end)

unread :: End -> IO Int
unread end = maybe 0 contactUnread . Map.lookup alice . clientContacts <$> readIORef (endClient end)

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

-- | Start the device again from the database.
restarted :: End -> IO End
restarted end = do
  flush (endDatabase end)
  client <- modelClient <$> load (endStore end)
  (\c -> end { endClient = c }) <$> newIORef client

-- | Restart the device from the database and reconnect to the home.
started :: End -> End -> IO End
started home end = do
  device <- restarted end
  i <- deviceId device
  hs <- feed home [FriendOnline i False, FriendOnline i True]
  ds <- feed device [Started "", FriendOnline homeId True]
  device <$ between False home hs device ds

-- | Alice writes to the home, n times from this time.
fromAlice :: Int -> UTCTime -> [Event]
fromAlice n t = [Received alice (addUTCTime (fromIntegral k) t) Tox.MessageNormal (BS8.pack ("From Alice " <> show k)) | k <- [1 .. n]]

rows :: SQLite.Query -> End -> IO Int
rows q end = do
  flush (endDatabase end)
  [SQLite.Only n] <- SQLite.query_ (endConnection end) q
  pure n

spec :: Spec
spec = describe "a home and a linked device" $ do
  it "catch up on the home's history, also after a restart halfway" $ do
    home <- newHome
    _ <- feed home (fromAlice 300 (at 3 8 0))
    (device, start) <- paired (withAlice "Tablet") home
    -- Restart the device after receiving initial events during catch-up.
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

  it "keep one copy of each event that comes twice" $ do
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

  it "merge what each wrote while apart, in the same order on every device" $ do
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
    -- Simulate a phone clock two hours behind.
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
    -- The home sent each to Alice once.
    length (nub atHome) `shouldBe` length atHome
    -- Both devices must still agree after restarting.
    forM_ [tablet, phone] $ \device -> do
      device' <- restarted device
      _ <- feed device' [Started ""]
      texts device' `shouldReturn` onTablet

  it "count what came since the link and nobody read, also after a restart" $ do
    home <- (\end -> end { endViewing = away "Home" }) <$> newHome
    -- Queue messages from Alice prior to pairing.
    _ <- feed home (fromAlice 150 (at 3 6 0))
    (device, net) <- paired (away "Tablet") home
    void (settle False 1000 net)
    unread device `shouldReturn` 0
    let later n t end = feed home (fromAlice n t) >>= \hs -> between False home hs end []
    -- Send over a full page so unread messages precede the initial window.
    let many = chatPage + 20
    later many (at 3 10 0) device
    unread device `shouldReturn` many
    device' <- started home device
    unread device' `shouldReturn` many
    -- Read on the device, then more.
    ds <- feed device' { endViewing = withAlice "Tablet" } [MarkRead (FriendChat alice)]
    between False home [] device' ds
    unread device' `shouldReturn` 0
    later many (at 3 13 0) device'
    unread device' `shouldReturn` many
    (started home device' >>= unread) `shouldReturn` many

shouldReturnSame :: (Show a, Eq a) => IO a -> IO a -> Expectation
shouldReturnSame a b = do
  x <- a
  y <- b
  x `shouldBe` y
