{-# LANGUAGE OverloadedStrings #-}
module HTox.EventStoreSpec (spec) where

import           Control.Concurrent      (forkIO, runInBoundThread)
import           Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import           Control.Monad           (foldM, forM)
import qualified Data.ByteString         as BS
import qualified Data.ByteString.Char8   as BS8
import           Data.Int                (Int64)
import           Data.IORef              (modifyIORef', newIORef, readIORef)
import           Data.List               (nub, sortOn)
import qualified Data.Map.Strict         as Map
import           Data.Maybe              (mapMaybe)
import qualified Data.Text               as Text
import           Data.Time               (UTCTime (..), fromGregorian)
import qualified Database.SQLite.Simple  as SQLite
import           Test.Hspec
import           Test.QuickCheck
import           Test.QuickCheck.Monadic (assert, monadicIO, run)

import           Tox.Client              (Client (..), initialClient)
import qualified Tox.Client.Linked       as Linked
import           Tox.Client.Types        (ContactId (..))
import qualified Tox.Client.Update       as Client
import qualified Tox.Sync.Event          as Sync
import qualified Tox.Sync.Frame          as Frame
import qualified Tox.Sync.Id             as Sync
import qualified Tox.Sync.Index          as Index
import qualified Tox.Sync.Protocol       as Sync
import qualified Tox.Sync.Replica        as Replica
import qualified Tox.Sync.Session        as Session
import qualified Tox.Sync.Setting        as Sync
import qualified Tox.Sync.Store          as Sync

import           HTox.Store

devices :: [Sync.PublicKey]
devices = [Sync.PublicKey (BS.replicate 32 b) | b <- [0xa1, 0xa2, 0xa3]]

lab :: Sync.GraphId
lab = Sync.chatGraph (Sync.GroupChat (BS.replicate 32 0x31))

graphIds :: [Sync.GraphId]
graphIds = lab : [Sync.chatGraph (Sync.GroupChat (BS.replicate 32 b)) | b <- [0x32, 0x33]]

-- | A single action performed by one device (same as in the hs-toxsync tests).
data Step
  = Write Int Int
  | Across Int Int Int
  | Skewed Int Int
  | Take Int [Int]
  deriving (Show)

instance Arbitrary Step where
  arbitrary = frequency
    [ (6, Write <$> pick <*> pick)
    , (1, Across <$> pick <*> pick <*> pick)
    , (1, Skewed <$> pick <*> pick)
    , (3, Take <$> pick <*> listOf (choose (0, 200)))
    ]
    where pick = choose (0, 2)

-- | Generate encoded events in creation order from a list of device steps. Some
-- timestamps go backwards so that display order differs from event timestamps.
history :: [Step] -> [BS.ByteString]
history = reverse . snd . foldl' step (Map.fromList [(d, Sync.emptyStore) | d <- [0 .. 2]], [])
  where
    step (stores, wrote) s = case s of
      Write d g -> let (_, bytes, store') = Sync.create (graphIds !! g) (devices !! d) time (message d) (stores Map.! d)
                   in (Map.insert d store' stores, bytes : wrote)
      Across d g h -> crafted d g (Sync.headsOf (graphIds !! h) (stores Map.! d)) 1
      Skewed d g -> crafted d g [] 5
      Take d picks ->
        let wanted = [wrote !! (length wrote - 1 - p) | p <- picks, p < length wrote]
            store' = foldl' (\st b -> either (const st) snd (Sync.insert b st)) (stores Map.! d) wanted
        in (Map.insert d store' stores, wrote)
      where
        n = length wrote
        time = Sync.nearestTime (fromIntegral (if n `mod` 4 == 3 then 1000 - n else n) * 1000)
        message d = Sync.Received Nothing "Bob" (BS8.pack (show (d, n))) Sync.Normal
        crafted d g extra jump =
          let store = stores Map.! d
              parents = nub (Sync.headsOf (graphIds !! g) store ++ extra)
              ranks = mapMaybe (fmap Sync.eventRank . (`Sync.lookupEvent` store)) parents
              rank = if null ranks then jump - 1 else maximum ranks + jump
              bytes = Sync.encodeEvent (Sync.Event (graphIds !! g) (devices !! d) parents rank time (message d))
          in (Map.insert d (either (const store) snd (Sync.insert bytes store)) stores, bytes : wrote)

arriving :: [Int] -> [Bool] -> [BS.ByteString] -> [BS.ByteString]
arriving keys twice bytes = map snd (sortOn fst (zip (zip (keys ++ repeat maxBound) [0 :: Int ..]) withCopies))
  where withCopies = concat [if copied then [b, b] else [b] | (b, copied) <- zip bytes (twice ++ repeat False)]

home :: ContactId
home = ContactId (Text.replicate 32 "AA")

-- | Create a linked client with the given event store.
linkedWith :: Sync.EventStore -> Client
linkedWith store = initialClient
  { clientLinked = Just (Linked.newLinked (Text.replicate 32 "AA" <> "000000000000") Nothing
      (UTCTime (fromGregorian 2026 11 5) 0) (Sync.PublicKey (BS.replicate 32 0xdd)) store) }

-- | Insert events into the replica of a linked client the way an update would,
-- so that saving will write them to the database.
taking :: [BS.ByteString] -> Client -> Client
taking bytes client = client { clientLinked = took' <$> clientLinked client }
  where
    took' l = let r = Linked.linkedReplica (Linked.withoutAdded l) in l { Linked.linkedReplica = r
      { Replica.replicaIndex = foldl' (\x b -> either (const x) (\(_, _, x') -> x') (Index.insert b x)) (Replica.replicaIndex r) bytes
      , Replica.replicaKept = (\kept -> foldl' (\st b -> either (const st) snd (Sync.insert b st)) kept bytes) <$> Replica.replicaKept r } }

newDatabase :: IO (SQLite.Connection, Database)
newDatabase = SQLite.open ":memory:" >>= \db -> (,) db <$> opened "" db

-- | Clear the database and feed these events into a linked profile one by one. We
-- save after each one, just like the app does.
took :: (SQLite.Connection, Database) -> [BS.ByteString] -> IO (Store, Sync.EventStore)
took (db, database) bytes = do
  mapM_ (SQLite.execute_ db) ["DELETE FROM sync_events", "DELETE FROM sync_parents"]
  store <- profileStore database <$> activeProfile database
  (events, _) <- foldM (\(events, client) b -> case Sync.insert b events of
      Right (_, events') -> let client' = taking [b] client in (events', client') <$ save store client client'
      Left _ -> pure (events, client)) (Sync.emptyStore, linkedWith Sync.emptyStore) bytes
  flush database
  pure (store, events)

-- | Compute display timestamps matching 'Sync.displayOrder'.
displayTimes :: Sync.EventStore -> Map.Map BS.ByteString Int64
displayTimes events = Map.unions [Map.mapKeys (\(Sync.EventId k) -> k) (foldl' step Map.empty (Sync.byRank g events)) | g <- Sync.storeGraphs events]
  where step m (i, e) = Map.insert i (maximum (Sync.timeMillis (Sync.eventTime e) : mapMaybe (`Map.lookup` m) (Sync.eventParents e))) m

columns :: SQLite.Connection -> IO ([(BS.ByteString, Maybe BS.ByteString, Maybe Int64, Maybe Int64, Maybe Int64, Maybe BS.ByteString)], [(BS.ByteString, BS.ByteString)])
columns db = (,)
  <$> SQLite.query_ db "SELECT id, graph, kind, time, effective, refers FROM sync_events ORDER BY id"
  <*> SQLite.query_ db "SELECT child, parent FROM sync_parents ORDER BY child, parent"

packets :: [Sync.SessionMessage] -> [BS.ByteString]
packets = concatMap (Frame.frames . Sync.encodeMessage)

-- | Queue all reads together and drain them in one pass (like the reader thread
-- does for pending reads) and return the reply packets for each request.
answers :: Database -> Store -> [Session.Reading] -> IO [[BS.ByteString]]
answers database store asked = do
  got <- forM asked $ \r -> do
    box <- newIORef []
    asking store home r (\ps -> modifyIORef' box (++ ps))
    pure box
  readsWaiting database
  mapM readIORef got

spec :: Spec
spec = describe "sync event storage" $ do
  beforeAll newDatabase . it "matches store display timestamps in any arrival order, including gaps" $ \(db, database) ->
    property $ \steps keys twice -> monadicIO $ do
      let bytes = arriving keys twice (history steps)
      (_, events) <- run (took (db, database) bytes)
      times <- run (SQLite.query_ db "SELECT id, effective FROM sync_events" :: IO [(BS.ByteString, Maybe Int64)])
      assert (Map.fromList [(k, t) | (k, Just t) <- times] == displayTimes events && all ((/= Nothing) . snd) times)

  beforeAll newDatabase . it "answers Want and History like the store, batching Wants per peer" $ \(db, database) ->
    property $ \steps keys picks absent (Small g) (Small limit) -> monadicIO $ do
      let bytes = arriving keys [] (history steps)
          ids = nub (map Sync.eventIdOf bytes)
          some = [ids !! (p `mod` length ids) | not (null ids), p <- picks]
          asked = [ Sync.Want (take 20 some), Sync.Want (drop 20 some ++ [Sync.EventId (BS.replicate 32 a) | a <- absent])
                  , Sync.History (graphIds !! (g `mod` 3)) some (fromIntegral (limit :: Int)), Sync.Want (reverse some) ]
      (store, events) <- run (took (db, database) bytes)
      got <- run (answers database store (mapMaybe Session.reading asked))
      assert (got == map (packets . Session.answer events) asked)

  beforeAll newDatabase . it "backfills existing events, even after stopping halfway through" $ \(db, database) ->
    property $ \steps keys (Positive size) (Small batches) -> monadicIO $ do
      _ <- run (took (db, database) (arriving keys [] (history steps)))
      saved' <- run (columns db)
      run $ do
        SQLite.execute_ db "UPDATE sync_events SET graph = NULL, kind = NULL, time = NULL, effective = NULL, refers = NULL"
        SQLite.execute_ db "DELETE FROM sync_parents"
        _ <- fillSome db (size `mod` 7 + 1) batches
        -- Reopening the database backfills the remaining rows.
        reopened <- opened "" db
        readsWaiting reopened
      filled <- run (columns db)
      assert (filled == saved')

  beforeAll newDatabase . it "reads conversation pages matching the in-memory store" $ \(db, database) ->
    property $ \steps keys (Small g) (Small at) (Positive n) -> monadicIO $ do
      let bytes = arriving keys [] (history steps)
      (store, events) <- run (took (db, database) bytes)
      let graph = graphIds !! (g `mod` 3)
          client = linkedWith events
          -- Pick an event key in the graph, or Nothing for the newest page.
          keyed = case Client.pageInMemory client graph Nothing maxBound of
            Client.EventsPaged _ _ rows ->
              [ (Sync.eventRank e, Sync.nearestTime time, Sync.eventIdOf b) | (time, b) <- rows, Right e <- [Sync.decodeEvent b] ]
            _ -> []
          from = if null keyed || at `mod` 4 == 0 then Nothing else Just (keyed !! (at `mod` length keyed))
          size = n `mod` 30 + 1
      got <- run $ do
        box <- newIORef []
        paging store graph from size (\e -> modifyIORef' box (e :))
        readsWaiting database
        readIORef box
      assert (got == [Client.pageInMemory client graph from size])

  it "refuses reads on the UI thread (bound threads in Hatter)" $ do
    database <- open Nothing ":memory:"
    store <- profileStore database <$> activeProfile database
    refuseUiThread database
    runInBoundThread (load store >> pure ()) `shouldThrow` (\OnUiThread -> True)
    done <- newEmptyMVar
    _ <- forkIO (load store >> putMVar done ())
    takeMVar done
    -- Shutdown flushes queued changes on the UI thread, so this is allowed.
    runInBoundThread (flush database)

  it "answers peer requests in order" $ do
    let bytes = history (replicate 300 (Write 0 0))
        newest = Sync.eventIdOf (last bytes)
        asked = [Sync.History lab [newest] 100, Sync.Want [newest], Sync.History lab [newest] 50]
    db <- SQLite.open ":memory:"
    database <- opened "" db
    store <- profileStore database <$> activeProfile database
    let events = foldl' (\st b -> either (const st) snd (Sync.insert b st)) Sync.emptyStore bytes
    save store (linkedWith Sync.emptyStore) (taking bytes (linkedWith Sync.emptyStore))
    flush database
    sent <- newIORef []
    mapM_ (\r -> asking store home r (\ps -> modifyIORef' sent (++ ps))) (mapMaybe Session.reading asked)
    readsWaiting database
    readIORef sent `shouldReturn` concatMap (packets . Session.answer events) asked

  it "serves a device catching up on 5,000 events in a few queries" $ do
    let bytes = history (replicate 5000 (Write 0 0))
        ids = map Sync.eventIdOf bytes
        chunks [] = []
        chunks xs = let (a, b) = splitAt 64 xs in a : chunks b
        asked = map Sync.Want (chunks ids) ++ [Sync.History lab [last ids] 500]
    db <- SQLite.open ":memory:"
    database <- opened "" db
    store <- profileStore database <$> activeProfile database
    let events = foldl' (\st b -> either (const st) snd (Sync.insert b st)) Sync.emptyStore bytes
    save store (linkedWith Sync.emptyStore) (taking bytes (linkedWith Sync.emptyStore))
    flush database
    first <- readQueries database
    got <- answers database store (mapMaybe Session.reading asked)
    final <- readQueries database
    got `shouldBe` map (packets . Session.answer events) asked
    final - first `shouldBe` 6
