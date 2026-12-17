{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StrictData          #-}
{-# LANGUAGE TypeOperators       #-}
-- | SQLite storage for account keys, profiles, friends, requests, chats, and
-- device settings. We load the model on startup and persist changes after every
-- event (queued via 'save' and flushed by 'writing').
module HTox.Store
  ( Database
  , Store
  , open
  , opened
  , schemaVersion
  , Newer (..)
  , Locked (..)
  , OnUiThread (..)
  , guardUiThread
  , logTo
  , refuseUiThread
  , limitPages
  , profiles
  , held
  , activeProfile
  , setActive
  , newProfile
  , newLinkedProfile
  , deleteProfile
  , backUp
  , writing
  , problem
  , failing
  , written
  , flush
  , asking
  , paging
  , folding
  , recounting
  , finding
  , reading
  , readsWaiting
  , readQueries
  , fillSome
  , restore
  , profileStore
  , identity
  , saveIdentity
  , Registration (..)
  , registration
  , saveRegistration
  , linkedAccounts
  , load
  , loadPages
  , older
  , calls
  , recalled
  , withToxId
  , newestMessages
  , usedMessages
  , earlierMessages
  , newestEntries
  , usedEntries
  , earlierEntries
  , save
  , saveDraft
  ) where

import           Control.Applicative       ((<|>))
import           Control.Concurrent        (isCurrentThreadBound, threadDelay)
import           Control.Concurrent.MVar   (MVar, newMVar, withMVar)
import           Control.Concurrent.STM    (TQueue, TVar, atomically, check,
                                            flushTQueue, modifyTVar',
                                            newTQueueIO, newTVarIO, readTQueue,
                                            readTVar, readTVarIO, swapTVar,
                                            writeTQueue, writeTVar)
import           Control.Exception         (Exception (..), IOException,
                                            evaluate, finally, mask,
                                            onException, throwIO, try)
import           Control.Monad             (forM, forM_, forever, unless, void,
                                            when, (<=<))
import qualified Crypto.Saltine.Class      as Sodium
import           Crypto.Saltine.Core.Utils (randomByteString)
import qualified Data.ByteString           as BS
import qualified Data.ByteString.Base16    as Base16
import           Data.Int                  (Int64)
import           Data.IORef                (IORef, atomicModifyIORef', newIORef,
                                            readIORef, writeIORef)
import           Data.List                 (find, nub)
import           Data.Map.Strict           (Map)
import qualified Data.Map.Strict           as Map
import           Data.Maybe                (catMaybes, fromMaybe, isJust,
                                            listToMaybe, mapMaybe)
import           Data.Sequence             (Seq)
import qualified Data.Sequence             as Seq
import qualified Data.Set                  as Set
import           Data.Text                 (Text)
import qualified Data.Text                 as Text
import qualified Data.Text.Encoding        as Text
import           Data.Time                 (NominalDiffTime, UTCTime,
                                            diffUTCTime, getCurrentTime)
import           Data.Time.Clock.POSIX     (posixSecondsToUTCTime,
                                            utcTimeToPOSIXSeconds)
import           Data.Word                 (Word32, Word64)
import           Database.SQLite.Simple    (Only (..), execute, execute_, query,
                                            query_, (:.) (..))
import qualified Database.SQLite.Simple    as SQLite
import           GHC.Clock                 (getMonotonicTime)
import           System.Directory          (doesFileExist, removeFile,
                                            renameFile)
import           System.FilePath           (makeRelative, takeDirectory, (</>))
import           System.IO                 (IOMode (ReadMode), withBinaryFile)
import           System.Timeout            (timeout)
import           Tox.Client                (initialClient)
import           Tox.Client.Changes
import qualified Tox.Client.Home           as Home
import qualified Tox.Client.Linked         as Linked
import qualified Tox.Client.Thread         as Thread
import           Tox.Client.Thread         (Key)
import qualified Tox.Client.Toxcore        as Tox
import           Tox.Client.Types          (Ids (..), MessageId (..))
import qualified Tox.Client.Update         as Client
import qualified Tox.Crypto.Core.KeyPair   as KeyPair
import qualified Tox.Share.History         as History
import qualified Tox.Share.Info            as Info
import qualified Tox.Sync.Account          as Account
import qualified Tox.Sync.Event            as Sync
import qualified Tox.Sync.Frame            as Frame
import qualified Tox.Sync.Id               as Sync
import qualified Tox.Sync.Index            as Index
import qualified Tox.Sync.Protocol         as Sync
import qualified Tox.Sync.Replica          as Replica
import qualified Tox.Sync.Session          as Session
import qualified Tox.Sync.Setting          as Sync
import qualified Tox.Sync.Store            as Sync

import           HTox.Model
import           HTox.Private              (private)
import qualified HTox.WebPush              as WebPush

data Database = Database
  { dbLock       :: MVar ()
    -- ^ Serialises access to 'dbConnection' across threads (online profiles,
    -- the writer, and the reader all share one connection).
  , dbQueued     :: TVar (Seq Queued)
    -- ^ Queued changes that haven't been written to SQLite yet.
  , dbProblem    :: TVar (Maybe Text)
    -- ^ Error message if the last write failed.
  , dbConnection :: SQLite.Connection
  , dbFolder     :: FilePath
    -- ^ The folder of the database. We store the paths of our files relative to
    -- it, because iOS moves the folder when it updates hTox.
  , dbReads      :: TQueue Request
    -- ^ Pending read requests waiting to be handled by 'reading'.
  , dbQueries    :: IORef Int
    -- ^ Number of SQL queries run for queued reads (used in tests).
  , dbFilled     :: TVar Bool
    -- ^ 'True' once no sync events are left for 'fill' to backfill.
  , dbGuard      :: IORef Guard
  , dbLog        :: IORef (Text -> IO ())
    -- ^ Callback for logging profile load timings.
  }

-- | Policy for database calls on the UI thread (checked in 'using', not
-- 'flush'). Hatter calls into the app on bound threads, while our own threads
-- aren't bound.
data Guard
  = Unguarded
  | Logging (Text -> IO ())
  | Refusing

data OnUiThread = OnUiThread
  deriving (Show)

instance Exception OnUiThread where
  displayException OnUiThread = "Database read on the UI thread"

-- | Set the callback for logging profile load timings.
logTo :: Database -> (Text -> IO ()) -> IO ()
logTo database = writeIORef (dbLog database)

-- | Log database reads that happen on the UI thread.
guardUiThread :: Database -> (Text -> IO ()) -> IO ()
guardUiThread database = writeIORef (dbGuard database) . Logging

-- | Throw 'OnUiThread' when a read runs on the UI thread (used in tests).
refuseUiThread :: Database -> IO ()
refuseUiThread database = writeIORef (dbGuard database) Refusing

-- | Limit the size of the database, or remove the limit. It can't be less than the
-- current size (used in tests).
limitPages :: Database -> Maybe Int -> IO ()
limitPages database pages = withMVar (dbLock database) $ \() -> void
  (query_ (dbConnection database) (SQLite.Query ("PRAGMA max_page_count = " <> Text.pack (show (fromMaybe 1073741823 pages)))) :: IO [Only Int])

guarded :: Database -> IO ()
guarded database = readIORef (dbGuard database) >>= \case
  Unguarded -> pure ()
  Logging say -> isCurrentThreadBound >>= flip when (say (Text.pack (displayException OnUiThread)))
  Refusing -> isCurrentThreadBound >>= flip when (throwIO OnUiThread)

-- | A pending sync event read requested by the home or a linked device.
data Asked = Asked
  { askedProfile :: Int64
  , askedPeer    :: ContactId
  , askedReading :: Session.Reading
  , askedAnswer  :: [BS.ByteString] -> IO ()
    -- ^ Callback to send the encoded reply packets.
  }

-- | A pending page read for a linked conversation and the callback for the
-- resulting 'Client.Event'.
data Paged = Paged
  { pagedProfile :: Int64
  , pagedGraph   :: Sync.GraphId
  , pagedBefore  :: Maybe Key
  , pagedSize    :: Int
  , pagedTo      :: Client.Event -> IO ()
  }

-- | A pending request to fold the account graph of a linked profile and pass
-- the resulting event to the callback.
data Folded = Folded
  { foldedProfile :: Int64
  , foldedGraph   :: Sync.GraphId
  , foldedTo      :: Client.Event -> IO ()
  }

-- | A pending read of the group messages that a member asks for.
data Recounted = Recounted
  { recountedProfile :: Int64
  , recountedGroup   :: GroupId
  , recountedMember  :: Text
  , recountedRange   :: History.Range
  , recountedTo      :: Client.Command -> IO ()
    -- ^ Callback for the answer.
  }

-- | A pending search for a complete group file that a member asks for.
data Sought = Sought
  { soughtProfile :: Int64
  , soughtGroup   :: GroupId
  , soughtMember  :: Text
  , soughtFile    :: BS.ByteString
  , soughtTo      :: Client.Command -> IO ()
    -- ^ Callback if we have the file.
  }

data Request = ForPeer Asked | ForPage Paged | ForFold Folded | ForMember Recounted | ForFile Sought

data Store = Store Database ProfileId

-- | A batch of queued changes for one profile.
data Queued = Queued
  { queuedProfile :: Int64
  , queuedChanges :: [Change]
  , queuedDraft   :: Bool
    -- ^ Whether this is a draft change that can wait until typing pauses.
  }

-- | Get the current path of a file from the path in the database.
located :: Database -> FilePath -> FilePath
located = (</>) . dbFolder

-- | Delete a file by its path in the database.
deleteFile :: Database -> FilePath -> IO ()
deleteFile database path = void (try (removeFile (located database path)) :: IO (Either IOException ()))

-- | Run an action with the database lock held. This flushes any queued changes
-- first so the action sees all of them.
changing :: Database -> (SQLite.Connection -> IO a) -> IO a
changing database f = locked database $ \db -> writeQueued database >> f db

-- | Run an action that only reads. It misses the queued changes if the disk is
-- full.
using :: Database -> (SQLite.Connection -> IO a) -> IO a
using database f = locked database $ \db -> (try (writeQueued database) :: IO (Either SQLite.SQLError ())) >> f db

locked :: Database -> (SQLite.Connection -> IO a) -> IO a
locked database f = guarded database >> withMVar (dbLock database) (\() -> f (dbConnection database))

-- | Run an action in a transaction. If the disk is full, SQLite already rolls it
-- back. Our own rollback then fails.
withTransaction :: SQLite.Connection -> IO a -> IO a
withTransaction db act = mask $ \unmask -> do
  execute_ db "BEGIN"
  result <- unmask act `onException` rollback
  result <$ execute_ db "COMMIT" `onException` rollback
  where rollback = try (execute_ db "ROLLBACK") :: IO (Either SQLite.SQLError ())

-- | Write all currently queued changes in a single transaction. Must be called
-- with 'dbLock' held. If the transaction fails, the changes stay queued so we
-- can retry them later.
writeQueued :: Database -> IO ()
writeQueued database = do
  queued <- readTVarIO (dbQueued database)
  unless (Seq.null queued) $ do
    let db = dbConnection database
    withTransaction db $ withPlacing db $ \placing ->
      forM_ queued $ \q -> mapM_ (apply database placing (queuedProfile q)) (queuedChanges q)
    atomically $ modifyTVar' (dbQueued database) (Seq.drop (Seq.length queued))

-- | Background loop that flushes queued changes so event handling doesn't block
-- on disk. Each flush is wrapped in the given timing callback. If only draft
-- changes are queued, we wait until typing pauses instead of writing on every
-- keystroke. After an error, we try again until it works. The first callback runs
-- when the result of 'failing' changes.
writing :: IO () -> (IO () -> IO ()) -> Database -> IO ()
writing changed timed database = forever $ do
  -- After an error, somebody else may write the changes.
  atomically $ (||) . isJust <$> readTVar (dbProblem database) <*> (not . Seq.null <$> readTVar (dbQueued database)) >>= check
  paused
  now <- either (Just . problem) (const Nothing) <$> try (timed (flush database))
  before <- atomically $ swapTVar (dbProblem database) now
  unless (now == before) changed
  when (isJust now) $ threadDelay retryPause
  where
    paused = do
      queued <- readTVarIO (dbQueued database)
      when (not (Seq.null queued) && all queuedDraft queued) $
        timeout draftPause (atomically (readTVar (dbQueued database) >>= check . (/= Seq.length queued) . Seq.length))
          >>= mapM_ (const paused)

-- | Explain an error to the user.
problem :: SQLite.SQLError -> Text
problem err = case SQLite.sqlError err of
  SQLite.ErrorFull -> "The storage is full. hTox can't save anything until you free some space."
  _                -> "hTox can't use its database: " <> Text.pack (displayException err)

-- | Delay in microseconds after typing stops before writing a draft.
draftPause :: Int
draftPause = 1000000

-- | Delay in microseconds after a failed write.
retryPause :: Int
retryPause = 3000000

-- | Wait until all queued non-draft changes have been written. We need to
-- persist an action before notifying Tox, and no Tox action depends on drafts.
-- While we can't write, this doesn't wait.
written :: Database -> IO ()
written database = atomically $ readTVar (dbProblem database) >>= \case
  Just _  -> pure ()
  Nothing -> readTVar (dbQueued database) >>= check . all queuedDraft

-- | Get the reason why we can't save anything.
failing :: Database -> IO (Maybe Text)
failing = readTVarIO . dbProblem

-- | Write all queued changes immediately (including drafts), e.g. when the app
-- stops.
flush :: Database -> IO ()
flush database = withMVar (dbLock database) (\() -> writeQueued database)

newtype Newer = Newer Int
  deriving (Show)

instance Exception Newer where
  displayException (Newer version) =
    "The database was saved by a newer version of hTox (schema version "
      <> show version <> "). Please update hTox to open it."

data Locked = Locked
  deriving (Show)

instance Exception Locked where
  displayException Locked =
    "Couldn't get the encryption key from the device keystore, so your chats can't be opened."

-- | Open the database. If a key is provided, we encrypt or unlock it with that
-- key. If an existing plaintext database is found, it is encrypted first.
open :: Maybe BS.ByteString -> FilePath -> IO Database
open Nothing path = SQLite.open path >>= quickCommits >>= opened (takeDirectory path)
open (Just key) path = do
  plain <- isPlain path
  when plain $ encrypt key path
  db <- SQLite.open path
  unlock db key
  quickCommits db >>= opened (takeDirectory path)

-- | Enable WAL mode with @synchronous = NORMAL@ so we don't fsync on every
-- commit. An app crash won't lose committed changes; a power cut may lose the
-- most recent ones, but it won't corrupt the database.
quickCommits :: SQLite.Connection -> IO SQLite.Connection
quickCommits db = do
  void (query_ db "PRAGMA journal_mode = WAL" :: IO [Only Text])
  execute_ db "PRAGMA synchronous = NORMAL"
  pure db

isPlain :: FilePath -> IO Bool
isPlain path = do
  exists <- doesFileExist path
  if exists
    then (== "SQLite format 3\0") <$> withBinaryFile path ReadMode (`BS.hGet` 16)
    else pure False

-- | Set the SQLCipher key and run a quick read to verify it. SQLCipher doesn't
-- check the key until the database is actually read, so a wrong key fails here.
unlock :: SQLite.Connection -> BS.ByteString -> IO ()
unlock db key = do
  execute_ db (SQLite.Query ("PRAGMA key = \"" <> rawKey key <> "\""))
  void (query_ db "SELECT count(*) FROM sqlite_master" :: IO [Only Int])

-- | Format a raw hex key for SQLCipher. The key is already random, so we skip
-- key derivation.
rawKey :: BS.ByteString -> Text
rawKey key = "x'" <> Text.decodeUtf8 (Base16.encode key) <> "'"

-- | Export a plaintext database to a new encrypted file (preserving
-- @user_version@) and rename it over the original.
encrypt :: BS.ByteString -> FilePath -> IO ()
encrypt key path = do
  let encrypted = path <> ".encrypting"
  void (try (removeFile encrypted) :: IO (Either IOException ()))
  plain <- SQLite.open path
  [Only version] <- query_ plain "PRAGMA user_version" :: IO [Only Int]
  execute plain "ATTACH DATABASE ? AS encrypted KEY ?" (encrypted, rawKey key)
  void (query_ plain "SELECT sqlcipher_export('encrypted')" :: IO [Only (Maybe Int)])
  execute_ plain (SQLite.Query ("PRAGMA encrypted.user_version = " <> Text.pack (show version)))
  execute_ plain "DETACH DATABASE encrypted"
  SQLite.close plain
  renameFile encrypted path

-- | The current schema version that 'opened' migrates databases to.
schemaVersion :: Int
schemaVersion = length migrations

opened :: FilePath -> SQLite.Connection -> IO Database
opened folder db = do
  [Only version] <- query_ db "PRAGMA user_version"
  when (version > length migrations) $ throwIO (Newer version)
  forM_ (zip [1 ..] (drop version migrations)) $ \(done, steps) -> withTransaction db $ do
    mapM_ (execute_ db) steps
    execute_ db (SQLite.Query ("PRAGMA user_version = " <> Text.pack (show (version + done :: Int))))
  Database <$> newMVar () <*> newTVarIO Seq.empty <*> newTVarIO Nothing <*> pure db <*> pure folder <*> newTQueueIO <*> newIORef 0 <*> newTVarIO False
    <*> newIORef Unguarded <*> newIORef (const (pure ()))

-- | Schema migrations from an empty database to 'schemaVersion' (one per
-- @user_version@ step).
migrations :: [[SQLite.Query]]
migrations =
  [ [ -- Keys (once Tox has generated them) and account settings.
      "CREATE TABLE profiles\
      \ (id INTEGER PRIMARY KEY, secret_key BLOB, nospam INTEGER, nickname TEXT NOT NULL, status TEXT NOT NULL,\
      \ away INTEGER NOT NULL DEFAULT 0, avatar BLOB, auto_accept INTEGER NOT NULL, formats_off TEXT NOT NULL DEFAULT '',\
      \ home TEXT, pairing TEXT, linked_at INTEGER)"
    , "CREATE TABLE contacts\
      \ (profile INTEGER NOT NULL REFERENCES profiles (id), key TEXT NOT NULL, name TEXT, unread INTEGER NOT NULL,\
      \ request_address TEXT, request_message TEXT, wanted INTEGER NOT NULL DEFAULT 1,\
      \ status_message TEXT NOT NULL DEFAULT '', muted INTEGER NOT NULL DEFAULT 0, muted_until INTEGER,\
      \ avatar BLOB, send_pictures TEXT, PRIMARY KEY (profile, key))"
    , "CREATE TABLE messages\
      \ (profile INTEGER NOT NULL, contact TEXT NOT NULL, place INTEGER NOT NULL,\
      \ mine INTEGER NOT NULL, text TEXT NOT NULL, time INTEGER NOT NULL, delivery TEXT NOT NULL,\
      \ file_size INTEGER, file_path TEXT, file_done INTEGER, file_state TEXT,\
      \ call_video INTEGER, call_duration INTEGER, call_missed INTEGER, parts INTEGER NOT NULL DEFAULT 0,\
      \ file_id BLOB, raw BLOB, kind INTEGER NOT NULL DEFAULT 0, delivered_time INTEGER, id BLOB NOT NULL,\
      \ PRIMARY KEY (profile, contact, place), FOREIGN KEY (profile, contact) REFERENCES contacts (profile, key))"
    , -- Stable message ID, preserved across updates.
      "CREATE UNIQUE INDEX messages_id ON messages (profile, id)"
    , "CREATE TABLE requests\
      \ (profile INTEGER NOT NULL REFERENCES profiles (id), key TEXT NOT NULL, message TEXT NOT NULL,\
      \ PRIMARY KEY (profile, key))"
    , "CREATE TABLE declined\
      \ (profile INTEGER NOT NULL REFERENCES profiles (id), key TEXT NOT NULL, message TEXT NOT NULL,\
      \ PRIMARY KEY (profile, key))"
    , "CREATE TABLE drafts\
      \ (profile INTEGER NOT NULL REFERENCES profiles (id), key TEXT NOT NULL, message TEXT NOT NULL,\
      \ PRIMARY KEY (profile, key))"
    , -- Our own and friends' avatars, keyed by SHA-256 hash.
      "CREATE TABLE avatars\
      \ (profile INTEGER NOT NULL REFERENCES profiles (id), hash BLOB NOT NULL, png BLOB NOT NULL,\
      \ PRIMARY KEY (profile, hash))"
    , -- Singleton row; also tracks the active profile.
      "CREATE TABLE device_settings\
      \ (id INTEGER PRIMARY KEY CHECK (id = 0), udp INTEGER NOT NULL, ipv6 INTEGER NOT NULL, lan INTEGER NOT NULL,\
      \ stay_online INTEGER NOT NULL, active_profile INTEGER REFERENCES profiles (id),\
      \ proxy_type TEXT, proxy_host TEXT, proxy_port INTEGER)"
    , "INSERT INTO device_settings (id, udp, ipv6, lan, stay_online) VALUES (0, 1, 1, 1, 1)"
    , -- The saved blob contains our group keys.
      "CREATE TABLE groups\
      \ (profile INTEGER NOT NULL REFERENCES profiles (id), chat_id TEXT NOT NULL, name TEXT NOT NULL,\
      \ phase TEXT NOT NULL, unread INTEGER NOT NULL, saved BLOB, muted INTEGER NOT NULL DEFAULT 0, muted_until INTEGER,\
      \ draft TEXT, mentions INTEGER NOT NULL DEFAULT 1, topic TEXT NOT NULL DEFAULT '',\
      \ kind TEXT NOT NULL DEFAULT 'group', PRIMARY KEY (profile, chat_id))"
    , -- Messages (with the sender's name at the time), joins, and leaves.
      "CREATE TABLE group_entries\
      \ (profile INTEGER NOT NULL, chat_id TEXT NOT NULL, place INTEGER NOT NULL, time INTEGER NOT NULL,\
      \ what TEXT NOT NULL, member_key TEXT, member_name TEXT, kind INTEGER NOT NULL DEFAULT 0, text TEXT,\
      \ delivery TEXT, other_key TEXT, other_name TEXT, id BLOB NOT NULL, PRIMARY KEY (profile, chat_id, place),\
      \ FOREIGN KEY (profile, chat_id) REFERENCES groups (profile, chat_id))"
    , "CREATE UNIQUE INDEX group_entries_id ON group_entries (profile, id)"
    , -- Member key of the relay bot in each group.
      "CREATE TABLE relay_bots\
      \ (profile INTEGER NOT NULL, chat_id TEXT NOT NULL, bot TEXT NOT NULL, PRIMARY KEY (profile, chat_id),\
      \ FOREIGN KEY (profile, chat_id) REFERENCES groups (profile, chat_id))"
    , -- Staged attachments: either a file (our copy of it) or a location.
      "CREATE TABLE staged\
      \ (profile INTEGER NOT NULL REFERENCES profiles (id), contact TEXT NOT NULL, place INTEGER NOT NULL,\
      \ path TEXT, name TEXT, size INTEGER, file_id BLOB, latitude REAL, longitude REAL,\
      \ PRIMARY KEY (profile, contact, place))"
    , "CREATE TABLE invites\
      \ (profile INTEGER NOT NULL REFERENCES profiles (id), friend TEXT NOT NULL, chat_id TEXT NOT NULL,\
      \ name TEXT NOT NULL, data BLOB NOT NULL, answered INTEGER NOT NULL DEFAULT 0, password TEXT,\
      \ kind TEXT NOT NULL DEFAULT 'group',\
      \ PRIMARY KEY (profile, friend, chat_id))"
    , -- Raw sync events for linked accounts, as written by the home and other
      -- devices. Chats are derived from these events.
      "CREATE TABLE sync_events\
      \ (profile INTEGER NOT NULL REFERENCES profiles (id), id BLOB NOT NULL, rank INTEGER NOT NULL,\
      \ bytes BLOB NOT NULL, PRIMARY KEY (profile, id))"
    ]
  , [ -- Seed and counter used to generate new message IDs.
      "ALTER TABLE profiles ADD COLUMN id_seed BLOB"
    , "UPDATE profiles SET id_seed = randomblob(32)"
    , "ALTER TABLE profiles ADD COLUMN ids_used INTEGER NOT NULL DEFAULT 0"
    ]
  , [ -- Tox message IDs for group history sync, and files shared in groups.
      "ALTER TABLE group_entries ADD COLUMN tox_id INTEGER"
    , "ALTER TABLE group_entries ADD COLUMN file_id BLOB"
    , "ALTER TABLE group_entries ADD COLUMN file_info BLOB"
    , "ALTER TABLE group_entries ADD COLUMN file_size INTEGER"
    , "ALTER TABLE group_entries ADD COLUMN file_path TEXT"
    , "ALTER TABLE group_entries ADD COLUMN file_done INTEGER"
    , "ALTER TABLE group_entries ADD COLUMN file_state TEXT"
    ]
  , [ -- Store settings as key-value rows so new settings don't need a schema
      -- migration. Missing rows fall back to their default values.
      "CREATE TABLE account_settings\
      \ (profile INTEGER NOT NULL REFERENCES profiles (id), name TEXT NOT NULL, value NOT NULL,\
      \ PRIMARY KEY (profile, name))"
    , "INSERT INTO account_settings SELECT id, 'auto_accept', auto_accept FROM profiles"
    , "ALTER TABLE profiles DROP COLUMN auto_accept"
    , "ALTER TABLE profiles DROP COLUMN formats_off"
    -- Rename the old table; after dropping the columns below, only id and
    -- active_profile remain.
    , "ALTER TABLE device_settings RENAME TO device"
    , "CREATE TABLE device_settings (name TEXT PRIMARY KEY, value NOT NULL)"
    ]
    ++ [ "INSERT INTO device_settings SELECT '" <> column <> "', " <> column <> " FROM device WHERE "
         <> column <> " IS NOT NULL"
       | column <- deviceColumns ]
    ++ [ "ALTER TABLE device DROP COLUMN " <> column | column <- deviceColumns ]
  , [ -- The picture format sent in each group.
      "ALTER TABLE groups ADD COLUMN pictures TEXT"
    ]
  , [ -- Lets the Calls tab query calls without scanning every message.
      "CREATE INDEX messages_calls ON messages (profile, time) WHERE call_video IS NOT NULL"
    ]
  , [ -- Drop raw message blobs and add the per-friend hide_after_zero flag.
      "ALTER TABLE messages DROP COLUMN raw"
    , "ALTER TABLE contacts ADD COLUMN hide_after_zero INTEGER NOT NULL DEFAULT 0"
    ]
  , [ -- Extract metadata columns and parent links so indexing and reads don't
      -- have to decode event bytes: graph, kind, timestamp, display time, and
      -- the event a mark refers to. 'fill' backfills these for older events.
      "ALTER TABLE sync_events ADD COLUMN graph BLOB"
    , "ALTER TABLE sync_events ADD COLUMN kind INTEGER"
    , "ALTER TABLE sync_events ADD COLUMN time INTEGER"
    , "ALTER TABLE sync_events ADD COLUMN effective INTEGER"
    , "ALTER TABLE sync_events ADD COLUMN refers BLOB"
    , "CREATE TABLE sync_parents\
      \ (profile INTEGER NOT NULL REFERENCES profiles (id), child BLOB NOT NULL, parent BLOB NOT NULL,\
      \ PRIMARY KEY (profile, child, parent))"
    , "CREATE INDEX sync_parents_by_parent ON sync_parents (profile, parent)"
    , "CREATE INDEX sync_events_by_graph ON sync_events (profile, graph, rank)"
    , "CREATE INDEX sync_events_by_refers ON sync_events (profile, refers)"
    , "CREATE INDEX sync_events_by_time ON sync_events (profile, graph, time)"
    ]
  , [ -- User-chosen name for this device on a linked account.
      "ALTER TABLE profiles ADD COLUMN device_name TEXT NOT NULL DEFAULT ''"
    ]
  , [ -- The user's own names for friends.
      "ALTER TABLE contacts ADD COLUMN nickname TEXT NOT NULL DEFAULT ''"
    ]
  , [ -- Used to find recalled group messages that we already have.
      "CREATE INDEX group_entries_by_tox_id ON group_entries (profile, tox_id) WHERE tox_id IS NOT NULL"
    ]
  , [ -- Linked profiles store drafts, but not groups.
      "CREATE TABLE group_drafts\
      \ (profile INTEGER NOT NULL REFERENCES profiles (id), chat_id TEXT NOT NULL, message TEXT NOT NULL,\
      \ PRIMARY KEY (profile, chat_id))"
    , "INSERT INTO group_drafts SELECT profile, chat_id, draft FROM groups WHERE draft IS NOT NULL"
    , "ALTER TABLE groups DROP COLUMN draft"
    ]
  , [ -- Turn each saved group into a Tox save file that only has this group.
      "UPDATE groups SET saved = CAST(x'000000001f1bed15'\
      \ || unhex(format('%02x%02x%02x%02x', length(saved) & 255, length(saved) >> 8 & 255,\
      \ length(saved) >> 16 & 255, length(saved) >> 24)) || x'0700ce01' || saved || x'00000000ff00ce01' AS BLOB)\
      \ WHERE kind = 'group' AND saved IS NOT NULL"
    ]
  , [ -- Make the paths of our files relative to the folder of the database.
      "UPDATE " <> table <> " SET " <> path <> " = " <> lastTwo path
        <> " WHERE " <> lastTwo path <> " GLOB 'sent/*' OR " <> lastTwo path <> " GLOB 'received/*'"
    | (table, path) <- [("messages", "file_path"), ("group_entries", "file_path"), ("staged", "path")] ]
  , [ -- Used to load active messages that aren't in the newest page.
      "CREATE INDEX messages_used ON messages (profile, contact, place) WHERE " <> messageUsed
    , "CREATE INDEX group_entries_used ON group_entries (profile, chat_id, place) WHERE " <> entryUsed
    , -- Used to find files that group members ask for.
      "CREATE INDEX group_entries_by_file ON group_entries (profile, file_id) WHERE file_id IS NOT NULL"
    ]
  , [ -- Read marks of linked accounts and homes.
      "CREATE TABLE read_marks\
      \ (profile INTEGER NOT NULL REFERENCES profiles (id), graph BLOB NOT NULL, rank INTEGER NOT NULL,\
      \ event BLOB NOT NULL, PRIMARY KEY (profile, graph))"
    ]
  ]
  where
    -- Take the name of a file and its folder from a path. If we trim all
    -- characters except slashes, we get everything before the name.
    lastTwo path = "substr(" <> path <> ", length(" <> trimmed ("rtrim(" <> trimmed path <> ", '/')") <> ") + 1)"
      where trimmed start = "rtrim(" <> start <> ", replace(" <> path <> ", '/', ''))"
    deviceColumns = ["udp", "ipv6", "lan", "stay_online", "proxy_type", "proxy_host", "proxy_port"]

-- | Return all profiles, oldest first.
profiles :: Database -> IO [Account]
profiles database = using database accounts

accounts :: SQLite.Connection -> IO [Account]
accounts db = map account <$> query_ db "SELECT id, nickname, secret_key FROM profiles ORDER BY id"
  where
    account (i, name, secret) = Account (ProfileId i) name $ case Sodium.decode =<< secret of
      Just sk -> Text.toUpper (Text.decodeUtf8 (Base16.encode (Sodium.encode (KeyPair.publicKey (KeyPair.fromSecretKey sk)))))
      Nothing -> ""

-- | Return the accounts for all profiles (oldest first). A linked profile is
-- reported under the account key of its home, and local profiles without a key
-- yet are skipped.
held :: Database -> IO [Sync.HeldAccount]
held database = using database $ \db -> mapMaybe account
  <$> query_ db "SELECT nickname, secret_key, home FROM profiles ORDER BY id"
  where
    account (name, _, Just home) = Just (Sync.HeldAccount (Linked.homeKeyOf home) name False)
    account (name, secret, Nothing) =
      (\sk -> Sync.HeldAccount (Sync.PublicKey (Sodium.encode (KeyPair.publicKey (KeyPair.fromSecretKey sk)))) name True)
        <$> (Sodium.decode =<< secret)

-- | Get the accounts of all linked profiles.
linkedAccounts :: Database -> IO [(ProfileId, Sync.PublicKey)]
linkedAccounts database = using database $ \db ->
  map (\(i, home) -> (ProfileId i, Linked.homeKeyOf home)) <$> query_ db "SELECT id, home FROM profiles WHERE home IS NOT NULL ORDER BY id"

-- | Return the active profile. If none is set (or it was deleted), pick and
-- activate the oldest existing profile, or create a new one if there are none.
activeProfile :: Database -> IO ProfileId
activeProfile database = do
  chosen <- using database $ \db -> query_ db "SELECT active_profile FROM device WHERE active_profile IN (SELECT id FROM profiles)"
  case chosen of
    [Only (Just i)] -> pure (ProfileId i)
    _ -> profiles database >>= \case
      first : _ -> accountId first <$ setActive database (accountId first)
      [] -> newProfile database Nothing (clientProfile initialClient) >>= \new -> new <$ setActive database new

setActive :: Database -> ProfileId -> IO ()
setActive database (ProfileId i) = changing database $ \db -> execute db "UPDATE device SET active_profile = ?" (Only i)

-- | Create a new profile, optionally with an imported identity.
newProfile :: Database -> Maybe Identity -> Profile -> IO ProfileId
newProfile database known profile = changing database $ \db -> do
  execute db "INSERT INTO profiles (secret_key, nospam, nickname, status, id_seed)\
             \ VALUES (?, ?, ?, ?, randomblob(32))"
    (identitySecretKey <$> known, identityNospam <$> known, profileNickname profile, profileStatus profile)
  ProfileId <$> SQLite.lastInsertRowId db

-- | Create a profile linked to a remote home device, given its Tox address and
-- pairing request. This also generates the local device key pair referenced by
-- account events.
newLinkedProfile :: Database -> Text -> Text -> UTCTime -> IO ProfileId
newLinkedProfile database home pairing now = changing database $ \db -> do
  pair <- KeyPair.newKeyPair
  nospam <- BS.foldl' (\n x -> n * 256 + fromIntegral x) (0 :: Word32) <$> randomByteString 4
  execute db "INSERT INTO profiles (secret_key, nospam, nickname, status, home, pairing, linked_at, id_seed)\
             \ VALUES (?, ?, ?, ?, ?, ?, ?, randomblob(32))"
    ( (Sodium.encode (KeyPair.secretKey pair), nospam, "hTox" :: Text, "" :: Text)
    :. (home, pairing, toMillis now) )
  ProfileId <$> SQLite.lastInsertRowId db

-- | Delete a profile, including its chats and files. If another profile got the same
-- file from a group, it has the same path, so we keep that file.
deleteProfile :: Database -> ProfileId -> IO ()
deleteProfile database (ProfileId i) = changing database $ \db -> withTransaction db $ do
  paths <- SQLite.query db
    "SELECT file_path FROM messages WHERE profile = ? AND file_path <> ''\
    \ UNION SELECT path FROM staged WHERE profile = ? AND path <> ''\
    \ UNION SELECT file_path FROM group_entries WHERE profile = ? AND file_path <> ''\
    \ EXCEPT SELECT file_path FROM group_entries WHERE profile <> ?" (i, i, i, i)
  mapM_ (deleteFile database . fromOnly) paths
  forM_ ("staged" : owned) $ \table ->
    execute db (SQLite.Query ("DELETE FROM " <> table <> " WHERE profile = ?")) (Only i)
  execute db "UPDATE device SET active_profile = NULL WHERE active_profile = ?" (Only i)
  execute db "DELETE FROM profiles WHERE id = ?" (Only i)

-- | Per-profile tables included in backups (excluding @staged@).
owned :: [Text]
owned =
  [ "contacts", "messages", "requests", "declined", "drafts", "avatars", "groups", "group_drafts", "group_entries"
  , "relay_bots", "invites", "sync_events", "sync_parents", "read_marks", "account_settings" ]

-- | Copy the given profiles into a new plaintext database so they can be
-- restored here or on another device. Device settings are not included, and
-- neither are the names and push registrations of linked profiles.
backUp :: Database -> [ProfileId] -> FilePath -> IO ()
backUp database pids path = do
  private path
  SQLite.withConnection path $ \backup -> do
    void (opened "" backup)
    execute_ backup "DELETE FROM device_settings"
    execute_ backup "UPDATE device SET active_profile = NULL"
  attached database path $ \db -> do
    forM_ pids $ \(ProfileId i) -> do
      execute db "INSERT INTO backup.profiles SELECT * FROM main.profiles WHERE id = ?" (Only i)
      forM_ owned $ \table ->
        execute db (SQLite.Query ("INSERT INTO backup." <> table <> " SELECT * FROM main." <> table <> " WHERE profile = ?"))
          (Only i)
    execute_ db "UPDATE backup.profiles SET device_name = ''"
    execute_ db "DELETE FROM backup.account_settings WHERE name LIKE 'push_%'"

-- | Import profiles from a backup that aren't already present (matched by
-- secret key) under new IDs and return those IDs. Message attachments with
-- missing local files are marked cancelled (shown as not sent or not
-- received). Missing files of groups can be downloaded again.
restore :: Database -> FilePath -> IO [ProfileId]
restore database path = do
  -- Migrate older backups to the current schema and reject newer versions.
  SQLite.withConnection path (void . opened "")
  restored <- attached database path $ \db -> do
    here <- query_ db "SELECT secret_key FROM main.profiles WHERE secret_key IS NOT NULL" :: IO [Only BS.ByteString]
    theirs <- query_ db "SELECT id, secret_key FROM backup.profiles ORDER BY id" :: IO [(Int64, Maybe BS.ByteString)]
    -- Both schemas match now, so copy every column except the profile ID.
    let columnsBut :: Text -> Text -> IO Text
        columnsBut column table = Text.intercalate ", " . filter (/= column) . map fromOnly
          <$> query db "SELECT name FROM pragma_table_info(?)" (Only table)
    fmap catMaybes . forM theirs $ \(old, key) ->
      if maybe False ((`elem` here) . Only) key then pure Nothing else do
        names <- columnsBut "id" "profiles"
        execute db (SQLite.Query ("INSERT INTO main.profiles (" <> names <> ") SELECT " <> names
                                  <> " FROM backup.profiles WHERE id = ?")) (Only old)
        new <- SQLite.lastInsertRowId db
        forM_ owned $ \table -> do
          names' <- columnsBut "profile" table
          execute db (SQLite.Query ("INSERT INTO main." <> table <> " (profile, " <> names' <> ") SELECT ?, " <> names'
                                    <> " FROM backup." <> table <> " WHERE profile = ?")) (new, old)
        forM_ [ ("messages", "file_state = 'cancelled'")
              , ("group_entries", "file_done = 0, file_state = CASE WHEN member_key IS NULL THEN 'cancelled' ELSE 'waiting' END")
              ] $ \(table, change) -> do
          files <- query db (SQLite.Query ("SELECT id, file_path FROM " <> table <> " WHERE profile = ? AND file_path IS NOT NULL")) (Only new)
          forM_ files $ \(message, file) -> do
            kept <- doesFileExist (located database file)
            unless kept $ execute db (SQLite.Query ("UPDATE " <> table <> " SET " <> change <> " WHERE profile = ? AND id = ?"))
              (new, message :: BS.ByteString)
        pure (Just (ProfileId new))
  -- Events from an older backup may still need to be backfilled by 'fill'.
  restored <$ atomically (writeTVar (dbFilled database) False)

-- | Attach a plaintext database as @backup@ and run the action inside a single
-- transaction. The database is detached afterwards.
attached :: Database -> FilePath -> (SQLite.Connection -> IO a) -> IO a
attached database path f = changing database $ \db -> do
  -- An empty key tells SQLCipher to open it as plaintext, even when the main
  -- database is encrypted.
  execute db "ATTACH DATABASE ? AS backup KEY ''" (Only path)
  withTransaction db (f db) `finally` execute_ db "DETACH DATABASE backup"

profileStore :: Database -> ProfileId -> Store
profileStore = Store

identity :: Store -> IO (Maybe Identity)
identity (Store database (ProfileId i)) = using database $ \db -> do
  found <- SQLite.query db "SELECT secret_key, nospam FROM profiles WHERE id = ?" (Only i)
  pure $ case found of
    [(Just key, Just nospam)] -> Just (Identity key nospam)
    _                         -> Nothing

saveIdentity :: Store -> Identity -> IO ()
saveIdentity (Store database (ProfileId i)) (Identity key nospam) = changing database $ \db ->
  execute db "UPDATE profiles SET secret_key = ?, nospam = ? WHERE id = ?" (key, nospam, i)

-- | A linked profile's registration with a push app. The home encrypts pushes
-- for the keys and sends them to the endpoint.
data Registration = Registration
  { registrationApp      :: Text
    -- ^ The push app's package.
  , registrationToken    :: Text
  , registrationKeys     :: WebPush.Keys
  , registrationEndpoint :: Maybe Text
    -- ^ Once the push app gave one.
  , registrationMade     :: UTCTime
    -- ^ When we made the keys.
  , registrationDevices  :: Set.Set Sync.PublicKey
    -- ^ The devices that know the keys.
  } deriving (Eq, Show)

registration :: Store -> IO (Maybe Registration)
registration (Store database (ProfileId i)) = using database $ \db -> do
  rows <- Map.fromList <$> (SQLite.query db
    "SELECT name, value FROM account_settings WHERE profile = ? AND name LIKE 'push_%'" (Only i) :: IO [(Text, SQLite.SQLData)])
  let text name = case Map.lookup name rows of
        Just (SQLite.SQLText t) -> Just t
        _                       -> Nothing
      blob name = case Map.lookup name rows of
        Just (SQLite.SQLBlob b) -> Just b
        _                       -> Nothing
  pure $ Registration <$> text "push_app" <*> text "push_token"
    <*> (WebPush.Keys <$> blob "push_private" <*> blob "push_public" <*> blob "push_auth")
    <*> pure (text "push_endpoint")
    <*> pure (maybe (fromMillis 0) fromMillis (integerIn rows "push_made"))
    <*> pure (Set.fromList (maybe [] keys (blob "push_devices")))
  where
    keys bytes
      | BS.null bytes = []
      | otherwise = let (key, rest) = BS.splitAt 32 bytes in Sync.PublicKey key : keys rest

saveRegistration :: Store -> Maybe Registration -> IO ()
saveRegistration (Store database (ProfileId i)) r = changing database $ \db -> withTransaction db $ do
  execute db "DELETE FROM account_settings WHERE profile = ? AND name LIKE 'push_%'" (Only i)
  forM_ r $ \(Registration app token (WebPush.Keys privateKey public auth) endpoint made devices) ->
    forM_ ( [ ("push_app", SQLite.SQLText app), ("push_token", SQLite.SQLText token)
            , ("push_private", SQLite.SQLBlob privateKey), ("push_public", SQLite.SQLBlob public)
            , ("push_auth", SQLite.SQLBlob auth), ("push_made", integer (toMillis made))
            , ("push_devices", SQLite.SQLBlob (BS.concat [key | Sync.PublicKey key <- Set.toList devices])) ]
            ++ [("push_endpoint", SQLite.SQLText e) | Just e <- [endpoint]] ) $ \(name, value) ->
      execute db "INSERT INTO account_settings (profile, name, value) VALUES (?, ?, ?)" (i, name :: Text, value)

-- | Filter a 'Client.GroupRecalled' event against stored group history. We drop
-- messages we already have (unless they 'Client.waited') and look up any missing
-- sender names in the database, since the in-memory chat may not go that far
-- back. Other events are returned unchanged.
recalled :: Store -> Client.Event -> IO Client.Event
recalled (Store database (ProfileId i)) = \case
  Client.GroupRecalled gid@(GroupId c) r -> using database $ \db -> do
    found <- forM (Client.recalledEntries r) $ \e@(_, _, mid, _) ->
      (,) e . find (Client.isRecalled e) . mapMaybe (fmap snd . entryOf database) <$> SQLite.query db withToxId (i, c, fromIntegral mid :: Int64)
    let late (time, _, _, _) ours = Client.waited r (entryTime ours) time
        fresh = [e | (e, ours) <- found, maybe True (late e) ours]
    stored <- forM (Set.toList (Set.fromList [key | (_, Just key, _, _) <- fresh])) $ \key -> fmap ((,) key . fromOnly) . listToMaybe <$> SQLite.query db
      "SELECT member_name FROM group_entries WHERE profile = ? AND chat_id = ? AND member_key = ? AND member_name != ''\
      \ ORDER BY place DESC LIMIT 1" (i, c, key)
    pure (Client.GroupRecalled gid r { Client.recalledNames = Client.recalledNames r <> Map.fromList (catMaybes stored), Client.recalledEntries = fresh
      , Client.recalledStored = [ours | (e, Just ours) <- found, late e ours] })
  event -> pure event

-- | Get group messages by chat and Tox message ID.
withToxId :: SQLite.Query
withToxId = "SELECT " <> entryColumns <> " FROM group_entries WHERE profile = ? AND chat_id = ? AND tox_id = ?"

-- | Load the saved model for a profile. If nothing has been saved yet, this
-- returns the initial defaults.
load :: Store -> IO Model
load = loadPages chatPage

-- | Similar to 'load' but takes how many messages of each chat to load.
loadPages :: Int -> Store -> IO Model
loadPages most (Store database pid@(ProfileId i)) = do
  void (fill database)
  linking <- using database $ \db -> SQLite.query db "SELECT home, pairing, linked_at, secret_key, device_name FROM profiles WHERE id = ?" (Only i)
    :: IO [(Maybe Text, Maybe Text, Maybe Integer, Maybe BS.ByteString, Text)]
  let publicOf sk = Sync.PublicKey (Sodium.encode (KeyPair.publicKey (KeyPair.fromSecretKey sk)))
  linked <- case linking of
    [(Just home, pairing, Just since, Just secret, device)] | Just sk <- Sodium.decode secret ->
      Just . (\l -> l { Linked.linkedDevice = device }) <$> loadLinked most database i home pairing (fromMillis since) (publicOf sk)
    _ -> pure Nothing
  using database $ \db -> do
    let ofProfile q = SQLite.query db q (Only i)
    rows <- ofProfile "SELECT nickname, status, away, avatar FROM profiles WHERE id = ?"
      :: IO [(Text, Text, Int, Maybe BS.ByteString)]
    accountValues <- Map.fromList <$> ofProfile "SELECT name, value FROM account_settings WHERE profile = ?"
    ids <- ofProfile "SELECT id_seed, ids_used FROM profiles WHERE id = ?" :: IO [(Maybe BS.ByteString, Word64)]
    avatars <- ofProfile "SELECT hash, png FROM avatars WHERE profile = ?" :: IO [(BS.ByteString, BS.ByteString)]
    contacts <- ofProfile
      "SELECT key, name, unread, request_address, request_message, status_message, wanted, muted, muted_until,\
      \ avatar, send_pictures, hide_after_zero, nickname FROM contacts WHERE profile = ?"
      :: IO [(Text, Maybe Text, Int, Maybe Text, Maybe Text) :. (Text, Bool, Bool, Maybe Integer, Maybe BS.ByteString) :. (Maybe Text, Bool, Text)]
    let loading q = SQLite.queryNamed db q [":profile" SQLite.:= i, ":page" SQLite.:= most]
    messages <- loading newestMessages
    olderMessages <- loading usedMessages
    withEarlier <- loading earlierMessages
    requests <- ofProfile "SELECT key, message FROM requests WHERE profile = ?" :: IO [(Text, Text)]
    declined <- ofProfile "SELECT key, message FROM declined WHERE profile = ?" :: IO [(Text, Text)]
    drafts <- ofProfile "SELECT key, message FROM drafts WHERE profile = ?" :: IO [(Text, Text)]
    groupDrafts <- ofProfile "SELECT chat_id, message FROM group_drafts WHERE profile = ?" :: IO [(Text, Text)]
    groups <- ofProfile
      "SELECT chat_id, name, phase, unread, saved, muted, muted_until, mentions, topic, kind, pictures\
      \ FROM groups WHERE profile = ?"
      :: IO [(Text, Text, Text, Int, Maybe BS.ByteString) :. (Bool, Maybe Integer, Bool, Text) :. (Text, Maybe Text)]
    entries <- loading newestEntries
    olderEntries <- loading usedEntries
    groupsWithEarlier <- loading earlierEntries
    bots <- ofProfile "SELECT chat_id, bot FROM relay_bots WHERE profile = ?" :: IO [(Text, Text)]
    invites <- ofProfile "SELECT friend, chat_id, name, data, answered, password, kind FROM invites WHERE profile = ?"
      :: IO [(Text, Text, Text, BS.ByteString, Bool, Maybe Text, Text)]
    staged <- ofProfile
      "SELECT contact, path, name, size, file_id, latitude, longitude FROM staged WHERE profile = ? ORDER BY contact, place"
      :: IO [(Text, Maybe FilePath, Maybe Text, Maybe Word64, Maybe BS.ByteString, Maybe Double, Maybe Double)]
    others <- accounts db
    -- Home profiles still store all sync events in memory.
    events <- if isJust linked then pure []
      else ofProfile "SELECT bytes FROM sync_events WHERE profile = ? ORDER BY rank" :: IO [Only BS.ByteString]
    syncStore <- evaluate (foldl' (\store (Only bytes) -> either (const store) snd (Sync.insert bytes store)) Sync.emptyStore events)
    marks <- readMarks i db
    deviceValues <- Map.fromList <$> query_ db "SELECT name, value FROM device_settings"
    let messagesIn = Map.fromListWith (flip (++)) . map (fmap pure . messageOf database)
        entriesIn = Map.fromListWith (flip (++)) . map (fmap pure) . mapMaybe (entryOf database)
        (chats, asideChats) = (messagesIn messages, messagesIn olderMessages)
        (said, asideSaid) = (entriesIn entries, entriesIn olderEntries)
        earlier = Set.fromList . map fromOnly
        kept =
          [ ( wanted
            , ( cid
              , Contact name False (Map.findWithDefault [] cid chats) unread ((,) <$> address <*> request)
                  status Tox.Online (if mute then Just (maybe MutedAlways (MutedUntil . fromMillis) until') else Nothing) avatar
                  pictures hide given (Set.member key (earlier withEarlier)) (Map.findWithDefault [] cid asideChats) ) )
          | (key, name, unread, address, request) :. (status, wanted, mute, until', avatar) :. (pictures, hide, given) <- contacts
          , let cid = ContactId key ]
        profile = case rows of
          (nickname, status, away, avatar) : _ -> (clientProfile initialClient)
            { profileNickname = nickname, profileStatus = status, profileAway = awayOf away, profileAvatar = avatar }
          [] -> clientProfile initialClient
        client = initialClient
          { clientProfile = profile
          , clientProfileId = pid
          , clientAvatars = Map.fromList avatars
          , clientIds = case ids of
              (seed, used) : _ -> Ids (fromMaybe BS.empty seed) used
              []               -> clientIds initialClient
          , clientContacts = Map.fromList [contact | (True, contact) <- kept]
          , clientFormer = Map.fromList [contact | (False, contact) <- kept]
          , clientRequests = Map.fromList [(ContactId key, message) | (key, message) <- requests]
          , clientDeclined = Map.fromList [(ContactId key, message) | (key, message) <- declined]
          , clientDrafts = Map.fromList [(ContactId key, draft) | (key, draft) <- drafts]
          , clientStaged = Map.fromListWith (flip (++))
              [ (if key `elem` [chat | (chat, _, _, _, _) :. _ <- groups] then Client.GroupChat (GroupId key) else Client.FriendChat (ContactId key), [item])
              | (key, path, name, size, fileId, latitude, longitude) <- staged
              , Just item <- [ (StagedFile <$> (located database <$> path) <*> name <*> size <*> fileId)
                                 <|> (StagedPlace <$> latitude <*> longitude) ] ]
          , clientGroups = Map.fromList
              [ ( gid
                , (newGroup name (kindOf kind) (phaseOf phase))
                    { groupEntries = Map.findWithDefault [] gid said, groupAside = Map.findWithDefault [] gid asideSaid
                    , groupUnread = unread, groupSaved = saved
                    , groupMute = if mute then Just (maybe MutedAlways (MutedUntil . fromMillis) until') else Nothing
                    , groupMentions = mentioned, groupPictures = pictures, groupTopic = topic, groupRelayBot = lookup chat bots
                    , groupEarlier = Set.member chat (earlier groupsWithEarlier) } )
              | (chat, name, phase, unread, saved) :. (mute, until', mentioned, topic) :. (kind, pictures) <- groups
              , let gid = GroupId chat ]
          , clientGroupDrafts = Map.fromList [(GroupId chat, draft) | (chat, draft) <- groupDrafts]
          , clientInvites = Map.fromList
              [ ( (ContactId friend, GroupId chat)
                , Invite (kindOf kind) name bytes (if answered then Just (fromMaybe "" password) else Nothing) )
              | (friend, chat, name, bytes, answered, password, kind) <- invites ]
          , clientAccount = accountSettings accountValues
          , clientDevice = deviceSettings deviceValues
          , clientLinked = linked
          -- A local account with sync events acts as a home for linked devices.
          , clientHome = case linking of
              [(Nothing, _, _, Just secret, _)] | not (null events), Just sk <- Sodium.decode secret ->
                Just (Home.newHome (publicOf sk) marks syncStore)
              _ -> Nothing
          }
    pure initial
      { modelClient = Client.resumed (viewing initial) client
      , modelProfiles = others
      , modelNickname = profileNickname profile
      , modelStatus = profileStatus profile
      }

-- | Load a linked profile from the database. We rebuild the event index from
-- the metadata columns without decoding event bytes. Then we fold the account
-- state from the account graph and load each thread window with its newest page
-- (plus any events that might count as unread). We release the lock between
-- reads, so other profiles can use the database in the meantime.
loadLinked :: Int -> Database -> Int64 -> Text -> Maybe Text -> UTCTime -> Sync.PublicKey -> IO Linked.Linked
loadLinked most database i home pairing since device = do
  say <- readIORef (dbLog database)
  let timed what act = do
        t0 <- getMonotonicTime
        a <- act
        t1 <- getMonotonicTime
        a <$ say (what a <> " in " <> Text.pack (show (round ((t1 - t0) * 1000) :: Int)) <> " ms")
      counted n = Text.pack (show n)
  -- Read the rows in table order. With an index, SQLite would look up each row
  -- in the table, which takes several times as long.
  rows <- timed (\r -> "Read " <> counted (length r) <> " sync event rows")
    (using database (\db -> SQLite.query db "SELECT id, graph, rank, length(bytes) FROM sync_events NOT INDEXED WHERE profile = ? ORDER BY id" (Only i))
       >>= \r -> length r `seq` pure (r :: [(BS.ByteString, BS.ByteString, Word64, Int)]))
  parentRows <- timed (\r -> "Read " <> counted (length r) <> " sync parents")
    (using database (\db -> SQLite.query db "SELECT child, parent FROM sync_parents WHERE profile = ?" (Only i))
       >>= \r -> length r `seq` pure (r :: [(BS.ByteString, BS.ByteString)]))
  index <- timed (\x -> "Indexed " <> counted (Index.indexedCount x) <> " sync events") $ evaluate $ Index.restored
    [(Sync.EventId k, Sync.GraphId g, rank, size) | (k, g, rank, size) <- rows]
    [(Sync.EventId child, Sync.EventId parent) | (child, parent) <- parentRows]
  marks <- using database (readMarks i)
  let replica = (Replica.restoredReplica device (Linked.homeKeyOf home) index) { Replica.replicaRead = marks }
  state <- timed (const "Folded the account") (foldedIn database i (Replica.replicaAccount replica) >>= evaluate)
  let linked = Linked.loadedLinked home pairing since replica state Map.empty
      -- Only conversation graphs can have unread events, not the account graph.
      readRank g
        | g == Replica.replicaAccount replica = maxBound
        | otherwise = maybe (-1) fromIntegral (Linked.readRank g linked)
  threads <- timed (\ts -> "Read " <> counted (length ts) <> " windows of " <> counted (sum [Map.size (Thread.threadOrder t) | (_, t) <- ts]) <> " events")
    (forM (Index.graphs index) $ \g -> (,) g <$> (using database (\db -> windowIn most db i g since (readRank g)) >>= evaluate))
  pure linked { Linked.linkedThreads = Map.fromList threads }

-- | Load the read marks of a profile.
readMarks :: Int64 -> SQLite.Connection -> IO (Map Sync.GraphId (Word64, Sync.EventId))
readMarks i db = Map.fromList . map (\(graph, rank, event) -> (Sync.GraphId graph, (rank, Sync.EventId event)))
  <$> SQLite.query db "SELECT graph, rank, event FROM read_marks WHERE profile = ?" (Only i)

-- | Load a thread window for a graph: the newest page. We also look at everything
-- back to the earliest potentially unread event (after the read rank and at or
-- after the linking time) to count the unread messages.
windowIn :: Int -> SQLite.Connection -> Int64 -> Sync.GraphId -> UTCTime -> Int64 -> IO Thread.Thread
windowIn most db i g since readRank = do
  -- Force the rank index (see 'paged' for why).
  newest <- SQLite.queryNamed db
    "SELECT rank, effective, id, bytes FROM sync_events INDEXED BY sync_events_by_graph\
    \ WHERE profile = :profile AND graph = :graph\
    \ ORDER BY rank DESC, effective DESC, id DESC LIMIT :limit"
    [":profile" SQLite.:= i, ":graph" SQLite.:= graph, ":limit" SQLite.:= most]
  -- Fast path for active chats: if the first event after the read rank is at or
  -- after the linking time, the rank index finds it directly. Otherwise (e.g. a
  -- chat left unread since before linking), we fall back to scanning for the
  -- first event since linking.
  firstUnread <- SQLite.queryNamed db
    "SELECT rank, effective, id, time FROM sync_events INDEXED BY sync_events_by_graph\
    \ WHERE profile = :profile AND graph = :graph AND rank > :read ORDER BY rank, effective, id LIMIT 1"
    [":profile" SQLite.:= i, ":graph" SQLite.:= graph, ":read" SQLite.:= readRank]
  unreadFrom <- case firstUnread :: [(Int64, Int64, BS.ByteString, Int64)] of
    [] -> pure []
    (r, t, k, time) : _ | toInteger time >= toMillis since -> pure [(r, t, k)]
    _ -> SQLite.queryNamed db
      "SELECT rank, effective, id FROM sync_events WHERE profile = :profile AND graph = :graph\
      \ AND rank > :read AND time >= :since ORDER BY rank, effective, id LIMIT 1"
      [":profile" SQLite.:= i, ":graph" SQLite.:= graph, ":read" SQLite.:= readRank, ":since" SQLite.:= toMillis since]
  let keyOf' (r, t, k, _) = (r, t, k)
      oldestNewest = listToMaybe (reverse (map keyOf' newest))
  backlog <- case (unreadFrom, oldestNewest) of
    (from : _, Just (orank, oeffective, oid)) | from < (orank, oeffective, oid) -> let (r, t, k) = from in SQLite.queryNamed db
      "SELECT rank, effective, id, bytes FROM sync_events WHERE profile = :profile AND graph = :graph\
      \ AND (rank, effective, id) >= (:rank, :effective, :id) AND (rank, effective, id) < (:orank, :oeffective, :oid)"
      [ ":profile" SQLite.:= i, ":graph" SQLite.:= graph, ":rank" SQLite.:= r, ":effective" SQLite.:= t, ":id" SQLite.:= k
      , ":orank" SQLite.:= orank, ":oeffective" SQLite.:= oeffective, ":oid" SQLite.:= oid ]
    _ -> pure []
  let window = newest ++ backlog :: [(Int64, Int64, BS.ByteString, BS.ByteString)]
  beyond <- case map keyOf' window of
    [] -> pure []
    keys -> let (r, t, k) = minimum keys in SQLite.queryNamed db
      "SELECT 1 FROM sync_events WHERE profile = :profile AND graph = :graph\
      \ AND (rank, effective, id) < (:rank, :effective, :id) LIMIT 1"
      [":profile" SQLite.:= i, ":graph" SQLite.:= graph, ":rank" SQLite.:= r, ":effective" SQLite.:= t, ":id" SQLite.:= k]
      :: IO [Only Int]
  let key (r, t, k) = (fromIntegral r, Sync.nearestTime t, Sync.EventId k)
      page = [ (key (r, t, k), (Sync.EventId k, e)) | (r, t, k, bytes) <- window, Right e <- [Sync.decodeEvent bytes] ]
      trimmed = maybe id (Thread.trimmedFrom ((>= since) . Linked.eventTime) . key) oldestNewest
  pure (trimmed (Thread.reread page (null beyond) (Thread.threadFrom g [])))
  where Sync.GraphId graph = g

-- | Load the page of messages (or group entries) before the given message ID.
older :: Store -> Client.Chat -> MessageId -> IO Client.Event
older (Store database (ProfileId i)) chat (MessageId before) = using database $ \db -> case chat of
  Client.FriendChat cid@(ContactId key) ->
    Client.EarlierMessages cid . reverse . map (snd . messageOf database) <$> SQLite.query db
      ("SELECT " <> messageColumns <> " FROM messages WHERE profile = ? AND contact = ? AND place <\
       \ (SELECT place FROM messages WHERE profile = ? AND id = ?) ORDER BY place DESC LIMIT ?") (i, key, i, before, chatPage)
  Client.GroupChat gid@(GroupId c) ->
    Client.EarlierEntries gid . reverse . mapMaybe (fmap snd . entryOf database) <$> SQLite.query db
      ("SELECT " <> entryColumns <> " FROM group_entries WHERE profile = ? AND chat_id = ? AND place <\
       \ (SELECT place FROM group_entries WHERE profile = ? AND id = ?) ORDER BY place DESC LIMIT ?") (i, c, i, before, chatPage)

-- | Load the most recent friend calls, up to the given limit, newest first.
calls :: Store -> Int -> IO [(ContactId, Message)]
calls (Store database (ProfileId i)) n = using database $ \db -> map (messageOf database) <$> SQLite.query db
  ("SELECT " <> messageColumns <> " FROM messages WHERE profile = ? AND call_video IS NOT NULL\
   \ ORDER BY time DESC LIMIT ?") (i, n)

-- | CTE that computes where the newest page of each friend chat starts. It also
-- returns the lowest position so we can tell whether older history exists.
-- SQLite finds both positions in the primary key without reading the chat.
messageStarts :: SQLite.Query
messageStarts =
  "WITH starts (chat, start, lowest) AS (SELECT key,\
  \ (SELECT MAX(place) FROM messages WHERE profile = :profile AND contact = key) - :page + 1,\
  \ (SELECT MIN(place) FROM messages WHERE profile = :profile AND contact = key)\
  \ FROM contacts WHERE profile = :profile) "

-- | Group version of 'messageStarts'.
entryStarts :: SQLite.Query
entryStarts =
  "WITH starts (chat, start, lowest) AS (SELECT g.chat_id,\
  \ (SELECT MAX(place) FROM group_entries e WHERE e.profile = :profile AND e.chat_id = g.chat_id) - :page + 1,\
  \ (SELECT MIN(place) FROM group_entries e WHERE e.profile = :profile AND e.chat_id = g.chat_id)\
  \ FROM groups g WHERE g.profile = :profile) "

-- | Load the newest page of each chat.
newestMessages, newestEntries :: SQLite.Query
newestMessages = messageStarts <> "SELECT " <> messageColumns <> " FROM starts CROSS JOIN messages\
  \ WHERE profile = :profile AND contact = chat AND place >= start ORDER BY contact, place"
newestEntries = entryStarts <> "SELECT " <> entryColumns <> " FROM starts CROSS JOIN group_entries\
  \ WHERE profile = :profile AND chat_id = chat AND place >= start ORDER BY chat_id, place"

-- | Load active messages from before the newest page.
usedMessages, usedEntries :: SQLite.Query
usedMessages = messageStarts <> "SELECT " <> messageColumns <> " FROM starts CROSS JOIN messages INDEXED BY messages_used\
  \ WHERE profile = :profile AND contact = chat AND place < start AND (" <> messageUsed <> ") ORDER BY contact, place"
usedEntries = entryStarts <> "SELECT " <> entryColumns <> " FROM starts CROSS JOIN group_entries INDEXED BY group_entries_used\
  \ WHERE profile = :profile AND chat_id = chat AND place < start AND " <> entryUsed <> " ORDER BY chat_id, place"

-- | Get the chats that have messages from before the newest page.
earlierMessages, earlierEntries :: SQLite.Query
earlierMessages = messageStarts <> "SELECT chat FROM starts WHERE lowest < start"
earlierEntries = entryStarts <> "SELECT chat FROM starts WHERE lowest < start"

-- | Condition for active messages (matches @Tox.Client.Types.inUse@). The index
-- @messages_used@ needs the same condition.
messageUsed :: SQLite.Query
messageUsed =
  "(mine AND file_size IS NULL AND call_video IS NULL AND delivery <> 'delivered')\
  \ OR file_state IN ('waiting', 'moving', 'interrupted')"

-- | Group version of 'messageUsed' (matches @Tox.Client.Types.entryInUse@).
-- Files don't move after a restart.
entryUsed :: SQLite.Query
entryUsed = "(delivery = 'pending' OR what = 'shared file' AND member_key IS NOT NULL AND file_info IS NULL)"

type MessageRow =
  (Text, Bool, Text, Integer, Text) :. (Maybe Word64, Maybe FilePath, Maybe Word64, Maybe Text)
  :. (Maybe Bool, Maybe Integer, Maybe Bool, Int, Maybe BS.ByteString) :. (Int, Maybe Integer, BS.ByteString)

messageColumns :: SQLite.Query
messageColumns =
  "contact, mine, text, time, delivery, file_size, file_path, file_done, file_state,\
  \ call_video, call_duration, call_missed, parts, file_id, kind, delivered_time, id"

-- | Decode a message row. Any transfer still in progress from before a restart
-- is updated via 'interrupted'.
messageOf :: Database -> MessageRow -> (ContactId, Message)
messageOf database ((key, mine, text, time, delivery) :. (size, path, done, state) :. (video, talked, missed, confirmed, fileId)
          :. (kind, delivered, mid)) =
  ( ContactId key
  , interrupted (Message mine text (fromMillis time) (delivery' delivery) file call confirmed
                   (fromMillis <$> delivered) (if kind == 1 then Tox.MessageAction else Tox.MessageNormal) (MessageId mid)) )
  where
    file = Attachment <$> size <*> (located database <$> path) <*> done <*> (fileState' <$> state) <*> Just fileId
    call = CallRecord <$> video <*> Just (fromMillis' <$> talked) <*> missed

type EntryRow = (Text, Integer, Text, Maybe Text, Maybe Text) :. (Int, Maybe Text, Maybe Text, Maybe Text, Maybe Text) :. Only BS.ByteString
  :. (Maybe Int64, Maybe BS.ByteString, Maybe BS.ByteString, Maybe Word64) :. (Maybe FilePath, Maybe Word64, Maybe Text)

entryColumns :: SQLite.Query
entryColumns = "chat_id, time, what, member_key, member_name, kind, text, delivery, other_key, other_name, id,\
  \ tox_id, file_id, file_info, file_size, file_path, file_done, file_state"

-- | Decode a group entry row. Returns 'Nothing' for unknown entry kinds (or
-- rows missing required fields).
entryOf :: Database -> EntryRow -> Maybe (GroupId, GroupEntry)
entryOf database ((chat, time, what, key, name) :. (kind, text, delivery, otherKey, otherName) :. Only eid
         :. (messageNumber, fileId, fileInfo, size) :. (path, done, state)) =
  (\happening -> (GroupId chat, GroupEntry (fromMillis time) happening (MessageId eid))) <$> case what of
    "said"         -> Just (Said member kind' (fromMaybe "" text) (maybe Delivered delivery' delivery) toxId')
    "shared file"  -> (\fid -> SharedFile member (GroupFile fid (Info.decode =<< fileInfo) file 0 Nothing) toxId') <$> fileId
    "private from" -> (\m -> PrivateFrom m kind' (fromMaybe "" text)) <$> member
    "private to"   -> (\m -> PrivateTo m kind' (fromMaybe "" text) (maybe Delivered delivery' delivery)) <$> member
    "moderated"    -> Moderated member other <$> (moderationOf =<< text)
    "arrived"      -> Arrived <$> member
    "departed"     -> Departed <$> member
    "topic"        -> Just (TopicSet member (fromMaybe "" text))
    "noted"        -> Noted <$> text
    _              -> Nothing
  where
    member = Member <$> key <*> name
    other = Member <$> otherKey <*> otherName
    kind' = if kind == 1 then Tox.MessageAction else Tox.MessageNormal
    toxId' = fromIntegral <$> messageNumber
    -- Mark in-progress transfers as interrupted after a restart.
    file = (\s p d st -> Attachment s p d (cutOff (fileState' st)) fileId) <$> size <*> (located database <$> path) <*> done <*> state
    cutOff st = if st == Moving then Interrupted else st

-- | Queue the changes between the old and new client states. They will be
-- flushed by 'writing' or by the next database operation.
save :: Store -> Client -> Client -> IO ()
save = queue False

-- | Like 'save', but marks the changes as a draft so 'writing' waits until
-- typing pauses before flushing them.
saveDraft :: Store -> Client -> Client -> IO ()
saveDraft = queue True

queue :: Bool -> Store -> Client -> Client -> IO ()
queue draft (Store database (ProfileId i)) old new =
  unless (null todo) . atomically $ modifyTVar' (dbQueued database) (Seq.|> Queued i todo draft)
  where todo = changes old new

apply :: Database -> Placing -> Int64 -> Change -> IO ()
apply database placing i = \case
  ProfileChanged profile ->
    execute db "UPDATE profiles SET nickname = ?, status = ?, away = ?, avatar = ? WHERE id = ?"
      (profileNickname profile, profileStatus profile, fromEnum (profileAway profile), profileAvatar profile, i)
  IdsUsed used -> execute db "UPDATE profiles SET ids_used = ? WHERE id = ?" (used, i)
  AccountChanged account -> forM_ (accountRows account) $ \(name, value) ->
    execute db "INSERT OR REPLACE INTO account_settings (profile, name, value) VALUES (?, ?, ?)" (i, name, value)
  DeviceChanged device -> forM_ (deviceRows device) $ \case
    (name, Just value) -> execute db "INSERT OR REPLACE INTO device_settings (name, value) VALUES (?, ?)" (name, value)
    (name, Nothing)    -> execute db "DELETE FROM device_settings WHERE name = ?" (Only name)
  AvatarAdded hash png -> execute db "INSERT OR REPLACE INTO avatars (profile, hash, png) VALUES (?, ?, ?)" (i, hash, png)
  AvatarDropped hash -> execute db "DELETE FROM avatars WHERE profile = ? AND hash = ?" (i, hash)
  ContactChanged (ContactId key) wanted contact ->
    execute db
      "INSERT OR REPLACE INTO contacts (profile, key, name, unread, request_address, request_message,\
      \ status_message, wanted, muted, muted_until, avatar, send_pictures, hide_after_zero, nickname)\
      \ VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
      ( Only i
      :. ( key, contactName contact, contactUnread contact
        , fst <$> contactRequest contact, snd <$> contactRequest contact )
      :. ( contactStatusMessage contact, wanted, isJust (contactMute contact), mutedUntil (contactMute contact)
         , contactAvatar contact )
      :. (contactPictures contact, contactHideAfterZero contact, contactNickname contact) )
  -- Remove the contact, all of its messages, and any attached files. Forwarded
  -- files stay, because the other chat has the same path.
  ContactDeleted (ContactId key) -> do
    paths <- SQLite.query db
      "SELECT file_path FROM messages WHERE profile = ? AND contact = ? AND file_path IS NOT NULL\
      \ EXCEPT SELECT file_path FROM messages WHERE profile = ? AND contact <> ?" (i, key, i, key)
    mapM_ (deleteFile database . fromOnly) paths
    execute db "DELETE FROM messages WHERE profile = ? AND contact = ?" (i, key)
    execute db "DELETE FROM contacts WHERE profile = ? AND key = ?" (i, key)
  -- Append new messages at the end of the chat; update existing ones in place.
  MessageChanged (ContactId key) m ->
    execute db
      "INSERT INTO messages (profile, contact, place, mine, text, time, delivery,\
      \ file_size, file_path, file_done, file_state, call_video, call_duration, call_missed, parts, file_id,\
      \ kind, delivered_time, id) VALUES (?, ?, (SELECT COALESCE(MAX(place) + 1, 0) FROM messages\
      \ WHERE profile = ? AND contact = ?), ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)\
      \ ON CONFLICT (profile, id) DO UPDATE SET mine = excluded.mine,\
      \ text = excluded.text, time = excluded.time, delivery = excluded.delivery,\
      \ file_size = excluded.file_size, file_path = excluded.file_path, file_done = excluded.file_done,\
      \ file_state = excluded.file_state, call_video = excluded.call_video,\
      \ call_duration = excluded.call_duration, call_missed = excluded.call_missed, parts = excluded.parts,\
      \ file_id = excluded.file_id, kind = excluded.kind,\
      \ delivered_time = excluded.delivered_time"
      ( (i, key, i, key)
      :. ( messageMine m, messageText m, toMillis (messageTime m), deliveryName (messageDelivery m) )
      :. ( attachmentSize <$> messageFile m, stored . attachmentPath <$> messageFile m
         , attachmentDone <$> messageFile m, fileStateName . attachmentState <$> messageFile m )
      :. ( recordVideo <$> messageCall m, fmap toMillis' . recordDuration =<< messageCall m
         , recordMissed <$> messageCall m, messageParts m, attachmentId =<< messageFile m )
      :. ( if messageKind m == Tox.MessageAction then 1 else 0 :: Int
         , toMillis <$> messageDelivered m, idBytes (messageId m) ) )
  GroupChanged (GroupId chat) g -> do
    execute db
      "INSERT OR REPLACE INTO groups (profile, chat_id, name, phase, unread, saved, muted, muted_until,\
      \ mentions, topic, kind, pictures) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
      ( (i, chat, groupName g, phaseName (groupPhase g), groupUnread g)
      :. (groupSaved g, isJust (groupMute g), mutedUntil (groupMute g), groupMentions g, groupTopic g)
      :. (kindName (groupKind g), groupPictures g) )
    case groupRelayBot g of
      Just bot -> execute db "INSERT OR REPLACE INTO relay_bots (profile, chat_id, bot) VALUES (?, ?, ?)" (i, chat, bot)
      Nothing  -> execute db "DELETE FROM relay_bots WHERE profile = ? AND chat_id = ?" (i, chat)
  -- Remove the group with its files. The same file can also be in another group.
  GroupDeleted (GroupId chat) -> do
    paths <- SQLite.query db
      "SELECT file_path FROM group_entries WHERE profile = ? AND chat_id = ? AND file_path <> ''\
      \ EXCEPT SELECT file_path FROM group_entries WHERE (profile, chat_id) <> (?, ?)" (i, chat, i, chat)
    mapM_ (deleteFile database . fromOnly) paths
    execute db "DELETE FROM group_entries WHERE profile = ? AND chat_id = ?" (i, chat)
    execute db "DELETE FROM relay_bots WHERE profile = ? AND chat_id = ?" (i, chat)
    execute db "DELETE FROM groups WHERE profile = ? AND chat_id = ?" (i, chat)
  EntryChanged (GroupId chat) before (GroupEntry time happening eid) -> do
    let (what, member, kind, text, delivery, other) = case happening of
          Said who k t d _     -> ("said" :: Text, who, k, Just t, Just (deliveryName d), Nothing)
          SharedFile who _ _   -> ("shared file", who, Tox.MessageNormal, Nothing, Nothing, Nothing)
          PrivateFrom who k t  -> ("private from", Just who, k, Just t, Nothing, Nothing)
          PrivateTo who k t d  -> ("private to", Just who, k, Just t, Just (deliveryName d), Nothing)
          Moderated by whom m  -> ("moderated", by, Tox.MessageNormal, Just (moderationName m), Nothing, whom)
          Arrived who          -> ("arrived", Just who, Tox.MessageNormal, Nothing, Nothing, Nothing)
          Departed who         -> ("departed", Just who, Tox.MessageNormal, Nothing, Nothing, Nothing)
          TopicSet who t       -> ("topic", who, Tox.MessageNormal, Just t, Nothing, Nothing)
          Noted t              -> ("noted", Nothing, Tox.MessageNormal, Just t, Nothing, Nothing)
        (messageNumber, shared) = case happening of
          Said _ _ _ _ mid      -> (mid, Nothing)
          SharedFile _ file mid -> (mid, Just file)
          _                     -> (Nothing, Nothing)
        attachment = groupFileData =<< shared
    place <- entryPlace db i chat before time eid
    execute db
      "INSERT INTO group_entries (profile, chat_id, place, time, what, member_key, member_name,\
      \ kind, text, delivery, other_key, other_name, id, tox_id, file_id, file_info, file_size, file_path,\
      \ file_done, file_state) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)\
      \ ON CONFLICT (profile, id) DO UPDATE SET time = excluded.time,\
      \ what = excluded.what, member_key = excluded.member_key, member_name = excluded.member_name,\
      \ kind = excluded.kind, text = excluded.text, delivery = excluded.delivery,\
      \ other_key = excluded.other_key, other_name = excluded.other_name, tox_id = excluded.tox_id,\
      \ file_id = excluded.file_id, file_info = excluded.file_info, file_size = excluded.file_size,\
      \ file_path = excluded.file_path, file_done = excluded.file_done, file_state = excluded.file_state"
      ( (i, chat, place, toMillis time, what)
      :. ( memberKey <$> member, memberName <$> member
         , if kind == Tox.MessageAction then 1 else 0 :: Int, text, delivery )
      :. (memberKey <$> other, memberName <$> other, idBytes eid)
      :. (fromIntegral <$> messageNumber :: Maybe Int64, groupFileId <$> shared, Info.encode <$> (groupFileInfo =<< shared), attachmentSize <$> attachment)
      :. (stored . attachmentPath <$> attachment, attachmentDone <$> attachment, fileStateName . attachmentState <$> attachment) )
  InviteChanged (ContactId friend) (GroupId chat) invite ->
    execute db
      "INSERT OR REPLACE INTO invites (profile, friend, chat_id, name, data, answered, password, kind)\
      \ VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
      ( i, friend, chat, inviteName invite, inviteData invite, isJust (inviteAnswered invite), inviteAnswered invite
      , kindName (inviteKind invite) )
  InviteDeleted (ContactId friend) (GroupId chat) ->
    execute db "DELETE FROM invites WHERE profile = ? AND friend = ? AND chat_id = ?" (i, friend, chat)
  StagedChanged chat items -> do
    -- The keys of friends and groups can't be the same.
    let key = case chat of
          Client.FriendChat (ContactId friend) -> friend
          Client.GroupChat (GroupId group)     -> group
    execute db "DELETE FROM staged WHERE profile = ? AND contact = ?" (i, key)
    forM_ (zip [0 :: Int ..] items) $ \(place, item) ->
      execute db "INSERT INTO staged (profile, contact, place, path, name, size, file_id, latitude, longitude)\
                 \ VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)"
        ( (i, key, place)
        :. case item of
             StagedFile path name size fileId ->
               (Just (stored path), Just name, Just size, Just fileId, Nothing, Nothing)
             StagedPlace latitude longitude ->
               (Nothing, Nothing, Nothing, Nothing, Just latitude, Just longitude) )
  TextChanged texts (ContactId key) (Just text) ->
    execute db (SQLite.Query ("INSERT OR REPLACE INTO " <> tableOf texts <> " (profile, key, message) VALUES (?, ?, ?)"))
      (i, key, text)
  TextChanged texts (ContactId key) Nothing ->
    execute db (SQLite.Query ("DELETE FROM " <> tableOf texts <> " WHERE profile = ? AND key = ?")) (i, key)
  GroupDraftChanged (GroupId chat) (Just text) ->
    execute db "INSERT OR REPLACE INTO group_drafts (profile, chat_id, message) VALUES (?, ?, ?)" (i, chat, text)
  GroupDraftChanged (GroupId chat) Nothing ->
    execute db "DELETE FROM group_drafts WHERE profile = ? AND chat_id = ?" (i, chat)
  PairingChanged pairing -> execute db "UPDATE profiles SET pairing = ? WHERE id = ?" (pairing, i)
  DeviceNamed name -> execute db "UPDATE profiles SET device_name = ? WHERE id = ?" (name, i)
  EventAdded (Sync.EventId key) e bytes -> added db placing i key e bytes
  ReadMarked (Sync.ReadMark (Sync.GraphId graph) rank (Sync.EventId event)) ->
    execute db "INSERT OR REPLACE INTO read_marks (profile, graph, rank, event) VALUES (?, ?, ?, ?)" (i, graph, rank, event)
  where
    db = dbConnection database
    stored = makeRelative (dbFolder database)
    mutedUntil = \case
      Just (MutedUntil end) -> Just (toMillis end)
      _                     -> Nothing
    idBytes (MessageId bytes) = bytes
    tableOf = \case
      Requests -> "requests"
      Declined -> "declined"
      Drafts   -> "drafts"

-- | Find the position for a group entry. If it's already stored, we just reuse
-- the existing position. An entry with a new time moves. Other entries go behind
-- the given one. Without it (e.g. for old messages from synced group history),
-- they go behind the last entry that isn't newer. We shift later rows up.
entryPlace :: SQLite.Connection -> Int64 -> Text -> Maybe MessageId -> UTCTime -> MessageId -> IO Int64
entryPlace db i chat before time (MessageId eid) = SQLite.query db "SELECT place, time FROM group_entries WHERE profile = ? AND id = ?" (i, eid) >>= \case
  [(place, stored')] | stored' == toMillis time -> pure place
  existing -> do
    unless (null existing) $ execute db "DELETE FROM group_entries WHERE profile = ? AND id = ?" (i, eid)
    given <- maybe (pure []) (\(MessageId b) -> SQLite.query db "SELECT place FROM group_entries WHERE profile = ? AND id = ?" (i, b)) before
    found <- if null given
      then SQLite.query db "SELECT place FROM group_entries WHERE profile = ? AND chat_id = ? AND time <= ? ORDER BY place DESC LIMIT 1" (i, chat, toMillis time)
      else pure given
    let place = maybe 0 (\(Only p) -> p + 1) (listToMaybe found)
    -- Shift in two passes via negative values, because SQLite enforces the
    -- unique primary key on each row as it updates.
    execute db "UPDATE group_entries SET place = -place - 1 WHERE profile = ? AND chat_id = ? AND place >= ?" (i, chat, place)
    execute db "UPDATE group_entries SET place = -place WHERE profile = ? AND chat_id = ? AND place < 0" (i, chat)
    pure place

-- | Decode a saved user status. If it's out of range, default to 'Tox.Online'.
awayOf :: Int -> Tox.UserStatus
awayOf n = if n >= 0 && n <= fromEnum (maxBound :: Tox.UserStatus) then toEnum n else Tox.Online

toMillis :: UTCTime -> Integer
toMillis = toMillis' . utcTimeToPOSIXSeconds

fromMillis :: Integer -> UTCTime
fromMillis = posixSecondsToUTCTime . fromMillis'

toMillis' :: NominalDiffTime -> Integer
toMillis' = round . (* 1000)

fromMillis' :: Integer -> NominalDiffTime
fromMillis' = (/ 1000) . fromIntegral

-- | Settings loaded by name. Missing entries fall back to their defaults.
type Named = Map Text SQLite.SQLData

accountSettings :: Named -> AccountSettings
accountSettings named = AccountSettings
  { settingAutoAccept = maybe (settingAutoAccept defaults) fromIntegral (integerIn named "auto_accept")
  , settingTyping = maybe (settingTyping defaults) (/= 0) (integerIn named "typing")
  }
  where defaults = clientAccount initialClient

accountRows :: AccountSettings -> [(Text, SQLite.SQLData)]
accountRows account =
  [ ("auto_accept", integer (settingAutoAccept account))
  , ("typing", integer (fromEnum (settingTyping account)))
  ]

deviceSettings :: Named -> DeviceSettings
deviceSettings named = DeviceSettings
  { settingUdp = flag settingUdp "udp"
  , settingIpv6 = flag settingIpv6 "ipv6"
  , settingLan = flag settingLan "lan"
  , settingWhileClosed = case textIn named "while_closed" of
      Just "open" -> OnlyWhileOpen
      Just wake | Just app <- Text.stripPrefix "wake:" wake -> WakeThrough app
      Just _ -> StayOnline
      -- Before this setting, only stay_online said whether to stay online.
      Nothing -> if flag (const True) "stay_online" then StayOnline else OnlyWhileOpen
  , settingProxy = Tox.Proxy <$> (proxyKind =<< textIn named "proxy_type") <*> (Text.unpack <$> textIn named "proxy_host")
      <*> (fromIntegral <$> integerIn named "proxy_port")
  , settingToxcore = fromMaybe (settingToxcore (clientDevice initialClient)) $
      textIn named "toxcore" >>= \key -> find ((== key) . toxcoreKey) [minBound ..]
  , settingTextSize = maybe (settingTextSize (clientDevice initialClient)) fromIntegral (integerIn named "text_size")
  , settingNodes = fromMaybe "" (textIn named "nodes")
  , settingPreviews = flag settingPreviews "previews"
  }
  where flag field name = maybe (field (clientDevice initialClient)) (/= 0) (integerIn named name)

-- | Convert device settings to key-value rows, using 'Nothing' for unset fields
-- so their rows get deleted.
deviceRows :: DeviceSettings -> [(Text, Maybe SQLite.SQLData)]
deviceRows device =
  [ ("udp", flag settingUdp), ("ipv6", flag settingIpv6), ("lan", flag settingLan)
  , ("stay_online", Just (integer (fromEnum (settingWhileClosed device == StayOnline))))
  , ("while_closed", Just . SQLite.SQLText $ case settingWhileClosed device of
      StayOnline      -> "stay"
      WakeThrough app -> "wake:" <> app
      OnlyWhileOpen   -> "open")
  , ("proxy_type", SQLite.SQLText . proxyKindName . Tox.proxyType <$> proxy)
  , ("proxy_host", SQLite.SQLText . Text.pack . Tox.proxyHost <$> proxy)
  , ("proxy_port", integer . Tox.proxyPort <$> proxy)
  , ("toxcore", Just (SQLite.SQLText (toxcoreKey (settingToxcore device))))
  , ("text_size", Just (integer (settingTextSize device)))
  , ("nodes", if Text.null (settingNodes device) then Nothing else Just (SQLite.SQLText (settingNodes device)))
  , ("previews", flag settingPreviews)
  ]
  where
    flag field = Just (integer (fromEnum (field device)))
    proxy = settingProxy device

integer :: Integral a => a -> SQLite.SQLData
integer = SQLite.SQLInteger . fromIntegral

integerIn :: Named -> Text -> Maybe Integer
integerIn named name = case Map.lookup name named of
  Just (SQLite.SQLInteger n) -> Just (toInteger n)
  _                          -> Nothing

textIn :: Named -> Text -> Maybe Text
textIn named name = case Map.lookup name named of
  Just (SQLite.SQLText t) -> Just t
  _                       -> Nothing

toxcoreKey :: Toxcore -> Text
toxcoreKey = \case
  HsToxcore   -> "hs"
  CToxcore    -> "c"
  LeanToxcore -> "lean"

proxyKindName :: Tox.ProxyType -> Text
proxyKindName = \case
  Tox.HttpProxy    -> "http"
  Tox.Socks5Proxy  -> "socks5"
  Tox.GatewayProxy -> "gateway"

proxyKind :: Text -> Maybe Tox.ProxyType
proxyKind = \case
  "http"    -> Just Tox.HttpProxy
  "socks5"  -> Just Tox.Socks5Proxy
  "gateway" -> Just Tox.GatewayProxy
  _        -> Nothing

kindOf :: Text -> GroupKind
kindOf = \case
  "conference"       -> TextConference
  "audio conference" -> AudioConference
  _                  -> NgcGroup

phaseName :: GroupPhase -> Text
phaseName = \case
  Joining                     -> "in"
  InGroup                     -> "in"
  Refused Tox.JoinFailFull    -> "full"
  Refused Tox.JoinFailBadPassword -> "password"
  Refused Tox.JoinFailUnknown -> "refused"
  Gone                        -> "gone"
  Kicked                      -> "kicked"

-- | Decode a saved group phase. Groups we were in start out as 'Joining' again
-- after a restart.
phaseOf :: Text -> GroupPhase
phaseOf = \case
  "full"     -> Refused Tox.JoinFailFull
  "password" -> Refused Tox.JoinFailBadPassword
  "refused"  -> Refused Tox.JoinFailUnknown
  "gone"     -> Gone
  "kicked"   -> Kicked
  _          -> Joining

moderationName :: Tox.Moderation -> Text
moderationName = \case
  Tox.ModKick      -> "kick"
  Tox.ModObserver  -> "observer"
  Tox.ModUser      -> "user"
  Tox.ModModerator -> "moderator"

moderationOf :: Text -> Maybe Tox.Moderation
moderationOf = \case
  "kick"      -> Just Tox.ModKick
  "observer"  -> Just Tox.ModObserver
  "user"      -> Just Tox.ModUser
  "moderator" -> Just Tox.ModModerator
  _           -> Nothing

deliveryName :: Delivery -> Text
deliveryName delivery = case delivery of
  Pending    -> "pending"
  Sent       -> "sent"
  Delivered  -> "delivered"
  Failed why -> "failed:" <> why

fileStateName :: FileState -> Text
fileStateName state = case state of
  Waiting     -> "waiting"
  Moving      -> "moving"
  Complete    -> "complete"
  Interrupted -> "interrupted"
  Cancelled   -> "cancelled"

fileState' :: Text -> FileState
fileState' name = case name of
  "waiting"     -> Waiting
  "moving"      -> Moving
  "complete"    -> Complete
  "interrupted" -> Interrupted
  -- Includes the legacy "stopped" state.
  _             -> Cancelled

delivery' :: Text -> Delivery
delivery' name = case name of
  "sent"      -> Sent
  "delivered" -> Delivered
  _ | Just why <- Text.stripPrefix "failed:" name -> Failed why
    | otherwise -> Pending

-- | Prepared statements reused by 'placed' and 'added' across a batch of
-- events.
data Placing = Placing
  { placingEvent    :: SQLite.Statement
  , placingParent   :: SQLite.Statement
  , placingLatest   :: SQLite.Statement
  , placingColumns  :: SQLite.Statement
  , placingChildren :: SQLite.Statement
    -- ^ Quick check for whether any child needs its display time raised before
    -- running 'placingRaise'.
  , placingRaise    :: SQLite.Statement
  }

withPlacing :: SQLite.Connection -> (Placing -> IO a) -> IO a
withPlacing db f =
  SQLite.withStatement db
    "INSERT OR IGNORE INTO sync_events (profile, id, rank, bytes, graph, kind, time, effective, refers)\
    \ VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)" $ \event ->
  SQLite.withStatement db "INSERT OR IGNORE INTO sync_parents (profile, child, parent) VALUES (?, ?, ?)" $ \parent ->
  SQLite.withStatement db
    "SELECT max(p.effective) FROM sync_parents c CROSS JOIN sync_events p ON p.profile = c.profile AND p.id = c.parent\
    \ WHERE c.profile = ? AND c.child = ? AND p.graph = ? AND (p.rank < ? OR (p.rank = ? AND p.id < ?))" $ \latest ->
  SQLite.withStatement db
    "UPDATE sync_events SET graph = ?, kind = ?, time = ?, refers = ?, effective = ? WHERE profile = ? AND id = ?" $ \columns ->
  SQLite.withStatement db
    "SELECT 1 FROM sync_parents c INDEXED BY sync_parents_by_parent\
    \ CROSS JOIN sync_events e ON e.profile = c.profile AND e.id = c.child\
    \ WHERE c.profile = :profile AND c.parent = :id AND e.graph = :graph AND e.effective < :effective\
    \ AND (e.rank > :rank OR (e.rank = :rank AND e.id > :id)) LIMIT 1" $ \children ->
  SQLite.withStatement db
    "WITH RECURSIVE below (id, rank) AS (\
    \ SELECT c.child, e.rank FROM sync_parents c INDEXED BY sync_parents_by_parent\
    \ CROSS JOIN sync_events e ON e.profile = c.profile AND e.id = c.child\
    \ WHERE c.profile = :profile AND c.parent = :id AND e.graph = :graph AND e.effective < :effective\
    \ AND (e.rank > :rank OR (e.rank = :rank AND e.id > :id))\
    \ UNION\
    \ SELECT c.child, e.rank FROM below CROSS JOIN sync_parents c INDEXED BY sync_parents_by_parent\
    \ ON c.profile = :profile AND c.parent = below.id\
    \ CROSS JOIN sync_events e ON e.profile = c.profile AND e.id = c.child\
    \ WHERE e.graph = :graph AND e.effective < :effective\
    \ AND (e.rank > below.rank OR (e.rank = below.rank AND e.id > below.id)))\
    \ UPDATE sync_events SET effective = :effective WHERE profile = :profile AND id IN (SELECT id FROM below)" $ \raise ->
  f (Placing event parent latest columns children raise)

-- | Run a prepared statement with bound parameters and return all rows.
stepped :: (SQLite.ToRow p, SQLite.FromRow r) => SQLite.Statement -> p -> IO [r]
stepped statement params = SQLite.withBind statement params (allRows statement)

steppedNamed :: SQLite.FromRow r => SQLite.Statement -> [SQLite.NamedParam] -> IO [r]
steppedNamed statement params =
  (SQLite.bindNamed statement params >> allRows statement) `finally` SQLite.reset statement

allRows :: SQLite.FromRow r => SQLite.Statement -> IO [r]
allRows statement = SQLite.nextRow statement >>= maybe (pure []) (\r -> (r :) <$> allRows statement)

ran :: SQLite.ToRow p => SQLite.Statement -> p -> IO ()
ran statement params = void (stepped statement params :: IO [[SQLite.SQLData]])

-- | Fill in the metadata columns and parent links for an existing row in
-- @sync_events@. This also sets the effective display time to the maximum of
-- the event timestamp and the display times of its parents in the same graph.
-- Only parents that sort before the event by rank and ID count (same as
-- 'Sync.displayOrder'). If any descendants are already stored with an earlier
-- display time, we raise them to match.
placed :: Placing -> Int64 -> BS.ByteString -> Sync.Event -> IO ()
placed placing i key e = placing' placing i key e $ \effective ->
  True <$ ran (placingColumns placing) (graph, Sync.contentTag (Sync.eventContent e), Sync.timeMillis (Sync.eventTime e), refers, effective, i, key)
  where
    Sync.GraphId graph = Sync.eventGraph e
    refers = (\(Sync.EventId r) -> r) <$> Sync.refersTo (Sync.eventContent e)

-- | Insert a new event into @sync_events@ with its metadata columns and parent
-- links populated, just like 'placed'. Duplicate events are ignored.
added :: SQLite.Connection -> Placing -> Int64 -> BS.ByteString -> Sync.Event -> BS.ByteString -> IO ()
added db placing i key e bytes = placing' placing i key e $ \effective -> do
  ran (placingEvent placing)
    (i, key, Sync.eventRank e, bytes, graph, Sync.contentTag (Sync.eventContent e), Sync.timeMillis (Sync.eventTime e), effective, refers)
  (> 0) <$> SQLite.changes db
  where
    Sync.GraphId graph = Sync.eventGraph e
    refers = (\(Sync.EventId r) -> r) <$> Sync.refersTo (Sync.eventContent e)

-- | Shared helper for 'placed' and 'added'. We record the parents of the event
-- and compute its effective display time, then run the write callback. If it
-- returns 'True' (a row was inserted or updated), we also raise any descendants
-- with an earlier display time.
placing' :: Placing -> Int64 -> BS.ByteString -> Sync.Event -> (Int64 -> IO Bool) -> IO ()
placing' placing i key e write = do
  forM_ (Sync.eventParents e) $ \(Sync.EventId parent) -> ran (placingParent placing) (i, key, parent)
  latest <- stepped (placingLatest placing) (i, key, graph, rank, rank, key)
  let effective = maximum (Sync.timeMillis (Sync.eventTime e) : [t | Only (Just t) <- latest])
  new <- write effective
  let named = [":profile" SQLite.:= i, ":id" SQLite.:= key, ":rank" SQLite.:= rank, ":graph" SQLite.:= graph, ":effective" SQLite.:= effective]
  children <- if new then steppedNamed (placingChildren placing) named else pure ([] :: [Only Int])
  unless (null children) $ void (steppedNamed (placingRaise placing) named :: IO [[SQLite.SQLData]])
  where
    Sync.GraphId graph = Sync.eventGraph e
    rank = Sync.eventRank e

-- | Backfill metadata for sync events stored before 'placed' existed, one batch
-- at a time so writes can interleave. Returns the number of events processed.
fill :: Database -> IO Int
fill database = readTVarIO (dbFilled database) >>= \case
  True -> pure 0
  False -> go 0
  where
    go done = changing database (\db -> fillSome db 1000 1) >>= \case
      0 -> done <$ atomically (writeTVar (dbFilled database) True)
      n -> go (done + n)

-- | Backfill sync events in batches (taking the batch size, then the maximum
-- number of batches). Each batch runs in its own transaction. Events are
-- processed lowest rank first so parents usually come before their children.
-- Returns the total number of rows processed.
fillSome :: SQLite.Connection -> Int -> Int -> IO Int
fillSome db size = go 0
  where
    go done 0 = pure done
    go done batches = do
      n <- withTransaction db $ withPlacing db $ \placing -> do
        -- Process one profile at a time so SQLite can use sync_events_by_graph.
        waiting <- query db
          "SELECT profile, id, bytes FROM sync_events\
          \ WHERE profile = (SELECT profile FROM sync_events WHERE graph IS NULL LIMIT 1) AND graph IS NULL\
          \ ORDER BY rank, id LIMIT ?" (Only size)
        forM_ waiting $ \(i, key, bytes) -> case Sync.decodeEvent bytes of
          Right e -> placed placing i key e
          -- Failed to decode; mark it with an empty graph so we don't keep
          -- retrying it.
          Left _ -> execute db "UPDATE sync_events SET graph = x'' WHERE profile = ? AND id = ?" (i :: Int64, key :: BS.ByteString)
        pure (length waiting)
      if n == 0 then pure done else go (done + n) (batches - 1 :: Int)

-- | Queue a sync event read for the home or a linked device. 'reading' will
-- load the events and pass the encoded reply packets to the callback.
asking :: Store -> ContactId -> Session.Reading -> ([BS.ByteString] -> IO ()) -> IO ()
asking (Store database (ProfileId i)) peer r answer =
  atomically (writeTQueue (dbReads database) (ForPeer (Asked i peer r answer)))

-- | Queue a page read for a linked conversation (for 'Client.ReadPage' or
-- 'Client.ReadThread').
paging :: Store -> Sync.GraphId -> Maybe Key -> Int -> (Client.Event -> IO ()) -> IO ()
paging (Store database (ProfileId i)) g before n to =
  atomically (writeTQueue (dbReads database) (ForPage (Paged i g before n to)))

-- | Queue a fold of the account graph for a linked profile (for
-- 'Client.ReadAccount').
folding :: Store -> Sync.GraphId -> (Client.Event -> IO ()) -> IO ()
folding (Store database (ProfileId i)) g to =
  atomically (writeTQueue (dbReads database) (ForFold (Folded i g to)))

-- | Queue a read of the group messages that a member asks for (for
-- 'Client.ReadHistory').
recounting :: Store -> GroupId -> Text -> History.Range -> (Client.Command -> IO ()) -> IO ()
recounting (Store database (ProfileId i)) gid member range to =
  atomically (writeTQueue (dbReads database) (ForMember (Recounted i gid member range to)))

-- | Queue a search for a group file (for 'Client.FindGroupFile').
finding :: Store -> GroupId -> Text -> BS.ByteString -> (Client.Command -> IO ()) -> IO ()
finding (Store database (ProfileId i)) gid member fid to =
  atomically (writeTQueue (dbReads database) (ForFile (Sought i gid member fid to)))

-- | Background loop that serves queued read requests in batches as they arrive.
-- Each batch is wrapped in the given timing callback. It also backfills any
-- older sync events on start-up and before each batch. SQLite errors are passed
-- to the log callback, and the loop keeps running.
reading :: (Text -> IO ()) -> (IO () -> IO ()) -> Database -> IO ()
reading complain timed database = filled >> forever (do
  first <- atomically (readTQueue (dbReads database))
  rest <- atomically (flushTQueue (dbReads database))
  filled
  try (timed (answerReads database (first : rest))) >>= \case
    Right ()                      -> pure ()
    Left (err :: SQLite.SQLError) -> complain ("Database read failed: " <> Text.pack (displayException err)))
  where
    filled = do
      t0 <- getCurrentTime
      n <- fill database
      t1 <- getCurrentTime
      when (n > 0) $ complain ("Filled in " <> Text.pack (show n) <> " sync events in "
        <> Text.pack (show (diffUTCTime t1 t0)))

-- | Serve a batch of read requests. Each kind stays in arrival order. Peer
-- requests must be answered in order because a later reply can mark the end of
-- an earlier one. Queued 'Sync.Want' requests for the same peer share queries,
-- while each 'Sync.History' or page request runs as a single query.
answerReads :: Database -> [Request] -> IO ()
answerReads database requests = do
  answerPeers database [a | ForPeer a <- requests]
  forM_ [p | ForPage p <- requests] $ \p -> paged database p >>= pagedTo p
  forM_ [f | ForFold f <- requests] $ \f -> folded database f >>= foldedTo f
  forM_ [r | ForMember r <- requests] $ \r -> recounted database r >>= recountedTo r
  forM_ [f | ForFile f <- requests] $ \f -> sought database f >>= mapM_ (soughtTo f)

answerPeers :: Database -> [Asked] -> IO ()
answerPeers database asked = do
  found <- fmap Map.fromList . forM (nub (map peerOf wants)) $ \peer@(profile, _) ->
    (,) peer <$> eventsById database profile
      (Set.toList (Set.fromList [i | a@Asked { askedReading = Session.ReadEvents is } <- wants, peerOf a == peer, i <- is]))
  forM_ asked $ \a -> case askedReading a of
    Session.ReadEvents is -> answered a (Session.eventsAnswer is (Map.findWithDefault Map.empty (peerOf a) found))
    Session.ReadHistory g before limit -> do
      walk <- walked database (askedProfile a) before limit
      answered a (Session.historyAnswer g before limit walk)
  where
    wants = [a | a@Asked { askedReading = Session.ReadEvents _ } <- asked]
    peerOf a = (askedProfile a, askedPeer a)
    answered a messages =
      let packets = concatMap (Frame.frames . Sync.encodeMessage) messages
      in unless (null packets) (askedAnswer a packets)

-- | Serve all currently queued read requests synchronously (without the
-- 'reading' thread).
readsWaiting :: Database -> IO ()
readsWaiting database = fill database >> atomically (flushTQueue (dbReads database)) >>= answerReads database

-- | Return the number of SQL queries run for queued reads so far.
readQueries :: Database -> IO Int
readQueries = readIORef . dbQueries

queried :: Database -> IO ()
queried database = atomicModifyIORef' (dbQueries database) (\n -> (n + 1, ()))

-- | Fetch the raw bytes of the given events, up to 1000 IDs per query.
eventsById :: Database -> Int64 -> [Sync.EventId] -> IO (Map Sync.EventId BS.ByteString)
eventsById database i ids = fmap Map.unions . forM (chunks ids) $ \chunk -> using database $ \db -> do
  queried database
  rows <- query db
    (SQLite.Query ("SELECT id, bytes FROM sync_events WHERE profile = ? AND id IN (" <> Text.intercalate ", " ("?" <$ chunk) <> ")"))
    (SQLite.SQLInteger i : [SQLite.SQLBlob k | Sync.EventId k <- chunk])
  pure (Map.fromList [(Sync.EventId k, bytes) | (k, bytes) <- rows])
  where
    chunks [] = []
    chunks xs = let (a, b) = splitAt 1000 xs in a : chunks b

-- | Fetch the starting events for a 'Sync.History' request and up to the given
-- limit of their ancestors in a single query, together with the known parents
-- of each event. The recursive walk picks ancestors newest first by rank and ID
-- (same order as 'Sync.ancestors').
walked :: Database -> Int64 -> [Sync.EventId] -> Int -> IO (Map Sync.EventId Session.Walked)
walked database i before limit = using database $ \db -> do
  queried database
  rows <- SQLite.queryNamed db (SQLite.Query q) $
    [":profile" SQLite.:= i, ":limit" SQLite.:= limit]
    ++ [name n SQLite.:= k | (n, Sync.EventId k) <- zip [0 :: Int ..] before]
  pure $ Map.fromListWith (\new old -> old { Session.walkedParents = Session.walkedParents new ++ Session.walkedParents old })
    [ (Sync.EventId k, Session.Walked (fromIntegral (rank :: Int64)) (Sync.GraphId graph) bytes
        [(Sync.EventId p, fromIntegral r) | Just p <- [parent], Just (r :: Int64) <- [parentRank]])
    | (k, rank, graph, bytes, parent, parentRank) <- rows ]
  where
    name n = ":asked" <> Text.pack (show n)
    asked = Text.intercalate ", " [name n | n <- [0 .. length before - 1]]
    q = "WITH RECURSIVE up (id, rank) AS (\
        \ SELECT c.parent, p.rank FROM sync_parents c CROSS JOIN sync_events p ON p.profile = c.profile AND p.id = c.parent\
        \ WHERE c.profile = :profile AND c.child IN (" <> asked <> ")\
        \ UNION\
        \ SELECT c.parent, p.rank FROM up CROSS JOIN sync_parents c ON c.profile = :profile AND c.child = up.id\
        \ CROSS JOIN sync_events p ON p.profile = c.profile AND p.id = c.parent\
        \ ORDER BY 2 DESC, 1 DESC LIMIT :limit)\
        \ SELECT w.id, w.rank, w.graph, w.bytes, c.parent, p.rank\
        \ FROM (SELECT id FROM up UNION SELECT id FROM sync_events WHERE profile = :profile AND id IN (" <> asked <> ")) s\
        \ CROSS JOIN sync_events w ON w.profile = :profile AND w.id = s.id\
        \ LEFT JOIN sync_parents c ON c.profile = :profile AND c.child = w.id\
        \ LEFT JOIN sync_events p ON p.profile = :profile AND p.id = c.parent"

-- | Fold the account graph in rank-ordered batches. We release the lock between
-- batches so writes can interleave. Any out-of-order event arriving during the
-- fold will trigger another fold.
folded :: Database -> Folded -> IO Client.Event
folded database f = Client.AccountRead <$> foldedIn database (foldedProfile f) (foldedGraph f)

foldedIn :: Database -> Int64 -> Sync.GraphId -> IO Account.AccountState
foldedIn database i g = folding' (\from -> using database (\db -> queried database >> accountBatch db i g from))

-- | Fold account events batch by batch. Each step continues after the last
-- event of the previous batch until a short batch is returned.
folding' :: (Maybe (Int64, BS.ByteString) -> IO [(Int64, BS.ByteString, BS.ByteString)]) -> IO Account.AccountState
folding' batch = go Account.emptyAccount Nothing
  where
    go state from = do
      rows <- batch from
      let state' = foldl' (\s (_, i, bytes) -> either (const s) (\e -> Account.applyEvent (Sync.EventId i) (Sync.eventContent e) s) (Sync.decodeEvent bytes)) state rows
      case reverse rows of
        (rank, i, _) : _ | length rows == foldBatch -> go state' (Just (rank, i))
        _ -> pure state'

-- | Fetch the next batch of account graph events ordered by rank and ID. If a
-- starting event is given, we only return events after it.
accountBatch :: SQLite.Connection -> Int64 -> Sync.GraphId -> Maybe (Int64, BS.ByteString) -> IO [(Int64, BS.ByteString, BS.ByteString)]
accountBatch db i (Sync.GraphId graph) from = SQLite.queryNamed db (SQLite.Query q) $
  [":profile" SQLite.:= i, ":graph" SQLite.:= graph, ":limit" SQLite.:= foldBatch]
  ++ concat [[":rank" SQLite.:= rank, ":id" SQLite.:= key] | Just (rank, key) <- [from]]
  where
    q = "SELECT rank, id, bytes FROM sync_events WHERE profile = :profile AND graph = :graph"
      <> maybe "" (const " AND (rank, id) > (:rank, :id)") from
      <> " ORDER BY rank, id LIMIT :limit"

-- | Number of account graph rows fetched per batch when folding.
foldBatch :: Int
foldBatch = 1000

-- | Read the newest group messages in the time range of a request, and answer
-- the member with them. We skip messages from before the member first joined
-- (matching other clients). There is no join entry for members that were here
-- before us.
recounted :: Database -> Recounted -> IO Client.Command
recounted database r = using database $ \db -> do
  queried database
  let group = [":profile" SQLite.:= recountedProfile r, ":chat" SQLite.:= chat]
      involved = " (member_key = :member OR other_key = :member) "
      place q values = listToMaybe . map fromOnly <$> SQLite.queryNamed db
        ("SELECT place FROM group_entries WHERE profile = :profile AND chat_id = :chat AND " <> q) (group ++ values) :: IO (Maybe Int64)
  -- Stop at the first entry that's older than the range.
  start <- maybe 0 (+ 1) <$> place "time < :oldest ORDER BY place DESC LIMIT 1" [":oldest" SQLite.:= millis (History.oldest range)]
  joined <- place (involved <> "AND place >= :start ORDER BY place LIMIT 1") [":member" SQLite.:= member, ":start" SQLite.:= start] >>= \case
    Nothing -> pure Nothing
    Just first -> do
      known <- place (involved <> "AND place < :first LIMIT 1") [":member" SQLite.:= member, ":first" SQLite.:= first]
      if isJust known then pure Nothing else place "place = :first AND what = 'arrived'" [":first" SQLite.:= first]
  rows <- SQLite.queryNamed db
    ("SELECT " <> entryColumns <> " FROM group_entries WHERE profile = :profile AND chat_id = :chat AND place >= :start\
     \ AND time < :newest AND tox_id IS NOT NULL ORDER BY place DESC LIMIT :limit")
    (group ++ [":start" SQLite.:= fromMaybe start joined, ":newest" SQLite.:= millis (History.newest range + 1), ":limit" SQLite.:= Client.historyPage])
  pure . Client.AnswerHistory gid member range $ mapMaybe (Client.asRecalled . snd <=< entryOf database) rows
  where
    gid@(GroupId chat) = recountedGroup r
    member = recountedMember r
    range = recountedRange r
    millis seconds = 1000 * fromIntegral (min seconds 0xffffffffff) :: Int64

-- | Look for a complete file by its ID. A member can only ask for the files of
-- its group.
sought :: Database -> Sought -> IO (Maybe Client.Command)
sought database f = do
  let gid@(GroupId chat) = soughtGroup f
  rows <- using database $ \db -> queried database >> SQLite.query db
    "SELECT file_info, file_path FROM group_entries INDEXED BY group_entries_by_file\
    \ WHERE profile = ? AND file_id = ? AND chat_id = ? AND file_state = 'complete' LIMIT 1" (soughtProfile f, soughtFile f, chat)
  case [(inf, located database path) | (Just info, Just path) <- rows, Just inf <- [Info.decode info]] of
    [(inf, path)] -> doesFileExist path >>= \there -> pure (if there then Just (Client.ServeGroupFile gid (soughtMember f) inf path) else Nothing)
    _             -> pure Nothing

-- | Read a page of a linked conversation, newest first. We fetch one extra row
-- to tell whether we've reached the beginning of the graph.
paged :: Database -> Paged -> IO Client.Event
paged database p = using database $ \db -> do
  queried database
  rows <- SQLite.queryNamed db (SQLite.Query q) $
    [":profile" SQLite.:= pagedProfile p, ":graph" SQLite.:= graph, ":limit" SQLite.:= (pagedSize p + 1)]
    ++ concat [[":rank" SQLite.:= rank, ":effective" SQLite.:= Sync.timeMillis effective, ":id" SQLite.:= key] | Just (rank, effective, Sync.EventId key) <- [pagedBefore p]]
  pure (Client.EventsPaged (pagedGraph p) (length rows <= pagedSize p) (take (pagedSize p) rows))
  where
    Sync.GraphId graph = pagedGraph p
    -- Force the rank index so SQLite can stop after one page. Without a
    -- pagedBefore key, SQLite would otherwise pick sync_events_by_time and sort
    -- the whole graph.
    q = "SELECT effective, bytes FROM sync_events INDEXED BY sync_events_by_graph WHERE profile = :profile AND graph = :graph"
      <> maybe "" (const " AND (rank, effective, id) < (:rank, :effective, :id)") (pagedBefore p)
      <> " ORDER BY rank DESC, effective DESC, id DESC LIMIT :limit"
