{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
module HTox.StoreSpec (spec) where

import           Control.Concurrent      (forkIO, killThread, newChan, readChan,
                                          threadDelay, writeChan)
import           Control.Exception       (bracket, bracket_)
import           Control.Monad           (foldM, foldM_, forM_, unless, void,
                                          (<=<))
import qualified Crypto.Saltine.Class    as Sodium
import qualified Data.Binary             as Binary
import qualified Data.ByteString         as BS
import qualified Data.ByteString.Base16  as Base16
import qualified Data.ByteString.Lazy    as LBS
import           Data.IORef              (newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict         as Map
import           Data.Maybe              (listToMaybe)
import qualified Data.Set                as Set
import qualified Data.Text               as Text
import qualified Data.Text.Encoding      as Text
import           Data.Time.Clock.POSIX   (utcTimeToPOSIXSeconds)
import qualified Database.SQLite.Simple  as SQLite
import           System.Directory        (createDirectory, doesFileExist,
                                          getTemporaryDirectory, listDirectory,
                                          removePathForcibly)
import           System.FilePath         ((</>))
import           System.Posix.Files      (fileMode, getFileStatus, groupModes,
                                          intersectFileModes, nullFileMode,
                                          otherModes, unionFileModes)
import           System.Timeout          (timeout)
import           Test.Hspec
import           Test.QuickCheck         (arbitrary, generate, resize, suchThat)

import           Tox.Client              (avatarPng, initialClient, ownAvatar)
import qualified Tox.Client.Home         as Home
import qualified Tox.Client.Linked       as Linked
import qualified Tox.Client.Toxcore      as Tox
import           Tox.Client.Types        (Ids (..), MessageId (..))
import qualified Tox.Client.Update       as Client
import qualified Tox.Crypto.Core.KeyPair as KeyPair
import qualified Tox.Persistence         as P
import qualified Tox.Persistence.Groups  as PG
import qualified Tox.Share.History       as History
import qualified Tox.Share.Info          as Info
import qualified Tox.Sync.Id             as Sync
import qualified Tox.Sync.Store          as Sync

import           HTox.Model
import           HTox.Sample
import           HTox.Store              hiding (held)
import qualified HTox.WebPush            as WebPush

-- | Open an in-memory store and save each event in order.
saved :: [Event] -> IO Store
saved events = open Nothing ":memory:" >>= \database -> savedIn database events

registered :: Registration
registered = Registration "io.heckel.ntfy" "token" keys (Just "https://ntfy.example/up1") (at 3 9 0)
  (Set.fromList [Sync.PublicKey (BS.replicate 32 5), Sync.PublicKey (BS.replicate 32 6)])
  where
    keys = WebPush.Keys (BS.replicate 32 1) (BS.replicate 65 4) (BS.replicate 16 2)

savedIn :: Database -> [Event] -> IO Store
savedIn database events = do
  store <- profileStore database <$> activeProfile database
  foldM_ (\old event -> let new = fst (update event old) in new <$ save store (modelClient old) (modelClient new))
    initial events
  pure store

entriesIn :: Model -> [GroupEntry]
entriesIn = maybe [] groupEntries . Map.lookup team . clientGroups . modelClient

-- | Join a group and download these files from Dana.
downloaded :: GroupId -> [FilePath] -> [Event]
downloaded gid paths =
  [ ClientEvent (Client.Invited alice gid NgcGroup "Group" "invite"), AnswerInvite alice gid True
  , ClientEvent (Client.MemberJoined gid (at 3 9 0) dana), ClientEvent (Client.GroupConnected gid (at 3 9 0)) ]
  ++ concat
    [ map ClientEvent
        [ Client.GroupFileShared gid (at 3 9 1) (memberKey dana) 1 fid, Client.GroupFileLearned gid fid inf
        , Client.DownloadGroupFile gid fid, Client.GroupFileMoved gid fid path 2 0, Client.GroupFileEnded gid fid True ]
    | (n, path) <- zip [1 ..] paths, let inf = Info.Info "note.txt" 2 2 (BS.replicate 20 n), let fid = Info.hash inf ]

-- | Load all entries before the ones that we have.
wholeGroup :: Store -> [GroupEntry] -> IO [GroupEntry]
wholeGroup store entries = case entries of
  [] -> pure []
  oldest : _ -> older store (Client.GroupChat team) (entryId oldest) >>= \case
    Client.EarlierEntries _ page -> (<> entries) <$> wholeGroup store page
    _                            -> pure []

-- | Downgrade the schema to version 14.
withoutUsed :: [SQLite.Query]
withoutUsed = ["DROP TABLE read_marks", "DROP INDEX messages_used", "DROP INDEX group_entries_used", "DROP INDEX group_entries_by_file"]

-- | Downgrade the schema to version 3, where settings were stored in columns
-- and a single device row.
asBeforeSettings :: SQLite.Connection -> IO ()
asBeforeSettings db = mapM_ (SQLite.execute_ db) $
  withoutUsed ++
  [ "ALTER TABLE groups ADD COLUMN draft TEXT"
  , "DROP TABLE group_drafts"
  , "DROP INDEX group_entries_by_tox_id"
  , "ALTER TABLE contacts DROP COLUMN nickname"
  , "ALTER TABLE profiles DROP COLUMN device_name"
  , "DROP INDEX sync_events_by_time", "DROP INDEX sync_events_by_refers", "DROP INDEX sync_events_by_graph"
  , "DROP TABLE sync_parents" ]
  ++ [ "ALTER TABLE sync_events DROP COLUMN " <> column | column <- ["graph", "kind", "time", "effective", "refers"] ]
  ++
  [ "ALTER TABLE contacts DROP COLUMN hide_after_zero"
  , "ALTER TABLE messages ADD COLUMN raw BLOB"
  , "DROP INDEX messages_calls"
  , "ALTER TABLE groups DROP COLUMN pictures"
  , "ALTER TABLE profiles ADD COLUMN auto_accept INTEGER NOT NULL DEFAULT 0"
  , "ALTER TABLE profiles ADD COLUMN formats_off TEXT NOT NULL DEFAULT ''"
  , "UPDATE profiles SET auto_accept = ifnull((" <> setting "auto_accept" <> "), 4194304)"
  , "DROP TABLE account_settings" ]
  ++ [ "ALTER TABLE device ADD COLUMN " <> column <> " " <> kind | (column, kind) <- deviceColumns ]
  ++ [ "UPDATE device SET " <> column <> " = (SELECT value FROM device_settings WHERE name = '" <> column <> "')"
     | (column, _) <- deviceColumns ]
  ++ [ "DROP TABLE device_settings", "ALTER TABLE device RENAME TO device_settings", "PRAGMA user_version = 3" ]
  where
    setting name = "SELECT value FROM account_settings WHERE profile = profiles.id AND name = '" <> name <> "'"
    deviceColumns =
      [ ("udp", "INTEGER"), ("ipv6", "INTEGER"), ("lan", "INTEGER"), ("stay_online", "INTEGER")
      , ("proxy_type", "TEXT"), ("proxy_host", "TEXT"), ("proxy_port", "INTEGER") ]

spec :: Spec
spec = do
  it "stores the profile, friends, requests, and chats" $ do
    model <- load =<< saved history
    let client = modelClient sample
        pid = clientProfileId (modelClient model)
        -- The store generates a fresh ID seed for the profile.
        seed = idsSeed (clientIds (modelClient model))
    BS.length seed `shouldBe` 32
    model `shouldBe` sample
      { modelClient = client
          { clientProfile = (clientProfile client) { profileToxId = "" }
          , clientProfileId = pid
          , clientIds = (clientIds client) { idsSeed = seed }
          , clientConnection = Offline
          , clientContacts = (\c -> c { contactOnline = False }) <$> clientContacts client
          }
      , modelProfiles = [Account pid "Tox User" ""]
      , modelJump = modelJump initial
      }

  it "stores pending outgoing and rejected friend requests" $ do
    let address = toxId (Text.replicate 8 "0123ABCD") "DEADBEEF"
        events = history ++ [Open AddScreen, AddressChanged address, AddFriend, ClientEvent (Client.RejectRequest carol)]
    model <- load =<< saved events
    contactRequest <$> Map.lookup (ContactId (Text.take 64 address)) (clientContacts (modelClient model))
      `shouldBe` Just (Just (address, "Hey, I'm Tox User, come chat with me on Tox!"))
    Map.keys (clientDeclined (modelClient model)) `shouldBe` [carol]

  it "stores status messages, mutes, and retained chats of deleted contacts" $ do
    let events = history ++
          [ ClientEvent (Client.FriendStatusMessage alice "Busy day"), ClientEvent (Client.MuteChat alice (Just (at 9 0 0)))
          , Open (Chat bob), DraftChanged "hi" (at 1 0 0), Send (at 3 9 0), ClientEvent (Client.DeleteContact bob True) ]
    model <- load =<< saved events
    (contactStatusMessage <$> Map.lookup alice (clientContacts (modelClient model))) `shouldBe` Just "Busy day"
    (contactMute <$> Map.lookup alice (clientContacts (modelClient model))) `shouldBe` Just (Just (MutedUntil (at 9 0 0)))
    map messageText . contactMessages <$> Map.lookup bob (clientFormer (modelClient model)) `shouldBe` Just ["hi"]
    gone <- load =<< saved (events ++ [ClientEvent (Client.DeleteContact alice False)])
    Map.member alice (clientContacts (modelClient gone)) || Map.member alice (clientFormer (modelClient gone)) `shouldBe` False

  it "keeps the files of a deleted chat that the user forwarded" $ do
    paths <- (\folder -> map (folder </>) ["htox-own.txt", "htox-forwarded.txt"]) <$> getTemporaryDirectory
    let sent = history ++ Open (Chat alice)
          : [attach (Client.FriendChat alice) (StagedFile path "note.txt" 2 "id") | path <- paths] ++ [Send (at 3 9 0)]
        model = applying sent initial
        newest = last (maybe [] contactMessages (Map.lookup alice (clientContacts (modelClient model))))
        copies = Client.forwarding (modelClient model) (Client.FriendChat alice) [messageId newest]
    mapM_ (`writeFile` "hi") paths
    -- Loading writes all changes first.
    _ <- load =<< saved (sent ++ map ClientEvent [Client.Forward copies bob (at 3 9 1), Client.DeleteContact alice False])
    mapM doesFileExist paths `shouldReturn` [False, True]

  it "removes the files of a deleted group that no other group has" $ do
    paths <- (\folder -> map (folder </>) ["htox-one.txt", "htox-both.txt"]) <$> getTemporaryDirectory
    mapM_ (`writeFile` "hi") paths
    _ <- load =<< saved (history ++ downloaded team paths ++ downloaded (GroupId "C0DE") (drop 1 paths) ++ [ClientEvent (Client.DeleteGroup team)])
    mapM doesFileExist paths `shouldReturn` [False, True]

  it "preserves message text after a NUL byte and whether to hide it" $ do
    let bytes = "hi" <> BS.pack (0 : 0 : replicate 36 1)
    model <- load =<< saved (history ++ map ClientEvent
      [Client.Received alice (at 3 9 0) Tox.MessageAction bytes, Client.ToggleHideAfterZero alice])
    [ (messageKind m, messageText m, contactHideAfterZero c)
      | Just c <- [Map.lookup alice (clientContacts (modelClient model))], m <- drop 3 (contactMessages c) ]
      `shouldBe` [(Tox.MessageAction, Text.decodeUtf8 bytes, True)]

  it "stores nicknames of friends next to their own names" $ do
    model <- load =<< saved (history ++ [ClientEvent (Client.NicknameFriend alice " Al ")])
    [ (contactNickname c, contactName c) | Just c <- [Map.lookup alice (clientContacts (modelClient model))] ]
      `shouldBe` [("Al", Just "Alice")]

  it "stores message delivery timestamps" $ do
    model <- load =<< saved history
    (messageDelivered <=< listToMaybe . drop 1 . contactMessages <=< Map.lookup alice) (clientContacts (modelClient model))
      `shouldBe` Just (at 1 15 16)

  it "stores settings and defaults auto-accept size for new profiles" $ do
    fresh <- load =<< saved history
    settingAutoAccept (clientAccount (modelClient fresh)) `shouldBe` 4 * 1024 * 1024
    let device = DeviceSettings False True False OnlyWhileOpen (Just (Tox.Proxy Tox.Socks5Proxy "127.0.0.1" 9050)) CToxcore 130 "node.example 33445 3B8E" False
    settingTyping (clientAccount (modelClient fresh)) `shouldBe` True
    model <- load =<< saved (history ++ map ClientEvent
      [Client.SetAutoAccept 0, Client.SetDevice device, Client.SetTypingIndicators False])
    (clientAccount (modelClient model), clientDevice (modelClient model))
      `shouldBe` (AccountSettings 0 False, device)

  it "stores our own and friends' avatars" $ do
    model <- load =<< saved (history ++ [ClientEvent (Client.SetAvatar "ours"), ClientEvent (Client.FriendAvatar alice (Just "theirs"))])
    ownAvatar (modelClient model) `shouldBe` Just "ours"
    (avatarPng (modelClient model) . contactAvatar =<< Map.lookup alice (clientContacts (modelClient model))) `shouldBe` Just "theirs"

  it "stores drafts" $ do
    model <- load =<< saved (history ++ [Open (Chat bob), DraftChanged "later" (at 1 0 0)])
    Map.lookup bob (clientDrafts (modelClient model)) `shouldBe` Just "later"

  it "stores message delivery state" $ do
    let sent = history ++ [Open (Chat bob), DraftChanged "hi" (at 1 0 0), Send (at 3 9 0)]
        events = sent ++ [ClientEvent (Client.Delivering bob (messageAt bob 0 (applying sent initial)) Sent)]
    model <- load =<< saved events
    map messageDelivery . contactMessages <$> Map.lookup bob (clientContacts (modelClient model))
      `shouldBe` Just [Sent]

  it "stores the number of confirmed message parts" $ do
    let sent = history ++ [Open (Chat bob), DraftChanged (Text.replicate 3000 "a") (at 1 0 0), Send (at 3 9 0)]
        events = sent ++ [ClientEvent (Client.Confirmed bob (messageAt bob 0 (applying sent initial)) 2 (at 3 9 1))]
    model <- load =<< saved events
    map messageParts . contactMessages <$> Map.lookup bob (clientContacts (modelClient model)) `shouldBe` Just [2]

  it "preserves message IDs when a message is updated" $ do
    db <- SQLite.open ":memory:"
    database <- opened "" db
    let sent = history ++ [Open (Chat bob), DraftChanged "hi" (at 1 0 0), Send (at 3 9 0), DraftChanged "again" (at 1 0 0), Send (at 3 9 1)]
        ContactId key = bob
        ids = flush database >> map (MessageId . SQLite.fromOnly) <$> SQLite.query db "SELECT id FROM messages WHERE contact = ? ORDER BY place" (SQLite.Only key)
        made' = [messageAt bob n (applying sent initial) | n <- [0, 1]]
    _ <- savedIn database sent
    ids `shouldReturn` made'
    _ <- savedIn database (sent ++ [ClientEvent (Client.Delivering bob (messageAt bob 0 (applying sent initial)) Sent)])
    ids `shouldReturn` made'

  it "migrates settings from columns to named rows without losing them" $ do
    db <- SQLite.open ":memory:"
    database <- opened "" db
    let device = DeviceSettings False True False OnlyWhileOpen (Just (Tox.Proxy Tox.Socks5Proxy "127.0.0.1" 9050)) HsToxcore 100 "" True
    old <- load =<< savedIn database (history ++ map ClientEvent
      [Client.SetAutoAccept 0, Client.SetDevice device])
    asBeforeSettings db
    model <- load . flip profileStore (clientProfileId (modelClient old)) =<< opened "" db
    (clientAccount (modelClient model), clientDevice (modelClient model))
      `shouldBe` (AccountSettings 0 True, device)

  it "keeps group drafts when migrating from version 11" $ do
    db <- SQLite.open ":memory:"
    database <- opened "" db
    old <- load =<< savedIn database (history ++
      [ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True, DraftChanged "later" (at 1 0 0)])
    clientGroupDrafts (modelClient old) `shouldBe` Map.fromList [(team, "later")]
    -- Downgrade the schema to version 11.
    mapM_ (SQLite.execute_ db) $ withoutUsed ++
      [ "ALTER TABLE groups ADD COLUMN draft TEXT"
      , "UPDATE groups SET draft = (SELECT message FROM group_drafts WHERE profile = groups.profile AND chat_id = groups.chat_id)"
      , "DROP TABLE group_drafts", "PRAGMA user_version = 11" ]
    model <- load . flip profileStore (clientProfileId (modelClient old)) =<< opened "" db
    clientGroupDrafts (modelClient model) `shouldBe` Map.fromList [(team, "later")]

  it "turns saved groups into save files when migrating from version 12" $ do
    db <- SQLite.open ":memory:"
    database <- opened "" db
    -- Test a length that needs more than one byte.
    group <- generate (resize 10 arbitrary `suchThat` ((> 256) . LBS.length . Binary.encode . PG.Groups . pure))
    let old = PG.Groups [group]
        whole = "conference"
    store <- savedIn database (history ++ concat
      [ [ClientEvent (Client.Invited alice gid kind "Team" "invite"), AnswerInvite alice gid True, ClientEvent (Client.GroupSaved gid state)]
      | (gid, kind, state) <- [(team, NgcGroup, LBS.toStrict (Binary.encode old)), (GroupId "room", TextConference, whole)] ])
    loaded <- load store
    mapM_ (SQLite.execute_ db) (withoutUsed ++ ["PRAGMA user_version = 12"])
    model <- load . flip profileStore (clientProfileId (modelClient loaded)) =<< opened "" db
    let saves = Map.mapMaybe groupSaved (clientGroups (modelClient model))
    Map.lookup team saves `shouldBe` Just (LBS.toStrict (Binary.encode (P.SaveData [P.SectionGroups old, P.SectionEOF])))
    Map.lookup (GroupId "room") saves `shouldBe` Just whole

  it "finds our files again after iOS moved the folder of the database" $ do
    db <- SQLite.open ":memory:"
    let inf = Info.Info "c.png" 1000 1000 (BS.replicate 20 1)
        fid = Info.hash inf
        events folder = history ++
          [ Open (Chat alice), attach (Client.FriendChat alice) (StagedFile (folder </> "sent/a.png") "a.png" 10 "ours"), Send (at 3 9 0)
          , ClientEvent (Client.FileOffered alice (Receiving 1) (at 3 9 1) "b.txt" 20 (folder </> "received/b.txt") "theirs")
          , attach (Client.FriendChat bob) (StagedFile (folder </> "sent/d.txt") "d.txt" 2 "id")
          , attach (Client.FriendChat bob) (StagedFile "/other/e.txt" "e.txt" 2 "id")
          , ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
          , ClientEvent (Client.MemberJoined team (at 3 9 0) dana), ClientEvent (Client.GroupConnected team (at 3 9 0))
          , ClientEvent (Client.GroupFileShared team (at 3 9 2) (memberKey dana) 6 fid), ClientEvent (Client.GroupFileLearned team fid inf)
          , ClientEvent (Client.DownloadGroupFile team fid), ClientEvent (Client.GroupFileMoved team fid (folder </> "received/c.png") 500 0) ]
        files client = concat
          [ [attachmentPath a | c <- Map.elems (clientContacts client), Just a <- map messageFile (contactMessages c)]
          , [path | StagedFile path _ _ _ <- concat (Map.elems (clientStaged client))]
          , [attachmentPath a | g <- Map.elems (clientGroups client), SharedFile _ GroupFile { groupFileData = Just a } _ <- map entryWhat (groupEntries g)] ]
        filesIn folder = opened folder db >>= \database ->
          files . modelClient <$> (activeProfile database >>= load . profileStore database)
        inside folder = [folder </> "sent/a.png", folder </> "received/b.txt", folder </> "sent/d.txt", "/other/e.txt", folder </> "received/c.png"]
    -- Version 13 stored whole paths.
    opened "" db >>= \database -> savedIn database (events "/Application/1") >> flush database
    mapM_ (SQLite.execute_ db) (withoutUsed ++ ["PRAGMA user_version = 13"])
    filesIn "/Application/2" `shouldReturn` inside "/Application/2"
    opened "/Application/2" db >>= \database -> savedIn database (events "/Application/2") >> flush database
    filesIn "/Application/3" `shouldReturn` inside "/Application/3"

  it "adds an ID seed when migrating from version 1 and keeps existing chats" $ do
    db <- SQLite.open ":memory:"
    database <- opened "" db
    old <- load =<< savedIn database history
    -- Downgrade the schema to version 1.
    asBeforeSettings db
    mapM_ (SQLite.execute_ db)
      ( ["ALTER TABLE profiles DROP COLUMN id_seed", "ALTER TABLE profiles DROP COLUMN ids_used"]
        ++ [ "ALTER TABLE group_entries DROP COLUMN " <> column
           | column <- ["tox_id", "file_id", "file_info", "file_size", "file_path", "file_done", "file_state"] ]
        ++ ["PRAGMA user_version = 1"] )
    store <- flip profileStore (clientProfileId (modelClient old)) <$> opened "" db
    model <- load store
    BS.length (idsSeed (clientIds (modelClient model))) `shouldBe` 32
    settingTyping (clientAccount (modelClient model)) `shouldBe` True
    clientContacts (modelClient model) `shouldBe` clientContacts (modelClient old)
    save store (modelClient model) (modelClient (applying [Open (Chat alice), DraftChanged "after" (at 1 0 0), Send (at 3 9 0)] model))
    later <- load store
    map messageText . contactMessages <$> Map.lookup alice (clientContacts (modelClient later))
      `shouldBe` Just ["Hi! Is this the Haskell client?", "It is, and it's on the network now.", "Looks good already.", "after"]

  it "loads the newest page plus pending messages, and older pages on demand" $ do
    let many cid = [ClientEvent (Client.Received cid (at 4 0 n) Tox.MessageNormal "more") | n <- [1 .. fromIntegral chatPage + 5]]
        -- This message is still waiting to be sent to Bob, so we have to load
        -- it as well.
        events = history ++ [Open (Chat bob), DraftChanged "waiting" (at 1 0 0), Send (at 3 9 0), Back] ++ many alice ++ many bob
        chatOf cid = maybe [] contactMessages . Map.lookup cid . clientContacts
        asideOf cid = map messageText . maybe [] contactAside . Map.lookup cid . clientContacts
    store <- saved events
    loaded <- modelClient <$> load store
    [(length (chatOf cid loaded), asideOf cid loaded, contactEarlier <$> Map.lookup cid (clientContacts loaded)) | cid <- [alice, bob]]
      `shouldBe` [(chatPage, [], Just True), (chatPage, ["waiting"], Just True)]
    let page cid client = case chatOf cid client of
          oldest : _ -> (\e -> fst (Client.update (Client.Viewing Nothing True True chatPage (at 1 0 0) "") e client))
            <$> older store (Client.FriendChat cid) (messageId oldest)
          [] -> pure client
        more = page alice
    scrolled <- page bob loaded
    (map messageText (chatOf bob scrolled), asideOf bob scrolled) `shouldBe` ("waiting" : replicate (chatPage + 5) "more", [])
    paged <- more loaded
    map messageText (chatOf alice paged) `shouldBe`
      ["Hi! Is this the Haskell client?", "It is, and it's on the network now.", "Looks good already."] ++ replicate (chatPage + 5) "more"
    end <- more paged
    contactEarlier <$> Map.lookup alice (clientContacts end) `shouldBe` Just False

  it "lists calls older than the loaded chat page without duplicates" $ do
    let missed = map ClientEvent [Client.CallInvited alice (at 3 9 0) False, Client.CallEnded alice (at 3 9 1)]
        many = [ClientEvent (Client.Received alice (at 4 0 n) Tox.MessageNormal "more") | n <- [1 .. fromIntegral chatPage]]
    store <- saved (history ++ missed ++ many)
    loaded <- modelClient <$> load store
    callHistory [] loaded `shouldBe` []
    stored <- calls store callsShown
    [(cid, messageTime m) | (cid, m, _) <- callHistory (stored ++ stored) loaded] `shouldBe` [(alice, at 3 9 0)]

  it "loads the newest pages and finds recalled group messages without reading whole chats" $ do
    db <- SQLite.open ":memory:"
    void (opened "" db)
    let steps plan = [what | (_, _, _, what) <- plan :: [(Int, Int, Int, Text.Text)]]
    plan <- SQLite.query db ("EXPLAIN QUERY PLAN " <> withToxId) (1 :: Int, "" :: Text.Text, 1 :: Int)
    steps plan `shouldBe` ["SEARCH group_entries USING INDEX group_entries_by_tox_id (profile=? AND tox_id=?)"]
    forM_ [newestMessages, usedMessages, earlierMessages, newestEntries, usedEntries, earlierEntries] $ \q -> do
      loading <- SQLite.queryNamed db ("EXPLAIN QUERY PLAN " <> q) [":profile" SQLite.:= (1 :: Int), ":page" SQLite.:= chatPage]
      [step | step <- steps loading, "SCAN" `Text.isPrefixOf` step, step `notElem` ["SCAN starts", "SCAN g"]] `shouldBe` []

  it "encrypts an existing database and keeps its chats" $ do
    directory <- (</> "htox-encryption-test") <$> getTemporaryDirectory
    bracket_ (removePathForcibly directory >> createDirectory directory) (removePathForcibly directory) $ do
      let path = directory </> "tox.db"
          key = BS.replicate 32 0x5a
          chats database = clientContacts . modelClient <$> (activeProfile database >>= load . profileStore database)
          unreadable e = SQLite.sqlError e == SQLite.ErrorNotADatabase
      kept <- SQLite.withConnection path $ \db -> opened "" db >>= \plain -> savedIn plain history >> chats plain
      Map.keys kept `shouldBe` [alice, bob]
      open (Just key) path >>= chats >>= (`shouldBe` kept)
      open (Just key) path >>= chats >>= (`shouldBe` kept)
      -- Nothing is left of the plaintext.
      files <- listDirectory directory >>= mapM (BS.readFile . (directory </>))
      filter ("Haskell client" `BS.isInfixOf`) files `shouldBe` []
      void (open (Just (BS.replicate 32 0)) path) `shouldThrow` unreadable
      void (open Nothing path) `shouldThrow` unreadable

  it "refuses to open a newer database schema and leaves it untouched" $ do
    db <- SQLite.open ":memory:"
    SQLite.execute_ db "PRAGMA user_version = 99"
    void (opened "" db) `shouldThrow` (\(Newer v) -> v == 99)
    SQLite.query_ db "PRAGMA user_version" `shouldReturn` [SQLite.Only (99 :: Int)]

  it "stores attachments and marks in-progress transfers as interrupted" $ do
    let events = history ++
          [ Open (Chat alice), attach (Client.FriendChat alice) (StagedFile "/sent/a.png" "a.png" 10 "ours"), Send (at 3 9 0)
          , ClientEvent (Client.FileOffered alice (Receiving 1) (at 3 9 1) "b.txt" 20 "/received/b.txt" "theirs")
          , ClientEvent (Client.FileMoved alice (Receiving 1) 5) ]
    model <- load =<< saved events
    [ (messageText m, f) | m <- maybe [] contactMessages (Map.lookup alice (clientContacts (modelClient model))), Just f <- [messageFile m] ]
      `shouldBe` [ ("a.png", Attachment 10 "/sent/a.png" 0 Waiting (Just "ours"))
                 , ("b.txt", Attachment 20 "/received/b.txt" 5 Interrupted (Just "theirs")) ]

  it "stores group files, message IDs, and picture format, interrupting downloads" $ do
    let inf = Info.Info "cat.png" 1000 1000 (BS.replicate 20 1)
        fid = Info.hash inf
        events = history ++
          [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
          , ClientEvent (Client.MemberJoined team (at 3 9 0) dana), ClientEvent (Client.GroupConnected team (at 3 9 0))
          , ClientEvent (Client.GroupReceived team (at 3 9 1) (memberKey dana) Tox.MessageNormal "look" (Just 5))
          , ClientEvent (Client.GroupFileShared team (at 3 9 2) (memberKey dana) 6 fid), ClientEvent (Client.GroupFileLearned team fid inf)
          , ClientEvent (Client.DownloadGroupFile team fid), ClientEvent (Client.GroupFileMoved team fid "/received/cat.png" 500 0)
          , ClientEvent (Client.SendGroupPictures team (Just "qoi")) ]
    model <- load =<< saved events
    groupPictures <$> Map.lookup team (clientGroups (modelClient model)) `shouldBe` Just (Just "qoi")
    map entryWhat . groupEntries <$> Map.lookup team (clientGroups (modelClient model))
      `shouldBe` Just [ Said (Just dana) Tox.MessageNormal "look" Delivered (Just 5)
                      , SharedFile (Just dana) (GroupFile fid (Just inf) (Just (Attachment 1000 "/received/cat.png" 500 Interrupted (Just fid))) 0 Nothing) (Just 6) ]

  it "inserts recalled group history in timestamp order and skips duplicates" $ do
    let early = (at 3 9 2, Just (memberKey dana), 3, History.Text False "early")
        late = (at 3 9 5, Just (memberKey dana), 5, History.Text False "late")
        events = history ++
          [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
          , ClientEvent (Client.MemberJoined team (at 3 9 0) dana), ClientEvent (Client.GroupConnected team (at 3 9 0))
          , ClientEvent (Client.GroupReceived team (at 3 9 5) (memberKey dana) Tox.MessageNormal "late" (Just 5))
          , recalling [early] ]
        recalling = ClientEvent . Client.GroupRecalled team . Client.Recollection (at 3 9 6) (memberKey dana) Nothing (Just (at 3 9 1, at 3 9 5)) Map.empty []
        filtered store entries = case recalling entries of
          ClientEvent event -> recalled store event >>= \case
            Client.GroupRecalled _ r -> pure (Client.recalledNames r, Client.recalledEntries r)
            _                        -> fail "not history"
          _ -> fail "not history"
    store <- saved events
    model <- load store
    map entryWhat . groupEntries <$> Map.lookup team (clientGroups (modelClient model))
      `shouldBe` Just [ Said (Just dana) Tox.MessageNormal "early" Delivered (Just 3)
                      , Said (Just dana) Tox.MessageNormal "late" Delivered (Just 5) ]
    filtered store [early, late] `shouldReturn` (Map.empty, [])
    -- Dana had another key before.
    filtered store [(at 3 9 2, Just "FORMER", 3, History.Text False "early")] `shouldReturn` (Map.empty, [])
    -- Dana may have left, but the chat still remembers the sender name.
    let new = (at 3 9 7, Just (memberKey dana), 9, History.Text False "new")
    filtered store [new] `shouldReturn` (Map.fromList [(memberKey dana, "Dana")], [new])
    -- We got this message when we ran again, but Dana sent it before.
    let waiting = (at 3 9 1, Just (memberKey dana), 5, History.Text False "late")
    filtered store [waiting] >>= (`shouldBe` [waiting]) . snd
    moved <- load =<< saved (events ++ [recalling [waiting]])
    [text | Said _ _ text _ _ <- maybe [] (map entryWhat . groupEntries) (Map.lookup team (clientGroups (modelClient moved)))]
      `shouldBe` ["late", "early"]

  it "keeps group messages in the order in which we got them" $ do
    let events = history ++
          [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
          , ClientEvent (Client.MemberJoined team (at 3 9 0) dana), ClientEvent (Client.GroupConnected team (at 3 9 0))
          , ClientEvent (Client.GroupReceived team (at 3 9 5) (memberKey dana) Tox.MessageNormal "hi" (Just 1))
          -- A linked device was offline when the user wrote this.
          , ClientEvent (Client.WroteGroup team (MessageId "ours") (at 3 9 1) Tox.MessageNormal "hello")
          , ClientEvent (Client.GroupReceived team (at 3 9 6) (memberKey dana) Tox.MessageNormal "how are you?" (Just 2)) ]
    loaded <- load =<< saved events
    [text | Said _ _ text _ _ <- map entryWhat (entriesIn loaded)] `shouldBe` ["hi", "hello", "how are you?"]

  it "loads shared files from before the newest page if we don't know them yet" $ do
    let inf = Info.Info "cat.png" 1000 1000 (BS.replicate 20 1)
        events = history ++
          [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
          , ClientEvent (Client.MemberJoined team (at 3 9 0) dana), ClientEvent (Client.GroupConnected team (at 3 9 0))
          , ClientEvent (Client.GroupFileShared team (at 3 9 1) (memberKey dana) 1 "unknown")
          , ClientEvent (Client.GroupFileShared team (at 3 9 2) (memberKey dana) 2 (Info.hash inf)), ClientEvent (Client.GroupFileLearned team (Info.hash inf) inf)
          , ClientEvent (Client.GroupReceived team (at 3 9 3) (memberKey dana) Tox.MessageNormal "hi" (Just 3)) ]
    loaded <- loadPages 1 =<< saved events
    let files entries = [groupFileId file | SharedFile _ file _ <- map entryWhat entries]
    (\g -> (files (groupAside g), files (groupEntries g))) <$> Map.lookup team (clientGroups (modelClient loaded)) `shouldBe` Just (["unknown"], [])

  it "stores recalled messages that are older than the loaded ones" $ do
    let heard = [2, 4 .. 2 * fromIntegral chatPage + 20]
        missed = [1, 3 .. maximum heard + 1]
        text = Text.pack . show
        events = history ++
          [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True, Back
          , ClientEvent (Client.MemberJoined team (at 3 0 0) dana), ClientEvent (Client.GroupConnected team (at 3 0 0)) ]
          ++ [ClientEvent (Client.GroupReceived team (at 3 0 n) (memberKey dana) Tox.MessageNormal (text n) (Just (fromIntegral n))) | n <- heard]
          ++ [ClientEvent (Client.GroupRecalled team (Client.Recollection (at 3 23 0) (memberKey dana) Nothing Nothing Map.empty []
                [(at 3 0 n, Just (memberKey dana), fromIntegral n, History.Text False (text n)) | n <- reverse missed]))]
        texts entries = [said | Said _ _ said _ _ <- map entryWhat entries]
    store <- saved events
    loaded <- entriesIn <$> load store
    entriesIn (applying events initial) `shouldBe` loaded
    length loaded `shouldBe` chatPage
    texts <$> wholeGroup store loaded `shouldReturn` map text [1 .. maximum missed]

  it "moves messages that waited to their real time, even if they aren't loaded any more" $ do
    let said :: Integer -> Integer -> Event
        said time n = ClientEvent (Client.GroupReceived team (at 3 0 time) (memberKey dana) Tox.MessageNormal (Text.pack (show n)) (Just (fromIntegral n)))
        end = 210 + fromIntegral chatPage :: Integer
        events = history ++
          [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True, Back
          , ClientEvent (Client.MemberJoined team (at 3 0 0) dana), ClientEvent (Client.GroupConnected team (at 3 0 0)), said 1 1 ]
          -- These waited until we ran again.
          ++ map (said 200) [2 .. 5] ++ [said n n | n <- [200 .. end]]
        recalling = Client.GroupRecalled team $ Client.Recollection (at 3 0 end) (memberKey dana) Nothing (Just (at 3 0 1, at 3 0 200)) Map.empty []
          [(at 3 0 n, Just (memberKey dana), fromIntegral n, History.Text False (Text.pack (show n))) | n <- reverse [1 .. 199 :: Integer]]
    database <- open Nothing ":memory:"
    store <- savedIn database events
    old <- load store
    event <- recalled store recalling
    save store (modelClient old) (modelClient (fst (update (ClientEvent event) old)))
    after' <- entriesIn <$> load store
    stored <- wholeGroup store after'
    [(entryTime e, text) | e <- stored, Said _ _ text _ _ <- [entryWhat e]] `shouldBe` [(at 3 0 n, Text.pack (show n)) | n <- [1 .. end]]

  it "answers members from the whole stored history" $ do
    let carl = Member (Text.replicate 8 "CA470000") "Carl"
        eve = Member (Text.replicate 8 "E0E00000") "Eve"
        count = fromIntegral Client.historyPage + 5
        said from n = ClientEvent (Client.GroupReceived team (at 3 0 n) (memberKey from) Tox.MessageNormal (Text.pack (show n)) (Just (fromIntegral n)))
        events = history ++
          [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
          , Back, ClientEvent (Client.MemberJoined team (at 3 0 0) dana), ClientEvent (Client.GroupConnected team (at 3 0 0)), said carl 1 ]
          ++ map (said dana) [2 .. count - 3]
          ++ [ ClientEvent (Client.PrivateReceived team (at 3 0 (count - 3)) (memberKey dana) Tox.MessageNormal "psst")
             , ClientEvent (Client.MemberJoined team (at 3 0 (count - 2)) carl), ClientEvent (Client.MemberJoined team (at 3 0 (count - 2)) eve) ]
          ++ map (said dana) [count - 2 .. count]
        seconds n = floor (utcTimeToPOSIXSeconds (at 3 0 n))
    database <- open Nothing ":memory:"
    store <- savedIn database events
    let answered member from to = do
          got <- newIORef []
          recounting store team (memberKey member) (History.Range (seconds to) (seconds from)) $ \case
            Client.AnswerHistory _ _ _ rs -> writeIORef got [mid | (_, _, mid, _) <- rs]
            _                             -> pure ()
          readsWaiting database
          readIORef got
        newestFirst = map fromIntegral . reverse
    answered dana 3 6 `shouldReturn` newestFirst [3 .. 6]
    -- We only send so many at once.
    answered dana 0 count `shouldReturn` newestFirst [6 .. count]
    -- Carl was here before, but Eve wasn't.
    answered carl (count - 5) count `shouldReturn` newestFirst [count - 5 .. count]
    answered eve (count - 5) count `shouldReturn` newestFirst [count - 2 .. count]

  it "stores staged draft attachments" $ do
    let staged = [StagedFile "/sent/a.png" "a.png" 10 "ours", StagedPlace 1.5 2.5]
    model <- load =<< saved (history ++ map (attach (Client.FriendChat alice)) staged)
    Map.lookup (Client.FriendChat alice) (clientStaged (modelClient model)) `shouldBe` Just staged

  it "stores call records" $ do
    let events = history ++
          [ Open (Chat alice), StartCall (at 3 9 0) True, ClientEvent (Client.CallPeer alice (at 3 9 0) True), ClientEvent (Client.HangUp (at 3 9 2))
          , ClientEvent (Client.CallInvited alice (at 3 9 3) False), ClientEvent (Client.CallEnded alice (at 3 9 4)) ]
    model <- load =<< saved events
    [ c | m <- maybe [] contactMessages (Map.lookup alice (clientContacts (modelClient model))), Just c <- [messageCall m] ]
      `shouldBe` [CallRecord True (Just 120) False, CallRecord False Nothing True]

  it "keeps chats separate per profile and tracks the active profile" $ do
    database <- open Nothing ":memory:"
    first <- activeProfile database
    _ <- savedIn database history
    second <- newProfile database Nothing (clientProfile initialClient) { profileNickname = "Other" }
    setActive database second
    other <- load =<< savedIn database [ClientEvent (Client.Requested carol "hi")]
    (Map.keys (clientContacts (modelClient other)), Map.keys (clientRequests (modelClient other))) `shouldBe` ([], [carol])
    map accountName (modelProfiles other) `shouldBe` ["Tox User", "Other"]
    activeProfile database `shouldReturn` second
    deleteProfile database first
    map accountId <$> profiles database `shouldReturn` [second]
    Map.keys . clientContacts . modelClient <$> load (profileStore database first) `shouldReturn` []

  it "removes the files of a deleted profile that no other profile has" $ do
    paths <- (\folder -> map (folder </>) ["htox-group.txt", "htox-both.txt", "htox-sent.txt", "htox-staged.txt"]) <$> getTemporaryDirectory
    let staging path = attach (Client.FriendChat alice) (StagedFile path "note.txt" 2 "id")
    mapM_ (`writeFile` "hi") paths
    database <- open Nothing ":memory:"
    first <- activeProfile database
    _ <- savedIn database (history ++ downloaded team (take 2 paths) ++ [Open (Chat alice), staging (paths !! 2), Send (at 3 9 0), staging (paths !! 3)])
    newProfile database Nothing (clientProfile initialClient) >>= setActive database
    _ <- savedIn database (history ++ downloaded team (take 1 (drop 1 paths)))
    deleteProfile database first
    mapM doesFileExist paths `shouldReturn` [False, True, False, False]

  it "stores groups, their chat history, and invites" $ do
    let events = history ++
          [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
          , ClientEvent (Client.MemberJoined team (at 3 9 0) dana), ClientEvent (Client.GroupConnected team (at 3 9 0)), ClientEvent (Client.GroupSaved team "state")
          , ClientEvent (Client.GroupReceived team (at 3 9 1) (memberKey dana) Tox.MessageAction "waves" Nothing), DraftChanged "later" (at 1 0 0)
          , ClientEvent (Client.TopicChanged team (at 3 9 2) (Just (memberKey dana)) "plans"), ClientEvent (Client.TopicSetByUs team (at 3 9 3) "ours")
          , ClientEvent (Client.MuteGroup team Nothing), ClientEvent (Client.ToggleMentions team), ClientEvent (Client.ChooseRelayBot team (Just (memberKey dana)))
          , ClientEvent (Client.PrivateReceived team (at 3 9 4) (memberKey dana) Tox.MessageNormal "psst")
          , ClientEvent (Client.GroupModerated team (at 3 9 5) Nothing (Just (memberKey dana)) Tox.ModObserver)
          , ClientEvent (Client.GroupModerated team (at 3 9 6) (Just (memberKey dana)) Nothing Tox.ModKick)
          , ClientEvent (Client.Invited bob (GroupId "C0DE") NgcGroup "Other" "other invite")
          , ClientEvent (Client.Invited bob (GroupId "01AB") AudioConference "" "cookie")
          , ClientEvent (Client.Invited alice (GroupId "00CD") TextConference "" "text cookie"), AnswerInvite alice (GroupId "00CD") True ]
        expected = fst (update (ClientEvent (Client.Started "")) (applying events initial))
    model <- load =<< saved events
    clientGroups (modelClient model) `shouldBe` clientGroups (modelClient expected)
    clientInvites (modelClient model) `shouldBe` clientInvites (modelClient expected)
    clientGroupDrafts (modelClient model) `shouldBe` Map.fromList [(team, "later")]

  it "stores a home profile's sync events, read marks, and paired devices" $ do
    database <- open Nothing ":memory:"
    store <- profileStore database <$> activeProfile database
    keys <- KeyPair.newKeyPair
    saveIdentity store (Identity (Sodium.encode (KeyPair.secretKey keys)) 0x0BADF00D)
    let key = Text.toUpper (Text.decodeUtf8 (Base16.encode (Sodium.encode (KeyPair.publicKey keys))))
        events = ClientEvent (Client.Started (toxId key "0BADF00D")) : drop 1 history
          ++ [ ClientEvent (Client.Pair "c0de" "Phone (hTox)" (at 3 9 0))
             , ClientEvent (Client.Requested (ContactId (Text.replicate 32 "DD")) "pair:c0de")
             , Open (Chat alice) ]
        held = fmap (\h -> (Sync.storedIds (Home.homeStore h), Home.homeRead h)) . clientHome . modelClient
    _ <- savedIn database events
    model <- load store
    held model `shouldBe` held (applying events initial)
    -- The home itself is included in the device list.
    let devices = [Sync.PublicKey (Sodium.encode (KeyPair.publicKey keys)), Sync.PublicKey (BS.replicate 32 0xdd)]
    fmap (Map.keysSet . Home.devices) (clientHome (modelClient model)) `shouldBe` Just (Set.fromList devices)

  it "stores the custom device name for a linked profile" $ do
    database <- open Nothing ":memory:"
    store <- profileStore database <$> newLinkedProfile database (Text.replicate 76 "A") "pairing" (at 3 9 0)
    linked <- load store
    let named = fst (update (ClientEvent (Client.NameDevice "Kitchen tablet")) linked)
    save store (modelClient linked) (modelClient named)
    model <- load store
    map (fmap Linked.linkedDevice . clientLinked . modelClient) [linked, model] `shouldBe` [Just "", Just "Kitchen tablet"]

  it "stores a linked profile's push registration" $ do
    database <- open Nothing ":memory:"
    store <- profileStore database <$> newLinkedProfile database (Text.replicate 76 "A") "pairing" (at 3 9 0)
    saveRegistration store (Just registered)
    registration store `shouldReturn` Just registered
    saveRegistration store Nothing
    registration store `shouldReturn` Nothing

  it "stores settings, drafts and staged attachments for a linked profile" $ do
    database <- open Nothing ":memory:"
    store <- profileStore database <$> newLinkedProfile database (Text.replicate 76 "A") "pairing" (at 3 9 0)
    loaded <- load store
    let linked = loaded { modelClient = (modelClient loaded) { clientContacts = clientContacts (modelClient sample) } }
        events =
          [ attach (Client.FriendChat alice) (StagedPlace 1 2), ClientEvent (Client.SetAutoAccept 0), Open (Chat alice), DraftChanged "friend" (at 1 0 0)
          , Open (GroupChat team), DraftChanged "group" (at 1 0 0) ]
    foldM_ (\old event -> let new = fst (update event old) in new <$ save store (modelClient old) (modelClient new)) linked events
    model <- load store
    (settingAutoAccept (clientAccount (modelClient model)), Map.lookup (Client.FriendChat alice) (clientStaged (modelClient model)))
      `shouldBe` (0, Just [StagedPlace 1 2])
    (clientDrafts (modelClient model), clientGroupDrafts (modelClient model))
      `shouldBe` (Map.fromList [(alice, "friend")], Map.fromList [(team, "group")])

  it "backs up selected profiles and restores only missing ones" $ do
      backup <- (</> "htox-backup-test.sqlite") <$> getTemporaryDirectory
      let events = history ++
            [ Open (Chat alice), attach (Client.FriendChat alice) (StagedFile "/sent/a.png" "a.png" 10 "ours"), Send (at 3 9 0) ]
      here <- open Nothing ":memory:"
      first <- activeProfile here
      store <- savedIn here events
      saveIdentity store (Identity "key" 1)
      _ <- newProfile here Nothing (clientProfile initialClient) { profileNickname = "Other" }
      backUp here [first] backup
      restore here backup `shouldReturn` []
      phone <- open Nothing ":memory:"
      _ <- activeProfile phone
      [new] <- restore phone backup
      map accountName <$> profiles phone `shouldReturn` ["Tox User", "Tox User"]
      model <- load (profileStore phone new)
      identity (profileStore phone new) `shouldReturn` Just (Identity "key" 1)
      Map.keys (clientContacts (modelClient model)) `shouldBe` Map.keys (clientContacts (modelClient sample))
      -- The restored phone doesn't have the local attachment file.
      [ attachmentState f | m <- maybe [] contactMessages (Map.lookup alice (clientContacts (modelClient model))), Just f <- [messageFile m] ]
        `shouldBe` [Cancelled]

  it "offers to download the files of a group again after restoring them elsewhere" $ do
    backup <- (</> "htox-files-test.sqlite") <$> getTemporaryDirectory
    here <- open Nothing ":memory:"
    _ <- savedIn here (history ++ downloaded team ["/received/note.txt"])
    first <- activeProfile here
    backUp here [first] backup
    phone <- open Nothing ":memory:"
    [new] <- restore phone backup
    model <- load (profileStore phone new)
    [(attachmentState a, attachmentDone a) | SharedFile _ f _ <- map entryWhat (entriesIn model), Just a <- [groupFileData f]] `shouldBe` [(Waiting, 0)]

  it "leaves this device's name and push registration out of backups" $ do
    backup <- (</> "htox-device-test.sqlite") <$> getTemporaryDirectory
    here <- open Nothing ":memory:"
    pid <- newLinkedProfile here (Text.replicate 76 "A") "pairing" (at 3 9 0)
    let store = profileStore here pid
    linked <- load store
    save store (modelClient linked) (modelClient (fst (update (ClientEvent (Client.NameDevice "Kitchen tablet")) linked)))
    saveRegistration store (Just registered)
    backUp here [pid] backup
    phone <- open Nothing ":memory:"
    [new] <- restore phone backup
    registration (profileStore phone new) `shouldReturn` Nothing
    model <- load (profileStore phone new)
    Linked.linkedDevice <$> clientLinked (modelClient model) `shouldBe` Just ""

  it "queues writes and flushes them before the next database operation" $ do
    path <- (</> "htox-queue-test.sqlite") <$> getTemporaryDirectory
    mapM_ (removePathForcibly . (path <>)) ["", "-wal", "-shm"]
    database <- open Nothing path
    void (savedIn database (history ++ [Open (Chat bob), DraftChanged "later" (at 1 0 0)]))
    let drafts = SQLite.withConnection path (`SQLite.query_` "SELECT message FROM drafts") :: IO [SQLite.Only Text.Text]
    drafts `shouldReturn` []
    void (activeProfile database)
    drafts `shouldReturn` [SQLite.Only "later"]

  it "lets callers wait until queued writes are flushed" $ do
    database <- open Nothing ":memory:"
    void (savedIn database history)
    timeout 100000 (written database) `shouldReturn` Nothing
    bracket (forkIO (writing (pure ()) id database)) killThread $ \_ ->
      timeout 5000000 (written database) `shouldReturn` Just ()

  it "still works while the disk is full, and saves the rest later" $ do
    database <- open Nothing ":memory:"
    let old = applying history initial
        new = applying [ClientEvent (Client.Received alice (at 3 9 0) Tox.MessageNormal long)] old
        long = BS.replicate 9000 0x61
    store <- savedIn database history
    known <- calls store 10
    limitPages database (Just 1)
    save store (modelClient old) (modelClient new)
    reports <- newChan
    bracket (forkIO (writing (failing database >>= writeChan reports) id database)) killThread $ \_ -> do
      timeout 5000000 (readChan reports) `shouldReturn` Just (Just "The storage is full. hTox can't save anything until you free some space.")
      calls store 10 `shouldReturn` known
      timeout 5000000 (written database) `shouldReturn` Just ()
      limitPages database Nothing
      -- This also writes the queued changes.
      length <$> calls store 10 `shouldReturn` length known
      timeout 5000000 (readChan reports) `shouldReturn` Just Nothing
    loaded <- load store
    maximum . map (Text.length . messageText) . contactMessages <$> Map.lookup alice (clientContacts (modelClient loaded)) `shouldBe` Just 9000

  it "flushes drafts after typing pauses and sent messages immediately" $ do
    path <- (</> "htox-draft-test.sqlite") <$> getTemporaryDirectory
    mapM_ (removePathForcibly . (path <>)) ["", "-wal", "-shm"]
    database <- open Nothing path
    let chatting = history ++ [Open (Chat bob)]
    store <- savedIn database chatting
    flush database
    let rows q = SQLite.withConnection path (`SQLite.query_` q) :: IO [SQLite.Only Text.Text]
        drafts = rows "SELECT message FROM drafts"
        becomes q want = timeout 5000000 (let go = rows q >>= \got -> unless (got == want) (threadDelay 50000 >> go) in go)
        typed old text = let new = applying [DraftChanged text (at 1 0 0)] old
                         in new <$ saveDraft store (modelClient old) (modelClient new)
    bracket (forkIO (writing (pure ()) id database)) killThread $ \_ -> do
      draft <- foldM typed (applying chatting initial) ["l", "la", "later"]
      timeout 100000 (written database) `shouldReturn` Just ()
      drafts `shouldReturn` []
      "SELECT message FROM drafts" `becomes` [SQLite.Only "later"] `shouldReturn` Just ()
      save store (modelClient draft) (modelClient (applying [Send (at 3 9 0)] draft))
      timeout 500000 (written database) `shouldReturn` Just ()
      drafts `shouldReturn` []
      rows "SELECT text FROM messages ORDER BY time DESC LIMIT 1" `shouldReturn` [SQLite.Only "later"]

  it "opens the database in WAL mode" $ do
    path <- (</> "htox-commit-test.sqlite") <$> getTemporaryDirectory
    mapM_ (removePathForcibly . (path <>)) ["", "-wal", "-shm"]
    void (open Nothing path)
    SQLite.withConnection path (`SQLite.query_` "PRAGMA journal_mode") `shouldReturn` [SQLite.Only ("wal" :: Text.Text)]

  it "writes backups readable only by their owner" $ do
    backup <- (</> "htox-private-test.sqlite") <$> getTemporaryDirectory
    here <- open Nothing ":memory:"
    first <- activeProfile here
    backUp here [first] backup
    mode <- fileMode <$> getFileStatus backup
    intersectFileModes mode (unionFileModes groupModes otherModes) `shouldBe` nullFileMode

  it "stores our away status" $ do
    model <- load =<< saved (history ++ [ClientEvent (Client.SetAway Tox.Busy)])
    profileAway (clientProfile (modelClient model)) `shouldBe` Tox.Busy

  it "stores the profile identity" $ do
    database <- open Nothing ":memory:"
    store <- profileStore database <$> activeProfile database
    identity store `shouldReturn` Nothing
    saveIdentity store (Identity "key" 0xDEADBEEF)
    identity store `shouldReturn` Just (Identity "key" 0xDEADBEEF)
