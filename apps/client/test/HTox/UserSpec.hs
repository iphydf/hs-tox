{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE LambdaCase               #-}
{-# LANGUAGE OverloadedStrings        #-}
{-# LANGUAGE StrictData               #-}
-- | Tests for the whole app. They read the screen, tap and type.
module HTox.UserSpec (spec) where

import           Control.Concurrent     (Chan, newChan, readChan, threadDelay,
                                         writeChan)
import           Control.Exception      (bracket_, evaluate, throwIO)
import           Control.Monad          (forM_, guard, join, replicateM_, void)
import qualified Crypto.Saltine.Class   as Sodium
import qualified Data.ByteString        as BS
import           Data.Functor           ((<&>))
import           Data.IORef             (IORef, modifyIORef', newIORef,
                                         readIORef, writeIORef)
import           Data.List              (find)
import           Data.Maybe             (fromMaybe, listToMaybe, mapMaybe)
import           Data.Text              (Text)
import qualified Data.Text              as Text
import qualified Data.Text.Encoding     as Text
import qualified Database.SQLite.Simple as SQLite
import           Foreign.C.String       (CString)
import           Foreign.C.Types        (CInt (..))
import           Foreign.Marshal.Array  (withArray)
import           Foreign.Ptr            (FunPtr, Ptr, castFunPtr, nullFunPtr,
                                         nullPtr)
import           Hatter                 (MobileApp (..), MobileContext (..),
                                         PickedFile (..), UserState (..))
import           Hatter.Action          (Action (..), ListPosition (..),
                                         OnChange (..), OnScroll (..),
                                         lookupAction, lookupScrollAction,
                                         lookupTextAction)
import           Hatter.AppContext      (AppContext (..), derefAppContext)
import           Hatter.BottomSheet     (dispatchBottomSheetResult)
import           Hatter.Dialog          (dispatchDialogResult)
import           Hatter.Entry           (newAppContext)
import           Hatter.Widget          hiding (text)
import           System.Directory       (copyFile, createDirectoryIfMissing,
                                         doesFileExist, getFileSize)
import           System.FilePath        ((</>))
import           Test.Hspec
import           Test.QuickCheck

import qualified Tox.Client.Toxcore     as Tox
import           Tox.Client.Toxcore     (Engine (..), Tox (..))
import           Tox.Client.Types       (unhex)

import           HTox.App               (app)
import           HTox.AppSpec           (unplugged, withAppDir)
import           HTox.Model             (chatPage)

type ShowDialog = Ptr () -> CInt -> CString -> CString -> CString -> CString -> CString -> IO ()
type ShowSheet = Ptr () -> CInt -> CString -> CString -> IO ()
type SaveFile = CString -> CString -> CString -> IO ()
type PickFiles = CString -> CString -> IO ()
type StartSound = CInt -> CInt -> CInt -> Ptr () -> Ptr () -> IO ()

foreign import ccall "wrapper" dialogFunPtr :: ShowDialog -> IO (FunPtr ShowDialog)
foreign import ccall "wrapper" sheetFunPtr :: ShowSheet -> IO (FunPtr ShowSheet)
foreign import ccall "wrapper" saveFunPtr :: SaveFile -> IO (FunPtr SaveFile)
foreign import ccall "wrapper" pickFunPtr :: PickFiles -> IO (FunPtr PickFiles)
foreign import ccall "wrapper" startFunPtr :: StartSound -> IO (FunPtr StartSound)
foreign import ccall "wrapper" stopFunPtr :: IO () -> IO (FunPtr (IO ()))
foreign import ccall "wrapper" routeFunPtr :: (CInt -> IO ()) -> IO (FunPtr (CInt -> IO ()))
foreign import ccall "dialog_register_impl" registerDialog :: FunPtr ShowDialog -> IO ()
foreign import ccall "bottom_sheet_register_impl" registerSheet :: FunPtr ShowSheet -> IO ()
foreign import ccall "ui_register_callbacks" registerCallbacks :: Ptr (FunPtr SaveFile) -> IO ()
foreign import ccall "call_audio_register_impl" registerSound :: Ptr (FunPtr StartSound) -> IO ()

data User = User
  { userApp   :: MobileApp
  , userState :: UserState
  , userDir   :: FilePath
  , userAsked :: IORef (Maybe ([Text], Int -> IO ()))
    -- ^ The choices of the open menu or dialog.
  , userSaves :: IORef (Maybe FilePath)
    -- ^ The file that the app asked to save.
  , userPicks :: IORef Text
    -- ^ The purpose of the files that the app last asked for.
  , userToxes :: IORef [Started]
    -- ^ Tox instances of all profiles. Newest first.
  , userSound :: IORef [Text]
    -- ^ Calls to the platform's call audio functions. Newest first.
  }

data Started = Started
  { startedWith   :: Tox.Options
  , startedHear   :: Chan (IO Tox.Event)
  , startedSaid   :: IORef [Text]
    -- ^ Messages that the app sent to friends, newest first.
  , startedJoined :: IORef [Text]
    -- ^ Passwords that the app joined groups with, newest first.
  , startedSaved  :: IORef [Tox.ChatId]
    -- ^ Saved groups, newest first.
  }

-- | Start the app with an empty app directory.
withUser :: (User -> IO a) -> IO a
withUser act = withAppDir $ \dir -> withUserIn dir $ \user -> sees user "No chats yet" >> act user

withUserIn :: FilePath -> (User -> IO a) -> IO a
withUserIn dir act = do
  toxes <- newIORef []
  asked <- newIORef Nothing
  saves <- newIORef Nothing
  picks <- newIORef ""
  sound <- newIORef []
  mobile <- app [unplugged { engineStart = \options saved -> do
    started <- Started options <$> newChan <*> newIORef [] <*> newIORef [] <*> newIORef []
    modifyIORef' toxes (started :)
    fmap (\tox -> tox
      { nextEvent = join (readChan (startedHear started))
      , friendSendMessage = \_ _ text -> do
          modifyIORef' (startedSaid started) (Text.decodeUtf8 text :)
          Right . fromIntegral . length <$> readIORef (startedSaid started)
      , groupJoin = \chat nick password -> do
          modifyIORef' (startedJoined started) (Text.decodeUtf8 password :)
          groupJoin tox chat nick password
      , groupSave = \group -> modifyIORef' (startedSaved started) (group :) >> groupSave tox group
      }) <$> engineStart unplugged options saved }]
  state <- acUserState <$> (newAppContext mobile >>= derefAppContext)
  let asking choices answer = writeIORef asked (Just (choices, answer . fromIntegral))
  dialog <- dialogFunPtr $ \_ request _ _ yes no other ->
    mapM textAt (filter (/= nullPtr) [yes, no, other]) >>= (`asking` dispatchDialogResult (userDialogState state) request)
  sheet <- sheetFunPtr $ \_ request _ items ->
    Text.lines <$> textAt items >>= (`asking` dispatchBottomSheetResult (userBottomSheetState state) request)
  let user = User
        { userApp = mobile
        , userState = state { userRequestRedraw = pure (), userOnUi = id }
        , userDir = dir
        , userAsked = asked
        , userSaves = saves
        , userPicks = picks
        , userToxes = toxes
        , userSound = sound
        }
  save <- saveFunPtr $ \path _ _ -> textAt path >>= writeIORef saves . Just . Text.unpack
  pick <- pickFunPtr $ \purpose _ -> textAt purpose >>= writeIORef picks
  -- On phones, opening the microphone takes a while.
  start <- startFunPtr $ \_ _ _ _ _ -> threadDelay 200000 >> modifyIORef' sound ("start" :)
  stop <- stopFunPtr $ modifyIORef' sound ("stop" :)
  route <- routeFunPtr $ \to -> modifyIORef' sound ("route " <> Text.pack (show to) :)
  -- 'UIBridgeCallbacks' has 23 functions. These are the 17th and the 20th. 'CallAudioBridge' has 6.
  withArray (replicate 16 nullFunPtr <> [castFunPtr pick, nullFunPtr, nullFunPtr, save] <> replicate 3 nullFunPtr) $ \callbacks ->
    withArray [start, castFunPtr stop, nullFunPtr, nullFunPtr, castFunPtr route, nullFunPtr] $ \audio -> bracket_
      (registerDialog dialog >> registerSheet sheet >> registerCallbacks callbacks >> registerSound audio)
      (registerDialog nullFunPtr >> registerSheet nullFunPtr >> registerCallbacks nullPtr >> registerSound nullPtr)
      (act user)
  where textAt = fmap Text.decodeUtf8 . BS.packCString

-- | Draw the whole screen.
screen :: User -> IO Widget
screen user = maView (userApp user) (userState user) >>= \widget -> widget <$ evaluate (length (show widget))

children :: Widget -> [Widget]
children = \case
  Column s              -> map liWidget (lsWidgets s)
  Row s                 -> map liWidget (lsWidgets s)
  Stack items           -> map liWidget items
  LazyColumn config     -> map liWidget (lcItems config)
  Styled _ child        -> [child]
  Animated _ child      -> [child]
  Tappable _ child      -> [child]
  LongPressable _ child -> [child]
  Swipeable _ child     -> [child]
  Labelled _ child      -> [child]
  Covered covered child -> [child | not covered]
  Hidden hidden child   -> [child | not hidden]
  _                     -> []

everything :: Widget -> [Widget]
everything widget = widget : concatMap everything (children widget)

texts :: Widget -> [Text]
texts widget = concat
  [ case w of
      Text c          -> [tcLabel c]
      Button c        -> [bcLabel c]
      TextInput c     -> [tiLabel c, tiValue c]
      Labelled name _ -> [name]
      Badge c         -> [Text.pack (show (bdCount c))]
      _               -> []
  | w <- everything widget ]

-- | Wait until an action returns a result. Fail with the last reason after 5
-- seconds.
eventually :: HasCallStack => IO (Either String a) -> IO a
eventually act = go (3000 :: Int)
  where
    go n = act >>= \case
      Right result -> pure result
      Left why | n == 0 -> expectationFailure why >> fail why
      _ -> threadDelay 10000 >> go (n - 1)

-- | Wait until an action returns this value.
becomes :: (HasCallStack, Eq a, Show a) => IO a -> a -> IO ()
becomes act expected = eventually $ (\now ->
  if now == expected then Right () else Left ("Expected " <> show expected <> ", but it's " <> show now)) <$> act

-- | Wait for something on the screen. Fail with all texts on it.
finds :: HasCallStack => User -> String -> (Widget -> Maybe a) -> IO a
finds user what look = eventually $ (\now ->
  maybe (Left ("Expected " <> what <> " on the screen: " <> show (texts now))) Right (look now)) <$> screen user

sees, lacks :: HasCallStack => User -> Text -> IO ()
sees user text = finds user (show text) (guard . elem text . texts)
lacks user text = finds user ("no " <> show text) (guard . notElem text . texts)

taps, tapsTwice, holds :: HasCallStack => User -> Text -> IO ()
taps user = join . pressing user tappable
tapsTwice user name = pressing user tappable name >>= replicateM_ 2
holds user = join . pressing user holdable

tappable :: Widget -> Maybe Action
tappable = \case
  Button c | bcEnabled c -> Just (bcAction c)
  Tappable action _      -> Just action
  Switch c               -> Just (swAction c)
  _                      -> Nothing

holdable :: Widget -> Maybe Action
holdable = \case
  LongPressable action _ -> Just action
  _                      -> Nothing

-- | Get the action of the last widget with this text.
pressing :: HasCallStack => User -> (Widget -> Maybe Action) -> Text -> IO (IO ())
pressing user pressed name = finds user ("something to press with " <> show name) (listToMaybe . reverse . found)
  >>= press user
  where
    found now = concat
      [ [action | name `elem` texts w, Just action <- [pressed w]] ++ case w of
          Labelled said child | said == name -> mapMaybe pressed (everything child)
          _                                  -> []
      | w <- everything now ]

press :: User -> Action -> IO (IO ())
press user = fmap sequence_ . lookupAction (maActionState (userApp user)) . actionId

-- | Type into the field with this name or hint.
types :: HasCallStack => User -> Text -> Text -> IO ()
types user name text = finds user ("a field " <> show name) (\now -> listToMaybe
  [c | TextInput c <- everything now, name `elem` [tiLabel c, tiHint c]]) >>= \c -> enter user c text

enter :: User -> TextInputConfig -> Text -> IO ()
enter user c text = lookupTextAction (maActionState (userApp user)) (onChangeId (tiOnChange c)) >>= mapM_ ($ text)

-- | Wait for a menu or dialog and answer it.
chooses :: HasCallStack => User -> Text -> IO ()
chooses user name = join . eventually $ readIORef (userAsked user) <&> \case
  Just (choices, answer) | Just n <- lookup name (zip choices [0 ..]) -> Right (writeIORef (userAsked user) Nothing >> answer n)
  asked -> Left ("Can't choose " <> show name <> " from " <> show (fst <$> asked))

-- | Get the choices of the open menu or dialog.
offered :: User -> IO [Text]
offered user = maybe [] fst <$> readIORef (userAsked user)

-- | Get a record of the newest Tox instance, newest entry first.
recorded :: User -> (Started -> IORef [a]) -> IO [a]
recorded user field = readIORef (userToxes user) >>= fmap concat . mapM (readIORef . field) . take 1

-- | Get the messages that the newest Tox instance sent, oldest first.
sent :: User -> IO [Text]
sent user = reverse <$> recorded user startedSaid

-- | Let something happen on the network of the newest Tox instance.
hears :: User -> Tox.Event -> IO ()
hears user event = readIORef (userToxes user) >>= mapM_ ((`writeChan` pure event) . startedHear) . take 1

alice :: Tox.PublicKey
alice = fromMaybe (error "invalid key") (Sodium.decode (BS.replicate 32 0xa1))

-- | Pick one of the actions on the current screen, or an event.
wander :: User -> Int -> IO ()
wander user n = do
  now <- screen user
  asked <- readIORef (userAsked user)
  let possible = case asked of
        Just (choices, _) -> map (chooses user) choices
        Nothing -> void (onBack (maContext (userApp user)))
          : [ join (press user action) | w <- everything now, Just action <- [tappable w, holdable w] ]
          ++ [ enter user c text | TextInput c <- everything now, text <- ["", "text"] ]
          ++ map (hears user)
            [ Tox.FriendMessage alice Tox.MessageNormal "https://example.com"
            , Tox.FriendConnectionChanged alice Tox.NotConnected
            , Tox.FriendConnectionChanged alice Tox.ConnectedUdp
            , Tox.FileReceive alice 1 0 100 (BS.replicate 32 7) "picture.png"
            , Tox.FriendLosslessPacket alice "\69\1\1\0\3\1\20\0" ]
  possible !! (n `mod` length possible)

-- | Accept a friend request from Alice, who then writes a message.
befriend :: HasCallStack => User -> IO ()
befriend user = do
  hears user (Tox.FriendRequest alice "Hi, it's Alice")
  sees user "Hi, it's Alice"
  taps user "Accept"
  mapM_ (hears user)
    [Tox.FriendName alice "Alice", Tox.FriendConnectionChanged alice Tox.ConnectedUdp, Tox.FriendMessage alice Tox.MessageNormal "Hello"]
  sees user "Hello"

spec :: Spec
spec = do
  it "sends messages and replies to a new friend" . withUser $ \user -> do
    befriend user
    taps user "Alice"
    types user "Message" "Hi Alice"
    taps user "Send"
    holds user "Hello"
    chooses user "Reply"
    types user "Message" "How are you?"
    taps user "Send"
    lacks user "Send"
    sent user `becomes` ["Hi Alice", "> Hello\nHow are you?"]
    hears user (Tox.FriendReadReceipt alice 1)
    holds user "Hi Alice"
    chooses user "Info"
    sees user "Delivered"

  it "keeps a removed friend's chat until they come back" . withUser $ \user -> do
    befriend user
    holds user "Alice"
    chooses user "Remove friend"
    chooses user "Keep chat"
    sees user "No chats yet"
    hears user (Tox.FriendRequest alice "Me again")
    taps user "Accept"
    taps user "Alice"
    sees user "Hello"

  it "founds, leaves and deletes a group" . withUser $ \user -> do
    taps user "Add a friend or group"
    types user "Name" "Haskell"
    taps user "Start"
    types user "Message" "Anyone here?"
    taps user "Send"
    sees user "Anyone here?"
    taps user "About the group"
    types user "Topic" "Types"
    taps user "Set the topic"
    taps user "Back"
    sees user "You set the topic: Types"
    taps user "Back"
    holds user "Haskell"
    chooses user "Leave group"
    chooses user "Leave"
    taps user "Haskell"
    lacks user "Message"
    taps user "Back"
    holds user "Haskell"
    chooses user "Delete chat"
    chooses user "Delete"
    sees user "No chats yet"

  it "opens links with a tap, and asks which one if there are several" . withUser $ \user -> do
    befriend user
    taps user "Alice"
    hears user (Tox.FriendMessage alice Tox.MessageNormal "https://example.com or www.example.org")
    taps user "https://example.com or www.example.org"
    offered user `becomes` ["https://example.com", "www.example.org"]

  it "offers no files in a conference, because it can't share them" . withUser $ \user -> do
    taps user "Add a friend or group"
    types user "Name" "Haskell"
    taps user "Conference"
    taps user "Start"
    taps user "Attach"
    offered user `becomes` ["Location"]

  it "joins a group with another password after a wrong one" . withUser $ \user -> do
    let chat = "D75A980182B10AB7D54BFED3C964073A0EE172F3DAA62325AF021A68F707511A"
        group = Tox.ChatId (unhex chat)
    taps user "Add a friend or group"
    types user "Chat ID" chat
    types user "Password (optional)" "wrong"
    taps user "Join"
    sees user "Joining\x2026"
    recorded user startedSaved `becomes` [group]
    hears user (Tox.GroupJoinFail group Tox.JoinFailBadPassword)
    sees user "Couldn't join: wrong password"
    types user "Password" "right"
    taps user "Join"
    lacks user "Couldn't join: wrong password"
    hears user (Tox.GroupSelfJoin group)
    types user "Message" "Finally!"
    taps user "Send"
    sees user "Finally!"
    recorded user startedJoined `becomes` ["right", "wrong"]

  it "shows the right profile when the user opens a notification" . withUser $ \user -> do
    befriend user
    addProfile user
    [_, first] <- readIORef (userToxes user)
    writeChan (startedHear first) (pure (Tox.FriendMessage alice Tox.MessageNormal "Are you there?"))
    taps user "Menu"
    sees user "2"
    onNotificationOpened (maContext (userApp user)) ("1:" <> Text.replicate 32 "A1")
    sees user "Are you there?"
    taps user "Back"
    sees user "Alice"

  it "restores a deleted profile from a backup" . withUser $ \user -> do
    befriend user
    mapM_ (taps user) ["Menu", "Settings", "Back up profiles"]
    tapsTwice user "Back up"
    picked <- saved user
    lacks user "Couldn't back up profiles"
    taps user "Back"
    taps user "Back"
    replaceProfile user
    mapM_ (taps user) ["Menu", "Settings", "Restore profiles"]
    gives user picked
    sees user "Restored a profile"
    -- It contains secret keys.
    doesFileExist (pickedPath picked) `shouldReturn` False
    mapM_ (taps user) ["Back", "Menu", "Tox User", "Alice"]
    sees user "Hello"

  it "moves a profile with a .tox file" . withUser $ \user -> do
    befriend user
    mapM_ (taps user) ["Menu", "Profile", "Export as .tox"]
    toxId <- ownId user
    picked <- saved user
    taps user "Back"
    replaceProfile user
    mapM_ (taps user) ["Menu", "Add a profile", "Import a .tox file"]
    gives user picked
    sees user "Alice"
    doesFileExist (pickedPath picked) `shouldReturn` False
    mapM_ (taps user) ["Menu", "Profile"]
    ownId user `shouldReturn` toxId

  it "sends a file that the user picked in a chat before the app restarted" . withUser $ \user -> do
    befriend user
    mapM_ (taps user) ["Alice", "Attach"]
    chooses user "File"
    taps user "Back"
    restarts user
    let path = userDir user </> "notes.txt"
    writeFile path "some notes"
    copied user path >>= gives user
    taps user "Alice"
    sees user "picked"
    taps user "Send"
    sees user "10 B, Waiting"

  it "loads older messages when the user scrolls to the top" . withUser $ \user -> do
    befriend user
    forM_ [1 .. chatPage] $ \n -> hears user (Tox.FriendMessage alice Tox.MessageNormal (Text.encodeUtf8 (Text.pack (show n))))
    sees user (Text.pack (show chatPage))
    restarts user
    taps user "Alice"
    sees user (Text.pack (show chatPage))
    lacks user "Hello"
    scroll <- finds user "a list" (\now -> listToMaybe [n | LazyColumn LazyConfig { lcOnScroll = Just (OnScroll n) } <- everything now])
    lookupScrollAction (maActionState (userApp user)) scroll >>= mapM_ ($ ListStart)
    sees user "Hello"

  it "explains why it can't open a database, and tries again" . withAppDir $ \dir -> do
    SQLite.withConnection (dir </> "tox.db") (`SQLite.execute_` "PRAGMA user_version = 99")
    withUserIn dir $ \user -> do
      sees user "hTox couldn't start"
      SQLite.withConnection (dir </> "tox.db") (`SQLite.execute_` "PRAGMA user_version = 0")
      taps user "Try again"
      sees user "No chats yet"

  it "answers a call" . withUser $ \user -> do
    befriend user
    hears user (Tox.FriendLosslessPacket alice "\69\1\1\0\3\1\20\0")
    sees user "Incoming voice call"
    taps user "Answer"
    sees user "Mute"
    hears user (Tox.FriendLosslessPacket alice "\69\1\1\2\0")
    sees user "Incoming voice call (0:00)"
    readIORef (userSound user) `becomes` ["stop", "start"]

  it "starts the sound of a call before the friend answers" . withUser $ \user -> do
    befriend user
    mapM_ (taps user) ["Alice", "Call", "Speaker"]
    readIORef (userSound user) `becomes` ["route 1", "start"]
    taps user "Hang up"
    readIORef (userSound user) `becomes` ["stop", "route 1", "start"]

  it "creates one profile when the user taps twice" . withUser $ \user -> do
    befriend user
    mapM_ (taps user) ["Menu", "Add a profile"]
    tapsTwice user "Create a new profile"
    sees user "No chats yet"
    threadDelay 300000
    taps user "Menu"
    finds user "two profiles" (guard . (== 2) . length . filter (== "Tox User") . texts)

  it "restarts Tox with new network settings" . withUser $ \user -> do
    befriend user
    restarts user
    (map (Tox.optUdpEnabled . startedWith) <$> readIORef (userToxes user)) `becomes` [False, True]
    taps user "Alice"
    sees user "Hello"

  it "starts Tox again if it stops by itself, and ends the call" . withUser $ \user -> do
    befriend user
    hears user (Tox.FriendLosslessPacket alice "\69\1\1\0\3\1\20\0")
    taps user "Answer"
    readIORef (userSound user) `becomes` ["start"]
    readIORef (userToxes user) >>= mapM_ (\started -> writeChan (startedHear started) (throwIO Tox.ToxStopped))
    (length <$> readIORef (userToxes user)) `becomes` 2
    readIORef (userSound user) `becomes` ["stop", "start"]
    hears user (Tox.FriendMessage alice Tox.MessageNormal "Still there?")
    taps user "Alice"
    sees user "Still there?"

  it "shows a call that nobody answered in the list of calls" . withUser $ \user -> do
    befriend user
    taps user "Alice"
    taps user "Call"
    sees user "Calling\x2026"
    taps user "Hang up"
    sees user "Outgoing voice call"
    taps user "Back"
    taps user "Calls"
    taps user "Call back"
    sees user "Calling\x2026"
  it "draws all screens on a random walk, and finds the way back" . withMaxSuccess 5 . noShrinking $ \(InfiniteList steps _) -> withUser $ \user -> do
    befriend user
    mapM_ (wander user . getNonNegative) (take 200 steps)
    -- We can't hide a ringing call.
    hears user (Tox.FriendLosslessPacket alice "\69\1\1\2\0")
    eventually $ do
      readIORef (userAsked user) >>= mapM_ (chooses user . last . fst)
      _ <- onBack (maContext (userApp user))
      (\now -> if "Menu" `elem` texts now then Right () else Left ("Stuck on " <> show (texts now))) <$> screen user
  where
    addProfile user = do
      taps user "Menu"
      taps user "Add a profile"
      taps user "Create a new profile"
      sees user "No chats yet"
    restarts user = do
      mapM_ (taps user) ["Menu", "Settings", "UDP", "Back"]
      (length <$> readIORef (userToxes user)) `becomes` 2
    -- Replace the current profile with an empty one.
    replaceProfile user = do
      addProfile user
      mapM_ (taps user) ["Menu", "Profile"]
      types user "Name" "Second"
      mapM_ (taps user) ["Save", "Back", "Menu", "Tox User"]
      sees user "Alice"
      mapM_ (taps user) ["Menu", "Profile", "Delete this profile"]
      chooses user "Delete"
      sees user "No chats yet"
    ownId user = finds user "a Tox ID" (find ((== 94) . Text.length) . texts)
    saved user = eventually (maybe (Left "Expected a file to save") Right <$> (screen user >> readIORef (userSaves user))) >>= copied user
    gives user picked = readIORef (userPicks user) >>= \purpose ->
      onFilePicked (maContext (userApp user)) picked { pickedFor = purpose }
    -- Copy the file, because the app deletes picked files. No name can be longer.
    copied user path = do
      createDirectoryIfMissing True (userDir user </> "picked")
      let copy = userDir user </> "picked" </> replicate 255 'x'
      copyFile path copy
      PickedFile "" copy "picked" <$> getFileSize copy
