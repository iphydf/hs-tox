{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | App state, event transitions, and Tox commands. Everything here is pure, so
-- we can test the UI logic off the device.
module HTox.Model
  ( ContactId (..)
  , MessageId
  , Contact (..)
  , contactLabel
  , contactOwnName
  , contactOrder
  , GroupId (..)
  , Group (..)
  , GroupPhase (..)
  , GroupKind (..)
  , newGroup
  , MemberAction (..)
  , memberActions
  , aways
  , awayName
  , groupLimits
  , privateMember
  , Founding (..)
  , foundingError
  , chatIdError
  , passwordError
  , Member (..)
  , GroupEntry (..)
  , GroupFile (..)
  , groupFileName
  , Happening (..)
  , Invite (..)
  , groupMuted
  , mentions
  , memberLabel
  , uttered
  , attributed
  , shortened
  , Uttered
  , saidIn
  , originalOf
  , messageKey
  , relayCounts
  , relayedThrough
  , groupLabel
  , inviteLabel
  , capitalised
  , kindName
  , ChatRow (..)
  , chatOrder
  , groupNick
  , Mute (..)
  , muted
  , Message (..)
  , Attachment (..)
  , Staged (..)
  , CallRecord (..)
  , FileState (..)
  , FileRef (..)
  , autoAccepted
  , AccountSettings (..)
  , DeviceSettings (..)
  , WhileClosed (..)
  , Toxcore (..)
  , preview
  , replyingTo
  , forwardable
  , copiedText
  , callText
  , duration
  , interrupted
  , linkError
  , pairingLink
  , Delivery (..)
  , Profile (..)
  , ProfileId (..)
  , Account (..)
  , Connection (..)
  , connectionText
  , accountText
  , ProfileSummary (..)
  , profileSummary
  , startingSummary
  , Call (..)
  , callTarget
  , CallPhase (..)
  , Glare (..)
  , Route (..)
  , routeName
  , PhoneCall (..)
  , ringTimeout
  , Remark (..)
  , Screen (..)
  , openChat
  , restartsTox
  , Client (..)
  , Model (..)
  , upToDate
  , Event (..)
  , Command (..)
  , Identity (..)
  , toxIdLength
  , toxId
  , unhex
  , addressError
  , requestError
  , mayAdd
  , profileError
  , requestMessage
  , initial
  , chatPage
  , pageBefore
  , update
  , back
  , viewing
  , clientHolds
  , notifications
  , groupNotifications
  , sharedText
  , missedCalls
  , callHistory
  , callsShown
  ) where

import           Control.Applicative       ((<|>))
import           Data.Bifunctor            (first)
import qualified Data.ByteString           as BS
import           Data.Char                 (isHexDigit)
import           Data.Containers.ListUtils (nubOrdOn)
import           Data.List                 (find, sortOn)
import           Data.Map.Strict           (Map)
import qualified Data.Map.Strict           as Map
import           Data.Maybe                (fromMaybe, isJust, isNothing,
                                            listToMaybe)
import           Data.Ord                  (Down (..))
import           Data.Set                  (Set)
import qualified Data.Set                  as Set
import           Data.Text                 (Text)
import qualified Data.Text                 as Text
import qualified Data.Text.Encoding        as Text
import           Data.Time                 (UTCTime)
import           Hatter.Widget             (Jump (..))
import           Text.Read                 (readMaybe)
import           Tox.Client
import qualified Tox.Client.Debug          as Debug
import qualified Tox.Client.Home           as Home
import qualified Tox.Client.Linked         as Linked
import           Tox.Client.Locations      (location)
import           Tox.Client.Relays         (relayed, relayedNames)
import qualified Tox.Client.Toxcore        as Tox
import           Tox.Client.Types          hiding (Chat (..))
import qualified Tox.Client.Update         as Client
import           Tox.Client.Update         (Command (..), forwardable,
                                            interrupted, replyingTo)
import qualified Tox.Sync.Pairing          as Pairing
import qualified Tox.Sync.Replica          as Replica

-- | Format a message preview for chat lists and notifications. This applies
-- 'contactHideAfterZero' and removes quotes, and action messages are prefixed with the sender
-- name.
preview :: Bool -> Text -> Message -> Text
preview hide name m = case (messageCall m, messageFile m) of
  (Just record, _) -> callText (messageMine m) record
  (_, Just _)      -> "\x1F4CE " <> text
  _ | messageKind m == Tox.MessageAction -> attributed name Tox.MessageAction text
    | otherwise -> text
  where text = shortened (shownText hide (messageText m))

copiedText :: Client -> Client.Chat -> [MessageId] -> Text
copiedText client chat is = case said of
  [(_, text)] -> text
  _           -> Text.intercalate "\n" [whose <> ": " <> text | (whose, text) <- said]
  where
    said = case chat of
      Client.FriendChat cid ->
        let contact = Map.lookup cid (clientContacts client)
            whose m
              | messageMine m = profileNickname (clientProfile client)
              -- Copied text may be sent to others, so don't use the nickname.
              | otherwise = maybe "" (contactOwnName cid) contact
        in [ (whose m, shownText (maybe False contactHideAfterZero contact) (messageText m))
           | m <- maybe [] contactMessages contact, messageId m `elem` is, isNothing (messageCall m) ]
      Client.GroupChat gid -> case Map.lookup gid (clientGroups client) of
        Nothing -> []
        Just g ->
          let ours = groupNick (clientProfile client)
              -- Use the relayed sender name for messages from the relay bot.
              whoSaid e = case entryWhat e of
                Said (Just m) _ body _ _ -> Just (uttered (clientProfile client) g m (shownText False body))
                Said Nothing _ body _ _  -> Just (ours, shownText False body)
                PrivateFrom m _ body     -> Just (memberLabel m, shownText False body)
                PrivateTo _ _ body _     -> Just (ours, shownText False body)
                _                        -> Nothing
          in [ said' | e <- groupEntries g, entryId e `elem` is, Just said' <- [whoSaid e] ]

callText :: Bool -> CallRecord -> Text
callText mine record =
  maybe kind (\talked -> kind <> " (" <> duration (round talked) <> ")") (recordDuration record)
  where
    kind = whose <> (if recordVideo record then " video call" else " voice call")
    whose
      | recordMissed record = "Missed"
      | mine = "Outgoing"
      | otherwise = "Incoming"

-- | Format a duration in seconds as minutes and seconds, e.g. 3:07.
duration :: Int -> Text
duration seconds = Text.pack (show (seconds `div` 60)) <> ":" <> Text.justifyRight 2 '0' (Text.pack (show (seconds `mod` 60)))

-- | Name to display for a contact. Uses the nickname if there is one.
contactLabel :: ContactId -> Contact -> Text
contactLabel cid contact
  | Text.null (contactNickname contact) = contactOwnName cid contact
  | otherwise = contactNickname contact

-- | Sort contacts by latest message first. Empty chats are sorted by name at
-- the end.
contactOrder :: Client -> [(ContactId, Contact)]
contactOrder = sortOn latest . Map.toList . clientContacts
  where
    latest (cid, c) =
      (Down (messageTime <$> listToMaybe (reverse (contactMessages c))), Text.toCaseFold (contactLabel cid c))

-- | Return the display sender and body for a group message. Messages from the
-- relay bot are shown as @Name via Bot@.
uttered :: Profile -> Group -> Member -> Text -> (Text, Text)
uttered profile g = utter
  where
    known = speakers profile g
    utter who text = case relayed known text of
      Just (name, said) | Just (memberKey who) == groupRelayBot g -> (name <> " via " <> memberLabel who, said)
      _ -> (memberLabel who, text)

-- | Put the name in front of a message or an action, e.g. @* Bob waves@.
attributed :: Text -> Tox.MessageType -> Text -> Text
attributed name kind text
  | kind == Tox.MessageAction = "* " <> name <> " " <> text
  | otherwise                 = name <> ": " <> text

-- | Shorten a message for chat lists and notifications. This removes quotes, and
-- the coordinates of a place.
shortened :: Text -> Text
shortened text = maybe (unquoted text) (const "\x1F4CD Location") (location text)

-- | All known non-relay speaker names, including our own. We pass these to
-- 'relayed' so it can tell where a relayed sender name ends.
speakers :: Profile -> Group -> [Text]
speakers profile g = Set.toList $ Set.fromList $ groupNick profile
  : [memberLabel m | GroupEntry _ (Said (Just m) _ _ _ _) _ <- groupEntries g, Just (memberKey m) /= groupRelayBot g]

-- | ID, author and text of a message.
type Uttered = (MessageId, Text, Text)

-- | List the messages of a chat, newest first. Calls and notices are not
-- included.
saidIn :: Client -> Client.Chat -> [Uttered]
saidIn client = \case
  Client.FriendChat cid ->
    [ (messageId m, if messageMine m then "You" else contactLabel cid contact, shownMessage contact m)
    | Just contact <- [Map.lookup cid (clientContacts client)]
    , m <- reverse (contactMessages contact), isNothing (messageCall m) ]
  Client.GroupChat gid ->
    [ (entryId e, by, text)
    | Just g <- [Map.lookup gid (clientGroups client)], e <- reverse (groupEntries g), Said who _ body _ _ <- [entryWhat e]
    , let (by, text) = maybe ("You", shownText False body) (\m -> uttered (clientProfile client) g m (shownText False body)) who ]

-- | Find the original of a quote in the given message. We look for the newest
-- earlier message with the same text. If there is none, it can also contain
-- the quote.
originalOf :: [Uttered] -> MessageId -> Text -> Maybe Uttered
originalOf newestFirst i quote = find ((== wanted) . body) before <|> find (Text.isInfixOf wanted . body) before
  where
    before = drop 1 (dropWhile (\(j, _, _) -> j /= i) newestFirst)
    wanted = Text.strip quote
    body (_, _, text) = Text.strip (unquoted text)

-- | Number of ticks to highlight the original of a quote.
soughtTicks :: Int
soughtTicks = 2

-- | Stable list key for a message, so the scroll position stays put when
-- loading older history. We take the first 7 bytes of the message ID.
messageKey :: MessageId -> Int
messageKey (MessageId bytes) = BS.foldl' (\n b -> n * 256 + fromIntegral b) 0 (BS.take 7 bytes)

-- | Count relayed-looking and total messages for each member who has spoken,
-- sorted with the most likely relay bot first.
relayCounts :: Group -> [(Member, Int, Int)]
relayCounts g = sortOn (\(m, r, n) -> (Down r, Down n, memberLabel m)) $ Map.elems $ Map.fromListWith add
  [ (memberKey m, (m, fromEnum (isJust (relayed [] (shownText False text))), 1)) | GroupEntry _ (Said (Just m) _ text _ _) _ <- groupEntries g ]
  where add (m, r, n) (_, r', n') = (m, r + r', n + n')

-- | Return names and last-seen timestamps relayed through the group relay bot
-- (newest first).
relayedThrough :: Profile -> Group -> [(Text, UTCTime)]
relayedThrough profile g = relayedNames (speakers profile g)
  [ (time, shownText False text) | GroupEntry time (Said (Just m) _ text _ _) _ <- groupEntries g, Just (memberKey m) == groupRelayBot g ]

foundingError :: Founding -> Text -> Maybe Text
foundingError founding name
  | Text.null (Text.strip name) = Just "The name can't be empty"
  | BS.length (Text.encodeUtf8 (Text.strip name)) > limit = Just "The name is too long"
  | otherwise = Nothing
  where
    limit = if founding == NewConference then Tox.maxNameLength else Tox.maxGroupNameSize

chatIdError :: Text -> Maybe Text
chatIdError chatId
  | Text.null chatId = Nothing
  | Text.length chatId /= 64 || not (Text.all isHexDigit chatId) = Just "Must be 64 hexadecimal characters"
  | otherwise = Nothing

passwordError :: Text -> Maybe Text
passwordError password
  | BS.length (Text.encodeUtf8 password) > Tox.maxPasswordSize = Just "Must be at most 32 bytes"
  | otherwise = Nothing

kindName :: GroupKind -> Text
kindName = \case
  NgcGroup        -> "group"
  TextConference  -> "conference"
  AudioConference -> "audio conference"

-- | Display label for a group. If it has no name (conferences start without
-- one), this falls back to the group kind.
groupLabel :: Group -> Text
groupLabel g = nameOr (groupName g) (groupKind g)

inviteLabel :: Invite -> Text
inviteLabel invite = nameOr (inviteName invite) (inviteKind invite)

nameOr :: Text -> GroupKind -> Text
nameOr name kind
  | Text.null name = capitalised (kindName kind)
  | otherwise = name

capitalised :: Text -> Text
capitalised word = Text.toUpper (Text.take 1 word) <> Text.drop 1 word

data ChatRow = FriendRow ContactId Contact | GroupRow GroupId Group
  deriving (Eq, Show)

-- | Sort friend and group chats by latest activity first. Empty chats are
-- sorted by name at the end.
chatOrder :: Client -> [ChatRow]
chatOrder client = sortOn latest $
  [FriendRow cid c | (cid, c) <- Map.toList (clientContacts client)]
  ++ [GroupRow gid g | (gid, g) <- Map.toList (clientGroups client)]
  where
    latest = \case
      FriendRow cid c ->
        (Down (messageTime <$> listToMaybe (reverse (contactMessages c))), Text.toCaseFold (contactLabel cid c))
      GroupRow _ g ->
        (Down (entryTime <$> listToMaybe (reverse (groupEntries g))), Text.toCaseFold (groupName g))

aways :: [Tox.UserStatus]
aways = [minBound .. maxBound]

awayName :: Tox.UserStatus -> Text
awayName = \case
  Tox.Online -> "Online"
  Tox.Away   -> "Away"
  Tox.Busy   -> "Busy"

connectionText :: Connection -> Text
connectionText = \case
  Offline -> "Connecting\x2026"
  ViaTcp  -> "Online via TCP relay"
  ViaUdp  -> "Online"

-- | Describe the connection of a profile. If a linked device only waits for its
-- home, we name that.
accountText :: Client -> Text
accountText client = case clientLinked client of
  Just l | not (Linked.inSession l), Linked.linkedTox l /= Offline ->
    "Connecting to " <> (if Text.null home then "the other device" else home) <> "\x2026"
    where home = Linked.homeName l
  _ -> connectionText (clientConnection client)

-- | Summary of a profile shown in the account drawer.
data ProfileSummary = ProfileSummary
  { summaryName       :: Text
  , summaryKey        :: Text
  , summaryAvatar     :: Maybe BS.ByteString
    -- ^ PNG bytes.
  , summaryOnline     :: Bool
  , summaryConnection :: Text
  , summaryStatus     :: Tox.UserStatus
  , summaryUnread     :: Int
    -- ^ Unread count across unmuted chats.
  } deriving (Eq, Show)

profileSummary :: UTCTime -> Client -> ProfileSummary
profileSummary now client = ProfileSummary
  { summaryName = profileNickname (clientProfile client)
  , summaryKey = Text.take 64 (profileToxId (clientProfile client))
  , summaryAvatar = ownAvatar client
  , summaryOnline = clientConnection client /= Offline
  , summaryConnection = accountText client
  , summaryStatus = profileAway (clientProfile client)
  , summaryUnread = unreadMessages now client
  }

-- | A placeholder summary for a profile that is still loading.
startingSummary :: Account -> ProfileSummary
startingSummary a = ProfileSummary
  { summaryName = accountName a
  , summaryKey = accountKey a
  , summaryAvatar = Nothing
  , summaryOnline = False
  , summaryConnection = connectionText Offline
  , summaryStatus = Tox.Online
  , summaryUnread = 0
  }

data Route = Earpiece | Speaker | Wired | Bluetooth
  deriving (Eq, Ord, Show, Enum, Bounded)

routeName :: Route -> Text
routeName = \case
  Earpiece  -> "Phone"
  Speaker   -> "Speaker"
  Wired     -> "Headset"
  Bluetooth -> "Bluetooth"

-- | Device-local state for the active call.
data PhoneCall = PhoneCall
  { callRoute      :: Route
  , callRoutes     :: [Route]
  , callBackCamera :: Bool
  , callHidden     :: Bool
    -- ^ Whether the call is minimised to a banner while viewing other screens.
  } deriving (Eq, Show)

-- | Initial local call state. Video calls start on speakerphone because the
-- user is looking at the screen.
phoneCall :: Bool -> PhoneCall
phoneCall video = PhoneCall (if video then Speaker else Earpiece) [Earpiece, Speaker] False False

-- | Short text on the current screen.
data Remark
  = Problem Text
  | News Text
  deriving (Eq, Show)

data Screen
  = Contacts
  | Chat ContactId
  | Details ContactId
  | Forward Client.Chat [(Text, Maybe Attachment)]
    -- ^ Choose a friend to forward texts and files to. We get them from the
    -- chat first, because closing it drops older messages.
  | MessageInfo Client.Chat MessageId
  | CallsScreen
  | ProfileScreen
  | SettingsScreen
  | NewProfileScreen
  | ProxyScreen
  | AddScreen
    -- ^ Add friends and groups.
  | GroupChat GroupId
  | GroupDetails GroupId
  | InviteScreen ContactId GroupId
    -- ^ Accept a group invite (with an optional password).
  | InviteFriendsScreen GroupId
  | LinkScreen
    -- ^ Link to an account on another device using a pairing link.
  | UnlockScreen
    -- ^ Enter the password for an encrypted .tox file being imported.
  | BackupScreen
  | DebugScreen
    -- ^ Timing and memory diagnostics.
  deriving (Eq, Show)

data Model = Model
  { modelClient        :: Client
  , modelScreen        :: Screen
  , modelTime          :: UTCTime
    -- ^ The current time. The app sets this before each event.
  , modelShown         :: Bool
    -- ^ Whether the app is in the foreground.
  , modelCaughtUp      :: Bool
    -- ^ Whether the home sent us everything at least once since hTox was opened.
  , modelDrawer        :: Bool
  , modelPassword      :: Text
    -- ^ Password for the open invite or group, a public group to join, or an
    -- encrypted .tox file being imported.
  , modelTopic         :: Text
    -- ^ Pending topic on the group page.
  , modelEveryone      :: Bool
    -- ^ Whether the group page lists all members.
  , modelFounding      :: Founding
  , modelGroupName     :: Text
    -- ^ Name of the group or conference being created.
  , modelChatId        :: Text
  , modelPrivateTo     :: Maybe Text
    -- ^ Member key of the recipient when drafting a private group message.
  , modelPeerLimit     :: Text
    -- ^ Pending peer limit on the group settings screen.
  , modelGroupPassword :: Text
    -- ^ Pending password on the group settings screen.
  , modelFriendName    :: Text
    -- ^ Pending nickname on the friend page.
  , modelNickname      :: Text
    -- ^ Pending nickname on the profile screen.
  , modelStatus        :: Text
    -- ^ Pending status message on the profile screen.
  , modelDeviceName    :: Text
    -- ^ Pending device name on the profile screen.
  , modelDevice        :: Text
    -- ^ Default display name for this device, shown to other linked devices
    -- unless overridden by a custom name.
  , modelAddress       :: Text
  , modelRequest       :: Text
    -- ^ Message for the friend request. If blank, we send 'requestMessage'.
  , modelAddError      :: Maybe Text
    -- ^ Error message if Tox rejected the last attempt to add a contact.
  , modelProxyKind     :: Maybe Tox.ProxyType
    -- ^ Pending proxy type on the proxy screen.
  , modelProxyHost     :: Text
    -- ^ Pending proxy host on the proxy screen.
  , modelProxyPort     :: Text
    -- ^ Pending proxy port on the proxy screen.
  , modelFullScreen    :: Bool
    -- ^ Whether calls are allowed to ring over the lock screen.
  , modelNotifies      :: Bool
    -- ^ Whether the user lets hTox show notifications.
  , modelProfiles      :: [Account]
  , modelAway          :: Bool
    -- ^ Whether the user scrolled away from the newest messages.
  , modelUnseen        :: Int
    -- ^ Number of messages received while scrolled up.
  , modelJump          :: Jump
    -- ^ Scroll target in the open chat.
  , modelSought        :: Maybe (Maybe MessageId, Int)
    -- ^ Message found by tapping a quote, and the remaining ticks to show it.
    -- 'Nothing' if there is no such message.
  , modelNodes         :: Text
    -- ^ Pending bootstrap nodes on the settings screen.
  , modelSelected      :: Set MessageId
    -- ^ Selected messages in the open chat.
  , modelNotice        :: Maybe Remark
    -- ^ Notice shown until the user leaves the screen.
  , modelLink          :: Text
    -- ^ Pairing link entered on the link screen.
  , modelDebug         :: Maybe Debug.Report
    -- ^ Latest report captured while the debug screen is open.
  , modelBackup        :: Set ProfileId
  , modelPhoneCall     :: PhoneCall
  , modelCalls         :: [(ContactId, Message)]
    -- ^ Recent calls loaded when the Calls tab last opened.
  } deriving (Eq, Show)

phoned :: (PhoneCall -> PhoneCall) -> Model -> Model
phoned f model = model { modelPhoneCall = f (modelPhoneCall model) }

data Event
  = ClientEvent Client.Event
  | Open Screen
  | Back
  | OpenDrawer
  | DraftChanged Text UTCTime
  | Send UTCTime
  | FriendNameEdited Text
  | ApplyFriendName
    -- ^ Save the nickname on the friend page.
  | NicknameChanged Text
  | StatusChanged Text
  | DeviceNameChanged Text
  | ApplyProfile
  | AddressChanged Text
  | RequestChanged Text
  | AddFriend
  | ScrolledAway Bool
  | JumpToEnd
  | FindQuote MessageId
    -- ^ Scroll to the original of the first quote in a message.
  | NodesEdited Text
  | ApplyNodes
  | Select MessageId
    -- ^ Toggle selection of a message.
  | Unselect
  | Reply MessageId
  | CancelReply
  | ForwardTo ContactId UTCTime
  | Shown Bool
    -- ^ The app moved to the foreground ('True') or background ('False').
  | FullScreenChecked Bool
  | NotificationsChecked Bool
  | ProfilesChanged [Account]
  | ProxyKindChosen (Maybe Tox.ProxyType)
  | ProxyHostChanged Text
  | ProxyPortChanged Text
  | ApplyProxy
  | StartCall UTCTime Bool
    -- ^ Start a call with the current contact ('True' for video).
  | ShowCall
  | FlipCamera
  | RoutesChanged Route [Route]
    -- ^ Active audio route and all available routes.
  | Leave
    -- ^ Switching to another profile: return to the chat list and minimise any
    -- active call to a banner.
  | Notify Remark
  | PasswordChanged Text
  | AnswerInvite ContactId GroupId Bool
    -- ^ Accept the invite (using 'modelPassword') or decline it.
  | PrivatelyTo (Maybe Text)
    -- ^ Address a group member (by key) privately, or pass 'Nothing' to write
    -- to everyone again.
  | TopicEdited Text
  | ApplyTopic
  | ShowEveryone
    -- ^ List all members on the group page.
  | FoundingChosen Founding
  | GroupNameEdited Text
  | Found
  | ChatIdEdited Text
  | JoinPublic
  | JoinAgain GroupId
    -- ^ Join the group again with 'modelPassword'.
  | PeerLimitEdited Text
  | GroupPasswordEdited Text
  | ApplyGroupSettings
  | LinkEdited Text
  | ToggleBackup ProfileId
  | CallsLoaded [(ContactId, Message)]
  deriving (Eq, Show)

-- | Validate the edited proxy settings, or return an error message.
editedProxy :: Model -> Either Text (Maybe Tox.Proxy)
editedProxy model = case modelProxyKind model of
  Nothing -> Right Nothing
  Just kind
    | Text.null (modelProxyHost model) -> Left "Proxy host can't be empty"
    | Just port <- readMaybe (Text.unpack (modelProxyPort model)) :: Maybe Integer
    , port > 0 && port < 65536 ->
        Right (Just (Tox.Proxy kind (Text.unpack (modelProxyHost model)) (fromIntegral port)))
    | otherwise -> Left "Port must be between 1 and 65535"

addressError :: Text -> Text -> Maybe Text
addressError ours address
  | Text.null address = Nothing
  | Text.length address /= toxIdLength || not (Text.all isHexDigit address) =
      Just $ "Must be " <> Text.pack (show toxIdLength) <> " hexadecimal characters"
  | toxId (Text.take 64 address) (Text.take 8 (Text.drop 64 address))
      /= Text.toUpper address =
      Just "Not a valid Tox ID, please check it for typos"
  | Text.toUpper (Text.take 64 address) == Text.toUpper (Text.take 64 ours) = Just "This is your own Tox ID"
  | otherwise = Nothing

requestError :: Text -> Maybe Text
requestError request
  | BS.length (Text.encodeUtf8 (Text.strip request)) > Tox.maxFriendRequestLength = Just "The message is too long"
  | otherwise = Nothing

-- | Whether we can send the friend request on the add page.
mayAdd :: Model -> Bool
mayAdd model = not (Text.null address) && isNothing (addressError ours address) && isNothing (requestError (modelRequest model))
  where
    address = modelAddress model
    ours = profileToxId (clientProfile (modelClient model))

profileError :: Text -> Text -> Text -> Maybe Text
profileError nickname status device
  | bytes nickname > Tox.maxNameLength = Just "The nickname is too long"
  | bytes status > Tox.maxStatusMessageLength = Just "The status message is too long"
  | bytes device > Tox.maxNameLength = Just "The device name is too long"
  | otherwise = Nothing
  where bytes = BS.length . Text.encodeUtf8 . Text.strip

requestMessage :: Profile -> Text
requestMessage p =
  "Hey, I'm " <> profileNickname p <> ", come chat with me on Tox!"

initial :: Model
initial = Model
  { modelClient = initialClient
  , modelScreen = Contacts
  , modelTime = Linked.fromMillis 0
  , modelShown = False
  , modelCaughtUp = False
  , modelDrawer = False
  , modelPassword = ""
  , modelTopic = ""
  , modelEveryone = False
  , modelFounding = PrivateGroup
  , modelGroupName = ""
  , modelChatId = ""
  , modelPrivateTo = Nothing
  , modelPeerLimit = ""
  , modelGroupPassword = ""
  , modelFriendName = ""
  , modelNickname = profileNickname profile
  , modelStatus = profileStatus profile
  , modelDeviceName = ""
  , modelDevice = ""
  , modelAddress = ""
  , modelRequest = ""
  , modelAddError = Nothing
  , modelProxyKind = Nothing
  , modelProxyHost = ""
  , modelProxyPort = ""
  , modelFullScreen = True
  , modelNotifies = True
  , modelProfiles = []
  , modelAway = False
  , modelUnseen = 0
  , modelJump = Jump 0 Nothing
  , modelSought = Nothing
  , modelNodes = ""
  , modelSelected = Set.empty
  , modelNotice = Nothing
  , modelLink = ""
  , modelBackup = Set.empty
  , modelDebug = Nothing
  , modelPhoneCall = phoneCall False
  , modelCalls = []
  }
  where profile = clientProfile initialClient

-- | Number of messages kept in memory for each closed chat, and the page size
-- loaded when scrolling back.
chatPage :: Int
chatPage = 100

-- | Maximum number of recent calls loaded from the store for the Calls tab.
callsShown :: Int
callsShown = 100

-- | Return the open chat and its oldest loaded message if there is older
-- history in the store to load.
pageBefore :: Model -> Maybe (Client.Chat, MessageId)
pageBefore model = case modelScreen model of
  Chat cid | Just c <- Map.lookup cid (clientContacts client), contactEarlier c, m : _ <- contactMessages c ->
    Just (Client.FriendChat cid, messageId m)
  GroupChat gid | Just g <- Map.lookup gid (clientGroups client), groupEarlier g, e : _ <- groupEntries g ->
    Just (Client.GroupChat gid, entryId e)
  _ -> Nothing
  where client = modelClient model

update :: Event -> Model -> (Model, [Command])
update event model = measuring . leaving $ case event of
  ClientEvent e@(Client.Tick _) -> told e model
    { modelSought = modelSought model >>= \(found, n) -> if n > 1 then Just (found, n - 1) else Nothing }
  ClientEvent e -> told e model
  -- A notification can open the chat that is already open. Go to the new message
  -- then.
  Open screen -> reading $ opened screen (if screen == modelScreen model then toEnd model else model)
    { modelScreen = screen, modelDrawer = False, modelNotice = Nothing, modelSelected = Set.empty
    , modelAway = False, modelUnseen = 0
    -- Keep the private recipient when switching between a group chat and its
    -- details screen.
    , modelPrivateTo = case (modelScreen model, screen) of
        (GroupDetails a, GroupChat b) | a == b -> modelPrivateTo model
        (GroupChat a, GroupDetails b) | a == b -> modelPrivateTo model
        _                                      -> Nothing }
  LinkEdited link -> only model { modelLink = link, modelNotice = Nothing }
  CallsLoaded loaded -> only model { modelCalls = loaded }
  ToggleBackup pid -> only model
    { modelBackup = (if Set.member pid (modelBackup model) then Set.delete else Set.insert) pid (modelBackup model) }
  Back -> reading $ fromMaybe model (back model { modelNotice = Nothing })
  Notify notice -> only model { modelNotice = Just notice }
  OpenDrawer -> only model { modelDrawer = True }
  DraftChanged draft time -> case openChat model of
    Just chat@(Client.FriendChat cid) | not (Text.null (Text.strip draft)) ->
      let (drafted, commands) = told (Client.SetDraft chat draft) model
      in (commands <>) <$> told (Client.Typing cid time) drafted
    chat -> maybe (only model) (\c -> told (Client.SetDraft c draft) model) chat
  Send time -> case openChat model of
    Just chat@(Client.GroupChat gid)
      | Just key <- modelPrivateTo model ->
          if isJust (Map.lookup gid (clientGroups client) >>= Map.lookup key . groupMembers)
            then sending chat (Client.SendPrivately gid key time)
            else only model { modelNotice = Just (Problem privateGone) }
    Just chat -> sending chat (Client.Send chat time)
    Nothing -> only model
  FriendNameEdited name -> only model { modelFriendName = name }
  ApplyFriendName
    | Details cid <- modelScreen model -> told (Client.NicknameFriend cid (modelFriendName model)) model
    | otherwise -> only model
  NicknameChanged nickname -> only model { modelNickname = nickname }
  StatusChanged status -> only model { modelStatus = status }
  DeviceNameChanged name -> only model { modelDeviceName = name }
  ApplyProfile
    | Nothing <- profileError (modelNickname model) (modelStatus model) (modelDeviceName model) ->
        let (changed, commands) = told (Client.ChangeProfile (modelNickname model) (modelStatus model)) model
            name = Text.strip (modelDeviceName model)
        in if maybe True ((== name) . Linked.deviceName (modelDevice model)) (clientLinked client)
             then (changed, commands)
             else (commands ++) <$> told (Client.NameDevice (if name == modelDevice model then "" else name)) changed
    | otherwise -> only model
  AddressChanged address -> only model { modelAddress = withoutScheme (Text.strip address), modelAddError = Nothing }
  RequestChanged request -> only model { modelRequest = request }
  AddFriend
    | mayAdd model ->
        told (Client.AddFriend address (if Text.null (Text.strip request) then requestMessage (clientProfile client) else request))
          model { modelScreen = Chat (ContactId (Text.toUpper (Text.take 64 address))), modelAddress = "" }
    | otherwise -> only model
    where
      address = modelAddress model
      request = modelRequest model
  Select i -> only model
    { modelSelected = (if Set.member i (modelSelected model) then Set.delete else Set.insert) i (modelSelected model) }
  Unselect -> only model { modelSelected = Set.empty }
  ScrolledAway away
    | away -> only model { modelAway = True }
    | otherwise -> reading model { modelAway = False, modelUnseen = 0 }
  JumpToEnd -> only (toEnd model)
  FindQuote i
    | Just chat <- openChat model, said <- saidIn client chat
    , quote : _ <- [q | (j, _, body) <- said, j == i, (True, q) <- textParts body] ->
        only $ case originalOf said i quote of
          Just (j, _, _) -> model { modelJump = jumping (Just (messageKey j)) model, modelSought = Just (Just j, soughtTicks) }
          Nothing        -> model { modelSought = Just (Nothing, soughtTicks) }
    | otherwise -> only model
  NodesEdited nodes -> only model { modelNodes = nodes }
  ApplyNodes -> told (Client.SetDevice (clientDevice client) { settingNodes = Text.strip (modelNodes model) }) model
  Reply i -> case openChat model of
    Just chat -> told (Client.ReplyTo chat i) model { modelSelected = Set.empty }
    Nothing   -> only model
  CancelReply -> case openChat model of
    Just chat -> told (Client.CancelReply chat) model
    Nothing   -> only model
  ForwardTo target time -> case modelScreen model of
    Forward _ chosen | Map.member target (clientContacts client) ->
      told (Client.Forward chosen target time) model { modelScreen = Chat target, modelSelected = Set.empty }
    _ -> only model
  StartCall time camera -> case modelScreen model of
    Chat cid -> told (Client.StartCall cid time camera) model
    _        -> only model
  ShowCall -> only (phoned (\c -> c { callHidden = False }) model { modelNotice = Nothing })
  FlipCamera -> only (phoned (\c -> c { callBackCamera = not (callBackCamera c) }) model)
  RoutesChanged route routes -> only (phoned (\c -> c { callRoute = route, callRoutes = routes }) model)
  Leave -> first (phoned (\c -> c { callHidden = True })) (update (Open Contacts) model)
  FullScreenChecked allowed -> only model { modelFullScreen = allowed }
  NotificationsChecked allowed -> only model { modelNotifies = allowed }
  -- Clear any notice, since it referred to the previous profile list.
  ProfilesChanged accounts -> only model { modelProfiles = accounts, modelNotice = Nothing }
  ProxyKindChosen kind -> only model { modelProxyKind = kind, modelNotice = Nothing }
  ProxyHostChanged host -> only model { modelProxyHost = Text.strip host, modelNotice = Nothing }
  ProxyPortChanged port -> only model { modelProxyPort = Text.strip port, modelNotice = Nothing }
  ApplyProxy -> case editedProxy model of
    Left why -> only model { modelNotice = Just (Problem why) }
    Right proxy ->
      told (Client.SetDevice (clientDevice client) { settingProxy = proxy }) model { modelScreen = SettingsScreen }
  Shown shown
    | shown -> reading model { modelShown = True }
    | otherwise -> only model { modelShown = False }
  PasswordChanged password -> only model { modelPassword = password }
  AnswerInvite cid gid join
    | Map.member (cid, gid) (clientInvites client) ->
        told (Client.AnswerInvite cid gid (if join then Just (modelPassword model) else Nothing))
          model { modelScreen = if join then GroupChat gid else Contacts, modelPassword = "" }
    | otherwise -> only model
  PrivatelyTo to -> only model { modelPrivateTo = to }
  PeerLimitEdited limit -> only model { modelPeerLimit = limit }
  GroupPasswordEdited password -> only model { modelGroupPassword = password }
  ApplyGroupSettings -> case modelScreen model of
    GroupDetails gid
      | Just g <- Map.lookup gid (clientGroups client), Just settings <- groupSettings g ->
          case readMaybe (Text.unpack (Text.strip (modelPeerLimit model))) :: Maybe Integer of
            Just limit | limit > 0 && limit < 65536
                       , BS.length (Text.encodeUtf8 (modelGroupPassword model)) <= Tox.maxPasswordSize ->
              told (Client.ChangeSettings gid settings { Tox.groupPeerLimit = fromIntegral limit
                                                       , Tox.groupPassword = Text.encodeUtf8 (modelGroupPassword model) })
                model { modelNotice = Nothing }
            _ -> only model { modelNotice = Just (Problem "Member limit must be between 1 and 65535, and password must be at most 32 bytes") }
    _ -> only model
  TopicEdited topic -> only model { modelTopic = topic }
  ApplyTopic -> case modelScreen model of
    GroupDetails gid
      | Just g <- Map.lookup gid (clientGroups client), groupPhase g == InGroup, groupMayTopic g ->
          told (Client.SetTopic gid (modelTopic model)) model
    _ -> only model
  ShowEveryone -> only model { modelEveryone = True }
  FoundingChosen founding -> only model { modelFounding = founding }
  GroupNameEdited name -> only model { modelGroupName = name }
  Found
    | Nothing <- foundingError (modelFounding model) (modelGroupName model) ->
        -- Our own Tox tells us when the group is created. Linked devices don't
        -- get that event, so go back to the chats.
        told (Client.Found (modelFounding model) (modelGroupName model)) model
          { modelNotice = Nothing, modelScreen = if isJust (clientLinked client) then Contacts else modelScreen model }
    | otherwise -> only model
  ChatIdEdited chatId -> only model { modelChatId = Text.toUpper (Text.strip chatId) }
  JoinPublic
    | not (Text.null chatId), Nothing <- chatIdError chatId ->
        told (Client.JoinPublic (GroupId chatId) (modelPassword model))
          model { modelScreen = GroupChat (GroupId chatId), modelChatId = "", modelPassword = "" }
    | otherwise -> only model
    where chatId = modelChatId model
  JoinAgain gid
    | isNothing (passwordError (modelPassword model)) ->
        told (Client.JoinPublic gid (modelPassword model)) model { modelPassword = "" }
    | otherwise -> only model
  where
    client = modelClient model
    only m = (m, [])
    toEnd m = m { modelJump = jumping Nothing m, modelUnseen = 0 }
    jumping to m = Jump (jumpCount (modelJump m) + 1) to
    -- Drop older messages from memory when the user closes a chat.
    leaving (m, commands) = case openChat model of
      Just chat | openChat m /= Just chat -> (++) commands <$> told (Client.CloseChat chat) m
      _ -> (m, commands)
    -- Measure when the debug screen opens, and on every tick (once a second)
    -- while it stays open.
    measuring (m, commands)
      | modelScreen m == DebugScreen, event == Open DebugScreen || isTick = (m, commands ++ [MeasureDebug])
      | otherwise = (m, commands)
    isTick = case event of
      ClientEvent (Client.Tick _) -> True
      _                           -> False
    sending chat e
      | Client.drafted chat client = let (m, commands) = told e model { modelNotice = Nothing } in (toEnd m, commands)
      | otherwise = only model
    reading m = maybe (only m) (\chat -> told (Client.MarkRead chat) m) (openChat m)
    -- Strip the "tox:" prefix that QR codes and links include.
    withoutScheme a
      | Text.toLower (Text.take 4 a) == "tox:" = Text.drop 4 a
      | otherwise = a

-- | Pass an event to the client and update the UI state.
told :: Client.Event -> Model -> (Model, [Command])
told event model = (followed event model (calling model { modelClient = client, modelCaughtUp = caughtUp }), commands)
  where
    (client, commands) = Client.update (viewing model) event (modelClient model)
    caughtUp = event /= Client.Returned
      && (modelCaughtUp model || maybe False (Replica.caughtUp . Linked.linkedReplica) (clientLinked client))
    before = clientCall (modelClient model)
    -- Reset local call state (and show the call screen) when a new call starts.
    -- When a call starts, connects or ends, or our camera goes on or off, clear
    -- any notice from before that.
    calling m = case clientCall client of
      Just c | Just (key c) /= (key <$> before) -> m { modelPhoneCall = phoneCall (callVideo c), modelNotice = Nothing }
      after | (state <$> after) /= (state <$> before) -> m { modelNotice = Nothing }
      _ -> m
    key c = (callContact c, callStarted c)
    state c = (callPhase c, callCamera c)

-- | Update UI state after the client processes an event.
followed :: Client.Event -> Model -> Model -> Model
followed event old new = case event of
  Client.ToxRefused refusal -> new { modelNotice = Just (Problem (refused refusal)) }
  Client.InviteSent {} -> new { modelNotice = Just (News "Invite sent") }
  Client.Stage {} -> new { modelNotice = Nothing }
  Client.Measured report -> new { modelDebug = Just report }
  Client.AddFailed address reason -> new { modelScreen = AddScreen, modelAddress = address, modelAddError = Just (notAdded reason) }
  Client.Received cid _ _ _ -> unseen (Chat cid)
  Client.GroupReceived gid _ _ _ _ _ -> unseen (GroupChat gid)
  Client.GroupFileShared gid _ _ _ _ -> unseen (GroupChat gid)
  Client.PrivateReceived gid _ _ _ _ -> unseen (GroupChat gid)
  Client.CallElsewhere _
    | Just c <- clientCall (modelClient old), callPhase c /= Ringing -> new { modelNotice = Just (Problem "Another profile already has an active call") }
  Client.GroupCreated gid _ _ _ -> new { modelScreen = GroupChat gid }
  Client.DeleteContact {} -> new { modelScreen = Contacts }
  Client.DeleteGroup {} -> new { modelScreen = Contacts }
  -- Linked devices don't get a local InviteSent event (our own Tox reports the
  -- result directly), so show the notice right away.
  Client.InviteFriend {} | isJust (clientLinked (modelClient new)) -> new { modelNotice = Just (News "Invite sent") }
  _ -> new
  where
    unseen screen
      | modelScreen new == screen && modelAway new = new { modelUnseen = modelUnseen new + 1 }
      | otherwise = new

refused :: Client.Refusal -> Text
refused = \case
  Client.TopicRefused _                -> "You can't change this group's topic"
  Client.FoundingRefused NewConference -> "Couldn't create the conference"
  Client.FoundingRefused _             -> "Couldn't create the group"
  Client.InviteRefused {}              -> "Couldn't invite them right now"
  Client.ModerationRefused _ _ refusal -> "Moderation action failed: " <> Text.pack (show refusal)
  Client.SettingRefused _              -> "Couldn't apply a group setting"

notAdded :: Maybe Tox.AddFriendError -> Text
notAdded = \case
  Nothing                 -> "Not a valid Tox ID"
  Just Tox.MessageEmpty   -> "The message can't be empty"
  Just Tox.MessageTooLong -> "The message is too long"
  Just Tox.OwnKey         -> "This is your own Tox ID"
  Just Tox.AlreadyFriend  -> "Already a contact"

viewing :: Model -> Client.Viewing
viewing model = Client.Viewing
  { Client.viewingChat = openChat model
  , Client.viewingShown = modelShown model
  , Client.viewingEnd = not (modelAway model)
  , Client.viewingPage = chatPage
  , Client.viewingTime = modelTime model
  , Client.viewingDevice = modelDevice model
  }

-- | Check whether we have all messages from before hTox was opened. Only linked
-- profiles get them from a home.
upToDate :: Model -> Bool
upToDate model = modelCaughtUp model || isNothing (clientLinked (modelClient model))

openChat :: Model -> Maybe Client.Chat
openChat model = case modelScreen model of
  Chat cid      -> Just (Client.FriendChat cid)
  GroupChat gid -> Just (Client.GroupChat gid)
  _             -> Nothing

-- | Whether leaving the settings screen should restart Tox because the network
-- settings changed. Tox only applies them at startup, and we skip restarting
-- during a call so we don't drop it.
restartsTox :: DeviceSettings -> Model -> Bool
restartsTox started model = modelScreen model == SettingsScreen && isNothing (clientCall client)
  && network started /= network (clientDevice client)
  where
    client = modelClient model
    network d = d { settingWhileClosed = OnlyWhileOpen, settingTextSize = 100, settingPreviews = True }

chatScreen :: Client.Chat -> Screen
chatScreen = \case
  Client.FriendChat cid -> Chat cid
  Client.GroupChat gid  -> GroupChat gid

linkError :: Text -> Maybe Text
linkError link
  | Text.null (Text.strip link) = Just "Paste the pairing link from the other device"
  | isNothing (Pairing.parseLink link) = Just "Not a valid pairing link"
  | otherwise = Nothing

privateGone :: Text
privateGone = "They left the group. Your message wasn't sent."

-- | Look up the private message recipient if they're still in the group.
privateMember :: Model -> Group -> Maybe Member
privateMember model g = (`Map.lookup` groupMembers g) =<< modelPrivateTo model

-- | Build the device pairing URI if there is an active pairing code.
pairingLink :: Model -> Maybe Text
pairingLink model = (\code -> "tox:" <> profileToxId (clientProfile (modelClient model)) <> "?pair=" <> code)
  <$> (Home.homePairing =<< clientHome (modelClient model))

-- | Member limit and password for the text fields on the group page.
groupLimits :: Tox.GroupSettings -> (Text, Text)
groupLimits settings = (Text.pack (show (Tox.groupPeerLimit settings)), Text.decodeUtf8Lenient (Tox.groupPassword settings))

opened :: Screen -> Model -> Model
opened screen model = case screen of
  InviteScreen _ _ -> model { modelPassword = "" }
  GroupChat _ -> model { modelPassword = "" }
  Details cid -> model { modelFriendName = maybe "" contactNickname (Map.lookup cid (clientContacts client)) }
  GroupDetails gid | Just g <- Map.lookup gid (clientGroups client) ->
    let (limit, password) = maybe ("", "") groupLimits (groupSettings g)
    in model { modelTopic = groupTopic g, modelEveryone = False, modelPeerLimit = limit, modelGroupPassword = password }
  LinkScreen -> model { modelLink = "" }
  SettingsScreen -> model { modelNodes = settingNodes (clientDevice client) }
  UnlockScreen -> model { modelPassword = "" }
  BackupScreen -> model { modelBackup = Set.fromList (map accountId (modelProfiles model)) }
  DebugScreen -> model { modelDebug = Nothing }
  ProfileScreen -> model
    { modelNickname = profileNickname (clientProfile client)
    , modelStatus = profileStatus (clientProfile client)
    , modelDeviceName = maybe "" (Linked.deviceName (modelDevice model)) (clientLinked client)
    }
  ProxyScreen ->
    let proxy = settingProxy (clientDevice client)
    in model
      { modelProxyKind = Tox.proxyType <$> proxy
      , modelProxyHost = maybe "" (Text.pack . Tox.proxyHost) proxy
      , modelProxyPort = maybe "" (Text.pack . show . Tox.proxyPort) proxy
      }
  AddScreen -> model
    { modelAddress = "", modelRequest = "", modelAddError = Nothing
    , modelGroupName = "", modelFounding = PrivateGroup
    , modelChatId = "", modelPassword = ""
    }
  _ -> model
  where
    client = modelClient model

-- | Sizes of unbounded client collections (for the debug screen).
clientHolds :: Client -> [(Text, Int)]
clientHolds client =
  [ ("contacts", Map.size (clientContacts client))
  , ("messages", sum (map (length . contactMessages) (Map.elems (clientContacts client))))
  , ("groups", Map.size (clientGroups client))
  , ("group entries", sum (map (length . groupEntries) (Map.elems (clientGroups client))))
  , ("avatars", Map.size (clientAvatars client))
  , ("avatar bytes", sum (map BS.length (Map.elems (clientAvatars client))))
  , ("file transfers", Map.size (clientTransfers client))
  , ("staged", sum (map length (Map.elems (clientStaged client))))
  ]
  ++ maybe [] Linked.linkedHolds (clientLinked client)
  ++ maybe [] Home.homeHolds (clientHome client)

-- | Go back one screen, or return 'Nothing' on the contacts screen (where Back
-- leaves the app) or while a ringing call is shown.
back :: Model -> Maybe Model
back model
  -- We can't hide a ringing call; other calls are minimised to a banner.
  | Just c <- clientCall (modelClient model), not (callHidden (modelPhoneCall model)) =
      if callPhase c == Ringing then Nothing
      else Just (phoned (\p -> p { callHidden = True }) model)
  | modelDrawer model = Just model { modelDrawer = False }
  | modelScreen model == Contacts = Nothing
  | not (Set.null (modelSelected model)) = Just model { modelSelected = Set.empty }
  | Details cid <- modelScreen model = Just model { modelScreen = Chat cid }
  | GroupDetails gid <- modelScreen model = Just model { modelScreen = GroupChat gid }
  | InviteFriendsScreen gid <- modelScreen model = Just model { modelScreen = GroupDetails gid }
  | Forward chat _ <- modelScreen model = Just model { modelScreen = chatScreen chat }
  | MessageInfo chat _ <- modelScreen model = Just model { modelScreen = chatScreen chat }
  | modelScreen model == ProxyScreen = Just model { modelScreen = SettingsScreen }
  | modelScreen model == LinkScreen = Just model { modelScreen = NewProfileScreen }
  | modelScreen model == UnlockScreen = Just model { modelScreen = NewProfileScreen }
  | modelScreen model == DebugScreen = Just model { modelScreen = SettingsScreen }
  | modelScreen model == BackupScreen = Just model { modelScreen = SettingsScreen }
  | otherwise = Just model { modelScreen = Contacts }

-- | Unread messages and files to notify about (oldest first). Muted contacts
-- are excluded.
notifications :: UTCTime -> Client -> Map ContactId [(MessageId, Text)]
notifications now client = Map.mapMaybeWithKey lines' (unreadOf now client)
  where
    lines' cid = nonEmpty . map (\m -> (messageId m, preview (maybe False contactHideAfterZero (contact cid)) (named cid) m))
      . filter (isNothing . messageCall)
    named cid = maybe "" (contactLabel cid) (contact cid)
    contact cid = Map.lookup cid (clientContacts client)

-- | Return call history (newest first). This combines calls still in memory
-- with older ones loaded from the store, deduplicated by message ID.
callHistory :: [(ContactId, Message)] -> Client -> [(ContactId, Message, CallRecord)]
callHistory loaded client = sortOn (\(_, m, _) -> Down (messageTime m)) $ nubOrdOn (\(_, m, _) -> messageId m)
  [ (cid, m, record)
  | (cid, m) <- [(cid, m) | (cid, c) <- Map.toList (clientContacts client), m <- contactMessages c] ++ loaded
  , Just record <- [messageCall m] ]

-- | Unread group messages (with sender names) to notify about, oldest first.
-- Muted groups still notify on mentions unless mention alerts are disabled.
groupNotifications :: UTCTime -> Client -> Map GroupId [(MessageId, Text)]
groupNotifications now client = Map.mapMaybe unread (clientGroups client)
  where
    unread g
      | groupUnread g > 0 && (not (groupMuted now g) || groupMentions g) =
          let -- Private messages count as mentions.
              received = \case
                Said (Just who) kind text _ _ ->
                  let (name, said) = uttered (clientProfile client) g who (shownText False text)
                  in Just (mentions (groupNick (clientProfile client)) said, attributed name kind (shortened said))
                PrivateFrom who kind text -> Just (True, attributed (memberLabel who <> " (privately)") kind (shortened (shownText False text)))
                SharedFile (Just who) file _ -> Just (False, sharedText (Just who) file)
                _ -> Nothing
              theirs = [(i, shown) | GroupEntry _ what i <- groupEntries g, Just shown <- [received what]]
          in nonEmpty [(i, text) | (i, (mentioned, text)) <- drop (length theirs - groupUnread g) theirs, mentioned || not (groupMuted now g)]
      | otherwise = Nothing

-- | Say who shared which file in a group.
sharedText :: Maybe Member -> GroupFile -> Text
sharedText who file = maybe "You" memberLabel who <> " shared " <> fromMaybe "a file" (groupFileName file)

-- | Unread missed calls per unmuted contact. These are notified
-- separately from messages.
missedCalls :: UTCTime -> Client -> Map ContactId [MessageId]
missedCalls now = Map.mapMaybe (nonEmpty . map messageId . filter (isJust . messageCall)) . unreadOf now

-- | Unread incoming messages per unmuted contact, oldest first. Among call
-- records, only missed calls are included.
unreadOf :: UTCTime -> Client -> Map ContactId [Message]
unreadOf now client = Map.mapMaybe unread (clientContacts client)
  where
    unread c
      | contactUnread c > 0 && not (muted now c) =
          let theirs = filter unreadable (contactMessages c)
          in Just (drop (length theirs - contactUnread c) theirs)
      | otherwise = Nothing
    unreadable m = not (messageMine m) && maybe True recordMissed (messageCall m)

nonEmpty :: [a] -> Maybe [a]
nonEmpty xs = if null xs then Nothing else Just xs
