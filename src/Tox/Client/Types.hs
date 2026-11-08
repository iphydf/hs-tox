{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Types for Tox client contacts, messages, groups, invites, calls, profile,
-- and settings.
module Tox.Client.Types
  ( ContactId (..)
  , toxIdLength
  , toxId
  , unhex
  , Identity (..)
  , MessageId (..)
  , Ids (..)
  , nextId
  , unused
  , Delivery (..)
  , Message (..)
  , inUse
  , CallRecord (..)
  , Attachment (..)
  , FileState (..)
  , FileRef (..)
  , autoAccepted
  , Staged (..)
  , AccountSettings (..)
  , DeviceSettings (..)
  , WhileClosed (..)
  , Toxcore (..)
  , Contact (..)
  , loadedMessages
  , everyMessage
  , Mute (..)
  , muted
  , contactOwnName
  , mutedBy
  , GroupId (..)
  , Chat (..)
  , Member (..)
  , GroupPhase (..)
  , GroupKind (..)
  , Group (..)
  , loadedEntries
  , everyEntry
  , newGroup
  , groupKept
  , groupReached
  , groupMaySpeak
  , MemberAction (..)
  , memberActions
  , GroupEntry (..)
  , entryInUse
  , entryText
  , entrySender
  , Happening (..)
  , GroupFile (..)
  , groupFileName
  , plainName
  , Invite (..)
  , Founding (..)
  , groupMuted
  , mentions
  , memberLabel
  , noticeText
  , groupNick
  , Profile (..)
  , ProfileId (..)
  , Account (..)
  , Connection (..)
  , Call (..)
  , callTarget
  , newCall
  , CallPhase (..)
  , Glare (..)
  , glareDelay
  , glareWait
  , meeting
  , ringTimeout
  , typingPause
  , shownMessage
  , shownText
  , textParts
  , unquoted
  ) where

import           Control.Applicative      ((<|>))
import qualified Crypto.Hash.SHA256       as SHA256
import           Data.Bits                (shiftR, xor)
import qualified Data.ByteString          as BS
import qualified Data.ByteString.Base16   as Base16
import           Data.Char                (GeneralCategory (..),
                                           generalCategory, isAlphaNum)
import           Data.Either              (fromRight)
import           Data.Int                 (Int64)
import qualified Data.List.NonEmpty       as NonEmpty
import           Data.Map.Strict          (Map)
import qualified Data.Map.Strict          as Map
import           Data.Maybe               (fromMaybe, isJust, isNothing)
import           Data.Text                (Text)
import qualified Data.Text                as Text
import qualified Data.Text.Encoding       as Text
import           Data.Time                (NominalDiffTime, UTCTime)
import           Data.Word                (Word32, Word64)
import qualified Tox.Client.Toxcore       as Tox
import           Tox.Client.Toxcore       (GroupKind (..), Toxcore (..))
import           Tox.Client.Toxcore.Saved (canSpeak)
import qualified Tox.Share.Info           as Info
import           Tox.Share.Info           (Info)

-- | Friend's public key in upper case hex.
newtype ContactId = ContactId Text
  deriving (Eq, Ord, Read, Show)

toxIdLength :: Int
toxIdLength = 76

-- | Make a Tox ID from a public key and nospam in hex, with the checksum.
toxId :: Text -> Text -> Text
toxId key nospam = Text.toUpper (address <> hex (checksum (unhex address)))
  where address = key <> nospam

-- | Compute the 2-byte checksum: the XOR of all the even bytes, and of all the
-- odd ones.
checksum :: BS.ByteString -> BS.ByteString
checksum bytes = BS.pack [foldr xor 0 evens, foldr xor 0 odds]
  where
    indexed = zip [0 :: Int ..] (BS.unpack bytes)
    evens = [b | (i, b) <- indexed, even i]
    odds = [b | (i, b) <- indexed, odd i]

hex :: BS.ByteString -> Text
hex = Text.decodeUtf8 . Base16.encode

-- | Decode hex. Returns empty bytes if the input is invalid.
unhex :: Text -> BS.ByteString
unhex = fromRight BS.empty . Base16.decode . Text.encodeUtf8

data Identity = Identity
  { identitySecretKey :: BS.ByteString
  , identityNospam    :: Word32
  } deriving (Eq, Show)

-- | A 32-byte message ID from 'Ids' or from a linked account event.
newtype MessageId = MessageId BS.ByteString
  deriving (Eq, Ord, Show)

-- | Deterministic generator for unique profile message IDs without runtime
-- randomness.
data Ids = Ids
  { idsSeed :: BS.ByteString
    -- ^ Random seed generated when the profile is created.
  , idsUsed :: Word64
  } deriving (Eq, Show)

-- | Compute the next ID as the SHA-256 of the seed and counter.
nextId :: Ids -> MessageId
nextId (Ids seed used) = MessageId (SHA256.hash (seed <> BS.pack [fromIntegral (used `shiftR` s) | s <- [56, 48 .. 0 :: Int]]))

-- | Infinite list of upcoming IDs in order.
unused :: Ids -> [MessageId]
unused ids = nextId ids : unused ids { idsUsed = idsUsed ids + 1 }

data Delivery
  = Pending
  | Sent
  | Delivered
  | Failed Text
    -- ^ The home refused delivery for this reason.
  deriving (Eq, Show)

data Message = Message
  { messageMine      :: Bool
  , messageText      :: Text
    -- ^ File name for files.
  , messageTime      :: UTCTime
  , messageDelivery  :: Delivery
    -- ^ Always 'Delivered' for incoming messages.
  , messageFile      :: Maybe Attachment
  , messageCall      :: Maybe CallRecord
    -- ^ 'messageTime' is when it started ringing.
  , messageParts     :: Int
    -- ^ Number of 'parts' confirmed by the friend.
  , messageDelivered :: Maybe UTCTime
    -- ^ Optional time when the friend received all message parts.
  , messageKind      :: Tox.MessageType
  , messageId        :: MessageId
  } deriving (Eq, Show)

-- | Check if a message is still active. Outgoing messages remain active until
-- delivered and resending finishes. Unfinished file transfers also remain
-- active. Chats retain active messages in memory.
inUse :: Message -> Bool
inUse m = (messageMine m && isNothing (messageFile m) && isNothing (messageCall m) && messageDelivery m /= Delivered)
  || maybe False ((`elem` [Waiting, Moving, Interrupted]) . attachmentState) (messageFile m)

data CallRecord = CallRecord
  { recordVideo    :: Bool
  , recordDuration :: Maybe NominalDiffTime
    -- ^ Nothing if nobody answered.
  , recordMissed   :: Bool
    -- ^ True if we missed an incoming call.
  } deriving (Eq, Show)

data Attachment = Attachment
  { attachmentSize  :: Word64
  , attachmentPath  :: FilePath
    -- ^ Write incoming file data to this path.
  , attachmentDone  :: Word64
    -- ^ Total bytes sent or received.
  , attachmentState :: FileState
  , attachmentId    :: Maybe BS.ByteString
    -- ^ Tox file ID, used to resume if the file is offered again. 'Nothing'
    -- for files saved before we stored the ID.
  } deriving (Eq, Show)

data FileState
  = Waiting
    -- ^ Await acceptance from the friend (outgoing) or the user (incoming).
  | Moving
  | Complete
  | Interrupted
    -- ^ A disconnect or restart interrupted an incoming transfer. Resume when
    -- the friend re-offers.
  | Cancelled
    -- ^ Cancelled by either side or interrupted without resume support.
  deriving (Eq, Show)

-- | Tox file number valid while the friend is online.
data FileRef = Sending Word64 | Receiving Word64
  deriving (Eq, Ord, Show)

-- | Default auto-accept size limit for incoming files (in bytes).
autoAccepted :: Word64
autoAccepted = 4 * 1024 * 1024

-- | An item queued to send with a chat draft.
data Staged
  = StagedFile FilePath Text Word64 BS.ByteString
    -- ^ Path of our copy, name, size, and a new file ID.
  | StagedPlace Double Double
  deriving (Eq, Show)

-- | Account-wide configuration common to all linked devices.
data AccountSettings = AccountSettings
  { settingAutoAccept :: Word64
    -- ^ Auto-accept incoming files up to this byte size (0 disables).
  , settingTyping     :: Bool
    -- ^ Tell friends when we're typing, and show when they are.
  } deriving (Eq, Show)

-- | Settings for this device only. Changes apply when Tox restarts.
data DeviceSettings = DeviceSettings
  { settingUdp         :: Bool
  , settingIpv6        :: Bool
  , settingLan         :: Bool
  , settingWhileClosed :: WhileClosed
  , settingProxy       :: Maybe Tox.Proxy
    -- ^ For TCP relays. UDP and local discovery are off with a proxy.
  , settingToxcore     :: Toxcore
  , settingTextSize    :: Int
    -- ^ Text size in percent of the system size.
  , settingNodes       :: Text
    -- ^ The user's own bootstrap nodes. See 'Tox.Client.Nodes.ownNodes'.
  , settingPreviews    :: Bool
    -- ^ Let homes put names and messages into encrypted pushes. Only iPhones
    -- need this, because they can't start the app for a push.
  } deriving (Eq, Show)

-- | Choose to stay online while the app is closed, or not.
data WhileClosed
  = StayOnline
    -- ^ Keep running in the background, and start on boot.
  | WakeThrough Text
    -- ^ Go offline. The home wakes linked profiles through this push app
    -- (by package) when something arrives.
  | OnlyWhileOpen
  deriving (Eq, Show)

data Contact = Contact
  { contactName          :: Maybe Text
  , contactOnline        :: Bool
  , contactMessages      :: [Message]
    -- ^ Oldest first.
  , contactUnread        :: Int
  , contactRequest       :: Maybe (Text, Text)
    -- ^ Our friend request (Tox ID and message) until they're first online.
    -- Tox forgets it on restart, so we send it again.
  , contactStatusMessage :: Text
  , contactStatus        :: Tox.UserStatus
  , contactMute          :: Maybe Mute
  , contactAvatar        :: Maybe BS.ByteString
    -- ^ Avatar hash in 'clientAvatars'.
  , contactPictures      :: Maybe Text
    -- ^ Convert outgoing pictures to this format if set.
  , contactHideAfterZero :: Bool
    -- ^ Replace text after a zero byte with a byte count.
  , contactNickname      :: Text
    -- ^ Name the user gave this friend (empty if unset). It stays on this
    -- device. History and account sync use 'contactName'.
  , contactEarlier       :: Bool
    -- ^ True if older messages exist in storage.
  , contactAside         :: [Message]
    -- ^ Messages from before 'contactMessages' that are still in use, or that
    -- changed in the last update. The next update drops the others.
  } deriving (Eq, Show)

-- | Get all messages of a chat that are in memory, oldest first.
loadedMessages :: Contact -> [Message]
loadedMessages c = contactAside c ++ contactMessages c

-- | Change messages in memory.
everyMessage :: (Message -> Message) -> Contact -> Contact
everyMessage f c = c { contactAside = map f (contactAside c), contactMessages = map f (contactMessages c) }

data Mute = MutedUntil UTCTime | MutedAlways
  deriving (Eq, Show)

muted :: UTCTime -> Contact -> Bool
muted now = mutedBy now . contactMute

-- | Name set by the contact. Falls back to the start of the public key.
contactOwnName :: ContactId -> Contact -> Text
contactOwnName (ContactId key) = fromMaybe (Text.take 8 key) . contactName

mutedBy :: UTCTime -> Maybe Mute -> Bool
mutedBy now = \case
  Just (MutedUntil end) -> now < end
  Just MutedAlways      -> True
  Nothing               -> False

-- | Chat ID in uppercase hex, rather than the group number (Tox reassigns
-- group numbers on each restart).
newtype GroupId = GroupId Text
  deriving (Eq, Ord, Read, Show)

data Chat = FriendChat ContactId | GroupChat GroupId
  deriving (Eq, Ord, Read, Show)

-- | A group member. The key is in hex, as used in that group.
data Member = Member
  { memberKey  :: Text
  , memberName :: Text
  } deriving (Eq, Show)

data GroupPhase
  = Joining
    -- ^ Waiting for group state from peers (including after a restart).
  | InGroup
  | Refused Tox.JoinFail
  | Kicked
  | Gone
    -- ^ We left the group, but the chat history is kept.
  deriving (Eq, Show)

-- | A group or conference, keyed by the chat ID or the conference ID.
data Group = Group
  { groupName     :: Text
  , groupKind     :: GroupKind
  , groupPhase    :: GroupPhase
  , groupEntries  :: [GroupEntry]
    -- ^ Oldest first.
  , groupUnread   :: Int
  , groupMembers  :: Map Text Member
    -- ^ Members indexed by public key in uppercase hex (not saved).
  , groupSaved    :: Maybe BS.ByteString
    -- ^ Last saved state blob from Tox, used to rejoin.
  , groupMute     :: Maybe Mute
  , groupMentions :: Bool
    -- ^ Notify about messages mentioning us while muted (on by default).
  , groupPictures :: Maybe Text
    -- ^ Convert outgoing group pictures to this format if set.
  , groupTopic    :: Text
  , groupMayTopic :: Bool
    -- ^ Whether we are allowed to set the topic. Not saved.
  , groupSince    :: Maybe UTCTime
    -- ^ When we last joined. Tox reports existing members as joining while it
    -- discovers them. Not saved. After a restart, this is 'Nothing' until Tox finds
    -- another member.
  , groupRoles    :: Map Text Tox.Role
    -- ^ Not saved.
  , groupStatuses :: Map Text Tox.UserStatus
    -- ^ Members who are away or busy. Not saved.
  , groupSelfRole :: Maybe Tox.Role
    -- ^ Not saved.
  , groupSelfKey  :: Maybe Text
    -- ^ Our own key in this group. Not saved.
  , groupSettings :: Maybe Tox.GroupSettings
    -- ^ Founder settings (not saved).
  , groupRelayBot :: Maybe Text
    -- ^ Relay bot public key; display bot messages under each relayed name.
  , groupEarlier  :: Bool
    -- ^ True if older entries exist in storage.
  , groupAside    :: [GroupEntry]
    -- ^ Entries from before 'groupEntries' (see 'contactAside'). A member can
    -- also send us such old messages from its history.
  } deriving (Eq, Show)

-- | Get all entries of a group that are in memory, oldest first.
loadedEntries :: Group -> [GroupEntry]
loadedEntries g = groupAside g ++ groupEntries g

-- | Change entries in memory.
everyEntry :: (GroupEntry -> GroupEntry) -> Group -> Group
everyEntry f g = g { groupAside = map f (groupAside g), groupEntries = map f (groupEntries g) }

newGroup :: Text -> GroupKind -> GroupPhase -> Group
newGroup name kind phase = Group
  { groupName = name, groupKind = kind, groupPhase = phase, groupEntries = [], groupUnread = 0
  , groupMembers = Map.empty, groupSaved = Nothing, groupMute = Nothing, groupMentions = True, groupPictures = Nothing, groupTopic = ""
  , groupMayTopic = False, groupSince = Nothing, groupRoles = Map.empty, groupStatuses = Map.empty, groupSelfRole = Nothing, groupSelfKey = Nothing
  , groupSettings = Nothing, groupRelayBot = Nothing, groupEarlier = False, groupAside = [] }

-- | Check if Tox has the group. After a wrong password, we can enter another one.
-- After other refusals, Tox only keeps a group with a saved state.
groupKept :: Group -> Bool
groupKept g = case groupPhase g of
  Refused Tox.JoinFailBadPassword -> True
  Refused _                       -> isJust (groupSaved g)
  phase                           -> phase `elem` [Joining, InGroup]

-- | Check if we joined or created the group since we started.
groupReached :: Group -> Bool
groupReached g = groupPhase g == InGroup && isJust (groupSince g)

-- | Check if we can write to the whole group. Observers can't, and the founder can
-- silence other members too.
groupMaySpeak :: Group -> Bool
groupMaySpeak g = maybe True (canSpeak (maybe Tox.VoiceAll Tox.groupVoice (groupSettings g))) (groupSelfRole g)

-- | Moderation actions following toxcore rules. Founders can modify or kick
-- any non-founder, and moderators can modify or kick users and observers.
data MemberAction = MakeModerator | MakeUser | MakeObserver | Kick
  deriving (Eq, Show)

memberActions :: Maybe Tox.Role -> Tox.Role -> [MemberAction]
memberActions ours theirs = case ours of
  Just Tox.Founder | theirs /= Tox.Founder ->
    [MakeModerator | theirs /= Tox.Moderator] ++ [MakeUser | theirs /= Tox.User]
      ++ [MakeObserver | theirs /= Tox.Observer] ++ [Kick]
  Just Tox.Moderator | theirs `elem` [Tox.User, Tox.Observer] ->
    [MakeUser | theirs /= Tox.User] ++ [MakeObserver | theirs /= Tox.Observer] ++ [Kick]
  _ -> []

data GroupEntry = GroupEntry
  { entryTime :: UTCTime
  , entryWhat :: Happening
  , entryId   :: MessageId
  } deriving (Eq, Show)

-- | Check if a group entry is still pending. Outgoing messages remain active
-- until sent after joining the group. Files remain active while they move, or
-- while we don't know what they are.
entryInUse :: GroupEntry -> Bool
entryInUse e = case entryWhat e of
  Said Nothing _ _ Pending _ -> True
  PrivateTo _ _ _ Pending    -> True
  SharedFile who file _      -> isJust who && isNothing (groupFileInfo file) || (attachmentState <$> groupFileData file) == Just Moving
  _                          -> False

-- | Get the text of a group message for replying, copying, or forwarding.
entryText :: GroupEntry -> Maybe Text
entryText e = case entryWhat e of
  Said _ _ body _ _    -> Just (shownText False body)
  PrivateFrom _ _ body -> Just (shownText False body)
  PrivateTo _ _ body _ -> Just (shownText False body)
  _                    -> Nothing

-- | Get the sender of a message or file in a group (Nothing inside means us).
-- Other entries have no sender.
entrySender :: GroupEntry -> Maybe (Maybe Member)
entrySender e = case entryWhat e of
  Said who _ _ _ _    -> Just who
  PrivateFrom who _ _ -> Just (Just who)
  PrivateTo {}        -> Just Nothing
  SharedFile who _ _  -> Just who
  _                   -> Nothing

data Happening
  = Said (Maybe Member) Tox.MessageType Text Delivery (Maybe Word32)
    -- ^ Nothing means we sent the message. Outgoing messages only change from
    -- 'Pending' to 'Sent' (groups never confirm). The optional Tox message ID
    -- supports history sync.
  | PrivateFrom Member Tox.MessageType Text
  | PrivateTo Member Tox.MessageType Text Delivery
  | Moderated (Maybe Member) (Maybe Member) Tox.Moderation
    -- ^ Actor and target member. Nothing means us.
  | Arrived Member
  | Departed Member
  | TopicSet (Maybe Member) Text
    -- ^ 'Nothing' denotes the local user.
  | Noted Text
    -- ^ Notice from the linked home.
  | SharedFile (Maybe Member) GroupFile (Maybe Word32)
    -- ^ A file shared in the group (Nothing means us) and the announcement Tox
    -- message ID.
  deriving (Eq, Show)

-- | Return the member name, or fall back to a key prefix (or "Someone").
memberLabel :: Member -> Text
memberLabel m
  | not (Text.null (memberName m)) = memberName m
  | not (Text.null (memberKey m)) = Text.take 8 (memberKey m)
  | otherwise = "Someone"

-- | Format a non-message group event as a notice line (joins, leaves, topic
-- changes, and moderation).
noticeText :: Happening -> Maybe Text
noticeText = \case
  Arrived who -> Just (memberLabel who <> " joined")
  Departed who -> Just (memberLabel who <> " left")
  TopicSet who topic -> Just (maybe "You" memberLabel who <> " set the topic: " <> topic)
  Noted t -> Just t
  Moderated by whom m -> Just $ maybe "You" memberLabel by <> case m of
    Tox.ModKick      -> " removed " <> target
    Tox.ModModerator -> " made " <> target <> " a moderator"
    Tox.ModUser      -> " made " <> target <> " a member"
    Tox.ModObserver  -> " made " <> target <> " an observer"
    where target = maybe "you" memberLabel whom
  _ -> Nothing

-- | A file shared in a group. We only download it when asked to.
data GroupFile = GroupFile
  { groupFileId    :: BS.ByteString
    -- ^ SHA1 hash of file info.
  , groupFileInfo  :: Maybe Info
    -- ^ Set once the file info arrives. We keep it so the file can still be
    -- downloaded after a restart.
  , groupFileData  :: Maybe Attachment
    -- ^ Set after file info arrives. Stays 'Waiting' until downloaded.
  , groupFileRate  :: Double
    -- ^ Download rate in bytes per second while downloading.
  , groupFileLabel :: Maybe Text
    -- ^ Fallback filename for a linked device file when metadata is absent.
  } deriving (Eq, Show)

groupFileName :: GroupFile -> Maybe Text
groupFileName f = (plainName . Text.decodeUtf8Lenient . Info.name <$> groupFileInfo f) <|> groupFileLabel f

-- | Clean the name of a file from somebody else. Some names contain line breaks.
-- Others reverse a part of the text, to make a program look like a picture.
plainName :: Text -> Text
plainName name = if Text.null plain then "file" else plain
  where
    plain = Text.strip (Text.map spaced (Text.filter (`notElem` turning) name))
    spaced c = if generalCategory c `elem` [Control, LineSeparator, ParagraphSeparator] then ' ' else c
    turning = "\x061C\x200E\x200F" ++ ['\x202A' .. '\x202E'] ++ ['\x2066' .. '\x2069']

data Invite = Invite
  { inviteKind     :: GroupKind
  , inviteName     :: Text
    -- ^ Empty for conferences.
  , inviteData     :: BS.ByteString
    -- ^ Raw invite payload from Tox (needed to accept).
  , inviteAnswered :: Maybe Text
    -- ^ Password saved after accepting, pending until the friend connects.
  } deriving (Eq, Show)

-- | Private groups are joined by invite, public ones also by chat ID.
-- Conferences are for older clients.
data Founding = PrivateGroup | PublicGroup | NewConference
  deriving (Eq, Ord, Show, Enum, Bounded)

groupMuted :: UTCTime -> Group -> Bool
groupMuted now = mutedBy now . groupMute

-- | Check whether the text contains the name as a whole word, ignoring case.
-- Word characters are letters, digits, and underscores.
mentions :: Text -> Text -> Bool
mentions name text
  | Text.null needle = False
  | otherwise = any whole (Text.breakOnAll needle haystack)
  where
    needle = Text.toCaseFold (Text.strip name)
    haystack = Text.toCaseFold text
    whole (before, rest) = not (wordy (Text.takeEnd 1 before))
      && not (wordy (Text.take 1 (Text.drop (Text.length needle) rest)))
    wordy = Text.any (\c -> isAlphaNum c || c == '_')

-- | Return the non-empty nickname for groups (Tox rejects empty names).
groupNick :: Profile -> Text
groupNick p = if Text.null (Text.strip (profileNickname p)) then "Tox User" else profileNickname p

data Profile = Profile
  { profileNickname :: Text
  , profileStatus   :: Text
  , profileAway     :: Tox.UserStatus
  , profileToxId    :: Text
  , profileAvatar   :: Maybe BS.ByteString
    -- ^ Local avatar hash.
  } deriving (Eq, Show)

-- | Database ID of an account.
newtype ProfileId = ProfileId Int64
  deriving (Eq, Ord, Show)

data Account = Account
  { accountId   :: ProfileId
  , accountName :: Text
  , accountKey  :: Text
    -- ^ Public key in hex. Empty until Tox generates its keys.
  } deriving (Eq, Show)

-- | Ordered from worst to best.
data Connection = Offline | ViaTcp | ViaUdp
  deriving (Eq, Ord, Show)

-- | The current call. There's at most one.
data Call = Call
  { callContact   :: ContactId
  , callPhase     :: CallPhase
  , callStarted   :: UTCTime
    -- ^ When it started ringing.
  , callMine      :: Bool
  , callVideo     :: Bool
    -- ^ True if the call started with video.
  , callCamera    :: Bool
    -- ^ Whether we send video.
  , callPeerVideo :: Bool
  , callMuted     :: Bool
    -- ^ Mute local microphone and drop outgoing audio frames.
  , callGlare     :: Glare
  , callEntry     :: Maybe MessageId
    -- ^ Chat entry created at call start. This persists the record if the app
    -- exits mid-call.
  , callVia       :: Maybe ContactId
    -- ^ Account home contact for audio and video relay.
  , callDevice    :: Maybe ContactId
    -- ^ The active linked device we relay this call to.
  } deriving (Eq, Show)

callTarget :: Call -> ContactId
callTarget c = fromMaybe (callContact c) (callVia c)

newCall :: ContactId -> CallPhase -> UTCTime -> Bool -> Call
newCall cid phase time video =
  Call cid phase time (phase == Calling) video False False False Clear Nothing Nothing Nothing

data CallPhase
  = Calling
  | Ringing
    -- ^ Incoming call.
  | Talking UTCTime
  deriving (Eq, Show)

-- | If both peers call at once, Tox fails both calls. The peer with the higher
-- key retries and the other answers (like other clients).
data Glare
  = Clear
  | Glared UTCTime
  | Settling
    -- ^ Call retried or answered. Another failure will end it.
  deriving (Eq, Show)

-- | Delay before redialling after glare and timeout while the other peer awaits
-- the new call.
glareDelay, glareWait :: NominalDiffTime
glareDelay = 2
glareWait = 8

-- | Grace period after joining a group while Tox discovers existing peers.
meeting :: NominalDiffTime
meeting = 15

ringTimeout :: NominalDiffTime
ringTimeout = 60

-- | Escape zero bytes as @\\0@ because UI labels stop at zero bytes. If the
-- flag is True, replace trailing data after the first zero byte with a byte
-- count: @hi\\0[12 bytes]@.
shownText :: Bool -> Text -> Text
shownText hide text = case Text.breakOn "\0" text of
  (before, zero) | hide, not (Text.null zero) ->
    before <> "\\0[" <> Text.pack (show (BS.length (Text.encodeUtf8 (Text.drop 1 zero)))) <> " bytes]"
  _ -> Text.replace "\0" "\\0" text

-- | Split a message into quotes (@True@) and new text (@False@). Quoted lines
-- start with @> @. We remove this prefix.
textParts :: Text -> [(Bool, Text)]
textParts text
  | all (\(quote, said) -> quote && Text.null (Text.strip said)) parts = [(False, text)]
  | otherwise = parts
  where
    parts = [(fst (NonEmpty.head run), Text.intercalate "\n" (map snd (NonEmpty.toList run))) | run <- NonEmpty.groupWith fst (map line (Text.splitOn "\n" text))]
    line l
      | l == ">" = (True, "")
      | Just quoted <- Text.stripPrefix "> " l = (True, quoted)
      | otherwise = (False, l)

-- | Remove the quotes from a message, for previews and replies. A message with
-- only a quote stays as it is.
unquoted :: Text -> Text
unquoted text = case [said | (False, said) <- textParts text] of
  []   -> text
  said -> Text.intercalate "\n" said

-- | Format a contact message using 'contactHideAfterZero'.
shownMessage :: Contact -> Message -> Text
shownMessage contact = shownText (contactHideAfterZero contact) . messageText

-- | Idle timeout after the last keystroke before clearing the typing indicator.
typingPause :: NominalDiffTime
typingPause = 3
