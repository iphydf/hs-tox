{-# LANGUAGE StrictData #-}
-- Needed so GHC doesn't share or float out lookups in the global ID table.
{-# OPTIONS_GHC -fno-cse -fno-full-laziness #-}
-- | Map UI actions to 'Tapped' values. Views identify handlers by integer ID,
-- so the first use of a value allocates the next sequential ID.
module HTox.Taps
  ( Tapped (..)
  , handlers
  , tapped
  ) where

import qualified Data.ByteString    as BS
import           Data.Int           (Int32)
import           Data.IORef         (IORef, atomicModifyIORef', newIORef,
                                     readIORef)
import           Data.List          (find)
import           Data.Text          (Text)
import           Hatter.Action      (Action (..), OnChange (..), OnScroll (..))
import           HTox.Model         (ContactId, Founding, GroupId, MessageId,
                                     ProfileId)
import           HTox.View          (Handlers (..))
import           System.IO.Unsafe   (unsafePerformIO)
import qualified Tox.Client.Toxcore as Tox
import qualified Tox.Client.Update  as Client

-- | One constructor per 'Handlers' field that records its arguments.
data Tapped
  = Back
  | Send
  | OpenDrawer
  | OpenProfile
  | OpenAdd
  | OpenChats
  | OpenCalls
  | CallBack ContactId
  | AllowFullScreen
  | AllowNotifications
  | ApplyProfile
  | SetAway Tox.UserStatus
  | AddFriend
  | CopyToxId
  | Attach
  | TapMessage ContactId MessageId
  | HoldMessage ContactId MessageId
  | TapEntry GroupId MessageId
  | HoldEntry GroupId MessageId
  | ReplyTo ContactId MessageId
  | ReplyToEntry GroupId MessageId
  | FindQuote ContactId MessageId
  | FindEntryQuote GroupId MessageId
  | CancelFile ContactId MessageId
  | SendAgain ContactId MessageId
  | GroupFileDownload GroupId BS.ByteString
  | GroupFilePause GroupId BS.ByteString
  | Unselect
  | CopySelected
  | ForwardSelected
  | CancelReply
  | Unstage Client.Chat Int
  | OpenSettings
  | OpenNewProfile
  | SwitchProfile ProfileId
  | DeleteProfile
  | NewProfile
  | ImportProfile
  | OpenBackup
  | OpenDebug
  | ExportDebug
  | BackUp
  | ToggleBackup ProfileId
  | Restore
  | PickAvatar
  | RemoveAvatar
  | Export
  | AutoAccept
  | ToggleUdp
  | ToggleIpv6
  | ToggleLan
  | ChooseWhileClosed
  | ToggleTyping
  | TogglePreviews
  | OpenProxy
  | ChooseToxcore
  | TextSize Int
  | Nodes
  | ApplyNodes
  | ProxyKind (Maybe Tox.ProxyType)
  | ProxyHost
  | ProxyPort
  | ApplyProxy
  | ForwardTo ContactId
  | OpenChat ContactId
  | Accept ContactId
  | Reject ContactId
  | Details ContactId
  | MuteChat ContactId
  | Delete ContactId
  | HoldChat ContactId
  | CopyKey ContactId
  | Pictures ContactId
  | HideAfterZero ContactId
  | Draft
  | Nickname
  | DeviceName
  | Status
  | Address
  | Request
  | Call Bool
  | Answer Bool
  | HangUp
  | Mute
  | Camera
  | Route
  | FlipCamera
  | HideCall
  | ShowCall
  | ReturnToCall
  | Scrolled
  | Jump
  | OpenGroup GroupId
  | GroupDetails GroupId
  | MuteGroup GroupId
  | GroupPictures GroupId
  | LeaveGroup GroupId
  | DeleteGroup GroupId
  | JoinAgain GroupId
  | HoldGroup GroupId
  | CopyChatId GroupId
  | OpenInvite ContactId GroupId
  | Join ContactId GroupId
  | Decline ContactId GroupId
  | Password
  | ToggleMentions GroupId
  | Topic
  | ApplyTopic
  | FriendName
  | ApplyFriendName
  | ShowEveryone
  | Founding Founding
  | GroupName
  | Found
  | ChatId
  | JoinPublic
  | InviteFriends GroupId
  | InviteFriend GroupId ContactId
  | Member GroupId Text
  | EndPrivate
  | Privacy GroupId
  | TopicLock GroupId
  | Voice GroupId
  | RelayBot GroupId
  | StopRelay GroupId
  | PeerLimit
  | GroupPassword
  | ApplyGroupSettings
  | OpenLink
  | LinkEdited
  | Link
  | Unlock
  | PairDevice
  | CopyPairing
  | RemoveDevice ContactId
  deriving (Eq, Show)

handlers :: Handlers
handlers = Handlers
  { hBack = act Back
  , hSend = act Send
  , hOpenDrawer = act OpenDrawer
  , hOpenProfile = act OpenProfile
  , hOpenAdd = act OpenAdd
  , hOpenChats = act OpenChats
  , hOpenCalls = act OpenCalls
  , hCallBack = act . CallBack
  , hAllowFullScreen = act AllowFullScreen
  , hAllowNotifications = act AllowNotifications
  , hApplyProfile = act ApplyProfile
  , hSetAway = act . SetAway
  , hAddFriend = act AddFriend
  , hCopyToxId = act CopyToxId
  , hAttach = act Attach
  , hTapMessage = \a b -> act (TapMessage a b)
  , hHoldMessage = \a b -> act (HoldMessage a b)
  , hTapEntry = \a b -> act (TapEntry a b)
  , hHoldEntry = \a b -> act (HoldEntry a b)
  , hReply = \a b -> act (ReplyTo a b)
  , hReplyEntry = \a b -> act (ReplyToEntry a b)
  , hFindQuote = \a b -> act (FindQuote a b)
  , hFindEntryQuote = \a b -> act (FindEntryQuote a b)
  , hCancelFile = \a b -> act (CancelFile a b)
  , hSendAgain = \a b -> act (SendAgain a b)
  , hUnselect = act Unselect
  , hCopySelected = act CopySelected
  , hForwardSelected = act ForwardSelected
  , hCancelReply = act CancelReply
  , hUnstage = \a b -> act (Unstage a b)
  , hOpenSettings = act OpenSettings
  , hOpenNewProfile = act OpenNewProfile
  , hSwitchProfile = act . SwitchProfile
  , hDeleteProfile = act DeleteProfile
  , hNewProfile = act NewProfile
  , hImportProfile = act ImportProfile
  , hOpenBackup = act OpenBackup
  , hOpenDebug = act OpenDebug
  , hExportDebug = act ExportDebug
  , hBackUp = act BackUp
  , hToggleBackup = act . ToggleBackup
  , hRestore = act Restore
  , hPickAvatar = act PickAvatar
  , hRemoveAvatar = act RemoveAvatar
  , hExport = act Export
  , hAutoAccept = act AutoAccept
  , hToggleUdp = act ToggleUdp
  , hToggleIpv6 = act ToggleIpv6
  , hToggleLan = act ToggleLan
  , hChooseWhileClosed = act ChooseWhileClosed
  , hToggleTyping = act ToggleTyping
  , hTogglePreviews = act TogglePreviews
  , hOpenProxy = act OpenProxy
  , hChooseToxcore = act ChooseToxcore
  , hTextSize = act . TextSize
  , hNodes = change Nodes
  , hApplyNodes = act ApplyNodes
  , hProxyKind = act . ProxyKind
  , hProxyHost = change ProxyHost
  , hProxyPort = change ProxyPort
  , hApplyProxy = act ApplyProxy
  , hForwardTo = act . ForwardTo
  , hOpenChat = act . OpenChat
  , hAccept = act . Accept
  , hReject = act . Reject
  , hDetails = act . Details
  , hMuteChat = act . MuteChat
  , hDelete = act . Delete
  , hHoldChat = act . HoldChat
  , hCopyKey = act . CopyKey
  , hPictures = act . Pictures
  , hHideAfterZero = act . HideAfterZero
  , hDraft = change Draft
  , hFriendName = change FriendName
  , hApplyFriendName = act ApplyFriendName
  , hNickname = change Nickname
  , hDeviceName = change DeviceName
  , hStatus = change Status
  , hAddress = change Address
  , hRequest = change Request
  , hCall = act . Call
  , hAnswer = act . Answer
  , hHangUp = act HangUp
  , hMute = act Mute
  , hCamera = act Camera
  , hRoute = act Route
  , hFlipCamera = act FlipCamera
  , hHideCall = act HideCall
  , hShowCall = act ShowCall
  , hReturnToCall = act ReturnToCall
  , hScrolled = OnScroll (number Scrolled)
  , hJump = act Jump
  , hOpenGroup = act . OpenGroup
  , hGroupDetails = act . GroupDetails
  , hMuteGroup = act . MuteGroup
  , hGroupPictures = act . GroupPictures
  , hLeaveGroup = act . LeaveGroup
  , hDeleteGroup = act . DeleteGroup
  , hJoinAgain = act . JoinAgain
  , hHoldGroup = act . HoldGroup
  , hCopyChatId = act . CopyChatId
  , hOpenInvite = \a b -> act (OpenInvite a b)
  , hJoin = \a b -> act (Join a b)
  , hDecline = \a b -> act (Decline a b)
  , hPassword = change Password
  , hToggleMentions = act . ToggleMentions
  , hTopic = change Topic
  , hApplyTopic = act ApplyTopic
  , hShowEveryone = act ShowEveryone
  , hFounding = act . Founding
  , hGroupName = change GroupName
  , hFound = act Found
  , hChatId = change ChatId
  , hJoinPublic = act JoinPublic
  , hInviteFriends = act . InviteFriends
  , hInviteFriend = \a b -> act (InviteFriend a b)
  , hMember = \a b -> act (Member a b)
  , hGroupFile = \a b -> act (GroupFileDownload a b)
  , hPauseGroupFile = \a b -> act (GroupFilePause a b)
  , hEndPrivate = act EndPrivate
  , hPrivacy = act . Privacy
  , hTopicLock = act . TopicLock
  , hVoice = act . Voice
  , hRelayBot = act . RelayBot
  , hStopRelay = act . StopRelay
  , hPeerLimit = change PeerLimit
  , hGroupPassword = change GroupPassword
  , hApplyGroupSettings = act ApplyGroupSettings
  , hOpenLink = act OpenLink
  , hLinkEdited = change LinkEdited
  , hLink = act Link
  , hUnlock = act Unlock
  , hPairDevice = act PairDevice
  , hCopyPairing = act CopyPairing
  , hRemoveDevice = act . RemoveDevice
  }

-- | Allocated actions and their IDs (newest first).
numbers :: IORef [(Tapped, Int32)]
numbers = unsafePerformIO (newIORef [])
{-# NOINLINE numbers #-}

number :: Tapped -> Int32
number t = unsafePerformIO . atomicModifyIORef' numbers $ \known -> case lookup t known of
  Just n  -> (known, n)
  Nothing -> let n = fromIntegral (length known) in ((t, n) : known, n)
{-# NOINLINE number #-}

act :: Tapped -> Action
act = Action . number

change :: Tapped -> OnChange
change = OnChange . number

-- | Look up the 'Tapped' value for an 'Action'. We force the action ID first
-- so that a lazily allocated action is already in the table when we read it.
tapped :: Action -> Maybe Tapped
tapped (Action n) = n `seq` unsafePerformIO (fmap fst . find ((== n) . snd) <$> readIORef numbers)
{-# NOINLINE tapped #-}
