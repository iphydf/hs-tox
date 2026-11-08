{-# LANGUAGE StrictData #-}
-- | What a Tox client needs from a Tox library, whichever library it is. The
-- types here belong to no library: each backend converts its own.
module Tox.Client.Toxcore
  ( Tox (..)
  , Engine (..)
  , Wires (..)
  , Machine (..)
  , Flow (..)
  , Toxcore (..)
  , GroupKind (..)
  , SavedGroup
  , SavedConference
  , StartError (..)
  , whenFull
  , whenStopped
    -- * Starting
  , Options (..)
  , defaultOptions
  , Proxy (..)
  , ProxyType (..)
  , SaveData (..)
  , HandshakeMode (..)
  , ToxStopped (..)
    -- * Events
  , Event (..)
  , ConnectionStatus (..)
    -- * Friends
  , MessageType (..)
  , UserStatus (..)
  , AddFriendError (..)
  , SendMessageError (..)
  , CustomPacketError (..)
    -- * Files
  , FileRef (..)
  , FileControl (..)
  , FileError (..)
  , fileKindData
  , fileKindAvatar
    -- * Conferences
  , ConferenceId (..)
  , JoinError (..)
  , ConferencePeer (..)
    -- * Groups
  , ChatId (..)
  , ExitType (..)
  , JoinFail (..)
  , AcceptError (..)
  , GroupSendError (..)
  , Role (..)
  , Moderation (..)
  , Voice (..)
  , ModError (..)
  , GroupPeer (..)
  , GroupSettings (..)
    -- * Limits
  , maxNameLength
  , maxStatusMessageLength
  , maxFriendRequestLength
  , maxMessageLength
  , maxGroupNameSize
  , maxPasswordSize
    -- * Measurements
  , Size (..)
  , overLimit
  , Lane (..)
  , Counted (..)
  , Way (..)
  , Carrier (..)
  , Purpose (..)
  , Count (..)
  , countedName
  , kindName
  , purposeName
    -- * Keys and addresses
  , NodeInfo
  , PublicKey
  , SecretKey
  ) where

import           Control.Exception              (Exception, catch, throwIO)
import qualified Data.ByteString                as BS
import           Data.List.NonEmpty             (NonEmpty)
import qualified Data.Map.Strict                as Map
import           Data.Text                      (Text)
import           Data.Word                      (Word16, Word32, Word64, Word8)
import           Tox.Core.Log                   (LogLevel)
import           Tox.Core.MessageType           (MessageType (..))
import           Tox.Core.Size                  (Size (..), overLimit)
import           Tox.Core.Time                  (Timestamp)
import           Tox.Crypto.Core.Key            (PublicKey, SecretKey)
import           Tox.Network.Core.NodeInfo      (NodeInfo)
import           Tox.Network.Core.SocketAddress (SocketAddress)
import           Tox.Network.Core.Traffic       (Carrier (..), Count (..),
                                                 Counted (..), Purpose (..),
                                                 Way (..), countedName,
                                                 kindName, purposeName)

-- | A running Tox instance.
data Tox = Tox
  { kill                         :: IO ()
  , nextEvent                    :: IO Event
  , bootstrap                    :: NodeInfo -> IO ()
  , addTcpRelay                  :: NodeInfo -> IO ()
  , selfConnectionStatus         :: IO ConnectionStatus
  , selfPublicKey                :: PublicKey
  , selfSecretKey                :: IO SecretKey
  , selfAddress                  :: IO BS.ByteString
  , selfGetNospam                :: IO Word32
  , selfSetNospam                :: Word32 -> IO ()
  , selfSetName                  :: BS.ByteString -> IO Bool
  , selfSetStatusMessage         :: BS.ByteString -> IO Bool
  , selfSetStatus                :: UserStatus -> IO ()
  , friendAdd                    :: BS.ByteString -> BS.ByteString -> IO (Either (Maybe AddFriendError) PublicKey)
  , friendAddNoRequest           :: PublicKey -> IO (Either AddFriendError ())
  , friendDelete                 :: PublicKey -> IO Bool
  , friendSendMessage            :: PublicKey -> MessageType -> BS.ByteString -> IO (Either SendMessageError Word32)
  , friendSetTyping              :: PublicKey -> Bool -> IO Bool
  , friendSendLosslessPacket     :: PublicKey -> BS.ByteString -> IO (Either CustomPacketError ())
  , friendQueueLosslessPacket    :: PublicKey -> BS.ByteString -> IO ()
  , friendQueueLossyPacket       :: PublicKey -> BS.ByteString -> IO ()
  , fileSend                     :: PublicKey -> Word32 -> Word64 -> Maybe BS.ByteString -> BS.ByteString -> IO (Either FileError Word64)
  , fileControl                  :: PublicKey -> FileRef -> FileControl -> IO (Either FileError ())
  , fileSeek                     :: PublicKey -> Word64 -> Word64 -> IO (Either FileError ())
  , fileSendChunk                :: PublicKey -> Word64 -> Word64 -> BS.ByteString -> IO (Either FileError ())
  , conferenceNew                :: IO (Maybe ConferenceId)
  , conferenceInvite             :: PublicKey -> ConferenceId -> IO Bool
  , conferenceJoin               :: PublicKey -> BS.ByteString -> IO (Either JoinError ConferenceId)
  , conferenceDelete             :: ConferenceId -> IO Bool
  , conferenceSendMessage        :: ConferenceId -> MessageType -> BS.ByteString -> IO Bool
  , conferenceSetTitle           :: ConferenceId -> BS.ByteString -> IO Bool
  , conferenceTitle              :: ConferenceId -> IO (Maybe BS.ByteString)
  , conferencePeers              :: ConferenceId -> IO [ConferencePeer]
  , conferenceSave               :: ConferenceId -> IO (Maybe SavedConference)
  , conferenceRestore            :: SavedConference -> IO (Maybe ConferenceId)
  , groupNew                     :: Bool -> BS.ByteString -> BS.ByteString -> IO (Maybe ChatId)
  , groupInviteFriend            :: ChatId -> PublicKey -> IO Bool
  , groupJoin                    :: BS.ByteString -> BS.ByteString -> BS.ByteString -> IO (Either AcceptError ChatId)
    -- ^ Join a public group by its chat ID. If we already have the group,
    -- connect to it again with this password. Our nick, key and role stay.
  , groupInviteAccept            :: PublicKey -> BS.ByteString -> BS.ByteString -> BS.ByteString -> IO (Either AcceptError ChatId)
  , groupSendMessage             :: ChatId -> MessageType -> BS.ByteString -> IO (Either GroupSendError Word32)
  , groupSendPrivateMessage      :: ChatId -> PublicKey -> MessageType -> BS.ByteString -> IO (Either GroupSendError Word32)
  , groupSendCustomPacket        :: ChatId -> Bool -> BS.ByteString -> IO (Either GroupSendError ())
  , groupSendCustomPrivatePacket :: ChatId -> PublicKey -> Bool -> BS.ByteString -> IO (Either GroupSendError ())
  , groupSetTopic                :: ChatId -> BS.ByteString -> IO Bool
  , groupMayTopic                :: ChatId -> IO Bool
  , groupSelfRole                :: ChatId -> IO (Maybe Role)
  , groupSelfPublicKey           :: ChatId -> IO (Maybe PublicKey)
  , groupPeerCanSpeak            :: ChatId -> PublicKey -> IO Bool
  , groupSettings                :: ChatId -> IO (Maybe GroupSettings)
  , groupTopic                   :: ChatId -> IO (Maybe BS.ByteString)
  , groupName                    :: ChatId -> IO (Maybe BS.ByteString)
  , groupSetNick                 :: ChatId -> BS.ByteString -> IO Bool
  , groupSetStatus               :: ChatId -> UserStatus -> IO Bool
  , groupPeers                   :: ChatId -> IO [GroupPeer]
  , groupLeave                   :: ChatId -> BS.ByteString -> IO Bool
  , groupSave                    :: ChatId -> IO (Maybe SavedGroup)
  , groupRestore                 :: SavedGroup -> IO (Maybe ChatId)
  , groupKickPeer                :: ChatId -> PublicKey -> IO (Either ModError ())
  , groupSetRole                 :: ChatId -> PublicKey -> Role -> IO (Either ModError ())
  , groupSetPassword             :: ChatId -> BS.ByteString -> IO Bool
  , groupSetPeerLimit            :: ChatId -> Word16 -> IO Bool
  , groupSetPrivacy              :: ChatId -> Bool -> IO Bool
  , groupSetTopicLock            :: ChatId -> Bool -> IO Bool
  , groupSetVoice                :: ChatId -> Voice -> IO Bool
  , sizes                        :: IO [Size]
  , timings                      :: IO (Map.Map Text Lane)
  , traffic                      :: IO [(Counted, Count)]
  }

-- | How to start a Tox instance.
data Options = Options
  { optUdpEnabled     :: Bool
  , optIpv6Enabled    :: Bool
    -- ^ If the system has it.
  , optUdpPorts       :: (Word16, Word16)
    -- ^ Bind the first free port in this range, (0, 0) for any.
  , optTcpPort        :: Maybe Word16
    -- ^ Run a TCP relay on this port.
  , optSaveData       :: SaveData
  , optSeed           :: Maybe Int
    -- ^ Make new keys from this seed, for tests.
  , optLocalDiscovery :: Bool
  , optProxy          :: Maybe Proxy
    -- ^ Reach TCP relays through it.
  , optHandshakeMode  :: HandshakeMode
  , optLogger         :: LogLevel -> Text -> IO ()
    -- ^ This may run on the library's own thread. It must not block on the
    -- Tox instance.
  }

-- | UDP and local discovery on, the usual range of ports, nothing saved.
defaultOptions :: Options
defaultOptions = Options
  { optUdpEnabled     = True
  , optIpv6Enabled    = True
  , optUdpPorts       = (33445, 33545)
  , optTcpPort        = Nothing
  , optSaveData       = NoSaveData
  , optSeed           = Nothing
  , optLocalDiscovery = True
  , optProxy          = Nothing
  , optHandshakeMode  = NoiseAndLegacy
  , optLogger         = \_ _ -> return ()
  }

data ProxyType
  = HttpProxy
  | Socks5Proxy
  | GatewayProxy
    -- ^ The only way browsers can reach relays.
  deriving (Eq, Show)

data Proxy = Proxy
  { proxyType :: ProxyType
  , proxyHost :: String
  , proxyPort :: Word16
  } deriving (Eq, Show)

-- | Savedata format matching toxcore.
data SaveData
  = NoSaveData
  | ToxSave BS.ByteString
    -- ^ Serialised toxcore save data.
  | SecretKey SecretKey
    -- ^ Secret key only. Clients store all other state externally.

data HandshakeMode
  = NoiseAndLegacy
    -- ^ Noise, and legacy with peers that only have that.
  | NoiseOnly
  | LegacyOnly
  deriving (Eq, Show, Read, Enum, Bounded)

-- | Thrown by the operations of a 'Tox' that has stopped.
data ToxStopped = ToxStopped
  deriving (Eq, Show)

instance Exception ToxStopped

data ConnectionStatus = NotConnected | ConnectedTcp | ConnectedUdp
  deriving (Eq, Show)

data Event
  = SelfConnectionChanged ConnectionStatus
  | FriendConnectionChanged PublicKey ConnectionStatus
  | FriendRequest PublicKey BS.ByteString
  | FriendMessage PublicKey MessageType BS.ByteString
  | FriendReadReceipt PublicKey Word32
  | FriendName PublicKey BS.ByteString
  | FriendStatusMessage PublicKey BS.ByteString
  | FriendStatus PublicKey UserStatus
  | FriendTyping PublicKey Bool
  | FileReceive PublicKey Word64 Word32 Word64 BS.ByteString BS.ByteString
    -- ^ File number, kind, size, ID and name. Accept it with 'fileControl'.
  | FileReceiveChunk PublicKey Word64 Word64 BS.ByteString
    -- ^ Empty means the file is complete.
  | FileChunkRequest PublicKey Word64 Word64 Int
    -- ^ Send this much of a file from this position with 'fileSendChunk'. A
    -- length of 0 means the friend has the whole file.
  | FileControlChanged PublicKey FileRef FileControl
  | FriendLosslessPacket PublicKey BS.ByteString
    -- ^ With packet ID.
  | FriendLossyPacket PublicKey BS.ByteString
  | ConferenceInvite PublicKey Word8 BS.ByteString
    -- ^ Conference type and cookie. Join with 'conferenceJoin'.
  | ConferenceConnected ConferenceId
  | ConferenceMessage ConferenceId PublicKey MessageType BS.ByteString
  | ConferenceTitle ConferenceId (Maybe PublicKey) BS.ByteString
  | ConferencePeerName ConferenceId PublicKey BS.ByteString
  | ConferencePeerListChanged ConferenceId
  | GroupInvite PublicKey BS.ByteString BS.ByteString
    -- ^ Invite data for 'groupInviteAccept', and the group name.
  | GroupSelfJoin ChatId
  | GroupJoinFail ChatId JoinFail
  | GroupPeerJoin ChatId PublicKey
  | GroupPeerExit ChatId PublicKey ExitType BS.ByteString BS.ByteString
  | GroupPeerName ChatId PublicKey BS.ByteString
  | GroupPeerStatus ChatId PublicKey Word8
  | GroupMessage ChatId PublicKey MessageType BS.ByteString Word32
  | GroupPrivateMessage ChatId PublicKey MessageType BS.ByteString Word32
  | GroupTopic ChatId (Maybe PublicKey) BS.ByteString
    -- ^ We may not know the setter yet.
  | GroupModeration ChatId (Maybe PublicKey) (Maybe PublicKey) Moderation
    -- ^ Setter and target, 'Nothing' for us.
  | GroupRolesChanged ChatId
    -- ^ Roles changed during a sync, with no single actor or target.
  | GroupPrivacy ChatId Bool
    -- ^ Whether it is private now.
  | GroupPeerLimit ChatId Word16
  | GroupPassword ChatId BS.ByteString
  | GroupTopicLock ChatId Bool
  | GroupVoiceState ChatId Voice
  | GroupCustomPacket ChatId PublicKey BS.ByteString
  | GroupCustomPrivatePacket ChatId PublicKey BS.ByteString
  deriving (Eq, Show)

data UserStatus = Online | Away | Busy
  deriving (Eq, Show, Enum, Bounded)

data AddFriendError
  = MessageEmpty
  | MessageTooLong
  | OwnKey
  | AlreadyFriend
  deriving (Eq, Show)

data SendMessageError
  = SendFriendNotFound
  | SendFriendNotConnected
  | SendEmpty
  | SendTooLong
  | SendQueueFull
  deriving (Eq, Show)

data CustomPacketError
  = CustomFriendNotFound
  | CustomFriendNotConnected
  | CustomEmpty
  | CustomInvalid
    -- ^ Not a client packet ID.
  | CustomTooLong
  | CustomSendQueueFull
  deriving (Eq, Show)

data FileRef = Outgoing Word64 | Incoming Word64
  deriving (Eq, Ord, Show)

data FileControl = FileResume | FilePause | FileCancel
  deriving (Eq, Show, Enum, Bounded)

data FileError
  = FileFriendNotFound
  | FileFriendNotConnected
  | FileNotFound
  | FileNameTooLong
  | FileTooMany
  | FileBadState
    -- ^ The control or seek doesn't fit the transfer.
  | FileBadChunk
    -- ^ Wrong position or length.
  | FileSendQueueFull
  deriving (Eq, Show)

fileKindData, fileKindAvatar :: Word32
fileKindData   = 0
fileKindAvatar = 1

-- | 32-byte conference ID.
newtype ConferenceId = ConferenceId { conferenceIdBytes :: BS.ByteString }
  deriving (Eq, Ord, Show)

data JoinError = JoinBadCookie | JoinWrongType | JoinFriendNotConnected | JoinAlreadyJoined | JoinTooMany
  deriving (Eq, Show)

data ConferencePeer = ConferencePeer
  { conferencePeerPublicKey :: PublicKey
  , conferencePeerName      :: BS.ByteString
  } deriving (Eq, Show)

-- | 32-byte NGC group chat ID.
newtype ChatId = ChatId { chatIdBytes :: BS.ByteString }
  deriving (Eq, Ord, Show)

data ExitType = ExitQuit | ExitTimeout | ExitDisconnected | ExitSelfDisconnected | ExitKicked | ExitSyncError
  deriving (Eq, Show, Enum, Bounded)

data JoinFail = JoinFailFull | JoinFailBadPassword | JoinFailUnknown
  deriving (Eq, Show, Enum, Bounded)

data AcceptError = AcceptBadInvite | AcceptAlreadyJoined | AcceptBadNick | AcceptTooMany | AcceptFailed
  deriving (Eq, Show)

data GroupSendError
  = GroupSendNoGroup | GroupSendTooLong | GroupSendEmpty | GroupSendNotConnected | GroupSendNoPeer | GroupSendNoVoice
  deriving (Eq, Show)

data Role = Founder | Moderator | User | Observer
  deriving (Eq, Ord, Show, Enum, Bounded)

data Moderation = ModKick | ModObserver | ModUser | ModModerator
  deriving (Eq, Show, Enum, Bounded)

data Voice = VoiceAll | VoiceModerators | VoiceFounder
  deriving (Eq, Show, Enum, Bounded)

data ModError = ModNoGroup | ModNoPeer | ModNotAllowed | ModNoChange | ModFailed
  deriving (Eq, Show)

data GroupPeer = GroupPeer
  { groupPeerKey    :: PublicKey
  , groupPeerName   :: BS.ByteString
  , groupPeerStatus :: Word8
  , groupPeerRole   :: Role
  } deriving (Eq, Show)

data GroupSettings = GroupSettings
  { groupPrivate   :: Bool
  , groupPassword  :: BS.ByteString
  , groupPeerLimit :: Word16
  , groupTopicLock :: Bool
  , groupVoice     :: Voice
  } deriving (Eq, Show)

-- | The most bytes of a name, a status message, a friend request's message and
-- a message to a friend.
maxNameLength, maxStatusMessageLength, maxFriendRequestLength, maxMessageLength :: Int
maxNameLength          = 128
maxStatusMessageLength = 1007
maxFriendRequestLength = 921
maxMessageLength       = 1372

-- | The most bytes of a group's name and password.
maxGroupNameSize, maxPasswordSize :: Int
maxGroupNameSize = 48
maxPasswordSize  = 32

-- | The time a thread of the library spent on its work.
data Lane = Lane
  { laneCount :: Int
  , laneTotal :: Word64
  , laneWorst :: Word64
  } deriving (Eq, Show)

-- | Binary state in hs-toxcore format regardless of backend (portable across
-- libraries).
type SavedGroup = BS.ByteString
type SavedConference = BS.ByteString

data StartError
  = BadSaveData
  | PortInUse
  | BadProxy
  | NoMemory
  | UnsupportedHandshake
  deriving (Eq, Show)

-- | Tox backend library used by a device.
data Toxcore = HsToxcore | CToxcore | LeanToxcore
  deriving (Eq, Show, Enum, Bounded)

-- | NGC groups and the old conferences. We join audio conferences for their
-- text only.
data GroupKind = NgcGroup | TextConference | AudioConference
  deriving (Eq, Show)

-- | A Tox backend that can start a 'Tox' instance.
data Engine = Engine
  { engineToxcore :: Toxcore
  , engineStart   :: Options -> [(GroupKind, BS.ByteString)] -> IO (Either StartError Tox)
    -- ^ Saved groups and conferences to restore during startup.
  , engineMachine :: Maybe (Options -> [(GroupKind, BS.ByteString)] -> Wires -> IO (Either StartError Machine))
    -- ^ Start without threads, sockets or a clock, for tests that make up
    -- their own network and time. Not every backend can. It takes saved groups
    -- and conferences like 'engineStart'.
  }

-- | What a test gives a 'Machine' in place of the system.
data Wires = Wires
  { wireNow     :: IO Timestamp
    -- ^ The time. It only moves when the test moves it.
  , wireAddress :: SocketAddress
    -- ^ Where the machine is on the test's network.
  , wireSend    :: SocketAddress -> BS.ByteString -> IO ()
    -- ^ Send a datagram. It must not call the machine back before it returns.
  , wireOpen    :: SocketAddress -> IO Int
    -- ^ Open a stream to there and return its number. Bytes can be written at
    -- once. If nobody takes the stream, it is 'Shut' later. Like the other
    -- stream calls, this must not call the machine back before it returns.
  , wireWrite   :: Int -> BS.ByteString -> IO ()
  , wireShut    :: Int -> IO ()
    -- ^ Close a stream. The machine hears no more of it.
  }

-- | What happens to a stream of a 'Machine'.
data Flow
  = Accepted
    -- ^ Somebody opened it to this machine, which runs a relay.
  | Arrived BS.ByteString
  | Shut
    -- ^ The other side closed it, or nobody took it.
  deriving (Eq, Show)

-- | A Tox instance that its test drives. All calls come from one thread, and
-- each does its work before it returns.
data Machine = Machine
  { machineTox     :: Tox
    -- ^ The operations. 'nextEvent' doesn't return: use 'machineEvents'.
  , machineNode    :: NodeInfo
    -- ^ What another node bootstraps from this one with.
  , machineDeliver :: NonEmpty (SocketAddress, BS.ByteString) -> IO ()
    -- ^ Datagrams ready on the socket, in arrival order.
  , machineStream  :: Int -> Flow -> IO ()
    -- ^ Something happened to the stream of this number.
  , machineTick    :: IO ()
    -- ^ Do the work that is due at the current time.
  , machineDue     :: IO (Maybe Timestamp)
    -- ^ When the machine next has work without a datagram.
  , machineEvents  :: IO [Event]
    -- ^ Take the events since the last call.
  }

-- | Run an action whenever a send fails because the Tox send queue is full.
-- Callers can use this to trigger retries only when needed.
whenFull :: IO () -> Tox -> Tox
whenFull full tox = tox
  { friendSendMessage = \pk kind m -> friendSendMessage tox pk kind m >>= telling (== SendQueueFull)
  , fileSendChunk = \pk n position chunk -> fileSendChunk tox pk n position chunk >>= telling (== FileSendQueueFull)
  , friendSendLosslessPacket = \pk packet -> friendSendLosslessPacket tox pk packet >>= telling (== CustomSendQueueFull)
  }
  where
    telling :: (e -> Bool) -> Either e a -> IO (Either e a)
    telling isFull result = result <$ either (\e -> if isFull e then full else pure ()) (const (pure ())) result

-- | Run an action if Tox stops by itself, such as after a bug. It runs in the
-- thread that waits for events.
whenStopped :: IO () -> Tox -> Tox
whenStopped act tox = tox { nextEvent = nextEvent tox `catch` \ToxStopped -> act >> throwIO ToxStopped }
