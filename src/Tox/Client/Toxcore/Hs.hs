{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE StrictData #-}
-- | hs-toxcore backend for the 'Tox' interface.
module Tox.Client.Toxcore.Hs
  ( hsToxcore
  , hsTox
  , hsOptions
  ) where

import           Control.Exception                  (handle, throwIO)
import           Control.Monad                      (join)
import           Data.Bifunctor                     (bimap, first)
import qualified Data.ByteString                    as BS
import           Data.Either                        (isRight)
import           Data.Foldable                      (toList)
import           Data.IORef                         (IORef, modifyIORef',
                                                     newIORef, readIORef)
import           Data.List                          (find)
import qualified Data.Map.Strict                    as Map
import           Data.Maybe                         (catMaybes)
import           Data.Word                          (Word32, Word64, Word8)
import qualified Tox.Application.Lanes              as Hs
import qualified Tox.Application.Node               as Node
import qualified Tox.Application.Tox                as Hs
import           Tox.Application.Transport          (Arrival (..),
                                                     Datagrams (..))
import           Tox.Client.Toxcore
import qualified Tox.Network.Core.NodeInfo          as NodeInfo
import           Tox.Network.Core.NodeInfo          (NodeInfo (..))
import           Tox.Network.Core.PortNumber        (PortNumber (..))
import           Tox.Network.Core.SocketAddress     (SocketAddress (..))
import qualified Tox.Network.Core.Traffic           as Traffic
import           Tox.Network.Core.TransportProtocol (TransportProtocol (..))

hsToxcore :: Engine
hsToxcore = Engine
  { engineToxcore = HsToxcore
  , engineStart = \options _ -> Hs.new (hsOptions options) >>= either (pure . Left . refused) (fmap Right . hsTox)
  , engineMachine = Just hsMachine
  }

refused :: Hs.NewError -> StartError
refused = \case
  Hs.BadSaveData -> BadSaveData
  Hs.PortInUse   -> PortInUse

-- | An hs-toxcore instance on a network and a clock that a test makes up.
hsMachine :: Options -> [(GroupKind, BS.ByteString)] -> Wires -> IO (Either StartError Machine)
hsMachine options _ wires = do
  counts <- Traffic.newTraffic
  -- The streams to relays: which stream each relay has, and which relay and
  -- socket number each stream is for.
  relays <- newIORef Map.empty
  streams <- newIORef Map.empty
  let SocketAddress _ (PortNumber port) = wireAddress wires
      -- Nothing reads from the socket: the test delivers what arrives.
      datagrams = Datagrams port (wireSend wires) (return Nothing) (Blocking (return ())) (return ())
      shut relay = Map.lookup relay <$> readIORef relays >>= mapM_ (\stream -> do
        wireShut wires stream
        modifyIORef' relays (Map.delete relay)
        modifyIORef' streams (Map.delete stream))
      tcp = Hs.TcpIo
        { Hs.tcpIoConnect = \owner relay socket -> do
            let key = (owner, NodeInfo.publicKey relay)
            shut key
            stream <- wireOpen wires (NodeInfo.address relay)
            modifyIORef' relays (Map.insert key stream)
            modifyIORef' streams (Map.insert stream (key, socket))
        , Hs.tcpIoSend = \owner pk bytes ->
            True <$ (Map.lookup (owner, pk) <$> readIORef relays >>= mapM_ (\stream -> wireWrite wires stream bytes))
        , Hs.tcpIoClose = curry shut
        , Hs.tcpIoQueued = return 0
        }
      -- A client of our relay has the number of its stream.
      server = Hs.TcpServerIo
        { Hs.serverIoSend = \client bytes -> True <$ wireWrite wires (fromIntegral client) bytes
        , Hs.serverIoClose = wireShut wires . fromIntegral
        , Hs.serverIoQueued = return 0
        }
      shell = Hs.Shell (Just datagrams) tcp server counts (optLogger options)
      flowing driven stream flow = Map.lookup stream <$> readIORef streams >>= \case
        Just ((owner, pk), socket) -> case flow of
          Accepted      -> return ()
          Arrived bytes -> Hs.drivenInput driven (Node.RelayBytes owner pk socket bytes)
          Shut          -> do
            modifyIORef' relays (Map.delete (owner, pk))
            modifyIORef' streams (Map.delete stream)
            Hs.drivenInput driven (Node.RelayClosed owner pk socket)
        Nothing -> Hs.drivenInput driven $ case flow of
          Accepted      -> Node.ClientAccepted (fromIntegral stream)
          Arrived bytes -> Node.ClientBytes (fromIntegral stream) bytes
          Shut          -> Node.ClientClosed (fromIntegral stream)
      machine (tox, driven) = do
        ids <- newIORef emptyIds
        pure Machine
          { machineTox = hsToxWith ids tox
          , machineNode = NodeInfo UDP (wireAddress wires) (Hs.selfDhtId tox)
          , machineDeliver = Hs.drivenInputs driven . map (uncurry Node.Datagram) . toList
          , machineStream = flowing driven
          , machineTick = Hs.drivenTick driven
          , machineDue = Hs.drivenDue driven
          , machineEvents = Hs.drivenEvents driven >>= fmap catMaybes . mapM (translateEvent tox ids)
          }
  Hs.newDriven (hsOptions options) shell (wireNow wires) >>= either (pure . Left . refused) (fmap Right . machine)

-- | The options as hs-toxcore takes them.
hsOptions :: Options -> Hs.Options
hsOptions o = Hs.Options
  { Hs.optUdpEnabled     = optUdpEnabled o
  , Hs.optIpv6Enabled    = optIpv6Enabled o
  , Hs.optUdpPorts       = optUdpPorts o
  , Hs.optTcpPort        = optTcpPort o
  , Hs.optSaveData       = case optSaveData o of
      NoSaveData   -> Hs.NoSaveData
      ToxSave save -> Hs.ToxSave save
      SecretKey sk -> Hs.SecretKey sk
  , Hs.optSeed           = optSeed o
  , Hs.optLocalDiscovery = optLocalDiscovery o
  , Hs.optProxy          = proxy <$> optProxy o
  , Hs.optHandshakeMode  = case optHandshakeMode o of
      NoiseAndLegacy -> Hs.NoiseAndLegacy
      NoiseOnly      -> Hs.NoiseOnly
      LegacyOnly     -> Hs.LegacyOnly
  , Hs.optLogger         = optLogger o
  }
  where
    proxy p = Hs.Proxy
      { Hs.proxyType = case proxyType p of
          HttpProxy    -> Hs.HttpProxy
          Socks5Proxy  -> Hs.Socks5Proxy
          GatewayProxy -> Hs.GatewayProxy
      , Hs.proxyHost = proxyHost p
      , Hs.proxyPort = proxyPort p
      }

-- | Key-to-number maps bridging the key-based 'Tox' interface to hs-toxcore's
-- numeric group, conference, and peer IDs.
data Ids = Ids
  { idsGroups     :: Map.Map ChatId Word32
  , idsGroupKeys  :: Map.Map Word32 ChatId
  , idsGroupPeers :: Map.Map Word32 (Map.Map Hs.PeerId PublicKey)
  , idsConfs      :: Map.Map ConferenceId Hs.ConferenceNumber
  , idsConfKeys   :: Map.Map Hs.ConferenceNumber ConferenceId
  , idsConfPeers  :: Map.Map Hs.ConferenceNumber (Map.Map Hs.PeerNumber PublicKey)
  }

emptyIds :: Ids
emptyIds = Ids Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty

-- | Wrap an hs-toxcore instance as a 'Tox'.
hsTox :: Hs.Tox -> IO Tox
hsTox tox = (`hsToxWith` tox) <$> newIORef emptyIds

hsToxWith :: IORef Ids -> Hs.Tox -> Tox
hsToxWith ids tox = Tox
  { kill                         = stopping $ Hs.kill tox
  , nextEvent                    = next
  , bootstrap                    = stopping . Hs.bootstrap tox
  , addTcpRelay                  = stopping . Hs.addTcpRelay tox
  , selfConnectionStatus         = stopping $ connection <$> Hs.selfConnectionStatus tox
  , selfPublicKey                = Hs.selfPublicKey tox
  , selfSecretKey                = pure $ Hs.selfSecretKey tox
  , selfAddress                  = stopping $ Hs.selfAddress tox
  , selfGetNospam                = stopping $ Hs.selfGetNospam tox
  , selfSetNospam                = stopping . Hs.selfSetNospam tox
  , selfSetName                  = stopping . Hs.selfSetName tox
  , selfSetStatusMessage         = stopping . Hs.selfSetStatusMessage tox
  , selfSetStatus                = stopping . Hs.selfSetStatus tox . hsUserStatus
  , friendAdd                    = \toxId message -> stopping $ first (fmap addError) <$> Hs.friendAdd tox toxId message
  , friendAddNoRequest           = \friend -> stopping $ first addError <$> Hs.friendAddNoRequest tox friend
  , friendDelete                 = stopping . Hs.friendDelete tox
  , friendSendMessage            = \friend kind message -> stopping $ first sendError <$> Hs.friendSendMessage tox friend kind message
  , friendSetTyping              = \friend typing -> stopping $ Hs.friendSetTyping tox friend typing
  , friendSendLosslessPacket     = \friend packet -> stopping $ first customError <$> Hs.friendSendLosslessPacket tox friend packet
  , friendQueueLosslessPacket    = \friend packet -> stopping $ Hs.friendQueueLosslessPacket tox friend packet
  , friendQueueLossyPacket       = \friend packet -> stopping $ Hs.friendQueueLossyPacket tox friend packet
  , fileSend                     = \friend kind size fileId name -> stopping $ bimap fileError fromIntegral <$> Hs.fileSend tox friend kind size fileId name
  , fileControl                  = \friend ref control -> maybe (pure (Left FileNotFound))
      (\r -> stopping $ first fileError <$> Hs.fileControl tox friend r (hsFileControl control)) (hsFileRef ref)
  , fileSeek                     = \friend n position -> maybe (pure (Left FileNotFound))
      (\slot -> stopping $ first fileError <$> Hs.fileSeek tox friend slot position) (hsFileSlot n)
  , fileSendChunk                = \friend n position chunk -> maybe (pure (Left FileNotFound))
      (\slot -> stopping $ first fileError <$> Hs.fileSendChunk tox friend slot position chunk) (hsFileSlot n)
  , conferenceNew                = stopping $ Hs.conferenceNew tox >>= fmap join . traverse (rememberConf tox ids)
  , conferenceInvite             = \friend c -> stopping $ withConf ids c False (Hs.conferenceInvite tox friend)
  , conferenceJoin               = \friend cookie -> stopping $ Hs.conferenceJoin tox friend cookie >>= \case
      Left err -> pure (Left (joinError err))
      Right c  -> maybe (Left JoinBadCookie) Right <$> rememberConf tox ids c
  , conferenceDelete             = \c -> stopping $ withConf ids c False $ \n -> do
      deleted <- Hs.conferenceDelete tox n
      deleted <$ if deleted then forgetConf ids c n else pure ()
  , conferenceSendMessage        = \c kind message -> stopping $ withConf ids c False (\n -> Hs.conferenceSendMessage tox n kind message)
  , conferenceSetTitle           = \c title -> stopping $ withConf ids c False (\n -> Hs.conferenceSetTitle tox n title)
  , conferenceTitle              = \c -> stopping $ withConf ids c Nothing (Hs.conferenceTitle tox)
  , conferencePeers              = \c -> stopping $ withConf ids c [] (\n -> map conferencePeer <$> Hs.conferencePeers tox n)
  , conferenceSave               = \c -> stopping $ withConf ids c Nothing (Hs.conferenceSave tox)
  , conferenceRestore            = \saved -> stopping $ Hs.conferenceRestore tox saved >>= fmap join . traverse (rememberConf tox ids)
  , groupNew                     = \private name nick -> stopping $ Hs.groupNew tox private name nick >>= fmap join . traverse (rememberGroup tox ids)
  , groupInviteFriend            = \g friend -> stopping $ withGroup ids g False (\n -> Hs.groupInviteFriend tox n friend)
  , groupJoin                    = \chat nick password -> stopping $ Hs.groupJoin tox chat nick password >>= \case
      Left Hs.AcceptAlreadyJoined -> withGroup ids (ChatId chat) (Left AcceptAlreadyJoined) $ \n -> do
        taken <- Hs.groupRejoin tox n BS.empty password
        if taken then maybe (Left AcceptFailed) Right <$> rememberGroup tox ids n else pure (Left AcceptFailed)
      Left err -> pure (Left (acceptError err))
      Right n  -> maybe (Left AcceptFailed) Right <$> rememberGroup tox ids n
  , groupInviteAccept            = \friend invite nick password -> stopping $ Hs.groupInviteAccept tox friend invite nick password >>= \case
      Left err -> pure (Left (acceptError err))
      Right n  -> maybe (Left AcceptFailed) Right <$> rememberGroup tox ids n
  , groupSendMessage             = \g kind message -> stopping $ withGroup ids g (Left GroupSendNoGroup) $ \n ->
      first groupSendError <$> Hs.groupSendMessage tox n kind message
  , groupSendPrivateMessage      = \g peer kind message -> stopping $ withGroupPeer tox ids g peer (Left GroupSendNoGroup) (Left GroupSendNoPeer) $ \n p ->
      first groupSendError <$> Hs.groupSendPrivateMessage tox n p kind message
  , groupSendCustomPacket        = \g lossless packet -> stopping $ withGroup ids g (Left GroupSendNoGroup) $ \n ->
      first groupSendError <$> Hs.groupSendCustomPacket tox n lossless packet
  , groupSendCustomPrivatePacket = \g peer lossless packet -> stopping $ withGroupPeer tox ids g peer (Left GroupSendNoGroup) (Left GroupSendNoPeer) $ \n p ->
      first groupSendError <$> Hs.groupSendCustomPrivatePacket tox n p lossless packet
  , groupSetTopic                = \g topic -> stopping $ withGroup ids g False (\n -> Hs.groupSetTopic tox n topic)
  , groupMayTopic                = \g -> stopping $ withGroup ids g False (Hs.groupMayTopic tox)
  , groupSelfRole                = \g -> stopping $ withGroup ids g Nothing (fmap (fmap role) . Hs.groupSelfRole tox)
  , groupSelfPublicKey           = \g -> stopping $ withGroup ids g Nothing (Hs.groupSelfPublicKey tox)
  , groupPeerCanSpeak            = \g peer -> stopping $ withGroupPeer tox ids g peer False False (Hs.groupPeerCanSpeak tox)
  , groupSettings                = \g -> stopping $ withGroup ids g Nothing (fmap (fmap settings) . Hs.groupSettings tox)
  , groupTopic                   = \g -> stopping $ withGroup ids g Nothing (Hs.groupTopic tox)
  , groupName                    = \g -> stopping $ withGroup ids g Nothing (Hs.groupName tox)
  , groupSetNick                 = \g nick -> stopping $ withGroup ids g False (\n -> Hs.groupSetNick tox n nick)
  , groupSetStatus               = \g status -> stopping $ withGroup ids g False (\n -> Hs.groupSetStatus tox n (hsUserStatus status))
  , groupPeers                   = \g -> stopping $ withGroup ids g [] (fmap (map groupPeer) . Hs.groupPeers tox)
  , groupLeave                   = \g message -> stopping $ withGroup ids g False $ \n -> do
      left <- Hs.groupLeave tox n message
      left <$ if left then forgetGroup ids g n else pure ()
  , groupSave                    = \g -> stopping $ withGroup ids g Nothing (Hs.groupSave tox)
  , groupRestore                 = \saved -> stopping $ Hs.groupRestore tox saved >>= fmap join . traverse (rememberGroup tox ids)
  , groupKickPeer                = \g peer -> stopping $ withGroupPeer tox ids g peer (Left ModNoGroup) (Left ModNoPeer) $ \n p ->
      first modError <$> Hs.groupKickPeer tox n p
  , groupSetRole                 = \g peer r -> stopping $ withGroupPeer tox ids g peer (Left ModNoGroup) (Left ModNoPeer) $ \n p ->
      first modError <$> Hs.groupSetRole tox n p (hsRole r)
  , groupSetPassword             = \g password -> stopping $ withGroup ids g False (\n -> isRight <$> Hs.groupSetPassword tox n password)
  , groupSetPeerLimit            = \g limit -> stopping $ withGroup ids g False (\n -> Hs.groupSetPeerLimit tox n limit)
  , groupSetPrivacy              = \g private -> stopping $ withGroup ids g False (\n -> Hs.groupSetPrivacy tox n private)
  , groupSetTopicLock            = \g locked -> stopping $ withGroup ids g False (\n -> Hs.groupSetTopicLock tox n locked)
  , groupSetVoice                = \g v -> stopping $ withGroup ids g False (\n -> Hs.groupSetVoice tox n (hsVoice v))
  , sizes                        = stopping $ Hs.sizes tox
  , timings                      = stopping $ fmap lane <$> Hs.timings tox
  , traffic                      = stopping $ Hs.traffic tox
  }
  where
    lane l = Lane (Hs.laneCount l) (Hs.laneTotal l) (Hs.laneWorst l)
    next = stopping (Hs.nextEvent tox) >>= translateEvent tox ids >>= maybe next pure

rememberGroup :: Hs.Tox -> IORef Ids -> Word32 -> IO (Maybe ChatId)
rememberGroup tox ids n = Hs.groupChatId tox n >>= \case
  Nothing -> pure Nothing
  Just raw -> do
    let chat = ChatId raw
    modifyIORef' ids $ \s -> s
      { idsGroups = Map.insert chat n (idsGroups s)
      , idsGroupKeys = Map.insert n chat (idsGroupKeys s)
      , idsGroupPeers = Map.delete n (idsGroupPeers s)
      }
    pure (Just chat)

forgetGroup :: IORef Ids -> ChatId -> Word32 -> IO ()
forgetGroup ids chat n = modifyIORef' ids $ \s -> s
  { idsGroups = Map.delete chat (idsGroups s)
  , idsGroupKeys = Map.delete n (idsGroupKeys s)
  , idsGroupPeers = Map.delete n (idsGroupPeers s)
  }

-- | Remove the conference type. hs-toxcore puts it in front of the ID.
conferenceIdOf :: BS.ByteString -> ConferenceId
conferenceIdOf = ConferenceId . BS.drop 1

rememberConf :: Hs.Tox -> IORef Ids -> Hs.ConferenceNumber -> IO (Maybe ConferenceId)
rememberConf tox ids n = Hs.conferenceId tox n >>= \case
  Nothing -> pure Nothing
  Just raw -> do
    let cid = conferenceIdOf raw
    modifyIORef' ids $ \s -> s
      { idsConfs = Map.insert cid n (idsConfs s)
      , idsConfKeys = Map.insert n cid (idsConfKeys s)
      , idsConfPeers = Map.delete n (idsConfPeers s)
      }
    pure (Just cid)

forgetConf :: IORef Ids -> ConferenceId -> Hs.ConferenceNumber -> IO ()
forgetConf ids cid n = modifyIORef' ids $ \s -> s
  { idsConfs = Map.delete cid (idsConfs s)
  , idsConfKeys = Map.delete n (idsConfKeys s)
  , idsConfPeers = Map.delete n (idsConfPeers s)
  }

withGroup :: IORef Ids -> ChatId -> a -> (Word32 -> IO a) -> IO a
withGroup ids chat none f = Map.lookup chat . idsGroups <$> readIORef ids >>= maybe (pure none) f

withGroupPeer :: Hs.Tox -> IORef Ids -> ChatId -> PublicKey -> a -> a -> (Word32 -> Hs.PeerId -> IO a) -> IO a
withGroupPeer tox ids chat pk noneGroup nonePeer f = withGroup ids chat noneGroup $ \n ->
  find ((== pk) . Hs.groupPeerKey) <$> Hs.groupPeers tox n >>= maybe (pure nonePeer) (f n . Hs.groupPeerId)

withConf :: IORef Ids -> ConferenceId -> a -> (Hs.ConferenceNumber -> IO a) -> IO a
withConf ids cid none f = Map.lookup cid . idsConfs <$> readIORef ids >>= maybe (pure none) f

groupChatOf :: Hs.Tox -> IORef Ids -> Word32 -> IO (Maybe ChatId)
groupChatOf tox ids n = Map.lookup n . idsGroupKeys <$> readIORef ids >>= \case
  Just chat -> pure (Just chat)
  Nothing -> Hs.groupChatId tox n >>= \case
    Nothing -> pure Nothing
    Just raw -> do
      let chat = ChatId raw
      modifyIORef' ids $ \s -> s { idsGroupKeys = Map.insert n chat (idsGroupKeys s) }
      pure (Just chat)

groupPeerOf :: Hs.Tox -> IORef Ids -> Word32 -> Hs.PeerId -> IO (Maybe PublicKey)
groupPeerOf tox ids n p = ((Map.lookup p =<<) . Map.lookup n . idsGroupPeers <$> readIORef ids) >>= \case
  Just pk -> pure (Just pk)
  Nothing -> do
    peers <- Hs.groupPeers tox n
    let found = Map.fromList [(Hs.groupPeerId x, Hs.groupPeerKey x) | x <- peers]
    modifyIORef' ids $ \s -> s { idsGroupPeers = Map.insertWith Map.union n found (idsGroupPeers s) }
    pure (Map.lookup p found)

confIdOf :: Hs.Tox -> IORef Ids -> Hs.ConferenceNumber -> IO (Maybe ConferenceId)
confIdOf tox ids n = Map.lookup n . idsConfKeys <$> readIORef ids >>= \case
  Just cid -> pure (Just cid)
  Nothing -> Hs.conferenceId tox n >>= \case
    Nothing -> pure Nothing
    Just raw -> do
      let cid = conferenceIdOf raw
      modifyIORef' ids $ \s -> s { idsConfKeys = Map.insert n cid (idsConfKeys s) }
      pure (Just cid)

refreshConfPeers :: Hs.Tox -> IORef Ids -> Hs.ConferenceNumber -> IO (Map.Map Hs.PeerNumber PublicKey)
refreshConfPeers tox ids n = do
  peers <- Hs.conferencePeers tox n
  let found = Map.fromList [(Hs.conferencePeerNumber x, Hs.conferencePeerPublicKey x) | x <- peers]
  modifyIORef' ids $ \s -> s { idsConfPeers = Map.insert n found (idsConfPeers s) }
  pure found

confPeerOf :: Hs.Tox -> IORef Ids -> Hs.ConferenceNumber -> Hs.PeerNumber -> IO (Maybe PublicKey)
confPeerOf tox ids n p = ((Map.lookup p =<<) . Map.lookup n . idsConfPeers <$> readIORef ids) >>= \case
  Just pk -> pure (Just pk)
  Nothing -> Map.lookup p <$> refreshConfPeers tox ids n

-- | Say that Tox has stopped in the interface's own words.
stopping :: IO a -> IO a
stopping = handle (\Hs.ToxStopped -> throwIO ToxStopped)

translateEvent :: Hs.Tox -> IORef Ids -> Hs.Event -> IO (Maybe Event)
translateEvent tox ids = \case
  Hs.SelfConnectionChanged status          -> pure . Just $ SelfConnectionChanged (connection status)
  Hs.FriendConnectionChanged pk status     -> pure . Just $ FriendConnectionChanged pk (connection status)
  Hs.FriendRequest pk message              -> pure . Just $ FriendRequest pk message
  Hs.FriendMessage pk kind message         -> pure . Just $ FriendMessage pk kind message
  Hs.FriendReadReceipt pk n                -> pure . Just $ FriendReadReceipt pk n
  Hs.FriendName pk name                    -> pure . Just $ FriendName pk name
  Hs.FriendStatusMessage pk message        -> pure . Just $ FriendStatusMessage pk message
  Hs.FriendStatus pk status                -> pure . Just $ FriendStatus pk (userStatus status)
  Hs.FriendTyping pk typing                -> pure . Just $ FriendTyping pk typing
  Hs.FileReceive pk n kind size fileId name -> pure . Just $ FileReceive pk (fromIntegral n) kind size fileId name
  Hs.FileReceiveChunk pk n position chunk  -> pure . Just $ FileReceiveChunk pk (fromIntegral n) position chunk
  Hs.FileChunkRequest pk n position size   -> pure . Just $ FileChunkRequest pk (fromIntegral n) position size
  Hs.FileControlChanged pk ref control     -> pure . Just $ FileControlChanged pk (fileRef ref) (fileControl' control)
  Hs.FriendLosslessPacket pk packet        -> pure . Just $ FriendLosslessPacket pk packet
  Hs.FriendLossyPacket pk packet           -> pure . Just $ FriendLossyPacket pk packet
  Hs.ConferenceInvite pk kind cookie       -> pure . Just $ ConferenceInvite pk kind cookie
  Hs.ConferenceConnected c -> do
    _ <- refreshConfPeers tox ids c
    fmap ConferenceConnected <$> confIdOf tox ids c
  Hs.ConferenceMessage c peer kind message -> confWithPeer c peer (\cid pk -> ConferenceMessage cid pk kind message)
  Hs.ConferenceTitle c peer title -> confIdOf tox ids c >>= \case
    Nothing -> pure Nothing
    Just cid -> case peer of
      Nothing -> pure (Just (ConferenceTitle cid Nothing title))
      Just p  -> Just . (\pk -> ConferenceTitle cid pk title) <$> confPeerOf tox ids c p
  Hs.ConferencePeerName c peer name -> confWithPeer c peer (\cid pk -> ConferencePeerName cid pk name)
  Hs.ConferencePeerListChanged c -> do
    _ <- refreshConfPeers tox ids c
    fmap ConferencePeerListChanged <$> confIdOf tox ids c
  Hs.GroupInvite pk invite name            -> pure . Just $ GroupInvite pk invite name
  Hs.GroupSelfJoin g                       -> fmap GroupSelfJoin <$> groupChatOf tox ids g
  Hs.GroupJoinFail g failure               -> fmap (`GroupJoinFail` failOf failure) <$> groupChatOf tox ids g
  Hs.GroupPeerJoin g peer pk -> do
    modifyIORef' ids $ \s -> s { idsGroupPeers = Map.insertWith Map.union g (Map.singleton peer pk) (idsGroupPeers s) }
    fmap (`GroupPeerJoin` pk) <$> groupChatOf tox ids g
  Hs.GroupPeerExit g peer exit name part   -> groupWithPeer g peer (\chat pk -> GroupPeerExit chat pk (exitType exit) name part)
  Hs.GroupPeerName g peer name             -> groupWithPeer g peer (\chat pk -> GroupPeerName chat pk name)
  Hs.GroupPeerStatus g peer status         -> groupWithPeer g peer (\chat pk -> GroupPeerStatus chat pk status)
  Hs.GroupMessage g peer kind message n    -> groupWithPeer g peer (\chat pk -> GroupMessage chat pk kind message n)
  Hs.GroupPrivateMessage g peer kind message n -> groupWithPeer g peer (\chat pk -> GroupPrivateMessage chat pk kind message n)
  Hs.GroupTopic g peer topic -> groupChatOf tox ids g >>= traverse (\chat ->
    (\pk -> GroupTopic chat (join pk) topic) <$> traverse (groupPeerOf tox ids g) peer)
  Hs.GroupModeration g setter target what -> groupChatOf tox ids g >>= \case
    Nothing -> pure Nothing
    Just chat -> (,) <$> resolvePeer g setter <*> resolvePeer g target >>= \case
      (Just by, Just to) -> pure (Just (GroupModeration chat by to (modOf what)))
      _                  -> pure Nothing
  Hs.GroupPrivacy g private                -> fmap (`GroupPrivacy` private) <$> groupChatOf tox ids g
  Hs.GroupPeerLimit g limit                -> fmap (`GroupPeerLimit` limit) <$> groupChatOf tox ids g
  Hs.GroupPassword g password              -> fmap (`GroupPassword` password) <$> groupChatOf tox ids g
  Hs.GroupTopicLock g locked               -> fmap (`GroupTopicLock` locked) <$> groupChatOf tox ids g
  Hs.GroupVoiceState g v                   -> fmap (`GroupVoiceState` voice v) <$> groupChatOf tox ids g
  Hs.GroupCustomPacket g peer packet       -> groupWithPeer g peer (\chat pk -> GroupCustomPacket chat pk packet)
  Hs.GroupCustomPrivatePacket g peer packet -> groupWithPeer g peer (\chat pk -> GroupCustomPrivatePacket chat pk packet)
  where
    failOf = \case
      Hs.JoinFailFull        -> JoinFailFull
      Hs.JoinFailBadPassword -> JoinFailBadPassword
      Hs.JoinFailUnknown     -> JoinFailUnknown
    modOf = \case
      Hs.ModKick      -> ModKick
      Hs.ModObserver  -> ModObserver
      Hs.ModUser      -> ModUser
      Hs.ModModerator -> ModModerator
    groupWithPeer g peer f = groupChatOf tox ids g >>= \case
      Nothing   -> pure Nothing
      Just chat -> fmap (f chat) <$> groupPeerOf tox ids g peer
    confWithPeer c peer f = confIdOf tox ids c >>= \case
      Nothing  -> pure Nothing
      Just cid -> fmap (f cid) <$> confPeerOf tox ids c peer
    resolvePeer _ Nothing  = pure (Just Nothing)
    resolvePeer g (Just p) = fmap Just <$> groupPeerOf tox ids g p

connection :: Hs.ConnectionStatus -> ConnectionStatus
connection = \case
  Hs.NotConnected -> NotConnected
  Hs.ConnectedTcp -> ConnectedTcp
  Hs.ConnectedUdp -> ConnectedUdp

userStatus :: Hs.UserStatus -> UserStatus
userStatus = \case
  Hs.Online -> Online
  Hs.Away   -> Away
  Hs.Busy   -> Busy

hsUserStatus :: UserStatus -> Hs.UserStatus
hsUserStatus = \case
  Online -> Hs.Online
  Away   -> Hs.Away
  Busy   -> Hs.Busy

addError :: Hs.AddFriendError -> AddFriendError
addError = \case
  Hs.MessageEmpty   -> MessageEmpty
  Hs.MessageTooLong -> MessageTooLong
  Hs.OwnKey         -> OwnKey
  Hs.AlreadyFriend  -> AlreadyFriend

sendError :: Hs.SendMessageError -> SendMessageError
sendError = \case
  Hs.SendFriendNotFound     -> SendFriendNotFound
  Hs.SendFriendNotConnected -> SendFriendNotConnected
  Hs.SendEmpty              -> SendEmpty
  Hs.SendTooLong            -> SendTooLong
  Hs.SendQueueFull          -> SendQueueFull

customError :: Hs.CustomPacketError -> CustomPacketError
customError = \case
  Hs.CustomFriendNotFound     -> CustomFriendNotFound
  Hs.CustomFriendNotConnected -> CustomFriendNotConnected
  Hs.CustomEmpty              -> CustomEmpty
  Hs.CustomInvalid            -> CustomInvalid
  Hs.CustomTooLong            -> CustomTooLong
  Hs.CustomSendQueueFull      -> CustomSendQueueFull

fileRef :: Hs.FileRef -> FileRef
fileRef = \case
  Hs.Outgoing n -> Outgoing (fromIntegral n)
  Hs.Incoming n -> Incoming (fromIntegral n)

hsFileSlot :: Word64 -> Maybe Word8
hsFileSlot n
  | n > fromIntegral (maxBound :: Word8) = Nothing
  | otherwise = Just (fromIntegral n)

hsFileRef :: FileRef -> Maybe Hs.FileRef
hsFileRef = \case
  Outgoing n -> Hs.Outgoing <$> hsFileSlot n
  Incoming n -> Hs.Incoming <$> hsFileSlot n

fileControl' :: Hs.FileControl -> FileControl
fileControl' = \case
  Hs.FileResume -> FileResume
  Hs.FilePause  -> FilePause
  Hs.FileCancel -> FileCancel

hsFileControl :: FileControl -> Hs.FileControl
hsFileControl = \case
  FileResume -> Hs.FileResume
  FilePause  -> Hs.FilePause
  FileCancel -> Hs.FileCancel

fileError :: Hs.FileError -> FileError
fileError = \case
  Hs.FileFriendNotFound     -> FileFriendNotFound
  Hs.FileFriendNotConnected -> FileFriendNotConnected
  Hs.FileNotFound           -> FileNotFound
  Hs.FileNameTooLong        -> FileNameTooLong
  Hs.FileTooMany            -> FileTooMany
  Hs.FileBadState           -> FileBadState
  Hs.FileBadChunk           -> FileBadChunk
  Hs.FileSendQueueFull      -> FileSendQueueFull

joinError :: Hs.JoinError -> JoinError
joinError = \case
  Hs.JoinBadCookie          -> JoinBadCookie
  Hs.JoinWrongType          -> JoinWrongType
  Hs.JoinFriendNotConnected -> JoinFriendNotConnected
  Hs.JoinAlreadyJoined      -> JoinAlreadyJoined
  Hs.JoinTooMany            -> JoinTooMany

conferencePeer :: Hs.ConferencePeer -> ConferencePeer
conferencePeer p = ConferencePeer (Hs.conferencePeerPublicKey p) (Hs.conferencePeerName p)

exitType :: Hs.ExitType -> ExitType
exitType = \case
  Hs.ExitQuit             -> ExitQuit
  Hs.ExitTimeout          -> ExitTimeout
  Hs.ExitDisconnected     -> ExitDisconnected
  Hs.ExitSelfDisconnected -> ExitSelfDisconnected
  Hs.ExitKicked           -> ExitKicked
  Hs.ExitSyncError        -> ExitSyncError

acceptError :: Hs.AcceptError -> AcceptError
acceptError = \case
  Hs.AcceptBadInvite     -> AcceptBadInvite
  Hs.AcceptAlreadyJoined -> AcceptAlreadyJoined
  Hs.AcceptBadNick       -> AcceptBadNick
  Hs.AcceptTooMany       -> AcceptTooMany
  Hs.AcceptFailed        -> AcceptFailed

groupSendError :: Hs.GroupSendError -> GroupSendError
groupSendError = \case
  Hs.GroupSendNoGroup      -> GroupSendNoGroup
  Hs.GroupSendTooLong      -> GroupSendTooLong
  Hs.GroupSendEmpty        -> GroupSendEmpty
  Hs.GroupSendNotConnected -> GroupSendNotConnected
  Hs.GroupSendNoPeer       -> GroupSendNoPeer
  Hs.GroupSendNoVoice      -> GroupSendNoVoice
  Hs.GroupSendQueueFull    -> GroupSendNotConnected

role :: Hs.Role -> Role
role = \case
  Hs.Founder   -> Founder
  Hs.Moderator -> Moderator
  Hs.User      -> User
  Hs.Observer  -> Observer

hsRole :: Role -> Hs.Role
hsRole = \case
  Founder   -> Hs.Founder
  Moderator -> Hs.Moderator
  User      -> Hs.User
  Observer  -> Hs.Observer

voice :: Hs.Voice -> Voice
voice = \case
  Hs.VoiceAll        -> VoiceAll
  Hs.VoiceModerators -> VoiceModerators
  Hs.VoiceFounder    -> VoiceFounder

hsVoice :: Voice -> Hs.Voice
hsVoice = \case
  VoiceAll        -> Hs.VoiceAll
  VoiceModerators -> Hs.VoiceModerators
  VoiceFounder    -> Hs.VoiceFounder

modError :: Hs.ModError -> ModError
modError = \case
  Hs.ModNoGroup    -> ModNoGroup
  Hs.ModNoPeer     -> ModNoPeer
  Hs.ModNotAllowed -> ModNotAllowed
  Hs.ModNoChange   -> ModNoChange
  Hs.ModFailed     -> ModFailed

groupPeer :: Hs.GroupPeer -> GroupPeer
groupPeer p = GroupPeer (Hs.groupPeerKey p) (Hs.groupPeerName p) (Hs.groupPeerStatus p) (role (Hs.groupPeerRole p))

settings :: Hs.GroupSettings -> GroupSettings
settings s = GroupSettings (Hs.groupPrivate s) (Hs.groupPassword s) (Hs.groupPeerLimit s) (Hs.groupTopicLock s) (voice (Hs.groupVoice s))
