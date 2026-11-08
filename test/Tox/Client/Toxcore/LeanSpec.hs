{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications  #-}
module Tox.Client.Toxcore.LeanSpec (spec) where

import           Control.Concurrent                 (forkIO, threadDelay)
import           Control.Exception                  (SomeException, bracket,
                                                     finally, try)
import           Control.Monad                      (join, replicateM, unless,
                                                     void)
import qualified Data.Binary                        as Binary
import qualified Data.ByteString                    as BS
import qualified Data.ByteString.Lazy               as LBS
import           Data.Word                          (Word16)
import qualified Network.Socket                     as Socket
import qualified Network.Socket.ByteString          as SocketBS
import           System.Timeout                     (timeout)
import           Test.Hspec                         (Spec, describe,
                                                     expectationFailure, it,
                                                     parallel, shouldBe,
                                                     shouldSatisfy)
import qualified Tox.Client.Toxcore                 as Tox
import           Tox.Client.Toxcore.Network         (quiet, withNetwork)
import           Tox.Client.Types                   (GroupKind (..))
import qualified Tox.Crypto.Core.KeyPair            as KeyPair
import qualified Tox.Network.Core.HostAddress       as Host
import           Tox.Network.Core.NodeInfo          (NodeInfo (NodeInfo))
import           Tox.Network.Core.PortNumber        (PortNumber (..))
import           Tox.Network.Core.SocketAddress     (SocketAddress (..))
import           Tox.Network.Core.TransportProtocol (TransportProtocol (TCP))

import qualified Tox.Persistence                    as P
import qualified Tox.Persistence.Groups             as PG

import           Tox.Client.Toxcore.C               (cToxcore)
import           Tox.Client.Toxcore.Hs              (hsToxcore)
import           Tox.Client.Toxcore.Laws            (Peer (..), World (..))
import           Tox.Client.Toxcore.Lean            (leanToxcore)
import           Tox.Client.Toxcore.Saved           (sectionsOf)
import           Tox.Client.Toxcore.World           (simulated)

-- | Start a lean-toxcore instance on a dedicated UDP port.
started :: Tox.Options -> Int -> IO Tox.Tox
started options n = Tox.engineStart leanToxcore options { Tox.optUdpPorts = (port n, port n) } [] >>= \case
  Right tox -> pure tox
  Left err  -> fail ("lean-toxcore didn't start: " <> show err)

port :: Int -> Word16
port n = 34600 + fromIntegral n

-- | Wait up to the given number of seconds for a matching event.
awaiting :: Tox.Tox -> Int -> (Tox.Event -> Bool) -> IO Tox.Event
awaiting tox seconds wanted = timeout (seconds * 1000000) go >>= maybe (fail "timed out waiting for event") pure
  where
    go = Tox.nextEvent tox >>= \e -> if wanted e then pure e else go

-- | Wait until all of these events arrived. The order doesn't matter.
awaitingAll :: Tox.Tox -> Int -> [Tox.Event -> Bool] -> IO ()
awaitingAll _ _ [] = pure ()
awaitingAll tox seconds wanted = do
  e <- awaiting tox seconds (\e -> any ($ e) wanted)
  awaitingAll tox seconds (filter (not . ($ e)) wanted)

-- | Add two instances as mutual friends, bootstrap both, and wait until they
-- connect.
befriended :: NodeInfo -> Tox.Tox -> Tox.Tox -> IO ()
befriended node alice bob = do
  Right () <- Tox.friendAddNoRequest alice (Tox.selfPublicKey bob)
  Right () <- Tox.friendAddNoRequest bob (Tox.selfPublicKey alice)
  Tox.bootstrap alice node
  Tox.bootstrap bob node
  mapM_ (\tox -> awaiting tox 60 (\case
    Tox.FriendConnectionChanged _ status -> status /= Tox.NotConnected
    _ -> False)) [alice, bob]

isFriendConnected :: Tox.Event -> Bool
isFriendConnected = \case
  Tox.FriendConnectionChanged _ status -> status /= Tox.NotConnected
  _                                    -> False

-- | Override the handshake mode when starting an engine.
withHandshake :: Tox.HandshakeMode -> Tox.Engine -> Tox.Engine
withHandshake mode engine = engine
  { Tox.engineStart = \opts -> Tox.engineStart engine opts { Tox.optHandshakeMode = mode }
  , Tox.engineMachine = fmap (\start opts -> start opts { Tox.optHandshakeMode = mode }) (Tox.engineMachine engine)
  }

-- | Start two mutual friends in a simulated network and stop both afterwards.
withSimulatedFriends :: Tox.Engine -> Tox.Engine -> (World -> Peer -> Peer -> IO a) -> IO a
withSimulatedFriends left right f = do
  world <- simulated 1 [hsToxcore]
  bracket (worldSpawn world left) (Tox.kill . peerTox) $ \alice ->
    bracket (worldSpawn world right) (Tox.kill . peerTox) $ \bob -> do
      Right () <- Tox.friendAddNoRequest (peerTox alice) (Tox.selfPublicKey (peerTox bob))
      Right () <- Tox.friendAddNoRequest (peerTox bob) (Tox.selfPublicKey (peerTox alice))
      f world alice bob

-- | Advance a simulated world until a peer emits a matching event.
awaitSimulated :: World -> Peer -> Int -> (Tox.Event -> Bool) -> IO Tox.Event
awaitSimulated world peer boundMs wanted = go boundMs
  where
    stepMs = 100
    go left = do
      events <- peerEvents peer
      case filter wanted events of
        e : _ -> pure e
        [] | left <= 0 -> fail "timed out waiting for simulated event"
           | otherwise -> worldPass world stepMs >> go (left - stepMs)

-- | Strip saved peers from a serialised group.
forgetful :: BS.ByteString -> BS.ByteString
forgetful saved = case Binary.decodeOrFail (LBS.fromStrict saved) of
  Right (_, _, P.SaveData sections) -> LBS.toStrict (Binary.encode (P.SaveData (map stripped sections)))
  Left _ -> saved
  where
    stripped = \case
      P.SectionGroups (PG.Groups groups) -> P.SectionGroups (PG.Groups [g { PG.groupSavedPeers = PG.SavedPeers [] } | g <- groups])
      section -> section

-- | Most of these examples wait for real sockets, so they run at the same time.
spec :: Spec
spec = parallel . describe "lean-toxcore" $ do
  it "starts with a 38-byte Tox address" $ do
    tox <- started quiet { Tox.optUdpEnabled = False } 0
    address <- Tox.selfAddress tox
    Tox.kill tox
    BS.length address `shouldBe` 38

  it "uses the given secret key" $ do
    keys <- KeyPair.newKeyPair
    tox <- started quiet { Tox.optUdpEnabled = False, Tox.optSaveData = Tox.SecretKey (KeyPair.secretKey keys) } 0
    let key = Tox.selfPublicKey tox
    secret <- Tox.selfSecretKey tox
    Tox.kill tox
    key `shouldBe` KeyPair.publicKey keys
    secret `shouldBe` KeyPair.secretKey keys

  it "exports a generated secret key that restores the same identity" $ do
    first <- started quiet { Tox.optUdpEnabled = False } 0
    let pk = Tox.selfPublicKey first
    sk <- Tox.selfSecretKey first
    Tox.kill first
    second <- started quiet { Tox.optUdpEnabled = False, Tox.optSaveData = Tox.SecretKey sk } 0
    let pk' = Tox.selfPublicKey second
    Tox.kill second
    pk' `shouldBe` pk

  describe "NoiseOnly handshake" $ do
    let isMessage = \case
          Tox.FriendMessage {} -> True
          _                    -> False
        exchange left right = withSimulatedFriends left right $ \world alice bob -> do
          _ <- awaitSimulated world alice 90000 isFriendConnected
          _ <- awaitSimulated world bob 90000 isFriendConnected
          sentThere <- Tox.friendSendMessage (peerTox alice) (Tox.selfPublicKey (peerTox bob)) Tox.MessageNormal "from alice"
          sentBack <- Tox.friendSendMessage (peerTox bob) (Tox.selfPublicKey (peerTox alice)) Tox.MessageNormal "from bob"
          sentThere `shouldSatisfy` either (const False) (const True)
          sentBack `shouldSatisfy` either (const False) (const True)
          gotBob <- awaitSimulated world bob 30000 isMessage
          gotAlice <- awaitSimulated world alice 30000 isMessage
          gotBob `shouldBe` Tox.FriendMessage (Tox.selfPublicKey (peerTox alice)) Tox.MessageNormal "from alice"
          gotAlice `shouldBe` Tox.FriendMessage (Tox.selfPublicKey (peerTox bob)) Tox.MessageNormal "from bob"

    it "connects and exchanges messages with hs-toxcore" $
      exchange (withHandshake Tox.NoiseOnly leanToxcore) (withHandshake Tox.NoiseOnly hsToxcore)

    it "connects and exchanges messages with lean-toxcore" $
      exchange (withHandshake Tox.NoiseOnly leanToxcore) (withHandshake Tox.NoiseOnly leanToxcore)

    it "does not connect to a LegacyOnly peer" $
      withSimulatedFriends (withHandshake Tox.NoiseOnly leanToxcore) (withHandshake Tox.LegacyOnly leanToxcore) $ \world alice bob -> do
        worldPass world 30000
        aliceStatus <- Tox.selfConnectionStatus (peerTox alice)
        bobStatus <- Tox.selfConnectionStatus (peerTox bob)
        aliceEvents <- peerEvents alice
        bobEvents <- peerEvents bob
        (aliceStatus, bobStatus) `shouldSatisfy` (\(a, b) -> a /= Tox.NotConnected && b /= Tox.NotConnected)
        filter isFriendConnected (aliceEvents ++ bobEvents) `shouldBe` []

  it "reports sizes, timings, and traffic after activity" $ do
    world <- simulated 1 [hsToxcore]
    bracket (worldSpawn world leanToxcore) (Tox.kill . peerTox) $ \alice -> do
      _ <- awaitSimulated world alice 30000 $ \case
        Tox.SelfConnectionChanged status -> status /= Tox.NotConnected
        _                                -> False
      let tox = peerTox alice
          isUdp way = \case
            Tox.Packets w Tox.Udp _ -> w == way
            _                       -> False
      sz <- Tox.sizes tox
      tr <- Tox.traffic tox
      tm <- Tox.timings tox
      sz `shouldSatisfy` (not . null)
      -- Lanes exposes the last completed 10 s wall-clock window (covered by
      -- LanesSpec), so it may be empty here without waiting.
      tm `shouldSatisfy` all ((> 0) . Tox.laneCount)
      tr `shouldSatisfy` any (isUdp Tox.Sent . fst)
      tr `shouldSatisfy` any (isUdp Tox.Received . fst)

  it "rejects empty or oversized group messages and unknown private peers" $ do
    unknownPeer <- KeyPair.publicKey <$> KeyPair.newKeyPair
    tox <- started quiet { Tox.optUdpEnabled = False } 0
    (`finally` Tox.kill tox) $ do
      Just g <- Tox.groupNew tox True "group" "me"
      publicEmpty <- Tox.groupSendMessage tox g Tox.MessageNormal ""
      publicTooLong <- Tox.groupSendMessage tox g Tox.MessageNormal (BS.replicate 1373 97)
      privateTooLong <- Tox.groupSendPrivateMessage tox g unknownPeer Tox.MessageNormal (BS.replicate 1368 97)
      privateAtLimit <- Tox.groupSendPrivateMessage tox g unknownPeer Tox.MessageNormal (BS.replicate 1367 97)
      (publicEmpty, publicTooLong, privateTooLong, privateAtLimit) `shouldBe`
        (Left Tox.GroupSendEmpty, Left Tox.GroupSendTooLong, Left Tox.GroupSendTooLong, Left Tox.GroupSendNoPeer)

  it "rejects invalid group joins, and joins a group that we have again" $ do
    tox <- started quiet { Tox.optUdpEnabled = False } 0
    (`finally` Tox.kill tox) $ do
      Just g <- Tox.groupNew tox True "group" "me"
      let chat = Tox.chatIdBytes g
      short <- Tox.groupJoin tox (BS.take 16 chat) "me" ""
      emptyNick <- Tox.groupJoin tox (BS.replicate 32 0) "" ""
      again <- Tox.groupJoin tox chat "me" ""
      name <- Tox.groupName tox g
      role <- Tox.groupSelfRole tox g
      (short, emptyNick, again) `shouldBe` (Left Tox.AcceptBadInvite, Left Tox.AcceptBadNick, Right g)
      (name, role) `shouldBe` (Just "group", Just Tox.Founder)

  it "reports PortInUse for a busy TCP relay port and closes it on kill" $ do
    let tcpPort = port 25
    first <- started quiet { Tox.optUdpEnabled = False, Tox.optTcpPort = Just tcpPort } 0
    busy <- Tox.engineStart leanToxcore quiet { Tox.optUdpPorts = (port 26, port 26), Tox.optTcpPort = Just tcpPort } []
      `finally` Tox.kill first
    case busy of
      Right extra -> Tox.kill extra >> expectationFailure "expected PortInUse"
      Left err    -> err `shouldBe` Tox.PortInUse
    second <- started quiet { Tox.optTcpPort = Just tcpPort } 26
    Tox.kill second

  it "tells a stranger from a friend that is away" $ do
    stranger <- KeyPair.publicKey <$> KeyPair.newKeyPair
    away <- KeyPair.publicKey <$> KeyPair.newKeyPair
    tox <- started quiet { Tox.optUdpEnabled = False } 0
    added <- Tox.friendAddNoRequest tox away
    let sendTo friend = (,,,)
          <$> Tox.friendSendMessage tox friend Tox.MessageNormal "hi"
          <*> Tox.friendSendLosslessPacket tox friend (BS.pack [160, 1])
          <*> Tox.fileSend tox friend 0 1 Nothing "a"
          <*> Tox.fileSendChunk tox friend 1 0 "x"
    toStranger <- sendTo stranger
    toAway <- sendTo away
    Tox.kill tox
    (added, toStranger, toAway) `shouldBe`
      ( Right ()
      , (Left Tox.SendFriendNotFound, Left Tox.CustomFriendNotFound, Left Tox.FileFriendNotFound, Left Tox.FileFriendNotFound)
      , (Left Tox.SendFriendNotConnected, Left Tox.CustomFriendNotConnected, Left Tox.FileFriendNotConnected, Left Tox.FileFriendNotConnected) )

  it "delivers messages between two friends over a c-toxcore network" . withNetwork $ \node -> do
    alice <- started quiet 1
    bob <- started quiet 2
    befriended node alice bob
    sent <- Tox.friendSendMessage alice (Tox.selfPublicKey bob) Tox.MessageNormal "hello"
    sent `shouldSatisfy` either (const False) (const True)
    got <- awaiting bob 20 (\case
      Tox.FriendMessage {} -> True
      _ -> False)
    Tox.kill alice
    Tox.kill bob
    got `shouldBe` Tox.FriendMessage (Tox.selfPublicKey alice) Tox.MessageNormal "hello"

  describe "with a friend on c-toxcore" $ do
    let together f = withNetwork $ \node -> do
          alice <- started quiet 3
          Right bob <- Tox.engineStart cToxcore quiet { Tox.optUdpPorts = (port 4, port 4) } []
          befriended node alice bob
          f alice bob `finally` (Tox.kill alice >> Tox.kill bob)

    it "sends a file" . together $ \alice bob -> do
      let content = BS.replicate 3000 7
      Right n <- Tox.fileSend alice (Tox.selfPublicKey bob) 0 (fromIntegral (BS.length content)) Nothing "file.bin"
      Tox.FileReceive _ m _ size _ name <- awaiting bob 20 (\case
        Tox.FileReceive {} -> True
        _ -> False)
      (size, name) `shouldBe` (3000, "file.bin")
      Right () <- Tox.fileControl bob (Tox.selfPublicKey alice) (Tox.Incoming m) Tox.FileResume
      let serving = Tox.nextEvent alice >>= \case
            Tox.FileChunkRequest _ k position 0 | k == n -> pure position
            Tox.FileChunkRequest _ k position size' | k == n -> do
              Right () <- Tox.fileSendChunk alice (Tox.selfPublicKey bob) n position
                (BS.take (fromIntegral size') (BS.drop (fromIntegral position) content))
              serving
            _ -> serving
          taking got = Tox.nextEvent bob >>= \case
            Tox.FileReceiveChunk _ k _ chunk | k == m -> if BS.null chunk then pure got else taking (got <> chunk)
            _ -> taking got
      -- This thread exits when the engine stops.
      _ <- forkIO (void (try @SomeException serving))
      received <- timeout 30000000 (taking BS.empty)
      received `shouldBe` Just content
      -- Sending a chunk for an unknown transfer returns FileNotFound (not
      -- retryable).
      unknown <- Tox.fileSendChunk alice (Tox.selfPublicKey bob) 200 0 "x"
      largeUnknown <- Tox.fileSendChunk alice (Tox.selfPublicKey bob) 100000 0 "x"
      (unknown, largeUnknown) `shouldBe` (Left Tox.FileNotFound, Left Tox.FileNotFound)

    it "invites the friend to a group and receives a message" . together $ \alice bob -> do
      Just g <- Tox.groupNew alice True "group" "alice"
      True <- Tox.groupInviteFriend alice g (Tox.selfPublicKey bob)
      Tox.GroupInvite _ invite name <- awaiting bob 20 (\case
        Tox.GroupInvite {} -> True
        _ -> False)
      name `shouldBe` "group"
      Right g' <- Tox.groupInviteAccept bob (Tox.selfPublicKey alice) invite "bob" ""
      _ <- awaiting alice 60 (\case
        Tox.GroupPeerJoin {} -> True
        _ -> False)
      _ <- awaiting bob 60 (\case
        Tox.GroupPeerJoin {} -> True
        _ -> False)
      Right _ <- Tox.groupSendMessage bob g' Tox.MessageNormal "from c"
      Tox.GroupMessage _ p _ message _ <- awaiting alice 20 (\case
        Tox.GroupMessage {} -> True
        _ -> False)
      peers <- Tox.groupPeers alice g
      (message, [Tox.groupPeerName x | x <- peers, Tox.groupPeerKey x == p]) `shouldBe` ("from c", ["bob"])
      empty <- Tox.groupSendPrivateMessage alice g p Tox.MessageNormal ""
      tooLong <- Tox.groupSendPrivateMessage alice g p Tox.MessageNormal (BS.replicate 1368 97)
      sameRole <- Tox.groupSetRole alice g p Tox.User
      (empty, tooLong, sameRole) `shouldBe` (Left Tox.GroupSendEmpty, Left Tox.GroupSendTooLong, Left Tox.ModNoChange)

    it "invites the friend to a conference and exchanges messages" . together $ \alice bob -> do
      Just c <- Tox.conferenceNew alice
      True <- Tox.conferenceInvite alice (Tox.selfPublicKey bob) c
      Tox.ConferenceInvite _ _ cookie <- awaiting bob 20 (\case
        Tox.ConferenceInvite {} -> True
        _ -> False)
      Right c' <- Tox.conferenceJoin bob (Tox.selfPublicKey alice) cookie
      _ <- awaiting bob 60 (\case
        Tox.ConferenceConnected {} -> True
        _ -> False)
      -- Each side should receive messages from the other without seeing echoes.
      let saying tox n text = Tox.conferenceSendMessage tox n Tox.MessageNormal text >>= \sent ->
            if sent then pure () else threadDelay 500000 >> saying tox n text
          heard tox end = timeout 30000000 (go []) >>= maybe (fail "timed out waiting for conference message") pure
            where
              go got = Tox.nextEvent tox >>= \case
                Tox.ConferenceMessage _ _ _ m | m == end -> pure (reverse (m : got))
                                              | otherwise -> go (m : got)
                _ -> go got
      saying alice c "from lean"
      atBob <- heard bob "from lean"
      saying bob c' "from c"
      atAlice <- heard alice "from c"
      saying alice c "the end"
      atBob' <- heard bob "the end"
      (atAlice, atBob ++ atBob') `shouldBe` (["from c"], ["from lean", "the end"])

    it "rejoins a saved group after a restart" . withNetwork $ \node -> do
      keys <- KeyPair.newKeyPair
      let options = quiet { Tox.optSaveData = Tox.SecretKey (KeyPair.secretKey keys), Tox.optUdpPorts = (port 5, port 5) }
      Right alice <- Tox.engineStart leanToxcore options []
      Right bob <- Tox.engineStart cToxcore quiet { Tox.optUdpPorts = (port 6, port 6) } []
      (`finally` Tox.kill bob) $ do
        befriended node alice bob
        Just g <- Tox.groupNew bob True "group" "bob"
        True <- Tox.groupInviteFriend bob g (Tox.selfPublicKey alice)
        Tox.GroupInvite _ invite _ <- awaiting alice 20 (\case
          Tox.GroupInvite {} -> True
          _ -> False)
        Right mine <- Tox.groupInviteAccept alice (Tox.selfPublicKey bob) invite "alice" ""
        -- Save right after joining before we know any peers.
        _ <- awaiting alice 60 (\case
          Tox.GroupSelfJoin {} -> True
          _ -> False)
        Just saved <- Tox.groupSave alice mine
        Tox.kill alice
        Right alice' <- Tox.engineStart leanToxcore options [(NgcGroup, saved)]
        (`finally` Tox.kill alice') $ do
          Just back <- Tox.groupRestore alice' saved
          Right () <- Tox.friendAddNoRequest alice' (Tox.selfPublicKey bob)
          Tox.bootstrap alice' node
          -- Wait for a peer to join before sending. It can be faster than our own join.
          awaitingAll alice' 90
            [ \case { Tox.GroupSelfJoin n -> n == back; _ -> False }
            , \case { Tox.GroupPeerJoin {} -> True; _ -> False } ]
          Right _ <- Tox.groupSendMessage alice' back Tox.MessageNormal "back again"
          Tox.GroupMessage _ _ _ message _ <- awaiting bob 30 (\case
            Tox.GroupMessage {} -> True
            _ -> False)
          message `shouldBe` "back again"

    it "joins a conference once and rejects duplicate, short, or wrong-type cookies" . together $ \alice bob -> do
      Just c <- Tox.conferenceNew bob
      True <- Tox.conferenceInvite bob (Tox.selfPublicKey alice) c
      Tox.ConferenceInvite _ _ cookie <- awaiting alice 20 (\case
        Tox.ConferenceInvite {} -> True
        _ -> False)
      Right _ <- Tox.conferenceJoin alice (Tox.selfPublicKey bob) cookie
      again <- Tox.conferenceJoin alice (Tox.selfPublicKey bob) cookie
      short <- Tox.conferenceJoin alice (Tox.selfPublicKey bob) (BS.take 20 cookie)
      let badTypeCookie = BS.take 2 cookie <> BS.singleton 2 <> BS.drop 3 cookie
      wrongType <- Tox.conferenceJoin alice (Tox.selfPublicKey bob) badTypeCookie
      (again, short, wrongType) `shouldBe` (Left Tox.JoinAlreadyJoined, Left Tox.JoinBadCookie, Left Tox.JoinWrongType)

  it "tries a TCP relay only through the configured proxy" $ do
    listener <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
    (`finally` Socket.close listener) $ do
      Socket.bind listener (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
      Socket.listen listener 1
      proxyPort <- Socket.socketPort listener
      tox <- started quiet { Tox.optProxy = Just (Tox.Proxy Tox.Socks5Proxy "127.0.0.1" (fromIntegral proxyPort)) } 19
      (`finally` Tox.kill tox) $ do
        -- Use a non-existent relay address so only the proxy could reach it.
        Tox.addTcpRelay tox (NodeInfo TCP (SocketAddress (Host.IPv4 (Host.tupleToHostAddress (192, 0, 2, 1))) (PortNumber 33445)) (Tox.selfPublicKey tox))
        greeting <- timeout 20000000 $ bracket (fst <$> Socket.accept listener) Socket.close (`SocketBS.recv` 16)
        -- SOCKS5 greeting starts with version byte 5.
        fmap (BS.take 1) greeting `shouldBe` Just (BS.pack [5])

  it "exchanges custom and call-signalling packets with hs-toxcore" . withNetwork $ \node -> do
    alice <- started quiet 17
    Right bob <- Tox.engineStart hsToxcore quiet { Tox.optUdpPorts = (port 18, port 18) } []
    (`finally` (Tox.kill alice >> Tox.kill bob)) $ do
      befriended node alice bob
      let custom tox = timeout 20000000 go >>= maybe (fail "timed out waiting for packet") pure
            where
              go = Tox.nextEvent tox >>= \case
                Tox.FriendLosslessPacket _ packet -> pure (Right packet)
                Tox.FriendLossyPacket _ packet -> pure (Left packet)
                _ -> go
          -- Packet ID 69 is call signalling, which toxcore passes through to
          -- clients.
          lossless = [BS.pack [160, 1, 2, 3], BS.pack [69, 4, 5]]
          lossy = BS.pack [200, 6, 7]
          exchange from to = do
            sent <- mapM (Tox.friendSendLosslessPacket from (Tox.selfPublicKey to)) lossless
            got <- mapM (const (custom to)) lossless
            Tox.friendQueueLossyPacket from (Tox.selfPublicKey to) lossy
            last' <- custom to
            pure (sent, got, last')
      there <- exchange alice bob
      back <- exchange bob alice
      let expected = ([Right (), Right ()], map Right lossless, Left lossy)
      (there, back) `shouldBe` (expected, expected)

  describe "rejoining a saved group" $ do
    -- Restart an engine with its saved group. 'comesBack' drops the saved peer
    -- addresses. The engine then reconnects through a friend in the group.
    -- 'moves' keeps them and restores the group on another backend.
    let comesBack name leaving staying first = moves name leaving leaving staying forgetful first
        -- Stop one engine and restore the saved group state on another engine.
        moves name leaving returning staying keeping first = it name . withNetwork $ \node -> do
          keys <- KeyPair.newKeyPair
          let options = quiet { Tox.optSaveData = Tox.SecretKey (KeyPair.secretKey keys), Tox.optUdpPorts = (port first, port first) }
          Right alice <- Tox.engineStart leaving options []
          Right bob <- Tox.engineStart staying quiet { Tox.optUdpPorts = (port (first + 1), port (first + 1)) } []
          (`finally` Tox.kill bob) $ do
            befriended node alice bob
            Just g <- Tox.groupNew bob True "group" "bob"
            True <- Tox.groupInviteFriend bob g (Tox.selfPublicKey alice)
            Tox.GroupInvite _ invite _ <- awaiting alice 20 (\case
              Tox.GroupInvite {} -> True
              _ -> False)
            Right mine <- Tox.groupInviteAccept alice (Tox.selfPublicKey bob) invite "alice" ""
            _ <- awaiting alice 60 (\case
              Tox.GroupPeerJoin {} -> True
              _ -> False)
            Just saved <- Tox.groupSave alice mine
            Tox.kill alice
            let kept = keeping saved
            Right alice' <- Tox.engineStart returning options [(NgcGroup, kept)]
            (`finally` Tox.kill alice') $ do
              Just back <- Tox.groupRestore alice' kept
              Right () <- Tox.friendAddNoRequest alice' (Tox.selfPublicKey bob)
              Tox.bootstrap alice' node
              Tox.GroupPeerJoin n _ <- awaiting alice' 90 (\case
                Tox.GroupPeerJoin {} -> True
                _ -> False)
              n `shouldBe` back
    -- Switching the Tox backend should restore the saved group.
    moves "lean-toxcore restores a group saved by hs-toxcore" hsToxcore leanToxcore cToxcore id 21
    moves "lean-toxcore restores a group saved by c-toxcore" cToxcore leanToxcore hsToxcore id 23
    comesBack "lean-toxcore rejoins via hs-toxcore" leanToxcore hsToxcore 7
    comesBack "hs-toxcore rejoins via lean-toxcore" hsToxcore leanToxcore 9
    comesBack "hs-toxcore rejoins via c-toxcore" hsToxcore cToxcore 13
    comesBack "c-toxcore rejoins via hs-toxcore" cToxcore hsToxcore 15
    comesBack "lean-toxcore rejoins via c-toxcore" leanToxcore cToxcore 27
    comesBack "c-toxcore rejoins via lean-toxcore" cToxcore leanToxcore 29

  it "preserves a group across a restart" $ do
    keys <- KeyPair.newKeyPair
    let options = quiet { Tox.optSaveData = Tox.SecretKey (KeyPair.secretKey keys), Tox.optUdpEnabled = False }
    tox <- started options 0
    Just g <- Tox.groupNew tox True "group" "me"
    name <- Tox.groupName tox g
    role <- Tox.groupSelfRole tox g
    Just saved <- Tox.groupSave tox g
    Tox.kill tox
    Right tox' <- Tox.engineStart leanToxcore options [(NgcGroup, saved)]
    restored <- Tox.groupRestore tox' saved
    name' <- traverse (Tox.groupName tox') restored
    Tox.kill tox'
    unless (BS.length (Tox.chatIdBytes g) == 32) $ expectationFailure "the group has no chat ID"
    (name, role) `shouldBe` (Just "group", Just Tox.Founder)
    (restored, name') `shouldBe` (Just g, Just (Just "group"))

  -- The group itself only has room for 100 peers.
  it "remembers the other members of a big group across a restart" $ do
    keys <- KeyPair.newKeyPair
    others <- replicateM 3 (KeyPair.publicKey <$> KeyPair.newKeyPair)
    let options = quiet { Tox.optSaveData = Tox.SecretKey (KeyPair.secretKey keys), Tox.optUdpEnabled = False }
        membersOf bytes = [ PG.membersKeys m | P.SectionGroupMembers (PG.AllMembers ms) <- sectionsOf bytes, m <- ms ]
    tox <- started options 0
    Just g <- Tox.groupNew tox True "group" "me"
    Just saved <- Tox.groupSave tox g
    Tox.kill tox
    let members = P.SectionGroupMembers (PG.AllMembers [PG.Members (Tox.chatIdBytes g) others])
        big = LBS.toStrict . Binary.encode . P.SaveData $ filter (/= P.SectionEOF) (sectionsOf saved) ++ [members, P.SectionEOF]
    Right tox' <- Tox.engineStart leanToxcore options [(NgcGroup, big)]
    again <- traverse (Tox.groupSave tox') =<< Tox.groupRestore tox' big
    Tox.kill tox'
    maybe [] membersOf (join again) `shouldBe` [others]

  it "preserves a conference across a restart" $ do
    keys <- KeyPair.newKeyPair
    let options = quiet { Tox.optSaveData = Tox.SecretKey (KeyPair.secretKey keys), Tox.optUdpEnabled = False }
    tox <- started options 0
    Just c <- Tox.conferenceNew tox
    True <- Tox.conferenceSetTitle tox c "room"
    Just saved <- Tox.conferenceSave tox c
    Tox.kill tox
    Right tox' <- Tox.engineStart leanToxcore options [(TextConference, saved)]
    restored <- Tox.conferenceRestore tox' saved
    title <- traverse (Tox.conferenceTitle tox') restored
    Tox.kill tox'
    (restored, title) `shouldBe` (Just c, Just (Just "room"))
