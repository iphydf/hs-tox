{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
module Tox.Client.HomeSpec (spec) where

import           Control.Monad          (forM_)
import qualified Data.Aeson             as Aeson
import qualified Data.ByteString        as BS
import qualified Data.Map.Strict        as Map
import           Data.Maybe             (listToMaybe)
import qualified Data.Text              as Text
import qualified Data.Text.Encoding     as Text
import           Data.Time              (UTCTime, addUTCTime)
import           Test.Hspec
import qualified Tox.Client.Toxcore     as Tox
import qualified Tox.Share.History      as History
import qualified Tox.Share.Info         as Info
import qualified Tox.Sync.Account       as Sync
import qualified Tox.Sync.Event         as Sync
import qualified Tox.Sync.Fact          as Sync
import qualified Tox.Sync.Frame         as Frame
import qualified Tox.Sync.Id            as Sync
import qualified Tox.Sync.Preview       as Sync
import qualified Tox.Sync.Protocol      as Sync
import qualified Tox.Sync.Setting       as Sync
import qualified Tox.Sync.Store         as Sync
import qualified Tox.Sync.Wake          as Wake

import           Tox.Client
import           Tox.Client.Conformance
import qualified Tox.Client.Home        as Home
import qualified Tox.Client.Linked      as Linked
import           Tox.Client.Sample      hiding (commands)
import           Tox.Client.Types
import           Tox.Client.Update

-- | Tox ID of the sample home profile.
homeAddress :: Text.Text
homeAddress = toxId (Text.replicate 8 "5A17ED00") "0BADF00D"

home, tablet :: ContactId
home = ContactId (Text.take 64 homeAddress)
tablet = ContactId (Text.replicate 32 "DD")

tabletKey :: Sync.PublicKey
tabletKey = Sync.PublicKey (BS.replicate 32 0xdd)

homeKey :: Sync.PublicKey
homeKey = Sync.PublicKey (BS.concat (replicate 8 (BS.pack [0x5a, 0x17, 0xed, 0x00])))

code :: Text.Text
code = "00112233445566778899aabbccddeeff"

endpoint :: Sync.Endpoint
endpoint = Sync.Endpoint "https://push.example/tablet" (BS.replicate 65 4) (BS.replicate 16 5) False

-- | The paired home and tablet, which has a push endpoint.
pushing :: ((Client, [Command]), (Client, [Command]))
pushing = on False [SetPushEndpoint (Just endpoint)] paired

-- | The same home after the tablet went offline.
alone :: Client
alone = fst (run [FriendOnline tablet False] (fst (fst pushing)))

-- | Run events at a time and get the pushes.
pushesAt :: UTCTime -> [Event] -> Client -> (Client, [Wake.Push])
pushesAt time events client = (new, [p | WakeDevice to p Nothing <- cs, to == endpoint])
  where (new, cs) = foldl (\(c, done) e -> (done ++) <$> update unseen { viewingTime = time } e c) (client, []) events

-- | A time on the third day at 9 o'clock.
second :: Integer -> UTCTime
second s = addUTCTime (fromInteger s) (at 3 9 0)

says :: Text.Text -> Event
says = Received alice (at 3 9 0) Tox.MessageNormal . Text.encodeUtf8

-- | New profile linking to the sample account.
linking :: Client
linking = initialClient
  { clientLinked = Just (Linked.newLinked homeAddress (Just ("pair:" <> code)) (at 1 0 0) tabletKey Sync.emptyStore) }

run :: [Event] -> Client -> (Client, [Command])
run events client = foldl (\(c, cs) e -> let (c', cs') = update unseen e c in (c', cs ++ cs')) (client, []) events

-- | A paired home and tablet with emitted commands.
paired :: ((Client, [Command]), (Client, [Command]))
paired =
  let (h1, _) = run [Pair code "Laptop" (at 3 9 0)] sample
      (h2, hs) = run [Requested tablet ("pair:" <> code), FriendOnline tablet True] h1
      (t1, ts) = run [Started "", FriendOnline home True] linking
  in settle (h2, hs) (t1, ts)

-- | Deliver sync packets until both are quiet, dropping them from the
-- commands.
settle :: (Client, [Command]) -> (Client, [Command]) -> ((Client, [Command]), (Client, [Command]))
settle a b = go (100 :: Int) a b
  where
    go 0 _ _ = error "the home and the tablet never get quiet"
    go n (h, hs) (t, ts)
      | null toTablet && null toHome && null [() | ReadThread {} <- ts] && null [() | ReadAccount {} <- ts] = ((h, hs), (t, ts))
      | otherwise =
          let (h', hs') = run (map (SyncReceived tablet (at 3 9 0)) toHome) h
              (t', ts') = run (map (SyncReceived home (at 3 9 0)) toTablet ++ [threadInMemory t g k | ReadThread g k <- ts]
                               ++ [accountInMemory t g | ReadAccount g <- ts]) t
          in go (n - 1) (h', others hs ++ hs') (t', others ts ++ ts')
      where
        -- Answer reads from memory here. The app answers them from storage.
        toTablet = [p | SendSync to packets <- hs, to == tablet, p <- packets]
          ++ [p | ReadSync to r <- hs, to == tablet, p <- readInMemory h r]
        toHome = [p | SendSync to packets <- ts, to == home, p <- packets]
          ++ [p | ReadSync to r <- ts, to == home, p <- readInMemory t r]
    others = filter (\c -> case c of SendSync {} -> False; ReadSync {} -> False; ReadThread {} -> False; ReadAccount {} -> False; _ -> True)

-- | Apply events on the selected side and settle message exchange.
on :: Bool -> [Event] -> ((Client, [Command]), (Client, [Command])) -> ((Client, [Command]), (Client, [Command]))
on atHome events ((h, _), (t, _))
  | atHome = settle (run events h) (t, [])
  | otherwise = settle (h, []) (run events t)

spec :: Spec
spec = do
  it "pairs a device once per code and excludes it from contacts" $ do
    let ((h, hs), _) = paired
    hs `shouldContain` [Befriend tablet]
    -- The home is one of the devices too.
    (Home.devices <$> clientHome h) `shouldBe` Just (Map.fromList [(homeKey, "Laptop"), (tabletKey, "")])
    Map.member tablet (clientContacts h) `shouldBe` False
    -- The code is now consumed. A second request is treated as a normal
    -- friend request.
    let (again, _) = run [Requested (ContactId (Text.replicate 32 "EE")) ("pair:" <> code)] h
    Map.size (clientRequests again) `shouldBe` Map.size (clientRequests h) + 1

  it "syncs the account profile, friends, and chats to the device" $ do
    let (_, (t, _)) = paired
    profileNickname (clientProfile t) `shouldBe` "Tox User"
    Map.map contactName (clientContacts t) `shouldBe` Map.fromList [(alice, Just "Alice"), (bob, Just "Bob")]
    map messageText (maybe [] contactMessages (Map.lookup alice (clientContacts t)))
      `shouldBe` ["Hi! Is this the Haskell client?", "It is, and it's on the network now.", "Looks good already."]
    fmap contactOnline (Map.lookup alice (clientContacts t)) `shouldBe` Just True
    Map.keys (clientRequests t) `shouldBe` [carol]

  it "sends a device message from the home and syncs delivery" $ do
    let written = on False [SetDraft (FriendChat alice) "From the tablet", Send (FriendChat alice) (at 3 9 5)] paired
        ((h, hs), _) = written
    m <- maybe (fail "not at the home") pure (lastMessage alice h)
    messageText m `shouldBe` "From the tablet"
    hs `shouldContain` [SendMessage alice (messageId m) Tox.MessageNormal "From the tablet" 0]
    let (_, (t, _)) = on True [Delivering alice (messageId m) Delivered] written
    fmap messageDelivery (lastMessage alice t) `shouldBe` Just Delivered

  it "syncs messages received and sent by the home to the device" $ do
    let (_, (t, _)) = on True [ Received alice (at 3 9 6) Tox.MessageNormal "Hello, tablet?"
                              , SetDraft (FriendChat alice) "From the home", Send (FriendChat alice) (at 3 9 7) ] paired
    map messageText (take 2 (reverse (maybe [] contactMessages (Map.lookup alice (clientContacts t)))))
      `shouldBe` ["From the home", "Hello, tablet?"]

  -- Tox also reports a device as online when it switches between TCP and UDP. The
  -- device may not notice that.
  it "keeps syncing if the connection to the device changes" $ do
    let (_, (t, _)) = on True [FriendOnline tablet True, Received alice (at 3 9 6) Tox.MessageNormal "Hello, tablet?"] paired
    (messageText <$> lastMessage alice t) `shouldBe` Just "Hello, tablet?"

  it "applies profile changes and friend additions from the device" $ do
    let dave = ContactId (Text.replicate 32 "0D")
        daveAddress = toxId (Text.replicate 32 "0D") "12345678"
        ((h, hs), _) = on False [ChangeProfile "Tablet Tom" "On the go", AcceptRequest carol, AddFriend daveAddress "Hi Dave"] paired
    (profileNickname (clientProfile h), profileStatus (clientProfile h)) `shouldBe` ("Tablet Tom", "On the go")
    Map.member carol (clientContacts h) `shouldBe` True
    hs `shouldContain` [RequestFriend daveAddress "Hi Dave"]
    Map.member dave (clientContacts h) `shouldBe` True

  it "takes the later changes of a device that muted a removed friend" $ do
    let ((h, _), (t, _)) = paired
        removed = fst (run [FriendOnline tablet False, DeleteContact alice True] h)
        changed = fst (run [FriendOnline home False, MuteChat alice Nothing, ChangeProfile "Tablet Tom" "On the go"] t)
        ((h', _), _) = settle (run [FriendOnline tablet True] removed) (run [FriendOnline home True] changed)
    profileNickname (clientProfile h') `shouldBe` "Tablet Tom"

  it "asks a device only once for an event that it can't take" $ do
    let account = Sync.accountGraph homeKey
        create = Sync.create account tabletKey (Sync.nearestTime 0)
        -- A device can't write facts.
        (fact, factBytes, store) = create (Sync.FactContent Sync.AccountSubject (Sync.Name "Tom")) Sync.emptyStore
        (_, wish, _) = create (Sync.Wish Sync.AccountSubject (Sync.Name "Tom")) store
        sends events = [SyncReceived tablet (at 3 9 0) p | p <- Frame.frames (Sync.encodeMessage (Sync.Events events))]
        asked cs = [ids | Sync.Want ids <- messagesTo tablet cs]
        (h, commands) = run (sends [wish]) (fst (fst paired))
    asked commands `shouldBe` [[fact]]
    asked (snd (run (sends [factBytes]) h)) `shouldBe` []

  it "syncs groups, members, and messages and forwards device group messages" $ do
    let joined = on True [ Invited alice team NgcGroup "Team" "invite", AnswerInvite alice team (Just "")
                         , MemberJoined team (at 3 9 0) dana, GroupConnected team (at 3 9 0)
                         , GroupReceived team (at 3 9 1) (memberKey dana) Tox.MessageNormal "Hi team" (Just 7)
                         , RolesKnown team (Just (Text.replicate 64 "4")) (Just Tox.User) [], TopicSetByUs team (at 3 9 1) "Types" ] paired
        (_, (t, _)) = joined
    g <- maybe (fail "no group on the device") pure (Map.lookup team (clientGroups t))
    groupName g `shouldBe` "Team"
    map memberName (Map.elems (groupMembers g)) `shouldBe` ["Dana"]
    [text | GroupEntry _ (Said (Just m) _ text _ _) _ <- groupEntries g, memberName m == "Dana"] `shouldBe` ["Hi team"]
    [topic | GroupEntry _ (TopicSet Nothing topic) _ <- groupEntries g] `shouldBe` ["Types"]
    let ((_, hs), _) = on False [SetDraft (GroupChat team) "Hi from the tablet", Send (GroupChat team) (at 3 9 2)] joined
    [text | SendGroupMessage gid _ _ text <- hs, gid == team] `shouldBe` ["Hi from the tablet"]

  it "syncs messages that a member recalls, even if they're older than the loaded ones" $ do
    let said n = GroupReceived team (at 3 9 n) (memberKey dana) Tox.MessageNormal "hi" (Just (fromIntegral n))
        recalled = GroupRecalled team $ Recollection (at 3 20 0) (memberKey dana) Nothing Nothing Map.empty []
          [(at 2 9 0, Just (memberKey dana), 999, History.Text False "missed")]
        (_, (t, _)) = on True ([ Invited alice team NgcGroup "Team" "invite", AnswerInvite alice team (Just "")
                               , MemberJoined team (at 3 9 0) dana, GroupConnected team (at 3 9 0) ]
                               ++ map said [1 .. 120] ++ [recalled]) paired
    [text | GroupEntry _ (Said _ _ text _ _) _ <- maybe [] groupEntries (Map.lookup team (clientGroups t)), text /= "hi"] `shouldBe` ["missed"]

  it "doesn't record old group messages again when the user scrolls back" $ do
    let said time text = GroupEntry time (Said (Just dana) Tox.MessageNormal text Delivered Nothing) (MessageId (Text.encodeUtf8 text))
        ((h, _), _) = on True [ Invited alice team NgcGroup "Team" "invite", AnswerInvite alice team (Just "")
                              , MemberJoined team (at 3 9 0) dana, GroupConnected team (at 3 9 0)
                              , GroupReceived team (at 3 9 1) (memberKey dana) Tox.MessageNormal "new" (Just 7) ] paired
        (scrolled, commands) = run [EarlierEntries team [said (at 2 9 0) "older", said (at 2 9 1) "old"]] h
        entries = maybe [] groupEntries . Map.lookup team . clientGroups
    entries scrolled `shouldBe` [said (at 2 9 0) "older", said (at 2 9 1) "old"] ++ entries h
    commands `shouldBe` []

  it "shares a device file in a group and marks it complete once offered" $ do
    let joined = on True [ Invited alice team NgcGroup "Team" "invite", AnswerInvite alice team (Just "")
                         , MemberJoined team (at 3 9 0) dana, GroupConnected team (at 3 9 0) ] paired
        blob = BS.replicate 32 0x77
        sent = on False (sharesFile team (at 3 9 1) "/sent/cat.png" "cat.png" 1000
                           ++ [FileShared (GroupChat team) (at 3 9 1) "cat.png" 1000 blob "/sent/cat.png"]) joined
        ((_, wrote), _) = sent
        fetched = on True [BlobArrived blob "/blobs/cat.png" Nothing] sent
        ((_, sharing), _) = fetched
        files c = [ (groupFileName f, attachmentState <$> groupFileData f, i)
                  | GroupEntry _ (SharedFile Nothing f _) i <- maybe [] groupEntries (Map.lookup team (clientGroups c)) ]
    [b | FetchBlob _ b _ _ <- wrote] `shouldBe` [blob]
    shared <- maybe (fail "not shared") pure
      (listToMaybe [(i, path, name) | ShareGroupFile gid i path name <- sharing, gid == team])
    let (i, path, name) = shared
    (path, name) `shouldBe` ("/blobs/cat.png", "cat.png")
    let inf = Info.Info "cat.png" 1000 1000 (BS.replicate 20 1)
        (_, (t, _)) = on True [GroupFileOffered team i (Just (inf, 9))] fetched
    files t `shouldBe` [(Just "cat.png", Just Complete, i)]

  it "cancels a file that a device sends, unless it's too late" $ do
    let blob = BS.replicate 32 0x77
        ref = Sending 1
        shared = on False [FileShared (FriendChat alice) (at 3 9 1) "film.mkv" 1000 blob "/sent/film.mkv"] paired
        film c = listToMaybe [m | m <- maybe [] contactMessages (Map.lookup alice (clientContacts c)), messageText m == "film.mkv"]
        state c = attachmentState <$> (messageFile =<< film c)
    i <- maybe (fail "not shared") (pure . messageId) (film (fst (snd shared)))
    let cancelling = on False [Cancel alice i]
        -- The home is still fetching the file.
        ((h, hs), (t, _)) = cancelling shared
    hs `shouldContain` [DropBlob tablet blob]
    state t `shouldBe` Just Cancelled
    [() | SendFile {} <- snd (run [BlobArrived blob "/blobs/film.mkv" Nothing] h)] `shouldBe` []
    -- The home is sending the file to the friend.
    let sending = on True [BlobArrived blob "/blobs/film.mkv" Nothing, FileStarted alice i ref] shared
        ((_, hs'), (t', _)) = cancelling sending
    hs' `shouldContain` [CancelFile alice ref]
    state t' `shouldBe` Just Cancelled
    -- Cancelling is too late after the file was sent.
    let ((sender, _), (device, _)) = sending
        (late, _) = settle (run [FileEnded alice ref True] sender) (run [Cancel alice i] device)
    state (fst late) `shouldBe` Just Complete

  it "joins a public group requested by a device and syncs it back" $ do
    let ((h, hs), (t, _)) = on False [JoinPublic team "secret"] paired
    hs `shouldContain` [JoinPublicGroup team "Tox User" "secret"]
    fmap groupPhase (Map.lookup team (clientGroups h)) `shouldBe` Just Joining
    Map.member team (clientGroups t) `shouldBe` True

  it "syncs a group invite and joins when the device accepts" $ do
    let invited = on True [Invited alice team NgcGroup "Team" "invite"] paired
        (_, (t, _)) = invited
    Map.keys (clientInvites t) `shouldSatisfy` (not . null)
    let answer = [AnswerInvite cid gid (Just "") | (cid, gid) <- Map.keys (clientInvites t)]
        ((h, hs), (t', _)) = on False answer invited
    hs `shouldContain` [JoinGroup alice team "invite" "Tox User" ""]
    Map.member team (clientGroups h) `shouldBe` True
    Map.member team (clientGroups t') `shouldBe` True

  it "keeps the chat of an invite that a device answers too late" $ do
    let (_, (t, _)) = on True [Invited alice team NgcGroup "Team" "invite"] paired
        ((h, _), _) = on True [Invited alice team NgcGroup "Team" "invite", AnswerInvite alice team (Just ""), GroupConnected team (at 3 9 0)] paired
        answer = [AnswerInvite cid gid (Just "") | (cid, gid) <- Map.keys (clientInvites t)]
        late = fst (run (FriendOnline home False : answer ++ [ChangeProfile "Tablet Tom" "On the go"]) t)
        ((h', _), (t', _)) = settle (run [FriendOnline tablet False, FriendOnline tablet True] h) (run [FriendOnline home True] late)
        statuses = map Sync.inviteStatus . Map.elems . Sync.accountInvites . Home.homeState
    (statuses <$> clientHome h') `shouldBe` (statuses <$> clientHome h)
    (profileNickname (clientProfile h'), Map.member team (clientGroups t')) `shouldBe` ("Tablet Tom", True)

  it "publishes a device's push endpoint to the account" $ do
    let ((h, _), _) = pushing
    (Map.lookup tabletKey . Sync.accountEndpoints . Home.homeState <$> clientHome h) `shouldBe` Just (Just endpoint)
    let ((h', _), _) = on False [SetPushEndpoint Nothing] pushing
    (Map.lookup tabletKey . Sync.accountEndpoints . Home.homeState <$> clientHome h') `shouldBe` Just Nothing

  it "wakes an offline device with a push endpoint when a message arrives" $ do
    let answers outcome = map (`PushAnswered` outcome)
        (h1, first) = pushesAt (second 0) [says "Wake up"] alone
        (h2, none) = pushesAt (second 1) (answers Wake.Accepted first) h1
        (h3, next) = pushesAt (second 60) [says "Hello?"] h2
        -- The push service no longer knows the endpoint.
        (h4, _) = pushesAt (second 61) (answers Wake.Gone next) h3
        (_, last') = pushesAt (second 600) [says "Nobody there?"] h4
    map Wake.pushDevice first `shouldBe` [tabletKey]
    map length [none, next, last'] `shouldBe` [0, 1, 0]

  it "wakes a device in a session that doesn't confirm a message in time" $ do
    let (h, now) = pushesAt (second 0) [says "Wake up"] (fst (fst pushing))
        (h1, early) = pushesAt (second 9) [Tick (second 9)] h
        (_, late) = pushesAt (second 10) [Tick (second 10)] h1
    map length [now, early, late] `shouldBe` [0, 0, 1]
    (Home.nextPush =<< clientHome h1) `shouldBe` Just (second 10)

  it "doesn't wake a device that confirms a message in time" $ do
    let ((h, _), _) = on True [says "Wake up"] pushing
    snd (pushesAt (second 60) [Tick (second 60)] h) `shouldBe` []

  it "only wakes devices for mentions in a muted group" $ do
    let says' text = GroupReceived team (at 3 9 0) "Ann" Tox.MessageNormal text Nothing
        (h, _) = run [GroupCreated team NgcGroup "Team" (at 3 9 0), MuteGroup team Nothing] alone
    length (snd (pushesAt (second 0) [says' "hi all"] h)) `shouldBe` 0
    length (snd (pushesAt (second 0) [says' ("hi " <> groupNick (clientProfile h))] h)) `shouldBe` 1

  it "doesn't wake devices for what the user reads or answers here" $ do
    let (h, now) = pushesAt (second 0) [MarkRead (FriendChat bob), says "Are you there?"] alone
        (h1, _) = pushesAt (second 5) [MarkRead (FriendChat alice)] h
        (h2, _) = pushesAt (second 6) [CallInvited alice (second 6) False, AnswerCall (second 8) False] h1
    now `shouldBe` []
    snd (pushesAt (second 60) [Tick (second 60)] h) `shouldSatisfy` (not . null)
    snd (pushesAt (second 60) [Tick (second 60)] h2) `shouldBe` []

  it "shows new messages in pushes for devices that want previews" $ do
    let wanting = fst (run [FriendOnline tablet False] (fst (fst (on False [SetPushEndpoint (Just endpoint { Sync.endpointPreview = True })] paired))))
        action = Received alice (at 3 9 0) Tox.MessageAction "waves"
        came = [ says "> At eight?\nYes", action, FileOffered alice (Receiving 1) (at 3 9 0) "cat.png" 10 "/received/cat.png" (BS.replicate 32 7)
               , CallInvited alice (at 3 9 1) True, CallEnded alice (at 3 9 2) ]
        shown time events c = [p | WakeDevice _ _ (Just p) <- snd (foldl (\(x, _) e -> update unseen { viewingTime = time } e x) (c, []) events)]
        -- Pushes wait for 10 seconds if someone uses the home.
        waiting = foldl (\c e -> fst (update unseen { viewingTime = second 0 } e c)) wanting (MarkRead (FriendChat bob) : came)
        lines' = [(Sync.lineKind l, Sync.lineSender l, Sync.lineText l, Sync.lineVideo l) | p <- shown (second 10) [Tick (second 10)] waiting, l <- Sync.previewLines p]
    map Sync.previewChat (shown (second 10) [Tick (second 10)] waiting) `shouldBe` ["Alice"]
    lines' `shouldBe` [(0, "", "Yes", False), (0, "", "* Alice waves", False), (5, "", "cat.png", False), (9, "", "", True)]

  it "marks files and missed calls as read once the user reads them" $ do
    let came = [ FileOffered alice (Receiving 1) (at 3 9 1) "cat.png" 10 "/received/cat.png" (BS.replicate 32 7)
               , CallInvited alice (at 3 9 2) False, CallEnded alice (at 3 9 3) ]
        reading = on True [MarkRead (FriendChat alice)]
        arrived@((h, _), (t, _)) = on True came (reading paired)
        (_, (t1, _)) = reading arrived
        unread c = contactUnread <$> Map.lookup alice (clientContacts c)
    map unread [h, t, t1] `shouldBe` [Just 2, Just 2, Just 0]

  it "syncs delivery of a pre-link message after a home restart" $ do
    let (waiting, _) = run [SetDraft (FriendChat bob) "For Bob, later", Send (FriendChat bob) (at 3 8 0)] sample
        (h1, _) = run [Pair code "Laptop" (at 3 9 0)] waiting
        (h2, hs) = run [Requested tablet ("pair:" <> code), FriendOnline tablet True] h1
        (t1, ts) = run [Started "", FriendOnline home True] linking
        ((h3, _), (t3, _)) = settle (h2, hs) (t1, ts)
        -- Simulate a home restart by reloading from the event store.
        restarted = h3 { clientHome = (\old -> Home.newHome (Home.homeAccount old) (Home.homeRead old) (Home.homeStore old)) <$> clientHome h3 }
    m <- maybe (fail "not at the home") pure (lastOf bob h3)
    fmap messageDelivery (lastOf bob t3) `shouldBe` Just Pending
    let (h4, hs4) = run [FriendOnline tablet True] restarted
        (t4, ts4) = run [FriendOnline home False, FriendOnline home True] t3
        (_, (t5, _)) = on True [FriendOnline bob True, Delivering bob (messageId m) Delivered] (settle (h4, hs4) (t4, ts4))
    fmap messageDelivery (lastOf bob t5) `shouldBe` Just Delivered

  it "rings an incoming call on the device and relays the answer" $ do
    let ringing = on True [CallInvited alice (at 3 9 3) False] paired
        (_, (t, _)) = ringing
    fmap callPhase (clientCall t) `shouldBe` Just Ringing
    let ((h, hs), (t', ts)) = on False [AnswerCall (at 3 9 4) False] ringing
    hs `shouldContain` [AnswerFriend alice False, RelayCall alice tablet False]
    (callDevice <$> clientCall h) `shouldBe` Just (Just tablet)
    (callVia <$> clientCall t') `shouldBe` Just (Just home)
    -- Home calls the device. The device answers.
    snd (run [CallInvited home (at 3 9 4) False] t') `shouldContain` [AnswerFriend home False]
    ts `shouldBe` []

  it "places an outgoing device call and relays once the friend answers" $ do
    let placed = on False [StartCall alice (at 3 9 3) True] paired
        ((h, hs), _) = placed
    hs `shouldContain` [CallFriend alice True]
    (callDevice <$> clientCall h) `shouldBe` Just (Just tablet)
    snd (run [CallPeer alice (at 3 9 5) True] h) `shouldContain` [RelayCall alice tablet True]

  it "ends the friend call when the device hangs up and records duration" $ do
    let talking = on False [AnswerCall (at 3 9 4) False] (on True [CallInvited alice (at 3 9 3) False] paired)
        ((h, hs), (t, _)) = on True [CallEnded tablet (at 3 9 9)] talking
    hs `shouldContain` [HangUpCall alice]
    clientCall h `shouldBe` Nothing
    [ r | m <- maybe [] contactMessages (Map.lookup alice (clientContacts t)), Just r <- [messageCall m] ]
      `shouldBe` [CallRecord False (Just 360) False]

  it "ends a ringing call declined by a device without marking it missed" $ do
    let ((h, hs), (t, _)) = on False [HangUp (at 3 9 4)] (on True [CallInvited alice (at 3 9 3) False] paired)
    hs `shouldContain` [HangUpCall alice]
    clientCall h `shouldBe` Nothing
    [ recordMissed r | m <- maybe [] contactMessages (Map.lookup alice (clientContacts t)), Just r <- [messageCall m] ]
      `shouldBe` [False]

  it "records the device name from its Tox nickname" $ do
    let ((h, _), _) = paired
        (named, _) = run [FriendNamed tablet "Kitchen tablet"] h
    (Home.devices <$> clientHome named) `shouldBe` Just (Map.fromList [(homeKey, "Laptop"), (tabletKey, "Kitchen tablet")])

  it "stores the reported description for each device" $ do
    let laptop = Sync.Description "App" "Laptop" "Debian GNU/Linux 13" [Sync.HeldAccount homeKey "Me" True]
        tablet' = Sync.Description "App" "Kitchen tablet" "Android 14"
          [Sync.HeldAccount homeKey "Me" False, Sync.HeldAccount (Sync.PublicKey (BS.replicate 32 0x55)) "Work" True]
        ((h, _), _) = on False [Describe tablet'] (on True [Describe laptop] paired)
    (Sync.accountDescriptions . Home.homeState <$> clientHome h)
      `shouldBe` Just (Map.fromList [(homeKey, laptop), (tabletKey, tablet')])

  it "reports which linked devices are online in live facts" $ do
    let ((h, _), _) = paired
        laptop = ContactId (Text.replicate 32 "EE")
        laptopKey = Sync.PublicKey (BS.replicate 32 0xee)
        (h1, _) = run [Pair code "Laptop" (at 3 9 0), Requested laptop ("pair:" <> code), FriendOnline laptop True] h
        online c = [ k | Just home' <- [clientHome c], (Sync.FriendSubject k, Sync.ConnectionValue Sync.Udp) <- Sync.allFacts (Home.homeLive home')
                   , Map.member k (Home.devices home') ]
    online h1 `shouldMatchList` [tabletKey, laptopKey]
    online (fst (run [FriendOnline laptop False] h1)) `shouldBe` [tabletKey]

  it "stops syncing with a removed device" $ do
    let ((h, hs), _) = on True [RemoveDevice tablet] paired
    hs `shouldContain` [Unfriend tablet]
    (Map.keys . Home.devices <$> clientHome h) `shouldBe` Just [homeKey]
    let (_, hs') = run [SyncReceived tablet (at 3 9 0) p | SendSync _ ps <- snd (run [FriendOnline home True] linking), p <- ps] h
    [() | SendSync to _ <- hs', to == tablet] `shouldBe` []

  describe "home conformance cases" $ do
    cases <- runIO (readCases "home.json")
    case cases of
      Left e -> it "loads the case file" (expectationFailure e)
      Right file -> forM_ (array (file ! "homes")) $ \c ->
        it (Text.unpack (str (c ! "name"))) $ do
          let waiting = case c ! "away" of
                Aeson.Null -> Nothing
                away       -> Just (chosen away)
          homeOutcome file c `shouldBe` (waiting, chosen (c ! "outcome"))
  where
    lastOf = lastMessage
    lastMessage cid c = case reverse (maybe [] contactMessages (Map.lookup cid (clientContacts c))) of
      m : _ -> Just m
      []    -> Nothing

-- | Select the expected outcome for a home that supports group file sharing.
chosen :: Aeson.Value -> Text.Text
chosen = \case
  Aeson.String o -> o
  choice         -> str (choice ! "with_group_files")

-- | Compute the home outcome for a device event against the chats in the file.
-- When @away@ is present, return outcomes both while out of those groups and
-- after restarting.
homeOutcome :: Aeson.Value -> Aeson.Value -> (Maybe Text.Text, Text.Text)
homeOutcome file c = case c ! "away" of
  Aeson.Null                      -> (Nothing, named commands)
  _ | named commands /= ("dropped" :: String) -> (Just (named commands), named commands)
  _                               -> (Just "waits", named back)
  where
    named cs
      | any refusal (messagesTo device cs) = "refused"
      | inAccount = if maybe False (Sync.member eventId . Home.homeStore) (clientHome taken) then "kept" else "dropped"
      | not (null [() | SendMessage {} <- cs] && null [() | SendGroupMessage {} <- cs]) = "sends"
      | or [b == blob | FetchBlob _ b _ _ <- cs] = "fetches"
      | otherwise = "dropped"
    hexOf = Text.toUpper . str
    keyOf name = file ! "keys" ! name
    device = ContactId (hexOf (keyOf "device"))
    chats kind = map (Text.toUpper . str) (array (file ! "home" ! kind))
    time = at 3 9 0
    pairing = "00112233445566778899aabbccddeeff"
    -- Create away groups before Started so they begin disconnected.
    started = fst (run (
      [GroupCreated (GroupId g) NgcGroup "Group" time | g <- chats "away"]
      ++ [Started (toxId (hexOf (keyOf "me")) "00000000")]
      ++ concat [[Requested (ContactId f) "hi", AcceptRequest (ContactId f), FriendOnline (ContactId f) True] | f <- chats "friends"]
      ++ concat [[GroupCreated (GroupId g) NgcGroup "Group" time, GroupConnected (GroupId g) time] | g <- chats "groups"]
      ++ [GroupCreated (GroupId g) TextConference "Conference" time | g <- chats "conferences"]
      ++ [Pair pairing "Laptop" time, Requested device ("pair:" <> pairing), FriendOnline device True]
      -- Join each gone group, then get kicked.
      ++ concat [[GroupCreated (GroupId g) NgcGroup "Group" time, GroupConnected (GroupId g) time] | g <- chats "gone"]
      ++ [GroupModerated (GroupId g) time Nothing Nothing Tox.ModKick | g <- chats "gone"]
      ++ fromDevice Sync.hello) initialClient)
    event = bytes ((array (c ! "events") !! 0) ! "bytes")
    (taken, commands) = run (fromDevice (Sync.Events [event])) started
    -- The home restarts from the store. Group messages stay in storage.
    restarted = taken
      { clientHome = (\old -> Home.newHome (Home.homeAccount old) (Home.homeRead old) (Home.homeStore old)) <$> clientHome taken
      , clientGroups = (\g -> g { groupEntries = [] }) <$> clientGroups taken }
    back = snd (run ([GroupConnected (GroupId g) time | g <- chats "away"]
                     ++ concat [[JoinPublic (GroupId g) "", GroupConnected (GroupId g) time] | g <- chats "gone"]) restarted)
    fromDevice = map (SyncReceived device time) . Frame.frames . Sync.encodeMessage
    eventId = Sync.eventIdOf event
    inAccount = either (const False) ((== Sync.accountGraph (Sync.PublicKey (bytes (keyOf "me")))) . Sync.eventGraph) (Sync.decodeEvent event)
    blob = case Sync.eventContent <$> Sync.decodeEvent event of
      Right (Sync.File _ _ _ _ _ (Sync.Since (Just (Sync.BlobId b)))) -> b
      _                                                               -> ""
    refusal = \case
      Sync.Events es -> or [i == eventId | Right e <- map Sync.decodeEvent es, Sync.Refused i _ <- [Sync.eventContent e]]
      _ -> False

-- | Decode the messages that we send to a device.
messagesTo :: ContactId -> [Command] -> [Sync.SessionMessage]
messagesTo device cs = go Frame.reassembler [p | SendSync to packets <- cs, to == device, p <- packets]
  where
    go _ [] = []
    go r (p : ps) = case Frame.push p r of
      Right (Just bs, r') | Right (Just m) <- Sync.decodeMessage bs -> m : go r' ps
      Right (_, r') -> go r' ps
      Left (_, r') -> go r' ps
