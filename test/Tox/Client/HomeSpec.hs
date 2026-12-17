{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
module Tox.Client.HomeSpec (spec) where

import           Control.Monad          (forM_)
import qualified Data.Aeson             as Aeson
import qualified Data.ByteString        as BS
import qualified Data.Map.Strict        as Map
import           Data.Maybe             (listToMaybe)
import qualified Data.Text              as Text
import           Test.Hspec
import qualified Tox.Application.Tox    as Tox
import qualified Tox.Share.Info         as Info
import qualified Tox.Sync.Account       as Sync
import qualified Tox.Sync.Event         as Sync
import qualified Tox.Sync.Fact          as Sync
import qualified Tox.Sync.Frame         as Frame
import qualified Tox.Sync.Id            as Sync
import qualified Tox.Sync.Protocol      as Sync
import qualified Tox.Sync.Store         as Sync

import           Tox.Client
import           Tox.Client.Conformance
import qualified Tox.Client.Home        as Home
import qualified Tox.Client.Linked      as Linked
import           Tox.Client.Sample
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

-- | New profile linking to the sample account.
linking :: Client
linking = initialClient
  { clientLinked = Just (Linked.newLinked homeAddress (Just ("pair:" <> code)) (at 1 0 0) tabletKey Sync.emptyStore) }

run :: [Event] -> Client -> (Client, [Command])
run events client = foldl (\(c, cs) e -> let (c', cs') = update unseen e c in (c', cs ++ cs')) (client, []) events

-- | A paired home and tablet with emitted commands.
paired :: ((Client, [Command]), (Client, [Command]))
paired =
  let (h1, _) = run [Pair code "Laptop (hTox)" (at 3 9 0)] sample
      (h2, hs) = run [Requested tablet ("pair:" <> code), FriendOnline tablet True] h1
      (t1, ts) = run [Started "", FriendOnline home True] linking
  in settle (h2, hs) (t1, ts)

-- | Deliver sync packets until both are quiet, dropping them from the
-- commands.
settle :: (Client, [Command]) -> (Client, [Command]) -> ((Client, [Command]), (Client, [Command]))
settle a b = go (100 :: Int) a b
  where
    go 0 x y = (x, y)
    go n (h, hs) (t, ts)
      | null toTablet && null toHome && null [() | ReadThread {} <- ts] && null [() | ReadAccount {} <- ts] = ((h, hs), (t, ts))
      | otherwise =
          let (h', hs') = run (map (SyncReceived tablet (at 3 9 0)) toHome) h
              (t', ts') = run (map (SyncReceived home (at 3 9 0)) toTablet ++ [threadInMemory t g n | ReadThread g n <- ts]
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
  it "pairs a device with the code once, and keeps it out of the contacts" $ do
    let ((h, hs), _) = paired
    hs `shouldContain` [Befriend tablet]
    -- The home is one of the devices too.
    (Home.devices <$> clientHome h) `shouldBe` Just (Map.fromList [(homeKey, "Laptop (hTox)"), (tabletKey, "")])
    Map.member tablet (clientContacts h) `shouldBe` False
    -- The code is used up: another request with it is a friend request.
    let (again, _) = run [Requested (ContactId (Text.replicate 32 "EE")) ("pair:" <> code)] h
    Map.size (clientRequests again) `shouldBe` Map.size (clientRequests h) + 1

  it "shows the device the account's profile, friends and chats" $ do
    let (_, (t, _)) = paired
    profileNickname (clientProfile t) `shouldBe` "Tox User"
    Map.map contactName (clientContacts t) `shouldBe` Map.fromList [(alice, Just "Alice"), (bob, Just "Bob")]
    map messageText (maybe [] contactMessages (Map.lookup alice (clientContacts t)))
      `shouldBe` ["Hi! Is this the Haskell client?", "It is, and it's on the network now.", "Looks good already."]
    fmap contactOnline (Map.lookup alice (clientContacts t)) `shouldBe` Just True
    Map.keys (clientRequests t) `shouldBe` [carol]

  it "sends the device's message from the home, and shows the device when it's delivered" $ do
    let written = on False [SetDraft (FriendChat alice) "From the tablet", Send (FriendChat alice) (at 3 9 5)] paired
        ((h, hs), _) = written
    m <- maybe (fail "not at the home") pure (lastMessage alice h)
    messageText m `shouldBe` "From the tablet"
    hs `shouldContain` [SendMessage alice (messageId m) "From the tablet" 0]
    let (_, (t, _)) = on True [Delivering alice (messageId m) Delivered] written
    fmap messageDelivery (lastMessage alice t) `shouldBe` Just Delivered

  it "shows the device what the home gets and sends" $ do
    let (_, (t, _)) = on True [ Received alice (at 3 9 6) Tox.MessageNormal "Hello, tablet?"
                              , SetDraft (FriendChat alice) "From the home", Send (FriendChat alice) (at 3 9 7) ] paired
    map messageText (take 2 (reverse (maybe [] contactMessages (Map.lookup alice (clientContacts t)))))
      `shouldBe` ["From the home", "Hello, tablet?"]

  it "takes the device's profile changes and friends" $ do
    let dave = ContactId (Text.replicate 32 "0D")
        daveAddress = toxId (Text.replicate 32 "0D") "12345678"
        ((h, hs), _) = on False [ChangeProfile "Tablet Tom" "On the go", AcceptRequest carol, AddFriend daveAddress "Hi Dave"] paired
    (profileNickname (clientProfile h), profileStatus (clientProfile h)) `shouldBe` ("Tablet Tom", "On the go")
    Map.member carol (clientContacts h) `shouldBe` True
    hs `shouldContain` [RequestFriend daveAddress "Hi Dave"]
    Map.member dave (clientContacts h) `shouldBe` True

  it "shows the device the groups, their members and messages, and sends its messages there" $ do
    let dana = Member (Text.replicate 8 "DA7A0000") "Dana"
        joined = on True [ Invited alice team NgcGroup "Team" "invite", AnswerInvite alice team (Just "")
                         , MemberJoined team (at 3 9 0) 1 dana, GroupConnected team (at 3 9 0)
                         , GroupReceived team (at 3 9 1) 1 Tox.MessageNormal "Hi team" (Just 7) ] paired
        (_, (t, _)) = joined
    g <- maybe (fail "no group on the device") pure (Map.lookup team (clientGroups t))
    groupName g `shouldBe` "Team"
    map memberName (Map.elems (groupMembers g)) `shouldBe` ["Dana"]
    [text | GroupEntry _ (Said (Just m) _ text _ _) _ <- groupEntries g, memberName m == "Dana"] `shouldBe` ["Hi team"]
    let ((_, hs), _) = on False [SetDraft (GroupChat team) "Hi from the tablet", Send (GroupChat team) (at 3 9 2)] joined
    [text | SendGroupMessage gid _ text <- hs, gid == team] `shouldBe` ["Hi from the tablet"]

  it "shares a device's file in a group, and shows the device when Tox offered it" $ do
    let dana = Member (Text.replicate 8 "DA7A0000") "Dana"
        joined = on True [ Invited alice team NgcGroup "Team" "invite", AnswerInvite alice team (Just "")
                         , MemberJoined team (at 3 9 0) 1 dana, GroupConnected team (at 3 9 0) ] paired
        blob = BS.replicate 32 0x77
        sent = on False [ WroteGroupFile team (at 3 9 1) "/sent/cat.png" "cat.png" 1000
                        , FileShared (GroupChat team) (at 3 9 1) "cat.png" 1000 blob "/sent/cat.png" ] joined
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

  it "joins a public group a device asks for, which the device then shows" $ do
    let ((h, hs), (t, _)) = on False [JoinPublic team "secret"] paired
    hs `shouldContain` [JoinPublicGroup team "Tox User" "secret"]
    fmap groupPhase (Map.lookup team (clientGroups h)) `shouldBe` Just Joining
    Map.member team (clientGroups t) `shouldBe` True

  it "shows the device an invite, and joins when the device says so" $ do
    let invited = on True [Invited alice team NgcGroup "Team" "invite"] paired
        (_, (t, _)) = invited
    Map.keys (clientInvites t) `shouldSatisfy` (not . null)
    let answer = [AnswerInvite cid gid (Just "") | (cid, gid) <- Map.keys (clientInvites t)]
        ((h, hs), (t', _)) = on False answer invited
    hs `shouldContain` [JoinGroup alice team "invite" "Tox User" ""]
    Map.member team (clientGroups h) `shouldBe` True
    Map.member team (clientGroups t') `shouldBe` True

  it "shows the device a message from before it was linked as delivered, also after a restart" $ do
    let (waiting, _) = run [SetDraft (FriendChat bob) "For Bob, later", Send (FriendChat bob) (at 3 8 0)] sample
        (h1, _) = run [Pair code "Laptop (hTox)" (at 3 9 0)] waiting
        (h2, hs) = run [Requested tablet ("pair:" <> code), FriendOnline tablet True] h1
        (t1, ts) = run [Started "", FriendOnline home True] linking
        ((h3, _), (t3, _)) = settle (h2, hs) (t1, ts)
        -- Simulate a home restart by reloading from the event store.
        restarted = h3 { clientHome = (\old -> Home.newHome (Home.homeAccount old) (Home.homeStore old)) <$> clientHome h3 }
    m <- maybe (fail "not at the home") pure (lastOf bob h3)
    fmap messageDelivery (lastOf bob t3) `shouldBe` Just Pending
    let (h4, hs4) = run [FriendOnline tablet True] restarted
        (t4, ts4) = run [FriendOnline home False, FriendOnline home True] t3
        (_, (t5, _)) = on True [FriendOnline bob True, Delivering bob (messageId m) Delivered] (settle (h4, hs4) (t4, ts4))
    fmap messageDelivery (lastOf bob t5) `shouldBe` Just Delivered

  it "rings a friend's call on the device, which answers it through the home" $ do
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

  it "places a device's call, and calls the device once the friend answers" $ do
    let placed = on False [StartCall alice (at 3 9 3) True] paired
        ((h, hs), _) = placed
    hs `shouldContain` [CallFriend alice True]
    (callDevice <$> clientCall h) `shouldBe` Just (Just tablet)
    snd (run [CallPeer alice (at 3 9 5) True] h) `shouldContain` [RelayCall alice tablet True]

  it "ends the friend's call with the device's, as a call that went on" $ do
    let talking = on False [AnswerCall (at 3 9 4) False] (on True [CallInvited alice (at 3 9 3) False] paired)
        ((h, hs), (t, _)) = on True [CallEnded tablet (at 3 9 9)] talking
    hs `shouldContain` [HangUpCall alice]
    clientCall h `shouldBe` Nothing
    [ r | m <- maybe [] contactMessages (Map.lookup alice (clientContacts t)), Just r <- [messageCall m] ]
      `shouldBe` [CallRecord False (Just 360) False]

  it "ends a ringing call a device declines, which isn't missed" $ do
    let ((h, hs), (t, _)) = on False [HangUp (at 3 9 4)] (on True [CallInvited alice (at 3 9 3) False] paired)
    hs `shouldContain` [HangUpCall alice]
    clientCall h `shouldBe` Nothing
    [ recordMissed r | m <- maybe [] contactMessages (Map.lookup alice (clientContacts t)), Just r <- [messageCall m] ]
      `shouldBe` [False]

  it "calls a device what the device calls itself" $ do
    let ((h, _), _) = paired
        (named, _) = run [FriendNamed tablet "Kitchen tablet"] h
    (Home.devices <$> clientHome named) `shouldBe` Just (Map.fromList [(homeKey, "Laptop (hTox)"), (tabletKey, "Kitchen tablet")])

  it "keeps what each device says it is" $ do
    let laptop = Sync.Description "hTox" "Laptop" "Debian GNU/Linux 13"
        tablet' = Sync.Description "hTox" "Kitchen tablet" "Android 14"
        ((h, _), _) = on False [Describe tablet'] (on True [Describe laptop] paired)
    (Sync.accountDescriptions . Home.homeState <$> clientHome h)
      `shouldBe` Just (Map.fromList [(homeKey, laptop), (tabletKey, tablet')])

  it "tells each device which of the others are online" $ do
    let ((h, _), _) = paired
        laptop = ContactId (Text.replicate 32 "EE")
        laptopKey = Sync.PublicKey (BS.replicate 32 0xee)
        (h1, _) = run [Pair code "Laptop (hTox)" (at 3 9 0), Requested laptop ("pair:" <> code), FriendOnline laptop True] h
        online c = [ k | Just home' <- [clientHome c], (Sync.FriendSubject k, Sync.ConnectionValue Sync.Udp) <- Sync.allFacts (Home.homeLive home')
                   , Map.member k (Home.devices home') ]
    online h1 `shouldMatchList` [tabletKey, laptopKey]
    online (fst (run [FriendOnline laptop False] h1)) `shouldBe` [tabletKey]

  it "stops syncing with a device once it's removed" $ do
    let ((h, hs), _) = on True [RemoveDevice tablet] paired
    hs `shouldContain` [Unfriend tablet]
    (Map.keys . Home.devices <$> clientHome h) `shouldBe` Just [homeKey]
    let (_, hs') = run [SyncReceived tablet (at 3 9 0) p | SendSync _ ps <- snd (run [FriendOnline home True] linking), p <- ps] h
    [() | SendSync to _ <- hs', to == tablet] `shouldBe` []

  describe "the home cases that every home runs" $ do
    cases <- runIO (readCases "home.json")
    case cases of
      Left e -> it "reads them" (expectationFailure e)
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

-- | Pick this home's side of an outcome that is a choice. This home shares
-- files in groups.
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
  _ | named commands /= "dropped" -> (Just (named commands), named commands)
  _                               -> (Just "waits", named back)
  where
    named cs
      | any refusal (toDevice cs) = "refused"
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
    -- Create departed groups in Tox before starting the home client.
    started = fst (run (
      [GroupCreated (GroupId g) NgcGroup "Group" time | g <- chats "away"]
      ++ [Started (toxId (hexOf (keyOf "me")) "00000000")]
      ++ concat [[Requested (ContactId f) "hi", AcceptRequest (ContactId f), FriendOnline (ContactId f) True] | f <- chats "friends"]
      ++ concat [[GroupCreated (GroupId g) NgcGroup "Group" time, GroupConnected (GroupId g) time] | g <- chats "groups"]
      ++ [GroupCreated (GroupId g) TextConference "Conference" time | g <- chats "conferences"]
      ++ [Pair pairing "Laptop (hTox)" time, Requested device ("pair:" <> pairing), FriendOnline device True]
      -- Join each gone group, then get kicked.
      ++ concat [[GroupCreated (GroupId g) NgcGroup "Group" time, GroupConnected (GroupId g) time] | g <- chats "gone"]
      ++ [GroupModerated (GroupId g) time Nothing Nothing Tox.ModKick | g <- chats "gone"]
      ++ fromDevice Sync.hello) initialClient)
    event = bytes ((array (c ! "events") !! 0) ! "bytes")
    (taken, commands) = run (fromDevice (Sync.Events [event])) started
    -- The home restarts from the store. Group messages stay in storage.
    restarted = taken
      { clientHome = (\old -> Home.newHome (Home.homeAccount old) (Home.homeStore old)) <$> clientHome taken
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
    toDevice cs = go Frame.reassembler [p | SendSync to packets <- cs, to == device, p <- packets]
      where
        go _ [] = []
        go r (p : ps) = case Frame.push p r of
          Right (Just bs, r') | Right (Just m) <- Sync.decodeMessage bs -> m : go r' ps
          Right (_, r') -> go r' ps
          Left (_, r') -> go r' ps
