{-# LANGUAGE OverloadedStrings #-}
module HTox.ModelSpec (spec) where

import           Control.Monad      (forM_)
import qualified Data.ByteString    as BS
import qualified Data.Map.Strict    as Map
import           Data.Maybe         (listToMaybe)
import qualified Data.Set           as Set
import qualified Data.Text          as Text
import           Hatter.Widget      (Jump (..))
import           Test.Hspec

import qualified Tox.Client.Linked  as Linked
import qualified Tox.Client.Toxcore as Tox
import qualified Tox.Client.Update  as Client
import qualified Tox.Sync.Id        as Sync
import qualified Tox.Sync.Store     as Sync

import           HTox.Model
import           HTox.Sample

messagesOf :: ContactId -> Model -> [Message]
messagesOf cid = maybe [] contactMessages . Map.lookup cid . clientContacts . modelClient

-- | Apply the preceding events and return the commands from the last one.
commands :: [Event] -> Event -> [Command]
commands events = snd . flip update (applying events sample)

groupOf :: Model -> Maybe Group
groupOf = Map.lookup team . clientGroups . modelClient

-- | Return the texts to notify about in a chat.
told :: Ord chat => chat -> Map.Map chat [(MessageId, Text.Text)] -> Maybe [Text.Text]
told chat = fmap (map snd) . Map.lookup chat

spec :: Spec
spec = do
  it "restarts Tox when network settings change on close, unless in a call" $ do
    let started = clientDevice (modelClient sample)
        settings = [Open SettingsScreen]
        ipv6Off = settings ++ [ClientEvent (Client.SetDevice started { settingIpv6 = False })]
        restarts events = restartsTox started (applying events sample)
    (restarts settings, restarts ipv6Off) `shouldBe` (False, True)
    restarts [Open SettingsScreen, ClientEvent (Client.SetDevice started { settingWhileClosed = OnlyWhileOpen })] `shouldBe` False
    restarts (Open (Chat alice) : StartCall (at 3 9 0) False : ipv6Off) `shouldBe` False

  it "measures when the debug screen opens and on each tick while open" $ do
    commands [] (Open DebugScreen) `shouldBe` [MeasureDebug]
    commands [Open DebugScreen] (ClientEvent (Client.Tick (at 3 9 0))) `shouldBe` [MeasureDebug]
    commands [] (ClientEvent (Client.Tick (at 3 9 0))) `shouldBe` []

  it "sends typing indicators for friend chat drafts, not for groups" $ do
    commands [Open (Chat alice)] (DraftChanged "h" (at 3 9 0)) `shouldContain` [Client.SetTyping alice True]
    commands [Open (Chat alice)] (DraftChanged " " (at 3 9 0)) `shouldBe` []
    commands [Open (GroupChat team)] (DraftChanged "h" (at 3 9 0)) `shouldBe` []

  it "clears the notice when the profile list changes" $
    modelNotice (applying [Open NewProfileScreen, Notify (Problem "Those profiles already exist"), ProfilesChanged []] sample)
      `shouldBe` Nothing

  it "clears the notice when a call or something else follows in the chat" $ do
    let denied = [Open (Chat alice), Notify (Problem "Microphone permission is required for calls")]
        talking = [StartCall (at 3 9 0) True, ClientEvent (Client.CallPeer alice (at 3 9 0) False)]
        ringing = ClientEvent (Client.CallInvited alice (at 3 9 0) False)
        without = Notify (Problem "Camera permission denied, continuing without video")
        noticed events = modelNotice (applying (denied ++ events) sample)
    map noticed
      [ [StartCall (at 3 9 0) False]
      , [ringing]
      , [ringing, without, ClientEvent (Client.AnswerCall (at 3 9 0) False)]
      , talking ++ [without, Back]
      , talking ++ [without, ClientEvent Client.ToggleCamera]
      , talking ++ [without, ClientEvent (Client.HangUp (at 3 9 2))]
      , [attach (Client.FriendChat alice) (StagedPlace 52.37 4.9)]
      , [DraftChanged "I can't call now" (at 3 9 0), Send (at 3 9 0)]
      ] `shouldBe` replicate 8 Nothing
    map noticed [[], talking ++ [without]] `shouldSatisfy` all (/= Nothing)

  it "only notifies for mentions in a muted group, unless disabled" $ do
    let events = [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
                 , ClientEvent (Client.MemberJoined team (at 3 9 0) dana), ClientEvent (Client.GroupConnected team (at 3 9 0)), Back
                 , ClientEvent (Client.MuteGroup team Nothing)
                 , ClientEvent (Client.GroupReceived team (at 3 9 1) (memberKey dana) Tox.MessageNormal "lunch?" Nothing)
                 , ClientEvent (Client.GroupReceived team (at 3 9 2) (memberKey dana) Tox.MessageNormal "tox user, lunch?" Nothing) ]
        shown evs = told team (groupNotifications (at 3 9 3) (modelClient (applying evs sample)))
    shown events `shouldBe` Just ["Dana: tox user, lunch?"]
    shown (events ++ [ClientEvent (Client.ToggleMentions team)]) `shouldBe` Nothing

  it "attributes a chosen relay bot's messages to the relayed sender names" $ do
    let bridge = Member (Text.replicate 8 "B0B00000") "Bridge"
        events = [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
                 , ClientEvent (Client.MemberJoined team (at 3 9 0) dana), ClientEvent (Client.MemberJoined team (at 3 9 0) bridge)
                 , ClientEvent (Client.GroupConnected team (at 3 9 0)), Back, ClientEvent (Client.MuteGroup team Nothing)
                 , ClientEvent (Client.GroupReceived team (at 3 9 1) (memberKey bridge) Tox.MessageNormal "<Bob> hi" Nothing)
                 , ClientEvent (Client.GroupReceived team (at 3 9 2) (memberKey dana) Tox.MessageNormal "<Dana> is me" Nothing)
                 , ClientEvent (Client.GroupReceived team (at 3 9 3) (memberKey bridge) Tox.MessageNormal "<Carol> tox user, lunch?" Nothing) ]
        relaying = applying (events ++ [ClientEvent (Client.ChooseRelayBot team (Just (memberKey bridge)))]) sample
        g = groupOf relaying
    fmap relayCounts g `shouldBe` Just [(bridge, 2, 2), (dana, 1, 1)]
    fmap (relayedThrough (clientProfile (modelClient relaying))) g `shouldBe` Just [("Carol", at 3 9 3), ("Bob", at 3 9 1)]
    told team (groupNotifications (at 3 9 4) (modelClient relaying)) `shouldBe` Just ["Carol via Bridge: tox user, lunch?"]
    told team (groupNotifications (at 3 9 4) (modelClient (applying events sample)))
      `shouldBe` Just ["Bridge: <Carol> tox user, lunch?"]

  it "applies valid founder group settings and ignores invalid ones" $ do
    let settings = Tox.GroupSettings True "" 100 True Tox.VoiceAll
        opened = [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
                 , ClientEvent (Client.GroupConnected team (at 3 9 0)), ClientEvent (Client.SettingsKnown team settings), Open (GroupDetails team) ]
    modelPeerLimit (applying opened sample) `shouldBe` "100"
    commands (opened ++ [PeerLimitEdited "50", GroupPasswordEdited "pw"]) ApplyGroupSettings
      `shouldBe` [SetGroupSettings team settings { Tox.groupPeerLimit = 50, Tox.groupPassword = "pw" }]
    commands (opened ++ [PeerLimitEdited "0"]) ApplyGroupSettings `shouldBe` []

  it "sets the topic from the group page if we may" $ do
    let page allowed = [ ClientEvent (Client.GroupCreated team NgcGroup "Lab" (at 3 9 0)), ClientEvent (Client.TopicAllowed team allowed)
                       , Open (GroupDetails team), TopicEdited "Lean" ]
    commands (page True) ApplyTopic `shouldBe` [SetGroupTopic team "Lean"]
    commands (page False) ApplyTopic `shouldBe` []

  it "counts unread messages received while the chat isn't visible" $ do
    let unread events = contactUnread <$> Map.lookup alice (clientContacts (modelClient (applying events sample)))
        more = ClientEvent (Client.Received alice (at 3 9 0) Tox.MessageNormal "more")
    unread [] `shouldBe` Just 1
    unread [more] `shouldBe` Just 2
    unread [Open (Chat alice)] `shouldBe` Just 0
    unread [Shown True, Open (Chat alice), more] `shouldBe` Just 0
    unread [Shown True, Open (Chat alice), Shown False, more] `shouldBe` Just 1
    unread [Open (Chat alice), more, Shown True] `shouldBe` Just 0
    unread [Shown True, Open (Details alice), more, Back] `shouldBe` Just 0

  it "notifies for each contact's unread messages" $ do
    let notified events = told alice (notifications (at 3 9 0) (modelClient (applying events sample)))
    notified [ClientEvent (Client.Received alice (at 3 9 0) Tox.MessageNormal "more")] `shouldBe` Just ["Looks good already.", "more"]
    let answered = [ ClientEvent (Client.CallInvited alice (at 3 9 0) False), ClientEvent (Client.AnswerCall (at 3 9 0) False), ClientEvent (Client.HangUp (at 3 9 1))
                   , ClientEvent (Client.Received alice (at 3 9 2) Tox.MessageNormal "more") ]
    map messageCall (messagesOf alice (applying answered sample))
      `shouldSatisfy` elem (Just (CallRecord False (Just 60) False))
    notified answered `shouldBe` Just ["Looks good already.", "more"]
    notified [Open (Chat alice)] `shouldBe` Nothing

  it "rejects profile edits exceeding Tox's byte length limit" $ do
    let tooLong = Text.replicate 33 "\x1F600"
        (model, applied) = update ApplyProfile (applying [Open ProfileScreen, NicknameChanged tooLong] sample)
    profileNickname (clientProfile (modelClient model)) `shouldBe` profileNickname (clientProfile (modelClient sample))
    applied `shouldBe` []
    profileError (Text.replicate 32 "\x1F600") "" "" `shouldBe` Nothing

  it "uses the custom device name for a linked profile, or the default name" $ do
    let device = Linked.newLinked (Text.replicate 76 "A") Nothing (at 3 9 0) (Sync.PublicKey (BS.replicate 32 3)) Sync.emptyStore
        linked = sample { modelClient = (modelClient sample) { clientLinked = Just device }, modelDevice = "Lab phone (hTox)" }
        edited events = update ApplyProfile (applying (Open ProfileScreen : events) linked)
        named result = [profileNickname p | Client.SetProfile p <- snd result]
        renamed = edited [DeviceNameChanged " Kitchen tablet "]
    modelDeviceName (applying [Open ProfileScreen] linked) `shouldBe` "Lab phone (hTox)"
    named (edited []) `shouldBe` []
    named renamed `shouldBe` ["Kitchen tablet"]
    named (update ApplyProfile (applying [Open ProfileScreen, DeviceNameChanged ""] (fst renamed))) `shouldBe` ["Lab phone (hTox)"]

  it "says when a linked profile waits for its home" $ do
    let device = Linked.newLinked (Text.replicate 76 "A") Nothing (at 3 9 0) (Sync.PublicKey (BS.replicate 32 3)) Sync.emptyStore
        linked = (modelClient sample) { clientLinked = Just device }
        text events = accountText (modelClient (applying (map ClientEvent events) sample { modelClient = linked }))
    map text [[Client.Connected Offline], [Client.Connected ViaUdp]] `shouldBe` ["Connecting\x2026", "Connecting to the other device\x2026"]

  it "starts video calls on the speaker and follows platform audio routes" $ do
    let route = ((,) <$> callRoute <*> callRoutes) . modelPhoneCall . (`applying` sample)
    route [Open (Chat alice), StartCall (at 3 9 0) True] `shouldBe` (Speaker, [Earpiece, Speaker])
    route [ClientEvent (Client.CallInvited alice (at 3 9 0) False)] `shouldBe` (Earpiece, [Earpiece, Speaker])
    route [ClientEvent (Client.CallInvited alice (at 3 9 0) False), RoutesChanged Bluetooth [Earpiece, Speaker, Bluetooth]]
      `shouldBe` (Bluetooth, [Earpiece, Speaker, Bluetooth])

  it "hides an active call behind a banner, but not a ringing one" $ do
    let talking = [Open (Chat alice), StartCall (at 3 9 0) False, ClientEvent (Client.CallPeer alice (at 3 9 0) False)]
        hidden events = callHidden (modelPhoneCall (applying events sample))
    hidden (talking ++ [Back]) `shouldBe` True
    modelScreen (applying (talking ++ [Back]) sample) `shouldBe` Chat alice
    hidden (talking ++ [Back, ShowCall]) `shouldBe` False
    back (applying [ClientEvent (Client.CallInvited alice (at 3 9 0) False)] sample) `shouldBe` Nothing

  it "returns to the chat list with the call hidden when leaving a profile" $ do
    let left = applying [Open (Chat alice), StartCall (at 3 9 0) False, ClientEvent (Client.CallPeer alice (at 3 9 0) False), Open NewProfileScreen, Leave] sample
    (modelScreen left, callHidden (modelPhoneCall left)) `shouldBe` (Contacts, True)

  it "only accepts a proxy with a host and a valid port" $ do
    let device events = settingProxy (clientDevice (modelClient (applying (Open SettingsScreen : Open ProxyScreen : events) sample)))
        socks = [ProxyKindChosen (Just Tox.Socks5Proxy), ProxyHostChanged " 127.0.0.1 "]
    device (socks ++ [ProxyPortChanged "9050", ApplyProxy]) `shouldBe` Just (Tox.Proxy Tox.Socks5Proxy "127.0.0.1" 9050)
    device (socks ++ [ProxyPortChanged "70000", ApplyProxy]) `shouldBe` Nothing
    modelNotice (applying (Open ProxyScreen : socks ++ [ApplyProxy]) sample) `shouldBe` Just (Problem "Port must be between 1 and 65535")

  it "keeps a separate draft for each chat" $ do
    let model = applying [Open (Chat alice), DraftChanged "for Alice" (at 1 0 0), Back, Open (Chat bob)] sample
    Map.lookup alice (clientDrafts (modelClient model)) `shouldBe` Just "for Alice"
    Map.lookup bob (clientDrafts (modelClient model)) `shouldBe` Nothing

  it "orders contacts by latest message, then by name" $ do
    map fst (contactOrder (modelClient sample)) `shouldBe` [alice, bob]
    map fst (contactOrder (modelClient (applying [ClientEvent (Client.Received bob (at 3 9 0) Tox.MessageNormal "now")] sample))) `shouldBe` [bob, alice]

  it "tracks missed call notifications separately from messages" $ do
    let missed = applying [ClientEvent (Client.CallInvited alice (at 3 9 0) False), ClientEvent (Client.CallEnded alice (at 3 9 1))] sample
    told alice (notifications (at 3 9 2) (modelClient missed)) `shouldBe` Just ["Looks good already."]
    length <$> Map.lookup alice (missedCalls (at 3 9 2) (modelClient missed)) `shouldBe` Just 1
    Map.lookup alice (missedCalls (at 3 9 2) (modelClient sample)) `shouldBe` Nothing

  it "sums unread counts from unmuted chats in the profile summary" $ do
    let unread events = summaryUnread (profileSummary (at 3 9 0) (modelClient (applying events sample)))
        more = ClientEvent (Client.Received alice (at 3 9 0) Tox.MessageNormal "more")
        -- This includes Alice's unread message plus any from other chats.
        earlier = unread []
    unread [more] `shouldBe` earlier + 1
    unread [more, ClientEvent (Client.MuteChat alice Nothing)] `shouldBe` earlier - 1

  it "doesn't notify for a muted chat until the mute expires" $ do
    let mutedUntil end = applying [ClientEvent (Client.MuteChat alice end)] sample
    Map.member alice (notifications (at 2 12 0) (modelClient (mutedUntil (Just (at 2 13 0))))) `shouldBe` False
    Map.member alice (notifications (at 2 14 0) (modelClient (mutedUntil (Just (at 2 13 0))))) `shouldBe` True
    Map.member alice (notifications (at 9 0 0) (modelClient (mutedUntil Nothing))) `shouldBe` False
    Map.member alice (notifications (at 2 12 0) (modelClient (applying [ClientEvent (Client.UnmuteChat alice)] (mutedUntil Nothing)))) `shouldBe` True

  it "trims a chat to the newest page after leaving it" $ do
    let many = [ClientEvent (Client.Received alice (at 4 0 n) Tox.MessageNormal "more") | n <- [1 .. fromIntegral chatPage + 5]]
        left = applying (Open (Chat alice) : many ++ [Back]) sample
    (length (messagesOf alice left), contactEarlier <$> Map.lookup alice (clientContacts (modelClient left)))
      `shouldBe` (chatPage, Just True)
    pageBefore (applying [Open (Chat alice)] left) `shouldBe` (,) (Client.FriendChat alice) . messageId <$> listToMaybe (messagesOf alice left)
    pageBefore (applying [Open (Chat alice)] sample) `shouldBe` Nothing

  it "goes back from contact details to the chat" $
    modelScreen <$> back (applying [Open (Details alice)] sample) `shouldBe` Just (Chat alice)

  it "toggles message selection and clears it on Back before leaving the chat" $ do
    let message n = messageAt alice n sample
        selected = applying [Open (Chat alice), Select (message 0), Select (message 2), Select (message 0)] sample
    modelSelected selected `shouldBe` Set.fromList [message 2]
    ((\m -> (modelScreen m, modelSelected m)) <$> back selected) `shouldBe` Just (Chat alice, Set.empty)

  it "copies a single message as plain text and multiple with sender names" $ do
    let message n = messageAt alice n sample
    copiedText (modelClient sample) (Client.FriendChat alice) [message 1] `shouldBe` "It is, and it's on the network now."
    copiedText (modelClient sample) (Client.FriendChat alice) [message 1, message 0] `shouldBe` "Alice: Hi! Is this the Haskell client?\nTox User: It is, and it's on the network now."

  it "counts unseen messages while scrolled away until scrolling back" $ do
    let away = [Open (Chat alice), ScrolledAway True, ClientEvent (Client.Received alice (at 3 9 0) Tox.MessageNormal "one")]
    modelUnseen (applying away sample) `shouldBe` 1
    modelUnseen (applying (away ++ [ScrolledAway False]) sample) `shouldBe` 0
    -- A notification can open the chat that is already open.
    forM_ [JumpToEnd, Open (Chat alice)] $ \event -> do
      let end = applying (away ++ [event]) sample
      (modelUnseen end, jumpCount (modelJump end)) `shouldBe` (0, jumpCount (modelJump sample) + 1)

  it "scrolls to the original of a tapped quote, and highlights it for a moment" $ do
    let quoting said = [Open (Chat alice), ClientEvent (Client.Received alice (at 3 9 0) Tox.MessageNormal said)]
        tapped said = let open = applying (quoting said) sample in fst (update (FindQuote (messageAt alice 3 open)) open)
        found = tapped "> Hi! Is this the Haskell client?\nYes"
        first' = messageAt alice 0 sample
    jumpTo (modelJump found) `shouldBe` Just (messageKey first')
    (fst =<< modelSought found) `shouldBe` Just first'
    modelSought (applying (replicate 2 (ClientEvent (Client.Tick (at 3 9 1)))) found) `shouldBe` Nothing
    fmap fst (modelSought (tapped "> Something else\nYes")) `shouldBe` Just Nothing

  it "doesn't send friend requests that Tox would reject" $ do
    let events = [Open AddScreen, AddressChanged (toxId (Text.replicate 8 "0123ABCD") "DEADBEEF")]
    commands (events ++ [RequestChanged (Text.replicate 922 "a")]) AddFriend `shouldBe` []
    requestError (Text.replicate 921 "a") `shouldBe` Nothing
    requestError (Text.replicate 922 "a") `shouldBe` Just "The message is too long"

  it "doesn't add a contact with an invalid Tox ID" $ do
    let events = [Open AddScreen, AddressChanged "C0FFEE"]
    clientContacts (modelClient (applying (events ++ [AddFriend]) sample)) `shouldBe` clientContacts (modelClient sample)
    commands events AddFriend `shouldBe` []

  it "detects a typo in a Tox ID using its checksum" $ do
    let address = toxId (Text.replicate 8 "0123ABCD") "DEADBEEF"
        typo = Text.take 10 address <> "F" <> Text.drop 11 address
    addressError "" address `shouldBe` Nothing
    addressError "" typo `shouldBe` Just "Not a valid Tox ID, please check it for typos"

  it "rejects adding our own Tox ID as a contact" $ do
    let ours = profileToxId (clientProfile (modelClient sample))
    addressError ours (Text.toLower ours) `shouldBe` Just "This is your own Tox ID"

  it "doesn't save profile edits until they are applied" $ do
    let events = [Open ProfileScreen, NicknameChanged "Toxer"]
    profileNickname (clientProfile (modelClient (applying events sample))) `shouldBe` "Tox User"
    profileNickname (clientProfile (modelClient (applying (events ++ [ApplyProfile]) sample))) `shouldBe` "Toxer"
    commands events ApplyProfile `shouldBe` [SetProfile (clientProfile (modelClient sample)) { profileNickname = "Toxer" }]

  it "closes the drawer on Back, then leaves the screen, then exits" $ do
    modelDrawer <$> back (applying [OpenDrawer] sample) `shouldBe` Just False
    modelScreen <$> back (applying [Open ProfileScreen] sample) `shouldBe` Just Contacts
    back sample `shouldBe` Nothing

  it "includes the sender name in group message notifications" $ do
    let events =
          [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
          , ClientEvent (Client.MemberJoined team (at 3 9 0) dana), ClientEvent (Client.GroupConnected team (at 3 9 0))
          , ClientEvent (Client.GroupReceived team (at 3 9 2) (memberKey dana) Tox.MessageNormal "hi" Nothing), Back ]
    told team (groupNotifications (at 3 9 4) (modelClient (applying events sample))) `shouldBe` Just ["Dana: hi"]
    -- The user has read the message before Dana shares a file.
    let shared = events ++ [Open (GroupChat team), Back, ClientEvent (Client.GroupFileShared team (at 3 9 5) (memberKey dana) 7 "id")]
    told team (groupNotifications (at 3 9 6) (modelClient (applying shared sample))) `shouldBe` Just ["Dana shared a file"]

  it "creates and opens a named group, and requires a full chat ID to join" $ do
    commands [Open AddScreen] Found `shouldBe` []
    let named = [Open AddScreen, FoundingChosen PublicGroup, GroupNameEdited " Lab "]
        created = applying (named ++ [Found, ClientEvent (Client.GroupCreated team NgcGroup "Lab" (at 3 9 0))]) sample
    commands named Found `shouldBe` [FoundGroup PublicGroup "Lab" "Tox User"]
    modelScreen created `shouldBe` GroupChat team
    commands [Open AddScreen, ChatIdEdited (Text.replicate 8 "c0ffee00"), PasswordChanged "pw"] JoinPublic
      `shouldBe` [JoinPublicGroup team "Tox User" "pw"]
    commands [Open AddScreen, ChatIdEdited "C0FFEE"] JoinPublic `shouldBe` []

  it "joins a group again with another password if it isn't too long" $ do
    let refused = [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
                  , ClientEvent (Client.GroupRefused team Tox.JoinFailBadPassword) ]
    commands (refused ++ [PasswordChanged "pw"]) (JoinAgain team) `shouldBe` [JoinPublicGroup team "Tox User" "pw"]
    commands (refused ++ [PasswordChanged (Text.replicate 17 "\233")]) (JoinAgain team) `shouldBe` []
    -- This password is for another group.
    modelPassword (applying (refused ++ [PasswordChanged "pw", Back, Open (GroupChat team)]) sample) `shouldBe` ""

  it "sends private messages to a group member and notifies on incoming ones" $ do
    let inGroup = [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
                  , ClientEvent (Client.MemberJoined team (at 3 9 0) dana), ClientEvent (Client.GroupConnected team (at 3 9 0)) ]
        -- Same sequence as picking the member from the group details menu.
        written = inGroup ++ [Open (GroupDetails team), PrivatelyTo (Just (memberKey dana)), Open (GroupChat team), DraftChanged "psst" (at 1 0 0)]
    commands written (Send (at 3 9 1)) `shouldBe` [SendPrivate team (entryAt team 0 (applying (written ++ [Send (at 3 9 1)]) sample)) (memberKey dana) Tox.MessageNormal "psst"]
    let heard = applying (inGroup ++ [Back, ClientEvent (Client.MuteGroup team Nothing)
                                     , ClientEvent (Client.PrivateReceived team (at 3 9 2) (memberKey dana) Tox.MessageNormal "hush")]) sample
    -- Private messages still notify when the group is muted.
    told team (groupNotifications (at 3 9 3) (modelClient heard)) `shouldBe` Just ["Dana (privately): hush"]
    let gone = applying (written ++ [ClientEvent (Client.MemberLeft team (at 3 9 1) (memberKey dana) Tox.ExitQuit)]) sample
    modelNotice (fst (update (Send (at 3 9 1)) gone)) `shouldBe` Just (Problem "They left the group. Your message wasn't sent.")

  it "reports when another profile has a call and counts missed calls" $ do
    let missed = applying [ClientEvent (Client.CallInvited alice (at 3 9 0) False), ClientEvent (Client.CallElsewhere (at 3 9 0))] sample
    length <$> missedCalls (at 3 9 0) (modelClient missed) Map.!? alice `shouldBe` Just 1
    modelNotice (applying [Open (Chat alice), StartCall (at 3 9 0) False, ClientEvent (Client.CallElsewhere (at 3 9 0))] sample)
      `shouldBe` Just (Problem "Another profile already has an active call")

  it "formats previews for calls, actions, and locations" $ do
    let talked = [Open (Chat alice), StartCall (at 3 9 0) True, ClientEvent (Client.CallPeer alice (at 3 9 0) True), ClientEvent (Client.HangUp (at 3 9 2))]
        missed = [ClientEvent (Client.CallInvited alice (at 3 9 0) False), ClientEvent (Client.CallEnded alice (at 3 9 1))]
    map (preview False "Alice") (filter ((/= Nothing) . messageCall) (messagesOf alice (applying (talked ++ missed) sample)))
      `shouldBe` ["Outgoing video call (2:00)", "Missed voice call"]
    let waved = applying [ClientEvent (Client.Received alice (at 3 9 0) Tox.MessageAction "waves")] sample
    told alice (notifications (at 3 9 2) (modelClient waved)) `shouldBe` Just ["Looks good already.", "* Alice waves"]
    let shared = [Open (Chat alice), attach (Client.FriendChat alice) (StagedPlace 52.37 4.9), Send (at 3 9 0)]
    commands (init shared) (Send (at 3 9 0)) `shouldBe` [SendMessage alice (messageAt alice 3 (applying shared sample)) Tox.MessageNormal "geo:52.370000,4.900000" 0]
    map (preview False "Alice") (drop 3 (messagesOf alice (applying shared sample))) `shouldBe` ["\x1F4CD Location"]

  it "forwards messages to the chosen contact and opens their chat" $
    modelScreen (applying [Open (Forward (Client.FriendChat alice) [("hi", Nothing)]), ForwardTo bob (at 3 9 0)] sample) `shouldBe` Chat bob

  it "forwards a message that the closed chat doesn't hold any more" $ do
    let received = ClientEvent . Client.Received alice (at 3 9 0) Tox.MessageNormal
        opened = applying (Open (Chat alice) : map received ("look at this" : replicate 100 "hi")) sample
        chosen = Client.forwarding (modelClient opened) (Client.FriendChat alice) [messageAt alice 3 opened]
        forwarded = applying [Open (Forward (Client.FriendChat alice) chosen), ForwardTo bob (at 3 9 1)] opened
    length (messagesOf alice forwarded) `shouldBe` 100
    messageText (last (messagesOf bob forwarded)) `shouldBe` "look at this"

  it "adds a contact by Tox ID with a request message and opens their chat" $ do
    let key = Text.replicate 8 "0123ABCD"
        address = toxId key "DEADBEEF"
        events = [Open AddScreen, AddressChanged ("tox:" <> address)]
        model = applying (events ++ [AddFriend]) sample
    (modelScreen model, modelAddress model) `shouldBe` (Chat (ContactId key), "")
    commands events AddFriend `shouldBe` [RequestFriend address "Hey, I'm Tox User, come chat with me on Tox!"]

  it "returns to the form with an error when Tox rejects a contact" $ do
    let address = toxId (Text.replicate 8 "0123ABCD") "DEADBEEF"
        model = applying [Open AddScreen, AddressChanged address, AddFriend, ClientEvent (Client.AddFailed address (Just Tox.AlreadyFriend))] sample
    (modelScreen model, modelAddress model, modelAddError model) `shouldBe` (AddScreen, address, Just "Already a contact")
