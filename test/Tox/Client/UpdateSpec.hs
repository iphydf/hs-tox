{-# LANGUAGE OverloadedStrings #-}
module Tox.Client.UpdateSpec (spec) where

import           Control.Monad      (forM_)
import qualified Data.ByteString    as BS
import           Data.List          (nub)
import qualified Data.Map.Strict    as Map
import qualified Data.Set           as Set
import qualified Data.Text          as Text
import           Data.Time          (addUTCTime)
import           Test.Hspec
import qualified Tox.Client.Toxcore as Tox
import qualified Tox.Share.History  as History
import qualified Tox.Share.Info     as Info
import           Tox.Share.Packet   (sha1Info)

import           Tox.Client
import           Tox.Client.Sample
import           Tox.Client.Types
import           Tox.Client.Update

messagesOf :: ContactId -> Client -> [Message]
messagesOf cid = maybe [] contactMessages . Map.lookup cid . clientContacts

groupOf :: Client -> Maybe Group
groupOf = Map.lookup team . clientGroups

-- | Events that put us in the team group with Dana.
inGroup :: [Event]
inGroup =
  [ Invited alice team NgcGroup "Team" "invite", AnswerInvite alice team (Just "")
  , MemberJoined team (at 3 9 0) dana, GroupConnected team (at 3 9 0) ]

everything :: History.Range
everything = History.Range maxBound 0

spec :: Spec
spec = do
  it "accepts a group invite with a password once the friend is online" $ do
    let invited = [Invited bob team NgcGroup "Team" "invite"]
        answered = invited ++ [AnswerInvite bob team (Just "pw")]
    commands invited (AnswerInvite bob team (Just "pw")) `shouldBe` []
    commands answered (FriendOnline bob True) `shouldContain` [JoinGroup bob team "invite" "Tox User" "pw"]
    let joined = applying (answered ++ [FriendOnline bob True]) sample
    clientInvites joined `shouldBe` Map.empty
    groupPhase <$> groupOf joined `shouldBe` Just Joining

  it "keeps a group that refuses us if we can join it again" $ do
    let events = [Invited alice team NgcGroup "Team" "invite", AnswerInvite alice team (Just "")]
        state = fmap (\g -> (groupPhase g, groupSaved g)) . groupOf . (`applying` sample)
        (member, newcomer) = (stateOf 1, stateOf 0)
    commands (take 1 events) (AnswerInvite alice team (Just "")) `shouldBe` [JoinGroup alice team "invite" "Tox User" ""]
    forM_ [(Tox.JoinFailBadPassword, member), (Tox.JoinFailBadPassword, newcomer), (Tox.JoinFailFull, member), (Tox.JoinFailUnknown, member)] $ \(why, saved) -> do
      let refused = events ++ [GroupSaved team saved, GroupRefused team why]
      commands (init refused) (GroupRefused team why) `shouldBe` []
      state refused `shouldBe` Just (Refused why, Just saved)
      -- Give the group back to Tox after a restart.
      commands refused (Started "id") `shouldContain` [RestoreGroup NgcGroup team saved]
      state (refused ++ [Started "id"]) `shouldBe` Just (Refused why, Just saved)
      state (refused ++ [Started "id", GroupConnected team (at 3 9 0)]) `shouldBe` Just (InGroup, Just saved)
      commands refused (JoinPublic team "new") `shouldBe` [JoinPublicGroup team "Tox User" "new"]
      state (refused ++ [JoinPublic team "new"]) `shouldBe` Just (Joining, Just saved)
      commands refused (LeaveGroup team) `shouldBe` [QuitGroup team]
      state (refused ++ [LeaveGroup team]) `shouldBe` Just (Gone, Nothing)
      commands refused (DeleteGroup team) `shouldBe` [QuitGroup team]
    -- Quit the group of a newcomer. Otherwise, Tox ignores a new invite.
    forM_ [Tox.JoinFailFull, Tox.JoinFailUnknown] $ \why -> do
      let joining = events ++ [GroupSaved team newcomer]
      commands joining (GroupRefused team why) `shouldBe` [QuitGroup team]
      state (joining ++ [GroupRefused team why]) `shouldBe` Just (Refused why, Nothing)
      commands (joining ++ [GroupRefused team why]) (LeaveGroup team) `shouldBe` []

  it "is back in a group after a restart, before Tox finds anyone" $ do
    let restarted version = inGroup ++ [GroupSaved team (stateOf version), Started "id"]
        member = groupOf . (`applying` sample) . restarted
    groupPhase <$> member 1 `shouldBe` Just InGroup
    -- We were still joining before the restart.
    groupPhase <$> member 0 `shouldBe` Just Joining
    -- Dana isn't new.
    let found = [MemberJoined team (at 3 9 9) dana, GroupConnected team (at 3 9 9)]
    groupEntries <$> groupOf (applying (restarted 1 ++ found) sample) `shouldBe` groupEntries <$> member 1

  it "sends typing once and clears it on pause, send, close, or empty draft" $ do
    let second n = addUTCTime n (at 3 9 0)
        typed = [Typing alice (second 0)]
        again = typed ++ [Typing alice (second 1)]
    commands [] (Typing alice (second 0)) `shouldBe` [SetTyping alice True]
    commands typed (Typing alice (second 1)) `shouldBe` []
    commands again (Tick (second 3)) `shouldBe` []
    commands again (Tick (second 4)) `shouldBe` [SetTyping alice False]
    commands typed (SetDraft (FriendChat alice) " ") `shouldBe` [SetTyping alice False]
    commands (typed ++ [SetDraft (FriendChat alice) "hi"]) (Send (FriendChat alice) (second 1))
      `shouldContain` [SetTyping alice False]
    commands typed (CloseChat (FriendChat alice)) `shouldContain` [SetTyping alice False]
    commands [] (Typing bob (second 0)) `shouldBe` []

  it "shows a friend typing until they stop or go offline" $ do
    let typing = [FriendTyping alice True]
    clientTyping (applying typing sample) `shouldBe` Set.singleton alice
    clientTyping (applying (typing ++ [FriendTyping alice False]) sample) `shouldBe` Set.empty
    clientTyping (applying (typing ++ [FriendOnline alice False]) sample) `shouldBe` Set.empty
    commands [Typing alice (at 3 9 0)] (FriendOnline alice False) `shouldBe` []
    commands [Typing alice (at 3 9 0), FriendOnline alice False] (Tick (at 3 9 1)) `shouldBe` []

  it "disables sending and showing typing when typing indicators are off" $ do
    let off = [SetTypingIndicators False]
    commands off (Typing alice (at 3 9 0)) `shouldBe` []
    clientTyping (applying (off ++ [FriendTyping alice True]) sample) `shouldBe` Set.empty
    commands [Typing alice (at 3 9 0)] (SetTypingIndicators False) `shouldBe` [SetTyping alice False]
    clientTyping (applying [FriendTyping alice True, SetTypingIndicators False] sample) `shouldBe` Set.empty

  it "shows a shared group file and downloads it only on request" $ do
    let inf = Info.Info "cat.png" 1000 1000 (BS.replicate 20 1)
        fid = Info.hash inf
        shared = inGroup ++ [GroupFileShared team (at 3 9 1) (memberKey dana) 7 fid, GroupFileLearned team fid inf]
        fetched = shared ++ [DownloadGroupFile team fid, GroupFileMoved team fid "/files/cat.png" 1000 0, GroupFileEnded team fid True]
    concatMap (commands inGroup) (drop (length inGroup) shared) `shouldBe` []
    commands shared (DownloadGroupFile team fid) `shouldBe` [FetchGroupFile team inf]
    map entryWhat . groupEntries <$> groupOf (applying fetched sample)
      `shouldBe` Just [SharedFile (Just dana) (GroupFile fid (Just inf) (Just (Attachment 1000 "/files/cat.png" 1000 Complete (Just fid))) 0 Nothing) (Just 7)]

  it "shares a hashed group file and re-seeds complete files on reconnect" $ do
    let inf = Info.Info "cat.png" 1000 1000 (BS.replicate 20 1)
        fid = Info.hash inf
        wrote = inGroup ++ sharesFile team (at 3 9 1) "/sent/cat.png" "cat.png" 1000
        ours = entryAt team 0 (applying wrote sample)
        offered = wrote ++ [GroupFileOffered team ours (Just (inf, 9))]
        whole = Attachment 1000 "/sent/cat.png" 1000 Complete (Just fid)
    commands (init wrote) (last wrote) `shouldBe` [ShareGroupFile team ours "/sent/cat.png" "cat.png"]
    map entryWhat . groupEntries <$> groupOf (applying offered sample)
      `shouldBe` Just [SharedFile Nothing (GroupFile fid (Just inf) (Just whole) 0 Nothing) (Just 9)]
    commands offered (GroupHistoryWanted team (memberKey dana) everything) `shouldBe` [ReadHistory team (memberKey dana) everything]
    historyInMemory (applying offered sample) team (memberKey dana) everything `shouldBe` [(at 3 9 1, Nothing, 9, History.Shared sha1Info fid)]
    commands (offered ++ [Started ""]) (GroupConnected team (at 3 9 2))
      `shouldContain` [SeedGroupFiles team [(inf, "/sent/cat.png")]]

  it "pauses and resumes a group file download, and stops it when we leave" $ do
    let inf = Info.Info "cat.png" 1000 1000 (BS.replicate 20 1)
        fid = Info.hash inf
        moving = inGroup ++ [GroupFileShared team (at 3 9 1) (memberKey dana) 7 fid, GroupFileLearned team fid inf, DownloadGroupFile team fid]
    commands moving (PauseGroupFile team fid) `shouldBe` [PauseGroupDownload team fid]
    commands (moving ++ [PauseGroupFile team fid]) (DownloadGroupFile team fid) `shouldBe` [FetchGroupFile team inf]
    let half = GroupFileMoved team fid "/cat.png" 500 9
        state more = [ (attachmentDone a, attachmentState a, rate)
                     | Just g <- [groupOf (applying (moving ++ more) sample)], SharedFile _ (GroupFile _ _ (Just a) rate _) _ <- map entryWhat (groupEntries g) ]
    state [half] `shouldBe` [(500, Moving, 9)]
    -- Some pieces still arrive after a pause.
    state [PauseGroupFile team fid, half] `shouldBe` [(500, Interrupted, 0)]
    forM_ [LeaveGroup team, GroupModerated team (at 3 9 2) Nothing Nothing Tox.ModKick] $ \left -> state [half, left] `shouldBe` [(500, Interrupted, 0)]

  it "requests history from joining members and merges missing entries in order" $ do
    let carl = Member (Text.replicate 8 "CA470000") "Carl"
        fid = BS.replicate 20 2
        said = inGroup ++ [GroupReceived team (at 3 9 5) (memberKey dana) Tox.MessageNormal "hi" (Just 5)]
        recalled =
          [ (at 3 9 2, Just (memberKey carl), 3, History.Text False "early")
          , (at 3 9 5, Just (memberKey dana), 5, History.Text False "hi")
          , (at 3 9 3, Nothing, 4, History.Shared sha1Info fid)
          , (at 3 10 0, Just (memberKey dana), 6, History.Text False "from the future") ]
        recall rest = GroupRecalled team (Recollection (at 3 9 6) (memberKey dana) rest Nothing Map.empty [] recalled)
    commands inGroup (MemberJoined team (at 3 9 1) carl) `shouldBe` [AskHistory team (memberKey carl) Nothing]
    -- Only ask Carl for files from Carl.
    commands (inGroup ++ [GroupFileShared team (at 3 9 1) (memberKey who) 9 fid | who <- [carl, dana]]) (MemberJoined team (at 3 9 2) carl)
      `shouldBe` [AskHistory team (memberKey carl) Nothing, LearnGroupFile team (memberKey carl) fid]
    commands said (recall Nothing) `shouldBe` [LearnGroupFile team (memberKey dana) fid]
    -- Ask for older messages until there's nothing new.
    commands said (recall (Just (at 3 9 2))) `shouldBe` [LearnGroupFile team (memberKey dana) fid, AskHistory team (memberKey dana) (Just (at 3 9 2))]
    commands (said ++ [recall Nothing]) (recall (Just (at 3 9 2))) `shouldBe` []
    map entryWhat . groupEntries <$> groupOf (applying (said ++ [recall Nothing]) sample)
      `shouldBe` Just
        [ Said (Just (Member (memberKey carl) "")) Tox.MessageNormal "early" Delivered (Just 3)
        , SharedFile Nothing (GroupFile fid Nothing Nothing 0 Nothing) (Just 4)
        , Said (Just dana) Tox.MessageNormal "hi" Delivered (Just 5) ]

  it "recognises recalled messages of a member who came back with a new key" $ do
    let new = Text.replicate 8 "E0E00000"
        recall texts = GroupRecalled team $ Recollection (at 3 9 6) (memberKey dana) Nothing Nothing Map.empty []
          [(at 3 9 5, Just new, mid, History.Text False text) | (mid, text) <- texts]
        shown event = [(memberKey <$> who, text) | Said who _ text _ _ <- map entryWhat . maybe [] groupEntries . groupOf $
          applying (inGroup ++ [GroupReceived team (at 3 9 5) (memberKey dana) Tox.MessageNormal "hi" (Just 5), event]) sample]
    shown (recall [(5, "hi")]) `shouldBe` [(Just (memberKey dana), "hi")]
    -- Two different messages can have the same ID. The same text can come twice.
    shown (recall [(5, "bye")]) `shouldBe` [(Just (memberKey dana), "hi"), (Just new, "bye")]
    shown (recall [(6, "hi")]) `shouldBe` [(Just (memberKey dana), "hi"), (Just new, "hi")]

  it "fills in history sender names from chat state or when they join" $ do
    let carl = Member (Text.replicate 8 "CA470000") "Carl"
        eve = Member (Text.replicate 8 "E0E00000") "Eve"
        left = inGroup ++ [MemberJoined team (at 3 9 1) carl, MemberLeft team (at 3 9 3) (memberKey carl) Tox.ExitQuit]
        recalled =
          [ (at 3 9 2, Just (memberKey eve), 4, History.Text False "from eve")
          , (at 3 9 2, Just (memberKey carl), 3, History.Text False "from carl") ]
        senders = map (\e -> [memberName m | Said (Just m) _ _ _ _ <- [entryWhat e]]) . maybe [] groupEntries . groupOf
        heard = left ++ [GroupRecalled team (Recollection (at 3 9 6) (memberKey dana) Nothing Nothing Map.empty [] recalled)]
    concat (senders (applying heard sample)) `shouldBe` ["Carl", ""]
    concat (senders (applying (heard ++ [MemberJoined team (at 3 9 7) eve]) sample)) `shouldBe` ["Carl", "Eve"]

  it "moves messages that waited for us to their real time" $ do
    let said time text = GroupReceived team time (memberKey dana) Tox.MessageNormal text (Just (read (Text.unpack text)))
        recalled times = GroupRecalled team $ Recollection (at 3 9 21) (memberKey dana) Nothing (Just (at 3 9 2, at 3 9 20)) Map.empty []
          [(time, Just (memberKey dana), n, History.Text False (Text.pack (show n))) | (time, n) <- reverse times]
        -- We missed the messages 6 to 19. The ones before that waited until we ran
        -- again.
        heard = inGroup ++ [said (at 3 9 1) "1", said (at 3 9 2) "2"] ++ map (said (at 3 9 20)) ["3", "4", "5"] ++ [said (at 3 9 20) "20"]
        shown events = [(entryTime e, text) | e <- maybe [] groupEntries (groupOf (applying events sample)), Said _ _ text _ _ <- [entryWhat e]]
    shown (heard ++ [recalled [(at 3 9 (fromIntegral n), n) | n <- [1 .. 19]]]) `shouldBe` [(at 3 9 n, Text.pack (show n)) | n <- [1 .. 20]]
    -- Other messages stay where they are. The time must fit as well.
    shown (heard ++ [recalled [(at 3 8 0, 3), (at 3 9 0, 4), (at 3 9 3, 1), (at 3 9 21, 5)]]) `shouldBe` shown heard

  it "counts recalled messages as unread if they're newer than the ones that the user has read" $ do
    let said n = GroupReceived team (at 3 9 n) (memberKey dana) Tox.MessageNormal "hi" (Just (fromIntegral n))
        recalled = GroupRecalled team $ Recollection (at 3 9 9) (memberKey dana) Nothing Nothing Map.empty []
          [(at 3 9 n, if n == 5 then Nothing else Just (memberKey dana), fromIntegral n, History.Text False "missed") | n <- [6, 5, 4, 1]]
        unread viewing events = groupUnread <$> groupOf (foldl (\c e -> fst (update viewing e c)) sample (inGroup ++ events))
    unread unseen [said 2, MarkRead (GroupChat team), said 7, recalled] `shouldBe` Just 3
    unread unseen [said 2, said 3, recalled] `shouldBe` Just 5
    unread (looking (GroupChat team)) [said 2, recalled] `shouldBe` Just 0

  it "answers history requests with messages sent after the requester joined" $ do
    let carl = Member (Text.replicate 8 "CA470000") "Carl"
        events = inGroup ++
          [ GroupReceived team (at 3 9 1) (memberKey dana) Tox.MessageNormal "before" (Just 1), MemberJoined team (at 3 9 2) carl
          , GroupReceived team (at 3 9 3) (memberKey dana) Tox.MessageNormal "after" (Just 2) ]
    historyInMemory (applying events sample) team (memberKey carl) everything `shouldBe` [(at 3 9 3, Just (memberKey dana), 2, History.Text False "after")]

  it "labels group messages by sender and records joins and leaves after sync" $ do
    let carl = Member (Text.replicate 8 "CA470000") "Carl"
        events = inGroup ++
          -- Eve joins during the initial peer sync window.
          [ MemberJoined team (at 3 9 0) (Member (Text.replicate 8 "E0E00000") "Eve")
          , MemberJoined team (at 3 9 1) carl, GroupReceived team (at 3 9 2) (memberKey dana) Tox.MessageNormal "hi" (Just 5)
          , MemberLeft team (at 3 9 3) (memberKey carl) Tox.ExitQuit ]
    map entryWhat . groupEntries <$> groupOf (applying events sample)
      `shouldBe` Just [Arrived carl, Said (Just dana) Tox.MessageNormal "hi" Delivered (Just 5), Departed carl]

  it "matches mentions as case-insensitive whole words" $ do
    map (mentions "Tox User") ["hi tox user!", "@Tox User: look", "Tox Users", "xTox User", "Tox"]
      `shouldBe` [True, True, False, False, False]
    mentions "  " "anything" `shouldBe` False

  it "records topic changes after joining and sets the topic when allowed" $ do
    let events = [ Invited alice team NgcGroup "Team" "invite", AnswerInvite alice team (Just "")
                 , MemberJoined team (at 3 9 0) dana
                 , TopicChanged team (at 3 9 0) Nothing "first", GroupConnected team (at 3 9 0)
                 , TopicChanged team (at 3 9 1) (Just (memberKey dana)) "second", TopicSetByUs team (at 3 9 2) "third" ]
        g = groupOf (applying events sample)
    groupTopic <$> g `shouldBe` Just "third"
    map entryWhat . groupEntries <$> g `shouldBe` Just [TopicSet (Just dana) "second", TopicSet Nothing "third"]
    commands events (SetTopic team " fourth ") `shouldBe` []
    commands (events ++ [TopicAllowed team True]) (SetTopic team " fourth ") `shouldBe` [SetGroupTopic team "fourth"]

  it "joins an audio conference for text, resends pending messages, and restores it" $ do
    let talk = GroupId "01C0FFEE"
        carl = Member (Text.replicate 8 "CA470000") "Carl"
        joined = [ Invited alice talk AudioConference "" "cookie", AnswerInvite alice talk (Just "")
                 , GroupConnected talk (at 3 9 0), SetDraft (GroupChat talk) "early", Send (GroupChat talk) (at 3 9 1) ]
        early = entryAt talk 0 (applying joined sample)
    commands (take 1 joined) (AnswerInvite alice talk (Just "")) `shouldBe` [JoinConference alice talk "cookie"]
    commands (init joined) (Send (GroupChat talk) (at 3 9 1)) `shouldBe` [SendGroupMessage talk early Tox.MessageNormal "early"]
    commands joined (MembersListed talk (at 3 9 2) [dana]) `shouldBe` [SendGroupMessage talk early Tox.MessageNormal "early"]
    let later = joined ++ [GroupSent talk early (Just 6), MembersListed talk (at 3 9 2) [dana], MembersListed talk (at 3 9 3) [carl], GroupSaved talk "state"]
        g = Map.lookup talk (clientGroups (applying later sample))
    map entryWhat . drop 1 . groupEntries <$> g `shouldBe` Just [Arrived carl, Departed dana]
    commands later (Started "") `shouldContain` [RestoreGroup AudioConference talk "state"]

  it "creates groups, joins public groups by chat ID, and invites friends" $ do
    commands [] (Found PublicGroup " Lab ") `shouldBe` [FoundGroup PublicGroup "Lab" "Tox User"]
    groupPhase <$> groupOf (applying [GroupCreated team NgcGroup "Lab" (at 3 9 0)] sample) `shouldBe` Just InGroup
    commands [] (JoinPublic team "pw") `shouldBe` [JoinPublicGroup team "Tox User" "pw"]
    groupPhase <$> groupOf (applying [JoinPublic team "pw"] sample) `shouldBe` Just Joining
    commands [] (InviteFriend team alice) `shouldBe` [InviteToGroup team alice]

  it "restricts moderation actions by founder and moderator role" $ do
    memberActions (Just Tox.Founder) Tox.Moderator `shouldBe` [MakeUser, MakeObserver, Kick]
    memberActions (Just Tox.Founder) Tox.Founder `shouldBe` []
    memberActions (Just Tox.Moderator) Tox.User `shouldBe` [MakeObserver, Kick]
    memberActions (Just Tox.Moderator) Tox.Moderator `shouldBe` []
    memberActions (Just Tox.User) Tox.Observer `shouldBe` []

  it "sends and receives private group messages" $ do
    let written = inGroup ++ [SetDraft (GroupChat team) "psst"]
        privately = SendPrivately team (memberKey dana) (at 3 9 1)
        psst = entryAt team 0 (applying (written ++ [privately]) sample)
    commands written privately `shouldBe` [SendPrivate team psst (memberKey dana) Tox.MessageNormal "psst"]
    let both = written ++ [privately, GroupSent team psst Nothing, PrivateReceived team (at 3 9 2) (memberKey dana) Tox.MessageNormal "hush"]
    map entryWhat . groupEntries <$> groupOf (applying both sample)
      `shouldBe` Just [PrivateTo dana Tox.MessageNormal "psst" Sent, PrivateFrom dana Tox.MessageNormal "hush"]
    -- Do nothing once the member has left.
    let gone = applying (written ++ [MemberLeft team (at 3 9 1) (memberKey dana) Tox.ExitQuit]) sample
    update unseen privately gone `shouldBe` (gone, [])

  it "records moderation events and leaves the group when kicked" $ do
    let carl = Member (Text.replicate 8 "CA470000") "Carl"
        moderated = take 3 inGroup ++
          [ MemberJoined team (at 3 9 0) carl, GroupConnected team (at 3 9 0), GroupSaved team "state"
          , GroupModerated team (at 3 9 1) (Just (memberKey dana)) (Just (memberKey carl)) Tox.ModModerator ]
        kick = GroupModerated team (at 3 9 2) (Just (memberKey dana)) Nothing Tox.ModKick
    map entryWhat . groupEntries <$> groupOf (applying moderated sample)
      `shouldBe` Just [Moderated (Just dana) (Just carl) Tox.ModModerator]
    commands moderated kick `shouldBe` [QuitGroup team]
    let kicked = applying (moderated ++ [kick]) sample
    (groupPhase <$> groupOf kicked, groupSaved =<< groupOf kicked) `shouldBe` (Just Kicked, Nothing)
    commands [] (Moderate team (memberKey carl) Kick) `shouldBe` [ModerateMember team (memberKey carl) Kick]

  it "escapes zero bytes, or shows the bytes after one as their size, when quoting and forwarding" $ do
    let received = [Received alice (at 3 9 0) Tox.MessageNormal ("hi" <> BS.pack [0, 7, 0xff] <> "\xc3\xa9")]
        got = last (messagesOf alice (applying received sample))
        hiding = received ++ [ToggleHideAfterZero alice]
        hidden = applying hiding sample
        forwarded = applying [Forward (forwarding hidden (FriendChat alice) [messageId got]) bob (at 3 9 1)] hidden
        answering = applying (received ++ [ReplyTo (FriendChat alice) (messageId got)]) sample
    messageText got `shouldBe` "hi\0\a\xfffd\xe9"
    replied answering (FriendChat alice) `shouldBe` Just "> hi\\0\a\xfffd\xe9"
    messageText (last (messagesOf bob forwarded)) `shouldBe` "hi\\0[6 bytes]"

  it "sends messages queued while joining and restores saved groups on startup" $ do
    let written = take 2 inGroup ++ [SetDraft (GroupChat team) "early", Send (GroupChat team) (at 3 9 0)]
        early = entryAt team 0 (applying written sample)
    commands written (Send (GroupChat team) (at 3 9 0)) `shouldBe` []
    commands written (GroupConnected team (at 3 9 0)) `shouldBe` [SendGroupMessage team early Tox.MessageNormal "early"]
    let kept = written ++ [GroupConnected team (at 3 9 0), GroupSent team early (Just 6), GroupSaved team "state"]
    commands kept (Started "") `shouldContain` [RestoreGroup NgcGroup team "state"]
    groupPhase <$> groupOf (applying (kept ++ [Started ""]) sample) `shouldBe` Just Joining

  it "sends the trimmed draft with the given timestamp and clears it" $ do
    let events = [SetDraft (FriendChat alice) "  hello  "]
        sent = applying (events ++ [Send (FriendChat alice) (at 3 9 0)]) sample
        i = messageAt alice 3 sent
    last (messagesOf alice sent) `shouldBe` Message True "hello" (at 3 9 0) Pending Nothing Nothing 0 Nothing Tox.MessageNormal i
    Map.lookup alice (clientDrafts sent) `shouldBe` Nothing
    commands events (Send (FriendChat alice) (at 3 9 0)) `shouldBe` [SendMessage alice i Tox.MessageNormal "hello" 0]

  it "assigns each message a unique ID that stays stable across updates" $ do
    let sent = applying [SetDraft (FriendChat alice) "hi", Send (FriendChat alice) (at 3 9 0)] sample
        ids = map messageId . messagesOf alice
    nub (ids sent) `shouldBe` ids sent
    ids (applying [Delivering alice (last (ids sent)) Sent] sent) `shouldBe` ids sent

  it "trims closed chats to newest and active messages and prepends older ones" $ do
    let small = unseen { viewingPage = 1 }
        trimmed = fst (update small (CloseChat (FriendChat alice)) sample)
        more = Received alice (at 3 9 0) Tox.MessageNormal "more"
        earlier = take 2 (messagesOf alice sample)
        back = applying [EarlierMessages alice earlier] trimmed
        earlierOf = fmap contactEarlier . Map.lookup alice . clientContacts
    (map messageText (messagesOf alice trimmed), earlierOf trimmed) `shouldBe` (["Looks good already."], Just True)
    -- Duplicate scroll requests should be ignored.
    messagesOf alice (applying [EarlierMessages alice earlier] back) `shouldBe` messagesOf alice sample
    earlierOf (applying [EarlierMessages alice []] back) `shouldBe` Just False
    -- Trim a closed chat on incoming messages; leave open chats intact.
    map messageText (messagesOf alice (fst (update small more sample))) `shouldBe` ["more"]
    length (messagesOf alice (fst (update small { viewingChat = Just (FriendChat alice) } more sample))) `shouldBe` 4
    -- Keep a pending outgoing message in memory, and send it later.
    let bobs = foldl (\c e -> fst (update small e c)) sample $
          [SetDraft (FriendChat bob) "waiting", Send (FriendChat bob) (at 3 9 0)]
          ++ [Received bob (at 3 9 n) Tox.MessageNormal "more" | n <- [1 .. 3]] ++ [MarkRead (FriendChat bob)]
    map messageText (messagesOf bob bobs) `shouldBe` ["more"]
    map messageText . loadedMessages <$> Map.lookup bob (clientContacts bobs) `shouldBe` Just ["waiting", "more"]
    [text | SendMessage _ _ _ text _ <- snd (update small (FriendOnline bob True) bobs)] `shouldBe` ["waiting"]

  it "limits an open chat to 5 pages unless the user reads older messages" $ do
    let open = (looking (FriendChat alice)) { viewingPage = 10 }
        busy viewing = length (messagesOf alice (foldl (\c e -> fst (update viewing e c)) sample (replicate 100 more)))
        more = Received alice (at 3 9 0) Tox.MessageNormal "more"
    busy open `shouldSatisfy` (<= 50)
    busy open { viewingShown = False, viewingEnd = False } `shouldSatisfy` (<= 50)
    busy open { viewingEnd = False } `shouldBe` length (messagesOf alice sample) + 100

  it "ignores blank drafts" $ do
    let events = [SetDraft (FriendChat alice) "   "]
    applying (events ++ [Send (FriendChat alice) (at 3 9 0)]) sample `shouldBe` applying events sample
    commands events (Send (FriendChat alice) (at 3 9 0)) `shouldBe` []

  it "sends undelivered messages once a friend comes online" $ do
    let events = [SetDraft (FriendChat bob) "first", Send (FriendChat bob) (at 3 9 0)]
        both = events ++ [SetDraft (FriendChat bob) "second", Send (FriendChat bob) (at 3 9 1)]
        sent n = messageAt bob n (applying both sample)
    commands events (Send (FriendChat bob) (at 3 9 0)) `shouldBe` []
    commands (both ++ [Delivering bob (sent 1) Sent]) (FriendOnline bob True)
      `shouldBe` [SendMessage bob (sent 0) Tox.MessageNormal "first" 0, SendMessage bob (sent 1) Tox.MessageNormal "second" 0]

  it "advances delivery from pending to sent to delivered without regressing" $ do
    let delivery events = map messageDelivery (messagesOf alice (applying events sample))
    delivery [] `shouldBe` [Delivered, Delivered, Delivered]
    let sent = [SetDraft (FriendChat alice) "hi", Send (FriendChat alice) (at 3 9 0)]
        hi = messageAt alice 3 (applying sent sample)
    last (delivery sent) `shouldBe` Pending
    last (delivery (sent ++ [Delivering alice hi Sent])) `shouldBe` Sent
    last (delivery (sent ++ [Confirmed alice hi 1 (at 3 9 1), Delivering alice hi Sent])) `shouldBe` Delivered

  it "marks a long message delivered once all parts are confirmed" $ do
    let long = Text.replicate 3000 "a"
        written = [SetDraft (FriendChat alice) long]
        sent = written ++ [Send (FriendChat alice) (at 3 9 0)]
        last' events = last (messagesOf alice (applying (sent ++ events) sample))
        i = messageAt alice 3 (applying sent sample)
    commands written (Send (FriendChat alice) (at 3 9 0)) `shouldBe` [SendMessage alice i Tox.MessageNormal long 0]
    messageDelivery (last' [Confirmed alice i 1 (at 3 9 1), Confirmed alice i 2 (at 3 9 1)]) `shouldBe` Pending
    messageDelivery (last' [Confirmed alice i 2 (at 3 9 1), Confirmed alice i 3 (at 3 9 1)]) `shouldBe` Delivered
    commands (sent ++ [Confirmed alice i 1 (at 3 9 1), FriendOnline alice False]) (FriendOnline alice True)
      `shouldBe` [SendMessage alice i Tox.MessageNormal long 1]

  it "counts incoming messages as unread while the chat is not open" $ do
    let unread client = contactUnread <$> Map.lookup alice (clientContacts client)
        more = Received alice (at 3 9 0) Tox.MessageNormal "more"
        read' = applying [MarkRead (FriendChat alice)] sample
    unread sample `shouldBe` Just 1
    unread (applying [more] sample) `shouldBe` Just 2
    unread read' `shouldBe` Just 0
    unread (fst (update (looking (FriendChat alice)) more read')) `shouldBe` Just 0

  it "auto-accepts small incoming files and waits on large ones" $ do
    let offer size = FileOffered alice (Receiving 0) (at 3 9 0) "a file" size "/received/a file" "id"
        files events = [ attachmentState f | m <- messagesOf alice (applying events sample), Just f <- [messageFile m] ]
        downloadIt = Download alice (messageAt alice 3 (applying [offer (autoAccepted + 1)] sample))
    commands [] (offer autoAccepted) `shouldBe` [AcceptFile alice (Receiving 0) "/received/a file"]
    commands [] (offer (autoAccepted + 1)) `shouldBe` []
    files [offer (autoAccepted + 1)] `shouldBe` [Waiting]
    commands [offer (autoAccepted + 1)] downloadIt `shouldBe` [AcceptFile alice (Receiving 0) "/received/a file"]
    files [offer 10, FileMoved alice (Receiving 0) 5, FileEnded alice (Receiving 0) True] `shouldBe` [Complete]

  it "respects the configured auto-accept limit and disables it at zero" $ do
    let offer = FileOffered alice (Receiving 0) (at 3 9 0) "a file" (1024 * 1024) "/received/a file" "id"
    commands [SetAutoAccept (1024 * 1024)] offer `shouldBe` [AcceptFile alice (Receiving 0) "/received/a file"]
    commands [SetAutoAccept (1024 * 1024 - 1)] offer `shouldBe` []
    commands [SetAutoAccept 0] offer `shouldBe` []

  it "re-offers outgoing files and resumes incoming files after reconnect" $ do
    let ours = [Stage (FriendChat alice) (StagedFile "/sent/a.png" "a.png" 10 "ours"), Send (FriendChat alice) (at 3 9 0)]
        i = messageAt alice 3 (applying ours sample)
        theirs n = FileOffered alice (Receiving n) (at 3 9 1) "b.txt" 20 "/received/b.txt"
        cut = ours ++ [ FileStarted alice i (Sending 0), FileMoved alice (Sending 0) 5
                      , theirs 1 "theirs", FileMoved alice (Receiving 1) 5, FriendOnline alice False ]
        files events = [ attachmentState f | m <- messagesOf alice (applying events sample), Just f <- [messageFile m] ]
    commands (init ours) (Send (FriendChat alice) (at 3 9 0)) `shouldBe` [SendFile alice i "/sent/a.png" "a.png" 10 (Just "ours")]
    files cut `shouldBe` [Waiting, Interrupted]
    commands cut (FriendOnline alice True) `shouldContain` [SendFile alice i "/sent/a.png" "a.png" 10 (Just "ours")]
    commands (cut ++ [FriendOnline alice True]) (FriendOnline alice True) `shouldBe` []
    -- Resume a re-offered incoming file in place; append a new entry otherwise.
    let returned = cut ++ [FriendOnline alice True]
    commands returned (theirs 2 "theirs") `shouldBe` [AcceptFile alice (Receiving 2) "/received/b.txt"]
    files (returned ++ [theirs 2 "theirs"]) `shouldBe` [Waiting, Moving]
    files (returned ++ [theirs 2 "other"]) `shouldBe` [Waiting, Interrupted, Moving]

  it "resends a cancelled outgoing file from the start when online" $ do
    let ours = [Stage (FriendChat alice) (StagedFile "/sent/a.png" "a.png" 10 "ours"), Send (FriendChat alice) (at 3 9 0)]
        i = messageAt alice 3 (applying ours sample)
        cancelled = ours ++ [FileStarted alice i (Sending 0), FileMoved alice (Sending 0) 5, FileEnded alice (Sending 0) False]
        again = SendAgain alice i
        file events = [ (attachmentState f, attachmentDone f) | m <- messagesOf alice (applying events sample), Just f <- [messageFile m] ]
    commands cancelled again `shouldBe` [SendFile alice i "/sent/a.png" "a.png" 10 (Just "ours")]
    file (cancelled ++ [again]) `shouldBe` [(Waiting, 0)]
    commands (cancelled ++ [FriendOnline alice False]) again `shouldBe` []
    commands (cancelled ++ [FriendOnline alice False, again]) (FriendOnline alice True)
      `shouldContain` [SendFile alice i "/sent/a.png" "a.png" 10 (Just "ours")]
    -- Ignore duplicate retries and incoming files.
    commands (cancelled ++ [again]) again `shouldBe` []
    let offered = ours ++ [FileOffered alice (Receiving 1) (at 3 9 1) "b.txt" 20 "/received/b.txt" "b"]
        j = messageAt alice 4 (applying offered sample)
    commands (offered ++ [Cancel alice j]) (SendAgain alice j) `shouldBe` []

  it "calls an online friend, transitions to talking, and hangs up" $ do
    let calling = [StartCall alice (at 3 9 0) False]
        talking = calling ++ [CallPeer alice (at 3 9 0) True]
        phase events = callPhase <$> clientCall (applying events sample)
    commands [] (StartCall alice (at 3 9 0) False) `shouldBe` [CallFriend alice False]
    commands [] (StartCall bob (at 3 9 0) False) `shouldBe` []
    commands calling ToggleCamera `shouldBe` []
    phase talking `shouldBe` Just (Talking (at 3 9 0))
    callPeerVideo <$> clientCall (applying talking sample) `shouldBe` Just True
    commands talking ToggleCamera `shouldBe` [CameraCall alice True]
    -- Muting just drops our microphone frames (nothing for Tox to do).
    commands talking ToggleMute `shouldBe` []
    callMuted <$> clientCall (applying (talking ++ [ToggleMute]) sample) `shouldBe` Just True
    commands talking (HangUp (at 3 9 1)) `shouldBe` [HangUpCall alice]
    phase (talking ++ [HangUp (at 3 9 1)]) `shouldBe` Nothing

  it "answers an incoming call and rejects a second call" $ do
    let ringing = [CallInvited alice (at 3 9 0) False]
    callPhase <$> clientCall (applying ringing sample) `shouldBe` Just Ringing
    commands ringing (AnswerCall (at 3 9 0) True) `shouldBe` [AnswerFriend alice True]
    commands ringing (CallInvited bob (at 3 9 0) False) `shouldBe` [HangUpCall bob]
    clientCall (applying (ringing ++ [CallEnded bob (at 3 9 0)]) sample) `shouldBe` clientCall (applying ringing sample)
    clientCall (applying (ringing ++ [CallEnded alice (at 3 9 0)]) sample) `shouldBe` Nothing

  it "marks incoming calls missed and cancels outgoing calls when busy elsewhere" $ do
    let ringing = [CallInvited alice (at 3 9 0) False]
        missed = applying (ringing ++ [CallElsewhere (at 3 9 0)]) sample
    commands ringing (CallElsewhere (at 3 9 0)) `shouldBe` [HangUpCall alice]
    (clientCall missed, messageCall (last (messagesOf alice missed))) `shouldBe` (Nothing, Just (CallRecord False Nothing True))
    clientCall (applying [StartCall alice (at 3 9 0) False, CallElsewhere (at 3 9 0)] sample) `shouldBe` Nothing

  it "resolves call glare when both sides call at once" $ do
    -- The local key is between Alice and Bob.
    let placed cid = [FriendOnline bob True, StartCall cid (at 3 9 0) False, CallGlared cid (at 3 9 0)]
        phase events = callPhase <$> clientCall (applying events sample)
        later n = addUTCTime n (at 3 9 0)
    commands (placed alice) (Tick (at 3 9 0)) `shouldBe` []
    phase (placed alice ++ [Tick (later 2), CallGlared alice (later 3)]) `shouldBe` Nothing
    commands (placed alice) (Tick (later 2)) `shouldBe` [CallFriend alice False]
    commands (placed bob) (Tick (later 2)) `shouldBe` []
    commands (placed bob) (CallInvited bob (at 3 9 0) False) `shouldBe` [AnswerFriend bob False]
    phase (placed bob ++ [CallInvited bob (at 3 9 0) False]) `shouldBe` Just (Talking (at 3 9 0))
    phase (placed bob ++ [Tick (later 8)]) `shouldBe` Nothing
    commands (placed alice) (CallInvited carol (at 3 9 0) False) `shouldBe` [HangUpCall carol]
    -- The incoming call arrived before the outgoing call.
    commands [StartCall alice (at 3 9 0) False] (CallInvited alice (at 3 9 0) True) `shouldBe` [AnswerFriend alice False]

  it "times out an unanswered outgoing call" $ do
    let calling = [StartCall alice (at 3 9 0) False]
    commands calling (Tick (at 3 9 0)) `shouldBe` []
    commands calling (Tick (at 3 9 1)) `shouldBe` [HangUpCall alice]
    clientCall (applying (calling ++ [Tick (at 3 9 1)]) sample) `shouldBe` Nothing
    commands (calling ++ [CallPeer alice (at 3 9 0) False]) (Tick (at 3 10 0)) `shouldBe` []

  it "records calls in the chat and counts missed calls as unread" $ do
    let entries events = [ (messageMine m, messageTime m, c) | m <- messagesOf alice (applying events sample), Just c <- [messageCall m] ]
        unread events = contactUnread <$> Map.lookup alice (clientContacts (applying events sample))
        talked = [StartCall alice (at 3 9 0) True, CallPeer alice (at 3 9 0) True, HangUp (at 3 9 2)]
        missed = [CallInvited alice (at 3 9 0) False, CallEnded alice (at 3 9 1)]
    entries talked `shouldBe` [(True, at 3 9 0, CallRecord True (Just 120) False)]
    -- Record the call entry early in case the app exits.
    entries (init talked) `shouldBe` [(True, at 3 9 0, CallRecord True Nothing False)]
    entries [CallInvited alice (at 3 9 0) False, HangUp (at 3 9 1)] `shouldBe` [(False, at 3 9 0, CallRecord False Nothing False)]
    entries missed `shouldBe` [(False, at 3 9 0, CallRecord False Nothing True)]
    unread missed `shouldBe` (succ <$> unread [])
    entries [CallInvited bob (at 3 9 0) False, CallInvited alice (at 3 9 1) True]
      `shouldBe` [(False, at 3 9 1, CallRecord True Nothing True)]

  it "keeps staged items in order until sent or removed" $ do
    let picked = [ Stage (FriendChat alice) (StagedFile "/sent/a.png" "a.png" 10 "a"), Stage (FriendChat alice) (StagedPlace 1 2)
                 , Stage (FriendChat alice) (StagedFile "/sent/b.txt" "b.txt" 20 "b"), SetDraft (FriendChat alice) "look" ]
    commands picked (Unstage (FriendChat alice) 0) `shouldBe` [ForgetFile "/sent/a.png"]
    let sent n = messageAt alice n (applying (picked ++ [Unstage (FriendChat alice) 0, Send (FriendChat alice) (at 3 9 0)]) sample)
    commands (picked ++ [Unstage (FriendChat alice) 0]) (Send (FriendChat alice) (at 3 9 0))
      `shouldBe` [ SendMessage alice (sent 3) Tox.MessageNormal "geo:1.000000,2.000000" 0
                 , SendFile alice (sent 4) "/sent/b.txt" "b.txt" 20 (Just "b"), SendMessage alice (sent 5) Tox.MessageNormal "look" 0 ]
    Map.lookup (FriendChat alice) (clientStaged (applying (picked ++ [Send (FriendChat alice) (at 3 9 0)]) sample)) `shouldBe` Nothing
    commands picked (DeleteContact alice False) `shouldContain` [ForgetFile "/sent/a.png", ForgetFile "/sent/b.txt"]

  it "forgets a file for a chat that was deleted in the meantime" $ do
    let picked = Stage (FriendChat alice) (StagedFile "/sent/a.png" "a.png" 10 "a")
    commands [DeleteContact alice False] picked `shouldBe` [ForgetFile "/sent/a.png"]
    clientStaged (applying [DeleteContact alice False, picked] sample) `shouldBe` Map.empty

  it "shares staged items with the whole group, and keeps them after a private message" $ do
    let chat = GroupChat team
        picked = inGroup ++ [ Stage chat (StagedFile "/sent/a.png" "a.png" 10 "a"), Stage chat (StagedPlace 1 2), SetDraft chat "look" ]
        later event = applying (picked ++ [event]) sample
        (everyone, dana') = (Send chat (at 3 9 1), SendPrivately team (memberKey dana) (at 3 9 1))
        entry n = entryAt team n (later everyone)
    commands picked everyone
      `shouldBe` [ ShareGroupFile team (entry 0) "/sent/a.png" "a.png", SendGroupMessage team (entry 1) Tox.MessageNormal "geo:1.000000,2.000000"
                 , SendGroupMessage team (entry 2) Tox.MessageNormal "look" ]
    drafted chat (later everyone) `shouldBe` False
    commands picked dana' `shouldBe` [SendPrivate team (entryAt team 0 (later dana')) (memberKey dana) Tox.MessageNormal "look"]
    length <$> Map.lookup chat (clientStaged (later dana')) `shouldBe` Just 2
    commands picked (DeleteGroup team) `shouldBe` [QuitGroup team, ForgetFile "/sent/a.png"]

  it "sends our avatar immediately and again on reconnect" $ do
    let picked = [SetAvatar "png"]
    commands [] (SetAvatar "png") `shouldBe` [SendAvatar alice (Just "png")]
    commands (picked ++ [FriendOnline alice False]) (FriendOnline alice True) `shouldSatisfy` elem (SendAvatar alice (Just "png"))
    commands picked RemoveAvatar `shouldBe` [SendAvatar alice Nothing]
    Map.size (clientAvatars (applying (picked ++ [RemoveAvatar]) sample)) `shouldBe` 0

  it "stores a friend avatar until the friend removes it" $ do
    let shown' = applying [FriendAvatar alice (Just "theirs")] sample
    (avatarPng shown' . contactAvatar =<< Map.lookup alice (clientContacts shown'))
      `shouldBe` Just "theirs"
    clientAvatars (applying [FriendAvatar alice (Just "theirs"), FriendAvatar alice Nothing] sample) `shouldBe` Map.empty

  it "doesn't show an avatar with too many pixels" $ do
    let sized side = "\x89PNG\r\n\x1a\n\0\0\0\rIHDR" <> side <> side
        avatar png = let client = applying [FriendAvatar alice (Just png)] sample
                     in avatarPng client . contactAvatar =<< Map.lookup alice (clientContacts client)
    avatar (sized "\0\0\1\0") `shouldBe` Just (sized "\0\0\1\0")
    avatar (sized "\0\1\0\0") `shouldBe` Nothing

  it "resets a friend status to online when they disconnect" $ do
    let status events = contactStatus <$> Map.lookup alice (clientContacts (applying events sample))
    status [FriendStatus alice Tox.Busy] `shouldBe` Just Tox.Busy
    status [FriendStatus alice Tox.Busy, FriendOnline alice False] `shouldBe` Just Tox.Online

  it "deletes a contact and optionally keeps the chat history" $ do
    let ContactId key = bob
        kept = applying [SetDraft (FriendChat bob) "hi", Send (FriendChat bob) (at 3 9 0), DeleteContact bob True] sample
    commands [] (DeleteContact bob False) `shouldBe` [Unfriend bob]
    Map.member bob (clientContacts kept) `shouldBe` False
    Map.member bob (clientFormer (applying [DeleteContact bob False] sample)) `shouldBe` False
    let again = applying [AddFriend (toxId key "DEADBEEF") "hi"] kept
    map messageText (messagesOf bob again) `shouldBe` ["hi"]
    Map.member bob (clientFormer again) `shouldBe` False

  it "ends an active call when deleting the contact" $ do
    let calling = [StartCall alice (at 3 9 0) False]
    commands calling (DeleteContact alice False) `shouldBe` [HangUpCall alice, Unfriend alice]
    clientCall (applying (calling ++ [DeleteContact alice False]) sample) `shouldBe` Nothing

  it "quotes each line when replying to a message" $ do
    let chat = FriendChat bob
        written = [SetDraft chat "two\nlines", Send chat (at 3 9 0)]
        answered = written ++ [ReplyTo chat (messageAt bob 0 (applying written sample)), SetDraft chat "ok"]
        sent = applying (answered ++ [Send chat (at 3 9 1)]) sample
    commands (answered ++ [FriendOnline bob True]) (Send chat (at 3 9 1)) `shouldBe` [SendMessage bob (messageAt bob 1 sent) Tox.MessageNormal "> two\n> lines\nok" 0]
    map messageText (messagesOf bob sent) `shouldBe` ["two\nlines", "> two\n> lines\nok"]
    Map.lookup bob (clientReplies sent) `shouldBe` Nothing

  it "sends an action after /me, without a quote" $ do
    let chat = FriendChat alice
        written = [ReplyTo chat (messageAt alice 0 sample), SetDraft chat "/me  waves\nand smiles "]
        sent = applying (written ++ [Send chat (at 3 9 1)]) sample
    commands written (Send chat (at 3 9 1)) `shouldBe` [SendMessage alice (messageAt alice 3 sent) Tox.MessageAction "waves\nand smiles" 0]
    messageKind (last (messagesOf alice sent)) `shouldBe` Tox.MessageAction
    [text | SendMessage _ _ Tox.MessageNormal text _ <- commands [SetDraft chat "/me "] (Send chat (at 3 9 1))] `shouldBe` ["/me"]

  it "replies only to public group messages and forwards group text" $ do
    let chat = GroupChat team
        said = inGroup ++ [ GroupReceived team (at 3 9 1) (memberKey dana) Tox.MessageNormal "hello" Nothing
                          , PrivateReceived team (at 3 9 2) (memberKey dana) Tox.MessageNormal "psst", MemberLeft team (at 3 9 2) (memberKey dana) Tox.ExitQuit ]
        hello = entryAt team 0 (applying said sample)
        psst = entryAt team 1 (applying said sample)
        went = entryAt team 2 (applying said sample)
        answered = said ++ [ReplyTo chat went, ReplyTo chat hello, SetDraft chat "hi"]
        sent = applying (answered ++ [Send chat (at 3 9 3)]) sample
    commands answered (Send chat (at 3 9 3)) `shouldBe` [SendGroupMessage team (entryAt team 3 sent) Tox.MessageNormal "> hello\nhi"]
    Map.lookup team (clientGroupReplies sent) `shouldBe` Nothing
    -- Disallow replies to private messages because group replies broadcast to
    -- everyone.
    mapM_ (\i -> replied (applying (said ++ [ReplyTo chat i]) sample) chat `shouldBe` Nothing) [went, psst]
    map fst (forwarding (applying said sample) chat [went, hello]) `shouldBe` ["hello"]

  it "forwards messages in chat order and sends once online" $ do
    let chosen = forwarding sample (FriendChat alice) [messageAt alice 2 sample, messageAt alice 0 sample]
        forwarded n = messageAt alice n (applying [Forward chosen alice (at 3 9 0)] sample)
    commands [] (Forward chosen alice (at 3 9 0))
      `shouldBe` [ SendMessage alice (forwarded 3) Tox.MessageNormal "Hi! Is this the Haskell client?" 0
                 , SendMessage alice (forwarded 4) Tox.MessageNormal "Looks good already." 0 ]
    commands [] (Forward chosen bob (at 3 9 0)) `shouldBe` []
    map messageText (messagesOf bob (applying [Forward chosen bob (at 3 9 0)] sample))
      `shouldBe` ["Hi! Is this the Haskell client?", "Looks good already."]

  it "accepts or rejects a friend request" $ do
    Map.member carol (clientRequests sample) `shouldBe` True
    let accepted = applying [AcceptRequest carol] sample
    Map.member carol (clientContacts accepted) `shouldBe` True
    Map.member carol (clientRequests accepted) `shouldBe` False
    commands [] (AcceptRequest carol) `shouldBe` [Befriend carol]
    let rejected = applying [RejectRequest carol] sample
    Map.member carol (clientContacts rejected) `shouldBe` False
    Map.member carol (clientRequests rejected) `shouldBe` False

  it "hides a rejected friend request while the message is unchanged" $ do
    let again message = Map.member carol (clientRequests (applying [RejectRequest carol, Requested carol message] sample))
    again "Hey, I'm Carol, come chat with me on Tox!" `shouldBe` False
    again "It's me again" `shouldBe` True

  it "adds a contact by Tox ID" $ do
    let key = Text.replicate 8 "0123ABCD"
        address = toxId key "DEADBEEF"
    Map.member (ContactId key) (clientContacts (applying [AddFriend address "hi"] sample)) `shouldBe` True
    commands [] (AddFriend address " hi ") `shouldBe` [RequestFriend address "hi"]

  it "resends a pending friend request after restart until the friend connects" $ do
    let key = Text.replicate 8 "0123ABCD"
        address = toxId key "DEADBEEF"
        added = [AddFriend address "hi"]
    commands added (Started "") `shouldSatisfy` elem (RequestFriend address "hi")
    commands (added ++ [FriendOnline (ContactId key) True]) (Started "") `shouldSatisfy` elem (Befriend (ContactId key))

  it "removes a contact when Tox rejects the friend request" $ do
    let address = toxId (Text.replicate 8 "0123ABCD") "DEADBEEF"
    clientContacts (applying [AddFriend address "hi", AddFailed address Nothing] sample) `shouldBe` clientContacts sample

  it "propagates away status to the profile and newly joined groups" $ do
    let away = (clientProfile sample) { profileAway = Tox.Away }
    commands [] (SetAway Tox.Away) `shouldBe` [SetProfile away]
    commands (SetAway Tox.Away : take 2 inGroup) (GroupConnected team (at 3 9 0)) `shouldBe` [SetGroupStatus team Tox.Away]

  it "sends the profile and friends to Tox on startup" $
    snd (update unseen (Started "") sample) `shouldBe` [SetProfile (clientProfile sample), Befriend alice, Befriend bob]
