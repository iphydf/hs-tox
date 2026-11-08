{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Test friends, files, groups and calls with several clients.
module Tox.Client.NetworkSpec (spec) where

import           Control.Concurrent             (killThread, newEmptyMVar,
                                                 putMVar, takeMVar, threadDelay)
import           Control.Exception              (onException, throwIO)
import           Control.Monad                  (forM_, forever, when)
import qualified Crypto.Hash.SHA256             as SHA256
import qualified Data.ByteString                as BS
import           Data.IORef                     (atomicModifyIORef',
                                                 modifyIORef', newIORef,
                                                 readIORef)
import           Data.List                      (find, nub, sort)
import qualified Data.Map.Strict                as Map
import           Data.Maybe                     (mapMaybe)
import qualified Data.Set                       as Set
import qualified Data.Text                      as Text
import           Data.Time                      (addUTCTime)
import           System.Directory               (createDirectory, doesFileExist,
                                                 removeDirectory, removeFile)
import           System.FilePath                ((</>))
import           Test.Hspec
import qualified Tox.Application.Lanes          as Lanes
import qualified Tox.Client.Toxcore             as Tox
import           Tox.Client.Toxcore             (Engine (..), Machine (..),
                                                 Wires (..))
import           Tox.Client.Toxcore.C           (cToxcore)
import           Tox.Client.Toxcore.Hs          (hsToxcore)
import           Tox.Client.Toxcore.Lean        (leanToxcore)
import qualified Tox.Core.Time                  as Time
import           Tox.Network.Core.HostAddress   (HostAddress (..),
                                                 tupleToHostAddress)
import qualified Tox.Network.Core.NodeInfo      as NodeInfo
import           Tox.Network.Core.SocketAddress (SocketAddress (..))

import           Tox.Client
import qualified Tox.Client.Avatars             as Avatars
import qualified Tox.Client.Network             as Network
import           Tox.Client.Nodes               (Node (..))
import           Tox.Client.People
import           Tox.Client.Sample              (at, sharesFile)
import           Tox.Client.Types
import           Tox.Client.Update

withTwo :: (People -> Person -> Person -> IO ()) -> IO ()
withTwo act = withPeople 2 $ \people -> \case
  [a, b] -> act people a b
  _      -> pure ()

withThree :: (People -> Person -> Person -> Person -> IO ()) -> IO ()
withThree act = withPeople 3 $ \people -> \case
  [a, b, c] -> act people a b c
  _         -> pure ()

-- | Get the contact for another client.
known :: Person -> Person -> IO (Maybe Contact)
known a b = contactOf b >>= \cid -> Map.lookup cid . clientContacts <$> client a

-- | Get all messages in a chat.
chat :: Person -> Person -> IO [Message]
chat a b = maybe [] contactMessages <$> known a b

says :: Person -> Person -> Text.Text -> IO ()
says a b text = contactOf b >>= \cid -> does a [SetDraft (FriendChat cid) text, Send (FriendChat cid) (at 3 9 0)]

-- | Get all files in a chat.
files :: Person -> Person -> IO [Attachment]
files a b = mapMaybe messageFile <$> chat a b

sends :: Person -> Person -> FilePath -> BS.ByteString -> IO ()
sends a b path bytes = do
  BS.writeFile path bytes
  cid <- contactOf b
  does a [ Stage (FriendChat cid) (StagedFile path "a file.bin" (fromIntegral (BS.length bytes)) (BS.replicate 32 (fromIntegral (BS.length bytes))))
         , Send (FriendChat cid) (at 3 9 0) ]

-- | Get senders and texts of the group messages.
heard :: Person -> IO [(Text.Text, Text.Text)]
heard a = concatMap (what . entryWhat) . groupEntries . snd <$> groupOf a
  where
    what = \case
      Said who _ text _ _    -> [(maybe "me" memberName who, text)]
      PrivateFrom who _ text -> [("privately " <> memberName who, text)]
      PrivateTo who _ text _ -> [("privately to " <> memberName who, text)]
      _                      -> []

-- | Find a group member by name.
memberCalled :: Person -> Text.Text -> IO Text.Text
memberCalled a name = maybe (fail "no such member") (pure . memberKey) . find ((== name) . memberName) . Map.elems . groupMembers . snd =<< groupOf a

spec :: Spec
spec = do
  it "shows a friend's name, status and avatar, and each change of them" . withTwo $ \people a b -> do
    does b [SetAvatar "a picture"]
    befriend people a b
    let shown = fmap (\c -> (contactName c, contactStatusMessage c, contactStatus c)) <$> known a b
        avatar = (\c -> avatarPng c . (contactAvatar =<<)) <$> client a <*> known a b
    soon people $ (== Just (Just "person2", "Toxing on Haskell", Tox.Online)) <$> shown
    soon people $ (== Just "a picture") <$> avatar
    does b [ChangeProfile "Bob" "Away for lunch", SetAway Tox.Away, SetAvatar "another picture"]
    soon people $ (== Just (Just "Bob", "Away for lunch", Tox.Away)) <$> shown
    soon people $ (== Just "another picture") <$> avatar
    does b [RemoveAvatar]
    soon people $ (== Nothing) <$> avatar

  it "sends messages to a friend who was offline once and in order" . withTwo $ \people a b -> do
    befriend people a b
    cut people a b True
    soon people $ maybe False (not . contactOnline) <$> known a b
    let texts = ["first", Text.unwords (map (Text.pack . show) [1 .. 1000 :: Int]), "last"]
    mapM_ (says a b) texts
    map messageDelivery <$> chat a b `shouldReturn` [Pending, Pending, Pending]
    cut people a b False
    soon people $ all ((== Delivered) . messageDelivery) <$> chat a b
    -- Long messages are split into parts.
    received <- map messageText <$> chat b a
    (take 1 received, Text.concat (drop 1 (init received)), drop (length received - 1) received)
      `shouldBe` (["first"], texts !! 1, ["last"])

  it "continues a long message after the connection was lost" . withTwo $ \people a b -> do
    befriend people a b
    let long = Text.pack (concatMap show [1 .. 20000 :: Int])
    says a b long
    pass people 100
    cut people a b True
    -- About 80 parts.
    confirmed <- map messageParts <$> chat a b
    confirmed `shouldSatisfy` all (\n -> 0 < n && n < 75)
    soon people $ maybe False (not . contactOnline) <$> known a b
    cut people a b False
    soon people $ all ((== Delivered) . messageDelivery) <$> chat a b
    -- Tox sends parts again if receipts were lost.
    Text.concat . nub . map messageText <$> chat b a `shouldReturn` long

  it "ignores avatars with another size or hash than announced" . withTwo $ \people a b -> do
    befriend people a b
    evil <- toxOf b
    friend <- Tox.selfPublicKey <$> toxOf a
    let shown size hash bytes = do
          offered <- Tox.fileSend evil friend 1 size (Just hash) "avatar"
          pass people 1000
          forM_ offered $ \n -> Tox.fileSendChunk evil friend n 0 bytes
          pass people 1000
          (contactAvatar =<<) <$> known a b
    shown 4 (SHA256.hash "good") "evil" `shouldReturn` Nothing
    shown 5 (SHA256.hash "good") "good" `shouldReturn` Nothing
    shown (fromIntegral Avatars.maxSize + 1) (SHA256.hash "good") "good" `shouldReturn` Nothing
    shown 4 (SHA256.hash "good") "good" `shouldReturn` Just (SHA256.hash "good")

  it "sends files, and continues them after the friend was offline" . withTwo $ \people a b -> withFiles $ \dir -> do
    befriend people a b
    does b [SetAutoAccept 50000]
    let small = BS.pack (take 40000 (cycle [0 .. 250]))
        large = BS.pack (take 1000000 (cycle [0 .. 252]))
    sends a b (dir </> "small") small
    soon people $ all ((== Complete) . attachmentState) <$> files b a
    -- We need to accept larger files.
    sends a b (dir </> "large") large
    soon people $ (== [Complete, Waiting]) . map attachmentState <$> files b a
    asked <- last <$> chat b a
    from <- contactOf a
    does b [Download from (messageId asked)]
    -- Cut the connection at the first bytes. A fast transfer ends soon after.
    soon people $ any ((> 0) . attachmentDone) . drop 1 <$> files b a
    cut people a b True
    soon people $ (== [Complete, Interrupted]) . map attachmentState <$> files b a
    cut people a b False
    soon people $ (== [Complete, Complete]) . map attachmentState <$> files b a
    saved <- mapM (BS.readFile . attachmentPath) =<< files b a
    (saved == [small, large]) `shouldBe` True
    soon people $ (== [Complete, Complete]) . map attachmentState <$> files a b

  it "shows all members of a group the same names, roles, topic, settings and messages" . withThree $ \people a b c -> do
    let everyone = [a, b, c]
    gid <- together people PrivateGroup a [b, c]
    soon people $ (== [["person2", "person3"], ["person1", "person3"], ["person1", "person2"]])
      <$> mapM (fmap (sort . map memberName . Map.elems . groupMembers . snd) . groupOf) everyone
    forM_ [(a, "one"), (b, "two"), (c, "three")] $ \(who, text) -> tells people who text >> pass people 500
    mapM heard everyone `shouldReturn`
      [ [("me", "one"), ("person2", "two"), ("person3", "three")]
      , [("person1", "one"), ("me", "two"), ("person3", "three")]
      , [("person1", "one"), ("person2", "two"), ("me", "three")] ]
    -- Change the settings.
    Just settings <- groupSettings . snd <$> groupOf a
    let changed = settings { Tox.groupPassword = "pw", Tox.groupPeerLimit = 20, Tox.groupTopicLock = False, Tox.groupVoice = Tox.VoiceModerators }
    moderator <- memberCalled a "person2"
    does a [ChangeSettings gid changed, SetTopic gid "the topic", Moderate gid moderator MakeModerator]
    soon people $ all (\(_, g) -> groupSettings g == Just changed && groupTopic g == "the topic") <$> mapM groupOf everyone
    soon people $ (== [Just Tox.Founder, Just Tox.Moderator, Just Tox.User]) <$> mapM (fmap (groupSelfRole . snd) . groupOf) everyone
    -- Only moderators can send messages now.
    tells people c "ignored"
    tells people b "moderated"
    soon people $ ((== ("person2", "moderated")) . last) <$> heard c
    ((`notElem` [("person3", "ignored")]) . last <$> heard a) `shouldReturn` True
    kicked <- memberCalled b "person3"
    does b [Moderate gid kicked Kick]
    soon people $ (== [InGroup, InGroup, Kicked]) <$> mapM (fmap (groupPhase . snd) . groupOf) everyone
    soon people $ (== [1, 1]) <$> mapM (fmap (Map.size . groupMembers . snd) . groupOf) [a, b]

  it "sends private messages in a group to one member" . withThree $ \people a b c -> do
    let everyone = [a, b, c]
    gid <- together people PrivateGroup a [b, c]
    to <- memberCalled a "person2"
    time <- now people
    does a [SetDraft (GroupChat gid) "psst", SendPrivately gid to time]
    pass people 1000
    mapM heard everyone `shouldReturn` [[("privately to person2", "psst")], [("privately person1", "psst")], []]

  it "sends actions to a friend, a group and one of its members" . withThree $ \people a b c -> do
    gid <- together people PrivateGroup a [b, c]
    to <- memberCalled a "person2"
    time <- now people
    says a b "/me waves"
    tells people a "/me nods"
    does a [SetDraft (GroupChat gid) "/me whispers", SendPrivately gid to time]
    pass people 1000
    map (\m -> (messageKind m, messageText m)) <$> chat b a `shouldReturn` [(Tox.MessageAction, "waves")]
    entries <- map entryWhat . groupEntries . snd <$> groupOf b
    [(kind, text) | Said _ kind text _ _ <- entries] `shouldBe` [(Tox.MessageAction, "nods")]
    [(kind, text) | PrivateFrom _ kind text <- entries] `shouldBe` [(Tox.MessageAction, "whispers")]

  it "brings a member who was away or restarted back into its group, with what it missed" . withThree $ \people a b c -> do
    let everyone = [a, b, c]
    _ <- together people PrivateGroup a [b, c]
    pass people 20000
    tells people a "before"
    pass people 1000
    restart people b
    tells people a "missed"
    soon people $ (== [2, 2, 2]) <$> mapM (fmap (Map.size . groupMembers . snd) . groupOf) everyone
    soon people $ (== [("person1", "before"), ("person1", "missed")]) <$> heard b
    tells people b "back"
    soon people $ ((== ("person2", "back")) . last) <$> heard c
    heard c `shouldReturn` [("person1", "before"), ("person1", "missed"), ("person2", "back")]

  it "keeps a saved group that Tox can't read" . withTwo $ \people a _ -> do
    gid <- together people PrivateGroup a []
    does a [GroupSaved gid "from a newer version"]
    restart people a
    pass people 1000
    groupSaved . snd <$> groupOf a `shouldReturn` Just "from a newer version"

  forM_ [("hs-toxcore", hsToxcore), ("lean-toxcore", leanToxcore), ("c-toxcore", cToxcore)] $ \(name, engine) ->
    it ("lets a founder who's alone invite a friend after a restart, with " <> name) . withTwo $ \people a b -> do
      switch people engine
      restart people a
      befriend people a b
      gid <- together people PrivateGroup a []
      restart people a
      soon people $ (== (InGroup, Just Tox.Founder)) . (\(_, g) -> (groupPhase g, groupSelfRole g)) <$> groupOf a
      soon people $ sees a b
      (toA, toB) <- (,) <$> contactOf a <*> contactOf b
      does a [InviteFriend gid toB]
      soon people $ Map.member (toA, gid) . clientInvites <$> client b
      does b [AnswerInvite toA gid (Just "")]
      soon people $ (== [["person2"], ["person1"]]) <$> mapM (fmap (map memberName . Map.elems . groupMembers . snd) . groupOf) [a, b]
      tells people a "Welcome"
      soon people $ (== [("person1", "Welcome")]) <$> heard b
      tells people b "Thanks"
      soon people $ (== [("me", "Welcome"), ("person2", "Thanks")]) <$> heard a

  it "gives a member what was said while it was cut off, once and in order" . withThree $ \people a b c -> do
    let everyone = [a, b, c]
    _ <- together people PrivateGroup a [b, c]
    pass people 20000
    tells people a "before"
    pass people 1000
    forM_ [a, c] $ \other -> cut people b other True
    soon people $ (== [1, 0, 1]) <$> mapM (fmap (Map.size . groupMembers . snd) . groupOf) everyone
    tells people a "missed"
    pass people 1000
    tells people c "missed too"
    pass people 1000
    forM_ [a, c] $ \other -> cut people b other False
    soon people $ (== [2, 2, 2]) <$> mapM (fmap (Map.size . groupMembers . snd) . groupOf) everyone
    agree people (heard b) (pure [("person1", "before"), ("person1", "missed"), ("person3", "missed too")])

  forM_ [("hs-toxcore", hsToxcore), ("lean-toxcore", leanToxcore), ("c-toxcore", cToxcore)] $ \(name, engine) ->
    it ("gives a member what was said while its phone had stopped it, with " <> name) . withTwo $ \people a b -> do
      switch people engine
      mapM_ (restart people) [a, b]
      _ <- together people PrivateGroup a [b]
      pass people 20000
      freeze people b True
      let texts = map (Text.pack . show) [1 :: Int .. 50]
      forM_ texts $ \text -> tells people a text >> pass people 1000
      -- Toxcore drops unsent messages once the member is gone.
      soon people $ Map.null . groupMembers . snd <$> groupOf a
      freeze people b False
      agree people (heard b) (pure [("person1", text) | text <- texts])

  it "doesn't show a member's old messages again after it left the group and came back" . withTwo $ \people a b -> do
    gid <- together people PublicGroup a [b]
    tells people b "old"
    soon people $ (== [("person2", "old")]) <$> heard a
    does b [LeaveGroup gid, JoinPublic gid ""]
    soon people $ (== [1, 1]) <$> mapM (fmap (Map.size . groupMembers . snd) . groupOf) [a, b]
    -- Both ask each other for the history now.
    pass people 20000
    tells people b "new"
    soon people $ (== [("person2", "old"), ("person2", "new")]) <$> heard a
    heard b `shouldReturn` [("me", "old"), ("me", "new")]

  it "has the parts of a long message only once in all chats" . withThree $ \people a b c -> do
    _ <- together people PrivateGroup a [b, c]
    let long = Text.unwords (map (Text.pack . show) [1 .. 1000 :: Int])
        said = fmap (map snd) . heard
    tells people a long
    agree people (Text.concat <$> said b) (pure long)
    texts <- said b
    -- They get the history from the others.
    mapM_ (restart people) [a, b, c]
    soon people $ (== [2, 2, 2]) <$> mapM (fmap (Map.size . groupMembers . snd) . groupOf) [a, b, c]
    pass people 20000
    mapM said [a, b, c] `shouldReturn` [texts, texts, texts]

  it "sends what a member wrote before it was back in the group" . withThree $ \people a b c -> do
    _ <- together people PrivateGroup a [b, c]
    restart people b
    tells people b "too early"
    soon people $ (== [[("person2", "too early")], [("person2", "too early")]]) <$> mapM heard [a, c]

  it "shares files in a group" . withThree $ \people a b c -> withFiles $ \dir -> do
    let everyone = [a, b, c]
    gid <- together people PrivateGroup a [b, c]
    let bytes = BS.pack (take 300000 (cycle [0 .. 250]))
        path = dir </> "shared.bin"
        shared who = (\(_, g) -> [(groupFileName f, f) | SharedFile _ f _ <- map entryWhat (groupEntries g)]) <$> groupOf who
        have who = map (fmap attachmentState . groupFileData . snd) <$> shared who
    BS.writeFile path bytes
    time <- now people
    does a (sharesFile gid time path "shared.bin" (fromIntegral (BS.length bytes)))
    soon people $ (== [[Just "shared.bin"], [Just "shared.bin"], [Just "shared.bin"]]) <$> mapM (fmap (map fst) . shared) everyone
    forM_ [b, c] $ \who -> do
      [(_, f)] <- shared who
      does who [DownloadGroupFile gid (groupFileId f)]
    soon people $ (== [[Just Complete], [Just Complete], [Just Complete]]) <$> mapM have everyone
    saved <- mapM (fmap (concatMap (maybe [] (pure . attachmentPath) . groupFileData . snd)) . shared) [b, c]
    (map (== bytes) <$> mapM BS.readFile (concat saved)) `shouldReturn` [True, True]

  it "goes on with a file of a group that it couldn't save for a while" . withTwo $ \people a b -> withFiles $ \dir -> do
    gid <- together people PrivateGroup a [b]
    let bytes = BS.pack (take 300000 (cycle [0 .. 250]))
        path = dir </> "shared.bin"
        theirs = (\(_, g) -> [f | SharedFile _ f _ <- map entryWhat (groupEntries g)]) <$> groupOf b
        states = map (fmap attachmentState . groupFileData) <$> theirs
    BS.writeFile path bytes
    time <- now people
    does a (sharesFile gid time path "shared.bin" (fromIntegral (BS.length bytes)))
    soon people $ (== [Just Waiting]) <$> states
    downloads <- map (DownloadGroupFile gid . groupFileId) <$> theirs
    does b downloads
    [saved] <- mapMaybe (fmap attachmentPath . groupFileData) <$> theirs
    -- Replace the file with a folder. We can't write to it, like on a full disk.
    removeFile saved >> createDirectory saved
    soon people $ (== [Just Interrupted]) <$> states
    removeDirectory saved
    does b downloads
    soon people $ (== [Just Complete]) <$> states
    BS.readFile saved `shouldReturn` bytes

  it "joins a public group by its ID, with the right password only" . withTwo $ \people a b -> do
    gid <- together people PublicGroup a []
    Just settings <- groupSettings . snd <$> groupOf a
    does a [ChangeSettings gid settings { Tox.groupPassword = "pw" }]
    does b [JoinPublic gid "wrong"]
    soon people $ (== Refused Tox.JoinFailBadPassword) . groupPhase . snd <$> groupOf b
    does b [JoinPublic gid "pw"]
    soon people $ (== [["person2"], ["person1"]]) <$> mapM (fmap (map memberName . Map.elems . groupMembers . snd) . groupOf) [a, b]

  it "keeps the place of a member who missed a new password" . withThree $ \people a b c -> do
    let everyone = [a, b, c]
        members = mapM (fmap (Map.keysSet . groupMembers . snd) . groupOf)
    gid <- together people PrivateGroup a [b, c]
    present <- members everyone
    -- The founder doesn't tell the password to those that come back if there's a
    -- moderator.
    [key] <- Map.keys . Map.filter ((== "person2") . memberName) . groupMembers . snd <$> groupOf a
    does a [Moderate gid key MakeModerator]
    soon people $ (== Just Tox.Moderator) . groupSelfRole . snd <$> groupOf b
    forM_ [a, c] $ \other -> cut people b other True
    soon people $ (== [1, 1]) <$> mapM (fmap (Map.size . groupMembers . snd) . groupOf) [a, c]
    Just settings <- groupSettings . snd <$> groupOf a
    does a [ChangeSettings gid settings { Tox.groupPassword = "new" }]
    soon people $ (== Just "new") . fmap Tox.groupPassword . groupSettings . snd <$> groupOf c
    forM_ [a, c] $ \other -> cut people b other False
    restart people b
    soon people $ (== Refused Tox.JoinFailBadPassword) . groupPhase . snd <$> groupOf b
    does b [JoinPublic gid "wrong"]
    soon people $ (== Refused Tox.JoinFailBadPassword) . groupPhase . snd <$> groupOf b
    restart people b
    does b [JoinPublic gid "new"]
    soon people $ (== present) <$> members everyone
    soon people $ (== Just Tox.Moderator) . groupSelfRole . snd <$> groupOf b

  it "lets a friend in who first entered a wrong password" . withThree $ \people a b c -> do
    gid <- together people PrivateGroup a [c]
    Just settings <- groupSettings . snd <$> groupOf a
    does a [ChangeSettings gid settings { Tox.groupPassword = "pw" }]
    soon people $ (== Just "pw") . fmap Tox.groupPassword . groupSettings . snd <$> groupOf c
    toB <- contactOf b
    inviters <- mapM contactOf [a, c]
    forM_ [a, c] $ \who -> befriend people who b >> does who [InviteFriend gid toB]
    soon people $ (== [(who, gid) | who <- sort inviters]) . Map.keys . clientInvites <$> client b
    -- Tox already has the group. From the second invite, we only take the password.
    forM_ (zip inviters ["wrong", "wrong too"]) $ \(who, password) -> do
      does b [AnswerInvite who gid (Just password)]
      soon people $ (== Refused Tox.JoinFailBadPassword) . groupPhase . snd <$> groupOf b
    does b [JoinPublic gid "pw"]
    soon people $ (== [2, 2, 2]) <$> mapM (fmap (Map.size . groupMembers . snd) . groupOf) [a, b, c]

  -- c-toxcore doesn't save a group that hasn't connected yet.
  forM_ [("hs-toxcore", hsToxcore, hsToxcore), ("lean-toxcore", leanToxcore, leanToxcore), ("c-toxcore", hsToxcore, cToxcore)] $ \(name, joins, returns) ->
    it ("joins a group after a restart if it hadn't connected before, with " <> name) . withTwo $ \people a b -> do
      switch people joins
      restart people b
      befriend people a b
      (toA, toB) <- (,) <$> contactOf a <*> contactOf b
      does a [Found PrivateGroup "the group"]
      (gid, _) <- groupOf a
      does a [InviteFriend gid toB]
      soon people $ Map.member (toA, gid) . clientInvites <$> client b
      does b [AnswerInvite toA gid (Just "")]
      switch people returns
      restart people b
      groupPhase . snd <$> groupOf b `shouldReturn` Joining
      soon people $ (== [["person2"], ["person1"]]) <$> mapM (fmap (map memberName . Map.elems . groupMembers . snd) . groupOf) [a, b]

  it "lets a friend in who answers an invite after a restart" . withTwo $ \people a b -> do
    befriend people a b
    (toA, toB) <- (,) <$> contactOf a <*> contactOf b
    does a [Found PrivateGroup "the group"]
    (gid, _) <- groupOf a
    does a [InviteFriend gid toB]
    soon people $ Map.member (toA, gid) . clientInvites <$> client b
    restart people a
    does b [AnswerInvite toA gid (Just "")]
    soon people $ (== [["person2"], ["person1"]]) <$> mapM (fmap (map memberName . Map.elems . groupMembers . snd) . groupOf) [a, b]

  it "talks in a conference, also after a restart" . withThree $ \people a b c -> do
    let everyone = [a, b, c]
    _ <- together people NewConference a [b, c]
    (map (groupName . snd) <$> mapM groupOf everyone) `shouldReturn` ["the group", "the group", "the group"]
    tells people a "hello"
    soon people $ (== [("person1", "hello")]) <$> heard c
    restart people b
    tells people b "too early"
    soon people $ (== [2, 2, 2]) <$> mapM (fmap (Map.size . groupMembers . snd) . groupOf) everyone
    soon people $ (== [("me", "hello"), ("person2", "too early")]) <$> heard a
    tells people c "all here"
    soon people $ ((== ("person3", "all here")) . last) <$> heard b

  it "calls a friend, with sound and pictures, until one hangs up" . withTwo $ \people a b -> do
    befriend people a b
    (toA, toB) <- (,) <$> contactOf a <*> contactOf b
    time <- now people
    does a [StartCall toB time True]
    soon people $ (== Just Ringing) . fmap callPhase . clientCall <$> client b
    does b [AnswerCall time True]
    let talking = maybe False (\call -> case callPhase call of Talking _ -> True; _ -> False) . clientCall
    soon people $ all talking <$> mapM client [a, b]
    hears people a toB b toA
    hears people b toA a toB
    watches people a toB b toA
    does b [HangUp time]
    soon people $ (== [Nothing, Nothing]) <$> mapM (fmap (fmap callPhase . clientCall) . client) [a, b]

  it "asks a friend again who deleted us, and forgets a contact whose Tox ID is wrong" . withTwo $ \people a b -> do
    befriend people a b
    (toA, toB) <- (,) <$> contactOf a <*> contactOf b
    does b [DeleteContact toA False]
    soon people $ maybe False (not . contactOnline) <$> known a b
    address <- profileToxId . clientProfile <$> client b
    does a [AddFriend address "Again"]
    soon people $ (== Just "Again") . Map.lookup toA . clientRequests <$> client b
    does b [AcceptRequest toA]
    soon people $ maybe False contactOnline <$> known a b
    does a [AddFriend (Text.replicate 38 "AB") "Nobody has this ID"]
    Map.keys . clientContacts <$> client a `shouldReturn` [toB]

  it "stops a file when either side cancels it, or when the sender can't read it" . withTwo $ \people a b -> withFiles $ \dir -> do
    befriend people a b
    (toA, toB) <- (,) <$> contactOf a <*> contactOf b
    does b [SetAutoAccept 0]
    let bytes = BS.replicate 400000 1
        states = mapM (fmap (map attachmentState)) [files a b, files b a]
        latest who with = messageId . last <$> chat who with
        begin = do
          sends a b (dir </> "file") bytes
          count <- length <$> files a b
          soon people $ (== count) . length <$> files b a
    begin
    latest b a >>= \i -> does b [Cancel toA i]
    soon people $ (== [[Cancelled], [Cancelled]]) <$> states
    begin
    latest b a >>= \i -> does b [Download toA i]
    soon people $ (> 100000) . attachmentDone . last <$> files b a
    latest a b >>= \i -> does a [Cancel toB i]
    soon people $ (== [[Cancelled, Cancelled], [Cancelled, Cancelled]]) <$> states
    partial <- attachmentPath . last <$> files b a
    doesFileExist partial `shouldReturn` False
    begin
    removeFile (dir </> "file")
    latest b a >>= \i -> does b [Download toA i]
    soon people $ (== [replicate 3 Cancelled, replicate 3 Cancelled]) <$> states

  it "shows when a friend types, and a member's new name and status in groups" . withTwo $ \people a b -> do
    _ <- together people PrivateGroup a [b]
    (toA, toB) <- (,) <$> contactOf a <*> contactOf b
    time <- now people
    does b [Typing toA time]
    soon people $ Set.member toB . clientTyping <$> client a
    does b [Tick (addUTCTime 10 time)]
    soon people $ Set.notMember toB . clientTyping <$> client a
    does b [ChangeProfile "Bob" "", SetAway Tox.Busy]
    soon people $ (\(_, g) -> (map memberName (Map.elems (groupMembers g)), Map.elems (groupStatuses g)) == (["Bob"], [Tox.Busy])) <$> groupOf a

  it "only uses nodes with an address when there's a proxy, and the user's own nodes always" $ do
    let node host = Node host 33445 (Just 33445) (BS.replicate 32 7) True
        listed = map node (["10.0.0." <> show n | n <- [1 .. 20 :: Int]] ++ ["localhost", "10.0.0.256", "10.0.0", "10.0.0.x"])
        own = "127.0.0.2 33445 " <> Text.replicate 32 "AB" <> "\nlocalhost 33445 " <> Text.replicate 32 "CD"
    used <- bootstrapped (clientDevice initialClient) { settingNodes = own, settingProxy = Just (Tox.Proxy Tox.Socks5Proxy "localhost" 9050) } listed
    (take 1 used, length used) `shouldBe` (["127.0.0.2"], 9)
    all (`elem` ("127.0.0.2" : take 20 (map nodeHost listed))) used `shouldBe` True
    -- Resolve names without a proxy.
    direct <- bootstrapped (clientDevice initialClient) { settingNodes = own } [node "localhost"]
    direct `shouldContain` ["127.0.0.1"]

  it "keeps a background job going after an error, until Tox stops" . withPeople 1 $ \_ -> \case
    [a] -> do
      net <- network a
      left <- newIORef [throwIO (userError "a full disk"), pure (), throwIO Tox.ToxStopped, fail "went on after Tox stopped"]
      ended <- newEmptyMVar
      _ <- Network.looping net "Job" $ do
        next <- atomicModifyIORef' left (\l -> (drop 1 l, take 1 l))
        when (length next == 1) (sequence_ next) `onException` putMVar ended ()
      mapM_ (const (takeMVar ended)) [1, 2 :: Int]
      threadDelay 20000
      length <$> readIORef left `shouldReturn` 1
    _ -> pure ()

-- | Get the hosts we use to bootstrap.
bootstrapped :: DeviceSettings -> [Node] -> IO [String]
bootstrapped settings nodes = withFiles $ \dir -> do
  used <- newIORef []
  lanes <- Lanes.newLanes
  let offline = hsToxcore { engineStart = \options saved -> maybe (fail "no machine") (\start -> fmap alone <$> start options saved silence) (engineMachine hsToxcore) }
      alone machine = (machineTox machine)
        { Tox.nextEvent = forever (threadDelay maxBound)
        , Tox.selfConnectionStatus = pure Tox.NotConnected
        , Tox.addTcpRelay = \_ -> pure ()
        , Tox.bootstrap = \n -> modifyIORef' used (host (NodeInfo.address n) :) }
      host (SocketAddress h _) = read (show h)
      silence = Wires (pure (Time.fromSeconds 1000)) (SocketAddress (IPv4 (tupleToHostAddress (198, 18, 0, 1))) 33445)
        (\_ _ -> pure ()) (\_ -> pure 0) (\_ _ -> pure ()) (\_ -> pure ())
  net <- Network.start (const (pure ())) lanes Network.systemClock offline Nothing settings [] (dir </> "received") nodes >>= either (fail . show) pure
  threads <- Network.run net (const (pure ()))
  threadDelay 300000
  mapM_ killThread threads
  reverse <$> readIORef used
