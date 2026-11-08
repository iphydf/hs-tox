{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Tests for linked devices.
module Tox.Client.DevicesSpec (spec) where

import           Control.Monad      (forM_)
import qualified Data.ByteString    as BS
import qualified Data.Map.Strict    as Map
import           Data.Maybe         (mapMaybe)
import qualified Data.Text          as Text
import           System.FilePath    ((</>))
import           Test.Hspec
import qualified Tox.Client.Toxcore as Tox

import           Tox.Client
import           Tox.Client.People
import           Tox.Client.Types
import           Tox.Client.Update

-- | Visible state of all chats.
data Shown = Shown
  { friends :: Map.Map ContactId (Maybe Text.Text, Text.Text, Tox.UserStatus, Bool, [(Bool, Text.Text, Tox.MessageType, Delivery)])
  , groups  :: Map.Map GroupId (Text.Text, GroupPhase, Text.Text, [(Text.Text, Text.Text)])
  } deriving (Eq, Show)

shown :: Person -> IO Shown
shown person = (\c -> Shown (friend <$> clientContacts c) (group <$> clientGroups c)) <$> client person
  where
    friend c = ( contactName c, contactStatusMessage c, contactStatus c, contactOnline c
               , [(messageMine m, messageText m, messageKind m, messageDelivery m) | m <- contactMessages c] )
    group g = (groupName g, groupPhase g, groupTopic g, concatMap (said . entryWhat) (groupEntries g))
    said = \case
      Said who _ text _ _    -> [(maybe "me" memberName who, text)]
      PrivateFrom who _ text -> [("privately " <> memberName who, text)]
      PrivateTo who _ text _ -> [("privately to " <> memberName who, text)]
      _                      -> []

chat :: Person -> Person -> IO [Message]
chat a b = contactOf b >>= \cid -> maybe [] contactMessages . Map.lookup cid . clientContacts <$> client a

-- | Send a message and wait for a second.
says :: People -> Person -> Person -> Text.Text -> IO ()
says people a b text = do
  cid <- contactOf b
  time <- now people
  does a [SetDraft (FriendChat cid) text, Send (FriendChat cid) time]
  pass people 1000

-- | Run a test with a linked device. The home already has a friend.
withDevice :: (People -> Person -> Person -> Person -> IO ()) -> IO ()
withDevice act = withPeople 2 $ \people -> \case
  [home, friend] -> do
    befriend people home friend
    says people home friend "before"
    tablet <- device people home
    agree people (shown tablet) (shown home)
    act people home tablet friend
  _ -> pure ()

spec :: Spec
spec = do
  it "shows the same chats on the home and the device, also after the device was offline" . withDevice $ \people home tablet friend -> do
    says people friend home "to the account"
    says people home friend "from the home"
    says people tablet friend "from the device"
    soon people $ (== ["before", "to the account", "from the home", "from the device"]) . map messageText <$> chat friend home
    agree people (shown tablet) (shown home)
    cut people home tablet True
    pass people 60000
    says people friend home "missed by the device"
    says people tablet friend "written offline"
    map messageText . drop 4 <$> chat friend home `shouldReturn` ["missed by the device"]
    cut people home tablet False
    soon people $ (== ["missed by the device", "written offline"]) . map messageText . drop 4 <$> chat friend home
    agree people (shown tablet) (shown home)

  it "counts all messages that the device missed" . withDevice $ \people home tablet friend -> do
    cut people home tablet True
    pass people 60000
    forM_ [1 .. 30 :: Int] $ says people friend home . Text.pack . show
    restart people tablet
    cut people home tablet False
    cid <- contactOf friend
    soon people $ (== Just 30) . fmap contactUnread . Map.lookup cid . clientContacts <$> client tablet

  it "sends actions from the device" . withDevice $ \people home tablet friend -> do
    says people tablet friend "/me waves"
    soon people $ (== [(Tox.MessageNormal, "before"), (Tox.MessageAction, "waves")]) . map (\m -> (messageKind m, messageText m)) <$> chat friend home

  it "sends files from the device, and opens files and avatars that the home has" . withDevice $ \people home tablet friend -> withFiles $ \dir -> do
    let sent = BS.pack (take 100000 (cycle [0 .. 250]))
        back = BS.pack (take 90000 (cycle [0 .. 252]))
        file from to path bytes = do
          BS.writeFile path bytes
          cid <- contactOf to
          time <- now people
          does from [Stage (FriendChat cid) (StagedFile path "a file.bin" (fromIntegral (BS.length bytes)) (BS.replicate 32 (fromIntegral (BS.length bytes)))), Send (FriendChat cid) time]
        saved a b = chat a b >>= mapM (BS.readFile . attachmentPath) . filter ((== Complete) . attachmentState) . mapMaybe messageFile
    file tablet friend (dir </> "sent") sent
    pass people 10000
    soon people $ (== [sent]) <$> saved friend home
    file friend home (dir </> "back") back
    soon people $ elem back <$> saved home friend
    soon people $ elem back <$> saved tablet friend
    -- Set the avatar on the device.
    does tablet [SetAvatar "a picture"]
    let avatar a b = (\c cid -> avatarPng c . (contactAvatar =<<) $ Map.lookup cid (clientContacts c)) <$> client a <*> contactOf b
    soon people $ (== Just "a picture") <$> avatar friend home
    does friend [SetAvatar "the friend"]
    soon people $ (== Just "the friend") <$> avatar tablet friend

  it "talks in the account's groups from the device" . withDevice $ \people home tablet friend -> do
    does tablet [Found PrivateGroup "the group"]
    soon people $ (== [InGroup]) . map groupPhase . Map.elems . clientGroups <$> client home
    agree people (shown tablet) (shown home)
    gid : _ <- Map.keys . clientGroups <$> client home
    guest <- contactOf friend
    from <- contactOf home
    does tablet [InviteFriend gid guest]
    soon people $ Map.member (from, gid) . clientInvites <$> client friend
    does friend [AnswerInvite from gid (Just "")]
    let group who = Map.lookup gid . clientGroups <$> client who
    soon people $ all ((== Just 1) . fmap (Map.size . groupMembers)) <$> mapM group [home, friend]
    pass people 20000
    let tells who text = do
          time <- now people
          does who [SetDraft (GroupChat gid) text, Send (GroupChat gid) time]
          pass people 1000
    tells friend "hello"
    tells tablet "from the device"
    tells home "from the home"
    does tablet [SetTopic gid "the topic"]
    agree people (map snd . concatMap (\(_, _, _, said) -> said) . Map.elems . groups <$> shown friend) (pure ["hello", "from the device", "from the home"])
    agree people (fmap groupTopic <$> group friend) (pure (Just "the topic"))
    agree people (shown tablet) (shown home)

  it "fetches a file again if the device was offline meanwhile" . withDevice $ \people home tablet friend -> withFiles $ \dir -> do
    let bytes = BS.pack (take 2000000 (cycle [0 .. 250]))
        states = mapM (\who -> map attachmentState . mapMaybe messageFile <$> chat who friend) [home, tablet]
    BS.writeFile (dir </> "large") bytes
    to <- contactOf home
    time <- now people
    does friend [Stage (FriendChat to) (StagedFile (dir </> "large") "large.bin" (fromIntegral (BS.length bytes)) (BS.replicate 32 5)), Send (FriendChat to) time]
    soon people $ ((== [[Complete]]) . take 1) <$> states
    pass people 200
    cut people home tablet True
    pass people 60000
    states `shouldReturn` [[Complete], [Waiting]]
    cut people home tablet False
    soon people $ (== [[Complete], [Complete]]) <$> states
    paths <- map attachmentPath . mapMaybe messageFile <$> chat tablet friend
    (map (== bytes) <$> mapM BS.readFile paths) `shouldReturn` [True]

  it "calls through the home, which passes the sound on" . withDevice $ \people home tablet friend -> do
    caller <- contactOf friend
    to <- contactOf home
    time <- now people
    does friend [StartCall to time False]
    soon people $ (== [Just Ringing, Just Ringing]) <$> mapM (fmap (fmap callPhase . clientCall) . client) [home, tablet]
    does tablet [AnswerCall time False]
    let talking c = case callPhase <$> clientCall c of
          Just (Talking _) -> True
          _                -> False
    soon people $ and <$> mapM (fmap talking . client) [home, tablet, friend]
    hears people friend to tablet to
    hears people tablet to friend to
    does tablet [HangUp time]
    soon people $ (== [Nothing, Nothing, Nothing]) <$> mapM (fmap (fmap callPhase . clientCall) . client) [home, tablet, friend]
    (caller /= to) `shouldBe` True
