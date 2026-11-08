{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Run random actions on a home, a linked device and 2 friends. All chats must
-- be complete in the end.
module Tox.Client.Agreement
  ( Script (..)
  , Step (..)
  , Who (..)
  , run
  ) where

import           Control.Monad      (forM, forM_, when)
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString    as BS
import           Data.IORef         (modifyIORef', newIORef, readIORef)
import           Data.List          (nub, sort)
import qualified Data.Map.Strict    as Map
import           Data.Maybe         (fromMaybe)
import qualified Data.Text          as Text
import qualified Data.Text.Encoding as Text
import           Data.Time          (UTCTime, addUTCTime)
import           System.Directory   (doesFileExist)
import           System.FilePath    ((</>))
import           Test.Hspec         (shouldBe)
import           Test.QuickCheck
import qualified Tox.Client.Toxcore as Tox

import           Tox.Client
import           Tox.Client.People
import           Tox.Client.Sample  (unseen)
import           Tox.Client.Types
import           Tox.Client.Update

data Who = Home | Device | Bob | Carol
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

data Step
  = Says Who Who
    -- ^ Send a message.
  | Sends Who Who
    -- ^ Send a file.
  | SaysInGroup Who
  | SetsTopic Who
    -- ^ Only the home and the linked device can do this.
  | Renames Who
  | Sets Who Int
    -- ^ Run one of the 'settings' events.
  | Cut Who Who Bool
  | Stops Who Bool
    -- ^ Stop running a client, or run it again. It does nothing in between.
  | Restarts Who
  | Waits Int
    -- ^ Time in seconds.
  deriving (Eq, Show, Read)

newtype Script = Script [Step]
  deriving (Eq, Show, Read)

instance Arbitrary Script where
  arbitrary = Script <$> (choose (1, 16) >>= (`vectorOf` step))
    where
      step = frequency
        [ (6, uncurry Says <$> pair)
        , (3, uncurry Sends <$> pair)
        , (9, SaysInGroup <$> arbitraryBoundedEnum)
        , (1, SetsTopic <$> elements [Home, Device])
        , (1, Renames <$> arbitraryBoundedEnum)
        , (2, Sets <$> arbitraryBoundedEnum <*> choose (0, 30))
        , (3, Cut Home <$> elements [Device, Bob, Carol] <*> arbitrary)
        , (1, Cut Bob Carol <$> arbitrary)
        , (3, Stops <$> arbitraryBoundedEnum <*> arbitrary)
        , (2, Restarts <$> arbitraryBoundedEnum)
        , (4, Waits <$> frequency [(3, choose (1, 10)), (1, choose (30, 90))]) ]
      pair = elements [(Home, Bob), (Device, Bob), (Bob, Home), (Home, Carol), (Device, Carol), (Carol, Home)]
  shrink (Script steps) = Script <$> shrinkList (\case Waits n -> Waits <$> filter (> 0) (shrink n); _ -> []) steps

-- | Get all messages in a chat. For files, check the state and the content if we
-- should have them all.
chat :: Bool -> Person -> Person -> IO [(Bool, Text.Text)]
chat fetched a b = do
  cid <- contactOf b
  maybe [] contactMessages . Map.lookup cid . clientContacts <$> whole a >>= mapM (\m -> (,) (messageMine m) <$> case messageFile m of
    Nothing -> pure (messageText m)
    Just file
      | not fetched -> pure (messageText m)
      | attachmentState file == Complete -> doesFileExist (attachmentPath file) >>= \case
          False -> pure (messageText m <> " is gone: " <> Text.pack (show (attachmentPath file)))
          True  -> (\bytes -> if bytes == content (messageText m) then messageText m else "broken") <$> BS.readFile (attachmentPath file)
      | otherwise                        -> pure (messageText m <> " " <> Text.pack (show (attachmentState file))))

-- | Get all events that change stored settings.
settings :: ContactId -> GroupId -> UTCTime -> [Event]
settings cid gid time =
  [ NicknameFriend cid "nickname", MuteChat cid Nothing, MuteChat cid (Just (addUTCTime 3600 time)), UnmuteChat cid, SendPictures cid (Just "png")
  , ToggleHideAfterZero cid, MuteGroup gid Nothing, UnmuteGroup gid, ToggleMentions gid, SendGroupPictures gid (Just "jpeg")
  , SetDraft (FriendChat cid) "draft", SetDraft (GroupChat gid) "draft", MarkRead (FriendChat cid), MarkRead (GroupChat gid)
  , SetTypingIndicators False, SetAway Tox.Busy, SetAvatar "avatar", RemoveAvatar ]

-- | Generate the content of a file.
content :: Text.Text -> BS.ByteString
content name = BS.concat (replicate 20000 (Text.encodeUtf8 name))

-- | Get all group messages.
talk :: Person -> IO [Text.Text]
talk a = concatMap (\e -> [text | Said _ _ text _ _ <- [entryWhat e]]) . concatMap groupEntries . Map.elems . clientGroups <$> whole a

-- | Remove duplicates. Tox sends a message again if the receipt was lost.
distinct :: Eq a => [a] -> [a]
distinct = nub

-- | Run all actions and compare the chats. Takes how many messages of each chat
-- stay in memory.
run :: (FilePath -> Linking -> IO Storage) -> Int -> Script -> IO ()
run storage page (Script steps) = withFiles $ \dir -> withPeopleOn storage page 3 $ \people owners -> do
  home : friends@[bob, carol] <- pure owners
  befriend people bob carol
  gid <- together people PrivateGroup home friends
  tablet <- device people home
  let everyone = home : tablet : friends
      person who = everyone !! fromEnum who
  soon people $ Map.member gid . clientGroups <$> client (person Device)
  pass people 20000
  sent <- newIORef []
  asleep <- newIORef []
  let actors = \case
        Says who _      -> [who]
        Sends who _     -> [who]
        SaysInGroup who -> [who]
        SetsTopic who   -> [who]
        Renames who     -> [who]
        Sets who _      -> [who]
        Restarts who    -> [who]
        _               -> []
  forM_ (zip [1 :: Int ..] steps) $ \(n, step) -> not . any (`elem` actors step) <$> readIORef asleep >>= \awake -> when awake $ do
    time <- now people
    let text = Text.pack (show n)
        say who chatted = does (person who) [SetDraft chatted text, Send chatted time]
    case step of
      Says who to -> do
        contactOf (person to) >>= say who . FriendChat
        modifyIORef' sent ((Left (who, to), text) :)
      Sends who to -> do
        let name = text <> ".bin"
            path = dir </> Text.unpack name
        BS.writeFile path (content name)
        cid <- contactOf (person to)
        does (person who) [SetDraft (FriendChat cid) "", Stage (FriendChat cid) (StagedFile path name (fromIntegral (BS.length (content name))) (SHA256.hash (content name))), Send (FriendChat cid) time]
        modifyIORef' sent ((Left (who, to), name) :)
      SaysInGroup who -> do
        say who (GroupChat gid)
        modifyIORef' sent ((Right who, text) :)
      SetsTopic who -> does (person who) [SetTopic gid text]
      Renames who -> does (person who) [ChangeProfile ("name " <> text) ("status " <> text)]
      Sets who which -> do
        cid <- contactOf (if who == Bob then home else bob)
        let events = settings cid gid time
        does (person who) [events !! (which `mod` length events)]
      Cut a b gone -> cut people (person a) (person b) gone
      Stops who frozen -> do
        freeze people (person who) frozen
        modifyIORef' asleep (if frozen then (who :) else filter (/= who))
      Restarts who -> restart people (person who)
      Waits seconds -> pass people (seconds * 1000)
    pass people 100
  forM_ everyone $ \who -> freeze people who False
  forM_ [(a, b) | a <- everyone, b <- everyone] $ \(a, b) -> cut people a b False
  said <- reverse <$> readIORef sent
  let -- A linked device only fetches files in the loaded page.
      files who = who /= Device || page >= viewingPage unseen
      between friend = [ (who /= friend, text) | (Left (who, to), text) <- said, friend `elem` [who, to] ]
      inGroup = [ text | (Right _, text) <- said ]
      complete = do
        chats <- forM [Bob, Carol] $ \friend -> do
          ours <- mapM (\who -> chat (files who) (person who) (person friend)) [Home, Device]
          theirs <- map (\(mine, text) -> (not mine, text)) <$> chat True (person friend) home
          pure (map (sort . distinct) (theirs : ours))
        groups <- mapM (fmap sort . talk) everyone
        pure (chats, groups)
  agree people complete (pure ([ replicate 3 (sort (between friend)) | friend <- [Bob, Carol] ], map (const (sort inGroup)) everyone))
  -- Compare names, status messages and topics.
  let named = (\c -> (profileNickname c, profileStatus c)) . clientProfile
      shows' who whom = contactOf (person whom) >>= \cid -> fmap (\k -> (fromMaybe "" (contactName k), contactStatusMessage k)) . Map.lookup cid . clientContacts <$> client (person who)
  agree people (named <$> client (person Device)) (named <$> client home)
  forM_ [(Bob, Home), (Carol, Home), (Home, Bob), (Home, Carol), (Device, Bob), (Device, Carol), (Bob, Carol), (Carol, Bob)] $ \(who, whom) ->
    agree people (shows' who whom) (Just . named <$> client (person whom))
  agree people (mapM (fmap (fmap groupTopic . Map.lookup gid . clientGroups) . client) everyone) (replicate 4 . fmap groupTopic . Map.lookup gid . clientGroups <$> client home)
  -- Check the order of incoming messages.
  forM_ [Bob, Carol] $ \friend -> forM_ [Home, Device] $ \who -> do
    got <- distinct <$> chat (files who) (person who) (person friend)
    [ text | (False, text) <- got ] `shouldBe` [ text | (False, text) <- between friend ]
