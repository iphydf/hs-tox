{-# LANGUAGE OverloadedStrings #-}
module Tox.Client.ChangesSpec (spec) where

import qualified Data.ByteString    as BS
import qualified Data.Map.Strict    as Map
import           Data.Maybe         (isJust)
import           Test.Hspec
import qualified Tox.Client.Toxcore as Tox
import qualified Tox.Share.Info     as Info

import           Tox.Client
import           Tox.Client.Changes
import           Tox.Client.Sample
import           Tox.Client.Types
import           Tox.Client.Update

spec :: Spec
spec = do
  it "reports a new message and later updates by message ID" $ do
    let sent = applying [SetDraft (FriendChat alice) "hi", Send (FriendChat alice) (at 3 9 0)] sample
        i = messageAt alice 3 sent
        delivered = applying [Delivering alice i Sent] sent
    [m | MessageChanged _ m <- changes sample sent] `shouldBe` maybe [] (drop 3 . contactMessages) (Map.lookup alice (clientContacts sent))
    [(cid, messageId m) | MessageChanged cid m <- changes sent delivered] `shouldBe` [(alice, i)]
    changes delivered delivered `shouldBe` []

  it "ignores trimming to the newest page and loading older messages" $ do
    let small = unseen { viewingPage = 1 }
        trimmed = fst (update small (CloseChat (FriendChat alice)) sample)
        received = fst (update small (Received alice (at 3 9 0) Tox.MessageNormal "more") sample)
    changes sample trimmed `shouldBe` []
    -- Also check changes when an incoming message triggers trimming.
    [messageText m | MessageChanged _ m <- changes sample received] `shouldBe` ["more"]
    changes trimmed (applying [EarlierMessages alice (take 2 (maybe [] contactMessages (Map.lookup alice (clientContacts sample))))] trimmed)
      `shouldBe` []

  it "reports what happens to files that are older than the loaded messages" $ do
    let small = unseen { viewingPage = 1 }
        applied = foldl (\c e -> fst (update small e c))
        more = Received alice (at 3 9 1) Tox.MessageNormal "more"
        offered = applied sample [FileOffered alice (Receiving 1) (at 3 9 0) "cat.png" (2 * autoAccepted) "/received/cat.png" "id", more, more, more]
        accepted = [Download alice (messageId m) | m <- maybe [] loadedMessages (Map.lookup alice (clientContacts offered)), isJust (messageFile m)]
        ended = applied offered (accepted ++ [FileMoved alice (Receiving 1) 5, FileEnded alice (Receiving 1) True])
    concatMap (\e -> snd (update small e offered)) accepted `shouldBe` [AcceptFile alice (Receiving 1) "/received/cat.png"]
    [attachmentState <$> messageFile m | MessageChanged _ m <- changes offered ended] `shouldBe` [Just Complete]
    let inf = Info.Info "cat.png" 1000 1000 (BS.replicate 20 1)
        said n = GroupReceived team (at 3 9 n) "DA7A" Tox.MessageNormal "more" Nothing
        shared = applied sample
          [ Invited alice team NgcGroup "Team" "invite", AnswerInvite alice team (Just ""), GroupConnected team (at 3 9 0)
          , GroupFileShared team (at 3 9 1) "DA7A" 7 (Info.hash inf), GroupFileLearned team (Info.hash inf) inf, DownloadGroupFile team (Info.hash inf)
          , said 2, said 3, said 4 ]
        downloaded = applied shared [GroupFileMoved team (Info.hash inf) "/received/cat.png" 1000 0, GroupFileEnded team (Info.hash inf) True]
    [attachmentState <$> groupFileData f | EntryChanged _ _ (GroupEntry _ (SharedFile _ f _) _) <- changes shared downloaded] `shouldBe` [Just Complete]
