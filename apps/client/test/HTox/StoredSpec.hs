{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Run random actions on clients with a database.
module HTox.StoredSpec (spec) where

import           Control.Monad        (forM_, when)
import qualified Data.ByteString      as BS
import           Data.IORef           (modifyIORef', newIORef, readIORef,
                                       writeIORef)
import qualified Data.Map.Strict      as Map
import           Data.Maybe           (isNothing, mapMaybe)
import qualified Data.Text            as Text
import           System.Environment   (lookupEnv)
import           System.FilePath      (takeFileName, (</>))
import           Test.Hspec
import           Test.QuickCheck

import           Tox.Client
import           Tox.Client.Agreement (run)
import           Tox.Client.People
import           Tox.Client.Sample    (sharesFile)
import           Tox.Client.Types
import           Tox.Client.Update

import           HTox.Model           (Model (..), chatPage)
import qualified HTox.Store           as Store

-- | Store a client in a database. Check that we load the same state again. Takes
-- how many messages of each chat stay in memory.
stored :: Int -> FilePath -> Linking -> IO Storage
stored page dir linking = do
  let path = dir </> "tox.db"
      nickname = Text.pack (takeFileName dir)
  new <- Store.open Nothing path
  pid <- case linking of
    Nothing -> Store.newProfile new Nothing (clientProfile initialClient) { profileNickname = nickname }
    Just (home, pairing, time) -> Store.newLinkedProfile new home pairing time
  opened <- newIORef new
  saved <- newIORef Nothing
  let store = (`Store.profileStore` pid) <$> readIORef opened
  pure Storage
    { storageIdentity = store >>= Store.identity
    , storageSaveIdentity = \identity -> store >>= (`Store.saveIdentity` identity)
    , storageLoad = do
        Store.open Nothing path >>= writeIORef opened
        loaded <- modelClient <$> (store >>= Store.loadPages page)
        -- Pages of linked devices count all events, not just messages.
        when (page == chatPage || isNothing (clientLinked loaded)) $
          readIORef saved >>= mapM_ (\c -> lost (released (stopped c)) loaded `shouldBe` [])
        pure loaded
    , storageSave = \old c -> do
        store >>= \s -> Store.save s old c
        readIORef opened >>= Store.flush
        writeIORef saved (Just c)
    , storageOlder = \chat i -> store >>= \s -> Store.older s chat i
    , storageRecalled = \event -> store >>= (`Store.recalled` event)
    , storageRead = \_ c -> do
        s <- store
        came <- newIORef ([], [])
        let event e = modifyIORef' came (\(es, cs) -> (es ++ [e], cs))
            command new' = modifyIORef' came (\(es, cs) -> (es, cs ++ [new']))
            asked = \case
              ReadSync cid r -> Just (Store.asking s cid r (command . SendSync cid))
              ReadPage g from n -> Just (Store.paging s g from n event)
              ReadThread g n -> Just (Store.paging s g Nothing n (event . asThreadRead))
              ReadAccount g -> Just (Store.folding s g event)
              ReadHistory gid k range -> Just (Store.recounting s gid k range command)
              FindGroupFile gid k fid -> Just (Store.finding s gid k fid command)
              _ -> Nothing
        case asked c of
          Nothing -> pure Nothing
          Just ask -> do
            ask
            readIORef opened >>= Store.readsWaiting
            Just <$> readIORef came
    }

-- | Compare the old state with the loaded state.
lost :: Client -> Client -> [(String, String, String)]
lost kept loaded = [ (what, a, b) | ((what, a), (_, b)) <- zip (parts kept) (parts loaded), a /= b ]
  where
    parts :: Client -> [(String, String)]
    parts c =
      [ ("profile", show (clientProfile c) { profileToxId = "" })
      , ("contacts", show (contact c <$> clientContacts c)), ("former", show (clientFormer c))
      , ("requests", show (clientRequests c)), ("declined", show (clientDeclined c))
      , ("drafts", show (clientDrafts c, clientGroupDrafts c, clientStaged c))
      , ("groups", show ((\g -> (groupName g, groupKind g, groupPhase g, groupTopic g, groupRelayBot g)) <$> clientGroups c))
      , ("group entries", show ((\g -> (groupAside g, groupEntries g, groupEarlier g, groupUnread g)) <$> clientGroups c))
      , ("group settings", show ((\g -> (groupMute g, groupMentions g, groupPictures g)) <$> clientGroups c))
      , ("saved groups", show (fmap BS.length . groupSaved <$> clientGroups c, groupSaved <$> clientGroups c)), ("invites", show (clientInvites c))
      , ("avatars", show (clientAvatars c)), ("settings", show (clientAccount c, clientDevice c)), ("ids", show (clientIds c))
      , ("linked", show (clientLinked c)), ("home", show (clientHome c)) ]
    -- Linked devices find received files after loading.
    contact c k = if isNothing (clientLinked c) then k else k { contactMessages = [ m { messageFile = Nothing } | m <- contactMessages k ] }

spec :: Spec
spec = do
  -- How many times the usual number of scripts to try.
  times <- runIO (maybe 1 read <$> lookupEnv "TOX_TEST_SCALE")
  -- With few messages in memory, the clients often load older ones.
  forM_ [3, chatPage] $ \page ->
    it ("keeps chats complete over restarts, whatever else happens, with " <> show page <> " messages of each in memory") . withMaxSuccess (5 * times) $
      run (stored page) page

  it "recalls everything that a group said while the app was stopped" . withPeopleOn (stored chatPage) chatPage 2 $ \people -> \case
    [a, b] -> do
      (gid, _) <- together people PrivateGroup a [b] >> groupOf a
      freeze people b True
      let texts = map (Text.pack . show) [1 .. 2 * chatPage + 50]
      forM_ texts $ \text -> tells people a text >> pass people 200
      soon people $ Map.null . groupMembers . snd <$> groupOf a
      freeze people b False
      let heard who = maybe [] (\g -> [text | Said _ _ text _ _ <- map entryWhat (groupEntries g)]) . Map.lookup gid . clientGroups <$> whole who
      agree people (heard b) (pure texts)
      restart people b
      heard b `shouldReturn` texts
    _ -> pure ()

  it "still has the files of a group once they're older than the loaded messages" . withPeopleOn (stored 3) 3 2 $ \people -> \case
    [a, b] -> withFiles $ \dir -> do
      gid <- together people PrivateGroup a [b]
      time <- now people
      let bytes = BS.pack (take 100000 (cycle [0 .. 250]))
          path = dir </> "shared.bin"
          files who = maybe [] (\g -> [f | SharedFile _ f _ <- map entryWhat (groupEntries g)]) . Map.lookup gid . clientGroups <$> whole who
      BS.writeFile path bytes
      freeze people b True
      does a (sharesFile gid time path "shared.bin" (fromIntegral (BS.length bytes)))
      forM_ ["1", "2", "3", "4", "5"] $ \text -> pass people 1000 >> tells people a text
      restart people a
      freeze people b False
      soon people $ (== [Just "shared.bin"]) . map groupFileName <$> files b
      scrollBack b
      files b >>= mapM_ (\f -> does b [DownloadGroupFile gid (groupFileId f)])
      forM_ ["6", "7", "8", "9"] $ \text -> tells people a text >> pass people 100
      soon people $ (== [Just Complete]) . map (fmap attachmentState . groupFileData) <$> files b
      [file] <- mapMaybe groupFileData <$> files b
      BS.readFile (attachmentPath file) `shouldReturn` bytes
    _ -> pure ()
