{-# LANGUAGE OverloadedStrings #-}
module HTox.ExtensionSpec (spec) where

import qualified Data.ByteString     as BS
import qualified Data.Map.Strict     as Map
import qualified Data.Set            as Set
import qualified Data.Text           as Text
import           Hatter.Notification (Notification (..))
import           Test.Hspec
import           Tox.Client          (initialClient, unreadMessages)
import qualified Tox.Client.Linked   as Linked
import           Tox.Client.Synced   (hexOf)
import qualified Tox.Client.Update   as Client
import qualified Tox.Sync.Account    as Sync
import qualified Tox.Sync.Frame      as Frame
import qualified Tox.Sync.Id         as Sync
import qualified Tox.Sync.Protocol   as Sync
import qualified Tox.Sync.Store      as Sync

import           HTox.Extension
import           HTox.Model
import           HTox.Notices
import           HTox.Sample
import           HTox.WebPush        (Keys (..))

account, phone, tablet, alicesKey :: Sync.PublicKey
account = Sync.PublicKey (BS.replicate 32 0xaa)
phone = Sync.PublicKey (BS.replicate 32 0x01)
tablet = Sync.PublicKey (BS.replicate 32 0x02)
alicesKey = Sync.PublicKey (BS.concat (replicate 8 "\x3b\x8e\xea\x1f"))

home :: ContactId
home = ContactId (Text.replicate 32 "AA")

-- | A linked profile with a chat with Alice. It hasn't heard from its home yet.
away :: Model
away = initial { modelClient = initialClient
  { clientLinked = Just (Linked.newLinked (Text.replicate 32 "AA" <> "000000000000") Nothing (at 3 9 0) phone Sync.emptyStore) } }

-- | The same profile once the home has sent everything.
caughtUp :: Model
caughtUp = withAlice (\c -> c { contactUnread = 0 }) . with (\c -> c
  { clientContacts = Map.filterWithKey (\cid _ -> cid == alice) (clientContacts (modelClient sample))
  , clientProfile = (clientProfile c) { profileNickname = "Work" } }) $
  applying session away

-- | The events of a session in which the home has nothing new.
session :: [Event]
session = [ ClientEvent (Client.SyncReceived home (at 3 9 0) packet)
          | message <- [Sync.hello, Sync.Summary []], packet <- Frame.frames (Sync.encodeMessage message) ]

with :: (Client -> Client) -> Model -> Model
with f model = model { modelClient = f (modelClient model) }

withAlice :: (Contact -> Contact) -> Model -> Model
withAlice f = with (\c -> c { clientContacts = Map.adjust f alice (clientContacts c) })

withDevices :: [Sync.PublicKey] -> Model -> Model
withDevices devices = with $ \c -> c { clientLinked = changed <$> clientLinked c }
  where changed l = l { Linked.linkedAccount = (Linked.linkedAccount l) { Sync.accountDevices = Map.fromList [ (pk, "") | pk <- devices ] } }

prefix :: Text.Text
prefix = Text.replicate 32 "aa" <> "/"

hexGraph :: Sync.GraphId -> Text.Text
hexGraph (Sync.GraphId g) = Text.toLower (hexOf g)

spec :: Spec
spec = do
  it "makes new keys after a day" $ do
    let known = Set.fromList [phone]
    renewal (at 4 8 59) (at 3 9 0) known known `shouldBe` Keep known
    renewal (at 4 9 1) (at 3 9 0) known known `shouldBe` Renew

  it "doesn't use keys again that a removed device knows" $ do
    let both = Set.fromList [phone, tablet]
    -- The home sends the keys to new devices.
    renewal (at 3 9 1) (at 3 9 0) (Set.fromList [phone]) both `shouldBe` Keep both
    renewal (at 3 9 1) (at 3 9 0) both (Set.fromList [phone]) `shouldBe` Replace

  it "removes expired keys and everything from other accounts" $ do
    let keys = Keys (BS.replicate 32 1) (BS.replicate 65 4) (BS.replicate 16 2)
        old = fst (expiringKey account (at 3 9 0) keys)
        other = Text.replicate 32 "bb" <> "/unread"
        names = [fst (currentKey account keys), old, prefix <> "unread", other]
    outdated (at 4 8 59) [account] names `shouldBe` [other]
    outdated (at 4 9 1) [account] names `shouldBe` [old, other]

  it "only catches up once each time hTox is opened" $ do
    let stays event = upToDate (fst (update (ClientEvent event) caughtUp))
    map upToDate [away, caughtUp] `shouldBe` [False, True]
    -- iOS hides pushes now. We need to notify the user about new messages.
    stays (Client.FriendOnline home False) `shouldBe` True
    stays Client.Returned `shouldBe` False

  it "doesn't alert the user twice about messages from before hTox was opened" $ do
    let told = notices (at 3 9 0) False (ProfileId 1) . modelClient
        changes known = renotified known (told caughtUp) (told (withAlice (\c -> c { contactUnread = 1 }) caughtUp))
    [notificationTitle n | Show n <- changes False] `shouldBe` ["Alice"]
    [notificationTitle n | Update n <- changes True] `shouldBe` ["Alice"]

  it "waits until a profile has caught up" $ do
    steps (at 3 9 0) away (withAlice (\c -> c { contactUnread = 3 }) away) `shouldBe` []
    steps (at 3 9 0) away caughtUp `shouldContain` [HidePushes account]

  it "hides pushes again after it couldn't reach the home" $ do
    let online = ClientEvent . Client.FriendOnline home
        synced = applying session away
        lost = applying [online False] synced
    steps (at 3 9 0) synced lost `shouldBe` []
    steps (at 3 9 0) lost (applying (online True : session) lost) `shouldBe` [HidePushes account]

  it "shares nicknames and the number of unread messages" $ do
    let named = withAlice (\c -> c { contactNickname = "Ali", contactUnread = 3 }) caughtUp
    concat [ values | Share _ values <- steps (at 3 9 0) away named ] `shouldBe`
      [ (prefix <> "profile", "Work")
      , (prefix <> "name/" <> hexGraph (Sync.friendGraph account alicesKey), "Ali")
      , (prefix <> "unread", "3") ]

  it "only shares what changed" $ do
    let both = withDevices [phone, tablet] caughtUp
        changes = steps (at 3 9 0) both
    changes both `shouldBe` []
    changes (withAlice (\c -> c { contactUnread = 1 }) both) `shouldBe` [Share (prefix <> "unread") [(prefix <> "unread", "1")], Count 1]
    changes (withDevices [phone] both) `shouldBe` [CheckKeys account (Set.fromList [phone])]

  it "doesn't count muted chats" $ do
    let unread f = unreadMessages (at 3 9 0) (modelClient (withAlice (\c -> f c { contactUnread = 1 }) caughtUp))
    (unread id, unread (\c -> c { contactMute = Just MutedAlways })) `shouldBe` (1, 0)

  it "finds the chat of a push" $ do
    let chat = Sync.friendGraph account alicesKey
        screen graph = screenFor graph (modelClient caughtUp)
    openedPush (prefix <> hexGraph chat <> "/" <> Text.replicate 32 "ee") `shouldBe` Just (account, chat)
    openedPush "1:missed-ABC" `shouldBe` Nothing
    map screen [chat, Sync.accountGraph account, Sync.friendGraph account tablet]
      `shouldBe` [Just (Chat alice), Just Contacts, Nothing]
