{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | An extension shows pushes on iPhones while hTox is closed. This module
-- decides what hTox shares with it. The names of all values start with the
-- account in hex. @ios/PushExtension@ reads them.
module HTox.Extension
  ( Step (..)
  , steps
  , devicesOf
  , prefixOf
  , keysOf
  , currentKey
  , expiringKey
  , outdated
  , Renewal (..)
  , renewal
  , openedPush
  , screenFor
  ) where

import qualified Data.ByteString        as BS
import qualified Data.ByteString.Base16 as Base16
import qualified Data.Map.Strict        as Map
import           Data.Maybe             (listToMaybe)
import           Data.Set               (Set)
import qualified Data.Set               as Set
import           Data.Text              (Text)
import qualified Data.Text              as Text
import qualified Data.Text.Encoding     as Text
import qualified Data.Text.Read         as Text
import           Data.Time              (UTCTime, addUTCTime, diffUTCTime,
                                         nominalDay)
import           Data.Time.Clock.POSIX  (utcTimeToPOSIXSeconds)
import           Tox.Client             (unreadMessages)
import qualified Tox.Client.Linked      as Linked
import           Tox.Client.Synced      (chatGroupId, contactKey, unhex')
import           Tox.Client.Types       hiding (Chat (..))
import qualified Tox.Sync.Account       as Sync
import qualified Tox.Sync.Id            as Sync
import qualified Tox.Sync.Replica       as Replica

import           HTox.Model
import           HTox.WebPush           (Keys (..))

-- | Something to do on the phone.
data Step
  = Share Text [(Text, BS.ByteString)]
    -- ^ Replace all values with this prefix.
  | CheckKeys Sync.PublicKey (Set Sync.PublicKey)
    -- ^ The account may need new keys. These are its devices.
  | HidePushes Sync.PublicKey
    -- ^ We have all messages from the pushes of this account.
  | Count Int
    -- ^ This profile has this many unread messages.
  deriving (Eq, Show)

-- | Compare a profile before and after an event. A linked profile has to catch
-- up with its home first. Before that, the extension knows more than we do.
steps :: UTCTime -> Model -> Model -> [Step]
steps now old new
  | not (upToDate new) = []
  | upToDate old = filter changed (everything (modelClient new))
  | otherwise = everything (modelClient new)
  where
    everything = allSteps now
    changed = \case
      -- The home may have sent pushes while we couldn't reach it.
      HidePushes _ -> not (caughtUp old) && caughtUp new
      step         -> step `notElem` everything (modelClient old)
    caughtUp = maybe False (Replica.caughtUp . Linked.linkedReplica) . clientLinked . modelClient

-- | Get all steps for a profile. Homes don't know the nicknames of friends,
-- because they stay on this device.
allSteps :: UTCTime -> Client -> [Step]
allSteps now client = foldMap extension (clientLinked client) ++ [Count unread]
  where
    unread = unreadMessages now client
    value name text = Share name [(name, Text.encodeUtf8 text)]
    extension l =
      let account = Linked.accountKey l
          names = prefixOf account <> "name/"
      in [ value (prefixOf account <> "profile") (profileNickname (clientProfile client))
         , Share names [ (names <> hex graph, Text.encodeUtf8 (contactNickname contact))
                       | (cid, contact) <- Map.toList (clientContacts client), not (Text.null (contactNickname contact))
                       , Just pk <- [contactKey cid], let Sync.GraphId graph = Sync.friendGraph account pk ]
         , value (prefixOf account <> "unread") (Text.pack (show unread))
         , CheckKeys account (devicesOf l)
         , HidePushes account ]

devicesOf :: Linked.Linked -> Set Sync.PublicKey
devicesOf = Map.keysSet . Sync.accountDevices . Linked.accountState

hex :: BS.ByteString -> Text
hex = Text.decodeUtf8 . Base16.encode

prefixOf :: Sync.PublicKey -> Text
prefixOf (Sync.PublicKey account) = hex account <> "/"

-- | The prefix of the keys that decrypt pushes for an account.
keysOf :: Sync.PublicKey -> Text
keysOf account = prefixOf account <> "key/"

currentKey :: Sync.PublicKey -> Keys -> (Text, BS.ByteString)
currentKey account keys = (keysOf account <> "0", keysPrivate keys <> keysAuth keys)

-- | A replaced key. Pushes for it may still be on the way for a day. The name
-- contains the time when it expires.
expiringKey :: Sync.PublicKey -> UTCTime -> Keys -> (Text, BS.ByteString)
expiringKey account now keys = (keysOf account <> Text.pack (show expires), keysPrivate keys <> keysAuth keys)
  where expires = ceiling (utcTimeToPOSIXSeconds (addUTCTime nominalDay now)) :: Integer

-- | Find the values that nobody needs any more: expired keys and those of
-- accounts that are no longer on this phone. The Keychain keeps them even if the
-- user deletes hTox.
outdated :: UTCTime -> [Sync.PublicKey] -> [Text] -> [Text]
outdated now accounts = filter $ \name -> not (any ((`Text.isPrefixOf` name) . prefixOf) accounts) || expired name
  where
    expired name = case Text.splitOn "/" name of
      [_, "key", time] | Right (seconds, "") <- Text.decimal time ->
        seconds > (0 :: Integer) && fromInteger seconds < utcTimeToPOSIXSeconds now
      _ -> False

data Renewal
  = Keep (Set Sync.PublicKey)
    -- ^ These devices know the keys now.
  | Renew
  | Replace
    -- ^ A removed device knows the keys and could send us anything. We don't
    -- use them again.
  deriving (Eq, Show)

-- | Decide whether we need new keys. We make new ones every day. Someone who
-- steals the keys can then only read the pushes since the last ones.
renewal :: UTCTime -> UTCTime -> Set Sync.PublicKey -> Set Sync.PublicKey -> Renewal
renewal now made known devices
  | not (known `Set.isSubsetOf` devices) = Replace
  | diffUTCTime now made > nominalDay = Renew
  | otherwise = Keep devices

-- | Get the account and chat of a push that the user tapped on.
openedPush :: Text -> Maybe (Sync.PublicKey, Sync.GraphId)
openedPush key = case traverse unhex' (Text.splitOn "/" key) of
  Just ids@[account, graph, _event] | all ((== 32) . BS.length) ids -> Just (Sync.PublicKey account, Sync.GraphId graph)
  _ -> Nothing

-- | Find the screen for a graph. Friend requests are in the account graph, and
-- we show them above the chats.
screenFor :: Sync.GraphId -> Client -> Maybe Screen
screenFor graph client = clientLinked client >>= \l ->
  let account = Linked.accountKey l
  in listToMaybe $
       [ Contacts | graph == Sync.accountGraph account ]
       ++ [ Chat cid | cid <- Map.keys (clientContacts client), Just pk <- [contactKey cid], Sync.friendGraph account pk == graph ]
       ++ [ GroupChat gid | c <- Sync.joinedChats (Linked.accountState l), Sync.chatGraph c == graph
                          , let gid = chatGroupId c, Map.member gid (clientGroups client) ]
