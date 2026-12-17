{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Compute which notifications to show, update, or cancel.
module HTox.Notices
  ( Notice (..)
  , Change (..)
  , notices
  , renotified
  , titled
  , keyed
  , profileOf
  , notificationOf
  , callNotification
  ) where

import qualified Data.ByteString     as BS
import           Data.Map.Strict     (Map)
import qualified Data.Map.Strict     as Map
import           Data.Maybe          (isNothing)
import           Data.Set            (Set)
import qualified Data.Set            as Set
import           Data.Text           (Text)
import qualified Data.Text           as Text
import qualified Data.Text.Encoding  as Text
import           Data.Time           (UTCTime)
import           Hatter.Notification (Notification (..), NotificationKind (..))
import           Tox.Client.Types    (MessageId (..))

import           HTox.Model

-- | A notification with message, call, or request IDs. New IDs alert the user.
data Notice = Notice
  { noticeAbout :: Set BS.ByteString
  , noticeShown :: Notification
  } deriving (Eq, Show)

data Change
  = Show Notification
  | Update Notification
    -- ^ There is nothing new in it, so we don't alert the user again.
  | Cancel Text
  deriving (Eq, Show)

-- | Get the notifications for unread messages, missed calls, friend requests,
-- and group invites of a profile, by key.
notices :: UTCTime -> Bool -> ProfileId -> Client -> Map Text Notice
notices now named pid client = Map.fromList $
  [ notice (messagesKey cid) "Messages" "ic_chat_bubble_outline" MessageNotification (contactLabel cid contact) (map fst unread) (map snd unread)
  | (cid, unread) <- Map.toList (notifications now client), contact <- known cid ]
  ++ [ notice (missedKey cid) "Missed calls" "ic_call_missed" MissedCall (contactLabel cid contact) calls [missed (length calls)]
     | (cid, calls) <- Map.toList (missedCalls now client), contact <- known cid ]
  ++ [ notice (groupKey gid) "Messages" "ic_group" MessageNotification (groupLabel g) (map fst unread) (map snd unread)
     | (gid, unread) <- Map.toList (groupNotifications now client), g <- found gid (clientGroups client) ]
  ++ [ notice' (requestKey cid) "Friend requests" "ic_add" MessageNotification "Friend request" (Set.singleton (Text.encodeUtf8 message)) [message]
     | (cid, message) <- Map.toList (clientRequests client) ]
  ++ [ notice' (inviteKey at) "Group invites" "ic_group" MessageNotification (inviteLabel invite) (Set.singleton (Text.encodeUtf8 (inviteKey at)))
         [maybe "A friend" (contactLabel cid) (Map.lookup cid (clientContacts client)) <> " invited you"]
     | (at@(cid, _), invite) <- Map.toList (clientInvites client), isNothing (inviteAnswered invite) ]
  where
    known cid = found cid (clientContacts client)
    found key = foldMap pure . Map.lookup key
    missed n = if n == 1 then "Missed call" else Text.pack (show n) <> " missed calls"
    notice key channel icon kind title = notice' key channel icon kind title . Set.fromList . map (\(MessageId i) -> i)
    notice' key channel icon kind title about shown = (keyed pid key, Notice about Notification
      { notificationKey = keyed pid key
      , notificationChannel = channel
      , notificationIcon = icon
      , notificationTitle = titled named client title
      , notificationLines = shown
      , notificationKind = kind
      })

-- | Compare the notifications before and after an event. For example, one loses
-- a message when the user reads that on another device. If the user knows about
-- everything new already, we don't alert them.
renotified :: Bool -> Map Text Notice -> Map Text Notice -> [Change]
renotified known before after =
  [ (if known || noticeAbout new `Set.isSubsetOf` foldMap noticeAbout old then Update else Show) (noticeShown new)
  | (key, new) <- Map.toList after
  , let old = Map.lookup key before
  , (noticeShown <$> old) /= Just (noticeShown new) ]
  ++ map Cancel (Map.keys (Map.difference before after))

-- | Add the profile to a title if more than one is online.
titled :: Bool -> Client -> Text -> Text
titled named client title
  | named = title <> " (" <> profileNickname (clientProfile client) <> ")"
  | otherwise = title

callNotification :: Text
callNotification = "call"

messagesKey, missedKey, requestKey :: ContactId -> Text
messagesKey (ContactId key) = key
missedKey (ContactId key) = "missed-" <> key
requestKey (ContactId key) = "request-" <> key

groupKey :: GroupId -> Text
groupKey (GroupId chat) = "group-" <> chat

inviteKey :: (ContactId, GroupId) -> Text
inviteKey (ContactId friend, GroupId chat) = "invite-" <> friend <> "-" <> chat

keyed :: ProfileId -> Text -> Text
keyed (ProfileId i) key = Text.pack (show i) <> ":" <> key

-- | Split a notification key into its profile ID and the rest. Old keys from
-- before multiple profiles could be online at once have no profile prefix.
profileOf :: Text -> (Maybe ProfileId, Text)
profileOf key = case Text.breakOn ":" key of
  (i, rest) | not (Text.null rest), [(n, "")] <- reads (Text.unpack i) -> (Just (ProfileId n), Text.drop 1 rest)
  _ -> (Nothing, key)

notificationOf :: Text -> Maybe Screen
notificationOf key
  | Just k <- Text.stripPrefix "missed-" key = Just (Chat (ContactId k))
  | Just _ <- Text.stripPrefix "request-" key = Just Contacts
  | Just k <- Text.stripPrefix "group-" key = Just (GroupChat (GroupId k))
  | Just k <- Text.stripPrefix "invite-" key, (friend, chat) <- Text.breakOn "-" k =
      Just (InviteScreen (ContactId friend) (GroupId (Text.drop 1 chat)))
  | key == callNotification = Nothing
  | otherwise = Just (Chat (ContactId key))
