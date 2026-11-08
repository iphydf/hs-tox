{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Build the previews in pushes. Some phones can't start the client for a push,
-- so the push itself has to contain the messages.
module Tox.Client.Previews
  ( previewOf
  ) where

import qualified Data.Map.Strict    as Map
import           Data.Maybe         (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Text.Encoding as Text
import           Data.Time          (UTCTime)
import           Tox.Sync.Event     (Content (..), Event (..), MessageKind (..),
                                     contentTag)
import           Tox.Sync.Id
import           Tox.Sync.Preview   (Line (..), Preview (..))
import           Tox.Sync.Store     (lookupEvent)
import           Tox.Sync.Wake      (Push (..))

import           Tox.Client
import           Tox.Client.Home    (Home (..))
import           Tox.Client.Synced
import           Tox.Client.Types

-- | Get the preview for the events in a push.
previewOf :: UTCTime -> Client -> Home -> Push -> Maybe Preview
previewOf now client home (Push _ chat events) = case reverse events of
  []         -> Nothing
  newest : _ -> Just Preview
    { previewAccount = account
    , previewGraph = chat
    , previewEvent = newest
    , previewChat = fromMaybe "" (listToMaybe (friends ++ groups))
    , previewLines = mapMaybe line events
    , previewUnread = fromIntegral (unreadMessages now client)
    }
  where
    account = homeAccount home
    -- Nicknames are different on each device.
    friends = [ contactOwnName cid contact
              | (cid, contact) <- Map.toList (clientContacts client), Just pk <- [contactKey cid], friendGraph account pk == chat ]
    groups = [ groupName g | (gid, g) <- Map.toList (clientGroups client), Just c <- [chatIdOf gid g], chatGraph c == chat ]
    line i = do
      e <- lookupEvent i (homeStore home)
      let blank = Line (contentTag (eventContent e)) "" "" (eventTime e) False
          shown sender text = blank { lineSender = if null friends then sender else "", lineText = text }
          said sender message = \case
            Normal -> shown sender text
            Action -> blank { lineText = "* " <> sender <> " " <> text }
            where text = unquoted (shownText False (Text.decodeUtf8Lenient message))
      case eventContent e of
        Received _ sender message kind          -> Just (said sender message kind)
        ReceivedPrivately _ sender message kind -> Just (said sender message kind)
        File sender _ name _ _ _                -> Just (shown sender name)
        CallStarted _ _ video                   -> Just blank { lineVideo = video }
        CallEnded call _ _                      -> do
          started <- lookupEvent call (homeStore home)
          case eventContent started of
            CallStarted _ _ video -> Just blank { lineTime = eventTime started, lineVideo = video }
            _                     -> Nothing
        FriendRequest _ message                 -> Just blank { lineText = message }
        ChatInvite _ _ name _                   -> Just blank { lineText = name }
        _                                       -> Nothing
