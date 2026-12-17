{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | The state of one profile.
module Tox.Client
  ( Client (..)
  , initialClient
  , avatarPng
  , ownAvatar
  ) where

import qualified Data.ByteString     as BS
import           Data.Map.Strict     (Map)
import qualified Data.Map.Strict     as Map
import           Data.Set            (Set)
import qualified Data.Set            as Set
import           Data.Text           (Text)
import           Data.Time           (UTCTime)
import qualified Tox.Application.Tox as Tox
import           Tox.Sync.Account    (Description)

import           Tox.Client.Home     (Home)
import           Tox.Client.Linked   (Linked)
import           Tox.Client.Types

data Client = Client
  { clientProfile      :: Profile
  , clientProfileId    :: ProfileId
  , clientConnection   :: Connection
  , clientContacts     :: Map ContactId Contact
  , clientRequests     :: Map ContactId Text
    -- ^ Pending friend requests and messages.
  , clientFormer       :: Map ContactId Contact
    -- ^ Deleted with the chat kept. They come back when added again.
  , clientDeclined     :: Map ContactId Text
    -- ^ Rejected friend requests. They stay hidden while the message stays
    -- the same (Tox sends them again and again).
  , clientDrafts       :: Map ContactId Text
  , clientStaged       :: Map ContactId [Staged]
    -- ^ In the order picked.
  , clientReplies      :: Map ContactId MessageId
    -- ^ Message each chat's draft replies to.
  , clientGroups       :: Map GroupId Group
  , clientInvites      :: Map (ContactId, GroupId) Invite
  , clientGroupDrafts  :: Map GroupId Text
  , clientGroupReplies :: Map GroupId MessageId
  , clientTransfers    :: Map (ContactId, FileRef) MessageId
    -- ^ Message IDs for active Tox file transfers.
  , clientCall         :: Maybe Call
  , clientTyping       :: Set ContactId
    -- ^ Friends typing to us now.
  , clientTypingTo     :: Map ContactId UTCTime
    -- ^ Contacts notified of typing status with last typing timestamps.
  , clientAvatars      :: Map BS.ByteString BS.ByteString
    -- ^ Map from SHA-256 to own and friend avatar PNGs.
  , clientAccount      :: AccountSettings
  , clientDevice       :: DeviceSettings
  , clientDescription  :: Maybe Description
    -- ^ Self-description of this device, for the other devices of the
    -- account.
  , clientIds          :: Ids
  , clientLinked       :: Maybe Linked
    -- ^ If this profile is linked to an account on another device. The
    -- chats are then derived from it.
  , clientHome         :: Maybe Home
    -- ^ If the account has devices linked to it here.
  } deriving (Eq, Show)

-- | Get the PNG of the avatar with this hash.
avatarPng :: Client -> Maybe BS.ByteString -> Maybe BS.ByteString
avatarPng client hash = (`Map.lookup` clientAvatars client) =<< hash

-- | Get our avatar as a PNG.
ownAvatar :: Client -> Maybe BS.ByteString
ownAvatar client = avatarPng client (profileAvatar (clientProfile client))

initialClient :: Client
initialClient = Client
  { clientProfile = Profile
      { profileNickname = "Tox User"
      , profileStatus = "Toxing on Haskell"
      , profileAway = Tox.Online
      , profileToxId = ""
      , profileAvatar = Nothing
      }
  , clientProfileId = ProfileId 0
  , clientConnection = Offline
  , clientContacts = Map.empty
  , clientRequests = Map.empty
  , clientFormer = Map.empty
  , clientDeclined = Map.empty
  , clientDrafts = Map.empty
  , clientStaged = Map.empty
  , clientReplies = Map.empty
  , clientGroups = Map.empty
  , clientInvites = Map.empty
  , clientGroupDrafts = Map.empty
  , clientGroupReplies = Map.empty
  , clientTransfers = Map.empty
  , clientCall = Nothing
  , clientTyping = Set.empty
  , clientTypingTo = Map.empty
  , clientAvatars = Map.empty
  , clientAccount = AccountSettings autoAccepted True
  , clientDevice = DeviceSettings True True True True Nothing HsToxcore
  , clientDescription = Nothing
  , clientIds = Ids "" 0
  , clientLinked = Nothing
  , clientHome = Nothing
  }
