{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
{-# LANGUAGE TupleSections     #-}
-- | Compute client state diffs for the app to save.
module Tox.Client.Changes
  ( Change (..)
  , Texts (..)
  , changes
  ) where

import qualified Data.ByteString   as BS
import           Data.Map.Strict   (Map)
import qualified Data.Map.Strict   as Map
import           Data.Maybe        (listToMaybe)
import qualified Data.Set          as Set
import           Data.Text         (Text)
import           Data.Word         (Word64)
import qualified Tox.Sync.Event    as Sync
import qualified Tox.Sync.Id       as Sync
import           Tox.Sync.Protocol (ReadMark (ReadMark))
import qualified Tox.Sync.Replica  as Replica
import qualified Tox.Sync.Store    as Sync

import           Tox.Client
import qualified Tox.Client.Home   as Home
import           Tox.Client.Home   (Home)
import qualified Tox.Client.Linked as Linked
import           Tox.Client.Linked (Linked)
import           Tox.Client.Types

-- | Text stored per contact.
data Texts = Requests | Declined | Drafts
  deriving (Eq, Show, Enum, Bounded)

data Change
  = ProfileChanged Profile
  | IdsUsed Word64
  | AccountChanged AccountSettings
  | DeviceChanged DeviceSettings
  | AvatarAdded BS.ByteString BS.ByteString
    -- ^ PNG indexed by SHA-256.
  | AvatarDropped BS.ByteString
  | ContactChanged ContactId Bool Contact
    -- ^ False if deleted while retaining chat history. Messages update
    -- separately.
  | ContactDeleted ContactId
    -- ^ Includes chat history.
  | MessageChanged ContactId Message
    -- ^ New messages in chat order.
  | GroupChanged GroupId Group
    -- ^ Group entries update separately.
  | GroupDeleted GroupId
  | EntryChanged GroupId (Maybe MessageId) GroupEntry
    -- ^ With the entry before it in the chat. 'Nothing' if the time decides.
  | InviteChanged ContactId GroupId Invite
  | InviteDeleted ContactId GroupId
  | StagedChanged Chat [Staged]
  | TextChanged Texts ContactId (Maybe Text)
  | GroupDraftChanged GroupId (Maybe Text)
  | PairingChanged (Maybe Text)
  | DeviceNamed Text
    -- ^ User-chosen name for this device on a linked account.
  | EventAdded Sync.EventId Sync.Event BS.ByteString
    -- ^ A new sync event (ID, decoded event, raw bytes) for a linked account or
    -- the home.
  | ReadMarked ReadMark
    -- ^ A new read mark for a linked account or the home.
  deriving (Eq, Show)

-- | Get the state changes. For a linked account, return new sync events instead
-- of chat diffs (we build chats from events). Contacts only change if the user
-- changes a setting that the home doesn't know.
changes :: Client -> Client -> [Change]
changes old new =
  [ProfileChanged (clientProfile new) | differs clientProfile]
  ++ [IdsUsed (idsUsed (clientIds new)) | differs (idsUsed . clientIds)]
  ++ [AccountChanged (clientAccount new) | differs clientAccount]
  ++ [DeviceChanged (clientDevice new) | differs clientDevice]
  ++ [AvatarAdded hash png | (hash, png) <- Map.toList (Map.difference (clientAvatars new) (clientAvatars old))]
  ++ [AvatarDropped hash | hash <- Map.keys (Map.difference (clientAvatars old) (clientAvatars new))]
  ++ maybe own (\l -> linked old l ++ ours) (clientLinked new)
  ++ maybe [] (home old) (clientHome new)
  ++ [ StagedChanged chat (Map.findWithDefault [] chat (clientStaged new))
     | chat <- Set.toList (Map.keysSet (clientStaged old) <> Map.keysSet (clientStaged new))
     , Map.lookup chat (clientStaged old) /= Map.lookup chat (clientStaged new) ]
  ++ texts Drafts clientDrafts
  ++ texted GroupDraftChanged clientGroupDrafts
  where
    differs f = f old /= f new
    texts = texted . TextChanged
    texted change f =
      [change key (Just text) | (key, text) <- Map.toList (f new), Map.lookup key (f old) /= Just text]
      ++ [change key Nothing | key <- Map.keys (Map.difference (f old) (f new))]
    own = contacts ++ groups ++ invites ++ texts Requests clientRequests ++ texts Declined clientDeclined
    ours = [ ContactChanged cid True contact | (cid, contact) <- Map.toList (clientContacts new)
           , settings contact /= maybe ("", False) settings (Map.lookup cid (clientContacts old)) ]
    settings contact = (contactNickname contact, contactHideAfterZero contact)
    -- Include deleted contacts with retained chat history.
    everyone m = Map.union ((,) True <$> clientContacts m) ((,) False <$> clientFormer m)
    contacts =
      concat
        [ [ContactChanged cid wanted contact | fmap (fmap bare) before /= Just (wanted, bare contact)]
          ++ [ MessageChanged cid m
             | m <- contactAside contact ++ since messageId (maybe [] (contactMessages . snd) before) (contactMessages contact)
             , Map.lookup (messageId m) kept /= Just m ]
        | (cid, now@(wanted, contact)) <- Map.toList (everyone new)
        , let before = Map.lookup cid (everyone old)
        , before /= Just now
        , let kept = Map.fromList [(messageId m, m) | m <- maybe [] (loadedMessages . snd) before] ]
      ++ [ContactDeleted cid | cid <- Map.keys (Map.difference (everyone old) (everyone new))]
    bare c = c { contactMessages = [], contactAside = [], contactEarlier = False }
    groups =
      concat
        [ [GroupChanged gid g | fmap untold before /= Just (untold g)]
          -- Emit all new or changed entries, because history that members
          -- send can be inserted among older entries. A page loaded from
          -- storage is rewritten unchanged.
          ++ [ EntryChanged gid before' e
             | (before', e) <- map (Nothing,) (groupAside g) ++ zip (Nothing : map (Just . entryId) (groupEntries g)) (groupEntries g)
             , Map.lookup (entryId e) kept /= Just e ]
        | (gid, g) <- Map.toList (clientGroups new)
        , let before = Map.lookup gid (clientGroups old)
        , before /= Just g
        , let kept = Map.fromList [(entryId e, e) | e <- maybe [] loadedEntries before] ]
      ++ [GroupDeleted gid | gid <- Map.keys (Map.difference (clientGroups old) (clientGroups new))]
    untold g = g { groupEntries = [], groupAside = [], groupEarlier = False }
    invites =
      [InviteChanged cid gid invite | ((cid, gid), invite) <- Map.toList (clientInvites new), Map.lookup (cid, gid) (clientInvites old) /= Just invite]
      ++ [InviteDeleted cid gid | (cid, gid) <- Map.keys (Map.difference (clientInvites old) (clientInvites new))]

-- | Return items starting from the first known entry. Earlier entries loaded
-- from storage are skipped. Return all items if none were known.
since :: Ord k => (a -> k) -> [a] -> [a] -> [a]
since key had now = case break ((`Set.member` Set.fromList (map key had)) . key) now of
  (_, [])   -> now
  (_, rest) -> rest

linked :: Client -> Linked -> [Change]
linked old l =
  [PairingChanged (Linked.linkedPairing l) | (Linked.linkedPairing <$> clientLinked old) /= Just (Linked.linkedPairing l)]
  ++ [DeviceNamed (Linked.linkedDevice l) | Just (Linked.linkedDevice l) /= (Linked.linkedDevice <$> clientLinked old)]
  ++ [EventAdded i e bytes | (i, e, bytes) <- Linked.added l]
  ++ marked (Replica.replicaRead . Linked.linkedReplica) (clientLinked old) l

-- | Get the new events of a home. They are the first ones of each graph, so we
-- don't have to look at the others.
home :: Client -> Home -> [Change]
home old h =
  [ EventAdded i e bytes
  | g <- Sync.storeGraphs store
  , i <- reverse (takeWhile ((/= listToMaybe (Sync.idsIn g before)) . Just) (Sync.idsIn g store))
  , Just e <- [Sync.lookupEvent i store], Just bytes <- [Sync.eventBytes i store] ]
  ++ marked Home.homeRead (clientHome old) h
  where
    store = Home.homeStore h
    before = maybe Sync.emptyStore Home.homeStore (clientHome old)

-- | Get the read marks that moved.
marked :: (a -> Map Sync.GraphId (Word64, Sync.EventId)) -> Maybe a -> a -> [Change]
marked marks old new =
  [ReadMarked (ReadMark g rank i) | (g, mark@(rank, i)) <- Map.toList (marks new), (Map.lookup g . marks =<< old) /= Just mark]
