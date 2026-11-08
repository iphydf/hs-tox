{-# LANGUAGE StrictData #-}
-- | Shared helpers for the client and non-hs-toxcore backends: encoding and
-- decoding saved groups and conferences in hs-toxcore format, plus group
-- permission checks.
module Tox.Client.Toxcore.Saved
  ( toxSave
  , savedGroup
  , savedChatId
  , savedMember
  , savedConference
  , sectionsOf
  , chatIdOf
  , chatIdSize
  , decoded
  , mayTopic
  , canSpeak
  , hush
  ) where

import qualified Crypto.Saltine.Class        as Sodium
import           Data.Binary                 (Binary)
import qualified Data.Binary                 as Binary
import qualified Data.ByteString             as BS
import qualified Data.ByteString.Lazy        as LBS
import           Data.Foldable               (find)
import           Tox.Client.Toxcore          (GroupKind (..), Role (..),
                                              SavedConference, SavedGroup,
                                              Voice (..))
import           Tox.Crypto.Core.Key         (SecretKey)
import qualified Tox.Crypto.Core.KeyPair     as KeyPair
import qualified Tox.Persistence             as P
import qualified Tox.Persistence.Conferences as PC
import qualified Tox.Persistence.Groups      as PG

-- | Encode keys, groups, and conferences in toxcore save format for
-- restoration.
toxSave :: SecretKey -> [(GroupKind, BS.ByteString)] -> BS.ByteString
toxSave sk kept = encoded
  [ P.SectionNospamKeys (P.NospamKeys 0 (KeyPair.publicKey (KeyPair.fromSecretKey sk)) sk)
  , P.SectionGroups (PG.Groups (concatMap groupsOf saves))
  , P.SectionConferences (PC.Conferences [ c | (kind, saved) <- kept, kind /= NgcGroup, Just c <- [decoded saved] ])
  , P.SectionGroupMemory (PG.Memories [ m | save <- saves, P.SectionGroupMemory (PG.Memories ms) <- sectionsOf save, m <- ms ])
  , P.SectionGroupMembers (PG.AllMembers [ m | save <- saves, P.SectionGroupMembers (PG.AllMembers ms) <- sectionsOf save, m <- ms ])
  , P.SectionEOF
  ]
  where saves = [ saved | (NgcGroup, saved) <- kept ]

-- | Extract the conference matching this ID in 'conferenceSave' format.
savedConference :: BS.ByteString -> BS.ByteString -> Maybe SavedConference
savedConference cid save =
  LBS.toStrict . Binary.encode <$> find ((== cid) . Sodium.encode . PC.conferenceId)
    [c | P.SectionConferences (PC.Conferences cs) <- sectionsOf save, c <- cs]

-- | Extract the group matching this chat ID in 'groupSave' format. This is a
-- save file with only one group.
savedGroup :: BS.ByteString -> BS.ByteString -> Maybe SavedGroup
savedGroup chat save =
  (\g -> encoded [P.SectionGroups (PG.Groups [g]), P.SectionEOF]) <$> find ((== chat) . chatIdOf) (groupsOf save)

-- | Get the chat ID of a group in 'groupSave' format.
savedChatId :: SavedGroup -> Maybe BS.ByteString
savedChatId saved = case groupsOf saved of
  [g] -> Just (chatIdOf g)
  _   -> Nothing

-- | Check if we were in the group when it was saved. A newcomer has no settings
-- from the founder yet.
savedMember :: SavedGroup -> Bool
savedMember = any ((> 0) . PG.version . PG.groupStateValues) . groupsOf

groupsOf :: BS.ByteString -> [PG.Group]
groupsOf save = [ g | P.SectionGroups (PG.Groups gs) <- sectionsOf save, g <- gs ]

encoded :: [P.Section] -> BS.ByteString
encoded = LBS.toStrict . Binary.encode . P.SaveData

-- | Decode save sections. Trailing zeros occur because @tox_get_savedata_size@
-- reserves space for optional relays and path nodes.
sectionsOf :: BS.ByteString -> [P.Section]
sectionsOf save = case Binary.decodeOrFail (LBS.fromStrict save) of
  Right (_, _, P.SaveData sections) -> sections
  Left _                            -> []

chatIdOf :: PG.Group -> BS.ByteString
chatIdOf = BS.takeEnd chatIdSize . Sodium.encode . PG.chatPublicKey . PG.groupKeys

-- | Decode the full input or return 'Nothing'.
decoded :: Binary a => BS.ByteString -> Maybe a
decoded bytes = case Binary.decodeOrFail (LBS.fromStrict bytes) of
  Right (rest, _, a) | LBS.null rest -> Just a
  _                                  -> Nothing

-- | Check if a role may set the topic under hs-toxcore rules.
mayTopic :: Bool -> Role -> Bool
mayTopic locked role = role <= if locked then Moderator else User

canSpeak :: Voice -> Role -> Bool
canSpeak voice role = role /= Observer && case voice of
  VoiceAll        -> role <= User
  VoiceModerators -> role <= Moderator
  VoiceFounder    -> role == Founder

chatIdSize :: Int
chatIdSize = 32

hush :: Either e a -> Maybe a
hush = either (const Nothing) Just
