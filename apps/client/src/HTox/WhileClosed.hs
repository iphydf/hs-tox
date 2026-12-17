{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Options of a profile while hTox is closed.
module HTox.WhileClosed
  ( Ways (..)
  , choices
  , chosen
  , notifies
  , label
  ) where

import           Data.List        (find)
import           Data.Text        (Text)
import           Hatter.Push      (Distributor (..), PushApp (..))
import           Tox.Client.Types (WhileClosed (..))

-- | The options depend on the device and on the profile.
data Ways = Ways
  { waysStay   :: Bool
    -- ^ True if hTox can run in the background. iOS stops it.
  , waysLinked :: Bool
    -- ^ True if the profile is linked to a home. Only homes send pushes.
  , waysPush   :: [Distributor]
  } deriving (Eq, Show)

-- | Get the choices for a profile, best one first. Homes and local profiles
-- can't be woken. They stay reachable or go offline.
choices :: Ways -> [WhileClosed]
choices ways =
  [StayOnline | waysStay ways]
  ++ [WakeThrough (unPushApp (distributorPackage app)) | waysLinked ways, app <- waysPush ways]
  ++ [OnlyWhileOpen]

-- | Resolve the setting for a profile. All profiles share the setting, and the
-- default is to stay online.
chosen :: Ways -> WhileClosed -> WhileClosed
chosen ways = \case
  StayOnline | best : _ <- choices ways -> best
  WakeThrough _ | not (waysLinked ways) -> OnlyWhileOpen
  setting                               -> setting

-- | Whether the system shows pushes for this profile without waking hTox.
notifies :: Ways -> WhileClosed -> Bool
notifies ways setting = not (waysStay ways) && case chosen ways setting of
  WakeThrough _ -> True
  _             -> False

-- | Name a choice for the user. iOS shows pushes without waking hTox.
label :: Ways -> WhileClosed -> Text
label ways = \case
  StayOnline      -> "Stay online"
  WakeThrough app -> through <> maybe app distributorName (find ((== PushApp app) . distributorPackage) (waysPush ways))
  OnlyWhileOpen   -> "Only while open"
  where through = if waysStay ways then "Wake through " else "Notify through "
