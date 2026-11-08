{-# LANGUAGE StrictData #-}
-- | Decide how much of a group's history to ask each member for. Once a day, we
-- ask for the last two days (like other clients do each time that a member
-- joins). Other requests only cover the time since the member left.
module Tox.Client.Recall
  ( Asked
  , settling
  , joined
  , wanted
  , answered
  , rest
  , gone
  ) where

import           Control.Applicative   ((<|>))
import           Data.Maybe            (catMaybes)
import           Data.Time             (UTCTime, addUTCTime, diffUTCTime,
                                        nominalDay)
import           Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import           Data.Word             (Word64)
import           Tox.Share.History     (Range (..), lastTwoDays)

-- | The last requests between us and a group member.
data Asked = Asked
  { askedAt    :: UTCTime
    -- ^ When we send our last request.
  , askedRange :: Range
  , askedAll   :: Bool
    -- ^ True if we asked for both days.
  , askedDays  :: Maybe UTCTime
    -- ^ When the member last sent us all messages of both days.
  , askedSince :: Maybe Word64
    -- ^ We may miss messages from this time on. 'Nothing' if the member didn't
    -- leave since its last answer.
  , askedBy    :: Maybe Range
    -- ^ The last request from the member.
  } deriving (Eq, Show)

-- | Wait this many seconds after a member joined. It may drop earlier requests.
settling :: Num a => a
settling = 5

-- | Get the range to ask a member for when it joins.
joined :: UTCTime -> Maybe Asked -> (Range, Asked)
joined now before = asking (addUTCTime settling now) (seconds (addUTCTime 60 now)) [] before (askedBy =<< before)

-- | A member asks us for this range. Members do this when they see us join. If we
-- didn't ask the member since then, we didn't notice that we were gone. In that
-- case, we ask it for the same time.
wanted :: UTCTime -> Range -> Maybe Asked -> (Maybe Range, Maybe Asked)
wanted now range before
  | Just asked <- before, reply asked || forTheRest asked || askedSoon asked = (Nothing, Just asked { askedBy = Just range })
  | otherwise = let (ours, asked) = asking now (newest range) [oldest range] before (Just range) in (Just ours, Just asked)
  where
    reply asked = newest range == newest (askedRange asked)
    forTheRest asked = maybe False (\theirs -> oldest range == oldest theirs && newest range < newest theirs) (askedBy asked)
    askedSoon asked = abs (diffUTCTime now (askedAt asked)) <= settling

asking :: UTCTime -> Word64 -> [Word64] -> Maybe Asked -> Maybe Range -> (Range, Asked)
asking now end missed before theirs = (range, Asked now range (range == days) (askedDays =<< before) (askedSince =<< before) theirs)
  where
    days = lastTwoDays end
    range = case (askedDays =<< before, catMaybes [askedSince =<< before] ++ missed) of
      (Just time, starts@(_ : _)) | diffUTCTime now time < nominalDay -> days { oldest = max (oldest days) (minimum (early now : starts)) }
      _                                                               -> days

-- | The member sent the messages that we asked for.
answered :: UTCTime -> Asked -> Asked
answered now asked = asked { askedDays = if askedAll asked then Just now else askedDays asked, askedSince = Nothing }

-- | The member had more messages than it can send at once. Get the range for the
-- ones until this time.
rest :: UTCTime -> UTCTime -> Asked -> (Range, Asked)
rest now before asked = (range, asked { askedAt = now, askedRange = range, askedSince = Just (oldest range) })
  where range = (askedRange asked) { newest = seconds before }

gone :: UTCTime -> Asked -> Asked
gone now asked = asked { askedSince = askedSince asked <|> Just (early now) }

-- | Tox drops a member after 58 seconds, so we may miss messages from before that.
-- Clocks can be different as well.
early :: UTCTime -> Word64
early = seconds . addUTCTime (-600)

seconds :: UTCTime -> Word64
seconds = floor . utcTimeToPOSIXSeconds
