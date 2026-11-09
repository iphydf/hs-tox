{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE StrictData #-}
-- | The events of one conversation on a linked device, in display order. We
-- update it as events arrive, so handling a packet only costs the events in
-- it, not the whole conversation.
--
-- A thread holds a window: the newest events, back to some point. Older
-- events stay in storage until a page of them is read.
module Tox.Client.Thread
  ( Thread (..)
  , Key
  , threadIn
  , threadAdded
  , threadFrom
  , threadWith
  , reread
  , threadEvents
  , newestFirst
  , trimmedFrom
  , prepended
  , oldestKey
  ) where

import           Data.List        (sortOn)
import           Data.Map.Strict  (Map)
import qualified Data.Map.Strict  as Map
import           Data.Maybe       (listToMaybe, mapMaybe)
import           Data.Ord         (Down (..))
import           Data.Set         (Set)
import qualified Data.Set         as Set
import           Data.Text        (Text)
import           Data.Word        (Word64)

import           Tox.Sync.Event   (Content (..), Event (..), Since (..))
import           Tox.Sync.Id      (BlobId, EventId, GraphId, PublicKey)
import           Tox.Sync.Setting (Time)
import qualified Tox.Sync.Store   as Store

-- | Display order: by rank, then the latest time among the event and its
-- ancestors, then by ID.
type Key = (Word64, Time, EventId)

data Thread = Thread
  { threadGraph     :: GraphId
  , threadOrder     :: Map Key (EventId, Event)
    -- ^ Events in display order. This is the same as 'Store.displayOrder'.
  , threadEffective :: Map EventId Time
  , threadTop       :: Maybe EventId
    -- ^ The last event of this graph that we saw in the store.
  , threadLast      :: Maybe (EventId, Event)
    -- ^ The event with the highest rank (and ID, for equal ranks).
  , threadComplete  :: Bool
    -- ^ The window starts at the first event we have of the graph.
  , threadMissing   :: Set EventId
    -- ^ Parents that the window doesn't have.
  , threadSent      :: Set EventId
  , threadArrived   :: Map EventId Time
  , threadEnded     :: Map EventId (Maybe Word64, Bool)
  , threadWrote     :: Map PublicKey Text
    -- ^ The name each member used in their last message.
  , threadFiles     :: [(EventId, (Text, Word64))]
    -- ^ Files that friends sent, ordered by rank.
  , threadOurs      :: [(BlobId, (Text, Word64))]
    -- ^ Files that we sent, ordered by rank.
  , threadEnds      :: Map EventId (Bool, Maybe BlobId)
  , threadAnswers   :: Map EventId Bool
  , threadRefused   :: Map EventId Text
    -- ^ The reasons the home gave for not carrying out events.
  } deriving (Eq, Show)

threadIn :: GraphId -> Store.EventStore -> Thread
threadIn g store = added (Store.byRank g store) (emptyThread g) { threadTop = listToMaybe (Store.idsIn g store) }

emptyThread :: GraphId -> Thread
emptyThread g = Thread g Map.empty Map.empty Nothing Nothing True Set.empty Set.empty Map.empty Map.empty Map.empty [] [] Map.empty Map.empty Map.empty

-- | Add the new events of the graph to the thread, and return them by rank.
-- An older page from the home can change the order of the events we have, so
-- then we build the thread again and return Nothing.
threadAdded :: Store.EventStore -> Thread -> (Thread, Maybe [(EventId, Event)])
threadAdded store t
  | null new = (t, Just [])
  | all follows new = ((added ranked t) { threadTop = listToMaybe ids }, Just ranked)
  | otherwise = (threadIn (threadGraph t) store, Nothing)
  where
    ids = Store.idsIn (threadGraph t) store
    new = [(i, e) | i <- takeWhile ((/= threadTop t) . Just) ids, Just e <- [Store.lookupEvent i store]]
    ranked = sortOn (\(i, e) -> (eventRank e, i)) new
    -- A parent outside the window is one we have, so its time is unknown
    -- here.
    follows (i, e) = maybe True ((< eventRank e) . eventRank . snd) (threadLast t) && Set.notMember i (threadMissing t)
      && all (`Map.member` threadEffective t) [p | p <- eventParents e, Store.member p store]

-- | Add events that come after all events in the thread.
added :: [(EventId, Event)] -> Thread -> Thread
added ranked t = marked ranked t
  { threadOrder = foldl' (\m (k, ie) -> Map.insert k ie m) (threadOrder t) ordered
  , threadEffective = effective
  , threadLast = if null ranked then threadLast t else Just (last ranked)
  , threadMissing = Set.union (Set.difference (threadMissing t) ids)
      (Set.fromList [p | (_, e) <- ranked, p <- eventParents e, Map.notMember p effective])
  }
  where
    ids = Set.fromList (map fst ranked)
    effective = foldl' (\m (i, e) -> Map.insert i (maximum (eventTime e : mapMaybe (`Map.lookup` m) (eventParents e))) m)
      (threadEffective t) ranked
    ordered = [((eventRank e, effective Map.! i, i), (i, e)) | (i, e) <- ranked]

-- | Make the thread of a graph from its first events.
threadFrom :: GraphId -> [(EventId, Event)] -> Thread
threadFrom g new = added (sortOn (\(i, e) -> (eventRank e, i)) new) (emptyThread g)

-- | Add new events of the graph, given which events we have. Nothing if they
-- don't all come after the window: then the order of the events in it can
-- change, and the window has to be read again from storage.
threadWith :: (EventId -> Bool) -> [(EventId, Event)] -> Thread -> Maybe Thread
threadWith have new t
  | all follows ranked = Just (added ranked t)
  | otherwise = Nothing
  where
    ranked = sortOn (\(i, e) -> (eventRank e, i)) new
    -- A parent outside the window is one we have, so its time is unknown
    -- here.
    follows (i, e) = maybe True ((< eventRank e) . eventRank . snd) (threadLast t) && Set.notMember i (threadMissing t)
      && all (`Map.member` threadEffective t) [p | p <- eventParents e, have p]

-- | Replace the window with the newest events from storage, with their keys,
-- and whether they go back to the first event.
reread :: [(Key, (EventId, Event))] -> Bool -> Thread -> Thread
reread page first t = rewindowed order effective first t { threadLast = newest }
  where
    order = Map.fromList page
    effective = Map.fromList [(i, time) | ((_, time, i), _) <- page]
    newest = listToMaybe (sortOn (\(i, e) -> (Down (eventRank e), Down i)) (Map.elems order))

-- | Take in the sends, deliveries, calls, files and names that the events
-- record.
marked :: [(EventId, Event)] -> Thread -> Thread
marked ranked t = t
  { threadSent = Set.union (threadSent t) (Set.fromList [i | Sent i <- contents])
  , threadArrived = foldl' (\m (i, time) -> Map.insert i time m) (threadArrived t)
      [(i, eventTime e) | (_, e) <- ranked, Delivered i <- [eventContent e]]
  , threadEnded = foldl' (\m (i, v) -> Map.insert i v m) (threadEnded t)
      [(i, (d, declined)) | CallEnded i d (Since declined) <- contents]
  , threadWrote = foldl' (\m (pk, name) -> Map.insert pk name m) (threadWrote t) (mapMaybe wrote contents)
  , threadFiles = threadFiles t ++ [(i, (name, size)) | (i, e) <- ranked, File _ _ name size True _ <- [eventContent e]]
  , threadOurs = threadOurs t ++ [(blob, (name, size)) | File _ _ name size False (Since (Just blob)) <- contents]
  , threadEnds = foldl' (\m (i, v) -> Map.insert i v m) (threadEnds t)
      ([(i, (ok, blob)) | FileEnded i ok (Since blob) <- contents] ++ [(i, (False, Nothing)) | Refused i _ <- contents])
  , threadAnswers = foldl' (\m (i, yes) -> Map.insert i yes m) (threadAnswers t) [(i, yes) | FileAnswered i yes <- contents]
  , threadRefused = foldl' (\m (i, why) -> Map.insert i why m) (threadRefused t) [(i, why) | Refused i why <- contents]
  }
  where
    contents = map (eventContent . snd) ranked
    wrote = \case
      Received (Just pk) said _ _   -> Just (pk, said)
      ReceivedPrivately pk said _ _ -> Just (pk, said)
      _                             -> Nothing

-- | Rebuild the marks of the window after it lost or gained events at the old
-- end.
rewindowed :: Map Key (EventId, Event) -> Map EventId Time -> Bool -> Thread -> Thread
rewindowed order effective complete t = marked ranked (emptyThread (threadGraph t))
  { threadOrder = order
  , threadEffective = effective
  , threadTop = threadTop t
  , threadLast = threadLast t
  , threadComplete = complete
  , threadMissing = Set.fromList [p | (_, e) <- ranked, p <- eventParents e, Map.notMember p effective]
  }
  where ranked = sortOn (\(i, e) -> (eventRank e, i)) (Map.elems order)

-- | Drop the events before this one.
trimmedFrom :: Key -> Thread -> Thread
trimmedFrom from t
  | Map.null dropped = t
  | otherwise = rewindowed kept (Map.restrictKeys (threadEffective t) (Set.fromList (map fst (Map.elems kept)))) False t
  where (dropped, kept) = Map.spanAntitone (< from) (threadOrder t)

-- | Add a page of events from before the window, with their keys from
-- storage, and whether the page goes back to the first event.
prepended :: [(Key, (EventId, Event))] -> Bool -> Thread -> Thread
prepended page first t = rewindowed order effective first t
  where
    order = Map.union (threadOrder t) (Map.fromList page)
    effective = Map.union (threadEffective t) (Map.fromList [(i, time) | ((_, time, i), _) <- page])

-- | Get the key of the oldest event in the window.
oldestKey :: Thread -> Maybe Key
oldestKey = fmap fst . Map.lookupMin . threadOrder

-- | Get all events in display order.
threadEvents :: Thread -> [(EventId, Event)]
threadEvents = Map.elems . threadOrder

-- | Get the events in display order, newest first.
newestFirst :: Thread -> [(EventId, Event)]
newestFirst = map snd . Map.toDescList . threadOrder
