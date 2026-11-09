{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE StrictData #-}
-- | The events of one conversation on a linked device, in display order. We
-- update it as events arrive, so handling a packet only costs the events in
-- it, not the whole conversation.
module Tox.Client.Thread
  ( Thread (..)
  , threadIn
  , threadAdded
  , threadEvents
  , newestFirst
  ) where

import           Data.Int        (Int64)
import           Data.List       (sortOn)
import           Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import           Data.Maybe      (listToMaybe, mapMaybe)
import           Data.Set        (Set)
import qualified Data.Set        as Set
import           Data.Text       (Text)
import           Data.Word       (Word64)

import           Tox.Sync.Event  (Content (..), Event (..))
import           Tox.Sync.Id     (BlobId, EventId, GraphId, PublicKey)
import qualified Tox.Sync.Store  as Store

data Thread = Thread
  { threadGraph     :: GraphId
  , threadOrder     :: Map (Word64, Int64, EventId) (EventId, Event)
    -- ^ Events in display order. This is the same as 'Store.displayOrder':
    -- rank, then the latest time of the event and its ancestors, then ID.
  , threadEffective :: Map EventId Int64
  , threadTop       :: Maybe EventId
    -- ^ The last event of this graph that we saw in the store.
  , threadLast      :: Maybe (EventId, Event)
    -- ^ The event with the highest rank (and ID, for equal ranks).
  , threadMissing   :: Set EventId
    -- ^ Parents that we don't have yet. The home hasn't sent us those older
    -- events.
  , threadSent      :: Set EventId
  , threadArrived   :: Map EventId Int64
  , threadEnded     :: Map EventId (Maybe Word64, Bool)
  , threadWrote     :: Map PublicKey Text
    -- ^ The name each member used in their last message.
  , threadFiles     :: [(EventId, (Text, Word64))]
    -- ^ Files that friends sent, ordered by rank.
  , threadOurs      :: [(BlobId, (Text, Word64))]
    -- ^ Files that we sent, ordered by rank.
  , threadEnds      :: Map EventId (Bool, Maybe BlobId)
  , threadAnswers   :: Map EventId Bool
  } deriving (Eq, Show)

threadIn :: GraphId -> Store.EventStore -> Thread
threadIn g store = added (Store.byRank g store) (emptyThread g) { threadTop = listToMaybe (Store.idsIn g store) }

emptyThread :: GraphId -> Thread
emptyThread g = Thread g Map.empty Map.empty Nothing Nothing Set.empty Set.empty Map.empty Map.empty Map.empty [] [] Map.empty Map.empty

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
    follows (i, e) = maybe True ((< eventRank e) . eventRank . snd) (threadLast t) && Set.notMember i (threadMissing t)

-- | Add events that come after all events in the thread.
added :: [(EventId, Event)] -> Thread -> Thread
added ranked t = t
  { threadOrder = foldl' (\m (k, ie) -> Map.insert k ie m) (threadOrder t) ordered
  , threadEffective = effective
  , threadLast = if null ranked then threadLast t else Just (last ranked)
  , threadMissing = Set.union (Set.difference (threadMissing t) ids)
      (Set.fromList [p | (_, e) <- ranked, p <- eventParents e, Map.notMember p effective])
  , threadSent = Set.union (threadSent t) (Set.fromList [i | Sent i <- contents ranked])
  , threadArrived = foldl' (\m (i, time) -> Map.insert i time m) (threadArrived t)
      [(i, eventTime e) | (_, (_, e)) <- ordered, Delivered i <- [eventContent e]]
  , threadEnded = foldl' (\m (i, v) -> Map.insert i v m) (threadEnded t)
      [(i, (d, declined)) | CallEnded i d declined <- contents (map snd ordered)]
  , threadWrote = foldl' (\m (pk, name) -> Map.insert pk name m) (threadWrote t) (mapMaybe wrote (contents (map snd ordered)))
  , threadFiles = threadFiles t ++ [(i, (name, size)) | (i, e) <- ranked, File _ _ name size True _ <- [eventContent e]]
  , threadOurs = threadOurs t ++ [(blob, (name, size)) | File _ _ name size False (Just blob) <- contents ranked]
  , threadEnds = foldl' (\m (i, v) -> Map.insert i v m) (threadEnds t) [(i, (ok, blob)) | FileEnded i ok blob <- contents ranked]
  , threadAnswers = foldl' (\m (i, yes) -> Map.insert i yes m) (threadAnswers t) [(i, yes) | FileAnswered i yes <- contents ranked]
  }
  where
    ids = Set.fromList (map fst ranked)
    contents = map (eventContent . snd)
    effective = foldl' (\m (i, e) -> Map.insert i (maximum (eventTime e : mapMaybe (`Map.lookup` m) (eventParents e))) m)
      (threadEffective t) ranked
    ordered = sortOn fst [((eventRank e, effective Map.! i, i), (i, e)) | (i, e) <- ranked]
    wrote = \case
      Received (Just pk) said _ _   -> Just (pk, said)
      ReceivedPrivately pk said _ _ -> Just (pk, said)
      _                             -> Nothing

-- | All events in display order.
threadEvents :: Thread -> [(EventId, Event)]
threadEvents = Map.elems . threadOrder

-- | The events in display order, newest first.
newestFirst :: Thread -> [(EventId, Event)]
newestFirst = map snd . Map.toDescList . threadOrder
