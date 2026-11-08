{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE StrictData #-}
-- | Ordered event window for a conversation on a linked device. Incremental
-- updates process arriving packets in proportion to packet size rather than
-- full conversation history. A thread retains the newest events in memory while
-- older events remain in storage until paged in.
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
  , remembered
  , readUpTo
  , unreadCount
  ) where

import           Data.ByteString.Short (ShortByteString, toShort)
import           Data.List             (sortOn)
import           Data.Map.Strict       (Map)
import qualified Data.Map.Strict       as Map
import           Data.Maybe            (listToMaybe, mapMaybe)
import           Data.Ord              (Down (..))
import           Data.Set              (Set)
import qualified Data.Set              as Set
import           Data.Text             (Text)
import           Data.Word             (Word64)

import           Tox.Sync.Event        (Content (..), Event (..), Since (..))
import           Tox.Sync.Id           (BlobId, EventId (..), GraphId,
                                        PublicKey)
import           Tox.Sync.Setting      (Time)
import qualified Tox.Sync.Store        as Store

-- | Sort key for display order. Orders events by rank, effective timestamp and
-- event ID.
type Key = (Word64, Time, EventId)

data Thread = Thread
  { threadGraph     :: GraphId
  , threadOrder     :: Map Key (EventId, Event)
    -- ^ Events in display order. This is the same as 'Store.displayOrder'.
  , threadEffective :: Map EventId Time
  , threadTop       :: Maybe EventId
    -- ^ The last event of this graph that we saw in the store.
  , threadLast      :: Maybe (EventId, Event)
    -- ^ Highest-ranked event in the thread (breaking ties by event ID).
  , threadComplete  :: Bool
    -- ^ True if the window includes the earliest stored graph event.
  , threadMissing   :: Set EventId
    -- ^ Parent event IDs missing from the window.
  , threadSent      :: Set EventId
  , threadArrived   :: Map EventId Time
  , threadEnded     :: Map EventId (Maybe Word64, Bool)
  , threadWrote     :: Map PublicKey Text
    -- ^ Map member public keys to last seen display names.
  , threadFiles     :: [(EventId, (Text, Word64))]
    -- ^ Files that friends sent, ordered by rank.
  , threadFromHome  :: [(EventId, (Text, Word64))]
    -- ^ Files that the home sent, ordered by rank.
  , threadOurs      :: [(BlobId, (Text, Word64))]
    -- ^ Files that devices sent, ordered by rank.
  , threadEnds      :: Map EventId (Bool, Maybe BlobId)
  , threadAnswers   :: Map EventId Bool
  , threadRefused   :: Map EventId Text
    -- ^ Refusal reasons reported by the home for rejected events.
  , threadUnread    :: Set (Word64, ShortByteString)
    -- ^ Ranks and IDs of the unread messages before the window. We only need to
    -- count them. The IDs are copies, so that they don't keep whole packets.
  } deriving (Eq, Show)

threadIn :: GraphId -> Store.EventStore -> Thread
threadIn g store = added (Store.byRank g store) (emptyThread g) { threadTop = listToMaybe (Store.idsIn g store) }

emptyThread :: GraphId -> Thread
emptyThread g = Thread g Map.empty Map.empty Nothing Nothing True Set.empty Set.empty Map.empty Map.empty Map.empty [] [] [] Map.empty Map.empty Map.empty Set.empty

-- | Add new graph events to the thread and return them sorted by rank. An
-- older page from the home can change the order of existing events, so in that
-- case we rebuild the thread and return 'Nothing'.
threadAdded :: Store.EventStore -> Thread -> (Thread, Maybe [(EventId, Event)])
threadAdded store t
  | null new = (t, Just [])
  | all follows new = ((added ranked t) { threadTop = listToMaybe ids }, Just ranked)
  | otherwise = (threadIn (threadGraph t) store, Nothing)
  where
    ids = Store.idsIn (threadGraph t) store
    new = [(i, e) | i <- takeWhile ((/= threadTop t) . Just) ids, Just e <- [Store.lookupEvent i store]]
    ranked = sortOn (\(i, e) -> (eventRank e, i)) new
    -- Stored parents outside the window lack cached timestamps here.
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

-- | Build a thread from initial graph events.
threadFrom :: GraphId -> [(EventId, Event)] -> Thread
threadFrom g new = added (sortOn (\(i, e) -> (eventRank e, i)) new) (emptyThread g)

-- | Append new graph events, given a predicate for stored event IDs. Returns
-- 'Nothing' if they don't all follow the window, because the display order may
-- change and the window must be reloaded from storage.
threadWith :: (EventId -> Bool) -> [(EventId, Event)] -> Thread -> Maybe Thread
threadWith have new t
  | all follows ranked = Just (added ranked t)
  | otherwise = Nothing
  where
    ranked = sortOn (\(i, e) -> (eventRank e, i)) new
    -- Stored parents outside the window lack cached timestamps here.
    follows (i, e) = maybe True ((< eventRank e) . eventRank . snd) (threadLast t) && Set.notMember i (threadMissing t)
      && all (`Map.member` threadEffective t) [p | p <- eventParents e, have p]

-- | Replace the window with the newest keyed events from storage and record
-- whether the window includes the graph start.
reread :: [(Key, (EventId, Event))] -> Bool -> Thread -> Thread
reread page first t = rewindowed order effective first t { threadLast = newest }
  where
    order = Map.fromList page
    effective = Map.fromList [(i, time) | ((_, time, i), _) <- page]
    newest = listToMaybe (sortOn (\(i, e) -> (Down (eventRank e), Down i)) (Map.elems order))

-- | Record sends, deliveries, calls, files, and member names from these
-- events.
marked :: [(EventId, Event)] -> Thread -> Thread
marked ranked t = t
  { threadSent = Set.union (threadSent t) (Set.fromList [i | Sent i <- contents])
  , threadArrived = foldl' (\m (i, time) -> Map.insert i time m) (threadArrived t)
      [(i, eventTime e) | (_, e) <- ranked, Delivered i <- [eventContent e]]
  , threadEnded = foldl' (\m (i, v) -> Map.insert i v m) (threadEnded t) (endings ranked)
  , threadWrote = foldl' (\m (pk, name) -> Map.insert pk name m) (threadWrote t) (mapMaybe wrote contents)
  , threadFiles = threadFiles t ++ [(i, (name, size)) | (i, e) <- ranked, File _ _ name size True _ <- [eventContent e]]
  , threadFromHome = threadFromHome t ++ [(i, (name, size)) | (i, e) <- ranked, File _ _ name size False (Since Nothing) <- [eventContent e]]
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

-- | Rebuild window marks after adding or dropping older events.
rewindowed :: Map Key (EventId, Event) -> Map EventId Time -> Bool -> Thread -> Thread
rewindowed order effective complete t = marked ranked (emptyThread (threadGraph t))
  { threadEnded = endedOnly
  , threadOrder = order
  , threadEffective = effective
  , threadTop = threadTop t
  , threadLast = threadLast t
  , threadComplete = complete
  , threadMissing = Set.fromList [p | (_, e) <- ranked, p <- eventParents e, Map.notMember p effective]
  , threadUnread = Set.difference (threadUnread t) (Set.fromList (map unreadKey ranked))
  }
  where
    ranked = sortOn (\(i, e) -> (eventRank e, i)) (Map.elems order)
    -- Keep the ends of calls without a start. We may get the start later.
    endedOnly = Map.withoutKeys (threadEnded t) (Map.keysSet (threadEffective t))

-- | Drop the events before this one, but remember the unread messages of a
-- linked device.
trimmedFrom :: (Event -> Bool) -> Key -> Thread -> Thread
trimmedFrom sinceLinking from t
  | Map.null dropped = t
  | otherwise = rewindowed kept (Map.restrictKeys (threadEffective t) (Set.fromList (map fst (Map.elems kept)))) False
      (remembered sinceLinking (Map.elems dropped) t)
  where (dropped, kept) = Map.spanAntitone (< from) (threadOrder t)

unreadKey :: (EventId, Event) -> (Word64, ShortByteString)
unreadKey (EventId i, e) = (eventRank e, toShort i)

-- | Remember which of these events count as unread. 'rewindowed' forgets the
-- ones in the window again.
remembered :: (Event -> Bool) -> [(EventId, Event)] -> Thread -> Thread
remembered sinceLinking events t = t
  { threadUnread = Set.union (threadUnread t) (Set.fromList (map unreadKey (filter (counted sinceLinking ended) events)))
  , threadEnded = Map.withoutKeys ended (Set.fromList (map fst events)) }
  where ended = Map.union (Map.fromList (endings events)) (threadEnded t)

-- | Forget the messages up to the rank that the user has read on any device.
readUpTo :: Maybe Word64 -> Thread -> Thread
readUpTo Nothing t     = t
readUpTo (Just rank) t = t { threadUnread = Set.dropWhileAntitone ((<= rank) . fst) (threadUnread t) }

-- | Count all messages above the rank of the last read mark.
unreadCount :: (Event -> Bool) -> Maybe Word64 -> Thread -> Int
unreadCount sinceLinking rank t = Set.size (threadUnread (readUpTo rank t))
  + length (filter (counted sinceLinking (threadEnded t)) (takeWhile ((> rank) . Just . eventRank . snd) (newestFirst t)))

-- | Check if an event counts as unread until the user reads it. This is only the
-- case for messages, files, and missed calls from others.
counted :: (Event -> Bool) -> Map EventId (Maybe Word64, Bool) -> (EventId, Event) -> Bool
counted sinceLinking ended (i, e) = sinceLinking e && case eventContent e of
  Received {}              -> True
  ReceivedPrivately {}     -> True
  File _ _ _ _ incoming _  -> incoming
  CallStarted _ incoming _ -> incoming && Map.lookup i ended == Just (Nothing, False)
  _                        -> False

-- | Get the duration of each ended call and whether we declined it.
endings :: [(EventId, Event)] -> [(EventId, (Maybe Word64, Bool))]
endings events = [(i, (d, declined)) | (_, e) <- events, CallEnded i d (Since declined) <- [eventContent e]]

-- | Prepend a page of older keyed events from storage and record whether the
-- page includes the graph start.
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
