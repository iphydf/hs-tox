{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Profile for an account on another device (the home). We sync a replica over
-- Tox, derive screens from synced events, and turn user actions into events.
module Tox.Client.Linked
  ( Linked (..)
  , newLinked
  , loadedLinked
  , deviceName
  , onHost
  , homeName
  , homeKey
  , accountKey
  , homeKeyOf
  , accountState
  , liveFacts
  , inSession
  , answering
  , homeOnline
  , homeOffline
  , restarted
  , receivePacket
  , linkedHolds
  , wantBlob
  , lookForBlob
  , blobMissing
  , blobHere
  , noBlob
  , callAction
  , author
  , older
  , added
  , withoutAdded
  , toRead
  , threadRead
  , sinceLinking
  , toFold
  , accountRead
  , readRank
  , markRead
  , eventTime
  , fromMillis
  , toMillis
  ) where

import           Control.Monad          (mfilter)
import qualified Data.ByteString        as BS
import qualified Data.ByteString.Base16 as Base16
import           Data.Either            (fromRight)
import           Data.Int               (Int64)
import           Data.List              (sortOn)
import           Data.Map.Strict        (Map)
import qualified Data.Map.Strict        as Map
import           Data.Maybe             (fromMaybe)
import           Data.Set               (Set)
import qualified Data.Set               as Set
import           Data.Text              (Text)
import qualified Data.Text              as Text
import qualified Data.Text.Encoding     as Text
import           Data.Time              (UTCTime)
import           Data.Time.Clock.POSIX  (posixSecondsToUTCTime,
                                         utcTimeToPOSIXSeconds)
import           Data.Word              (Word64)

import qualified Tox.Sync.Account       as Account
import           Tox.Sync.Account       (AccountState, Description (..),
                                         accountDescriptions, accountDevices,
                                         accountOf, applyEvent)
import qualified Tox.Sync.Event         as Event
import           Tox.Sync.Event         (Content, Event)
import           Tox.Sync.Fact          (Facts)
import qualified Tox.Sync.Frame         as Frame
import           Tox.Sync.Id
import qualified Tox.Sync.Index         as Index
import           Tox.Sync.Protocol      (CallAction, ReadMark (ReadMark),
                                         SessionMessage (..), decodeMessage,
                                         encodeMessage, hello)
import qualified Tox.Sync.Replica       as Replica
import           Tox.Sync.Session       (Reading, reading)
import           Tox.Sync.Setting       (nearestTime, timeMillis)
import           Tox.Sync.Store         (EventStore, storeGraphs)

import           Tox.Client.Thread      (Key, Thread, remembered, reread,
                                         threadFrom, threadIn, threadOrder,
                                         threadWith)
import           Tox.Client.Types       (Connection (..))

data Linked = Linked
  { linkedHome     :: Text
    -- ^ Home's Tox address in hex.
  , linkedPairing  :: Maybe Text
    -- ^ Pending pairing request awaiting a home response.
  , linkedSince    :: UTCTime
    -- ^ Messages older than this linking time aren't treated as unread.
  , linkedDevice   :: Text
    -- ^ User-chosen name for this device, or empty if unset.
  , linkedTox      :: Connection
    -- ^ The connection of this device, not of the account.
  , linkedReplica  :: Replica.Replica
  , linkedAccount  :: AccountState
  , linkedIncoming :: Frame.Reassembler
  , linkedWanted   :: Set BlobId
    -- ^ Blobs we asked the home for in this session.
  , linkedMissing  :: Set BlobId
    -- ^ Blobs missing from the home or returning invalid bytes in this session.
  , linkedLooked   :: Set BlobId
    -- ^ Blobs we already checked locally since startup.
  , linkedHave     :: Map BlobId FilePath
  , linkedTraffic  :: Map Text Int
    -- ^ Count of sync messages by direction and kind since startup (for loop
    -- detection).
  , linkedThreads  :: Map GraphId Thread
    -- ^ Event thread per graph, updated as events arrive.
  , linkedEarlier  :: Set GraphId
    -- ^ Chats scrolled back during an active home query.
  , linkedFrom     :: Map GraphId (Maybe Key, Int)
    -- ^ The oldest entry shown in the open chat (Nothing for the newest
    -- page), and how many older entries we still need to show.
  , linkedStale    :: Map GraphId [(EventId, Event)]
    -- ^ Threads being reloaded from storage. Queue incoming events here during
    -- the reload.
  , linkedToRead   :: Map GraphId Int
    -- ^ Stale threads awaiting reload. Read the previous window count plus the
    -- new events.
  , linkedTaken    :: Int
    -- ^ Number of events in this update already applied to the threads.
  , linkedFolding  :: Bool
    -- ^ True while an account fold from storage is in progress.
  , linkedRefold   :: Bool
    -- ^ True if unapplied account events require a full refold.
  }

-- | Compare heads rather than events. Immutable events guarantee identical
-- history for equal heads.
instance Eq Linked where
  a == b = linkedHome a == linkedHome b && linkedPairing a == linkedPairing b && linkedSince a == linkedSince b
    && linkedDevice a == linkedDevice b && linkedTox a == linkedTox b
    && inSession a == inSession b && liveFacts a == liveFacts b && heads a == heads b
    && linkedWanted a == linkedWanted b && linkedMissing a == linkedMissing b && linkedLooked a == linkedLooked b && linkedHave a == linkedHave b
    where heads = Index.allHeads . Replica.replicaIndex . linkedReplica

instance Show Linked where
  show l = "Linked " <> show (linkedHome l)

newLinked :: Text -> Maybe Text -> UTCTime -> PublicKey -> EventStore -> Linked
newLinked home pairing since device store =
  (loadedLinked home pairing since (Replica.newReplica device (homeKeyOf home) store) (accountOf (accountGraph (homeKeyOf home)) store) threads)
  where threads = Map.fromList [(g, threadIn g store) | g <- storeGraphs store]

-- | Construct a linked profile from stored state: the replica (with its event
-- index), the folded account state, and the thread windows.
loadedLinked :: Text -> Maybe Text -> UTCTime -> Replica.Replica -> AccountState -> Map GraphId Thread -> Linked
loadedLinked home pairing since replica account threads = Linked
  { linkedHome = home
  , linkedPairing = pairing
  , linkedSince = since
  , linkedDevice = ""
  , linkedTox = Offline
  , linkedReplica = replica
  , linkedAccount = account
  , linkedIncoming = Frame.reassembler
  , linkedWanted = Set.empty
  , linkedMissing = Set.empty
  , linkedLooked = Set.empty
  , linkedHave = Map.empty
  , linkedTraffic = Map.empty
  , linkedThreads = threads
  , linkedEarlier = Set.empty
  , linkedFrom = Map.empty
  , linkedStale = Map.empty
  , linkedToRead = Map.empty
  , linkedTaken = 0
  , linkedFolding = False
  , linkedRefold = False
  }

-- | Return the configured device name or the fallback argument if unset.
deviceName :: Text -> Linked -> Text
deviceName own l = if Text.null (linkedDevice l) then own else linkedDevice l

-- | Name the app and the computer of a device, such as "hTox on Pixel 9".
onHost :: Description -> Text
onHost d = descriptionApp d <> if Text.null (descriptionHost d) then "" else " on " <> descriptionHost d

-- | Return the name of the home device, or an empty text if we don't know it yet.
homeName :: Linked -> Text
homeName l = fromMaybe (Map.findWithDefault "" (homeKey l) (accountDevices account))
  (mfilter (not . Text.null) (onHost <$> Map.lookup (homeKey l) (accountDescriptions account)))
  where account = linkedAccount l

homeKeyOf :: Text -> PublicKey
homeKeyOf = PublicKey . fromRight BS.empty . Base16.decode . Text.encodeUtf8 . Text.take 64

-- | Get the key of the home. The home runs the account on Tox, so this is also
-- the account key.
homeKey :: Linked -> PublicKey
homeKey = homeKeyOf . linkedHome

accountKey :: Linked -> PublicKey
accountKey = homeKey

accountState :: Linked -> AccountState
accountState = linkedAccount

-- | Return live facts reported by the home during the current session.
liveFacts :: Linked -> Facts
liveFacts = Replica.replicaLive . linkedReplica

-- | Return the highest known read rank for a graph (from both legacy
-- 'ReadUpTo' events and live 'Read' marks).
readRank :: GraphId -> Linked -> Maybe Word64
readRank g l =
  case (fst <$> Map.lookup g (Account.accountRead (linkedAccount l)), fst <$> Map.lookup g (Replica.replicaRead (linkedReplica l))) of
    (Just a, Just b) -> Just (max a b)
    (a, b)           -> maybe b Just a

-- | Advance a read mark on this linked device and return 'Read' packets for the
-- home if in a session.
markRead :: ReadMark -> Linked -> ([BS.ByteString], Linked)
markRead (ReadMark g rank eid) l =
  let (msgs, replica) = Replica.markRead g rank eid (linkedReplica l)
      traffic = foldr (counted "out") (linkedTraffic l) msgs
  in (concatMap (Frame.frames . encodeMessage) msgs, l { linkedReplica = replica, linkedTraffic = traffic })

inSession :: Linked -> Bool
inSession = Replica.replicaSession . linkedReplica

homeOnline :: Linked -> [BS.ByteString]
homeOnline _ = Frame.frames (encodeMessage hello)

homeOffline :: Linked -> Linked
homeOffline l = l { linkedReplica = Replica.offline (linkedReplica l), linkedIncoming = Frame.reassembler, linkedWanted = Set.empty
                  , linkedMissing = Set.empty, linkedEarlier = Set.empty }

-- | Start a new session with the home. We keep what it told us until it answers.
restarted :: Linked -> Linked
restarted l = gone { linkedReplica = (linkedReplica gone) { Replica.replicaSession = True } }
  where gone = homeOffline l

-- | Check if a graph query to the home is still pending.
answering :: GraphId -> Linked -> Bool
answering g = Map.member g . Replica.replicaAsking . linkedReplica

-- | Handle a packet from the home. Returns reply packets, storage reads to
-- serve, and blob IDs requested by the home.
receivePacket :: BS.ByteString -> Linked -> ([BS.ByteString], [Reading], [BlobId], Linked)
receivePacket packet l = case Frame.push packet (linkedIncoming l) of
  Left (_, incoming) -> ([], [], [], l { linkedIncoming = incoming })
  Right (Nothing, incoming) -> ([], [], [], l { linkedIncoming = incoming })
  Right (Just bytes, incoming) -> case decodeMessage bytes of
    Right (Just (WantBlob blob)) -> ([], [], [blob], l { linkedIncoming = incoming })
    Right (Just (NoBlob blob)) -> ([], [], [], blobMissing blob l { linkedIncoming = incoming })
    Right (Just message)
      | inSession l, Just r <- reading message ->
          ([], [r], [], l { linkedIncoming = incoming, linkedTraffic = counted "in" message (linkedTraffic l) })
    Right (Just message) ->
      let (replies, replica) = Replica.received message (linkedReplica l)
          traffic = foldr (counted "out") (counted "in" message (linkedTraffic l)) replies
          l' = l { linkedIncoming = incoming, linkedReplica = replica, linkedTraffic = traffic }
          -- Finish pairing when the home starts a session.
          paired = case message of
            Hello {} -> l' { linkedPairing = Nothing }
            _        -> l'
      in (concatMap (Frame.frames . encodeMessage) replies, [], [], refreshed paired)
    _ -> ([], [], [], l { linkedIncoming = incoming })

-- | Count sync messages by type. Avoid evaluating fields because derived 'Show'
-- is lazy.
counted :: Text -> SessionMessage -> Map Text Int -> Map Text Int
counted direction message = Map.insertWith (+) (direction <> " " <> Text.pack (takeWhile (/= ' ') (show message))) 1

-- | Count the items in the linked state and the messages sent, for the debug
-- screen.
linkedHolds :: Linked -> [(Text, Int)]
linkedHolds l =
  [ ("sync events", Index.indexedCount index)
  , ("sync event bytes", Index.indexedByteCount index)
  , ("sync blobs wanted", Set.size (linkedWanted l))
  , ("sync blobs missing", Set.size (linkedMissing l))
  , ("sync blobs looked for", Set.size (linkedLooked l))
  , ("sync blobs here", Map.size (linkedHave l))
  ]
  ++ [ ("sync " <> kind, n) | (kind, n) <- Map.toList (linkedTraffic l) ]
  where index = Replica.replicaIndex (linkedReplica l)

blobMissing :: BlobId -> Linked -> Linked
blobMissing blob l = l { linkedMissing = Set.insert blob (linkedMissing l) }

wantBlob :: BlobId -> Linked -> ([BS.ByteString], Linked)
wantBlob blob l = (Frame.frames (encodeMessage (WantBlob blob)), l { linkedWanted = Set.insert blob (linkedWanted l) })

lookForBlob :: BlobId -> Linked -> Linked
lookForBlob blob l = l { linkedLooked = Set.insert blob (linkedLooked l) }

blobHere :: BlobId -> FilePath -> Linked -> Linked
blobHere blob path l = l { linkedHave = Map.insert blob path (linkedHave l) }

callAction :: PublicKey -> CallAction -> [BS.ByteString]
callAction friend = Frame.frames . encodeMessage . Call friend

noBlob :: BlobId -> [BS.ByteString]
noBlob = Frame.frames . encodeMessage . NoBlob

-- | Author a local event and return the packets for the home.
author :: GraphId -> UTCTime -> Content -> Linked -> (EventId, [BS.ByteString], Linked)
author graph time content l = (i, concatMap (Frame.frames . encodeMessage) pushed, refreshed l { linkedReplica = replica })
  where (i, _, pushed, replica) = Replica.author graph (nearestTime (toMillis time)) content (linkedReplica l)

-- | Request the previous event page for a conversation from the home.
older :: GraphId -> Linked -> ([BS.ByteString], Linked)
older g l = (concatMap (Frame.frames . encodeMessage) messages, l { linkedReplica = replica })
  where (messages, replica) = Replica.older g (linkedReplica l)

-- | Return events received or created in this update, in order.
added :: Linked -> [(EventId, Event, BS.ByteString)]
added = Index.added . Replica.replicaIndex . linkedReplica

-- | Clear the events recorded during the previous update. Each update starts
-- with this.
withoutAdded :: Linked -> Linked
withoutAdded l = l { linkedReplica = replica { Replica.replicaIndex = Index.withoutAdded (Replica.replicaIndex replica) }, linkedTaken = 0 }
  where replica = linkedReplica l

-- | Drain the stale threads waiting to be reloaded, along with the requested
-- event count for each.
toRead :: Linked -> ([(GraphId, Int)], Linked)
toRead l = (Map.toList (linkedToRead l), l { linkedToRead = Map.empty })

-- | Apply new events to the threads and account state. Usually they follow all
-- existing events in the graph; otherwise, we reload the thread from storage.
refreshed :: Linked -> Linked
refreshed l = l { linkedThreads = threads, linkedStale = stale, linkedToRead = asking, linkedAccount = account
                 , linkedRefold = refold, linkedTaken = length new }
  where
    g = Replica.replicaAccount (linkedReplica l)
    new = added l
    byGraph = Map.fromListWith (flip (++)) [(Event.eventGraph e, [(i, e)]) | (i, e, _) <- drop (linkedTaken l) new]
    (threads, stale, asking) = foldl (taking l) (linkedThreads l, linkedStale l, linkedToRead l) (Map.toList byGraph)
    -- Events following all existing ones apply directly. Others require
    -- refolding the account from storage.
    (account, refold) = case Map.lookup g byGraph of
      Nothing -> (linkedAccount l, linkedRefold l)
      Just mine
        | Map.notMember g stale && not (linkedFolding l || linkedRefold l) ->
            (foldl (\s (i, e) -> applyEvent i (Event.eventContent e) s) (linkedAccount l) (sortOn (\(i, e) -> (Event.eventRank e, i)) mine), False)
        | otherwise -> (linkedAccount l, True)

-- | Append new graph events to the thread, or queue them until the thread is
-- reloaded from storage.
taking :: Linked -> (Map GraphId Thread, Map GraphId [(EventId, Event)], Map GraphId Int) -> (GraphId, [(EventId, Event)])
       -> (Map GraphId Thread, Map GraphId [(EventId, Event)], Map GraphId Int)
taking l (threads, stale, asking) (g, es)
  | Just since <- Map.lookup g stale = (threads, Map.insert g (since ++ es) stale, asking)
  | otherwise = case Map.lookup g threads of
      Nothing -> (Map.insert g (threadFrom g es) threads, stale, asking)
      Just t -> case threadWith (have l) es t of
        Just t' -> (Map.insert g t' threads, stale, asking)
        -- Some of the events may be older than the page that we'll read.
        Nothing -> ( Map.insert g (remembered (sinceLinking l) es t) threads, Map.insert g [] stale
                   , Map.insertWith max g (Map.size (threadOrder t) + length es) asking )

-- | Check if an event is from after we linked this device. The user could read
-- the ones before on other devices, so we don't count them as unread.
sinceLinking :: Linked -> Event -> Bool
sinceLinking l e = eventTime e >= linkedSince l

have :: Linked -> EventId -> Bool
have l i = Index.member i (Replica.replicaIndex (linkedReplica l))

-- | Return the account graph ID if we should request a refold from storage
-- now, and mark the fold in progress. Only one fold runs at a time; events
-- arriving in the meantime schedule another.
toFold :: Linked -> (Maybe GraphId, Linked)
toFold l
  | linkedRefold l && not (linkedFolding l) = (Just (Replica.replicaAccount (linkedReplica l)), l { linkedFolding = True, linkedRefold = False })
  | otherwise = (Nothing, l)

-- | Apply the account state folded from storage.
accountRead :: AccountState -> Linked -> Linked
accountRead state l = l { linkedAccount = state, linkedFolding = False }

-- | Apply the newest keyed events of a stale thread loaded from storage. The
-- 'Bool' indicates whether the page reaches the first event in the graph.
threadRead :: GraphId -> [(Key, (EventId, Event))] -> Bool -> Linked -> Linked
threadRead g page first l = case Map.lookup g (linkedThreads l) of
  Nothing -> l
  Just t ->
    let since = [e | e@(i, _) <- Map.findWithDefault [] g (linkedStale l), Set.notMember i (Set.fromList [j | (_, (j, _)) <- page])]
        l' = l { linkedStale = Map.delete g (linkedStale l) }
    in snd3 (taking l' (Map.insert g (reread page first t) (linkedThreads l'), linkedStale l', linkedToRead l') (g, since)) l'
  where snd3 (threads, stale, asking) l' = l' { linkedThreads = threads, linkedStale = stale, linkedToRead = asking }

eventTime :: Event -> UTCTime
eventTime = fromMillis . timeMillis . Event.eventTime

fromMillis :: Int64 -> UTCTime
fromMillis ms = posixSecondsToUTCTime (fromIntegral ms / 1000)

toMillis :: UTCTime -> Int64
toMillis t = round (utcTimeToPOSIXSeconds t * 1000)
