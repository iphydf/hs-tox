{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Profile for an account on another device (the home). We sync a replica over
-- Tox, derive screens from synced events, and turn user actions into events.
module Tox.Client.Linked
  ( Linked (..)
  , newLinked
  , loadedLinked
  , deviceName
  , homeKey
  , accountKey
  , homeKeyOf
  , accountState
  , liveFacts
  , inSession
  , answering
  , homeOnline
  , homeOffline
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
  , toFold
  , accountRead
  , eventTime
  , fromMillis
  , toMillis
  ) where

import qualified Data.ByteString        as BS
import qualified Data.ByteString.Base16 as Base16
import           Data.Either            (fromRight)
import           Data.Int               (Int64)
import           Data.List              (sortOn)
import           Data.Map.Strict        (Map)
import qualified Data.Map.Strict        as Map
import           Data.Set               (Set)
import qualified Data.Set               as Set
import           Data.Text              (Text)
import qualified Data.Text              as Text
import qualified Data.Text.Encoding     as Text
import           Data.Time              (UTCTime)
import           Data.Time.Clock.POSIX  (posixSecondsToUTCTime,
                                         utcTimeToPOSIXSeconds)
import           Data.Word              (Word64)

import           Tox.Sync.Account       (AccountState, accountOf, applyEvent)
import qualified Tox.Sync.Event         as Event
import           Tox.Sync.Event         (Content, Event)
import           Tox.Sync.Fact          (Facts)
import qualified Tox.Sync.Frame         as Frame
import           Tox.Sync.Id
import qualified Tox.Sync.Index         as Index
import           Tox.Sync.Protocol      (CallAction, SessionMessage (..),
                                         decodeMessage, encodeMessage, hello)
import qualified Tox.Sync.Replica       as Replica
import           Tox.Sync.Session       (Reading, reading)
import           Tox.Sync.Setting       (nearestTime, timeMillis)
import           Tox.Sync.Store         (EventStore, storeGraphs)

import           Tox.Client.Thread      (Key, Thread, reread, threadFrom,
                                         threadIn, threadOrder, threadWith)

data Linked = Linked
  { linkedHome     :: Text
    -- ^ Home's Tox address in hex.
  , linkedPairing  :: Maybe Text
    -- ^ Pairing friend request, until the home answers.
  , linkedSince    :: UTCTime
    -- ^ Messages from before the link aren't new here.
  , linkedDevice   :: Text
    -- ^ The name the user gave this device. Empty if the user gave none.
  , linkedReplica  :: Replica.Replica
  , linkedAccount  :: AccountState
  , linkedIncoming :: Frame.Reassembler
  , linkedWanted   :: Set BlobId
    -- ^ Blobs we asked the home for in this session.
  , linkedMissing  :: Set BlobId
    -- ^ Blobs that the home doesn't have, or sent the wrong bytes for (this
    -- session).
  , linkedLooked   :: Set BlobId
    -- ^ Blobs we looked for here since the app started.
  , linkedHave     :: Map BlobId FilePath
  , linkedTraffic  :: Map Text Int
    -- ^ Count of sync messages by direction and kind since startup (for loop
    -- detection).
  , linkedThreads  :: Map GraphId Thread
    -- ^ The thread of each graph, updated as events arrive.
  , linkedEarlier  :: Set GraphId
    -- ^ Chats that the user scrolled back in while the home was still
    -- answering about them.
  , linkedFrom     :: Map GraphId (Maybe Key, Int)
    -- ^ The oldest entry shown in the open chat (Nothing for the newest
    -- page), and how many older entries we still need to show.
  , linkedStale    :: Map GraphId [(EventId, Event)]
    -- ^ The threads we read again from storage. Events that come meanwhile
    -- wait here.
  , linkedToRead   :: Map GraphId Int
    -- ^ Stale threads not asked for yet. Each reads as many events as the
    -- window had, plus the new ones that made it stale.
  , linkedTaken    :: Int
    -- ^ The number of events in this update that the threads took already.
  , linkedFolding  :: Bool
    -- ^ We asked for the account folded from storage.
  , linkedRefold   :: Bool
    -- ^ The account has events we couldn't apply to it, so it has to be
    -- folded again.
  }

-- | Compares heads, not events (events never change, so same heads means
-- same events).
instance Eq Linked where
  a == b = linkedHome a == linkedHome b && linkedPairing a == linkedPairing b && linkedSince a == linkedSince b
    && linkedDevice a == linkedDevice b
    && inSession a == inSession b && liveFacts a == liveFacts b && heads a == heads b
    && linkedWanted a == linkedWanted b && linkedMissing a == linkedMissing b && linkedLooked a == linkedLooked b && linkedHave a == linkedHave b
    where heads = Index.allHeads . Replica.replicaIndex . linkedReplica

instance Show Linked where
  show l = "Linked " <> show (linkedHome l)

newLinked :: Text -> Maybe Text -> UTCTime -> PublicKey -> EventStore -> Linked
newLinked home pairing since device store =
  (loadedLinked home pairing since (Replica.newReplica device (homeKeyOf home) store) (accountOf (accountGraph (homeKeyOf home)) store) threads)
  where threads = Map.fromList [(g, threadIn g store) | g <- storeGraphs store]

-- | Load a linked profile from storage: the replica with the index of the
-- events, the account folded from them, and the windows of the threads.
loadedLinked :: Text -> Maybe Text -> UTCTime -> Replica.Replica -> AccountState -> Map GraphId Thread -> Linked
loadedLinked home pairing since replica account threads = Linked
  { linkedHome = home
  , linkedPairing = pairing
  , linkedSince = since
  , linkedDevice = ""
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

-- | Get the name of this device: the one the user gave, or else the one
-- passed here.
deviceName :: Text -> Linked -> Text
deviceName own l = if Text.null (linkedDevice l) then own else linkedDevice l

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

-- | Get the facts that the home says are live now, while in session.
liveFacts :: Linked -> Facts
liveFacts = Replica.replicaLive . linkedReplica

inSession :: Linked -> Bool
inSession = Replica.replicaSession . linkedReplica

homeOnline :: Linked -> [BS.ByteString]
homeOnline _ = Frame.frames (encodeMessage hello)

homeOffline :: Linked -> Linked
homeOffline l = l { linkedReplica = Replica.offline (linkedReplica l), linkedIncoming = Frame.reassembler, linkedWanted = Set.empty
                  , linkedMissing = Set.empty, linkedEarlier = Set.empty }

-- | Check if the home is still answering what we asked about a graph.
answering :: GraphId -> Linked -> Bool
answering g = Map.member g . Replica.replicaAsking . linkedReplica

-- | Take a packet from the home. Return the packets to answer with, the reads
-- to answer with, and the blobs that the home asks for.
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

-- | Count a sync message by its kind, without showing the rest (derived 'Show'
-- is lazy).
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

-- | Write a new event by us, with the packets for the home.
author :: GraphId -> UTCTime -> Content -> Linked -> (EventId, [BS.ByteString], Linked)
author graph time content l = (i, concatMap (Frame.frames . encodeMessage) pushed, refreshed l { linkedReplica = replica })
  where (i, _, pushed, replica) = Replica.author graph (nearestTime (toMillis time)) content (linkedReplica l)

-- | Ask the home for the page before the oldest events we have of a
-- conversation.
older :: GraphId -> Linked -> ([BS.ByteString], Linked)
older g l = (concatMap (Frame.frames . encodeMessage) messages, l { linkedReplica = replica })
  where (messages, replica) = Replica.older g (linkedReplica l)

-- | Get the events taken or made in this update, in that order.
added :: Linked -> [(EventId, Event, BS.ByteString)]
added = Index.added . Replica.replicaIndex . linkedReplica

-- | Forget the events of the last update. Each update starts with this.
withoutAdded :: Linked -> Linked
withoutAdded l = l { linkedReplica = replica { Replica.replicaIndex = Index.withoutAdded (Replica.replicaIndex replica) }, linkedTaken = 0 }
  where replica = linkedReplica l

-- | Get the stale threads to read again and how many events of each. We then
-- count them as asked for.
toRead :: Linked -> ([(GraphId, Int)], Linked)
toRead l = (Map.toList (linkedToRead l), l { linkedToRead = Map.empty })

-- | Update the threads and the account with the new events. They usually
-- come after all the events we had in their graph. When they don't, the
-- thread is read again from storage.
refreshed :: Linked -> Linked
refreshed l = l { linkedThreads = threads, linkedStale = stale, linkedToRead = asking, linkedAccount = account
                 , linkedRefold = refold, linkedTaken = length new }
  where
    g = Replica.replicaAccount (linkedReplica l)
    new = added l
    byGraph = Map.fromListWith (flip (++)) [(Event.eventGraph e, [(i, e)]) | (i, e, _) <- drop (linkedTaken l) new]
    (threads, stale, asking) = foldl (taking l) (linkedThreads l, linkedStale l, linkedToRead l) (Map.toList byGraph)
    -- Events after all we had apply on top. Others need the account folded
    -- again from storage.
    (account, refold) = case Map.lookup g byGraph of
      Nothing -> (linkedAccount l, linkedRefold l)
      Just mine
        | Map.notMember g stale && not (linkedFolding l || linkedRefold l) ->
            (foldl (\s (i, e) -> applyEvent i (Event.eventContent e) s) (linkedAccount l) (sortOn (\(i, e) -> (Event.eventRank e, i)) mine), False)
        | otherwise -> (linkedAccount l, True)

-- | Add new events of a graph to the thread, or wait for the thread from
-- storage.
taking :: Linked -> (Map GraphId Thread, Map GraphId [(EventId, Event)], Map GraphId Int) -> (GraphId, [(EventId, Event)])
       -> (Map GraphId Thread, Map GraphId [(EventId, Event)], Map GraphId Int)
taking l (threads, stale, asking) (g, es)
  | Just since <- Map.lookup g stale = (threads, Map.insert g (since ++ es) stale, asking)
  | otherwise = case Map.lookup g threads of
      Nothing -> (Map.insert g (threadFrom g es) threads, stale, asking)
      Just t -> case threadWith (have l) es t of
        Just t' -> (Map.insert g t' threads, stale, asking)
        Nothing -> (threads, Map.insert g [] stale, Map.insertWith max g (Map.size (threadOrder t) + length es) asking)

have :: Linked -> EventId -> Bool
have l i = Index.member i (Replica.replicaIndex (linkedReplica l))

-- | Check if we should ask for the account folded from storage now. We then
-- count it as asked for. One fold at a time: events that come meanwhile ask
-- for another.
toFold :: Linked -> (Maybe GraphId, Linked)
toFold l
  | linkedRefold l && not (linkedFolding l) = (Just (Replica.replicaAccount (linkedReplica l)), l { linkedFolding = True, linkedRefold = False })
  | otherwise = (Nothing, l)

-- | Take the account folded from storage.
accountRead :: AccountState -> Linked -> Linked
accountRead state l = l { linkedAccount = state, linkedFolding = False }

-- | Take the newest events of a stale thread from storage. Each comes with
-- its key. The flag says whether the page reaches back to the first event.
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
