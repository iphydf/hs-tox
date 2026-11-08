{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE StrictData #-}
-- | Outgoing messages in flight: parts queued in Tox and parts confirmed by
-- the friend. Calling 'send' again only sends the remaining parts.
module Tox.Client.Outgoing
  ( Report (..)
  , Outgoing
  , newOutgoing
  , send
  , receipt
  , friendGone
  , flush
  ) where

import           Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_,
                                          newMVar)
import           Data.Map.Strict         (Map)
import qualified Data.Map.Strict         as Map
import           Data.Text               (Text)
import           Data.Time               (UTCTime)
import           Data.Word               (Word32)
import qualified Tox.Client.Toxcore      as Tox
import           Tox.Crypto.Core.Key     (PublicKey)

import           Tox.Client.Messages     (parts)
import           Tox.Client.Types

data Report
  = Delivering ContactId MessageId Delivery
  | Confirmed ContactId MessageId Int UTCTime
    -- ^ Number of confirmed message parts.
  deriving (Eq, Show)

data Progress = Progress
  { prContact   :: ContactId
  , prKind      :: Tox.MessageType
  , prText      :: Text
  , prConfirmed :: Int
  , prHeld      :: Int
    -- ^ In-flight parts awaiting Tox receipts.
  , prUnsent    :: Bool
    -- ^ The Tox send queue rejected the next part.
  }

data State = State
  { stMessages :: Map (PublicKey, MessageId) Progress
  , stReceipts :: Map (PublicKey, Word32) MessageId
  }

newtype Outgoing = Outgoing (MVar State)

newOutgoing :: IO Outgoing
newOutgoing = Outgoing <$> newMVar (State Map.empty Map.empty)

-- | Send all unconfirmed message parts to Tox starting after the known
-- confirmed count.
send :: Tox.Tox -> Outgoing -> ContactId -> PublicKey -> MessageId -> Tox.MessageType -> Text -> Int -> IO [Report]
send tox (Outgoing v) cid pk i kind text confirmed = modifyMVar v $ \st -> do
  let known = Map.lookup (pk, i) (stMessages st)
      p = maybe (Progress cid kind text confirmed 0 False)
            (\q -> q { prConfirmed = max confirmed (prConfirmed q) }) known
      all' = parts text
  (p', receipts) <- go p [] (drop (prConfirmed p + prHeld p) all')
  let taken = prConfirmed p' + prHeld p' == length all'
  pure ( st { stMessages = Map.insert (pk, i) p' (stMessages st)
            , stReceipts = foldr (\r -> Map.insert (pk, r) i) (stReceipts st) receipts }
       , [Delivering cid i Sent | taken, not (null receipts), prConfirmed p' < length all'] )
  where
    go p receipts [] = pure (p { prUnsent = False }, receipts)
    go p receipts (part : rest) = Tox.friendSendMessage tox pk kind part >>= \case
      Right r -> go p { prHeld = prHeld p + 1 } (r : receipts) rest
      Left Tox.SendQueueFull -> pure (p { prUnsent = True }, receipts)
      Left _ -> pure (p { prUnsent = False }, receipts)

-- | Record a read receipt and report the updated count of confirmed parts.
receipt :: Outgoing -> UTCTime -> PublicKey -> Word32 -> IO [Report]
receipt (Outgoing v) now pk r = modifyMVar v $ \st -> case Map.lookup (pk, r) (stReceipts st) of
  Nothing -> pure (st, [])
  Just i -> case Map.lookup (pk, i) (stMessages st) of
    Nothing -> pure (st { stReceipts = Map.delete (pk, r) (stReceipts st) }, [])
    Just p -> do
      let p' = p { prConfirmed = prConfirmed p + 1, prHeld = prHeld p - 1 }
          finished = prConfirmed p' >= length (parts (prText p'))
      pure ( st { stReceipts = Map.delete (pk, r) (stReceipts st)
                , stMessages = (if finished then Map.delete else (`Map.insert` p')) (pk, i) (stMessages st) }
           , [Confirmed (prContact p) i (prConfirmed p') now] )

-- | Drop queued message parts for an offline friend because Tox clears them
-- too.
friendGone :: Outgoing -> PublicKey -> IO ()
friendGone (Outgoing v) pk = modifyMVar_ v $ \st -> pure st
  { stMessages = Map.mapWithKey (\(p, _) m -> if p == pk then m { prHeld = 0, prUnsent = False } else m) (stMessages st)
  , stReceipts = Map.filterWithKey (\(p, _) _ -> p /= pk) (stReceipts st)
  }

-- | Retry parts deferred by a full send queue.
flush :: Tox.Tox -> Outgoing -> IO [Report]
flush tox o@(Outgoing v) = do
  unsent <- modifyMVar v $ \st -> pure (st, [ (key, p) | (key, p) <- Map.toList (stMessages st), prUnsent p ])
  concat <$> mapM (\((pk, i), p) -> send tox o (prContact p) pk i (prKind p) (prText p) 0) unsent
