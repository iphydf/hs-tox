{-# LANGUAGE StrictData #-}
-- | TCP with CUBIC (RFC 9438) and selective acknowledgements. Slow start ends
-- when the queue grows. Most operating systems do this.
--
-- This only counts bytes and doesn't know the data.
module Tox.Simulation.Tcp
  ( -- * Sending
    Sender
  , newSender
  , write
  , ready
  , alarm
  , ring
  , acknowledged
  , unconfirmed
  , segmentSize
    -- * Receiving
  , Receiver
  , newReceiver
  , arrived
  , overdue
  , received
  , Ack (..)
  , patience
  ) where

import           Data.IntMap.Strict  (IntMap)
import qualified Data.IntMap.Strict  as IntMap
import           Data.List           (partition)
import           Data.Maybe          (fromMaybe)
import           Tox.Simulation.Line (Time, ms, sec)

-- | Maximum size of a packet without headers.
segmentSize :: Int
segmentSize = 1448

-- | A range of bytes that is on its way.
data Flight = Flight
  { flightEnd   :: Int
  , flightLeft  :: Time
  , flightOrder :: Int
    -- ^ Index of the packet in the order of sending.
  , flightOnce  :: Bool
    -- ^ False if we sent it more than once.
  }

data Sender = Sender
  { written   :: Int
    -- ^ The bytes to send in total.
  , unsent    :: Int
    -- ^ Position of the next new byte.
  , flights   :: IntMap Flight
    -- ^ Packets by position of the first byte.
  , missing   :: IntMap Int
    -- ^ Lost ranges that we have to send again.
  , packets   :: Int
    -- ^ Total number of packets sent.
  , newest    :: Int
    -- ^ Index of the newest packet that arrived.
  , window    :: Double
    -- ^ How many packets may be on the way.
  , threshold :: Double
    -- ^ The slow start ends here.
  , recovered :: Int
    -- ^ We don't reduce the window again for packets before this one.
  , highest   :: Double
    -- ^ The window before the last loss.
  , epoch     :: Maybe (Time, Double)
    -- ^ Time and window at the end of the last recovery.
  , trips     :: Maybe (Double, Double, Double)
    -- ^ The average, the deviation and the shortest of the round trips.
  , roundEnds :: Int
    -- ^ The round ends when this packet arrives.
  , roundTrip :: Double
    -- ^ The shortest round trip in this round.
  , roundSeen :: Int
    -- ^ The round trips in this round.
  , quietFrom :: Time
    -- ^ Time of the last packet in any direction.
  , probes    :: Int
    -- ^ Number of retries since then.
  }

newSender :: Sender
newSender = Sender 0 0 IntMap.empty IntMap.empty 0 (-1) 10 (1 / 0) 0 0 Nothing Nothing 0 (1 / 0) 0 0 0

-- | Send so many more bytes.
write :: Int -> Sender -> Sender
write n s = s { written = written s + n }

-- | Get the number of unconfirmed bytes. This includes bytes that we haven't
-- sent yet.
unconfirmed :: Sender -> Int
unconfirmed s = written s - minimum (unsent s : [ from | Just (from, _) <- [IntMap.lookupMin (missing s)] ] ++ [ from | Just (from, _) <- [IntMap.lookupMin (flights s)] ])

-- | Get all packets that we can send now (first byte and end).
ready :: Time -> Sender -> ([(Int, Int)], Sender)
ready now = go []
  where
    go out s
      | fromIntegral (IntMap.size (flights s)) >= window s = (reverse out, s)
      | Just ((from, end), rest) <- IntMap.minViewWithKey (missing s) = send out from end False s { missing = rest }
      | unsent s < written s = let end = min (written s) (unsent s + segmentSize) in send out (unsent s) end True s { unsent = end }
      | otherwise = (reverse out, s)
    send out from end once s = go ((from, end) : out) (leave now from end once s)

leave :: Time -> Int -> Int -> Bool -> Sender -> Sender
leave now from end once s = s
  { flights = IntMap.insert from (Flight end now (packets s) once) (flights s)
  , packets = packets s + 1
  , quietFrom = now
  }

-- | When to call 'ring' if nothing arrives until then.
alarm :: Sender -> Maybe Time
alarm s
  | IntMap.null (flights s) = Nothing
  | probes s == 0 = Just (quietFrom s + max (ms 10) (2 * smooth) + (if IntMap.size (flights s) == 1 then ms 40 else 0))
  | otherwise = Just (quietFrom s + timeout * 2 ^ min 8 (probes s - 1))
  where
    (smooth, timeout) = case trips s of
      Just (average, deviation, _) -> (round average, max (ms 200) (round (average + 4 * deviation)))
      Nothing                      -> (sec 0.5, sec 1)

-- | Handle a timeout. We first send the last packet again, because the receiver
-- only reports a loss after a later packet. After that, we count everything as
-- lost.
ring :: Time -> Sender -> ([(Int, Int)], Sender)
ring now s
  | probes s == 0, Just (from, f) <- IntMap.lookupMax (flights s) =
      ([(from, flightEnd f)], (leave now from (flightEnd f) False s) { probes = 1 })
  | otherwise =
      let again = s { missing = IntMap.union (missing s) (IntMap.map flightEnd (flights s)), flights = IntMap.empty, window = 1
                    , threshold = if probes s == 1 then max 2 (window s * beta) else threshold s, highest = window s, epoch = Nothing, recovered = packets s }
          (out, s') = ready now again
      in (out, s' { probes = probes s + 1 })

beta, growth :: Double
beta = 0.7
growth = 0.4

-- | An acknowledgement for all bytes before a position and some ranges after
-- it.
data Ack = Ack
  { ackBefore :: Int
  , ackRanges :: [(Int, Int)]
  } deriving (Eq, Show)

acknowledged :: Time -> Ack -> Sender -> Sender
acknowledged now (Ack whole ranges) s0
  | IntMap.null came = s0 { missing = stillMissing }
  | otherwise = grown (length (IntMap.elems came)) (cut (measured s))
  where
    (old, later) = IntMap.partitionWithKey (\_ f -> flightEnd f <= whole) (flights s0)
    inside from end = any (\(a, b) -> a <= from && end <= b) ranges
    (reported, other) = IntMap.partitionWithKey (\from f -> inside from (flightEnd f)) later
    came = IntMap.union old reported
    stillMissing = IntMap.filterWithKey (\from end -> end > whole && not (inside from end)) (missing s0)
    latest = maximum (map flightOrder (IntMap.elems came))
    s = s0 { flights = other, missing = stillMissing, newest = max latest (newest s0), quietFrom = now, probes = 0 }
    -- The round trip of the newest packet that we sent once.
    trip = case [ (flightOrder f, now - flightLeft f) | f <- IntMap.elems came, flightOnce f ] of
      [] -> Nothing
      ts -> Just (fromIntegral (snd (maximum ts)))
    measured x = case trip of
      Nothing -> x
      Just t  ->
        let (average, deviation, shortest) = case trips x of
              Nothing        -> (t, t / 2, t)
              Just (a, d, m) -> (a + (t - a) / 8, d + (abs (t - a) - d) / 4, min m t)
            seen = roundSeen x + 1
            least = min t (roundTrip x)
            queueing = window x < threshold x && seen >= 8 && least >= shortest + max 4000 (min 16000 (shortest / 8))
            y = x { trips = Just (average, deviation, shortest), threshold = if queueing then window x else threshold x }
        in if latest >= roundEnds x then y { roundEnds = packets x, roundTrip = 1 / 0, roundSeen = 0 } else y { roundTrip = least, roundSeen = seen }
    -- A packet is lost when three later ones have arrived.
    cut x
      | IntMap.null lost = x
      | any ((>= recovered x) . flightOrder) (IntMap.elems lost) = y
          { highest = if window x < highest x then window x * (1 + beta) / 2 else window x
          , window = max 2 (window x * beta), threshold = max 2 (window x * beta), recovered = packets x, epoch = Nothing }
      | otherwise = y
      where
        (lost, rest) = IntMap.partition ((< newest x - 2) . flightOrder) (flights x)
        y = x { flights = rest, missing = IntMap.union (missing x) (IntMap.map flightEnd lost) }
    grown n x
      | latest < recovered x = x
      -- A window that isn't used doesn't grow.
      | fromIntegral (IntMap.size (flights s0)) < window x - 1 = x
      | window x < threshold x = x { window = window x + fromIntegral n }
      | otherwise = x { epoch = Just (start, from), window = window x + fromIntegral n * max 0.01 (target - window x) / window x }
      where
        (start, from) = fromMaybe (now, window x) (epoch x)
        average = maybe 0.1 (\(a, _, _) -> a / 1000000) (trips x)
        t = fromIntegral (now - start) / 1000000 + average
        top = max from (highest x)
        cubic = growth * (t - ((top - from) / growth) ** (1 / 3)) ** 3 + top
        -- Never slower than the older Reno.
        reno = from + 3 * (1 - beta) / (1 + beta) * t / average
        target = min (1.5 * window x) (max cubic reno)

-- | The bytes that have arrived.
data Receiver = Receiver
  { before :: Int
    -- ^ We have all bytes before this position.
  , ahead  :: IntMap Int
    -- ^ Ranges after a gap.
  , silent :: Int
    -- ^ Packets that we haven't confirmed yet.
  }

newReceiver :: Receiver
newReceiver = Receiver 0 IntMap.empty 0

-- | How many bytes have arrived without a gap.
received :: Receiver -> Int
received = before

-- | Delay before we confirm a single packet.
patience :: Time
patience = ms 40

-- | Handle a new packet. Returns an acknowledgement if we should send one
-- immediately.
arrived :: Int -> Int -> Receiver -> (Maybe Ack, Receiver)
arrived from end r0
  | urgent || silent r0 >= 1 = (Just (confirm from end r), r { silent = 0 })
  | otherwise = (Nothing, r { silent = silent r0 + 1 })
  where
    r = joined r0 { ahead = IntMap.insertWith max from end (ahead r0) }
    -- Confirm immediately if there's a gap.
    urgent = from /= before r0 || not (IntMap.null (ahead r0))
    joined x = case IntMap.minViewWithKey (ahead x) of
      Just ((a, b), rest) | a <= before x -> joined x { before = max b (before x), ahead = rest }
      _                                   -> x

-- | Get the delayed acknowledgement. Call this when 'patience' is over.
overdue :: Receiver -> (Maybe Ack, Receiver)
overdue r
  | silent r > 0 = (Just (confirm (-1) (-1) r), r { silent = 0 })
  | otherwise = (Nothing, r)

-- | The range that just grew comes first, because there's only room for a few.
confirm :: Int -> Int -> Receiver -> Ack
confirm from end r = Ack (before r) (take 4 (mine ++ reverse others))
  where
    (mine, others) = partition (\(a, b) -> a <= from && end <= b) (merged (IntMap.toAscList (ahead r)))
    merged ((a, b) : (c, d) : rest) | c <= b = merged ((a, max b d) : rest)
    merged (range : rest) = range : merged rest
    merged [] = []
