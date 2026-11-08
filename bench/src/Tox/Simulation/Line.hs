{-# LANGUAGE StrictData #-}
-- | One direction of an internet connection. It has a speed, a queue, a delay,
-- and losses.
--
-- The behaviour of a line only depends on its seed and the time. We can compare
-- libraries because the packets have no influence.
--
-- The seeds of both directions only differ in the last bit. This way, a tunnel
-- affects both of them at once.
module Tox.Simulation.Line
  ( -- * Time and chance
    Time
  , ms
  , sec
  , dice
    -- * Lines
  , Line (..)
  , Speed (..)
  , Spells (..)
  , perfect
  , speedAt
  , capacity
    -- * Packets on a line
  , Queue
  , emptyQueue
  , waiting
  , Fate (..)
  , offer
  ) where

import           Data.Array.Unboxed (UArray, bounds, (!))
import           Data.Bits          (shiftR, xor)
import           Data.Maybe         (isJust)
import           Data.Sequence      (Seq, ViewL (..), viewl, (|>))
import qualified Data.Sequence      as Seq
import           Data.Word          (Word64)

-- | Microseconds since the start of the simulation.
type Time = Int

ms, sec :: Double -> Time
ms = round . (* 1000)
sec = round . (* 1000000)

-- | Get a number between 0 and 1 from a seed, a purpose, and an index. The same
-- arguments always give the same number.
dice :: Word64 -> Int -> Int -> Double
dice seed what n = fromIntegral (mix (mix (seed + step what) + step n) `shiftR` 11) / 9007199254740992
  where
    step k = 0x9e3779b97f4a7c15 * (fromIntegral k + 1)
    mix z0 = z2 `xor` (z2 `shiftR` 31)
      where
        z1 = (z0 `xor` (z0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
        z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb

-- | Remove the direction from the seed.
both :: Word64 -> Word64
both = (`shiftR` 1)

data Line = Line
  { lineSpeed  :: Speed
  , lineQueue  :: Int
    -- ^ Maximum number of waiting bytes. We drop packets that don't fit.
  , lineDelay  :: Time
    -- ^ Minimum time from leaving the queue until arrival.
  , lineJitter :: Time
    -- ^ Maximum extra delay. Packets stay in order.
  , lineLoss   :: Double
    -- ^ Probability of losing a packet.
  , lineFades  :: Maybe Spells
    -- ^ When every packet gets lost.
  , lineStops  :: Maybe Spells
    -- ^ When no packet leaves. They wait.
  }

-- | In megabits per second.
data Speed
  = Steady Double
  | Wandering Double Double
    -- ^ Usual speed and variation. With a variation of 0.5, it's mostly between
    -- half and twice the usual speed.
  | Recorded (UArray Int Double)
    -- ^ Recorded speeds for each 'slot'. We start at a random position.

-- | Short events that happen from time to time.
data Spells = Spells
  { spellEvery   :: Time
  , spellLength  :: Time
    -- ^ Average length. Regular events always have this length.
  , spellRegular :: Bool
    -- ^ Whether they have a fixed interval and length.
  }

-- | A line without any limits. We use this for servers.
perfect :: Line
perfect = Line (Steady 1000000) maxBound 0 0 0 Nothing Nothing

-- | Interval between changes of the speed.
slot :: Time
slot = ms 100

-- | In bytes per microsecond.
speedAt :: Word64 -> Line -> Time -> Double
speedAt seed line t = (/ 8) $ case lineSpeed line of
  Steady speed -> speed
  Wandering usual change -> usual * exp (change * log 2 * sum [ noise k (sec period) | (k, period) <- zip [0 ..] [0.3, 1.5, 7, 35] ])
  Recorded speeds ->
    let n = snd (bounds speeds) + 1
    in speeds ! ((floor (dice (both seed) 1 0 * fromIntegral n) + t `div` slot) `mod` n)
  where
    -- Pick a random number between -1 and 1 for each period and interpolate.
    noise k period =
      let (n, rest) = (t `div` slot * slot) `divMod` period
          x = fromIntegral rest / fromIntegral period
          height i = 2 * dice seed (10 + k) i - 1
      in height n * (1 - x) + height (n + 1) * x

-- | Calculate how many bytes fit through a line between two times.
capacity :: Word64 -> Line -> Time -> Time -> Double
capacity seed line from to
  | from >= to = 0
  | Just end <- lineStops line >>= during seed 3 from = capacity seed line (min to end) to
  | otherwise = speedAt seed line from * fromIntegral (next - from) + capacity seed line next to
  where next = min to ((from `div` ms 10 + 1) * ms 10)

-- | Get the end of the current event, if there is one.
during :: Word64 -> Int -> Time -> Spells -> Maybe Time
during direction what t (Spells every len regular) =
  case [ end | n <- [here - 2 .. here], let (start, end) = spell n, start <= t, t < end ] of
    []   -> Nothing
    ends -> Just (maximum ends)
  where
    seed = both direction
    here = t `div` every
    spell n
      | regular = let start = n * every + floor (dice seed what 0 * fromIntegral every) in (start, start + len)
      | otherwise =
          let start = n * every + floor (dice seed what (2 * n) * fromIntegral every)
          in (start, start + ceiling (negate (log (1 - dice seed what (2 * n + 1))) * fromIntegral len))

-- | The packets waiting for a line.
data Queue = Queue
  { queueFree  :: Time
    -- ^ The line is free after this time.
  , queueLeave :: Seq (Time, Int)
    -- ^ Departure time and size of each packet.
  , queueBytes :: Int
  , queueLast  :: Time
    -- ^ Arrival time of the last packet.
  , queueDrawn :: (Time, Int)
    -- ^ The current millisecond and the number of packets in it.
  }

emptyQueue :: Queue
emptyQueue = Queue 0 Seq.empty 0 0 (0, 0)

-- | Get the waiting time for a new packet.
waiting :: Time -> Queue -> Time
waiting now queue = max 0 (queueFree queue - now)

data Fate
  = Dropped
    -- ^ The queue was full.
  | Lost
  | Arrives Time
  deriving (Eq, Show)

-- | Send a packet with the given size.
offer :: Word64 -> Line -> Time -> Int -> Queue -> (Fate, Queue)
offer seed line now size queue0
  | queueBytes queue + size > lineQueue line && queueBytes queue > 0 = (Dropped, queue)
  | lost = (Lost, left)
  | otherwise = (Arrives arrival, left { queueLast = arrival })
  where
    queue = clear queue0
    clear q = case viewl (queueLeave q) of
      (t, n) :< rest | t <= now -> clear q { queueLeave = rest, queueBytes = queueBytes q - n }
      _                         -> q
    done = leaves seed line (max now (queueFree queue)) (fromIntegral size)
    left = queue { queueFree = done, queueLeave = queueLeave queue |> (done, size), queueBytes = queueBytes queue + size, queueDrawn = drawn }
    drawn@(moment, nth) = case queueDrawn queue of
      (t, n) | t == now `div` ms 1 -> (t, n + 1)
      _                            -> (now `div` ms 1, 0)
    lost = dice seed 4 (moment * 1000 + nth) < lineLoss line || isJust (lineFades line >>= during seed 5 done)
    arrival = max (queueLast queue) (done + lineDelay line + floor (dice seed 6 (done `div` ms 2) * fromIntegral (lineJitter line)))

-- | Calculate the departure time for the given number of bytes.
leaves :: Word64 -> Line -> Time -> Double -> Time
leaves seed line t left
  | Just end <- lineStops line >>= during seed 3 t = leaves seed line end left
  | left <= can = t + ceiling (left / speed)
  | otherwise = leaves seed line next (left - can)
  where
    speed = speedAt seed line t
    next = (t `div` slot + 1) * slot
    can = speed * fromIntegral (next - t)
