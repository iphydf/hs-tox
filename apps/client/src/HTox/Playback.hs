{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Stream call audio frames at the device playback rate.
module HTox.Playback
  ( Output (..)
  , pumpAudio
  ) where

import qualified Data.List.NonEmpty    as NonEmpty
import qualified Data.Vector.Storable  as V

import qualified Tox.Application.Lanes as Lanes
import           Tox.Application.Lanes (Lanes)
import           Tox.AV                (AudioFrame (..))

-- | Audio playback sink for calls.
data Output = Output
  { outPlay    :: AudioFrame -> IO Int
    -- ^ Queue a frame for playback and return the buffered audio duration in
    -- milliseconds, including this frame.
  , outLatency :: IO Int
    -- ^ Device output latency in milliseconds (from playback to being heard).
  , outClock   :: IO Double -- ^ Monotonic clock in seconds.
  , outSleep   :: Int -> IO () -- ^ Sleep duration in microseconds.
  }

-- | Keep enough call audio buffered for the device. Android takes 20 ms at a
-- time. We can also be late ourselves, e.g. while the phone encodes video. So we
-- add the longest delay that we had, and forget 1 ms of it each second.
--
-- Each pull is passed the delay in ms until that frame will be heard. Between
-- writes, we track the remaining buffer using the clock, because sleeps can take
-- longer than requested. On a busy phone, a write also takes long. So we pull all
-- that the device needs, and write it at once.
--
-- A device can throw our audio away, e.g. during another call. After a quarter of
-- a second at once, we only pull a bit faster than we play.
pumpAudio :: Lanes -> Output -> (Int -> IO (Maybe AudioFrame)) -> IO ()
pumpAudio lanes out pull = outClock out >>= go 0 0 0 0
  where
    go :: Double -> Double -> Double -> Int -> Double -> IO ()
    go late pulled written latency at = do
      now <- outClock out
      let waiting = written - (now - at) * 1000
          enough = late + 25
      if waiting >= enough || pulled > now + 0.25 then outSleep out 5000 >> go late pulled written latency at else
        pullUntil enough latency (max 0 waiting) >>= \case
          -- Nothing to play yet, so treat the buffer as empty.
          []     -> outSleep out 10000 >> go late pulled 0 latency now
          frames -> do
            waiting' <- last <$> mapM (Lanes.timed lanes "Call audio playback" . outPlay out) (joined frames)
            -- Read device latency right after outPlay returns the buffered
            -- duration. The playback cursor advances in steps, so we need both
            -- values together to get the actual playout delay.
            latency' <- outLatency out
            -- Record total playback lag (in ns) as a lane so we can track the
            -- peak and average delay.
            Lanes.took lanes "Call audio behind" (fromIntegral (waiting' + latency') * 1000000)
            let latest = if written > 0 then enough - waiting else 0
                late' = min 175 (max latest (late - (now - at)))
            outClock out >>= go late' (max now pulled + 0.95 * sum (map duration frames) / 1000) (fromIntegral waiting') latency'

    pullUntil enough latency waiting
      | waiting >= enough = pure []
      | otherwise = pull (round waiting + latency) >>= \case
          Nothing    -> pure []
          Just frame -> (frame :) <$> pullUntil enough latency (waiting + duration frame)

-- | Duration in milliseconds.
duration :: AudioFrame -> Double
duration (AudioFrame rate channels pcm) = 1000 * fromIntegral (V.length pcm `div` channels) / fromIntegral rate

-- | Join the frames that have the same format.
joined :: [AudioFrame] -> [AudioFrame]
joined = map whole . NonEmpty.groupBy sameFormat
  where
    sameFormat (AudioFrame rate channels _) (AudioFrame rate' channels' _) = (rate, channels) == (rate', channels')
    whole frames@(AudioFrame rate channels _ NonEmpty.:| _) = AudioFrame rate channels (V.concat [ pcm | AudioFrame _ _ pcm <- NonEmpty.toList frames ])
