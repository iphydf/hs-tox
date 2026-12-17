{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Stream call audio frames at the device playback rate.
module HTox.Playback
  ( Output (..)
  , pumpAudio
  ) where

import           Control.Monad         (when)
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

-- | Keep about 30 ms of call audio buffered. Each pull is passed the delay in
-- ms until that frame will be heard. Between writes, we track the remaining
-- buffer using the clock, because sleeps can take longer than requested.
pumpAudio :: Lanes -> Output -> (Int -> IO (Maybe AudioFrame)) -> IO ()
pumpAudio lanes out pull = outClock out >>= go 0 0
  where
    go written latency at = do
      now <- outClock out
      let waiting = max 0 (written - round ((now - at) * 1000))
      if waiting >= 30 then outSleep out 5000 >> go written latency at else
        pull (waiting + latency) >>= \case
          -- Nothing to play yet, so treat the buffer as empty.
          Nothing -> outSleep out 10000 >> go 0 latency now
          Just frame@(AudioFrame rate channels pcm) -> do
            waiting' <- Lanes.timed lanes "Call audio playback" (outPlay out frame)
            -- Read device latency right after outPlay returns the buffered
            -- duration. The playback cursor advances in steps, so we need both
            -- values together to get the actual playout delay.
            latency' <- outLatency out
            -- Record total playback lag (in ns) as a lane so we can track the
            -- peak and average delay.
            Lanes.took lanes "Call audio behind" (fromIntegral (waiting' + latency') * 1000000)
            -- If there's no active audio sink (nothing buffered), sleep for the
            -- frame duration so we still pull in real time.
            when (waiting' <= 0) $ outSleep out (V.length pcm `div` channels * 1000000 `div` rate)
            outClock out >>= go waiting' latency'
