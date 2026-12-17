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
    -- ^ Play a block, and return how many ms of audio wait to be played,
    -- including it.
  , outLatency :: IO Int -- ^ How many ms after it's played audio is heard.
  , outClock   :: IO Double -- ^ Seconds.
  , outSleep   :: Int -> IO () -- ^ Microseconds.
  }

-- | Keep about 30 ms of a call's audio waiting to be played, each block pulled
-- for when it'll be heard. Between writes, the waiting audio shrinks as time
-- passes (sleeps may take longer than asked).
pumpAudio :: Lanes -> Output -> (Int -> IO (Maybe AudioFrame)) -> IO ()
pumpAudio lanes out pull = outClock out >>= go 0 0
  where
    go written latency at = do
      now <- outClock out
      let waiting = max 0 (written - round ((now - at) * 1000))
      if waiting >= 30 then outSleep out 5000 >> go written latency at else
        pull (waiting + latency) >>= \case
          -- Buffer stays empty before playback starts.
          Nothing -> outSleep out 10000 >> go 0 latency now
          Just frame@(AudioFrame rate channels pcm) -> do
            waiting' <- Lanes.timed lanes "Call audio playback" (outPlay out frame)
            -- Read device latency right after buffered duration. The playback
            -- cursor advances in steps. Both values together give actual
            -- playout time.
            latency' <- outLatency out
            -- Record audio playback lag as a lane to track peak and average delay.
            Lanes.took lanes "Call audio behind" (fromIntegral (waiting' + latency') * 1000000)
            -- When no audio sink is active, pace frame pulls to match real-time
            -- playback.
            when (waiting' <= 0) $ outSleep out (V.length pcm `div` channels * 1000000 `div` rate)
            outClock out >>= go waiting' latency'
