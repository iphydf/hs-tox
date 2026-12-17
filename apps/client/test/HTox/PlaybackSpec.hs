{-# LANGUAGE StrictData #-}
module HTox.PlaybackSpec (spec) where

import           Control.Exception     (ErrorCall (..), throwIO, try)
import           Data.IORef            (modifyIORef', newIORef, readIORef)
import           Data.Maybe            (fromMaybe)
import qualified Data.Vector.Storable  as V
import           Test.Hspec

import           HTox.Playback
import qualified Tox.Application.Lanes as Lanes
import           Tox.AV                (AudioFrame (..))

-- | A simulated audio device with its own clock. Playback starts on the first
-- block, reports its position in 20 ms steps (like Android AudioTrack), and
-- becomes audible 50 ms later.
data Device = Device
  { clock   :: Double -- ^ Current time in seconds.
  , started :: Maybe Double
  , written :: Double -- ^ Audio written in milliseconds.
  }

played, position :: Device -> Double
played d = maybe 0 (\t -> min (written d) ((clock d - t) * 1000)) (started d)
position d = 20 * fromIntegral (floor (played d / 20) :: Int)

spec :: Spec
spec =
  it "pulls each block for its playout time despite stepped position reports" $ do
    lanes <- Lanes.newLanes
    device <- newIORef (Device 0 Nothing 0)
    heardAt <- newIORef []
    let output = Output
          { outPlay = \_ -> do
              modifyIORef' device $ \d -> d { started = Just (fromMaybe (clock d) (started d)), written = written d + 10 }
              (\d -> round (written d - position d)) <$> readIORef device
          , outLatency = (\d -> round (position d - played d + 50)) <$> readIORef device
          , outClock = clock <$> readIORef device
          , outSleep = \us -> modifyIORef' device $ \d -> d { clock = clock d + fromIntegral us / 1000000 }
          }
        pull ahead = do
          now <- clock <$> readIORef device
          modifyIORef' heardAt ((now * 1000 + fromIntegral ahead) :)
          pulled <- length <$> readIORef heardAt
          if pulled > 100 then throwIO (ErrorCall "enough") else pure (Just (AudioFrame 48000 1 (V.replicate 480 0)))
    _ <- try (pumpAudio lanes output pull) :: IO (Either ErrorCall ())
    -- We don't know the device latency until the first audio block plays.
    times <- drop 2 . reverse <$> readIORef heardAt
    zipWith subtract times (drop 1 times) `shouldSatisfy` all (\step -> abs (step - 10) <= 1)
