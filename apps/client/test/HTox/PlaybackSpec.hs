{-# LANGUAGE StrictData #-}
module HTox.PlaybackSpec (spec) where

import           Control.Exception     (ErrorCall (..), throwIO, try)
import           Data.IORef            (modifyIORef', newIORef, readIORef,
                                        writeIORef)
import qualified Data.Vector.Storable  as V
import           Test.Hspec

import           HTox.Playback
import qualified Tox.Application.Lanes as Lanes
import           Tox.AV                (AudioFrame (..))

-- | A simulated audio device. It starts with the first block, takes 20 ms at a
-- time (like the mixer of Android), and we hear these 50 ms later.
data Device = Device
  { clock   :: Double -- ^ Current time in milliseconds.
  , began   :: Double
  , written :: Double -- ^ Audio written in milliseconds.
  , taken   :: Double
  , silent  :: [Double] -- ^ When the device had too little audio.
  }

-- | When the device last took audio.
latest :: Device -> Double
latest d = began d + 20 * fromIntegral (floor ((clock d - began d) / 20) :: Int)

waits :: Double -> Device -> Device
waits ms d
  | written d <= 0 || next > clock d + ms = d { clock = clock d + ms }
  | otherwise = waits (clock d + ms - next) d { clock = next, taken = taken d + got, silent = [next | got < 20] ++ silent d }
  where
    next = latest d + 20
    got = min 20 (written d - taken d)

-- | Play for some seconds, with sleeps that take some ms too long, on a device
-- that has room for so many ms. Each call to the device takes this long. Returns when
-- each block will be heard, and when the device had too little.
playing :: Double -> Double -> (Int -> Double) -> Double -> IO ([Double], [Double])
playing end room late call = do
  lanes <- Lanes.newLanes
  device <- newIORef (Device 0 0 0 0 [])
  heardAt <- newIORef []
  sleeps <- newIORef 0
  let output = Output
        { outPlay = \(AudioFrame rate _ pcm) -> do
            let ms = 1000 * fromIntegral (V.length pcm) / fromIntegral rate
            modifyIORef' device $ \d -> waits call d { began = if written d > 0 then began d else clock d, written = min (written d + ms) (taken d + room) }
            (\d -> round (written d - taken d)) <$> readIORef device
        , outLatency = (\d -> round (latest d + 20 + 50 - clock d)) <$> readIORef device
        , outClock = (/ 1000) . clock <$> readIORef device
        , outSleep = \us -> do
            n <- readIORef sleeps
            writeIORef sleeps (n + 1)
            modifyIORef' device (waits (fromIntegral us / 1000 + late n))
        }
      pull ahead = do
        now <- clock <$> readIORef device
        modifyIORef' heardAt ((now + fromIntegral ahead) :)
        if now > 1000 * end then throwIO (ErrorCall "enough") else pure (Just (AudioFrame 48000 1 (V.replicate 480 0)))
  _ <- try (pumpAudio lanes output pull) :: IO (Either ErrorCall ())
  (,) . reverse <$> readIORef heardAt <*> (reverse . silent <$> readIORef device)

spec :: Spec
spec = do
  it "pulls each block for its playout time despite stepped position reports" $ do
    -- We don't know the device latency until the first audio plays.
    times <- drop 3 . fst <$> playing 1 500 (const 0) 0
    zipWith subtract times (drop 1 times) `shouldSatisfy` all (\step -> abs (step - 10) <= 1)

  it "keeps more audio ahead if it's sometimes late" $ do
    gaps <- snd <$> playing 30 500 (\n -> if n `mod` 2000 == 39 then 60 else 0) 0
    -- It has to be late once to learn that.
    filter (> 1000) gaps `shouldBe` []

  it "keeps up if each call to a busy device takes long" $ do
    gaps <- snd <$> playing 30 500 (const 20) 15
    filter (> 2000) gaps `shouldBe` []

  it "doesn't rush if the device throws audio away" $ do
    blocks <- fst <$> playing 10 20 (const 0) 0
    length blocks `shouldSatisfy` (< 1100)
