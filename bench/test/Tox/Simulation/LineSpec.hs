module Tox.Simulation.LineSpec (spec) where

import           Data.List           (mapAccumL)
import           Test.Hspec
import           Tox.Simulation.Line

-- | 8 megabits per second is one byte per microsecond.
line :: Line
line = Line (Steady 8) 10000 (ms 20) 0 0 Nothing Nothing

-- | Send packets of 1000 bytes at these times.
sent :: Line -> [Time] -> [Fate]
sent l = snd . mapAccumL (\queue t -> let (fate, queue') = offer 1 l t 1000 queue in (queue', fate)) emptyQueue

spec :: Spec
spec = do
  it "sends one packet after the other" $
    sent line [0, 0, 5000] `shouldBe` [Arrives 21000, Arrives 22000, Arrives 26000]

  it "drops what doesn't fit into the queue" $
    length (filter (== Dropped) (sent line (replicate 15 0))) `shouldBe` 5

  it "loses as many packets as it should" $ do
    let lost = length . filter (== Lost) $ sent line { lineLoss = 0.03 } [0, 1100 .. 11000000]
    lost `shouldSatisfy` (\n -> n > 230 && n < 370)

  it "loses packets in a row when it fades" $ do
    let fates = sent line { lineFades = Just (Spells (sec 0.5) (ms 10) False) } [0, 1100 .. 22000000]
        lost = length (filter (== Lost) fates)
        rows = length (filter id (zipWith (\a b -> a /= Lost && b == Lost) fates (drop 1 fates)))
    -- 10 ms in every half a second.
    lost `shouldSatisfy` (\n -> n > 250 && n < 600)
    fromIntegral lost / fromIntegral rows `shouldSatisfy` (> (4 :: Double))

  it "does the same at the same time, whatever we send" $ do
    -- It's fast enough that no packet has to wait for the ones before it.
    let wild = line { lineSpeed = Wandering 80 1, lineJitter = ms 30, lineFades = Just (Spells (sec 1) (ms 50) False) }
        seldom = [0, 20000 .. 20000000]
        often = [0, 5000 .. 20000000]
        moments = [ (a, b) | (a, (t, b)) <- zip (sent wild seldom) [ x | x@(t, _) <- zip often (sent wild often), t `mod` 20000 == 0 ], t >= 0 ]
        lost = [ (a == Lost, b == Lost) | (a, b) <- moments ]
    length lost `shouldBe` length seldom
    filter (uncurry (/=)) lost `shouldBe` []
    length (filter fst lost) `shouldSatisfy` (> 10)

  it "carries what its capacity says" $ do
    let wild = line { lineSpeed = Wandering 8 1, lineQueue = maxBound, lineStops = Just (Spells (sec 3) (ms 200) False) }
        arrivals = [ t | Arrives t <- sent wild (replicate 10000 0) ]
        end = maximum arrivals - lineDelay wild
    capacity 1 wild 0 end `shouldSatisfy` (\c -> abs (c - 10000000) < 100000)
