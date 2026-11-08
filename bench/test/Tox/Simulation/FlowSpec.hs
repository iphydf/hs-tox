module Tox.Simulation.FlowSpec (spec) where

import           Control.Monad          (forM_)
import           Test.Hspec
import           Tox.Simulation.Line
import           Tox.Simulation.Network

-- | Get the average speed of TCP in Mbit/s.
through :: Double -> Double -> Int -> Double -> IO Double
through speed trip queue loss = do
  network <- newNetwork 1
  let line = Line (Steady speed) queue (ms (trip / 2)) 0 loss Nothing Nothing
  place <- newPlace network (Access line line Open)
  arrived <- upload network place
  pass network (sec 8) (pure False)
  bytes <- arrived
  pure (fromIntegral bytes * 8 / 8000000)

spec :: Spec
spec =
  -- We measured the same lines with the Linux kernel (see README).
  forM_ [ (10, 40, 50000, 0, 9.5, 0.3), (2, 40, 64000, 0, 1.9, 0.1), (50, 20, 125000, 0, 47.6, 2), (10, 40, 50000, 0.01, 4.7, 1.9), (10, 20, 50000, 0.03, 4, 1) ] $
    \(speed, trip, queue, loss, kernel, room) ->
      it ("is about as fast as the kernel with " ++ show speed ++ " Mbit/s, " ++ show trip ++ " ms and a loss of " ++ show loss) $ do
        got <- through speed trip queue loss
        got `shouldSatisfy` (\x -> abs (x - kernel) <= room)
