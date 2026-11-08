-- | Statistics for many runs.
module Tox.Bench.Statistics
  ( quantile
  , geometric
  , Verdict (..)
  , change
  ) where

import           Data.List           (sort)
import           Tox.Simulation.Line (dice)

-- | Get a quantile between 0 and 1.
quantile :: Double -> [Double] -> Double
quantile _ []   = 0 / 0
quantile q many = sort many !! max 0 (ceiling (q * fromIntegral (length many)) - 1)

-- | Calculate the geometric mean.
geometric :: [Double] -> Double
geometric []   = 0 / 0
geometric many = exp (sum (map log many) / fromIntegral (length many))

-- | Factor between two versions with its 95% confidence interval.
data Verdict = Verdict
  { factor :: Double
  , lowest :: Double
  , most   :: Double
  }

-- | Compare runs before and after a change. The runs of a pair must have the
-- same seed.
change :: [(Double, Double)] -> Maybe Verdict
change pairs
  | length pairs < 3 = Nothing
  | otherwise = Just (Verdict (geometric ratios) (quantile 0.025 again) (quantile 0.975 again))
  where
    ratios = [ max tiny b / max tiny a | (a, b) <- pairs ]
    tiny = 1e-6
    n = length ratios
    -- Calculate the mean for random selections of the runs (bootstrapping).
    again = [ geometric [ ratios !! floor (dice 1 round' k * fromIntegral n) | k <- [1 .. n] ] | round' <- [1 .. 1000] ]
