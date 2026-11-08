{-# LANGUAGE StrictData #-}
-- | Save results and show them.
module Tox.Bench.Report
  ( Result (..)
  , written
  , readResults
  , tables
  , comparison
  ) where

import           Data.List            (intercalate, nub)
import qualified Data.Map.Strict      as Map
import           Data.Maybe           (mapMaybe)
import           Data.Word            (Word64)
import           Text.Printf          (printf)
import           Text.Read            (readMaybe)
import           Tox.Bench.Road
import           Tox.Bench.Situation
import           Tox.Bench.Statistics

data Result = Result
  { resultSituation :: String
  , resultRoad      :: String
  , resultPair      :: String
  , resultSeed      :: Word64
  , resultCost      :: Double
    -- ^ The seconds of CPU time for the whole run.
  , resultMemory    :: Int
    -- ^ Peak resident memory of the whole worker in MiB.
  , resultValues    :: [Maybe Double]
    -- ^ Values for all numbers of the situation. Nothing means that we gave up
    -- waiting.
  }

-- | A line of a file with results.
written :: Result -> String
written (Result situation road pair seed cost memory values) =
  intercalate "\t" (situation : road : pair : show seed : printf "%.2f" cost : show memory : map (maybe "-" (printf "%.4f")) values)

readResults :: String -> [Result]
readResults = mapMaybe (parse . cells) . lines
  where
    parse (situation : road : pair : seed : cost : memory : values) = Result situation road pair <$> readMaybe seed <*> readMaybe cost <*> readMaybe memory <*> pure (map readMaybe values)
    parse _ = Nothing
    cells text = case break (== '\t') text of
      (cell, _ : rest) -> cell : cells rest
      (cell, [])       -> [cell]

-- | Values of a single number by road and pair. We use the maximum if we gave
-- up waiting.
type Grid = Map.Map (String, String) (Map.Map Word64 (Maybe Double))

grid :: Situation -> Int -> [Result] -> Grid
grid situation nth results = Map.fromListWith Map.union
  [ ((resultRoad r, resultPair r), Map.singleton (resultSeed r) value)
  | r <- results, resultSituation r == situationName situation, value : _ <- [drop nth (resultValues r)] ]

-- | Print a table for each number of a situation. It has roads as rows and
-- pairs as columns. Cells show the median and the 90th percentile.
tables :: [Result] -> String
tables results = intercalate "\n" [ table situation nth number | situation <- situations, (nth, number) <- zip [0 ..] (situationNumbers situation), not (Map.null (grid situation nth results)) ]
  where
    table situation nth number = unlines (heading situation nth number : row "" pairs : map line (known roadsOf) ++ summary)
      where
        cells = grid situation nth results
        pairs = nub [ resultPair r | r <- results, Map.member (resultRoad r, resultPair r) cells ]
        roadsOf = nub (map fst (Map.keys cells))
        line road = row road [ maybe "" cell (Map.lookup (road, pair) cells) | pair <- pairs ]
        cell runs = middle runs ++ " (" ++ worse runs ++ ")"
        middle = at 0.5
        worse = at 0.9
        at q runs
          | numberBetter number == More = shown (Just (negate (quantile q (map (maybe 0 negate) (Map.elems runs)))))
          | otherwise = let v = quantile q (map (maybe (1 / 0) id) (Map.elems runs)) in shown (if isInfinite v then Nothing else Just v)
        summary = [ row "all roads" [ if length values == length (known roadsOf) then shown (Just (geometric values)) else "" | pair <- pairs, let values = medians cells pair ] | length (known roadsOf) > 1 ]
        medians c pair = [ max 0.001 v | road <- known roadsOf, Just runs <- [Map.lookup (road, pair) c], let v = quantile 0.5 (map (maybe (numberMost number) id) (Map.elems runs)) ]

heading :: Situation -> Int -> Number -> String
heading situation nth number = (if nth == 0 then situationName situation ++ ": " ++ situationWhat situation ++ "\n" else "") ++ "  " ++ numberName number ++ " (" ++ numberUnit number ++ ")"

known :: [String] -> [String]
known names = [ roadName road | road <- roads, roadName road `elem` names ]

shown :: Maybe Double -> String
shown Nothing = "never"
shown (Just v)
  | abs v >= 100 = printf "%.0f" v
  | abs v >= 10 = printf "%.1f" v
  | otherwise = printf "%.2f" v

row :: String -> [String] -> String
row name cells = printf "  %-12s" name ++ concatMap (printf "%16s") cells

-- | Compare old and new results. We only use runs with the same seed.
comparison :: [Result] -> [Result] -> String
comparison old new = unlines (concat
  [ heading situation nth number : concatMap line (known (nub (map fst (Map.keys paired))))
  | situation <- situations, (nth, number) <- zip [0 ..] (situationNumbers situation)
  , numberBetter number /= Descriptive
  , let before = grid situation nth old
  , let after = grid situation nth new
  , let paired = Map.filter (not . Map.null) (Map.intersectionWith (Map.intersectionWith (,)) before after)
  , not (Map.null paired)
  , let line road =
          [ row road [pair, shown (Just (quantile 0.5 (map fst runs))), shown (Just (quantile 0.5 (map snd runs))), said]
          | ((r, pair), seeds) <- Map.toList paired, road == r
          , let runs = [ (worst x, worst y) | (x, y) <- Map.elems seeds ]
          , let said = maybe "too few runs" (verdict number) (change runs) ]
        worst = maybe (numberMost number) id
  ])

verdict :: Number -> Verdict -> String
verdict number v
  | lowest v > 1.02 = by (numberBetter number == More)
  | most v < 0.98 = by (numberBetter number == Less)
  | otherwise = "same"
  where by better = printf "%s x%.2f" (if better then "better" else "WORSE") (factor v)
