module Tox.Bench.ReportSpec (spec) where

import           Data.List            (isInfixOf)
import           Test.Hspec
import           Tox.Bench.Report
import           Tox.Bench.Statistics

-- | Create results for the photo situation.
photos :: [Maybe Double] -> [Result]
photos takes = [ Result "photo" "home" "hs-hs" seed 0 0 [t] | (seed, t) <- zip [1 ..] takes ]

spec :: Spec
spec = do
  it "reads what it has written" $
    map written (readResults (unlines (map written (photos [Just 1.5, Nothing])))) `shouldBe` map written (photos [Just 1.5, Nothing])

  it "shows who waited in vain" $
    tables (photos [Just 1, Nothing, Nothing]) `shouldSatisfy` ("never (never)" `isInfixOf`)

  it "knows better from worse, even if every run is different" $ do
    let old = [1, 2, 4, 3, 2, 5]
    said old (map (* 1.2) old) `shouldSatisfy` ("WORSE x1.20" `isInfixOf`)
    said old (map (* 0.8) old) `shouldSatisfy` ("better x0.80" `isInfixOf`)
    said old [1.1, 1.9, 4.2, 2.8, 2.1, 4.8] `shouldSatisfy` ("same" `isInfixOf`)

  it "doesn't conclude anything from two runs" $
    said [1, 2] [2, 4] `shouldSatisfy` ("too few runs" `isInfixOf`)

  it "skips results that have no seed in common" $ do
    let old = photos [Just 1]
    comparison old (map (\r -> r { resultSeed = 2 }) old) `shouldBe` ""

  it "compares only the numbers present in both versions and never ranks batch sizes" $ do
    let video values = [Result "video" "home" "hs-hs" 1 0 0 (map Just values)]
        old = video [1, 11, 12]
        new = video [1, 11, 12, 23, 100, 2]
    tables new `shouldSatisfy` ("mean batch size" `isInfixOf`)
    comparison old new `shouldSatisfy` ("receiver" `isInfixOf`)
    comparison old new `shouldNotSatisfy` ("both endpoints" `isInfixOf`)
    comparison new new `shouldNotSatisfy` ("mean batch size" `isInfixOf`)

  it "finds the middle and the worst" $
    (quantile 0.5 [5, 1, 3], quantile 0.9 [1 .. 10], geometric [2, 8]) `shouldSatisfy` (\(a, b, c) -> a == 3 && b == 9 && abs (c - 4) < 0.001)
  where said old new = comparison (photos (map Just old)) (photos (map Just new))
