module Tox.Client.RecallSpec (spec) where

import           Data.Maybe            (isJust)
import           Data.Time             (UTCTime, addUTCTime)
import           Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import           Test.Hspec
import           Tox.Client.Recall
import           Tox.Client.Sample     (at)
import           Tox.Share.History     (Range (..))

-- | A number of minutes after 9 o'clock.
minutes :: Rational -> UTCTime
minutes n = addUTCTime (fromRational (60 * n)) (at 3 9 0)

-- | Get how many minutes after 9 o'clock a range starts.
start :: Range -> Double
start range = (fromIntegral (oldest range) - realToFrac (utcTimeToPOSIXSeconds (at 3 9 0))) / 60

spec :: Spec
spec = do
  let days = -48 * 60 + 1
      joins time = joined (minutes time) . Just
      first = snd (joined (minutes 0) Nothing)
      complete = answered (minutes 1) first

  it "asks for the last two days at first, and once a day after that" $ do
    start (fst (joined (minutes 0) Nothing)) `shouldBe` days
    let (range, asked) = joins 1500 (gone (minutes 1490) complete)
    start range `shouldBe` 1500 + days
    start (fst (joins 1510 (gone (minutes 1505) (answered (minutes 1501) asked)))) `shouldBe` 1495

  it "asks for the time since the member left" $ do
    let (range, asked) = joins 40 (gone (minutes 30) complete)
    start range `shouldBe` 20
    -- The member leaves before it can answer.
    start (fst (joins 60 (gone (minutes 50) asked))) `shouldBe` 20
    start (fst (joins 60 (gone (minutes 50) (answered (minutes 41) asked)))) `shouldBe` 40
    start (fst (joins 40 (gone (minutes 30) first))) `shouldBe` 40 + days
    -- Somebody corrected the clock.
    start (fst (joins 5 (gone (minutes 70) complete))) `shouldSatisfy` (< -4)

  it "asks a member that saw us leave for the same time" $ do
    let (range, theirs) = joins 40 (gone (minutes 30) complete)
        (ours, asked) = wanted (minutes 40.1) range (Just complete)
    start <$> ours `shouldBe` Just 20
    -- There's no second request, even after some time.
    (ours >>= \back -> fst (wanted (minutes 45) back (Just theirs))) `shouldBe` Nothing
    fst (wanted (minutes 45) range asked) `shouldBe` Nothing

  it "only asks a member back if it didn't ask since the member saw us join" $ do
    let (range, _) = joined (minutes 0.05) Nothing
        asksBack time = isJust (fst (wanted (minutes time) range (Just first)))
    -- We ask 5 seconds after a member joined. Other clients do the same.
    map asksBack [0, 0.1, 0.16, 0.17, 10] `shouldBe` [False, False, False, True, True]

  it "asks for the rest, and starts again if that fails" $ do
    let (range, asked) = rest (minutes 1) (minutes (-100)) complete
    (start range, newest range - oldest range) `shouldBe` (days, 60 * (48 * 60 - 101))
    start (fst (joins 40 (gone (minutes 30) asked))) `shouldBe` 40 + days
    start (fst (joins 40 (gone (minutes 30) (answered (minutes 2) asked)))) `shouldBe` 20
    let short = answered (minutes 41) (snd (joins 40 (gone (minutes 30) complete)))
    start (fst (joins 60 (gone (minutes 50) (snd (rest (minutes 41) (minutes 35) short))))) `shouldBe` 20
    -- The member knows that this isn't a new request.
    let (_, theirs) = wanted (minutes 0.1) (fst (joined (minutes 0) Nothing)) (Just first)
    fst (wanted (minutes 20) range theirs) `shouldBe` Nothing
