-- | Run the interface laws on a simulated network.
module Tox.Client.Toxcore.LawsSpec (spec) where

import           Control.Monad            (forM_, unless)
import           System.Environment       (lookupEnv)
import           Test.Hspec
import           Tox.Client.Toxcore.C     (cToxcore)
import           Tox.Client.Toxcore.Hs    (hsToxcore)
import           Tox.Client.Toxcore.Laws  (keeping, laws, simulatedLaws)
import           Tox.Client.Toxcore.Lean  (leanToxcore)
import           Tox.Client.Toxcore.World (simulated)

spec :: Spec
spec = do
  -- How many times the usual number of scenarios to try.
  scale <- runIO (maybe 1 read <$> lookupEnv "TOX_TEST_SCALE")
  describe "simulated: hs-toxcore, c-toxcore and lean-toxcore" $
    forM_ (laws ++ simulatedLaws) $ \(name, law) -> do
      let (available, gaps) = keeping name libraries
      unless (null available) . before (simulated (5 * scale) (map snd libraries)) . it name $ \world ->
        law world available
      forM_ gaps $ it (name <> " (not all libraries)") . pendingWith
  where
    libraries = [("hs-toxcore", hsToxcore), ("c-toxcore", cToxcore), ("lean-toxcore", leanToxcore)]
