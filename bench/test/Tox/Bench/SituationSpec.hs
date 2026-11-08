module Tox.Bench.SituationSpec (spec) where

import           Test.Hspec
import           Tox.Bench.Client    (Library (..), libraries)
import           Tox.Bench.Road      (Road (..), roads)
import           Tox.Bench.Situation
import           Tox.Client.Toxcore  (Engine (..), Machine (..), Tox (..))

spec :: Spec
spec = do
  it "does not charge CPU per MB for a transfer that never arrived" $ do
    [video] <- pure [ s | s <- situations, situationName s == "video" ]
    [home] <- pure [ r | r <- roads, roadName r == "home" ]
    [hs] <- pure [ lib | lib <- libraries, libraryName lib == "hs" ]
    let engine = libraryEngine hs
    Just start <- pure (engineMachine engine)
    -- Accept the offer but send no bytes.
    let stall machine = machine { machineTox = (machineTox machine) { fileSend = \_ _ _ _ _ -> pure (Right 0) } }
        begin opts saved wires = fmap stall <$> start opts saved wires
        sender = hs { libraryEngine = engine { engineMachine = Just begin } }
    situationPlay video 1 home (Pair sender hs) `shouldReturn` replicate (length (situationNumbers video)) Nothing
