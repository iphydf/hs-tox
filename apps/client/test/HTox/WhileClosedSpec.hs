{-# LANGUAGE OverloadedStrings #-}
module HTox.WhileClosedSpec (spec) where

import           Hatter.Push      (Distributor (..))
import           Test.Hspec
import           Tox.Client.Types (WhileClosed (..))

import           HTox.WhileClosed (Ways (..), choices, chosen, label, notifies)

apple, ntfy :: Distributor
apple = Distributor "apple" "Apple"
ntfy = Distributor "io.heckel.ntfy" "ntfy"

spec :: Spec
spec = do
  it "offers what the device and the profile allow" $ do
    choices (Ways True True [ntfy]) `shouldBe` [StayOnline, WakeThrough "io.heckel.ntfy", OnlyWhileOpen]
    choices (Ways True False [ntfy]) `shouldBe` [StayOnline, OnlyWhileOpen]
    choices (Ways False True [apple]) `shouldBe` [WakeThrough "apple", OnlyWhileOpen]
    choices (Ways False False [apple]) `shouldBe` [OnlyWhileOpen]

  it "replaces staying online where that's impossible" $ do
    chosen (Ways True True [ntfy]) StayOnline `shouldBe` StayOnline
    chosen (Ways False True [apple]) StayOnline `shouldBe` WakeThrough "apple"
    chosen (Ways False False [apple]) StayOnline `shouldBe` OnlyWhileOpen

  it "keeps the other choices" $ do
    chosen (Ways False True [apple]) OnlyWhileOpen `shouldBe` OnlyWhileOpen
    chosen (Ways True True []) (WakeThrough "io.heckel.ntfy") `shouldBe` WakeThrough "io.heckel.ntfy"

  it "can only wake linked profiles" $
    chosen (Ways False False [apple]) (WakeThrough "apple") `shouldBe` OnlyWhileOpen

  it "knows which pushes the system shows by itself" $ do
    notifies (Ways False True [apple]) StayOnline `shouldBe` True
    notifies (Ways False True [apple]) OnlyWhileOpen `shouldBe` False
    notifies (Ways True True [ntfy]) (WakeThrough "io.heckel.ntfy") `shouldBe` False

  it "names the push app" $ do
    label (Ways True True [ntfy]) (WakeThrough "io.heckel.ntfy") `shouldBe` "Wake through ntfy"
    label (Ways False True [apple]) (WakeThrough "apple") `shouldBe` "Notify through Apple"
    label (Ways True True []) (WakeThrough "io.heckel.ntfy") `shouldBe` "Wake through io.heckel.ntfy"
