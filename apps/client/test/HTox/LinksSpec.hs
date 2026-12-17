{-# LANGUAGE OverloadedStrings #-}
module HTox.LinksSpec (spec) where

import qualified Data.Text  as Text
import           Test.Hspec

import           HTox.Links

spec :: Spec
spec = do
  it "finds URLs and email addresses" $
    findLinks "see https://example.com/a?b=c#d, www.example.org or me@x.co" `shouldBe`
      [ ("https://example.com/a?b=c#d", "https://example.com/a?b=c#d")
      , ("www.example.org", "https://www.example.org")
      , ("me@x.co", "mailto:me@x.co") ]

  it "strips trailing punctuation and unmatched brackets" $ do
    findLinks "(at https://en.wikipedia.org/wiki/Tox_(protocol))." `shouldBe`
      [("https://en.wikipedia.org/wiki/Tox_(protocol)", "https://en.wikipedia.org/wiki/Tox_(protocol)")]
    findLinks "'www.example.com/x'!" `shouldBe` [("www.example.com/x", "https://www.example.com/x")]

  it "only links valid URLs and email addresses at word boundaries" $
    findLinks "awww.example.com xhttps://example.com file:///etc/passwd \
              \smb://host/share javascript:alert(1) https://localhost www. \
              \https://a_b.example_c.com www.example.com's me@x.co_" `shouldBe` []

  it "matches an address that looks like both a URL and an email only once" $
    findLinks (Text.replicate 300 "www.a@b.co ") `shouldBe` concat (replicate 300 (findLinks "www.a@b.co"))
