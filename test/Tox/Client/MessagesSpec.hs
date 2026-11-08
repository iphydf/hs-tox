module Tox.Client.MessagesSpec (spec) where

import qualified Data.ByteString       as BS
import qualified Data.ByteString.Char8 as Char8
import           Data.Either           (isRight)
import qualified Data.Text             as Text
import qualified Data.Text.Encoding    as Text
import           Test.Hspec
import           Test.QuickCheck

import           Tox.Client.Messages

spec :: Spec
spec = do
  it "splits messages into chunks within the byte limit without losing bytes" $
    property $ \(Positive n) s -> let limit = 4 + n `mod` 64; bytes = Text.encodeUtf8 (Text.pack s) in
      mconcat (split limit bytes) == bytes && all ((<= limit) . BS.length) (split limit bytes)

  it "never splits a UTF-8 character" $
    property $ \(Positive n) s -> let limit = 4 + n `mod` 64 in
      all (isRight . Text.decodeUtf8') (split limit (Text.encodeUtf8 (Text.pack s)))

  it "splits after a space in the second half of a chunk" $
    split 10 (Char8.pack "aaaaaa bbbbbbb") `shouldBe` map Char8.pack ["aaaaaa ", "bbbbbbb"]
