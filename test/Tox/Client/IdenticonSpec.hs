{-# LANGUAGE OverloadedStrings #-}
module Tox.Client.IdenticonSpec (spec) where

import qualified Data.ByteString.Base16 as Base16
import           Test.Hspec

import           Tox.Client.Identicon
import           Tox.Client.Types     (unhex)

spec :: Spec
spec = do
  it "matches the identicon layout and colours of other clients" $ do
    let picture = identicon
          (unhex "7A114177E3934588EED87E6FE8B18AF7DC581C1FBB67F973EE5BF07B6EFABB72")
    map (map fromEnum) (identiconBlocks picture) `shouldBe`
      [ [0, 0, 0, 0, 0]
      , [1, 1, 0, 1, 1]
      , [0, 0, 0, 0, 0]
      , [0, 1, 1, 1, 0]
      , [1, 0, 0, 0, 1]
      ]
    identiconColours picture `shouldBe` ((0x73, 0x26, 0x50), (0xe6, 0xb3, 0xb9))

  it "renders a valid PNG" $
    -- One pixel per block. We checked these bytes with zlib.
    Base16.encode (identiconPng 5 (identicon "key")) `shouldBe`
      "89504e470d0a1a0a\
      \0000000d4948445200000005000000050103000000b7a1b4a6\
      \00000006504c5445734026b3c3e69bdded82\
      \00000015494441547801010a00f5ff00880020005000a8007009aa02110fe70c45\
      \0000000049454e44ae426082"
