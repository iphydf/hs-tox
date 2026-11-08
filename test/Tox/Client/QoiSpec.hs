{-# LANGUAGE OverloadedStrings #-}
module Tox.Client.QoiSpec (spec) where

import qualified Data.ByteString        as BS
import qualified Data.ByteString.Base16 as Base16
import qualified Data.Vector.Storable   as VS
import           Data.Word              (Word8)
import           Test.Hspec

import           Tox.Client.Qoi

-- | Build a QOI image with the given body bytes.
picture :: Int -> Int -> [Word8] -> BS.ByteString
picture w h body = BS.pack $
  [0x71, 0x6f, 0x69, 0x66] ++ be32 w ++ be32 h ++ [4, 0] ++ body ++ [0, 0, 0, 0, 0, 0, 0, 1]
  where be32 n = [fromIntegral (n `div` 2 ^ (s :: Int)) | s <- [24, 16, 8, 0]]

pixels :: BS.ByteString -> Either String [Word8]
pixels = fmap (\(_, _, p) -> VS.toList p) . decodeQoi

spec :: Spec
spec = do
  it "decodes runs and indexes every pixel" $ do
    -- RGB, a run of 1, RGB, then the index of the first colour.
    pixels (picture 4 1 [0xfe, 10, 20, 30, 0xc0, 0xfe, 1, 2, 3, 9])
      `shouldBe` Right (concat [[10, 20, 30, 255], [10, 20, 30, 255], [1, 2, 3, 255], [10, 20, 30, 255]])
    -- A diff and a luma op, starting from black.
    pixels (picture 2 1 [0x40 + 3 * 16 + 2 * 4 + 1, 0x80 + 32 + 4, 0x88])
      `shouldBe` Right ([1, 0, 255, 255] ++ [5, 4, 3, 255])

  it "rejects truncated, oversized, and malformed images" $ do
    pixels (picture 2 1 [0xfe, 1, 2, 3]) `shouldBe` Left "data ends early"
    pixels (picture 1 1 [0xfe, 1, 2, 3, 0xc0]) `shouldBe` Left "data left over"
    pixels (picture 2 1 [0xfe, 1, 2]) `shouldBe` Left "data ends early"
    pixels (picture 300 1 [0xfe, 1, 2, 3]) `shouldBe` Left "too short"
    pixels (picture 8192 8192 []) `shouldBe` Left "bad header"
    pixels (BS.take 20 (picture 1 1 [0xfe, 1, 2, 3])) `shouldBe` Left "too short"
    pixels (BS.snoc (BS.init (picture 1 1 [0xfe, 1, 2, 3])) 2) `shouldBe` Left "bad end marker"

  it "round-trips encoded images and uses 3 channels when opaque" $ do
    let rgbaOf = BS.pack . concat
        opaque = rgbaOf [[10, 20, 30, 255], [10, 20, 30, 255], [11, 19, 31, 255], [200, 0, 7, 255], [10, 20, 30, 255], [40, 50, 60, 255]]
        clear = rgbaOf [[0, 0, 0, 0], [1, 2, 3, 128], [1, 2, 3, 128], [255, 255, 255, 255]]
    fmap (BS.take 1 . BS.drop 12) (encodeQoi 3 2 opaque) `shouldBe` Just (BS.pack [3])
    (pixels =<< maybe (Left "none") Right (encodeQoi 3 2 opaque)) `shouldBe` Right (BS.unpack opaque)
    (pixels =<< maybe (Left "none") Right (encodeQoi 2 2 clear)) `shouldBe` Right (BS.unpack clear)
    let long = rgbaOf (replicate 200 [5, 5, 5, 255] ++ [[9, 9, 9, 255]])
    (pixels =<< maybe (Left "none") Right (encodeQoi 201 1 long)) `shouldBe` Right (BS.unpack long)
    encodeQoi 2 2 opaque `shouldBe` Nothing

  it "converts a QOI image to a smaller PNG" $
    -- A single pixel. We checked these bytes with zlib.
    Base16.encode <$> qoiPng 1 (picture 2 2 [0xfe, 10, 20, 30, 0xc2]) `shouldBe` Right
      "89504e470d0a1a0a\
      \0000000d49484452000000010000000108060000001f15c489\
      \00000010494441547801010500faff000a141eff01a4013cb4e4b828\
      \0000000049454e44ae426082"
