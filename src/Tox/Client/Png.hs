{-# LANGUAGE BangPatterns #-}
-- | Just enough PNG for generated pictures: two colours without compression
-- (keeps zlib out of the Android build).
module Tox.Client.Png
  ( Rgb
  , png
  ) where

import           Data.Bits               (bit, complement, shiftR, xor, (.&.))
import qualified Data.ByteString         as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy    as BL
import qualified Data.Vector.Unboxed     as Vector
import           Data.Word               (Word32, Word8)

type Rgb = (Word8, Word8, Word8)

-- | Render a PNG in two colours. Each row has the number of times it repeats
-- and a function that says which columns have the second colour.
png :: (Rgb, Rgb) -> Int -> [(Int, Int -> Bool)] -> BS.ByteString
png (one, two) width rows = BL.toStrict . B.toLazyByteString $
  B.byteString (BS.pack [0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a])
    <> chunk "IHDR" (build $ word width <> word (sum (map fst rows))
                       <> B.word8 1      -- bits per pixel
                       <> B.word8 3      -- palette
                       <> B.word8 0 <> B.word8 0 <> B.word8 0)
    <> chunk "PLTE" (build $ rgb one <> rgb two)
    <> chunk "IDAT" (zlib scanlines)
    <> chunk "IEND" BS.empty
  where
    word = B.word32BE . fromIntegral
    rgb (r, g, b) = B.word8 r <> B.word8 g <> B.word8 b
    scanlines = BS.concat [line | (times, second) <- rows, line <- replicate times (scanline second)]
    -- Pack 8 pixels into a byte, highest bit first.
    scanline second = BS.pack $
      0 : [sum [bit (7 - n) | n <- [0 .. 7], x + n < width, second (x + n)] | x <- [0, 8 .. width - 1]]

build :: B.Builder -> BS.ByteString
build = BL.toStrict . B.toLazyByteString

chunk :: String -> BS.ByteString -> B.Builder
chunk kind body =
  B.word32BE (fromIntegral (BS.length body)) <> B.byteString typed
    <> B.word32BE (crc32 typed)
  where typed = BS.pack (map (fromIntegral . fromEnum) kind) <> body

-- | Wrap the bytes as deflate stored blocks (up to 65535 bytes each) in a zlib
-- stream.
zlib :: BS.ByteString -> BS.ByteString
zlib bytes = build $
  B.word8 0x78 <> B.word8 0x01 <> blocks bytes <> B.word32BE (adler32 bytes)
  where
    blocks rest =
      let (block, more) = BS.splitAt 65535 rest
          size = fromIntegral (BS.length block)
      in B.word8 (if BS.null more then 1 else 0)
           <> B.word16LE size <> B.word16LE (complement size)
           <> B.byteString block
           <> (if BS.null more then mempty else blocks more)

crc32 :: BS.ByteString -> Word32
crc32 = complement . BS.foldl' step 0xffffffff
  where step crc byte = (crcTable Vector.! fromIntegral ((crc `xor` fromIntegral byte) .&. 0xff)) `xor` (crc `shiftR` 8)

crcTable :: Vector.Vector Word32
crcTable = Vector.generate 256 (\n -> iterate shift (fromIntegral n) !! 8)
  where shift c = if c .&. 1 == 1 then 0xedb88320 `xor` (c `shiftR` 1) else c `shiftR` 1

adler32 :: BS.ByteString -> Word32
adler32 bytes = b * 65536 + a
  where
    (a, b) = BS.foldl' step (1, 0) bytes
    step (!x, !y) byte = let x' = (x + fromIntegral byte) `mod` 65521
                       in (x', (y + x') `mod` 65521)
