{-# LANGUAGE BangPatterns #-}
-- | Just enough PNG for pictures that we make. We don't compress them, which keeps
-- zlib out of the Android build.
module Tox.Client.Png
  ( Rgb
  , png
  , rgbaPng
  , pngSize
  , be32
  , maxPixels
  ) where

import           Control.Monad           (guard)
import           Data.Bits               (bit, complement, shiftL, shiftR, xor,
                                          (.&.), (.|.))
import qualified Data.ByteString         as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy    as BL
import qualified Data.Vector.Unboxed     as Vector
import           Data.Word               (Word32, Word8)

type Rgb = (Word8, Word8, Word8)

-- | Render a PNG in two colours. Each row has the number of times it repeats
-- and a function that says which columns have the second colour.
png :: (Rgb, Rgb) -> Int -> [(Int, Int -> Bool)] -> BS.ByteString
png (one, two) width rows = file width (sum (map fst rows)) 1 palette (chunk "PLTE" (build $ rgb one <> rgb two)) scanlines
  where
    palette = 3
    rgb (r, g, b) = B.word8 r <> B.word8 g <> B.word8 b
    scanlines = BS.concat [line | (times, second) <- rows, line <- replicate times (scanline second)]
    -- Pack 8 pixels into a byte, highest bit first.
    scanline second = BS.pack $
      0 : [sum [bit (7 - n) | n <- [0 .. 7], x + n < width, second (x + n)] | x <- [0, 8 .. width - 1]]

-- | Render a PNG of this width and height from RGBA pixels. There must be a zero
-- before each row.
rgbaPng :: Int -> Int -> BS.ByteString -> BS.ByteString
rgbaPng width height = file width height 8 rgba mempty
  where rgba = 6

-- | Get the width and height of a PNG.
pngSize :: BS.ByteString -> Maybe (Int, Int)
pngSize bytes = (be32 16 bytes, be32 20 bytes) <$ guard (BS.length bytes >= 24 && signature `BS.isPrefixOf` bytes)

-- | Read a number of 4 bytes at an offset.
be32 :: Int -> BS.ByteString -> Int
be32 at = BS.foldl' (\n byte -> n `shiftL` 8 .|. fromIntegral byte) 0 . BS.take 4 . BS.drop at

-- | Maximum number of pixels in a picture.
maxPixels :: Int
maxPixels = 2 ^ (25 :: Int)

-- | Put the parts together: the size, the bits per value, the type of the colours,
-- more chunks and the rows.
file :: Int -> Int -> Word8 -> Word8 -> B.Builder -> BS.ByteString -> BS.ByteString
file width height bits colours more scanlines = BL.toStrict . build $
  B.byteString signature
    <> chunk "IHDR" (build $ word width <> word height <> B.word8 bits <> B.word8 colours <> B.word8 0 <> B.word8 0 <> B.word8 0)
    <> more
    <> chunk "IDAT" (zlib scanlines)
    <> chunk "IEND" BL.empty
  where word = B.word32BE . fromIntegral

signature :: BS.ByteString
signature = BS.pack [0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a]

build :: B.Builder -> BL.ByteString
build = B.toLazyByteString

chunk :: String -> BL.ByteString -> B.Builder
chunk kind body =
  B.word32BE (fromIntegral (BL.length body)) <> B.lazyByteString typed
    <> B.word32BE (crc32 typed)
  where typed = BL.pack (map (fromIntegral . fromEnum) kind) <> body

-- | Wrap the bytes as deflate stored blocks (up to 65535 bytes each) in a zlib
-- stream.
zlib :: BS.ByteString -> BL.ByteString
zlib bytes = build $
  B.word8 0x78 <> B.word8 0x01 <> blocks (pieces bytes) <> B.word32BE (adler32 bytes)
  where
    blocks (block : more) =
      let size = fromIntegral (BS.length block)
      in B.word8 (if null more then 1 else 0)
           <> B.word16LE size <> B.word16LE (complement size)
           <> B.byteString block
           <> blocks more
    blocks [] = mempty

-- | Split the bytes into pieces of up to 65535 bytes. There's at least one.
pieces :: BS.ByteString -> [BS.ByteString]
pieces bytes = case BS.splitAt 65535 bytes of
  (piece, more) | BS.null more -> [piece]
                | otherwise    -> piece : pieces more

crc32 :: BL.ByteString -> Word32
crc32 = complement . BL.foldl' step 0xffffffff
  where step crc byte = (crcTable `Vector.unsafeIndex` fromIntegral ((crc `xor` fromIntegral byte) .&. 0xff)) `xor` (crc `shiftR` 8)

crcTable :: Vector.Vector Word32
crcTable = Vector.generate 256 (\n -> iterate shift (fromIntegral n) !! 8)
  where shift c = if c .&. 1 == 1 then 0xedb88320 `xor` (c `shiftR` 1) else c `shiftR` 1

adler32 :: BS.ByteString -> Word32
adler32 bytes = fromIntegral (b * 65536 + a)
  where
    Sums a b = foldl' piece (Sums 1 0) (pieces bytes)
    -- The sums of a piece fit in an Int, so we can wait with the division.
    piece sums = (\(Sums x y) -> Sums (x `mod` 65521) (y `mod` 65521)) . BS.foldl' step sums
    step (Sums x y) byte = let x' = x + fromIntegral byte in Sums x' (y + x')

data Sums = Sums !Int !Int
