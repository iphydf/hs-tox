{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Optional picture formats for outgoing images. The user can pick one per
-- chat to convert gallery and camera pictures before sending.
module Tox.Client.Pictures
  ( PictureFormat (..)
  , pictureFormats
  , qoi
  , pictureFormat
  ) where

import qualified Data.ByteString as BS
import           Data.List       (find)
import           Data.Text       (Text)

import           Tox.Client.Qoi  (encodeQoi)

data PictureFormat = PictureFormat
  { formatKey       :: Text
  , formatName      :: Text
  , formatExtension :: String
  , formatMaxPixels :: Int
    -- ^ Send larger pictures without re-encoding.
  , formatEncode    :: Int -> Int -> BS.ByteString -> Maybe BS.ByteString
    -- ^ Encode row-major RGBA pixels into the target file format.
  }

pictureFormats :: [PictureFormat]
pictureFormats = [qoi]

qoi :: PictureFormat
qoi = PictureFormat "qoi" "QOI" ".qoi" (2 ^ (25 :: Int)) encodeQoi

pictureFormat :: Text -> Maybe PictureFormat
pictureFormat key = find ((== key) . formatKey) pictureFormats
