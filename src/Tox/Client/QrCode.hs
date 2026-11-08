{-# LANGUAGE OverloadedStrings #-}
-- | Render scannable QR codes for Tox IDs.
module Tox.Client.QrCode
  ( toxIdQr
  ) where

import           Codec.QRCode              (ErrorLevel (L),
                                            TextEncoding (Iso8859_1),
                                            defaultQRCodeOptions, encodeText)
import           Codec.QRCode.Data.QRImage (QRImage (..))
import qualified Data.ByteString           as BS
import           Data.List                 (group)
import           Data.Text                 (Text)
import qualified Data.Vector.Unboxed       as Vector

import           Tox.Client.Png            (png)

-- | Render a Tox ID QR code as a @size@ by @size@ black-on-white PNG with a 5%
-- white border.
toxIdQr :: Int -> Text -> BS.ByteString
toxIdQr size address =
  maybe BS.empty draw (encodeText (defaultQRCodeOptions L) Iso8859_1 ("tox:" <> address))
  where
    border = size `div` 20
    draw qr = png ((255, 255, 255), (0, 0, 0)) size
      [(length ys, \x -> dark (cell x) y) | ys@(y : _) <- group (map cell [0 .. size - 1])]
      where
        n = qrImageSize qr
        cell p = (p - border) * n `div` (size - 2 * border)
        dark cx cy = cx >= 0 && cy >= 0 && cx < n && cy < n
          && qrImageData qr Vector.! (cy * n + cx)
