{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Encrypt Web Push messages as RFC 8291 says. The device then knows a
-- message came from its home.
module HTox.WebPush
  ( Keys (..)
  , newKeys
  , seal
  , encrypt
  , open
  , subscription
  ) where

import qualified Data.ByteString            as BS
import qualified Data.ByteString.Base16     as Base16
import qualified Data.ByteString.Base64.URL as Base64
import qualified Data.ByteString.Internal   as BSI
import qualified Data.ByteString.Unsafe     as BSU
import           Data.Text                  (Text)
import qualified Data.Text                  as Text
import qualified Data.Text.Encoding         as Text
import           Data.Word                  (Word8)
import           Foreign.C.Types            (CInt (..), CSize (..))
import           Foreign.ForeignPtr         (withForeignPtr)
import           Foreign.Ptr                (Ptr, castPtr)
import           Tox.Sync.Account           (Endpoint (..))
import           Tox.Sync.Id                (PublicKey (..))
import           Tox.Sync.Preview           (Preview, previewRecord)

foreign import ccall unsafe "htox_web_push_seal"
  c_seal :: Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> CSize -> Ptr Word8 -> IO CInt

foreign import ccall unsafe "htox_web_push_encrypt"
  c_encrypt :: Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> CSize -> Ptr Word8 -> IO CInt

foreign import ccall unsafe "htox_web_push_keys"
  c_keys :: Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> IO CInt

foreign import ccall unsafe "htox_web_push_open"
  c_open :: Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> Ptr Word8 -> CSize -> Ptr Word8 -> IO CInt

-- | A device's P-256 key pair and auth secret. The device publishes all but
-- the private key with its endpoint.
data Keys = Keys
  { keysPrivate :: BS.ByteString
  , keysPublic  :: BS.ByteString
  , keysAuth    :: BS.ByteString
  } deriving (Eq, Show)

-- | Salt, record size, key length and our P-256 key.
headerSize :: Int
headerSize = 16 + 4 + 1 + 65

tagSize :: Int
tagSize = 16

-- | Check that an endpoint has a P-256 key and an auth secret of the sizes
-- RFC 8291 uses.
fits :: Endpoint -> Bool
fits e = BS.length (endpointKey e) == 65 && BS.length (endpointAuth e) == 16

with :: BS.ByteString -> (Ptr Word8 -> IO a) -> IO a
with bytes f = BSU.unsafeUseAsCString bytes (f . castPtr)

writing :: Int -> (Ptr Word8 -> IO CInt) -> IO (Maybe BS.ByteString)
writing size f = do
  out <- BSI.mallocByteString size
  ok <- withForeignPtr out f
  pure (if ok == 1 then Just (BSI.BS out size) else Nothing)

-- | Encrypt a record (a message and its delimiter) with our P-256 key pair and
-- a salt.
seal :: BS.ByteString -> BS.ByteString -> BS.ByteString -> Endpoint -> BS.ByteString -> IO (Maybe BS.ByteString)
seal private public salt e record
  | BS.length private /= 32 || BS.length public /= 65 || BS.length salt /= 16 || not (fits e) || BS.null record = pure Nothing
  | otherwise = writing (headerSize + BS.length record + tagSize) $ \out ->
      with private $ \p -> with public $ \q -> with salt $ \s -> with (endpointKey e) $ \k ->
        with (endpointAuth e) $ \a -> with record $ \r -> c_seal p q s k a r (fromIntegral (BS.length record)) out

-- | Encrypt a preview or an empty message for the device behind an endpoint, with
-- a new key pair and salt.
encrypt :: Endpoint -> Maybe Preview -> IO (Maybe BS.ByteString)
encrypt e preview
  | not (fits e) = pure Nothing
  | otherwise = writing (headerSize + BS.length record + tagSize) $ \out ->
      with (endpointKey e) $ \k -> with (endpointAuth e) $ \a -> with record $ \r ->
        c_encrypt k a r (fromIntegral (BS.length record)) out
  where record = maybe "\2" previewRecord preview

newKeys :: IO (Maybe Keys)
newKeys = do
  private <- BSI.mallocByteString 32
  public <- BSI.mallocByteString 65
  auth <- BSI.mallocByteString 16
  ok <- withForeignPtr private $ \p -> withForeignPtr public $ \q -> withForeignPtr auth $ \a -> c_keys p q a
  pure (if ok == 1 then Just (Keys (BSI.BS private 32) (BSI.BS public 65) (BSI.BS auth 16)) else Nothing)

-- | Decrypt a push body. Nothing if it wasn't encrypted for these keys.
open :: Keys -> BS.ByteString -> IO (Maybe BS.ByteString)
open (Keys private public auth) body
  | BS.length private /= 32 || BS.length public /= 65 || BS.length auth /= 16 = pure Nothing
  | otherwise = do
      out <- BSI.mallocByteString (BS.length body)
      n <- withForeignPtr out $ \o -> with private $ \p -> with public $ \q -> with auth $ \a -> with body $ \b ->
        c_open p q a b (fromIntegral (BS.length body)) o
      -- The last record ends in 2 and then any padding of zeros.
      pure $ if n < 0 then Nothing else case BS.unsnoc (BS.dropWhileEnd (== 0) (BSI.BS out (fromIntegral n))) of
        Just (message, 2) -> Just message
        _                 -> Nothing

-- | Convert an endpoint to the JSON format of browsers. Any Web Push program
-- can then send to it. We add the account, which previews need.
subscription :: PublicKey -> Endpoint -> Text
subscription (PublicKey account) e = Text.concat
  [ "{\"endpoint\":\"", endpointUrl e, "\",\"keys\":{\"p256dh\":\"", encoded (endpointKey e), "\",\"auth\":\""
  , encoded (endpointAuth e), "\"},\"account\":\"", Text.decodeUtf8 (Base16.encode account), "\"}" ]
  where encoded = Text.decodeUtf8 . Base64.encodeUnpadded
