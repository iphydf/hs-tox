{-# LANGUAGE OverloadedStrings #-}
module HTox.WebPushSpec (spec) where

import qualified Data.ByteString        as BS
import qualified Data.ByteString.Base16 as Base16
import           Data.Either            (fromRight)
import qualified Data.Text              as Text
import           Test.Hspec
import           Tox.Sync.Account       (Endpoint (..))
import           Tox.Sync.Id            (EventId (..), GraphId (..),
                                         PublicKey (..))
import           Tox.Sync.Preview       (Preview (..), previewRecord)

import           HTox.WebPush           (Keys (..), encrypt, newKeys, open,
                                         seal, subscription)

hex :: BS.ByteString -> BS.ByteString
hex = fromRight (error "not hex") . Base16.decode

-- The example in RFC 8291, appendix A.
device :: Endpoint
device = Endpoint "https://push.example/up/abc"
  (hex "042571b2becdfde360551aaf1ed0f4cd366c11cebe555f89bcb7b186a53339173168ece2ebe018597bd30479b86e3c8f8eced577ca59187e9246990db682008b0e")
  (hex "05305932a1c7eabe13b6cec9fda48882")
  False

deviceKeys :: Keys
deviceKeys = Keys (hex "ab5757a70dd4a53e553a6bbf71ffefea2874ec07a6b379e3c48f895a02dc33de")
  (endpointKey device) (endpointAuth device)

private, public, salt, sealed :: BS.ByteString
private = hex "c9f58f89813e9f8e872e71f42aa64e1757c9254dcc62b72ddc010bb4043ea11c"
public = hex "04fe33f4ab0dea71914db55823f73b54948f41306d920732dbb9a59a53286482200e597a7b7bc260ba1c227998580992e93973002f3012a28ae8f06bbb78e5ec0f"
salt = hex "0c6bfaadad67958803092d454676f397"
sealed = BS.concat
  [ salt, hex "0000100041", public
  , hex "f297de5b429bba7153d3a4ae0caa091fd425f3b4b5414add8ab37a19c1bbb05cf5cb5b2a2e0562d558635641ec52812c6c8ff42e95ccb86be7cd" ]

spec :: Spec
spec = do
  it "seals a message as RFC 8291's example does" $ do
    body <- seal private public salt device ("When I grow up, I want to be a watermelon" <> "\2")
    body `shouldBe` Just sealed

  it "opens RFC 8291's example with the device's keys" $
    open deviceKeys sealed `shouldReturn` Just "When I grow up, I want to be a watermelon"

  it "makes a new empty push each time" $ do
    a <- encrypt device Nothing
    b <- encrypt device Nothing
    fmap BS.length a `shouldBe` Just (86 + 1 + 16)
    fmap (BS.take 5 . BS.drop 16) a `shouldBe` Just (hex "0000100041")
    a `shouldNotBe` b

  it "describes an endpoint as browsers do" $
    subscription (PublicKey (BS.replicate 32 0xaa)) device `shouldBe`
      "{\"endpoint\":\"https://push.example/up/abc\",\"keys\":{\"p256dh\":\"BCVxsr7N_eNgVRqvHtD0zTZsEc6-VV-JvLexhqUzORcxaOzi6-AYWXvTBHm4bjyPjs7Vd8pZGH6SRpkNtoIAiw4\",\"auth\":\"BTBZMqHH6r4Tts7J_aSIgg\"},\"account\":\""
        <> Text.replicate 32 "aa" <> "\"}"

  it "opens a push for its own keys only" $ do
    Just keys <- newKeys
    Just other <- newKeys
    let mine = Endpoint "https://push.example/up/me" (keysPublic keys) (keysAuth keys) False
    Just body <- encrypt mine Nothing
    open keys body `shouldReturn` Just ""
    open other body `shouldReturn` Nothing

  it "encrypts a preview" $ do
    Just keys <- newKeys
    let mine = Endpoint "https://push.example/up/me" (keysPublic keys) (keysAuth keys) True
        preview = Preview (PublicKey (BS.replicate 32 1)) (GraphId (BS.replicate 32 2)) (EventId (BS.replicate 32 3)) "Bob" [] 1
    Just body <- encrypt mine (Just preview)
    message <- open keys body
    fmap (<> "\2") message `shouldBe` Just (BS.dropWhileEnd (== 0) (previewRecord preview))
