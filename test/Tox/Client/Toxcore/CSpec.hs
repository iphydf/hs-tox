{-# LANGUAGE OverloadedStrings #-}
module Tox.Client.Toxcore.CSpec (spec) where

import           Control.Exception       (bracket)
import           Control.Monad           (forM_)
import qualified Data.Binary             as Binary
import qualified Data.ByteString.Lazy    as LBS
import           Data.Function           (on)
import           Data.List               (nubBy)
import           Test.Hspec              (Spec, describe, it, shouldBe,
                                          shouldReturn)
import           Test.QuickCheck         (arbitrary, forAll, resize, (===))
import qualified Tox.Client.Toxcore      as Tox
import           Tox.Client.Types        (GroupKind (..))
import qualified Tox.Crypto.Core.KeyPair as KeyPair
import qualified Tox.Persistence         as P
import qualified Tox.Persistence.Groups  as PG

import           Tox.Client.Toxcore.C    (cToxcore, chatIdOf, savedGroup)

spec :: Spec
spec = describe "c-toxcore" $ do
  -- Generated hs-toxcore groups grow quickly.
  it "extracts each saved group by chat ID" . forAll (resize 10 arbitrary) $ \groups -> do
    let gs = nubBy ((==) `on` chatIdOf) groups
        save = LBS.toStrict (Binary.encode (P.SaveData [P.SectionGroups (PG.Groups gs), P.SectionEOF]))
        alone g = LBS.toStrict (Binary.encode (P.SaveData [P.SectionGroups (PG.Groups [g]), P.SectionEOF]))
    map (`savedGroup` save) (map chatIdOf gs) === map (Just . alone) gs

  it "preserves a group across a restart" $ do
    keys <- KeyPair.newKeyPair
    let options = Tox.defaultOptions
          { Tox.optSaveData = Tox.SecretKey (KeyPair.secretKey keys)
          , Tox.optUdpEnabled = False
          , Tox.optLocalDiscovery = False
          , Tox.optLogger = \_ _ -> pure ()
          }
    Right tox <- Tox.engineStart cToxcore options []
    Just g <- Tox.groupNew tox True "group" "me"
    Just saved <- Tox.groupSave tox g
    Tox.kill tox
    Right tox' <- Tox.engineStart cToxcore options [(NgcGroup, saved)]
    restored <- Tox.groupRestore tox' saved
    Tox.kill tox'
    restored `shouldBe` Just g

  it "rejects file IDs above 255 without truncating" $ do
    friend <- KeyPair.publicKey <$> KeyPair.newKeyPair
    let options = Tox.defaultOptions
          { Tox.optUdpEnabled = False
          , Tox.optLocalDiscovery = False
          , Tox.optLogger = \_ _ -> pure ()
          }
        start = Tox.engineStart cToxcore options [] >>= either (fail . show) pure
    bracket start Tox.kill $ \tox -> do
      -- Unknown friends still fail with FileFriendNotFound before the slot check.
      Tox.fileControl tox friend (Tox.Outgoing 256) Tox.FileCancel `shouldReturn` Left Tox.FileFriendNotFound
      Tox.fileSeek tox friend 256 0 `shouldReturn` Left Tox.FileFriendNotFound
      Tox.fileSendChunk tox friend 256 0 "x" `shouldReturn` Left Tox.FileFriendNotFound
      Tox.friendAddNoRequest tox friend `shouldReturn` Right ()
      -- Slot 0 reaches c-toxcore and reports the offline friend; 256 must not
      -- wrap around to slot 0.
      Tox.fileControl tox friend (Tox.Outgoing 0) Tox.FileCancel `shouldReturn` Left Tox.FileFriendNotConnected
      Tox.fileControl tox friend (Tox.Incoming 0) Tox.FileCancel `shouldReturn` Left Tox.FileFriendNotConnected
      Tox.fileSeek tox friend 0 0 `shouldReturn` Left Tox.FileFriendNotConnected
      Tox.fileSendChunk tox friend 0 0 "x" `shouldReturn` Left Tox.FileFriendNotConnected
      forM_ [256, maxBound] $ \n -> do
        Tox.fileControl tox friend (Tox.Outgoing n) Tox.FileCancel `shouldReturn` Left Tox.FileNotFound
        Tox.fileControl tox friend (Tox.Incoming n) Tox.FileCancel `shouldReturn` Left Tox.FileNotFound
        Tox.fileSeek tox friend n 0 `shouldReturn` Left Tox.FileNotFound
        Tox.fileSendChunk tox friend n 0 "x" `shouldReturn` Left Tox.FileNotFound
