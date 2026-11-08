{-# LANGUAGE OverloadedStrings #-}
module Tox.Client.ToxcoreSpec (spec) where

import           Control.Exception       (bracket)
import           Control.Monad           (forM_, void)
import           Data.IORef              (modifyIORef', newIORef, readIORef)
import           Test.Hspec
import qualified Tox.Application.Tox     as Hs
import qualified Tox.Crypto.Core.KeyPair as KeyPair

import           Tox.Client.Toxcore
import           Tox.Client.Toxcore.Hs   (hsOptions, hsTox)

spec :: Spec
spec = do
  -- The interface states these itself. A backend with other limits would refuse
  -- what the client believes fits.
  describe "the interface's limits" $ do
    it "are those of hs-toxcore" $
      [ maxNameLength, maxStatusMessageLength, maxFriendRequestLength, maxMessageLength, maxGroupNameSize, maxPasswordSize ]
        `shouldBe`
        [ Hs.maxNameLength, Hs.maxStatusMessageLength, Hs.maxFriendRequestLength, Hs.maxMessageLength, Hs.maxGroupNameSize, Hs.maxPasswordSize ]

    it "have the file kinds of hs-toxcore" $
      (fileKindData, fileKindAvatar) `shouldBe` (Hs.fileKindData, Hs.fileKindAvatar)

  describe "the default options" $
    it "are those of hs-toxcore" $ do
      let ours = hsOptions defaultOptions
          theirs = Hs.defaultOptions
          settings o =
            ( Hs.optUdpEnabled o, Hs.optIpv6Enabled o, Hs.optUdpPorts o, Hs.optTcpPort o, Hs.optSeed o
            , Hs.optLocalDiscovery o, Hs.optProxy o, Hs.optHandshakeMode o )
      settings ours `shouldBe` settings theirs

  describe "whenFull" fullSpec
  describe "hsTox" hsSpec

fullSpec :: Spec
fullSpec =
  it "fires only when a send fails with a full queue" $
    bracket (Hs.new Hs.defaultOptions { Hs.optLocalDiscovery = False } >>= either (fail . show) pure) Hs.kill $ \hs -> do
      told <- newIORef (0 :: Int)
      base <- hsTox hs
      let refusing message chunk packet = whenFull (modifyIORef' told (+ 1)) base
            { friendSendMessage = \_ _ _ -> pure (Left message)
            , fileSendChunk = \_ _ _ _ -> pure (Left chunk)
            , friendSendLosslessPacket = \_ _ -> pure (Left packet)
            }
          pk = selfPublicKey base
          sends tox = do
            void $ friendSendMessage tox pk MessageNormal "hi"
            void $ fileSendChunk tox pk 0 0 "chunk"
            void $ friendSendLosslessPacket tox pk "\200packet"
      sends (refusing SendQueueFull FileSendQueueFull CustomSendQueueFull)
      sends (refusing SendFriendNotConnected FileFriendNotConnected CustomFriendNotConnected)
      readIORef told `shouldReturn` 3

hsSpec :: Spec
hsSpec =
  it "rejects file IDs above 255 without truncating" $
    bracket (Hs.new Hs.defaultOptions { Hs.optLocalDiscovery = False } >>= either (fail . show) pure) Hs.kill $ \hs -> do
      tox <- hsTox hs
      friend <- KeyPair.publicKey <$> KeyPair.newKeyPair
      friendAddNoRequest tox friend `shouldReturn` Right ()
      -- Slot 0 reaches hs-toxcore and reports the offline friend; 256 must not
      -- wrap around to slot 0.
      fileControl tox friend (Outgoing 0) FileCancel `shouldReturn` Left FileFriendNotConnected
      fileControl tox friend (Incoming 0) FileCancel `shouldReturn` Left FileFriendNotConnected
      fileSendChunk tox friend 0 0 "x" `shouldReturn` Left FileFriendNotConnected
      forM_ [256, maxBound] $ \n -> do
        fileControl tox friend (Outgoing n) FileCancel `shouldReturn` Left FileNotFound
        fileControl tox friend (Incoming n) FileCancel `shouldReturn` Left FileNotFound
        fileSeek tox friend n 0 `shouldReturn` Left FileNotFound
        fileSendChunk tox friend n 0 "x" `shouldReturn` Left FileNotFound
