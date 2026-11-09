{-# LANGUAGE OverloadedStrings #-}
module Tox.Client.ToxcoreSpec (spec) where

import           Control.Exception    (bracket)
import           Control.Monad        (void)
import           Data.IORef           (modifyIORef', newIORef, readIORef)
import           Test.Hspec
import qualified Tox.Application.Tox  as Hs

import           Tox.Client.Toxcore

spec :: Spec
spec = describe "a Tox that tells when its queue is full" $
  it "tells of each send Tox had no room for, and of no other refusal" $
    bracket (Hs.new Hs.defaultOptions { Hs.optLocalDiscovery = False } >>= either (fail . show) pure) Hs.kill $ \hs -> do
      told <- newIORef (0 :: Int)
      let refusing message chunk packet = whenFull (modifyIORef' told (+ 1)) (hsTox hs)
            { friendSendMessage = \_ _ _ -> pure (Left message)
            , fileSendChunk = \_ _ _ _ -> pure (Left chunk)
            , friendSendLosslessPacket = \_ _ -> pure (Left packet)
            }
          pk = selfPublicKey (hsTox hs)
          sends tox = do
            void $ friendSendMessage tox pk MessageNormal "hi"
            void $ fileSendChunk tox pk 0 0 "chunk"
            void $ friendSendLosslessPacket tox pk "\200packet"
      sends (refusing SendQueueFull FileSendQueueFull CustomSendQueueFull)
      sends (refusing SendFriendNotConnected FileFriendNotConnected CustomFriendNotConnected)
      readIORef told `shouldReturn` 3
