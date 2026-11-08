{-# LANGUAGE OverloadedStrings #-}
module Tox.Client.FilesSpec (spec) where

import           Control.Exception     (bracket)
import           Control.Monad         (forM_)
import qualified Data.ByteString       as BS
import           Data.IORef            (modifyIORef', newIORef, readIORef,
                                        writeIORef)
import           System.Directory      (removeFile)
import           System.IO             (hClose, openBinaryTempFile)
import           System.Timeout        (timeout)
import           Test.Hspec
import qualified Tox.Application.Tox   as Hs
import qualified Tox.Client.Toxcore    as Tox
import           Tox.Client.Toxcore.Hs (hsTox)

import           Tox.Client.Files
import           Tox.Client.Types

spec :: Spec
spec = do
  it "truncates long file names to 255 characters while preserving the extension" $ do
    let name = replicate 251 'a' ++ ".pdf"
        path = fitted "1793830661369-0-" name
    length path `shouldBe` 255
    drop 251 path `shouldBe` ".pdf"
    fitted "1-0-" "short.txt" `shouldBe` "1-0-short.txt"
    -- Names from friends may be all extension.
    length (fitted "1-0-" ("x." ++ replicate 300 'y')) `shouldBe` 255

  it "keeps thousands of requested chunks in order while Tox has no room" $
    bracket (Hs.new Hs.defaultOptions { Hs.optLocalDiscovery = False } >>= either (fail . show) pure) Hs.kill $ \hs ->
    bracket (openBinaryTempFile "." "chunks" >>= \(path, h) -> path <$ hClose h) removeFile $ \path -> do
      BS.writeFile path (BS.replicate (chunks * size) 1)
      room <- newIORef False
      sent <- newIORef []
      base <- hsTox hs
      let tox = base
            { Tox.fileSend = \_ _ _ _ _ -> pure (Right 0)
            , Tox.fileSendChunk = \_ _ position bytes -> readIORef room >>= \free ->
                if free then Right () <$ modifyIORef' sent ((position, BS.length bytes) :) else pure (Left Tox.FileSendQueueFull)
            }
          friend = Tox.selfPublicKey base
          positions = [ fromIntegral (n * size) | n <- [0 .. chunks - 1] ]
      transfers <- newTransfers
      _ <- offer tox transfers (ContactId "friend") friend path "chunks" (fromIntegral (chunks * size)) Nothing
      done <- timeout 5000000 $ do
        forM_ positions $ \position -> requested tox transfers friend 0 position size
        writeIORef room True
        flush tox transfers
      fmap (const ()) done `shouldBe` Just ()
      reverse <$> readIORef sent `shouldReturn` map (\position -> (position, size)) positions
  where
    -- 40 MB in chunks as large as those of a message.
    chunks = 30000
    size = 1371
