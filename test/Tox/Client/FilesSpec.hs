{-# LANGUAGE OverloadedStrings #-}
module Tox.Client.FilesSpec (spec) where

import           Control.Exception     (bracket)
import           Control.Monad         (forM_, (>=>))
import qualified Crypto.Hash.SHA256    as SHA256
import qualified Data.ByteString       as BS
import           Data.IORef            (modifyIORef', newIORef, readIORef,
                                        writeIORef)
import           Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import           System.Directory      (doesFileExist, listDirectory,
                                        removeFile)
import           System.IO             (hClose, openBinaryTempFile)
import           System.Posix.Resource (Resource (ResourceFileSize),
                                        ResourceLimit (..), ResourceLimits (..),
                                        getResourceLimit, setResourceLimit)
import           System.Posix.Signals  (Handler (Ignore), fileSizeLimitExceeded,
                                        installHandler)
import           System.Timeout        (timeout)
import           Test.Hspec
import qualified Tox.Application.Tox   as Hs
import qualified Tox.Client.Toxcore    as Tox
import           Tox.Client.Toxcore.Hs (hsTox)

import qualified Tox.Client.Blobs      as Blobs
import           Tox.Client.Files
import           Tox.Client.Types

-- | Run this while nobody can write anything to a file, like on a full disk.
onFullDisk :: IO a -> IO a
onFullDisk act = bracket (installHandler fileSizeLimitExceeded Ignore Nothing) (\old -> installHandler fileSizeLimitExceeded old Nothing) . const $
  bracket (getResourceLimit ResourceFileSize) (setResourceLimit ResourceFileSize) $ \limits ->
    setResourceLimit ResourceFileSize limits { softLimit = ResourceLimit 0 } >> act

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

  it "shows file names on one line and never turned around" $
    map plainName ["a b.txt", "two\nlines\x2028.txt", "\x202Egnp.exe", "\x1F389.txt", " \0", ""]
      `shouldBe` ["a b.txt", "two lines .txt", "gnp.exe", "\x1F389.txt", "file", "file"]

  -- We only write the last bytes when we close the file.
  it "ends the transfer of a small file that it can't save, from a friend or our home" . withTox $ \tox -> do
    transfers <- newTransfers
    blobs <- Blobs.newBlobs "blobs"
    let cid = ContactId "friend"
        friend = Tox.selfPublicKey tox
        bytes = BS.replicate 100 1
        blob = SHA256.hash bytes
        arriving receive = concat <$> onFullDisk (mapM (uncurry receive) [(0, bytes), (100, BS.empty)])
    Just path <- offered tox transfers "." (posixSecondsToUTCTime 0) cid friend 0 Tox.fileKindData 100 "small.txt"
    _ <- accept tox transfers friend (Receiving 0) path
    arriving (received tox transfers friend 0) `shouldReturn` [Ended cid (Receiving 0) False]
    doesFileExist path `shouldReturn` False
    Blobs.want blobs friend blob Nothing
    Blobs.offered tox blobs friend 1 100 blob
    arriving (Blobs.received tox blobs friend 1) `shouldReturn` [Blobs.Missing blob]
    listDirectory "blobs" `shouldReturn` []

  it "keeps thousands of requested chunks in order while Tox has no room" . withTox $ \base ->
    bracket (openBinaryTempFile "." "chunks" >>= \(path, h) -> path <$ hClose h) removeFile $ \path -> do
      BS.writeFile path (BS.replicate (chunks * size) 1)
      room <- newIORef False
      sent <- newIORef []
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
    withTox act = bracket (Hs.new Hs.defaultOptions { Hs.optLocalDiscovery = False } >>= either (fail . show) pure) Hs.kill (hsTox >=> act)
    -- 40 MB in chunks as large as those of a message.
    chunks = 30000
    size = 1371
