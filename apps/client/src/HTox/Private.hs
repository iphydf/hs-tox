{-# LANGUAGE CPP #-}
-- | Create restricted files for secret keys.
module HTox.Private
  ( private
  ) where

import           Control.Exception  (IOException, try)
import           Control.Monad      (void)
import           System.Directory   (removeFile)
#if defined(mingw32_HOST_OS)
import qualified Data.ByteString    as BS
#else
import           System.Posix.Files (ownerReadMode, ownerWriteMode,
                                     unionFileModes)
import           System.Posix.IO    (OpenFileFlags (..), OpenMode (..), closeFd,
                                     defaultFileFlags, openFd)
#endif

-- | Create an empty owner-only file and replace any existing file. Copies
-- preserve these permissions.
private :: FilePath -> IO ()
private path = do
  void (try (removeFile path) :: IO (Either IOException ()))
#if defined(mingw32_HOST_OS)
  -- Windows restricts user profile files by default.
  BS.writeFile path BS.empty
#else
  closeFd =<< openFd path WriteOnly defaultFileFlags
    { creat = Just (unionFileModes ownerReadMode ownerWriteMode), exclusive = True }
#endif
