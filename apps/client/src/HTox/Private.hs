{-# LANGUAGE CPP #-}
-- | Create owner-only files for data containing secret keys.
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

-- | Create an empty owner-only file. If a file already exists at that path, it
-- is replaced. Subsequent writes into the file will keep these permissions.
private :: FilePath -> IO ()
private path = do
  void (try (removeFile path) :: IO (Either IOException ()))
#if defined(mingw32_HOST_OS)
  -- Windows already restricts files in the user profile by default.
  BS.writeFile path BS.empty
#else
  closeFd =<< openFd path WriteOnly defaultFileFlags
    { creat = Just (unionFileModes ownerReadMode ownerWriteMode), exclusive = True }
#endif
