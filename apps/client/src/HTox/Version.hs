{-# LANGUAGE OverloadedStrings #-}
-- | Build identifier. The APK build injects a hash of all inputs here to
-- distinguish builds.
module HTox.Version (version) where

import           Data.Text (Text)

version :: Text
version = "dev"
