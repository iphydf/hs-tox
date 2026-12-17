{-# LANGUAGE OverloadedStrings #-}
-- | Build identifier. The builds with Nix inject a hash of all inputs here so we
-- can tell builds apart.
module HTox.Version (version) where

import           Data.Text (Text)

version :: Text
version = "dev"
