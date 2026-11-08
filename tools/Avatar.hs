{-# LANGUAGE CPP             #-}
{-# LANGUAGE TemplateHaskell #-}
-- | Embedded echo bot avatar. We split this out because compiling Template
-- Haskell otherwise loads C libraries.
module Avatar (avatar) where

import qualified Data.ByteString as BS
import           Data.FileEmbed  (embedFile)

avatar :: BS.ByteString
avatar = $(embedFile AVATAR)
