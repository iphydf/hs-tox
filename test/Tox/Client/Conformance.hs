{-# LANGUAGE OverloadedStrings #-}
-- | Read the sync conformance cases in @test/conformance@, which
-- @tools/update-sync-conformance@ copies from rs-toxcore-c.
module Tox.Client.Conformance
  ( readCases
  , (!)
  , array
  , str
  , bytes
  ) where

import qualified Data.Aeson             as Aeson
import qualified Data.Aeson.Key         as Key
import qualified Data.Aeson.KeyMap      as KeyMap
import qualified Data.ByteString        as BS
import qualified Data.ByteString.Base16 as Base16
import           Data.Maybe             (fromMaybe)
import qualified Data.Text              as Text
import qualified Data.Text.Encoding     as Text
import qualified Data.Vector            as Vector
import           System.Directory       (doesFileExist)

-- | Read a conformance case file. Cabal runs tests in @hs-tox@, while Bazel
-- runs them from the workspace root.
readCases :: FilePath -> IO (Either String Aeson.Value)
readCases file = do
  here <- doesFileExist ("test/conformance/" <> file)
  Aeson.eitherDecodeFileStrict ((if here then "" else "hs-tox/") <> "test/conformance/" <> file)

(!) :: Aeson.Value -> Text.Text -> Aeson.Value
Aeson.Object o ! k = fromMaybe Aeson.Null (KeyMap.lookup (Key.fromText k) o)
_ ! _              = Aeson.Null

array :: Aeson.Value -> [Aeson.Value]
array (Aeson.Array v) = Vector.toList v
array _               = []

str :: Aeson.Value -> Text.Text
str (Aeson.String t) = t
str _                = ""

bytes :: Aeson.Value -> BS.ByteString
bytes = either error id . Base16.decode . Text.encodeUtf8 . str
