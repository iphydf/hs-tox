module Main (main) where

import           Test.Hspec

import qualified HTox.AppSpec
import qualified HTox.EmojiSpec
import qualified HTox.EventStoreSpec
import qualified HTox.ExtensionSpec
import qualified HTox.LinksSpec
import qualified HTox.ModelSpec
import qualified HTox.PlaybackSpec
import qualified HTox.StoredSpec
import qualified HTox.StoreSpec
import qualified HTox.SyncSpec
import qualified HTox.UserSpec
import qualified HTox.ViewSpec
import qualified HTox.WebPushSpec
import qualified HTox.WhileClosedSpec

main :: IO ()
main = hspec $ do
  describe "App" HTox.AppSpec.spec
  describe "Emoji" HTox.EmojiSpec.spec
  describe "Event store" HTox.EventStoreSpec.spec
  describe "Extension" HTox.ExtensionSpec.spec
  describe "Links" HTox.LinksSpec.spec
  describe "Model" HTox.ModelSpec.spec
  describe "Playback" HTox.PlaybackSpec.spec
  describe "Store" HTox.StoreSpec.spec
  describe "Stored" HTox.StoredSpec.spec
  describe "Sync" HTox.SyncSpec.spec
  describe "User" HTox.UserSpec.spec
  describe "View" HTox.ViewSpec.spec
  describe "Web Push" HTox.WebPushSpec.spec
  describe "While closed" HTox.WhileClosedSpec.spec
