module Tox.Client.AgreementSpec (spec) where

import qualified Data.Text            as Text
import           System.Environment   (lookupEnv)
import           System.FilePath      (takeFileName)
import           Test.Hspec
import           Test.QuickCheck

import           Tox.Client.Agreement (Script (..), Step (..), Who (..), run)
import           Tox.Client.People    (inMemory)

spec :: Spec
spec = do
  -- How many times the usual number of scripts to try.
  times <- runIO (maybe 1 read <$> lookupEnv "TOX_TEST_SCALE")
  it "ends with complete chats on all sides, whatever happened on the way" . withMaxSuccess (5 * times) $
    run storage 100
  it "notices that a friend restarted in the meantime" $
    run storage 100 (Script [Stops Home True, Restarts Bob, Waits 5, SaysInGroup Bob])
  -- Carol can only reach Bob at first.
  it "shows a group's topic without knowing who set it" $
    run storage 100 (Script [Cut Home Device True, SetsTopic Device, Sends Home Bob, Restarts Carol, Cut Home Carol True])
  where storage = inMemory . Text.pack . takeFileName
