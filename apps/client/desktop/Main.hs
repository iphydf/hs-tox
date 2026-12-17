-- | Desktop hTox entry point using Qt Quick.
module Main (main) where

import           Foreign.Ptr             (Ptr)
import           Hatter                  (startMobileApp)
import           Hatter.AppContext       (AppContext)
import           Hatter.Desktop          (setResources)
import           Tox.Client.Toxcore.C    (cToxcore)
import           Tox.Client.Toxcore.Hs   (hsToxcore)
import           Tox.Client.Toxcore.Lean (leanToxcore)

import           HTox.App                (app)
import           Paths_htox_desktop      (getDataDir)

main :: IO (Ptr AppContext)
main = do
  -- Load icon assets shared with Android.
  setResources =<< getDataDir
  app [hsToxcore, cToxcore, leanToxcore] >>= startMobileApp
