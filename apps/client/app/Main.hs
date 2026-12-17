module Main (main) where

import           Foreign.Ptr             (Ptr)
import           Hatter                  (startMobileApp)
import           Hatter.AppContext       (AppContext)
import           Tox.Client.Toxcore.C    (cToxcore)
import           Tox.Client.Toxcore.Hs   (hsToxcore)
import           Tox.Client.Toxcore.Lean (leanToxcore)

import           HTox.App                (app)

main :: IO (Ptr AppContext)
main = app [hsToxcore, cToxcore, leanToxcore] >>= startMobileApp
