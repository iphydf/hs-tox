{-# LANGUAGE OverloadedStrings #-}
-- | Tests for online profiles. Their Tox library isn't connected to a network.
module HTox.AppSpec
  ( spec
  , unplugged
  , withAppDir
  ) where

import           Control.Concurrent             (readMVar, threadDelay)
import           Control.Exception              (bracket)
import           Control.Monad                  (forever)
import           Data.IORef                     (newIORef)
import qualified Data.Map.Strict                as Map
import qualified Data.Text                      as Text
import           Foreign.C.String               (CString, newCString)
import           System.Directory               (getTemporaryDirectory,
                                                 removePathForcibly)
import           System.FilePath                ((</>))
import           System.Mem                     (performMajorGC)
import           System.Posix.Temp              (mkdtemp)
import           System.Timeout                 (timeout)
import           Test.Hspec

import qualified Tox.Client.Debug               as Debug
import qualified Tox.Client.Toxcore             as Tox
import           Tox.Client.Toxcore             (Engine (..), Machine (..),
                                                 Tox (..), Wires (..))
import           Tox.Client.Toxcore.Hs          (hsToxcore)
import qualified Tox.Client.Update              as Client
import qualified Tox.Core.Time                  as Time
import           Tox.Network.Core.HostAddress   (HostAddress (..),
                                                 tupleToHostAddress)
import           Tox.Network.Core.SocketAddress (SocketAddress (..))

import           HTox.App
import           HTox.Model
import           HTox.Sample                    (at, sample)
import qualified HTox.Store                     as Store

foreign import ccall "setAppFilesDir" setAppFilesDir :: CString -> IO ()

-- | A Tox library that never hears from anyone.
unplugged :: Engine
unplugged = hsToxcore { engineStart = \options saved ->
    maybe (fail "hs-toxcore has no machine") (\start -> fmap alone <$> start options saved silence) (engineMachine hsToxcore) }
  where
    alone machine = (machineTox machine)
      { selfConnectionStatus = pure Tox.ConnectedUdp
      , nextEvent = forever (threadDelay maxBound) }
    silence = Wires
      { wireNow = pure (Time.fromSeconds 1000)
      , wireAddress = SocketAddress (IPv4 (tupleToHostAddress (198, 18, 0, 1))) 33445
      , wireSend = \_ _ -> pure ()
      , wireOpen = \_ -> pure 0
      , wireWrite = \_ _ -> pure ()
      , wireShut = \_ -> pure ()
      }

-- | Run a test with an empty app directory of its own. The app of an earlier
-- test may still be running.
withAppDir :: (FilePath -> IO a) -> IO a
withAppDir = bracket start removePathForcibly
  where
    start = do
      dir <- getTemporaryDirectory >>= mkdtemp . (</> "htox-app-test-")
      -- Hatter keeps the string.
      newCString dir >>= setAppFilesDir
      pure dir

withHub :: (Hub -> IO a) -> IO a
withHub act = withAppDir $ \dir -> bracket (newIORef (pure ()) >>= \redraw -> newHub dir [unplugged] redraw (pure ())) stopHub act

-- | Wait until an action returns this value.
soon :: Eq a => a -> IO a -> IO (Maybe ())
soon expected act = timeout 10000000 wait
  where wait = act >>= \value -> if value == expected then pure () else threadDelay 10000 >> wait

spec :: Spec
spec = describe "online profiles" $ do
  it "ends all threads when it stops" $ do
    let running = sum . Map.filterWithKey (\(name, status) _ -> "htox " `Text.isPrefixOf` name && status `notElem` ["finished", "died"]) <$> Debug.threads
    idle <- running
    withHub $ \_ -> (> idle) <$> running `shouldReturn` True
    -- Some threads only end when the garbage collector finds that nothing can wake them.
    soon idle (performMajorGC >> running) `shouldReturn` Just ()

  it "registers a linked profile with the push app that the user chooses" . withHub $ \hub -> do
    let home = profileToxId (clientProfile (modelClient sample))
    pid <- Store.newLinkedProfile (hubDatabase hub) home ("pair:" <> Text.replicate 32 "0") (at 3 9 0)
    session <- sessionFor hub pid
    device <- clientDevice . modelClient <$> readMVar (sessionModel session)
    let choose choice = timeout 10000000 . sessionFire session . ClientEvent $ Client.SetDevice device { settingWhileClosed = choice }
        registered = fmap Store.registrationApp <$> Store.registration (Store.profileStore (hubDatabase hub) pid)
    choose (WakeThrough "push.example") `shouldReturn` Just ()
    soon (Just "push.example") registered `shouldReturn` Just ()
    choose StayOnline `shouldReturn` Just ()
    soon Nothing registered `shouldReturn` Just ()
