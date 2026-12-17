-- | Run hTox in a browser over a WebSocket gateway to Tox relays.
module Main (main) where

import           Hatter.Browser        (runBrowser)
import           Tox.Client.Toxcore.Hs (hsToxcore)

import           HTox.App              (app)

foreign export javascript "start" start :: IO ()

-- | Default to the TokTok gateway if unset.
foreign import javascript unsafe "if (globalThis.toxGateway === undefined) globalThis.toxGateway = 'wss://tox-gateway.onrender.com'"
  js_defaultGateway :: IO ()

start :: IO ()
start = js_defaultGateway >> runBrowser (app [hsToxcore])

-- | Nothing to do here, because the page calls 'start' directly.
main :: IO ()
main = pure ()
