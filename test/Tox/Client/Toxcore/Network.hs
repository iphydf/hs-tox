{-# LANGUAGE LambdaCase #-}
-- | A local network for the interoperability tests.
module Tox.Client.Toxcore.Network (quiet, withNetwork) where

import           Control.Concurrent                 (forkIO, threadDelay)
import           Control.Concurrent.MVar            (newEmptyMVar, putMVar, takeMVar, tryReadMVar)
import           Control.Exception                  (finally)
import           Control.Monad                      (forM)
import qualified Crypto.Saltine.Class               as Sodium
import           Data.Maybe                         (listToMaybe)
import qualified Network.Tox.C.Events               as C
import qualified Network.Tox.C.Lifecycle            as C
import           Network.Tox.C.Marshal              (toBytes)
import qualified Network.Tox.C.Options              as C
import qualified Network.Tox.C.Tox                  as C
import qualified Network.Tox.C.Types                as C
import qualified Tox.Client.Toxcore                 as Tox
import qualified Tox.Network.Core.HostAddress       as Host
import           Tox.Network.Core.NodeInfo          (NodeInfo (NodeInfo))
import           Tox.Network.Core.PortNumber        (PortNumber (..))
import           Tox.Network.Core.SocketAddress     (SocketAddress (..))
import           Tox.Network.Core.TransportProtocol (TransportProtocol (UDP))

quiet :: Tox.Options
quiet = Tox.defaultOptions { Tox.optLocalDiscovery = False, Tox.optIpv6Enabled = False, Tox.optLogger = \_ _ -> pure () }

-- | Start a small local network of c-toxcore nodes for bootstrapping and pass
-- the address of the first node.
withNetwork :: (NodeInfo -> IO a) -> IO a
withNetwork f = do
  Right defaults <- C.defaultOptions
  -- Several networks can run at once, so there must be enough ports.
  let options = defaults { C.localDiscoveryEnabled = False, C.ipv6Enabled = False, C.startPort = C.Port 34000, C.endPort = C.Port 35000 }
      local = Host.IPv4 (Host.tupleToHostAddress (127, 0, 0, 1))
      nested 0 nodes = do
        addresses <- forM nodes $ \node -> do
          dht <- C.toxSelfGetDhtId node
          Right (C.Port udp) <- C.toxSelfGetUdpPort node
          pure (udp, dht)
        (firstPort, firstKey) <- maybe (fail "no nodes") pure (listToMaybe addresses)
        mapM_ (\node -> C.toxBootstrap node (Just "127.0.0.1") (C.Port firstPort) (Just firstKey)) (drop 1 nodes)
        done <- newEmptyMVar
        stopped <- newEmptyMVar
        let iterating = tryReadMVar done >>= \case
              Just () -> putMVar stopped ()
              Nothing -> mapM_ C.toxEventsIterate nodes >> threadDelay 20000 >> iterating
        _ <- forkIO iterating
        case Sodium.decode (toBytes firstKey) of
          Nothing -> fail "invalid DHT key"
          Just key -> f (NodeInfo UDP (SocketAddress local (PortNumber firstPort)) key)
            `finally` (putMVar done () >> takeMVar stopped)
      nested n nodes = C.withTox options (\node -> nested (n - 1) (node : nodes)) >>= either (fail . show) pure
  nested (8 :: Int) []
