{-# LANGUAGE OverloadedStrings #-}
module Tox.Simulation.NetworkSpec (spec) where

import           Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import           Control.Monad           (forM_)
import qualified Data.ByteString         as BS
import           Data.Foldable           (toList)
import           Data.IORef              (modifyIORef', newIORef, readIORef)
import           Test.Hspec
import           Tox.Bench.Client        (Library (..), libraries)
import           Tox.Client.Toxcore      (Engine (..), Machine (..),
                                          SaveData (..), Wires (..))
import           Tox.Simulation.Line
import           Tox.Simulation.Network

-- | Send to ourselves. Record the calls instead of processing their packets,
-- and turn off the timer so there's no other traffic.
loopback :: Access -> IO (Network, Node, BS.ByteString -> IO (), IO [(Time, [BS.ByteString])])
loopback access = do
  network <- newNetwork 1
  place <- newPlace network access
  socket <- newEmptyMVar
  calls <- newIORef []
  [engine] <- pure [ libraryEngine lib | lib <- libraries, libraryName lib == "hs" ]
  Just start <- pure (engineMachine engine)
  let record packets = do
        t <- time network
        modifyIORef' calls ((t, map snd (toList packets)) :)
      quiet machine = machine { machineDue = pure Nothing, machineDeliver = record }
      begin opts saved wires = do
        putMVar socket (wireSend wires (wireAddress wires))
        fmap quiet <$> start opts saved wires
  node <- startNode network place (StartNode engine { engineMachine = Just begin } NoSaveData False 1)
  send <- takeMVar socket
  pure (network, node, \bytes -> using network node (const (send bytes)), reverse <$> readIORef calls)

spec :: Spec
spec = do
  it "counts only the union of radio tails inside the measured window" $ do
    -- Count outgoing packets only. Nothing arrives to extend a tail.
    (network, node, send, calls) <- loopback server { accessUp = perfect { lineLoss = 1 } }
    let radio = usageRadio <$> usage network node
        advance seconds = pass network (sec seconds) (pure False)
    advance 20
    radio `shouldReturn` 0
    send "a"
    send "b"
    radio `shouldReturn` 0
    advance 4
    atStart <- radio
    atStart `shouldBe` sec 4
    radio `shouldReturn` atStart
    advance 2
    send "c"
    advance 20
    radio `shouldReturn` sec 16
    send "d"
    advance 3
    later <- radio
    later - atStart `shouldBe` sec 15
    calls `shouldReturn` []

  it "normally delivers immediately, one packet at a time" $ do
    (network, _, send, calls) <- loopback server
    send "a" >> send "b"
    pass network 10 (pure False)
    calls `shouldReturn` [(2, ["a"]), (3, ["b"])]

  forM_ [1, 2, 16] $ \limit ->
    it ("delivers all packets in order at the same read, up to " ++ show limit ++ " at a time") $ do
      (network, node, send, calls) <- loopback server
      readEvery node (ms 1) limit
      let packets = map BS.singleton [1 .. 17]
          groups [] = []
          groups xs = (ms 1, take limit xs) : groups (drop limit xs)
      mapM_ send packets
      pass network (ms 1 - 1) (pure False)
      calls `shouldReturn` []
      usageReceived <$> usage network node `shouldReturn` 17
      pass network 1 (pure False)
      calls `shouldReturn` groups packets
      used <- usage network node
      usageDatagrams used `shouldBe` 17
      usageBatches used `shouldBe` length (groups packets)

  it "leaves an arrival exactly on the boundary for the following read" $ do
    (network, node, send, calls) <- loopback server
    readEvery node (ms 1) 16
    pass network (ms 1 - 3) (pure False)
    send "a" >> send "b"
    pass network (ms 2) (pure False)
    calls `shouldReturn` [(ms 1, ["a"]), (ms 2, ["b"])]

  forM_ ["stop", "move"] $ \action ->
    it ("discards pending datagrams on " ++ action) $ do
      (network, node, send, calls) <- loopback server
      readEvery node (ms 1) 16
      send "a"
      pass network 10 (pure False)
      usageReceived <$> usage network node `shouldReturn` 1
      if action == "stop" then stopNode network node else newPlace network server >>= move network node
      pass network (ms 1) (pure False)
      calls `shouldReturn` []
