{-# LANGUAGE OverloadedStrings #-}
module Tox.Bench.PersonSpec (spec) where

import           Control.Monad          (forM_)
import qualified Data.ByteString        as BS
import           Data.IORef             (modifyIORef', newIORef, readIORef)
import           Data.Maybe             (isJust)
import           Test.Hspec
import           Tox.Bench.Client
import           Tox.Bench.Person
import           Tox.Client.Toxcore     (ConnectionStatus (..))
import           Tox.Simulation.Line
import           Tox.Simulation.Network

-- | Use a line with 10 Mbit/s and a round trip of 40 ms.
access :: Nat -> Access
access = Access line line
  where line = Line (Steady 10) 250000 (ms 10) 0 0 Nothing Nothing

-- | Start two friends with the same library.
friends :: Nat -> Library -> IO (Network, Person, Person)
friends nat library = do
  stage <- newStage 1
  let network = stageNetwork stage
  alice <- newPlace network (access nat) >>= \place -> newPerson stage place library 1
  bob <- newPlace network (access Cone) >>= \place -> newPerson stage place library 2
  befriend alice bob
  pass network (sec 60) ((/= NotConnected) <$> connected (personClient alice) (personKey bob))
  pass network (sec 5) (pure False)
  pure (network, alice, bob)

-- | Send a file. Returns the seconds it takes and all packets.
sending :: Library -> IO (Double, [(Time, Int)])
sending library = do
  (network, alice, bob) <- friends Cone library
  packets <- newIORef []
  watch network $ \seen -> modifyIORef' packets ((seenAt seen, BS.length (seenPacket seen)) :)
  begins <- time network
  does alice bob (\client key -> sendFile client key 1250000)
  pass network (sec 20) (any (isJust . snd) <$> fileSoFar (personClient bob) (personKey alice))
  ends <- time network
  (,) (fromIntegral (ends - begins) / 1000000) <$> readIORef packets

spec :: Spec
spec = forM_ libraries $ \library -> describe (libraryName library) $ do
  it "sends a file at a plausible speed and does exactly the same again" $ do
    (seconds, packets) <- sending library
    -- 1.25 MB should take 1.04 seconds including headers.
    seconds `shouldSatisfy` (\t -> t > 1.04 && t < 4)
    -- One packet holds up to 1371 bytes of a file.
    length packets `shouldSatisfy` (>= 1250000 `div` 1371)
    again <- sending library
    again `shouldBe` (seconds, packets)

  it "uses a relay if there's no UDP" $ do
    (network, alice, bob) <- friends NoUdp library
    connected (personClient alice) (personKey bob) `shouldReturn` ConnectedTcp
    _ <- does alice bob (\client key -> say client key "through a relay")
    pass network (sec 5) (isJust <$> heard (personClient bob) "through a relay")
    heard (personClient bob) "through a relay" >>= (`shouldSatisfy` isJust)
