{-# LANGUAGE OverloadedStrings #-}
module Tox.Client.ThreadSpec (spec) where

import qualified Data.ByteString       as BS
import qualified Data.ByteString.Char8 as BS8
import           Data.List             (foldl')
import           Test.Hspec
import           Test.QuickCheck
import qualified Tox.Sync.Event        as Sync
import qualified Tox.Sync.Id           as Sync
import qualified Tox.Sync.Setting      as Sync
import qualified Tox.Sync.Store        as Sync

import           Tox.Client.Thread

author :: Sync.PublicKey
author = Sync.PublicKey (BS.replicate 32 0xaa)

graph :: Sync.GraphId
graph = Sync.chatGraph (Sync.GroupChat (BS.replicate 32 0x33))

-- | The home writes these messages one after another.
written :: Int -> [BS.ByteString]
written n = reverse (snd (foldl' write (Sync.emptyStore, []) [1 .. n]))
  where
    write (s, acc) i =
      let (_, bytes, s') = Sync.create graph author (Sync.nearestTime (fromIntegral i * 1000)) (message i) s in (s', bytes : acc)
    message i = Sync.Received (Just author) "Bob" (BS8.pack ("message " <> show i)) Sync.Normal

-- | Split the events into batches of these sizes (the rest goes in the last
-- batch).
batched :: [Int] -> [a] -> [[a]]
batched [] xs = [xs]
batched (n : ns) xs = let (b, rest) = splitAt n xs in b : if null rest then [] else batched ns rest

-- | Insert the batches into the store and update the thread after each one.
kept :: [[BS.ByteString]] -> (Sync.EventStore, Thread)
kept = foldl' step (Sync.emptyStore, threadIn graph Sync.emptyStore)
  where
    step (s, t) batch =
      let s' = foldl' (\x b -> either (const x) snd (Sync.insert b x)) s batch
      in (s', fst (threadAdded s' t))

spec :: Spec
spec = describe "threadAdded" $ do
  it "gives the thread all the events give when they come a few at a time" $
    property $ \(Small n) sizes ->
      let (store, t) = kept (batched (map getPositive sizes) (written (n `mod` 50)))
      in t `shouldBe` threadIn graph store

  it "gives it too when earlier events come after later ones" $
    property $ \(Small n) sizes ->
      let (store, t) = kept (batched (map getPositive sizes) (reverse (written (n `mod` 50))))
      in t `shouldBe` threadIn graph store
