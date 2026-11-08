{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Laws for file transfers: data and avatar kinds, multi-chunk streaming,
-- seeking before resume, pause and resume, cancellation, and slot reuse.
module Tox.Client.Toxcore.Laws.Files
  ( TransferMode (..)
  , FileJob (..)
  , FileScript (..)
  , transfers
  ) where

import           Control.Monad                   (forM, forM_, unless, void,
                                                  when, zipWithM_)
import qualified Data.ByteString                 as BS
import           Data.IORef                      (IORef, modifyIORef', newIORef,
                                                  readIORef, writeIORef)
import           Data.List                       (nub, sort, sortOn)
import qualified Data.Map.Strict                 as Map
import           Data.Maybe                      (isJust)
import           Data.Word                       (Word32, Word64, Word8)
import           Test.QuickCheck
import           Test.QuickCheck.Monadic         (assert, monadicIO, monitor,
                                                  run)
import           Tox.Client.Toxcore
import           Tox.Client.Toxcore.Laws.Support

data TransferMode
  = Complete
  | PauseThenResume
  | CancelByReceiver
  | CancelBySender
  deriving (Eq, Show)

data FileJob = FileJob
  { jobFrom :: Node
  , jobKind :: Word32
  , jobSize :: Int
  , jobSeed :: Word8
  , jobName :: BS.ByteString
  , jobSeek :: Word64
  , jobMode :: TransferMode
  } deriving (Eq, Show)

jobPayload :: FileJob -> BS.ByteString
jobPayload j = BS.pack [fromIntegral ((fromIntegral (jobSeed j) + i * 31) `mod` 256) | i <- [0 .. jobSize j - 1]]

data FileScript = FileScript
  { fsNodes  :: [Int]
  , fsFaults :: [Fault]
  , fsJobs   :: [FileJob]
  } deriving (Eq, Show)

instance Arbitrary FileJob where
  arbitrary = do
    from <- elements [0, 1]
    kind <- elements [fileKindData, fileKindAvatar]
    size <- frequency
      [ (1, pure 0)
      , (3, choose (1, 200))
      , (4, choose (1500, 4200))
      ]
    seed <- arbitrary
    name <- asciiText 1 20
    mode <- frequency
      [ (5, pure Complete)
      , (2, pure PauseThenResume)
      , (2, pure CancelByReceiver)
      , (2, pure CancelBySender)
      ]
    seekPos <- if size > 20 && (mode == Complete || mode == PauseThenResume)
      then oneof [pure 0, fromIntegral <$> choose (1, size - 1)]
      else pure 0
    pure (FileJob from kind size seed name seekPos mode)

instance Arbitrary FileScript where
  arbitrary = do
    nodes <- vectorOf 2 (choose (0, 59))
    faults <- genFaults 2
    n <- choose (1, 2)
    leading <- vectorOf n arbitrary
    -- Always end with a complete transfer so slot reuse after cancel or
    -- completion is exercised.
    tailJob <- arbitrary `suchThat` (\j -> jobMode j == Complete && jobSize j > 0)
    pure (FileScript nodes faults (leading ++ [tailJob]))

  shrink s =
    [ s { fsFaults = fewer } | fewer <- shrinkList (const []) (fsFaults s) ] ++
    [ s { fsJobs = fewer } | fewer <- shrinkList (const []) (fsJobs s), not (null fewer) ]

data JobOutcome = JobOutcome
  { joOfferOk    :: Bool
  , joFinishedOk :: Bool
  , joBytesOk    :: Bool
  } deriving (Eq, Show)

runJob :: World -> [Peer] -> [IORef Seen] -> Int -> FileJob -> IO JobOutcome
runJob world peers seen idx job@(FileJob from kind _ _ name seekPos mode) = do
  let payload = jobPayload job
      to = 1 - from
      sender = peerTox (peers !! from)
      receiver = peerTox (peers !! to)
      senderKey = selfPublicKey sender
      receiverKey = selfPublicKey receiver
      look = zipWithM_ watch seen peers
      fid = BS.pack [fromIntegral ((idx * 37 + i) `mod` 256) | i <- [0 .. 31]]
      clearTransfer s = s
        { seenFileChunks = Map.empty
        , seenFileRequests = []
        , seenFileControls = Map.empty
        }
  -- Clear per-transfer event logs before starting so reused file numbers never
  -- mix chunks or control events from an earlier job.
  look
  modifyIORef' (seen !! from) clearTransfer
  modifyIORef' (seen !! to) clearTransfer
  prevOffers <- length . Map.findWithDefault [] senderKey . seenFileOffers <$> readIORef (seen !! to)
  sendRes <- fileSend sender receiverKey kind (fromIntegral (BS.length payload)) (Just fid) name
  case sendRes of
    Left _ -> pure (JobOutcome False False False)
    Right outNum -> do
      -- Wait for the receiver to observe the new file offer.
      eventually world arriveBound $ do
        look
        offers <- Map.findWithDefault [] senderKey . seenFileOffers <$> readIORef (seen !! to)
        pure (length offers > prevOffers)
      look
      offers <- Map.findWithDefault [] senderKey . seenFileOffers <$> readIORef (seen !! to)
      case offers of
        offer : _ | length offers > prevOffers -> do
          let inNum = offerNumber offer
              offerOk = offerKind offer == kind
                && offerSize offer == fromIntegral (BS.length payload)
                && offerFileId offer == fid
                && offerName offer == name
          case mode of
            CancelByReceiver -> do
              r <- fileControl receiver senderKey (Incoming inNum) FileCancel
              eventually world arriveBound $ do
                look
                ctls <- Map.findWithDefault [] (receiverKey, Outgoing outNum) . seenFileControls <$> readIORef (seen !! from)
                pure (FileCancel `elem` ctls)
              look
              ctls <- Map.findWithDefault [] (receiverKey, Outgoing outNum) . seenFileControls <$> readIORef (seen !! from)
              pure (JobOutcome offerOk (r == Right () && FileCancel `elem` ctls) True)
            CancelBySender -> do
              r <- fileControl sender receiverKey (Outgoing outNum) FileCancel
              eventually world arriveBound $ do
                look
                ctls <- Map.findWithDefault [] (senderKey, Incoming inNum) . seenFileControls <$> readIORef (seen !! to)
                pure (FileCancel `elem` ctls)
              look
              ctls <- Map.findWithDefault [] (senderKey, Incoming inNum) . seenFileControls <$> readIORef (seen !! to)
              pure (JobOutcome offerOk (r == Right () && FileCancel `elem` ctls) True)
            _ -> do
              seekOk <- if seekPos > 0
                then (== Right ()) <$> fileSeek receiver senderKey inNum seekPos
                else pure True
              resOk <- (== Right ()) <$> fileControl receiver senderKey (Incoming inNum) FileResume
              pendingReqs <- newIORef ([] :: [(Word64, Int)])
              senderDone <- newIORef False
              didPause <- newIORef (mode /= PauseThenResume || BS.length payload - fromIntegral seekPos <= 1371)
              let pump = do
                    look
                    -- Take newly arrived chunk requests for this transfer.
                    reqs <- reverse . seenFileRequests <$> readIORef (seen !! from)
                    let (mine, other) = foldr (\r@(pk, n, pos, len) (m, o) ->
                          if pk == receiverKey && n == outNum then ((pos, len) : m, o) else (m, r : o)) ([], []) reqs
                    modifyIORef' (seen !! from) (\s -> s { seenFileRequests = reverse other })
                    modifyIORef' pendingReqs (++ mine)
                    -- Service queued chunk requests, retrying if the send queue is full.
                    queued <- readIORef pendingReqs
                    remaining <- serve queued
                    writeIORef pendingReqs remaining
                    -- If PauseThenResume is active, pause once the first chunk lands, then resume.
                    pausedAlready <- readIORef didPause
                    unless pausedAlready $ do
                      chunks <- Map.findWithDefault [] (senderKey, inNum) . seenFileChunks <$> readIORef (seen !! to)
                      when (any (not . BS.null . snd) chunks) $ do
                        writeIORef didPause True
                        void (fileControl receiver senderKey (Incoming inNum) FilePause)
                        worldPass world 300
                        void (fileControl receiver senderKey (Incoming inNum) FileResume)
                    sDone <- readIORef senderDone
                    rChunks <- Map.findWithDefault [] (senderKey, inNum) . seenFileChunks <$> readIORef (seen !! to)
                    let rDone = any (BS.null . snd) rChunks
                    pure (sDone && rDone)
                  serve [] = pure []
                  serve ((_, 0) : rest) = writeIORef senderDone True >> serve rest
                  serve ((pos, len) : rest) = do
                    let slice = BS.take len (BS.drop (fromIntegral pos) payload)
                    fileSendChunk sender receiverKey outNum pos slice >>= \case
                      Right () -> serve rest
                      Left FileSendQueueFull -> pure ((pos, len) : rest)
                      Left _ -> pure rest
              eventually world arriveBound pump
              sDone <- readIORef senderDone
              rChunks <- Map.findWithDefault [] (senderKey, inNum) . seenFileChunks <$> readIORef (seen !! to)
              let rDone = any (BS.null . snd) rChunks
                  reassembled = reassemble seekPos [ c | c@(_, bs) <- rChunks, not (BS.null bs) ]
                  expectedBytes = BS.drop (fromIntegral seekPos) payload
              pure (JobOutcome (offerOk && seekOk && resOk) (sDone && rDone) (reassembled == Just expectedBytes))
        _ -> pure (JobOutcome False False False)

-- | Reassemble contiguous non-overlapping chunks starting at @start@.
reassemble :: Word64 -> [(Word64, BS.ByteString)] -> Maybe BS.ByteString
reassemble start chunks = go start (sortOn fst chunks) []
  where
    go _ [] acc = Just (BS.concat (reverse acc))
    go expected ((pos, bs) : rest) acc
      | pos /= expected = Nothing
      | otherwise = go (expected + fromIntegral (BS.length bs)) rest (bs : acc)

runTransfers :: World -> [Engine] -> FileScript -> IO [JobOutcome]
runTransfers world engines (FileScript picks faults jobs) =
  withPeers world engines picks $ \peers -> do
    seen <- forM peers $ \_ -> newIORef unseen
    let nodes = map peerTox peers
    befriendAll world peers seen [(0, 1)]
    forM_ (worldHarm world) $ \harm ->
      forM_ faults $ \(Fault a b kind nth how) -> harm (nodes !! a) (nodes !! b) kind nth how
    forM (zip [0 ..] jobs) $ \(i, job) -> runJob world peers seen i job

-- | Friends transfer files with seek, pause, cancel, and slot reuse.
transfers :: World -> [(String, Engine)] -> Property
transfers world named = withMaxSuccess (worldCases world) . property $ \generated -> monadicIO $ do
  let script = if isJust (worldHarm world) then generated else generated { fsFaults = [] }
      libraries = [fst (named !! (n `mod` length named)) | n <- fsNodes script]
  monitor (counterexample ("libraries: " <> show libraries))
  monitor (tabulate "libraries of file transfers" [unwords (sort (nub libraries))])
  before <- run (worldHarmed world)
  outcomes <- run (runTransfers world (map snd named) script)
  hit <- subtract before <$> run (worldHarmed world)
  monitor (tabulate "datagrams harmed in file transfers" [show hit])
  monitor (counterexample ("outcomes: " <> show outcomes))
  assert (all (== JobOutcome True True True) outcomes)
