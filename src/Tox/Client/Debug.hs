{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
{-# LANGUAGE TupleSections     #-}
{-# LANGUAGE TypeApplications  #-}
-- | Runtime timing and memory reporting for the debug screen and log.
module Tox.Client.Debug
  ( Report (..)
  , Call (..)
  , callText
  , videoText
  , Runtime (..)
  , Threads
  , runtime
  , threads
  , summary
  , processRows
  , toxRows
  , recordSample
  , export
  , heapByType
  , lastCensus
  ) where

import           Control.Exception     (IOException, try)
import           Control.Monad         (forM_, unless, void)
import           Data.Int              (Int64)
import           Data.List             (isPrefixOf, sortOn)
import           Data.Map.Strict       (Map)
import qualified Data.Map.Strict       as Map
import           Data.Maybe            (mapMaybe)
import           Data.Ord              (Down (..))
import           Data.Text             (Text)
import qualified Data.Text             as Text
import qualified Data.Text.IO          as Text
import           Data.Time             (UTCTime, addUTCTime, defaultTimeLocale,
                                        formatTime)
import           Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import           Data.Word             (Word64)
import           GHC.Conc.Sync         (ThreadStatus (..), listThreads,
                                        threadLabel, threadStatus)
import           GHC.Profiling         (requestHeapCensus)
import           GHC.RTS.Flags         (DoHeapProfile (..), ProfFlags (..),
                                        getProfFlags)
import qualified GHC.Stats             as Stats
import           System.Directory      (listDirectory, removeFile)
import           System.FilePath       (dropExtension, takeExtension, (</>))
import           System.Mem            (performMajorGC)
import           Text.Read             (readMaybe)

import qualified Tox.AV                as AV
import qualified Tox.AV.Playout        as Playout
import qualified Tox.Client.Toxcore    as Tox

-- | Audio playout and video summary for a call.
data Call = Call
  { callWith  :: Text -- ^ Prefix of the friend public key.
  , callAudio :: Playout.Stats
  , callVideo :: Maybe AV.VideoStats
  , callSends :: Maybe Text -- ^ Outgoing video encoder.
  } deriving (Eq, Show)

callText :: Call -> Text
callText (Call with (Playout.Stats up down made skips) video sends) =
  "call with " <> with <> ": audio " <> n up <> " sped up, " <> n down <> " slowed down, "
  <> n made <> " blocks made up, " <> n skips <> " jumps ahead"
  <> maybe "" (("; " <>) . videoText) video
  <> maybe "" ("; sending video with " <>) sends
  where n = Text.pack . show

-- | Format video receive statistics. A smear spans from a lost frame until the
-- next requested key frame.
videoText :: AV.VideoStats -> Text
videoText v =
  "video " <> n (AV.framesCame v) <> " frames, " <> n (AV.framesLost v) <> " lost ("
  <> n (AV.framesIncomplete v) <> " incomplete), " <> n (AV.keyFramesCame v) <> " key frames, "
  <> n (AV.smears v) <> " smears over " <> n (AV.smearedFrames v) <> " frames ("
  <> n (AV.smearedMs v) <> " ms), " <> n (AV.picturesDecoded v) <> " pictures, "
  <> n (AV.decodeFailures v) <> " failed"
  where n = Text.pack . show

-- | GHC runtime statistics. Available when running with @-T@.
data Runtime = Runtime
  { rtLiveBytes  :: Word64 -- ^ After the last GC.
  , rtMaxLive    :: Word64 -- ^ Peak after any major GC.
  , rtGcs        :: Int
  , rtMajorGcs   :: Int
  , rtCpu        :: Int64 -- ^ Nanoseconds (same for the durations below).
  , rtGcElapsed  :: Int64 -- ^ How long GCs paused all threads.
  , rtElapsed    :: Int64
  , rtAllocated  :: Word64 -- ^ Bytes allocated since startup.
  , rtCopied     :: Word64 -- ^ Bytes copied by GC since startup.
  , rtMemInUse   :: Word64 -- ^ Obtained from the OS, after the last GC.
  , rtLarge      :: Word64 -- ^ Large objects (e.g. large byte arrays).
  , rtFragmented :: Word64 -- ^ In blocks retained by pinned objects.
  } deriving (Eq, Show)

-- | How many threads have each label and state.
type Threads = Map (Text, Text) Int

data Report = Report
  { reportRuntime :: Maybe Runtime
  , reportThreads :: Threads
  , reportApp     :: Map Text Tox.Lane -- ^ App lane timings.
  , reportTox     :: Map Text Tox.Lane -- ^ Tox main loop timings.
  , reportSizes   :: [Tox.Size]
  , reportTraffic :: [(Tox.Counted, Tox.Count)] -- ^ Since Tox started.
  , reportCalls   :: [Call]
  } deriving (Eq, Show)

runtime :: IO (Maybe Runtime)
runtime = Stats.getRTSStatsEnabled >>= \case
  False -> pure Nothing
  True -> Stats.getRTSStats >>= \s -> pure $ Just Runtime
    { rtLiveBytes  = Stats.gcdetails_live_bytes (Stats.gc s)
    , rtMaxLive    = Stats.max_live_bytes s
    , rtGcs        = fromIntegral (Stats.gcs s)
    , rtMajorGcs   = fromIntegral (Stats.major_gcs s)
    -- The CPU time of GCs is wrong on Android.
    , rtCpu        = Stats.cpu_ns s
    , rtGcElapsed  = Stats.gc_elapsed_ns s
    , rtElapsed    = Stats.elapsed_ns s
    , rtAllocated  = Stats.allocated_bytes s
    , rtCopied     = Stats.copied_bytes s
    , rtMemInUse   = Stats.gcdetails_mem_in_use_bytes (Stats.gc s)
    , rtLarge      = Stats.gcdetails_large_objects_bytes (Stats.gc s)
    , rtFragmented = Stats.gcdetails_block_fragmentation_bytes (Stats.gc s)
    }

threads :: IO Threads
threads = listThreads >>= fmap (Map.fromListWith (+)) . mapM (\t -> do
  name <- maybe "unnamed" Text.pack <$> threadLabel t
  status <- threadStatus t
  pure ((name, describe status), 1))
  where
    describe = \case
      ThreadRunning   -> "running"
      ThreadFinished  -> "finished"
      ThreadDied      -> "died"
      ThreadBlocked r -> "blocked on " <> Text.pack (show r)

-- | Format a single-line log summary. Report traffic since the previous report
-- if given, or since Tox started.
summary :: Maybe Report -> Report -> Text
summary before r = Text.intercalate "; " $
  [ "heap " <> mb (rtLiveBytes rt) <> " (most " <> mb (rtMaxLive rt) <> "), CPU " <> ms (rtCpu rt) <> ", GC pauses " <> ms (rtGcElapsed rt)
  | Just rt <- [reportRuntime r] ]
  ++ [ "threads " <> Text.pack (show (sum (reportThreads r))) ]
  ++ [ "busiest " <> Text.intercalate ", " (map lane busiest) | not (null busiest) ]
  ++ [ "big " <> Text.intercalate ", " [ Tox.sizeName s <> " " <> Text.pack (show (Tox.sizeCount s)) | s <- big ] | not (null big) ]
  ++ trafficSummary (maybe "since Tox started" (const "since the last") before)
       (sinceThen (maybe [] reportTraffic before) (reportTraffic r))
  ++ map callText (reportCalls r)
  where
    busiest = take 5 . sortOn (Down . Tox.laneTotal . snd) $ Map.toList (reportApp r) ++ Map.toList (reportTox r)
    lane (name, l) = name <> " " <> ms (Tox.laneTotal l) <> " in " <> Text.pack (show (Tox.laneCount l)) <> " (worst " <> ms (Tox.laneWorst l) <> ")"
    big = take 5 . sortOn (Down . Tox.sizeCount) $ filter ((> 0) . Tox.sizeCount) (reportSizes r)
    mb b = Text.pack (show (b `div` 1048576)) <> " MB"
    ms n = Text.pack (show (n `div` 1000000)) <> " ms"

-- | Extract runtime, thread, and app metrics into key-value pairs (times in
-- microseconds).
processRows :: Report -> [(Text, Int)]
processRows r =
  maybe [] runtimeRows (reportRuntime r)
  ++ [ ("threads " <> name <> " (" <> status <> ")", n) | ((name, status), n) <- Map.toList (reportThreads r) ]
  ++ laneRows "app" (reportApp r)
  where
    runtimeRows rt =
      [ ("heap live", fromIntegral (rtLiveBytes rt))
      , ("heap most live", fromIntegral (rtMaxLive rt))
      , ("heap in use", fromIntegral (rtMemInUse rt))
      , ("heap large objects", fromIntegral (rtLarge rt))
      , ("heap fragmented", fromIntegral (rtFragmented rt))
      , ("allocated", fromIntegral (rtAllocated rt))
      , ("gc copied", fromIntegral (rtCopied rt))
      , ("gc count", rtGcs rt)
      , ("gc major count", rtMajorGcs rt)
      , ("gc elapsed us", micros (rtGcElapsed rt))
      , ("cpu us", micros (rtCpu rt))
      , ("elapsed us", micros (rtElapsed rt))
      ]
    micros = fromIntegral . (`div` 1000)

-- | Return Tox metric rows for one profile, prefixed with the profile name.
toxRows :: Text -> Report -> [(Text, Int)]
toxRows profile r =
  laneRows (profile <> " tox") (reportTox r)
  ++ [ (profile <> " size " <> Tox.sizeName s, Tox.sizeCount s) | s <- reportSizes r ]
  ++ concat
    [ [ (key "packets", fromIntegral (Tox.countTimes c)), (key "bytes", fromIntegral (Tox.countBytes c)) ]
    | (what, c) <- reportTraffic r, let key k = profile <> " traffic " <> Tox.countedName what <> " " <> k ]
  ++ concatMap callRows (reportCalls r)
  where
    callRows (Call with (Playout.Stats up down made skips) video _) =
      [ (key ("audio " <> k), v) | (k, v) <- [("sped up", up), ("slowed down", down), ("made up", made), ("jumps ahead", skips)] ]
      ++ concat
        [ [ (key ("video " <> k), f v) | (k, f) <- videoFields ] | Just v <- [video] ]
      where key k = profile <> " call " <> with <> " " <> k
    videoFields =
      [ ("frames", AV.framesCame), ("lost", AV.framesLost), ("incomplete", AV.framesIncomplete)
      , ("key frames", AV.keyFramesCame), ("smears", AV.smears), ("smeared frames", AV.smearedFrames)
      , ("smeared ms", AV.smearedMs), ("pictures", AV.picturesDecoded), ("failed", AV.decodeFailures) ]

-- | Compute the traffic delta between two cumulative snapshots.
sinceThen :: [(Tox.Counted, Tox.Count)] -> [(Tox.Counted, Tox.Count)] -> [(Tox.Counted, Tox.Count)]
sinceThen old new =
  [ (what, Tox.Count (Tox.countTimes c - Tox.countTimes o) (Tox.countBytes c - Tox.countBytes o))
  | (what, c) <- new
  , let o = Map.findWithDefault (Tox.Count 0 0) what (Map.fromList old)
  , Tox.countTimes c > Tox.countTimes o ]

-- | Summarise sent and received traffic, top outbound packet types and request
-- targets.
trafficSummary :: Text -> [(Tox.Counted, Tox.Count)] -> [Text]
trafficSummary period counted =
  [ "traffic " <> period <> ": out " <> wire Tox.Sent <> ", in " <> wire Tox.Received ]
  ++ [ "most sent " <> Text.intercalate ", " [ sent k <> " " <> times c <> " (" <> kb (Tox.countBytes c) <> ")" | (k, c) <- mostSent ] | not (null mostSent) ]
  ++ [ "requests " <> Text.intercalate ", " [ Tox.purposeName p <> " " <> times c | (p, c) <- requests ] | not (null requests) ]
  where
    wire way = kb (sum [ Tox.countBytes c | (what, c) <- counted, onWire way what ])
      <> " (" <> times' (sum [ Tox.countTimes c | (Tox.Packets w Tox.Udp _, c) <- counted, w == way ]) <> " UDP packets)"
    -- Relay link counters already include relayed packet bytes.
    onWire way = \case
      Tox.Packets w Tox.Udp _ -> w == way
      Tox.RelayLink w         -> w == way
      _                       -> False
    mostSent = take 3 . sortOn (Down . Tox.countBytes . snd) $
      [ ((carrier, kind), c) | (Tox.Packets Tox.Sent carrier kind, c) <- counted ]
    sent (carrier, kind) = Tox.kindName kind <> if carrier == Tox.Relay then " over relays" else ""
    requests = sortOn (Down . Tox.countTimes . snd) [ (p, c) | (Tox.Requests p, c) <- counted ]
    times = times' . Tox.countTimes
    times' = Text.pack . show
    kb b = Text.pack (show (b `div` 1024)) <> " KB"

laneRows :: Text -> Map Text Tox.Lane -> [(Text, Int)]
laneRows prefix ls = concat
  [ [ (key "count", Tox.laneCount l), (key "total us", us (Tox.laneTotal l)), (key "worst us", us (Tox.laneWorst l)) ]
  | (name, l) <- Map.toList ls, let key what = prefix <> " lane " <> name <> " " <> what ]
  where us = fromIntegral . (`div` 1000)

-- | Export history window (in seconds).
window :: Integer
window = 30 * 60

-- | Wall-clock duration per sample file in seconds (whole files expire
-- together).
block :: Integer
block = 10 * 60

-- | List debug sample files with start timestamps. Unparsed timestamps indicate
-- leftover files.
sampleFiles :: FilePath -> IO [(Maybe Integer, FilePath)]
sampleFiles dir = do
  names <- listDirectory dir
  pure [ (readMaybe (drop (length prefix) (dropExtension n)), dir </> n)
       | n <- names, prefix `isPrefixOf` n, takeExtension n == ".tsv" ]
  where prefix = "debug-"

-- | Write a debug sample to disk to avoid skewing memory metrics. Delete files
-- older than the retention window.
recordSample :: FilePath -> UTCTime -> [(Text, Int)] -> IO ()
recordSample dir now rows = do
  let second = floor (utcTimeToPOSIXSeconds now)
      start = second `div` block * block
  files <- sampleFiles dir
  forM_ files $ \(from, path) -> unless (maybe False (\s -> s + block > second - window) from) $
    void (try @IOException (removeFile path))
  Text.appendFile (dir </> ("debug-" <> show start <> ".tsv")) (sampleLines now rows)

-- | Format a time so that it sorts by time as text.
stamp :: UTCTime -> Text
stamp = Text.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

sampleLines :: UTCTime -> [(Text, Int)] -> Text
sampleLines now rows = Text.unlines [ stamp now <> "\t" <> k <> "\t" <> Text.pack (show v) | (k, v) <- rows ]

-- | Export stored window samples plus a current sample.
export :: FilePath -> UTCTime -> [(Text, Int)] -> IO Text
export dir now rows = do
  files <- sortOn fst . mapMaybe (\(from, path) -> (, path) <$> from) <$> sampleFiles dir
  kept <- mapM (fmap (either (const Text.empty) id) . try @IOException . Text.readFile . snd) files
  let cutoff = stamp (addUTCTime (fromInteger (negate window)) now)
      recent = filter ((>= cutoff) . Text.takeWhile (/= '\t')) (concatMap Text.lines kept)
  pure (Text.unlines ("time\tname\tvalue" : recent) <> sampleLines now rows)

-- | Get the bytes on the heap by closure type, from a census that the runtime
-- writes to the file when started with @-hT@. Without @-hT@, return nothing,
-- because the file may be from an earlier run.
heapByType :: FilePath -> IO [(Text, Int)]
heapByType path = getProfFlags >>= \flags -> case doHeapProfile flags of
  NoHeapProfiling -> pure []
  _ -> do
    requestHeapCensus
    performMajorGC
    lastCensus . either (const Text.empty) id <$> try @IOException (Text.readFile path)

-- | Parse the last census in a heap profile, as bytes by closure type.
lastCensus :: Text -> [(Text, Int)]
lastCensus text =
  [ ("heap type " <> name, n) | l <- lastSample, [name, bytes] <- [Text.splitOn "\t" l]
  , Just n <- [readMaybe (Text.unpack bytes)] ]
  where
    lastSample = takeWhile (not . ("END_SAMPLE" `Text.isPrefixOf`)) . drop 1
      . dropWhile (not . ("BEGIN_SAMPLE" `Text.isPrefixOf`)) . lastBlock $ Text.lines text
    lastBlock ls = case [ i | (i, l) <- zip [0 :: Int ..] ls, "BEGIN_SAMPLE" `Text.isPrefixOf` l ] of
      []     -> []
      starts -> drop (last starts) ls
