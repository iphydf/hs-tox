{-# LANGUAGE StrictData #-}
-- | Measure how well Tox works for people: how long photos and messages take, how
-- late the sound of a call is, and so on. All libraries meet the same lines.
module Main (main) where

import           Control.Concurrent    (forkIO, myThreadId, newEmptyMVar,
                                        newMVar, putMVar, takeMVar, threadDelay,
                                        withMVar)
import           Control.Exception     (SomeException, evaluate, throwIO,
                                        throwTo, try)
import           Control.Monad         (forM, forM_, forever, replicateM,
                                        unless, when)
import           Data.IORef            (atomicModifyIORef', modifyIORef',
                                        newIORef, readIORef)
import           Data.List             (intercalate)
import           Data.Maybe            (fromMaybe, listToMaybe)
import           Data.Word             (Word64)
import           Options.Applicative
import           System.CPUTime        (getCPUTime)
import           System.Environment    (getExecutablePath)
import           System.Exit           (ExitCode (..), exitFailure)
import           System.IO
import           System.Posix.Resource (Resource (..), ResourceLimit (..),
                                        ResourceLimits (..), setResourceLimit)
import           System.Process        (readProcessWithExitCode)
import           System.Timeout        (timeout)
import           Text.Printf           (hPrintf)
import           Text.Read             (readMaybe)
import           Tox.Bench.Client      (libraries, libraryName)
import           Tox.Bench.Report
import           Tox.Bench.Road
import           Tox.Bench.Situation

data Command
  = Run Options
  | Work [String]
  | Show [FilePath]
  | Compare FilePath FilePath
  | List

data Options = Options
  { optSituations :: [String]
  , optRoads      :: [String]
  , optPairs      :: [String]
  , optSeeds      :: Word64
  , optJobs       :: Int
  , optOutput     :: Maybe FilePath
  }

commands :: Parser Command
commands = hsubparser $ mconcat
  [ command "run" (info (Run <$> options) (progDesc "Measure, and show the results"))
  , command "show" (info (Show <$> some (argument str (metavar "FILE..."))) (progDesc "Show saved results"))
  , command "compare" (info (Compare <$> argument str (metavar "OLD") <*> argument str (metavar "NEW")) (progDesc "Say what changed between two files with results"))
  , command "list" (info (pure List) (progDesc "Say which situations, roads and libraries there are"))
  , command "work" (info (Work <$> many (argument str (metavar "SITUATION ROAD PAIR SEED"))) (progDesc "Run a single job"))
  ]

options :: Parser Options
options = Options
  <$> names "situations" (map situationName situations) "What to measure"
  <*> names "roads" (map roadName roads) "Between which places"
  <*> names "pairs" ["best", "tcp", "c-c", "hs-hs", "lean-lean"] "Who sends to whom: two libraries such as c-hs, tcp for an ordinary connection, or best for the loss-free reference"
  <*> option auto (long "seeds" <> value 5 <> showDefault <> help "Runs of each, with other keys, losses and speeds")
  <*> option auto (long "jobs" <> value 2 <> showDefault <> help "Runs at the same time")
  <*> optional (strOption (long "output" <> metavar "FILE" <> help "Save the results there"))
  where names name fallback what = option (split <$> str) (long name <> value fallback <> showDefaultWith (intercalate ",") <> metavar "NAME,..." <> help what)

split :: String -> [String]
split text = case break (== ',') text of
  (name, _ : rest) -> name : split rest
  (name, [])       -> [name]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  execParser (info (commands <**> helper) (progDesc "Measure how well Tox works for people")) >>= \c -> case c of
    Run opts        -> run opts
    Work job        -> work job
    Show files      -> concat <$> mapM (fmap readResults . readFile) files >>= putStr . tables
    Compare old new -> comparison <$> (readResults <$> readFile old) <*> (readResults <$> readFile new) >>= putStr
    List            -> do
      forM_ situations $ \s -> putStrLn ("situation " ++ situationName s ++ ": " ++ situationWhat s)
      forM_ roads $ \r -> putStrLn ("road " ++ roadName r ++ ": " ++ roadWhat r)
      putStrLn ("libraries: " ++ unwords (map libraryName libraries))

pairOf :: String -> Maybe Pair
pairOf "tcp" = Just Tcp
pairOf "best" = Just Best
pairOf name = case break (== '-') name of
  (a, _ : b) | [from] <- library a, [to] <- library b -> Just (Pair from to)
  _                                                   -> Nothing
  where library n = filter ((== n) . libraryName) libraries

-- | Do a job and print the result or the error. This needs its own process, because
-- we don't free all memory after a run.
work :: [String] -> IO ()
work [name, road, pair, seed]
  | [s] <- filter ((== name) . situationName) situations, [r] <- filter ((== road) . roadName) roads, Just p <- pairOf pair = do
      -- Runs need about 100 MiB. We stop at 1 GiB so that a bug can't eat up all memory.
      -- Lean reserves more than it uses, so the hard limit is higher.
      let hard = ResourceLimit (4 * 1024 * 1024 * 1024)
      setResourceLimit ResourceDataSize (ResourceLimits hard hard)
      main' <- myThreadId
      _ <- forkIO . forever $ do
        threadDelay 100000
        used <- fromMaybe 0 <$> megabytes "/proc/self/status" "VmRSS"
        when (used > 1024) $ throwTo main' (userError ("this run needs " ++ show used ++ " MiB of memory"))
      values <- situationPlay s (read seed) r p >>= mapM evaluate
      cost <- getCPUTime
      memory <- mostMemory
      putStrLn (written (Result name road pair (read seed) (fromIntegral cost / 1e12) memory values))
work job = fail ("no such job: " ++ unwords job)

-- | Get a value in MiB from a file in @/proc@.
megabytes :: FilePath -> String -> IO (Maybe Int)
megabytes file key = either (const Nothing :: IOError -> Maybe Int) find' <$> try (readFile file >>= \text -> text <$ evaluate (length text))
  where find' text = listToMaybe [ n `div` 1024 | line <- lines text, k : size : _ <- [words line], k == key ++ ":", Just n <- [readMaybe size] ]

-- | Get the maximum memory usage of this process.
mostMemory :: IO Int
mostMemory = fromMaybe 0 <$> megabytes "/proc/self/status" "VmHWM"

-- | Check whether at least a quarter of the memory is available.
enoughMemory :: IO Bool
enoughMemory = do
  available <- megabytes "/proc/meminfo" "MemAvailable"
  total <- megabytes "/proc/meminfo" "MemTotal"
  pure (fromMaybe True ((\a t -> 4 * a >= t) <$> available <*> total))

-- | We give up on a run after this many microseconds.
patience :: Int
patience = 20 * 60 * 1000000

run :: Options -> IO ()
run opts = do
  let jobs = [ [situationName s, r, p, show n] | n <- [1 .. optSeeds opts], s <- situations, situationName s `elem` optSituations opts, r <- optRoads opts, r `elem` situationRoads s, p <- optPairs opts ]
      wrong = [ s | s <- optSituations opts, s `notElem` map situationName situations ] ++ [ r | r <- optRoads opts, r `notElem` map roadName roads ] ++ [ p | p <- optPairs opts, Nothing <- [pairOf p] ]
  unless (null wrong) $ hPutStrLn stderr ("I don't know " ++ unwords wrong ++ ". See the command list.") >> exitFailure
  self <- getExecutablePath
  todo <- newIORef jobs
  results <- newIORef []
  failures <- newIORef []
  finished <- newIORef (0 :: Int)
  out <- forM (optOutput opts) (`openFile` WriteMode)
  lock <- newMVar ()
  let note job outcome = withMVar lock $ \_ -> do
        case outcome of
          Just (ExitSuccess, text, _) | [r] <- readResults text -> modifyIORef' results (r :) >> forM_ out (\h -> hPutStrLn h (written r) >> hFlush h)
          _ -> do
            let why = maybe "it took too long" (\(code, _, err) -> show code ++ " " ++ unwords (lines err)) outcome
                line = unwords job ++ ": " ++ why
            modifyIORef' failures (line :) >> hPutStrLn stderr ("failed: " ++ line)
        modifyIORef' finished (+ 1)
        n <- readIORef finished
        when (n `mod` 50 == 0) $ do
          free <- fromMaybe 0 <$> megabytes "/proc/meminfo" "MemAvailable"
          hPrintf stderr "%d of %d, %d GiB of memory available\n" n (length jobs) (free `div` 1024)
      -- Somebody else could need the memory. Wait until there's enough again.
      room tries = enoughMemory >>= \ok -> unless ok $ do
        when (tries == (0 :: Int)) $ hPutStrLn stderr "Less than a quarter of the memory is available, so I wait."
        when (tries > 600) $ hPutStrLn stderr "Still not enough memory after 10 minutes, so I stop." >> exitFailure
        threadDelay 1000000
        room (tries + 1)
      worker = atomicModifyIORef' todo (\left -> (drop 1 left, listToMaybe left)) >>= mapM_ (\job -> do
        room 0
        timeout patience (readProcessWithExitCode self ("work" : job) "") >>= note job
        worker)
  dones <- replicateM (optJobs opts) $ do
    done <- newEmptyMVar
    done <$ forkIO (try worker >>= putMVar done)
  mapM_ (\done -> takeMVar done >>= either (\e -> throwIO (e :: SomeException)) pure) dones
  mapM_ hClose out
  measured <- reverse <$> readIORef results
  putStr (tables measured)
  putStrLn ("The largest run needed " ++ show (maximum (0 : map resultMemory measured)) ++ " MiB of memory.")
  failed <- reverse <$> readIORef failures
  unless (null failed) $ putStrLn (show (length failed) ++ " of " ++ show (length jobs) ++ " runs failed:") >> mapM_ putStrLn failed >> exitFailure
