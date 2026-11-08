{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE StrictData #-}
-- | Send a file over real sockets and a slow line from the Linux kernel. We do
-- the same in the simulation to check it. This also measures the CPU time of
-- the whole client.
--
-- We run both people in their own network namespaces and put a router in
-- between. This doesn't need root. It needs the commands ip, tc, unshare, and
-- nsenter.
module Main (main) where

import           Control.Concurrent                 (forkIO, newMVar,
                                                     threadDelay, withMVar)
import           Control.Exception                  (finally)
import           Control.Monad                      (forM, forM_, forever,
                                                     unless, void)
import qualified Crypto.Saltine.Class               as Sodium
import qualified Data.ByteString.Base16             as Base16
import qualified Data.ByteString.Char8              as BS8
import           Data.List                          (find)
import           Data.Maybe                         (isJust, listToMaybe,
                                                     mapMaybe)
import           Data.Word                          (Word16)
import           GHC.Clock                          (getMonotonicTimeNSec)
import           System.CPUTime                     (getCPUTime)
import           System.Environment                 (getArgs, getExecutablePath)
import           System.Exit                        (ExitCode (..), exitWith)
import           System.IO
import           System.Process
import           Text.Printf                        (printf)
import qualified Tox.Application.Tox                as Hs
import           Tox.Bench.Client
import           Tox.Bench.Person
import           Tox.Client.Toxcore
import           Tox.Client.Toxcore.Hs              (hsOptions)
import           Tox.Network.Core.HostAddress       (HostAddress (..),
                                                     tupleToHostAddress)
import           Tox.Network.Core.NodeInfo          (NodeInfo (NodeInfo))
import           Tox.Network.Core.SocketAddress     (SocketAddress (..))
import           Tox.Network.Core.TransportProtocol (TransportProtocol (..))
import           Tox.Simulation.Line
import           Tox.Simulation.Network

-- | A line that is the same in both directions and all the time.
data Wire = Wire
  { wireSpeed :: Double -- ^ Megabits per second.
  , wireTrip  :: Double -- ^ The round trip in milliseconds.
  , wireQueue :: Int    -- ^ Bytes.
  , wireLoss  :: Double -- ^ Percent.
  }

-- | Seconds for the whole transfer, then the CPU time of the sender and the
-- receiver.
data Took = Took (Maybe Double) Double Double

main :: IO ()
main = getArgs >>= \case
  "actor" : rest -> actor rest
  "inside" : from : to : size : line | Just wire <- wired line -> live wire from to (read size) >>= \took -> putStrLn (shown took)
  [from, to, megabytes, speed, trip, queue, loss] | Just wire <- wired [speed, trip, queue, loss] -> do
    hSetBuffering stdout LineBuffering
    let size = round (read megabytes * 1000000 :: Double)
    simulated wire from to size >>= \took -> putStrLn ("simulated: " ++ shown took)
    self <- getExecutablePath
    putStr "real:      " >> hFlush stdout
    spawnProcess "unshare" (["-rnm", self, "inside", from, to, show size] ++ [speed, trip, queue, loss]) >>= waitForProcess >>= exitWith
  _ -> putStrLn "bench-live FROM TO MEGABYTES SPEED TRIP QUEUE LOSS, for example: bench-live c hs 10 10 40 100000 1\nTwo libraries (c, hs or lean), the size of the file, and the line: Mbit/s, the round trip in ms, the bytes that can wait, and the loss in percent."
  where
    wired = \case
      [speed, trip, queue, loss] -> Just (Wire (read speed) (read trip) (read queue) (read loss))
      _                          -> Nothing
    shown (Took takes sending receiving) = printf "%s, %.2f s of CPU time to send and %.2f s to receive it" (maybe "never arrived" (printf "%.2f s") takes :: String) sending receiving

library :: String -> IO Library
library name = maybe (fail ("I don't know the library " ++ name)) pure (find ((== name) . libraryName) libraries)

--------------------------------------------------------------------------------

simulated :: Wire -> String -> String -> Int -> IO Took
simulated wire from to size = do
  stage <- newStage 1
  let network = stageNetwork stage
      -- The kernel counts 14 bytes for Ethernet as well.
      line = perfect { lineSpeed = Steady (wireSpeed wire * 1428 / 1442), lineQueue = wireQueue wire, lineDelay = ms (wireTrip wire / 2), lineLoss = wireLoss wire / 100 }
      person name seed = newPlace network (Access line perfect Open) >>= \place -> library name >>= \l -> newPerson stage place l seed
      whole bob alice = any (isJust . snd) <$> fileSoFar (personClient bob) (personKey alice)
      works = mapM (fmap usageWork . usage network . personNode)
  alice <- person from 1
  bob <- person to 2
  befriend alice bob
  pass network (sec 60) ((== ConnectedUdp) <$> connected (personClient bob) (personKey alice))
  pass network (sec 10) (pure False)
  before <- works [alice, bob]
  begins <- time network
  does alice bob (\client key -> sendFile client key size)
  pass network (sec 300) (whole bob alice)
  ok <- whole bob alice
  ends <- time network
  later <- works [alice, bob]
  case zipWith (-) later before of
    [sending, receiving] -> pure (Took (if ok then Just (fromIntegral (ends - begins) / 1000000) else Nothing) sending receiving)
    _                    -> fail "somebody is missing"

--------------------------------------------------------------------------------

-- | Do the same with real processes. This changes the current network
-- namespace, so run it in a new one.
live :: Wire -> String -> String -> Int -> IO Took
live wire from to size = do
  self <- getExecutablePath
  let begin program arguments = createProcess (proc program arguments) { std_in = CreatePipe, std_out = CreatePipe } >>= \(into, out, _, p) ->
        maybe (fail "no pipes") pure ((,,) <$> into <*> out <*> pure p)
      ask (_, out, _) = hGetLine out
      tell (into, _, _) text = hPutStrLn into text >> hFlush into
      end (into, _, p) = hClose into >> terminateProcess p >> void (waitForProcess p)
      inside pid text = "nsenter -t " ++ pid ++ " -n " ++ text
      wires n pid =
        [ printf "ip link add name m%d type veth peer name e0 netns %s" n pid
        , printf "ip addr add 10.0.%d.1/24 dev m%d && ip link set m%d up" n n n
        , inside pid (printf "ip addr add 10.0.%d.2/24 dev e0" n)
        , inside pid "ip link set e0 up"
        , inside pid "ip link set lo up"
        , inside pid (printf "ip route add default via 10.0.%d.1" n)
        -- Limit the speed where packets leave. The router adds the delay and
        -- the losses.
        , inside pid (printf "tc qdisc add dev e0 root tbf rate %fmbit burst %d limit %d" (wireSpeed wire) burst (wireQueue wire))
        , printf "tc qdisc add dev m%d root netem delay %fms loss %f%% limit 100000" n (wireTrip wire / 2) (wireLoss wire)
        ]
  -- Keep the namespaces open with processes that do nothing.
  spaces <- mapM (const (begin "unshare" ["-n", "sh", "-c", "echo $$; exec sleep 600"])) sides
  flip finally (mapM_ end spaces) $ do
    pids <- mapM ask spaces
    mapM_ command ("echo 1 > /proc/sys/net/ipv4/ip_forward" : "ip link set lo up" : concat (zipWith wires sides pids))
    server' <- begin self ["actor", "server"]
    flip finally (end server') $ do
      node <- ask server'
      people <- forM (zip pids [("1", from), ("2", to)]) $ \(pid, (side, name)) -> begin "nsenter" ["-t", pid, "-n", self, "actor", side, name, show size]
      flip finally (mapM_ end people) $ do
        keys <- mapM ask people
        forM_ (zip people (reverse keys)) $ \(person, friend) -> tell person node >> tell person friend
        times <- mapM ask people
        -- Ask both for their CPU time.
        work <- forM people $ \person -> tell person "How much work was it?" >> ask person
        case (times, map read work) of
          ([begins, ends], [sending, receiving]) -> pure (Took (if ends == "never" then Nothing else Just (fromIntegral (read ends - read begins :: Int) / 1000000)) sending receiving)
          _                                      -> fail "somebody is missing"
  where
    sides = [1, 2] :: [Int]
    -- At least two packets, or as much as leaves in a millisecond.
    burst = max 3200 (round (wireSpeed wire * 125)) :: Int

-- | Run a shell command and stop if it fails.
command :: String -> IO ()
command text = readProcessWithExitCode "sh" ["-c", text] "" >>= \(code, _, err) -> unless (code == ExitSuccess) $ fail (text ++ ": " ++ err)

-- | Run one of the processes. A person can send (1) or receive (2).
actor :: [String] -> IO ()
actor ["server"] = do
  servers <- forM [33445 .. 33448] $ \port -> Hs.new (hsOptions real { optUdpPorts = (port, port) }) >>= either (const (fail "a server didn't start")) pure
  let infos = [ NodeInfo UDP (at (127, 0, 0, 1) port) (Hs.selfDhtId s) | (port, s) <- zip [33445 ..] servers ]
  forM_ servers $ \s -> mapM_ (Hs.bootstrap s) infos
  forM_ (take 1 servers) $ says' . encoded . Hs.selfDhtId
  forever (threadDelay 1000000)
actor [side, name, size] = do
  engine <- libraryEngine <$> library name
  tox <- engineStart engine real [] >>= either (fail . show) pure
  says' (encoded (selfPublicKey tox))
  dht <- getLine >>= decoded
  friend <- getLine >>= decoded
  lock <- newMVar ()
  let turn = withMVar lock . const
      now = fromIntegral . (`div` 1000) <$> getMonotonicTimeNSec
  client <- newClient tox now (\wait act -> void . forkIO $ threadDelay wait >> turn act)
  _ <- forkIO . forever $ nextEvent tox >>= turn . answer client
  let online = (== ConnectedUdp) <$> connected client friend
      -- The first packets can get lost.
      meet tries = online >>= \ok -> unless (ok || tries <= (0 :: Int)) $ do
        turn (bootstrap tox (NodeInfo UDP (at (10, 0, read side, 1) 33445) dht))
        waits 5 online
        meet (tries - 1)
  turn (remember client friend)
  meet 20
  threadDelay 10000000
  before <- getCPUTime
  begins <- now
  if side == "1" then turn (sendFile client friend (read size)) >> says' (show begins) else do
    waits 100 (any (isJust . snd) <$> fileSoFar client friend)
    done <- mapMaybe snd <$> fileSoFar client friend
    says' (maybe "never" show (listToMaybe done))
  _ <- getLine
  later <- getCPUTime
  says' (show (fromIntegral (later - before) / 1e12 :: Double))
  forever (threadDelay 1000000)
actor other = fail ("no such actor: " ++ unwords other)

real :: Options
real = defaultOptions { optLocalDiscovery = False, optIpv6Enabled = False }

-- | Wait until this is true, but at most so many seconds.
waits :: Double -> IO Bool -> IO ()
waits left done = done >>= \ok -> unless (ok || left <= 0) $ threadDelay 5000 >> waits (left - 0.005) done

says' :: String -> IO ()
says' text = putStrLn text >> hFlush stdout

at :: (Int, Int, Int, Int) -> Word16 -> SocketAddress
at (a, b, c, d) = SocketAddress (IPv4 (tupleToHostAddress (fromIntegral a, fromIntegral b, fromIntegral c, fromIntegral d))) . fromIntegral

encoded :: PublicKey -> String
encoded = BS8.unpack . Base16.encode . Sodium.encode

decoded :: String -> IO PublicKey
decoded text = either fail (maybe (fail "no key") pure . Sodium.decode) (Base16.decode (BS8.pack text))
