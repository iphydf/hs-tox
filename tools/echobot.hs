{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE MultiWayIf        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
{-# LANGUAGE TupleSections     #-}
{-# LANGUAGE TypeApplications  #-}
-- | A Tox echo bot on hs-toxcore and hs-toxav. It echoes friend messages,
-- files, audio/video calls, and messages in invited groups. Use `!` commands to
-- test bot-initiated actions (outgoing calls, generated files, message bursts,
-- and more).
module Main (main) where

import           Control.Concurrent      (Chan, ThreadId, forkIO, killThread,
                                          newChan, readChan, threadDelay,
                                          writeChan)
import           Control.Exception       (AsyncException (..), IOException,
                                          SomeAsyncException, fromException,
                                          handleJust, try, tryJust)
import           Control.Monad           (forM_, forever, guard, mfilter,
                                          unless, void, when, (>=>))
import qualified Crypto.Saltine.Class    as Sodium
import           Data.Bool               (bool)
import qualified Data.ByteString         as BS
import qualified Data.ByteString.Base16  as Base16
import qualified Data.ByteString.Char8   as Char8
import qualified Data.ByteString.Lazy    as LBS
import           Data.Char               (isDigit, toLower)
import           Data.Functor            ((<&>))
import           Data.IORef              (IORef, atomicModifyIORef', newIORef,
                                          readIORef)
import           Data.List               (find, foldl')
import qualified Data.Map.Strict         as Map
import           Data.Maybe              (fromMaybe, isNothing, mapMaybe)
import qualified Data.Set                as Set
import           Data.Text               (Text)
import qualified Data.Text               as Text
import qualified Data.Text.Encoding      as Text
import           Data.Time               (NominalDiffTime, UTCTime, addUTCTime,
                                          defaultTimeLocale, diffUTCTime,
                                          formatTime, getCurrentTime)
import           Data.Word               (Word32, Word64, Word8)
import           Network.HTTP.Client     (HttpException, httpLbs, parseRequest,
                                          responseBody)
import           Network.HTTP.Client.TLS (newTlsManager)
import           Options.Applicative
import           System.Directory        (createDirectoryIfMissing,
                                          doesDirectoryExist, doesFileExist,
                                          getFileSize, listDirectory,
                                          removeDirectoryRecursive, removeFile,
                                          renameFile)
import           System.Environment      (lookupEnv)
import           System.FilePath         ((-<.>), (<.>), (</>))
import           System.IO               (BufferMode (..), Handle, IOMode (..),
                                          SeekMode (..), hClose, hFileSize,
                                          hIsTerminalDevice, hSeek,
                                          hSetBuffering, hSetFileSize,
                                          openBinaryFile, stdout,
                                          withBinaryFile)
import           Text.Read               (readMaybe)

import           Avatar                  (avatar)
import qualified Tox.Application.Tox     as Tox
import qualified Tox.AV                  as AV
import           Tox.AV                  (BitRates (..), Media (..))
import qualified Tox.Chat.GroupChat      as Group
import qualified Tox.Client.Debug        as Debug
import           Tox.Client.Nodes        (Node (..), bootstrapFrom, builtIn,
                                          nodesUrl, readNodes, usable)
import           Tox.Client.Toxcore.Hs   (hsTox)
import           Tox.Core.Log            (LogLevel (..))
import           Tox.Crypto.Core.Key     (PublicKey)
import           Tox.Crypto.Core.Sign    (sha256)
import qualified Tox.Messenger           as Messenger

data Args = Args
  { argSavefile      :: Maybe FilePath
  , argNick          :: Text
  , argStatusMessage :: Text
  , argNodesUrl      :: String
  , argNodes         :: [String]
  , argSnapshots     :: Maybe FilePath
  , argToxcoreLog    :: LogLevel
  }

args :: Parser Args
args = Args
  <$> optional (strOption (long "savefile" <> short 's' <> metavar "FILE"))
  <*> strOption (long "nick" <> value "echobot-hs" <> showDefault)
  <*> strOption (long "status-message" <> value "Echoes messages and calls. Send !help for more" <> showDefault)
  <*> strOption (long "nodes-url" <> value (Text.unpack nodesUrl) <> showDefault)
  <*> many (strOption (long "bootstrap-node" <> metavar "HOST:PORT:HEXPK"
        <> help "Bootstrap and TCP relay node instead of the --nodes-url list (repeatable)."))
  <*> optional (strOption (long "snapshots" <> metavar "DIR"
        <> help "Directory for saving the latest video frame per friend as a greyscale PGM every 10 seconds."))
  <*> option auto (long "toxcore-log" <> value LevelWarn <> showDefault <> metavar "LEVEL"
        <> help "Minimum toxcore log level to print.")

-- | Kilobits per second.
audioRate, videoRate :: Int
audioRate = 48
videoRate = 5000

-- | Cooldown between friend call requests and maximum scheduled delay for a
-- call or message in seconds.
callCooldown, maxDelay :: Int
callCooldown = 10
maxDelay = 120

-- | Typing indicator duration before echoing a message.
typingTime :: NominalDiffTime
typingTime = 1

-- | Duration to remember recent bot group messages (prevents infinite echo
-- loops between two bots).
echoMemory :: NominalDiffTime
echoMemory = 10

maxBurst, longLines :: Int
maxBurst = 100
longLines = 100

-- | TOX_CONFERENCE_TYPE_TEXT.
conferenceText :: Word8
conferenceText = 0

mib :: Word64
mib = 1024 * 1024

-- | Per-file transfer size limit and total disk quota for stored files.
maxFileSize, maxHeld :: Word64
maxFileSize = 100 * mib
maxHeld = 1024 * mib

-- | Microseconds between retries when the toxcore send queue is full.
queueWait :: Int
queueWait = 10000

saveInterval, statsInterval :: Int
saveInterval = 600
statsInterval = 10

-- | A case-insensitive `!` command with aliases, help text, and a request
-- handler. The handler returns 'Nothing' if the arguments are invalid.
data Command = Command
  { commandNames :: [String]
  , commandArgs  :: BS.ByteString
  , commandDoes  :: BS.ByteString
  , commandRun   :: Bot -> PublicKey -> Request -> Maybe (IO [BS.ByteString])
  }

-- | A parsed `!` command from a friend with the lowercase name, argument words,
-- and raw trailing text.
data Request = Request
  { requestName  :: String
  , requestWords :: [String]
  , requestRest  :: BS.ByteString
  }

commands :: [Command]
commands =
  [ Command ["call", "video"] " [seconds]" ("calls you after an optional delay in seconds (up to " <> shown maxDelay <> ")") $ \bot pk r ->
      fmap pure . call bot pk (requestName r == "video") <$> case requestWords r of
        []        -> Just 0
        [seconds] -> within 0 maxDelay seconds
        _         -> Nothing
  , Command ["hangup"] "" "ends our call" $ \bot pk -> alone (pure <$> hangUp bot pk)
  , Command ["file"] " <size>" ("sends a file of random bytes, e.g. !file 20M (up to " <> sizeText maxFileSize <> ")") $ \bot pk r ->
      case requestWords r of
        [size] -> parseSize size >>= \bytes ->
          pure . either (("Couldn't create the file: " <>) . shown) id <$> try @IOException (makeFile bot pk bytes)
            <$ guard (bytes <= maxFileSize)
        _ -> Nothing
  , Command ["long"] "" "sends a multi-part test message" $ \_ _ -> alone (pure longMessage)
  , Command ["burst"] " <count>" ("sends that many messages at once (up to " <> shown maxBurst <> ")") $ \_ _ r ->
      case requestWords r of
        [count] -> (\n -> pure [shown i <> " of " <> shown n | i <- [1 .. n]]) <$> within 1 maxBurst count
        _       -> Nothing
  , Command ["later"] " <seconds> <text>" ("sends the text after a delay in seconds (up to " <> shown maxDelay <> ")") $ \bot pk r ->
      case requestWords r of
        seconds : _ : _ -> later bot pk (Char8.dropWhile spaced . Char8.dropWhile (not . spaced) $ requestRest r)
          <$> within 0 maxDelay seconds
        _ -> Nothing
  , Command ["away", "busy", "online"] "" "changes my status" $ \bot _ r -> flip alone r $
      ["I'm " <> Char8.pack (requestName r) <> " now"] <$ Tox.selfSetStatus (botTox bot) (case requestName r of
        "away" -> Tox.Away
        "busy" -> Tox.Busy
        _      -> Tox.Online)
  , Command ["group", "conference"] "" "creates one and invites you" $ \bot pk r -> alone (pure <$> invite bot pk (requestName r)) r
  ]
  where
    -- For commands that take no arguments.
    alone reply r = reply <$ guard (null (requestWords r))
    within from to = mfilter (\n -> n >= from && n <= to) . readMaybe

-- | Help text for all commands and default echo behaviour.
usage :: BS.ByteString
usage = Char8.intercalate "\n" $ map line commands ++ ["Anything else (including files and group messages) is echoed back."]
  where
    line c = Char8.intercalate ", " [Char8.pack ('!' : name) <> commandArgs c | name <- commandNames c] <> ": " <> commandDoes c

full :: BS.ByteString
full = "Too many stored files right now, please try again later"

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  opts <- execParser (info (args <**> helper) (progDesc "Echo messages, files, and calls using hs-toxcore."))
  savefile <- case argSavefile opts of
    Just path -> pure path
    Nothing -> lookupEnv "BUILD_WORKSPACE_DIRECTORY" >>= maybe
      (fail "--savefile is needed outside `bazel run`")
      (pure . (</> "hs-tox/tools/echobot.tox"))
  -- Clear stale transfer files from the previous run.
  let dir = savefile -<.> "files"
  doesDirectoryExist dir >>= flip when (removeDirectoryRecursive dir)
  createDirectoryIfMissing True dir
  saved <- doesFileExist savefile >>= \case
    True  -> Tox.ToxSave <$> BS.readFile savefile
    False -> pure Tox.NoSaveData
  tox <- Tox.new Tox.defaultOptions
    { Tox.optSaveData = saved
    , Tox.optLocalDiscovery = False
    , Tox.optLogger = \level line -> when (level >= argToxcoreLog opts) (logLine "toxcore" level (Text.unpack line))
    } >>= either (fail . show) pure
  -- Override saved nick and status message with CLI flags and start online.
  void . Tox.selfSetName tox . Text.encodeUtf8 $ argNick opts
  void . Tox.selfSetStatusMessage tox . Text.encodeUtf8 $ argStatusMessage opts
  Tox.selfSetStatus tox Tox.Online
  save tox savefile
  Tox.selfAddress tox >>= logInfo . ("Bot ID: " <>) . Char8.unpack . Base16.encode
  tox' <- hsTox tox
  nodes opts >>= mapM_ (bootstrapFrom tox') . take 8 . usable

  av <- AV.new AV.Transport
    { AV.sendLossless = Tox.friendQueueLosslessPacket tox
    , AV.sendLossy = Tox.friendQueueLossyPacket tox
    }
  asked <- Asked <$> newIORef Map.empty <*> newIORef Map.empty
  bot <- Bot tox av savefile (Text.encodeUtf8 (argNick opts)) dir asked
    <$> newChan <*> newChan <*> newIORef Map.empty <*> newIORef Set.empty <*> newIORef (Files Map.empty Map.empty Map.empty Map.empty)
    <*> newIORef Map.empty <*> newIORef Map.empty <*> newIORef Set.empty
  -- Latest video frame per active friend call.
  videos <- newIORef Map.empty
  void . forkIO . forever $ AV.nextEvent av >>= \event -> do
    atomicModifyIORef' videos $ \showing -> (, ()) $ case event of
      AV.VideoReceived pk _ picture -> Map.insert pk picture showing
      AV.Ended pk _                 -> Map.delete pk showing
      _                             -> showing
    logFailure (echoCall av event)
  -- Log periodic video statistics for active calls.
  void . forkIO . forever $ do
    threadDelay (statsInterval * 1000000)
    now <- getCurrentTime
    readIORef videos >>= mapM_ (\(pk, picture) -> do
      AV.videoStats av pk >>= mapM_ (logInfo . ((hex pk <> "'s ") <>) . Text.unpack . Debug.videoText)
      AV.videoEncoderName av pk >>= mapM_ (logInfo . (("Sending " <> hex pk <> " video with ") <>))
      forM_ (argSnapshots opts) $ \snapshots ->
        snapshot (snapshots </> take 8 (hex pk) <> "-" <> formatTime defaultTimeLocale "%H%M%S" now <> ".pgm") picture)
      . Map.toList
  void . forkIO . forever $ threadDelay (saveInterval * 1000000) >> save tox savefile
  void . forkIO . forever $ readChan (botEchoes bot) >>= echo bot
  void . forkIO . forever $ readChan (botChunks bot) >>= sendChunk tox
  -- Handle Tox events until ToxStopped on shutdown.
  void . forkIO . handleJust (\Tox.ToxStopped -> Just ()) pure . forever $
    Tox.nextEvent tox >>= logFailure . handle bot
  -- Wait for Ctrl-C, then save before exiting.
  handleJust (\case UserInterrupt -> Just (); _ -> Nothing) pure . forever $ threadDelay 1000000000
  logInfo "Shutting down"
  save tox savefile
  Tox.kill tox

-- | Save the luma plane to a greyscale PGM debug file.
snapshot :: FilePath -> AV.Picture -> IO ()
snapshot path (AV.Picture w h y _ _) =
  BS.writeFile path (Char8.pack ("P5\n" <> show w <> " " <> show h <> "\n255\n") <> y)

-- | Log an info message or warning for echobot.
logInfo, logWarn :: String -> IO ()
logInfo = logLine "echobot" LevelInfo
logWarn = logLine "echobot" LevelWarn

-- | Write a log line with UTC timestamp, level, and source (coloured on a
-- terminal).
logLine :: String -> LogLevel -> String -> IO ()
logLine from level line = do
  now <- getCurrentTime
  colour <- hIsTerminalDevice stdout
  let paint sgr text = if colour then "\ESC[" <> sgr <> "m" <> text <> "\ESC[0m" else text
      (code, name) = case level of
        LevelDebug -> ("34", "DEBUG")
        LevelInfo  -> ("32", " INFO")
        LevelWarn  -> ("33", " WARN")
        LevelError -> ("31", "ERROR")
  putStrLn $ unwords
    [ paint "2" (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%6QZ" now)
    , paint code name
    , paint "2" (from <> ":")
    , line
    ]

-- | Log synchronous exceptions during event handling instead of crashing the
-- bot.
logFailure :: IO () -> IO ()
logFailure = tryJust synchronous >=> either (logWarn . ("Failed to handle an event: " <>) . show) pure
  where
    -- Do not catch async exceptions like Ctrl-C.
    synchronous e = e <$ guard (isNothing (fromException @SomeAsyncException e))

-- | Write to a temporary file and rename it so a crash can't leave a partial
-- save.
save :: Tox.Tox -> FilePath -> IO ()
save tox path = do
  bytes <- Tox.saveData tox
  BS.writeFile (path <> ".new") bytes
  renameFile (path <> ".new") path

-- | Use the configured nodes if given. Otherwise fetch the list, falling back
-- to the built-in nodes on failure.
nodes :: Args -> IO [Node]
nodes opts
  | null (argNodes opts) = fetched >>= maybe (builtIn <$ logWarn ("No usable nodes from " <> url <> ", using the built-in list")) pure
  | otherwise = pure . mapMaybe node $ argNodes opts
  where
    url = argNodesUrl opts
    fetched = try @HttpException (parseRequest url >>= \request -> newTlsManager >>= httpLbs request)
      >>= either (\e -> Nothing <$ logWarn ("Failed to fetch nodes from " <> url <> ": " <> show e))
                 (pure . readNodes . LBS.toStrict . responseBody)
    node spec = case Text.splitOn ":" (Text.pack spec) of
      [host, port, key] | Just p <- readMaybe (Text.unpack port), Right k <- Base16.decode (Text.encodeUtf8 key) ->
        Just (Node (Text.unpack host) p (Just p) k True)
      _ -> Nothing

-- | Last call request timestamp per friend and threads for pending delayed
-- calls.
data Asked = Asked
  { askedAt      :: IORef (Map.Map PublicKey UTCTime)
  , askedWaiting :: IORef (Map.Map PublicKey ThreadId)
  }

-- | Requested file chunk containing the friend key, file number, byte offset
-- and payload.
data Chunk = Chunk PublicKey Word8 Word64 BS.ByteString

-- | A scheduled echo. We show the typing indicator until it is due.
data Due = Due UTCTime PublicKey Tox.MessageType BS.ByteString

-- | Incoming file transfer written incrementally to disk. Resending with the
-- same file ID resumes the transfer after reconnect.
data Receiving = Receiving
  { receivingPath   :: FilePath
  , receivingHandle :: Handle
  , receivingName   :: BS.ByteString
  }

-- | An outgoing file for a friend (deleted after transfer). If the friend
-- disconnects, re-offer the same file ID on reconnect to allow resuming.
data Offer = Offer
  { offerPath :: FilePath
  , offerId   :: BS.ByteString
  , offerName :: BS.ByteString
  , offerSize :: Word64
  }

-- | Active outgoing transfer for a file number.
data Sending = SendingAvatar | SendingFile Offer Handle

data Files = Files
  { filesReceiving :: Map.Map (PublicKey, Word8) Receiving
  , filesSending   :: Map.Map (PublicKey, Word8) Sending
  , filesEnded     :: Map.Map (PublicKey, Word8) Int
    -- ^ Count of stale end events to ignore for a reused file number (toxcore
    -- may reassign it before reporting completion).
  , filesUnsent    :: Map.Map PublicKey [Offer]
    -- ^ Queue of interrupted file offers per offline friend.
  }

data Chat = InConference Tox.ConferenceNumber | InGroup Group.GroupNumber
  deriving (Eq, Ord)

data Bot = Bot
  { botTox      :: Tox.Tox
  , botAv       :: AV.ToxAV PublicKey
  , botSavefile :: FilePath
  , botNick     :: BS.ByteString
  , botDir      :: FilePath -- ^ Directory for incoming and outgoing files.
  , botAsked    :: Asked
  , botEchoes   :: Chan Due
  , botChunks   :: Chan Chunk -- ^ In the order requested by toxcore.
  , botTyping   :: IORef (Map.Map PublicKey Int) -- ^ Pending echo count per friend.
  , botOnline   :: IORef (Set.Set PublicKey)
  , botFiles    :: IORef Files
  , botSaid     :: IORef (Map.Map Chat [(UTCTime, BS.ByteString)])
    -- ^ Timestamped log of recent bot messages per chat.
  , botPeers    :: IORef (Map.Map Group.GroupNumber (Set.Set Group.PeerId))
    -- ^ Active peer set per group (leave when empty).
  , botMet      :: IORef (Set.Set Tox.ConferenceNumber)
    -- ^ Conferences where the bot has seen other peers.
  }

-- | Accept friend requests and invites, echo messages and files, run `!`
-- commands, and forward call packets to ToxAV.
handle :: Bot -> Tox.Event -> IO ()
handle bot = \case
  Tox.FriendRequest pk _ -> do
    logInfo $ "Accepting " <> hex pk <> "'s friend request"
    Tox.friendAddNoRequest tox pk >>= either (logWarn . ("Failed to accept: " <>) . show) (const saved)
  Tox.FriendMessage pk ty message -> case Char8.uncons (Char8.dropWhile (== ' ') message) of
    Just ('!', request) -> do
      replies <- run bot pk request
      logInfo $ hex pk <> " sent " <> show message <> ": " <> foldMap (show . Char8.takeWhile (/= '\n')) (take 1 replies)
      mapM_ (Tox.friendSendMessage tox pk Tox.MessageNormal) replies
    _ -> do
      void $ Tox.friendSetTyping tox pk True
      atomicModifyIORef' (botTyping bot) ((, ()) . Map.insertWith (+) pk 1)
      at <- addUTCTime typingTime <$> getCurrentTime
      writeChan (botEchoes bot) (Due at pk ty message)
  Tox.FriendConnectionChanged pk status -> do
    AV.friendConnection (botAv bot) pk (status /= Tox.NotConnected)
    connection bot pk (status /= Tox.NotConnected)
  Tox.FriendLosslessPacket pk packet -> forward AV.losslessIds pk packet
  Tox.FriendLossyPacket pk packet -> forward AV.lossyIds pk packet
  Tox.FileReceive pk n kind size fileId name -> receive bot pk n kind size fileId name
  Tox.FileReceiveChunk pk n position bytes -> received bot pk n position bytes
  Tox.FileChunkRequest pk n position len -> requested bot pk n position len
  Tox.FileControlChanged pk ref Tox.FileCancel -> cancelled bot pk ref
  Tox.ConferenceInvite pk ty cookie -> when (ty == conferenceText) $ do
    logInfo $ "Joining " <> hex pk <> "'s conference"
    Tox.conferenceJoin tox pk cookie >>= either (logWarn . ("Failed to join: " <>) . show) (const saved)
  Tox.ConferenceMessage g peer ty message -> do
    ours <- any (\p -> Tox.conferencePeerNumber p == peer && Tox.conferencePeerPublicKey p == Tox.selfPublicKey tox)
      <$> Tox.conferencePeers tox g
    unless ours $ echoes bot (InConference g) message >>= flip when (void $ Tox.conferenceSendMessage tox g ty message)
  Tox.ConferencePeerListChanged g -> do
    others <- (> 1) . length <$> Tox.conferencePeers tox g
    met <- atomicModifyIORef' (botMet bot) $ \m -> (bool Set.delete Set.insert others g m, Set.member g m)
    when (met && not others) $ do
      logInfo $ "Leaving conference " <> show g <> ", as everyone else left"
      atomicModifyIORef' (botSaid bot) ((, ()) . Map.delete (InConference g))
      void $ Tox.conferenceDelete tox g
      saved
  Tox.GroupInvite pk inviteData _ -> do
    logInfo $ "Joining " <> hex pk <> "'s group"
    Tox.groupInviteAccept tox pk inviteData (botNick bot) "" >>= either (logWarn . ("Failed to join: " <>) . show) (const saved)
  Tox.GroupMessage g _ ty message _ ->
    echoes bot (InGroup g) message >>= flip when (void $ Tox.groupSendMessage tox g ty message)
  Tox.GroupPeerJoin g peer _ -> atomicModifyIORef' (botPeers bot) ((, ()) . Map.insertWith Set.union g (Set.singleton peer))
  Tox.GroupPeerExit g peer exit _ _ -> do
    alone <- atomicModifyIORef' (botPeers bot) $ \m ->
      let others = Set.delete peer (Map.findWithDefault Set.empty g m)
      in (Map.insert g others m, Set.null others)
    when (exit /= Tox.ExitSelfDisconnected && alone) $ do
      logInfo $ "Leaving group " <> show g <> ", as everyone else left"
      atomicModifyIORef' (botPeers bot) ((, ()) . Map.delete g)
      atomicModifyIORef' (botSaid bot) ((, ()) . Map.delete (InGroup g))
      void $ Tox.groupLeave tox g ""
      saved
  Tox.SelfConnectionChanged status -> logInfo $ "Connection: " <> show status
  _ -> pure ()
  where
    tox = botTox bot
    saved = save tox (botSavefile bot)
    forward :: [Word8] -> PublicKey -> BS.ByteString -> IO ()
    forward ids pk packet = forM_ (BS.uncons packet) $ \(ident, _) ->
      when (ident `elem` ids) $ AV.receivePacket (botAv bot) pk packet

-- | Run a case-insensitive `!` command and return its replies. Unknown or
-- invalid commands return the help text.
run :: Bot -> PublicKey -> BS.ByteString -> IO [BS.ByteString]
run bot pk request = fromMaybe (pure [usage]) $
  find ((requestName r `elem`) . commandNames) commands >>= \c -> commandRun c bot pk r
  where
    (name, rest) = Char8.dropWhile spaced <$> Char8.break spaced (Char8.dropWhileEnd spaced (Char8.dropWhile spaced request))
    r = Request (map toLower (Char8.unpack name)) (map Char8.unpack (spaceWords rest)) rest

-- | Call a friend after the given delay and return a status reply.
call :: Bot -> PublicKey -> Bool -> Int -> IO BS.ByteString
call bot pk video seconds = do
  now <- getCurrentTime
  allowed <- atomicModifyIORef' (askedAt asked) $ \m -> case Map.lookup pk m of
    Just at | diffUTCTime now at < fromIntegral callCooldown -> (m, False)
    _ -> (Map.insert pk now m, True)
  if not allowed then pure ("Wait " <> shown callCooldown <> " s between calls") else do
    let place = AV.call (botAv bot) pk (BitRates (fromIntegral audioRate) (if video then fromIntegral videoRate else 0))
          >>= either (\e -> ("Couldn't call you: " <> shown e) <$ logWarn ("Failed to call: " <> show e))
                     (const ("Calling you" <$ logInfo ("Calling " <> hex pk)))
    if seconds == 0 then place else do
      waiter <- forkIO $ do
        threadDelay (seconds * 1000000)
        atomicModifyIORef' (askedWaiting asked) (\m -> (Map.delete pk m, ()))
        void place
      atomicModifyIORef' (askedWaiting asked) (\m -> (Map.insert pk waiter m, ()))
      pure ("Calling you in " <> shown seconds <> " s")
  where
    asked = botAsked bot

-- | End an active call or cancel a pending delayed call.
hangUp :: Bot -> PublicKey -> IO BS.ByteString
hangUp bot pk = do
  pending <- atomicModifyIORef' (askedWaiting (botAsked bot)) (\m -> (Map.delete pk m, Map.lookup pk m))
  mapM_ killThread pending
  AV.control (botAv bot) pk AV.Cancel <&> \case
    Right () -> "Hung up"
    Left _ | Just _ <- pending -> "Cancelled the scheduled call"
           | otherwise -> "No call to end"

-- | Schedule a delayed text message to a friend and return confirmation.
later :: Bot -> PublicKey -> BS.ByteString -> Int -> IO [BS.ByteString]
later bot pk text seconds = do
  void . forkIO $ threadDelay (seconds * 1000000) >> void (Tox.friendSendMessage (botTox bot) pk Tox.MessageNormal text)
  pure ["Sending it in " <> shown seconds <> " s"]

-- | Create the requested group or conference and invite the friend.
invite :: Bot -> PublicKey -> String -> IO BS.ByteString
invite bot pk kind = do
  invited <- if kind == "group"
    then Tox.groupNew tox True name (botNick bot) >>= maybe (pure False) (\g -> Tox.groupInviteFriend tox g pk)
    else Tox.conferenceNew tox >>= maybe (pure False) (\g -> Tox.conferenceSetTitle tox g name >> Tox.conferenceInvite tox pk g)
  pure $ bool "Couldn't create a " "Invited you to my " invited <> Char8.pack kind
  where
    tox = botTox bot
    name = botNick bot <> "'s " <> Char8.pack kind

-- | Send a scheduled echo once it is due, and clear the typing indicator if
-- no more echoes are pending for that friend.
echo :: Bot -> Due -> IO ()
echo bot (Due at pk ty message) = do
  now <- getCurrentTime
  threadDelay . ceiling $ max 0 (diffUTCTime at now) * 1000000
  void $ Tox.friendSendMessage (botTox bot) pk ty message
  done <- atomicModifyIORef' (botTyping bot) $ \m ->
    let left = Map.update (\n -> n - 1 <$ guard (n > 1)) pk m in (left, Map.notMember pk left)
  when done . void $ Tox.friendSetTyping (botTox bot) pk False

-- | Return True if the bot should echo this group message. Ignore messages the
-- bot sent recently.
echoes :: Bot -> Chat -> BS.ByteString -> IO Bool
echoes bot chat message = do
  now <- getCurrentTime
  atomicModifyIORef' (botSaid bot) $ \said ->
    let recent = filter ((< echoMemory) . diffUTCTime now . fst) (Map.findWithDefault [] chat said)
        fresh = message `notElem` map snd recent
    in (Map.insert chat (bool recent ((now, message) : recent) fresh) said, fresh)

-- | Send the avatar and queued files when a friend connects. Retain active
-- transfers when a friend disconnects.
connection :: Bot -> PublicKey -> Bool -> IO ()
connection bot pk online = do
  was <- atomicModifyIORef' (botOnline bot) $ \s -> (bool Set.delete Set.insert online pk s, Set.member pk s)
  when (was /= online) $ if online
    then do
      Tox.fileSend tox pk Tox.fileKindAvatar (fromIntegral (BS.length avatar)) (Just (sha256 avatar)) ""
        >>= either (logWarn . (("Failed to send " <> hex pk <> " the avatar: ") <>) . show)
                   (\n -> start bot (pk, n) SendingAvatar)
      unsent <- atomicModifyIORef' (botFiles bot) $ \f ->
        (f { filesUnsent = Map.delete pk (filesUnsent f) }, Map.findWithDefault [] pk (filesUnsent f))
      mapM_ (offer bot pk) unsent
    else do
      f <- readIORef (botFiles bot)
      let theirs :: (PublicKey, Word8) -> a -> Bool
          theirs (friend, _) _ = friend == pk
          (gone, receiving) = Map.partitionWithKey theirs (filesReceiving f)
          (stopped, sending) = Map.partitionWithKey theirs (filesSending f)
          offers = [o | SendingFile o _ <- Map.elems stopped]
      mapM_ (hClose . receivingHandle) gone
      sequence_ [hClose stored | SendingFile _ stored <- Map.elems stopped]
      modifyFiles bot . const $ f
        { filesReceiving = receiving
        , filesSending = sending
        , filesEnded = Map.filterWithKey ((not .) . theirs) (filesEnded f)
        , filesUnsent = Map.insertWith (flip (<>)) pk offers (filesUnsent f)
        }
  where
    tox = botTox bot

receive :: Bot -> PublicKey -> Word8 -> Word32 -> Word64 -> BS.ByteString -> BS.ByteString -> IO ()
receive bot pk n kind size fileId name
  | kind /= Tox.fileKindData = cancel
  | size > maxFileSize = refuse ("Maximum file size is " <> sizeText maxFileSize)
  | otherwise = held (botDir bot) >>= \have -> if have + size > maxHeld then refuse full else do
      let path = filePath bot pk fileId <.> "part"
      stored <- openBinaryFile path ReadWriteMode
      kept <- fromIntegral <$> hFileSize stored
      if | kept >= size -> hSetFileSize stored 0
         | kept > 0 -> do
             logInfo $ "Resuming " <> hex pk <> "'s file at " <> show kept
             void $ Tox.fileSeek tox pk n kept
         | otherwise -> pure ()
      void $ Tox.fileControl tox pk (Tox.Incoming n) Tox.FileResume
      modifyFiles bot $ \f -> f { filesReceiving = Map.insert (pk, n) (Receiving path stored name) (filesReceiving f) }
  where
    tox = botTox bot
    cancel = void $ Tox.fileControl tox pk (Tox.Incoming n) Tox.FileCancel
    refuse why = cancel >> void (Tox.friendSendMessage tox pk Tox.MessageNormal why)

-- | Write a chunk. Once the file is complete, send it back.
received :: Bot -> PublicKey -> Word8 -> Word64 -> BS.ByteString -> IO ()
received bot pk n position bytes = do
  receiving <- Map.lookup (pk, n) . filesReceiving <$> readIORef (botFiles bot)
  forM_ receiving $ \r -> let stored = receivingHandle r in if not (BS.null bytes)
    then hSeek stored AbsoluteSeek (fromIntegral position) >> BS.hPut stored bytes
    else do
      modifyFiles bot $ \f -> f { filesReceiving = Map.delete (pk, n) (filesReceiving f) }
      size <- fromIntegral <$> hFileSize stored
      hClose stored
      fileId <- randomId
      let path = filePath bot pk fileId
      renameFile (receivingPath r) path
      logInfo $ "Sending " <> hex pk <> " their file back"
      offer bot pk (Offer path fileId (receivingName r) size)

requested :: Bot -> PublicKey -> Word8 -> Word64 -> Int -> IO ()
requested bot pk n position len
  | len == 0 = end bot (pk, n)
  | otherwise = Map.lookup (pk, n) . filesSending <$> readIORef (botFiles bot) >>= \case
      Just SendingAvatar -> send . BS.take len $ BS.drop (fromIntegral position) avatar
      Just (SendingFile _ stored) -> hSeek stored AbsoluteSeek (fromIntegral position) >> BS.hGet stored len >>= send
      Nothing -> pure ()
  where
    send = writeChan (botChunks bot) . Chunk pk n position

-- | Retry on full send queues to preserve chunk ordering.
sendChunk :: Tox.Tox -> Chunk -> IO ()
sendChunk tox chunk@(Chunk pk n position bytes) = Tox.fileSendChunk tox pk n position bytes >>= \case
  Left Tox.FileSendQueueFull -> threadDelay queueWait >> sendChunk tox chunk
  _ -> pure ()

cancelled :: Bot -> PublicKey -> Tox.FileRef -> IO ()
cancelled bot pk = \case
  Tox.Incoming n -> do
    receiving <- atomicModifyIORef' (botFiles bot) $ \f ->
      (f { filesReceiving = Map.delete (pk, n) (filesReceiving f) }, Map.lookup (pk, n) (filesReceiving f))
    forM_ receiving $ \r -> hClose (receivingHandle r) >> removeFile (receivingPath r)
  Tox.Outgoing n -> end bot (pk, n)

-- | Register an outgoing transfer for a file number. This closes any earlier
-- transfer that used the same number.
start :: Bot -> (PublicKey, Word8) -> Sending -> IO ()
start bot key sending = do
  before <- atomicModifyIORef' (botFiles bot) $ \f -> case Map.lookup key (filesSending f) of
    Nothing -> (f { filesSending = Map.insert key sending (filesSending f) }, Nothing)
    Just b -> (f { filesSending = Map.insert key sending (filesSending f)
                 , filesEnded = Map.insertWith (+) key 1 (filesEnded f) }, Just b)
  forM_ before forget

-- | Remove a finished transfer unless this is a stale event from an earlier
-- transfer.
end :: Bot -> (PublicKey, Word8) -> IO ()
end bot key = do
  ended <- atomicModifyIORef' (botFiles bot) $ \f -> case Map.lookup key (filesEnded f) of
    Just _ -> (f { filesEnded = Map.update (\k -> k - 1 <$ guard (k > 1)) key (filesEnded f) }, Nothing)
    Nothing -> (f { filesSending = Map.delete key (filesSending f) }, Map.lookup key (filesSending f))
  forM_ ended forget

forget :: Sending -> IO ()
forget = \case
  SendingAvatar -> pure ()
  SendingFile o stored -> hClose stored >> removeFile (offerPath o)

-- | Generate and send a file of random bytes, returning a status reply.
makeFile :: Bot -> PublicKey -> Word64 -> IO BS.ByteString
makeFile bot pk size = held (botDir bot) >>= \have -> if have + size > maxHeld then pure full else do
  fileId <- randomId
  let path = filePath bot pk fileId
      name = "random-" <> sizeText size <> ".bin"
  withBinaryFile "/dev/urandom" ReadMode $ \from -> withBinaryFile path WriteMode $ \to ->
    let copy left = unless (left == 0) $ do
          let chunk = min left mib
          BS.hGet from (fromIntegral chunk) >>= BS.hPut to
          copy (left - chunk)
    in copy size
  offer bot pk (Offer path fileId name size)
  pure ("Sending you " <> name)

-- | Offer a file to a friend. If sending fails, queue it to retry when the
-- friend reconnects.
offer :: Bot -> PublicKey -> Offer -> IO ()
offer bot pk o = try @IOException (openBinaryFile (offerPath o) ReadMode) >>= \case
  Left e -> logWarn $ "Failed to open " <> offerPath o <> ": " <> show e
  Right stored -> Tox.fileSend (botTox bot) pk Tox.fileKindData (offerSize o) (Just (offerId o)) (offerName o) >>= \case
    Right n -> start bot (pk, n) (SendingFile o stored)
    Left e -> do
      logWarn $ "Failed to send " <> hex pk <> " a file: " <> show e
      hClose stored
      modifyFiles bot $ \f -> f { filesUnsent = Map.insertWith (flip (<>)) pk [o] (filesUnsent f) }

modifyFiles :: Bot -> (Files -> Files) -> IO ()
modifyFiles bot f = atomicModifyIORef' (botFiles bot) ((, ()) . f)

-- | Return the storage path for a friend file ID.
filePath :: Bot -> PublicKey -> BS.ByteString -> FilePath
filePath bot pk fileId = botDir bot </> hex pk <> "-" <> Char8.unpack (Base16.encode fileId)

-- | Total size in bytes of all currently stored files.
held :: FilePath -> IO Word64
held dir = listDirectory dir >>= fmap (sum . map fromIntegral) . mapM (getFileSize . (dir </>))

randomId :: IO BS.ByteString
randomId = withBinaryFile "/dev/urandom" ReadMode (`BS.hGet` Messenger.fileIdLength)

-- | Parse a `!file` size in bytes with optional K (KiB) or M (MiB) suffix.
parseSize :: String -> Maybe Word64
parseSize word = case span isDigit (map toLower word) of
  (digits@(_ : _), unit) | Just times <- lookup unit [("", 1), ("k", 1024), ("m", toInteger mib)]
                         , bytes <- read digits * times, bytes <= toInteger (maxBound :: Word64) ->
    Just (fromInteger bytes)
  _ -> Nothing

sizeText :: Word64 -> BS.ByteString
sizeText size
  | size >= mib, size `mod` mib == 0 = shown (size `div` mib) <> "M"
  | size >= 1024, size `mod` 1024 == 0 = shown (size `div` 1024) <> "K"
  | otherwise = shown size

-- | A multi-part test message split on line breaks to fit the message length
-- limit.
longMessage :: [BS.ByteString]
longMessage = reverse . foldl' add [] $ map line [1 .. longLines]
  where
    line n = Text.encodeUtf8 ("Line " <> Text.pack (show n) <> " of " <> Text.pack (show longLines) <> ": äöü € 😀")
    add (part : parts) l | BS.length part + 1 + BS.length l <= Tox.maxMessageLength = part <> "\n" <> l : parts
    add parts l = l : parts

spaced :: Char -> Bool
spaced = (`elem` (" \t\r\n" :: String))

spaceWords :: BS.ByteString -> [BS.ByteString]
spaceWords = filter (not . BS.null) . Char8.splitWith spaced

shown :: Show a => a -> BS.ByteString
shown = Char8.pack . show

-- | Answer incoming calls and echo audio and video frames with original capture
-- timestamps to preserve A/V sync.
echoCall :: AV.ToxAV PublicKey -> AV.Event PublicKey -> IO ()
echoCall av = \case
  AV.Invited pk caps -> do
    logInfo $ "Answering " <> hex pk <> "'s call (video: " <> show (AV.sendsVideo caps) <> ")"
    AV.answer av pk (rates caps) >>= either (logWarn . ("Failed to answer: " <>) . show) pure
  AV.PeerChanged pk caps ->
    -- Mirror video bitrate whenever the friend transmits video.
    void $ AV.setBitRate av pk Video (if AV.sendsVideo caps then videoRate else 0)
  AV.AudioReceived pk _ captured frame -> void $ AV.sendAudio av pk captured frame
  AV.VideoReceived pk captured picture -> void $ AV.sendVideo av pk captured picture
  AV.Ended pk why -> logInfo $ hex pk <> "'s call ended: " <> show why
  where
    rates caps = BitRates (fromIntegral audioRate) (if AV.sendsVideo caps then fromIntegral videoRate else 0)

hex :: PublicKey -> String
hex = Char8.unpack . Base16.encode . Sodium.encode
