{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE MultiWayIf        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
{-# LANGUAGE TupleSections     #-}
{-# LANGUAGE TypeApplications  #-}
-- | Manages app state, widget actions, and the Tox backend.
module HTox.App
  ( app
  , Hub (hubDatabase)
  , Session (..)
  , newHub
  , sessionFor
  , stopHub
  ) where

import           Control.Applicative       ((<|>))
import           Control.Concurrent        (ThreadId, forkIO, killThread,
                                            rtsSupportsBoundThreads,
                                            threadDelay)
import           Control.Concurrent.Chan   (Chan, newChan, readChan, writeChan,
                                            writeList2Chan)
import           Control.Concurrent.MVar   (MVar, modifyMVar, modifyMVar_,
                                            newEmptyMVar, newMVar, readMVar,
                                            takeMVar, tryPutMVar, tryTakeMVar,
                                            withMVar)
import           Control.Exception         (Exception (..), IOException,
                                            SomeException (..), evaluate,
                                            finally, onException, throwIO, try)
import           Control.Monad             (forM, forM_, forever, guard, join,
                                            mfilter, unless, void, when, (<=<))
import           Crypto.Saltine.Core.Utils (randomByteString)
import qualified Data.ByteString           as BS
import qualified Data.ByteString.Base16    as Base16
import qualified Data.ByteString.Internal  as BS
import           Data.Char                 (toLower)
import           Data.Int                  (Int16)
import           Data.IORef                (IORef, atomicModifyIORef',
                                            modifyIORef', newIORef, readIORef,
                                            writeIORef)
import           Data.List                 (find)
import qualified Data.Map.Lazy             as LazyMap
import qualified Data.Map.Strict           as Map
import           Data.Maybe                (catMaybes, fromMaybe, isJust,
                                            isNothing, listToMaybe, mapMaybe)
import qualified Data.Set                  as Set
import qualified Data.Text                 as Text
import qualified Data.Text.Encoding        as Text
import qualified Data.Text.IO              as Text
import           Data.Time                 (NominalDiffTime, UTCTime,
                                            addUTCTime, defaultTimeLocale,
                                            diffUTCTime, formatTime,
                                            getCurrentTime, getCurrentTimeZone,
                                            utctDay)
import           Data.Time.Clock.POSIX     (utcTimeToPOSIXSeconds)
import qualified Data.Vector.Storable      as V
import           Data.Word                 (Word64)
import           Foreign.C.Types           (CInt (..), CUInt (..))
import           Foreign.ForeignPtr        (castForeignPtr)
import           GHC.Clock                 (getMonotonicTime)
import           GHC.Conc                  (labelThread, myThreadId)
import           Hatter                    (CallButton (..),
                                            LifecycleEvent (..), MobileApp (..),
                                            MobileContext (..), PickedFile (..),
                                            UserState (..), capturePicture,
                                            copyToClipboard, imageSize,
                                            is24HourClock, loggingMobileContext,
                                            openFile, openUri, pickFiles,
                                            pickPicture, platformLog, saveFile,
                                            systemStyle)
import           Hatter.Action             (Action, ActionState,
                                            ListPosition (..), createAction,
                                            createOnChange, createOnScroll,
                                            createPerKey, newActionState,
                                            runActionM)
import           Hatter.BottomSheet        (BottomSheetAction (..),
                                            BottomSheetConfig (..),
                                            showBottomSheet)
import           Hatter.CallAudio          (CallAudio, CallAudioConfig (..),
                                            CallRoute, CallTone (..),
                                            callAudioLatency, playCallAudio,
                                            setCallRoute, setCallTone,
                                            startCallAudio, stopCallAudio)
import qualified Hatter.CallAudio          as CallAudio
import           Hatter.CallVideo          (CallCamera, VideoFrame (..),
                                            showVideoFrame, startCallCamera,
                                            stopCallCamera)
import           Hatter.Camera             (CameraSource (..))
import           Hatter.DatabaseKey        (DatabaseKey (..), databaseKey)
import           Hatter.DeviceInfo         (DeviceInfo (..), getDeviceInfo)
import           Hatter.Dialog             (DialogAction (..),
                                            DialogConfig (..), showDialog)
import           Hatter.FilesDir           (getAppFilesDir)
import           Hatter.Location           (LocationData (..),
                                            startLocationUpdates,
                                            stopLocationUpdates)
import           Hatter.Notification       (Notification (..),
                                            NotificationKind (..),
                                            allowFullScreen, allowNotifications,
                                            cancelNotification,
                                            fullScreenAllowed, hidePushes,
                                            notificationsAllowed, setIconNumber,
                                            setKeepScreenOn, setOngoingCall,
                                            setRunInBackground,
                                            setServiceStatus,
                                            setShowOverLockScreen,
                                            showNotification, stopBackground,
                                            updateNotification)
import           Hatter.Permission         (Permission (..),
                                            PermissionStatus (..),
                                            requestPermission)
import           Hatter.Picture            (PictureKind (..), Shrink (..),
                                            picturePixels, shrinkPicture)
import           Hatter.Push               (Distributor, PushApp (..),
                                            PushEvent (..), PushToken (..),
                                            pushDistributors, registerPush,
                                            shareWithExtension,
                                            sharedWithExtension, unregisterPush)
import           System.Directory          (createDirectoryIfMissing,
                                            removeDirectory, removeFile,
                                            renameFile)
import           System.FilePath           (dropExtension, takeDirectory,
                                            takeExtension, takeFileName, (</>))
import qualified System.Info
import           System.IO                 (IOMode (..), hFileSize, withFile)
import           Text.Read                 (readMaybe)
import qualified Tox.Application.Lanes     as Lanes
import           Tox.Application.Lanes     (Lanes)
import           Tox.AV                    (AudioFrame (AudioFrame),
                                            Picture (..))
import           Tox.Client                (avatarPng, initialClient, ownAvatar,
                                            unreadMessages)
import qualified Tox.Client.Avatars        as Avatars
import qualified Tox.Client.Debug          as Debug
import           Tox.Client.Export         (exportSave)
import qualified Tox.Client.Files          as Files
import qualified Tox.Client.Home           as Home
import           Tox.Client.Identicon      (identicon, identiconPng)
import           Tox.Client.Import         (ImportError (..), importSave,
                                            unlockSave)
import qualified Tox.Client.Linked         as Linked
import           Tox.Client.Locations      (location, mapsUri)
import qualified Tox.Client.Network        as Network
import           Tox.Client.Nodes          (builtIn)
import           Tox.Client.Pictures       (PictureFormat (..), pictureFormat,
                                            pictureFormats)
import           Tox.Client.Qoi            (isQoi, qoiPng, qoiSize)
import           Tox.Client.QrCode         (toxIdQr)
import qualified Tox.Client.Toxcore        as Tox
import qualified Tox.Client.Toxcore        as Toxcore
import           Tox.Client.Types          (entryText, groupKept, groupMaySpeak,
                                            shownMessage, unquoted)
import qualified Tox.Client.Update         as Client
import qualified Tox.Sync.Account          as Sync
import qualified Tox.Sync.Pairing          as Pairing
import qualified Tox.Sync.Replica          as Replica

import qualified HTox.Extension            as Extension
import           HTox.Links                (findLinks)
import           HTox.Model
import           HTox.Notices
import           HTox.Playback             (Output (..), pumpAudio)
import           HTox.Private              (private)
import qualified HTox.Store                as Store
import           HTox.Theme                (pixels, themeFor)
import           HTox.View
import qualified HTox.Wake                 as Wake
import qualified HTox.WebPush              as WebPush
import qualified HTox.WhileClosed          as WhileClosed

-- | Update notifications for unread messages, missed calls, friend requests,
-- group invites, and ringing calls by diffing the old and new model. Also
-- cancels notifications that are no longer active and updates the service and
-- lock-screen state.
notify :: Hub -> ProfileId -> Bool -> Model -> Model -> IO ()
notify hub pid owns old new = do
  let oldClient = modelClient old
      newClient = modelClient new
  now <- getCurrentTime
  named <- readIORef (hubNamed hub)
  -- On an iPhone, the user already heard about messages from before hTox was
  -- opened.
  let known = isJust (hubPhone hub) && not (upToDate old)
  forM_ (renotified known (notices now named pid oldClient) (notices now named pid newClient)) $ \case
    Show n     -> showNotification n
    Update n   -> updateNotification n
    Cancel key -> cancelNotification key
  -- Show the active call duration in the service notification.
  let ongoing client = case clientCall client of
        Just c | Talking since <- callPhase c ->
          (\contact -> (contactLabel (callContact c) contact, since)) <$> Map.lookup (callContact c) (clientContacts client)
        _ -> Nothing
  when (owns && ongoing oldClient /= ongoing newClient) $ setOngoingCall (keyed pid callNotification) (ongoing newClient)
  when (clientConnection oldClient /= clientConnection newClient) $ connected hub pid (Just (clientConnection newClient))
  when (staysOnline (clientDevice oldClient) /= staysOnline (clientDevice newClient)) $
    setRunInBackground (staysOnline (clientDevice newClient))
  -- Only show the call screen over the lock screen, never chats.
  let overLockScreen m = isJust (clientCall (modelClient m)) && not (callHidden (modelPhoneCall m))
  when (owns && overLockScreen old /= overLockScreen new) $ setShowOverLockScreen (overLockScreen new)
  let inCall = isJust . clientCall
  when (owns && inCall oldClient /= inCall newClient) $ setKeepScreenOn (inCall newClient)
  let steps = Extension.steps now old new
  forM_ (hubPhone hub) $ \phone -> do
    unless (null steps) $ writeChan phone (extending hub pid steps)
    -- TODO(iphydf): Remove this once the relay for iPhones is running. Until
    -- then, we read these files for sending test pushes.
    when (clientPush oldClient /= clientPush newClient) .
      forM_ ((,) <$> clientLinked newClient <*> clientPush newClient) $ \(l, e) ->
        let account = Linked.accountKey l
            file = "push-" <> Text.unpack (Text.take 8 (Extension.prefixOf account)) <> ".json"
        in writeChan phone $ Text.writeFile (hubDir hub </> file) (WebPush.subscription account e)
  when owns $ case (ringing old, ringing new) of
    (Nothing, Just c) -> forM_ (Map.lookup (callContact c) (clientContacts newClient)) $ \contact ->
      showNotification Notification
        { notificationKey = keyed pid callNotification
        , notificationChannel = "Incoming calls"
        , notificationIcon = "ic_call"
        , notificationTitle = titled named newClient (contactLabel (callContact c) contact)
        , notificationLines = [if callPeerVideo c then "Incoming video call" else "Incoming voice call"]
        , notificationKind = RingingCall
        }
    (Just _, Nothing) -> cancelNotification (keyed pid callNotification)
    _ -> pure ()
  where
    -- Only notify while hTox is in the background (otherwise it plays the
    -- ringtone itself, and nothing should cover the call screen).
    ringing model = case clientCall (modelClient model) of
      Just c | callPhase c == Ringing, not (modelShown model) -> Just c
      _                                                       -> Nothing

-- | Record the Tox connection status for a profile ('Nothing' when stopped),
-- and show the best active connection in the service notification.
connected :: Hub -> ProfileId -> Maybe Connection -> IO ()
connected hub pid connection = modifyMVar_ (hubConnections hub) $ \known -> do
  let known' = Map.alter (const connection) pid known
      best = maximum . (Offline :) . Map.elems
  when (best known /= best known') $ setServiceStatus (connectionText (best known'))
  pure known'

-- | Maximum length in pixels for the longest side of pictures from the gallery
-- or camera (we also strip location metadata).
pictureSide :: Int
pictureSide = 2048

staysOnline :: DeviceSettings -> Bool
staysOnline = (== StayOnline) . settingWhileClosed

-- | Stay online at most this long after a push. A home may be out of reach.
wakeLimit :: NominalDiffTime
wakeLimit = 120

-- | How long to stay online after hTox is closed when stay online is off.
stayGrace :: NominalDiffTime
stayGrace = 15

debugSampleSeconds :: Int
debugSampleSeconds = 10


-- | Sample Tox state, model metrics, and process counters across all profiles.
debugSample :: Map.Map ProfileId Session -> IO ([(Text.Text, Int)], Map.Map Text.Text Debug.Report)
debugSample sessions = do
  measured <- forM (Map.toList sessions) $ \(ProfileId pid, s) -> do
    report <- either (const Nothing) Just <$> try @SomeException (Network.measure (sessionNetwork s))
    holds <- clientHolds . modelClient <$> readMVar (sessionModel s)
    pure (Text.pack ("profile " <> show pid), report, holds)
  let reports = [ (name, r) | (name, Just r, _) <- measured ]
      perProfile (name, report, holds) =
        maybe [] (Debug.toxRows name) report ++ [ (name <> " holds " <> k, v) | (k, v) <- holds ]
  pure (concatMap (Debug.processRows . snd) (take 1 reports) ++ concatMap perProfile measured, Map.fromList reports)


forkNamed :: String -> IO () -> IO ThreadId
forkNamed name act = forkIO ((myThreadId >>= (`labelThread` name)) >> act)

pcmBytes :: V.Vector Int16 -> BS.ByteString
pcmBytes pcm = let (p, n) = V.unsafeToForeignPtr0 pcm in BS.fromForeignPtr0 (castForeignPtr p) (n * 2)

foreign import ccall safe "usleep" c_usleep :: CUInt -> IO CInt

-- | Call audio output backed by Hatter.
callOutput :: Output
callOutput = Output
  { outPlay = \(AudioFrame rate channels pcm) -> playCallAudio rate channels (pcmBytes pcm)
  , outLatency = callAudioLatency
  , outClock = getMonotonicTime
  -- The threaded runtime wakes us from another thread, which can be late itself.
  , outSleep = if rtsSupportsBoundThreads then void . c_usleep . fromIntegral else threadDelay
  }

bytesPcm :: BS.ByteString -> V.Vector Int16
bytesPcm bytes = let (p, n) = BS.toForeignPtr0 bytes in V.unsafeFromForeignPtr0 (castForeignPtr p) (n `div` 2)

-- | We send audio to Tox in 20 ms frames (960 samples at 48 kHz).
audioRate, audioFrame :: Int
audioRate = 48000
audioFrame = 960

pictureFrame :: Picture -> VideoFrame
pictureFrame p = VideoFrame (pictureWidth p) (pictureHeight p) (BS.concat [pictureY p, pictureU p, pictureV p])

framePicture :: VideoFrame -> Picture
framePicture f = Picture w h y u v
  where
    w = frameWidth f
    h = frameHeight f
    (y, chroma) = BS.splitAt (w * h) (frameI420 f)
    (u, v) = BS.splitAt (half w * half h) chroma
    half n = (n + 1) `div` 2

mirrored :: VideoFrame -> VideoFrame
mirrored f = f { frameI420 = BS.concat (rows w y ++ rows half u ++ rows half v) }
  where
    w = frameWidth f
    half = (w + 1) `div` 2
    (y, chroma) = BS.splitAt (w * frameHeight f) (frameI420 f)
    (u, v) = BS.splitAt (BS.length chroma `div` 2) chroma
    rows n plane
      | BS.null plane = []
      | otherwise = let (row, rest) = BS.splitAt n plane in BS.reverse row : rows n rest

-- | Purpose of a picked file. Pictures may be resized or converted to the
-- picture format configured for the chat.
data Picking = ForPicture Client.Chat | ForFile Client.Chat | ForProfile | ForBackup
  deriving (Read, Show)

-- | Get the text that Hatter gives back with the files.
purpose :: Picking -> Text.Text
purpose = Text.pack . show

data Media = Media
  { mediaAudio   :: IORef (Maybe CallAudio)
  , mediaCamera  :: IORef (Maybe (CallCamera, ThreadId))
    -- ^ Active camera capture and its sender thread.
  , mediaMuted   :: IORef Bool
  , mediaPlayers :: IORef [ThreadId]
    -- ^ Threads for playing call audio and rendering video.
  , mediaWork    :: Chan (IO ())
    -- ^ Work for the thread that starts and stops all of these. Opening the
    -- microphone or camera can take half a second.
  }

callMedia :: Lanes -> Network.Network -> Media -> (Route -> [Route] -> IO ()) -> Model -> Model -> IO ()
callMedia lanes network media onRoutes old new = do
  case (ongoing old, ongoing new) of
    (Nothing, Just cid) -> do
      started <- startCallAudio CallAudioConfig
        { caRate = audioRate
        , caSamples = audioFrame
        , caSpeaker = callRoute (modelPhoneCall new) == Speaker
        , caOnFrame = \frame -> do
            silent <- readIORef (mediaMuted media)
            unless silent $ Network.sendAudio network cid audioRate 1 (bytesPcm frame)
        , caOnRoutes = \route routes -> onRoutes (fromCallRoute route) (map fromCallRoute routes)
        }
      writeIORef (mediaAudio media) (Just started)
      players <- sequence
        [ forkNamed "htox call audio" (pumpAudio lanes callOutput (Network.pullAudio network cid))
        , forkNamed "htox call video" (showPictures lanes network cid)
        ]
      writeIORef (mediaPlayers media) players
    (Just _, Nothing) -> do
      readIORef (mediaPlayers media) >>= mapM_ killThread
      writeIORef (mediaPlayers media) []
      stopping (mediaAudio media) stopCallAudio
    _ -> pure ()
  -- This also restarts capture when switching between front and back cameras.
  when (filming old /= filming new) $ do
    stopping (mediaCamera media) (\(camera, sender) -> stopCallCamera camera >> killThread sender)
    forM_ (filming new) $ \(cid, backCamera) -> do
      -- Send the latest frame on a separate thread so the camera doesn't block
      -- on encoding. If frames pile up while it's busy, we drop older ones.
      latest <- newEmptyMVar
      sender <- forkNamed "htox call camera" . forever $ takeMVar latest >>= Network.sendVideo network cid . framePicture
      started <- startCallCamera (if backCamera then CameraBack else CameraFront) $ \frame -> do
        -- Mirror the front-camera preview locally, but send unmirrored video.
        showVideoFrame selfStream (if backCamera then frame else mirrored frame)
        tryTakeMVar latest >> void (tryPutMVar latest frame)
      writeIORef (mediaCamera media) (Just (started, sender))
  writeIORef (mediaMuted media) (maybe False callMuted (clientCall (modelClient new)))
  let tone model = case clientCall (modelClient model) of
        Just c | isJust (callDevice c)                 -> Quiet
               | callPhase c == Ringing, modelShown model -> Ringtone
               | callPhase c == Calling                -> Ringback
        _                                              -> Quiet
  when (tone old /= tone new) $ setCallTone (tone new)
  where
    -- When we call a friend, this starts before they answer. The user can already
    -- choose the audio route, and the phone may not let us open the microphone
    -- later, when we're in the background. Ignore relayed calls handled by a
    -- linked device.
    ongoing model = case clientCall (modelClient model) of
      Just c | callPhase c /= Ringing, isNothing (callDevice c) -> Just (callTarget c)
      _ -> Nothing
    filming model = case clientCall (modelClient model) of
      Just c | callCamera c -> (, callBackCamera (modelPhoneCall model)) <$> ongoing model
      _                     -> Nothing
    stopping ref stop = readIORef ref >>= mapM_ stop >> writeIORef ref Nothing

-- | Poll for and display the next due call video frame every 16 ms (roughly one
-- display refresh).
showPictures :: Lanes -> Network.Network -> ContactId -> IO ()
showPictures lanes network cid = forever $ do
  threadDelay 16000
  Network.dueVideo network cid 33 >>= mapM_ (Lanes.timed lanes "Call video display" . showVideoFrame peerStream . pictureFrame)

fromCallRoute :: CallRoute -> Route
fromCallRoute = \case
  CallAudio.Earpiece  -> Earpiece
  CallAudio.Speaker   -> Speaker
  CallAudio.Wired     -> Wired
  CallAudio.Bluetooth -> Bluetooth

toCallRoute :: Route -> CallRoute
toCallRoute = \case
  Earpiece  -> CallAudio.Earpiece
  Speaker   -> CallAudio.Speaker
  Wired     -> CallAudio.Wired
  Bluetooth -> CallAudio.Bluetooth

voices :: [(Text.Text, Tox.Voice)]
voices = [("Everyone except observers", Tox.VoiceAll), ("Moderators", Tox.VoiceModerators), ("Founder only", Tox.VoiceFounder)]

memberActionName :: MemberAction -> Text.Text
memberActionName = \case
  MakeModerator -> "Make moderator"
  MakeUser      -> "Make member"
  MakeObserver  -> "Make observer"
  Kick          -> "Remove from group"

autoAccepts :: [(Text.Text, Word64)]
autoAccepts =
  ("Never", 0) : [(Text.pack (show n) <> " MB", n * 1024 * 1024) | n <- [1, 4, 16, 32, 64, 256]]

muteChoices :: [(Text.Text, Maybe NominalDiffTime)]
muteChoices =
  [("For 1 hour", Just 3600), ("For 8 hours", Just 28800), ("For 1 week", Just 604800), ("Always", Nothing)]

toMillis :: UTCTime -> Integer
toMillis = round . (* 1000) . utcTimeToPOSIXSeconds

data ContactActions = ContactActions
  { caOpen      :: Action
  , caAccept    :: Action
  , caReject    :: Action
  , caDetails   :: Action
  , caMute      :: Action
  , caDelete    :: Action
  , caCopyKey   :: Action
  , caForwardTo :: Action
  , caCallBack  :: Action
  , caPictures  :: Action
  , caHideZero  :: Action
  , caHold      :: Action
    -- ^ Open the long-press menu for this chat in the list.
  }

data GroupActions = GroupActions
  { gaOpen      :: Action
  , gaDetails   :: Action
  , gaMute      :: Action
  , gaLeave     :: Action
  , gaDelete    :: Action
  , gaJoinAgain :: Action
  , gaCopyId    :: Action
  , gaMentions  :: Action
  , gaInvite    :: Action
  , gaPrivacy   :: Action
  , gaTopicLock :: Action
  , gaVoice     :: Action
  , gaRelayBot  :: Action
  , gaStopRelay :: Action
  , gaPictures  :: Action
  , gaHold      :: Action
    -- ^ Same as 'caHold'.
  }

data InviteActions = InviteActions
  { iaOpen    :: Action
  , iaJoin    :: Action
  , iaDecline :: Action
  }

newtype ToxFailed = ToxFailed Toxcore.StartError
  deriving (Show)

instance Exception ToxFailed where
  displayException (ToxFailed err) = "Tox failed to start: " <> show err

-- | Shared state across all online profiles and their Tox instances.
data Hub = Hub
  { hubDatabase    :: Store.Database
  , hubDir         :: FilePath
  , hubSessions    :: MVar (Map.Map ProfileId Session)
    -- ^ The UI thread reads this. Don't hold it while starting a profile.
  , hubStarting    :: MVar Bool
    -- ^ Hold this to start or stop a profile. 'False' after 'stopHub'.
  , hubShown       :: IORef ProfileId
  , hubRedraw      :: IORef (IO ())
  , hubMedia       :: Media
  , hubCall        :: IORef (Maybe (ProfileId, Call))
    -- ^ The profile currently in a call, and the call itself. There is at
    -- most one, because we only have one microphone and speaker.
  , hubConnections :: MVar (Map.Map ProfileId Connection)
  , hubNamed       :: IORef Bool
    -- ^ Whether to include the profile name in notifications (true when more
    -- than one profile is online).
  , hubWatching    :: [ThreadId]
  , hubWriting     :: ThreadId
    -- ^ Background writer thread so profile events do not block on disk I/O.
  , hubReading     :: ThreadId
    -- ^ Background thread serving event queries for homes and devices.
  , hubLanes       :: Lanes
    -- ^ Time hTox spends on each kind of work across all profiles.
  , hubSummaries   :: IORef (Map.Map ProfileId ProfileSummary)
    -- ^ Cached summaries of online profiles, so we can display them without
    -- locking other profiles' models.
  , hubEngines     :: [Toxcore.Engine]
  , hubWaits       :: IORef Waits
  , hubDrawn       :: IORef (Maybe (Client.Chat, Int))
    -- ^ The open chat and its message count from the last rendered frame.
  , hubIdenticons  :: IORef (Map.Map Text.Text BS.ByteString)
    -- ^ Identicons as PNG, by key. We draw each one when we first show it.
  , hubPusher      :: Wake.Pusher
  , hubWoken       :: IORef (Maybe UTCTime)
    -- ^ When a push last woke us.
  , hubRegistering :: MVar ()
    -- ^ Several threads change registrations with push apps, one at a time.
  , hubPhone       :: Maybe (Chan (IO ()))
    -- ^ Work for the extension on iPhones. The Keychain can be slow, so this has
    -- its own thread.
  , hubRestart     :: IO ()
    -- ^ Restart all profiles.
  }

-- | Pending UI latency timers for logging. Each timer finishes once a frame
-- renders the target chat (or more messages in it).
data Waits = Waits
  { waitOpening :: Maybe (Client.Chat, Double)
  , waitPaging  :: Maybe (Client.Chat, Double, Int)
  }

data Session = Session
  { sessionModel   :: MVar Model
  , sessionNetwork :: Network.Network
  , sessionStarted :: DeviceSettings
    -- ^ Device settings that this Tox instance was started with.
  , sessionFire    :: Event -> IO ()
  , sessionStop    :: IO ()
  }

-- | Start the hub and bring the active profile online. The others follow in
-- 'startOthers', once we show this one.
newHub :: FilePath -> [Toxcore.Engine] -> IORef (IO ()) -> IO () -> IO Hub
newHub dir engines redraw restart = do
  key <- databaseKey >>= \case
    DatabaseKey key -> pure (Just key)
    NoKeyStore      -> pure Nothing
    KeyStoreFailed  -> throwIO Store.Locked
  database <- logTime "Opened the database" (Store.open key (dir </> "tox.db"))
  Store.guardUiThread database platformLog
  Store.logTo database platformLog
  mapM_ (createDirectoryIfMissing True) [dir </> "received", dir </> "sent"]
  shown <- Store.activeProfile database
  platformLog ("Showing profile " <> profileTag shown <> ", as last chosen")
  sessions <- newMVar Map.empty
  media <- Media <$> newIORef Nothing <*> newIORef Nothing <*> newIORef False <*> newIORef [] <*> newChan
  void . forkNamed "htox call" . forever . join $ readChan (mediaWork media)
  lanes <- Lanes.newLanes
  let changed = Store.failing database >>= platformLog . fromMaybe "Writing works again" >> join (readIORef redraw)
  writing <- forkNamed "htox writing" (Store.writing changed (Lanes.timed lanes "Writing") database)
  reading <- forkNamed "htox reading" (Store.reading platformLog (Lanes.timed lanes "Reading") database)
  -- When stay online is off, stop the background service shortly after hTox is
  -- closed (unless a call is active).
  woken <- newIORef Nothing
  watchThread <- forkNamed "htox stay online" $ do
    let watch since = do
          threadDelay 5000000
          models <- mapM (readMVar . sessionModel) . Map.elems =<< readMVar sessions
          now <- getCurrentTime
          -- After a push, stay until linked profiles have caught up with their
          -- homes.
          wokenAt <- readIORef woken
          let behind = maybe False (not . Replica.caughtUp . Linked.linkedReplica) . clientLinked . modelClient
              waking = maybe False ((< wakeLimit) . diffUTCTime now) wokenAt && any behind models
          if waking || any (\m -> staysOnline (clientDevice (modelClient m)) || modelShown m || isJust (clientCall (modelClient m))) models
            then watch now
            else if diffUTCTime now since >= stayGrace then stopBackground else watch since
    getCurrentTime >>= watch
  -- Record CPU time and memory usage to disk for debug export, and log a
  -- summary every minute.
  logged <- newIORef Map.empty
  debugThread <- forkNamed "htox debug" . forM_ [1 :: Int ..] $ \n -> do
    threadDelay (debugSampleSeconds * 1000000)
    (rows, reports) <- debugSample =<< readMVar sessions
    now <- getCurrentTime
    try @IOException (Debug.recordSample dir now rows) >>= either (platformLog . Text.pack . displayException) pure
    when (n `mod` (60 `div` debugSampleSeconds) == 0) $ do
      before <- readIORef logged
      forM_ (Map.toList reports) $ \(name, report) ->
        platformLog ("Debug: " <> name <> ": " <> Debug.summary (Map.lookup name before) report)
      writeIORef logged reports
  notStopped <- newMVar True
  phone <- getDeviceInfo >>= \info -> if onIPhone info then Just <$> newChan else pure Nothing
  hub <- Hub database dir sessions notStopped
    <$> newIORef shown <*> pure redraw
    <*> pure media <*> newIORef Nothing <*> newMVar Map.empty <*> newIORef False <*> pure [watchThread, debugThread]
    <*> pure writing <*> pure reading <*> pure lanes <*> newIORef Map.empty <*> pure engines <*> newIORef (Waits Nothing Nothing) <*> newIORef Nothing <*> newIORef Map.empty
    <*> Wake.newPusher platformLog <*> pure woken <*> newMVar () <*> pure phone <*> pure restart
  setServiceStatus (connectionText Offline)
  forM_ phone $ \work -> do
    void . forkNamed "htox extension" . forever $ readChan work >>= \act ->
      try @SomeException act >>= either (platformLog . ("Extension: " <>) . Text.pack . displayException) pure
    writeChan work (cleaning hub)
  -- If the active profile fails to start, kill the background threads too,
  -- otherwise the watch thread will stop the app before the user can retry.
  void (sessionFor hub shown) `onException` mapM_ killThread [watchThread, debugThread, writing, reading]
  device <- clientDevice . modelClient <$> (readMVar . sessionModel =<< sessionFor hub shown)
  setRunInBackground (staysOnline device)
  pure hub

-- | Bring the profiles online that aren't yet. Those that fail stay offline.
startOthers :: Hub -> IO ()
startOthers hub = do
  offline <- Map.withoutKeys . Map.fromList . map (\a -> (accountId a, ())) <$> Store.profiles (hubDatabase hub)
    <*> (Map.keysSet <$> readMVar (hubSessions hub))
  forM_ (Map.keys offline) $ \pid -> do
    -- Skip profiles that the user deleted in the meantime.
    kept <- elem pid . map accountId <$> Store.profiles (hubDatabase hub)
    when kept $ try @SomeException (sessionFor hub pid) >>= \case
      Left err -> platformLog ("Failed to start profile: " <> Text.pack (displayException err))
      Right _ -> join (readIORef (hubRedraw hub))

-- | Whether this is an iPhone or iPad.
onIPhone :: DeviceInfo -> Bool
onIPhone info = diSystem info `elem` ["iOS", "iPadOS"]

-- | Collect the options of a profile while hTox is closed.
waysWhileClosed :: DeviceInfo -> [Distributor] -> Client -> WhileClosed.Ways
waysWhileClosed info apps client = WhileClosed.Ways
  { WhileClosed.waysStay = not (onIPhone info)
  , WhileClosed.waysLinked = isJust (clientLinked client)
  , WhileClosed.waysPush = apps
  }

-- | Register a linked profile with the push app that the user chose. Without
-- one, drop its registration.
registering :: Store.Store -> Client -> (Client.Event -> IO ()) -> IO ()
registering store client report = do
  old <- Store.registration store
  ways <- waysWhileClosed <$> getDeviceInfo <*> pushDistributors <*> pure client
  case WhileClosed.chosen ways (settingWhileClosed (clientDevice client)) of
    WakeThrough pushApp -> do
      new <- case old of
        Just r | Store.registrationApp r == pushApp -> pure (Just r)
        _ -> do
          unregister store client
          token <- Text.decodeUtf8 . Base16.encode <$> randomByteString 16
          now <- getCurrentTime
          let devices = foldMap Extension.devicesOf (clientLinked client)
          fmap (\keys -> Store.Registration pushApp token keys Nothing now devices) <$> WebPush.newKeys
      forM_ new $ \r -> do
        Store.saveRegistration store (Just r)
        forM_ (clientLinked client) $ \l ->
          let current@(name, _) = Extension.currentKey (Linked.accountKey l) (Store.registrationKeys r)
          in shareWithExtension name [current]
        -- Registering again is safe. The push app keeps the endpoint.
        registerPush (PushApp pushApp) (PushToken (Store.registrationToken r))
        endpointOf client r >>= report . Client.SetPushEndpoint
    _ -> when (isJust old) $ unregister store client >> report (Client.SetPushEndpoint Nothing)

-- | Drop the registration of a profile, if there is one.
unregister :: Store.Store -> Client -> IO ()
unregister store client = Store.registration store >>= mapM_ (\r -> do
  unregisterPush (PushApp (Store.registrationApp r)) (PushToken (Store.registrationToken r))
  forM_ (clientLinked client) $ \l -> shareWithExtension (Extension.keysOf (Linked.accountKey l)) []
  Store.saveRegistration store Nothing)

endpointOf :: Client -> Store.Registration -> IO (Maybe Sync.Endpoint)
endpointOf client r = do
  ways <- waysWhileClosed <$> getDeviceInfo <*> pushDistributors <*> pure client
  let previews = WhileClosed.notifies ways (settingWhileClosed device) && settingPreviews device
  pure ((\url -> Sync.Endpoint url (WebPush.keysPublic keys) (WebPush.keysAuth keys) previews) <$> Store.registrationEndpoint r)
  where
    device = clientDevice client
    keys = Store.registrationKeys r

-- | Keep the extension on iPhones up to date with a profile.
extending :: Hub -> ProfileId -> [Extension.Step] -> IO ()
extending hub pid = mapM_ $ \case
  Extension.Share prefix values -> shareWithExtension prefix values
  Extension.CheckKeys account devices -> withMVar (hubRegistering hub) $ \_ ->
    Store.registration store >>= mapM_ (checkKeys account devices)
  Extension.HidePushes account -> hidePushes (Extension.prefixOf account)
  Extension.Count _ -> counting hub
  where
    store = Store.profileStore (hubDatabase hub) pid
    checkKeys account devices r = do
      now <- getCurrentTime
      let renewed old = WebPush.newKeys >>= mapM_ (\keys -> do
            let r' = r { Store.registrationKeys = keys, Store.registrationMade = now, Store.registrationDevices = devices }
            -- Share the new key first. The home may use it right away.
            shareWithExtension (Extension.keysOf account) (old ++ [Extension.currentKey account keys])
            Store.saveRegistration store (Just r')
            Map.lookup pid <$> readMVar (hubSessions hub) >>= mapM_ (\session -> do
              client <- modelClient <$> readMVar (sessionModel session)
              endpointOf client r' >>= sessionFire session . ClientEvent . Client.SetPushEndpoint))
      case Extension.renewal now (Store.registrationMade r) (Store.registrationDevices r) devices of
        Extension.Keep known -> Store.saveRegistration store (Just r { Store.registrationDevices = known })
        Extension.Renew      -> renewed [Extension.expiringKey account now (Store.registrationKeys r)]
        Extension.Replace    -> renewed []

-- | Remove everything that the extension no longer needs.
cleaning :: Hub -> IO ()
cleaning hub = do
  now <- getCurrentTime
  accounts <- map snd <$> Store.linkedAccounts (hubDatabase hub)
  sharedWithExtension >>= mapM_ (`shareWithExtension` []) . Extension.outdated now accounts

-- | Show the unread messages of all profiles on the icon.
counting :: Hub -> IO ()
counting hub = do
  models <- mapM (readMVar . sessionModel) . Map.elems =<< readMVar (hubSessions hub)
  now <- getCurrentTime
  setIconNumber (sum (map (unreadMessages now . modelClient) models))
  -- If the extension can't decrypt a push, we don't know which profile it's for.
  profiles <- Store.profiles (hubDatabase hub)
  when (length models == length profiles && all upToDate models) $ hidePushes ""

-- | Handle a push app event about a profile registration.
pushed :: Hub -> PushEvent -> IO ()
pushed hub = \case
  NewEndpoint token url -> registered token $ \store r session -> do
    let r' = r { Store.registrationEndpoint = Just url }
    Store.saveRegistration store (Just r')
    client <- modelClient <$> readMVar (sessionModel session)
    endpointOf client r' >>= sessionFire session . ClientEvent . Client.SetPushEndpoint
  Pushed token body -> registered token $ \_ r _ -> WebPush.open (Store.registrationKeys r) body >>= \case
    Just _  -> getCurrentTime >>= writeIORef (hubWoken hub) . Just
    Nothing -> platformLog "Ignored a push that isn't from the home"
  -- The token is no longer valid, so the next registration makes a new one.
  Unregistered token _ -> registered token $ \store _ session ->
    Store.saveRegistration store Nothing >> sessionFire session (ClientEvent (Client.SetPushEndpoint Nothing))
  RegistrationFailed _ why -> platformLog ("The push app refused to register: " <> why)
  TemporarilyUnavailable _ -> platformLog "The push app is unavailable for now"
  -- The home would only waste pushes. We keep the registration, because the user
  -- may allow notifications later. We then get an endpoint again.
  NotAllowed token -> registered token $ \store r session -> do
    Store.saveRegistration store (Just r { Store.registrationEndpoint = Nothing })
    sessionFire session (ClientEvent (Client.SetPushEndpoint Nothing))
  where
    -- A push can start hTox, so the profile may not be online yet.
    registered token f = Store.profiles (hubDatabase hub) >>= mapM_ (\account -> do
      let store = Store.profileStore (hubDatabase hub) (accountId account)
          ours = mfilter ((== token) . PushToken . Store.registrationToken) <$> Store.registration store
      found <- isJust <$> ours
      when found $ do
        session <- sessionFor hub (accountId account)
        withMVar (hubRegistering hub) $ \_ -> ours >>= mapM_ (\r -> f store r session))

stopHub :: Hub -> IO ()
stopHub hub = do
  mapM_ killThread (hubWatching hub)
  modifyMVar_ (hubStarting hub) $ \_ ->
    False <$ modifyMVar_ (hubSessions hub) (\sessions -> Map.empty <$ mapM_ sessionStop sessions)
  killThread (hubWriting hub)
  killThread (hubReading hub)
  Store.flush (hubDatabase hub)

-- | Get the session for a profile. If it isn't online yet, start it first.
sessionFor :: Hub -> ProfileId -> IO Session
sessionFor hub pid = do
  known <- Map.lookup pid <$> readMVar (hubSessions hub)
  flip (`maybe` pure) known $ do
    (session, new) <- withMVar (hubStarting hub) $ \open -> Map.lookup pid <$> readMVar (hubSessions hub) >>= \case
      Just session -> pure (session, False)
      Nothing -> do
        unless open $ throwIO (userError "hTox has stopped")
        named <- (> 1) . length <$> Store.profiles (hubDatabase hub)
        writeIORef (hubNamed hub) named
        session <- online hub pid
        others <- modifyMVar (hubSessions hub) $ \sessions -> pure (Map.insert pid session sessions, Map.elems sessions)
        -- The settings may have changed while this profile was loading.
        forM_ (listToMaybe others) $ \other ->
          readMVar (sessionModel other) >>= sessionFire session . ClientEvent . Client.SetDevice . clientDevice . modelClient
        pure (session, True)
    -- Update the device description across sessions, because we may now hold
    -- another account.
    when new $ describe hub
    pure session

-- | Send the description and held accounts of this device to every online
-- profile.
describe :: Hub -> IO ()
describe hub = do
  info <- getDeviceInfo
  described <- Sync.Description "hTox" (diName info) <$> systemName info <*> Store.held (hubDatabase hub)
  readMVar (hubSessions hub) >>= mapM_ (`sessionFire` ClientEvent (Client.Describe described))

-- | Take a profile offline and cancel its notifications.
goOffline :: Hub -> ProfileId -> IO ()
goOffline hub pid = withMVar (hubStarting hub) $ \_ -> modifyMVar_ (hubSessions hub) $ \sessions -> do
  mapM_ sessionStop (Map.lookup pid sessions)
  atomicModifyIORef' (hubSummaries hub) (\known -> (Map.delete pid known, ()))
  let sessions' = Map.delete pid sessions
  writeIORef (hubNamed hub) (Map.size sessions' > 1)
  pure sessions'

redrawIfShown :: Hub -> ProfileId -> IO ()
redrawIfShown hub pid = readIORef (hubShown hub) >>= \shown -> when (shown == pid) (join (readIORef (hubRedraw hub)))

online :: Hub -> ProfileId -> IO Session
online hub pid = do
  let store = Store.profileStore (hubDatabase hub) pid
      redraw = redrawIfShown hub pid
      lanes = hubLanes hub
      recalling event = case event of
        Client.GroupRecalled {} -> Lanes.timed lanes "Recalling" (Store.recalled store event)
        _                       -> pure event
      -- Don't restart at once. Tox may stop again soon after that.
      watched engine = engine { Toxcore.engineStart = \options saved ->
        fmap (Toxcore.whenStopped (threadDelay 5000000 >> hubRestart hub)) <$> Toxcore.engineStart engine options saved }
  -- Label shown for this device on linked devices. We include both the device
  -- name and app name, because users may link multiple apps.
  info <- getDeviceInfo
  let own = diName info <> " (hTox)"
  let named what = what <> " profile " <> Text.pack (show (let ProfileId i = pid in i))
  model <- newMVar . (\loaded -> loaded { modelDevice = own }) =<< logTime (named "Loaded") (Store.load store)
  void (summarised hub pid model)
  identity <- Store.identity store
  settings <- clientDevice . modelClient <$> readMVar model
  -- Cancel any call notification left ringing when hTox last stopped.
  cancelNotification (keyed pid callNotification)
  kept <- (\m -> [(kind, saved) | (kind, _, saved) <- Client.rejoining (modelClient m)]) <$> readMVar model
  -- The library the device is set to, or else the first one the program has.
  engine <- maybe (throwIO (userError "hTox was started without a Tox library")) pure
    (find ((== settingToxcore settings) . Toxcore.engineToxcore) (hubEngines hub) <|> listToMaybe (hubEngines hub))
  network <- either (throwIO . ToxFailed) pure
    =<< logTime (named "Started Tox for") (Network.start platformLog lanes Network.systemClock (watched engine) identity settings kept (hubDir hub </> "received") builtIn)
  unless (isJust identity) $ Network.identityOf network >>= Store.saveIdentity store
  -- Run Tox commands in order on their own thread, so UI taps don't have to
  -- wait if Tox is slow.
  asked <- newChan
  let fire event = do
        case event of
          Open (Chat cid)      -> openingIn hub (Client.FriendChat cid)
          Open (GroupChat gid) -> openingIn hub (Client.GroupChat gid)
          _                    -> pure ()
        now <- getCurrentTime
        (busy, device, owns) <- Lanes.timed lanes ("Event " <> Network.constructor event) . modifyMVar model $ \old -> do
          let (new, commands) = update event old { modelTime = now }
          (case event of DraftChanged {} -> Store.saveDraft; _ -> Store.save) store (modelClient old) (modelClient new)
          owns <- claimCall hub pid old new
          notify hub pid owns old new
          when owns $ playing old new
          let was = modelClient old
              is = modelClient new
              busy = not owns && isNothing (clientCall was) && isJust (clientCall is)
          -- Other threads also fire events. Tox needs to see their commands in the
          -- same order.
          writeList2Chan asked commands
          pure (new, (busy, if clientDevice was /= clientDevice is then Just (clientDevice is) else Nothing, owns))
        changed <- summarised hub pid model
        -- If another profile is shown, redraw it so the call banner and account
        -- drawer stay up to date.
        shown <- readIORef (hubShown hub)
        when ((owns || changed) && shown /= pid) $ join (readIORef (hubRedraw hub))
        when busy $ getCurrentTime >>= fire . ClientEvent . Client.CallElsewhere
        forM_ device $ \d -> do
          others <- Map.elems . Map.delete pid <$> readMVar (hubSessions hub)
          forM_ others (`sessionFire` ClientEvent (Client.SetDevice d))
      playing old new = writeChan (mediaWork (hubMedia hub)) $
        callMedia lanes network (hubMedia hub) (\route routes -> fire (RoutesChanged route routes) >> redraw) old new
  -- Wait for state changes to be written before running Tox commands, because
  -- Tox can't roll them back.
  askingThread <- Network.looping network "Asking Tox" $
    readChan asked >>= \case
      -- Dispatch database reads to the background reader thread.
      Client.ReadSync cid r -> Store.asking store cid r (void . Network.perform network . Client.SendSync cid)
      Client.ReadPage g before n -> Store.paging store g before n (\e -> fire (ClientEvent e) >> redraw)
      Client.ReadThread g n -> Store.paging store g Nothing n (\e -> fire (ClientEvent (Client.asThreadRead e)) >> redraw)
      Client.ReadAccount g -> Store.folding store g (\e -> fire (ClientEvent e) >> redraw)
      Client.ReadHistory gid k range -> Store.recounting store gid k range (void . Network.perform network)
      Client.FindGroupFile gid k fid -> Store.finding store gid k fid (void . Network.perform network)
      Client.WakeDevice endpoint push shown -> Wake.wake (hubPusher hub) endpoint push shown $
        void . forkNamed "htox push answer" . fire . ClientEvent . Client.PushAnswered push
      Client.RegisterPush -> withMVar (hubRegistering hub) $ \_ ->
        readMVar model >>= \current -> registering store (modelClient current) (fire . ClientEvent)
      c -> (Store.written (hubDatabase hub) >> Lanes.timed lanes ("Command " <> Network.constructor c) (Network.perform network c))
        >>= mapM_ (fire . ClientEvent) >> redraw
  networkThreads <- logTime (named "Ran Tox for") (Network.run network (\event -> recalling event >>= fire . ClientEvent >> redraw))
  -- Drive the call timer and ring timeout, send pushes in time, expire outgoing
  -- typing indicators and highlighted messages, and refresh measurements on the
  -- debug screen.
  tickThread <- forkNamed "htox ticker" . forever $ do
    threadDelay 1000000
    now <- getCurrentTime
    ticking <- (\m -> isJust (clientCall (modelClient m)) || not (Map.null (clientTypingTo (modelClient m)))
                     || maybe False (<= now) (Home.nextPush =<< clientHome (modelClient m))
                     || isJust (modelSought m) || modelScreen m == DebugScreen) <$> readMVar model
    when ticking $ fire (ClientEvent (Client.Tick now)) >> redraw
  let stop = modifyMVar_ model $ \current -> do
        mapM_ killThread (askingThread : tickThread : networkThreads)
        Network.stop network
        -- Release any active call and clear notifications for this profile.
        owns <- claimCall hub pid current initial
        let client = modelClient current
        when owns $ playing current initial
        notify hub pid owns current initial
          { modelClient = initialClient { clientDevice = clientDevice client, clientProfile = clientProfile client } }
        connected hub pid Nothing
        pure current
  -- The user may have chosen another push app since this profile last ran.
  writeChan asked Client.RegisterPush
  pure (Session model network settings fire stop)

-- | Get the operating system name (e.g. "Android 14") to show to other devices
-- on the account. On Android and iOS this comes from 'DeviceInfo'. On other
-- platforms we read @/etc/os-release@ and fall back to 'System.Info.os'.
systemName :: DeviceInfo -> IO Text.Text
systemName info
  | Text.null (diSystem info) = maybe (Text.pack System.Info.os) (Text.dropAround (== '"')) . prettyName
                                  <$> try @IOException (Text.readFile "/etc/os-release")
  | otherwise = pure (diSystem info <> " " <> diOsVersion info)
  where prettyName = either (const Nothing) (listToMaybe . mapMaybe (Text.stripPrefix "PRETTY_NAME=") . Text.lines)

-- | Start timing how long it takes to open a chat.
openingIn :: Hub -> Client.Chat -> IO ()
openingIn hub chat = getMonotonicTime >>= \t0 -> modifyIORef' (hubWaits hub) (\w -> w { waitOpening = Just (chat, t0) })

-- | Start timing a page load for a chat that currently has this many messages,
-- unless we're already timing one for that chat.
pagingIn :: Hub -> Client.Chat -> Int -> IO ()
pagingIn hub chat n = getMonotonicTime >>= \t0 -> modifyIORef' (hubWaits hub) (\w -> w { waitPaging = case waitPaging w of
  Just old@(c, _, _) | c == chat -> Just old
  _                              -> Just (chat, t0, n) })

-- | Check pending open and paging timers against the last rendered frame, and
-- log how long they took once the chat (or an older page) appears.
timed :: Hub -> IO ()
timed hub = do
  drawn <- readIORef (hubDrawn hub)
  now <- getMonotonicTime
  let ms t0 = Text.pack (show (round ((now - t0) * 1000) :: Int)) <> " ms"
      shownChat = fst <$> drawn
  said <- atomicModifyIORef' (hubWaits hub) $ \w ->
    let (opened, opening) = case waitOpening w of
          Just (chat, t0) | shownChat == Just chat -> (["Opened chat " <> chatTag chat <> " in " <> ms t0], Nothing)
          other -> ([], other)
        (paged, paging) = case waitPaging w of
          Just (chat, t0, n)
            | shownChat /= Just chat -> ([], Nothing)
            | maybe 0 snd drawn > n -> (["Loaded older page of " <> chatTag chat <> " in " <> ms t0], Nothing)
          other -> ([], other)
    in (Waits opening paging, opened ++ paged)
  mapM_ platformLog said

-- | Log renders that take longer than this many nanoseconds (6 frames at
-- 120 Hz).
slowRender :: Word64
slowRender = 50000000

profileTag :: ProfileId -> Text.Text
profileTag (ProfileId i) = Text.pack (show i)

-- | Short key prefix used to identify a chat in logs.
chatTag :: Client.Chat -> Text.Text
chatTag = \case
  Client.FriendChat (ContactId key) -> Text.take 8 key
  Client.GroupChat (GroupId key)    -> Text.take 8 key

-- | Count the loaded messages or entries in a chat.
shownIn :: Model -> Client.Chat -> Int
shownIn m = \case
  Client.FriendChat cid -> maybe 0 (length . contactMessages) (Map.lookup cid (clientContacts (modelClient m)))
  Client.GroupChat gid  -> maybe 0 (length . groupEntries) (Map.lookup gid (clientGroups (modelClient m)))

-- | Run an action and log how long it took (used to time startup).
logTime :: Text.Text -> IO a -> IO a
logTime what act = do
  t0 <- getMonotonicTime
  result <- act
  t1 <- getMonotonicTime
  result <$ platformLog (what <> " in " <> Text.pack (show (round ((t1 - t0) * 1000) :: Int)) <> " ms")

-- | Update the cached profile summary and return whether it changed.
summarised :: Hub -> ProfileId -> MVar Model -> IO Bool
summarised hub pid model = do
  now <- getCurrentTime
  summary <- profileSummary now . modelClient <$> readMVar model
  atomicModifyIORef' (hubSummaries hub) $ \known ->
    (Map.insert pid summary known, Map.lookup pid known /= Just summary)

-- | Claim the active call slot for this profile if it's free, or release it
-- when the call ends. Returns 'True' if this profile owns the call (including
-- on the transition that ends it).
claimCall :: Hub -> ProfileId -> Model -> Model -> IO Bool
claimCall hub pid old new = atomicModifyIORef' (hubCall hub) $ \owner -> case (clientCall (modelClient old), clientCall (modelClient new)) of
  (_, Just c) | maybe True ((== pid) . fst) owner -> (Just (pid, c), True)
  (Just _, Nothing) | (fst <$> owner) == Just pid -> (Nothing, True)
  _                                               -> (owner, False)

-- | Create the mobile app. Profiles start in the background, and if startup
-- fails we show an error screen with a retry button.
app :: [Toxcore.Engine] -> IO MobileApp
app engines = do
  dir <- getAppFilesDir
  actions <- newActionState
  -- The running app and its stop action (used when switching profiles).
  started <- newIORef Nothing
  failure <- newIORef Text.empty
  starting <- newIORef False
  -- App callbacks queued until startup finishes (stored in reverse order).
  waiting <- newIORef []
  -- Whether hTox is currently in the foreground.
  front <- newIORef False
  redraw <- newIORef (pure ())
  hub <- newIORef Nothing
  let redrawn = join (readIORef redraw)
      -- Load profiles in the background while the start screen is shown. If
      -- start-up is already running, we just ignore the call.
      start = atomicModifyIORef' starting (True,) >>= \already -> unless already . void . forkNamed "htox start" $ do
        t0 <- getCurrentTime
        try (hubbed >>= \h -> running actions h switch restart) >>= \case
          Right a -> writeIORef failure Text.empty >> writeIORef started (Just a)
          Left err@(SomeException inner) -> do
            platformLog ("hTox failed to start: " <> Text.pack (displayException err))
            -- Omit the backtrace here (it's already in the log).
            writeIORef failure (maybe (Text.pack (displayException inner)) Store.problem (fromException err))
        t1 <- getCurrentTime
        platformLog ("Started in " <> Text.pack (show (diffUTCTime t1 t0)))
        writeIORef starting False
        readIORef front >>= flip when (inApp (`onLifecycle` Start))
        atomicModifyIORef' waiting ([],) >>= mapM_ inApp . reverse
        redrawn
        readIORef started >>= mapM_ (\_ -> readIORef hub >>= mapM_ startOthers)
      hubbed = readIORef hub >>= \case
        Just h -> pure h
        Nothing -> newHub dir engines redraw restart >>= \h -> h <$ writeIORef hub (Just h)
      -- Switch to the newly selected profile and keep all profiles online.
      switch = do
        readIORef started >>= mapM_ snd
        writeIORef started Nothing
        start
        redrawn
      -- Restart all profiles, since Tox only applies some settings at startup.
      -- This also helps if Tox stopped by itself.
      restart = void . forkNamed "htox restart" $ do
        readIORef hub >>= mapM_ stopHub
        writeIORef hub Nothing
        switch
      inApp f = readIORef started >>= \case
        Just (a, _) -> f (maContext a)
        Nothing -> atomicModifyIORef' waiting (\w -> (f : w, ()))
  start
  retry <- runActionM actions (createAction start)
  device <- getDeviceInfo
  pure MobileApp
    { maContext = loggingMobileContext
        { onLifecycle = \event -> do
            case event of
              Start -> writeIORef front True
              Stop  -> writeIORef front False
              _     -> pure ()
            readIORef started >>= mapM_ (\(a, _) -> onLifecycle (maContext a) event)
        , onBack = readIORef started >>= maybe (pure False) (onBack . maContext . fst)
        , onNotificationOpened = \key -> inApp (`onNotificationOpened` key)
        , onCallButton = \key button -> inApp (\c -> onCallButton c key button)
        , onFilePicked = \picked -> inApp (`onFilePicked` picked)
        , onPicturePicked = \png -> inApp (`onPicturePicked` png)
        , onPush = \event -> inApp (`onPush` event)
        , onRendered = \ns -> do
            when (ns > slowRender) $ platformLog ("Slow render: " <> Text.pack (show (ns `div` 1000000)) <> " ms")
            readIORef hub >>= mapM_ (\h -> Lanes.took (hubLanes h) "Render" ns >> timed h)
        }
    , maActionState = actions
    , maView = \state -> do
        writeIORef redraw (userRequestRedraw state)
        readIORef started >>= \case
          Just (a, _) -> maView a state
          Nothing -> do
            style <- systemStyle
            let t = themeFor device 100 style
            readIORef starting >>= \case
              True  -> pure (startScreen t)
              False -> startFailure t retry <$> readIORef failure
    }

-- | Build the app for the active profile, and return an action to stop showing
-- it (without taking the profile offline).
running :: ActionState -> Hub -> IO () -> IO () -> IO (MobileApp, IO ())
running actions hub switch restart = do
  let database = hubDatabase hub
      dir = hubDir hub
      sent = dir </> "sent"
      redraw = hubRedraw hub
      toxcores = map Toxcore.engineToxcore (hubEngines hub)
  shownId <- Store.activeProfile database
  session <- sessionFor hub shownId
  writeIORef (hubShown hub) shownId
  let model = sessionModel session
      network = sessionNetwork session
      fire = sessionFire session
      backing = do
        current <- readMVar model
        fire Back
        when (restartsTox (sessionStarted session) current) restart
  -- The profile list may have changed while this profile wasn't shown.
  Store.profiles database >>= fire . ProfilesChanged
  user <- newIORef (Nothing :: Maybe UserState)
  pushApps <- newIORef =<< pushDistributors
  locating <- newIORef False
  -- Encrypted .tox file waiting for a password.
  locked <- newIORef (Nothing :: Maybe BS.ByteString)
  -- Whether an older history page is currently being loaded.
  paging <- newIORef False
  backingUp <- newIORef False
  -- Whether we're switching to another profile. This stays set, because
  -- showing this profile again starts a new app.
  leaving <- newIORef False
  let stop = fire (Shown False)
      -- Run database work off the UI thread and log any failures.
      background name act = void . forkNamed name $ try @SomeException act >>=
        either (\err -> platformLog (Text.pack (name <> " failed: " <> displayException err))) pure
      -- Ignore taps while the action is running.
      once busy name act = atomicModifyIORef' busy (True,) >>= \already ->
        unless already $ background name (act `finally` writeIORef busy False)
      -- Don't switch profiles while a call is ringing.
      switching why next = readMVar model >>= \current -> case callPhase <$> clientCall (modelClient current) of
        Just Ringing -> fire (Notify (Problem "Can't switch profiles while a call is ringing")) >> join (readIORef redraw)
        _ -> atomicModifyIORef' leaving (True,) >>= \already -> unless already . background "htox switching" $
          (`onException` writeIORef leaving False) $ next >>= \pid -> if pid == shownId
            then writeIORef leaving False >> join (readIORef redraw)
            else platformLog ("Showing profile " <> profileTag pid <> ", " <> why) >> fire Leave
              -- If the storage is full, we show the old profile after a restart.
              >> void (try @SomeException (Store.setActive database pid)) >> switch
  let withUser f = readIORef user >>= mapM_ f
      -- Ask for a permission if we don't have it yet.
      permitted permission denied granted = readIORef user >>= \case
        Nothing -> granted
        Just u -> requestPermission (userPermissionState u) permission $ \case
          PermissionDenied  -> denied
          PermissionGranted -> granted
      filming = permitted PermissionCamera
      -- Ask what to do.
      choosing title choices = withUser $ \u ->
        showBottomSheet (userBottomSheetState u) (BottomSheetConfig title (map fst choices)) $ \case
          BottomSheetItemSelected n | (_, chosen) : _ <- drop (fromIntegral n) choices -> chosen
          _ -> pure ()
      -- Open the place or link in a message. If it has several links, ask which.
      following text = case (location text, findLinks (unquoted text)) of
        (Just (latitude, longitude), _) -> openUri (mapsUri latitude longitude)
        (_, [(_, uri)])                 -> openUri uri
        (_, links)                      -> unless (null links) $ choosing "Open" [(written, openUri uri) | (written, uri) <- links]
      redraw' = join (readIORef redraw)
      -- Write to app storage first, then let the user choose where to save it.
      exporting what file name mime write = do
        let path = dir </> file
        try @SomeException (write path) >>= \case
          Left err -> do
            platformLog ("Couldn't " <> what <> ": " <> Text.pack (displayException err))
            void (try @IOException (removeFile path))
            fire (Notify (Problem ("Couldn't " <> what))) >> redraw'
          Right () -> withUser $ \u -> userOnUi u (saveFile path name mime)
      -- Import a .tox file as a new online profile, unless we already have it.
      taking bytes = opening bytes (importSave bytes)
      opening bytes = \case
        Left Encrypted -> writeIORef locked (Just bytes) >> fire (Open UnlockScreen) >> redraw'
        Left WrongPassword -> fire (Notify (Problem "Wrong password")) >> redraw'
        Left NotAProfile -> fire (Notify (Problem "Not a valid Tox profile")) >> redraw'
        Right (known, imported) -> background "htox import" $ do
          writeIORef locked Nothing
          others <- mapM (Store.identity . Store.profileStore database . accountId) =<< Store.profiles database
          if identitySecretKey known `elem` map identitySecretKey (catMaybes others)
            then fire (Notify (Problem "That profile already exists")) >> redraw'
            else switching "imported" $ do
              pid <- Store.newProfile database (Just known) (clientProfile imported)
              Store.save (Store.profileStore database pid) initialClient imported
              pure pid
      shareLocation chat = permitted PermissionLocation (fire (Notify (Problem "Location permission denied"))) . withUser $ \u -> do
        fire (Notify (News "Finding your location\x2026"))
        writeIORef locating True
        startLocationUpdates (userLocationState u) $ \fix -> do
          waiting <- atomicModifyIORef' locating (False,)
          when waiting $ do
            stopLocationUpdates (userLocationState u)
            fire (ClientEvent (Client.Stage chat (StagedPlace (ldLatitude fix) (ldLongitude fix)))) >> redraw'
        void . forkNamed "htox location timeout" $ do
          threadDelay 30000000
          waiting <- atomicModifyIORef' locating (False,)
          when waiting $ do
            stopLocationUpdates (userLocationState u)
            fire (Notify (Problem "Couldn't find your location")) >> redraw'
      attaching = readMVar model >>= \current -> forM_ (openChat current) $ \chat ->
        let conference = case chat of
              Client.GroupChat gid -> maybe False ((/= NgcGroup) . groupKind) (Map.lookup gid (clientGroups (modelClient current)))
              _                    -> False
            files =
              [ ("Gallery", pickFiles (purpose (ForPicture chat)) "image/*")
              , ("Camera", filming (fire (Notify (Problem "Camera permission denied"))) (capturePicture (purpose (ForPicture chat))))
              , ("File", pickFiles (purpose (ForFile chat)) "*/*") ]
        -- We can't share files in a conference. A location is text.
        in choosing "Attach" $ concat [files | not conference] ++ [("Location", shareLocation chat)]
  -- Calls need the microphone. Video calls also need the camera.
  let allowing camera next = permitted PermissionMicrophone (fire (Notify (Problem "Microphone permission is required for calls"))) $
        if camera
          then filming (next False >> fire (Notify (Problem "Camera permission denied, continuing without video"))) (next True)
          else next False
  handlers <- runActionM actions $ do
    back' <- createAction backing
    send <- createAction (getCurrentTime >>= fire . Send)
    openDrawer <- createAction (fire OpenDrawer)
    openProfile <- createAction (fire (Open ProfileScreen))
    openAdd <- createAction (fire (Open AddScreen))
    openChats <- createAction (fire (Open Contacts))
    openCalls <- createAction . background "htox calls" $ do
      Store.calls (Store.profileStore database shownId) callsShown >>= fire . CallsLoaded
      fire (Open CallsScreen)
      redraw'
    allowFullScreen' <- createAction allowFullScreen
    allowNotifications' <- createAction allowNotifications
    applyProfile <- createAction (fire ApplyProfile)
    addFriend <- createAction (fire AddFriend)
    copyToxId <- createAction $
      readMVar model >>= copyToClipboard . profileToxId . clientProfile . modelClient
    attach <- createAction attaching
    openSettings <- createAction (fire (Open SettingsScreen))
    openNewProfile <- createAction (fire (Open NewProfileScreen))
    newProfile <- createAction (switching "new" (Store.newProfile database Nothing (clientProfile initialClient)))
    deleteProfile <- createAction . background "htox delete" $ do
      client <- modelClient <$> readMVar model
      -- Without this, the home keeps sending pushes that we can't decrypt.
      endpoint <- (>>= Store.registrationEndpoint) <$> Store.registration (Store.profileStore database shownId)
      let telling = isJust endpoint && maybe False Linked.inSession (clientLinked client)
      withUser $ \u -> userOnUi u $ showDialog (userDialogState u) DialogConfig
        { dcTitle = "Delete " <> profileNickname (clientProfile client) <> "?"
        , dcMessage = "This deletes its keys and chats from this device. Back it up first if you want to keep it."
            <> if isJust endpoint && not telling
                 then " Your home can't be reached at the moment. Remove this device there, or it will keep sending notifications."
                 else ""
        , dcButton1 = "Delete"
        , dcButton2 = Just "Cancel"
        , dcButton3 = Nothing
        } $ \case
          DialogButton1 -> background "htox delete" $ do
            fire Leave
            when telling $ do
              fire (ClientEvent (Client.SetPushEndpoint Nothing))
              -- Tox sends this while we wait.
              threadDelay 2000000
            goOffline hub shownId
            withMVar (hubRegistering hub) $ \_ -> unregister (Store.profileStore database shownId) client
            Store.deleteProfile database shownId
            describe hub
            forM_ (hubPhone hub) (`writeChan` (cleaning hub >> counting hub))
            -- The database picks another profile to show.
            switch
          _ -> pure ()
    importProfile <- createAction (pickFiles (purpose ForProfile) "*/*")
    openBackup <- createAction (fire (Open BackupScreen))
    openDebug <- createAction (fire (Open DebugScreen))
    restoreBackup <- createAction (pickFiles (purpose ForBackup) "*/*")
    backUp <- createAction . once backingUp "htox backup" $ do
      chosen <- Set.toList . modelBackup <$> readMVar model
      today <- utctDay <$> getCurrentTime
      exporting "back up profiles" "backup.sqlite" ("htox-" <> Text.pack (show today) <> ".backup") "application/octet-stream" (Store.backUp database chosen)
    -- Try these sizes until the PNG is small enough for Tox clients.
    pickAvatar <- createAction (pickPicture [256, 192, 128, 96, 64] Avatars.maxSize)
    removeAvatar <- createAction (fire (ClientEvent Client.RemoveAvatar))
    -- Export the last 30 minutes of debug samples to a user-chosen file.
    exportDebug <- createAction $ do
      now <- getCurrentTime
      (rows, _) <- debugSample =<< readMVar (hubSessions hub)
      heap <- Debug.heapByType (dir </> "heap.hp")
      exporting "export debug data" "debug.tsv" ("htox-debug-" <> Text.pack (formatTime defaultTimeLocale "%Y%m%d-%H%M%S" now) <> ".tsv") "text/tab-separated-values" $ \path ->
        Text.writeFile path =<< Debug.export dir now (rows ++ heap)
    exportProfile <- createAction $ do
      current <- readMVar model
      me <- Network.identityOf network
      forM_ (exportSave me (modelClient current)) $ \save ->
        exporting "export the profile" "export.tox" (profileNickname (clientProfile (modelClient current)) <> ".tox") "application/octet-stream" $ \path ->
          private path >> BS.writeFile path save
    let setAway = createAction . fire . ClientEvent . Client.SetAway
    goOnline <- setAway Tox.Online
    goAway <- setAway Tox.Away
    goBusy <- setAway Tox.Busy
    chooseAutoAccept <- createAction $ withUser $ \u ->
      showBottomSheet (userBottomSheetState u) (BottomSheetConfig "Auto-accept files" (map fst autoAccepts)) $ \case
        BottomSheetItemSelected n | (_, size) : _ <- drop (fromIntegral n) autoAccepts -> fire (ClientEvent (Client.SetAutoAccept size))
        _ -> pure ()
    chooseToxcore <- createAction $ withUser $ \u ->
      showBottomSheet (userBottomSheetState u) (BottomSheetConfig "Tox library" (map toxcoreName toxcores)) $ \case
        BottomSheetItemSelected n | toxcore : _ <- drop (fromIntegral n) toxcores ->
          readMVar model >>= fire . ClientEvent . Client.SetDevice . (\d -> d { settingToxcore = toxcore }) . clientDevice . modelClient
        _ -> pure ()
    let toggling f = createAction (readMVar model >>= fire . ClientEvent . Client.SetDevice . f . clientDevice . modelClient)
    toggleUdp <- toggling (\d -> d { settingUdp = not (settingUdp d) })
    toggleIpv6 <- toggling (\d -> d { settingIpv6 = not (settingIpv6 d) })
    toggleLan <- toggling (\d -> d { settingLan = not (settingLan d) })
    togglePreviews <- toggling (\d -> d { settingPreviews = not (settingPreviews d) })
    chooseWhileClosed <- createAction $ withUser $ \u -> do
      apps <- pushDistributors
      writeIORef pushApps apps
      ways <- waysWhileClosed <$> getDeviceInfo <*> pure apps <*> (modelClient <$> readMVar model)
      let choices = WhileClosed.choices ways
      showBottomSheet (userBottomSheetState u) (BottomSheetConfig "While hTox is closed" (map (WhileClosed.label ways) choices)) $ \case
        BottomSheetItemSelected n | choice : _ <- drop (fromIntegral n) choices ->
          readMVar model >>= fire . ClientEvent . Client.SetDevice . (\d -> d { settingWhileClosed = choice }) . clientDevice . modelClient
        _ -> pure ()
    toggleTyping <- createAction $
      readMVar model >>= fire . ClientEvent . Client.SetTypingIndicators . not . settingTyping . clientAccount . modelClient
    openProxy <- createAction (fire (Open ProxyScreen))
    nodes <- createOnChange (fire . NodesEdited)
    applyNodes <- createAction (fire ApplyNodes)
    textSizeActions <- Map.fromList <$> traverse (\size -> (,) size <$> toggling (\d -> d { settingTextSize = size })) textSizes
    proxyKinds <- (,,,)
      <$> createAction (fire (ProxyKindChosen Nothing))
      <*> createAction (fire (ProxyKindChosen (Just Tox.Socks5Proxy)))
      <*> createAction (fire (ProxyKindChosen (Just Tox.HttpProxy)))
      <*> createAction (fire (ProxyKindChosen (Just Tox.GatewayProxy)))
    proxyHost <- createOnChange (fire . ProxyHostChanged)
    proxyPort <- createOnChange (fire . ProxyPortChanged)
    applyProxy <- createAction (fire ApplyProxy)
    draft <- createOnChange (\text -> getCurrentTime >>= fire . DraftChanged text)
    friendName <- createOnChange (fire . FriendNameEdited)
    applyFriendName <- createAction (fire ApplyFriendName)
    nickname <- createOnChange (fire . NicknameChanged)
    deviceName <- createOnChange (fire . DeviceNameChanged)
    status <- createOnChange (fire . StatusChanged)
    address <- createOnChange (fire . AddressChanged)
    request <- createOnChange (fire . RequestChanged)
    let twice f = (,) <$> createAction (f False) <*> createAction (f True)
    calls <- twice $ \camera -> allowing camera (\allowed -> getCurrentTime >>= \now -> fire (StartCall now allowed))
    answers <- twice $ \camera -> allowing camera (\allowed -> getCurrentTime >>= \now -> fire (ClientEvent (Client.AnswerCall now allowed)))
    hangUp <- createAction (getCurrentTime >>= fire . ClientEvent . Client.HangUp)
    mute <- createAction (fire (ClientEvent Client.ToggleMute))
    camera' <- createAction $ do
      on <- maybe False callCamera . clientCall . modelClient <$> readMVar model
      (if on then id else filming (fire (Notify (Problem "Camera permission denied")))) (fire (ClientEvent Client.ToggleCamera))
    -- Ask the platform to switch audio routes, once it has started the audio. It
    -- reports the new route back via 'RoutesChanged', so we don't update the model
    -- here.
    let switchTo = writeChan (mediaWork (hubMedia hub)) . setCallRoute . toCallRoute
    route <- createAction $ readMVar model >>= (\c -> case callRoutes c of
      routes | length routes <= 2 -> switchTo (if callRoute c == Speaker then Earpiece else Speaker)
             | otherwise -> withUser $ \u ->
                 showBottomSheet (userBottomSheetState u) (BottomSheetConfig "Audio" (map routeName routes)) $ \case
                   BottomSheetItemSelected n | r : _ <- drop (fromIntegral n) routes -> switchTo r
                   _ -> pure ()) . modelPhoneCall
    flipCamera <- createAction (fire FlipCamera)
    showCall <- createAction (fire ShowCall)
    returnToCall <- createAction $ readIORef (hubCall hub) >>= mapM_ (\(pid, _) -> do
      sessions <- readMVar (hubSessions hub)
      forM_ (Map.lookup pid sessions) (`sessionFire` ShowCall)
      switching "for its call" (pure pid))
    -- Load older history when at the top, one local page read at a time.
    scrolled <- createOnScroll $ \position -> do
      fire (ScrolledAway (position `elem` [ListStart, ListMiddle]))
      when (position `elem` [ListStart, ListBoth]) $ readMVar model >>= \current ->
        forM_ (pageBefore current) $ \(chat, oldest) -> pagingIn hub chat (shownIn current chat)
          >> if isJust (clientLinked (modelClient current))
          then fire (ClientEvent (Client.WantEarlier chat))
          else once paging "htox page" $
            Store.older (Store.profileStore database shownId) chat oldest >>= fire . ClientEvent >> redraw'
    jump <- createAction (fire JumpToEnd)
    unselect <- createAction (fire Unselect)
    let selected f = readMVar model >>= \current ->
          forM_ (openChat current) $ \chat -> f current chat (Set.toList (modelSelected current))
    copySelected <- createAction $ selected $ \current chat is ->
      copyToClipboard (copiedText (modelClient current) chat is) >> fire Unselect
    forwardSelected <- createAction $ selected $ \current chat is ->
      fire (Open (Forward chat (Client.forwarding (modelClient current) chat is)))
    cancelReply <- createAction (fire CancelReply)
    password <- createOnChange (fire . PasswordChanged)
    topic <- createOnChange (fire . TopicEdited)
    applyTopic <- createAction (fire ApplyTopic)
    showEveryone <- createAction (fire ShowEveryone)
    foundings <- Map.fromList <$> traverse (\f -> (,) f <$> createAction (fire (FoundingChosen f))) [minBound .. maxBound]
    groupName' <- createOnChange (fire . GroupNameEdited)
    found <- createAction (fire Found)
    chatId <- createOnChange (fire . ChatIdEdited)
    joinPublic <- createAction (fire JoinPublic)
    endPrivate <- createAction (fire (PrivatelyTo Nothing))
    peerLimit <- createOnChange (fire . PeerLimitEdited)
    groupPassword <- createOnChange (fire . GroupPasswordEdited)
    applyGroupSettings <- createAction (fire ApplyGroupSettings)
    openLink <- createAction (fire (Open LinkScreen))
    -- Generate a new pairing code and expire it after 'Home.pairingTime'.
    pairDevice <- createAction $ do
      code <- Text.decodeUtf8 . Base16.encode <$> randomByteString 16
      now <- getCurrentTime
      own <- modelDevice <$> readMVar model
      fire (ClientEvent (Client.Pair code own now))
      void . forkNamed "htox pairing code" $ do
        threadDelay (floor (Home.pairingTime * 1000000))
        fire (ClientEvent (Client.Unpair code)) >> redraw'
    copyPairing <- createAction (readMVar model >>= mapM_ copyToClipboard . pairingLink)
    linkEdited <- createOnChange (fire . LinkEdited)
    -- Key derivation can be slow, so run it off the UI thread.
    unlock <- createAction $ readMVar model >>= \current -> readIORef locked >>= mapM_ (\bytes ->
      void . forkNamed "htox profile unlocking" $
        opening bytes =<< evaluate (importSave =<< unlockSave (modelPassword current) bytes))
    -- Create a new profile for the linked account and switch to it right away.
    link <- createAction $ readMVar model >>= \current ->
      case (linkError (modelLink current), Pairing.parseLink (modelLink current)) of
        (Nothing, Just pairing) -> do
          now <- getCurrentTime
          switching "new linked" (Store.newLinkedProfile database (Pairing.linkAddress pairing) (Pairing.requestMessage pairing) now)
        (why, _) -> fire (Notify (Problem (fromMaybe "Not a valid pairing link" why)))
    pure $ \perContact perMessage perEntry perProfile perGroup perInvite perInviting perMember perStaged perGroupFile perDevice -> Handlers
      { hBack = back'
      , hSend = send
      , hOpenDrawer = openDrawer
      , hOpenProfile = openProfile
      , hOpenAdd = openAdd
      , hOpenChats = openChats
      , hOpenCalls = openCalls
      , hCallBack = caCallBack . perContact
      , hAllowFullScreen = allowFullScreen'
      , hAllowNotifications = allowNotifications'
      , hApplyProfile = applyProfile
      , hAddFriend = addFriend
      , hCopyToxId = copyToxId
      , hAttach = attach
      , hTapMessage = \cid i -> let (tap, _, _, _, _, _) = perMessage (cid, i) in tap
      , hHoldMessage = \cid i -> let (_, hold, _, _, _, _) = perMessage (cid, i) in hold
      , hTapEntry = \gid i -> let (tap, _, _, _) = perEntry (gid, i) in tap
      , hHoldEntry = \gid i -> let (_, hold, _, _) = perEntry (gid, i) in hold
      , hReplyEntry = \gid i -> let (_, _, reply, _) = perEntry (gid, i) in reply
      , hFindEntryQuote = \gid i -> let (_, _, _, quote) = perEntry (gid, i) in quote
      , hCancelFile = \cid i -> let (_, _, cancel, _, _, _) = perMessage (cid, i) in cancel
      , hSendAgain = \cid i -> let (_, _, _, again, _, _) = perMessage (cid, i) in again
      , hReply = \cid i -> let (_, _, _, _, reply, _) = perMessage (cid, i) in reply
      , hFindQuote = \cid i -> let (_, _, _, _, _, quote) = perMessage (cid, i) in quote
      , hUnselect = unselect
      , hCopySelected = copySelected
      , hForwardSelected = forwardSelected
      , hCancelReply = cancelReply
      , hUnstage = curry perStaged
      , hOpenSettings = openSettings
      , hOpenNewProfile = openNewProfile
      , hSwitchProfile = fst . perProfile
      , hDeleteProfile = deleteProfile
      , hNewProfile = newProfile
      , hImportProfile = importProfile
      , hOpenBackup = openBackup
      , hOpenDebug = openDebug
      , hExportDebug = exportDebug
      , hBackUp = backUp
      , hToggleBackup = snd . perProfile
      , hRestore = restoreBackup
      , hPickAvatar = pickAvatar
      , hRemoveAvatar = removeAvatar
      , hExport = exportProfile
      , hAutoAccept = chooseAutoAccept
      , hSetAway = \case
          Tox.Online -> goOnline
          Tox.Away   -> goAway
          Tox.Busy   -> goBusy
      , hToggleUdp = toggleUdp
      , hToggleIpv6 = toggleIpv6
      , hToggleLan = toggleLan
      , hChooseWhileClosed = chooseWhileClosed
      , hToggleTyping = toggleTyping
      , hTogglePreviews = togglePreviews
      , hOpenProxy = openProxy
      , hChooseToxcore = chooseToxcore
      , hNodes = nodes
      , hApplyNodes = applyNodes
      , hTextSize = (textSizeActions Map.!)
      , hProxyKind = \case
          Nothing               -> let (none, _, _, _) = proxyKinds in none
          Just Tox.Socks5Proxy  -> let (_, socks, _, _) = proxyKinds in socks
          Just Tox.HttpProxy    -> let (_, _, http, _) = proxyKinds in http
          Just Tox.GatewayProxy -> let (_, _, _, gateway) = proxyKinds in gateway
      , hProxyHost = proxyHost
      , hProxyPort = proxyPort
      , hApplyProxy = applyProxy
      , hForwardTo = caForwardTo . perContact
      , hOpenChat = caOpen . perContact
      , hAccept = caAccept . perContact
      , hReject = caReject . perContact
      , hDetails = caDetails . perContact
      , hMuteChat = caMute . perContact
      , hDelete = caDelete . perContact
      , hHoldChat = caHold . perContact
      , hCopyKey = caCopyKey . perContact
      , hPictures = caPictures . perContact
      , hHideAfterZero = caHideZero . perContact
      , hDraft = draft
      , hFriendName = friendName
      , hApplyFriendName = applyFriendName
      , hNickname = nickname
      , hDeviceName = deviceName
      , hStatus = status
      , hAddress = address
      , hRequest = request
      , hCall = \camera -> (if camera then snd else fst) calls
      , hAnswer = \camera -> (if camera then snd else fst) answers
      , hHangUp = hangUp
      , hMute = mute
      , hCamera = camera'
      , hRoute = route
      , hFlipCamera = flipCamera
      , hHideCall = back'
      , hShowCall = showCall
      , hReturnToCall = returnToCall
      , hScrolled = scrolled
      , hJump = jump
      , hOpenGroup = gaOpen . perGroup
      , hGroupDetails = gaDetails . perGroup
      , hMuteGroup = gaMute . perGroup
      , hLeaveGroup = gaLeave . perGroup
      , hDeleteGroup = gaDelete . perGroup
      , hJoinAgain = gaJoinAgain . perGroup
      , hHoldGroup = gaHold . perGroup
      , hCopyChatId = gaCopyId . perGroup
      , hOpenInvite = \cid gid -> iaOpen (perInvite (cid, gid))
      , hJoin = \cid gid -> iaJoin (perInvite (cid, gid))
      , hDecline = \cid gid -> iaDecline (perInvite (cid, gid))
      , hPassword = password
      , hToggleMentions = gaMentions . perGroup
      , hTopic = topic
      , hApplyTopic = applyTopic
      , hShowEveryone = showEveryone
      , hFounding = (foundings Map.!)
      , hGroupName = groupName'
      , hFound = found
      , hChatId = chatId
      , hJoinPublic = joinPublic
      , hInviteFriends = gaInvite . perGroup
      , hInviteFriend = curry perInviting
      , hMember = curry perMember
      , hGroupFile = \gid fid -> perGroupFile (gid, fid, False)
      , hPauseGroupFile = \gid fid -> perGroupFile (gid, fid, True)
      , hEndPrivate = endPrivate
      , hPrivacy = gaPrivacy . perGroup
      , hTopicLock = gaTopicLock . perGroup
      , hGroupPictures = gaPictures . perGroup
      , hVoice = gaVoice . perGroup
      , hRelayBot = gaRelayBot . perGroup
      , hStopRelay = gaStopRelay . perGroup
      , hPeerLimit = peerLimit
      , hGroupPassword = groupPassword
      , hApplyGroupSettings = applyGroupSettings
      , hOpenLink = openLink
      , hLinkEdited = linkEdited
      , hLink = link
      , hUnlock = unlock
      , hPairDevice = pairDevice
      , hCopyPairing = copyPairing
      , hRemoveDevice = perDevice
      }
  let muting cid = do
        now <- getCurrentTime
        contact <- Map.lookup cid . clientContacts . modelClient <$> readMVar model
        case contact of
          Just c | muted now c -> fire (ClientEvent (Client.UnmuteChat cid))
          Just _ -> readIORef user >>= mapM_ (\u ->
            showBottomSheet (userBottomSheetState u) (BottomSheetConfig "Mute notifications" (map fst muteChoices)) $ \case
              BottomSheetItemSelected n | (_, for) : _ <- drop (fromIntegral n) muteChoices -> do
                from <- getCurrentTime
                fire (ClientEvent (Client.MuteChat cid ((`addUTCTime` from) <$> for)))
              _ -> pure ())
          Nothing -> pure ()
      deleting cid = do
        contact <- Map.lookup cid . clientContacts . modelClient <$> readMVar model
        forM_ contact $ \c -> readIORef user >>= mapM_ (\u ->
          showDialog (userDialogState u) DialogConfig
            { dcTitle = "Remove " <> contactLabel cid c <> "?"
            , dcMessage = "You can keep the chat history. It will reappear if you add them again."
            , dcButton1 = "Keep chat"
            , dcButton2 = Just "Delete chat"
            , dcButton3 = Just "Cancel"
            } $ \case
              DialogButton1 -> fire (ClientEvent (Client.DeleteContact cid True))
              DialogButton2 -> fire (ClientEvent (Client.DeleteContact cid False))
              _ -> pure ())
      -- Apply a change to the current group settings.
      changing gid f = do
        wanted <- (groupSettings <=< Map.lookup gid) . clientGroups . modelClient <$> readMVar model
        forM_ wanted $ \current -> fire (ClientEvent (Client.ChangeSettings gid (f current)))
      mutingGroup gid = do
        now <- getCurrentTime
        g <- Map.lookup gid . clientGroups . modelClient <$> readMVar model
        case g of
          Just g' | groupMuted now g' -> fire (ClientEvent (Client.UnmuteGroup gid))
          Just _ -> withUser $ \u ->
            showBottomSheet (userBottomSheetState u) (BottomSheetConfig "Mute notifications" (map fst muteChoices)) $ \case
              BottomSheetItemSelected n | (_, for) : _ <- drop (fromIntegral n) muteChoices -> do
                from <- getCurrentTime
                fire (ClientEvent (Client.MuteGroup gid ((`addUTCTime` from) <$> for)))
              _ -> pure ()
          Nothing -> pure ()
      -- Shared by friend and group chats.
      choosingPictures sendIn = withUser $ \u ->
        let ways = ("Original format", Nothing) : [ ("As " <> formatName f, Just (formatKey f)) | f <- pictureFormats ]
        in showBottomSheet (userBottomSheetState u) (BottomSheetConfig "Send pictures" (map fst ways)) $ \case
             BottomSheetItemSelected n | (_, way) : _ <- drop (fromIntegral n) ways -> fire (ClientEvent (sendIn way))
             _ -> pure ()
      leavingGroup gid = do
        g <- Map.lookup gid . clientGroups . modelClient <$> readMVar model
        let public = (Tox.groupPrivate <$> (groupSettings =<< g)) == Just False
        asking ("Leave " <> maybe "group" (kindName . groupKind) g <> "?")
          ("The chat history will be kept. To rejoin, you'll need " <> (if public then "the chat ID or " else "") <> "a new invite.")
          "Leave" (ClientEvent (Client.LeaveGroup gid))
      deletingGroup gid = asking "Delete chat?" "This will delete all messages, and you'll leave the group if you're still in it."
        "Delete" (ClientEvent (Client.DeleteGroup gid))
      asking title message yes event = withUser $ \u ->
        showDialog (userDialogState u) DialogConfig
          { dcTitle = title, dcMessage = message, dcButton1 = yes, dcButton2 = Just "Cancel", dcButton3 = Nothing } $ \case
            DialogButton1 -> fire event
            _ -> pure ()
  perGroup <- runActionM actions . createPerKey $ \gid@(GroupId chat) -> GroupActions
    <$> createAction (fire (Open (GroupChat gid)))
    <*> createAction (fire (Open (GroupDetails gid)))
    <*> createAction (mutingGroup gid)
    <*> createAction (leavingGroup gid)
    <*> createAction (deletingGroup gid)
    <*> createAction (fire (JoinAgain gid))
    <*> createAction (copyToClipboard chat)
    <*> createAction (fire (ClientEvent (Client.ToggleMentions gid)))
    <*> createAction (fire (Open (InviteFriendsScreen gid)))
    <*> createAction (changing gid (\s -> s { Tox.groupPrivate = not (Tox.groupPrivate s) }))
    <*> createAction (changing gid (\s -> s { Tox.groupTopicLock = not (Tox.groupTopicLock s) }))
    <*> createAction (withUser $ \u ->
          showBottomSheet (userBottomSheetState u) (BottomSheetConfig "Who can speak" (map fst voices)) $ \case
            BottomSheetItemSelected n | (_, v) : _ <- drop (fromIntegral n) voices ->
              changing gid (\s -> s { Tox.groupVoice = v })
            _ -> pure ())
    <*> createAction (do
          current <- readMVar model
          forM_ (Map.lookup gid (clientGroups (modelClient current))) $ \g -> withUser $ \u -> do
            let senders = relayCounts g
                choice (m, relays, total) =
                  memberLabel m <> ": " <> Text.pack (show relays) <> " of " <> Text.pack (show total) <> " messages relayed"
            showBottomSheet (userBottomSheetState u) (BottomSheetConfig "Choose relay bot" (map choice senders)) $ \case
              BottomSheetItemSelected n | (m, _, _) : _ <- drop (fromIntegral n) senders ->
                fire (ClientEvent (Client.ChooseRelayBot gid (Just (memberKey m))))
              _ -> pure ())
    <*> createAction (fire (ClientEvent (Client.ChooseRelayBot gid Nothing)))
    <*> createAction (choosingPictures (Client.SendGroupPictures gid))
    <*> createAction (do
          now <- getCurrentTime
          g <- Map.lookup gid . clientGroups . modelClient <$> readMVar model
          forM_ g $ \g' -> choosing (groupLabel g') $
            (if groupMuted now g' then "Unmute notifications" else "Mute notifications", mutingGroup gid)
            : [ ("Leave " <> kindName (groupKind g'), leavingGroup gid) | groupKept g' ]
            ++ [("Delete chat", deletingGroup gid)])
  -- Remove button action for each staged item, keyed by chat and index.
  perStaged <- runActionM actions . createPerKey $ \(chat, k) -> createAction (fire (ClientEvent (Client.Unstage chat k)))
  -- Download and pause actions for each file shared in a group.
  perGroupFile <- runActionM actions . createPerKey $ \(gid, fid, pausing) ->
    createAction (fire (ClientEvent ((if pausing then Client.PauseGroupFile else Client.DownloadGroupFile) gid fid)))
  -- Menu action per group member (the choices are computed when opened).
  perMember <- runActionM actions . createPerKey $ \(gid, n) -> createAction $ do
    g <- Map.lookup gid . clientGroups . modelClient <$> readMVar model
    forM_ g $ \g' ->
      let theirs = Map.findWithDefault Tox.User n (groupRoles g')
          choices =
            [ ("Message privately", fire (PrivatelyTo (Just n)) >> fire (Open (GroupChat gid))) | groupSelfRole g' /= Just Tox.Observer ]
            ++ [ (memberActionName permission, fire (ClientEvent (Client.Moderate gid n permission)))
               | groupKind g' == NgcGroup, permission <- memberActions (groupSelfRole g') theirs ]
      in unless (null choices) $ choosing (maybe "Member" memberLabel (Map.lookup n (groupMembers g'))) choices
  perInviting <- runActionM actions . createPerKey $ \(gid, cid) -> createAction (fire (ClientEvent (Client.InviteFriend gid cid)))
  perInvite <- runActionM actions . createPerKey $ \(cid, gid) -> InviteActions
    <$> createAction (fire (Open (InviteScreen cid gid)))
    <*> createAction (fire (AnswerInvite cid gid True))
    <*> createAction (fire (AnswerInvite cid gid False))
  perContact <- runActionM actions . createPerKey $ \cid -> ContactActions
    <$> createAction (fire (Open (Chat cid)))
    <*> createAction (fire (ClientEvent (Client.AcceptRequest cid)))
    <*> createAction (fire (ClientEvent (Client.RejectRequest cid)))
    <*> createAction (fire (Open (Details cid)))
    <*> createAction (muting cid)
    <*> createAction (deleting cid)
    <*> createAction (copyToClipboard (let ContactId key = cid in key))
    <*> createAction (getCurrentTime >>= fire . ForwardTo cid)
    -- Open the chat first, because 'StartCall' calls the open chat.
    <*> createAction (allowing False (\allowed -> do
          fire (Open (Chat cid))
          getCurrentTime >>= \now -> fire (StartCall now allowed)))
    <*> createAction (choosingPictures (Client.SendPictures cid))
    <*> createAction (fire (ClientEvent (Client.ToggleHideAfterZero cid)))
    <*> createAction (do
          now <- getCurrentTime
          contact <- Map.lookup cid . clientContacts . modelClient <$> readMVar model
          forM_ contact $ \c -> choosing (contactLabel cid c)
            [ (if muted now c then "Unmute notifications" else "Mute notifications", muting cid)
            , ("Remove friend", deleting cid) ])
  -- Actions per message, created once shown. Tapping toggles selection while
  -- in selection mode, and otherwise opens a place or link or opens/downloads a
  -- file. Long-pressing opens the message menu.
  perMessage <- runActionM actions . createPerKey $ \(cid, i) ->
    let message current = do
          contact <- Map.lookup cid (clientContacts (modelClient current))
          m <- find ((== i) . messageId) (contactMessages contact)
          pure (shownMessage contact m, m)
        chat = Client.FriendChat cid
    in (,,,,,)
      <$> createAction (do
        current <- readMVar model
        if not (Set.null (modelSelected current)) then fire (Select i)
        else forM_ (message current) $ \(text, m) -> case messageFile m of
          Nothing -> following text
          Just file -> case attachmentState file of
            Complete                      -> openFile (attachmentPath file) text
            Waiting | not (messageMine m) -> fire (ClientEvent (Client.Download cid i))
            _                             -> pure ())
      <*> createAction (do
        current <- readMVar model
        forM_ (message current) $ \(text, m) ->
          let call = isJust (messageCall m)
          in choosing "Message" $
            [ ("Open " <> written, openUri uri)
            | not call, isNothing (messageFile m), (written, uri) <- take 3 (findLinks text) ]
            ++ [("Reply", fire (Reply i)) | not call]
            ++ [("Forward", fire (Open (Forward chat (Client.forwarding (modelClient current) chat [i])))) | forwardable m]
            ++ [("Copy", copyToClipboard (copiedText (modelClient current) chat [i])) | not call]
            ++ [("Select", fire (Select i)), ("Info", fire (Open (MessageInfo chat i)))])
      <*> createAction (fire (ClientEvent (Client.Cancel cid i)))
      <*> createAction (fire (ClientEvent (Client.SendAgain cid i)))
      <*> createAction (fire (Reply i))
      <*> createAction (fire (FindQuote i))
  -- Per-entry actions for messages in a group chat.
  perEntry <- runActionM actions . createPerKey $ \(gid, i) ->
    let chat = Client.GroupChat gid
        entry current = find ((== i) . entryId) . groupEntries =<< Map.lookup gid (clientGroups (modelClient current))
    in (,,,)
      <$> createAction (do
        current <- readMVar model
        if not (Set.null (modelSelected current)) then fire (Select i)
        else mapM_ following (entryText =<< entry current))
      <*> createAction (do
        current <- readMVar model
        forM_ (entry current) $ \e -> forM_ (entryText e) $ \text ->
          -- Replies are public, so don't offer Reply on private group
          -- messages.
          let public = case entryWhat e of
                Said {} -> True
                _       -> False
              speaks = maybe False groupMaySpeak (Map.lookup gid (clientGroups (modelClient current)))
          in choosing "Message" $
            [ ("Open " <> written, openUri uri) | (written, uri) <- take 3 (findLinks text) ]
            ++ [ ("Reply", fire (Reply i)) | public, speaks ]
            ++ [ ("Forward", fire (Open (Forward chat (Client.forwarding (modelClient current) chat [i]))))
               , ("Copy", copyToClipboard (copiedText (modelClient current) chat [i]))
               , ("Select", fire (Select i)), ("Info", fire (Open (MessageInfo chat i))) ])
      <*> createAction (fire (Reply i))
      <*> createAction (fire (FindQuote i))
  device <- getDeviceInfo
  -- Get the identicons for these keys at the maximum display size.
  let identiconsOf shown = atomicModifyIORef' (hubIdenticons hub) $ \known ->
        let known' = Map.union known (LazyMap.fromList [(key, drawn key) | key <- shown]) in (known', known')
      drawn = identiconPng (ceiling (pixels (diScreenDensity device) 48)) . identicon . unhex
  -- Cache image dimensions, because we only read completed pictures.
  pictureSizes <- newIORef Map.empty
  let sizeOf path = readIORef pictureSizes >>= \known -> case Map.lookup path known of
        Just size -> pure size
        Nothing -> do
          size <- if
            | isQoi path -> either (const Nothing) qoiSize <$> try @IOException (withFile path ReadMode (`BS.hGet` 14))
            | isPicture path -> imageSize path
            | otherwise -> pure Nothing
          modifyIORef' pictureSizes (Map.insert path size)
          pure size
  -- Decoded QOI bitmaps, loaded off the UI thread ('Nothing' while decoding or
  -- if decoding fails). We decode one at a time, because each one can take as
  -- much memory as the largest picture.
  decoded <- newIORef (Map.empty :: Map.Map FilePath (Maybe BS.ByteString))
  decoding <- newMVar ()
  let decodedOf path = do
        known <- readIORef decoded
        unless (Map.member path known) $ do
          modifyIORef' decoded (Map.insert path Nothing)
          void . forkNamed "htox picture decoding" . withMVar decoding $ \() -> do
            bitmap <- try @IOException (BS.readFile path)
            let shown = either (const Nothing) (either (const Nothing) Just . qoiPng (diScreenWidth device)) bitmap
            forM_ shown $ \b -> do
              -- Force decoding here instead of when rendering the view.
              b' <- evaluate b
              atomicModifyIORef' decoded ((, ()) . Map.insert path (Just b')) >> join (readIORef redraw)
        pure (join (Map.lookup path known))
  -- Actions to remove a linked device (asks for confirmation first).
  perDevice <- runActionM actions . createPerKey $ \cid -> createAction $ withUser $ \u ->
    showDialog (userDialogState u) DialogConfig
      { dcTitle = "Remove this device?"
      , dcMessage = "It will stop receiving this profile's chats. Link it again to restore access."
      , dcButton1 = "Remove"
      , dcButton2 = Just "Cancel"
      , dcButton3 = Nothing
      } $ \case
        DialogButton1 -> fire (ClientEvent (Client.RemoveDevice cid))
        _ -> pure ()
  -- Per-profile actions for switching and toggling backup.
  perProfile <- runActionM actions . createPerKey $ \pid -> (,)
    <$> createAction (switching "chosen in the drawer" (pure pid))
    <*> createAction (fire (ToggleBackup pid))
  shrinking <- newMVar ()
  let discard path = void (try @IOException (removeFile path >> removeDirectory (takeDirectory path)))
      taken path = do
        bytes <- BS.readFile path
        discard path
        taking bytes
      -- Restore any missing profiles from a backup and bring them online.
      restored path = background "htox restore" $ do
        result <- try @SomeException (Store.restore database path)
        discard path
        case result of
          Left err -> do
            platformLog ("Restore failed: " <> Text.pack (displayException err))
            fire (Notify (Problem (case fromException err of
              Just (Store.Newer _) -> "That backup is from a newer version of hTox"
              Nothing              -> "Not a valid hTox backup"))) >> redraw'
          Right [] -> fire (Notify (Problem "Those profiles already exist")) >> redraw'
          Right pids -> do
            forM_ pids $ \pid -> try @SomeException (sessionFor hub pid) >>= \case
              Left err -> platformLog ("Failed to start profile: " <> Text.pack (displayException err))
              Right _ -> pure ()
            Store.profiles database >>= fire . ProfilesChanged
            fire (Notify (News (if length pids == 1 then "Restored a profile" else "Restored " <> Text.pack (show (length pids)) <> " profiles")))
            redraw'
      -- Attach a picked file. By now, the user may have opened another chat.
      attached chat shrinkable picked = do
        -- Move into app storage, since Android may clear the cache.
        now <- getCurrentTime
        let path = sent </> Files.fitted (show (toMillis now) <> "-") (takeFileName (pickedPath picked))
        renameFile (pickedPath picked) path
        -- Remove the temporary directory if it's now empty.
        void (try @IOException (removeDirectory (takeDirectory (pickedPath picked))))
        fileId <- randomByteString 32
        client <- modelClient <$> readMVar model
        let attach p name size = fire (ClientEvent (Client.Stage chat (StagedFile p name size fileId))) >> redraw'
            original = attach path (pickedName picked) (fromInteger (pickedSize picked))
            out = dropExtension path <> ".tmp"
            instead extension = do
              let converted = dropExtension path <> extension
              renameFile out converted
              -- If the extension is the same, this already replaced the original.
              when (converted /= path) (removeFile path)
              size <- withFile converted ReadMode hFileSize
              attach converted (Text.pack (dropExtension (Text.unpack (pickedName picked)) <> extension)) (fromInteger size)
            way = pictureFormat =<< case chat of
              Client.FriendChat cid -> contactPictures =<< Map.lookup cid (clientContacts client)
              Client.GroupChat gid  -> groupPictures =<< Map.lookup gid (clientGroups client)
            convert
              | map toLower (takeExtension path) == ".gif" = original
              | Just f <- way = do
                  encoded <- (>>= \(w, h, rgba) -> formatEncode f w h rgba)
                    <$> picturePixels path (min (formatMaxPixels f) (pictureSide * pictureSide))
                  try @IOException (forM encoded (BS.writeFile out)) >>= \case
                    Right (Just ()) -> instead (formatExtension f)
                    _               -> void (try @IOException (removeFile out)) >> original
              | otherwise = shrinkPicture Shrink { shrinkFrom = path, shrinkTo = out, shrinkSide = pictureSide } >>=
                  maybe original (\kind -> instead (if kind == Jpeg then ".jpg" else ".png"))
        -- Shrink or convert off the UI thread. If that fails, we send the original
        -- file instead. A large photo takes 50 MB of memory, so we do this for one
        -- at a time. This also keeps them in order.
        if shrinkable then void . forkNamed "htox picture shrinking" $ withMVar shrinking (const convert) else original
  let forProfile key f = do
        let (whose, key') = profileOf key
            pid = fromMaybe shownId whose
        sessions <- readMVar (hubSessions hub)
        case Map.lookup pid sessions of
          Just s -> f pid s key'
          -- It may still be starting.
          Nothing -> background "htox opening" $ do
            kept <- elem pid . map accountId <$> Store.profiles database
            when kept $ sessionFor hub pid >>= \s -> f pid s key' >> redraw'
      showing why pid = if pid == shownId then join (readIORef redraw) else switching why (pure pid)
      checkNotifications = background "htox notifications" $
        notificationsAllowed >>= fire . NotificationsChecked >> redraw'
  -- Cached QR codes, only regenerated when the encoded text changes.
  ownQr <- newIORef (Text.empty, BS.empty)
  pairingQr <- newIORef (Text.empty, BS.empty)
  let qrOf cache address = atomicModifyIORef' cache $ \known@(shown, picture) ->
        if shown == address then (known, picture)
        else let new = toxIdQr (ceiling (pixels (diScreenDensity device) 200)) address
             in ((address, new), new)
  pure (MobileApp
    { maContext = loggingMobileContext
        { onBack = readMVar model >>= \current ->
            if isJust (back current) then True <$ backing else pure False
        , onLifecycle = \case
            -- Also fires when returning from the full-screen setting.
            Start -> do
              fullScreenAllowed >>= fire . FullScreenChecked >> fire (Shown True)
              checkNotifications
              -- iOS stopped us for a while. Our homes may have given up on us.
              when (isJust (hubPhone hub)) $
                readMVar (hubSessions hub) >>= mapM_ (`sessionFire` ClientEvent Client.Returned)
            -- Also fires after a permission dialog.
            Resume -> checkNotifications
            -- The system may kill hTox without warning from here on.
            -- The writer thread tells the user about errors.
            Stop -> fire (Shown False) >> void (try @SomeException (Store.flush database))
            _ -> pure ()
        , onNotificationOpened = \key -> platformLog ("Notification opened: " <> key) >> case Extension.openedPush key of
           Just (account, graph) -> background "htox opening" $ do
             whose <- find ((== account) . snd) <$> Store.linkedAccounts database
             forM_ whose $ \(pid, _) -> do
               s <- sessionFor hub pid
               opened <- Extension.screenFor graph . modelClient <$> readMVar (sessionModel s)
               mapM_ (sessionFire s . Open) opened
               showing "for a push" pid
           Nothing -> forProfile key (\pid s key' -> case notificationOf key' of
            -- Call notification (opens the call screen).
            Nothing -> showing "for the call's notification" pid
            Just opened -> do
              client <- modelClient <$> readMVar (sessionModel s)
              let known = case opened of
                    Chat cid             -> Map.member cid (clientContacts client)
                    GroupChat gid        -> Map.member gid (clientGroups client)
                    InviteScreen cid gid -> Map.member (cid, gid) (clientInvites client)
                    _                    -> True
              when known $ sessionFire s (Open opened) >> showing "for a notification" pid)
        , onCallButton = \key button -> forProfile key $ \pid s key' -> when (key' == callNotification) $ do
            call <- clientCall . modelClient <$> readMVar (sessionModel s)
            forM_ call $ \c -> case button of
              Answer -> allowing (callPeerVideo c) $ \allowed -> do
                now <- getCurrentTime
                sessionFire s (ClientEvent (Client.AnswerCall now allowed)) >> showing "to answer a call" pid
              Decline -> getCurrentTime >>= sessionFire s . ClientEvent . Client.HangUp
              End -> getCurrentTime >>= sessionFire s . ClientEvent . Client.HangUp
        , onPicturePicked = fire . ClientEvent . Client.SetAvatar
        , onPush = background "htox push" . pushed hub
        , onFilePicked = \picked -> case readMaybe (Text.unpack (pickedFor picked)) of
            Just (ForPicture chat) -> attached chat True picked
            Just (ForFile chat)    -> attached chat False picked
            Just ForProfile        -> taken (pickedPath picked)
            Just ForBackup         -> restored (pickedPath picked)
            Nothing                -> discard (pickedPath picked)
        }
    , maActionState = actions
    , maView = \state -> do
        writeIORef redraw (userRequestRedraw state)
        writeIORef user (Just state)
        Wake.useHttp (hubPusher hub) (userHttpState state)
        current <- readMVar model
        writeIORef (hubDrawn hub) ((\chat -> (chat, shownIn current chat)) <$> openChat current)
        let client = modelClient current
        -- Other online profiles for the drawer. Linked profiles don't have a
        -- display name until account events arrive.
        summaries <- readIORef (hubSummaries hub)
        let others = [ (accountId a, if Text.null (summaryName s) then s { summaryName = accountName a } else s)
                     | a <- modelProfiles current, accountId a /= shownId
                     , let s = Map.findWithDefault (startingSummary a) (accountId a) summaries ]
        identicons <- identiconsOf $
          Text.take 64 (profileToxId (clientProfile client))
            : map (summaryKey . snd) others
            ++ [key | ContactId key <- Map.keys (clientContacts client) ++ Map.keys (clientRequests client)]
            ++ [accountKey a | a <- modelProfiles current, not (Text.null (accountKey a))]
            ++ [chat | GroupId chat <- Map.keys (clientGroups client)]
            ++ [chat | (_, GroupId chat) <- Map.keys (clientInvites client)]
            ++ [ memberKey m | GroupDetails gid <- [modelScreen current]
                             , g <- maybe [] pure (Map.lookup gid (clientGroups client))
                             , m <- Map.elems (groupMembers g), not (Text.null (memberKey m)) ]
        -- Prefer real avatars over identicons.
        let pictures = Map.fromList $
              [ (Text.take 64 (profileToxId (clientProfile client)), png)
              | Just png <- [ownAvatar client] ]
              ++ [ (key, png) | (ContactId key, c) <- Map.toList (clientContacts client)
                              , Just png <- [avatarPng client (contactAvatar c)] ]
              ++ [ (summaryKey summary, png) | (_, summary) <- others, Just png <- [summaryAvatar summary] ]
            keys = Map.union pictures identicons
        -- Only the profile screen shows QR codes.
        let qrFor cache = maybe (pure BS.empty) (qrOf cache) . (<* guard (modelScreen current == ProfileScreen))
        code <- qrFor ownQr (Just (profileToxId (clientProfile client)))
        pairingCode <- qrFor pairingQr (Text.drop (Text.length "tox:") <$> pairingLink current)
        sizes <- traverse sizeOf $ Map.fromList $
          [ (attachmentPath a, attachmentPath a)
          | Chat cid <- [modelScreen current], c <- maybe [] pure (Map.lookup cid (clientContacts client))
          , m <- contactMessages c, Just a <- [messageFile m]
          , messageMine m || attachmentState a == Complete ]
          -- Include staged files.
          ++ [ (path, path) | Just chat <- [openChat current]
                            , StagedFile path _ _ _ <- Map.findWithDefault [] chat (clientStaged client) ]
          -- Include shared group files once they've finished downloading.
          ++ [ (attachmentPath a, attachmentPath a)
             | GroupChat gid <- [modelScreen current], g <- maybe [] pure (Map.lookup gid (clientGroups client))
             , GroupEntry _ (SharedFile _ file _) _ <- groupEntries g, Just a <- [groupFileData file], attachmentState a == Complete ]
        bitmaps <- Map.traverseWithKey (\path _ -> decodedOf path) (Map.filterWithKey (\path _ -> isQoi path) sizes)
        style <- systemStyle
        clock24 <- is24HourClock
        apps <- readIORef pushApps
        now <- getCurrentTime
        zone <- getCurrentTimeZone
        problem <- Store.failing database
        elsewhere <- readIORef (hubCall hub) >>= \case
          Just (pid, c) | pid /= shownId -> pure (Just c)
          _                              -> pure Nothing
        -- Re-read the width on each render, since the window can be resized.
        window <- getDeviceInfo
        let env = Env
              { envTheme = themeFor window (settingTextSize (clientDevice client)) style
              , envNow = now
              , envZone = zone
              , envAvatar = \key -> Map.findWithDefault BS.empty key keys
              , envQr = code
              , envPairingQr = pairingCode
              , envClock24 = clock24
              , envElsewhere = elsewhere
              , envProblem = problem
              , envOthers = others
              , envSchema = Store.schemaVersion
              , envGraphics = diGraphics device
              , envPictureSize = \path -> Map.findWithDefault Nothing path sizes
              , envDecoded = \path -> join (Map.lookup path bitmaps)
              , envToxcores = toxcores
              , envToxcore = settingToxcore (sessionStarted session)
              , envWhileClosed = waysWhileClosed device apps client
              , envBeside = False
              }
        pure $ view env (handlers perContact perMessage perEntry perProfile perGroup perInvite perInviting perMember perStaged perGroupFile perDevice) current
    }, stop)
