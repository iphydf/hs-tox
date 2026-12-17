{-# LANGUAGE OverloadedStrings #-}
-- | Draw the screens of hTox with sample data, and save them as PNG files in
-- @HTOX_SHOTS@.
module Main (main) where

import           Control.Concurrent    (forkIO, threadDelay)
import           Control.Monad         (forM_, unless, void)
import qualified Data.ByteString       as BS
import           Data.IORef            (newIORef, readIORef, writeIORef)
import qualified Data.Text             as Text
import           Data.Time             (utc)
import           Foreign.C.String      (CString, withCString)
import           Foreign.C.Types       (CInt (..))
import           Foreign.Ptr           (Ptr, nullPtr)
import           Hatter                (MobileApp (..), loggingMobileContext,
                                        newActionState, startMobileApp,
                                        systemStyle)
import           Hatter.AppContext     (AppContext)
import           Hatter.Desktop        (setResources)
import           Hatter.Widget         (text)
import           System.Directory      (createDirectoryIfMissing)
import           System.Environment    (getEnv)
import           System.FilePath       ((<.>), (</>))
import           System.IO             (hPutStrLn, stderr)

import           Tox.Client.Identicon  (identicon, identiconPng)
import           Tox.Client.QrCode     (toxIdQr)
import qualified Tox.Client.Toxcore    as Tox
import qualified Tox.Client.Update     as Client

import           HTox.Model
import           HTox.Sample
import           HTox.Taps             (handlers)
import           HTox.Theme            (theme)
import           HTox.View
import           HTox.WhileClosed      (Ways (..))

foreign import ccall safe "shots_look" c_look :: CInt -> CInt -> CInt -> IO ()
foreign import ccall safe "shots_save" c_save :: CString -> IO CInt
foreign import ccall safe "shots_quit" c_quit :: IO ()
foreign import ccall safe "hatter_qt_redraw" c_redraw :: Ptr () -> IO ()

-- | A window size and the events that lead to a screen.
data Shot = Shot String (CInt, CInt) [Event]

shots :: [Shot]
shots =
  [ Shot "chats" phone []
  , Shot "drawer" phone [OpenDrawer]
  , Shot "empty" phone [ClientEvent (Client.DeleteContact alice False), ClientEvent (Client.DeleteContact bob False), ClientEvent (Client.RejectRequest carol), ClientEvent (Client.DeleteGroup team), ClientEvent (Client.AnswerInvite bob lab Nothing)]
  , Shot "chats-wide" wide []
  , Shot "chat-wide" wide [Open (Chat alice)]
  , Shot "calls" phone [Open CallsScreen]
  , Shot "chat" phone [Open (Chat alice)]
  , Shot "chat-reply" phone [Open (Chat alice), DraftChanged "On my way" (at 2 11 0), Reply (messageAt alice 0 filled)]
  , Shot "call-ringing" phone [ClientEvent (Client.CallInvited alice (at 2 11 58) True)]
  , Shot "call" phone
      [ ClientEvent (Client.CallInvited alice (at 2 11 0) False), ClientEvent (Client.AnswerCall (at 2 11 0) False)
      , ClientEvent Client.ToggleMute, RoutesChanged Earpiece [Earpiece, Speaker] ]
  , Shot "invite" phone [Open (InviteScreen bob lab)]
  , Shot "group" phone [Open (GroupChat team)]
  , Shot "contact" long [Open (Details alice)]
  , Shot "contact-nickname" long [Open (Details alice), FriendNameEdited "Al", ApplyFriendName]
  , Shot "contact-wide" wide [Open (Details alice)]
  , Shot "group-info" long [Open (GroupDetails team)]
  , Shot "group-edited" long [Open (GroupDetails team), TopicEdited "Haskell", PeerLimitEdited "50"]
  , Shot "add" (420, 1300) [Open AddScreen]
  , Shot "me" long [Open ProfileScreen]
  , Shot "me-pairing" (420, 1900)
      [Open ProfileScreen, NicknameChanged "Toxer", ClientEvent (Client.Pair "c0de" "Phone (hTox)" (at 2 11 0))]
  , Shot "new-profile" phone [Open NewProfileScreen]
  , Shot "join-account" phone [Open LinkScreen]
  , Shot "proxy" phone [Open ProxyScreen, ProxyKindChosen (Just Tox.Socks5Proxy)]
  , Shot "backup" phone [Open BackupScreen]
  , Shot "settings" long [Open SettingsScreen]
  ]
  where
    phone = (420, 800)
    long = (420, 1500)
    wide = (1000, 900)

-- | Sample group for an invite from Bob.
lab :: GroupId
lab = GroupId (Text.replicate 8 "1AB51DE5")

-- | Sample data with files, missed calls, and groups.
filled :: Model
filled = applying events sample
  where
    client = ClientEvent
    dana = Member (Text.replicate 8 "DA7A0000") "Dana"
    settings = Tox.GroupSettings
      { Tox.groupPrivate = True, Tox.groupPassword = "", Tox.groupPeerLimit = 100
      , Tox.groupTopicLock = True, Tox.groupVoice = Tox.VoiceAll }
    events =
      [ client (Client.Connected ViaUdp)
      , client (Client.FriendStatusMessage alice "Toxing on Haskell")
      , client (Client.CallInvited alice (at 2 9 5) False)
      , client (Client.CallEnded alice (at 2 9 6))
      , client (Client.FileOffered alice (Receiving 1) (at 2 9 10) "holiday.jpg" 2300000 "/nowhere/holiday.jpg" (BS.replicate 32 7))
      , client (Client.Received alice (at 2 9 12) Tox.MessageNormal "> Looks good already.\nIt really does.")
      , client (Client.GroupCreated team NgcGroup "Tox talk" (at 2 10 0))
      , client (Client.GroupConnected team (at 2 10 0))
      , client (Client.MemberJoined team (at 2 10 1) dana)
      , client (Client.RolesKnown team (Just Tox.Founder) [(memberKey dana, Tox.User)])
      , client (Client.SettingsKnown team settings)
      , client (Client.TopicAllowed team True)
      , client (Client.TopicSetByUs team (at 2 10 1) "All about Tox")
      , client (Client.GroupReceived team (at 2 10 2) (memberKey dana) Tox.MessageNormal "Hello everyone" Nothing)
      , client (Client.Invited bob lab NgcGroup "Lab" "invite")
      , Open Contacts, ProfilesChanged [Account (ProfileId 0) "Tox User" "", Account (ProfileId 1) "Work" (Text.replicate 8 "5EA51DE5")]
      ]

main :: IO (Ptr AppContext)
main = do
  setResources =<< getEnv "HTOX_DRAWABLES"
  out <- getEnv "HTOX_SHOTS"
  createDirectoryIfMissing True out
  -- Clear the window between screens to avoid reusing widgets.
  shown <- newIORef (420, Nothing)
  actions <- newActionState
  void . forkIO $ do
    pause
    forM_ [("light", 0), ("dark", 1)] $ \(look, dark) ->
      forM_ shots $ \(Shot name (width, height) events) -> do
        writeIORef shown (width, Nothing)
        c_redraw nullPtr
        c_look dark width height
        pause
        writeIORef shown (width, Just (applying events filled))
        c_redraw nullPtr
        pause
        let path = out </> (name <> "-" <> look) <.> "png"
        -- The offscreen platform only lays out lists when we save the window, so
        -- save it twice.
        _ <- withCString path c_save
        pause
        saved <- withCString path c_save
        unless (saved /= 0) $ hPutStrLn stderr ("Can't save " <> path)
    c_quit
  startMobileApp MobileApp
    { maContext = loggingMobileContext
    , maView = \_ -> do
        style <- systemStyle
        (width, model) <- readIORef shown
        pure (maybe (text "") (view (env style width) handlers) model)
    , maActionState = actions
    }
  where
    pause = threadDelay 400000
    env style width = Env
      { envTheme = theme 1 (fromIntegral width) 100 style
      , envNow = at 2 12 0
      , envZone = utc
      , envAvatar = identiconPng 192 . identicon . unhex
      , envQr = toxIdQr 400 (profileToxId (clientProfile (modelClient filled)))
      , envPairingQr = toxIdQr 400 (Text.replicate 90 "A")
      , envPictureSize = const Nothing
      , envDecoded = const Nothing
      , envClock24 = True
      , envElsewhere = Nothing
      , envOthers = [(ProfileId 1, ProfileSummary "Work" (Text.replicate 8 "5EA51DE5") Nothing ViaUdp Tox.Away 3)]
      , envSchema = 1
      , envGraphics = ""
      , envToxcores = [HsToxcore, CToxcore]
      , envToxcore = HsToxcore
      , envWhileClosed = Ways True False []
      , envBeside = False
      }
