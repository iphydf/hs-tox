{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Build screen widgets.
module HTox.View
  ( Env (..)
  , Handlers (..)
  , view
  , startFailure
  , startScreen
  , peerStream
  , selfStream
  , toxcoreName
  , dayIn
  ) where

import qualified Data.ByteString           as BS
import qualified Data.ByteString.Base16    as Base16
import           Data.Char                 (toLower)
import           Data.Containers.ListUtils (nubOrdOn)
import           Data.List                 (find, sortOn)
import qualified Data.Map.Strict           as Map
import           Data.Maybe                (fromMaybe, isJust, isNothing,
                                            listToMaybe)
import qualified Data.Set                  as Set
import           Data.Text                 (Text)
import qualified Data.Text                 as Text
import qualified Data.Text.Encoding        as Text
import           Data.Time                 (Day, TimeZone (..), UTCTime (..),
                                            addDays, defaultTimeLocale,
                                            diffDays, diffTimeToPicoseconds,
                                            diffUTCTime, formatTime,
                                            toModifiedJulianDay, utcToLocalTime)
import           Data.Word                 (Word64)
import           Hatter                    (SystemColors (..), SystemFonts (..))
import           Hatter.Action             (Action, OnChange, OnScroll)
import           Hatter.Widget
import           Numeric                   (showFFloat)
import           System.FilePath           (takeExtension)
import qualified Tox.Application.Lanes     as Lanes
import qualified Tox.Application.Tox       as Tox
import qualified Tox.Client.Debug          as Debug
import qualified Tox.Client.Home           as Home
import qualified Tox.Client.Linked         as Linked
import           Tox.Client.Locations      (location)
import           Tox.Client.Pictures       (PictureFormat (..), pictureFormat)
import           Tox.Client.Types          (MessageId (..), entryText,
                                            noticeText, shownMessage, shownText)
import qualified Tox.Client.Update         as Client
import qualified Tox.Sync.Account          as Sync
import qualified Tox.Sync.Id               as Sync

import           HTox.Emoji                (emojiOnly)
import           HTox.Model
import           HTox.Theme
import           HTox.Version              (version)

-- | Extra view inputs outside the model.
data Env = Env
  { envTheme       :: Theme
  , envNow         :: UTCTime
  , envZone        :: TimeZone
  , envAvatar      :: Text -> BS.ByteString
    -- ^ Identicon PNG of a key.
  , envQr          :: BS.ByteString
    -- ^ Tox ID QR code PNG.
  , envPictureSize :: FilePath -> Maybe (Int, Int)
  , envDecoded     :: FilePath -> Maybe BS.ByteString
    -- ^ Decoded bitmaps for unsupported platform image formats like QOI.
  , envClock24     :: Bool
  , envElsewhere   :: Maybe Call
    -- ^ Call in another profile.
  , envOthers      :: [(ProfileId, ProfileSummary)]
    -- ^ Other online profiles.
  , envSchema      :: Int
    -- ^ Database schema version.
  , envGraphics    :: Text
    -- ^ Window graphics backend reported by the platform.
  , envToxcores    :: [Toxcore]
    -- ^ Available Tox libraries in this build.
  , envToxcore     :: Toxcore
    -- ^ Active Tox library.
  }

data Handlers = Handlers
  { hBack               :: Action
  , hSend               :: Action
  , hOpenDrawer         :: Action
  , hOpenProfile        :: Action
  , hOpenAddContact     :: Action
  , hOpenChats          :: Action
  , hOpenCalls          :: Action
  , hCallBack           :: ContactId -> Action
    -- ^ Voice call from the calls list.
  , hAllowFullScreen    :: Action
  , hApplyProfile       :: Action
  , hAway               :: Action
  , hAddFriend          :: Action
  , hCopyToxId          :: Action
  , hAttach             :: Action
  , hTapMessage         :: ContactId -> MessageId -> Action
    -- ^ Open a file or accept a pending transfer.
  , hHoldMessage        :: ContactId -> MessageId -> Action
  , hTapEntry           :: GroupId -> MessageId -> Action
    -- ^ Toggle entry selection in selection mode.
  , hHoldEntry          :: GroupId -> MessageId -> Action
  , hCancelFile         :: ContactId -> MessageId -> Action
  , hSendAgain          :: ContactId -> MessageId -> Action
  , hUnselect           :: Action
  , hCopySelected       :: Action
  , hForwardSelected    :: Action
  , hCancelReply        :: Action
  , hUnstage            :: ContactId -> Int -> Action
  , hOpenSettings       :: Action
  , hOpenProfiles       :: Action
  , hSwitchProfile      :: ProfileId -> Action
  , hDeleteProfile      :: ProfileId -> Action
  , hNewProfile         :: Action
  , hImportProfile      :: Action
  , hOpenBackup         :: Action
  , hOpenDebug          :: Action
  , hExportDebug        :: Action
  , hBackUp             :: Action
  , hToggleBackup       :: ProfileId -> Action
  , hRestore            :: Action
  , hPickAvatar         :: Action
  , hRemoveAvatar       :: Action
  , hExport             :: Action
  , hAutoAccept         :: Action
  , hToggleUdp          :: Action
  , hToggleIpv6         :: Action
  , hToggleLan          :: Action
  , hToggleStay         :: Action
  , hToggleTyping       :: Action
  , hOpenProxy          :: Action
  , hChooseToxcore      :: Action
  , hProxyKind          :: Maybe Tox.ProxyType -> Action
  , hProxyHost          :: OnChange
  , hProxyPort          :: OnChange
  , hApplyProxy         :: Action
  , hForwardTo          :: ContactId -> Action
  , hOpenChat           :: ContactId -> Action
  , hAccept             :: ContactId -> Action
  , hReject             :: ContactId -> Action
  , hDetails            :: ContactId -> Action
  , hMuteChat           :: ContactId -> Action
  , hDelete             :: ContactId -> Action
  , hHoldChat           :: ContactId -> Action
    -- ^ Open the chat menu in the list.
  , hCopyKey            :: ContactId -> Action
  , hPictures           :: ContactId -> Action
    -- ^ Offers the picture formats.
  , hHideAfterZero      :: ContactId -> Action
  , hDraft              :: OnChange
  , hNickname           :: OnChange
  , hDeviceName         :: OnChange
  , hStatus             :: OnChange
  , hAddress            :: OnChange
  , hRequest            :: OnChange
  , hCall               :: Bool -> Action
    -- ^ Call with optional video like 'hAnswer'.
  , hAnswer             :: Bool -> Action
  , hHangUp             :: Action
  , hMute               :: Action
  , hCamera             :: Action
  , hRoute              :: Action
    -- ^ Switches between earpiece and loudspeaker, or offers all routes if
    -- there are more.
  , hFlipCamera         :: Action
  , hHideCall           :: Action
  , hShowCall           :: Action
  , hReturnToCall       :: Action
    -- ^ To the profile with the call.
  , hScrolled           :: OnScroll
  , hJump               :: Action
  , hOpenGroup          :: GroupId -> Action
  , hGroupDetails       :: GroupId -> Action
  , hMuteGroup          :: GroupId -> Action
  , hGroupPictures      :: GroupId -> Action
  , hLeaveGroup         :: GroupId -> Action
  , hDeleteGroup        :: GroupId -> Action
  , hHoldGroup          :: GroupId -> Action
  , hCopyChatId         :: GroupId -> Action
  , hOpenInvite         :: ContactId -> GroupId -> Action
  , hJoin               :: ContactId -> GroupId -> Action
  , hDecline            :: ContactId -> GroupId -> Action
  , hPassword           :: OnChange
  , hEditTopic          :: GroupId -> Action
  , hToggleMentions     :: GroupId -> Action
  , hTopic              :: OnChange
  , hApplyTopic         :: Action
  , hFounding           :: Founding -> Action
  , hGroupName          :: OnChange
  , hFound              :: Action
  , hChatId             :: OnChange
  , hJoinPublic         :: Action
  , hInviteFriends      :: GroupId -> Action
  , hInviteFriend       :: GroupId -> ContactId -> Action
  , hMember             :: GroupId -> Tox.PeerId -> Action
    -- ^ Opens the member menu.
  , hGroupFile          :: GroupId -> BS.ByteString -> Action
  , hPauseGroupFile     :: GroupId -> BS.ByteString -> Action
    -- ^ Downloads a file shared in the group.
  , hEndPrivate         :: Action
  , hGroupSettings      :: GroupId -> Action
  , hPrivacy            :: GroupId -> Action
  , hTopicLock          :: GroupId -> Action
  , hVoice              :: GroupId -> Action
  , hRelayBot           :: GroupId -> Action
  , hStopRelay          :: GroupId -> Action
  , hPeerLimit          :: OnChange
  , hGroupPassword      :: OnChange
  , hApplyGroupSettings :: Action
  , hOpenLink           :: Action
  , hLinkEdited         :: OnChange
  , hLink               :: Action
  , hUnlock             :: Action
  , hOpenDevices        :: Action
  , hPairDevice         :: Action
  , hRemoveDevice       :: ContactId -> Action
  , hCopyPairing        :: Action
  }

view :: Env -> Handlers -> Model -> Widget
view env h model = case clientCall client of
  Just c | Just contact <- Map.lookup (callContact c) (clientContacts client) ->
    if callHidden (modelPhoneCall model)
      then column [callBanner env (hShowCall h) c, grow (screen env h model)]
      else callScreen env h c (modelPhoneCall model) contact (modelNotice model)
  _ | Just c <- envElsewhere env -> column [callBanner env (hReturnToCall h) c, grow (screen env h model)]
  _ -> screen env h model
  where client = modelClient model

screen :: Env -> Handlers -> Model -> Widget
screen env h model = case modelScreen model of
      Contacts      -> contacts env h model
      Chat cid      -> maybe (contacts env h model) (chat env h model cid)
                         (Map.lookup cid (clientContacts client))
      Details cid   -> maybe (contacts env h model) (details env h cid)
                         (Map.lookup cid (clientContacts client))
      Forward _ _   -> forward env h model
      MessageInfo (Client.FriendChat cid) i
        | Just contact <- Map.lookup cid (clientContacts client)
        , Just m <- find ((== i) . messageId) (contactMessages contact) -> messageInfo env h cid contact m
      MessageInfo (Client.GroupChat gid) i
        | Just g <- Map.lookup gid (clientGroups client)
        , Just e <- find ((== i) . entryId) (groupEntries g) -> groupMessageInfo env h model g e
      MessageInfo _ _ -> contacts env h model
      CallsScreen   -> calls env h model
      ProfileScreen -> profile env h model
      SettingsScreen -> settings env h model
      ProfilesScreen -> profiles env h model
      ProxyScreen   -> proxy env h model
      AddContact    -> addContact env h model
      GroupChat gid -> maybe (contacts env h model) (groupChat env h model gid)
                         (Map.lookup gid (clientGroups client))
      GroupDetails gid -> maybe (contacts env h model) (groupDetails env h model gid)
                         (Map.lookup gid (clientGroups client))
      InviteScreen cid gid
        | Just invite <- Map.lookup (cid, gid) (clientInvites client) -> inviteScreen env h model cid gid invite
        | otherwise -> contacts env h model
      TopicScreen gid -> maybe (contacts env h model) (topicScreen env h model) (Map.lookup gid (clientGroups client))
      NewGroupScreen -> founding env h model
      GroupSettingsScreen gid -> maybe (contacts env h model) (groupSettingsScreen env h model gid) (Map.lookup gid (clientGroups client))
      JoinGroupScreen -> joinGroup env h model
      InviteFriendsScreen gid -> maybe (contacts env h model) (inviteFriends env h model gid) (Map.lookup gid (clientGroups client))
      LinkScreen -> linking env h model
      UnlockScreen -> unlocking env h model
      DevicesScreen -> devicesScreen env h model
      BackupScreen -> backup env h model
      DebugScreen -> debugScreen env h model
  where client = modelClient model

-- | List invites and friend requests above active chats.
contacts :: Env -> Handlers -> Model -> Widget
contacts env h model = stack $
  column
      [ appBar t
          [ iconButton t (hOpenDrawer h) "ic_menu" "Menu"
          , gap t 8
          , grow $ Tappable (hOpenProfile h) $ row
              [ middle (avatar env 36 (ownKey model) (Just (ownPresence client)))
              , gap t 12
              , grow $ middle $ column
                  [ maxLines 1 (label (sfHeading f) (scText p) (profileNickname (clientProfile client)))
                  , maxLines 1 (label (sfCaption f) (scSecondaryText p) (connectionText (clientConnection client)))
                  ]
              ]
          ]
      , grow $ stack
          [ if null (chatOrder client) && Map.null (clientRequests client) && Map.null (clientInvites client)
              then stack [empty]
              else scrollColumn $ map inviteRow (Map.toList (clientInvites client))
                ++ map requestRow (Map.toList (clientRequests client))
                ++ map chatRow (chatOrder client)
          , Tappable (hOpenAddContact h) $ Labelled "Add contact" $ styled
              (\s -> s { wsBackgroundColor = Just (scAccentSoft p), wsCorners = Just (rounded (dp t 16))
                       , wsPadding = Just (dp t 18), wsMargin = Just (dp t 16)
                       , wsAlignSelf = Just SelfEnd })
              (icon "ic_add")
          ]
      , tabs env h Contacts
      ]
  : [ drawer | modelDrawer model ]
  where
    client = modelClient model
    t = envTheme env
    p = thColors t
    f = thFonts t
    empty = middle $ padded t 16 $ column
      [ middle $ styled (\s -> s { wsWidth = Just (dp t 48), wsHeight = Just (dp t 48) })
          (icon "ic_chat_bubble_outline")
      , gap t 16
      , middle (label (sfBody f) (scText p) "No chats yet")
      , gap t 4
      , middle (label (sfSecondary f) (scSecondaryText p) "Add a contact with the + button to start chatting")
      ]
    requestRow (cid@(ContactId key), message) = padded t 14 $ row
      [ middle (avatar env 48 key Nothing)
      , gap t 16
      , grow $ middle $ column
          [ maxLines 2 (label (sfBody f) (scText p) message)
          , maxLines 1 (label (sfSecondary f) (scSecondaryText p) key)
          ]
      , middle (iconButton t (hAccept h cid) "ic_check" "Accept")
      , middle (iconButton t (hReject h cid) "ic_close" "Reject")
      ]
    inviteRow ((cid, gid@(GroupId chatKey)), invite) = Tappable (hOpenInvite h cid gid) $ padded t 14 $ row
      [ middle (groupAvatar env 48 chatKey)
      , gap t 16
      , grow $ middle $ column
          [ maxLines 1 (label (sfHeading f) (scText p) (inviteLabel invite))
          , maxLines 2 $ label (sfSecondary f) (scSecondaryText p) $ case inviteAnswered invite of
              Just _  -> "Joins when " <> friendName cid <> " is online"
              Nothing -> friendName cid <> " invited you to " <> article (kindName (inviteKind invite))
          ]
      , middle (iconButton t (hDecline h cid gid) "ic_close" "Decline")
      ]
    friendName cid = maybe "A friend" (contactLabel cid) (Map.lookup cid (clientContacts client))
    chatRow = \case
      FriendRow cid contact -> contactRow (cid, contact)
      GroupRow gid g -> groupRow gid g
    groupRow gid@(GroupId chatKey) g = listRow (hOpenGroup h gid) (hHoldGroup h gid) (groupAvatar env 48 chatKey)
      (row [ middle (styled (\s -> s { wsWidth = Just (dp t 16), wsHeight = Just (dp t 16) }) (icon "ic_group"))
           , gap t 6
           , grow (middle (maxLines 1 (label ((if groupUnread g > 0 then sfHeading else sfBody) f) (scText p) (groupLabel g)))) ])
      (groupMuted (envNow env) g) (maybe "" (listTime env . entryTime) (lastEntry g))
      (case Map.lookup gid (clientGroupDrafts client) of
         Just draft | not (Text.null (Text.strip draft)) -> row
           [label (sfSecondary f) (scError p) "Draft: ", grow (maxLines 1 (label (sfSecondary f) (scSecondaryText p) draft))]
         _ -> maxLines 1 (label ((if any (isJust . noticeText . entryWhat) (lastEntry g) then italic else id) (sfSecondary f)) (scSecondaryText p)
                (maybe (phaseText (groupPhase g)) (entryPreview (uttered (clientProfile client) g)) (lastEntry g))))
      (groupUnread g)
    contactRow (cid@(ContactId key), contact) = listRow (hOpenChat h cid) (hHoldChat h cid) (avatar env 48 key (Just (contactPresence contact)))
      (maxLines 1 (label ((if contactUnread contact > 0 then sfHeading else sfBody) f) (scText p) (contactLabel cid contact)))
      (muted (envNow env) contact) (maybe "" (listTime env . messageTime) (lastMessage contact))
      (case Map.lookup cid (clientDrafts client) of
         _ | Set.member cid (clientTyping client) -> label (sfSecondary f) (scAccent p) "typing\x2026"
         Just draft | not (Text.null (Text.strip draft)) -> row
           [label (sfSecondary f) (scError p) "Draft: ", grow (maxLines 1 (label (sfSecondary f) (scSecondaryText p) draft))]
         _ -> maxLines 1 (label ((if any (isJust . messageCall) (lastMessage contact) then italic else id) (sfSecondary f)) (scSecondaryText p)
                (maybe (waiting contact) (preview (contactHideAfterZero contact) (contactLabel cid contact)) (lastMessage contact))))
      (contactUnread contact)
    -- Show name, mute icon and timestamp on top. Show latest preview and unread
    -- count below.
    listRow open hold picture name silent time latest unread = Tappable open $ LongPressable hold $ padded t 14 $ row
      [ middle picture
      , gap t 16
      , grow $ middle $ column
          [ row $ grow (middle name)
              : [ middle (styled (\s -> s { wsWidth = Just (dp t 16), wsHeight = Just (dp t 16), wsMargin = Just (dp t 4) })
                           (icon "ic_notifications_off"))
                | silent ]
              ++ [gap t 4, middle (label (sfCaption f) (scSecondaryText p) time)]
          , row $ grow (middle latest)
              : [ middle $ styled (\s -> s { wsMargin = Just (dp t 2) }) $
                    Badge BadgeConfig { bdCount = unread, bdQuiet = silent }
                | unread > 0 ]
          ]
      ]
    waiting contact = maybe "" (const "Friend request sent") (contactRequest contact)
    drawer = stack
      [ Tappable (hBack h) $ Labelled "Close menu" $ styled
          (\s -> s { wsBackgroundColor = Just scrim, wsAlignSelf = Just SelfStretch })
          (text "")
      , styled (\s -> s { wsBackgroundColor = Just (scSurface p), wsAlignSelf = Just SelfStretch
                        , wsWidth = Just (thScreenWidth t * 0.8) }) $ column $
          [ Tappable (hOpenProfile h) $ padded t 24 $ row
              [ grow $ middle $ column
                  [ label (fontOfSize 24) (scText p) (profileNickname (clientProfile client))
                  , label (sfSecondary f) (scSecondaryText p) (profileStatus (clientProfile client))
                  ]
              , middle (avatar env 48 (ownKey model) (Just (ownPresence client)))
              ]
          , divider t
          ]
          ++ map other (envOthers env)
          ++ [ divider t | not (null (envOthers env)) ]
          ++
          [ Tappable (hOpenProfiles h) $ padded t 24 $ label (sfBody f) (scText p) "Profiles"
          , Tappable (hOpenSettings h) $ padded t 24 $ label (sfBody f) (scText p) "Settings"
          , Tappable (hOpenDebug h) $ padded t 24 $ label (sfBody f) (scText p) "Debug"
          ]
      ]
    -- A tap switches to it.
    other (pid, summary) = Tappable (hSwitchProfile h pid) $ padded t 16 $ row $
      [ middle (avatar env 32 (summaryKey summary) Nothing)
      , gap t 16
      , grow $ middle $ column
          [ label (sfBody f) (scText p) (summaryName summary)
          , label (sfSecondary f) (scSecondaryText p) (connectionText (summaryConnection summary))
          ]
      ]
      ++ [ middle (badge (summaryUnread summary)) | summaryUnread summary > 0 ]

-- | Render the bottom navigation tabs.
tabs :: Env -> Handlers -> Screen -> Widget
tabs env h current = styled (\s -> s { wsBackgroundColor = Just (scSurface p) }) $ row
  [ tab Contacts (hOpenChats h) "ic_chat_bubble_outline" "Chats"
  , tab CallsScreen (hOpenCalls h) "ic_call" "Calls"
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    tab screen' action name caption = grow $ Tappable action $ padded t 8 $ column
      [ middle $ styled (\s -> s { wsWidth = Just (dp t 24), wsHeight = Just (dp t 24) }) (icon name)
      , middle (label (sfCaption f) (if screen' == current then scAccent p else scSecondaryText p) caption)
      ]

-- | The calls list. Tap one to call back.
calls :: Env -> Handlers -> Model -> Widget
calls env h model = column $
  [ appBar t [gap t 16, grow (label (sfTitle f) (scText p) "Calls")] ]
  ++ [ styled (\s -> s { wsBackgroundColor = Just (scSurface p) }) $ padded t 12 $ row
         [ grow $ middle $ label (sfSecondary f) (scText p) "Calls can't ring over the lock screen"
         , middle (button "Allow" (hAllowFullScreen h))
         ]
     | not (modelFullScreen model) ]
  ++
  [ grow $ case [ (cid, c, m, record) | (cid, m, record) <- callHistory (modelCalls model) client
                                      , Just c <- [Map.lookup cid (clientContacts client)] ] of
      []      -> stack [middle (label (sfBody f) (scSecondaryText p) "No calls yet")]
      history -> scrollColumn (map callRow history)
  , tabs env h CallsScreen
  ]
  where
    client = modelClient model
    t = envTheme env
    p = thColors t
    f = thFonts t
    callRow (cid@(ContactId key), contact, m, record) = Tappable (hOpenChat h cid) $ padded t 14 $ row $
      [ middle (avatar env 48 key (Just (contactPresence contact)))
      , gap t 16
      , grow $ middle $ column
          [ label (sfBody f) (if recordMissed record then scError p else scText p) (contactLabel cid contact)
          , row $
              [ middle $ styled (\s -> s { wsWidth = Just (dp t 16), wsHeight = Just (dp t 16) })
                  (icon (callIcon (messageMine m) record))
              , gap t 4
              , label (sfSecondary f) (scSecondaryText p) (listTime env (messageTime m))
              ]
              ++ maybe [] (\talked -> [gap t 8, label (sfSecondary f) (scSecondaryText p) (duration (round talked))]) (recordDuration record)
          ]
      ]
      ++ [ middle (iconButton t (hCallBack h cid) "ic_call" "Call back") | contactOnline contact ]

callIcon :: Bool -> CallRecord -> Text
callIcon mine record
  | recordMissed record = "ic_call_missed"
  | mine = "ic_call_made"
  | otherwise = "ic_call_received"

chat :: Env -> Handlers -> Model -> ContactId -> Contact -> Widget
chat env h model cid@(ContactId key) contact = column $
  [ if not (Set.null (modelSelected model))
      then selectionBar env h model
      else appBar t $
      [ iconButton t (hBack h) "ic_arrow_back" "Back"
      , grow $ Tappable (hDetails h cid) $ row
          [ middle (avatar env 40 key (Just (contactPresence contact)))
          , gap t 12
          , grow $ middle $ column
              [ maxLines 1 (label (sfHeading f) (scText p) (contactLabel cid contact))
              , if Set.member cid (clientTyping (modelClient model))
                  then label (sfCaption f) (scAccent p) "typing\x2026"
                  else maxLines 1 (label (sfCaption f) (scSecondaryText p) (chatSubtitle contact))
              ]
          ]
      ]
      ++ concat [ [iconButton t (hCall h False) "ic_call" "Call", iconButton t (hCall h True) "ic_videocam" "Video call"]
                | contactOnline contact ]
      ++ [iconButton t (hDetails h cid) "ic_info" ("About " <> contactLabel cid contact)]
  , grow $ stack $
      Scrolled (hScrolled h) (modelJump model)
        (styled (\s -> s { wsPadding = Just (dp t 10), wsKeepAtEnd = Just True })
          (LazyColumn (messages Nothing (contactMessages contact))))
      -- Jump to latest messages and display the unseen count.
      : [ styled (\s -> s { wsAlignSelf = Just SelfEnd, wsMargin = Just (dp t 12) }) $ column
            [ grow (text "")
            , Tappable (hJump h) $ Labelled (if modelUnseen model > 0 then "New messages: " <> Text.pack (show (modelUnseen model)) else "Latest messages") $ styled
                (\s -> s { wsBackgroundColor = Just (scSurface p), wsCorners = Just (rounded (dp t 24))
                         , wsPadding = Just (dp t 12) }) $
                label (sfBody f) (scText p) (if modelUnseen model > 0 then "\x2193 " <> Text.pack (show (modelUnseen model)) else "\x2193")
            ]
        | modelAway model ]
  ]
  ++ [ styled (\s -> s { wsAlignSelf = Just SelfCenter, wsPadding = Just (dp t 8) }) (label (sfSecondary f) (scError p) notice)
     | Just notice <- [modelNotice model] ]
  ++ [ styled (\s -> s { wsPadding = Just (dp t 8) }) $ scrollRow (zipWith tile [0 ..] staged) | not (null staged) ]
  ++ [ replyBar env h quote | Just quote <- [replied client (Client.FriendChat cid)] ]
  ++
  [ row
      [ grow $ middle $ styled
          (\s -> s { wsBackgroundColor = Just (scSurface p), wsCorners = Just (rounded (dp t 28))
                   , wsPadding = Just (dp t 16), wsMargin = Just (dp t 8) })
          (maxLines 3 (input InputMultiline (hDraft h) "Tox message" draft))
      , middle $ Tappable (if writing then hSend h else hAttach h) $ Labelled (if writing then "Send" else "Attach") $ styled
          (\s -> s { wsBackgroundColor = Just (scAccentSoft p), wsCorners = Just (rounded (dp t 26))
                   , wsPadding = Just (dp t 14), wsMargin = Just (dp t 8) })
          (icon (if writing then "ic_send" else "ic_attach_file"))
      ]
  ]
  where
    client = modelClient model
    t = envTheme env
    p = thColors t
    f = thFonts t
    draft = Map.findWithDefault "" cid (clientDrafts client)
    staged = Map.findWithDefault [] cid (clientStaged client)
    writing = not (Text.null (Text.strip draft)) || not (null staged)
    tile k picked = styled (\s -> s { wsBackgroundColor = Just (scSurface p), wsCorners = Just (rounded (dp t 12))
                                  , wsMargin = Just (dp t 4), wsPadding = Just (dp t 4) }) $ column
      [ styled (\s -> s { wsAlignSelf = Just SelfEnd }) (iconButton t (hUnstage h cid k) "ic_close" "Remove")
      , case picked of
          StagedFile path name _ _
            | isPicture path || isJust (envDecoded env path) ->
                styled (\s -> s { wsWidth = Just (dp t 96), wsHeight = Just (dp t 96), wsCorners = Just (rounded (dp t 8)) }) $
                  Image ImageConfig
                    { icSource = maybe (ImageFile path) ImageData (envDecoded env path), icScaleType = ScaleFill }
            | otherwise -> styled (\s -> s { wsWidth = Just (dp t 96) }) $ column
                [ middle $ styled (\s -> s { wsWidth = Just (dp t 36), wsHeight = Just (dp t 36) }) (icon "ic_insert_drive_file")
                , maxLines 2 (label (sfCaption f) (scText p) name) ]
          StagedPlace latitude longitude -> styled (\s -> s { wsWidth = Just (dp t 96) }) $ column
            [ label (fontOfSize 28) (scText p) "\x1F4CD"
            , label (sfCaption f) (scSecondaryText p) (Text.pack (showFFloat (Just 3) latitude "" <> ", " <> showFFloat (Just 3) longitude "")) ]
      ]
    messages _ [] = []
    messages previous (m : ms) =
      [ keyedItem (dayKey (day m)) $ styled (\s -> s { wsAlignSelf = Just SelfCenter, wsPadding = Just (dp t 8) }) $
          label (sfSecondary f) (scSecondaryText p) (dayHeading env (messageTime m))
      | fmap day previous /= Just (day m) ]
      ++ let first = maybe True (\b -> not (together b m)) previous
         in keyedItem (messageKey (messageId m))
              (held (messageId m) (spaced t first (bubble (messageId m) m first (maybe True (not . together m) (listToMaybe ms)))))
            : messages (Just m) ms
    held i = selectable env model (hTapMessage h cid i) (hHoldMessage h cid i) i
    day = dayIn (envZone env) . messageTime
    -- Group consecutive messages from the same sender into a run. Display the
    -- timestamp on the final message.
    together m n = messageMine m == messageMine n && day m == day n
      && diffUTCTime (messageTime n) (messageTime m) < 180
      && all (\x -> isNothing (messageCall x) && isNothing (messageFile x)) [m, n]
    box first lastOfRun m = styled (bubbleStyle t (messageMine m) first lastOfRun)
      . styled (\s -> s { wsBackgroundColor = Just (if messageMine m then scAccentSoft p else scSurface p) })
    bubble i m first lastOfRun = case (messageCall m, messageFile m) of
      (Just record, _) -> styled
        (\s -> s { wsBackgroundColor = Just (scSurface p), wsCorners = Just (rounded (dp t 16))
                 , wsPadding = Just (dp t 8), wsMargin = Just (dp t 8), wsAlignSelf = Just SelfCenter }) $ row
        [ middle $ styled (\s -> s { wsWidth = Just (dp t 16), wsHeight = Just (dp t 16) })
            (icon (callIcon (messageMine m) record))
        , gap t 8
        , middle (label (sfCaption f) (if recordMissed record then scError p else scText p) (preview False "" m))
        , gap t 8
        , middle (stamp False m)
        ]
      (_, Nothing)
        | messageKind m == Tox.MessageNormal, emojiOnly (shownMessage contact m) ->
            styled (\s -> s { wsMargin = Just (dp t bubbleMargin), wsAlignSelf = Just (if messageMine m then SelfEnd else SelfStart) }) $
              column $ label (fontOfSize 48) (scText p) (shownMessage contact m)
                : [ styled (\s -> s { wsAlignSelf = Just (if messageMine m then SelfEnd else SelfStart) }) (stamp False m) | lastOfRun || failed m ]
      (_, Nothing) -> box first lastOfRun m $ row $
        [ styled (\s -> s { wsMaxWidth = Just (thScreenWidth t * 0.6) }) $ case location (shownMessage contact m) of
            -- Open the maps app on tap.
            Just (latitude, longitude) -> column
              [ label (sfBody f) (onBubble p (messageMine m)) (preview (contactHideAfterZero contact) (contactLabel cid contact) m)
              , label (sfCaption f) (fadedOnBubble p (messageMine m)) (Text.pack (showFFloat (Just 5) latitude "" <> ", " <> showFFloat (Just 5) longitude ""))
              ]
            Nothing -> label (sfBody f) (onBubble p (messageMine m)) (preview (contactHideAfterZero contact) (contactLabel cid contact) m)
        ]
        ++ concat [ [gap t 8, stamp (messageMine m) m] | lastOfRun || failed m ]
        -- Render pending marks on non-final run messages.
        ++ concat [ [gap t 8, styled (\s -> s { wsAlignSelf = Just SelfEnd }) (deliveryMark Pending)]
                  | not lastOfRun, messageMine m, messageDelivery m == Pending ]
      (_, Just file)
        | isPicture (attachmentPath file) || isJust (envDecoded env (attachmentPath file))
        , messageMine m || attachmentState file == Complete ->
            box True True m $ column $
              [ styled (\s -> s { wsWidth = Just pictureWidth, wsHeight = Just (pictureHeight (attachmentPath file))
                                , wsCorners = Just (rounded (dp t 12)) }) $
                  Image ImageConfig
                    { icSource = maybe (ImageFile (attachmentPath file)) ImageData (envDecoded env (attachmentPath file))
                    , icScaleType = ScaleFill }
              , gap t 4
              ]
              ++ [ row (middle (label (sfCaption f) (fadedOnBubble p (messageMine m)) (fileStatus True file)) : stopping i m file)
                 | attachmentState file /= Complete ]
              ++ again i m file
              ++ [stamp (messageMine m) m]
        | otherwise -> box True True m $ row $
            [ middle $ styled (\s -> s { wsWidth = Just (dp t 36), wsHeight = Just (dp t 36) })
                (icon "ic_insert_drive_file")
            , gap t 8
            , middle $ styled (\s -> s { wsMaxWidth = Just (thScreenWidth t * 0.5) }) $ column $
                [ maxLines 2 (label (sfBody f) (onBubble p (messageMine m)) (shownMessage contact m))
                , label (sfCaption f) (fadedOnBubble p (messageMine m)) (fileStatus (messageMine m) file)
                ]
                ++ [ row [primaryButton "Accept" (hTapMessage h cid i), gap t 8, button "Decline" (hCancelFile h cid i)]
                   | not (messageMine m), attachmentState file == Waiting ]
                ++ again i m file
            ]
            ++ stopping i m file
            ++ [gap t 8, stamp (messageMine m) m]
    stopping i m file =
      [ middle (iconButton t (hCancelFile h cid i) "ic_close" "Cancel")
      | attachmentState file == Moving || (messageMine m && attachmentState file == Waiting) ]
    -- The home device stores linked profile files.
    again i m file =
      [ row [primaryButton "Send again" (hSendAgain h cid i)]
      | messageMine m, attachmentState file == Cancelled, isNothing (clientLinked (modelClient model)) ]
    pictureWidth = thScreenWidth t * 0.6
    -- Compute picture height capped at 4:3 portrait.
    pictureHeight path = case envPictureSize env path of
      Just (across, down) | across > 0 -> min (pictureWidth * 4 / 3) (pictureWidth * fromIntegral down / fromIntegral across)
      _ -> pictureWidth * 3 / 4
    -- With @onMine@ when it sits on our own bubble.
    stamp onMine m = styled (\s -> s { wsAlignSelf = Just SelfEnd }) $ case messageDelivery m of
      -- The home device rejected sending and returned a reason.
      Failed why -> column [stampRow onMine m, label (sfCaption f) (fadedOnBubble p onMine) why]
      _          -> stampRow onMine m
    stampRow onMine m = row $
      label (sfCaption f) (fadedOnBubble p onMine) (localTime env (clockFormat env) (messageTime m))
        : concat
            [ [gap t 3, deliveryMark (messageDelivery m)]
            | messageMine m, Nothing <- [messageFile m], Nothing <- [messageCall m] ]
    failed m = case messageDelivery m of
      Failed _ -> True
      _        -> False
    deliveryMark delivery = styled (\s -> s { wsWidth = Just (dp t 14), wsHeight = Just (dp t 14) })
      (icon (deliveryIcon delivery))
    deliveryIcon delivery = case delivery of
      Pending   -> "ic_schedule"
      Sent      -> "ic_done"
      Delivered -> "ic_done_all"
      Failed _  -> "ic_close"

-- | Render the top bar shown while chat messages are selected.
selectionBar :: Env -> Handlers -> Model -> Widget
selectionBar env h model = styled (\s -> s { wsBackgroundColor = Just (scSurface p) }) $ appBar t
  [ iconButton t (hUnselect h) "ic_close" "Clear selection"
  , gap t 8
  , grow (middle (label (sfTitle f) (scText p) (Text.pack (show (Set.size (modelSelected model))) <> " selected")))
  , iconButton t (hCopySelected h) "ic_content_copy" "Copy"
  , iconButton t (hForwardSelected h) "ic_forward" "Forward"
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t

-- | Space around each bubble. Those of a run sit this close, and 'runGap'
-- sets runs apart.
bubbleMargin, runGap :: Double
bubbleMargin = 1
runGap = 6

-- | Align a message bubble to the sender side. Use small corners where adjacent
-- bubbles join in a run.
bubbleStyle :: Theme -> Bool -> Bool -> Bool -> WidgetStyle -> WidgetStyle
bubbleStyle t mine first lastOfRun s = s
  { wsCorners = Just (if mine then Corners whole above below whole else Corners above whole whole below)
  , wsPadding = Just (dp t 12), wsPaddingY = Just (dp t 6), wsMargin = Just (dp t bubbleMargin)
  , wsAlignSelf = Just (if mine then SelfEnd else SelfStart) }
  where
    whole = dp t 20
    joined = dp t 4
    above = if first then whole else joined
    below = if lastOfRun then whole else joined

-- | Add the gap above a bubble that starts a run.
spaced :: Theme -> Bool -> Widget -> Widget
spaced t first b
  | first = styled (\s -> s { wsAlignSelf = Just SelfStretch }) (column [gap t runGap, b])
  | otherwise = b

-- | Render a toggle row with a title, optional description and switch. Tapping
-- anywhere on the row flips the switch.
switchRow :: Env -> Action -> Maybe Text -> Text -> Maybe Text -> Bool -> Widget
switchRow env action picture name about on = Tappable action $ padded t 16 $ row $
  concat [[middle (icon resource), gap t 24] | Just resource <- [picture]]
  ++ [ grow $ middle $ column $ label (sfBody f) (scText p) name : [label (sfSecondary f) (scSecondaryText p) a | Just a <- [about]]
     , gap t 16
     , middle (switch on action) ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t

-- | Make a message selectable. Tapping toggles selection in selection mode.
-- Long pressing opens the message menu.
selectable :: Env -> Model -> Action -> Action -> MessageId -> Widget -> Widget
selectable env model tap hold i b = Tappable tap $ LongPressable hold $
  if Set.member i (modelSelected model)
    then styled (\s -> s { wsBackgroundColor = Just (scSeparator p), wsAlignSelf = Just SelfStretch }) (column [b])
    else b
  where p = thColors (envTheme env)

-- | Show the quoted reply above the input.
replyBar :: Env -> Handlers -> Text -> Widget
replyBar env h quote = styled (\s -> s { wsBackgroundColor = Just (scSurface p), wsPadding = Just (dp t 8)
                                       , wsMargin = Just (dp t 8), wsCorners = Just (rounded (dp t 12)) }) $ row
  [ middle (icon "ic_reply")
  , gap t 8
  , grow $ middle $ maxLines 3 $ label (sfSecondary f) (scSecondaryText p) quote
  , middle (iconButton t (hCancelReply h) "ic_close" "Cancel reply")
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t

-- | Video streams of the friend and us.
peerStream, selfStream :: Text
peerStream = "peer"
selfStream = "self"

lastEntry :: Group -> Maybe GroupEntry
lastEntry g = case reverse (groupEntries g) of
  e : _ -> Just e
  []    -> Nothing

-- | Format a group entry preview for the chat list using 'uttered' for the
-- sender.
entryPreview :: (Member -> Text -> (Text, Text)) -> GroupEntry -> Text
entryPreview utter (GroupEntry _ what _) = case what of
  Said who kind body _ _
    | kind == Tox.MessageAction -> "* " <> by <> " " <> said
    | otherwise -> by <> ": " <> said
    where (by, said) = maybe ("You", shownText False body) (`utter` shownText False body) who
  SharedFile who file _ -> maybe "You" memberLabel who <> " shared " <> fromMaybe "a file" (groupFileName file)
  PrivateFrom who _ said -> memberLabel who <> " (privately): " <> shownText False said
  PrivateTo who _ said _ -> "You to " <> memberLabel who <> " (privately): " <> shownText False said
  other -> fromMaybe "" (noticeText other)

-- | Collapse consecutive join and leave notices from this threshold, because
-- mobile members reconnect frequently.
manyComings :: Int
manyComings = 3

-- | Describe who joined and who left, each once: "Alice, Bob and 3 others
-- joined; Carol left".
comings :: [Member] -> [Member] -> Text
comings came went = Text.intercalate "; " $
  [names came <> " joined" | not (null came)] ++ [names went <> " left" | not (null went)]
  where
    names ms = case map memberLabel (nubOrdOn memberKey ms) of
      [a]          -> a
      [a, b]       -> a <> " and " <> b
      [a, b, c]    -> a <> ", " <> b <> " and " <> c
      a : b : more -> a <> ", " <> b <> " and " <> Text.pack (show (length more)) <> " others"
      []           -> ""

phaseText :: GroupPhase -> Text
phaseText = \case
  Joining                         -> "Joining\x2026"
  InGroup                         -> ""
  Refused Tox.JoinFailFull        -> "Couldn't join: the group is full"
  Refused Tox.JoinFailBadPassword -> "Couldn't join: the password was wrong. Ask for a new invite."
  Refused Tox.JoinFailUnknown     -> "Couldn't join. Ask for a new invite."
  Gone                            -> "You left this group"
  Kicked                          -> "You were removed from this group"

-- | Get the status shown under a name.
statusName :: Tox.UserStatus -> Maybe Text
statusName = \case
  Tox.Away   -> Just "Away"
  Tox.Busy   -> Just "Busy"
  Tox.Online -> Nothing

roleName :: Tox.Role -> Maybe Text
roleName = \case
  Tox.Founder   -> Just "Founder"
  Tox.Moderator -> Just "Moderator"
  Tox.Observer  -> Just "Observer"
  Tox.User      -> Nothing

groupChat :: Env -> Handlers -> Model -> GroupId -> Group -> Widget
groupChat env h model gid@(GroupId chatKey) g = column $
  [ if not (Set.null (modelSelected model)) then selectionBar env h model else
    appBar t
      [ iconButton t (hBack h) "ic_arrow_back" "Back"
      , grow $ Tappable (hGroupDetails h gid) $ row
          [ middle (groupAvatar env 40 chatKey)
          , gap t 12
          , grow $ middle $ column
              [ maxLines 1 (label (sfHeading f) (scText p) (groupLabel g))
              , maxLines 1 (label (sfCaption f) (scSecondaryText p) subtitle)
              ]
          ]
      , iconButton t (hGroupDetails h gid) "ic_info" "About the group"
      ]
  , grow $ stack $
      Scrolled (hScrolled h) (modelJump model)
        (styled (\s -> s { wsPadding = Just (dp t 10), wsKeepAtEnd = Just True })
          (LazyColumn (entries Nothing (groupEntries g))))
      : [ styled (\s -> s { wsAlignSelf = Just SelfEnd, wsMargin = Just (dp t 12) }) $ column
            [ grow (text "")
            , Tappable (hJump h) $ Labelled (if modelUnseen model > 0 then "New messages: " <> Text.pack (show (modelUnseen model)) else "Latest messages") $ styled
                (\s -> s { wsBackgroundColor = Just (scSurface p), wsCorners = Just (rounded (dp t 24))
                         , wsPadding = Just (dp t 12) }) $
                label (sfBody f) (scText p) (if modelUnseen model > 0 then "\x2193 " <> Text.pack (show (modelUnseen model)) else "\x2193")
            ]
        | modelAway model ]
  ]
  ++ [ styled (\s -> s { wsAlignSelf = Just SelfCenter, wsPadding = Just (dp t 12) }) $
         label (sfSecondary f) (if groupPhase g == Joining then scSecondaryText p else scError p) (phaseText (groupPhase g))
     | groupPhase g /= InGroup ]
  ++ [ replyBar env h quote | groupPhase g `elem` [Joining, InGroup], Just quote <- [replied client (Client.GroupChat gid)] ]
  ++ [ styled (\s -> s { wsBackgroundColor = Just (scSurface p), wsPadding = Just (dp t 8)
                       , wsMargin = Just (dp t 8), wsCorners = Just (rounded (dp t 12)) }) $ row
         [ middle (icon "ic_reply")
         , gap t 8
         , grow $ middle $ label (sfSecondary f) (scError p) ("Privately to " <> memberLabel m)
         , middle (iconButton t (hEndPrivate h) "ic_close" "Cancel private message")
         ]
     | groupPhase g == InGroup, Just (_, m) <- [privateMember model g] ]
  ++
  [ row
      [ grow $ middle $ styled
          (\s -> s { wsBackgroundColor = Just (scSurface p), wsCorners = Just (rounded (dp t 28))
                   , wsPadding = Just (dp t 16), wsMargin = Just (dp t 8) })
          (maxLines 3 (input InputMultiline (hDraft h) "Message" (Map.findWithDefault "" gid (clientGroupDrafts client))))
      , middle $ Tappable (if writing then hSend h else hAttach h) $ Labelled (if writing then "Send" else "Attach") $ styled
          (\s -> s { wsBackgroundColor = Just (scAccentSoft p), wsCorners = Just (rounded (dp t 26))
                   , wsPadding = Just (dp t 14), wsMargin = Just (dp t 8) })
          (icon (if writing then "ic_send" else "ic_attach_file"))
      ]
  | groupPhase g `elem` [Joining, InGroup] ]
  where
    client = modelClient model
    t = envTheme env
    p = thColors t
    f = thFonts t
    -- Allow file transfers after joining.
    writing = not (Text.null (Text.strip (Map.findWithDefault "" gid (clientGroupDrafts client)))) || groupPhase g /= InGroup
    subtitle = case groupPhase g of
      InGroup -> let n = Map.size (groupMembers g) + 1
                 in memberCount n
      phase -> phaseText phase
    day = dayIn (envZone env) . entryTime
    entries _ [] = []
    entries before (e : es) =
      [ keyedItem (dayKey (day e)) $ styled (\s -> s { wsAlignSelf = Just SelfCenter, wsPadding = Just (dp t 8) }) $
          label (sfSecondary f) (scSecondaryText p) (dayHeading env (entryTime e))
      | fmap day before /= Just (day e) ]
      ++ case span (\x -> comingOrGoing x && day x == day e) (e : es) of
        (run, rest) | length run >= manyComings ->
          keyedItem (messageKey (entryId e)) (styled (\s -> s { wsAlignSelf = Just SelfCenter, wsPadding = Just (dp t 4) }) $
            label (sfCaption f) (scSecondaryText p) (comings [m | Arrived m <- map entryWhat run] [m | Departed m <- map entryWhat run]))
          : entries (listToMaybe (reverse run)) rest
        _ -> let first = maybe True (\b -> not (together b e)) before
             in keyedItem (messageKey (entryId e)) (held e (spaced t (first && bubbled e) (entry first e (maybe True (not . together e) (listToMaybe es)))))
          : entries (Just e) es
    bubbled x = case entryWhat x of
      Said {}        -> True
      SharedFile {}  -> True
      PrivateFrom {} -> True
      PrivateTo {}   -> True
      _              -> False
    -- Only member text messages.
    held e
      | isJust (entryText e) = selectable env model (hTapEntry h gid (entryId e)) (hHoldEntry h gid (entryId e)) (entryId e)
      | otherwise = id
    comingOrGoing x = case entryWhat x of
      Arrived _  -> True
      Departed _ -> True
      _          -> False
    -- Place the sender name above the first run message.
    entry first this lastOfRun = case entryWhat this of
          SharedFile who file _ ->
            let mine = isNothing who
                name = fromMaybe "A file" (groupFileName file)
                bubble = styled (bubbleStyle t mine True True)
                  . styled (\s -> s { wsBackgroundColor = Just (if mine then scAccentSoft p else scSurface p) }) . column
                heading = [ label (bold (sfCaption f)) (scAccent p) (maybe "You" memberLabel who) | first, not mine ]
            in bubble $ heading ++ case groupFileData file of
              Just a | attachmentState a == Complete, isPicture (attachmentPath a) || isJust (envDecoded env (attachmentPath a)) ->
                [ styled (\s -> s { wsWidth = Just pictureWidth, wsHeight = Just (pictureHeight (attachmentPath a)), wsCorners = Just (rounded (dp t 12)) }) $
                    Image ImageConfig
                      { icSource = maybe (ImageFile (attachmentPath a)) ImageData (envDecoded env (attachmentPath a))
                      , icScaleType = ScaleFill }
                , stamp mine (Just Delivered) (entryTime this) ]
              attachment ->
                [ row $
                    [ middle $ styled (\s -> s { wsWidth = Just (dp t 36), wsHeight = Just (dp t 36) }) (icon "ic_insert_drive_file")
                    , gap t 8
                    , middle $ styled (\s -> s { wsMaxWidth = Just (thScreenWidth t * 0.5) }) $ column $
                        maxLines 2 (label (sfBody f) (onBubble p mine) name)
                          : [ label (sfCaption f) (fadedOnBubble p mine) (groupFileStatus mine file a) | Just a <- [attachment] ]
                          -- Nothing from a member downloads until asked for.
                          ++ [ primaryButton "Download" (hGroupFile h gid (groupFileId file))
                             | not mine, Just a <- [attachment], attachmentState a `elem` [Waiting, Interrupted] ]
                          ++ [ button "Pause" (hPauseGroupFile h gid (groupFileId file))
                             | not mine, Just a <- [attachment], attachmentState a == Moving ]
                    ]
                    ++ [gap t 8, stamp mine (fileMark =<< attachment) (entryTime this)] ]
          Said who kind body delivery _ ->
            let mine = isNothing who
                (by, said) = maybe ("You", shownText False body) (`utter` shownText False body) who
            in styled (bubbleStyle t mine first lastOfRun)
              . styled (\s -> s { wsBackgroundColor = Just (if mine then scAccentSoft p else scSurface p) }) $ column $
              [ label (bold (sfCaption f)) (scAccent p) by | first, not mine ]
              ++
              [ row $
                  styled (\s -> s { wsMaxWidth = Just (thScreenWidth t * 0.6) })
                    (label (sfBody f) (onBubble p mine) (if kind == Tox.MessageAction then "* " <> by <> " " <> said else said))
                  : concat [ [gap t 8, stamp mine (Just delivery) (entryTime this)] | lastOfRun ]
              ]
          PrivateFrom who _ said -> privately False ("Privately from " <> memberLabel who) (shownText False said) Delivered
          PrivateTo who _ said delivery -> privately True ("Privately to " <> memberLabel who) (shownText False said) delivery
          _ -> styled (\s -> s { wsAlignSelf = Just SelfCenter, wsPadding = Just (dp t 4) }) $
                 label (sfCaption f) (scSecondaryText p) (entryPreview utter this)
      where
        privately mine heading said delivery = styled (bubbleStyle t mine True True)
          . styled (\s -> s { wsBackgroundColor = Just (if mine then scAccentSoft p else scSurface p) }) $ column
          [ label (bold (sfCaption f)) (scError p) heading
          , row [ styled (\s -> s { wsMaxWidth = Just (thScreenWidth t * 0.6) }) (label (sfBody f) (onBubble p mine) said)
                , gap t 8, stamp mine (Just delivery) (entryTime this) ]
          ]
    utter = uttered (clientProfile client) g
    pictureWidth = thScreenWidth t * 0.6
    pictureHeight path = case envPictureSize env path of
      Just (across, down) | across > 0 -> min (pictureWidth * 4 / 3) (pictureWidth * fromIntegral down / fromIntegral across)
      _ -> pictureWidth * 3 / 4
    -- Runs as in chats. Relayed messages run by the name relayed.
    together a b = case (entryWhat a, entryWhat b) of
      (Said x _ tx _ _, Said y _ ty _ _) -> fmap memberKey x == fmap memberKey y && fmap (author tx) x == fmap (author ty) y
                                        && day a == day b && diffUTCTime (entryTime b) (entryTime a) < 180
      _ -> False
    author body m = fst (utter m body)
    stamp mine delivery time = styled (\s -> s { wsAlignSelf = Just SelfEnd }) $ row $
      label (sfCaption f) (fadedOnBubble p mine) (localTime env (clockFormat env) time)
        : concat [ [gap t 3, styled (\s -> s { wsWidth = Just (dp t 14), wsHeight = Just (dp t 14) })
                      (icon (if d == Pending then "ic_schedule" else "ic_done"))]
                 | mine, Just d <- [delivery] ]
    -- Our file went when it's complete. A file that failed gets no mark.
    fileMark a = case attachmentState a of
      Complete -> Just Delivered
      Moving   -> Just Pending
      Waiting  -> Just Pending
      _        -> Nothing

groupDetails :: Env -> Handlers -> Model -> GroupId -> Group -> Widget
groupDetails env h model gid@(GroupId chatKey) g = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) (capitalised (kindName (groupKind g))))]
  , grow $ scrollColumn $
      [ gap t 24
      , middle (groupAvatar env 80 chatKey)
      , gap t 12
      , middle (label (fontOfSize 24) (scText p) (groupLabel g))
      ]
      ++ [ middle (padded t 4 (label (sfSecondary f) (scSecondaryText p) (groupTopic g))) | not (Text.null (groupTopic g)) ]
      ++ [ middle (padded t 4 (label (sfSecondary f) (scSecondaryText p) (phaseText (groupPhase g)))) | groupPhase g /= InGroup ]
      ++ [ middle (padded t 4 (label (sfSecondary f) (scError p) notice)) | Just notice <- [modelNotice model] ]
      ++
      [ gap t 16
      , Tappable (hMuteGroup h gid) $ padded t 16 $ row
          [ middle (icon (if silent then "ic_notifications_off" else "ic_notifications"))
          , gap t 24
          , grow $ middle $ column $
              label (sfBody f) (scText p) (if silent then "Unmute notifications" else "Mute notifications")
                : [label (sfCaption f) (scSecondaryText p) until' | silent, Just until' <- [mutedUntil env (groupMute g)]]
          ]
      ]
      ++ [ switchRow env (hToggleMentions h gid) (Just "ic_notifications") "Still notify me of mentions" Nothing (groupMentions g)
         | silent ]
      -- Conferences can't share files.
      ++ [ Tappable (hGroupPictures h gid) $ padded t 16 $ row
             [ middle (icon "ic_image")
             , gap t 24
             , grow $ middle $ column
                 [ label (sfBody f) (scText p) "Send pictures"
                 , label (sfCaption f) (scSecondaryText p) $ maybe "As they are" (("As " <>) . formatName) (pictureFormat =<< groupPictures g)
                 ]
             ]
         | groupKind g == NgcGroup ]
      ++
      [ Tappable (hInviteFriends h gid) $ padded t 16 $ row
          [ middle (icon "ic_add")
          , gap t 24
          , grow (middle (label (sfBody f) (scText p) "Invite friends"))
          ]
      | groupPhase g == InGroup ]
      -- Conferences only have a title.
      ++
      [ Tappable (hEditTopic h gid) $ padded t 16 $ row
          [ middle (icon "ic_edit")
          , gap t 24
          , grow (middle (label (sfBody f) (scText p) "Change topic"))
          ]
      | groupKind g == NgcGroup, editable ]
      ++ [ padded t 16 (label (sfSecondary f) (scSecondaryText p) audioNote) | groupKind g == AudioConference ]
      ++
      [ padded t 16 $ row
          [ grow $ middle $ column
              [ label (sfBody f) (scText p) (if groupKind g == NgcGroup then "Chat ID" else "Conference ID")
              , label (monospace (sfCaption f)) (scSecondaryText p) chatKey
              ]
          , middle (iconButton t (hCopyChatId h gid) "ic_content_copy" "Copy ID")
          ]
      ]
      ++ concat
      [ divider t
        : padded t 16 (label (sfSecondary f) (scAccent p) (memberCount (length members + 1)))
        : person (ownKey model) "You" (groupSelfRole g) Nothing
        : [ Tappable (hMember h gid n)
              (person (memberKey m) (memberLabel m) (Map.lookup n (groupRoles g)) (Map.lookup n (groupStatuses g)))
          | (n, m) <- members ]
      | groupPhase g == InGroup ]
      ++ [divider t]
      ++ relaying
      ++
      [ Tappable (hGroupSettings h gid) $ padded t 16 $ row
          [ middle (icon "ic_edit")
          , gap t 24
          , grow (middle (label (sfBody f) (scText p) "Group settings"))
          ]
      | groupPhase g == InGroup, groupSelfRole g == Just Tox.Founder, groupKind g == NgcGroup ]
      ++
      [ Tappable (hLeaveGroup h gid) $ padded t 16 $ row
          [ middle (icon "ic_exit_to_app")
          , gap t 24
          , grow (middle (label (sfBody f) (scError p) ("Leave " <> kindName (groupKind g))))
          ]
      | groupPhase g `elem` [Joining, InGroup] ]
      ++
      [ Tappable (hDeleteGroup h gid) $ padded t 16 $ row
          [ middle (icon "ic_delete")
          , gap t 24
          , grow (middle (label (sfBody f) (scError p) "Delete chat"))
          ]
      ]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    silent = groupMuted (envNow env) g
    editable = groupPhase g == InGroup && groupMayTopic g
    senders = relayCounts g
    relaying = case groupRelayBot g of
      Just bot ->
        padded t 16 (label (sfSecondary f) (scAccent p) ("Relayed by " <> maybe "the bot" memberLabel (lookup bot [(memberKey m, m) | (m, _, _) <- senders])))
          : [ padded t 16 $ row
                [ grow (middle (label (sfBody f) (scText p) name))
                , middle (label (sfCaption f) (scSecondaryText p) (listTime env time))
                ]
            | (name, time) <- relayedThrough (clientProfile (modelClient model)) g ]
          ++ [ Tappable (hStopRelay h gid) $ padded t 16 $ row
                 [ middle (icon "ic_close")
                 , gap t 24
                 , grow (middle (label (sfBody f) (scText p) "Stop showing names from the relay bot"))
                 ] ]
      Nothing ->
        [ Tappable (hRelayBot h gid) $ padded t 16 $ row
            [ middle (icon "ic_group")
            , gap t 24
            , grow $ middle $ column
                [ label (sfBody f) (scText p) "Show names from a relay bot"
                , label (sfCaption f) (scSecondaryText p) "For a bot that carries messages from elsewhere as \"<name> text\""
                ]
            ]
        | any (\(_, relays, _) -> relays > 0) senders ]
    members = sortOn (\(n, m) -> (Map.findWithDefault Tox.User n (groupRoles g), Text.toCaseFold (memberLabel m)))
      (Map.toList (groupMembers g))
    person key name role status = padded t 12 $ row $
      [ middle (avatar env 40 key Nothing)
      , gap t 16
      , grow $ middle $ column $
          label (sfBody f) (scText p) name : [label (sfCaption f) (scSecondaryText p) s | Just s <- [statusName =<< status]]
      ]
      ++ [ middle (label (sfCaption f) (scSecondaryText p) r) | Just r <- [roleName =<< role] ]

groupSettingsScreen :: Env -> Handlers -> Model -> GroupId -> Group -> Widget
groupSettingsScreen env h model gid g = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "Group settings")]
  , grow $ scrollColumn $ case groupSettings g of
      Nothing -> [padded t 16 (label (sfSecondary f) (scSecondaryText p) "Tox doesn't have the group's settings yet")]
      Just current ->
        [ switchRow env (hPrivacy h gid) Nothing "Private"
            (Just (if Tox.groupPrivate current then "Friends join when invited" else "Anyone with its chat ID can join"))
            (Tox.groupPrivate current)
        , switchRow env (hTopicLock h gid) Nothing "Topic locked" (Just "Only moderators may change the topic")
            (Tox.groupTopicLock current)
        , Tappable (hVoice h gid) $ padded t 16 $ column
            [label (sfBody f) (scText p) "Who may speak", label (sfCaption f) (scSecondaryText p) (voiceName (Tox.groupVoice current))]
        , padded t 16 $ column $
            [ label (sfCaption f) (scAccent p) "Most members"
            , input InputNumber (hPeerLimit h) "" (modelPeerLimit model)
            , label (sfCaption f) (scAccent p) "Password"
            , input InputPassword (hGroupPassword h) "" (modelGroupPassword model)
            , label (sfCaption f) (scSecondaryText p) "None if empty"
            ]
            ++ [label (sfCaption f) (scError p) notice | Just notice <- [modelNotice model]]
        , styled (\s -> s { wsAlignSelf = Just SelfEnd, wsPadding = Just (dp t 16) }) $
            row [primaryButton "Save" (hApplyGroupSettings h)]
        ]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t

voiceName :: Tox.Voice -> Text
voiceName = \case
  Tox.VoiceAll        -> "Everyone but observers"
  Tox.VoiceModerators -> "Moderators"
  Tox.VoiceFounder    -> "The founder"

founding :: Env -> Handlers -> Model -> Widget
founding env h model = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "New group")]
  , grow $ scrollColumn $
      [ padded t 16 $ column $
          [ label (sfCaption f) (scAccent p) "Name"
          , input InputText (hGroupName h) "" (modelGroupName model)
          ]
          ++ [ label (sfCaption f) (scError p) err
             | Just err <- [ if Text.null (modelGroupName model) then modelNotice model
                             else foundingError (modelFounding model) (modelGroupName model) ] ]
      ]
      ++ map choice [minBound .. maxBound]
      ++
      [ styled (\s -> s { wsAlignSelf = Just SelfEnd, wsPadding = Just (dp t 16) }) $
          row [primaryButton "Create" (hFound h)]
      ]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    choice kind = Tappable (hFounding h kind) $ padded t 16 $ row
      [ middle (icon (if modelFounding model == kind then "ic_radio_button_checked" else "ic_radio_button_unchecked"))
      , gap t 24
      , grow $ middle $ column [label (sfBody f) (scText p) title, label (sfCaption f) (scSecondaryText p) about]
      ]
      where
        (title, about) = case kind of
          PrivateGroup  -> ("Private group", "Friends join when you invite them")
          PublicGroup   -> ("Public group", "Anyone with its chat ID can join")
          NewConference -> ("Conference", "For friends whose apps have no groups")

joinGroup :: Env -> Handlers -> Model -> Widget
joinGroup env h model = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "Join a public group")]
  , padded t 16 $ column $
      [ label (sfCaption f) (scAccent p) "Chat ID"
      , input InputText (hChatId h) "" (modelChatId model)
      ]
      ++ [label (sfCaption f) (scError p) err | Just err <- [chatIdError (modelChatId model)]]
      ++
      [ label (sfCaption f) (scAccent p) "Password"
      , input InputPassword (hPassword h) "" (modelPassword model)
      , label (sfCaption f) (scSecondaryText p) "Only if the group has one."
      ]
  , styled (\s -> s { wsAlignSelf = Just SelfEnd, wsPadding = Just (dp t 16) }) $
      row [primaryButton "Join" (hJoinPublic h)]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t

-- | The friends to invite. Only online friends show, because Tox can only
-- invite those.
inviteFriends :: Env -> Handlers -> Model -> GroupId -> Group -> Widget
inviteFriends env h model gid g = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) ("Invite to " <> groupLabel g))]
  , grow $ scrollColumn $
      [ padded t 16 (label (sfSecondary f) (scText p) notice) | Just notice <- [modelNotice model] ]
      ++ (if null online then [padded t 16 (label (sfSecondary f) (scSecondaryText p) "No friends are online")] else map friend online)
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    online = [ (cid, c) | (cid, c) <- contactOrder (modelClient model), contactOnline c ]
    friend (cid@(ContactId key), c) = Tappable (hInviteFriend h gid cid) $ padded t 14 $ row
      [ middle (avatar env 48 key (Just (contactPresence c)))
      , gap t 16
      , grow (middle (label (sfBody f) (scText p) (contactLabel cid c)))
      ]

-- | The topic screen. Tox may refuse the topic (the founder can lock it to
-- moderators).
topicScreen :: Env -> Handlers -> Model -> Group -> Widget
topicScreen env h model g = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "Topic")]
  , padded t 16 $ column
      [ label (sfCaption f) (scAccent p) (groupName g)
      , input InputMultiline (hTopic h) "" (modelTopic model)
      ]
  , styled (\s -> s { wsAlignSelf = Just SelfEnd, wsPadding = Just (dp t 16) }) $
      row [primaryButton "Save" (hApplyTopic h)]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t

-- | Prompt for the group password up front. Tox validates the password after
-- accepting the single-use invite.
inviteScreen :: Env -> Handlers -> Model -> ContactId -> GroupId -> Invite -> Widget
inviteScreen env h model cid gid@(GroupId chatKey) invite = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "Invite")]
  , grow $ scrollColumn $
      [ gap t 24
      , middle (groupAvatar env 80 chatKey)
      , gap t 12
      , middle (label (fontOfSize 24) (scText p) (inviteLabel invite))
      , middle (padded t 4 (label (sfSecondary f) (scSecondaryText p) (friend <> " invited you to " <> article (kindName (inviteKind invite)))))
      ]
      -- Conferences have no password.
      ++ [ padded t 16 $ column
             [ label (sfCaption f) (scAccent p) "Password"
             , input InputPassword (hPassword h) "" (modelPassword model)
             , label (sfCaption f) (scSecondaryText p) "Only if the group has one. A wrong one needs a new invite."
             ]
         | inviteKind invite == NgcGroup ]
      ++ [ padded t 16 (label (sfSecondary f) (scSecondaryText p) audioNote) | inviteKind invite == AudioConference ]
      ++
      [ styled (\s -> s { wsAlignSelf = Just SelfEnd, wsPadding = Just (dp t 16) }) $ row
          [ button "Decline" (hDecline h cid gid)
          , gap t 8
          , primaryButton "Join" (hJoin h cid gid)
          ]
      ]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    friend = maybe "A friend" (contactLabel cid) (Map.lookup cid (clientContacts (modelClient model)))

memberCount :: Int -> Text
memberCount n = Text.pack (show n) <> (if n == 1 then " member" else " members")

audioNote :: Text
audioNote = "Its audio isn't played: you take part by text."

article :: Text -> Text
article noun = (if Text.take 1 noun `elem` ["a", "e", "i", "o", "u"] then "an " else "a ") <> noun

-- | Format the mute expiry time. Include the date unless the mute ends today.
mutedUntil :: Env -> Maybe Mute -> Maybe Text
mutedUntil env = \case
  Just (MutedUntil end) -> Just ("Muted until " <> listTime env end <> clock end)
  _                     -> Nothing
  where
    clock end
      | listTime env end == localTime env (clockFormat env) end = ""
      | otherwise = ", " <> localTime env (clockFormat env) end

-- | Over all screens while the call is hidden, also in other profiles. A tap
-- brings it back.
callBanner :: Env -> Action -> Call -> Widget
callBanner env returning c = Tappable returning $
  styled (\s -> s { wsBackgroundColor = Just onlineColour, wsPadding = Just (dp t 12) }) $ row $
    case callPhase c of
      -- This banner handles ringing calls from another profile.
      Ringing       -> [grow (label (sfBody f) white "Incoming call")]
      Talking since -> [grow returnTo, label (sfBody f) white (duration (round (diffUTCTime (envNow env) since)))]
      _             -> [grow returnTo, label (sfBody f) white "Calling\x2026"]
  where
    returnTo = label (sfBody f) white "Return to the call"
    t = envTheme env
    f = thFonts t
    white = Color 0xff 0xff 0xff 0xff

-- | Render the full-screen call overlay. Display remote video or the friend
-- name plus a corner self-view.
callScreen :: Env -> Handlers -> Call -> PhoneCall -> Contact -> Maybe Text -> Widget
callScreen env h c phone contact notice = styled (\s -> s { wsBackgroundColor = Just (scSurface p) }) $ column
  [ grow $ stack $
      ( if peerVideo
          then styled (\s -> s { wsAlignSelf = Just SelfStretch }) (video peerStream ScaleFill)
          else column $
            [ grow (text "")
            , middle (avatar env 120 key Nothing)
            , gap t 24
            , middle (label (fontOfSize 28) (scText p) (contactLabel (callContact c) contact))
            , gap t 8
            , middle (label (sfBody f) (scSecondaryText p) status)
            ]
            ++ [ middle (styled (\s -> s { wsPadding = Just (dp t 16) }) (label (sfSecondary f) (scError p) n)) | Just n <- [notice] ]
            ++ [ grow (text "") ] )
      -- Overlay name and timer on remote video.
      : [ styled (\s -> s { wsAlignSelf = Just SelfStretch }) $ column
            [ middle $ styled
                (\s -> s { wsBackgroundColor = Just scrim, wsCorners = Just (rounded (dp t 20))
                         , wsPadding = Just (dp t 12), wsMargin = Just (dp t 16) }) $ column
                [ middle (label (fontOfSize 20) white (contactLabel (callContact c) contact))
                , middle (label (sfSecondary f) white status)
                ]
            , grow (text "")
            ]
        | peerVideo ]
      ++ [ styled (\s -> s { wsWidth = Just (dp t 108), wsHeight = Just (dp t 144), wsMargin = Just (dp t 16)
                          , wsAlignSelf = Just SelfEnd, wsCorners = Just (rounded (dp t 12)) })
             (video selfStream ScaleFill)
        | talking && callCamera c && not relayed ]
      ++ [ styled (\s -> s { wsAlignSelf = Just SelfStart, wsMargin = Just (dp t 8) })
             (iconButton t (hHideCall h) "ic_keyboard_arrow_down" "Hide call")
        | callPhase c /= Ringing ]
  , padded t 32 $ row [grow (column [middle b]) | b <- buttons]
  ]
  where
    talking = case callPhase c of
      Talking _ -> True
      _         -> False
    -- A linked device owns this call. We only relay audio.
    relayed = isJust (callDevice c)
    peerVideo = talking && callPeerVideo c && not relayed
    white = Color 0xff 0xff 0xff 0xff
    video stream scale = Image ImageConfig { icSource = ImageStream stream, icScaleType = scale }
    t = envTheme env
    p = thColors t
    f = thFonts t
    ContactId key = callContact c
    status = case callPhase c of
      _ | relayed, Talking since <- callPhase c -> "On a linked device (" <> duration (round (diffUTCTime (envNow env) since)) <> ")"
        | relayed -> "Calling from a linked device\x2026"
      Calling -> "Calling\x2026"
      Ringing | callPeerVideo c -> "Incoming video call"
              | otherwise -> "Incoming voice call"
      Talking since -> duration (round (diffUTCTime (envNow env) since))
    buttons = case callPhase c of
      _ | relayed -> [roundButton t (scError p) (hHangUp h) "ic_call_end" "Hang up"]
      Ringing ->
        [ roundButton t (scError p) (hHangUp h) "ic_call_end" "Hang up"
        , roundButton t onlineColour (hAnswer h False) "ic_call" "Answer"
        , roundButton t onlineColour (hAnswer h True) "ic_videocam" "Answer with video"
        ]
      _ ->
        -- Hide the route button on single-output devices.
        [ routeButton | length (callRoutes phone) > 1 ]
        ++ [ if callCamera c
               then roundButton t (toggled True) (hCamera h) "ic_videocam" "Turn camera off"
               else roundButton t (toggled False) (hCamera h) "ic_videocam_off" "Turn camera on" ]
        ++ [ roundButton t (scSurface p) (hFlipCamera h) "ic_flip_camera" "Switch camera" | callCamera c ]
        ++
        [ if callMuted c
            then roundButton t (toggled True) (hMute h) "ic_mic_off" "Unmute"
            else roundButton t (toggled False) (hMute h) "ic_mic" "Mute"
        , roundButton t (scError p) (hHangUp h) "ic_call_end" "Hang up"
        ]
    toggled on = if on then scAccentSoft p else scSurface p
    routeButton
      | length (callRoutes phone) <= 2 = roundButton t (toggled (callRoute phone == Speaker)) (hRoute h) "ic_volume_up" "Speaker"
      | otherwise = uncurry (roundButton t (scSurface p) (hRoute h)) $ case callRoute phone of
          Earpiece  -> ("ic_call", "Earpiece")
          Speaker   -> ("ic_volume_up", "Speaker")
          Wired     -> ("ic_headset", "Headset")
          Bluetooth -> ("ic_bluetooth", "Bluetooth")

-- | Generate stable row keys to preserve scroll position when loading history.
-- Message keys use message IDs and day headings use negative day numbers to
-- prevent collisions.
messageKey :: MessageId -> Int
messageKey (MessageId bytes) = BS.foldl' (\n b -> n * 256 + fromIntegral b) 0 (BS.take 7 bytes)

dayKey :: Day -> Int
dayKey = negate . (+ 1) . fromIntegral . toModifiedJulianDay

-- | Check by file extension whether a file renders inline as a picture.
isPicture :: FilePath -> Bool
isPicture path = map toLower (takeExtension path) `elem` [".jpg", ".jpeg", ".png", ".gif", ".webp", ".bmp"]

fileStatus :: Bool -> Attachment -> Text
fileStatus mine file = byteSize (attachmentSize file) <> ", " <> case attachmentState file of
  Waiting | mine      -> "Waiting"
          | otherwise -> "Offered"
  Moving -> Text.pack (show (percent (attachmentDone file) (attachmentSize file))) <> "%"
  Complete -> if mine then "Sent" else "Received"
  Interrupted -> "Paused until they're back online"
  Cancelled -> if mine then "Not sent" else "Not received"
  where
    percent done total = if total == 0 then 100 else done * 100 `div` total

-- | Format a group file status. Local files show 'Moving' while hashing. Paused
-- downloads wait for the user rather than a peer reconnecting.
groupFileStatus :: Bool -> GroupFile -> Attachment -> Text
groupFileStatus mine file a = case attachmentState a of
  Moving | mine -> byteSize (attachmentSize a) <> ", Preparing"
         | groupFileRate file > 0 -> fileStatus mine a <> " (" <> byteSize (floor (groupFileRate file)) <> "/s)"
  Interrupted -> byteSize (attachmentSize a) <> ", Paused"
  _ -> fileStatus mine a

-- | Format a byte size in the largest unit that keeps it at least 1.
byteSize :: Word64 -> Text
byteSize bytes = case dropWhile ((> fromIntegral bytes) . fst) units of
  (scale, unit) : _ | scale > 1 -> Text.pack (showFFloat (Just 1) (fromIntegral bytes / scale) "") <> " " <> unit
  _ -> Text.pack (show bytes) <> " B"
  where
    units = [(1024 ^ (3 :: Int), "GB"), (1024 ^ (2 :: Int), "MB"), (1024, "KB"), (1 :: Double, "B")]

profile :: Env -> Handlers -> Model -> Widget
profile env h model = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "Profile")]
  , grow $ scrollColumn . pure $ padded t 16 $ column $
      [ middle $ Tappable (hPickAvatar h) $ Labelled "Choose picture" (avatar env 96 (ownKey model) Nothing)
      , gap t 8
      , middle $ row $
          button "Choose picture" (hPickAvatar h)
            : [ styled (\s -> s { wsMargin = Just (dp t 4) }) (button "Remove" (hRemoveAvatar h))
              | isJust (profileAvatar (clientProfile client)) ]
      , gap t 16
      , centred (label (sfBody f) (scText p) "Nickname")
      , input InputText (hNickname h) "Nickname" (modelNickname model)
      , centred (label (sfBody f) (scText p) "Status message")
      , input InputText (hStatus h) "Status message" (modelStatus model)
      , Tappable (hAway h) $ padded t 12 $ row
          [ middle (icon (if profileAway current == Tox.Online then "ic_online_prediction" else "ic_schedule"))
          , gap t 24
          , grow $ middle $ column
              [label (sfBody f) (scText p) "Status", label (sfCaption f) (scSecondaryText p) (awayName (profileAway current))]
          ]
      ]
      ++ concat
      [ [ centred (label (sfBody f) (scText p) "This device's name")
        , input InputText (hDeviceName h) "This device's name" (modelDeviceName model)
        , centred (label (sfCaption f) (scSecondaryText p) "The account's other devices show this device by it.")
        ]
      | isJust (clientLinked client) ]
      ++ [label (sfCaption f) (scError p) err | Just err <- [profileError (modelNickname model) (modelStatus model) (modelDeviceName model)]]
      ++
      [ styled (\s -> s { wsAlignSelf = Just SelfCenter, wsMargin = Just (dp t 12) }) $
          button (if applied then "Applied" else "Apply changes") (hApplyProfile h)
      , row
          [ grow $ middle $ column
              [ label (sfBody f) (scText p) "Tox ID"
              , label (monospace (sfSecondary f)) (scSecondaryText p) (profileToxId current)
              ]
          , middle (iconButton t (hCopyToxId h) "ic_content_copy" "Copy Tox ID")
          ]
      , gap t 16
      , middle $ styled (\s -> s { wsWidth = Just (dp t 200), wsHeight = Just (dp t 200) }) $
          Image ImageConfig { icSource = ImageData (envQr env), icScaleType = ScaleFit }
      , gap t 16
      , gap t 16
      , middle (button "Export profile (.tox)" (hExport h))
      , middle (label (sfCaption f) (scSecondaryText p) "The file holds your secret key: keep it safe.")
      ]
      ++ concat
      [ [gap t 16, middle (button "Linked devices" (hOpenDevices h))]
      | isNothing (clientLinked client) ]
      ++
      [ gap t 16
      , middle (label (sfCaption f) (scSecondaryText p) ("hTox " <> version))
      ]
  ]
  where
    client = modelClient model
    t = envTheme env
    p = thColors t
    f = thFonts t
    current = clientProfile client
    applied = Text.strip (modelNickname model) == profileNickname current
      && Text.strip (modelStatus model) == profileStatus current
      && maybe True ((== Text.strip (modelDeviceName model)) . Linked.deviceName (modelDevice model)) (clientLinked client)

-- | Choose which profiles go in the backup.
backup :: Env -> Handlers -> Model -> Widget
backup env h model = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "Back up profiles")]
  , grow $ scrollColumn $
      [ padded t 16 (label (sfSecondary f) (scError p) notice) | Just notice <- [modelNotice model] ]
      ++ map account (modelProfiles model)
      ++ [ padded t 16 $ label (sfCaption f) (scSecondaryText p)
             "Chats, contacts and keys, without the files. The backup isn't encrypted: keep it safe."
         | not (null (modelProfiles model)) ]
      ++ [ styled (\s -> s { wsAlignSelf = Just SelfEnd, wsPadding = Just (dp t 16) }) $
             row [button "Back up" (hBackUp h)]
         | not (Set.null (modelBackup model)) ]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    account a = Tappable (hToggleBackup h (accountId a)) $ padded t 16 $ row
      [ middle (icon (if Set.member (accountId a) (modelBackup model) then "ic_check_box" else "ic_check_box_outline_blank"))
      , gap t 24
      , grow $ middle $ column
          [label (sfBody f) (scText p) (accountName a), label (monospace (sfCaption f)) (scSecondaryText p) (Text.take 8 (accountKey a))]
      ]

-- | Render runtime CPU and memory diagnostics: busiest lanes, threads, hTox and
-- Tox state and call metrics.
debugScreen :: Env -> Handlers -> Model -> Widget
debugScreen env h model = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "Debug")]
  , grow $ scrollColumn $ export : line ("Database version " <> Text.pack (show (envSchema env)))
      : [line ("Graphics: " <> envGraphics env) | not (Text.null (envGraphics env))]
      ++ [line ("Tox library: " <> toxcoreName (envToxcore env))] ++ case modelDebug model of
      Nothing -> [line "Measuring\x2026"]
      Just r -> concat
        [ heading "Memory" : maybe [line "The runtime keeps no statistics without -T."] memory (Debug.reportRuntime r)
        , heading ("Time in the last " <> Text.pack (show Lanes.windowSeconds) <> " s") : map lane (busiest r)
        , heading "Threads" : [ line (name <> " (" <> status <> ")" <> times n) | ((name, status), n) <- Map.toList (Debug.reportThreads r) ]
        , heading "hTox holds" : held
        , heading "Tox holds" : map size (filter ((> 0) . Tox.sizeCount) (Debug.reportSizes r))
        , heading "Traffic since Tox started" : map traffic (sortOn (negate . Tox.countBytes . snd) (Debug.reportTraffic r))
        , [ heading "Calls" | not (null (Debug.reportCalls r)) ] ++ map (line . Debug.callText) (Debug.reportCalls r)
        ]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    heading = padded t 16 . label (sfBody f) (scAccent p)
    line = padded t 8 . label (sfSecondary f) (scText p)
    -- Export 10-second samples from the last 30 minutes.
    export = styled (\s -> s { wsAlignSelf = Just SelfEnd, wsPadding = Just (dp t 16) }) $
      row [button "Export" (hExportDebug h)]
    memory rt =
      [ line ("Heap " <> mb (Debug.rtLiveBytes rt) <> " after the last GC, at most " <> mb (Debug.rtMaxLive rt) <> " after a major one")
      , line (Text.pack (show (Debug.rtGcs rt)) <> " GCs (" <> Text.pack (show (Debug.rtMajorGcs rt)) <> " major), "
              <> percent (Debug.rtGcCpu rt) (Debug.rtGcCpu rt + Debug.rtMutatorCpu rt) <> " of CPU, "
              <> seconds (Debug.rtGcElapsed rt) <> " of " <> seconds (Debug.rtElapsed rt) <> " running")
      ]
    busiest r = sortOn (negate . Tox.laneTotal . snd) $ Map.toList (Debug.reportApp r) ++ Map.toList (Debug.reportTox r)
    lane (name, l) = line $ name <> ": " <> millis (Tox.laneTotal l) <> times (Tox.laneCount l) <> ", worst " <> millis (Tox.laneWorst l)
    times n = if n == 1 then "" else " \x00d7" <> Text.pack (show n)
    held = [ line (name <> ": " <> Text.pack (show n)) | (name, n) <- clientHolds (modelClient model) ]
    traffic (what, c) = line $
      Tox.countedName what <> ": " <> Text.pack (show (Tox.countTimes c)) <> ", " <> kb (Tox.countBytes c)
    kb b = Text.pack (show (b `div` 1024)) <> " KB"
    size s = padded t 8 $ label (sfSecondary f) (if Tox.overLimit s then scError p else scText p) $
      Tox.sizeName s <> ": " <> Text.pack (show (Tox.sizeCount s)) <> maybe "" ((" of " <>) . Text.pack . show) (Tox.sizeLimit s)
    mb b = Text.pack (show (b `div` 1048576)) <> " MB"
    millis n = Text.pack (showFFloat (Just 1) (fromIntegral n / 1e6 :: Double) "") <> " ms"
    seconds n = Text.pack (showFFloat (Just 1) (fromIntegral n / 1e9 :: Double) "") <> " s"
    percent a b = Text.pack (show (if b == 0 then 0 else a * 100 `div` b)) <> "%"

-- | Select, create or import profiles from another client.
profiles :: Env -> Handlers -> Model -> Widget
profiles env h model = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "Profiles")]
  , grow $ scrollColumn $
      [ padded t 16 (label (sfSecondary f) (scError p) notice) | Just notice <- [modelNotice model] ]
      ++ map account (modelProfiles model)
      ++ [ divider t
         , choice (hNewProfile h) "ic_add" "New profile"
         , choice (hImportProfile h) "ic_insert_drive_file" "Take a profile from a .tox file"
         , choice (hOpenBackup h) "ic_exit_to_app" "Back up profiles"
         , choice (hRestore h) "ic_insert_drive_file" "Restore profiles from a backup"
         , choice (hOpenLink h) "ic_link" "Link to an account on another device"
         ]
  ]
  where
    client = modelClient model
    t = envTheme env
    p = thColors t
    f = thFonts t
    account a
      | accountId a == clientProfileId client = padded t 16 $ row
          [ middle (avatar env 48 (ownKey model) Nothing)
          , gap t 16
          , grow $ middle $ column
              [ label (sfBody f) (scAccent p) (profileNickname (clientProfile client))
              , label (monospace (sfCaption f)) (scSecondaryText p) (Text.take 8 (ownKey model))
              ]
          ]
      | otherwise = Tappable (hSwitchProfile h (accountId a)) $ padded t 16 $ row
          [ middle (avatar env 48 (accountKey a) Nothing)
          , gap t 16
          , grow $ middle $ column
              [ label (sfBody f) (scText p) (accountName a)
              , label (monospace (sfCaption f)) (scSecondaryText p) (Text.take 8 (accountKey a))
              ]
          , middle (iconButton t (hDeleteProfile h (accountId a)) "ic_delete" "Delete profile")
          ]
    choice action name caption = Tappable action $ padded t 16 $ row
      [middle (icon name), gap t 24, grow (middle (label (sfBody f) (scText p) caption))]

-- | Pair with an account on another home device using the displayed pairing
-- link.
linking :: Env -> Handlers -> Model -> Widget
linking env h model = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "Link an account")]
  , padded t 16 $ column $
      [ label (sfSecondary f) (scText p) "The other device runs the account on Tox, and this one shows its chats. On it, ask for a pairing link, then paste it here."
      , gap t 16
      , label (sfCaption f) (scAccent p) "Pairing link"
      , input InputText (hLinkEdited h) "tox:…?pair=…" (modelLink model)
      ]
      ++ [label (sfCaption f) (scError p) err | Just err <- [modelNotice model]]
  , styled (\s -> s { wsAlignSelf = Just SelfEnd, wsPadding = Just (dp t 16) }) $
      row [button "Link" (hLink h)]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t

-- | Render the linked devices screen. This device runs the Tox account while
-- linked devices sync and display chats through this host.
devicesScreen :: Env -> Handlers -> Model -> Widget
devicesScreen env h model = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "Linked devices")]
  , grow $ scrollColumn $
      [ padded t 16 $ label (sfSecondary f) (scText p)
          "Other devices can show this profile's chats, send for it and take its calls. This device stays \
          \the one on Tox: they sync and call through it while it's online."
      ]
      ++ (case pairing of
            Just link ->
              [ padded t 16 $ column
                  [ label (sfSecondary f) (scText p) "On the other device, link to an account on another device with this link, within 10 minutes. It works once."
                  , gap t 8
                  , row [ grow (middle (label (monospace (sfCaption f)) (scSecondaryText p) link))
                        , middle (iconButton t (hCopyPairing h) "ic_content_copy" "Copy link") ]
                  , gap t 16
                  , middle $ styled (\s -> s { wsWidth = Just (dp t 200), wsHeight = Just (dp t 200) }) $
                      Image ImageConfig { icSource = ImageData (envQr env), icScaleType = ScaleFit }
                  ] ]
            Nothing ->
              [ styled (\s -> s { wsAlignSelf = Just SelfCenter, wsMargin = Just (dp t 12) }) $
                  button "Link a device" (hPairDevice h) ])
      ++ map device devices
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    home = clientHome (modelClient model)
    pairing = pairingLink model
    devices = maybe [] (Map.toList . Home.devices) home
    device (key@(Sync.PublicKey pk), name) = padded t 16 $ row
      [ middle (icon "ic_link")
      , gap t 24
      , grow $ middle $ column
          [ label (sfBody f) (scText p) (described key name)
          , label (sfCaption f) (scSecondaryText p) (status key)
          , label (monospace (sfCaption f)) (scSecondaryText p) (Text.take 8 (hexKey pk)) ]
      , middle (iconButton t (hRemoveDevice h (ContactId (hexKey pk))) "ic_delete" "Remove device")
      ]
    hexKey = Text.toUpper . Text.decodeUtf8 . Base16.encode
    -- Show the self-description of a device, like "hTox on Pixel 9, Android 16".
    described key name = case Map.lookup key (maybe Map.empty (Sync.accountDescriptions . Home.homeState) home) of
      Just (Sync.Description app host os) | not (Text.null app) ->
        Text.intercalate ", " (filter (not . Text.null) [app <> (if Text.null host then "" else " on " <> host), os])
      _ -> if Text.null name then "Device" else name
    status key
      | Just key == (Home.homeAccount <$> home) = "This device"
      | maybe False (Map.member key . Home.homeSession) home = "Online"
      | otherwise = "Offline"

-- | Unlock a profile that another client saved with a password.
unlocking :: Env -> Handlers -> Model -> Widget
unlocking env h model = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "Import a profile")]
  , padded t 16 $ column $
      [ label (sfSecondary f) (scText p) "This profile was saved with a password. hTox keeps it in its own encrypted storage, without the password."
      , gap t 16
      , label (sfCaption f) (scAccent p) "Password"
      , input InputPassword (hPassword h) "" (modelPassword model)
      ]
      ++ [label (sfCaption f) (scError p) err | Just err <- [modelNotice model]]
  , styled (\s -> s { wsAlignSelf = Just SelfEnd, wsPadding = Just (dp t 16) }) $
      row [button "Import" (hUnlock h)]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t

-- | Proxy for TCP relays.
proxy :: Env -> Handlers -> Model -> Widget
proxy env h model = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "Proxy")]
  , grow $ scrollColumn $
      [ kind Nothing "None", kind (Just Tox.Socks5Proxy) "SOCKS5", kind (Just Tox.HttpProxy) "HTTP" ]
      ++ concat
        [ [ padded t 16 $ input InputText (hProxyHost h) "Host" (modelProxyHost model)
          , padded t 16 $ input InputNumber (hProxyPort h) "Port" (modelProxyPort model)
          , padded t 16 $ label (sfCaption f) (scSecondaryText p) "With a proxy, hTox makes no direct connections and doesn't look for friends on the local network."
          ]
        | isJust (modelProxyKind model) ]
      ++ [ padded t 16 (label (sfSecondary f) (scError p) notice) | Just notice <- [modelNotice model] ]
      ++ [ padded t 16 $ middle (button "Apply" (hApplyProxy h)) ]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    kind k name = Tappable (hProxyKind h k) $ padded t 16 $
      label (sfBody f) (if modelProxyKind model == k then scAccent p else scText p) name

proxyName :: Tox.Proxy -> Text
proxyName pr = named (Tox.proxyType pr) <> Text.pack (Tox.proxyHost pr) <> ":" <> Text.pack (show (Tox.proxyPort pr))
  where
    named = \case
      Tox.HttpProxy    -> "HTTP "
      Tox.Socks5Proxy  -> "SOCKS5 "
      Tox.GatewayProxy -> "Gateway "

toxcoreName :: Toxcore -> Text
toxcoreName = \case
  HsToxcore -> "hs-toxcore"
  CToxcore  -> "c-toxcore"

-- | Account and device settings.
settings :: Env -> Handlers -> Model -> Widget
settings env h model = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "Settings")]
  , grow $ scrollColumn $
      [ heading "Your account"
      , choice (hAutoAccept h) "Auto-accept files" $
          case settingAutoAccept (clientAccount client) of
            0    -> "Never"
            size -> "Up to " <> byteSize size
      , toggle (hToggleTyping h) "Typing indicators" (Just "You see when friends are writing, and they see when you are")
          (settingTyping (clientAccount client))
      , heading "On this device"
      , toggle (hToggleStay h) "Stay online" (Just "While hTox is closed, and once the phone starts") (settingStay device)
      , toggle (hToggleUdp h) "Connect directly (UDP)" Nothing (settingUdp device)
      , toggle (hToggleIpv6 h) "Use IPv6" Nothing (settingIpv6 device)
      , toggle (hToggleLan h) "Find friends on the local network" Nothing (settingLan device)
      , choice (hOpenProxy h) "Proxy" (maybe "None" proxyName (settingProxy device))
      ]
      ++ [ choice (hChooseToxcore h) "Tox library" (toxcoreName (settingToxcore device)) | length (envToxcores env) > 1 ]
      ++ [ padded t 16 $ label (sfCaption f) (scSecondaryText p) $
             if isJust (clientCall client) then "During a call, network changes apply when hTox starts again."
             else "Network changes apply as you leave the settings." ]
  ]
  where
    client = modelClient model
    t = envTheme env
    p = thColors t
    f = thFonts t
    device = clientDevice client
    heading name = padded t 16 $ label (sfSecondary f) (scAccent p) name
    choice action name value = Tappable action $ padded t 16 $ column
      [label (sfBody f) (scText p) name, label (sfSecondary f) (scSecondaryText p) value]
    toggle action = switchRow env action Nothing

-- | Choose who to forward to, latest chat first.
forward :: Env -> Handlers -> Model -> Widget
forward env h model = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "Forward to")]
  , grow $ scrollColumn
      [ Tappable (hForwardTo h cid) $ padded t 14 $ row
          [ middle (avatar env 40 key (Just (contactPresence contact)))
          , gap t 16
          , grow (middle (label (sfBody f) (scText p) (contactLabel cid contact)))
          ]
      | (cid@(ContactId key), contact) <- contactOrder (modelClient model) ]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t

-- | A message and what we know of it.
infoScreen :: Env -> Handlers -> Text -> [(Text, Text)] -> Widget
infoScreen env h said facts = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "Message")]
  , grow $ scrollColumn $ padded t 16 (label (sfBody f) (scText p) said) : map fact facts
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    fact (name, value) = padded t 16 $ column [label (sfBody f) (scText p) name, label (sfSecondary f) (scSecondaryText p) value]

-- | Format a date and time in full.
fullTime :: Env -> UTCTime -> Text
fullTime env time = localTime env "%b %-d, %Y " time <> localTime env (clockFormat env) time

-- | Display message sender, send time and delivery time.
messageInfo :: Env -> Handlers -> ContactId -> Contact -> Message -> Widget
messageInfo env h cid@(ContactId key) contact m = infoScreen env h (preview (contactHideAfterZero contact) (contactLabel cid contact) m) facts
  where
    when' = fullTime env
    facts
      | messageMine m =
          (if messageDelivery m == Pending then "Sending" else "Sent", when' (messageTime m))
            : [("Delivered", when' d) | Just d <- [messageDelivered m]]
      | otherwise =
          [ ("Received", when' (messageTime m))
          , ("From", contactLabel cid contact <> "\n" <> key) ]

-- | Show the message timestamp and sender (using the relayed name if relayed).
-- Groups do not confirm delivery.
groupMessageInfo :: Env -> Handlers -> Model -> Group -> GroupEntry -> Widget
groupMessageInfo env h model g e = infoScreen env h (fromMaybe "" (entryText e)) $ case entryWhat e of
  Said Nothing _ _ delivery _ -> [sending delivery]
  Said (Just m) _ body _ _    -> [received, ("From", fst (uttered (clientProfile (modelClient model)) g m (shownText False body)) <> "\n" <> memberKey m)]
  PrivateFrom m _ _           -> [received, ("Privately from", memberLabel m <> "\n" <> memberKey m)]
  PrivateTo m _ _ delivery    -> [sending delivery, ("Privately to", memberLabel m <> "\n" <> memberKey m)]
  _                           -> []
  where
    sending delivery = (if delivery == Pending then "Sending" else "Sent", fullTime env (entryTime e))
    received = ("Received", fullTime env (entryTime e))

details :: Env -> Handlers -> ContactId -> Contact -> Widget
details env h cid@(ContactId key) contact = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "Contact")]
  , grow $ scrollColumn $
      [ gap t 24
      , middle (avatar env 80 key (Just (contactPresence contact)))
      , gap t 12
      , middle (label (fontOfSize 24) (scText p) (contactLabel cid contact))
      ]
      ++ [ middle (padded t 4 (label (sfSecondary f) (scSecondaryText p) (contactStatusMessage contact)))
         | not (Text.null (contactStatusMessage contact)) ]
      ++ [ middle (label (sfSecondary f) (scSecondaryText p) away)
         | contactOnline contact, Just away <- [statusName (contactStatus contact)] ]
      ++
      [ gap t 16
      , Tappable (hMuteChat h cid) $ padded t 16 $ row
          [ middle (icon (if silent then "ic_notifications_off" else "ic_notifications"))
          , gap t 24
          , grow $ middle $ column $
              label (sfBody f) (scText p) (if silent then "Unmute notifications" else "Mute notifications")
                : [label (sfCaption f) (scSecondaryText p) until' | silent, Just until' <- [mutedUntil env (contactMute contact)]]
          ]
      , Tappable (hPictures h cid) $ padded t 16 $ row
          [ middle (icon "ic_image")
          , gap t 24
          , grow $ middle $ column
              [ label (sfBody f) (scText p) "Send pictures"
              , label (sfCaption f) (scSecondaryText p) $ maybe "As they are" (("As " <>) . formatName)
                  (pictureFormat =<< contactPictures contact)
              ]
          ]
      , switchRow env (hHideAfterZero h cid) Nothing "Hide after a zero byte"
          (Just "Shows \"\\0[12 bytes]\" in place of the rest of a message") (contactHideAfterZero contact)
      , padded t 16 $ row
          [ grow $ middle $ column
              [ label (sfBody f) (scText p) "Public key"
              , label (monospace (sfCaption f)) (scSecondaryText p) key
              ]
          , middle (iconButton t (hCopyKey h cid) "ic_content_copy" "Copy public key")
          ]
      , divider t
      , Tappable (hDelete h cid) $ padded t 16 $ row
          [ middle (icon "ic_delete")
          , gap t 24
          , grow (middle (label (sfBody f) (scError p) "Delete contact"))
          ]
      ]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    silent = muted (envNow env) contact

addContact :: Env -> Handlers -> Model -> Widget
addContact env h model = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "Add contact")]
  , padded t 16 $ column $
      [ label (sfCaption f) (scAccent p) "Tox ID"
      , input InputText (hAddress h) "" (modelAddress model)
      ]
      ++ [label (sfCaption f) (scError p) err | Just err <- [addressError (profileToxId (clientProfile (modelClient model))) (modelAddress model)]]
      ++
      [ label (sfCaption f) (scSecondaryText p) "Message"
      , input InputText (hRequest h) "" (modelRequest model)
      ]
      ++ [label (sfCaption f) (scError p) err | Just err <- [requestError (modelRequest model)]]
      ++ [label (sfCaption f) (scError p) err | Just err <- [modelAddError model]]
      ++
      [ styled (\s -> s { wsAlignSelf = Just SelfEnd, wsMargin = Just (dp t 12) }) $
          primaryButton "Add" (hAddFriend h)
      ]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t

-- | Shown while the profiles load.
startScreen :: Theme -> Widget
startScreen t = styled (\s -> s { wsBackgroundColor = Just (scBackground p) }) $
  padded t 24 $ column [label (sfTitle f) (scText p) "hTox", gap t 12, label (sfSecondary f) (scSecondaryText p) "Starting\x2026"]
  where p = thColors t
        f = thFonts t

startFailure :: Theme -> Action -> Text -> Widget
startFailure t retry reason = styled (\s -> s { wsBackgroundColor = Just (scBackground p) }) $
  padded t 24 $ column
    [ label (sfTitle f) (scText p) "hTox couldn't start"
    , gap t 12
    , label (sfSecondary f) (scText p) reason
    , gap t 12
    , label (sfSecondary f) (scSecondaryText p) "Your chats are kept as they were."
    , styled (\s -> s { wsAlignSelf = Just SelfEnd, wsMargin = Just (dp t 12) }) $
        button "Try again" retry
    ]
  where p = thColors t
        f = thFonts t

lastMessage :: Contact -> Maybe Message
lastMessage contact = case reverse (contactMessages contact) of
  m : _ -> Just m
  []    -> Nothing

dayHeading :: Env -> UTCTime -> Text
dayHeading env time
  | days == 0 = "Today"
  | days == 1 = "Yesterday"
  | year time == year (envNow env) = localTime env "%a, %b %-d" time
  | otherwise = localTime env "%b %-d, %Y" time
  where
    days = diffDays (dayOf (envNow env)) (dayOf time)
    dayOf = dayIn (envZone env)
    year = localTime env "%Y"

clockFormat :: Env -> String
clockFormat env = if envClock24 env then "%H:%M" else "%-l:%M %p"

listTime :: Env -> UTCTime -> Text
listTime env time
  | days == 0 = localTime env (clockFormat env) time
  | days < 7 = localTime env "%a" time
  | otherwise = localTime env "%b %-d" time
  where
    days = diffDays (dayOf (envNow env)) (dayOf time)
    dayOf = dayIn (envZone env)

-- | Compute the local 'Day' for a timestamp to match 'localDay' and
-- 'utcToLocalTime'. Avoid fractional arithmetic, because chats compute this for
-- every message.
dayIn :: TimeZone -> UTCTime -> Day
dayIn zone (UTCTime day time) = addDays (div (seconds + toInteger (timeZoneMinutes zone) * 60) 86400) day
  where
    -- Clamp leap seconds to the preceding second.
    seconds = min 86399 (div (diffTimeToPicoseconds time) 1000000000000)

localTime :: Env -> String -> UTCTime -> Text
localTime env format =
  Text.pack . formatTime defaultTimeLocale format . utcToLocalTime (envZone env)

ownKey :: Model -> Text
ownKey = Text.take 64 . profileToxId . clientProfile . modelClient

-- | Contact connection flag and user status (online, away or busy).
data Presence = Presence Bool Tox.UserStatus

contactPresence :: Contact -> Presence
contactPresence c = Presence (contactOnline c) (contactStatus c)

ownPresence :: Client -> Presence
ownPresence client = Presence (clientConnection client /= Offline) (profileAway (clientProfile client))

-- | Identicon in a circle of @size@ dp. A dot in its corner shows the
-- presence of a friend or our own, ringed in the background colour.
avatar :: Env -> Double -> Text -> Maybe Presence -> Widget
avatar env size key presence = stack $
  identicon env size (size / 2) key
  : [ styled (\s -> s { wsWidth = Just (dp t ringed), wsHeight = Just (dp t ringed), wsPadding = Just (dp t ring)
                      , wsCorners = Just (rounded (dp t ringed / 2)), wsAlignSelf = Just SelfEnd
                      , wsBackgroundColor = Just (scBackground (thColors t)) }) $
        -- A stack for the ring: nested styles would land on the dot.
        stack [ styled (\s -> s { wsWidth = Just (dp t (ringed - 2 * ring)), wsHeight = Just (dp t (ringed - 2 * ring))
                                , wsCorners = Just (rounded (dp t (ringed / 2 - ring)))
                                , wsBackgroundColor = Just (presenceColour (thColors t) shown) })
                  (text "") ]
    | Just shown <- [presence] ]
  where
    t = envTheme env
    ringed = size * 0.3
    ring = 2

-- | A group's identicon in a square of @size@ dp with round corners.
groupAvatar :: Env -> Double -> Text -> Widget
groupAvatar env size = identicon env size (size * 0.3)

-- | An identicon of @size@ dp, its corners rounded by @radius@ dp.
identicon :: Env -> Double -> Double -> Text -> Widget
identicon env size radius key =
  styled (\s -> s { wsWidth = Just (dp t size), wsHeight = Just (dp t size), wsCorners = Just (rounded (dp t radius)) })
    (Image ImageConfig { icSource = ImageData (envAvatar env key), icScaleType = ScaleFill })
  where t = envTheme env

-- | Get the line under a name in a chat: the status message, or else
-- Online, Away, Busy or Offline.
chatSubtitle :: Contact -> Text
chatSubtitle c
  | not (Text.null (contactStatusMessage c)) = contactStatusMessage c
  | not (contactOnline c) = "Offline"
  | otherwise = fromMaybe "Online" (statusName (contactStatus c))

presenceColour :: SystemColors -> Presence -> Color
presenceColour p (Presence online status)
  | not online = scSecondaryText p
  | otherwise = case status of
      Tox.Away   -> awayColour
      Tox.Busy   -> busyColour
      Tox.Online -> onlineColour

appBar :: Theme -> [Widget] -> Widget
appBar t = styled (\s -> s { wsHeight = Just (dp t 64), wsPadding = Just (dp t 4) })
  . row . map middle

-- | Render a round icon-only call button with an accessibility label.
roundButton :: Theme -> Color -> Action -> Text -> Text -> Widget
roundButton t colour action name caption = Tappable action $ Labelled caption $ styled
  (\s -> s { wsBackgroundColor = Just colour, wsPadding = Just (dp t 18), wsCorners = Just (rounded (dp t 30))
           , wsWidth = Just (dp t 60), wsHeight = Just (dp t 60) })
  (icon name)

-- | Render an icon-only button with an accessibility label.
iconButton :: Theme -> Action -> Text -> Text -> Widget
iconButton t action name caption = Tappable action $ Labelled caption $ styled
  (\s -> s { wsPadding = Just (dp t 12), wsCorners = Just (rounded (dp t 24)) })
  (icon name)

icon :: Text -> Widget
icon name = Image ImageConfig
  { icSource = ImageResource (ResourceName name), icScaleType = ScaleFit }

divider :: Theme -> Widget
divider t = styled (\s -> s { wsHeight = Just 1, wsBackgroundColor = Just (scSeparator (thColors t))
                            , wsAlignSelf = Just SelfStretch })
  (text "")

gap :: Theme -> Double -> Widget
gap t size = styled (\s -> s { wsWidth = Just (dp t size), wsHeight = Just (dp t size) }) (text "")

-- | The main action on a screen.
primaryButton :: Text -> Action -> Widget
primaryButton txt action = Button ButtonConfig
  { bcLabel = txt, bcAction = action, bcFontConfig = Nothing, bcTextColor = Nothing, bcEmphasis = Primary }

-- | Return bubble text colour. Pass @mine@ as true for outgoing messages.
onBubble :: SystemColors -> Bool -> Color
onBubble p mine = if mine then scTextOnAccentSoft p else scText p

-- | Return bubble metadata colour for timestamps and statuses. Pass @mine@ as
-- true for outgoing messages.
fadedOnBubble :: SystemColors -> Bool -> Color
fadedOnBubble p mine = if mine then scTextOnAccentSoft p else scSecondaryText p

label :: FontConfig -> Color -> Text -> Widget
label font colour txt = Text TextConfig
  { tcLabel = txt
  , tcFontConfig = Just font
  , tcTextColor = Just colour
  }

-- | Use italic text for system notices such as join events.
bold, italic, monospace :: FontConfig -> FontConfig
bold f = f { fontWeight = FontBold }
italic f = f { fontSlant = FontItalic }
monospace f = f { fontFamily = FontMonospace }

input :: InputType -> OnChange -> Text -> Text -> Widget
input kind onChange hint value = TextInput TextInputConfig
  { tiInputType = kind
  , tiHint = hint
  , tiValue = value
  , tiOnChange = onChange
  , tiFontConfig = Nothing
  , tiTextColor = Nothing
  , tiAutoFocus = False
  }

styled :: (WidgetStyle -> WidgetStyle) -> Widget -> Widget
styled f = Styled (f defaultStyle)

-- | Truncate text after @n@ lines with an ellipsis.
maxLines :: Int -> Widget -> Widget
maxLines n = styled (\s -> s { wsMaxLines = Just n })

padded :: Theme -> Double -> Widget -> Widget
padded t size = styled (\s -> s { wsPadding = Just (dp t size) })

-- | Fill remaining space in the row or column.
grow :: Widget -> Widget
grow = styled (\s -> s { wsWeight = Just 1 })

middle :: Widget -> Widget
middle = styled (\s -> s { wsAlignSelf = Just SelfCenter })

centred :: Widget -> Widget
centred = styled (\s -> s { wsTextAlign = Just AlignCenter })
