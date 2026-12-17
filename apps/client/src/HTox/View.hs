{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Pure view functions that build the widget tree for hTox screens.
module HTox.View
  ( Env (..)
  , Handlers (..)
  , view
  , startFailure
  , startScreen
  , peerStream
  , selfStream
  , toxcoreName
  , textSizes
  , dayIn
  , isPicture
  ) where

import           Control.Applicative       ((<|>))
import           Control.Monad             (guard)
import qualified Data.ByteString           as BS
import qualified Data.ByteString.Base16    as Base16
import           Data.Char                 (toLower)
import           Data.Containers.ListUtils (nubOrdOn)
import           Data.List                 (find, intersperse, sortOn)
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
import qualified Tox.Client.Debug          as Debug
import qualified Tox.Client.Home           as Home
import qualified Tox.Client.Linked         as Linked
import           Tox.Client.Locations      (location)
import           Tox.Client.Nodes          (ownNodes)
import           Tox.Client.Pictures       (PictureFormat (..), pictureFormat)
import qualified Tox.Client.Toxcore        as Tox
import           Tox.Client.Types          (entryText, groupKept, groupMaySpeak,
                                            noticeText, shownMessage, shownText,
                                            textParts)
import qualified Tox.Client.Update         as Client
import qualified Tox.Sync.Account          as Sync
import qualified Tox.Sync.Id               as Sync

import           HTox.Emoji                (emojiOnly)
import           HTox.Model
import           HTox.Theme
import           HTox.Version              (version)
import qualified HTox.WhileClosed          as WhileClosed

-- | Extra inputs needed to render the view that aren't stored in 'Model'.
data Env = Env
  { envTheme       :: Theme
  , envNow         :: UTCTime
  , envZone        :: TimeZone
  , envAvatar      :: Text -> BS.ByteString
    -- ^ Avatar PNG for a key. Returns the identicon if no avatar is set.
  , envQr          :: BS.ByteString
    -- ^ QR code PNG for the Tox ID.
  , envPairingQr   :: BS.ByteString
    -- ^ QR code PNG for the active pairing link.
  , envPictureSize :: FilePath -> Maybe (Int, Int)
  , envDecoded     :: FilePath -> Maybe BS.ByteString
    -- ^ Decoded bitmaps for image formats the platform doesn't support
    -- natively (e.g. QOI).
  , envClock24     :: Bool
  , envElsewhere   :: Maybe Call
    -- ^ A call in another profile, shown as a banner.
  , envProblem     :: Maybe Text
    -- ^ Error message if we can't save anything. We show it as a banner.
  , envOthers      :: [(ProfileId, ProfileSummary)]
    -- ^ Other profiles to list in the drawer.
  , envSchema      :: Int
    -- ^ Database schema version.
  , envGraphics    :: Text
    -- ^ Window graphics backend reported by the platform.
  , envToxcores    :: [Toxcore]
    -- ^ Available Tox libraries in this build.
  , envToxcore     :: Toxcore
    -- ^ Currently active Tox library.
  , envWhileClosed :: WhileClosed.Ways
    -- ^ Options of this profile while hTox is closed.
  , envBeside      :: Bool
    -- ^ Whether the chats are visible next to this screen.
  }

data Handlers = Handlers
  { hBack               :: Action
  , hSend               :: Action
  , hOpenDrawer         :: Action
  , hOpenProfile        :: Action
  , hOpenAdd            :: Action
  , hOpenChats          :: Action
  , hOpenCalls          :: Action
  , hCallBack           :: ContactId -> Action
    -- ^ Start a voice call from the calls list.
  , hAllowFullScreen    :: Action
  , hAllowNotifications :: Action
  , hApplyProfile       :: Action
  , hSetAway            :: Tox.UserStatus -> Action
  , hAddFriend          :: Action
  , hCopyToxId          :: Action
  , hAttach             :: Action
  , hTapMessage         :: ContactId -> MessageId -> Action
    -- ^ Toggle selection in selection mode, otherwise open a file or location,
    -- or accept a pending incoming transfer.
  , hHoldMessage        :: ContactId -> MessageId -> Action
  , hTapEntry           :: GroupId -> MessageId -> Action
    -- ^ Toggle entry selection in selection mode.
  , hHoldEntry          :: GroupId -> MessageId -> Action
  , hReply              :: ContactId -> MessageId -> Action
  , hReplyEntry         :: GroupId -> MessageId -> Action
  , hFindQuote          :: ContactId -> MessageId -> Action
    -- ^ Scroll to the original of the quote in a message.
  , hFindEntryQuote     :: GroupId -> MessageId -> Action
  , hCancelFile         :: ContactId -> MessageId -> Action
  , hSendAgain          :: ContactId -> MessageId -> Action
  , hUnselect           :: Action
  , hCopySelected       :: Action
  , hForwardSelected    :: Action
  , hCancelReply        :: Action
  , hUnstage            :: Client.Chat -> Int -> Action
  , hOpenSettings       :: Action
  , hOpenNewProfile     :: Action
  , hSwitchProfile      :: ProfileId -> Action
  , hDeleteProfile      :: Action
    -- ^ Delete the current profile.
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
  , hChooseWhileClosed  :: Action
  , hToggleTyping       :: Action
  , hTogglePreviews     :: Action
  , hOpenProxy          :: Action
  , hChooseToxcore      :: Action
  , hNodes              :: OnChange
  , hApplyNodes         :: Action
  , hTextSize           :: Int -> Action
    -- ^ Set the text size in percent.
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
    -- ^ Open the context menu for a chat in the list.
  , hCopyKey            :: ContactId -> Action
  , hPictures           :: ContactId -> Action
    -- ^ Open the picture format picker.
  , hHideAfterZero      :: ContactId -> Action
  , hDraft              :: OnChange
  , hFriendName         :: OnChange
    -- ^ Edit our nickname for a friend.
  , hApplyFriendName    :: Action
  , hNickname           :: OnChange
  , hDeviceName         :: OnChange
  , hStatus             :: OnChange
  , hAddress            :: OnChange
  , hRequest            :: OnChange
  , hCall               :: Bool -> Action
    -- ^ Start a call ('True' for video, same as 'hAnswer').
  , hAnswer             :: Bool -> Action
  , hHangUp             :: Action
  , hMute               :: Action
  , hCamera             :: Action
  , hRoute              :: Action
    -- ^ Toggle between earpiece and speaker, or show all audio routes if there
    -- are more than two.
  , hFlipCamera         :: Action
  , hHideCall           :: Action
  , hShowCall           :: Action
  , hReturnToCall       :: Action
    -- ^ Switch to the profile that has the call.
  , hScrolled           :: OnScroll
  , hJump               :: Action
  , hOpenGroup          :: GroupId -> Action
  , hGroupDetails       :: GroupId -> Action
  , hMuteGroup          :: GroupId -> Action
  , hGroupPictures      :: GroupId -> Action
  , hLeaveGroup         :: GroupId -> Action
  , hDeleteGroup        :: GroupId -> Action
  , hJoinAgain          :: GroupId -> Action
  , hHoldGroup          :: GroupId -> Action
  , hCopyChatId         :: GroupId -> Action
  , hOpenInvite         :: ContactId -> GroupId -> Action
  , hJoin               :: ContactId -> GroupId -> Action
  , hDecline            :: ContactId -> GroupId -> Action
  , hPassword           :: OnChange
  , hToggleMentions     :: GroupId -> Action
  , hTopic              :: OnChange
  , hApplyTopic         :: Action
  , hFounding           :: Founding -> Action
  , hGroupName          :: OnChange
  , hFound              :: Action
  , hChatId             :: OnChange
  , hJoinPublic         :: Action
  , hInviteFriends      :: GroupId -> Action
  , hShowEveryone       :: Action
    -- ^ List all members on the group page, not only the first few.
  , hInviteFriend       :: GroupId -> ContactId -> Action
  , hMember             :: GroupId -> Text -> Action
    -- ^ Open the menu for a group member (by hex key).
  , hGroupFile          :: GroupId -> BS.ByteString -> Action
    -- ^ Download a file shared in the group.
  , hPauseGroupFile     :: GroupId -> BS.ByteString -> Action
  , hEndPrivate         :: Action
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
  , hPairDevice         :: Action
  , hRemoveDevice       :: ContactId -> Action
  , hCopyPairing        :: Action
  }

view :: Env -> Handlers -> Model -> Widget
view env h model = case clientCall client of
  Just c | Just contact <- Map.lookup (callContact c) (clientContacts client) ->
    if callHidden (modelPhoneCall model)
      then (callBanner env (hShowCall h) c : problems) `stackedOn` current []
      else noticed `stackedOn` current [callScreen env h c (modelPhoneCall model) contact]
  _ -> ([callBanner env (hReturnToCall h) c | Just c <- [envElsewhere env]] ++ problems) `stackedOn` current []
  where
    client = modelClient model
    noticed = [banner env notice | Just notice <- [modelNotice model]]
    problems = [banner env (Problem why) | Just why <- [envProblem env]]
      ++ if placesNotices (modelScreen model) then [] else noticed
    -- After a call, we show the page as it was before.
    current calling = grow $ Stack $ keyedItem 0 (Hidden (not (null calling)) ((if twoPanes env then panes else pages) env h model))
      : map (keyedItem 1) calling

-- | Pages don't share native views. Otherwise, a new page begins where we scrolled
-- the last one.
screenKey :: Screen -> Int
screenKey = keyOf . takeWhile (/= ' ') . show

keyOf :: String -> Int
keyOf = foldl' (\key c -> 31 * key + fromEnum c) 0

-- | Show the current screen. We keep the hidden chats behind it, because a new list
-- starts at the top.
pages :: Env -> Handlers -> Model -> Widget
pages env h model = Stack $ keyedItem (screenKey Contacts) (Hidden away (contacts env h model))
  : [keyedItem (screenKey (modelScreen model)) (screen env h model) | away]
  where away = modelScreen model /= Contacts

-- | Show the current screen in a wide window, and the chats on the left.
panes :: Env -> Handlers -> Model -> Widget
panes env h model = Row LayoutSettings { lsScrollable = False, lsWidgets =
    [ item $ pane listWidth (if modelScreen model == CallsScreen then calls left h model else contacts left h model)
    , item $ styled (\s -> s { wsWidth = Just 1, wsAlignSelf = Just SelfStretch, wsBackgroundColor = Just (scSeparator p) }) (text "")
    , keyedItem (screenKey (modelScreen model)) . grow $ stretched $
        if modelScreen model `elem` [Contacts, CallsScreen] then stack [middle placeholder] else screen right h model
    ] }
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    listWidth = dp t 360
    left = env { envTheme = t { thScreenWidth = listWidth } }
    right = env { envTheme = t { thScreenWidth = thScreenWidth t - listWidth }, envBeside = True }
    pane width = stretched . styled (\s -> s { wsWidth = Just width })
    placeholder = column
      [ centred (label (sized t 36) (scAccent p) "hTox")
      , centred (label (sfBody f) (scSecondaryText p) "Pick a chat on the left.")
      ]

-- | Whether the window has room for the chats next to the current screen.
twoPanes :: Env -> Bool
twoPanes env = thScreenWidth (envTheme env) >= dp (envTheme env) 720

screen :: Env -> Handlers -> Model -> Widget
screen env h model = case modelScreen model of
      Contacts      -> contacts env h model
      Chat cid      -> maybe (contacts env h model) (chat env h model cid)
                         (Map.lookup cid (clientContacts client))
      Details cid   -> maybe (contacts env h model) (details env h model cid)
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
      NewProfileScreen -> newProfile env h model
      ProxyScreen   -> proxy env h model
      AddScreen     -> add env h model
      GroupChat gid -> maybe (contacts env h model) (groupChat env h model gid)
                         (Map.lookup gid (clientGroups client))
      GroupDetails gid -> maybe (contacts env h model) (groupDetails env h model gid)
                         (Map.lookup gid (clientGroups client))
      InviteScreen cid gid
        | Just invite <- Map.lookup (cid, gid) (clientInvites client) -> inviteScreen env h model cid gid invite
        | otherwise -> contacts env h model
      InviteFriendsScreen gid -> maybe (contacts env h model) (inviteFriends env h model gid) (Map.lookup gid (clientGroups client))
      LinkScreen -> linking env h model
      UnlockScreen -> unlocking env h model
      BackupScreen -> backup env h model
      DebugScreen -> debugScreen env h model
  where client = modelClient model

-- | The main chats screen. Pending invites and friend requests are listed above
-- the chats.
contacts :: Env -> Handlers -> Model -> Widget
contacts env h model = stack (Covered (modelDrawer model) chats : [ drawer | modelDrawer model ])
  where
    chats = column
      [ appBar t
          [ iconButton t (hOpenDrawer h) "ic_menu" "Menu"
          , gap t 8
          , grow $ Tappable (hOpenProfile h) $ row
              [ middle (avatar env 36 (ownKey model) (Just (ownPresence client)))
              , gap t 12
              , grow $ middle $ column
                  [ maxLines 1 (label (medium (sfHeading f)) (scText p) (profileNickname (clientProfile client)))
                  , maxLines 1 (label (sfCaption f) (scSecondaryText p) (accountText client))
                  ]
              ]
          ]
      , grow $ stack
          [ if null (chatOrder client) && Map.null (clientRequests client) && Map.null (clientInvites client)
              then stack [empty]
              else scrollColumn $ map requestCard (Map.toList (clientRequests client))
                ++ map inviteCard (Map.toList (clientInvites client))
                ++ map chatRow (chatOrder client)
                -- Leave room so the add button doesn't cover the last chat.
                ++ [gap t 88]
          , Tappable (hOpenAdd h) $ Labelled "Add a friend or group" $ styled
              (\s -> s { wsBackgroundColor = Just (scAccentSoft p), wsCorners = Just (rounded (dp t 16))
                       , wsPadding = Just (dp t 16), wsMargin = Just (dp t 16)
                       , wsAlignSelf = Just SelfEnd })
              (iconIn (scTextOnAccentSoft p) "ic_add")
          ]
      , tabs env h model
      ]
    client = modelClient model
    t = envTheme env
    p = thColors t
    f = thFonts t
    empty = middle $ padded t 16 $ column
      [ centred (label (sized t 24) (scText p) "No chats yet")
      , gap t 8
      , centred (label (sfBody f) (scSecondaryText p) "Add a friend by Tox ID or share your own.")
      , gap t 24
      , middle (primaryButton env "Add a friend" (hOpenAdd h))
      , gap t 8
      , middle (secondaryButton env ("Copy my Tox ID (" <> Text.take 8 (ownKey model) <> "\x2026)") (hCopyToxId h))
      ]
    asking picture title about content buttons = styled
      (\s -> s { wsBackgroundColor = Just (scAccentSoft p), wsCorners = Just (rounded (dp t 12))
               , wsPadding = Just (dp t 16), wsMargin = Just (dp t 8) }) $ column $
      row [ middle picture, gap t 12
          , grow $ middle $ column (label (medium (sfSecondary f)) (scTextOnAccentSoft p) title : about) ]
      : content
      ++ [gap t 12, styled (\s -> s { wsAlignSelf = Just SelfEnd }) (row (intersperse (gap t 8) buttons))]
    requestCard (cid@(ContactId key), message) = asking (avatar env 36 key Nothing) "Friend request"
      [label (monospace (sfCaption f)) (scTextOnAccentSoft p) (groupedId key)]
      (if Text.null (Text.strip message) then [] else [gap t 10, label (sfSecondary f) (scTextOnAccentSoft p) message])
      [secondaryButton env "Decline" (hReject h cid), primaryButton env "Accept" (hAccept h cid)]
    inviteCard ((cid, gid@(GroupId chatKey)), invite) = asking (groupAvatar env 36 chatKey)
      (capitalised (kindName (inviteKind invite)) <> " invite from " <> friendName cid)
      [label (sfBody f) (scTextOnAccentSoft p) (inviteLabel invite)]
      [label (sfSecondary f) (scTextOnAccentSoft p) ("Will join when " <> friendName cid <> " is online") | isJust (inviteAnswered invite)]
      (secondaryButton env "Decline" (hDecline h cid gid) : [primaryButton env "Join" (hOpenInvite h cid gid) | isNothing (inviteAnswered invite)])
    friendName cid = maybe "A friend" (contactLabel cid) (Map.lookup cid (clientContacts client))
    chatRow = \case
      FriendRow cid contact -> contactRow (cid, contact)
      GroupRow gid g -> groupRow gid g
    groupRow gid@(GroupId chatKey) g = listRow (modelScreen model `elem` [GroupChat gid, GroupDetails gid]) (hOpenGroup h gid) (hHoldGroup h gid) (groupAvatar env 44 chatKey)
      (\q -> maxLines 1 (label ((if groupUnread g > 0 then bold else id) (sfBody f)) (scText q) (groupLabel g)))
      (groupMuted (envNow env) g) (maybe "" (listTime env . entryTime) (lastEntry g))
      (\q -> case Map.lookup gid (clientGroupDrafts client) of
         Just draft | not (Text.null (Text.strip draft)) -> row
           [label (sfSecondary f) (scError q) "Draft: ", grow (maxLines 1 (label (sfSecondary f) (scSecondaryText q) draft))]
         _ -> maxLines 1 (label ((if any (isJust . noticeText . entryWhat) newest then italic else id) (sfSecondary f)) (scSecondaryText q)
                (maybe (phaseText g) (entryPreview (clientProfile client) g) newest)))
      (groupUnread g)
      where
        -- If the group refused us, the user has to do something.
        newest = case groupPhase g of
          Refused _ -> Nothing
          _         -> lastEntry g
    contactRow (cid@(ContactId key), contact) = listRow (modelScreen model `elem` [Chat cid, Details cid]) (hOpenChat h cid) (hHoldChat h cid) (avatar env 44 key (Just (contactPresence contact)))
      (\q -> maxLines 1 (label ((if contactUnread contact > 0 then bold else id) (sfBody f)) (scText q) (contactLabel cid contact)))
      (muted (envNow env) contact) (maybe "" (listTime env . messageTime) (lastMessage contact))
      (\q -> case Map.lookup cid (clientDrafts client) of
         _ | Set.member cid (clientTyping client) -> label (sfSecondary f) (scAccent q) "Typing\x2026"
         Just draft | not (Text.null (Text.strip draft)) -> row
           [label (sfSecondary f) (scError q) "Draft: ", grow (maxLines 1 (label (sfSecondary f) (scSecondaryText q) draft))]
         _ -> maxLines 1 (label ((if any (isJust . messageCall) (lastMessage contact) then italic else id) (sfSecondary f)) (scSecondaryText q)
                (maybe (waiting contact) (latestIn cid contact) (lastMessage contact))))
      (contactUnread contact)
    -- Two-line row: name, mute icon, and timestamp on top. The latest preview
    -- and unread count are shown below.
    listRow chosen open hold picture name silent time latest unread = let q = onAccent chosen p in Tappable open $ LongPressable hold $ styled
      (\s -> s { wsBackgroundColor = if chosen then Just (scAccentSoft p) else Nothing }) $ inRow t $ row
      [ middle picture
      , gap t 14
      , grow $ middle $ column
          [ row $ grow (middle (name q))
              : [ middle (styled (\s -> s { wsWidth = Just (dp t 16), wsHeight = Just (dp t 16), wsMargin = Just (dp t 4) })
                           ((if chosen then iconIn (scText q) else icon) "ic_notifications_off"))
                | silent ]
              ++ [gap t 4, middle (label (sfCaption f) (scSecondaryText q) time)]
          , row $ grow (middle (latest q))
              : concat
                [ [ gap t 4
                  , middle (styled (\s -> s { wsMargin = Just (dp t 2) }) (Badge BadgeConfig { bdCount = unread, bdQuiet = silent })) ]
                | unread > 0 ]
          ]
      ]
    latestIn cid contact m
      | not (messageMine m) || isJust (messageCall m) = preview (contactHideAfterZero contact) (contactLabel cid contact) m
      | messageKind m == Tox.MessageAction = preview (contactHideAfterZero contact) (groupNick (clientProfile client)) m
      | otherwise = "You: " <> preview (contactHideAfterZero contact) "" m
    waiting contact = if isJust (contactRequest contact) then presenceText contact else ""
    drawer = stack
      [ Tappable (hBack h) $ Labelled "Close menu" $ styled
          (\s -> s { wsBackgroundColor = Just scrim, wsAlignSelf = Just SelfStretch })
          (text "")
      , styled (\s -> s { wsBackgroundColor = Just (scSurface p), wsAlignSelf = Just SelfStretch
                        , wsWidth = Just (min (dp t 360) (thScreenWidth t * 0.8)) }) $ scrollColumn $
          padded t 16 (label (medium (sfSecondary f)) (scText p) "Profiles")
          : [ entry (if chosen then hBack h else hSwitchProfile h pid) chosen $
                [ middle (avatar env 36 (summaryKey summary) (Just (Presence (summaryOnline summary) (summaryStatus summary))))
                , gap t 12
                , grow $ middle $ column
                    [ maxLines 1 (label (medium (sfSecondary f)) (scText q) (summaryName summary))
                    , maxLines 1 (label (sfCaption f) (scSecondaryText q) (summaryConnection summary))
                    ]
                ]
                ++ [ middle (badge (summaryUnread summary)) | summaryUnread summary > 0 ]
            | (pid, summary) <- sortOn fst ((clientProfileId client, profileSummary (envNow env) client) : envOthers env)
            , let chosen = pid == clientProfileId client; q = onAccent chosen p ]
          ++
          [ menuItem (hOpenNewProfile h) "ic_add" "Add a profile"
          , styled (\s -> s { wsPadding = Just 0, wsPaddingY = Just (dp t 8) }) (column [divider t])
          , menuItem (hOpenProfile h) "ic_person" "Profile"
          , menuItem (hOpenSettings h) "ic_settings" "Settings"
          ]
      ]
    menuItem action name caption = entry action False
      [middle (icon name), gap t 12, grow (middle (label (medium (sfSecondary f)) (scText p) caption))]
    entry action chosen content = Tappable action $ styled
      (\s -> s { wsBackgroundColor = if chosen then Just (scAccentSoft p) else Nothing, wsCorners = Just (rounded (dp t 28))
               , wsPadding = Just (dp t 16), wsPaddingY = Just (dp t 10), wsMargin = Just (dp t 4) }) $
      row content

-- | Bottom navigation tabs.
tabs :: Env -> Handlers -> Model -> Widget
tabs env h model = styled (\s -> s { wsBackgroundColor = Just (scSurface p) }) $ row
  [ tab (modelScreen model /= CallsScreen) (hOpenChats h) "ic_chat_bubble_outline" "Chats"
      (summaryUnread (profileSummary (envNow env) (modelClient model)))
  , tab (modelScreen model == CallsScreen) (hOpenCalls h) "ic_call" "Calls" 0
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    tab chosen action name caption unread = grow $ Tappable action $ padded t 12 $ column
      [ middle $ styled (\s -> s { wsWidth = Just (dp t 56), wsHeight = Just (dp t 32) }) $ stack $
          styled (\s -> s { wsBackgroundColor = if chosen then Just (scAccentSoft p) else Nothing, wsCorners = Just (rounded (dp t 16))
                          , wsAlignSelf = Just SelfStretch }) (text "")
          : styled (\s -> s { wsWidth = Just (dp t 24), wsHeight = Just (dp t 24), wsAlignSelf = Just SelfCenter })
              (if chosen then iconIn (scTextOnAccentSoft p) name else icon name)
          : [ styled (\s -> s { wsAlignSelf = Just SelfEnd }) (badge unread) | unread > 0 ]
      , gap t 4
      , centred (label (medium (sfCaption f)) (if chosen then scText p else scSecondaryText p) caption)
      ]

-- | Call history screen. Tapping a row opens the chat, and online contacts get
-- a button to call back.
calls :: Env -> Handlers -> Model -> Widget
calls env h model = column $
  [ appBar t [gap t 16, grow (label (sfTitle f) (scText p) "Calls")] ]
  ++ [ styled (\s -> s { wsBackgroundColor = Just (scSurface p) }) $ padded t 12 $ row
         [ grow $ middle $ label (sfSecondary f) (scText p) "Calls can't ring over the lock screen"
         , middle (secondaryButton env "Allow" (hAllowFullScreen h))
         ]
     | not (modelFullScreen model) ]
  ++
  [ grow $ case [ (cid, c, m, record) | (cid, m, record) <- callHistory (modelCalls model) client
                                      , Just c <- [Map.lookup cid (clientContacts client)] ] of
      []      -> stack [centred (label (sfBody f) (scSecondaryText p) "No calls yet")]
      history -> scrollColumn (map callRow history)
  , tabs env h model
  ]
  where
    client = modelClient model
    t = envTheme env
    p = thColors t
    f = thFonts t
    callRow (cid@(ContactId key), contact, m, record) = Tappable (hOpenChat h cid) $ inRow t $ row $
      [ middle (avatar env 44 key (Just (contactPresence contact)))
      , gap t 14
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
chat env h model cid@(ContactId key) contact = (`stackedOn` composer env h True (isJust reply) writing draft) $
  [ if not (Set.null (modelSelected model))
      then selectionBar env h model
      else appBar t $
      [ if envBeside env then gap t 12 else iconButton t (hBack h) "ic_arrow_back" "Back"
      , grow $ Tappable (hDetails h cid) $ row
          [ middle (avatar env 38 key (Just (contactPresence contact)))
          , gap t 12
          , grow $ middle $ column
              [ maxLines 1 (label (medium (sfHeading f)) (scText p) (contactLabel cid contact))
              , if Set.member cid (clientTyping (modelClient model))
                  then label (sfCaption f) (scAccent p) "Typing\x2026"
                  else maxLines 1 (label (sfCaption f) (scSecondaryText p) (chatSubtitle contact))
              ]
          ]
      ]
      ++ concat [ [iconButton t (hCall h False) "ic_call" "Call", iconButton t (hCall h True) "ic_videocam" "Video call"]
                | contactOnline contact ]
      ++ [iconButton t (hDetails h cid) "ic_info" ("About " <> contactLabel cid contact)]
  , messageList env h model ("Say hello to " <> contactLabel cid contact <> ".") (messages Nothing (contactMessages contact))
  ]
  ++ beforeComposer env h model (Client.FriendChat cid) staged
  ++ [ replyBar env h (fromMaybe "" (listToMaybe [name | (j, name, _) <- said, j == i])) text' | Just (i, text') <- [reply] ]
  where
    client = modelClient model
    t = envTheme env
    p = thColors t
    f = thFonts t
    draft = Map.findWithDefault "" cid (clientDrafts client)
    reply = replyingTo client (Client.FriendChat cid)
    staged = Map.findWithDefault [] (Client.FriendChat cid) (clientStaged client)
    writing = not (Text.null (Text.strip draft)) || not (null staged)
    author m = if messageMine m then groupNick (clientProfile client) else contactLabel cid contact
    said = saidIn client (Client.FriendChat cid)
    messages _ [] = []
    messages previous (m : ms) =
      [ keyedItem (dayKey (day m)) (dayPill env (messageTime m))
      | fmap day previous /= Just (day m) ]
      ++ let first = maybe True (\b -> not (together b m)) previous
         in keyedItem (messageKey (messageId m))
              (held (messageId m) (spaced t first (bubble (messageId m) m first (maybe True (not . together m) (listToMaybe ms)))))
            : messages (Just m) ms
    held i = selectable env model [hReply h cid i | (j, _, _) <- said, j == i] (hTapMessage h cid i) (hHoldMessage h cid i) i
    -- Quotes select the message in selection mode.
    finding action = if Set.null (modelSelected model) then Just action else Nothing
    day = dayIn (envZone env) . messageTime
    -- Group consecutive text messages from the same sender into a run (within
    -- 3 minutes on the same day). Only the last message in a run gets a
    -- timestamp, unless sending failed.
    together m n = messageMine m == messageMine n && day m == day n
      && diffUTCTime (messageTime n) (messageTime m) < 180
      && all (\x -> isNothing (messageCall x) && isNothing (messageFile x)) [m, n]
    box first lastOfRun m = styled (bubbleStyle t (messageMine m) first lastOfRun)
      . styled (\s -> s { wsBackgroundColor = Just (if messageMine m then scAccentSoft p else scSurface p) })
    bubble i m first lastOfRun = case (messageCall m, messageFile m) of
      (Just record, _) -> box True True m $ column
        [ row
            [ middle $ styled (\s -> s { wsWidth = Just (dp t 18), wsHeight = Just (dp t 18) })
                (iconIn (onBubble p (messageMine m)) (callIcon (messageMine m) record))
            , gap t 8
            , middle (label (sfBody f) (if recordMissed record then scError p else onBubble p (messageMine m)) (preview False "" m))
            ]
        , stamp (messageMine m) m
        ]
      (_, Nothing)
        | messageKind m == Tox.MessageNormal, emojiOnly (shownMessage contact m) ->
            styled (\s -> s { wsMargin = Just (dp t bubbleMargin), wsAlignSelf = Just (if messageMine m then SelfEnd else SelfStart) }) $
              column $ label (sized t 48) (scText p) (shownMessage contact m)
                : [ styled (\s -> s { wsAlignSelf = Just (if messageMine m then SelfEnd else SelfStart) }) (stamp False m) | lastOfRun || failed m ]
      (_, Nothing) -> box first lastOfRun m $ column $ wording env (messageMine m) (actor (messageKind m) (author m)) (finding (hFindQuote h cid i)) (quoteAuthor said i)
          (if lastOfRun || failed m then Just (stamp (messageMine m) m)
           -- Still show the pending icon on earlier messages in a run.
           else if messageMine m && messageDelivery m == Pending then Just (deliveryMark env True (deliveryIcon Pending))
           else Nothing)
          (shownMessage contact m)
      (_, Just file)
        | messageMine m || attachmentState file == Complete, Just picture <- bubblePicture env (attachmentPath file) ->
            box True True m $ column $
              [picture, gap t 4]
              ++ [ row (middle (label (sfCaption f) (fadedOnBubble p (messageMine m)) (fileStatus True file)) : stopping i m file)
                 | attachmentState file /= Complete ]
              ++ map (row . pure) (again i m file)
              ++ [stamp (messageMine m) m]
        | otherwise -> box True True m $
            fileCard env (messageMine m) (shownMessage contact m) (fileStatus (messageMine m) file) (fileProgress file)
              ([ w | not (messageMine m), attachmentState file == Waiting
                   , w <- [plainButton env "Decline" (hCancelFile h cid i), plainButton env "Accept" (hTapMessage h cid i)] ]
               ++ stopping i m file ++ again i m file)
              (stamp (messageMine m) m)
    stopping i m file =
      [ bubbleButton env (messageMine m) "Cancel" (hCancelFile h cid i)
      | attachmentState file == Moving || (messageMine m && attachmentState file == Waiting) ]
    -- Don't offer to resend on a linked profile, because its files are stored
    -- on the home device.
    again i m file =
      [ bubbleButton env True "Send again" (hSendAgain h cid i)
      | messageMine m, attachmentState file == Cancelled, isNothing (clientLinked (modelClient model)) ]
    -- onMine is True only when the timestamp sits on our own coloured bubble.
    stamp onMine m = styled (\s -> s { wsAlignSelf = Just SelfEnd }) $ case messageDelivery m of
      -- The home device rejected the message with a reason.
      Failed why -> column [stampRow onMine m, label (sfCaption f) (fadedOnBubble p onMine) why]
      _          -> stampRow onMine m
    stampRow onMine m = timeRow env onMine (messageTime m) $
      deliveryIcon (messageDelivery m) <$ guard (messageMine m && isNothing (messageFile m) && isNothing (messageCall m))
    failed m = case messageDelivery m of
      Failed _ -> True
      _        -> False
    deliveryIcon delivery = case delivery of
      Pending   -> "ic_schedule"
      Sent      -> "ic_done"
      Delivered -> "ic_done_all"
      Failed _  -> "ic_close"

-- | Top bar shown while messages are selected in a chat.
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

-- | Margin around each bubble (in dp). Bubbles in the same run stay this close
-- together, and 'runGap' adds extra vertical space between runs.
bubbleMargin, runGap :: Double
bubbleMargin = 1
runGap = 6

-- | Align a message bubble to the sender side. Adjacent bubbles in a run get
-- smaller corners where they meet.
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

-- | Add 'runGap' above the first bubble in a run.
spaced :: Theme -> Bool -> Widget -> Widget
spaced t first b
  | first = stretched (column [gap t runGap, b])
  | otherwise = b

-- | Get the author of a quote in the given message.
quoteAuthor :: [Uttered] -> MessageId -> Text -> Maybe Text
quoteAuthor said i quote = (\(_, name, _) -> name) <$> originalOf said i quote

-- | Wrap a message with swipe, tap and long-press handlers, and highlight it
-- when selected or found through a quote. Swiping replies to it. Tapping
-- toggles selection in selection mode, and long-pressing opens the message
-- menu.
selectable :: Env -> Model -> [Action] -> Action -> Action -> MessageId -> Widget -> Widget
selectable env model reply tap hold i b = maybe id Swipeable (listToMaybe reply) $ Tappable tap $ LongPressable hold $
  if Set.member i (modelSelected model) || (fst =<< modelSought model) == Just i
    then styled (\s -> s { wsBackgroundColor = Just (faded 0.2 (scAccent p)), wsAlignSelf = Just SelfStretch }) (column [b])
    else b
  where p = thColors (envTheme env)

-- | The message we're replying to, above the message field.
replyBar :: Env -> Handlers -> Text -> Text -> Widget
replyBar env h name quote = composerBar env "ic_reply" ("Reply to " <> name) (Just quote) (hCancelReply h) "Don't reply"

-- | Show the reply or private recipient above the message field. The button
-- cancels it.
composerBar :: Env -> Text -> Text -> Maybe Text -> Action -> Text -> Widget
composerBar env picture title about cancel caption = styled (\s -> s { wsBackgroundColor = Just (scSurface p) }) $ row
  [ gap t 20
  , middle (icon picture)
  , gap t 12
  , grow $ middle $ column $
      maxLines 1 (label (medium (sfSecondary f)) (scAccent p) title)
      : [maxLines 1 (label (sfSecondary f) (scSecondaryText p) (Text.replace "\n" " " line)) | Just line <- [about]]
  , middle (iconButton t cancel "ic_close" caption)
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t

-- | A notice, and the files and places that we'll send with the message.
beforeComposer :: Env -> Handlers -> Model -> Client.Chat -> [Staged] -> [Widget]
beforeComposer env h model chat' staged =
  [ centred (padded t 8 (noticeLabel env (sfSecondary f) notice))
  | Just notice <- [modelNotice model] ]
  ++ [ styled (\s -> s { wsPadding = Just (dp t 8) }) $ scrollRow (zipWith tile [0 ..] staged) | not (null staged) ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    tile k picked = styled (\s -> s { wsBackgroundColor = Just (scSurface p), wsCorners = Just (rounded (dp t 12))
                                  , wsMargin = Just (dp t 4), wsPadding = Just (dp t 4) }) $ column
      [ styled (\s -> s { wsAlignSelf = Just SelfEnd }) (iconButton t (hUnstage h chat' k) "ic_close" "Remove")
      , case picked of
          StagedFile path name _ _
            | Just source <- pictureIn env path ->
                styled (\s -> s { wsWidth = Just (dp t 96), wsHeight = Just (dp t 96), wsCorners = Just (rounded (dp t 8)) }) $
                  Image ImageConfig { icSource = source, icScaleType = ScaleFill }
            | otherwise -> styled (\s -> s { wsWidth = Just (dp t 96) }) $ column
                [ middle $ styled (\s -> s { wsWidth = Just (dp t 36), wsHeight = Just (dp t 36) }) (icon "ic_insert_drive_file")
                , maxLines 2 (label (sfCaption f) (scText p) name) ]
          StagedPlace latitude longitude -> styled (\s -> s { wsWidth = Just (dp t 96) }) $ column
            [ label (sized t 28) (scText p) "\x1F4CD"
            , label (sfCaption f) (scSecondaryText p) (Text.pack (showFFloat (Just 3) latitude "" <> ", " <> showFFloat (Just 3) longitude "")) ]
      ]

-- | The message field with its buttons. The second flag is whether there's
-- something to send.
composer :: Env -> Handlers -> Bool -> Bool -> Bool -> Text -> Widget
composer env h attaches replying writing draft = padded t 4 $ row $
  [ middle (iconButton t (hAttach h) "ic_add" "Attach") | attaches ]
  ++
  [ grow $ middle $ styled (\s -> s { wsMaxLines = Just 6, wsCorners = Just (rounded (dp t 24)), wsMargin = Just (dp t 4) }) $
      TextInput TextInputConfig
        { tiInputType = InputMultiline
        , tiLabel = ""
        , tiHint = "Message"
        , tiValue = draft
        , tiOnChange = hDraft h
        , tiFontConfig = Just (sfBody (thFonts (envTheme env)))
        , tiTextColor = Nothing
        , tiAutoFocus = replying
        }
  , middle $ (if writing then Tappable (hSend h) . Labelled "Send" else id) $ styled
      (\s -> s { wsBackgroundColor = Just (if writing then scAccentSoft p else scSurface p), wsCorners = Just (rounded (dp t 26))
               , wsPadding = Just (dp t 14), wsMargin = Just (dp t 4) })
      (if writing then iconIn (scTextOnAccentSoft p) "ic_send" else icon "ic_send")
  ]
  where
    t = envTheme env
    p = thColors t

-- | List the messages of a chat. If the user scrolled up, a button goes to the latest messages and counts the new ones.
messageList :: Env -> Handlers -> Model -> Text -> [LayoutItem] -> Widget
messageList env h model empty items = grow $ column $ (: notFound) $ grow $ Stack $
  -- Another chat needs a new list, because we may have scrolled up in this one.
  keyedItem (keyOf (show (openChat model))) (styled (\s -> s { wsPadding = Just (dp t 16), wsPaddingY = Just (dp t 8) })
    (LazyColumn LazyConfig { lcItems = items, lcAtEnd = True, lcOnScroll = Just (hScrolled h), lcJump = modelJump model }))
  : [ item (centred (padded t 24 (label (sfBody (thFonts t)) (scSecondaryText p) empty))) | null items ]
  ++ [ item $ styled (\s -> s { wsAlignSelf = Just SelfEnd, wsMargin = Just (dp t 16) }) $ column $
         [ middle (badge unseen) | unseen > 0 ]
         ++ [ Tappable (hJump h) $ Labelled (if unseen > 0 then "New messages: " <> Text.pack (show unseen) else "Latest messages") $ styled
                -- Add a border because our own bubbles have the same colour.
                (\s -> s { wsBackgroundColor = Just (scAccentSoft p), wsCorners = Just (rounded (dp t 12)), wsPadding = Just (dp t 8)
                         , wsBorderColor = Just (scSeparator p) })
                (iconIn (scTextOnAccentSoft p) "ic_keyboard_arrow_down") ]
     | modelAway model ]
  where
    t = envTheme env
    p = thColors t
    -- In the open chat, only a linked profile has unread messages. The user may
    -- read them on another device.
    unseen = modelUnseen model + case openChat model of
      Just (Client.FriendChat cid) -> maybe 0 contactUnread (Map.lookup cid (clientContacts (modelClient model)))
      Just (Client.GroupChat gid)  -> maybe 0 groupUnread (Map.lookup gid (clientGroups (modelClient model)))
      Nothing                      -> 0
    notFound = [ centred (padded t 8 (label (sfSecondary (thFonts t)) (scSecondaryText p) "Original not found"))
               | Just (Nothing, _) <- [modelSought model] ]

-- | Heading above the first message of a day.
dayPill :: Env -> UTCTime -> Widget
dayPill env time = styled (\s -> s { wsAlignSelf = Just SelfCenter, wsBackgroundColor = Just (scSurface p), wsCorners = Just (rounded (dp t 12))
                                   , wsPadding = Just (dp t 12), wsPaddingY = Just (dp t 4), wsMargin = Just (dp t 10) }) $
  column [label (medium (sfCaption (thFonts t))) (scSecondaryText p) (dayHeading env time)]
  where
    t = envTheme env
    p = thColors t

-- | The name to show with a message if it's an action.
actor :: Tox.MessageType -> Text -> Maybe Text
actor kind name = name <$ guard (kind == Tox.MessageAction)

-- | Text of a message, with quotes in blocks. Tapping a quote runs the action.
-- A place has its coordinates below. The time and delivery state go after the
-- last line.
wording :: Env -> Bool -> Maybe Text -> Maybe Action -> (Text -> Maybe Text) -> Maybe Widget -> Text -> [Widget]
wording env mine acts find' author end body = case (location body, acts, break (not . fst) (textParts body)) of
    (Just (latitude, longitude), _, _) ->
      [ label (sfBody f) colour (shortened body)
      , label (sfCaption f) (fadedOnBubble p mine) (Text.pack (showFFloat (Just 5) latitude "" <> ", " <> showFFloat (Just 5) longitude "")) ]
      ++ [atEnd e | Just e <- [end]]
    (_, Just name, (quotes, (_, said) : rest)) -> go (quotes ++ (False, attributed name Tox.MessageAction said) : rest)
    _ -> go (textParts body)
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    colour = onBubble p mine
    widest = min (dp t 560) (thScreenWidth t * 0.6)
    go = \case
      []               -> []
      [(False, said)]  -> [row (own said : concat [[gap t 8, atEnd e] | Just e <- [end]])]
      [(True, quote)]  -> quoted quote : [atEnd e | Just e <- [end]]
      (True, q) : rest -> quoted q : go rest
      (False, s) : rest -> own s : go rest
    atEnd = styled (\s -> s { wsAlignSelf = Just SelfEnd })
    own said = styled (\s -> s { wsMaxWidth = Just widest }) (label ((if isJust acts then italic else id) (sfBody f)) colour said)
    quoted quote = maybe id Tappable find' $ styled (\s -> s { wsMargin = Just (dp t 2), wsBackgroundColor = Just (faded 0.08 colour), wsCorners = Just (rounded (dp t 6)) }) $ row
      [ styled (\s -> s { wsWidth = Just (dp t 3), wsAlignSelf = Just SelfStretch, wsBackgroundColor = Just (faded 0.5 colour) }) (text "")
      , styled (\s -> s { wsPadding = Just (dp t 8), wsPaddingY = Just (dp t 4) }) $ column $
          [ maxLines 1 (label (medium (sfSecondary f)) colour name) | Just name <- [author quote] ]
          ++ [ styled (\s -> s { wsMaxWidth = Just (widest - dp t 20), wsMaxLines = Just 4 }) (label (sfSecondary f) (faded 0.8 colour) quote) ]
      ]

-- | Show the time of a message. Our messages also have an icon for their delivery state.
timeRow :: Env -> Bool -> UTCTime -> Maybe Text -> Widget
timeRow env mine time mark = row $
  label (sfCaption (thFonts t)) (fadedOnBubble (thColors t) mine) (localTime env (clockFormat env) time)
    : concat [[gap t 3, middle (deliveryMark env mine name)] | Just name <- [mark]]
  where t = envTheme env

deliveryMark :: Env -> Bool -> Text -> Widget
deliveryMark env mine = styled (\s -> s { wsWidth = Just (dp t 14), wsHeight = Just (dp t 14) }) . iconIn (fadedOnBubble (thColors t) mine)
  where t = envTheme env

-- | The same colour with less opacity.
faded :: Double -> Color -> Color
faded opacity c = c { colorAlpha = round (opacity * fromIntegral (colorAlpha c)) }

-- | Show the type, name and state of a file. The buttons are below.
fileCard :: Env -> Bool -> Text -> Text -> Maybe Double -> [Widget] -> Widget -> Widget
fileCard env mine name state progress buttons end = styled (\s -> s { wsWidth = Just (min (dp t 260) (thScreenWidth t * 0.6)) }) $ column $
  [ row
      [ middle $ styled (\s -> s { wsCorners = Just (rounded (dp t 8)), wsBackgroundColor = Just (faded 0.15 colour) }) $
          atLeast t 40 $ padded t 2 $ centred (label (medium (sfCaption f)) colour (if Text.null extension then "FILE" else extension))
      , gap t 10
      , grow $ middle $ column [maxLines 1 (label (sfBody f) colour name), label (sfCaption f) (fadedOnBubble p mine) state]
      ]
  ]
  ++ concat [ [gap t 8, row [bar done colour, bar (1 - done) (faded 0.2 colour)]] | Just done <- [progress] ]
  ++ [ styled (\s -> s { wsAlignSelf = Just SelfEnd }) (row buttons) | not (null buttons) ]
  ++ [ gap t 4 | null buttons ]
  ++ [ styled (\s -> s { wsAlignSelf = Just SelfEnd }) end ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    colour = onBubble p mine
    extension = Text.toUpper (Text.take 4 (Text.drop 1 (Text.pack (takeExtension (Text.unpack name)))))
    bar share tint = styled (\s -> s { wsWeight = Just (max 0.001 share), wsHeight = Just (dp t 4), wsBackgroundColor = Just tint }) (text "")

-- | Get the finished fraction of a file transfer.
fileProgress :: Attachment -> Maybe Double
fileProgress a
  | attachmentState a `elem` [Moving, Interrupted], attachmentSize a > 0 =
      Just (min 1 (fromIntegral (attachmentDone a) / fromIntegral (attachmentSize a)))
  | otherwise = Nothing

-- | Video stream names for the remote peer and our own camera.
peerStream, selfStream :: Text
peerStream = "peer"
selfStream = "self"

lastEntry :: Group -> Maybe GroupEntry
lastEntry g = case reverse (groupEntries g) of
  e : _ -> Just e
  []    -> Nothing

-- | Format a group entry preview for the chat list.
entryPreview :: Profile -> Group -> GroupEntry -> Text
entryPreview own g (GroupEntry _ what _) = case what of
  Said who kind body _ _ -> attributed by kind (shortened said)
    where (by, said) = maybe (us kind, shownText False body) (\m -> uttered own g m (shownText False body)) who
  SharedFile who file _ -> sharedText who file
  PrivateFrom who kind said -> attributed (memberLabel who <> " (privately)") kind (shortened (shownText False said))
  PrivateTo who kind said _ -> attributed (us kind <> " to " <> memberLabel who <> " (privately)") kind (shortened (shownText False said))
  other -> fromMaybe "" (noticeText other)
  where us kind = fromMaybe "You" (actor kind (groupNick own))

-- | Minimum number of consecutive join/leave notices to collapse into a single
-- line. Mobile members reconnect frequently, so this keeps chats readable.
manyComings :: Int
manyComings = 3

-- | Summarise who joined and who left (each list is deduplicated, e.g.
-- "Alice, Bob and 3 others joined; Carol left").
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

phaseText :: Group -> Text
phaseText g = case groupPhase g of
  Joining                         -> "Joining\x2026"
  InGroup                         -> ""
  Refused Tox.JoinFailFull        -> "Couldn't join: the group is full"
  Refused Tox.JoinFailBadPassword -> "Couldn't join: wrong password"
  Refused Tox.JoinFailUnknown
    | groupKept g                 -> "Couldn't join"
    | otherwise                   -> "Couldn't join. Ask for a new invite."
  Gone                            -> "You left this group"
  Kicked                          -> "You were removed from this group"

-- | The reason why 'groupMaySpeak' is false.
silenceText :: Group -> Text
silenceText g
  | groupSelfRole g == Just Tox.Observer = "You can only read in this group."
  | (Tox.groupVoice <$> groupSettings g) == Just Tox.VoiceFounder = "Only the founder can write in this group."
  | otherwise = "Only moderators can write in this group."

-- | Status label shown under a name, or 'Nothing' when online.
statusName :: Tox.UserStatus -> Maybe Text
statusName = \case
  Tox.Away   -> Just "Away"
  Tox.Busy   -> Just "Busy"
  Tox.Online -> Nothing

roleName :: Tox.Role -> Maybe Text
roleName = \case
  Tox.Founder   -> Just "Founder"
  Tox.Moderator -> Just "Moderator"
  Tox.Observer  -> Just "Can only read"
  Tox.User      -> Nothing

groupChat :: Env -> Handlers -> Model -> GroupId -> Group -> Widget
groupChat env h model gid@(GroupId chatKey) g = messageField $
  [ if not (Set.null (modelSelected model)) then selectionBar env h model else
    appBar t
      [ if envBeside env then gap t 12 else iconButton t (hBack h) "ic_arrow_back" "Back"
      , grow $ Tappable (hGroupDetails h gid) $ row
          [ middle (groupAvatar env 38 chatKey)
          , gap t 12
          , grow $ middle $ column
              [ maxLines 1 (label (medium (sfHeading f)) (scText p) (groupLabel g))
              , maxLines 1 (label (sfCaption f) (scSecondaryText p) (groupSubtitle g))
              ]
          ]
      , iconButton t (hGroupDetails h gid) "ic_info" "About the group"
      ]
  , messageList env h model "No messages yet" (entries Nothing (groupEntries g))
  ]
  ++ [ note (if groupPhase g == Joining then scSecondaryText p else scError p) (phaseText g) | groupPhase g /= InGroup ]
  ++ [ note (scSecondaryText p) (silenceText g) | groupPhase g == InGroup, not writes ]
  ++ [ card env "Join again" $
         input env InputPassword (hPassword h) "Password" password
         : [ label (sfCaption f) (scError p) e | Just e <- [passwordError password] ]
         ++ [ row [saveButton env (not (Text.null password) && isNothing (passwordError password)) "Join" (hJoinAgain h gid)] ]
     | groupPhase g == Refused Tox.JoinFailBadPassword ]
  -- Without a saved state, Tox doesn't have the group.
  ++ [ middle (secondaryButton env "Try again" (hJoinAgain h gid))
     | Refused why <- [groupPhase g], why /= Tox.JoinFailBadPassword, isJust (groupSaved g) ]
  ++ beforeComposer env h model (Client.GroupChat gid) staged
  ++ [ replyBar env h (fromMaybe "" (listToMaybe [name | (j, name, _) <- said, j == i])) text'
     | writes, Just (i, text') <- [reply] ]
  ++ [ composerBar env "ic_reply" ("Only to " <> memberLabel m) Nothing (hEndPrivate h) "Write to everyone"
     | writes, groupPhase g == InGroup, Just m <- [private] ]
  where
    note colour = centred . padded t 12 . label (sfSecondary f) colour
    messageField
      | writes = (`stackedOn` composer env h attaches (isJust reply) (not (Text.null (Text.strip draft) && null staged)) draft)
      | otherwise = column
    private = privateMember model g
    writes = groupPhase g `elem` [Joining, InGroup] && if isJust private then groupSelfRole g /= Just Tox.Observer else groupMaySpeak g
    -- We can only share files with the whole group.
    attaches = groupPhase g == InGroup && groupMaySpeak g && isNothing private
    staged = if attaches then Map.findWithDefault [] (Client.GroupChat gid) (clientStaged client) else []
    client = modelClient model
    t = envTheme env
    p = thColors t
    f = thFonts t
    draft = Map.findWithDefault "" gid (clientGroupDrafts client)
    password = modelPassword model
    reply = replyingTo client (Client.GroupChat gid)
    said = saidIn client (Client.GroupChat gid)
    day = dayIn (envZone env) . entryTime
    entries _ [] = []
    entries before (e : es) =
      [ keyedItem (dayKey (day e)) (dayPill env (entryTime e))
      | fmap day before /= Just (day e) ]
      ++ case span (\x -> comingOrGoing x && day x == day e) (e : es) of
        (run, rest) | length run >= manyComings ->
          keyedItem (messageKey (entryId e)) (centred . padded t 4 $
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
    -- Only text messages (not files or notices) are selectable.
    held e
      | isJust (entryText e) = selectable env model [hReplyEntry h gid (entryId e) | groupMaySpeak g, Said {} <- [entryWhat e]] (hTapEntry h gid (entryId e)) (hHoldEntry h gid (entryId e)) (entryId e)
      | otherwise = id
    finding action = if Set.null (modelSelected model) then Just action else Nothing
    comingOrGoing x = case entryWhat x of
      Arrived _  -> True
      Departed _ -> True
      _          -> False
    -- Show the sender name above the first message in a run.
    entry first this lastOfRun = case entryWhat this of
          SharedFile who file _ ->
            let mine = isNothing who
                name = fromMaybe "File" (groupFileName file)
                bubble = styled (bubbleStyle t mine True True)
                  . styled (\s -> s { wsBackgroundColor = Just (if mine then scAccentSoft p else scSurface p) }) . column
                heading = [ label (bold (sfCaption f)) (scAccent p) (maybe "You" memberLabel who) | first, not mine ]
            in bubble $ heading ++ case groupFileData file of
              Just a | attachmentState a == Complete, Just picture <- bubblePicture env (attachmentPath a) ->
                [picture, stamp mine (Just Delivered) (entryTime this)]
              attachment ->
                [ fileCard env mine name (maybe "" (groupFileStatus mine file) attachment) (fileProgress =<< attachment)
                    -- Files from other members only download on request.
                    ([ plainButton env "Download" (hGroupFile h gid (groupFileId file))
                     | not mine, groupKept g, Just a <- [attachment], attachmentState a `elem` [Waiting, Interrupted] ]
                     ++ [ plainButton env "Pause" (hPauseGroupFile h gid (groupFileId file))
                        | not mine, Just a <- [attachment], attachmentState a == Moving ])
                    (stamp mine (fileMark =<< attachment) (entryTime this)) ]
          Said who kind body delivery _ ->
            let mine = isNothing who
                (by, text') = maybe (groupNick (clientProfile client), shownText False body) (`utter` shownText False body) who
            in styled (bubbleStyle t mine first lastOfRun)
              . styled (\s -> s { wsBackgroundColor = Just (if mine then scAccentSoft p else scSurface p) }) $ column $
              [ label (bold (sfCaption f)) (scAccent p) by | first, not mine ]
              ++
              wording env mine (actor kind by) (finding (hFindEntryQuote h gid (entryId this))) (quoteAuthor said (entryId this))
                (if lastOfRun then Just (stamp mine (Just delivery) (entryTime this)) else Nothing)
                text'
          PrivateFrom who kind body -> privately False (actor kind (memberLabel who)) ("Privately from " <> memberLabel who) (shownText False body) Delivered
          PrivateTo who kind body delivery -> privately True (actor kind (groupNick (clientProfile client))) ("Privately to " <> memberLabel who) (shownText False body) delivery
          _ -> centred . padded t 4 $
                 label (sfCaption f) (scSecondaryText p) (entryPreview (clientProfile client) g this)
      where
        privately mine acts heading body delivery = styled (bubbleStyle t mine True True)
          . styled (\s -> s { wsBackgroundColor = Just (if mine then scAccentSoft p else scSurface p) }) $ column $
          label (bold (sfCaption f)) (scError (onAccent mine p)) heading
          : wording env mine acts Nothing (quoteAuthor said (entryId this)) (Just (stamp mine (Just delivery) (entryTime this))) body
    utter = uttered (clientProfile client) g
    -- Same grouping as in 1:1 chats, except relayed messages are also grouped
    -- by the relayed sender name.
    together a b = case (entryWhat a, entryWhat b) of
      (Said x _ tx _ _, Said y _ ty _ _) -> fmap memberKey x == fmap memberKey y && fmap (author tx) x == fmap (author ty) y
                                        && day a == day b && diffUTCTime (entryTime b) (entryTime a) < 180
      _ -> False
    author body m = fst (utter m body)
    stamp mine delivery time = styled (\s -> s { wsAlignSelf = Just SelfEnd }) $ timeRow env mine time $
      (\d -> if d == Pending then "ic_schedule" else "ic_done") <$> (guard mine *> delivery)
    -- Mark our file as sent once it's complete. Interrupted or cancelled files
    -- don't get an icon.
    fileMark a = case attachmentState a of
      Complete -> Just Delivered
      Moving   -> Just Pending
      Waiting  -> Just Pending
      _        -> Nothing

groupDetails :: Env -> Handlers -> Model -> GroupId -> Group -> Widget
groupDetails env h model gid@(GroupId chatKey) g = page env h (groupLabel g) $
  [ styled (\s -> s { wsMargin = Just (dp t 8) }) $ column $
      [ middle (groupAvatar env 96 chatKey)
      , gap t 8
      , centred (label (sized t 24) (scText p) (groupLabel g))
      , gap t 4
      , middle $ row
          [ middle (tag env kind)
          , gap t 8
          , middle (label (sfBody f) (scSecondaryText p) (groupSubtitle g))
          ]
      ]
      ++ concat [[gap t 8, centred (label (sfSecondary f) (scSecondaryText p) audioNote)] | groupKind g == AudioConference]
  ]
  -- Conferences only have a title, not a topic.
  ++ [ card env "Topic" topic | ngc ]
  ++ [ card env "People" $
         intersperse (divider t) (take shown people)
         ++ [ row [plainButton env ("See all " <> Text.pack (show (length people))) (hShowEveryone h)] | length people > shown ]
         ++ [ row [secondaryButton env "Invite friends" (hInviteFriends h gid)] ]
     | inside ]
  ++
  [ card env "Notifications" $
      cardSwitch env (hMuteGroup h gid) "Mute"
        (if silent then fromMaybe "Muted" (mutedUntil env (groupMute g)) else "Every message notifies") silent
      : [ cardSwitch env (hToggleMentions h gid) "Still notify me when mentioned" "Includes private messages in this group" (groupMentions g)
        | silent ]
  ]
  -- Conferences don't support file sharing.
  ++ [ card env "Messages"
         [ cardRow env (hGroupPictures h gid) "Send pictures"
             (maybe "Original format" (("As " <>) . formatName) (pictureFormat =<< groupPictures g)) [] ]
     | ngc ]
  ++ relaying
  ++ [ card env "Settings" (settingsOf current)
     | ngc, inside, groupSelfRole g == Just Tox.Founder, Just current <- [groupSettings g] ]
  ++ [ card env "Chat ID"
         [ label (sfSecondary f) (scSecondaryText p) "Anyone can join with this."
         , label (monospace (sfSecondary f)) (scText p) (groupedId chatKey)
         , row [secondaryButton env "Copy" (hCopyChatId h gid)]
         ]
     | ngc, not private ]
  ++
  [ card env "Leave" $
      [ row [dangerButton env ("Leave the " <> kindName (groupKind g)) (hLeaveGroup h gid)] | groupKept g ]
      ++ [ row [dangerButton env "Delete chat" (hDeleteGroup h gid)] ]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    ngc = groupKind g == NgcGroup
    inside = groupPhase g == InGroup
    private = maybe True Tox.groupPrivate (groupSettings g)
    kind = case groupKind g of
      NgcGroup | private   -> "Private group"
               | otherwise -> "Public group"
      _ -> capitalised (kindName (groupKind g))
    silent = groupMuted (envNow env) g
    -- Tox may still reject a new topic if the founder locks it meanwhile.
    topic
      | inside && groupMayTopic g =
          input env InputMultiline (hTopic h) "Topic" (modelTopic model)
            : [ row [saveButton env (Text.strip (modelTopic model) /= groupTopic g) "Set the topic" (hApplyTopic h)] ]
      | otherwise = [label (sfBody f) (scText p) (if Text.null (groupTopic g) then "No topic." else groupTopic g)]
    settingsOf current =
      [ cardSwitch env (hPrivacy h gid) "Private" "Only invited friends can join." (Tox.groupPrivate current)
      , divider t
      , cardSwitch env (hTopicLock h gid) "Lock the topic" "Only moderators can change it." (Tox.groupTopicLock current)
      , divider t
      , cardRow env (hVoice h gid) "Who can speak" (voiceName (Tox.groupVoice current)) []
      , divider t
      , input env InputPassword (hGroupPassword h) "Password (empty for none)" (modelGroupPassword model)
      , input env InputNumber (hPeerLimit h) "Most people at once" (modelPeerLimit model)
      ]
      ++ [ row [saveButton env ((modelPeerLimit model, modelGroupPassword model) /= groupLimits current) "Save" (hApplyGroupSettings h)] ]
    senders = relayCounts g
    relaying = case groupRelayBot g of
      Just bot -> [ card env "Relay bot" $
        label (sfSecondary f) (scAccent p) ("Relayed by " <> maybe "the bot" memberLabel (lookup bot [(memberKey m, m) | (m, _, _) <- senders]))
          : [ row [ grow (label (sfBody f) (scText p) name), middle (label (sfCaption f) (scSecondaryText p) (listTime env time)) ]
            | (name, time) <- relayedThrough (clientProfile (modelClient model)) g ]
          ++ [ row [plainButton env "Stop showing names from the relay bot" (hStopRelay h gid)] ] ]
      Nothing -> [ card env "Relay bot"
        [ label (sfSecondary f) (scSecondaryText p) "For a bot that carries messages from elsewhere as \"<name> text\"."
        , row [plainButton env "Show names from a relay bot" (hRelayBot h gid)]
        ] | any (\(_, relays, _) -> relays > 0) senders ]
    shown = if modelEveryone model then length people else 5
    people = person (ownKey model) (profileNickname (clientProfile (modelClient model)) <> " (you)") (groupSelfRole g) Nothing
      : [ Tappable (hMember h gid n) (person (memberKey m) (memberLabel m) (Map.lookup n (groupRoles g)) (Map.lookup n (groupStatuses g)))
        | (n, m) <- sortOn (\(n, m) -> (Map.findWithDefault Tox.User n (groupRoles g), Text.toCaseFold (memberLabel m))) (Map.toList (groupMembers g)) ]
    person key name role status = row
      [ middle (avatar env 36 key Nothing)
      , gap t 12
      , grow $ middle $ column $
          maxLines 1 (label (sfBody f) (scText p) name)
            : [label (sfCaption f) (scAccent p) r' | Just r' <- [roleName =<< role]]
            ++ [label (sfCaption f) (scSecondaryText p) s | Just s <- [statusName =<< status]]
      ]

voiceName :: Tox.Voice -> Text
voiceName = \case
  Tox.VoiceAll        -> "Everyone except observers"
  Tox.VoiceModerators -> "Moderators"
  Tox.VoiceFounder    -> "Founder only"

-- | List of friends we can invite to a group. We only show online friends,
-- because Tox can't invite offline ones.
inviteFriends :: Env -> Handlers -> Model -> GroupId -> Group -> Widget
inviteFriends env h model gid g = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) ("Invite to " <> groupLabel g))]
  , grow $ scrollColumn $
      [ padded t 16 (noticeLabel env (sfSecondary f) notice) | Just notice <- [modelNotice model] ]
      ++ (if null online then [padded t 16 (label (sfSecondary f) (scSecondaryText p) "No friends are online")] else map friend online)
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    online = [ (cid, c) | (cid, c) <- contactOrder (modelClient model), contactOnline c ]
    friend (cid@(ContactId key), c) = Tappable (hInviteFriend h gid cid) $ inRow t $ row
      [ middle (avatar env 44 key (Just (contactPresence c)))
      , gap t 14
      , grow (middle (label (sfBody f) (scText p) (contactLabel cid c)))
      ]

-- | Group invite screen. We ask for the password up front because Tox only
-- checks it after consuming the single-use invite.
inviteScreen :: Env -> Handlers -> Model -> ContactId -> GroupId -> Invite -> Widget
inviteScreen env h model cid gid@(GroupId chatKey) invite = page env h "Group invite"
  [ styled (\s -> s { wsMargin = Just (dp t 8) }) $ column
      [ middle (groupAvatar env 96 chatKey)
      , gap t 12
      , centred (label (sized t 24) (scText p) (inviteLabel invite))
      , centred (label (sfSecondary f) (scSecondaryText p) (friend <> " invited you to " <> article (kindName (inviteKind invite))))
      ]
  , card env "Join" $
      -- Conferences don't have passwords.
      concat
      [ [ input env InputPassword (hPassword h) "Password (optional)" (modelPassword model)
        , label (sfCaption f) (scSecondaryText p) "Only if the group requires one. If it's wrong, you can enter it again." ]
      | inviteKind invite == NgcGroup ]
      ++ [ label (sfSecondary f) (scSecondaryText p) audioNote | inviteKind invite == AudioConference ]
      ++ [ row [primaryButton env "Join" (hJoin h cid gid), gap t 8, secondaryButton env "Decline" (hDecline h cid gid)] ]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    friend = maybe "A friend" (contactLabel cid) (Map.lookup cid (clientContacts (modelClient model)))

-- | Number of people in a group (including us) or the reason we aren't in it.
groupSubtitle :: Group -> Text
groupSubtitle g = case groupPhase g of
  InGroup | Map.null (groupMembers g) -> "1 person"
          | otherwise -> Text.pack (show (Map.size (groupMembers g) + 1)) <> " people"
  _ -> phaseText g

audioNote :: Text
audioNote = "Audio isn't supported. You can only chat by text."

article :: Text -> Text
article noun = (if Text.take 1 noun `elem` ["a", "e", "i", "o", "u"] then "an " else "a ") <> noun

-- | Format the mute expiry time. This includes the date unless it ends today.
mutedUntil :: Env -> Maybe Mute -> Maybe Text
mutedUntil env = \case
  Just (MutedUntil end) -> Just ("Muted until " <> listTime env end <> clock end)
  _                     -> Nothing
  where
    clock end
      | listTime env end == localTime env (clockFormat env) end = ""
      | otherwise = ", " <> localTime env (clockFormat env) end

-- | Banner shown above every screen while a call is hidden (including calls in
-- other profiles). Tapping it returns to the call.
callBanner :: Env -> Action -> Call -> Widget
callBanner env returning c = Tappable returning $
  styled (\s -> s { wsBackgroundColor = Just green, wsPadding = Just (dp t 12) }) $ row $
    case callPhase c of
      -- A ringing call can't be hidden, so this is only for another profile.
      Ringing       -> [grow (label (sfBody f) onGreen "Incoming call")]
      Talking since -> [grow returnTo, label (sfBody f) onGreen (duration (round (diffUTCTime (envNow env) since)))]
      _             -> [grow returnTo, label (sfBody f) onGreen "Calling\x2026"]
  where
    returnTo = label (sfBody f) onGreen "Return to call"
    t = envTheme env
    f = thFonts t
    (green, onGreen) = callColours (thColors t)

-- | Whether a screen shows notices next to what they are about. We show them on
-- top of the others.
placesNotices :: Screen -> Bool
placesNotices current = case current of
  Chat _                -> True
  GroupChat _           -> True
  InviteFriendsScreen _ -> True
  AddScreen             -> True
  NewProfileScreen      -> True
  UnlockScreen          -> True
  LinkScreen            -> True
  BackupScreen          -> True
  ProxyScreen           -> True
  SettingsScreen        -> True
  _                     -> False

banner :: Env -> Remark -> Widget
banner env notice = styled (\s -> s { wsBackgroundColor = Just (scSurface p) }) $ padded t 12 $ noticeLabel env (sfSecondary f) notice
  where
    t = envTheme env
    p = thColors t
    f = thFonts t

-- | Full-screen call view. Shows remote video when active (otherwise the
-- contact avatar and name). When sending video, a self-view is shown in the
-- corner.
callScreen :: Env -> Handlers -> Call -> PhoneCall -> Contact -> Widget
callScreen env h c phone contact = styled (\s -> s { wsBackgroundColor = Just (scSurface p) }) $ column
  [ grow $ stack $
      ( if peerVideo
          then stretched (video peerStream ScaleFill)
          else column
            [ grow (text "")
            , middle (avatar env 120 key Nothing)
            , gap t 24
            , centred (styled (\s -> s { wsPadding = Just (dp t 24), wsPaddingY = Just 0 }) (label (sized t 28) (scText p) (contactLabel (callContact c) contact)))
            , gap t 8
            , centred (label (sfBody f) (scSecondaryText p) status)
            , grow (text "")
            ] )
      -- Overlay the name and call timer on top of the remote video.
      : [ stretched $ column
            [ middle $ styled
                (\s -> s { wsBackgroundColor = Just videoScrim, wsCorners = Just (rounded (dp t 20))
                         , wsPadding = Just (dp t 12), wsMargin = Just (dp t 16) }) $ column
                [ centred (label (sized t 20) white (contactLabel (callContact c) contact))
                , centred (label (sfSecondary f) white status)
                ]
            , grow (text "")
            ]
        | peerVideo ]
      ++ [ styled (\s -> s { wsWidth = Just (dp t 108), wsHeight = Just (dp t 144), wsMargin = Just (dp t 16)
                          , wsAlignSelf = Just SelfEnd, wsCorners = Just (rounded (dp t 12)) })
             (video selfStream ScaleFill)
        | callCamera c && not relayed ]
      ++ [ styled (\s -> s { wsAlignSelf = Just SelfStart, wsMargin = Just (dp t 8) })
             (roundButton t (if peerVideo then (videoScrim, white) else toggled False) (hHideCall h) "ic_keyboard_arrow_down" "Hide call")
        | callPhase c /= Ringing ]
  , padded t 32 $ row [grow (column [middle b]) | b <- buttons]
  ]
  where
    talking = case callPhase c of
      Talking _ -> True
      _         -> False
    -- A linked device is handling this call, so we're only relaying it.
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
      _ | relayed -> [hangUp]
      Ringing ->
        [ hangUp
        , roundButton t (callColours p) (hAnswer h False) "ic_call" "Answer"
        , roundButton t (callColours p) (hAnswer h True) "ic_videocam" "Answer with video"
        ]
      _ ->
        -- Only show the audio route button if there's more than one output.
        [ routeButton | length (callRoutes phone) > 1 ]
        ++ [ if callCamera c
               then roundButton t (toggled True) (hCamera h) "ic_videocam" "Turn camera off"
               else roundButton t (toggled False) (hCamera h) "ic_videocam_off" "Turn camera on" ]
        ++ [ roundButton t (toggled False) (hFlipCamera h) "ic_flip_camera" "Switch camera" | callCamera c ]
        ++
        [ if callMuted c
            then roundButton t (toggled True) (hMute h) "ic_mic_off" "Unmute"
            else roundButton t (toggled False) (hMute h) "ic_mic" "Mute"
        , hangUp
        ]
    hangUp = roundButton t (scError p, scBackground p) (hHangUp h) "ic_call_end" "Hang up"
    toggled on = if on then (scAccentSoft p, scTextOnAccentSoft p) else (scSurface p, scText p)
    routeButton
      | length (callRoutes phone) <= 2 = roundButton t (toggled (callRoute phone == Speaker)) (hRoute h) "ic_volume_up" "Speaker"
      | otherwise = roundButton t (toggled False) (hRoute h) routeIcon (routeName (callRoute phone))
    routeIcon = case callRoute phone of
      Earpiece  -> "ic_call"
      Speaker   -> "ic_volume_up"
      Wired     -> "ic_headset"
      Bluetooth -> "ic_bluetooth"

-- | List key for a day heading. It's negative, so it can't collide with
-- 'messageKey'.
dayKey :: Day -> Int
dayKey = negate . (+ 1) . fromIntegral . toModifiedJulianDay

-- | Get the picture in a file. Returns 'Nothing' for other files, and if the
-- platform can't show the picture.
pictureIn :: Env -> FilePath -> Maybe ImageSource
pictureIn env path
  | Just bitmap <- envDecoded env path = Just (ImageData bitmap)
  | isPicture path, isJust (envPictureSize env path) = Just (ImageFile path)
  | otherwise = Nothing

-- | Check if a file is a picture that platforms may be able to show.
isPicture :: FilePath -> Bool
isPicture path = map toLower (takeExtension path)
  `elem` [".jpg", ".jpeg", ".png", ".gif", ".webp", ".bmp", ".heic", ".heif", ".avif"]

-- | Show the picture in a file. Keep the aspect ratio, capped at 3:4 portrait.
bubblePicture :: Env -> FilePath -> Maybe Widget
bubblePicture env path = do
  source <- pictureIn env path
  (across, down) <- envPictureSize env path
  let t = envTheme env
      width = thScreenWidth t * 0.6
      height = min (width * 4 / 3) (width * fromIntegral down / fromIntegral across)
  pure $ styled (\s -> s { wsWidth = Just width, wsHeight = Just height, wsCorners = Just (rounded (dp t 12)) }) $
    Image ImageConfig { icSource = source, icScaleType = ScaleFill }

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

-- | Format the status of a group file. Our own files are in state 'Moving'
-- while being hashed, and paused downloads wait for the user to resume rather
-- than for a peer to reconnect.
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
profile env h model = page env h "Me" $
  [ styled (\s -> s { wsMargin = Just (dp t 8) }) $ column
      [ middle $ Tappable (hPickAvatar h) $ Labelled "Choose picture" (avatar env 96 (ownKey model) (Just (ownPresence client)))
      , middle $ row $ case profileAvatar current of
          Nothing -> [plainButton env "Add a picture" (hPickAvatar h)]
          Just _  -> [plainButton env "Change picture" (hPickAvatar h), plainButton env "Remove" (hRemoveAvatar h)]
      , centred (label (sfBody f) (scSecondaryText p) (accountText client))
      ]
  , card env "Name and status" $
      [ input env InputText (hNickname h) "Name" (modelNickname model)
      , input env InputText (hStatus h) "Status message" (modelStatus model)
      ]
      ++ concat
         [ [ input env InputText (hDeviceName h) "Device name" (modelDeviceName model)
           , label (sfCaption f) (scSecondaryText p) "Your other devices show this name." ]
         | isJust (clientLinked client) ]
      ++ [ label (sfCaption f) (scError p) err | Just err <- [profileError (modelNickname model) (modelStatus model) (modelDeviceName model)] ]
      ++ [ row [saveButton env (not saved) "Save" (hApplyProfile h)]
         , choices env [(awayName status, status == profileAway current, hSetAway h status) | status <- aways] ]
  , card env "My Tox ID" $
      [ label (sfSecondary f) (scSecondaryText p) "Friends add you with this. It's safe to share."
      , qrCode env (envQr env)
      ]
      ++ ownId env h model
  , card env "Export"
      [ label (sfSecondary f) (scSecondaryText p)
          "A .tox file exports this Tox ID and friend list for another Tox app or device (without chat history). \
          \It contains your secret key, so keep it safe."
      , row [secondaryButton env "Export as .tox" (hExport h)]
      ]
  ]
  ++ [ devicesCard env h model | isNothing (clientLinked client) ]
  ++ [ card env "Delete"
         [ label (sfSecondary f) (scSecondaryText p)
             "Delete this profile, its Tox ID and its chats from this device. Your other profiles stay."
         , row [dangerButton env "Delete this profile" (hDeleteProfile h)]
         ]
     | length (modelProfiles model) > 1, isNothing (clientCall client) ]
  ++ [ centred (padded t 8 (label (sfCaption f) (scSecondaryText p) ("hTox " <> version))) ]
  where
    client = modelClient model
    t = envTheme env
    p = thColors t
    f = thFonts t
    current = clientProfile client
    saved = Text.strip (modelNickname model) == profileNickname current
      && Text.strip (modelStatus model) == profileStatus current
      && maybe True ((== Text.strip (modelDeviceName model)) . Linked.deviceName (modelDevice model)) (clientLinked client)

-- | Choose which profiles to include in a backup.
backup :: Env -> Handlers -> Model -> Widget
backup env h model = page env h "Back up profiles"
  [ card env "Profiles" $
      map account (modelProfiles model)
      ++ [ label (sfSecondary f) (scSecondaryText p)
             "Includes chats, contacts, and keys, but not files. The backup isn't encrypted, so keep it safe."
         , row [saveButton env (not (Set.null (modelBackup model))) "Back up" (hBackUp h)]
         ]
      ++ notices env model
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    account a = Tappable (hToggleBackup h (accountId a)) $ row
      [ middle (chosenIcon p (Set.member (accountId a) (modelBackup model)) "ic_check_box" "ic_check_box_outline_blank")
      , gap t 12
      , grow $ middle $ column
          [label (sfBody f) (scText p) (accountName a), label (monospace (sfCaption f)) (scSecondaryText p) (Text.take 8 (accountKey a))]
      ]

-- | Debug screen showing runtime memory and GC stats, busiest lanes, threads,
-- hTox and Tox state counts, network traffic, and call metrics.
debugScreen :: Env -> Handlers -> Model -> Widget
debugScreen env h model = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "Debug")]
  , grow $ scrollColumn $ export : line ("Database version " <> Text.pack (show (envSchema env)))
      : [line ("Graphics: " <> envGraphics env) | not (Text.null (envGraphics env))]
      ++ [line ("Tox library: " <> toxcoreName (envToxcore env))] ++ case modelDebug model of
      Nothing -> [line "Measuring\x2026"]
      Just r -> concat
        [ heading "Memory" : maybe [line "Runtime statistics are unavailable without -T."] memory (Debug.reportRuntime r)
        , heading ("Time in the last " <> Text.pack (show Lanes.windowSeconds) <> " s") : map lane (busiest r)
        , heading "Threads" : [ line (name <> " (" <> status <> ")" <> times n) | ((name, status), n) <- Map.toList (Debug.reportThreads r) ]
        , heading "hTox state" : held
        , heading "Tox state" : map size (filter ((> 0) . Tox.sizeCount) (Debug.reportSizes r))
        , heading "Traffic since Tox started" : map traffic (sortOn (negate . Tox.countBytes . snd) (Debug.reportTraffic r))
        , [ heading "Calls" | not (null (Debug.reportCalls r)) ] ++ map (line . Debug.callText) (Debug.reportCalls r)
        ]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    heading = padded t 16 . label (sfBody f) (scAccent p)
    line = inset . label (sfSecondary f) (scText p)
    inset = styled (\s -> s { wsPadding = Just (dp t 16), wsPaddingY = Just (dp t 8) })
    -- Export 10-second samples from the last 30 minutes.
    export = styled (\s -> s { wsAlignSelf = Just SelfEnd, wsPadding = Just (dp t 16) }) $
      row [secondaryButton env "Export" (hExportDebug h)]
    memory rt =
      [ line ("Heap: " <> mb (Debug.rtLiveBytes rt) <> " live after last GC, max " <> mb (Debug.rtMaxLive rt) <> " after a major GC")
      , line (Text.pack (show (Debug.rtGcs rt)) <> " GCs (" <> Text.pack (show (Debug.rtMajorGcs rt)) <> " major) paused hTox for "
              <> seconds (Debug.rtGcElapsed rt) <> " of " <> seconds (Debug.rtElapsed rt))
      , line ("CPU time: " <> seconds (Debug.rtCpu rt))
      ]
    busiest r = sortOn (negate . Tox.laneTotal . snd) $ Map.toList (Debug.reportApp r) ++ Map.toList (Debug.reportTox r)
    lane (name, l) = line $ name <> ": " <> millis (Tox.laneTotal l) <> times (Tox.laneCount l) <> ", worst " <> millis (Tox.laneWorst l)
    times n = if n == 1 then "" else " \x00d7" <> Text.pack (show n)
    held = [ line (name <> ": " <> Text.pack (show n)) | (name, n) <- clientHolds (modelClient model) ]
    traffic (what, c) = line $
      Tox.countedName what <> ": " <> Text.pack (show (Tox.countTimes c)) <> ", " <> kb (Tox.countBytes c)
    kb b = Text.pack (show (b `div` 1024)) <> " KB"
    size s = inset $ label (sfSecondary f) (if Tox.overLimit s then scError p else scText p) $
      Tox.sizeName s <> ": " <> Text.pack (show (Tox.sizeCount s)) <> maybe "" ((" of " <>) . Text.pack . show) (Tox.sizeLimit s)
    mb b = Text.pack (show (b `div` 1048576)) <> " MB"
    millis n = Text.pack (showFFloat (Just 1) (fromIntegral n / 1e6 :: Double) "") <> " ms"
    seconds n = Text.pack (showFFloat (Just 1) (fromIntegral n / 1e9 :: Double) "") <> " s"

-- | Ways to add a profile.
newProfile :: Env -> Handlers -> Model -> Widget
newProfile env h model = page env h "Add a profile"
  [ card env "New" $ intersperse (divider t)
      [ cardRow env (hNewProfile h) "Create a new profile" "With its own Tox ID, friends and chats" []
      , cardRow env (hImportProfile h) "Import a .tox file" "A Tox ID and friend list from another Tox app" []
      , cardRow env (hOpenLink h) "Join an account" "Sync chats from another device" []
      ]
      ++ notices env model
  ]
  where t = envTheme env

-- | Pair with an account hosted on another device using the pairing link shown
-- on that device.
linking :: Env -> Handlers -> Model -> Widget
linking env h model = page env h "Join an account"
  [ card env "Pairing link" $
      [ label (sfSecondary f) (scSecondaryText p)
          "The other device runs the Tox account, and this device shows its chats. Create a pairing link on the other device and paste it here."
      , input env InputAddress (hLinkEdited h) "Link" (modelLink model)
      , row [saveButton env (not (Text.null (Text.strip (modelLink model)))) "Join" (hLink h)]
      ]
      ++ notices env model
  ]
  where
    p = thColors (envTheme env)
    f = thFonts (envTheme env)

-- | List and add devices of the account. Tox runs on this device. The others
-- sync and call through it.
devicesCard :: Env -> Handlers -> Model -> Widget
devicesCard env h model = card env (if length devices > 1 then "Your devices" else "Devices") $
  label (sfSecondary f) (scSecondaryText p) "Other devices can sync chats from this profile. Tox runs on this device."
  : intersperse (divider t) (map device devices)
  ++ concat
     [ [ label (sfSecondary f) (scText p)
           "On the other device, open \"Add a profile\", choose \"Join an account\", and scan or paste this. It works once, for 10 minutes."
       , qrCode env (envPairingQr env)
       , label (monospace (sfCaption f)) (scText p) link
       , row [secondaryButton env "Copy link" (hCopyPairing h)]
       ]
     | Just link <- [pairingLink model] ]
  ++
  [ row [primaryButton env "Add a device" (hPairDevice h)]
  , label (sfCaption f) (scSecondaryText p) "Use this account on another phone or computer too"
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    home = clientHome (modelClient model)
    devices = maybe [] (Map.toList . Home.devices) home
    own key = Just key == (Home.homeAccount <$> home)
    device (key@(Sync.PublicKey pk), name) = row $
      [ grow $ middle $ column
          [ label (sfBody f) (scText p) (described key name)
          , label (sfCaption f) (scSecondaryText p) (status key)
          , label (monospace (sfCaption f)) (scSecondaryText p) (Text.take 8 (hexKey pk)) ]
      ]
      ++ [ middle (iconButton t (hRemoveDevice h (ContactId (hexKey pk))) "ic_delete" "Remove device") | not (own key) ]
    hexKey = Text.toUpper . Text.decodeUtf8 . Base16.encode
    -- Format the reported device description (e.g. "hTox on Pixel 9,
    -- Android 16"). If there isn't one, fall back to the saved name.
    described key name = case Map.lookup key (maybe Map.empty (Sync.accountDescriptions . Home.homeState) home) of
      Just d | not (Text.null (Sync.descriptionApp d)) ->
        Text.intercalate ", " (filter (not . Text.null) [Linked.onHost d, Sync.descriptionOs d])
      _ -> if Text.null name then "Device" else name
    status key
      | own key = "This device"
      | maybe False (Map.member key . Home.homeSession) home = "Online"
      | otherwise = "Offline"

-- | Password prompt for importing a password-protected profile.
unlocking :: Env -> Handlers -> Model -> Widget
unlocking env h model = page env h "Import a profile"
  [ card env "Password" $
      [ label (sfSecondary f) (scSecondaryText p)
          "This profile is password-protected. hTox will store it in its own encrypted storage without the password."
      , input env InputPassword (hPassword h) "Password" (modelPassword model)
      , row [primaryButton env "Import" (hUnlock h)]
      ]
      ++ notices env model
  ]
  where
    p = thColors (envTheme env)
    f = thFonts (envTheme env)

-- | Proxy settings screen (used for TCP relays).
proxy :: Env -> Handlers -> Model -> Widget
proxy env h model = page env h "Proxy"
  [ card env "Proxy for all profiles" $
      choices env [ (name, kind == modelProxyKind model, hProxyKind h kind)
                  | (name, kind) <- [("None", Nothing), ("SOCKS5", Just Tox.Socks5Proxy), ("HTTP", Just Tox.HttpProxy)] ]
      : concat
        [ [ input env InputAddress (hProxyHost h) "Host" (modelProxyHost model)
          , input env InputNumber (hProxyPort h) "Port" (modelProxyPort model)
          , label (sfCaption f) (scSecondaryText p) "With a proxy, hTox makes no direct connections and doesn't look for friends on the local network."
          ]
        | isJust (modelProxyKind model) ]
      ++ notices env model
      ++ [ row [primaryButton env "Apply" (hApplyProxy h)] ]
  ]
  where
    p = thColors (envTheme env)
    f = thFonts (envTheme env)

proxyName :: Tox.Proxy -> Text
proxyName pr = named (Tox.proxyType pr) <> Text.pack (Tox.proxyHost pr) <> ":" <> Text.pack (show (Tox.proxyPort pr))
  where
    named = \case
      Tox.HttpProxy    -> "HTTP "
      Tox.Socks5Proxy  -> "SOCKS5 "
      Tox.GatewayProxy -> "Gateway "

toxcoreName :: Toxcore -> Text
toxcoreName = \case
  HsToxcore   -> "hs-toxcore"
  CToxcore    -> "c-toxcore"
  LeanToxcore -> "lean-toxcore"

-- | Text sizes in percent of the system size.
textSizes :: [Int]
textSizes = [85, 100, 115, 130, 150]

-- | Account and device settings.
settings :: Env -> Handlers -> Model -> Widget
settings env h model = page env h "Settings"
  [ card env "Appearance"
      [ label (sfBody f) (scText p) "Text size"
      , choices env [ (Text.pack (show size) <> "%", size == settingTextSize device, hTextSize h size) | size <- textSizes ]
      ]
  , card env ("Files for " <> profileNickname (clientProfile client))
      [ cardRow env (hAutoAccept h) "Accept files without asking"
          (case settingAutoAccept account of
             0    -> "Never"
             size -> "Up to " <> byteSize size) []
      ]
  , card env "Messages"
      [ cardSwitch env (hToggleTyping h) "Typing indicators" "See when friends are typing, and let them see when you are"
          (settingTyping account)
      ]
  , card env "Notifications" . intersperse (divider t) $
      [ row
          [ grow . middle $ label (sfBody f) (scError p) "hTox isn't allowed to show notifications"
          , gap t 16
          , middle (secondaryButton env "Allow" (hAllowNotifications h))
          ]
      | not (modelNotifies model) ]
      ++ cardRow env (hChooseWhileClosed h) "While hTox is closed"
        (WhileClosed.label ways (WhileClosed.chosen ways (settingWhileClosed device))) []
      : [ cardSwitch env (hTogglePreviews h) "Show messages in notifications"
            "Your home sends them encrypted. Off: notifications only say \"New message\"." (settingPreviews device)
        | WhileClosed.notifies ways (settingWhileClosed device) ]
  , card env "Backup" $
      [ cardRow env (hOpenBackup h) "Back up profiles" "Save chats, contacts and keys to a file" []
      , divider t
      , cardRow env (hRestore h) "Restore profiles" "Add the missing profiles from a backup" []
      ]
      ++ notices env model
  , card env "Advanced" $ intersperse (divider t) $
      [ cardSwitch env (hToggleUdp h) "UDP" "Faster. Off: all traffic goes through TCP relays." (settingUdp device)
      , cardSwitch env (hToggleIpv6 h) "IPv6" "Also connect over IPv6." (settingIpv6 device)
      , cardSwitch env (hToggleLan h) "Local discovery" "Find Tox users on the same network directly." (settingLan device)
      , cardRow env (hOpenProxy h) "Proxy" (maybe "None" proxyName (settingProxy device)) []
      , column $ intersperse (gap t 8) $
          [ input env InputMultiline (hNodes h) "Own bootstrap nodes" (modelNodes model)
          , label (sfCaption f) (scSecondaryText p) "One per line: host, port and DHT key."
          ]
          ++ [ label (sfCaption f) (scError p) ("Line " <> Text.pack (show n) <> " isn't host, port and key.") | n <- take 1 wrong ]
          ++ [ row [saveButton env (Text.strip (modelNodes model) /= settingNodes device) "Save" (hApplyNodes h)] ]
      ]
      ++ [ cardRow env (hChooseToxcore h) "Tox library" (toxcoreName (settingToxcore device)) [] | length (envToxcores env) > 1 ]
      ++
      [ label (sfCaption f) (scSecondaryText p) $
          if isJust (clientCall client) then "During a call, network changes apply after hTox restarts."
          else "Network changes apply when you leave settings."
      , cardRow env (hOpenDebug h) "Debug" "Memory, timings and traffic" []
      ]
  ]
  where
    client = modelClient model
    t = envTheme env
    p = thColors t
    f = thFonts t
    account = clientAccount client
    device = clientDevice client
    ways = envWhileClosed env
    wrong = [ n | (n, line) <- zip [1 :: Int ..] (Text.lines (modelNodes model)), not (Text.null (Text.strip line)), null (ownNodes line) ]

-- | Contact picker for forwarding messages, sorted by most recent chat.
forward :: Env -> Handlers -> Model -> Widget
forward env h model = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (label (sfTitle f) (scText p) "Forward to")]
  , grow $ scrollColumn
      [ Tappable (hForwardTo h cid) $ inRow t $ row
          [ middle (avatar env 44 key (Just (contactPresence contact)))
          , gap t 14
          , grow (middle (label (sfBody f) (scText p) (contactLabel cid contact)))
          ]
      | (cid@(ContactId key), contact) <- contactOrder (modelClient model) ]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t

-- | Detail screen showing a message followed by labelled metadata rows.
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

fullTime :: Env -> UTCTime -> Text
fullTime env time = localTime env "%b %-d, %Y " time <> localTime env (clockFormat env) time

-- | Message info for a direct chat: sent and delivery times for our messages,
-- or received time and sender for incoming ones.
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
          , ("From", nameAndKey (contactLabel cid contact) key) ]

nameAndKey :: Text -> Text -> Text
nameAndKey name key = name <> "\n" <> groupedId key

-- | Message info for a group entry, using the relayed name if it came through a
-- relay bot. Groups don't confirm delivery, so there's no delivery time.
groupMessageInfo :: Env -> Handlers -> Model -> Group -> GroupEntry -> Widget
groupMessageInfo env h model g e = infoScreen env h (fromMaybe "" (entryText e)) $ case entryWhat e of
  Said Nothing _ _ delivery _ -> [sending delivery]
  Said (Just m) _ body _ _    -> [received, ("From", nameAndKey (fst (uttered (clientProfile (modelClient model)) g m (shownText False body))) (memberKey m))]
  PrivateFrom m _ _           -> [received, ("Privately from", nameAndKey (memberLabel m) (memberKey m))]
  PrivateTo m _ _ delivery    -> [sending delivery, ("Privately to", nameAndKey (memberLabel m) (memberKey m))]
  _                           -> []
  where
    sending delivery = (if delivery == Pending then "Sending" else "Sent", fullTime env (entryTime e))
    received = ("Received", fullTime env (entryTime e))

details :: Env -> Handlers -> Model -> ContactId -> Contact -> Widget
details env h model cid@(ContactId key) contact = page env h name
  [ styled (\s -> s { wsMargin = Just (dp t 8) }) $ column $
      [ middle (avatar env 96 key (Just (contactPresence contact)))
      , gap t 8
      , centred (label (sized t 24) (scText p) name)
      ]
      ++ [ centred (label (sfBody f) (scSecondaryText p) ("Calls themselves " <> own)) | Just own <- [contactName contact], not (Text.null nickname) ]
      ++ [ centred (label (sfBody f) (scSecondaryText p) (presenceText contact)) ]
      ++ concat [ [gap t 8, centred (label (sfBody f) (scText p) (contactStatusMessage contact))]
                | not (Text.null (contactStatusMessage contact)) ]
  , card env "Nickname"
      [ input env InputText (hFriendName h) "Only you see it" (modelFriendName model)
      , row [saveButton env (edited /= nickname) (if Text.null edited && not (Text.null nickname) then "Use their name" else "Save") (hApplyFriendName h)]
      ]
  , card env "Notifications"
      [ cardSwitch env (hMuteChat h cid) "Mute"
          (if silent then fromMaybe "Muted" (mutedUntil env (contactMute contact)) else "Every message notifies") silent
      ]
  , card env "Messages"
      [ cardSwitch env (hHideAfterZero h cid) "Hide after a zero byte" "Shows \"\\0[12 bytes]\" instead of the rest of the message"
          (contactHideAfterZero contact)
      , divider t
      , cardRow env (hPictures h cid) "Send pictures"
          (maybe "Original format" (("As " <>) . formatName) (pictureFormat =<< contactPictures contact)) []
      ]
  , card env "Public key"
      [ label (monospace (sfSecondary f)) (scText p) (groupedId key)
      , row [secondaryButton env "Copy" (hCopyKey h cid)]
      ]
  , card env "Remove"
      [ label (sfSecondary f) (scSecondaryText p) ("Remove " <> name <> " from your friends. You can keep the chat.")
      , row [dangerButton env "Remove friend" (hDelete h cid)]
      ]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    name = contactLabel cid contact
    nickname = contactNickname contact
    edited = Text.strip (modelFriendName model)
    silent = muted (envNow env) contact

-- | Page with a title and a back button. On wide windows, the content is in a
-- centred column.
page :: Env -> Handlers -> Text -> [Widget] -> Widget
page env h title content = column
  [ appBar t [iconButton t (hBack h) "ic_arrow_back" "Back", grow (maxLines 1 (label (sfTitle f) (scText p) title))]
  , grow $ scrollColumn
      [ styled (\s -> s { wsWidth = Just (min (dp t 640) (thScreenWidth t)), wsAlignSelf = Just SelfCenter
                        -- Cards have a margin too, for 20 dp in total.
                        , wsPadding = Just (dp t 12) }) (column content) ]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t

-- | Notice on the current screen, if there is one.
notices :: Env -> Model -> [Widget]
notices env model = [noticeLabel env (sfSecondary (thFonts (envTheme env))) n | Just n <- [modelNotice model]]

noticeLabel :: Env -> FontConfig -> Remark -> Widget
noticeLabel env font = \case
  Problem why -> label font (scError p) why
  News said   -> label font (scText p) said
  where p = thColors (envTheme env)

-- | Rounded box around part of a page. The title is on top.
card :: Env -> Text -> [Widget] -> Widget
card env title content = styled
  (\s -> s { wsBackgroundColor = Just (scSurface p), wsCorners = Just (rounded (dp t 12))
           , wsPadding = Just (dp t 16), wsMargin = Just (dp t 8) }) $
  column (intersperse (gap t 12) (label (medium (sfSecondary f)) (scAccent p) title : content))
  where
    t = envTheme env
    p = thColors t
    f = thFonts t

-- | Setting in a 'card', with a name and description on the left.
cardRow :: Env -> Action -> Text -> Text -> [Widget] -> Widget
cardRow env action name about end = Tappable action $ row $
  grow (middle (column [label (medium (sfBody f)) (scText p) name, label (sfCaption f) (scSecondaryText p) about]))
  : concat [[gap t 16, middle w] | w <- end]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t

-- | A 'cardRow' with a switch.
cardSwitch :: Env -> Action -> Text -> Text -> Bool -> Widget
cardSwitch env action name about on = cardRow env action name about [switch on action]

-- | Row of buttons to choose one of a few values. Each has a name, whether it's
-- chosen, and an action.
choices :: Env -> [(Text, Bool, Action)] -> Widget
choices env options = styled (\s -> s { wsBorderColor = Just line, wsCorners = Just (rounded radius) }) $ row $
  intersperse (stretched (styled (\s -> s { wsWidth = Just (dp t 1), wsBackgroundColor = Just line }) (text "")))
    (zipWith choice [1 ..] options)
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    line = scSecondaryText p
    radius = dp t 20
    choice n (name, chosen, action) = grow $ stretched $ Tappable action $
      styled (\s -> s { wsBackgroundColor = if chosen then Just (scAccentSoft p) else Nothing
                       , wsCorners = Just (Corners left right right left) }) $
      atLeast t 40 $ middle $ row $
        [ middle (styled (\s -> s { wsWidth = Just (dp t 18), wsHeight = Just (dp t 18), wsMargin = Just (dp t 2) }) (iconIn (scTextOnAccentSoft p) "ic_check"))
        -- All choices are equally wide, so the mark doesn't fit beside five names.
        | chosen, length options <= 3 ]
        ++ [centred (label (medium (sfSecondary f)) (if chosen then scTextOnAccentSoft p else scText p) name)]
      where
        left = if n == (1 :: Int) then radius else 0
        right = if n == length options then radius else 0

-- | Short word about something in a small box.
tag :: Env -> Text -> Widget
tag env name = styled (\s -> s { wsBackgroundColor = Just (scSurface p), wsCorners = Just (rounded (dp t 6))
                              , wsPadding = Just (dp t 8), wsPaddingY = Just (dp t 2) }) $
  column [label (sfCaption (thFonts t)) (scSecondaryText p) name]
  where
    t = envTheme env
    p = thColors t

qrCode :: Env -> BS.ByteString -> Widget
qrCode env png = middle $ styled (\s -> s { wsWidth = Just (dp t 220), wsHeight = Just (dp t 220) }) $
  Image ImageConfig { icSource = ImageData png, icScaleType = ScaleFit }
  where t = envTheme env

plainButton :: Env -> Text -> Action -> Widget
plainButton env = actionButton (envTheme env) Plain True

-- | Plain button inside a message bubble (@mine@ is 'True' for our own).
bubbleButton :: Env -> Bool -> Text -> Action -> Widget
bubbleButton env mine = colouredButton (Just (scAccent (onAccent mine (thColors (envTheme env))))) (envTheme env) Plain True

secondaryButton :: Env -> Text -> Action -> Widget
secondaryButton env = actionButton (envTheme env) Secondary True

-- | A button for something that can't be undone.
dangerButton :: Env -> Text -> Action -> Widget
dangerButton env = actionButton (envTheme env) Destructive True

-- | Split an ID into groups of four characters, so people can compare it.
groupedId :: Text -> Text
groupedId = Text.unwords . Text.chunksOf 4

-- | Add friends and groups.
add :: Env -> Handlers -> Model -> Widget
add env h model = page env h "Add"
  [ card env "Their Tox ID" $
      input env InputAddress (hAddress h) "Tox ID" address
      : problem (addressError ours address <|> modelAddError model)
      ++ [ input env InputText (hRequest h) "Message (optional)" (modelRequest model) ]
      ++ problem (requestError (modelRequest model))
      ++ [ row [saveButton env (mayAdd model) "Send friend request" (hAddFriend h)] ]
  , card env "Or give them yours" (ownId env h model)
  , card env "Start a group" $
      input env InputText (hGroupName h) "Name" name
      : problem (if Text.null name then Nothing else foundingError kind name)
      ++ [ noticeLabel env (sfCaption f) notice | Just notice <- [modelNotice model] ]
      ++ map choice [minBound .. maxBound]
      ++ [ row [saveButton env (isNothing (foundingError kind name)) "Start" (hFound h)] ]
  , card env "Join a public group" $
      input env InputAddress (hChatId h) "Chat ID" chatId
      : problem (chatIdError chatId)
      ++ [ input env InputPassword (hPassword h) "Password (optional)" (modelPassword model)
         , row [saveButton env (not (Text.null chatId) && isNothing (chatIdError chatId)) "Join" (hJoinPublic h)] ]
  ]
  where
    t = envTheme env
    p = thColors t
    f = thFonts t
    current = clientProfile (modelClient model)
    ours = profileToxId current
    address = modelAddress model
    kind = modelFounding model
    name = modelGroupName model
    chatId = modelChatId model
    problem err = [label (sfCaption f) (scError p) e | Just e <- [err]]
    choice option = Tappable (hFounding h option) $ row
      [ middle (chosenIcon p (option == kind) "ic_radio_button_checked" "ic_radio_button_unchecked")
      , gap t 12
      , grow $ middle $ column [label (sfBody f) (scText p) title, label (sfCaption f) (scSecondaryText p) about]
      ]
      where
        (title, about) = case option of
          PrivateGroup  -> ("Private group", "Friends join when you invite them.")
          PublicGroup   -> ("Public group", "Anyone with the chat ID can join.")
          NewConference -> ("Conference", "For friends on apps without groups.")

-- | Show our Tox ID and a copy button.
ownId :: Env -> Handlers -> Model -> [Widget]
ownId env h model =
  [ label (monospace (sfSecondary f)) (scText p) (groupedId (profileToxId (clientProfile (modelClient model))))
  , row [secondaryButton env "Copy" (hCopyToxId h)]
  ]
  where
    p = thColors (envTheme env)
    f = thFonts (envTheme env)

-- | Splash screen shown while profiles are loading.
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
    , label (sfSecondary f) (scSecondaryText p) "Your chats haven't been changed."
    , styled (\s -> s { wsAlignSelf = Just SelfEnd, wsMargin = Just (dp t 12) }) $
        actionButton t Secondary True "Try again" retry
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

-- | Compute the local 'Day' for a timestamp (same as @localDay@ applied to
-- 'utcToLocalTime'). We avoid fractional arithmetic here because chats call
-- this for every message.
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

-- | Connection state and status (online, away, or busy) of a user.
data Presence = Presence Bool Tox.UserStatus

contactPresence :: Contact -> Presence
contactPresence c = Presence (contactOnline c) (contactStatus c)

ownPresence :: Client -> Presence
ownPresence client = Presence (clientConnection client /= Offline) (profileAway (clientProfile client))

-- | Circular avatar of @size@ dp. If a presence is given, we also draw a dot in
-- the corner outlined in the background colour.
avatar :: Env -> Double -> Text -> Maybe Presence -> Widget
avatar env size key presence = stack $
  identicon env size (size / 2) key
  : [ styled (\s -> s { wsWidth = Just (dp t ringed), wsHeight = Just (dp t ringed), wsPadding = Just (dp t ring)
                      , wsCorners = Just (rounded (dp t ringed / 2)), wsAlignSelf = Just SelfEnd
                      , wsBackgroundColor = Just (scBackground (thColors t)) }) $
        -- Wrap in a stack for the ring, otherwise nested styles would apply to
        -- the dot itself.
        stack [ styled (\s -> s { wsWidth = Just (dp t (ringed - 2 * ring)), wsHeight = Just (dp t (ringed - 2 * ring))
                                , wsCorners = Just (rounded (dp t (ringed / 2 - ring)))
                                , wsBackgroundColor = Just (presenceColour (thColors t) shown) })
                  (text "") ]
    | Just shown <- [presence] ]
  where
    t = envTheme env
    ringed = size * 0.3
    ring = 2

-- | Rounded-square identicon of @size@ dp for a group.
groupAvatar :: Env -> Double -> Text -> Widget
groupAvatar env size = identicon env size (size * 0.3)

-- | Avatar or identicon of @size@ dp with a corner radius of @radius@ dp.
identicon :: Env -> Double -> Double -> Text -> Widget
identicon env size radius key =
  styled (\s -> s { wsWidth = Just (dp t size), wsHeight = Just (dp t size), wsCorners = Just (rounded (dp t radius)) })
    (Image ImageConfig { icSource = ImageData (envAvatar env key), icScaleType = ScaleFill })
  where t = envTheme env

-- | Subtitle shown under the contact name in a chat. This is the status message
-- if set, otherwise Online, Away, Busy, or Offline.
chatSubtitle :: Contact -> Text
chatSubtitle c
  | not (Text.null (contactStatusMessage c)) = contactStatusMessage c
  | otherwise = presenceText c

presenceText :: Contact -> Text
presenceText c
  | contactOnline c = fromMaybe "Online" (statusName (contactStatus c))
  | isJust (contactRequest c) = "Friend request sent"
  | otherwise = "Offline"

presenceColour :: SystemColors -> Presence -> Color
presenceColour p (Presence online status)
  | not online = scSecondaryText p
  | otherwise = case status of
      Tox.Away   -> awayColour p
      Tox.Busy   -> busyColour
      Tox.Online -> onlineColour p

-- | The row at the top of a page. It grows if the system uses large text.
appBar :: Theme -> [Widget] -> Widget
appBar t widgets = styled (\s -> s { wsPadding = Just (dp t 4), wsPaddingY = Just (dp t 8) }) (row (map middle (tall : widgets)))
  -- Leave room for an icon in any case.
  where tall = styled (\s -> s { wsHeight = Just (dp t 48) }) (text "")

-- | Round icon-only call button with an accessibility label. The colours are for the background and the icon.
roundButton :: Theme -> (Color, Color) -> Action -> Text -> Text -> Widget
roundButton t (background, foreground) action name caption = Tappable action $ Labelled caption $ styled
  (\s -> s { wsBackgroundColor = Just background, wsPadding = Just (dp t 18), wsCorners = Just (rounded (dp t 30))
           , wsWidth = Just (dp t 60), wsHeight = Just (dp t 60) })
  (iconIn foreground name)

-- | Icon-only button with an accessibility label.
iconButton :: Theme -> Action -> Text -> Text -> Widget
iconButton t action name caption = Tappable action $ Labelled caption $ styled
  (\s -> s { wsPadding = Just (dp t 12), wsCorners = Just (rounded (dp t 24)) })
  (icon name)

icon :: Text -> Widget
icon name = Image ImageConfig
  { icSource = ImageResource (ResourceName name), icScaleType = ScaleFit }

-- | An icon on another background than usual.
iconIn :: Color -> Text -> Widget
iconIn colour name = Image ImageConfig
  { icSource = ImageIcon (ResourceName name) colour, icScaleType = ScaleFit }

-- | The icon of an option. It uses the accent colour if the option is chosen.
chosenIcon :: SystemColors -> Bool -> Text -> Text -> Widget
chosenIcon p chosen on off = if chosen then iconIn (scAccent p) on else iconIn (scSecondaryText p) off

divider :: Theme -> Widget
divider t = styled (\s -> s { wsHeight = Just 1, wsBackgroundColor = Just (scSeparator (thColors t))
                            , wsAlignSelf = Just SelfStretch })
  (text "")

gap :: Theme -> Double -> Widget
gap t size = styled (\s -> s { wsWidth = Just (dp t size), wsHeight = Just (dp t size) }) (text "")

-- | Make a widget at least this wide and high.
atLeast :: Theme -> Double -> Widget -> Widget
atLeast t size widget = stack [gap t size, widget]

primaryButton :: Env -> Text -> Action -> Widget
primaryButton env = actionButton (envTheme env) Primary True

-- | Button for a form. The user can only tap it if there are changes to save.
saveButton :: Env -> Bool -> Text -> Action -> Widget
saveButton env = actionButton (envTheme env) Primary

actionButton :: Theme -> Emphasis -> Bool -> Text -> Action -> Widget
actionButton = colouredButton Nothing

-- | Like 'actionButton', but the text can have another colour.
colouredButton :: Maybe Color -> Theme -> Emphasis -> Bool -> Text -> Action -> Widget
colouredButton colour t emphasis enabled txt action = Button ButtonConfig
  { bcLabel = txt, bcAction = action, bcFontConfig = Just (medium (sfLabel (thFonts t))), bcTextColor = colour, bcEmphasis = emphasis, bcEnabled = enabled }

-- | Change the colours for a place that has the soft accent as its background. All texts there have the same colour.
onAccent :: Bool -> SystemColors -> SystemColors
onAccent soft p
  | soft = p { scText = on, scSecondaryText = on, scAccent = on, scError = on }
  | otherwise = p
  where on = scTextOnAccentSoft p

-- | Text colour inside a message bubble (@mine@ is 'True' for our own).
onBubble :: SystemColors -> Bool -> Color
onBubble p mine = scText (onAccent mine p)

-- | Secondary text colour inside a message bubble (for timestamps and status
-- labels). @mine@ is 'True' for our own messages.
fadedOnBubble :: SystemColors -> Bool -> Color
fadedOnBubble p mine = scSecondaryText (onAccent mine p)

label :: FontConfig -> Color -> Text -> Widget
label font colour txt = Text TextConfig
  { tcLabel = txt
  , tcFontConfig = Just font
  , tcTextColor = Just colour
  }

medium, bold, italic, monospace :: FontConfig -> FontConfig
medium f = f { fontWeight = FontMedium }
bold f = f { fontWeight = FontBold }
italic f = f { fontSlant = FontItalic }
monospace f = f { fontFamily = FontMonospace }

-- | Text field with a label in the border.
input :: Env -> InputType -> OnChange -> Text -> Text -> Widget
input env kind onChange name value = TextInput TextInputConfig
  { tiInputType = kind
  , tiLabel = name
  , tiHint = ""
  , tiValue = value
  , tiOnChange = onChange
  , tiFontConfig = Just (sfBody (thFonts (envTheme env)))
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

-- | Padding of a row in a list of chats, calls or friends.
inRow :: Theme -> Widget -> Widget
inRow t = styled (\s -> s { wsPadding = Just (dp t 20), wsPaddingY = Just (dp t 12) })

-- | Put widgets above another one that keeps the focus and the keyboard while the
-- others come and go.
stackedOn :: [Widget] -> Widget -> Widget
stackedOn others kept = Column LayoutSettings { lsWidgets = map item others ++ [keyedItem (-1) kept], lsScrollable = False }

-- | Fill remaining space in the row or column.
grow :: Widget -> Widget
grow = styled (\s -> s { wsWeight = Just 1 })

middle :: Widget -> Widget
middle = styled (\s -> s { wsAlignSelf = Just SelfCenter })

stretched :: Widget -> Widget
stretched = styled (\s -> s { wsAlignSelf = Just SelfStretch })

-- | Centre a text and all of its lines.
centred :: Widget -> Widget
centred = middle . styled (\s -> s { wsTextAlign = Just AlignCenter })
