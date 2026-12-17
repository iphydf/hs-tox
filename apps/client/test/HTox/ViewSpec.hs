{-# LANGUAGE OverloadedStrings #-}
module HTox.ViewSpec (spec) where

import           Control.Monad      (forM, forM_, join)
import qualified Data.ByteString    as BS
import           Data.Int           (Int32)
import           Data.IORef         (newIORef, readIORef)
import           Data.List          (nub, transpose, (\\))
import qualified Data.Map.Strict    as Map
import           Data.Maybe         (fromMaybe, isJust, listToMaybe, mapMaybe)
import           Data.Text          (Text)
import qualified Data.Text          as Text
import qualified Data.Text.Encoding as Text
import           Data.Time          (Day (..), TimeZone (..), UTCTime (..),
                                     fromGregorian, localDay,
                                     picosecondsToDiffTime, utc, utcToLocalTime)
import           Foreign.Ptr        (nullPtr)
import           Hatter             (SystemColors (..), SystemStyle (..),
                                     baselineStyle)
import           Hatter.Action      (Action (..), newActionState)
import           Hatter.Animation   (newAnimationState)
import           Hatter.Node        (Node (..))
import           Hatter.Push        (Distributor (..))
import           Hatter.Render      (RenderState (..), RenderedNode (..),
                                     newRenderState, renderWidget)
import           Hatter.Widget
import           Test.Hspec
import           Test.QuickCheck    (property)

import           Tox.Client.Sample  (stateOf)
import qualified Tox.Client.Toxcore as Tox
import qualified Tox.Client.Update  as Client
import qualified Tox.Share.Info     as Info

import           HTox.Model
import           HTox.Sample
import           HTox.Taps          (handlers, tapped)
import qualified HTox.Taps          as T
import           HTox.Theme         (awayColour, busyColour, onlineColour,
                                     theme)
import           HTox.View
import           HTox.WhileClosed   (Ways (..))

env :: Env
env = Env
  { envTheme = theme 1 420 100 (baselineStyle False)
  , envNow = UTCTime (fromGregorian 2026 11 2) 43200
  , envZone = utc
  , envAvatar = const BS.empty
  , envQr = BS.empty
  , envPairingQr = BS.empty
  , envPictureSize = const Nothing
  , envDecoded = const Nothing
  , envClock24 = False
  , envElsewhere = Nothing
  , envProblem = Nothing
  , envOthers = []
  , envSchema = 3
  , envGraphics = ""
  , envToxcores = [HsToxcore]
  , envToxcore = HsToxcore
  , envWhileClosed = Ways True False []
  , envBeside = False
  }

shown :: Model -> Widget
shown = view env handlers

model' :: [Event] -> Model
model' events = applying events sample

-- | The events that lead to each screen.
allScreens :: [[Event]]
allScreens =
  [ [], [OpenDrawer], [Open (Chat alice)], [Open (Chat alice), DraftChanged "hi" (at 1 0 0)]
  , [Open (Chat alice), Select (messageAt alice 0 sample)], [Open (Chat alice), Reply (messageAt alice 0 sample)]
  , [Open (Details alice)], [Open ProfileScreen], [Open SettingsScreen], [Open DebugScreen], [Open AddScreen], [Open NewProfileScreen]
  , [Open LinkScreen], [Open ProxyScreen], [Open BackupScreen], [Open UnlockScreen], [Open AddScreen, AddressChanged "abc", AddFriend]
  , [Open (Forward (Client.FriendChat alice) [("hi", Nothing)])], [Open (MessageInfo (Client.FriendChat alice) (messageAt alice 0 sample))]
  , [ClientEvent (Client.FriendStatus alice Tox.Away)], [ClientEvent (Client.FriendStatus alice Tox.Busy)]
  , take 1 group ++ [Open (InviteScreen alice team)], group, group ++ [Open (GroupDetails team)]
  , [ringing], [ringing, ClientEvent (Client.CallEnded alice (at 3 9 1)), Open CallsScreen], [Open (Chat bob), ringing]
  , talking, talking ++ [ClientEvent Client.ToggleMute], talking ++ [Open (Chat alice), Back]
  , map ClientEvent [Client.CallInvited alice (at 3 9 0) True, Client.AnswerCall (at 3 9 1) True]
  , messages, groupMessages, messages ++ groupMessages ++ [Back], groupMessages ++ [Open (GroupDetails team)]
  , groupMessages ++ [Open (InviteFriendsScreen team)]
  , groupMessages ++ [Open (MessageInfo (Client.GroupChat team) (entryAt team 0 (model' groupMessages)))] ]
  where
    group = [ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True]
    messages =
      [ ringing, ClientEvent (Client.CallEnded alice (at 3 9 1)), ClientEvent (Client.Received alice (at 3 9 1) Tox.MessageAction "waves")
      , ClientEvent (Client.FileOffered alice (Receiving 1) (at 3 9 1) "b.txt" 20 "/received/b.txt" "theirs"), Open (Chat alice)
      , place, file, Reply (messageAt alice 0 sample), DraftChanged "yes" (at 1 0 0), Send (at 3 9 2)
      , place, file, Notify (Problem "Too large") ]
    place = attach (Client.FriendChat alice) (StagedPlace 52.37 4.9)
    file = attach (Client.FriendChat alice) (StagedFile "/sent/a.txt" "a.txt" 10 "ours")
    groupMessages = group ++ map ClientEvent
      [ Client.MemberJoined team (at 3 9 0) dana, Client.GroupConnected team (at 3 9 0)
      , Client.GroupReceived team (at 3 9 1) (memberKey dana) Tox.MessageNormal "Hi" Nothing
      , Client.PrivateReceived team (at 3 9 1) (memberKey dana) Tox.MessageNormal "psst" ]
      ++ [ attach (Client.GroupChat team) (StagedFile "/sent/a.txt" "a.txt" 10 "ours"), DraftChanged "Hello" (at 1 0 0), Send (at 3 9 2)
         , PrivatelyTo (Just (memberKey dana)), DraftChanged "psst" (at 1 0 0), Send (at 3 9 3) ]
    ringing = ClientEvent (Client.CallInvited alice (at 3 9 0) False)
    talking = [ringing, ClientEvent (Client.AnswerCall (UTCTime (fromGregorian 2026 11 2) 43075) False)]

children :: Widget -> [Widget]
children widget = case widget of
  Column s              -> map liWidget (lsWidgets s)
  Row s                 -> map liWidget (lsWidgets s)
  Stack items           -> map liWidget items
  LazyColumn config     -> map liWidget (lcItems config)
  Styled _ child        -> [child]
  Animated _ child      -> [child]
  Tappable _ child      -> [child]
  LongPressable _ child -> [child]
  Swipeable _ child     -> [child]
  Labelled _ child      -> [child]
  Covered covered child -> [child | not covered]
  Hidden hidden child   -> [child | not hidden]
  _                     -> []

-- | Collect visible text from a widget tree, using the accessibility label for
-- 'Labelled' widgets.
texts :: Widget -> [Text]
texts widget = case widget of
  Text c       -> [tcLabel c]
  Button c     -> [bcLabel c]
  TextInput c  -> filter (not . Text.null) [tiLabel c] ++ [tiValue c]
  Badge c      -> [Text.pack (show (bdCount c))]
  Labelled l _ -> [l]
  _            -> concatMap texts (children widget)

-- | Collect all background colours in a widget tree.
backgrounds :: Widget -> [Color]
backgrounds widget = case widget of
  Styled style child -> maybe id (:) (wsBackgroundColor style) (backgrounds child)
  _                  -> concatMap backgrounds (children widget)

-- | Collect all icon resource names in a widget tree.
icons :: Widget -> [Text]
icons widget = case widget of
  Image ImageConfig { icSource = ImageResource (ResourceName name) } -> [name]
  Image ImageConfig { icSource = ImageIcon (ResourceName name) _ } -> [name]
  _ -> concatMap icons (children widget)

-- | Collect the texts in the middle of a column or a stack that don't have their
-- lines in the middle too.
lopsided :: Widget -> [Text]
lopsided widget = case widget of
  Column settings     -> concatMap (below [] . liWidget) (lsWidgets settings)
  Stack items         -> concatMap (below [] . liWidget) items
  LazyColumn settings -> concatMap (below [] . liWidget) (lcItems settings)
  _                   -> concatMap lopsided (children widget)
  where
    below styles child = case child of
      Styled style inside -> below (style : styles) inside
      Text c | any ((== Just SelfCenter) . wsAlignSelf) styles, all ((/= Just AlignCenter) . wsTextAlign) styles -> [tcLabel c]
      _ -> lopsided child

-- | Collect the texts in boxes with a fixed height, which would cut large text.
cramped :: Widget -> [Text]
cramped widget = case widget of
  Styled style child | isJust (wsHeight style) -> written child
  _                                            -> concatMap cramped (children widget)
  where
    written child = case child of
      Text c | not (Text.null (tcLabel c)) -> [tcLabel c]
      _                                    -> concatMap written (children child)

-- | Collect all texts, buttons, icons, and dots: the contrast needed, the
-- colour, and the background.
drawn :: SystemColors -> Color -> Widget -> [(Text, Double, Color, Color)]
drawn p behind widget = case widget of
  Text c | not (Text.null (Text.strip (tcLabel c))) -> [(tcLabel c, 4.5, fromMaybe (scText p) (tcTextColor c), behind)]
  -- Primary and secondary buttons also set the background.
  Button c | bcEnabled c, Just colour <- lookup (bcEmphasis c) [(Plain, scAccent p), (Destructive, scError p)] ->
    [(bcLabel c, 4.5, fromMaybe colour (bcTextColor c), behind)]
  Image ImageConfig { icSource = ImageIcon (ResourceName name) colour } -> [(name, 3, colour, behind)]
  Image ImageConfig { icSource = ImageResource (ResourceName name) } -> [(name, 3, scSecondaryText p, behind)]
  -- Stretched boxes are backgrounds for something else.
  Styled style (Text c) | Text.null (tcLabel c), Just colour <- wsBackgroundColor style, Just _ <- wsCorners style, wsAlignSelf style /= Just SelfStretch ->
    [("dot", 3, colour, behind)]
  Styled style child -> drawn p (maybe behind (`over` behind) (wsBackgroundColor style)) child
  Stack items -> let layers = map liWidget items in concat (zipWith (drawn p) (scanl under behind layers) layers)
  _ -> concatMap (drawn p behind) (children widget)
  where
    under below layer = case layer of
      -- A video can have any colour, also that of our texts.
      Styled _ (Image ImageConfig { icSource = ImageStream _, icScaleType = ScaleFill }) -> scText p
      Styled style _ | wsAlignSelf style == Just SelfStretch -> maybe below (`over` below) (wsBackgroundColor style)
      _ -> below

-- | Draw a colour over another one.
over :: Color -> Color -> Color
over (Color r g b a) (Color r' g' b' _) = Color (mix r r') (mix g g') (mix b b') 0xff
  where mix top below = round ((fromIntegral top * fromIntegral a + fromIntegral below * (255 - fromIntegral a)) / 255 :: Double)

-- | Get the contrast of two colours (see WCAG 2). It's 21 for black and white.
contrast :: Color -> Color -> Double
contrast one other = (max x y + 0.05) / (min x y + 0.05)
  where
    (x, y) = (luminance one, luminance other)
    luminance (Color r g b _) = 0.2126 * linear r + 0.7152 * linear g + 0.0722 * linear b
    linear part = let v = fromIntegral part / 255 in if v <= 0.04045 then v / 12.92 else ((v + 0.055) / 1.055) ** 2.4

-- | Collect tap actions paired with the text inside each tappable widget.
taps :: Widget -> [([Text], Action)]
taps widget = case widget of
  Tappable action child -> (texts child, action) : taps child
  Button c              -> [([bcLabel c], bcAction c) | bcEnabled c]
  _                     -> concatMap taps (children widget)

-- | Collect all decoded swipe actions in order.
swipedIn :: Widget -> [T.Tapped]
swipedIn widget = case widget of
  Swipeable action child -> maybe id (:) (tapped action) (swipedIn child)
  _                      -> concatMap swipedIn (children widget)

-- | Show some screens one after another, and collect some of the native views of
-- each one.
viewsOf :: (Int32 -> Widget -> [a]) -> [Widget] -> IO [[a]]
viewsOf pick screens = do
  drawing <- join $ newRenderState <$> newActionState <*> (newAnimationState =<< newIORef nullPtr)
  forM screens $ \screen -> renderWidget drawing screen >> foldMap views <$> readIORef (rsRenderedTree drawing)
  where
    views node = pick (renderedNodeId node) (nodeWidget (renderedShows node)) ++ concatMap (views . snd) (renderedChildren node)

-- | Collect the text fields, and whether they take the focus. If a field keeps its
-- node, it also keeps the focus and the keyboard.
fieldsOf :: [Widget] -> IO [[(Int32, Bool)]]
fieldsOf = viewsOf $ \node widget -> [(node, tiAutoFocus c) | TextInput c <- [widget]]

tapOn :: Text -> Widget -> Maybe T.Tapped
tapOn caption widget =
  -- The innermost widget receives the tap.
  case reverse [action | (covered, action) <- taps widget, caption `elem` covered] of
    action : _ -> tapped action
    []         -> Nothing

-- | Collect all decoded tap actions in order.
tappedIn :: Widget -> [T.Tapped]
tappedIn = mapMaybe (tapped . snd) . taps

-- | Return the font configs for every text widget matching the given label.
fontOf :: Text -> Widget -> [FontConfig]
fontOf caption widget = case widget of
  Text c | tcLabel c == caption -> maybe [] pure (tcFontConfig c)
  _                             -> concatMap (fontOf caption) (children widget)

-- | Collect all decoded long-press actions in order.
heldIn :: Widget -> [T.Tapped]
heldIn widget = case widget of
  LongPressable action child -> maybe id (:) (tapped action) (heldIn child)
  _                          -> concatMap heldIn (children widget)

spec :: Spec
spec = do
  it "computes the local day like the time library, including leap seconds" $
    property $ \days seconds minutes ->
      let zone = TimeZone (minutes `mod` (2 * 1440) - 1440) False ""
          t = UTCTime (ModifiedJulianDay (days `mod` 100000))
                (picosecondsToDiffTime (seconds `mod` (86401 * 1000000000000)))
      in dayIn zone t `shouldBe` localDay (utcToLocalTime zone t)

  it "lists invites and groups, and groups messages under sender names" $ do
    let joined = [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
                 , ClientEvent (Client.MemberJoined team (at 3 9 0) dana), ClientEvent (Client.GroupConnected team (at 3 9 0))
                 , ClientEvent (Client.GroupReceived team (at 3 9 1) (memberKey dana) Tox.MessageNormal "hi" Nothing)
                 , ClientEvent (Client.GroupReceived team (at 3 9 2) (memberKey dana) Tox.MessageNormal "again" Nothing) ]
        listed = shown (model' (joined ++ [Back, ClientEvent (Client.Invited bob (GroupId "C0DE") NgcGroup "Other" "other invite")]))
    tapOn "Join" listed `shouldBe` Just (T.OpenInvite bob (GroupId "C0DE"))
    tapOn "Team" listed `shouldBe` Just (T.OpenGroup team)
    heldIn listed `shouldContain` [T.HoldGroup team]
    texts listed `shouldContain` ["Group invite from Bob"]
    let chatTexts = texts (shown (model' joined))
    filter (`elem` ["Dana", "hi", "again", "2 people"]) chatTexts `shouldBe` ["2 people", "Dana", "hi", "again"]
    let topical allowed = shown (model' (joined ++ map ClientEvent
          [Client.TopicChanged team (at 3 9 3) (Just (memberKey dana)) "Haskell", Client.TopicAllowed team allowed] ++ [Open (GroupDetails team)]))
    texts (topical False) `shouldContain` ["Haskell"]
    tapOn "Set the topic" (topical True) `shouldBe` Nothing
    let edited allowed = shown (applying [TopicEdited "Lean"] (model' (joined ++ map ClientEvent
          [Client.TopicChanged team (at 3 9 3) (Just (memberKey dana)) "Haskell", Client.TopicAllowed team allowed] ++ [Open (GroupDetails team)])))
    tapOn "Set the topic" (edited True) `shouldBe` Just T.ApplyTopic
    texts (edited False) `shouldNotContain` ["Set the topic"]
    let away = joined ++ [ClientEvent (Client.MemberStatus team (memberKey dana) Tox.Away), Open (GroupDetails team)]
    texts (shown (model' away)) `shouldContain` ["Dana", "Away"]
    texts (shown (model' (away ++ [ClientEvent (Client.MemberStatus team (memberKey dana) Tox.Online)]))) `shouldNotContain` ["Away"]

  it "allows selecting, replying to, and inspecting group messages, not notices" $ do
    let said = [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
               , ClientEvent (Client.MemberJoined team (at 3 9 0) dana), ClientEvent (Client.GroupConnected team (at 3 9 0))
               , ClientEvent (Client.GroupReceived team (at 3 9 1) (memberKey dana) Tox.MessageNormal "hi" Nothing)
               , ClientEvent (Client.MemberLeft team (at 3 9 2) (memberKey dana) Tox.ExitQuit) ]
        hi = entryAt team 0 (model' said)
    tapOn "hi" (shown (model' said)) `shouldBe` Just (T.TapEntry team hi)
    tapOn "Dana left" (shown (model' said)) `shouldBe` Nothing
    swipedIn (shown (model' said)) `shouldBe` [T.ReplyToEntry team hi]
    -- System notices are rendered in italics in the chat list.
    map fontSlant (fontOf "Dana left" (shown (model' (said ++ [Back])))) `shouldBe` [FontItalic]
    texts (shown (model' (said ++ [Select hi]))) `shouldContain` ["1 selected"]
    texts (shown (model' (said ++ [Reply hi]))) `shouldContain` ["Reply to Dana", "hi"]
    texts (shown (model' (said ++ [Open (MessageInfo (Client.GroupChat team) hi)])))
      `shouldContain` ["Received", "Nov 3, 2026 9:01 AM", "From", "Dana\n" <> Text.unwords (Text.chunksOf 4 (memberKey dana))]

  it "collapses runs of joins and leaves, leaving one or two separate" $ do
    let member :: Int -> Member
        member n = Member (Text.replicate 8 (Text.pack (show n) <> "0000000")) (Text.pack ["ABCDE" !! n])
        joined = [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
                 , ClientEvent (Client.GroupConnected team (at 3 9 0)) ]
        coming n m = ClientEvent (Client.MemberJoined team (at 3 10 m) (member n))
        going n m = ClientEvent (Client.MemberLeft team (at 3 10 m) (memberKey (member n)) Tox.ExitQuit)
        busy = joined ++ [coming 0 0, coming 1 1, coming 2 2, coming 3 3, going 0 4, coming 0 5, coming 4 6]
    filter (Text.isInfixOf "joined") (texts (shown (model' busy))) `shouldBe` ["A, B and 3 others joined; A left"]
    filter (Text.isInfixOf "joined") (texts (shown (model' (joined ++ [coming 0 0, coming 1 1])))) `shouldBe` ["A joined", "B joined"]

  it "shows a shared group file and only downloads it when tapped" $ do
    let inf = Info.Info "notes.txt" 2048 2048 (BS.replicate 20 1)
        fid = Info.hash inf
        shared = [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
                 , ClientEvent (Client.MemberJoined team (at 3 9 0) dana), ClientEvent (Client.GroupConnected team (at 3 9 0))
                 , ClientEvent (Client.GroupFileShared team (at 3 9 1) (memberKey dana) 6 fid), ClientEvent (Client.GroupFileLearned team fid inf) ]
        chat = shown (model' shared)
    texts chat `shouldContain` ["notes.txt", "2.0 KB, Offered"]
    tapOn "Download" chat `shouldBe` Just (T.GroupFileDownload team fid)
    tapOn "Download" (shown (model' (shared ++ [ClientEvent (Client.LeaveGroup team)]))) `shouldBe` Nothing

  it "shows the delivery status icon for an outgoing group file" $ do
    let joined = [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
                 , ClientEvent (Client.GroupConnected team (at 3 9 0)), Open (GroupChat team)
                 , attach (Client.GroupChat team) (StagedFile "/sent/notes.txt" "notes.txt" 2048 "id"), Send (at 3 9 1) ]
        going = model' joined
        inf = Info.Info "notes.txt" 2048 2048 (BS.replicate 20 1)
        file = listToMaybe [i | GroupEntry _ (SharedFile Nothing _ _) i <- maybe [] groupEntries (Map.lookup team (clientGroups (modelClient going)))]
        marks events = filter (`elem` ["ic_schedule", "ic_done"]) (icons (shown (model' (joined ++ events))))
    i <- maybe (fail "not shared") pure file
    marks [] `shouldBe` ["ic_schedule"]
    marks [ClientEvent (Client.GroupFileOffered team i (Just (inf, 9)))] `shouldBe` ["ic_done"]
    marks [ClientEvent (Client.GroupFileOffered team i Nothing)] `shouldBe` []

  it "always offers to attach, and to send once there's something to send" $ do
    let empty = tappedIn (shown (model' [Open (Chat alice)]))
        written = tappedIn (shown (model' [Open (Chat alice), DraftChanged "hi" (at 1 0 0)]))
    (T.Attach `elem` empty, T.Send `elem` empty) `shouldBe` (True, False)
    (T.Attach `elem` written, T.Send `elem` written) `shouldBe` (True, True)

  it "shows picked files in a group until they're sent, but offers none for a private message" $ do
    let picked = [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
                 , ClientEvent (Client.MemberJoined team (at 3 9 0) dana), ClientEvent (Client.GroupConnected team (at 3 9 0))
                 , Open (GroupChat team), attach (Client.GroupChat team) (StagedFile "/sent/notes.txt" "notes.txt" 2048 "id") ]
        page events = shown (model' (picked ++ events))
        offered events = [tap | tap <- [T.Attach, T.Send, T.Unstage (Client.GroupChat team) 0], tap `elem` tappedIn (page events)]
    texts (page []) `shouldContain` ["notes.txt"]
    offered [] `shouldBe` [T.Attach, T.Send, T.Unstage (Client.GroupChat team) 0]
    offered [PrivatelyTo (Just (memberKey dana))] `shouldBe` []
    offered [Send (at 3 9 1)] `shouldBe` [T.Attach]

  it "says why we can't write in a group, and still lets us write privately unless we're an observer" $ do
    let joined = [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
                 , ClientEvent (Client.MemberJoined team (at 3 9 0) dana), ClientEvent (Client.GroupConnected team (at 3 9 0))
                 , ClientEvent (Client.GroupReceived team (at 3 9 1) (memberKey dana) Tox.MessageNormal "hi" Nothing)
                 , Open (GroupChat team), DraftChanged "hello" (at 3 9 2) ]
        page role voice to = shown (model' (joined ++
          [ ClientEvent (Client.RolesKnown team Nothing (Just role) [])
          , ClientEvent (Client.SettingsKnown team (Tox.GroupSettings True "" 100 True voice)), PrivatelyTo to ]))
        about widget = ( [why | why <- texts widget, "in this group." `Text.isSuffixOf` why]
                       , T.Send `elem` tappedIn widget, not (null (swipedIn widget)) )
        everyone = Nothing
        privately = Just (memberKey dana)
    about (page Tox.User Tox.VoiceAll everyone) `shouldBe` ([], True, True)
    about (page Tox.User Tox.VoiceModerators everyone) `shouldBe` (["Only moderators can write in this group."], False, False)
    about (page Tox.User Tox.VoiceModerators privately) `shouldBe` ([], True, False)
    about (page Tox.Moderator Tox.VoiceModerators everyone) `shouldBe` ([], True, True)
    about (page Tox.Moderator Tox.VoiceFounder everyone) `shouldBe` (["Only the founder can write in this group."], False, False)
    about (page Tox.Observer Tox.VoiceAll everyone) `shouldBe` (["You can only read in this group."], False, False)
    about (page Tox.Observer Tox.VoiceAll privately) `shouldBe` (["You can only read in this group."], False, False)

  it "gives every tappable widget a label for screen readers" $ do
    let silent = [ (events, tapped action) | events <- allScreens, (covered, action) <- taps (shown (model' events))
             , all (Text.null . Text.strip) covered ]
    silent `shouldBe` []

  it "has enough contrast for all texts, icons, and dots" $ do
    let looks = [ colours { scAccentSoft = soft, scTextOnAccentSoft = onSoft }
                | dark <- [False, True], let colours = ssColors (baselineStyle dark)
                -- Users of Android can ask for more contrast and get a strong colour here.
                , (soft, onSoft) <- [ (scAccentSoft colours, scTextOnAccentSoft colours), (scAccent colours, scTextOnAccent colours) ] ]
        faint = [ (what, events) | p <- looks, beside <- [False, True], events <- allScreens
                , let page = env { envTheme = theme 1 (if beside then 1000 else 420) 100 (baselineStyle False) { ssColors = p }, envBeside = beside }
                , (what, needed, colour, behind) <- drawn p (scBackground p) (view page handlers (model' events))
                , contrast colour behind < needed ]
    faint `shouldBe` []

  it "centres every line of the texts that are in the middle" $
    nub [line | events <- allScreens, line <- lopsided (shown (model' events))] `shouldBe` []

  it "says above all pages why we can't save anything" $
    sequence_ [ texts (view env { envProblem = Just "Full" } handlers (model' (map Open screen))) `shouldContain` ["Full"]
              | screen <- [[], [Chat alice], [SettingsScreen]] ]

  it "has space for large text" $
    nub [line | events <- allScreens, line <- cramped (shown (model' events))] `shouldBe` []

  it "lists contacts with tap to open and long-press for the menu" $ do
    -- Name and timestamp, followed by the latest message and unread count.
    filter (not . Text.null) (texts (shown sample)) `shouldContain` ["Alice", "9:02 AM", "Looks good already.", "1"]
    tapOn "Bob" (shown sample) `shouldBe` Just (T.OpenChat bob)
    heldIn (shown sample) `shouldContain` [T.HoldChat alice, T.HoldChat bob]

  it "replies to the message that is swiped" $
    swipedIn (shown (model' [Open (Chat alice)])) `shouldContain` [T.ReplyTo alice (messageAt alice 0 sample)]

  it "keeps the message field while other things come and go around it" $ do
    let invited = [ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True]
        joined = invited ++ map ClientEvent
          [ Client.MemberJoined team (at 3 9 0) dana, Client.GroupConnected team (at 3 9 0)
          , Client.GroupReceived team (at 3 9 1) (memberKey dana) Tox.MessageNormal "hi" Nothing ]
        calling = [ ClientEvent (Client.CallInvited alice (at 3 9 0) False)
                  , ClientEvent (Client.AnswerCall (UTCTime (fromGregorian 2026 11 2) 43075) False), Open (Chat alice), Back ]
        written = [Open (Chat alice), DraftChanged "hi" (at 1 0 0)]
        reply = Reply (messageAt alice 0 sample)
        wide = env { envTheme = theme 1 1000 100 (baselineStyle False) }
        -- Check that all screens have the same field, and which of them focus it.
        keeps steps focused = forM_ [env, wide] $ \page -> do
          shownFields <- fieldsOf [view page handlers (model' events) | events <- steps]
          map (map snd) shownFields `shouldBe` map pure focused
          length (nub (map (map fst) shownFields)) `shouldBe` 1
    keeps [[Open (Chat alice)], [Open (Chat alice), reply], [Open (Chat alice)]] [False, True, False]
    keeps [written, written ++ [reply], [Open (Chat alice), reply]] [False, True, True]
    keeps [written, written ++ [attach (Client.FriendChat alice) (StagedPlace 52 13), Notify (Problem "Too large")], written] [False, False, False]
    keeps [joined, joined ++ [Reply (entryAt team 0 (model' joined))], joined] [False, True, False]
    keeps [invited, joined] [False, False]
    keeps [calling, calling ++ [ClientEvent (Client.CallEnded alice (at 3 9 1))]] [False, False]

  it "begins each page at its top, and stays in its place when a notice appears" $ do
    let stays page = map (\nodes -> zipWith (==) nodes (drop 1 nodes)) . transpose <$> viewsOf (\node widget -> [node | Column s <- [widget], lsScrollable s])
          [ view page handlers (model' (Open screen : notice))
          | (screen, notice) <- [(SettingsScreen, []), (SettingsScreen, [Notify (Problem "Too large")]), (DebugScreen, []), (SettingsScreen, [])] ]
    stays env `shouldReturn` [[True, False, False]]
    -- In a wide window, the chats on the left stay too.
    stays env { envTheme = theme 1 1000 100 (baselineStyle False) } `shouldReturn` [[True, True, True], [True, False, False]]

  it "keeps the list of chats where it is while another page is open" $ do
    lists <- viewsOf (\node widget -> [node | Column s <- [widget], lsScrollable s])
      [shown (model' events) | events <- [[], [Open SettingsScreen], [Open SettingsScreen, Back]]]
    map (take 1) lists `shouldSatisfy` (\places -> length (nub places) == 1)
    map length lists `shouldBe` [1, 2, 1]

  it "keeps the page as it is during a call" $ do
    let reading = [Open (Chat alice)]
        called = reading ++ [ClientEvent (Client.CallInvited alice (at 3 9 0) False)]
        steps = [shown (model' events) | events <- [reading, called, called ++ [ClientEvent (Client.HangUp (at 3 9 0))]]]
    map (\page -> map (`elem` texts page) ["Hang up", "Attach"]) steps `shouldBe` [[False, True], [True, False], [False, True]]
    lists <- viewsOf (\node widget -> [node | LazyColumn _ <- [widget]]) steps
    (map length lists, length (nub lists)) `shouldBe` ([1, 1, 1], 1)

  it "begins each chat at its end, and keeps the text field when we go to another one" $ do
    let chats = [shown (model' [Open (Chat cid)]) | cid <- [alice, bob]]
    lists <- viewsOf (\node widget -> [node | LazyColumn _ <- [widget]]) chats
    map length lists `shouldBe` [1, 1]
    length (nub lists) `shouldBe` 2
    length . nub . map (map fst) <$> fieldsOf chats `shouldReturn` 1

  it "counts new messages on the button to the end, also those that a linked profile hasn't read" $ do
    let away = model' [Shown True, Open (Chat alice), ScrolledAway True]
        heard = applying [ClientEvent (Client.Received alice (at 3 9 0) Tox.MessageNormal "one")] away
        unread = away { modelClient = (modelClient away) { clientContacts = Map.adjust (\c -> c { contactUnread = 2 }) alice (clientContacts (modelClient away)) } }
    forM_ [(away, "Latest messages"), (heard, "New messages: 1"), (unread, "New messages: 2")] $ \(model, caption) ->
      tapOn caption (shown model) `shouldBe` Just T.Jump

  it "lists other profiles in the drawer for switching" $ do
    let work = ProfileSummary "Work" "AB12" Nothing True "Online" Tox.Online 3
        page = view env { envOthers = [(ProfileId 2, work)] } handlers (model' [OpenDrawer])
    mapM_ (\t -> texts page `shouldContain` [t]) ["Work", "Online", "3"]
    tapOn "Work" page `shouldBe` Just (T.SwitchProfile (ProfileId 2))

  it "shows a tappable profile and connection status above the chat list" $ do
    texts (shown sample) `shouldContain` ["Tox User", "Connecting\x2026"]
    tapOn "Tox User" (shown sample) `shouldBe` Just T.OpenProfile

  it "escapes NUL bytes and optionally replaces trailing bytes with their size" $ do
    let received = [ClientEvent (Client.Received alice (at 3 9 0) Tox.MessageNormal "hi\0secret")]
        hiding = received ++ [ClientEvent (Client.ToggleHideAfterZero alice)]
        screens events = map (texts . shown . model') [events, events ++ [Open (Chat alice)]]
    map (elem "hi\\0secret") (screens received) `shouldBe` [True, True]
    map (elem "hi\\0[6 bytes]") (screens hiding) `shouldBe` [True, True]
    tapOn "Hide after a zero byte" (shown (model' (received ++ [Open (Details alice)]))) `shouldBe` Just (T.HideAfterZero alice)

  it "shows a typing indicator in the chat list and chat until typing stops" $ do
    let typing = [ClientEvent (Client.FriendTyping alice True)]
    texts (shown (model' typing)) `shouldContain` ["Typing\x2026"]
    texts (shown (model' (typing ++ [Open (Chat alice)]))) `shouldContain` ["Typing\x2026"]
    texts (shown (model' (typing ++ [ClientEvent (Client.FriendTyping alice False)]))) `shouldNotContain` ["Typing\x2026"]

  it "uses the key prefix when a contact has no name" $
    tapOn "19A974C2" (shown (model' [ClientEvent (Client.AcceptRequest carol)])) `shouldBe` Just (T.OpenChat carol)

  it "lists friend requests with accept and reject actions" $ do
    texts (shown sample) `shouldContain` ["Hey, I'm Carol, come chat with me on Tox!"]
    tappedIn (shown sample) `shouldContain` [T.Reject carol, T.Accept carol]

  it "shows a banner to return to a hidden call above the chat" $ do
    let page = view env { envNow = at 3 9 2 } handlers
          (model' [Open (Chat alice), StartCall (at 3 9 0) False, ClientEvent (Client.CallPeer alice (at 3 9 0) False), Back])
    mapM_ (\t -> texts page `shouldContain` [t]) ["Return to call", "2:00", "Looks good already."]
    tapOn "Return to call" page `shouldBe` Just T.ShowCall

  it "shows a banner to return to a call on another profile" $ do
    let call = clientCall (modelClient (model' [Open (Chat alice), StartCall (at 3 9 0) False, ClientEvent (Client.CallPeer alice (at 3 9 0) False)]))
        page = view env { envNow = at 3 9 2, envElsewhere = call } handlers sample
    mapM_ (\t -> texts page `shouldContain` [t]) ["Return to call", "2:00", "Bob"]
    tapOn "Return to call" page `shouldBe` Just T.ReturnToCall
    let ringing = view env { envElsewhere = clientCall (modelClient (model' [ClientEvent (Client.CallInvited alice (at 3 9 0) False)])) } handlers sample
    tapOn "Incoming call" ringing `shouldBe` Just T.ReturnToCall

  it "lists calls newest first with a call-back button for online contacts" $ do
    let made = [ ClientEvent (Client.CallInvited bob (at 3 9 0) False), ClientEvent (Client.CallEnded bob (at 3 9 1))
                  , Open (Chat alice), StartCall (at 3 10 0) False, ClientEvent (Client.CallPeer alice (at 3 10 0) False), ClientEvent (Client.HangUp (at 3 10 2)) ]
        page = shown (model' (made ++ [Open CallsScreen]))
    [cid | (cid, _, _) <- callHistory [] (modelClient (model' made))] `shouldBe` [alice, bob]
    tapOn "Bob" page `shouldBe` Just (T.OpenChat bob)
    [t | t@(T.CallBack _) <- tappedIn page] `shouldBe` [T.CallBack alice]
    texts (shown (model' [Open CallsScreen])) `shouldContain` ["No calls yet"]
    tapOn "Allow" (shown (model' [Open CallsScreen, FullScreenChecked False])) `shouldBe` Just T.AllowFullScreen

  it "renders emoji-only messages in a larger font" $ do
    let sizes w = case w of
          Text c -> [(tcLabel c, fontSize <$> tcFontConfig c)]
          _      -> concatMap sizes (children w)
        page = shown (model' [Open (Chat alice), ClientEvent (Client.Received alice (at 2 9 3) Tox.MessageNormal "\xF0\x9F\x91\x8D")])
    sizes page `shouldContain` [("\x1F44D", Just 48)]

  it "adds profiles from the drawer, and deletes the current one from its page" $ do
    tapOn "Add a profile" (shown (model' [OpenDrawer])) `shouldBe` Just T.OpenNewProfile
    tappedIn (shown (model' [Open NewProfileScreen])) `shouldContain` [T.NewProfile, T.ImportProfile, T.OpenLink]
    let accounts = ProfilesChanged [Account (ProfileId 0) "Tox User" "", Account (ProfileId 7) "Work" (Text.replicate 8 "19A974C2")]
    tapOn "Delete this profile" (shown (model' [accounts, Open ProfileScreen])) `shouldBe` Just T.DeleteProfile
    -- Don't offer to delete the only profile.
    tapOn "Delete this profile" (shown (model' [Open ProfileScreen])) `shouldBe` Nothing

  it "enables backup only when at least one profile is selected" $ do
    let accounts = ProfilesChanged [Account (ProfileId 0) "Tox User" "", Account (ProfileId 7) "Work" (Text.replicate 8 "19A974C2")]
        page = shown (model' [accounts, Open BackupScreen, ToggleBackup (ProfileId 0)])
    tapOn "Work" page `shouldBe` Just (T.ToggleBackup (ProfileId 7))
    tapOn "Back up" page `shouldBe` Just T.BackUp
    tapOn "Back up" (shown (model' [accounts, Open BackupScreen, ToggleBackup (ProfileId 0), ToggleBackup (ProfileId 7)]))
      `shouldBe` Nothing

  it "asks for another password if a group refuses ours" $ do
    let refused why = [ ClientEvent (Client.Invited alice team NgcGroup "Team" "invite"), AnswerInvite alice team True
                      , ClientEvent (Client.GroupSaved team (stateOf 1)), ClientEvent (Client.GroupRefused team why) ]
        typed password = shown (model' (refused Tox.JoinFailBadPassword ++ [PasswordChanged password]))
    filter (not . Text.null) (texts (typed "pw")) `shouldContain` ["Couldn't join: wrong password", "Join again", "Password", "pw", "Join"]
    tapOn "Join" (typed "") `shouldBe` Nothing
    tapOn "Join" (typed "pw") `shouldBe` Just (T.JoinAgain team)
    tapOn "Join" (typed (Text.replicate 33 "x")) `shouldBe` Nothing
    let full = shown (model' (refused Tox.JoinFailFull))
    fieldsOf [full] `shouldReturn` [[]]
    tapOn "Try again" full `shouldBe` Just (T.JoinAgain team)
    -- A newcomer can't.
    let newcomer why = take 2 (refused why) ++ [ClientEvent (Client.GroupRefused team why)]
        needsInvite = "Couldn't join. Ask for a new invite."
    tapOn "Try again" (shown (model' (newcomer Tox.JoinFailFull))) `shouldBe` Nothing
    texts (shown (model' (newcomer Tox.JoinFailUnknown))) `shouldContain` [needsInvite]
    texts (shown (model' (refused Tox.JoinFailUnknown))) `shouldNotContain` [needsInvite]
    -- The list shows this instead of the last message.
    let heard = ClientEvent (Client.GroupReceived team (at 3 9 1) "" Tox.MessageNormal "hi" Nothing)
        listed = texts (shown (model' (take 2 (refused Tox.JoinFailBadPassword) ++ heard : drop 2 (refused Tox.JoinFailBadPassword) ++ [Back])))
    listed `shouldContain` ["Couldn't join: wrong password"]
    listed `shouldNotContain` ["hi"]
    -- We can also give up.
    texts (shown (model' (refused Tox.JoinFailBadPassword ++ [Open (GroupDetails team)]))) `shouldContain` ["Leave the group"]

  it "prompts for a profile password and shows wrong-password errors" $ do
    let page = shown (model' [Open UnlockScreen, PasswordChanged "secret"])
    tapOn "Import" page `shouldBe` Just T.Unlock
    texts (shown (model' [Open UnlockScreen, Notify (Problem "Wrong password")])) `shouldContain` ["Wrong password"]
    modelScreen (model' [Open UnlockScreen, Back]) `shouldBe` NewProfileScreen

  it "shows a pairing link and lists linked devices with a remove action" $ do
    let pairing = [Open ProfileScreen, ClientEvent (Client.Pair "c0de" "Phone (hTox)" (at 3 9 0))]
        tablet = ContactId (Text.replicate 32 "DD")
    tapOn "Add a device" (shown (model' [Open ProfileScreen])) `shouldBe` Just T.PairDevice
    texts (shown (model' pairing)) `shouldContain` ["tox:" <> toxId (Text.replicate 8 "5A17ED00") "0BADF00D" <> "?pair=c0de"]
    let paired = shown (model' (pairing ++ [ClientEvent (Client.Requested tablet "pair:c0de")]))
    texts paired `shouldContain` ["Device", "Offline", "DDDDDDDD"]
    tapOn "Add a device" paired `shouldBe` Just T.PairDevice
    [cid | T.RemoveDevice cid <- tappedIn paired] `shouldBe` [tablet]

  it "shows an empty state when there are no chats yet" $
    texts (shown initial) `shouldContain` ["No chats yet"]

  it "opens the drawer with the user's profile" $ do
    let drawer = shown (model' [OpenDrawer])
    mapM_ (\t -> texts drawer `shouldContain` [t]) ["Profiles", "Tox User"]
    -- Screen readers only find the drawer.
    texts drawer `shouldNotContain` ["Add a friend or group"]
    tapOn "Profile" drawer `shouldBe` Just T.OpenProfile

  it "shows chat messages grouped by day along with the draft" $ do
    let model = model' [Open (Chat alice), DraftChanged "typing" (at 1 0 0)]
    mapM_ (\t -> texts (shown model) `shouldContain` [t])
      [ "Yesterday", "Hi! Is this the Haskell client?", "3:14 PM"
      , "Today", "Looks good already.", "typing" ]

  it "formats times with the chosen clock and shows dates for older days" $ do
    let model = model' [Open (Chat alice)]
    texts (view env { envClock24 = True } handlers model) `shouldContain` ["15:14"]
    texts (view env { envNow = at 9 12 0 } handlers model) `shouldContain` ["Sun, Nov 1"]
    texts (view env { envNow = UTCTime (fromGregorian 2027 1 5) 0 } handlers model)
      `shouldContain` ["Nov 1, 2026"]

  it "only shows the timestamp on the last message of a run" $ do
    let run = [Open (Chat bob), DraftChanged "one" (at 1 0 0), Send (at 2 12 0), DraftChanged "two" (at 1 0 0), Send (at 2 12 1)]
        times = filter (== "12:00 PM") (texts (shown (model' run)))
    times `shouldBe` []
    texts (shown (model' run)) `shouldContain` ["12:01 PM"]

  it "lists the most recent chat first and previews any draft" $ do
    let model = model' [Open (Chat bob), DraftChanged "for Bob" (at 1 0 0), Send (at 2 13 0), Open (Chat alice), DraftChanged "unsent" (at 1 0 0), Back]
        listed = texts (shown model)
    filter (`elem` ["Alice", "Bob"]) listed `shouldBe` ["Bob", "Alice"]
    listed `shouldContain` ["Draft: ", "unsent"]

  it "enables the save button only when the profile has unsaved changes" $ do
    tapOn "Save" (shown (model' [Open ProfileScreen])) `shouldBe` Nothing
    tapOn "Save" (shown (model' [Open ProfileScreen, NicknameChanged "Toxer"])) `shouldBe` Just T.ApplyProfile

  it "sets our status from the profile" $
    tapOn "Busy" (shown (model' [Open ProfileScreen])) `shouldBe` Just (T.SetAway Tox.Busy)

  it "lists the first members of a group until asked for everyone" $ do
    let member n = Member (Text.replicate 8 ("DA7A000" <> Text.pack (show n))) ("Member " <> Text.pack (show n))
        page = [ ClientEvent (Client.GroupCreated team NgcGroup "Lab" (at 3 9 0)) ]
          ++ [ ClientEvent (Client.MemberJoined team (at 3 9 0) (member n)) | n <- [1 .. 6 :: Int] ]
          ++ [ Open (GroupDetails team) ]
        listed events = filter ("Member " `Text.isPrefixOf`) (texts (shown (model' (page ++ events))))
    length (listed []) `shouldBe` 4
    tapOn "See all 7" (shown (model' page)) `shouldBe` Just T.ShowEveryone
    length (listed [ShowEveryone]) `shouldBe` 6

  it "shows an error explaining why a Tox ID is invalid" $ do
    let model = model' [Open AddScreen, AddressChanged "C0FFEE"]
    mapM_ (\t -> texts (shown model) `shouldContain` [t]) ["C0FFEE", "Must be 76 hexadecimal characters"]

  it "shows an error when a friend request message is invalid" $ do
    let model = model' [Open AddScreen, RequestChanged (Text.replicate 2000 "a")]
    texts (shown model) `shouldContain` ["The message is too long"]

  it "adds friends and groups from one page once the fields are valid" $ do
    let page events = shown (model' (Open AddScreen : events))
        address = toxId (Text.replicate 8 "0123ABCD") "DEADBEEF"
    map (`tapOn` page []) ["Send friend request", "Start", "Join"] `shouldBe` [Nothing, Nothing, Nothing]
    tapOn "Copy" (page []) `shouldBe` Just T.CopyToxId
    tapOn "Send friend request" (page [AddressChanged address]) `shouldBe` Just T.AddFriend
    tapOn "Start" (page [GroupNameEdited "Lab"]) `shouldBe` Just T.Found
    tapOn "Join" (page [ChatIdEdited (Text.replicate 8 "C0FFEE00")]) `shouldBe` Just T.JoinPublic
    texts (page [GroupNameEdited "Lab", Found, ClientEvent (Client.ToxRefused (Client.FoundingRefused PrivateGroup))])
      `shouldContain` ["Couldn't create the group"]

  it "shows quotes in blocks with their author, and leaves them out of the list" $ do
    let quoting = [ClientEvent (Client.Received alice (at 3 9 0) Tox.MessageNormal "> Looks good already.\nIt does.")]
    texts (shown (model' (quoting ++ [Open (Chat alice)]))) `shouldContain` ["Alice", "Looks good already.", "It does."]
    let chat = model' (quoting ++ [Open (Chat alice)])
    tapOn "Looks good already." (shown chat) `shouldBe` Just (T.FindQuote alice (messageAt alice 3 chat))
    texts (shown (fst (update (FindQuote (messageAt alice 0 chat)) chat))) `shouldNotContain` ["Original not found"]
    texts (shown (model' quoting)) `shouldContain` ["It does."]
    texts (shown (model' quoting)) `shouldNotContain` ["> Looks good already.\nIt does."]

  it "shows actions with a name, which goes after a quote" $ do
    let waved = [Open (Chat alice), DraftChanged "/me waves" (at 1 0 0), Send (at 3 9 0)]
    forM_ [waved, waved ++ [Back]] $ \events -> texts (shown (model' events)) `shouldContain` ["* Tox User waves"]
    texts (shown (model' [ClientEvent (Client.Received alice (at 3 9 0) Tox.MessageAction "> Looks good already.\nnods"), Open (Chat alice)]))
      `shouldContain` ["Looks good already.", "* Alice nods"]
    texts (shown (model' (map ClientEvent
        [ Client.Invited alice team NgcGroup "Team" "invite", Client.AnswerInvite alice team (Just ""), Client.MemberJoined team (at 3 9 0) dana
        , Client.GroupConnected team (at 3 9 0), Client.PrivateReceived team (at 3 9 1) (memberKey dana) Tox.MessageAction "winks" ] ++ [Open (GroupChat team)])))
      `shouldContain` ["* Dana winks"]

  it "shows a place by name, in the list and in every kind of chat" $ do
    let place = "geo:52.5145,13.3501"
        sent = map ClientEvent
          [ Client.Invited alice team NgcGroup "Team" "invite", Client.AnswerInvite alice team (Just ""), Client.MemberJoined team (at 3 9 0) dana
          , Client.GroupConnected team (at 3 9 0), Client.PrivateReceived team (at 3 9 1) (memberKey dana) Tox.MessageNormal place
          , Client.GroupReceived team (at 3 9 2) (memberKey dana) Tox.MessageNormal place Nothing, Client.Received alice (at 3 9 3) Tox.MessageNormal (Text.encodeUtf8 place) ]
        places = length . filter (== "\x1F4CD Location") . texts . shown . model'
    texts (shown (model' sent)) `shouldContain` ["Dana: \x1F4CD Location"]
    places (sent ++ [Open (Chat alice)]) `shouldBe` 1
    places (sent ++ [Open (GroupChat team)]) `shouldBe` 2
    texts (shown (model' (sent ++ [Open (GroupChat team)]))) `shouldContain` ["52.51450, 13.35010"]

  it "says which chats end in our own message, and counts unread ones on the tab" $ do
    texts (shown (model' [Open (Chat bob), DraftChanged "Hi Bob" (at 1 0 0), Send (at 2 13 0), Back])) `shouldContain` ["You: Hi Bob"]
    filter (not . Text.null) (texts (shown sample)) `shouldContain` ["1", "Chats"]

  it "shows the startup error with a retry button" $ do
    let failed = startFailure (envTheme env) (Action 30) "Tox failed to start: PortInUse"
    texts failed `shouldContain` ["Tox failed to start: PortInUse"]
    [action | (covered, action) <- taps failed, "Try again" `elem` covered] `shouldBe` [Action 30]

  it "shows a notice in the chat until navigating away" $ do
    let noticed = [Open (Chat alice), Notify (Problem "Microphone permission is required for calls")]
    texts (shown (model' noticed)) `shouldContain` ["Microphone permission is required for calls"]
    texts (shown (model' (noticed ++ [Back, Open (Chat alice)]))) `shouldNotContain` ["Microphone permission is required for calls"]

  it "shows a notice once on each page, and only problems in red" $ do
    let p = ssColors (baselineStyle False)
        colours m = (modelScreen m, [ colour | (said, _, colour, _) <- drawn p (scBackground p) (shown m), said == "Something happened" ])
        noticed remark = [ colours (model' (events ++ [Notify (remark "Something happened")])) | events <- allScreens ]
        everywhere colour = [ (modelScreen (model' events), [colour]) | events <- allScreens ]
    (noticed Problem \\ everywhere (scError p)) `shouldBe` []
    (noticed News \\ everywhere (scText p)) `shouldBe` []

  it "shows a presence dot on a contact's avatar" $ do
    let listed events = backgrounds (shown (model' events))
        colours = ssColors (baselineStyle False)
    listed [] `shouldContain` [onlineColour colours]
    listed [ClientEvent (Client.FriendStatus alice Tox.Away)] `shouldContain` [awayColour colours]
    listed [ClientEvent (Client.FriendStatus alice Tox.Busy)] `shouldContain` [busyColour]
    listed [ClientEvent (Client.FriendOnline alice False)] `shouldNotContain` [onlineColour colours]

  it "opens and displays the contact details screen from a chat" $ do
    tapOn "Alice" (shown (model' [Open (Chat alice)])) `shouldBe` Just (T.Details alice)
    tapOn "About Alice" (shown (model' [Open (Chat alice)])) `shouldBe` Just (T.Details alice)
    texts (shown (model' [Open (Chat alice)])) `shouldContain` ["Online"]
    texts (shown (model' [ClientEvent (Client.FriendStatus alice Tox.Busy), Open (Chat alice)])) `shouldContain` ["Busy"]
    let page = shown (model' [ ClientEvent (Client.FriendStatusMessage alice "Writing Haskell"), ClientEvent (Client.FriendStatus alice Tox.Away)
                             , ClientEvent (Client.MuteChat alice (Just (at 2 18 0))), Open (Details alice) ])
        ContactId key = alice
    mapM_ (\t -> texts page `shouldContain` [t])
      ["Alice", "Writing Haskell", "Away", "Mute", "Muted until 6:00 PM", Text.unwords (Text.chunksOf 4 key), "Remove friend"]
    tapOn "Mute" page `shouldBe` Just (T.MuteChat alice)
    tapOn "Remove friend" page `shouldBe` Just (T.Delete alice)

  it "shows a nickname instead of a friend's name" $ do
    let nicknamed = [Open (Details alice), FriendNameEdited "Al", ApplyFriendName]
        saving events = tapOn "Save" (shown (model' events))
    saving [Open (Details alice)] `shouldBe` Nothing
    saving (take 2 nicknamed) `shouldBe` Just T.ApplyFriendName
    texts (shown (model' nicknamed)) `shouldContain` ["Al", "Calls themselves Alice", "Online"]
    texts (shown (model' (nicknamed ++ [Open Contacts]))) `shouldContain` ["Al"]
    -- Clearing the nickname shows the current Tox name again.
    let renamed = nicknamed ++ [ClientEvent (Client.FriendNamed alice "Alicia"), FriendNameEdited ""]
    tapOn "Use their name" (shown (model' renamed)) `shouldBe` Just T.ApplyFriendName
    texts (shown (model' (renamed ++ [ApplyFriendName, Open Contacts]))) `shouldContain` ["Alicia"]

  it "shows message selection actions and reply quotes" $ do
    let message n = messageAt alice n sample
        selected = shown (model' [Open (Chat alice), Select (message 0), Select (message 2)])
        replying = shown (model' [Open (Chat alice), Reply (message 0)])
    texts selected `shouldContain` ["2 selected"]
    tappedIn selected `shouldContain` [T.CopySelected, T.ForwardSelected]
    texts replying `shouldContain` ["Reply to Alice", "Hi! Is this the Haskell client?"]

  it "shows why the home refused an outgoing message" $ do
    let reason = "The home isn't in that chat now"
        refuse c = c { contactMessages = [ if messageMine m then m { messageDelivery = Failed reason } else m | m <- contactMessages c ] }
        opened = model' [Open (Chat alice)]
        refused = opened { modelClient = (modelClient opened) { clientContacts = Map.adjust refuse alice (clientContacts (modelClient opened)) } }
        crosses = length . filter (== "ic_close") . icons . shown
    texts (shown refused) `shouldContain` [reason]
    crosses refused > crosses opened `shouldBe` True

  it "shows sent, delivered, and received timestamps in message info" $ do
    let info n = texts (shown (model' [Open (MessageInfo (Client.FriendChat alice) (messageAt alice n sample))]))
    info 1 `shouldContain` ["Sent", "Nov 1, 2026 3:15 PM", "Delivered", "Nov 1, 2026 3:16 PM"]
    info 0 `shouldContain` ["Received", "Nov 1, 2026 3:14 PM"]

  it "shows the debug screen, opened from the settings" $ do
    tapOn "Debug" (shown (model' [Open SettingsScreen])) `shouldBe` Just T.OpenDebug
    let screen = shown (model' [Open DebugScreen, ClientEvent (Client.Measured sampleReport)])
        page = texts screen
    tapOn "Export" screen `shouldBe` Just T.ExportDebug
    mapM_ (\line -> page `shouldContain` [line])
      [ "Database version 3", "Heap: 20 MB live after last GC, max 30 MB after a major GC", "Render: 4.5 ms \x00d7\&3, worst 2.0 ms"
      , "tox main loop (blocked on BlockedOnSTM)", "Shared keys: 3000 of 2048", "UDP sent NodesRequest: 10, 20 KB" ]
    page `shouldNotContain` ["TCP relays: 0"]

  it "shows in the settings that an iPhone gets pushes from Apple" $ do
    let settingsFor ways = view env { envWhileClosed = ways } handlers (model' [Open SettingsScreen])
        iPhone = settingsFor (Ways False True [Distributor "apple" "Apple"])
        previews = "Show messages in notifications"
    texts iPhone `shouldContain` ["Notify through Apple"]
    tapOn previews iPhone `shouldBe` Just T.TogglePreviews
    texts (settingsFor (Ways True True [Distributor "io.heckel.ntfy" "ntfy"])) `shouldNotContain` [previews]

  it "shows in the settings when hTox isn't allowed to show notifications" $ do
    let allow allowed = tapOn "Allow" (shown (model' [Open SettingsScreen, NotificationsChecked allowed]))
    (allow False, allow True) `shouldBe` (Just T.AllowNotifications, Nothing)

  it "shows the settings screen, opened from the drawer" $ do
    tapOn "Settings" (shown (model' [OpenDrawer])) `shouldBe` Just T.OpenSettings
    let page = texts (shown (model' [Open SettingsScreen, ClientEvent (Client.SetAutoAccept 0), ClientEvent (Client.SetDevice (DeviceSettings True False True StayOnline Nothing HsToxcore 100 "" True))]))
    page `shouldContain` ["Accept files without asking", "Never"]
    page `shouldNotContain` ["Off"]

  it "shows the chats next to an open chat in a wide window" $ do
    let wide events = view env { envTheme = theme 1 1000 100 (baselineStyle False) } handlers (model' events)
    tapOn "Bob" (wide [Open (Chat alice)]) `shouldBe` Just (T.OpenChat bob)
    texts (wide [Open (Chat alice)]) `shouldContain` ["Hi! Is this the Haskell client?"]
    tappedIn (wide [Open (Chat alice)]) `shouldNotContain` [T.Back]
    texts (wide []) `shouldContain` ["Pick a chat on the left."]

  it "checks the user's own nodes, and saves them" $ do
    let page nodes = shown (model' [Open SettingsScreen, NodesEdited (Text.unlines nodes)])
        good = "node.example 33445 " <> Text.replicate 8 "3B8EEA1F"
    tapOn "Save" (page []) `shouldBe` Nothing
    tapOn "Save" (page [good]) `shouldBe` Just T.ApplyNodes
    filter ("isn't" `Text.isInfixOf`) (texts (page [good])) `shouldBe` []
    texts (page [good, "", "node.example 33445", "nonsense"]) `shouldContain` ["Line 3 isn't host, port and key."]

  it "offers text sizes, and marks the current one" $ do
    let page = shown (model' [Open SettingsScreen])
    tapOn "130%" page `shouldBe` Just (T.TextSize 130)
    map fontSize (fontOf "Settings" (view env { envTheme = theme 1 420 150 (baselineStyle False) } handlers (model' [Open SettingsScreen])))
      `shouldBe` map ((* 1.5) . fontSize) (fontOf "Settings" page)

  it "shows when an outgoing friend request is still pending" $ do
    let address = toxId "0123ABCD0123ABCD0123ABCD0123ABCD0123ABCD0123ABCD0123ABCD0123ABCD" "DEADBEEF"
        page events = filter (not . Text.null) (texts (shown (model' ([Open AddScreen, AddressChanged address, AddFriend] ++ events))))
    page [Back] `shouldContain` ["0123ABCD", "Friend request sent"]
    -- This opens the new chat.
    page [] `shouldContain` ["0123ABCD", "Friend request sent"]

  it "shows an incoming file offer with its size and accept/decline buttons" $ do
    let large = ClientEvent (Client.FileOffered alice (Receiving 0) (at 3 9 0) "notes.pdf" (autoAccepted + 1) "/received/notes.pdf" "id")
        i = messageAt alice 3 (model' [large])
        chat = shown (model' [large, Open (Chat alice)])
    texts chat `shouldContain` ["notes.pdf", "4.0 MB, Offered"]
    tapOn "notes.pdf" chat `shouldBe` Just (T.TapMessage alice i)
    tapOn "Accept" chat `shouldBe` Just (T.TapMessage alice i)
    tapOn "Decline" chat `shouldBe` Just (T.CancelFile alice i)

  it "shows a picture that the platform can't show as a file" $ do
    let received = model' [ ClientEvent (Client.FileOffered alice (Receiving 0) (at 3 9 0) "cat.png" 20 "/received/cat.png" "id")
                          , ClientEvent (Client.FileEnded alice (Receiving 0) True), Open (Chat alice) ]
        page size = view env { envPictureSize = const size } handlers received
        pictures widget = [ (wsWidth s, wsHeight s) | Styled s (Image ImageConfig { icSource = ImageFile _ }) <- [widget] ]
          ++ concatMap pictures (children widget)
    pictures (page (Just (200, 100))) `shouldBe` [(Just 252, Just 126)]
    texts (page (Just (200, 100))) `shouldNotContain` ["cat.png"]
    pictures (page Nothing) `shouldBe` []
    texts (page Nothing) `shouldContain` ["cat.png", "20 B, Received"]

  it "offers to resend a cancelled outgoing file, not an incoming one" $ do
    let ours = map ClientEvent [Client.Stage (Client.FriendChat alice) (StagedFile "/sent/notes.pdf" "notes.pdf" 2048 "id"), Client.Send (Client.FriendChat alice) (at 3 9 0)]
        i = messageAt alice 3 (model' ours)
        chat events = shown (model' (events ++ [Open (Chat alice)]))
    tapOn "Send again" (chat ours) `shouldBe` Nothing
    texts (chat (ours ++ [ClientEvent (Client.Cancel alice i)])) `shouldContain` ["2.0 KB, Not sent", "Send again"]
    tapOn "Send again" (chat (ours ++ [ClientEvent (Client.Cancel alice i)])) `shouldBe` Just (T.SendAgain alice i)
    let theirs = ClientEvent (Client.FileOffered alice (Receiving 0) (at 3 9 0) "b.pdf" (autoAccepted + 1) "/received/b.pdf" "b")
    tapOn "Send again" (chat [theirs, ClientEvent (Client.Cancel alice (messageAt alice 3 (model' [theirs])))]) `shouldBe` Nothing

  it "shows a call answered on a linked device with only hide and hang-up" $ do
    let talking = model' [ClientEvent (Client.CallInvited alice (at 3 9 0) True), ClientEvent (Client.AnswerCall (UTCTime (fromGregorian 2026 11 2) 43075) False)]
        client = modelClient talking
        relayed = shown talking { modelClient = client { clientCall = (\c -> c { callDevice = Just (ContactId "DD") }) <$> clientCall client } }
    texts relayed `shouldContain` ["On a linked device (2:05)"]
    tappedIn relayed `shouldBe` [T.HideCall, T.HangUp]

  it "shows the call screen overlay with its elapsed duration" $ do
    let ringing = shown (model' [Open (Chat bob), ClientEvent (Client.CallInvited alice (at 3 9 0) False)])
    mapM_ (\t -> texts ringing `shouldContain` [t]) ["Alice", "Incoming voice call"]
    tappedIn ringing `shouldBe` [T.HangUp, T.Answer False, T.Answer True]
    let talking = shown (model' [ClientEvent (Client.CallInvited alice (at 3 9 0) False), ClientEvent (Client.AnswerCall (UTCTime (fromGregorian 2026 11 2) 43075) False)])
    texts talking `shouldContain` ["2:05"]
    let missed = shown (model' [Open (Chat alice), ClientEvent (Client.CallInvited alice (at 3 9 0) False), ClientEvent (Client.CallEnded alice (at 3 9 1))])
    mapM_ (\t -> texts missed `shouldContain` [t]) ["Missed voice call", "9:00 AM"]
    tappedIn talking `shouldBe` [T.HideCall, T.Route, T.Camera, T.Mute, T.HangUp]
