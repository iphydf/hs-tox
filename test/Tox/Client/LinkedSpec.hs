{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
module Tox.Client.LinkedSpec (spec) where

import           Control.Monad          (forM_, mfilter)
import qualified Crypto.Hash.SHA256     as SHA256
import           Data.Aeson             ((.=))
import qualified Data.Aeson             as Aeson
import qualified Data.ByteString        as BS
import qualified Data.Map.Strict        as Map
import           Data.Maybe             (fromMaybe, listToMaybe)
import qualified Data.Text              as Text
import qualified Data.Text.Encoding     as Text
import           Data.Time              (UTCTime, addUTCTime)
import           Test.Hspec
import           Test.QuickCheck        hiding (reason)
import qualified Tox.Client.Toxcore     as Tox
import qualified Tox.Sync.Account       as Sync
import qualified Tox.Sync.Event         as Sync
import qualified Tox.Sync.Fact          as Sync
import qualified Tox.Sync.Frame         as Frame
import qualified Tox.Sync.Id            as Sync
import qualified Tox.Sync.Protocol      as Sync
import qualified Tox.Sync.Replica       as Replica
import qualified Tox.Sync.Session       as Session
import qualified Tox.Sync.Setting       as Sync
import qualified Tox.Sync.Store         as Sync

import           Tox.Client
import qualified Tox.Client.Conformance as Conformance
import           Tox.Client.Conformance hiding (bytes)
import qualified Tox.Client.Linked      as Linked
import           Tox.Client.Sample      (at, looking, messageAt, sharesFile,
                                         unseen)
import           Tox.Client.Synced      (contactIdOf)
import           Tox.Client.Thread      (threadIn, threadOrder)
import           Tox.Client.Types
import           Tox.Client.Update

homeKey, device, bobKey, tabletKey :: Sync.PublicKey
homeKey = Sync.PublicKey (BS.replicate 32 0xaa)
device = Sync.PublicKey (BS.replicate 32 0xdd)
bobKey = Sync.PublicKey (BS.replicate 32 0x11)
tabletKey = Sync.PublicKey (BS.replicate 32 0x22)

home, bob :: ContactId
home = ContactId (Text.replicate 32 "AA")
bob = ContactId (Text.replicate 32 "11")

homeAddress :: Text.Text
homeAddress = Text.replicate 32 "AA" <> "000000000000"

pairing :: Text.Text
pairing = "pair:00112233445566778899aabbccddeeff"

-- | A client linked 1 hour before homeEvents.
linked :: Client
linked = initialClient
  { clientLinked = Just (Linked.newLinked homeAddress (Just pairing) (at 5 9 0) device Sync.emptyStore) }

account, bobChat :: Sync.GraphId
account = Sync.accountGraph homeKey
bobChat = Sync.friendGraph homeKey bobKey

-- | Sample home history with named friend Bob and a message.
homeEvents :: [BS.ByteString]
homeEvents = writtenByHome
  [ (account, at 5 10 0, Sync.WantFriend bobKey Nothing (Sync.Since Nothing))
  , (account, at 5 10 0, Sync.FactContent (Sync.FriendSubject bobKey) (Sync.Name "Bob"))
  , (bobChat, at 5 10 1, Sync.Received Nothing "Bob" "hi" Sync.Normal)
  -- Another account device added as a friend by the home.
  , (account, at 5 10 2, Sync.WantFriend tabletKey Nothing (Sync.Since Nothing))
  , (account, at 5 10 2, Sync.Device tabletKey "Tablet") ]

-- | Encode home sync events for the given graphs and timestamps.
writtenByHome :: [(Sync.GraphId, UTCTime, Sync.Content)] -> [BS.ByteString]
writtenByHome = snd . foldl write (Sync.emptyStore, [])
  where
    write (store, written) (g, time, content) =
      let (_, bytes, store') = Sync.create g homeKey (Sync.nearestTime (Linked.toMillis time)) content store
      in (store', written ++ [bytes])

-- | Encode home sync events at @time@.
writtenAt :: UTCTime -> [(Sync.GraphId, Sync.Content)] -> [BS.ByteString]
writtenAt time = writtenByHome . map (\(g, content) -> (g, time, content))

fromHome :: Sync.SessionMessage -> [Event]
fromHome = map (SyncReceived home (at 3 9 0)) . Frame.frames . Sync.encodeMessage

run :: Viewing -> [Event] -> Client -> (Client, [Command])
run viewing events client = foldl (\(c, cs) e -> let (c', cs') = updated viewing e c in (c', cs ++ cs')) (client, []) events

step :: Event -> Client -> (Client, [Command])
step = updated unseen

-- | Update, then answer reads of stale threads and the account from memory.
-- The app reads them from storage.
updated :: Viewing -> Event -> Client -> (Client, [Command])
updated viewing e c = rereading (update viewing e c)
  where
    rereading (c', cs) = case [threadInMemory c' g n | ReadThread g n <- cs] ++ [accountInMemory c' g | ReadAccount g <- cs] of
      [] -> (c', cs)
      answers -> rereading (foldl (\(x, xs) r -> (xs ++) <$> update viewing r x) (c', [x | x <- cs, not (isRead x)]) answers)
    isRead = \case
      ReadThread {} -> True
      ReadAccount {} -> True
      _ -> False

toHome :: [Command] -> [Sync.SessionMessage]
toHome commands = concat [messages packets | SendSync to packets <- commands, to == home]
  where
    messages = go Frame.reassembler
    go _ [] = []
    go r (p : ps) = case Frame.push p r of
      Right (Just bytes, r') | Right (Just m) <- Sync.decodeMessage bytes -> m : go r' ps
      Right (_, r') -> go r' ps
      Left (_, r') -> go r' ps

sent :: [Command] -> [Sync.Content]
sent commands = [Sync.eventContent e | Sync.Events es <- toHome commands, Right e <- map Sync.decodeEvent es]

synced :: Client
synced = fst (run unseen (fromHome Sync.hello ++ fromHome (Sync.Events homeEvents)) linked)

time' :: UTCTime
time' = at 5 11 0

-- | Generate a home-style chat history for Bob with messages and calls. Insert
-- a read marker after message @readAt@ if specified.
chatting :: Int -> Maybe Int -> [BS.ByteString]
chatting n readAt = snd (foldl write (Sync.emptyStore, []) steps)
  where
    steps = [(account, Left (Sync.WantFriend bobKey Nothing (Sync.Since Nothing)))]
      ++ concat [ (bobChat, Left (content i)) : [(account, Right i) | readAt == Just i] | i <- [1 .. n] ]
    content i
      | i `mod` 17 == 0 = Sync.CallStarted "Bob" True False
      | otherwise = Sync.Received Nothing "Bob" (Text.encodeUtf8 (Text.pack (show i))) Sync.Normal
    write (store, acc) (g, what) =
      let time = Sync.nearestTime (Linked.toMillis (addUTCTime (fromIntegral (length acc)) (at 5 10 0)))
          content' = case what of
            Left c -> c
            -- Mark the chat with Bob read up to the newest event.
            Right _ -> case Sync.headsOf bobChat store of
              h : _ | Just e <- Sync.lookupEvent h store -> Sync.ReadUpTo bobChat h (Sync.eventRank e)
              _ -> Sync.Notice "nothing read"
          (i, bytes, store') = Sync.create g homeKey time content' store
          -- Calls end immediately after starting. Alternate calls are missed.
          ended = case content' of
            Sync.CallStarted {} -> let (_, b, s) = Sync.create g homeKey (Sync.nearestTime (Sync.timeMillis time + 1)) (Sync.CallEnded i (if odd (length acc) then Nothing else Just 5000) (Sync.Since False)) store'
                                   in Just (b, s)
            _ -> Nothing
      in maybe (store', acc ++ [bytes]) (\(b, s) -> (s, acc ++ [bytes, b])) ended

-- | Split a list by the given sizes (plus any remainder).
batches :: [Int] -> [a] -> [[a]]
batches [] xs = [xs]
batches (k : ks) xs = let (b, rest) = splitAt k xs in b : if null rest then [] else batches ks rest

-- | Rebuild the chat view from current threads.
refreshed :: Viewing -> Client -> Client
refreshed viewing = fst . update viewing (BlobMissing (BS.replicate 32 0))

-- | Rebuild the chat view with each thread holding the full graph.
refreshedFull :: Viewing -> Client -> Client
refreshedFull viewing client = refreshed viewing client { clientLinked = full <$> clientLinked client }
  where
    full l = let store = fromMaybe Sync.emptyStore (Replica.replicaKept (Linked.linkedReplica l))
             in l { Linked.linkedThreads = Map.fromList [(g, threadIn g store) | g <- Sync.storeGraphs store] }

-- | Answer page reads from memory until none are left. The app reads them from
-- storage.
paging :: Viewing -> (Client, [Command]) -> (Client, [Command])
paging viewing (client, commands) = case asked of
  [] -> (client, commands)
  pages -> let (client', more) = run viewing pages client
           in paging viewing (client', filter (\c -> case c of ReadPage {} -> False; ReadThread {} -> False; ReadAccount {} -> False; _ -> True) commands ++ more)
  where asked = [pageInMemory client g k n | ReadPage g k n <- commands] ++ [threadInMemory client g n | ReadThread g n <- commands]
          ++ [accountInMemory client g | ReadAccount g <- commands]

spec :: Spec
spec = do
  it "pairs with the home by friend request and sends Hello when online" $ do
    [c | c@RequestFriend {} <- snd (step (Started "") linked)] `shouldBe` [RequestFriend homeAddress pairing]
    toHome (snd (step (FriendOnline home True) linked)) `shouldBe` [Sync.hello]

  it "counts sync messages in each direction and stored events" $ do
    let holds = maybe [] Linked.linkedHolds (clientLinked synced)
    mapM_ (\row -> holds `shouldContain` [row])
      [ ("sync in Hello", 1), ("sync out Summary", 1), ("sync in Events", 1), ("sync events", length homeEvents) ]

  it "shows account friends and messages from home events without linked devices" $ do
    let (client, commands) = run unseen (fromHome Sync.hello) linked
    [() | Sync.Summary _ <- toHome commands] `shouldBe` [()]
    [c | c@Befriend {} <- snd (step (Started "") client)] `shouldBe` [Befriend home]
    Map.keys (clientContacts synced) `shouldBe` [bob]
    (\c -> (contactName c, map messageText (contactMessages c), contactUnread c)) <$> Map.lookup bob (clientContacts synced)
      `shouldBe` Just (Just "Bob", ["hi"], 1)

  it "syncs read marks and outgoing messages to other devices" $ do
    let chat = FriendChat bob
        (opened, commands) = update (looking chat) (MarkRead chat) synced
    [rank | Sync.Read marks <- toHome commands, Sync.ReadMark g rank _ <- marks, g == bobChat] `shouldBe` [0]
    [rank | Sync.ReadUpTo g _ rank <- sent commands, g == bobChat] `shouldBe` []
    contactUnread <$> Map.lookup bob (clientContacts opened) `shouldBe` Just 0
    let (written, sending) = run (looking chat) [SetDraft chat "hello", Send chat time'] opened
    [text | Sync.Send _ text Sync.Normal <- sent sending] `shouldBe` ["hello"]
    map messageDelivery . contactMessages <$> Map.lookup bob (clientContacts written) `shouldBe` Just [Delivered, Pending]

  it "marks refused outgoing messages as failed with the refusal reason" $ do
    let chat = FriendChat bob
        (written, _) = run (looking chat) [SetDraft chat "hello", Send chat time'] synced
        messages c = maybe [] contactMessages (Map.lookup bob (clientContacts c))
    i <- maybe (fail "not sent") pure (listToMaybe [i | m <- messages written, messageMine m, let MessageId i = messageId m])
    let reason = "The home isn't in that chat now"
        refused = fst (run (looking chat) (fromHome (Sync.Events (writtenAt (at 5 11 1)
                    [(bobChat, Sync.Refused (Sync.EventId i) reason)]))) written)
    map messageDelivery (messages refused) `shouldBe` [Delivered, Failed reason]

  it "asks the home to create and join chats" $ do
    [c | c@Sync.NewChat {} <- sent (snd (step (Found PrivateGroup " Lab ") synced))]
      `shouldBe` [Sync.NewChat Sync.GroupKind "Lab" Sync.Private]
    let chat = BS.replicate 32 0x33
    [c | c@Sync.JoinChat {} <- sent (snd (step (JoinPublic (GroupId (Text.replicate 32 "33")) "pw") synced))]
      `shouldBe` [Sync.JoinChat (Sync.Bytes32 chat) (Just "pw")]

  it "shows group private messages and sends outgoing ones through the home" $ do
    let lab = Sync.GroupChat (BS.replicate 32 0x33)
        events = writtenAt (at 5 10 3)
          [ (account, Sync.FactContent (Sync.ChatSubject lab) (Sync.Joined True))
          , (account, Sync.FactContent (Sync.ChatSubject lab) (Sync.Name "Lab"))
          , (Sync.chatGraph lab, Sync.ReceivedPrivately bobKey "Bob" "psst" Sync.Normal) ]
        present = Sync.Facts [(Sync.PeerSubject lab bobKey, Sync.Present True), (Sync.PeerSubject lab bobKey, Sync.Name "Bob")] True
        client = fst (run unseen (fromHome (Sync.Events events) ++ fromHome present) synced)
        gid = GroupId (Text.replicate 32 "33")
    map entryWhat . groupEntries <$> Map.lookup gid (clientGroups client)
      `shouldBe` Just [PrivateFrom (Member (Text.replicate 32 "11") "Bob") Tox.MessageNormal "psst"]
    -- Preserve the name for Bob after leaving.
    let gone = fst (run unseen (fromHome (Sync.Events (events ++ [bye]))) synced)
        (_, bye, _) = Sync.create (Sync.chatGraph lab) homeKey (Sync.nearestTime (Linked.toMillis (at 5 10 4)))
          (Sync.SendPrivately bobKey "" "bye" Sync.Normal) (foldl (\st b -> either (const st) snd (Sync.insert b st)) Sync.emptyStore events)
    [m | PrivateTo m _ _ _ <- maybe [] (map entryWhat . groupEntries) (Map.lookup gid (clientGroups gone))]
      `shouldBe` [Member (Text.replicate 32 "11") "Bob"]
    let chat = GroupChat gid
        privately = [MarkRead chat, SetDraft chat "hi Bob", SendPrivately gid (Text.replicate 32 "11") time']
    [c | c@Sync.SendPrivately {} <- sent (snd (run (looking chat) privately client))]
      `shouldBe` [Sync.SendPrivately bobKey "" "hi Bob" Sync.Normal]
    -- Other members get long messages in parts, so we split them as well.
    [BS.length t | Sync.Send _ t _ <- sent (snd (run (looking chat) [SetDraft chat (Text.replicate 2000 "a"), Send chat time'] client))]
      `shouldBe` [1372, 628]

  it "shares a group file through the home and handles refusal" $ do
    let lab = Sync.GroupChat (BS.replicate 32 0x33)
        events = writtenAt (at 5 10 3)
          [ (account, Sync.FactContent (Sync.ChatSubject lab) (Sync.Joined True))
          , (account, Sync.FactContent (Sync.ChatSubject lab) (Sync.Name "Lab")) ]
        client = fst (run unseen (fromHome (Sync.Events events)) synced)
        gid = GroupId (Text.replicate 32 "33")
        chat = GroupChat gid
        files c = [ (entryId e, groupFileName f, attachmentState <$> groupFileData f)
                  | e@(GroupEntry _ (SharedFile Nothing f _) _) <- maybe [] groupEntries (Map.lookup gid (clientGroups c)) ]
        (asked, commands) = run (looking chat) (sharesFile gid time' "/sent/cat.png" "cat.png" 1000) client
    [c | c@ShareFile {} <- commands] `shouldBe` [ShareFile chat "/sent/cat.png" "cat.png" 1000]
    let (shared, toTheHome) = run (looking chat) [FileShared chat time' "cat.png" 1000 (BS.replicate 32 0x77) "/sent/cat.png"] asked
    [name | Sync.File _ _ name 1000 False (Sync.Since (Just _)) <- sent toTheHome] `shouldBe` ["cat.png"]
    [(name, state) | (_, name, state) <- files shared] `shouldBe` [(Just "cat.png", Just Moving)]
    -- A home lacking Tox.Share rejects the file.
    file <- maybe (fail "no file") pure (listToMaybe [i | (MessageId i, _, _) <- files shared])
    let reason = "This home can't send files to groups yet"
        refused = fst (run (looking chat) (fromHome (Sync.Events (writtenAt (at 5 11 1)
                    [(Sync.chatGraph lab, Sync.Refused (Sync.EventId file) reason)]))) shared)
    [state | (_, _, state) <- files refused] `shouldBe` [Just Cancelled]
    [t | GroupEntry _ (Noted t) _ <- maybe [] groupEntries (Map.lookup gid (clientGroups refused))] `shouldBe` [reason]

  it "shows group joins, leaves, and role changes" $ do
    let lab = Sync.GroupChat (BS.replicate 32 0x33)
        events = writtenAt (at 5 10 3)
          [ (account, Sync.FactContent (Sync.ChatSubject lab) (Sync.Joined True))
          , (account, Sync.FactContent (Sync.ChatSubject lab) (Sync.SelfKey ours))
          , (Sync.chatGraph lab, Sync.PeerJoined bobKey "Bob")
          , (Sync.chatGraph lab, Sync.Moderated Nothing "" (Just bobKey) "Bob" (Just Sync.Moderator))
          , (Sync.chatGraph lab, Sync.TopicSet (Just ours) "Alma" "Types")
          , (Sync.chatGraph lab, Sync.PeerLeft bobKey "Bob") ]
        ours = Sync.PublicKey (BS.replicate 32 0x44)
        client = fst (run unseen (fromHome (Sync.Events events)) synced)
        member = Member (Text.replicate 32 "11") "Bob"
    map entryWhat . groupEntries <$> Map.lookup (GroupId (Text.replicate 32 "33")) (clientGroups client)
      `shouldBe` Just [ Arrived member, Moderated (Just (Member "" "")) (Just member) Tox.ModModerator
                      , TopicSet Nothing "Types", Departed member ]

  it "asks the home to moderate and change group settings" $ do
    let lab = Sync.GroupChat (BS.replicate 32 0x33)
        events = writtenAt (at 5 10 3)
          [ (account, Sync.FactContent (Sync.ChatSubject lab) v)
          | v <- [ Sync.Joined True, Sync.Name "Lab", Sync.PrivacyValue Sync.Public, Sync.PeerLimit 100
                 , Sync.VoiceStateValue Sync.VoiceEveryone, Sync.RoleValue Sync.Founder ] ]
        present = Sync.Facts [(Sync.PeerSubject lab bobKey, Sync.Present True)] True
        client = fst (run unseen (fromHome (Sync.Events events) ++ fromHome present) synced)
        gid = GroupId (Text.replicate 32 "33")
        wishes event = [(s', v) | Sync.Wish s' v <- sent (snd (step event client))]
    wishes (Moderate gid (Text.replicate 32 "11") Kick) `shouldBe` [(Sync.PeerSubject lab bobKey, Sync.Present False)]
    let private = maybe [] (\settings -> wishes (ChangeSettings gid settings { Tox.groupPrivate = True }))
          (groupSettings =<< Map.lookup gid (clientGroups client))
    private `shouldBe` [(Sync.ChatSubject lab, Sync.PrivacyValue Sync.Private)]
    -- Show only joined chats. Deleting a chat leaves the conversation.
    wishes (DeleteGroup gid) `shouldBe` [(Sync.ChatSubject lab, Sync.Joined False)]

  it "allows topic edits only for permitted roles and lock states" $ do
    let lab = Sync.GroupChat (BS.replicate 32 0x33)
        gid = GroupId (Text.replicate 32 "33")
        may role locked =
          let events = writtenAt (at 5 10 3)
                [ (account, Sync.FactContent (Sync.ChatSubject lab) v)
                | v <- [Sync.Joined True, Sync.Name "Lab", Sync.TopicLock locked, Sync.RoleValue role] ]
          in groupMayTopic <$> Map.lookup gid (clientGroups (fst (run unseen (fromHome (Sync.Events events)) synced)))
    map (uncurry may) [(Sync.User, False), (Sync.Observer, False), (Sync.User, True), (Sync.Moderator, True)]
      `shouldBe` map Just [True, False, False, True]

  it "fetches avatars, serves requested blobs, and publishes our avatar" $ do
    let png = "a picture"
        blob = SHA256.hash png
        (_, bytes, _) = Sync.create account homeKey (Sync.nearestTime (Linked.toMillis (at 5 10 3)))
          (Sync.FactContent (Sync.FriendSubject bobKey) (Sync.Avatar (Just (Sync.BlobId blob)))) Sync.emptyStore
        (fetched, commands) = run unseen (fromHome (Sync.Events [bytes])) synced
    [b | FetchBlob _ b _ _ <- commands] `shouldBe` [blob]
    -- Only once per session.
    [b | FetchBlob _ b _ _ <- snd (step (Tick time') fetched)] `shouldBe` []
    let shown = fst (step (BlobArrived blob "/blobs/b" (Just png)) fetched)
    (contactAvatar =<< Map.lookup bob (clientContacts shown)) `shouldBe` Just blob
    Map.lookup blob (clientAvatars shown) `shouldBe` Just png
    [b | ServeBlob _ b _ <- snd (run unseen (fromHome (Sync.WantBlob (Sync.BlobId blob))) shown)] `shouldBe` [blob]
    let (_, picked) = step (SetAvatar "ours") shown
    [p' | StoreBlob p' <- picked] `shouldBe` ["ours"]
    [v | Sync.Wish Sync.AccountSubject v <- sent picked] `shouldBe` [Sync.Avatar (Just (Sync.BlobId (SHA256.hash "ours")))]

  it "fetches small incoming files automatically and larger ones on request" $ do
    let small = Sync.BlobId (BS.replicate 32 0x44)
        big = Sync.BlobId (BS.replicate 32 0x55)
        create = Sync.create bobChat homeKey (Sync.nearestTime (Linked.toMillis (at 5 10 3)))
        (note, b1, s1) = create (Sync.File "Bob" Nothing "note.txt" 10 True (Sync.Since Nothing)) Sync.emptyStore
        (_, b2, s2) = create (Sync.FileEnded note True (Sync.Since (Just small))) s1
        (film, b3, s3) = create (Sync.File "Bob" Nothing "film.mkv" (10 ^ (12 :: Int)) True (Sync.Since Nothing)) s2
        (_, b4, s4) = create (Sync.FileEnded film True (Sync.Since (Just big))) s3
        (_, b5, _) = create (Sync.File "Bob" Nothing "offer.zip" (10 ^ (7 :: Int)) True (Sync.Since Nothing)) s4
        events = [b1, b2, b3, b4, b5]
        (client, commands) = run unseen (fromHome (Sync.Events events)) synced
        files c = [ (messageText msg, attachmentState a) | Just contact <- [Map.lookup bob (clientContacts c)]
                                                         , msg <- contactMessages contact, Just a <- [messageFile msg] ]
        Sync.BlobId smallBytes = small
        Sync.BlobId bigBytes = big
    [(b, n) | FetchBlob _ b _ n <- commands] `shouldBe` [(smallBytes, Just "note.txt")]
    -- Include files in unread counts to match notifications.
    contactUnread <$> Map.lookup bob (clientContacts client) `shouldBe` Just 4
    -- Cancel if the home lacks the blob or sends mismatched data.
    files (fst (run unseen (fromHome (Sync.NoBlob small)) client)) `shouldSatisfy` elem ("note.txt", Cancelled)
    files (fst (step (BlobMissing smallBytes) client)) `shouldSatisfy` elem ("note.txt", Cancelled)
    let arrived = fst (step (BlobArrived smallBytes "/received/note.txt" Nothing) client)
    files arrived `shouldBe` [("note.txt", Complete), ("film.mkv", Waiting), ("offer.zip", Waiting)]
    [(b, n) | FetchBlob _ b _ n <- snd (step (Download bob (messageAt bob 2 arrived)) arrived)] `shouldBe` [(bigBytes, Just "film.mkv")]
    [c | c@Sync.FileAnswered {} <- sent (snd (step (Download bob (messageAt bob 3 arrived)) arrived))] `shouldSatisfy` ((== 1) . length)

  it "auto-accepts incoming files up to the size limit" $ do
    let create = Sync.create bobChat homeKey (Sync.nearestTime (Linked.toMillis (at 5 10 3)))
        (cat, b1, s1) = create (Sync.File "Bob" Nothing "cat.jpg" 1400000 True (Sync.Since Nothing)) Sync.emptyStore
        (_, b2, _) = create (Sync.File "Bob" Nothing "film.mkv" 5000000 True (Sync.Since Nothing)) s1
        (client, commands) = run unseen (fromHome (Sync.Events [b1, b2])) synced
        answers cs = [c | c@Sync.FileAnswered {} <- sent cs]
    answers commands `shouldBe` [Sync.FileAnswered cat True]
    -- Don't accept twice; the next update already sees the answer.
    answers (snd (run unseen (fromHome (Sync.Events [])) client)) `shouldBe` []

  it "counts missed calls as unread and ignores answered calls" $ do
    let create = Sync.create bobChat homeKey (Sync.nearestTime (Linked.toMillis (at 5 10 3)))
        (missed, b1, s1) = create (Sync.CallStarted "Bob" True False) Sync.emptyStore
        (_, b2, s2) = create (Sync.CallEnded missed Nothing (Sync.Since False)) s1
        (answered, b3, s3) = create (Sync.CallStarted "Bob" True False) s2
        (_, b4, _) = create (Sync.CallEnded answered (Just 5000) (Sync.Since False)) s3
        client = fst (run unseen (fromHome (Sync.Events [b1, b2, b3, b4])) synced)
    contactUnread <$> Map.lookup bob (clientContacts client) `shouldBe` Just 2

  it "sets the device nickname for the home using the custom name if given" $ do
    let named commands = [profileNickname p | SetProfile p <- commands]
        (renamed, said) = step (NameDevice " Kitchen tablet ") linked
    named (snd (step (Started "") linked)) `shouldBe` ["Lab phone"]
    named said `shouldBe` ["Kitchen tablet"]
    named (snd (step (Started "") renamed)) `shouldBe` ["Kitchen tablet"]
    named (snd (step (NameDevice "") renamed)) `shouldBe` ["Lab phone"]

  it "sends the device description to the home once caught up" $ do
    let me = Sync.Description "App" "Lab phone" "Android 14" [Sync.HeldAccount (Sync.PublicKey (BS.replicate 32 0x55)) "Work" True]
        (described, _) = step (Describe me) linked
        told messages = [ Sync.Description app host os accounts
                        | Sync.DeviceInfo _ app host os accounts <- sent (snd (run unseen messages described)) ]
    told [] `shouldBe` []
    -- The home starts a session with Hello and Summary.
    told (fromHome (Sync.Hello Sync.protocolVersion Sync.accountSync) ++ fromHome (Sync.Summary [])) `shouldBe` [me]

  it "greets the home again after the system stopped the app" $ do
    let hearing = run unseen (fromHome Sync.hello ++ fromHome (Sync.Summary []))
        caught = fst (hearing linked)
        (returned, commands) = step Returned caught
        upToDate = fmap (Replica.caughtUp . Linked.linkedReplica) . clientLinked
    map upToDate [caught, returned, fst (hearing returned)] `shouldBe` [Just True, Just False, Just True]
    toHome commands `shouldBe` [Sync.hello]

  it "pages back through chat history from the home until the start" $ do
    let said = writtenByHome $ (account, at 5 10 0, Sync.WantFriend bobKey Nothing (Sync.Since Nothing))
          : [(bobChat, at 5 10 0, Sync.Received Nothing "Bob" (Text.encodeUtf8 n) Sync.Normal) | n <- numbers]
        numbers = map (Text.pack . show) [1 .. 120 :: Int]
        homeStore = foldl (\store bytes -> either (const store) snd (Sync.insert bytes store)) Sync.emptyStore said
        open = looking (FriendChat bob)
        answered (client, commands) = fst (run open (concatMap fromHome (concatMap (Session.answer homeStore) (toHome commands))) client)
        -- Deliver the account, the newest message, and the requested latest
        -- page.
        latest = answered (run open (fromHome Sync.hello ++ fromHome (Sync.Events (take 1 said ++ drop 120 said))) linked)
        scroll client =
          let (client', commands) = update open (WantEarlier (FriendChat bob)) client
          in (toHome commands, answered (client', commands))
        (asked1, page1) = scroll latest
        (_, page2) = scroll page1
        (asked3, _) = scroll page2
        shown c = maybe ([], False) (\c' -> (map messageText (contactMessages c'), contactEarlier c')) (Map.lookup bob (clientContacts c))
    [g | Sync.History g _ _ <- asked1] `shouldBe` [bobChat]
    map shown [latest, page1, page2] `shouldBe` [(drop 69 numbers, True), (drop 19 numbers, True), (numbers, False)]
    asked3 `shouldBe` []

  it "keeps paging back from the home through a long chat" $ do
    let said = writtenByHome $ (account, at 5 10 0, Sync.WantFriend bobKey Nothing (Sync.Since Nothing))
          : [(bobChat, at 5 10 0, Sync.Received Nothing "Bob" (Text.encodeUtf8 n) Sync.Normal) | n <- numbers]
        numbers = map (Text.pack . show) [1 .. 500 :: Int]
        homeStore = foldl (\store bytes -> either (const store) snd (Sync.insert bytes store)) Sync.emptyStore said
        open = looking (FriendChat bob)
        answered (client, commands) = fst (paging open (run open (concatMap fromHome (concatMap (Session.answer homeStore) (toHome commands))) client))
        latest = answered (run open (fromHome Sync.hello ++ fromHome (Sync.Events (take 1 said ++ drop 500 said))) linked)
        scroll client = answered (paging open (update open (WantEarlier (FriendChat bob)) client))
        shown c = maybe 0 (length . contactMessages) (Map.lookup bob (clientContacts c))
        -- Trigger a second scroll before the home finishes the first request.
        (scrolled, asked) = paging open (update open (WantEarlier (FriendChat bob)) latest)
        answers = map (concatMap fromHome . Session.answer homeStore) (toHome asked)
        (hurried, early) = paging open (update open (WantEarlier (FriendChat bob)) (fst (run open (concat (take 1 answers)) scrolled)))
        (ended, late) = paging open (run open (concat (drop 1 answers)) hurried)
    map shown (take 11 (iterate scroll latest)) `shouldBe` [51, 101 .. 451] ++ [500, 500]
    (length answers, toHome early, [limit | Sync.History _ _ limit <- toHome late]) `shouldBe` (2, [], [50])
    shown (answered (ended, late)) `shouldBe` 151

  it "trims closed chats to the newest page and pages back locally" $ do
    let said = writtenByHome $ (account, at 5 10 0, Sync.WantFriend bobKey Nothing (Sync.Since Nothing))
          : [(bobChat, at 5 10 0, Sync.Received Nothing "Bob" (Text.encodeUtf8 n) Sync.Normal) | n <- numbers]
        numbers = map (Text.pack . show) [1 .. 150 :: Int]
        open = looking (FriendChat bob)
        closed = fst (run unseen (fromHome Sync.hello ++ fromHome (Sync.Events said)) linked)
        (earlier, commands) = update open (WantEarlier (FriendChat bob)) closed
        shown c = maybe ([], False) (\c' -> (map messageText (contactMessages c'), contactEarlier c')) (Map.lookup bob (clientContacts c))
    shown closed `shouldBe` (drop 50 numbers, True)
    shown earlier `shouldBe` (numbers, False)
    [g | Sync.History g _ _ <- toHome commands] `shouldBe` []

  it "matches full-thread views while keeping closed thread windows bounded" $
    withMaxSuccess 50 $ \(Small n0) (Small r) sizes opened backwards ->
      let n = n0 `mod` 500
          readAt = if r `mod` 4 == 0 then Nothing else Just (r `mod` (n + 1))
          viewing = if opened then looking (FriendChat bob) else unseen
          (friend, said) = splitAt 1 (chatting n readAt)
          client = foldl (\c b -> fst (run viewing (fromHome (Sync.Events b)) c)) (fst (run viewing (fromHome Sync.hello) linked))
            -- After a long time offline, we get the newest events first.
            (friend : (if backwards then reverse else id) (batches (map ((`mod` 40) . getPositive) sizes) said))
          shown c = (\x -> (map messageText (contactMessages x), contactUnread x, contactEarlier x)) <$> Map.lookup bob (clientContacts c)
          store = fromMaybe Sync.emptyStore (Replica.replicaKept . Linked.linkedReplica =<< clientLinked client)
          window = maybe 0 (maybe 0 (Map.size . threadOrder) . Map.lookup bobChat . Linked.linkedThreads) (clientLinked client)
      in shown (refreshed viewing client) === shown (refreshedFull viewing client)
         .&&. counterexample (show (window, length (Sync.byRank bobChat store), Map.lookup bobChat (Sync.accountRead (Sync.accountOf account store))))
                (opened || window <= 3 * 100)

  it "limits an open chat to 5 pages unless the user reads older messages" $ do
    let (older, newer) = splitAt 50 (chatting 300 Nothing)
        open = (looking (FriendChat bob)) { viewingPage = 20 }
        client = fst (run open (fromHome Sync.hello ++ fromHome (Sync.Events older)) linked)
        busy viewing = maybe 0 (length . contactMessages) . Map.lookup bob . clientContacts $
          foldl (\c batch -> fst (run viewing (fromHome (Sync.Events batch)) c)) client (batches (replicate 30 10) newer)
    busy open `shouldSatisfy` (<= 100)
    busy open { viewingShown = False, viewingEnd = False } `shouldSatisfy` (<= 100)
    busy open { viewingEnd = False } `shouldSatisfy` (> 200)

  it "pages back through a chat from local storage and stops at its start" $ do
    let said = chatting 400 Nothing
        open = looking (FriendChat bob)
        closed = fst (run unseen (fromHome Sync.hello ++ fromHome (Sync.Events said)) linked)
        scroll c = paging open (update open (WantEarlier (FriendChat bob)) c)
        pages = take 6 (iterate (fst . scroll) (refreshed open closed))
        shown c = maybe (0, False) (\c' -> (length (contactMessages c'), contactEarlier c')) (Map.lookup bob (clientContacts c))
        everything = length (contactMessages (maybe (error "no Bob") id (Map.lookup bob (clientContacts (refreshedFull open (pages !! 5))))))
    map shown pages `shouldBe` [(100, True), (200, True), (300, True), (everything, False), (everything, False), (everything, False)]
    everything `shouldBe` 400
    [() | SendSync _ _ <- snd (scroll (pages !! 5))] `shouldBe` []

  it "asks the home to set the account status to away" $
    [v | Sync.Wish Sync.AccountSubject v <- sent (snd (step (SetAway Tox.Away) synced))]
      `shouldBe` [Sync.Status Sync.Away]

  it "syncs the outgoing picture format setting for a friend" $ do
    let (client, commands) = step (SendPictures bob (Just "qoi")) synced
    [c | c@Sync.SettingContent {} <- sent commands]
      `shouldBe` [Sync.SettingContent (Sync.ConversationScope bobChat) (Sync.kept (Sync.PictureFormat (Sync.Pictures Sync.Qoi)))]
    contactPictures <$> Map.lookup bob (clientContacts client) `shouldBe` Just (Just "qoi")
    [c | c@Sync.ClearSetting {} <- sent (snd (step (SendPictures bob Nothing) client))]
      `shouldBe` [Sync.ClearSetting (Sync.ConversationScope bobChat) 1]

  it "syncs the outgoing picture format setting for a group" $ do
    let lab = Sync.GroupChat (BS.replicate 32 0x33)
        events = writtenAt (at 5 10 3) [(account, Sync.FactContent (Sync.ChatSubject lab) v) | v <- [Sync.Joined True, Sync.Name "Lab"]]
        client = fst (run unseen (fromHome (Sync.Events events)) synced)
        gid = GroupId (Text.replicate 32 "33")
        (sending, commands) = step (SendGroupPictures gid (Just "qoi")) client
    [c | c@Sync.SettingContent {} <- sent commands]
      `shouldBe` [Sync.SettingContent (Sync.ConversationScope (Sync.chatGraph lab)) (Sync.kept (Sync.PictureFormat (Sync.Pictures Sync.Qoi)))]
    groupPictures <$> Map.lookup gid (clientGroups sending) `shouldBe` Just (Just "qoi")

  it "stores outgoing files as blobs and asks the home to send them" $ do
    let chat = FriendChat bob
        staged = run (looking chat) [MarkRead chat, Stage (FriendChat bob) (StagedFile "/sent/a.png" "a.png" 10 "id"), SetDraft chat "look"] synced
        (sending, commands) = run (looking chat) [Send chat time'] (fst staged)
    [c | c@ShareFile {} <- commands] `shouldBe` [ShareFile (FriendChat bob) "/sent/a.png" "a.png" 10]
    [t | Sync.Send _ t _ <- sent commands] `shouldBe` ["look"]
    let blob = BS.replicate 32 0x66
        (shared, more) = step (FileShared (FriendChat bob) time' "a.png" 10 blob "/sent/a.png") sending
    [c | c@Sync.File {} <- sent more] `shouldBe` [Sync.File "" Nothing "a.png" 10 False (Sync.Since (Just (Sync.BlobId blob)))]
    [ (messageText m, attachmentPath a) | Just c <- [Map.lookup bob (clientContacts shared)]
                                        , m <- contactMessages c, Just a <- [messageFile m] ]
      `shouldBe` [("a.png", "/sent/a.png")]

  it "deletes our copy of a file that the user removes before sending" $ do
    let item = StagedFile "/sent/note.txt" "note.txt" 10 "id"
        (client, commands) = run unseen [Stage (FriendChat bob) item, Unstage (FriendChat bob) 0] synced
    Map.lookup (FriendChat bob) (clientStaged client) `shouldBe` Nothing
    commands `shouldContain` [ForgetFile "/sent/note.txt"]

  it "asks the home to cancel a file" $ do
    let (shared, _) = step (FileShared (FriendChat bob) time' "a.png" 10 (BS.replicate 32 0x44) "/sent/a.png") synced
        file = last (maybe [] contactMessages (Map.lookup bob (clientContacts shared)))
        MessageId i = messageId file
        (cancelled, commands) = step (Cancel bob (messageId file)) shared
        states c = [attachmentState a | m <- maybe [] contactMessages (Map.lookup bob (clientContacts c)), Just a <- [messageFile m]]
    sent commands `shouldBe` [Sync.FileAnswered (Sync.EventId i) False]
    map states [shared, cancelled] `shouldBe` [[Moving], [Cancelled]]

  it "asks the home to send forwarded messages and files" $ do
    let carolKey = Sync.PublicKey (BS.replicate 32 0x33)
        carol = contactIdOf carolKey
        blob = BS.replicate 32 0x44
        create = Sync.create bobChat homeKey (Sync.nearestTime (Linked.toMillis (at 5 10 3)))
        (note, b1, s1) = create (Sync.File "Bob" Nothing "note.txt" 10 True (Sync.Since Nothing)) Sync.emptyStore
        (_, b2, s2) = create (Sync.FileEnded note True (Sync.Since (Just (Sync.BlobId blob)))) s1
        -- We don't fetch files of this size automatically.
        (film, b3, s3) = create (Sync.File "" Nothing "film.mkv" (10 ^ (12 :: Int)) False (Sync.Since Nothing)) s2
        (_, b4, s4) = create (Sync.FileEnded film True (Sync.Since (Just (Sync.BlobId (BS.replicate 32 0x55))))) s3
        (_, b5, _) = create (Sync.Received Nothing "Bob" "look" Sync.Normal) s4
        events = writtenAt (at 5 10 3) [(account, Sync.WantFriend carolKey Nothing (Sync.Since Nothing))] ++ [b1, b2, b3, b4, b5]
        client = fst (run unseen (fromHome (Sync.Events events) ++ [BlobArrived blob "/received/note.txt" Nothing]) synced)
        messages cid c = maybe [] contactMessages (Map.lookup cid (clientContacts c))
        (forwarded, commands) = run (looking (FriendChat carol))
          [Forward (forwarding client (FriendChat bob) (map messageId (messages bob client))) carol time'] client
    map messageText (messages bob client) `shouldBe` ["hi", "note.txt", "film.mkv", "look"]
    [t | Sync.Send _ t _ <- sent commands] `shouldBe` ["hi", "look"]
    [c | c@ShareFile {} <- commands] `shouldBe` [ShareFile (FriendChat carol) "/received/note.txt" "note.txt" 10]
    map messageText (messages carol (refreshed unseen forwarded)) `shouldBe` ["hi", "look"]

  it "rings with the home and answers incoming calls through it" $ do
    let ringing = fst (run unseen (fromHome (Sync.Facts [(Sync.FriendSubject bobKey, Sync.CallValue (Sync.Ringing False))] False)) synced)
    (callContact <$> clientCall ringing, callPhase <$> clientCall ringing) `shouldBe` (Just bob, Just Ringing)
    -- Never time out ringing locally; wait for the home.
    callPhase <$> clientCall (fst (step (Tick (at 6 0 0)) ringing)) `shouldBe` Just Ringing
    let (answering, asked) = step (AnswerCall time' False) ringing
    toHome asked `shouldBe` [Sync.Call bobKey (Sync.Connect False)]
    callPhase <$> clientCall answering `shouldBe` Just Calling
    -- Answer the home because it relays the call from Bob.
    let (talking, answered) = step (CallInvited home time' False) answering
    answered `shouldBe` [AnswerFriend home False]
    (callPhase <$> clientCall talking, callTarget <$> clientCall talking) `shouldBe` (Just (Talking time'), Just home)
    let ended = snd (step (HangUp time') talking)
    [c | c@(HangUpCall _) <- ended] `shouldBe` [HangUpCall home]
    toHome ended `shouldBe` [Sync.Call bobKey Sync.HangUp]
    -- It stops ringing when answered elsewhere.
    clientCall (fst (run unseen (fromHome (Sync.Facts [(Sync.FriendSubject bobKey, Sync.CallValue Sync.Answered)] False)) ringing))
      `shouldBe` Nothing

  it "is offline without the home, and nobody rings or seems online" $ do
    let live = [ (Sync.AccountSubject, Sync.ConnectionValue Sync.Tcp), (Sync.FriendSubject bobKey, Sync.ConnectionValue Sync.Udp)
               , (Sync.FriendSubject bobKey, Sync.CallValue (Sync.Ringing False)) ]
        here = fst (run unseen (Connected ViaUdp : fromHome (Sync.Facts live True)) synced)
        seen events = let c = fst (run unseen events here)
                      in (clientConnection c, contactOnline <$> Map.lookup bob (clientContacts c), callContact <$> clientCall c)
    -- After the app was in the background, we first keep what we know.
    map seen [[], [Returned], [Returned, FriendOnline home False]]
      `shouldBe` [(ViaTcp, Just True, Just bob), (ViaTcp, Just True, Just bob), (Offline, Just False, Nothing)]

  it "knows the name of its home" $ do
    let named contents = Linked.homeName <$> clientLinked (fst (run unseen (fromHome (Sync.Events (writtenAt time' [(account, c) | c <- contents]))) synced))
    named [] `shouldBe` Just ""
    named [Sync.Device homeKey "Laptop"] `shouldBe` Just "Laptop"
    named [Sync.Device homeKey "Laptop", Sync.DeviceInfo homeKey "toxxi" "nas" "Linux" []] `shouldBe` Just "toxxi on nas"

  describe "view conformance cases" $ forM_ ["view.json", "view_random.json"] $ \name -> do
    cases <- runIO (readCases name)
    case cases of
      Left e -> it "loads the case file" (expectationFailure e)
      Right file -> forM_ (array (file ! "views")) $ \c ->
        it (Text.unpack (str (c ! "name"))) $ conformanceView file c `shouldBe` (c ! "view")

  describe "device conformance cases" $ do
    cases <- runIO (readCases "device.json")
    case cases of
      Left e -> it "loads the case file" (expectationFailure e)
      Right file -> forM_ (array (file ! "devices")) $ \c ->
        it (Text.unpack (str (c ! "name"))) $ conformanceAccepts file c `shouldBe` map str (array (c ! "accepts"))

-- | Create a client linking to the account in the case file as @us@.
linkingTo :: Aeson.Value -> Sync.PublicKey -> Client
linkingTo file us = initialClient
  { clientLinked = Just (Linked.newLinked (homeHex <> "000000000000") (Just pairing) (at 5 9 0) us Sync.emptyStore) }
  where ContactId homeHex = contactIdOf (Sync.PublicKey (Conformance.bytes (file ! "keys" ! "me")))

-- | Return the labels of files that a linked client auto-accepts in a case.
conformanceAccepts :: Aeson.Value -> Aeson.Value -> [Text.Text]
conformanceAccepts file c = [str (e ! "label") | e <- array (c ! "events"), Sync.eventIdOf (Conformance.bytes (e ! "bytes")) `elem` accepted]
  where
    us = Sync.PublicKey (Conformance.bytes (file ! "keys" ! "device"))
    homeContact = contactIdOf (Sync.PublicKey (Conformance.bytes (file ! "keys" ! "me")))
    size = case file ! "auto_accept" of
      Aeson.Number n -> round n
      _              -> 0
    linkedTo = (linkingTo file us) { clientAccount = (clientAccount initialClient) { settingAutoAccept = size } }
    fromTheHome = map (SyncReceived homeContact (at 3 9 0)) . Frame.frames . Sync.encodeMessage
    events = map (Conformance.bytes . (! "bytes")) (array (c ! "events"))
    commands = snd (run unseen (fromTheHome Sync.hello ++ fromTheHome (Sync.Events events)) linkedTo)
    accepted = [i | Sync.FileAnswered i True <- sent [SendSync home packets | SendSync to packets <- commands, to == homeContact]]

-- | Build the chat view for a conformance case on a linked client.
conformanceView :: Aeson.Value -> Aeson.Value -> Aeson.Value
conformanceView file c = Aeson.toJSON entries
  where
    me = Sync.PublicKey (Conformance.bytes (file ! "keys" ! "me"))
    linkedTo = linkingTo file device
    friend = c ! "chat" ! "friend"
    group = c ! "chat" ! "group"
    -- This event creates the chat in the client.
    has = case friend of
      Aeson.String _ -> Sync.WantFriend (Sync.PublicKey (Conformance.bytes friend)) Nothing (Sync.Since Nothing)
      _ -> Sync.FactContent (Sync.ChatSubject (Sync.GroupChat (Conformance.bytes group))) (Sync.Joined True)
    (_, hasBytes, _) = Sync.create (Sync.accountGraph me) me (Sync.nearestTime (Linked.toMillis (at 5 10 0))) has Sync.emptyStore
    events = map (Conformance.bytes . (! "bytes")) (array (c ! "events"))
    fromTheHome = map (SyncReceived (contactIdOf me) (at 3 9 0)) . Frame.frames . Sync.encodeMessage
    -- Load blobs that the device already holds.
    held = [BlobArrived (Conformance.bytes b) ("/blobs/" <> Text.unpack (str b)) Nothing | b <- array (c ! "held")]
    client = fst (run unseen (fromTheHome Sync.hello ++ fromTheHome (Sync.Events (hasBytes : events)) ++ held) linkedTo)
    -- Index rejection reasons by event ID.
    refusals = Map.fromList [ (i, why) | Right e <- map Sync.decodeEvent events, Sync.Refused (Sync.EventId i) why <- [Sync.eventContent e] ]
    entry :: Text.Text -> Text.Text -> Bool -> Text.Text -> Maybe Text.Text -> Aeson.Value
    entry kind text mine state reason = Aeson.object $
      ["kind" .= kind, "text" .= text, "mine" .= mine, "state" .= state] ++ ["reason" .= r | Just r <- [reason]]
    delivered mine = \case
      Pending    -> ("pending", Nothing)
      Sent       -> ("sent", Nothing)
      Delivered  -> (if mine then "delivered" else "received", Nothing)
      Failed why -> ("failed", Just why)
    -- Report file transfer progress and any refusal reason.
    sentFile mine d = \case
      Cancelled -> ("failed", case d of
                     Failed why -> Just why
                     _          -> Nothing)
      Complete  -> (if mine then "delivered" else "received", Nothing)
      _         -> (if mine then "pending" else "received", Nothing)
    entries = case friend of
      Aeson.String _ ->
        [ case messageFile m of
            Just f -> uncurry (entry "file" (messageText m) (messageMine m)) (sentFile (messageMine m) (messageDelivery m) (attachmentState f))
            Nothing -> uncurry (entry "text" (messageText m) (messageMine m)) (delivered (messageMine m) (messageDelivery m))
        | m <- maybe [] contactMessages (Map.lookup (contactIdOf (Sync.PublicKey (Conformance.bytes friend))) (clientContacts client)) ]
      _ ->
        let gid = GroupId (Text.toUpper (str group))
            shown = maybe [] groupEntries (Map.lookup gid (clientGroups client))
            noted = [t | GroupEntry _ (Noted t) _ <- shown]
            -- Only include a refusal reason if it appears as a chat notice.
            why (MessageId i) = mfilter (`elem` noted) (Map.lookup i refusals)
        in concatMap (\e -> case entryWhat e of
             Said Nothing _ body d _ -> [uncurry (entry "text" body True) (case delivered True d of
                                          ("delivered", r) -> ("sent", r)
                                          other            -> other)]
             Said (Just _) _ body _ _ -> [entry "text" body False "received" Nothing]
             SharedFile Nothing f _ ->
               let name = fromMaybe "" (groupFileLabel f)
               in [case attachmentState <$> groupFileData f of
                    Just Cancelled -> entry "file" name True "failed" (why (entryId e))
                    Just Complete -> entry "file" name True "sent" Nothing
                    _ -> entry "file" name True "pending" Nothing]
             _ -> []) shown
