{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StrictData        #-}
-- | Wake linked devices with Web Push (RFC 8030). The device then syncs with the
-- home. A push only contains messages if the device wants previews.
module HTox.Wake
  ( Pusher
  , newPusher
  , useHttp
  , wake
  ) where

import           Control.Monad    (when)
import           Data.Int         (Int64)
import           Data.IORef       (IORef, atomicModifyIORef', newIORef,
                                   readIORef, writeIORef)
import           Data.Maybe       (listToMaybe)
import           Data.Set         (Set)
import qualified Data.Set         as Set
import           Data.Text        (Text)
import qualified Data.Text        as Text
import qualified Data.Text.Read   as Text
import           Hatter.Http      (HttpError (..), HttpMethod (..),
                                   HttpRequest (..), HttpResponse (..),
                                   HttpState, performRequest)
import           Tox.Sync.Account (Endpoint (..))
import           Tox.Sync.Id      (PublicKey)
import           Tox.Sync.Preview (Preview)
import           Tox.Sync.Wake    (Outcome (..), Push (..))

import           HTox.WebPush     (encrypt)

data Pusher = Pusher
  { pusherHttp    :: IORef (Maybe HttpState)
  , pusherFailing :: IORef (Set PublicKey)
    -- ^ Devices that we couldn't wake last time. We log a failure only once.
  , pusherLog     :: Text -> IO ()
  }

newPusher :: (Text -> IO ()) -> IO Pusher
newPusher logLine = Pusher <$> newIORef Nothing <*> newIORef Set.empty <*> pure logLine

-- | Send pushes with Hatter's HTTP. The app gets it when it first draws.
useHttp :: Pusher -> HttpState -> IO ()
useHttp p = writeIORef (pusherHttp p) . Just

-- | Send a push to an endpoint and report the answer.
wake :: Pusher -> Endpoint -> Push -> Maybe Preview -> (Outcome -> IO ()) -> IO ()
wake p e push preview report = readIORef (pusherHttp p) >>= \case
  Nothing -> failed Nothing "the app has no HTTP yet"
  Just http -> encrypt e preview >>= \case
    Nothing -> failed Nothing "its key can't be used"
    Just body -> performRequest http (HttpRequest HttpPost (endpointUrl e) headers body) $ \case
      Right r | hrStatusCode r >= 200 && hrStatusCode r < 300 -> answered Accepted
              | hrStatusCode r `elem` [404, 410] -> answered Gone
              | otherwise -> failed (retryAfter r) ("the push service answered " <> Text.pack (show (hrStatusCode r)))
      Left (HttpNetworkError why) -> failed Nothing why
      Left HttpTimeout -> failed Nothing "the push service didn't answer"
  where
    device = pushDevice push
    headers =
      [ ("Content-Encoding", "aes128gcm")
      , ("Content-Type", "application/octet-stream")
        -- Keep it for a device that's away for up to a day.
      , ("TTL", "86400")
      , ("Urgency", "high")
      ]
    answered outcome = atomicModifyIORef' (pusherFailing p) (\s -> (Set.delete device s, ())) >> report outcome
    failed wait why = do
      new <- atomicModifyIORef' (pusherFailing p) (\s -> (Set.insert device s, Set.notMember device s))
      when new $ pusherLog p ("Can't wake a device through " <> endpointUrl e <> ": " <> why)
      report (Failed wait)

-- | Get the milliseconds that the push service wants us to wait. We ignore
-- dates.
retryAfter :: HttpResponse -> Maybe Int64
retryAfter r = listToMaybe
  [ 1000 * fromInteger (min day seconds)
  | (name, value) <- hrRespHeaders r, Text.toLower name == "retry-after"
  , Right (seconds, "") <- [Text.decimal (Text.strip value)] ]
  where day = 24 * 60 * 60
