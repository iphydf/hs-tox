{-# LANGUAGE StrictData #-}
-- | Time that passes as fast as the computer can work.
module Tox.Simulation.Clock
  ( Clock
  , newClock
  , now
  , at
  , after
  , passUntil
  , Alarm
  , newAlarm
  , setAlarm
  ) where

import           Control.Monad       (when)
import           Data.IORef          (IORef, newIORef, readIORef, writeIORef)
import           Data.Map.Strict     (Map)
import qualified Data.Map.Strict     as Map
import           Tox.Simulation.Line (Time)

data Clock = Clock
  { clockTime   :: IORef Time
  , clockAgenda :: IORef (Map (Time, Int) (IO ()))
    -- ^ Planned actions by time. If two have the same time, we run the older
    -- one first.
  , clockCount  :: IORef Int
  }

newClock :: IO Clock
newClock = Clock <$> newIORef 0 <*> newIORef Map.empty <*> newIORef 0

now :: Clock -> IO Time
now = readIORef . clockTime

-- | Run an action at the given time. If that has passed, run it as soon as
-- possible.
at :: Clock -> Time -> IO () -> IO ()
at clock time act = do
  current <- now clock
  n <- readIORef (clockCount clock)
  writeIORef (clockCount clock) $! n + 1
  agenda <- readIORef (clockAgenda clock)
  writeIORef (clockAgenda clock) $! Map.insert (max current time, n) act agenda

after :: Clock -> Time -> IO () -> IO ()
after clock wait act = now clock >>= \t -> at clock (t + wait) act

-- | Let time pass until the condition is true or we reach the end. We check the
-- condition after each action.
passUntil :: Clock -> Time -> IO Bool -> IO ()
passUntil clock end done = go
  where
    go = done >>= \finished -> if finished then pure () else do
      agenda <- readIORef (clockAgenda clock)
      case Map.minViewWithKey agenda of
        Just (((time, _), act), rest) | time <= end -> do
          writeIORef (clockTime clock) time
          writeIORef (clockAgenda clock) rest
          act >> go
        _ -> now clock >>= \t -> when (t < end) $ writeIORef (clockTime clock) end

-- | A timer with a single deadline. We can change it at any time.
data Alarm = Alarm (IORef (Maybe Time)) (IORef (Maybe Time))

newAlarm :: IO Alarm
newAlarm = Alarm <$> newIORef Nothing <*> newIORef Nothing

-- | Replace the deadline and the action. Without a deadline, nothing happens.
setAlarm :: Clock -> Alarm -> Maybe Time -> IO () -> IO ()
setAlarm clock (Alarm wanted planned) time act = do
  writeIORef wanted time
  plan <- readIORef planned
  case time of
    Just t | maybe True (> t) plan -> writeIORef planned time >> at clock t (fire t)
    _                              -> pure ()
  where
    fire t = do
      plan <- readIORef planned
      -- If there's an earlier plan, this one is old.
      when (plan == Just t) $ do
        writeIORef planned Nothing
        readIORef wanted >>= \w -> case w of
          Just t' | t' > t -> writeIORef planned w >> at clock t' (fire t')
                  | otherwise -> writeIORef wanted Nothing >> act
          Nothing -> pure ()
