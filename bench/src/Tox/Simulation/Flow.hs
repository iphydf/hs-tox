{-# LANGUAGE StrictData #-}
-- | One direction of a TCP connection over simulated lines.
module Tox.Simulation.Flow
  ( Flow
  , Carry
  , newFlow
  , push
  , pending
  ) where

import           Control.Monad        (forM_, when)
import           Data.IORef           (IORef, newIORef, readIORef, writeIORef)
import           Tox.Simulation.Clock
import           Tox.Simulation.Line  (Time)
import qualified Tox.Simulation.Tcp   as Tcp

-- | Send a packet with the given size and run the action if it arrives.
type Carry = Int -> IO () -> IO ()

data Flow = Flow
  { flowClock    :: Clock
  , flowSender   :: IORef Tcp.Sender
  , flowReceiver :: IORef Tcp.Receiver
  , flowAlarm    :: Alarm
  , flowThere    :: Carry
  , flowBack     :: Carry
  , flowGot      :: Int -> IO ()
  }

-- | The headers of IPv4 and TCP with a time stamp.
headers :: Int
headers = 52

-- | Open a connection. Takes a line for data, a line for acknowledgements, and
-- a function to call with the number of new bytes.
newFlow :: Clock -> Carry -> Carry -> (Int -> IO ()) -> IO Flow
newFlow clock there back got = do
  sender <- newIORef Tcp.newSender
  receiver <- newIORef Tcp.newReceiver
  alarm <- newAlarm
  pure (Flow clock sender receiver alarm there back got)

-- | Send so many more bytes.
push :: Flow -> Int -> IO ()
push flow n = step flow (\t -> Tcp.ready t . Tcp.write n)

-- | The bytes that haven't been confirmed yet.
pending :: Flow -> IO Int
pending flow = Tcp.unconfirmed <$> readIORef (flowSender flow)

step :: Flow -> (Time -> Tcp.Sender -> ([(Int, Int)], Tcp.Sender)) -> IO ()
step flow act = do
  t <- now (flowClock flow)
  (packets, sender) <- act t <$> readIORef (flowSender flow)
  writeIORef (flowSender flow) sender
  setAlarm (flowClock flow) (flowAlarm flow) (Tcp.alarm sender) (step flow Tcp.ring)
  forM_ packets $ \(from, end) -> flowThere flow (end - from + headers) (arrives flow from end)

arrives :: Flow -> Int -> Int -> IO ()
arrives flow from end = do
  old <- readIORef (flowReceiver flow)
  let (ack, new) = Tcp.arrived from end old
      more = Tcp.received new - Tcp.received old
  writeIORef (flowReceiver flow) new
  maybe (after (flowClock flow) Tcp.patience late) confirm ack
  when (more > 0) $ flowGot flow more
  where
    late = do
      (ack, new) <- Tcp.overdue <$> readIORef (flowReceiver flow)
      writeIORef (flowReceiver flow) new
      mapM_ confirm ack
    confirm ack = flowBack flow (headers + 8 * length (Tcp.ackRanges ack)) $
      step flow (\t -> Tcp.ready t . Tcp.acknowledged t ack)
