{-# LANGUAGE StrictData #-}
-- | Places where people use Tox and the lines between them.
module Tox.Bench.Road
  ( Road (..)
  , roads
  , without
  , dead
  ) where

import           Tox.Bench.Recorded     (lteDown, lteUp, umtsDown, umtsUp)
import           Tox.Simulation.Line    (Line (..), Speed (..), Spells (..), ms,
                                         sec)
import           Tox.Simulation.Network (Access (..), Nat (..))

-- | A connection from the sender to the receiver.
data Road = Road
  { roadName :: String
  , roadWhat :: String
  , roadFrom :: Access
  , roadTo   :: Access
  }

-- | Make a line without losses. Takes the speed in Mbit/s, the queue in kB, and
-- the delay and jitter in milliseconds. We only count the delay to the middle
-- of the internet.
line :: Speed -> Double -> Double -> Double -> Line
line speed queue delay jitter = Line speed (round (queue * 1000)) (ms delay) (ms jitter) 0 Nothing Nothing

fibre, cable, dsl, sameHome, goodWifi, weakWifi, mobile, car, slowMobile, satellite, hotel :: Access
fibre = Access (line (Steady 60) 750 4 0.5) (line (Steady 120) 1500 4 0.5) Cone
cable = Access (line (Steady 20) 500 8 5) (line (Steady 200) 1500 8 1) Cone
dsl = Access (line (Steady 2.5) 250 15 1) (line (Steady 25) 500 15 1) Cone
-- | A phone and a computer in the same Wi-Fi.
sameHome = Access (line (Wandering 150 0.5) 1000 0.5 3) (line (Wandering 150 0.5) 1000 0.5 3) Open
goodWifi = wifi (line (Wandering 20 0.3) 500 9 8) (line (Wandering 80 0.3) 1000 9 8) 0.001
-- | There are two walls between the phone and the router.
weakWifi = wifi (line (Wandering 8 1) 300 9 25) (line (Wandering 12 1) 500 9 25) 0.01
-- | LTE or 5G with a good signal.
mobile = Access (stopping (line (Wandering 15 0.8) 500 20 10)) (stopping (line (Wandering 60 0.8) 2000 20 10)) Cone
  where stopping l = l { lineStops = Just (Spells (sec 20) (ms 80) False) }
car = Access (line (Recorded lteUp) 500 25 10) (line (Recorded lteDown) 2000 25 10) Cone
slowMobile = Access (line (Recorded umtsUp) 300 60 20) (line (Recorded umtsDown) 500 60 20) Cone
-- | The dish switches to another satellite every 15 seconds. All packets get
-- lost during that time.
satellite = Access (turning (line (Wandering 15 0.5) 500 18 8)) (turning (line (Wandering 150 0.5) 2000 18 8)) Cone
  where turning l = l { lineLoss = 0.003, lineFades = Just (Spells (sec 15) (ms 100) True) }
-- | A crowded Wi-Fi that only lets TCP through.
hotel = (wifi (line (Wandering 4 1) 300 15 40) (line (Wandering 6 1) 500 15 40) 0.015) { accessNat = NoUdp }

-- | Wi-Fi loses single packets. It loses all of them during interference.
wifi :: Line -> Line -> Double -> Access
wifi up down loss = Access (air up) (air down) Cone
  where air l = l { lineLoss = loss, lineFades = Just (Spells (round (fromIntegral (ms 5) / loss)) (ms 5) False) }

-- | Somebody on another continent.
distant :: Access -> Access
distant (Access up down nat) = Access (longer up) (longer down) nat
  where longer l = l { lineDelay = lineDelay l + ms 90 }

roads :: [Road]
roads =
  [ Road "home" "cable to fibre, both at home" cable fibre
  , Road "same-home" "phone to computer in the same Wi-Fi" sameHome sameHome
  , Road "wifi" "good Wi-Fi to fibre" goodWifi fibre
  , Road "weak-wifi" "Wi-Fi through two walls to cable" weakWifi cable
  , Road "dsl" "DSL to fibre" dsl fibre
  , Road "overseas" "cable to fibre on another continent" (distant cable) fibre
  , Road "from-phone" "phone with a good signal to cable" mobile cable
  , Road "to-phone" "fibre to phone with a good signal" fibre mobile
  , Road "from-car" "phone in a moving car to cable, recorded" car cable
  , Road "to-car" "cable to phone in a moving car, recorded" cable car
  , Road "slow-mobile" "phone in a slow mobile network to cable, recorded" slowMobile cable
  , Road "satellite" "satellite to fibre" satellite fibre
  , Road "relay" "phone with a good signal to cable, through a relay because of its NAT" mobile { accessNat = Symmetric } cable
  , Road "hotel" "crowded Wi-Fi without UDP to cable, through a relay" hotel cable
  ]

-- | Remove losses and the limit for the queue.
without :: Access -> Access
without (Access up down nat) = Access (kind up) (kind down) nat
  where kind l = l { lineQueue = maxBound, lineLoss = 0, lineFades = Nothing }

-- | The same access without a signal.
dead :: Access -> Access
dead (Access up down nat) = Access (mute up) (mute down) nat
  where mute l = l { lineLoss = 1 }
