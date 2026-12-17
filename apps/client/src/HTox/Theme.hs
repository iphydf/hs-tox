{-# LANGUAGE StrictData #-}
-- | Layout sizes, platform colours and text styles. Text inherits platform
-- theme colours unless overridden.
module HTox.Theme
  ( Theme (..)
  , theme
  , dp
  , pixels
  , onlineColour
  , awayColour
  , busyColour
  , scrim
  ) where

import           Hatter        (SystemColors, SystemFonts, SystemStyle (..))
import           Hatter.Widget (Color (..))

data Theme = Theme
  { thDensity     :: Double
    -- ^ Pixels per dp.
  , thScreenWidth :: Double
    -- ^ In pixels.
  , thColors      :: SystemColors
  , thFonts       :: SystemFonts
  } deriving (Eq, Show)

theme :: Double -> Double -> SystemStyle -> Theme
theme density width style = Theme
  { thDensity = pixels density 1
  , thScreenWidth = width
  , thColors = ssColors style
  , thFonts = ssFonts style
  }

dp :: Theme -> Double -> Double
dp t = (* thDensity t)

-- | Convert dp to pixels using the given density or 1 when unknown.
pixels :: Double -> Double -> Double
pixels density size = size * if density > 0 then density else 1

-- | Background colour for online indicators and answer buttons.
onlineColour :: Color
onlineColour = Color 0x3d 0xbb 0x5d 0xff

-- | Behind who is away.
awayColour :: Color
awayColour = Color 0xf2 0xb3 0x3d 0xff

-- | Behind who is busy.
busyColour :: Color
busyColour = Color 0xe5 0x48 0x4d 0xff

-- | Over the contacts while the drawer is open.
scrim :: Color
scrim = Color 0 0 0 0x52
