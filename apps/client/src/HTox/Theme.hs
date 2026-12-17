{-# LANGUAGE StrictData #-}
-- | Layout sizes, platform colours, and text styles. Text inherits the platform
-- theme colours unless overridden.
module HTox.Theme
  ( Theme (..)
  , theme
  , themeFor
  , dp
  , pixels
  , sized
  , onlineColour
  , callColours
  , awayColour
  , busyColour
  , scrim
  , videoScrim
  ) where

import           Hatter            (SystemColors (..), SystemFonts (..),
                                    SystemStyle (..))
import           Hatter.DeviceInfo (DeviceInfo (..))
import           Hatter.Widget     (Color (..), FontConfig (..), fontOfSize)

data Theme = Theme
  { thDensity     :: Double
    -- ^ Pixels per dp.
  , thScreenWidth :: Double
    -- ^ Screen width in pixels.
  , thColors      :: SystemColors
  , thFonts       :: SystemFonts
  , thTextScale   :: Double
    -- ^ Text size relative to the system size. 'thFonts' already includes it.
  } deriving (Eq, Show)

-- | Create a theme from the density, screen width, text size in percent, and
-- system style.
theme :: Double -> Double -> Int -> SystemStyle -> Theme
theme density width percent style = Theme
  { thDensity = pixels density 1
  , thScreenWidth = width
  , thColors = ssColors style
  , thFonts = SystemFonts
      { sfTitle = scaled sfTitle, sfHeading = scaled sfHeading, sfBody = scaled sfBody
      , sfSecondary = scaled sfSecondary, sfLabel = scaled sfLabel, sfCaption = scaled sfCaption }
  , thTextScale = scale
  }
  where
    scale = fromIntegral percent / 100
    scaled font = let f = font (ssFonts style) in f { fontSize = scale * fontSize f }

-- | Create the theme for a device. Its screen width is in physical pixels, but
-- some platforms lay out in larger units.
themeFor :: DeviceInfo -> Int -> SystemStyle -> Theme
themeFor device = theme layout (fromIntegral (diScreenWidth device) * layout / pixels (diScreenDensity device) 1)
  where layout = pixels (diLayoutDensity device) 1

-- | Font of the given size before applying the text size setting.
sized :: Theme -> Double -> FontConfig
sized t size = fontOfSize (thTextScale t * size)

dp :: Theme -> Double -> Double
dp t = (* thDensity t)

-- | Convert dp to pixels using the given density. If the density is unknown
-- (non-positive), this falls back to 1.
pixels :: Double -> Double -> Double
pixels density size = size * if density > 0 then density else 1

-- | Check if a theme has light text on a dark background.
isDark :: SystemColors -> Bool
isDark p = brightness (scText p) > brightness (scBackground p)
  where brightness (Color r g b _) = sum (map fromIntegral [r, g, b]) :: Int

-- | Colour for online status indicators. Light themes need a darker green.
onlineColour :: SystemColors -> Color
onlineColour p = if isDark p then Color 0x3d 0xbb 0x5d 0xff else Color 0x21 0xa6 0x4b 0xff

-- | Background and text colour for answer buttons and the call banner. These
-- are the tones of our green that Material uses in light and dark themes.
callColours :: SystemColors -> (Color, Color)
callColours p
  | isDark p = (Color 0x63 0xdf 0x7c 0xff, Color 0 0x39 0x13 0xff)
  | otherwise = (Color 0 0x6e 0x2c 0xff, Color 0xff 0xff 0xff 0xff)

-- | Colour for away status indicators. Light themes need a darker yellow.
awayColour :: SystemColors -> Color
awayColour p = if isDark p then Color 0xf2 0xb3 0x3d 0xff else Color 0xbe 0x86 0x08 0xff

-- | Colour for busy status indicators.
busyColour :: Color
busyColour = Color 0xe5 0x48 0x4d 0xff

-- | Semi-transparent overlay drawn over the contacts while the drawer is open.
scrim :: Color
scrim = Color 0 0 0 0x52

-- | Background for white text and icons on a video. Even if the video is white,
-- they have enough contrast.
videoScrim :: Color
videoScrim = Color 0 0 0 0x8a
