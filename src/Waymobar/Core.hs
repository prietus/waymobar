-- | The types a configuration is made of.
module Waymobar.Core
  ( -- * Configuration
    Config (..)
  , Position (..)
  , Layer (..)
  , defaultConfig
    -- * Side panel
  , SidePanel (..)
  , Corner (..)
  , OsdConfig (..)
  , defaultOsd
  , Volume (..)
  , Edge (..)
  , defaultSidePanel
    -- * Widgets
  , Widget (..)
  , BarEnv (..)
  , Output
  , Block (..)
  , block
  , Ticker (..)
  , ticker
  , Click (..)
  , Button (..)
  , MenuEntry (..)
  , menuItem
  , IconGrid (..)
  , GridEntry (..)
  , Icon
  , IconSource (..)
  , Style (..)
  , noStyle
  , mergeStyle
  , styled
  ) where

import Waymobar.Draw (Icon)
import Waymobar.Rivermonad (Action, RState)

data Position = Top | Bottom
  deriving (Eq, Show)

-- | The layer-shell layer the bar lives in.
data Layer = BackgroundLayer | BottomLayer | TopLayer | OverlayLayer
  deriving (Eq, Show)

data Config = Config
  { font          :: String    -- ^ pango font description, e.g. @"monospace 10"@
  , barHeight     :: Int       -- ^ in logical pixels; 0 = fit the font
  , position      :: Position
  , layer         :: Layer
  , exclusive     :: Bool      -- ^ reserve the bar's space (tiled windows avoid it)
  , margins       :: (Int, Int, Int, Int)
    -- ^ space around the bar (top, right, bottom, left), in logical pixels.
    -- Match rivermonad's outer gap to line the bar up with the windows,
    -- e.g. @(1, 1, 0, 1)@ with @gapsWithEdge 1@.
  , bgColor       :: String    -- ^ @#rrggbb@ or @#rrggbbaa@ (transparent bars work)
  , barRadius     :: Double    -- ^ rounded corners of the bar
  , barBorder     :: Maybe (Double, String)  -- ^ width and colour of a border around the bar
  , fgColor       :: String
  , left          :: [Widget]
  , center        :: [Widget]
  , right         :: [Widget]
  , widgetSpacing :: Int       -- ^ pixels between widgets
  , widgetFade    :: Int
    -- ^ milliseconds a widget takes to grow into the bar when it gets
    -- something to show, and to shrink out of it when it has nothing left
    -- (its neighbours slide along); 0 = no animation
  , edgePadding   :: Int       -- ^ pixels before the first and after the last widget
  , outputs       :: [String]  -- ^ outputs to show a bar on (by name, e.g. @"DP-1"@); [] = all
  , namespace     :: String    -- ^ layer-shell namespace, for compositor rules
  , menuHighlight :: String    -- ^ background of the menu entry under the pointer
  , menuBorder    :: String    -- ^ border of menus and popovers
  , popoverBg     :: Maybe String
    -- ^ background of menus and of the popovers that show a block's hover
    -- markup ('Nothing' = 'bgColor'; give an opaque colour if the bar is
    -- see-through)
  , popoverRadius :: Double    -- ^ rounded corners of menus and popovers
  , popoverFade   :: Int       -- ^ milliseconds they take to fade in; 0 = no animation
  , sidePanel     :: Maybe SidePanel
    -- ^ a hidden panel that slides out when the pointer is pushed against
    -- an edge of the screen ('Nothing' = none)
  , hotCorners    :: [(Corner, IO ())]
    -- ^ actions run when the pointer is pushed into a corner of the screen
    -- and rests there 'hotCornerDelay' milliseconds (macOS's hot corners):
    -- @[(TopLeftCorner, spawn "locklet")]@
  , hotCornerDelay :: Int
  , hotCornerSize :: Int
    -- ^ side of the corner's square, in pixels. 1 is enough where the
    -- pointer stops at the edges of the screen; make it bigger (8 or so)
    -- where it does not, e.g. in a virtual machine shown in a window
  , osd           :: Maybe OsdConfig
    -- ^ an on-screen display: a box at the bottom of the screen that shows
    -- the volume, the brightness or the keyboard layout for a moment when
    -- they change ('Nothing' = none)
  }

-- | The default audio output (see "Waymobar.Audio").
data Volume = Volume
  { volPercent   :: Int     -- ^ 100 = nominal; can go above when boosted
  , volMuted     :: Bool
  , volDevice    :: String  -- ^ e.g. "Built-in Audio Analog Stereo" (empty with wpctl)
  , volName      :: String  -- ^ the sink's name, e.g. "bluez_output.AA_BB_CC_DD_EE_FF.1" (empty with wpctl)
  , volBluetooth :: Bool    -- ^ a Bluetooth device (False with wpctl)
  } deriving (Eq, Show)

-- | The on-screen display. Labels are Pango markup (an icon and a word,
-- say); the bar under them shows the level.
data OsdConfig = OsdConfig
  { osdVolume          :: Bool   -- ^ when the default output's volume changes (or it is muted)
  , osdBrightness      :: Bool   -- ^ when the backlight in /sys/class/backlight changes
  , osdKeyboardLayout  :: Bool   -- ^ when rivermonad switches keyboard layout
  , osdTimeout         :: Int    -- ^ milliseconds it stays after the last change
  , osdWidth           :: Int    -- ^ logical pixels
  , osdBottom          :: Int    -- ^ distance from the bottom of the screen
  , osdBarColor        :: String -- ^ the filled part of the level bar
  , osdVolumeLabel     :: Bool -> Int -> String  -- ^ muted, percent
  , osdVolumeMarkup    :: Maybe (Volume -> String)
    -- ^ in place of 'osdVolumeLabel', for a label that depends on the
    -- output too (an icon for Bluetooth, the name of the device)
  , osdBrightnessLabel :: Int -> String          -- ^ percent
  , osdLayoutLabel     :: String -> String       -- ^ the layout's name
  }

-- | Volume, brightness and keyboard layout, 1.2 s, 260 px wide, 80 px
-- above the bottom edge.
defaultOsd :: OsdConfig
defaultOsd = OsdConfig
  { osdVolume = True
  , osdBrightness = True
  , osdKeyboardLayout = True
  , osdTimeout = 1200
  , osdWidth = 260
  , osdBottom = 80
  , osdBarColor = "#cba6f7"
  , osdVolumeLabel = \muted p -> if muted then "🔇  Muted" else (if p < 50 then "🔉" else "🔊") ++ "  Volume  " ++ show p ++ "%"
  , osdVolumeMarkup = Nothing
  , osdBrightnessLabel = \p -> "☀️  Brightness  " ++ show p ++ "%"
  , osdLayoutLabel = \l -> "⌨️  " ++ l
  }

-- | A corner of the screen, for 'hotCorners'.
data Corner = TopLeftCorner | TopRightCorner | BottomLeftCorner | BottomRightCorner
  deriving (Eq, Show)

-- | A side of the screen.
data Edge = LeftEdge | RightEdge
  deriving (Eq, Show)

-- | A panel hidden at a side of the screen: pushing the pointer against
-- that edge slides it out, and it goes away once the pointer leaves it.
-- Its widgets are stacked, one row per block, like the entries of a menu
-- (it looks like the menus and popovers: 'popoverBg', 'popoverRadius',
-- 'menuBorder', 'menuHighlight'). A block's hover markup shows in a
-- popover beside it, so a column of icons can say what each one does.
data SidePanel = SidePanel
  { panelEdge      :: Edge
  , panelWidgets   :: [Widget]
  , panelDelay     :: Int   -- ^ milliseconds the pointer rests at the edge before the panel opens
  , panelHideDelay :: Int   -- ^ milliseconds after the pointer leaves it before it closes
  , panelSlide     :: Int   -- ^ milliseconds it takes to slide in; 0 = no animation
  , panelRowHeight :: Int   -- ^ height of every row in logical pixels; 0 = fit its contents
  , panelAttached  :: Bool
    -- ^ joined to the edge instead of floating beside it: no gap, and where
    -- it meets the edge it flares out with inverted corners, as if it grew
    -- out of the screen's border (which is how it comes out, too)
  }

-- | The right edge, opening after 150 ms and closing 400 ms after the
-- pointer leaves, floating beside the edge; no widgets yet.
defaultSidePanel :: SidePanel
defaultSidePanel = SidePanel RightEdge [] 150 400 200 0 False

-- | An empty bar; "Waymobar.Config" has a populated 'def'.
defaultConfig :: Config
defaultConfig = Config
  { font = "monospace 10"
  , barHeight = 0
  , position = Top
  , layer = TopLayer
  , exclusive = True
  , margins = (0, 0, 0, 0)
  , barRadius = 0
  , barBorder = Nothing
  , bgColor = "#2e3440"
  , fgColor = "#d8dee9"
  , left = []
  , center = []
  , right = []
  , widgetSpacing = 12
  , widgetFade = 200
  , edgePadding = 4
  , outputs = []
  , namespace = "waymobar"
  , menuHighlight = "#434c5e"
  , menuBorder = "#4c566a"
  , popoverBg = Nothing
  , popoverRadius = 10
  , popoverFade = 140
  , sidePanel = Nothing
  , hotCorners = []
  , hotCornerDelay = 250
  , hotCornerSize = 1
  , osd = Nothing
  }

-- | An output name, such as @"DP-1"@ (empty if the compositor did not say).
type Output = String

data Button = LeftButton | MiddleButton | RightButton | ScrollUp | ScrollDown | OtherButton Int
  deriving (Eq, Show)

data Click = Click
  { clickButton :: Button
  , clickOutput :: Output              -- ^ the output of the bar that was clicked
  , clickArea   :: (Double, Double)    -- ^ left and right edge of the clicked block
  , clickMenu   :: [MenuEntry] -> IO () -- ^ open a menu under the clicked block
  , clickGrid   :: IconGrid -> IO ()     -- ^ open a grid of icons under the clicked block (an application launcher)
  }

-- | A grid of icons with a label under each, opened under a block like a
-- menu: a click on one runs its action; the wheel scrolls it when there
-- are more rows than 'gridRows'.
data IconGrid = IconGrid
  { gridColumns  :: Int
  , gridRows     :: Int    -- ^ rows shown at once
  , gridIconSize :: Int    -- ^ logical pixels
  , gridEntries  :: [GridEntry]
  }

data GridEntry = GridEntry
  { gridLabel  :: String           -- ^ plain text
  , gridIcon   :: Maybe IconSource
  , gridAction :: IO ()
  }

-- | An entry of a popup menu (see 'clickMenu').
data MenuEntry
  = MenuItem
      { itemLabel   :: String       -- ^ plain text
      , itemEnabled :: Bool
      , itemToggle  :: Maybe Bool   -- ^ a check mark (Just True = checked)
      , itemIcon    :: Maybe Icon
      , itemAction  :: IO ()
      }
  | Submenu String [MenuEntry]
  | MenuSeparator

menuItem :: String -> IO () -> MenuEntry
menuItem l = MenuItem l True Nothing Nothing

-- | How a block (or, with 'Waymobar.Widgets.groupStyle', a whole widget)
-- looks. Every field is optional: 'Nothing' keeps the bar's look, and
-- 'mergeStyle' layers one style over another.
data Style = Style
  { styleFg        :: Maybe String            -- ^ text colour
  , styleBg        :: Maybe String            -- ^ background of the box
  , styleUnderline :: Maybe String            -- ^ a 2 px line at the bottom of the box
  , styleOverline  :: Maybe String            -- ^ a 2 px line at the top of the box
  , styleRadius    :: Maybe Double            -- ^ rounded corners of the box (CSS border-radius)
  , styleBorder    :: Maybe (Double, String)  -- ^ width and colour of a border around the box
  , styleMargin    :: Maybe (Double, Double)  -- ^ (vertical, horizontal) space around the box (CSS margin)
  , stylePadding   :: Maybe Double            -- ^ extra horizontal space inside the box (CSS padding)
  , styleHover     :: Maybe Style             -- ^ merged over this style while the pointer is on it
  } deriving (Eq, Show)

noStyle :: Style
noStyle = Style Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing

-- | @mergeStyle top base@: the fields set in @top@ win.
mergeStyle :: Style -> Style -> Style
mergeStyle t b = Style
  { styleFg = styleFg t `orElse` styleFg b
  , styleBg = styleBg t `orElse` styleBg b
  , styleUnderline = styleUnderline t `orElse` styleUnderline b
  , styleOverline = styleOverline t `orElse` styleOverline b
  , styleRadius = styleRadius t `orElse` styleRadius b
  , styleBorder = styleBorder t `orElse` styleBorder b
  , styleMargin = styleMargin t `orElse` styleMargin b
  , stylePadding = stylePadding t `orElse` stylePadding b
  , styleHover = case (styleHover t, styleHover b) of
      (Just x, Just y) -> Just (mergeStyle x y)
      (x, y) -> x `orElse` y
  }
  where
    orElse (Just x) _ = Just x
    orElse Nothing y = y

-- | Where an icon comes from. It is rasterized when the bar is drawn, at
-- the output's real pixel size, so SVGs stay sharp at any scale.
data IconSource
  = IconFile FilePath            -- ^ an image file: SVG, PNG... (@~/@ is expanded)
  | IconName [FilePath] String   -- ^ a freedesktop icon theme name, extra directories searched first
  deriving (Eq, Ord, Show)

-- | One rectangle of a bar: an optional icon followed by some pango markup,
-- with colours and an optional click handler.
data Block = Block
  { blockMarkup         :: String
  , blockStyle          :: Style
  , blockPadding        :: Int     -- ^ pixels at each side
  , blockMinWidth       :: Int
  , blockOnClick        :: Maybe (Click -> IO ())
  , blockIcon           :: Maybe Icon        -- ^ a ready-made bitmap (fallback for 'blockIconSource')
  , blockIconSize       :: Int     -- ^ logical pixels; 0 = the bar height minus 8
  , blockIconSource     :: Maybe IconSource  -- ^ preferred over 'blockIcon' when it loads
  , blockIconColor      :: Maybe String      -- ^ colour for symbolic icons; 'Nothing' = the text colour
  , blockIconRecolorAll :: Bool              -- ^ recolour every icon, not only @-symbolic@ ones
  , blockGroupStyle     :: Maybe Style       -- ^ a box behind all the blocks of the widget (from its first block)
  , blockSpacingAfter   :: Maybe Int
    -- ^ the space between the widget and the next one, in place of
    -- 'widgetSpacing' (from its first block)
  , blockHoverMarkup    :: Maybe String      -- ^ shown in a popover under the block while the pointer is on it (may have several lines)
  , blockHoverImage     :: Maybe IconSource
    -- ^ a picture at the left of the popover's markup (the cover of a
    -- record, say), with rounded corners
  , blockHoverImageSize :: Int               -- ^ logical pixels of its side; 0 = 64
  , blockTicker         :: Maybe Ticker      -- ^ scrolling text after the markup (see 'Ticker')
  , blockMore           :: Maybe String
    -- ^ more markup after the block's own, hidden until the block is
    -- opened: it grows to make room for it ('widgetFade'), and shrinks
    -- back when it is shut
  , blockMoreButton     :: Maybe Button
    -- ^ what opens it: a click of that button, and another shuts it (the
    -- block's own click handler gets the other buttons); 'Nothing' = the
    -- pointer being on the block
  }

-- | Text that scrolls smoothly, pixel by pixel, in a window of a fixed
-- width after the markup of its block, like a news ticker. Text that fits
-- in the window stays still (and the window shrinks to it). While it
-- scrolls the bar is drawn on every frame the compositor shows, and the
-- text fades out at the edges of the window.
data Ticker = Ticker
  { tickerMarkup :: String   -- ^ pango markup, one line
  , tickerWidth  :: Int      -- ^ logical pixels of the window
  , tickerSpeed  :: Double   -- ^ logical pixels per second
  , tickerGap    :: Int      -- ^ space between the end of the text and its next start
  , tickerPause  :: Double   -- ^ seconds still at the start, when the text appears
  } deriving (Eq, Show)

-- | A ticker @width@ pixels wide, at 40 px/s, with a gap of 60 px and
-- a pause of 2 s.
ticker :: Int -> String -> Ticker
ticker w m = Ticker { tickerMarkup = m, tickerWidth = w, tickerSpeed = 40, tickerGap = 60, tickerPause = 2 }

-- | A block showing some markup, without padding or click handler.
block :: String -> Block
block m = Block m noStyle 0 0 Nothing Nothing 0 Nothing Nothing False Nothing Nothing Nothing Nothing 0 Nothing Nothing Nothing

styled :: Style -> Block -> Block
styled s b = b { blockStyle = s }

-- | What a widget can use.
data BarEnv = BarEnv
  { redraw          :: IO ()                  -- ^ ask every bar to redraw
  , rivermonadState :: IO (Maybe RState)      -- ^ 'Nothing' if rivermonad isn't reachable
  , rivermonadDo    :: Action -> IO ()
  , showOsd         :: String -> Maybe Double -> IO ()
    -- ^ show markup (and a level from 0 to 1) in the on-screen display, if
    -- 'osd' is on: a widget of your own can use it for anything
  , drawerState     :: String -> IO (Maybe Bool)
    -- ^ whether the drawer of that name is open ('Nothing' = nobody has
    -- opened or closed it yet); see 'Waymobar.Widgets.drawer'
  , setDrawerState  :: String -> Bool -> IO ()
  }

-- | A widget is started once, when the bar starts (it may fork threads
-- that update its contents and call 'redraw'). It returns what to draw on
-- a given output, which is called on every redraw and must be quick.
newtype Widget = Widget { startWidget :: BarEnv -> IO (Output -> IO [Block]) }
