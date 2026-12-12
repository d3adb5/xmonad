--------------------------------------------------------------------------------
-- |
-- Configuration of the tray and the information it exposes about its icons.
--------------------------------------------------------------------------------

module Xmobar.Tray.Types
  ( TrayConfig(..)
  , MenuStyle(..)
  , IconInfo(..)
  , Protocol(..)
  , Status(..)
  , Gravity(..)
  ) where

import Data.Default (Default(..))
import Xmobar (Border(..))

-- | How an icon reached the tray.
data Protocol = XEmbed | SNI deriving (Eq, Read, Show)

-- | Status of an SNI item.
data Status = Passive | Active | NeedsAttention deriving (Eq, Read, Show)

-- | Side of the tray on which new icons appear.
data Gravity = West | East deriving (Eq, Read, Show)

-- | What the tray knows about an icon, for 'trayIgnore' and 'trayOrder'.
data IconInfo = IconInfo
  { iconProtocol :: Protocol -- ^ How the icon docked.
  , iconClass    :: String   -- ^ @WM_CLASS@ class (XEmbed) or @Id@ (SNI).
  , iconTitle    :: String   -- ^ @WM_NAME@ (XEmbed) or @Title@ (SNI).
  , iconStatus   :: Status   -- ^ Always 'Active' for XEmbed icons.
  } deriving (Eq, Show)

-- | Look of the context menus of SNI items, drawn over the GTK theme. Colors
-- are anything GTK's CSS takes, such as @"#1d1f21"@.
data MenuStyle = MenuStyle
  { menuFont               :: Maybe String
    -- ^ Font family, the GTK theme's by default.
  , menuFontSize           :: Maybe Double
    -- ^ Font size in points, the GTK theme's by default.
  , menuBackground         :: String
  , menuForeground         :: String
  , menuSelectedBackground :: String
    -- ^ Background of the entry under the pointer.
  , menuSelectedForeground :: String
  , menuDisabledForeground :: String
    -- ^ Text of entries that cannot be picked.
  , menuSeparator          :: String
    -- ^ Lines between groups of entries.
  , menuBorder             :: String
  , menuBorderWidth        :: Int
  , menuItemPadding        :: (Int, Int)
    -- ^ Space above and below, and left and right of an entry's contents.
  }

instance Default MenuStyle where
  def = MenuStyle
    { menuFont               = Nothing
    , menuFontSize           = Nothing
    , menuBackground         = "#202020"
    , menuForeground         = "#d0d0d0"
    , menuSelectedBackground = "#404040"
    , menuSelectedForeground = "#ffffff"
    , menuDisabledForeground = "#808080"
    , menuSeparator          = "#404040"
    , menuBorder             = "#606060"
    , menuBorderWidth        = 1
    , menuItemPadding        = (4, 8)
    }

-- | Tray configuration. Bar properties are filled in by 'Xmobar.Tray.withTray'.
data TrayConfig = TrayConfig
  { trayIconSize    :: Maybe Int
    -- ^ Defaults to the bar height minus borders and padding.
  , trayPadding     :: Int
    -- ^ Space above and below icons. The tray locates itself through the
    -- row above them, so keep it positive.
  , traySlotGap     :: Int
    -- ^ Space between icon slots.
  , trayMargin      :: Int
    -- ^ Space between the tray and its neighbours.
  , trayGravity     :: Maybe Gravity
    -- ^ Side on which new icons appear, 'West' by default.
  , trayBackground  :: String
    -- ^ Bar background color.
  , trayBorder      :: Border
    -- ^ Bar border.
  , trayBorderWidth :: Int
    -- ^ Bar border width.
  , trayIgnore      :: IconInfo -> Bool
    -- ^ Icons to hide.
  , trayOrder       :: [IconInfo -> Bool]
    -- ^ Preferred order of icons the tray has never seen. Icons matching an
    -- earlier predicate go first; afterwards, their remembered place wins.
  , trayIconTheme   :: String
    -- ^ Icon theme for SNI items that name their icons.
  , trayStateFile   :: Maybe FilePath
    -- ^ Where the order of icons is remembered, by default
    -- @$XDG_STATE_HOME\/xmobar\/tray@.
  , trayMenuStyle   :: Maybe MenuStyle
    -- ^ Look of SNI context menus. They follow the GTK theme when 'Nothing'.
  , trayMenuCss     :: Maybe FilePath
    -- ^ GTK CSS for SNI context menus, applied over 'trayMenuStyle' and read
    -- again whenever a menu opens. By default
    -- @$XDG_CONFIG_HOME\/xmobar\/tray-menu.css@, if it exists.
  }

instance Default TrayConfig where
  def = TrayConfig
    { trayIconSize    = Nothing
    , trayPadding     = 1
    , traySlotGap     = 0
    , trayMargin      = 0
    , trayGravity     = Nothing
    , trayBackground  = "#000000"
    , trayBorder      = NoBorder
    , trayBorderWidth = 0
    , trayIgnore      = const False
    , trayOrder       = []
    , trayIconTheme   = "hicolor"
    , trayStateFile   = Nothing
    , trayMenuStyle   = Nothing
    , trayMenuCss     = Nothing
    }
