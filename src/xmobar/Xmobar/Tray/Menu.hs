{-# LANGUAGE ForeignFunctionInterface #-}
--------------------------------------------------------------------------------
-- |
-- Native context menus for SNI items, rendered by @libdbusmenu-gtk3@ on a
-- GTK main loop of their own, as stalonetray users got through snixembed.
--
-- The menus are GTK widgets of this process alone, so styling the whole
-- screen styles nothing but them: the GTK theme first, then the stylesheet
-- made from a 'MenuStyle', then the user's own CSS file.
--------------------------------------------------------------------------------

module Xmobar.Tray.Menu
  ( Menus
  , startMenus
  , prepareMenu
  , dropMenu
  , popupMenu
  , menuCss
  ) where

import Control.Concurrent (Chan, forkOS, newChan, readChan, writeChan)
import Control.Concurrent.MVar
import Control.Monad (join, unless, void, (<=<))
import Data.IORef
import Data.List (intercalate)
import qualified Data.Map as M
import DBus (BusName, ObjectPath, formatBusName, formatObjectPath)
import Foreign hiding (void)
import Foreign.C
import Graphics.X11.Xlib.Extras (xSetErrorHandler)
import System.Directory (doesFileExist)
import Text.Printf (printf)

import Xmobar.Tray.Types (MenuStyle(..))

type Callback = Ptr () -> IO CInt

foreign import ccall "wrapper" wrap :: Callback -> IO (FunPtr Callback)
foreign import ccall unsafe "gtk_disable_setlocale" gtkDisableSetlocale :: IO ()
foreign import ccall safe "gtk_init_check" gtkInitCheck :: Ptr CInt -> Ptr (Ptr CString) -> IO CInt
foreign import ccall safe "gtk_main" gtkMain :: IO ()
foreign import ccall unsafe "g_idle_add" gIdleAdd :: FunPtr Callback -> Ptr () -> IO CUInt
foreign import ccall unsafe "g_object_ref_sink" gObjectRefSink :: Ptr () -> IO (Ptr ())
foreign import ccall unsafe "g_object_unref" gObjectUnref :: Ptr () -> IO ()
foreign import ccall unsafe "gtk_widget_destroy" gtkWidgetDestroy :: Ptr () -> IO ()
foreign import ccall unsafe "gdk_get_default_root_window" gdkRootWindow :: IO (Ptr ())
foreign import ccall unsafe "dbusmenu_gtkmenu_new" dbusmenuGtkmenuNew :: CString -> CString -> IO (Ptr ())
foreign import ccall unsafe "gtk_menu_popup_at_rect"
  gtkMenuPopupAtRect :: Ptr () -> Ptr () -> Ptr CInt -> CInt -> CInt -> Ptr () -> IO ()
foreign import ccall unsafe "gtk_css_provider_new" gtkCssProviderNew :: IO (Ptr ())
foreign import ccall unsafe "gtk_css_provider_load_from_data"
  gtkCssProviderLoadFromData :: Ptr () -> CString -> CLong -> Ptr () -> IO CInt
foreign import ccall unsafe "gtk_css_provider_load_from_path"
  gtkCssProviderLoadFromPath :: Ptr () -> CString -> Ptr () -> IO CInt
foreign import ccall unsafe "gdk_screen_get_default" gdkScreenGetDefault :: IO (Ptr ())
foreign import ccall unsafe "gtk_style_context_add_provider_for_screen"
  gtkStyleContextAddProviderForScreen :: Ptr () -> Ptr () -> CUInt -> IO ()

type Key = (BusName, ObjectPath)

-- | A GTK thread with menus built for each item.
data Menus = Menus
  { pending :: Chan (IO ())
  , runNext :: FunPtr Callback
  , menus   :: IORef (M.Map Key (Ptr ()))
  , cssFile :: FilePath
  , userCss :: Ptr ()
  }

-- | Start GTK on a thread of its own, unless no display can be opened, with
-- menus drawn in the given style (if any) and then by the given CSS file.
startMenus :: Maybe MenuStyle -> FilePath -> IO (Maybe Menus)
startMenus style file = do
  queue <- newChan
  ready <- newEmptyMVar
  _ <- forkOS $ do
    gtkDisableSetlocale
    started <- (/= 0) <$> gtkInitCheck nullPtr nullPtr
    xSetErrorHandler
    if not started then putMVar ready Nothing else do
      mapM_ (addCss applicationPriority <=< loadCss . menuCss) style
      provider <- addCss (applicationPriority + 1) =<< gtkCssProviderNew
      putMVar ready (Just provider)
      gtkMain
  started <- takeMVar ready
  next <- wrap (const $ 0 <$ join (readChan queue))
  built <- newIORef M.empty
  pure $ Menus queue next built file <$> started
  where applicationPriority = 600 -- GTK_STYLE_PROVIDER_PRIORITY_APPLICATION
        loadCss css = do
          provider <- gtkCssProviderNew
          provider <$ withCStringLen css (\(str, len) ->
            gtkCssProviderLoadFromData provider str (fromIntegral len) nullPtr)
        addCss priority provider = do
          screen <- gdkScreenGetDefault
          unless (screen == nullPtr) $ gtkStyleContextAddProviderForScreen screen provider priority
          pure provider

-- | Read the CSS file again, so that editing it shows on the next menu.
reloadCss :: Menus -> IO ()
reloadCss m = do
  present <- doesFileExist (cssFile m)
  void $ if present
    then withCString (cssFile m) $ \path -> gtkCssProviderLoadFromPath (userCss m) path nullPtr
    else withCString "" $ \css -> gtkCssProviderLoadFromData (userCss m) css 0 nullPtr

-- | The stylesheet giving menus the look of a 'MenuStyle'.
menuCss :: MenuStyle -> String
menuCss style = unlines
  [ rule ["window.popup", "menu", ".menu", ".context-menu"]
      [ ("background-color", menuBackground style)
      , ("background-image", "none")
      , ("color", menuForeground style) ]
  , rule ["menu", ".menu", ".context-menu"] $
      [ ("border", printf "%dpx solid %s" (menuBorderWidth style) (menuBorder style))
      , ("border-radius", "0")
      , ("box-shadow", "none")
      , ("padding", "2px 0") ]
      ++ maybe [] (\f -> [("font-family", show f)]) (menuFont style)
      ++ maybe [] (\size -> [("font-size", printf "%.1fpt" size)]) (menuFontSize style)
  , rule ["menu menuitem"]
      [ ("padding", printf "%dpx %dpx" vertical horizontal)
      , ("min-height", "16px")
      , ("color", menuForeground style)
      , ("text-shadow", "none")
      , ("box-shadow", "none")
      , ("border", "none")
      , ("border-radius", "0") ]
  -- An open submenu's nodes hang off the entry that opened it, which stays
  -- hovered: a state anywhere but at the last step would reach into it
  , rule ["menu menuitem:hover"] [("background-color", menuSelectedBackground style)]
  , rule (states "hover") [("color", menuSelectedForeground style)]
  , rule (states "disabled") [("color", menuDisabledForeground style)]
  , rule ["menu menuitem accelerator"] [("color", printf "alpha(%s, 0.6)" (menuForeground style))]
  , rule ["menu menuitem check", "menu menuitem radio"]
      [ ("color", "inherit")
      , ("background-color", "transparent")
      , ("border", "1px solid currentColor")
      , ("box-shadow", "none")
      , ("min-width", "12px")
      , ("min-height", "12px")
      , ("margin", "0 6px 0 0") ]
  , rule ["menu menuitem radio"] [("border-radius", "100%")]
  , rule ["menu separator", "menu menuitem.separator"]
      [ ("background-color", menuSeparator style)
      , ("min-height", "1px")
      , ("margin", "3px 0")
      , ("padding", "0") ]
  , rule ["menu > arrow"]
      [ ("background-color", menuBackground style)
      , ("color", menuForeground style)
      , ("border", "none") ]
  ]
  where (vertical, horizontal) = menuItemPadding style
        -- An entry and its text, which is a label of its own, next to an icon
        -- or not
        states state = [ "menu menuitem:" ++ state ++ suffix
                       | suffix <- ["", " > label", " > box > label", " > accelerator", " > box > accelerator"] ]
        rule selectors decls = intercalate ", " selectors ++ " {\n"
          ++ concatMap (\(k, v) -> "  " ++ k ++ ": " ++ v ++ ";\n") decls ++ "}"

onGtk :: Menus -> IO () -> IO ()
onGtk m act = writeChan (pending m) act >> void (gIdleAdd (runNext m) nullPtr)

menuFor :: Menus -> Key -> IO (Ptr ())
menuFor m key@(bus, path) = readIORef (menus m) >>= maybe build pure . M.lookup key
  where build = do
          menu <- withCString (formatBusName bus) $ withCString (formatObjectPath path) . dbusmenuGtkmenuNew
          _ <- gObjectRefSink menu
          menu <$ modifyIORef (menus m) (M.insert key menu)

-- | Build an item's menu ahead of time, so it is populated once needed.
prepareMenu :: Menus -> BusName -> ObjectPath -> IO ()
prepareMenu m bus path = onGtk m . void $ menuFor m (bus, path)

-- | Destroy the menu of a vanished item.
dropMenu :: Menus -> BusName -> ObjectPath -> IO ()
dropMenu m bus path = onGtk m $ do
  menu <- M.lookup (bus, path) <$> readIORef (menus m)
  modifyIORef (menus m) (M.delete (bus, path))
  mapM_ (\w -> gtkWidgetDestroy w >> gObjectUnref w) menu

-- | Show an item's menu below a rectangle of the root window.
popupMenu :: Menus -> (Int, Int, Int, Int) -> BusName -> ObjectPath -> IO ()
popupMenu m (x, y, w, h) bus path = onGtk m $ do
  reloadCss m
  menu <- menuFor m (bus, path)
  root <- gdkRootWindow
  unless (root == nullPtr) . withArray (map fromIntegral [x, y, w, h]) $ \rect ->
    gtkMenuPopupAtRect menu root rect southWest northWest nullPtr
  where (northWest, southWest) = (1, 7)
