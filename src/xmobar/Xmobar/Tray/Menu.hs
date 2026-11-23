{-# LANGUAGE ForeignFunctionInterface #-}
--------------------------------------------------------------------------------
-- |
-- Native context menus for SNI items, rendered by @libdbusmenu-gtk3@ on a
-- GTK main loop of their own, as stalonetray users got through snixembed.
--------------------------------------------------------------------------------

module Xmobar.Tray.Menu
  ( Menus
  , startMenus
  , prepareMenu
  , dropMenu
  , popupMenu
  ) where

import Control.Concurrent (Chan, forkOS, newChan, readChan, writeChan)
import Control.Concurrent.MVar
import Control.Monad (join, unless, void, when)
import Data.IORef
import qualified Data.Map as M
import DBus (BusName, ObjectPath, formatBusName, formatObjectPath)
import Foreign hiding (void)
import Foreign.C
import Graphics.X11.Xlib.Extras (xSetErrorHandler)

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

type Key = (BusName, ObjectPath)

-- | A GTK thread with menus built for each item.
data Menus = Menus
  { pending :: Chan (IO ())
  , runNext :: FunPtr Callback
  , menus   :: IORef (M.Map Key (Ptr ()))
  }

-- | Start GTK on a thread of its own, unless no display can be opened.
startMenus :: IO (Maybe Menus)
startMenus = do
  queue <- newChan
  ready <- newEmptyMVar
  _ <- forkOS $ do
    gtkDisableSetlocale
    started <- (/= 0) <$> gtkInitCheck nullPtr nullPtr
    xSetErrorHandler
    putMVar ready started
    when started gtkMain
  started <- takeMVar ready
  next <- wrap (const $ 0 <$ join (readChan queue))
  built <- newIORef M.empty
  pure $ if started then Just (Menus queue next built) else Nothing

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
  menu <- menuFor m (bus, path)
  root <- gdkRootWindow
  unless (root == nullPtr) . withArray (map fromIntegral [x, y, w, h]) $ \rect ->
    gtkMenuPopupAtRect menu root rect southWest northWest nullPtr
  where (northWest, southWest) = (1, 7)
