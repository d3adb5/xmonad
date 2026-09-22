module Config.HandleEventHook (handleEventHook) where

import XMonad hiding (handleEventHook)

import XMonad.Hooks.LastTile (refocusLastTileEventHook)
import XMonad.Util.WindowTags (cleanWindowTagsEventHook)
import qualified XMonad.Util.Hacks as Hacks

import Control.Monad (when)
import Data.Semigroup (All(..))
import qualified Data.Map.Strict as M

handleEventHook :: Event -> X All
handleEventHook
    = Hacks.windowedFullscreenFixEventHook
  <+> Hacks.fixSteamFlicker
  <+> cleanWindowTagsEventHook
  <+> refocusLastTileEventHook
  <+> raiseFullscreenEventHook
  <+> ewmhWithdrawEventHook
  <+> defaultHEHook

-- | When a window requests _NET_WM_STATE_FULLSCREEN, raise it above all
-- siblings via XRaiseWindow. XMonad's restackWindows only orders managed
-- windows relative to each other, so unmanaged windows (e.g. stalonetray)
-- can still sit above the fullscreen window without this.
raiseFullscreenEventHook :: Event -> X All
raiseFullscreenEventHook ClientMessageEvent
  { ev_window      = w
  , ev_message_type = mt
  , ev_data        = action : prop1 : _
  } = do
  netWmState <- getAtom "_NET_WM_STATE"
  fullscreen  <- getAtom "_NET_WM_STATE_FULLSCREEN"
  when (mt == netWmState
     && fromIntegral prop1 == fullscreen
     && action `elem` [1, 2]) $   -- 1 = add, 2 = toggle
    withDisplay $ \dpy -> io $ raiseWindow dpy w
  return (All True)
raiseFullscreenEventHook _ = return (All True)

-- | Strip _NET_WM_DESKTOP and _NET_WM_STATE from windows the client withdraws,
-- as the EWMH asks and core does not: a window reused across hide and show
-- (Telegram's media viewer) was re-managed with stale values. Same unmap test
-- as core's.
ewmhWithdrawEventHook :: Event -> X All
ewmhWithdrawEventHook UnmapEvent { ev_window = w, ev_send_event = synthetic } = do
  expected <- gets $ M.findWithDefault 0 w . waitingUnmap
  whenX (isClient w) . when (synthetic || expected == 0) $ withDisplay $ \dpy ->
    mapM_ (\p -> getAtom p >>= io . deleteProperty dpy w)
      ["_NET_WM_DESKTOP", "_NET_WM_STATE"]
  return (All True)
ewmhWithdrawEventHook _ = return (All True)

defaultHEHook :: Event -> X All
defaultHEHook = const $ return (All True)
