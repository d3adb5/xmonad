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
  <+> ewmhWithdrawEventHook
  <+> defaultHEHook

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
