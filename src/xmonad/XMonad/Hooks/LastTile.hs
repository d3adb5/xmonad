-- | Remember, per workspace, the tile that last had focus and give it the
-- focus back when the focused window goes away. Core's fallback is a stack
-- neighbour, which in Full is not the window on screen.
module XMonad.Hooks.LastTile
  ( lastTileLogHook
  , refocusLastTileEventHook
  , windowsRefocusing
  ) where

import XMonad
import qualified XMonad.StackSet as W
import qualified XMonad.Util.ExtensibleState as XS

import Control.Monad (unless, when)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Monoid (All(..))

newtype LastTiles = LastTiles (Map WorkspaceId Window) deriving (Read, Show)

instance ExtensionClass LastTiles where
  initialValue = LastTiles M.empty
  extensionType = PersistentExtension

-- | Record the current workspace's focused window, unless it floats.
lastTileLogHook :: X ()
lastTileLogHook = withWindowSet $ \s -> whenJust (W.peek s) $ \w ->
  unless (w `M.member` W.floating s) . XS.modify $ \(LastTiles m) ->
    LastTiles (M.insert (W.currentTag s) w m)

-- | Refocus before core unmanages a withdrawn or destroyed focused window.
-- Same unmap test as core's.
refocusLastTileEventHook :: Event -> X All
refocusLastTileEventHook e = All True <$ case e of
  UnmapEvent { ev_window = w, ev_send_event = synthetic } -> do
    expected <- gets $ M.findWithDefault 0 w . waitingUnmap
    when (synthetic || expected == 0) $ refocusFrom w
  DestroyWindowEvent { ev_window = w } -> refocusFrom w
  _ -> return ()
  where
    refocusFrom w = withWindowSet $ \s -> whenJust (W.findTag w s) $ \t ->
      when (W.peek (W.view t s) == Just w) $ refocusIn t >>= modifyWindowSet

-- | 'windows' for transformations that may take the focused window away.
windowsRefocusing :: (WindowSet -> WindowSet) -> X ()
windowsRefocusing f = withWindowSet $ \s -> do
  refocus <- refocusIn (W.currentTag s)
  windows $ \s' -> let s'' = f s' in
    if (W.peek s >>= (`W.findTag` s'')) == Just (W.currentTag s) then s'' else refocus s''

-- | Focus a workspace's last tile if it is still there, leaving the current
-- workspace as is.
refocusIn :: WorkspaceId -> X (WindowSet -> WindowSet)
refocusIn t = XS.gets $ \(LastTiles m) s -> case M.lookup t m of
  Just w | W.findTag w s == Just t -> W.view (W.currentTag s) (W.focusWindow w s)
  _ -> s
