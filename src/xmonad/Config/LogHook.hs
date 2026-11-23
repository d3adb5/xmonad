module Config.LogHook (logHook, xmobarSB) where

import XMonad hiding (logHook)
import XMonad.Actions.Hidden (avoidHiddenFocus)
import XMonad.Actions.UpdatePointer
import XMonad.Hooks.DynamicLog
import XMonad.Hooks.LastTile (lastTileLogHook)
import XMonad.Hooks.StatusBar (StatusBarConfig, statusBarGeneric)
import XMonad.Util.Hidden (getHiddenHere)

import qualified XMonad.StackSet as W
import qualified XMonad.Actions.DynamicWorkspaceOrder as DO
import qualified XMonad.Actions.DynamicWorkspaces as DW

import Control.Monad (when)
import Data.Maybe (isNothing)
import Text.Printf

barPP :: PP
barPP = def
  { ppHidden = const "", ppHiddenNoWindows = const "", ppVisible = const ""
  , ppUrgent = const ""
  , ppOrder = \fields -> head fields : drop 2 (tail fields)
  , ppSep = " "
  , ppCurrent = id
  , ppExtras = [ hiddenNum ]
  }
  where
    hiddenNum = catchZero . length <$> getHiddenHere
    catchZero l = if l == 0 then Nothing else Just $ replicate l '•'

-- | xmobar, terminated on restart so it can hand its tray icons over.
xmobarSB :: StatusBarConfig
xmobarSB = statusBarGeneric "xmobar" $ xmonadPropLog . centerField . words =<< dynamicLogString barPP
  where
    centerField [] = error "centerField: empty list"
    centerField (x:xs) = printf "%s %s %s" (concat xs) x (concat xs)

logHook :: X ()
logHook = do
  avoidHiddenFocus
  lastTileLogHook -- after avoidHiddenFocus, so never a hidden window
  updatePointer (0.5, 0.5) (0.5, 0.5)
  removeWhenEmpty ["gimp", "mpv", "osu"]
  avoidWorkspaces ["NSP"]

avoidWorkspaces :: [WorkspaceId] -> X ()
avoidWorkspaces wss = withWorkspace $ \ws ->
  when (W.tag ws `elem` wss) $
    DO.withNthWorkspace' (filter (`notElem` wss)) W.greedyView 0

removeWhenEmpty :: [WorkspaceId] -> X ()
removeWhenEmpty wss = withWorkspace $ \ws ->
  when (isNothing (W.stack ws) && W.tag ws `elem` wss) $
    DW.removeWorkspaceByTag $ W.tag ws

withWorkspace :: (WindowSpace -> X a) -> X a
withWorkspace = (gets (W.workspace . W.current . windowset) >>=)
