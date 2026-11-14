module Config.Bindings (keyBindings, mouseBindings, removedBindings) where

import XMonad hiding (mouseResizeWindow, mouseBindings)
import XMonad.Actions.CopyWindow (copy, kill1)
import XMonad.Actions.CycleWS
import XMonad.Actions.Fzfmenu
import XMonad.Actions.DynamicWorkspaceOrder (getSortByOrder)
import XMonad.Actions.FlexibleResize (mouseResizeWindow)
import XMonad.Actions.FloatKeys (keysMoveWindowTo)
import XMonad.Actions.Hidden
import XMonad.Actions.PhysicalScreens
import XMonad.Hooks.LastTile (windowsRefocusing)
import XMonad.Layout.BoringWindows (focusDown, focusUp)

import qualified XMonad.StackSet as W

import Config.Scratchpads (toggleScratchpad)

keyBindings :: [(String, X ())]
keyBindings =
  [ ("M-<Return>", ask >>= spawn . terminal . config)
  , ("M-j", focusDown)
  , ("M-k", focusUp)
  , ("M-<R>", moveTo Next (WSIs . return $ (/= "NSP") . W.tag))
  , ("M-<L>", moveTo Prev (WSIs . return $ (/= "NSP") . W.tag))
  , ("M-C-t", withFocused addWindowTag)
  , ("M-S-t", withFocused removeWindowTag)
  , ("M-a", selectWindow)
  , ("M-\\", selectWorkspace)
  , ("M-S-\\", renameWorkspace)
  , ("M-M1-\\", removeWorkspaceIfEmpty)
  , ("M-M1-h", withFocused hideWindow)
  , ("M-M1-j", withFocused $ swapWithHidden L)
  , ("M-M1-k", withFocused $ swapWithHidden R)
  , ("M-M1-l", withLastHidden unhideWindow)
  , ("M-[", toggleScratchpad "terminal")
  , ("M-]", toggleScratchpad "terminal")
  , ("M-<Page_Up>", toggleScratchpad "volume-mixer")
  , ("M-<Page_Down>", toggleScratchpad "musicplayer")
  , ("M-C-y", withFocused copyToWorkspace)
  , ("M-<Backspace>", kill1)
  , ("M-S-y", withFocused $ moveToWorkspace)
  , ("M-M1-c", withFocused $ keysMoveWindowTo (681,392) (1/2,1/2))
  ] ++ [ ("M-" ++ show n, withNthWorkspace notNSP (windows . W.view) (n - 1))
         | n <- [1..9] ]
    ++ [ ("M-C-" ++ show n, withNthWorkspace notNSP (windows . copy) (n - 1))
         | n <- [1..9] ]
    ++ [ ("M-S-" ++ show n, withNthWorkspace notNSP (windowsRefocusing . W.shift) (n - 1))
         | n <- [1..9] ]
    ++ [ ("M-" ++ key, viewScreen def sc)
         | (key, sc) <- zip ["w", "e", "r"] [0..] ]
    ++ [ ("M-S-" ++ key, sendToScreen def sc)
         | (key, sc) <- zip ["w", "e", "r"] [0..] ]

removedBindings :: [String]
removedBindings = [ "M-p", "M-S-r" ]

mouseBindings :: [((ButtonMask, Button), Window -> X ())]
mouseBindings = [((mod4Mask, button3), \w -> focus w >> mouseResizeWindow w)]

notNSP :: [WorkspaceId] -> [WorkspaceId]
notNSP = filter (/= "NSP")

-- | DynamicWorkspaceOrder's 'withNthWorkspace'' for jobs in 'X'.
withNthWorkspace :: ([WorkspaceId] -> [WorkspaceId]) -> (WorkspaceId -> X ()) -> Int -> X ()
withNthWorkspace tr job n = do
  sort <- getSortByOrder
  tags <- gets $ tr . map W.tag . sort . W.workspaces . windowset
  mapM_ job . take 1 $ drop n tags
