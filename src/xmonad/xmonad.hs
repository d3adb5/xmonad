import XMonad
import XMonad.Actions.Hidden (unhideWindow)
import XMonad.Hooks.EwmhDesktops (ewmh, setEwmhActivateHook)
import XMonad.Hooks.Fullscreen (returningFullscreen)
import XMonad.Hooks.ManageDocks (docks)
import XMonad.Hooks.ManageHelpers (doFocus)
import XMonad.Hooks.StatusBar (withSB)
import XMonad.Util.EZConfig

import qualified Config.Bindings as BD
import qualified Config.Dimensions as D
import qualified Config.HandleEventHook as HEH
import qualified Config.Layouts as LY
import qualified Config.LogHook as LH
import qualified Config.ManageHook as MH
import qualified Config.StartupHook as SH

main :: IO ()
main = xmonad . returningFullscreen . focusOnActivate . ewmh . docks . withSB LH.xmobarSB $ def
  { terminal           = "st -e tmux"
  , focusFollowsMouse  = True
  , focusedBorderColor = "#a54242"
  , normalBorderColor  = "#656565"
  , modMask            = mod4Mask
  , workspaces         = ["main", "more"]
  , borderWidth        = D.borderWidth
  , startupHook        = SH.startupHook
  , logHook            = LH.logHook
  , manageHook         = MH.manageHook
  , handleEventHook    = HEH.handleEventHook
  , layoutHook         = LY.layoutHook
  }
  `additionalKeysP`         BD.keyBindings
  `additionalMouseBindings` BD.mouseBindings
  `removeKeysP`             BD.removedBindings

focusOnActivate :: XConfig l -> XConfig l
focusOnActivate = setEwmhActivateHook focusHook
  where focusHook = ask >>= liftX . unhideWindow >> doFocus

-- vim: set ts=2 sw=2 et :
