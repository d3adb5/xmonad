-- | EWMH fullscreen that puts windows back where they came from: floats to
-- their rectangle, tiles into the tiling. Windows mapped with the state
-- already set (Qt, mpv --fs) never send the message 'ewmhFullscreen' waits
-- for, so they are handled at manage time.
module XMonad.Hooks.Fullscreen (returningFullscreen, initialFullscreen) where

import XMonad
import XMonad.Hooks.EwmhDesktops (ewmhFullscreen, setEwmhFullscreenHooks)
import XMonad.Hooks.ManageHelpers (doFullFloat, doRectFloat, doSink, isFullscreen)

import qualified XMonad.StackSet as W
import qualified XMonad.Util.ExtensibleState as XS

import Data.Map.Strict (Map)
import Data.Monoid (appEndo)
import qualified Data.Map.Strict as M

-- | Rectangles of the floats currently fullscreen.
newtype Origins = Origins (Map Window W.RationalRect) deriving (Read, Show)

instance ExtensionClass Origins where
  initialValue = Origins M.empty
  extensionType = PersistentExtension

-- | 'ewmhFullscreen' with hooks that remember and restore.
returningFullscreen :: XConfig a -> XConfig a
returningFullscreen = ewmhFullscreen . setEwmhFullscreenHooks (enterFrom id) leave

-- | Fullscreen windows mapped with the state set, from wherever the given
-- manage hook places them.
initialFullscreen :: ManageHook -> ManageHook
initialFullscreen mh = mh >>= \place ->
  (<> place) <$> (isFullscreen --> enterFrom (appEndo place))

-- | Fullscreen the window, remembering the float it leaves behind in the
-- window set as @place@ has it. Raised past unmanaged windows too.
enterFrom :: (WindowSet -> WindowSet) -> ManageHook
enterFrom place = ask >>= \w -> do
  liftX $ do
    gets (M.lookup w . W.floating . place . windowset) >>= (`whenJust` remember w)
    withDisplay $ \d -> io (raiseWindow d w)
  doFullFloat

leave :: ManageHook
leave = ask >>= \w -> liftX (recall w) >>= maybe doSink doRectFloat

-- | Store the rectangle, dropping entries of windows since gone.
remember :: Window -> W.RationalRect -> X ()
remember w r = withWindowSet $ \s -> XS.modify $ \(Origins m) ->
  Origins . M.insert w r $ M.filterWithKey (const . (`W.member` s)) m

recall :: Window -> X (Maybe W.RationalRect)
recall w = XS.gets (\(Origins m) -> M.lookup w m)
  <* XS.modify (\(Origins m) -> Origins (M.delete w m))
