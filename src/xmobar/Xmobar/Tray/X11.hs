{-# LANGUAGE ForeignFunctionInterface #-}
--------------------------------------------------------------------------------
-- |
-- X11 plumbing for the tray: the system tray selection, XEmbed messages,
-- damage tracking and pixel transfers to and from windows.
--------------------------------------------------------------------------------

module Xmobar.Tray.X11
  ( Atoms(..)
  , internAtoms
  , findBar
  , acquireSelection
  , embedNotify
  , xembedMapped
  , embeddedInfo
  , yieldClients
  , grabDrag
  , watchDamage
  , markerRun
  , paint
  ) where

import Control.Exception (bracket)
import Control.Monad (forM_, when)
import Control.Monad.Extra (findM)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromMaybe)
import Foreign
import Foreign.C.Types
import Graphics.X11.Xlib
import Graphics.X11.Xlib.Extras
import Graphics.X11.Xlib.Types (Image(..))
import Data.Ord (comparing)
import Safe (maximumByMay)
import System.Posix.Process (getProcessID)

import Xmobar.Tray.Types

foreign import ccall unsafe "XDamageQueryExtension"
  xDamageQueryExtension :: Display -> Ptr CInt -> Ptr CInt -> IO CInt
foreign import ccall unsafe "XDamageCreate"
  xDamageCreate :: Display -> Drawable -> CInt -> IO XID
foreign import ccall unsafe "XDamageSubtract"
  xDamageSubtract :: Display -> XID -> XID -> XID -> IO ()

data Atoms = Atoms
  { atomOpcode     :: Atom
  , atomXEmbed     :: Atom
  , atomXEmbedInfo :: Atom
  , atomPid        :: Atom
  }

internAtoms :: Display -> IO Atoms
internAtoms d = Atoms <$> intern "_NET_SYSTEM_TRAY_OPCODE" <*> intern "_XEMBED"
                      <*> intern "_XEMBED_INFO" <*> intern "_NET_WM_PID"
  where intern n = internAtom d n False

-- | The bar window created by this very process.
findBar :: Display -> Atoms -> IO (Maybe Window)
findBar d atoms = do
  pid <- fromIntegral <$> getProcessID
  (_, _, children) <- queryTree d (defaultRootWindow d)
  findM (fmap (== Just [pid]) . getWindowProperty32 d (atomPid atoms)) children

-- | Become the system tray of the default screen, announcing it as a manager.
acquireSelection :: Display -> Window -> Int -> IO ()
acquireSelection d w size = do
  [selection, manager, orientation, visual, iconSize, padding, stamp] <- mapM (\n -> internAtom d n False)
    [ "_NET_SYSTEM_TRAY_S" ++ show (defaultScreen d), "MANAGER", "_NET_SYSTEM_TRAY_ORIENTATION"
    , "_NET_SYSTEM_TRAY_VISUAL", "_NET_SYSTEM_TRAY_ICON_SIZE", "_NET_SYSTEM_TRAY_PADDING"
    , "_XMOBAR_TRAY_TIMESTAMP" ]
  let cardinal a = changeProperty32 d w a cARDINAL propModeReplace . pure
  cardinal orientation 0
  cardinal iconSize (fromIntegral size)
  cardinal padding 0
  visualID <- visualIDFromVisual $ defaultVisual d (defaultScreen d)
  changeProperty32 d w visual vISUALID propModeReplace [fromIntegral visualID]
  time <- serverTime d w stamp
  xSetSelectionOwner d selection w time
  owner <- xGetSelectionOwner d selection
  when (owner == w) $ allocaXEvent $ \e -> do
    let root = defaultRootWindow d
    setEventType e clientMessage
    setClientMessageEvent' e root manager 32 [fromIntegral time, fromIntegral selection, fromIntegral w, 0, 0]
    sendEvent d root False structureNotifyMask e

-- | Current server time, through a no-op property change.
serverTime :: Display -> Window -> Atom -> IO Time
serverTime d w a = allocaXEvent $ \e -> do
  changeProperty8 d w a a propModeAppend []
  windowEvent d w propertyChangeMask e
  ev_time <$> getEvent e

-- | Tell a client it is now embedded in a frame.
embedNotify :: Display -> Atoms -> Window -> Window -> IO ()
embedNotify d atoms client frame = allocaXEvent $ \e -> do
  setEventType e clientMessage
  setClientMessageEvent' e client (atomXEmbed atoms) 32 [0, 0, 0, fromIntegral frame, 0]
  sendEvent d client False noEventMask e

-- | Whether an XEmbed client asks to be mapped. Legacy clients always are.
xembedMapped :: Display -> Atoms -> Window -> IO Bool
xembedMapped d atoms w = maybe True (all (`testBit` 0) . take 1 . drop 1)
  <$> getWindowProperty32 d (atomXEmbedInfo atoms) w

embeddedInfo :: Display -> Window -> IO IconInfo
embeddedInfo d w = IconInfo XEmbed <$> (resClass <$> getClassHint d w)
                                   <*> (fromMaybe "" <$> fetchName d w) <*> pure Active

-- | Hand embedded clients back to the root window, hidden, for the next tray.
yieldClients :: Display -> Window -> IO ()
yieldClients d tray = do
  (_, _, frames) <- queryTree d tray
  clients <- concat <$> mapM (fmap (\(_, _, cs) -> cs) . queryTree d) frames
  forM_ clients $ \c -> unmapWindow d c >> reparentWindow d c (defaultRootWindow d) 0 0
  sync d False

-- | Let the pointer drag a frame while holding Alt, regardless of locks.
grabDrag :: Display -> Window -> IO ()
grabDrag d w = forM_ [0, lockMask, mod2Mask, lockMask .|. mod2Mask] $ \locks ->
  grabButton d button1 (mod1Mask .|. locks) w False dragMask grabModeAsync grabModeAsync none none
  where dragMask = buttonPressMask .|. buttonReleaseMask .|. buttonMotionMask

-- | Report damage to a window as events of the returned type, each to be
-- acknowledged through the returned action before the next one arrives.
watchDamage :: Display -> Window -> IO (Maybe (EventType, IO ()))
watchDamage d w = alloca $ \base -> alloca $ \err -> do
  supported <- (/= 0) <$> xDamageQueryExtension d base err
  if not supported then pure Nothing else do
    damage <- xDamageCreate d w 3
    event <- fromIntegral <$> peek base
    pure $ Just (event, xDamageSubtract d damage none none)

-- | Start and length of the longest run of a pixel along a row of a window.
markerRun :: Display -> Window -> Int -> Pixel -> IO (Maybe (Int, Int))
markerRun d w row pixel = do
  attrs <- getWindowAttributes d w
  let width = wa_width attrs
      readable = wa_map_state attrs == waIsViewable && row < fromIntegral (wa_height attrs)
      readRow img@(Image p)
        | p == nullPtr = pure []
        | otherwise = mapM (\x -> pure $! getPixel img x 0) [0 .. width - 1]
  pixels <- if not readable then pure [] else
    bracket (getImage d w 0 (fromIntegral row) (fromIntegral width) 1 (complement 0) zPixmap) release readRow
  pure . longest $ map (== fromIntegral pixel) pixels
  where release img@(Image p) = when (p /= nullPtr) (destroyImage img)
        longest = maximumByMay (comparing snd) . map run . filter (snd . NE.head) . NE.groupWith snd . zip [0 ..]
        run g = (fst (NE.head g), length g)

-- | Set a square of pixels as the background of a window.
paint :: Display -> Window -> Int -> [Word32] -> IO ()
paint d w size pixels = do
  let screen = defaultScreen d
      depth = defaultDepth d screen
      side = fromIntegral size
  buffer <- newArray pixels
  image <- createImage d (defaultVisual d screen) depth zPixmap 0 (castPtr buffer) side side 32 0
  pixmap <- createPixmap d w side side depth
  gc <- createGC d pixmap
  putImage d pixmap gc image 0 0 0 0 side side
  freeGC d gc
  destroyImage image
  setWindowBackgroundPixmap d w pixmap
  freePixmap d pixmap
  clearWindow d w
