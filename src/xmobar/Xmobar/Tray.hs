{-# LANGUAGE RecordWildCards #-}
--------------------------------------------------------------------------------
-- |
-- A system tray for xmobar, hosting XEmbed icons and StatusNotifierItems.
--
-- The plugin's output reserves room for its icons, marked by a line one shade
-- off the background along the padding row above them. Whenever the bar is
-- repainted, the tray finds that line and places its window over the room,
-- so it can sit anywhere in the template:
--
-- > commands = [ Run $ Tray def { trayBackground = "#1d1f21" }, ... ]
-- > template = "... }{ %tray% ..."
--
-- 'withTray' fills in the bar's properties and adds the command itself:
--
-- > main = xmobar . withTray def $ defaultConfig { ... }
--
-- Holding Alt, drag an icon to move it. The order of icons is remembered.
--------------------------------------------------------------------------------

module Xmobar.Tray
  ( Tray(..)
  , TrayConfig(..)
  , MenuStyle(..)
  , IconInfo(..)
  , Protocol(..)
  , Status(..)
  , Gravity(..)
  , withTray
  , def
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent (forkIO, threadWaitReadSTM)
import Control.Concurrent.STM
import Control.Exception (IOException, SomeAsyncException, SomeException, finally, fromException, handle, throwIO, try)
import Control.Monad (forM_, forever, mfilter, void, when)
import Control.Monad.Extra (unlessM, whenJust, whenJustM, whenM)
import Control.Monad.Reader
import Control.Monad.State
import Data.Bits (xor, (.&.), (.|.))
import Data.Default (def)
import Data.List (find, findIndex, isInfixOf, partition)
import Data.Maybe (fromMaybe, isJust)
import DBus.Client (Client, disconnect)
import Foreign (alloca)
import Graphics.X11.Xlib hiding (Protocol, Status)
import Graphics.X11.Xlib.Extras
import System.Directory (XdgDirectory(..), getXdgDirectory)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Types (Fd(..))
import Text.Printf (printf)
import Xmobar (Border(..), Config(..), Exec(alias, start), Runnable(..))

import Xmobar.Tray.Icon (RGB, rasterize)
import Xmobar.Tray.Menu
import Xmobar.Tray.Order
import Xmobar.Tray.SNI
import Xmobar.Tray.Types
import Xmobar.Tray.X11

-- | The tray plugin, aliased @tray@ in the template.
newtype Tray = Tray TrayConfig

instance Show Tray where
  show = const "Tray"

instance Read Tray where
  readsPrec = const (const [])

instance Exec Tray where
  alias = const "tray"
  start (Tray cfg) = runTray cfg

-- | Add a tray to a configuration, matching the bar's background and border.
-- Unless set, new icons appear away from the edge the tray's section is
-- aligned to.
withTray :: TrayConfig -> Config -> Config
withTray cfg c = c { commands = Run (Tray cfg') : commands c }
  where cfg' = cfg { trayBackground  = bgColor c
                   , trayBorder      = border c
                   , trayBorderWidth = borderWidth c
                   , trayGravity     = trayGravity cfg <|> sectionGravity c }

sectionGravity :: Config -> Maybe Gravity
sectionGravity c = (\i -> if i == 2 then West else East) <$> findIndex (token `isInfixOf`) sections
  where token = sepChar c ++ "tray" ++ sepChar c
        t = template c
        sections = case if length (alignSep c) == 2 then alignSep c else "}{" of
          [l, r] | (left, _ : rest) <- break (== l) t, (center, _ : right) <- break (== r) rest
                 -> [left, center, right]
          _ -> [t]

data Env = Env
  { config     :: TrayConfig
  , display    :: Display
  , atoms      :: Atoms
  , bar        :: Window
  , tray       :: Window
  , slotSize   :: Int
  , slotTop    :: Int
  , markerRow  :: Int
  , marker     :: (Pixel, String)
  , background :: (Pixel, RGB)
  , damage     :: (EventType, IO ())
  , mailbox    :: TQueue (ItemRef, Maybe Item)
  , output     :: String -> IO ()
  , host       :: Maybe Client
  , menus      :: Maybe Menus
  , statePath  :: FilePath
  }

data Key = Embedded Window | Notifier ItemRef deriving Eq

data Icon = Icon
  { iconKey    :: Key
  , iconInfo   :: IconInfo
  , iconFrame  :: Window
  , iconMapped :: Bool
  , iconItem   :: Maybe Item
  }

data TrayState = TrayState
  { icons     :: [Icon]
  , order     :: [String]
  , dragging  :: Maybe Window
  , placement :: Maybe (Int, Int)
  }

type T = ReaderT Env (StateT TrayState IO)

runTray :: TrayConfig -> (String -> IO ()) -> IO ()
runTray cfg out = handle complain $ do
  xSetErrorHandler
  d <- openDisplay ""
  as <- internAtoms d
  b <- maybe (fail "bar window not found") pure =<< findBar d as
  height <- fromIntegral . wa_height <$> getWindowAttributes d b
  let (top, bottom) = borderExtent (trayBorder cfg) (trayBorderWidth cfg)
      pad = trayPadding cfg
      size = fromMaybe (height - top - bottom - 2 * pad) (trayIconSize cfg)
      colormap = defaultColormap d (defaultScreen d)
  (bg, _) <- allocNamedColor d colormap (trayBackground cfg)
  shade <- allocColor d colormap bg { color_blue = color_blue bg `xor` 0x0101 }
  t <- createSimpleWindow d b 0 (fromIntegral (top + pad)) (fromIntegral size) (fromIntegral size) 0 0 (color_pixel bg)
  selectInput d t propertyChangeMask
  acquireSelection d t size
  dmg <- maybe (fail "the DAMAGE extension is missing") pure =<< watchDamage d b
  queue <- newTQueueIO
  client <- try (startHost size (trayIconTheme cfg) (curry $ atomically . writeTQueue queue))
  either complain (const (pure ())) client
  css <- maybe (getXdgDirectory XdgConfig ("xmobar" </> "tray-menu.css")) pure (trayMenuCss cfg)
  gtk <- startMenus (trayMenuStyle cfg) css
  path <- maybe (getXdgDirectory XdgState ("xmobar" </> "tray")) pure (trayStateFile cfg)
  remembered <- loadOrder path
  let env = Env
        { config     = cfg
        , display    = d
        , atoms      = as
        , bar        = b
        , tray       = t
        , slotSize   = size
        , slotTop    = top + pad
        , markerRow  = max 0 (top + pad - 1)
        , marker     = (color_pixel shade, hex (rgb shade))
        , background = (color_pixel bg, rgb bg)
        , damage     = dmg
        , mailbox    = queue
        , output     = out
        , host       = either (const Nothing) Just client
        , menus      = gtk
        , statePath  = path
        }
  evalStateT (runReaderT (relayout >> forever step) env) (TrayState [] remembered Nothing Nothing)
    `finally` (yieldClients d t >> either (const (pure ())) disconnect client)

-- | Report a failure, letting cancellation through.
complain :: SomeException -> IO ()
complain e
  | isJust (fromException e :: Maybe SomeAsyncException) = throwIO e
  | otherwise = hPutStrLn stderr ("xmobar tray: " ++ show e)

rgb :: Color -> RGB
rgb c = (byte (color_red c), byte (color_green c), byte (color_blue c))
  where byte = (`div` 257) . fromIntegral

hex :: RGB -> String
hex (r, g, b) = printf "#%02x%02x%02x" r g b

borderExtent :: Border -> Int -> (Int, Int)
borderExtent b w = case b of
  NoBorder   -> (0, 0)
  TopB       -> (w, 0)
  TopBM m    -> (w + m, 0)
  BottomB    -> (0, w)
  BottomBM m -> (0, w + m)
  FullB      -> (w, w)
  FullBM m   -> (w + m, w + m)

-- | Handle pending X events, then wait for more or for an SNI update.
step :: T ()
step = do
  Env {..} <- ask
  drainEvents
  (ready, done) <- liftIO . threadWaitReadSTM . Fd $ connectionNumber display
  update' <- liftIO $ atomically (Just <$> readTQueue mailbox <|> Nothing <$ ready) <* done
  whenJust update' $ guarded . uncurry itemChanged

drainEvents :: T ()
drainEvents = do
  d <- asks display
  whenM ((> 0) <$> liftIO (pending d)) $ do
    guarded . handleEvent =<< liftIO (allocaXEvent $ \e -> nextEvent d e >> getEvent e)
    drainEvents

-- | Run an action, reporting its failure instead of letting it end the tray.
guarded :: T () -> T ()
guarded act = do
  env <- ask
  result <- liftIO . try . runStateT (runReaderT act env) =<< get
  either (liftIO . complain) (put . snd) result

handleEvent :: Event -> T ()
handleEvent ev = do
  Env {..} <- ask
  case ev of
    _ | ev_event_type ev == fst damage -> liftIO (snd damage) >> place
    ClientMessageEvent { ev_message_type = m, ev_data = _ : 0 : w : _ }
      | m == atomOpcode atoms -> dock (fromIntegral w)
    DestroyWindowEvent { ev_window = w } -> forget (Embedded w)
    PropertyEvent { ev_window = w, ev_atom = a }
      | a == atomXEmbedInfo atoms -> remap w
    ConfigureEvent { ev_window = w, ev_width = width, ev_height = height }
      | fromIntegral width /= slotSize || fromIntegral height /= slotSize -> conform w
    AnyEvent { ev_event_type = t, ev_window = w }
      | t == reparentNotify -> reparented w
    ButtonEvent { ev_event_type = t }
      | t == buttonPress -> press ev
      | t == buttonRelease -> release ev
    MotionEvent { ev_x = x } -> dragTo (fromIntegral x)
    _ -> pure ()

findIcon :: Key -> T (Maybe Icon)
findIcon key = gets (find ((== key) . iconKey) . icons)

attempt :: IO a -> IO (Maybe a)
attempt = fmap (either (const Nothing :: IOException -> Maybe a) Just) . try

-- | Embed an XEmbed client in a new frame, unless it vanished already.
dock :: Window -> T ()
dock w = unlessM (isJust <$> findIcon (Embedded w)) $ do
  Env {..} <- ask
  liftIO $ selectInput display w (structureNotifyMask .|. propertyChangeMask)
  whenM (liftIO $ (/= 0) <$> alloca (xGetWindowAttributes display w)) $ do
    frame <- newFrame
    mapped <- liftIO $ do
      reparentWindow display w frame 0 0
      resizeWindow display w (fromIntegral slotSize) (fromIntegral slotSize)
      embedNotify display atoms w frame
      xembedMapped display atoms w
    liftIO $ when mapped (mapWindow display w)
    info <- liftIO (embeddedInfo display w)
    addIcon (Icon (Embedded w) info frame mapped Nothing)

newFrame :: T Window
newFrame = do
  Env {..} <- ask
  let side = fromIntegral slotSize
  liftIO $ do
    frame <- createSimpleWindow display tray 0 0 side side 0 0 (fst background)
    grabDrag display frame
    pure frame

-- | Follow changes to the @_XEMBED_INFO@ mapped flag.
remap :: Window -> T ()
remap w = whenJustM (findIcon (Embedded w)) $ \icon -> do
  Env {..} <- ask
  mapped <- liftIO $ xembedMapped display atoms w
  liftIO $ (if mapped then mapWindow else unmapWindow) display w
  replace icon { iconMapped = mapped }

-- | Keep embedded clients at the slot size.
conform :: Window -> T ()
conform w = whenM (isJust <$> findIcon (Embedded w)) $ do
  Env {..} <- ask
  liftIO $ resizeWindow display w (fromIntegral slotSize) (fromIntegral slotSize)

-- | Forget a client reparented away from its frame.
reparented :: Window -> T ()
reparented w = whenJustM (findIcon (Embedded w)) $ \icon -> do
  d <- asks display
  parent <- liftIO . attempt $ (\(_, p, _) -> p) <$> queryTree d w
  when (parent /= Just (iconFrame icon)) $ forget (Embedded w)

itemChanged :: ItemRef -> Maybe Item -> T ()
itemChanged ref Nothing = forget (Notifier ref)
itemChanged ref@(ItemRef bus _) (Just item) = do
  whenJustM (asks menus) $ \m -> liftIO . mapM_ (prepareMenu m bus) $ itemMenu item
  existing <- findIcon (Notifier ref)
  frame <- maybe clickableFrame (pure . iconFrame) existing
  paintItem frame item
  let icon = Icon (Notifier ref) (itemInfo item) frame True (Just item)
  maybe (addIcon icon) (const (replace icon)) existing
  where clickableFrame = do
          frame <- newFrame
          d <- asks display
          frame <$ liftIO (selectInput d frame (buttonPressMask .|. buttonReleaseMask))

paintItem :: Window -> Item -> T ()
paintItem frame item = do
  Env {..} <- ask
  liftIO $ case itemPicture item of
    Just picture -> paint display frame slotSize (rasterize slotSize (snd background) picture)
    Nothing -> setWindowBackground display frame (fst background) >> clearWindow display frame

-- | Place a new icon according to the remembered order.
addIcon :: Icon -> T ()
addIcon icon = do
  Env {..} <- ask
  st <- get
  let rank info = findIndex ($ info) (trayOrder config)
      gravity = fromMaybe West (trayGravity config)
      order' = remember gravity rank (map iconInfo (icons st)) (iconInfo icon) (order st)
  put st { icons = arrange (iconClass . iconInfo) order' (icons st ++ [icon]), order = order' }
  when (order' /= order st) . liftIO $ saveOrder statePath order'
  relayout

replace :: Icon -> T ()
replace icon = do
  modify $ \s -> s { icons = map (\i -> if iconKey i == iconKey icon then icon else i) (icons s) }
  relayout

forget :: Key -> T ()
forget key = whenJustM (findIcon key) $ \icon -> do
  Env {..} <- ask
  modify $ \s -> s { icons = filter ((/= key) . iconKey) (icons s) }
  liftIO $ destroyWindow display (iconFrame icon)
  case (menus, key, iconItem icon >>= itemMenu) of
    (Just m, Notifier (ItemRef bus _), Just path) -> liftIO $ dropMenu m bus path
    _ -> pure ()
  relayout

visible :: TrayConfig -> Icon -> Bool
visible cfg icon = iconMapped icon && not (trayIgnore cfg (iconInfo icon))

-- | Lay out visible icons in slots and reserve room for them in the bar.
relayout :: T ()
relayout = do
  env@Env {..} <- ask
  (shown, hidden) <- gets (partition (visible config) . icons)
  liftIO $ do
    forM_ (zip [0 ..] shown) $ \(k, icon) -> do
      moveWindow display (iconFrame icon) (fromIntegral $ k * (slotSize + traySlotGap config)) 0
      mapWindow display (iconFrame icon)
    mapM_ (unmapWindow display . iconFrame) hidden
    output (placeholder env (length shown))

placeholder :: Env -> Int -> String
placeholder Env {..} n
  | n == 0 = ""
  | otherwise = printf "<box type=Top width=1 mt=%d color=%s><hspace=%d/></box>" markerRow (snd marker) width
  where width = n * slotSize + (n - 1) * traySlotGap config + 2 * trayMargin config

-- | Move the tray over the room the bar last reserved for it.
place :: T ()
place = do
  Env {..} <- ask
  run <- liftIO $ markerRun display bar markerRow (fst marker)
  let margin = trayMargin config
      room = mfilter ((> 0) . snd) $ (\(x, w) -> (x + margin, w - 2 * margin)) <$> run
  previous <- gets placement
  when (room /= previous) $ do
    modify $ \s -> s { placement = room }
    liftIO $ case room of
      Nothing -> unmapWindow display tray
      Just (x, w) -> do
        moveResizeWindow display tray (fromIntegral x) (fromIntegral slotTop) (fromIntegral w) (fromIntegral slotSize)
        mapWindow display tray

press :: Event -> T ()
press ev = when (ev_button ev == button1 && ev_state ev .&. mod1Mask /= 0) $
  modify $ \s -> s { dragging = Just (ev_window ev) }

-- | End a drag, or click an SNI item released over.
release :: Event -> T ()
release ev = gets dragging >>= maybe click (const finishDrag)
  where click = do
          Env {..} <- ask
          let over = all (\c -> c >= 0 && fromIntegral c < slotSize) [ev_x ev, ev_y ev]
          found <- gets (find ((== ev_window ev) . iconFrame) . icons)
          case (host, found) of
            (Just client, Just Icon { iconKey = Notifier ref, iconItem = Just item }) | over -> liftIO $ do
              (_, x, y, _) <- translateCoordinates display (ev_window ev) (defaultRootWindow display) 0 0
              let showMenu = maybe (\_ _ -> pure ()) (`popupMenu` (fromIntegral x, fromIntegral y, slotSize, slotSize)) menus
              void . forkIO $ clickItem client showMenu ref item (fromIntegral (ev_button ev))
                (fromIntegral (ev_x_root ev), fromIntegral (ev_y_root ev))
            _ -> pure ()

-- | Follow the pointer, at a horizontal offset from the dragged frame.
dragTo :: Int -> T ()
dragTo x = whenJustM (gets dragging) $ \frame -> do
  Env {..} <- ask
  let pitch = slotSize + traySlotGap config
  current <- gets (fromMaybe 0 . findIndex ((== frame) . iconFrame) . filter (visible config) . icons)
  modify $ \s -> s { icons = moveToSlot (visible config) ((current * pitch + x) `div` pitch) frame (icons s) }
  relayout

finishDrag :: T ()
finishDrag = do
  path <- asks statePath
  modify $ \s -> s { dragging = Nothing, order = reorder (map (iconClass . iconInfo) (icons s)) (order s) }
  liftIO . saveOrder path =<< gets order

-- | Move the icon in a frame to a slot among the icons passing a predicate.
moveToSlot :: (Icon -> Bool) -> Int -> Window -> [Icon] -> [Icon]
moveToSlot shown slot frame icons' = maybe icons' moved (find ((== frame) . iconFrame) icons')
  where rest = filter ((/= frame) . iconFrame) icons'
        moved icon = case drop (max 0 slot) (filter shown rest) of
          next : _ -> let (a, b) = break ((== iconFrame next) . iconFrame) rest in a ++ icon : b
          [] -> rest ++ [icon]
