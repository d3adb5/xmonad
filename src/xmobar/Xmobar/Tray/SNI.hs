{-# LANGUAGE OverloadedStrings, ScopedTypeVariables, TupleSections #-}
--------------------------------------------------------------------------------
-- |
-- StatusNotifierItem support: a host that tracks items through the watcher,
-- serving as the watcher itself when none runs, and forwards clicks to them.
--------------------------------------------------------------------------------

module Xmobar.Tray.SNI
  ( ItemRef(..)
  , Item(..)
  , startHost
  , clickItem
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
import Control.Monad (mfilter, unless, void, when, (<=<))
import Control.Monad.Extra (firstJustM, whenJust, whenM)
import Data.Either (fromRight, isRight)
import Data.Int (Int32)
import Data.List (isPrefixOf, partition)
import qualified Data.Map as M
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import DBus
import DBus.Client
import System.Posix.Process (getProcessID)
import Text.Read (readMaybe)

import Xmobar.Tray.Icon
import Xmobar.Tray.Types

-- | Where an item lives on the bus.
data ItemRef = ItemRef BusName ObjectPath deriving (Eq, Ord, Show)

-- | The parts of an item the tray cares about.
data Item = Item
  { itemInfo    :: IconInfo
  , itemMenu    :: Maybe ObjectPath
  , itemIsMenu  :: Bool
  , itemPicture :: Maybe Picture
  }

watcherBus :: BusName
watcherBus = "org.kde.StatusNotifierWatcher"

watcherPath :: ObjectPath
watcherPath = "/StatusNotifierWatcher"

watcherInterface, itemInterface :: InterfaceName
watcherInterface = "org.kde.StatusNotifierWatcher"
itemInterface = "org.kde.StatusNotifierItem"

prop :: IsValue a => a -> String -> M.Map String Variant -> a
prop fallback key = fromMaybe fallback . prop' key

prop' :: IsValue a => String -> M.Map String Variant -> Maybe a
prop' key = fromVariant <=< M.lookup key

-- | Track items on the session bus, reporting each change, or 'Nothing' once
-- an item is gone. Icons are loaded for the given size and theme.
startHost :: Int -> String -> (ItemRef -> Maybe Item -> IO ()) -> IO Client
startHost size theme report = do
  client <- connectSession
  serveWatcher client
  _ <- requestName client watcherBus [nameDoNotQueue]
  known <- newMVar M.empty
  let refresh ref = void . forkIO $ fetchItem client size theme ref >>= report ref
      track reg = whenJust (parseRegistration reg) $ \(bus, path) -> do
        ref <- flip ItemRef path <$> uniqueName client bus
        modifyMVar_ known (pure . M.insert reg ref)
        refresh ref
      untrack reg = modifyMVar_ known $ \m -> M.delete reg m <$ mapM_ (`report` Nothing) (M.lookup reg m)
      onWatcher member f = addMatch client
        matchAny { matchInterface = Just watcherInterface, matchMember = Just member }
        (mapM_ f . mapMaybe fromVariant . signalBody)
  _ <- onWatcher "StatusNotifierItemRegistered" track
  _ <- onWatcher "StatusNotifierItemUnregistered" untrack
  _ <- addMatch client matchAny { matchInterface = Just itemInterface } $ \s ->
    whenJust (flip ItemRef (signalPath s) <$> signalSender s) $ \ref ->
      when (signalMember s /= "NewToolTip") . whenM (elem ref . M.elems <$> readMVar known) $ refresh ref
  host <- ("org.kde.StatusNotifierHost-" ++) . show <$> getProcessID
  _ <- requestName client (busName_ host) []
  _ <- call client (watcherCall "RegisterStatusNotifierHost") { methodCallBody = [toVariant host] }
  mapM_ track . fromRight [] =<< getPropertyValue client (watcherCall "RegisteredStatusNotifierItems")
  pure client
  where watcherCall member = (methodCall watcherPath watcherInterface member)
          { methodCallDestination = Just watcherBus }

-- | Export the watcher interface. Unless this connection owns the watcher's
-- name, nobody registers through it and it stays inert.
serveWatcher :: Client -> IO ()
serveWatcher client = do
  items <- newMVar []
  let notify member body = emit client (signal watcherPath watcherInterface member) { signalBody = body }
      register msg service = do
        let reg = registration msg service
        new <- modifyMVar items $ \is -> pure (if reg `elem` is then (is, False) else (is ++ [reg], True))
        when new $ notify "StatusNotifierItemRegistered" [toVariant reg]
      vanish name = do
        gone <- modifyMVar items (pure . partition ((/= Just name) . fmap fst . parseRegistration))
        mapM_ (notify "StatusNotifierItemUnregistered" . pure . toVariant) gone
  export client watcherPath defaultInterface
    { interfaceName = watcherInterface
    , interfaceMethods =
      [ autoMethodWithMsg "RegisterStatusNotifierItem" register
      , autoMethod "RegisterStatusNotifierHost" (\(_ :: String) -> notify "StatusNotifierHostRegistered" [])
      ]
    , interfaceProperties =
      [ readOnlyProperty "RegisteredStatusNotifierItems" (readMVar items)
      , readOnlyProperty "IsStatusNotifierHostRegistered" (pure True)
      , readOnlyProperty "ProtocolVersion" (pure (0 :: Int32))
      ]
    }
  void . addMatch client matchAny { matchSender = Just "org.freedesktop.DBus"
                                  , matchMember = Just "NameOwnerChanged" } $ \s ->
    case mapMaybe fromVariant (signalBody s) of
      [name, _, ""] -> vanish name
      _ -> pure ()

-- | An item registers by bus name, or by object path on its own connection.
registration :: MethodCall -> String -> String
registration msg service
  | "/" `isPrefixOf` service = maybe "" formatBusName (methodCallSender msg) ++ service
  | otherwise = service ++ "/StatusNotifierItem"

parseRegistration :: String -> Maybe (String, ObjectPath)
parseRegistration reg = (bus,) <$> parseObjectPath (if null path then "/StatusNotifierItem" else path)
  where (bus, path) = break (== '/') reg

-- | Signals carry unique bus names, so items are tracked by those.
uniqueName :: Client -> String -> IO BusName
uniqueName client bus = maybe (busName_ bus) busName_ . owner <$> call client getOwner
  where getOwner = (methodCall "/org/freedesktop/DBus" "org.freedesktop.DBus" "GetNameOwner")
          { methodCallDestination = Just "org.freedesktop.DBus", methodCallBody = [toVariant bus] }
        owner = fromVariant <=< listToMaybe . methodReturnBody <=< either (const Nothing) Just

fetchItem :: Client -> Int -> String -> ItemRef -> IO (Maybe Item)
fetchItem client size theme (ItemRef bus path) =
  either (const (pure Nothing)) (fmap Just . decodeItem size theme)
    =<< getAllPropertiesMap client (methodCall path itemInterface "") { methodCallDestination = Just bus }

decodeItem :: Int -> String -> M.Map String Variant -> IO Item
decodeItem size theme props = Item info menu (prop False "ItemIsMenu" props) <$> picture
  where text key = prop "" key props
        status = fromMaybe Active . readMaybe $ text "Status"
        info = IconInfo SNI (text "Id") (text "Title") status
        -- Qt names a path of its own when an item has no menu
        menu = mfilter (`notElem` ["/", "/NO_DBUSMENU"]) (prop' "Menu" props)
        attention = ["Attention" | status == NeedsAttention]
        named kind = case text (kind ++ "IconName") of
          "" -> pure Nothing
          name -> findPicture size theme (filter (not . null) [text "IconThemePath"]) name
        pixmap kind = pure . bestPixmap size $ prop [] (kind ++ "IconPixmap") props
        picture = firstJustM id $ concat [[named k, pixmap k] | k <- attention ++ [""]]

-- | Forward a click with an X button at root coordinates, given a way to show
-- an item's menu.
clickItem :: Client -> (BusName -> ObjectPath -> IO ()) -> ItemRef -> Item -> Int -> (Int32, Int32) -> IO ()
clickItem client showMenu (ItemRef bus path) item button (x, y) = case button of
  1 | itemIsMenu item -> menuOr (activate "ContextMenu")
    | otherwise -> activate "Activate" >>= flip unless (void menu)
  2 -> void $ activate "SecondaryActivate"
  3 -> menuOr (activate "ContextMenu")
  4 -> scroll 1 "vertical"
  5 -> scroll (-1) "vertical"
  6 -> scroll (-1) "horizontal"
  7 -> scroll 1 "horizontal"
  _ -> pure ()
  where callItem member body = isRight <$> call client (methodCall path itemInterface member)
          { methodCallDestination = Just bus, methodCallBody = body }
        activate member = callItem member [toVariant x, toVariant y]
        scroll (delta :: Int32) (orientation :: String) =
          void $ callItem "Scroll" [toVariant delta, toVariant orientation]
        menu = maybe (pure False) (fmap (const True) . showMenu bus) (itemMenu item)
        menuOr fallback = menu >>= flip unless (void fallback)
