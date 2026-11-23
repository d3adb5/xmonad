--------------------------------------------------------------------------------
-- |
-- The remembered order of tray icons: a list of icon classes in which present
-- icons are kept sorted, persisted across restarts.
--------------------------------------------------------------------------------

module Xmobar.Tray.Order
  ( remember
  , arrange
  , reorder
  , loadOrder
  , saveOrder
  ) where

import Control.Applicative ((<|>))
import Control.Exception (IOException, handle)
import Data.List (elemIndex, find, mapAccumL, nub, sortOn)
import Data.Maybe (fromMaybe)
import Safe (lastMay)
import System.Directory (createDirectoryIfMissing, renameFile)
import System.FilePath (takeDirectory, (<.>))
import System.IO (readFile')

import Xmobar.Tray.Types

-- | Remember an icon never seen before: before the first present icon ranked
-- after it, after the last one ranked before it, or at the gravity's end.
remember :: Gravity -> (IconInfo -> Maybe Int) -> [IconInfo] -> IconInfo -> [String] -> [String]
remember gravity rank present icon order
  | key `elem` order = order
  | otherwise = maybe atEnd beside (rank icon)
  where key = iconClass icon
        atEnd = if gravity == West then key : order else order ++ [key]
        ranked = [(iconClass p, r) | p <- present, Just r <- [rank p]]
        beside r = fromMaybe atEnd $ before . fst <$> find ((> r) . snd) ranked
                                 <|> after . fst <$> lastMay (filter ((<= r) . snd) ranked)
        before k = let (a, b) = break (== k) order in a ++ key : b
        after k = let (a, b) = break (== k) order in a ++ take 1 b ++ key : drop 1 b

-- | Sort icons by the remembered order of their keys.
arrange :: (a -> String) -> [String] -> [a] -> [a]
arrange key order = sortOn (flip elemIndex order . key)

-- | Rewrite the remembered order so present keys follow their new sequence,
-- leaving absent keys in place.
reorder :: [String] -> [String] -> [String]
reorder present = snd . mapAccumL place (nub present)
  where place (p:ps) k | k `elem` present = (ps, p)
        place ps k = (ps, k)

-- | Read a remembered order, empty if there is none.
loadOrder :: FilePath -> IO [String]
loadOrder = handle (const (pure []) :: IOException -> IO [String]) . fmap lines . readFile'

-- | Persist a remembered order, ignoring failures.
saveOrder :: FilePath -> [String] -> IO ()
saveOrder path order = handle (const (pure ()) :: IOException -> IO ()) $ do
  createDirectoryIfMissing True (takeDirectory path)
  writeFile tmp (unlines order)
  renameFile tmp path
  where tmp = path <.> "tmp"
