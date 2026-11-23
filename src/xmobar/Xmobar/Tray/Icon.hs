--------------------------------------------------------------------------------
-- |
-- Loading SNI icons, from pixmaps or icon themes, and rasterizing them into
-- tray slots.
--------------------------------------------------------------------------------

module Xmobar.Tray.Icon
  ( Picture
  , RGB
  , bestPixmap
  , findPicture
  , rasterize
  ) where

import Codec.Picture
import Control.Exception (IOException, handle, try)
import Control.Monad (filterM, (<=<))
import Control.Monad.Extra (concatMapM, firstJustM)
import qualified Data.ByteString as BS
import Data.Bits (shiftL, (.|.))
import Data.Char (isDigit)
import Data.Int (Int32)
import Data.List (isPrefixOf, nub, sortOn)
import Data.List.Extra (splitOn)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Word (Word32)
import Data.Ord (comparing)
import Safe (minimumByMay)
import System.Directory
import System.FilePath
import System.IO (readFile')
import System.Process (CreateProcess(..), StdStream(..), proc, withCreateProcess)
import Text.Read (readMaybe)

type Picture = Image PixelRGBA8
type RGB = (Int, Int, Int)

-- | The SNI pixmap best suited to a size, decoded from big-endian ARGB.
bestPixmap :: Int -> [(Int32, Int32, BS.ByteString)] -> Maybe Picture
bestPixmap size = listToMaybe . mapMaybe decode . sortOn (fitness size . fromIntegral . width)
  where width (w, _, _) = w
        decode (w, h, bytes)
          | w > 0, h > 0, BS.length bytes >= 4 * w' * h' = Just (generateImage pixel w' h')
          | otherwise = Nothing
          where (w', h') = (fromIntegral w, fromIntegral h)
                pixel x y = let at = BS.index bytes . (4 * (y * w' + x) +)
                             in PixelRGBA8 (at 1) (at 2) (at 3) (at 0)

-- | Preference of an icon of a given size for a slot: exact or larger first.
fitness :: Int -> Int -> (Int, Int)
fitness size n
  | n >= size = (0, n - size)
  | otherwise = (2, size - n)

-- | Load an icon from a path, or by name from extra directories and a theme.
findPicture :: Int -> String -> [FilePath] -> String -> IO (Maybe Picture)
findPicture size theme extra name
  | isAbsolute name = loadPicture size name
  | otherwise = maybe (pure Nothing) (loadPicture size) =<< findIconFile size theme extra name

findIconFile :: Int -> String -> [FilePath] -> String -> IO (Maybe FilePath)
findIconFile size theme extra name = do
  bases <- iconBases
  themes <- themeChain bases theme
  let roots = extra ++ [dir </> t | t <- themes, dir <- extra ++ bases] ++ ["/usr/share/pixmaps"]
  firstJustM (bestIn size name) roots

iconBases :: IO [FilePath]
iconBases = do
  dataHome <- getXdgDirectory XdgData "icons"
  home <- getHomeDirectory
  dataDirs <- getXdgDirectoryList XdgDataDirs
  pure $ dataHome : (home </> ".icons") : map (</> "icons") dataDirs

-- | A theme followed by those it inherits from, ending with @hicolor@.
themeChain :: [FilePath] -> String -> IO [String]
themeChain bases = fmap (nub . (++ ["hicolor"])) . go []
  where go seen t
          | t `elem` seen = pure []
          | otherwise = (t :) <$> (concatMapM (go (t : seen)) =<< inherits t)
        inherits t = maybe [] parents <$> firstJustM readMay [b </> t </> "index.theme" | b <- bases]
        parents = splitOn "," . drop 9 <=< take 1 . filter ("Inherits=" `isPrefixOf`) . lines
        readMay = fmap (either (const Nothing :: IOException -> Maybe String) Just) . try . readFile'

-- | The best fitting icon file under a directory, at most two levels down.
bestIn :: Int -> String -> FilePath -> IO (Maybe FilePath)
bestIn size name root = minimumByMay (comparing (pathFitness size)) <$> (filterM doesFileExist =<< candidates)
  where candidates = (\ds -> [d </> name <.> e | d <- ds, e <- ["png", "svg"]]) <$> below 2 root
        below :: Int -> FilePath -> IO [FilePath]
        below 0 dir = pure [dir]
        below n dir = (dir :) <$> (concatMapM (below (n - 1)) =<< subdirectories dir)
        subdirectories dir = filterM doesDirectoryExist . map (dir </>) =<< listDirectory' dir
        listDirectory' = fmap (either (const [] :: IOException -> [FilePath]) id) . try . listDirectory

pathFitness :: Int -> FilePath -> (Int, Int)
pathFitness size path
  | takeExtension path == ".svg" = (1, 0)
  | n : _ <- mapMaybe (readMaybe . takeWhile isDigit) (splitDirectories path) = fitness size n
  | otherwise = (3, 0)

loadPicture :: Int -> FilePath -> IO (Maybe Picture)
loadPicture size path = handle failed $ either (const Nothing) (Just . convertRGBA8) . decodeImage <$> bytes
  where failed = const (pure Nothing) :: IOException -> IO (Maybe Picture)
        bytes | takeExtension path == ".svg" = rsvg ["-w", show size, "-h", show size, path]
              | otherwise = BS.readFile path
        rsvg args = withCreateProcess (proc "rsvg-convert" args) { std_out = CreatePipe }
          $ \_ out _ _ -> maybe (pure BS.empty) BS.hGetContents out

-- | Pixels of a picture fitted into a square slot over a background.
rasterize :: Int -> RGB -> Picture -> [Word32]
rasterize size bg pic = [pack . average $ sample <$> span' x <*> span' y | y <- slot, x <- slot]
  where slot = [0 .. size - 1]
        (w, h) = (imageWidth pic, imageHeight pic)
        n = max w h
        span' k = [k * n `div` size .. max (k * n `div` size) ((k + 1) * n `div` size - 1)]
        sample i j
          | i' >= 0, j' >= 0, i' < w, j' < h = over bg (pixelAt pic i' j')
          | otherwise = bg
          where (i', j') = (i - (n - w) `div` 2, j - (n - h) `div` 2)

over :: RGB -> PixelRGBA8 -> RGB
over (br, bg, bb) (PixelRGBA8 r g b a) = (blend r br, blend g bg, blend b bb)
  where blend c d = (fromIntegral c * alpha + d * (255 - alpha)) `div` 255
        alpha = fromIntegral a

average :: [RGB] -> RGB
average cs = (r `div` n, g `div` n, b `div` n)
  where (r, g, b) = foldl' (\(x, y, z) (x', y', z') -> (x + x', y + y', z + z')) (0, 0, 0) cs
        n = max 1 (length cs)

pack :: RGB -> Word32
pack (r, g, b) = fromIntegral r `shiftL` 16 .|. fromIntegral g `shiftL` 8 .|. fromIntegral b
