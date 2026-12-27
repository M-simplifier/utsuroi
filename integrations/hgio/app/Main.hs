module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket, bracketOnError, finally)
import Control.Monad (when)
import Data.ByteString qualified as BS
import Data.Foldable qualified as Fold
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import GameIO.Graphics qualified as G
import GameIO.Image (encodePng, rgbaImage)
import GameIO.Platform qualified as W
import Sculpture
import System.Directory (doesPathExist, removeFile)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath (takeDirectory, takeFileName)
import System.IO (hClose, openBinaryTempFile)
import System.Win32.File (moveFile)
import Text.Read (readMaybe)

usage :: String
usage = unlines
  [ "utsuroi-hgio view"
  , "utsuroi-hgio still OUT.png [--beat BEAT] [--size WIDTHxHEIGHT] [--inspect] [--aligned]"
  , ""
  , "Arrows orbit. +/- zoom. Space pauses. Page Up/Down or ]/[ step by 1/8 beat."
  , "P toggles the petal delay. I inspects the core. Tab selects the next core."
  , "Home resets the scene. Esc closes it."
  ]

main :: IO ()
main = getArgs >>= \args -> case args of
  [] -> viewer
  ["view"] -> viewer
  ["--help"] -> putStr usage
  "still" : output : flags -> do
    (size, view) <- either die pure (stillOptions (1280, 800) initialView { paused = True } flags)
    still output size view
  _ -> die usage

stillOptions :: (Int, Int) -> View -> [String] -> Either String ((Int, Int), View)
stillOptions size view args = case args of
  [] -> Right (size, view)
  "--beat" : number : rest
    | Just t <- readMaybe number, abs t <= 1000000 -> stillOptions size view { beat = t } rest
    | otherwise -> Left "Use --beat with a number between -1000000 and 1000000."
  "--size" : value : rest
    | (w, 'x':h) <- break (== 'x') value
    , Just width <- (readMaybe w :: Maybe Integer), Just height <- (readMaybe h :: Maybe Integer)
    , width >= 320, height >= 240, width <= 3840, height <= 2160 ->
        stillOptions (fromInteger width, fromInteger height) view rest
    | otherwise -> Left "Use --size WIDTHxHEIGHT between 320x240 and 3840x2160."
  "--inspect" : rest -> stillOptions size view { inspect = True } rest
  "--aligned" : rest -> stillOptions size view { delayed = False } rest
  name : _ -> Left ("Unknown or incomplete option " ++ show name ++ ". See --help.")

still :: FilePath -> (Int, Int) -> View -> IO ()
still output size@(width, height) view = do
  exists <- doesPathExist output
  when exists (die ("The destination " ++ show output ++ " already exists."))
  G.FramePixels w h rgba <- G.withOffscreenRenderer $ \renderer -> do
    putStrLn ("Vulkan adapter " ++ G.rendererAdapterName renderer)
    withGallery renderer $ \gallery ->
      bracket (G.createRenderTarget renderer G.RGBA8 width height) (G.destroyRenderTarget renderer) $ \target -> do
        picture <- either (fail . show) pure (frame gallery size view)
        G.renderOffscreenReadback renderer [G.RenderPass target picture] target
  image <- either (fail . show) pure (rgbaImage w h rgba)
  let stage = openBinaryTempFile (takeDirectory output) (takeFileName output)
      discard (path, handle) = hClose handle `finally` removeFile path
  bracketOnError stage discard $ \(path, handle) -> do
    BS.hPut handle (encodePng image)
    hClose handle
    moveFile path output
  putStrLn ("Saved " ++ output)

viewer :: IO ()
viewer = W.withDeferredWindow (W.WindowConfig title 1200 800) $ \window ->
  G.withRenderer window $ \renderer ->
    withGallery renderer $ \gallery -> do
      W.showWindow window
      now <- getMonotonicTimeNSec
      play window renderer gallery now Nothing initialView
  where
    title = "Heliotrope | Arrows orbit | Space pause | PgUp/PgDn step | P delay | I inspect | Esc close"

play :: W.Window -> G.Renderer -> Gallery -> Word64 -> Maybe ((Int, Int), View) -> View -> IO ()
play window renderer gallery previous drawn view = do
  events <- W.pollWindowEvents window
  now <- getMonotonicTimeNSec
  let seconds = fromIntegral (now - previous) / 1000000000
      elapsed = if paused view then view else view { beat = beat view + 1.5 * seconds }
  case Fold.foldl' arrange (Just elapsed) events of
    Nothing -> pure ()
    Just next -> do
      size@(width, height) <- W.windowFramebufferSize window
      if width == 0 || height == 0 then
        threadDelay 24000 >> play window renderer gallery now Nothing next
      else if drawn == Just (size, next) then
        threadDelay 12000 >> play window renderer gallery now drawn next
      else do
        picture <- either (fail . show) pure (frame gallery size next)
        status <- G.renderFrame renderer picture
        if status == G.FramePresented then
          play window renderer gallery now (Just (size, next)) next
        else
          threadDelay 12000 >> play window renderer gallery now Nothing next

arrange :: Maybe View -> W.WindowEvent -> Maybe View
arrange (Just view) event = case event of
  W.CloseRequested -> Nothing
  W.WindowKeyChanged key | W.keyDown key -> case W.keyVirtual key of
    0x1b -> Nothing
    0x24 -> once key initialView
    0x20 -> once key view { paused = not (paused view) }
    0x50 -> once key view { delayed = not (delayed view) }
    0x49 -> once key view { inspect = not (inspect view) }
    0x09 -> once key view { inspect = True, selected = nextKey (selected view) }
    0x22 -> jump (-0.125)
    0x21 -> jump 0.125
    0xdb -> jump (-0.125)
    0xdd -> jump 0.125
    0x25 -> Just view { azimuth = azimuth view - 0.07 }
    0x27 -> Just view { azimuth = azimuth view + 0.07 }
    0x26 -> Just view { elevation = min 1.25 (elevation view + 0.055) }
    0x28 -> Just view { elevation = max 0.10 (elevation view - 0.055) }
    0xbb -> magnify 0.92
    0x6b -> magnify 0.92
    0xbd -> magnify 1.08
    0x6d -> magnify 1.08
    _ -> Just view
  _ -> Just view
  where
    once key value = Just (if W.keyRepeated key then view else value)
    jump delta = Just view { beat = beat view + delta, paused = True }
    magnify factor = Just view { zoom = max 0.53 (min 2.2 (zoom view * factor)) }
arrange Nothing _ = Nothing
