module Main (main) where

import Control.Exception (bracket)
import Control.Monad (forM_, unless)
import Data.ByteString qualified as BS
import GameIO.Graphics
import GameIO.Graphics.Screen qualified as Screen
import GameIO.Graphics.Shader (FragmentQuad (..), FragmentSample (..), FragmentShader (..), Expr (FragmentCoordinates), evaluateFragment)
import GameIO.Graphics.Surface qualified as S
import Utsuroi.HGIO.Signal (shaderOps)
import Utsuroi.Signal qualified as Signal

main :: IO ()
main = do
  forM_ columns $ \x -> do
    let coordinate = fromIntegral x + 0.5
        fragment = FragmentSample (Vec2 0 0) (Color 0 0 0 0) zero zero zero zero
                     (Vec2 0 0) (Vec4 coordinate 0.5 0 1) True
        quad = FragmentQuad fragment fragment fragment fragment
        result = evaluateFragment shader (\_ _ -> Color 1 1 1 1) (const (Vec4 0 0 0 0)) quad
    case result of
      Just (Color r g b a) -> check "HGIO CPU" 1e-6 x [r, g, b, a]
      Nothing -> fail "The scalar signal shader masked a fragment."
  putStrLn "HGIO CPU signals match Utsuroi.Signal."

  withOffscreenRenderer $ \renderer ->
    Screen.withScreen renderer (pure shader) $ \screen ->
      bracket (createRenderTarget renderer RGBA8 width height) (destroyRenderTarget renderer) $ \target -> do
        let picture = Screen.screen screen (width, height) ()
        FramePixels w h bytes <- renderOffscreenReadback renderer [RenderPass target picture] target
        unless (w == width && h == height && BS.length bytes == width * height * 4) $
          fail "Unexpected Vulkan signal readback dimensions."
        forM_ columns $ \x -> do
          let rgba = map ((/ 255) . fromIntegral) (BS.unpack (BS.take 4 (BS.drop (4 * (width + x)) bytes)))
          check "Vulkan" (1.1 / 255) x rgba
  putStrLn "Vulkan signals match Utsuroi.Signal within RGBA8 rounding."
  where
    columns = [0 .. width - 1]
    zero = Vec3 0 0 0

width, height :: Int
width = 32
height = 3

check :: String -> Float -> Int -> [Float] -> IO ()
check engine tolerance column rgba =
  let t = (fromIntegral column + 0.5 - 16) / 8
      (r, g, b, a) = signals Signal.cpu t
      expected = [r, g, b, a]
      close lhs rhs = abs (lhs - rhs) <= tolerance
  in unless (and (zipWith close expected rgba)) $
       fail (engine ++ " at beat " ++ show t ++ " expected " ++ show expected ++ " but produced " ++ show rgba)

shader :: FragmentShader
shader = FragmentShader $
  let t = (S.x FragmentCoordinates - 16) / 8
      (r, g, b, a) = signals shaderOps t
  in S.v4 r g b a

signals :: Fractional a => Signal.Ops a -> a -> (a, a, a, a)
signals ops t =
  ( Signal.smooth ops (-0.4) 0.6 t
  , Signal.cycleAt ops 0.75 0.0625 t
  , Signal.window ops (-0.4375) 0.8125 t
  , Signal.envelope ops (-1) 0.4 0.25 1 t
  )
