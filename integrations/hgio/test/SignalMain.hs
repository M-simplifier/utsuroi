module Main (main) where

import Control.Exception (bracket)
import Control.Monad (forM_, unless)
import Data.ByteString qualified as BS
import GameIO.Graphics
import GameIO.Graphics.Screen qualified as Screen
import GameIO.Graphics.Shader
  ( FragmentQuad (..), FragmentSample (..), FragmentShader (..)
  , Expr (FragmentCoordinates), evaluateFragment )
import GameIO.Graphics.Surface qualified as S
import Utsuroi.HGIO.Signal (selectOps, shaderOps)
import Utsuroi.Optics qualified as O
import Utsuroi.Signal qualified as Signal

main :: IO ()
main = withOffscreenRenderer $ \renderer -> do
  probe renderer "signals" shader (signals Signal.cpu)
  probe renderer "strokes" strokesShader (strokes Signal.cpu 0.125 1.75 0.125)
  probe renderer "iridescence" lightShader (lights Signal.cpu)

-- Each reference runs at the centre row of the same pixel grid.
probe :: Renderer -> String -> FragmentShader -> (Float -> (Float,Float,Float,Float)) -> IO ()
probe renderer label program reference = do
  forM_ columns $ \x -> do
    let u = fromIntegral x + 0.5
        sample i j = FragmentSample (Vec2 0 0) (Color 0 0 0 0) zero zero zero zero
                       (Vec2 0 0) (Vec4 (u+i) (1.5+j) 0 1) True
        quad = FragmentQuad (sample 0 0) (sample 1 0) (sample 0 1) (sample 1 1)
        result = evaluateFragment program (\_ _ -> Color 1 1 1 1) (const (Vec4 0 0 0 0)) quad
    case result of
      Just (Color r g b a) -> check "HGIO CPU" 1e-6 x [r, g, b, a]
      Nothing -> fail (label ++ " masked a fragment.")

  Screen.withScreen renderer (pure program) $ \screen ->
    bracket (createRenderTarget renderer RGBA8 width height) (destroyRenderTarget renderer) $ \target -> do
      let picture = Screen.screen screen (width, height) ()
      FramePixels w h bytes <- renderOffscreenReadback renderer [RenderPass target picture] target
      unless (w == width && h == height && BS.length bytes == width * height * 4) $
        fail "Unexpected Vulkan readback dimensions."
      forM_ columns $ \x -> do
        let rgba = map ((/ 255) . fromIntegral) (BS.unpack (BS.take 4 (BS.drop (4 * (width + x)) bytes)))
        check "Vulkan" (1.1 / 255) x rgba
  putStrLn (label ++ " matched HGIO CPU and Vulkan RGBA8.")
  where
    width = 32
    height = 3
    columns = [0 .. width - 1]
    zero = Vec3 0 0 0
    check engine tolerance column rgba =
      let t = (fromIntegral column + 0.5 - 16) / 8
          (r,g,b,a) = reference t
          expected = [r,g,b,a]
          close lhs rhs = abs (lhs - rhs) <= tolerance
      in unless (and (zipWith close expected rgba)) $
           fail (engine ++ " " ++ label ++ " at " ++ show t ++ " expected " ++ show expected ++ " but produced " ++ show rgba)

shader, strokesShader, lightShader :: FragmentShader
shader = FragmentShader $
  let t = (S.x FragmentCoordinates - 16) / 8
      (r, g, b, a) = signals shaderOps t
  in S.v4 r g b a

strokesShader = FragmentShader $
  let t = (S.x FragmentCoordinates - 16) / 8
      v = (S.y FragmentCoordinates - 1.5) * 1.75 + 0.125
      (r,g,b,a) = strokes selectOps (S.fwidth t) (S.fwidth v) v t
  in S.v4 r g b a

lightShader = FragmentShader $
  let (r,g,b,a) = lights selectOps ((S.x FragmentCoordinates - 16) / 8)
  in S.v4 r g b a

signals :: Fractional a => Signal.Ops a -> a -> (a, a, a, a)
signals ops t =
  ( Signal.smooth ops (-0.4) 0.6 t
  , Signal.cycleAt ops 0.75 0.0625 t
  , Signal.window ops (-0.4375) 0.8125 t
  , Signal.envelope ops (-1) 0.4 0.25 1 t
  )

strokes :: Fractional a => Signal.Ops a -> a -> a -> a -> a -> (a,a,a,a)
strokes ops wt wv v t =
  ( O.line ops 0.0625 wt t
  , O.stripe ops 0.15 (t+0.0625) t
  , O.grid ops (0.125,0.3) (wt,wv) (t,v)
  , O.line ops 0.5 (t+0.0625) (t-0.125)
  )

lights :: Floating a => Signal.Ops a -> a -> (a,a,a,a)
lights ops t =
  let (r,g,b) = O.iridescence ops (t+0.0625) t
  in (r,g,b,1)
