{-# LANGUAGE DataKinds #-}

-- | Draw evaluated score beads in a depth-tested HGIO world pass.
module Utsuroi.HGIO
  ( CorePainter
  , withCorePainter
  , drawCores
  , scoreVector
  ) where

import Control.Exception (bracket)
import GameIO.Graphics
import GameIO.Graphics.Program (Program, bind, programMaterial, withProgram)
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S
import Utsuroi (Bead (..), V3 (..))

data CorePainter = CorePainter !InstanceTemplate !(Program ())

-- | Allocate the unit sphere template and material once, on the renderer's
-- owner thread. Use draws from this painter within the callback's lifetime.
withCorePainter :: Renderer -> (CorePainter -> IO a) -> IO a
withCorePainter renderer use =
  bracket (createInstanceTemplate renderer sphere) (destroyInstanceTemplate renderer) $ \mesh ->
    withProgram renderer WorldDepth (pure (sphereVertex, sphereFragment)) (use . CorePainter mesh)

-- | One instanced draw. Supply the clip-from-score matrix, including any rigid
-- placement, and an RGB colour in [0,1] for each bead from 'Utsuroi.sample'.
-- The unit sphere is scaled by the bead's radius. Lighting is score-local.
drawCores :: CorePainter -> Mat4 -> (Bead -> Vec3) -> [Bead] -> WorldDraw
drawCores (CorePainter mesh material) clip colour beads =
  WorldStream mesh (map instanceOf beads) (programMaterial material) (bind material ()) clip
  where
    instanceOf bead =
      let Vec3 x y z = scoreVector (center bead)
          Vec3 r g b = colour bead
      in InstanceData (Vec4 x y z (realToFrac (radius bead))) (Vec4 0 0 0 0)
           (channel r, channel g, channel b, 255) 0
    channel x
      | isNaN x = 0
      | otherwise = round (255 * max 0 (min 1 x))

-- | Narrow to HGIO's Float coordinates at the draw boundary. Both spaces
-- use right-handed XYZ with Y up. Placement and simulation stay with the host.
scoreVector :: V3 -> Vec3
scoreVector (V3 x y z) = Vec3 (realToFrac x) (realToFrac y) (realToFrac z)

sphereVertex :: VertexShader
sphereVertex = SurfaceVertexShader $
  letVertex (S.xyz InstanceRoot + S.scale (S.w InstanceRoot) VertexPosition) $ \p ->
    VertexOutputs (Transform (Homogeneous p)) 0 InstanceColor p VertexPosition VertexPosition VertexPosition 0

sphereFragment :: FragmentShader
sphereFragment = FragmentShader $
  letExpr (S.unit InterpolatedNormal) $ \n ->
    let light = S.saturate (S.dot n (S.v3 (-0.45) 0.76 0.47))
        rim = S.saturate (S.dot n (S.v3 0.68 0.1 (-0.72)))
        hotspot = light ** 18
        base = S.scale (0.44 + 0.46 * light + 0.12 * rim) (S.xyz InterpolatedColor)
    in S.rgba (S.saturate (base + S.scale hotspot (S.v3 0.27 0.26 0.20))) 1

sphere :: [Vec3]
sphere = concat
  [ [a, c, b, a, d, c]
  | latitude <- [0 .. latitudes - 1], longitude <- [0 .. longitudes - 1]
  , let a = point latitude longitude
        b = point (latitude + 1) longitude
        c = point (latitude + 1) (longitude + 1)
        d = point latitude (longitude + 1)
  ]
  where
    latitudes, longitudes :: Int
    latitudes = 12
    longitudes = 20
    point row column =
      let phi = pi * fromIntegral row / fromIntegral latitudes
          theta = 2 * pi * fromIntegral column / fromIntegral longitudes
      in Vec3 (sin phi * cos theta) (cos phi) (sin phi * sin theta)
