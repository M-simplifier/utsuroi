{-# LANGUAGE DataKinds #-}

module Sculpture (Gallery, View (..), initialView, frame, withGallery, nextKey) where

import Control.Exception (bracket)
import Data.Function (on)
import Data.List (groupBy)
import Data.Maybe (maybeToList)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import GameIO.Graphics
import GameIO.Graphics.Geometry qualified as V
import GameIO.Graphics.Program qualified as P
import GameIO.Graphics.Screen qualified as Screen
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S
import GameIO.Text (decodeFontFace, pixelSize, runAdvance)
import GameIO.Text.Atlas (atlasLine, buildAtlas)
import GameIO.Text.Render (AtlasTexture, atlasTextBatch, textureAtlas, withAtlasTexture)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO.Error (tryIOError)
import Text.Printf (printf)
import Utsuroi qualified as U
import Utsuroi.HGIO (CorePainter, drawCores, scoreVector, withCorePainter)
import Utsuroi.HGIO.Signal (shaderOps)
import Utsuroi.Signal qualified as Signal

data View = View
  { beat :: !U.Beat
  , paused :: !Bool
  , delayed :: !Bool
  , inspect :: !Bool
  , selected :: !U.Key
  , azimuth :: !Float
  , elevation :: !Float
  , zoom :: !Float
  } deriving (Eq)

initialView :: View
initialView = View 2.25 False True False (U.Key 2 8) 0.72 0.43 1

nextKey :: U.Key -> U.Key
nextKey (U.Key strand bead) =
  let count = U.beads flower
      next = (strand * count + bead + 1) `mod` (U.strands flower * count)
      (i, j) = next `divMod` count
  in U.Key i j

flower, spine :: U.Score
flower = U.bloom { U.strands = 6, U.beads = 11, U.spanRadius = 3.7, U.height = 1.25
                 , U.period = 8, U.core = 0.066 }
spine = U.helix { U.strands = 2, U.beads = 20, U.spanRadius = 1.16, U.height = 3.8
               , U.turns = 1.72, U.period = 10, U.core = 0.076 }

liftFlower :: U.Bead -> U.Bead
liftFlower b = b { U.center = U.add (U.V3 0 0.56 0) (U.center b) }

data Gallery = Gallery
  { corePainter :: !CorePainter
  , platform :: !Mesh
  , quadTemplate :: !InstanceTemplate
  , linesProgram :: !(P.Program Vec3)
  , glowProgram :: !(P.Program (Vec3, Vec3))
  , sky :: !(Screen.Screen Float)
  , labels :: !(Maybe AtlasTexture)
  , helixPattern :: !U.Pattern
  , alignedFlower :: !U.Pattern
  , delayedFlower :: !U.Pattern
  }

withGallery :: Renderer -> (Gallery -> IO a) -> IO a
withGallery renderer use = do
  floorGeometry <- either (fail . show) pure floorMesh
  helix <- either fail pure (U.compile spine)
  aligned <- either fail pure (U.compile flower)
  delayedPetal <- either fail pure (U.compile (U.delayStrand 2 0.5 flower))
  withCorePainter renderer $ \cores ->
    bracket (createMesh renderer floorGeometry) (destroyMesh renderer) $ \floorHandle ->
    bracket (createInstanceTemplate renderer quad) (destroyInstanceTemplate renderer) $ \plane ->
    P.withProgram renderer WorldAlpha (lineShader <$> P.parameter point4) $ \linesMaterial ->
    P.withProgram renderer WorldAdditive glowShader $ \glowMaterial ->
    Screen.withScreen renderer (backdrop <$> P.parameter (\a -> Vec4 a 0 0 0)) $ \back ->
    withLabels renderer $ \hudTexture ->
      use (Gallery cores floorHandle plane linesMaterial glowMaterial back hudTexture helix aligned delayedPetal)
  where
    quad = [Vec3 (-1) (-1) 0, Vec3 1 (-1) 0, Vec3 1 1 0, Vec3 (-1) (-1) 0, Vec3 1 1 0, Vec3 (-1) 1 0]

frame :: Gallery -> (Int, Int) -> View -> Either PlanError Frame
frame gallery size@(width, height) view = do
  projection <- perspectiveMat4 (pi / 5.1) aspect 0.15 95
  camera <- lookAtMat4 eye target up
  let clip = multiplyMat4 projection camera
      plane = quadTemplate gallery
      strokes = linesProgram gallery
      glows = glowProgram gallery
      art = [ WorldDraw (platform gallery) Nothing clip
            , drawCores (corePainter gallery) clip helixColour helixNow
            , drawCores (corePainter gallery) clip petalColour bloomNow
            , WorldStream plane (branches ++ measurements) (P.programMaterial strokes) (P.bind strokes eye) clip
            , WorldStream plane halos (P.programMaterial glows) (P.bind glows (right, cameraUp)) clip
            ]
  pure (FrameWithBackground (Color 0 0 0 1) [Screen.screenBatch (sky gallery) size aspect] art
           (maybe [] (hud size view chosen) (labels gallery)))
  where
    time = beat view
    flowering = if delayed view then delayedFlower gallery else alignedFlower gallery
    helixNow = U.frame (helixPattern gallery) time
    bloomNow = map liftFlower (U.frame flowering time)
    chosen = liftFlower <$> U.lookupBead flowering (selected view) time
    helixColour b = case U.key b of
      U.Key 0 _ -> Vec3 1 0.67 0.35
      _ -> Vec3 1 0.37 0.33
    petalColour b
      | inspect view && U.key b == selected view = Vec3 1 0.98 0.77
      | U.Key 2 _ <- U.key b, delayed view = Vec3 0.71 0.55 1
      | otherwise = Vec3 0.35 0.89 0.83
    branches = threads (64, 32, 24, 155) helixNow ++ threads (41, 120, 117, 145) bloomNow
    strandsNow = [halo 2.9 62 (helixColour b) b | b <- helixNow]
              ++ [halo 2.8 54 (petalColour b) b | b <- bloomNow]
    echoes =
      [ halo spread alpha (colour particle) particle
      | (lag, spread, alpha) <- [(0.075, 1.14, 80), (0.16, 0.96, 54), (0.26, 0.78, 29)]
      , (colour, particles) <- [(helixColour, U.frame (helixPattern gallery) (time - lag)),
                  (petalColour, map liftFlower (U.frame flowering (time - lag)))]
      , particle <- particles
      ]
    halos = strandsNow ++ echoes
    measurements = case (inspect view, chosen) of
      (True, Just b) ->
        let c = U.center b
            tangent = U.add c (U.scale 0.32 (U.velocity b))
            chord = do
              before <- U.lookupBead flowering (U.key b) (time - 0.25)
              after <- U.lookupBead flowering (U.key b) (time + 0.25)
              let here = U.center . liftFlower
              pure (segment 0.019 (203, 194, 250, 235) (here before) (here after))
        in segment 0.017 (255, 187, 88, 245) c tangent : maybeToList chord
      _ -> []
    aspect = fromIntegral width / fromIntegral height
    target = Vec3 0 (-0.30) 0
    up = Vec3 0 1 0
    az = azimuth view
    el = elevation view
    distance = 14 * zoom view * max 1 (1.23 / aspect)
    eye = V.plus target (V.times distance (Vec3 (cos el * cos az) (sin el) (cos el * sin az)))
    forward = V.unit (V.minus target eye)
    right = V.unit (V.cross forward up)
    cameraUp = V.cross right forward

type RGBA = (Word8, Word8, Word8, Word8)

point4 :: Vec3 -> Vec4
point4 (Vec3 x y z) = Vec4 x y z 0

segment :: Float -> RGBA -> U.V3 -> U.V3 -> InstanceData
segment width colour a b =
  let Vec3 x y z = scoreVector a
  in InstanceData (Vec4 x y z width) (point4 (scoreVector b)) colour 0

threads :: RGBA -> [U.Bead] -> [InstanceData]
threads colour beads = concatMap pairs (groupBy ((==) `on` strand) beads)
  where
    strand b = case U.key b of U.Key i _ -> i
    pairs row = zipWith (segment 0.011 colour `on` U.center) row (drop 1 row)

halo :: Double -> Word8 -> Vec3 -> U.Bead -> InstanceData
halo spread alpha (Vec3 r g b) particle =
  let Vec3 x y z = scoreVector (U.center particle)
      channel c = round (255 * c)
  in InstanceData (Vec4 x y z (realToFrac (spread * U.radius particle))) (Vec4 0 0 0 0)
       (channel r, channel g, channel b, alpha) 0

lineShader :: UniformSlot -> (VertexShader, FragmentShader)
lineShader eye = (VertexShader clip (S.xy VertexPosition) InstanceColor, FragmentShader colour)
  where
    clip :: S.V l Vec4
    clip =
      let start = S.xyz InstanceRoot
          travel = S.xyz InstanceParameters - start
          side = S.unit (Cross travel (S.xyz (Uniform eye) - start))
          along = (S.x VertexPosition + 1) * 0.5
          width = S.w InstanceRoot * S.y VertexPosition
      in Transform (Homogeneous (start + S.scale along travel + S.scale width side))
    colour :: S.F l Vec4
    colour = S.rgba (S.xyz InterpolatedColor)
      (S.w InterpolatedColor * (1 - Signal.smooth shaderOps 0.36 1 (abs (S.y InterpolatedUV))))

glowShader :: P.Bindings (Vec3, Vec3) (VertexShader, FragmentShader)
glowShader = make <$> P.parameter (point4 . fst) <*> P.parameter (point4 . snd)
  where
    make right up = (VertexShader (clip right up) (S.xy VertexPosition) InstanceColor, FragmentShader colour)
    clip r u =
      let offset = S.scale (S.x VertexPosition) (S.xyz (Uniform r))
                 + S.scale (S.y VertexPosition) (S.xyz (Uniform u))
      in Transform (Homogeneous (S.xyz InstanceRoot + S.scale (S.w InstanceRoot) offset))
    colour :: S.F l Vec4
    colour = let falloff = 1 - Signal.smooth shaderOps 0 1 (S.norm InterpolatedUV)
             in S.rgba (S.xyz InterpolatedColor) (S.w InterpolatedColor * falloff * falloff)

backdrop :: UniformSlot -> FragmentShader
backdrop aspect = FragmentShader $
  let x = (S.x InterpolatedUV - 0.5) * S.x (Uniform aspect)
      y = S.y InterpolatedUV - 0.42
      pool = exp (-(4.5 * x*x + 7 * y*y))
      warmth = exp (-(13 * (x+0.26)*(x+0.26) + 10 * (y+0.17)*(y+0.17)))
      grain = S.fract (sin (S.dot (S.xy FragmentCoordinates) (S.v2 12.9898 78.233)) * 43758.54)
      colour = S.v3 0.020 0.028 0.044 + S.scale pool (S.v3 0.038 0.077 0.086)
             + S.scale warmth (S.v3 0.046 0.024 0.006) + S.scale (0.014 * grain) (S.v3 1 1 1)
  in S.rgba colour 1

floorMesh :: Either PlanError MeshData
floorMesh = meshData vertices (zipWith const [0 ..] vertices)
  where
    vertices =
      band (-2.28) 0 4.32 0 (2*pi) 96 (Color 0.033 0.060 0.072 1)
      ++ concat [band (-2.27) (r - 0.012) r 0 (2*pi) 96 (Color 0.094 0.164 0.176 1)
                | r <- [0.7, 1.45, 2.18, 3.03, 3.68]]
      ++ band (-2.265) 4.28 4.31 0 (2*pi) 96 (Color 0.36 0.28 0.17 1)
      ++ band (-2.26) 4.13 4.15 0 (2*pi) 96 (Color 0.15 0.22 0.23 1)
      ++ concat [tick i | i <- [0 .. 71 :: Int]]
    tick i =
      let theta = 2*pi * fromIntegral i / 72
          major = i `mod` 6 == 0
          tip = if major then 3.86 else 3.98
          colour = if major then Color 0.51 0.39 0.24 1 else Color 0.19 0.26 0.26 1
      in band (-2.26) tip 4.105 (theta - 0.004) (theta + 0.004) 1 colour

band :: Float -> Float -> Float -> Float -> Float -> Int -> Color -> [Vertex]
band height inner outer start end count colour = concat
  [ [a, b, c, a, c, d]
  | i <- [0 .. count - 1]
  , let a = point inner i
        b = point inner (i+1)
        c = point outer (i+1)
        d = point outer i
  ]
  where
    point radius i =
      let theta = start + (end - start) * fromIntegral i / fromIntegral count
      in Vertex (radius * cos theta) height (radius * sin theta) 0 0 colour

withLabels :: Renderer -> (Maybe AtlasTexture -> IO a) -> IO a
withLabels renderer use = do
  windows <- lookupEnv "WINDIR"
  bytes <- traverse (\root -> tryIOError (BS.readFile (root </> "Fonts" </> "segoeui.ttf"))) windows
  case (bytes, pixelSize 44) of
    (Just (Right fontBytes), Just size)
      | Right face <- decodeFontFace 0 fontBytes
      , Right atlas <- buildAtlas 768 face size [' ' .. '~'] -> withAtlasTexture renderer atlas (use . Just)
    _ -> use Nothing

hud :: (Int, Int) -> View -> Maybe U.Bead -> AtlasTexture -> [OverlayBatch]
hud (width, height) view active atlas
  | width < 320 || height < 220 = []
  | otherwise = mapMaybeLabel fields
  where
    w = fromIntegral width
    h = fromIntegral height
    pad = max 15 (min 35 (w * 0.032))
    titleSize = if width >= 620 then 37 else 26
    sub = if delayed view then "Petal 2 delayed 1/2 beat" else "Petal delay off"
    transport = printf "%s   %.2f beat" (if paused view then "Paused" else "Playing") (beat view)
    bottom = if width >= 740
      then "Arrows orbit    +/- zoom    Space pause    PgUp/PgDn step    P delay    I inspect    Home reset"
      else "Arrows orbit   Space pause   P delay   I inspect"
    fields = [(False, pad, pad + titleSize, titleSize, 0.5, paper, "Heliotrope"),
              (False, pad + 1, pad + titleSize + 22, 15, 0.5, muted, sub),
              (True, w - pad, pad + 18, 17, 0, paper, transport),
              (False, pad, h - pad, 15, 0, muted, bottom)] ++ inspection
    inspection = case (inspect view, active) of
      (True, Just b) ->
        let U.Key i j = U.key b
            U.V3 x y z = U.center b
            value = printf "Core (%d,%d)   (%.2f, %.2f, %.2f) m   r %.3f m   speed %.2f m/beat"
                      i j x y z (U.radius b) (U.norm (U.velocity b))
            legend = "Tab next core   |   lavender 1/2-beat chord   |   amber velocity"
            valueCompact = printf "Core (%d,%d)   speed %.2f m/beat" i j (U.norm (U.velocity b))
        in [(False, pad, h-pad-30, 15, 0, paper, if width >= 650 then legend else "Tab next core"),
            (False, pad, h-pad-51, 17, 0, accent, if width >= 650 then value else valueCompact)]
      _ -> []
    paper = Color 0.92 0.94 0.91 1
    muted = Color 0.66 0.77 0.78 1
    accent = Color 1 0.81 0.52 1
    mapMaybeLabel textFields =
      [ batch
      | (alignRight, edge, baseline, size, spacing, colour, label) <- textFields
      , let scale = size / 44
      , Right run <- [atlasLine (textureAtlas atlas) spacing label]
      , let left = if alignRight then edge - runAdvance run * scale else edge
      , Right (_, batch) <- [atlasTextBatch atlas left baseline scale spacing colour label]
      ]
