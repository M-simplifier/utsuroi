-- | Three silk ribbons wind around a breathing trefoil. Each ribbon has a
-- curved cross-section and travels through its neighbours' projected paths.
-- Invoke with an output path ending in .svg or .obj, followed by an optional beat.
module Main (main) where

import Data.Char (toLower)
import Data.List (isSuffixOf, sortOn, zipWith4)
import System.Environment (getArgs)
import System.Exit (die)
import Text.Printf (printf)
import Text.Read (readMaybe)
import Utsuroi (Beat, V3 (..), add, cross, dot, norm, scale, sub)
import Utsuroi.Geometry
import qualified Utsuroi.Phenomena as P

main :: IO ()
main = getArgs >>= \args -> case args of
  ["--help"] -> putStrLn usage
  [path] -> writeSilk path 0
  [path, time] -> case readMaybe time of
    Just beat | not (isNaN beat || isInfinite beat) -> writeSilk path beat
    _ -> die "The beat must be a finite number."
  _ -> die usage
  where usage = "Usage\n  silk OUTPUT.svg|OUTPUT.obj [BEAT]"

writeSilk :: FilePath -> Beat -> IO ()
writeSilk output beat = do
  render
    <- case map toLower output of
         path | ".svg" `isSuffixOf` path -> pure renderSVG
         path | ".obj" `isSuffixOf` path -> pure renderOBJ
         _ -> die "Use an .svg or .obj output path."
  -- The formulas repeat every twelve beats. Reduce before building the mesh
  -- so angles stay small even when rendering a distant beat.
  let input = toRational beat
      wrapped = fromRational (input - fromInteger (12 * floor (input / 12)))
      phase = if wrapped >= 12 then 0 else wrapped
  ribbons <- either (die . show) pure (buildRibbons phase)
  writeFile output (render phase ribbons)

tau :: Floating a => a
tau = 2 * pi

spine :: Curve
spine u beat = Point (radius * cos orbit) height (radius * sin orbit)
  where
    theta = tau * u
    time = tau * beat / 12
    orbit = 2 * theta + 0.09 * sin (theta - time)
    lobe = 3 * theta + 0.25 * sin time
    radius = 3.3 + 0.94 * cos lobe + 0.28 * cos (theta + time) + 0.12 * sin (5 * theta - time)
    height = 1.05 * sin lobe + 0.44 * sin (theta - time) + 0.24 * cos (2 * theta + time)

data RGB = RGB !Double !Double !Double

data Ribbon = Ribbon !String !Int !RGB [[V3]]

steps, across :: Int
steps = 384
across = 6

buildRibbons :: Beat -> Either GeometryError [Ribbon]
buildRibbons beat = do
  table <- buildArcTable 1536 (0, 1) spine beat
  frames <- framesAlong Closed steps (Just (V3 0 1 0)) table
  let rings = take steps frames
      ribbon name index tint = Ribbon name index tint (map (silkRow beat index (arcLength table)) rings)
  pure
    [ ribbon "amber" 0 (RGB 247 143 75)
    , ribbon "seafoam" 1 (RGB 72 209 191)
    , ribbon "iris" 2 (RGB 166 129 250)
    ]

silkRow :: Beat -> Int -> Double -> SweepFrame -> [V3]
silkRow beat strand total frame = map vertex [0 .. across]
  where
    s = sweepDistance frame / total
    time = tau * beat / 12
    angle = tau * (3 * s + fromIntegral strand / 3) + 0.75 * sin time + 0.19 * sin (tau * s - time)
    roll = angle + pi / 2 + 0.36 * sin (tau * s * 2 + time)
    separation = 0.33 + 0.06 * cos (tau * s - time)
    width = 0.16 + 0.045 * sin (tau * s * 3 + time + fromIntegral strand)
    shift = scale separation (add (scale (cos angle) (sweepNormal frame)) (scale (sin angle) (sweepBinormal frame)))
    (left, right) = ribbonSection width roll frame
    bowed = unitOrZero (cross (sweepTangent frame) (sub right left))
    vertex column = add shift (add edge camber)
      where
        q = fromIntegral column / fromIntegral across
        edge = add left (scale q (sub right left))
        camber = scale (0.059 * sin (pi * q)) bowed

-- These markers sample an animated surface near the ribbons. Their paths
-- and their illumination are authored separately, like other Phenomena marks.
fireflies :: P.Phenomenon
fireflies = foldMap bug [0 .. 20 :: Int]
  where
    bug index = P.mark (P.rootId ("firefly-" ++ show index)) "firefly" (P.Window 0 12)
      (surfaceMotion air (path index)) (glow index)
    path index beat =
      let offset = fromIntegral index / 21
          speed = if even index then 1 / 12 else -2 / 12
      in (offset + speed * beat, offset + 0.14 * sin (tau * beat / 12 + offset))
    air u v beat = case spine u beat of
      Point x y z ->
        let angle = tau * (6 * u + v) + tau * beat / 12
        in Point (x + 0.55 * cos angle) (y + 0.48 * sin angle) (z + 0.55 * sin (angle + 0.55))
    glow index beat =
      let pulse = 0.55 + 0.45 * cos (tau * beat / 12 + fromIntegral index * 2.4)
          tint = if even index then P.Color 1 0.82 0.59 else P.Color 0.71 0.95 1
      in P.Look (0.022 + 0.033 * pulse) tint (0.45 + 0.55 * pulse) pulse

data Quad = Quad !V3 !V3 !V3 !V3

quads :: [[V3]] -> [[Quad]]
quads [] = []
quads rows@(first : rest) = zipWith row rows (rest ++ [first])
  where row left right = zipWith4 Quad left right (drop 1 right) (drop 1 left)

renderSVG :: Beat -> [Ribbon] -> String
renderSVG beat ribbons = unlines (header ++ map snd layers ++ ["</svg>"])
  where
    layers = sortOn fst (concatMap (ribbonLayers beat) ribbons ++ map fireflyLayer (P.samplePhenomenon fireflies beat))
    header =
      [ "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"1080\" height=\"860\" viewBox=\"0 0 1080 860\">"
      , "<title>Silk</title><desc>Three luminous ribbons braided around a trefoil knot.</desc>"
      , "<defs>"
      , "<radialGradient id=\"night\" cx=\"47%\" cy=\"42%\" r=\"68%\"><stop stop-color=\"#202c44\"/><stop offset=\".56\" stop-color=\"#0e1729\"/><stop offset=\"1\" stop-color=\"#050810\"/></radialGradient>"
      , "<radialGradient id=\"ember\"><stop stop-color=\"#eafcff\" stop-opacity=\".95\"/><stop offset=\".31\" stop-color=\"#c9eeff\" stop-opacity=\".32\"/><stop offset=\"1\" stop-color=\"#a8d8ff\" stop-opacity=\"0\"/></radialGradient>"
      , "</defs><rect width=\"1080\" height=\"860\" fill=\"url(#night)\"/>"
      , "<g fill=\"none\" stroke=\"#8697c8\" stroke-opacity=\".1\" stroke-width=\"1\">"
      , "<ellipse cx=\"540\" cy=\"440\" rx=\"446\" ry=\"353\"/><ellipse cx=\"540\" cy=\"440\" rx=\"461\" ry=\"365\"/>"
      , "</g>"
      ]

ribbonLayers :: Beat -> Ribbon -> [(Double, String)]
ribbonLayers beat (Ribbon _ strand tint rows) = concat (zipWith along [0 ..] (quads rows))
  where
    along :: Int -> [Quad] -> [(Double, String)]
    along index = zipWith (shaded (fromIntegral index / fromIntegral steps)) [0 ..]
    shaded :: Double -> Int -> Quad -> (Double, String)
    shaded s band (Quad a b c d) = (depth center, face)
      where
        center = scale 0.25 (add a (add b (add c d)))
        normal = unitOrZero (cross (sub b a) (sub d a))
        diffuse = abs (dot normal lamp)
        lustre = abs (dot normal halfVector) ** 16
        margin = abs (2 * (fromIntegral band + 0.5) / fromIntegral across - 1)
        pulse = exp (-28 * (1 - cos (tau * (s - beat / 12 - fromIntegral strand / 3))))
        fleck = 0.025 * sin (tau * (s * 60 + fromIntegral band / 9))
        strength = 0.30 + 0.55 * diffuse + 0.15 * margin + 0.37 * pulse + fleck
        tint' = channel (mix (0.54 * lustre + 0.22 * pulse) (light strength tint) (RGB 255 246 232))
        face = "<polygon points=\"" ++ unwords (map screenPair [a, b, c, d]) ++ "\" fill=\"" ++ tint'
          ++ "\" stroke=\"" ++ tint' ++ "\" stroke-width=\".35\"/>"

fireflyLayer :: P.Mark -> (Double, String)
fireflyLayer particle = (depth point, shape)
  where
    point = P.position (P.markMotion particle)
    appearance = P.markLook particle
    P.Color r g b = P.lookColor appearance
    ink = channel (light 255 (RGB r g b))
    (x, y) = screen point
    radius = P.lookRadius appearance * perspective point
    opacity = P.lookOpacity appearance
    glow = P.lookGlow appearance
    shape = printf "<circle cx=\"%.2f\" cy=\"%.2f\" r=\"%.2f\" fill=\"url(#ember)\" opacity=\"%.2f\"/>"
      x y ((2.8 + 2 * glow) * radius) (opacity * (0.35 + 0.65 * glow))
      ++ printf "<circle cx=\"%.2f\" cy=\"%.2f\" r=\"%.2f\" fill=\"%s\" opacity=\"%.2f\"/>" x y radius ink opacity

eye, rightward, upward, lamp, halfVector :: V3
eye = unitOrZero (V3 3.4 7.6 4.7)
rightward = unitOrZero (cross (V3 0 1 0) eye)
upward = cross eye rightward
lamp = unitOrZero (V3 (-0.7) 0.86 0.73)
halfVector = unitOrZero (add eye lamp)

unitOrZero :: V3 -> V3
unitOrZero v = let size = norm v in if size > 0 then scale (recip size) v else V3 0 0 0

depth :: V3 -> Double
depth = dot eye

perspective :: V3 -> Double
perspective p = 97 * 17 / (17 - depth p)

screen :: V3 -> (Double, Double)
screen p = (540 + magnification * dot rightward p, 423 - magnification * dot upward p)
  where magnification = perspective p

screenPair :: V3 -> String
screenPair p = let (x, y) = screen p in printf "%.2f,%.2f" x y

light :: Double -> RGB -> RGB
light k (RGB r g b) = RGB (k * r) (k * g) (k * b)

mix :: Double -> RGB -> RGB -> RGB
mix k (RGB r g b) (RGB r' g' b') = RGB (blend r r') (blend g g') (blend b b')
  where blend a z = (1 - k) * a + k * z

channel :: RGB -> String
channel (RGB r g b) = printf "#%02x%02x%02x" (part r) (part g) (part b)
  where
    part :: Double -> Int
    part = round . max 0 . min 255

renderOBJ :: Beat -> [Ribbon] -> String
renderOBJ beat ribbons = unlines (printf "# Silk at beat %.3f. Units: metres." beat : groups 1 ribbons)
  where
    groups _ [] = []
    groups start (Ribbon name _ _ rows : remaining) =
      let positions = concat rows
          rowCount = length rows
          stride = across + 1
          vertices = map (\(V3 x y z) -> printf "v %.9f %.9f %.9f" x y z) positions
          faces =
            [ printf "f %d %d %d %d" here next (next + 1) (here + 1)
            | row <- [0 .. rowCount - 1]
            , column <- [0 .. across - 1]
            , let here = start + row * stride + column
            , let next = start + ((row + 1) `mod` rowCount) * stride + column
            ]
      in ("g " ++ name) : vertices ++ ("s 1" : faces ++ groups (start + length positions) remaining)
