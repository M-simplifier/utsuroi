{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.Text as Text
import System.Exit (die)
import System.IO (hSetBinaryMode, stdout)
import Utsuroi (Beat, V3 (..))
import Utsuroi.Flow
import Utsuroi.Json.Value (Json (..), decimal, encodeJson)
import Utsuroi.Phenomena
import qualified Utsuroi.Signal as Signal

main :: IO ()
main = do
  tide <- either die pure tideThreads
  hSetBinaryMode stdout True
  BS.putStr (encodeJson (Object [("tideThreads", scene tide)]))
  BS.putStr "\n"

duration :: Beat
duration = 7.5

-- Two moving currents pull the tide into a trough and a crest. An updraft
-- catches embers that rise out of the blue-green threads.
tideThreads :: Either String Phenomenon
tideThreads = do
  current <- report "first eddy" (vortex (V3 (-1.75) 0.21 0) (V3 0.12 0.06 1) 2.64 7.0)
  crossing <- report "second eddy" (vortex (V3 1.25 0.45 0) (V3 (-0.19) 0.26 1) 2.55 (-5.8))
  curlPulse <- report "eddy pulse" (oscillate 6.8 1.9 (modulate (const (0.25, 0)) current))
  sidelight <- report "side current" (localWind (V3 1.57 0.06 0.13) 2.4 (V3 0.9 0.81 (-0.13)))
  gust <- report "gust timing" (gate 0.4 2.02 4.06 6.5 sidelight)
  let tide = uniformFlow (V3 1.37 0.081 0.035) <> moveFlow sway (current <> curlPulse) <> crossing <> gust
  tracers <- traverse (makeTracer tide) [0 .. 91]
  embers <- traverse (makeEmber tide) [0 .. 20]
  pure (mconcat tracers <> mconcat embers)

sway :: Motion
sway = Motion $ \beat ->
  let p = 0.91 * beat - 0.4
      q = 0.61 * beat
  in Kinematics (V3 (0.28 * sin p) (0.25 * cos q) (0.09 * sin q))
                (V3 (0.2548 * cos p) (-0.1525 * sin q) (0.0549 * cos q))

makeTracer :: Flow -> Int -> Either String Phenomenon
makeTracer tide index = do
  path <- report "tracer path" (advect 172 birth end tide start)
  pure (mark identifier "current" (Window birth end) path look)
  where
    identifier = childId (rootId "current") (show index)
    variationAt = variation 912 identifier
    lane = index `mod` 4
    birth = -2.45 + 0.087 * fromIntegral index + 0.038 * variationAt "time"
    lifespan = 4.97 + 0.95 * variationAt "lifespan"
    end = birth + lifespan
    theta = 1.22 * birth + 0.63 * fromIntegral lane
    ribbon = (fromIntegral lane - 1.5) * 0.47
    start = V3 (-5.32 + 0.26 * variationAt "x")
               (-0.14 + ribbon + 0.24 * sin theta + 0.19 * (variationAt "y" - 0.5))
               (0.40 * cos theta + 0.26 * (variationAt "z" - 0.5))
    ink = blend (clamp (fromIntegral lane / 3 + 0.12 * (variationAt "ink" - 0.5)))
                (Color 0.25 0.61 1) (Color 0.37 0.97 0.80)
    look beat = Look size (blend (0.14 + 0.16 * sparkle) ink (Color 0.87 1 0.84))
                       (life * (0.61 + 0.36 * sparkle)) (0.47 + 0.53 * sparkle)
      where
        age = beat - birth
        life = smooth 0 0.31 age * (1 - smooth (lifespan - 0.95) lifespan age) * smooth 0 0.52 beat
             * (1 - smooth 6.8 duration beat)
        sparkle = 0.5 + 0.5 * sin (5.9 * age + 2 * pi * variationAt "sparkle")
        size = 0.038 + 0.028 * variationAt "size" + 0.013 * sparkle

makeEmber :: Flow -> Int -> Either String Phenomenon
makeEmber tide index = do
  path <- report "ember path" (bakeMotion 128 (lifespan / 128) field (Kinematics start impulse))
  let absolute = Motion (atMotion path . subtract birth)
  pure (mark identifier "ember" (Window birth (birth + lifespan)) absolute look)
  where
    identifier = childId (rootId "ember") (show index)
    variationAt = variation 289 identifier
    birth = 0.88 + 0.183 * fromIntegral index + 0.073 * variationAt "time"
    lifespan = 1.99 + 0.53 * variationAt "life"
    start = V3 (0.04 + 0.56 * (variationAt "x" - 0.5))
               (-0.60 + 0.52 * (variationAt "y" - 0.5))
               (0.54 * (variationAt "z" - 0.5))
    impulse = V3 (0.75 + 1.1 * variationAt "right") (0.81 + 1.28 * variationAt "up")
                 (0.47 * (variationAt "depth" - 0.5))
    field = Field (\age -> accelerationAt (flowDrag 1.49 tide) (birth + age))
           <> uniformField (V3 0 0.47 0.026)
    look beat = Look size tint (life * (0.87 + 0.13 * spark)) (0.61 + 0.82 * spark)
      where
        age = beat - birth
        life = smooth 0 0.21 age * (1 - smooth (lifespan - 0.91) lifespan age)
        heat = 1 - smooth 0 lifespan age
        spark = 0.5 + 0.5 * cos (7.6 * age + 2 * pi * variationAt "flicker")
        tint = blend heat (Color 0.95 0.31 0.51) (Color 1 0.88 0.58)
        size = 0.047 + 0.033 * variationAt "size" + 0.012 * heat

report :: Show e => String -> Either e a -> Either String a
report label = either (Left . ((label <> " — ") <>) . show) Right

smooth :: Double -> Double -> Double -> Double
smooth = Signal.smooth Signal.cpu

clamp :: Double -> Double
clamp = max 0 . min 1

blend :: Double -> Color -> Color -> Color
blend t (Color r g b) (Color u v w) = let (x, y, z) = Signal.rgbMix (r, g, b) (u, v, w) t in Color x y z

scene :: Phenomenon -> Json
scene effect = Object
  [ ("duration", decimal duration)
  , ("cues", Object [("gust", decimal 2.02), ("ebb", decimal 4.06)])
  , ("frames", Array [frame (duration * fromIntegral tick / fromIntegral subdivisions)
                     | tick <- [0 .. subdivisions]])
  ]
  where
    subdivisions = 96 :: Int
    frame beat = Object
      [ ("beat", decimal beat)
      , ("marks", Array (map renderMark (samplePhenomenon effect beat)))
      ]

renderMark :: Mark -> Json
renderMark sample =
  let V3 x y z = position (markMotion sample)
      Look radius (Color r g b) opacity glow = markLook sample
  in Object
       [ ("id", Array (map (String . Text.pack) (idParts (markId sample))))
       , ("tag", String (Text.pack (markTag sample)))
       , ("xyz", Array (map rounded [x, y, z]))
       , ("rgb", Array (map rounded [r, g, b]))
       , ("radius", rounded radius)
       , ("opacity", rounded opacity)
       , ("glow", rounded glow)
       ]
  where
    rounded n
      | isNaN n || isInfinite n = decimal n
      | otherwise = decimal (fromInteger (round (n * 10000)) / 10000)
