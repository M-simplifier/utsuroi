-- | Fixed local arrangements carried by a rigid screw motion. Use exact
-- endpoints for a rail, or choose a pitch from the covered cross-section.
module Utsuroi.Array
  ( Formation, line, curtain, fan, arrange, move, sampleArray
  , count, arraySpeedBound, arrayAccelerationBound, maxPitch, localBeads, placement
  ) where

import Data.List (sortOn)
import qualified Data.Set as Set
import Utsuroi (Beat, V3(..), Bead(..), Key(..), add, sub, dot, cross, norm, scale)

-- | The local origin is the pivot. Axis is normalized on construction.
data Formation = Formation !Int !Double !V3 !V3 !V3 !Double ![Bead]

zero, axisY :: V3
zero = V3 0 0 0
axisY = V3 0 1 0

valid :: V3 -> Bool
valid (V3 x y z) = all (\v -> abs v <= 1e6) [x,y,z]

-- | Assign stable addresses, centres and positive radii. Duplicate keys
-- are rejected. Initial orientation is the identity, without translation.
arrange :: [(Key,V3,Double)] -> Either String Formation
arrange xs
  | n == 0 || n > 65536 = Left "expected 1..65536 points"
  | not (all legal xs) = Left "invalid array key, position or radius"
  | Set.size (Set.fromList [k | (k,_,_) <- xs]) /= n = Left "duplicate array key"
  | otherwise = Right (Formation n reach zero zero axisY 0 bodies)
  where
    n = length (take 65537 xs)
    legal (Key i j,p,r) = i >= 0 && j >= 0 && valid p && r > 0 && r <= 1e6
    bodies = sortOn key [Bead k p r zero | (k,p,r) <- xs]
    reach = maximum (0 : [norm p | (_,p,_) <- xs])

-- | Straight line including both endpoints. All beads belong to strand 0.
line :: Int -> Double -> V3 -> V3 -> Either String Formation
line n r a b
  | n < 2 || n > 65536 = Left "line needs 2..65536 centres"
  | otherwise = arrange [(Key 0 i, lerpAt i, r) | i <- [0..n-1]]
  where
    lerpAt 0 = a
    lerpAt i | i == n-1 = b
             | otherwise = add a (scale (fromIntegral i/fromIntegral (n-1)) (sub b a))

-- | Spheres centred this far apart still cover a coaxial cylinder of
-- the requested half-thickness at the midpoint between neighbours.
maxPitch :: Double -> Double -> Either String Double
maxPitch r half
  | r > 0 && r <= 1e6 && half >= 0 && half < r =
      let pitch = 2 * sqrt ((r-half)*(r+half))
      in if pitch > 0 then Right pitch else Left "pitch underflow"
  | otherwise = Left "expected 0 <= half thickness < core radius <= 1e6"

-- | Smallest equally spaced arrangement covering the segment's tube
-- (in exact arithmetic). Fail instead of truncating and leaving a gap.
curtain :: Double -> Double -> V3 -> V3 -> Either String Formation
curtain r half a b = do
  pitch <- maxPitch r half
  let distance = norm (sub b a)
  if valid a && valid b && distance > 0 && distance/pitch <= 65535
    then line (1+ceiling (distance/pitch)) r a b
    else Left "invalid endpoints or too many beads for curtain"

-- | Radial spokes in XZ, centred on +X. Arguments: spoke count, beads
-- per spoke, bead radius, inner radius, outer radius, aperture (radians).
-- A complete circle includes its seam only once.
fan :: Int -> Int -> Double -> Double -> Double -> Double -> Either String Formation
fan n m r inner outer angle
  | n < 1 || n > 65536 || m < 2 || m > 65536 || m > div 65536 n = Left "invalid fan dimensions"
  | not (inner >= 0 && inner < outer && outer <= 1e6 && angle > 0 && angle <= 2*pi) =
      Left "invalid fan span or aperture"
  | otherwise = arrange
      [ (Key i j, V3 (d*cos theta) 0 (d*sin theta), r)
      | i <- [0..n-1], let theta = angle*sector i
      , j <- [0..m-1], let d = inner + (outer-inner)*fromIntegral j/fromIntegral (m-1)]
  where
    sector i | n == 1 = 0
             | angle == 2*pi = fromIntegral i/fromIntegral n
             | otherwise = fromIntegral i/fromIntegral (n-1) - 0.5

-- | Replace the transform: origin at beat zero, velocity, rotation axis,
-- radians per beat. Positive angles follow the right-hand rule.
move :: V3 -> V3 -> V3 -> Double -> Formation -> Either String Formation
move p v axis omega (Formation n reach _ _ _ _ bs)
  | valid p && valid v && valid axis && len > 1e-12 && abs omega <= 1e4 =
      Right (Formation n reach p v (scale (1/len) axis) omega bs)
  | otherwise = Left "invalid transform or zero axis"
  where len = norm axis

count :: Formation -> Int
count (Formation n _ _ _ _ _ _) = n

arraySpeedBound, arrayAccelerationBound :: Formation -> Double
arraySpeedBound (Formation _ r _ v _ w _) = norm v + r * abs w
arrayAccelerationBound (Formation _ r _ _ _ w _) = r*w*w

-- | Stationary points relative to the moving pivot.
localBeads :: Formation -> [Bead]
localBeads (Formation _ _ _ _ _ _ bs) = bs

-- | Lift any stationary local point into the formation. The resulting
-- velocity belongs to the rigid motion. Share this function for a batch.
placement :: Formation -> Beat -> Maybe (Bead -> Bead)
placement (Formation _ _ p v axis w _) t
  | not (abs t <= 1e6) = Nothing
  | w == 0 = Just (\b -> b {center=add home (center b),velocity=v})
  | otherwise = Just spin
  where
    home = add p (scale t v)
    c = cos (t*w)
    s = sin (t*w)
    spin b =
      let x = center b
          q = add (scale c x) (add (scale s (cross axis x)) (scale ((1-c)*dot axis x) axis))
      in b {center=add home q, velocity=add v (scale w (cross axis q))}

sampleArray :: Formation -> Beat -> [Bead]
sampleArray f@(Formation _ _ p v _ w bs) t
  | w == 0 && p == zero && v == zero && abs t <= 1e6 = bs
  | otherwise = maybe [] (\apply -> map apply (localBeads f)) (placement f t)
