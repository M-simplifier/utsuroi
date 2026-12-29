-- | A dense wave built around a moving opening. Coordinates are local
-- metres, with the rings in XY. Supply the same two poses for drawing
-- trails and testing one linear simulation step. No clock is imposed.
module Utsuroi.Wave
  ( Wave, wave, count, outerRadius, Pose(..), clearRadius
  , foldChords, foldCandidates, contacts
  ) where

import Data.Array.Unboxed (UArray, listArray, (!))
import Data.List qualified as List
import Utsuroi (Key(..), V3(..), sub)
import Utsuroi.Contact (swept)

-- | Centre of the opening, spin (radians), additional outer twist
-- (radians), signed outer Z displacement (metres). At radial fraction
-- u the ring rotates by spin + u*twist and rises by u^2*depth.
-- A single ring has u = 0. Time and easing belong to the host.
data Pose = Pose !V3 !Double !Double !Double deriving (Eq, Show)

-- Compile the circle tables once. An odd ring is staggered half a bead.
data Ring = Ring !Int !Double !Double !Int !(UArray Int Double)
data Wave = Wave !Int !Double !Double ![Ring]

-- | @wave rings pitch core gap@. Centre radii start at gap + core and
-- increase by pitch. Round counts up to complete twelve-fold orbits
-- so that the arc spacing never exceeds pitch. Thickness and spacing
-- are independent. Sparse settings can leave other paths through.
wave :: Int -> Double -> Double -> Double -> Either String Wave
wave rings pitch core gap
  | rings < 1 || rings > 1024 = Left "expected 1..1024 rings"
  | not (pitch >= 1e-6 && pitch <= 1e6 && core >= 1e-6 && core <= 1e6
         && gap >= 0 && gap <= 1e6) = Left "invalid wave pitch, core radius or gap"
  | lastRadius + core > 1e6 = Left "wave extends beyond 1000000 metres"
  | total > 1048576 = Left "more than 1048576 cores"
  | otherwise = Right (Wave preparedCount core (lastRadius+core) circles)
  where
    radial i = gap + core + fromIntegral i * pitch
    lastRadius = radial (rings-1)
    sizes = [12 * ceiling (2*pi*radial i / (12*pitch)) | i <- [0..rings-1]]
    total = sum sizes
    circles = zipWith make [0..] sizes
    preparedCount = sum [n | Ring _ _ _ n _ <- circles]
    make i size =
      let n = fromInteger size
          u = fromIntegral i / fromIntegral (max 1 (rings-1))
          direction j = let a = 2*pi*fromIntegral j / fromIntegral n in [cos a, sin a]
      in Ring i (radial i) u n (listArray (0,2*n-1) (concatMap direction [0..n-1]))

-- | Number of stable keys. Force once before a latency-sensitive loop
-- to prepare the direction tables.
count :: Wave -> Int
count (Wave n _ _ _) = n

-- | Outermost extent in XY from the opening centre, including the core.
outerRadius :: Wave -> Double
outerRadius (Wave _ _ extent _) = extent

valid :: V3 -> Bool
valid (V3 x y z) = abs x <= 1e7 && abs y <= 1e7 && abs z <= 1e7

legal :: Pose -> Bool
legal (Pose p spinAngle twist rise) =
  valid p && abs spinAngle <= 1e6 && abs twist <= 1e6 && abs rise <= 1e6

angle :: Pose -> Ring -> Double
angle (Pose _ spinAngle twist _) (Ring i _ u n _) =
  spinAngle + u*twist + if odd i then pi/fromIntegral n else 0

height :: Pose -> Ring -> Double
height (Pose (V3 _ _ z) _ _ rise) (Ring _ _ u _ _) = z + u*u*rise

sizeOf :: V3 -> Double
sizeOf (V3 x y z) = abs x + abs y + abs z

-- | Conservative radius about the linearly moving opening axis. If both
-- endpoint XY offsets of a linear runner, plus its radius, are strictly
-- below this value then the whole step clears all cores, at any Z.
-- Zero indicates no positive guarantee. Includes a floating-point pad.
clearRadius :: Wave -> Pose -> Pose -> Double
clearRadius (Wave _ core extent rings) a@(Pose p _ _ _) b@(Pose q _ _ _)
  | not (legal a && legal b) = 0
  | otherwise = max 0 (List.foldl' closest extent rings - core - pad)
  where
    pad = 1e-12 * (1 + sizeOf p + sizeOf q + extent)
    -- Every chord on one ring is a rotation of the same chord.
    -- Its nearest point to the moving axis is the midpoint.
    closest best ring =
      let Placement _ _ _ x y = place a ring
          Placement _ _ _ u v = place b ring
      in min best (0.5 * sqrt ((x+u)*(x+u) + (y+v)*(y+v)))

-- One scaled rotation per ring and endpoint.
data Placement = Placement !Double !Double !Double !Double !Double

place :: Pose -> Ring -> Placement
place pose@(Pose (V3 x y _) _ _ _) ring@(Ring _ r _ _ _) =
  let theta = angle pose ring
  in Placement x y (height pose ring) (r*cos theta) (r*sin theta)

point :: Placement -> Double -> Double -> V3
point (Placement x y z c s) u v = V3 (x + (c*u-s*v)) (y + (s*u+c*v)) z
{-# INLINE point #-}

-- The mid-step XY runner centre in the translating frame, its distance
-- to the axis and a disc enclosing its sweep, plus the world Z endpoints.
data Query = Query
  { midX :: !Double, midY :: !Double, radialDistance :: !Double
  , reach :: !Double, startZ :: !Double, endZ :: !Double, zReach :: !Double
  }

query :: Wave -> Pose -> Pose -> Double -> V3 -> V3 -> Query
query (Wave _ core extent _) (Pose ca _ _ za) (Pose cb _ _ zb) body a b =
  let V3 x y _ = sub a ca
      V3 u v _ = sub b cb
      V3 _ _ p = a
      V3 _ _ q = b
      h = (x+u)*0.5
      k = (y+v)*0.5
      pad = 1e-12 * (1 + extent + body + sizeOf a + sizeOf b
                      + sizeOf ca + sizeOf cb + abs za + abs zb)
      support = core + body + pad
      len i j = sqrt (i*i+j*j)
  in Query h k (len h k) (support + 0.5*len (x-u) (y-v)) p q support

-- Inclusive index ranges in ascending key order. A wrapped arc splits
-- into two disjoint ranges. A large sweep can legitimately visit all.
data Arc = Empty | Range !Int !Int | Wrapped !Int !Int

near :: Query -> Pose -> Pose -> Ring -> Placement -> Arc
near q a b ring@(Ring _ r _ n _) start
  | min za zb > zReach q || max za zb < negate (zReach q) = Empty
  | abs (rho-r) > bound = Empty
  | bound >= 2*small = Range 0 (n-1)
  | 2*spanKeys+1 >= n = Range 0 (n-1)
  | lo < 0 = Wrapped hi (lo+n)
  | hi >= n = Wrapped (hi-n) lo
  | otherwise = Range lo hi
  where
    za = startZ q - height a ring
    zb = endZ q - height b ring
    rho = radialDistance q
    small = min rho r
    -- If a chord can touch, its start lies within this disc around
    -- the runner midpoint. Angular travel bounds chord displacement.
    bound = reach q + r * min 2 (abs (angle b ring - angle a ring))
    -- For separation d in [0,pi], distance >= 2*small*d/pi.
    -- An extra index covers rounding of the central bead and angle.
    spanKeys = 1 + floor (fromIntegral n * bound / (4*small))
    Placement _ _ _ c s = start
    phi = atan2 (midY q*c - midX q*s) (midX q*c + midY q*s)
    mid = round (fromIntegral n * phi / (2*pi)) `mod` n
    lo = mid - spanKeys
    hi = mid + spanKeys

-- One traversal defines drawing, candidate generation and lazy hits.
-- Each branch uses exactly the same positions even at an angular seam.
walk :: (Key -> V3 -> V3 -> Double -> a -> a) -> a
     -> Wave -> Pose -> Pose -> Maybe Query -> a
walk emit seed (Wave _ core _ rings) a b selection
  | not (legal a && legal b) = seed
  | otherwise = foldr visit seed rings
  where
    visit ring@(Ring i _ _ n table) rest =
      let p = place a ring
          q = place b ring
          arc = case selection of
            Nothing -> Range 0 (n-1)
            Just body -> near body a b ring p
          run !j end tailResult
            | j > end = tailResult
            | otherwise =
                let c = table ! (2*j)
                    s = table ! (2*j+1)
                in emit (Key i j) (point p c s) (point q c s) core (run (j+1) end tailResult)
      in case arc of
           Empty -> rest
           Range lo hi -> run lo hi rest
           Wrapped hi lo -> run 0 hi (run lo (n-1) rest)
{-# INLINE walk #-}

type Step a = a -> Key -> V3 -> V3 -> Double -> a

strict :: Step a -> Key -> V3 -> V3 -> Double -> (a -> a) -> a -> a
strict step k p q r next acc = next $! step acc k p q r
{-# INLINE strict #-}

-- | Strict left fold in increasing (ring, bead) order. The callback
-- receives the key, two centres and the physical radius. For a still
-- use the same pose twice. For a warning, sample future poses.
foldChords :: Step a -> a -> Wave -> Pose -> Pose -> a
foldChords step seed w a b = walk (strict step) id w a b Nothing seed
{-# INLINE foldChords #-}

possible :: (Key -> V3 -> V3 -> Double -> a -> a) -> a
         -> Wave -> Pose -> Pose -> Double -> V3 -> V3 -> a
possible emit seed w a b body p q
  | not (body >= 0 && body <= 1e6 && valid p && valid q) = seed
  | otherwise = walk emit seed w a b (Just (query w a b body p q))
{-# INLINE possible #-}

-- | As 'foldChords', restricted to a conservative superset for a sphere
-- of the given radius moving from the first to the second position.
-- Invalid inputs visit no cores. See 'contacts' for limits.
foldCandidates :: Step a -> a -> Wave -> Pose -> Pose -> Double -> V3 -> V3 -> a
foldCandidates step seed w a b body p q =
  possible (strict step) id w a b body p q seed
{-# INLINE foldCandidates #-}

-- | Keys touching a linearly moving sphere during [0,1), in key order.
-- Uses 'swept' on relative chords. The result is lazy, so @not . null@
-- can stop on the first hit. Split at bends, cuts and loop boundaries.
-- Positions must be within +/-1e7 per coordinate, angles and rise within
-- +/-1e6, and body radius in [0,1e6]. Invalid steps yield no hits.
contacts :: Wave -> Pose -> Pose -> Double -> V3 -> V3 -> [Key]
contacts w a b body p q = possible hit [] w a b body p q
  where
    hit k start end core rest
      | swept (body+core) (sub p start) (sub q end) = k:rest
      | otherwise = rest
