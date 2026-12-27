-- | A finite score interpreted as a periodic, continuously moving set of
-- spheres. Lengths in metres, time in beats. Right handed, Y up.
-- 'Score' is an editable document. Validate with 'compile' once on change
-- and keep the opaque 'Pattern' in the render loop.
module Utsuroi
  ( V3(..), add, sub, scale, dot, norm, cross, Beat
  , Key(..), Bead(..), Form(..), Score(..), helix, bloom, torus, orbit
  , check, delayStrand, delayBead, sample, atKey, segments
  , Pattern, compile, frame, lookupBead, speedBound, accelerationBound
  ) where

import qualified Data.IntMap.Strict as M
import qualified Data.Set as S

type Beat = Double

data V3 = V3 !Double !Double !Double deriving (Eq, Ord, Show)

add, sub, cross :: V3 -> V3 -> V3
add (V3 x y z) (V3 a b c) = V3 (x+a) (y+b) (z+c)
sub (V3 x y z) (V3 a b c) = V3 (x-a) (y-b) (z-c)
cross (V3 x y z) (V3 a b c) = V3 (y*c-z*b) (z*a-x*c) (x*b-y*a)

scale :: Double -> V3 -> V3
scale k (V3 x y z) = V3 (k*x) (k*y) (k*z)

dot :: V3 -> V3 -> Double
dot (V3 x y z) (V3 a b c) = x*a+y*b+z*c

norm :: V3 -> Double
norm v = sqrt (dot v v)

-- | Stable zero-based (strand, bead) address, independent of camera and time.
data Key = Key !Int !Int deriving (Eq, Ord, Show)

data Bead = Bead
  { key      :: !Key
  , center   :: !V3
  , radius   :: !Double -- ^ Physical support. Never includes glow.
  , velocity :: !V3     -- ^ Analytic derivative in metres per beat.
  } deriving (Eq, Show)

data Form = Helix | Bloom | Torus | Orbit deriving (Eq, Ord, Show, Enum, Bounded)

data Score = Score
  { form       :: !Form
  , strands    :: !Int
  , beads      :: !Int       -- ^ Per strand.
  , spanRadius :: !Double    -- ^ Horizontal scale.
  , height     :: !Double    -- ^ Vertical scale.
  , turns      :: !Double    -- ^ Winding, or phase progression for Bloom.
  , period     :: !Beat
  , core       :: !Double
  , phase      :: !Beat      -- ^ Positive advances the whole score.
  , offsets    :: [(Int, Beat)] -- ^ Positive delays a strand.
  , pins       :: [(Key, Beat)] -- ^ Additional local delays.
  } deriving (Eq, Show)

helix, bloom, torus, orbit :: Score
helix = Score Helix 2 72 4 14 1.75 8 0.18 0 [] []
bloom = Score Bloom 8 48 6 5 1 8 0.115 0 [] []
torus = Score Torus 3 120 5 4 3 12 0.105 0 [] []
orbit = Score Orbit 12 40 5 6 2 16 0.09 0 [] []

inRange :: Ord a => a -> a -> a -> Bool
inRange a b x = a <= x && x <= b

validTime :: Beat -> Bool
validTime = inRange (-1000000) 1000000

validKey :: Score -> Key -> Bool
validKey s (Key i j) = i >= 0 && i < strands s && j >= 0 && j < beads s

-- | Reject ambiguous or nonfinite edits. No implicit clamping or renumbering.
check :: Score -> Either String Score
check s
  | not (inRange 1 256 (strands s)) = Left "strands outside 1..256"
  | not (inRange 1 2048 (beads s)) = Left "beads outside 1..2048"
  | strands s * beads s > 65536 = Left "more than 65536 beads"
  | not (inRange 0.001 10000 (spanRadius s)) = Left "spanRadius outside 0.001..10000"
  | not (inRange 0 10000 (height s)) = Left "height outside 0..10000"
  | not (inRange (-64) 64 (turns s)) = Left "turns outside -64..64"
  | not (inRange 0.01 100000 (period s)) = Left "period outside 0.01..100000"
  | not (inRange 0.0001 1000 (core s)) = Left "core outside 0.0001..1000"
  | not (validTime (phase s)) = Left "phase outside +/-1000000 beats"
  | not (unique (strands s) (offsets s)) = Left "duplicate or excessive offsets"
  | not (all (\(i,t) -> validKey s (Key i 0) && validTime t) (offsets s)) = Left "invalid strand offset"
  | not (unique (strands s * beads s) (pins s)) = Left "duplicate or excessive pins"
  | not (all (\(k,t) -> validKey s k && validTime t) (pins s)) = Left "invalid bead pin"
  | otherwise = Right s
  where
    unique n xs = length (take (n+1) xs) <= n && S.size (S.fromList (map fst xs)) == length xs

setDelay :: Eq k => k -> Beat -> [(k,Beat)] -> [(k,Beat)]
setDelay k t xs = [(k,t) | t /= 0] ++ filter ((/= k) . fst) xs

-- | Set, rather than accumulate, a strand delay. Zero clears the edit.
delayStrand :: Int -> Beat -> Score -> Score
delayStrand i t s = s { offsets = setDelay i t (offsets s) }

-- | Set an individual delay, added to the strand's delay.
delayBead :: Key -> Beat -> Score -> Score
delayBead k t s = s { pins = setDelay k t (pins s) }

-- | Cache only the edited keys. No replay log or frame counter is needed.
data Pattern = Pattern !Score !(M.IntMap Beat) !(M.IntMap Beat)

index :: Key -> Int
index (Key i j) = 2048*i+j

compile :: Score -> Either String Pattern
compile s = do
  _ <- check s
  pure (Pattern s (M.fromList (offsets s)) (M.fromList [(index k,d) | (k,d) <- pins s]))

-- | Empty for an invalid document or a time outside +/-1,000,000 beats.
sample :: Score -> Beat -> [Bead]
sample s t = either (const []) (\p -> frame p t) (compile s)

frame :: Pattern -> Beat -> [Bead]
frame p@(Pattern s _ _) t
  | validTime t = [place p t (Key i j) | i <- [0 .. strands s-1], j <- [0 .. beads s-1]]
  | otherwise = []

atKey :: Score -> Key -> Beat -> Maybe Bead
atKey s k t = either (const Nothing) (\p -> lookupBead p k t) (compile s)

lookupBead :: Pattern -> Key -> Beat -> Maybe Bead
lookupBead p@(Pattern s _ _) k t
  | validKey s k && validTime t = Just (place p t k)
  | otherwise = Nothing

-- | Same-ID endpoints. For curved motion, inflate a chord by
-- @accelerationBound s * (b-a)^2 / 8@ for a conservative broad phase.
segments :: Score -> Beat -> Beat -> [(Bead,Bead)]
segments s a b = case compile s of
  Left _ -> []
  Right p -> zip (frame p a) (frame p b)

tau :: Double
tau = 2*pi

-- Polar lifting with a rotating basis. All primes below are with respect to w.
polar :: Double -> Double -> Double -> Double -> Double -> Double -> Double -> (V3,V3)
polar a r y z dr dy dz =
  let c = cos a
      s = sin a
      liftAt x h d = V3 (c*x-s*d) h (s*x+c*d)
  in (liftAt r y z, liftAt (dr-z) dy (dz+r))

place :: Pattern -> Beat -> Key -> Bead
place (Pattern s ds ps) t k@(Key i j) = Bead k p (core s) (scale omega v)
  where
    omega = tau / period s
    w = omega * (t + phase s - M.findWithDefault 0 i ds - M.findWithDefault 0 (index k) ps)
    a = tau * fromIntegral i / fromIntegral (strands s)
    r = spanRadius s
    h = height s
    u = tau * fromIntegral j / fromIntegral (beads s)
    (p,v) = case form s of
      Helix ->
        let f = fromIntegral j / fromIntegral (max 1 (beads s - 1))
        in polar (a + tau*turns s*f + w) r (h*(f-0.5)) 0 0 0 0
      Bloom ->
        let q = (1-cos u)*0.5
            b = w + turns s*a + 0.45*sin u
            c = cos b
            l = sin b
            tip = r*0.79*q
            side = r*0.295*sin u
        in polar (a+w) (0.21*r + tip*(0.77+0.23*c))
             (h*((q-0.42)*l-0.08*sin (2*u))) (side*(0.75+0.25*c))
             (-0.23*tip*l) (h*(q-0.42)*c) (-0.25*side*l)
      Torus ->
        let b = turns s*u+a-w
        in polar (u+w) (r*(0.72+0.28*cos b)) (0.5*h*sin b) 0
             (0.28*r*sin b) (-0.5*h*cos b) 0
      Orbit ->
        -- A Clifford torus knot in S^3, an SO(4) double rotation,
        -- then an orthographic projection dropping the fourth coordinate.
        let b = turns s*u+a
            d = r / sqrt 2
            e = h / (2*sqrt 2)
            x = cos u*cos w-sin b*sin w
            dx = -cos u*sin w-sin b*cos w
            y = sin u*cos (2*w)-cos b*sin (2*w)
            z = sin u*sin (2*w)+cos b*cos (2*w)
        in (V3 (d*x) (e*y) (d*z), V3 (d*dx) (-2*e*z) (2*d*y))

-- | Uniform upper bounds for valid scores. The rotating horizontal basis
-- contributes |p|+|p'| to speed and |p|+2|p'|+|p''| to acceleration.
-- Orbit's two planes have angular rates 1 and 2 on the unit 3-sphere.
speedBound, accelerationBound :: Score -> Double
speedBound s = (tau / period s) * case form s of
  Helix -> r
  Bloom -> 1.6*r + 0.58*h
  Torus -> 1.28*r + 0.5*h
  Orbit -> 2 * max r (0.5*h)
  where r = spanRadius s; h = height s
accelerationBound s = let w = tau / period s in w*w * case form s of
  Helix -> r
  Bloom -> 2.1*r + 0.58*h
  Torus -> 1.84*r + 0.5*h
  Orbit -> 4 * max r (0.5*h)
  where r = spanRadius s; h = height s
