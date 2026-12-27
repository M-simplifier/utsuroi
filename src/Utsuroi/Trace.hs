-- | Small frame-local emitters. Positions stay in the caller's coordinate
-- type. A trail keeps at most the previous knot, a burst needs no history.
module Utsuroi.Trace
  ( Knot(..), Span(..), trail, trailBy, Particle(..), burst ) where

import Utsuroi.Signal (scatter)

data Knot a p = Knot
  { point :: !p, age :: !a, fraction :: !a, width :: !a, strength :: !a
  } deriving (Eq,Show)
data Span a p = Span { front :: !(Knot a p), back :: !(Knot a p) }
  deriving (Eq,Show)

finite :: RealFloat a => a -> Bool
finite x = not (isNaN x || isInfinite x)

-- | Newest first. Age runs from zero to the lifetime, inclusive to allow
-- a zero-width tail. Invalid knots break continuity. Equal ages are legal.
trail :: RealFloat a => a -> (a -> a) -> (a -> a) -> [(p,a)] -> [Span a p]
trail = trailBy (\_ _ -> True)

-- | Supply an extra continuity test, e.g. to suppress teleport streaks.
trailBy :: RealFloat a => (p -> p -> Bool) -> a -> (a -> a) -> (a -> a)
        -> [(p,a)] -> [Span a p]
trailBy joins lifetime widthAt powerAt
  | lifetime > 0 && finite lifetime = go Nothing
  | otherwise = const []
  where
    go _ [] = []
    go prev ((p,t):xs)
      | t >= 0 && t <= lifetime && finite w && finite power =
          let k = Knot p t u (max 0 w) (max 0 power)
              rest = go (Just k) xs
          in case prev of
            Just a | age a <= t && joins (point a) p -> Span a k : rest
            _ -> rest
      | otherwise = go Nothing xs
      where
        u = t / lifetime
        w = widthAt u
        power = powerAt u

data Particle a = Particle
  { index :: !Int, elapsed :: !a, progress :: !a
  , randomX :: !a, randomY :: !a, randomZ :: !a
  } deriving (Eq,Show)

-- | Seed, count, interval between births (zero for a simultaneous burst),
-- lifetime, age of the event. Half-open lifetimes, stable launch indices.
-- Only visit the active slice, using binary search even after a long seek.
burst :: RealFloat a => Int -> Int -> a -> a -> a -> [Particle a]
burst seed count step lifetime t
  | count <= 0 || not (all finite [step,lifetime,t]) ||
    t < 0 || lifetime <= 0 || step < 0 = []
  | otherwise =
      [ Particle i a (a / lifetime) (randomAt 0 i) (randomAt 1 i) (randomAt 2 i)
      | i <- [lower lifetime .. lower 0 - 1], let a = elapsedAt i ]
  where
    randomAt channel i = scatter seed (3*i+channel)
    elapsedAt i = t - fromIntegral i * step
    lower threshold = go 0 count
      where
        go lo hi | lo >= hi = lo
                 | elapsedAt mid < threshold = go lo mid
                 | otherwise = go (mid+1) hi
          where mid = lo + div (hi-lo) 2
