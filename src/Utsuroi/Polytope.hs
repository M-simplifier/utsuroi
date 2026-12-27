-- | A regular 120-cell with a moving three-dimensional window.
-- The 600 vertex numbers are stable under rotation and clipping.
-- A section cuts the balls at the vertices, not the solid's polygonal faces.
module Utsuroi.Polytope
  ( Spin(..), Section(..), vertex120, slice120, foldSlice120, foldChords120
  ) where

import Data.Array (Array, (!), listArray)
import Data.Bits (testBit)
import qualified Data.IntSet as Set
import Utsuroi (V3(..))

-- | Four plane angles in radians, applied in order XW, YZ, ZW, XY.
-- A positive angle maps the first axis towards the second.
data Spin = Spin !Double !Double !Double !Double deriving (Eq, Show)

-- | Vertex ID (0..599), scaled local XYZ, unscaled rotated W, and the
-- radius fraction of the vertex ball visible in the section (0,1].
data Section = Section !Int !V3 !Double !Double deriving (Eq, Show)

data Four = Four !Double !Double !Double !Double

-- Dual construction. A tetrahedron of the 600-cell is a four-clique
-- of nearest neighbours. Ascending intersections visit each exactly once.
-- The normalized centre of that tetrahedron is the dual vertex.
vertices :: Array Int Four
vertices = listArray (0,599)
  [ centre (source ! i) (source ! j) (source ! k) (source ! m)
  | i <- [0..119]
  , let js = next ! i
  , j <- Set.toAscList js
  , let ks = Set.intersection js (next ! j)
  , k <- Set.toAscList ks
  , m <- Set.toAscList (Set.intersection ks (next ! k))
  ]
  where
    next :: Array Int Set.IntSet
    next = listArray (0,119)
      [ Set.fromDistinctAscList [j | j <- [i+1..119], adjacent (source ! i) (source ! j)]
      | i <- [0..119] ]
    adjacent (Four x y z w) (Four a b c d) = abs (x*a+y*b+z*c+w*d-phi/2) < 1e-12
    centre (Four a b c d) (Four e f g h) (Four i j k l) (Four m n o p) =
      let x = a+e+i+m
          y = b+f+j+n
          z = c+g+k+o
          w = d+h+l+p
          s = sqrt (x*x+y*y+z*z+w*w)
      in Four (x/s) (y/s) (z/s) (w/s)
{-# NOINLINE vertices #-}

phi :: Double
phi = (1 + sqrt 5) / 2

-- Ordered axes, signed half-cube, then even permutations in lexical
-- order with the signs of the nonzero coordinates chosen before permuting.
source :: Array Int Four
source = listArray (0,119) (axes ++ cube ++ golden)
  where
    axes = [Four (at 0) (at 1) (at 2) (at 3)
           | i <- [0..3::Int], s <- [-1,1], let at j = if i == j then s else 0]
    signed :: Int -> Int -> Double -> Double
    signed mask i half = if testBit mask i then half else -half
    cube = [Four (f 0) (f 1) (f 2) (f 3)
           | mask <- [0..15], let f i = signed mask i 0.5]
    golden = [Four (value a) (value b) (value c) (value d)
             | [a,b,c,d] <- evenOrders [0,1,2,3::Int] True
             , mask <- [0..7]
             , let value 0 = signed mask 0 (phi/2)
                   value 1 = signed mask 1 0.5
                   value 2 = signed mask 2 (0.5/phi)
                   value _ = 0]
    evenOrders [] positive = [[] | positive]
    evenOrders xs positive =
      [y:ys | (i,y) <- zip [0::Int ..] xs,
              ys <- evenOrders (filter (/= y) xs) (positive == even i)]

data Rotor = Rotor !Double !Double !Double !Double !Double !Double !Double !Double

finite :: Double -> Bool
finite x = not (isInfinite x || isNaN x)

prepare :: Spin -> Maybe Rotor
prepare (Spin u v w l)
  | finite u && finite v && finite w && finite l =
      Just (Rotor (cos u) (sin u) (cos v) (sin v) (cos w) (sin w) (cos l) (sin l))
  | otherwise = Nothing

rotate :: Rotor -> Four -> Four
rotate (Rotor cu su cv sv cw sw cl sl) (Four x y z d) =
  let x1 = x*cu - d*su
      d1 = x*su + d*cu
      y1 = y*cv - z*sv
      z1 = y*sv + z*cv
  in Four (x1*cl - y1*sl) (x1*sl + y1*cl) (z1*cw - d1*sw) (z1*sw + d1*cw)
{-# INLINE rotate #-}

-- | Inspect a single vertex on the unit 3-sphere, even outside the
-- window. Returns 'Nothing' for an invalid ID or non-finite angle.
-- Partially apply to a spin to share the rotor between lookups.
vertex120 :: Spin -> Int -> Maybe (V3, Double)
vertex120 spin4 = case prepare spin4 of
  Nothing -> const Nothing
  Just rot -> \i ->
    if i < 0 || i >= 600 then Nothing
    else let Four x y z w = rotate rot (vertices ! i) in Just (V3 x y z,w)

-- | Spin, XYZ scale, W centre and W half-width. A vertex on either
-- boundary has zero area and is omitted. Scale zero is a valid birth.
-- Non-finite inputs, non-positive widths and scales outside [0,1e100]
-- give an empty section. The W window stays in unit-sphere coordinates.
slice120 :: Spin -> Double -> Double -> Double -> [Section]
slice120 = walk 599 (-1) (-1) (\xs i p w s -> Section i p w s : xs) []

-- | Strict left fold in increasing vertex order. Trigonometry is shared
-- across all 600 vertices. No list of 'Section' values is constructed.
foldSlice120 :: (a -> Int -> V3 -> Double -> Double -> a) -> a
             -> Spin -> Double -> Double -> Double -> a
foldSlice120 = walk 0 600 1
{-# INLINE foldSlice120 #-}

walk :: Int -> Int -> Int -> (a -> Int -> V3 -> Double -> Double -> a) -> a
     -> Spin -> Double -> Double -> Double -> a
walk start stop step emit seed spin4 r mid width
  | not (r >= 0 && r <= 1e100 && finite mid && finite width && width > 0) = seed
  | otherwise = case prepare spin4 of
      Nothing -> seed
      Just rot ->
        let go !i !acc
              | i == stop = acc
              | otherwise =
                  let Four x y z w = rotate rot (vertices ! i)
                      offset = w - mid
                      u = offset / width
                      size = sqrt (1-u*u)
                      next = i + step
                  in if abs offset < width && size > 0
                     then go next (emit acc i (V3 (r*x) (r*y) (r*z)) w size)
                     else go next acc
        in go start seed
{-# INLINE walk #-}

-- | Match endpoint samples by vertex ID for one simulation step.
-- Supply the two spins, W centre and positive half-width. The callback
-- receives the accumulator, ID, start XYZ and W, then end XYZ and W.
-- Both endpoints are /unclipped/ and at unit scale. Attach the appropriate
-- translation and spatial scale to each before clipping the motion.
--
-- Only chords entering the open W window are visited. This includes
-- through-crossings where neither endpoint appears in 'slice120'.
-- This is a broad phase for linear interpolation, not an intersection
-- test against a particular body or a bound on a curved rotation.
foldChords120 :: (a -> Int -> V3 -> Double -> V3 -> Double -> a) -> a
              -> Spin -> Spin -> Double -> Double -> a
foldChords120 emit seed from to mid width
  | not (finite mid && finite width && width > 0) = seed
  | Just a <- prepare from, Just b <- prepare to =
      let go !i !acc
            | i == 600 = acc
            | otherwise =
                let p = vertices ! i
                    Four x y z w = rotate a p
                    Four u v h k = rotate b p
                    lo = min w k - mid
                    hi = max w k - mid
                in if lo < width && hi > negate width
                   then go (i+1) (emit acc i (V3 x y z) w (V3 u v h) k)
                   else go (i+1) acc
      in go 0 seed
  | otherwise = seed
{-# INLINE foldChords120 #-}
