-- Internal broad phase. A score trajectory lives in a five-dimensional
-- time basis for each spatial coordinate. Unit-norm evaluation in this
-- basis turns ONE static ball hierarchy into bounds at every beat.
module Utsuroi.Spatial (Index, scores, arrays, nearby) where

import Data.List (zipWith5)
import Utsuroi
import Utsuroi.Array

newtype Index = Index (Beat -> Beat -> V3 -> Double -> [(Bead, Bead)])

nearby :: Index -> Beat -> Beat -> V3 -> Double -> [(Bead, Bead)]
nearby (Index query) = query

-- The tree preserves the order of the original keys. Internal nodes
-- enclose both balls, including physical radii. Each node stores one
-- centre in the embedding space and a radius measured in metres.
data Ball p = Ball !p !Double
data Tree p a = Leaf !(Ball p) ![a] | Node !(Ball p) !(Tree p a) !(Tree p a)

bound :: Tree p a -> Ball p
bound (Leaf b _) = b
bound (Node b _ _) = b

type Join p = p -> p -> (p, Double)

enclose :: Join p -> Ball p -> Ball p -> Ball p
enclose join (Ball a r) (Ball b s) =
  let (mid,d) = join a b
  in if d+s <= r then Ball a r
     else if d+r <= s then Ball b s
     else Ball mid (0.5*d + max r s)

-- Consume consecutive siblings in groups, then pair them bottom-up.
-- No sorting or spatial permutation breaks the stable key order.
build :: Join p -> [(Ball p,a)] -> Maybe (Tree p a)
build join = reduce . leaves
  where
    leaves [] = []
    leaves ((b,x):xs) =
      let (ys,zs) = splitAt 5 xs
          hull = foldl (\h (q,_) -> enclose join h q) b ys
      in Leaf hull (x:map snd ys) : leaves zs
    reduce [] = Nothing
    reduce [t] = Just t
    reduce ts = reduce (pairs ts)
    pairs (a:b:rest) = Node (enclose join (bound a) (bound b)) a b : pairs rest
    pairs rest = rest

collect :: (p -> V3) -> V3 -> Double -> Maybe (Tree p a) -> [a]
collect project point extent = maybe [] (\tree -> go tree [])
  where
    go tree tailItems =
      let Ball p r = bound tree
          delta = sub (project p) point
          d = r+extent
      in if dot delta delta > d*d then tailItems
         else case tree of
           Leaf _ xs -> xs ++ tailItems
           Node _ left right -> go left (go right tailItems)

middle :: V3 -> V3 -> V3
middle a b = scale 0.5 (add a b)

square :: V3 -> V3 -> Double
square a b = let d = sub a b in dot d d

data Five = Five !V3 !V3 !V3 !V3 !V3

joinFive :: Join Five
joinFive (Five a b c d e) (Five f g h i j) =
  (Five (middle a f) (middle b g) (middle c h) (middle d i) (middle e j),
   sqrt (square a f + square b g + square c h + square d i + square e j))

-- The cardinal polynomials for harmonics -2..2 have sum of squares 1.
-- By Cauchy-Schwarz the projection cannot increase any distance.
projectFive :: Double -> Five -> V3
projectFive angle =
  let weight k = let u = angle - (2*pi/5)*k in (1+2*cos u+2*cos (2*u))/5
      wa = weight 0
      wb = weight 1
      wc = weight 2
      wd = weight 3
      we = weight 4
  in \(Five a b c d e) -> add (add (scale wa a) (scale wb b))
                        (add (scale wc c) (add (scale wd d) (scale we e)))

scores :: Score -> Pattern -> Index
scores s p = Index query
  where
    at k = frame p (k * period s / 5)
    leaf a b c d e =
      (Ball (Five (center a) (center b) (center c) (center d) (center e)) (radius a), key a)
    tree = build joinFive (zipWith5 leaf (at 0) (at 1) (at 2) (at 3) (at 4))
    speed = speedBound s
    delay = abs (phase s) + largest (offsets s) + largest (pins s)
    largest xs = maximum (0 : map (abs . snd) xs)
    timeScale = delay + 65 * period s
    size = spanRadius s + height s + core s
    query a b point r =
      let t = a+0.5*(b-a)
          project = projectFive (t*(2*pi/period s))
          pad = roundoff size speed (timeScale + abs t) point r
          extent = r + speed * max (t-a) (b-t) + pad
      in [(x,y) | k <- collect project point extent tree,
                   Just x <- [lookupBead p k a], Just y <- [lookupBead p k b]]

-- Rigid motion is an isometry, so one ordinary 3D tree suffices.
arrays :: Formation -> Index
arrays f = Index query
  where
    speed = arraySpeedBound f
    tree = build (\a b -> (middle a b,sqrt (square a b)))
                 [(Ball (center x) (radius x),x) | x <- localBeads f]
    query a b point r =
      let t = a+0.5*(b-a)
          pad = roundoff 4000000 speed (abs t) point r
          extent = r + speed * max (t-a) (b-t) + pad
      in case (placement f a,placement f b,placement f t) of
        (Just from, Just to, Just mid) ->
          let project v = center (mid (Bead (Key 0 0) v 0 v))
          in [(from x,to x) | x <- collect project point extent tree]
        _ -> []

-- Engineering slack for Double input, time arithmetic and trig reduction.
-- No directed rounding or formal guarantees about the platform's libm.
roundoff :: Double -> Double -> Beat -> V3 -> Double -> Double
roundoff size speed time (V3 x y z) r =
  1e-12 * (1 + size + speed*time + abs x + abs y + abs z + r)
