-- | Local-space swept spheres for real-time simulations. A step treats
-- each moving centre as a chord. Use Utsuroi.Clearance to bound curved
-- trajectories when designing or checking a route offline.
module Utsuroi.Contact (swept, contacts, loopContacts) where

import Utsuroi
import Utsuroi.Cue (Cue, interval, candidateSegments)

finite :: Double -> Bool
finite x = not (isInfinite x || isNaN x)

valid :: V3 -> Bool
valid (V3 x y z) = finite x && finite y && finite z

-- | Sum of radii and relative centres at the two ends of a step.
-- The start belongs to this step, the end belongs to the next. A strict
-- overlap at the end implies contact just before it by continuity.
swept :: Double -> V3 -> V3 -> Bool
swept r a@(V3 x y z) b@(V3 u v w)
  | r < 0 || not (finite r && valid a && valid b) = False
  | size == 0 = True
  | size > 1e60 || size < 1e-60 =
      test (r/size) (V3 (x/size) (y/size) (z/size)) (V3 (u/size) (v/size) (w/size))
  | otherwise = test r a b
  where
    size = max r (max (max (abs x) (abs u)) (max (max (abs y) (abs v)) (max (abs z) (abs w))))
    test radiusSum p q
      | dot p p <= rr || dot q q < rr = True
      | dot p d >= 0 || dot q d <= 0 = False
      | otherwise = let n = cross p q in dot n n <= rr * dot d d
      where
        rr = radiusSum*radiusSum
        d = sub q p

along :: V3 -> V3 -> Double -> V3
along a b t
  | t <= 0 = a
  | t >= 1 = b
  | otherwise = add (scale (1-t) a) (scale t b)

-- | Key-ordered contacts during @[from,to)@. Supply the radius and both
-- endpoints of the runner in the cue's local space for the *entire* step.
-- Clipping the runner and the live cores uses the same time interval.
-- Test for any contact with @not . null@ to stop on the first hit.
contacts :: Cue -> Beat -> Beat -> Double -> V3 -> V3 -> [Key]
contacts q from to r a b
  | not (r >= 0 && r <= 1e50 && inBounds a && inBounds b) = []
  | otherwise = case interval q from to of
      Nothing -> []
      Just (x,y) ->
        let at t = along a b ((t-from)/(to-from))
            p = at x
            h = at y
            bound = 0.5*norm (sub h p) + r
        in [key l | (l,k) <- candidateSegments q from to (along p h 0.5) bound,
                    swept (r+radius l) (sub p (center l)) (sub h (center k))]
  where
    inBounds (V3 x y z) = abs x <= 1e50 && abs y <= 1e50 && abs z <= 1e50

-- | Repeat the cue over @[0,len)@. Pass increasing *unwrapped* beats.
-- Split the runner at each seam, never drawing a chord across the reset.
-- Results concatenate in cycle order. A key may recur in a later cycle.
-- Work scales with the number of cycles crossed. Use bounded tick windows.
loopContacts :: Cue -> Beat -> Beat -> Beat -> Double -> V3 -> V3 -> [Key]
loopContacts q len from to r a b
  | not (len > 0 && len <= 1e6 && from < to && finite from && finite to) = []
  | from >= 0 && to <= len = contacts q from to r a b
  | otherwise = concatMap visit [first .. lastCycle]
  where
    start = toRational from
    stop = toRational to
    width = toRational len
    first = floor (start/width) :: Integer
    lastCycle = ceiling (stop/width)-1
    at t = along a b (fromRational ((t-start)/(stop-start)))
    visit i =
      let shift = fromInteger i * width
          u = max start shift
          v = min stop (shift+width)
      in contacts q (fromRational (u-shift)) (fromRational (v-shift)) r (at u) (at v)
