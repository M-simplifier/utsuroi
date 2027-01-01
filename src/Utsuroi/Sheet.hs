-- | Share a moving surface between particles and a point of support.
-- The input clock comes first. Positions are metres, Y is up and velocities
-- are per unit of that clock. Keep the same UV to follow a material point.
module Utsuroi.Sheet
  ( jetOps, minWith, maxWith
  , Support, uv, position, height, normal, velocity, unpack
  , heightAt, parametric, atUV, locateXZ
  ) where

import Utsuroi (Beat, V3 (..), scale)
import Utsuroi.Geometry (Jet, Point (..), Surface, SurfaceSample (..),
                         jetValue, liftJet, sampleSurface, surfaceNormal)
import Utsuroi.Signal (Ops (..), cpu)

-- | Interpret "Utsuroi.Signal" while differentiating a formula. Clamps
-- have zero slope at both ends. Fractional part uses the right-hand
-- slope at integers. Comparisons follow only the selected branch.
-- For physical velocities make both value and slope meet at seams.
jetOps :: Ops Jet
jetOps = Ops clamp (liftJet (fract cpu) (const 1)) choose
  where
    clamp x
      | jetValue x <= 0 = 0
      | jetValue x >= 1 = 1
      | otherwise = x
    choose a b yes no = if jetValue a < jetValue b then yes else no

-- | Smaller of two values. Ties follow the first argument.
minWith :: Ops a -> a -> a -> a
minWith ops a b = chooseLT ops b a b a
{-# INLINE minWith #-}

-- | Larger of two values. Ties follow the first argument.
maxWith :: Ops a -> a -> a -> a
maxWith ops a b = chooseLT ops a b b a
{-# INLINE maxWith #-}

-- | A finite sample with an upward unit normal. The caller owns the
-- domain, acceptable slope, footprint and choice between overlapping sheets.
data Support = Support !Double !Double !V3 !V3 !V3 deriving (Eq, Show)

-- | Material coordinates, in the author's units.
uv :: Support -> (Double, Double)
uv (Support u v _ _ _) = (u,v)

-- | Evaluated world point, including the actual XZ reached by 'locateXZ'.
position :: Support -> V3
position (Support _ _ p _ _) = p

height :: Support -> Double
height (Support _ _ (V3 _ y _) _ _) = y

normal :: Support -> V3
normal (Support _ _ _ n _) = n

-- | Time derivative at fixed UV. A travelling crest can move at a
-- different speed from every point on the sheet.
velocity :: Support -> V3
velocity (Support _ _ _ _ w) = w

-- | Height, upward normal and material velocity as plain numbers.
unpack :: Support -> (Double, (Double,Double,Double), (Double,Double,Double))
unpack p = (height p, triple (normal p), triple (velocity p))
  where triple (V3 x y z) = (x,y,z)

-- | Direct query for @h time x z@. One evaluation, no inverse solve.
-- The horizontal components of material velocity are zero.
heightAt :: (Jet -> Jet -> Jet -> Jet) -> Beat -> Double -> Double -> Maybe Support
heightAt h t x z = atUV (\u v b -> Point u (h b u v) v) t (x,z)
{-# INLINE heightAt #-}

-- | Adapt @f time u v = (x,y,z)@ to the parameter-first order of
-- "Utsuroi.Geometry". A polymorphic f can also place render vertices.
parametric :: (Jet -> Jet -> Jet -> (Jet,Jet,Jet)) -> Surface
parametric f u v t = case f t u v of (x,y,z) -> Point x y z
{-# INLINE parametric #-}

-- | Evaluate a particular point. Reject a nonfinite sample, degenerate
-- tangents or a nearly vertical tangent plane (abs normal Y <= 1e-12).
atUV :: Surface -> Beat -> (Double, Double) -> Maybe Support
atUV sheet t (u,v)
  | finite t && finite u && finite v = support u v (sampleSurface sheet u v t)
  | otherwise = Nothing
{-# INLINE atUV #-}

support :: Double -> Double -> SurfaceSample -> Maybe Support
support u v s = do
  n@(V3 _ ny _) <- surfaceNormal s
  let w@(V3 x y z) = surfaceVelocity s
  if abs ny > 1e-12 && finite x && finite y && finite z
    then Just (Support u v (surfacePosition s) (if ny < 0 then scale (-1) n else n) w)
    else Nothing

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

-- | @locateXZ sheet tolerance time (x,z) seedUV@ inverts a local
-- horizontal projection. Use a nearby seed, often the previous UV.
-- Tolerance is a positive Euclidean XZ distance in metres. At most eight
-- Newton steps, each trying up to five decreasing step sizes. The surface
-- must be safe to evaluate outside the intended patch. Check 'uv' against
-- the patch after solving. No global uniqueness or nearest-hit guarantee.
-- Returns 'Nothing' on invalid input, singular projection or failure to
-- reach tolerance. This is an instantaneous query, not a swept test.
locateXZ :: Surface -> Double -> Beat -> (Double, Double) -> (Double, Double) -> Maybe Support
locateXZ sheet tol t (x,z) seed
  | tol > 0 && finite tol && finite t && finite x && finite z =
      sample seed >>= solve (8 :: Int)
  | otherwise = Nothing
  where
    sample (u,v)
      | finite u && finite v =
          let s = sampleSurface sheet u v t
              V3 px _ pz = surfacePosition s
              V3 xu _ zu = surfaceDerivativeU s
              V3 xv _ zv = surfaceDerivativeV s
              -- Scale columns independently. UV may use unrelated units.
              su = max (abs xu) (abs zu)
              sv = max (abs xv) (abs zv)
              a = xu / su
              b = xv / sv
              c = zu / su
              d = zv / sv
              det = a*d - b*c
              dx = x-px
              dz = z-pz
              err = distance dx dz
              du = ((d*dx - b*dz) / det) / su
              dv = ((a*dz - c*dx) / det) / sv
          in if su > 0 && sv > 0 && abs det > 1e-12 && finite dx && finite dz && finite err
               then Just (u,v,s,err,det,du,dv)
               else Nothing
      | otherwise = Nothing

    solve left (u,v,s,err,det,du,dv)
      | err <= tol = support u v s
      | left == 0 = Nothing
      | otherwise = step 1
      where
        step k
          | k < 1/16 = Nothing
          | otherwise = case sample (u+k*du, v+k*dv) of
              Just next@(_,_,_,err',det',_,_)
                | err' < err && det*det' > 0 -> solve (left-1) next
              _ -> step (k/2)

    distance dx dz
      | r == 0 = 0
      | otherwise = r * sqrt (1 + q*q)
      where
        r = max (abs dx) (abs dz)
        q = min (abs dx) (abs dz) / r
