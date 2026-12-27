-- | Analytic incompressible velocity fields in metres and beats. Construct a
-- flow from a vector potential, then sample its velocity and derivatives or
-- bake a particle path that can be read in any order.
module Utsuroi.Flow
  ( Flow
  , FlowSample (..)
  , Jacobian (..)
  , sampleFlow
  , applyJacobian
  , divergence
  , vorticity
  , materialAcceleration
  , Jet
  , jetValue
  , constant
  , liftJet
  , sinJet
  , cosJet
  , expJet
  , Potential
  , curl
  , FlowError (..)
  , uniformFlow
  , compactSupport
  , vortex
  , localWind
  , moveFlow
  , modulate
  , oscillate
  , gate
  , flowDrag
  , AdvectionError (..)
  , advect
  ) where

import Data.Array (Array, (!), listArray)
import qualified Data.List as List
import Utsuroi (Beat, V3 (..), add, dot, scale, sub)
import Utsuroi.Phenomena (Field (..), Kinematics (..), Motion (..), linearDrag)
import qualified Utsuroi.Signal as Signal

-- | The columns are the spatial derivatives with respect to X, Y and Z.
data Jacobian = Jacobian !V3 !V3 !V3
  deriving (Eq, Show)

data FlowSample = FlowSample
  { flowVelocity :: !V3               -- ^ Metres per beat.
  , flowJacobian :: Jacobian          -- ^ Inverse beats.
  , flowTimeDerivative :: V3          -- ^ Metres per beat squared at a fixed point.
  }
  deriving (Eq, Show)

newtype Flow = Flow [Beat -> V3 -> FlowSample]

-- Component order fixes the summation order independently of parentheses.
instance Semigroup Flow where
  Flow left <> Flow right = Flow (left ++ right)

instance Monoid Flow where
  mempty = Flow []

sampleFlow :: Flow -> Beat -> V3 -> FlowSample
sampleFlow (Flow parts) beat point = List.foldl' addSample still parts
  where
    addSample left part =
      let right = part beat point
      in FlowSample (flowVelocity left `add` flowVelocity right)
                    (zipJacobian add (flowJacobian left) (flowJacobian right))
                    (flowTimeDerivative left `add` flowTimeDerivative right)

still :: FlowSample
still = FlowSample zero (Jacobian zero zero zero) zero

zipJacobian :: (V3 -> V3 -> V3) -> Jacobian -> Jacobian -> Jacobian
zipJacobian f (Jacobian x y z) (Jacobian u v w) = Jacobian (f x u) (f y v) (f z w)

mapJacobian :: (V3 -> V3) -> Jacobian -> Jacobian
mapJacobian f (Jacobian x y z) = Jacobian (f x) (f y) (f z)

applyJacobian :: Jacobian -> V3 -> V3
applyJacobian (Jacobian x y z) (V3 a b c) = scale a x `add` scale b y `add` scale c z

divergence :: FlowSample -> Double
divergence sample = let Jacobian (V3 x _ _) (V3 _ y _) (V3 _ _ z) = flowJacobian sample
                    in x + y + z

vorticity :: FlowSample -> V3
vorticity sample =
  let Jacobian (V3 _ yx zx) (V3 xy _ zy) (V3 xz yz _) = flowJacobian sample
  in V3 (zy - yz) (xz - zx) (yx - xy)

-- | The acceleration of a tracer moving with the sampled velocity.
materialAcceleration :: FlowSample -> V3
materialAcceleration sample =
  flowTimeDerivative sample `add` applyJacobian (flowJacobian sample) (flowVelocity sample)

-- A scalar with its gradient, spatial Hessian, time derivative and mixed
-- time/space derivatives. The upper triangle keeps mixed partials shared.
data Jet = Jet !Double V3 Hessian Double V3
data Hessian = Hessian !Double !Double !Double !Double !Double !Double

jetValue :: Jet -> Double
jetValue (Jet value _ _ _ _) = value

constant :: Double -> Jet
constant value = Jet value zero (Hessian 0 0 0 0 0 0) 0 zero

coordinate :: Double -> V3 -> Double -> Jet
coordinate value spatial temporal = Jet value spatial (Hessian 0 0 0 0 0 0) temporal zero

zipHessian :: (Double -> Double -> Double) -> Hessian -> Hessian -> Hessian
zipHessian f (Hessian xx xy xz yy yz zz) (Hessian uu uv uw vv vw ww) =
  Hessian (f xx uu) (f xy uv) (f xz uw) (f yy vv) (f yz vw) (f zz ww)

scaleHessian :: Double -> Hessian -> Hessian
scaleHessian s (Hessian xx xy xz yy yz zz) = Hessian (s * xx) (s * xy) (s * xz) (s * yy) (s * yz) (s * zz)

scaleJet :: Double -> Jet -> Jet
scaleJet s (Jet value gradient hessian dt mixed) =
  Jet (s * value) (scale s gradient) (scaleHessian s hessian) (s * dt) (scale s mixed)

outerSelf :: V3 -> Hessian
outerSelf (V3 x y z) = Hessian (x * x) (x * y) (x * z) (y * y) (y * z) (z * z)

outerSymmetric :: V3 -> V3 -> Hessian
outerSymmetric (V3 x y z) (V3 u v w) =
  Hessian (2 * (x * u)) (x * v + y * u) (x * w + z * u) (2 * (y * v)) (y * w + z * v) (2 * (z * w))

hessianRows :: Hessian -> (V3, V3, V3)
hessianRows (Hessian xx xy xz yy yz zz) = (V3 xx xy xz, V3 xy yy yz, V3 xz yz zz)

-- | Lift a smooth scalar function using its first and second derivatives.
liftJet :: (Double -> Double) -> (Double -> Double) -> (Double -> Double) -> Jet -> Jet
liftJet f df ddf (Jet value gradient hessian dt mixed) =
  let slope = df value
      bend = ddf value
  in Jet (f value) (scale slope gradient)
       (zipHessian (+) (scaleHessian slope hessian) (scaleHessian bend (outerSelf gradient)))
       (slope * dt)
       (scale slope mixed `add` scale (bend * dt) gradient)

instance Num Jet where
  Jet a ga ha ta ma + Jet b gb hb tb mb = Jet (a + b) (ga `add` gb) (zipHessian (+) ha hb) (ta + tb) (ma `add` mb)
  Jet a ga ha ta ma * Jet b gb hb tb mb = Jet (a * b)
    (scale b ga `add` scale a gb)
    (zipHessian (+) (zipHessian (+) (scaleHessian b ha) (scaleHessian a hb)) (outerSymmetric ga gb))
    (ta * b + a * tb)
    (scale b ma `add` scale a mb `add` scale tb ga `add` scale ta gb)
  negate = scaleJet (-1)
  abs = liftJet abs (\x -> if x == 0 then 0 / 0 else signum x) (const 0)
  signum = liftJet signum (\x -> if x == 0 then 0 / 0 else 0) (const 0)
  fromInteger = constant . fromInteger

instance Fractional Jet where
  recip = liftJet recip (\x -> let r = recip x in -r * r) (\x -> let r = recip x in 2 * r * r * r)
  fromRational = constant . fromRational

sinJet, cosJet, expJet :: Jet -> Jet
sinJet = liftJet sin cos (negate . sin)
cosJet = liftJet cos (negate . sin) (negate . cos)
expJet = liftJet exp exp exp

-- | Given time, X, Y and Z, provide the three components of a vector
-- potential in that same coordinate system. Use twice differentiable
-- formulae wherever first derivatives of the flow are needed.
type Potential = Jet -> Jet -> Jet -> Jet -> (Jet, Jet, Jet)

-- | A curl gives zero divergence in exact arithmetic. The shared mixed
-- derivatives of the potential give analytic derivatives of the velocity.
curl :: Potential -> Flow
curl potential = Flow [sample]
  where
    sample beat (V3 x y z) =
      let t = coordinate beat zero 1
          (Jet _ ax hax _ tx, Jet _ ay hay _ ty, Jet _ az haz _ tz) =
            potential t (coordinate x ex 0) (coordinate y ey 0) (coordinate z ez 0)
          (axx, axy, axz) = hessianRows hax
          (ayx, ayy, ayz) = hessianRows hay
          (azx, azy, azz) = hessianRows haz
      in FlowSample (curlGradients ax ay az)
           (Jacobian (curlGradients axx ayx azx) (curlGradients axy ayy azy) (curlGradients axz ayz azz))
           (curlGradients tx ty tz)

curlGradients :: V3 -> V3 -> V3 -> V3
curlGradients (V3 _ xy xz) (V3 yx _ yz) (V3 zx zy _) = V3 (zy - yz) (xz - zx) (yx - xy)

data FlowError
  = InvalidCentre !V3
  | InvalidRadius !Double
  | InvalidAxis !V3
  | InvalidAngularSpeed !Double
  | InvalidWindSpeed !V3
  | InvalidOscillation !Beat !Beat
  | InvalidGate !Beat !Beat !Beat !Beat
  deriving (Eq, Show)

uniformFlow :: V3 -> Flow
uniformFlow speed = Flow [\_ _ -> still { flowVelocity = speed }]

-- | Localize a potential to a ball. The multiplier is (1 - distance²/r²)^4
-- inside the ball, smoothly joined to zero outside. Curling the resulting
-- potential includes the return flow generated by the spatial window.
compactSupport :: V3 -> Double -> Potential -> Either FlowError Potential
compactSupport centre@(V3 cx cy cz) radius potential
  | not (finiteV3 centre) = Left (InvalidCentre centre)
  | radius <= 0 || not (finite radius && finite (recip radius)) = Left (InvalidRadius radius)
  | otherwise = Right $ \t x y z ->
      let inverseRadius = recip radius
          dx = scaleJet inverseRadius (x - constant cx)
          dy = scaleJet inverseRadius (y - constant cy)
          dz = scaleJet inverseRadius (z - constant cz)
          distanceSquared = dx * dx + dy * dy + dz * dz
      in if jetValue distanceSquared >= 1 then (0, 0, 0) else
        let weight = (1 - distanceSquared) ^ (4 :: Int)
            (a, b, c) = potential t x y z
        in (weight * a, weight * b, weight * c)

-- | A vortex with a spherical support, a right-handed axis and a signed
-- angular speed in radians per beat at the centre. The core speed falls
-- away across the radius, leaving its surroundings exactly at rest.
vortex :: V3 -> V3 -> Double -> Double -> Either FlowError Flow
vortex centre axis radius spin = do
  V3 x y z <- maybe (Left (InvalidAxis axis)) Right (normalized axis)
  local <- compactSupport centre radius (\_ _ _ _ -> potentials x y z)
  if finite spin && finite amplitude then Right (curl local) else Left (InvalidAngularSpeed spin)
  where
    amplitude = spin * (radius / 8) * radius
    potentials x y z = (constant (amplitude * x), constant (amplitude * y), constant (amplitude * z))

-- | A local push whose centre has exactly the supplied velocity. Fluid
-- recirculates through the outer part of the ball to conserve volume.
localWind :: V3 -> Double -> V3 -> Either FlowError Flow
localWind centre@(V3 cx cy cz) radius speed@(V3 u v w)
  | not (finiteV3 speed) = Left (InvalidWindSpeed speed)
  | otherwise = curl <$> compactSupport centre radius potential
  where
    potential _ x y z =
      let dx = x - constant cx
          dy = y - constant cy
          dz = z - constant cz
      in (scaleJet (v / 2) dz - scaleJet (w / 2) dy,
          scaleJet (w / 2) dx - scaleJet (u / 2) dz,
          scaleJet (u / 2) dy - scaleJet (v / 2) dx)

-- | Translate where a flow acts by the given motion. Its time derivative
-- includes the motion of that region. To carry all particles with the same
-- translation, overlay a uniform flow with the desired velocity as well.
moveFlow :: Motion -> Flow -> Flow
moveFlow (Motion offset) field = Flow [sample]
  where
    sample beat point =
      let Kinematics shift speed = offset beat
          local = sampleFlow field beat (point `sub` shift)
      in local { flowTimeDerivative = flowTimeDerivative local `sub` applyJacobian (flowJacobian local) speed }

-- | Multiply by a time envelope supplying its value and derivative per beat.
modulate :: (Beat -> (Double, Double)) -> Flow -> Flow
modulate weightAt field = Flow [sample]
  where
    sample beat point =
      let (weight, rate) = weightAt beat
          local = sampleFlow field beat point
      in if weight == 0 && rate == 0 then still else
        FlowSample (scale weight (flowVelocity local))
          (mapJacobian (scale weight) (flowJacobian local))
          (scale rate (flowVelocity local) `add` scale weight (flowTimeDerivative local))

-- | Cosine gain with a period in beats and an absolute beat at its crest.
oscillate :: Beat -> Beat -> Flow -> Either FlowError Flow
oscillate period crest field
  | not (finite period && period > 0 && finite rate && finite crest) = Left (InvalidOscillation period crest)
  | otherwise = Right (modulate weight field)
  where
    rate = 2 * pi / period
    weight beat =
      let angle = 2 * pi * Signal.cycleAt Signal.cpu period crest beat
      in (cos angle, -rate * sin angle)

-- | Smooth time window with absolute beats for start, full, fade and end.
-- The quintic edges have zero first and second derivatives at their ends.
gate :: Beat -> Beat -> Beat -> Beat -> Flow -> Either FlowError Flow
gate start full fade end field
  | not (start < full && full <= fade && fade < end && all finite [start, full, fade, end]
      && finite (full - start) && finite (end - fade)) = Left (InvalidGate start full fade end)
  | otherwise = Right (modulate weight field)
  where
    weight beat
      | beat < full = edge start full beat
      | beat > fade = let (fall, slope) = edge fade end beat in (1 - fall, -slope)
      | otherwise = (1, 0)
    edge lo hi beat
      | beat <= lo = (0, 0)
      | beat >= hi = (1, 0)
      | otherwise =
          let q = (beat - lo) / (hi - lo)
              remaining = 1 - q
          in (q * q * q * (10 + q * (-15 + 6 * q)), 30 * q * q * remaining * remaining / (hi - lo))

-- | Drag an inertial Phenomena particle toward the local flow velocity.
-- The field receives elapsed time when used by 'Utsuroi.Phenomena.bakeMotion'.
flowDrag :: Double -> Flow -> Field
flowDrag rate field = Field $ \beat state ->
  let current = flowVelocity (sampleFlow field beat (position state))
  in accelerationAt (linearDrag rate current) beat state

data AdvectionError
  = InvalidAdvectionSteps !Int
  | InvalidAdvectionInterval !Beat !Beat
  | UnresolvableAdvectionStep !Int
  | NonFiniteAdvectionState !Int
  deriving (Eq, Show)

-- | Integrate dx/dt = flow(t, x) with fixed fourth-order Runge–Kutta steps,
-- then interpolate the recorded states on absolute beats. The seed is at
-- the first beat. A decreasing interval traces upstream. Outside the
-- history, the endpoint continues at its tangent velocity.
advect :: Int -> Beat -> Beat -> Flow -> V3 -> Either AdvectionError Motion
advect steps start end field seed
  | steps < 1 || steps == maxBound = Left (InvalidAdvectionSteps steps)
  | not (finite start && finite end && finite step) || start == end = Left (InvalidAdvectionInterval start end)
  | step == 0 = Left (UnresolvableAdvectionStep 0)
  | not (finiteV3 seed) = Left (NonFiniteAdvectionState 0)
  | otherwise = do
      states <- bake 0 initial []
      let history = listArray (0, steps) states
      history `seq` pure (Motion (lookupMotion history))
  where
    step = (end - start) / fromIntegral steps
    forward = end > start
    precedes a b = if forward then a < b else a > b
    grid i = if i == steps then end else start + fromIntegral i * step
    current beat point
      | finiteV3 point = flowVelocity (sampleFlow field beat point)
      | otherwise = let invalid = 0 / 0 in V3 invalid invalid invalid
    initial = Kinematics seed (current start seed)

    bake i state remaining
      | not (finiteV3 (position state) && finiteV3 (velocity state)) = Left (NonFiniteAdvectionState i)
      | i == steps = Right (reverse (state : remaining))
      | not (precedes from to) = Left (UnresolvableAdvectionStep i)
      | otherwise = bake (i + 1) (rk4 current from to state) (state : remaining)
      where
        from = grid i
        to = grid (i + 1)

    lookupMotion :: Array Int Kinematics -> Beat -> Kinematics
    lookupMotion history beat
      | not (finite beat) = initial
      | not (precedes start beat) = coast (beat - start) (history ! 0)
      | not (precedes beat end) = coast (beat - end) (history ! steps)
      | otherwise =
          let lower = locate 0 steps
              width = grid (lower + 1) - grid lower
              fraction = (beat - grid lower) / width
          in interpolate width fraction (history ! lower) (history ! (lower + 1))
      where
        locate lo hi
          | hi - lo <= 1 = lo
          | precedes beat (grid mid) = locate lo mid
          | otherwise = locate mid hi
          where mid = lo + (hi - lo) `div` 2

rk4 :: (Beat -> V3 -> V3) -> Beat -> Beat -> Kinematics -> Kinematics
rk4 current from to (Kinematics point k1) =
  let width = to - from
      half = width / 2
      middle = from + half
      k2 = current middle (point `add` scale half k1)
      k3 = current middle (point `add` scale half k2)
      k4 = current to (point `add` scale width k3)
      slope = k1 `add` scale 2 k2 `add` scale 2 k3 `add` k4
      next = point `add` scale (width / 6) slope
  in Kinematics next (current to next)

coast :: Beat -> Kinematics -> Kinematics
coast age (Kinematics point speed) = Kinematics (point `add` scale age speed) speed

-- Cubic Hermite through two RK4 states. The interpolated speed is the
-- derivative of the displayed position, including on decreasing grids.
interpolate :: Beat -> Double -> Kinematics -> Kinematics -> Kinematics
interpolate width u (Kinematics point v0) (Kinematics next v1) =
  let over = 1 - u
      delta = next `sub` point
      bend = u * u * (3 - 2 * u)
      displacement = scale bend delta `add` scale (width * u * over * over) v0
                    `sub` scale (width * u * u * over) v1
      speed = scale (6 * u * over / width) delta `add` scale (over * (1 - 3 * u)) v0
              `add` scale (u * (3 * u - 2)) v1
  in Kinematics (point `add` displacement) speed

normalized :: V3 -> Maybe V3
normalized vector@(V3 x y z)
  | not (finiteV3 vector) || magnitude == 0 = Nothing
  | otherwise = Just (scale (recip (sqrt (dot scaled scaled))) scaled)
  where
    magnitude = max (abs x) (max (abs y) (abs z))
    scaled = V3 (x / magnitude) (y / magnitude) (z / magnitude)

finite :: Double -> Bool
finite value = not (isNaN value || isInfinite value)

finiteV3 :: V3 -> Bool
finiteV3 (V3 x y z) = finite x && finite y && finite z

zero, ex, ey, ez :: V3
zero = V3 0 0 0
ex = V3 1 0 0
ey = V3 0 1 0
ez = V3 0 0 1
