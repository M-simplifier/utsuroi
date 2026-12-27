-- | Animated curves and surfaces in the same right-handed, Y-up world as
-- "Utsuroi". Positions are metres and time is in beats. Ordinary Haskell
-- formulae supply both positions and their first derivatives.
module Utsuroi.Geometry
  ( Jet
  , constant
  , jetValue
  , liftJet
  , Point (..)
  , constantPoint
  , Curve
  , Surface
  , Warp
  , warpCurve
  , warpSurface
  , reparameterizeCurve
  , reparameterizeSurface
  , CurveSample (..)
  , SurfaceSample (..)
  , sampleCurve
  , sampleSurface
  , surfaceNormal
  , curveMotion
  , surfaceMotion
  , GeometryError (..)
  , ArcTable
  , buildArcTable
  , arcLength
  , parameterAtDistance
  , Seam (..)
  , SweepFrame (..)
  , framesAlong
  , ribbonSection
  ) where

import Data.Array (Array, (!), listArray)
import Utsuroi (Beat, V3 (..), add, cross, dot, scale, sub)
import Utsuroi.Phenomena (Kinematics (..), Motion (..))

-- | A scalar and its partials in the two spatial parameters and in time.
-- The evaluator seeds the three derivatives independently. The numeric
-- instances use the sum, product, quotient and chain rules.
data Jet = Jet !Double !Double !Double !Double

constant :: Double -> Jet
constant value = Jet value 0 0 0

-- | Inspect the value, for example to select a piecewise formula. AD follows
-- the selected branch. Use a differentiable join wherever its derivative
-- will be consumed.
jetValue :: Jet -> Double
jetValue (Jet value _ _ _) = value

-- | Lift a scalar function and its first derivative to every active axis.
liftJet :: (Double -> Double) -> (Double -> Double) -> Jet -> Jet
liftJet f slope (Jet value u v t) = Jet (f value) (apply u) (apply v) (apply t)
  where
    apply = scalePartial (slope value)

-- Inactive directions stay zero even at a singular derivative.
scalePartial :: Double -> Double -> Double
scalePartial factor derivative
  | derivative == 0 = 0
  | otherwise = factor * derivative

instance Num Jet where
  Jet a au av at + Jet b bu bv bt = Jet (a + b) (au + bu) (av + bv) (at + bt)
  Jet a au av at - Jet b bu bv bt = Jet (a - b) (au - bu) (av - bv) (at - bt)
  Jet a au av at * Jet b bu bv bt = Jet (a * b) (slope au bu) (slope av bv) (slope at bt)
    where slope da db = scalePartial b da + scalePartial a db
  negate (Jet value u v t) = Jet (negate value) (negate u) (negate v) (negate t)
  abs = liftJet abs (\x -> if x == 0 then 0 / 0 else signum x)
  signum = liftJet signum (\x -> if x == 0 then 0 / 0 else 0)
  fromInteger = constant . fromInteger

instance Fractional Jet where
  Jet a au av at / Jet b bu bv bt = Jet value (slope au bu) (slope av bv) (slope at bt)
    where
      value = a / b
      slope da db
        | da == 0 && db == 0 = 0
        | otherwise = (da - scalePartial value db) / b
  recip = liftJet recip (\x -> (-1 / x) / x)
  fromRational = constant . fromRational

instance Floating Jet where
  pi = constant pi
  exp = liftJet exp exp
  log = liftJet log recip
  sqrt = liftJet sqrt (\x -> 0.5 / sqrt x)
  Jet a au av at ** Jet b bu bv bt = Jet value (slope au bu) (slope av bv) (slope at bt)
    where
      value = a ** b
      baseSlope = if b == 0 then 0 else b * a ** (b - 1)
      exponentSlope = value * log a
      slope da db = scalePartial baseSlope da + scalePartial exponentSlope db
  sin = liftJet sin cos
  cos = liftJet cos (negate . sin)
  tan = liftJet tan (\x -> let y = tan x in 1 + y * y)
  asin = liftJet asin (\x -> recip (sqrt ((1 - x) * (1 + x))))
  acos = liftJet acos (\x -> -1 / sqrt ((1 - x) * (1 + x)))
  atan = liftJet atan (\x -> recip (1 + x * x))
  sinh = liftJet sinh cosh
  cosh = liftJet cosh sinh
  tanh = liftJet tanh (\x -> let e = exp (-2 * abs x) in 4 * e / ((1 + e) * (1 + e)))
  asinh = liftJet asinh (\x -> recip (length3 (V3 1 x 0)))
  acosh = liftJet acosh (\x -> (1 / sqrt (x - 1)) / sqrt (x + 1))
  atanh = liftJet atanh (\x -> recip ((1 - x) * (1 + x)))

-- | Three scalar formulae in X, Y and Z order.
data Point = Point !Jet !Jet !Jet

constantPoint :: V3 -> Point
constantPoint (V3 x y z) = Point (constant x) (constant y) (constant z)

-- | A parameter followed by a beat. The parameter domain is chosen by the
-- author. Geometry samplers preserve it, including domains outside [0,1].
type Curve = Jet -> Jet -> Point

-- | Two parameters followed by a beat.
type Surface = Jet -> Jet -> Jet -> Point

-- | A beat-dependent spatial map. Warps can be composed with ordinary
-- function composition at a fixed beat.
type Warp = Jet -> Point -> Point

warpCurve :: Warp -> Curve -> Curve
warpCurve warp curve u beat = warp beat (curve u beat)

warpSurface :: Warp -> Surface -> Surface
warpSurface warp surface u v beat = warp beat (surface u v beat)

-- | Map the new parameter and beat to the original parameter and beat.
reparameterizeCurve :: (Jet -> Jet -> (Jet, Jet)) -> Curve -> Curve
reparameterizeCurve coordinates curve u beat =
  let (u', beat') = coordinates u beat in curve u' beat'

-- | Map the new parameters and beat to the original parameters and beat.
reparameterizeSurface :: (Jet -> Jet -> Jet -> (Jet, Jet, Jet)) -> Surface -> Surface
reparameterizeSurface coordinates surface u v beat =
  let (u', v', beat') = coordinates u v beat in surface u' v' beat'

data CurveSample = CurveSample
  { curvePosition :: !V3
  , curveDerivative :: !V3 -- ^ Metres per unit of parameter.
  , curveVelocity :: !V3 -- ^ Metres per beat at fixed parameter.
  } deriving (Eq, Show)

data SurfaceSample = SurfaceSample
  { surfacePosition :: !V3
  , surfaceDerivativeU :: !V3
  , surfaceDerivativeV :: !V3
  , surfaceVelocity :: !V3 -- ^ Metres per beat at fixed parameters.
  } deriving (Eq, Show)

sampleCurve :: Curve -> Double -> Beat -> CurveSample
sampleCurve curve u beat = case curve (Jet u 1 0 0) (Jet beat 0 0 1) of
  Point (Jet x xu _ xt) (Jet y yu _ yt) (Jet z zu _ zt) ->
    CurveSample (V3 x y z) (V3 xu yu zu) (V3 xt yt zt)

sampleSurface :: Surface -> Double -> Double -> Beat -> SurfaceSample
sampleSurface surface u v beat = case surface (Jet u 1 0 0) (Jet v 0 1 0) (Jet beat 0 0 1) of
  Point (Jet x xu xv xt) (Jet y yu yv yt) (Jet z zu zv zt) ->
    SurfaceSample (V3 x y z) (V3 xu yu zu) (V3 xv yv zv) (V3 xt yt zt)

-- | A unit normal in increasing-U cross increasing-V order. Return
-- 'Nothing' for a nonfinite position, singular partials, or an angle within
-- 1e-12 radians of collinearity.
surfaceNormal :: SurfaceSample -> Maybe V3
surfaceNormal sample
  | not (finiteV3 (surfacePosition sample)) = Nothing
  | otherwise = do
      u <- unit (surfaceDerivativeU sample)
      v <- unit (surfaceDerivativeV sample)
      let n = cross u v
      if length3 n <= 1e-12 then Nothing else unit n

-- | Follow an animated curve at a beat-dependent parameter. The resulting
-- velocity includes both motion of the curve and travel along it.
curveMotion :: Curve -> (Jet -> Jet) -> Motion
curveMotion curve path = Motion (\beat -> motionSample beat (\time -> curve (path time) time))

surfaceMotion :: Surface -> (Jet -> (Jet, Jet)) -> Motion
surfaceMotion surface path = Motion $ \beat -> motionSample beat $ \time ->
  let (u, v) = path time in surface u v time

motionSample :: Beat -> (Jet -> Point) -> Kinematics
motionSample beat formula = case formula (Jet beat 0 0 1) of
  Point (Jet x _ _ xt) (Jet y _ _ yt) (Jet z _ _ zt) -> Kinematics (V3 x y z) (V3 xt yt zt)

data GeometryError
  = InvalidSubdivisionCount !Int
  | InvalidParameterInterval !Double !Double
  | InvalidSnapshotBeat !Beat
  | UnresolvableInterval !Int -- ^ The midpoint rounds to an endpoint.
  | NonFiniteCurve !Double -- ^ Parameter of an unusable sample.
  | NonFiniteArcLength
  | ZeroArcLength
  | InvalidInitialNormal
  | ZeroTangent !Double -- ^ Parameter of a stationary sweep sample.
  | AmbiguousTransport !Int -- ^ Increase the sweep resolution or split at a cusp.
  | OpenPositionSeam
  | OpenTangentSeam
  deriving (Eq, Show)

data ArcEntry = ArcEntry !Double !Double !Double -- Parameter, metres, metres per parameter.

-- | A fixed-time arc-length approximation. It keeps the source formula
-- and beat so a sweep uses the same geometry as its distance lookup.
data ArcTable = ArcTable !Int !(Array Int ArcEntry) Curve !Beat

-- | Integrate the speed over uniform parameter cells with one Simpson
-- panel per cell. Uses O(n) space and 2n+1 curve evaluations for n in
-- [1,65536]. An author can increase n for curves with finer features.
buildArcTable :: Int -> (Double, Double) -> Curve -> Beat -> Either GeometryError ArcTable
buildArcTable count (start, end) curve beat
  | not (validCount count) = Left (InvalidSubdivisionCount count)
  | not (finite start && finite end && finite spanU && spanU > 0) = Left (InvalidParameterInterval start end)
  | not (finite beat) = Left (InvalidSnapshotBeat beat)
  | otherwise = do
      initialSpeed <- speedAt start
      go 1 (ArcEntry start 0 initialSpeed) []
  where
    spanU = end - start
    speedAt parameter =
      let sample = sampleCurve curve parameter beat
          speed = length3 (curveDerivative sample)
      in if finiteV3 (curvePosition sample) && finite speed
           then Right speed
           else Left (NonFiniteCurve parameter)

    go !i previous@(ArcEntry left distance leftSpeed) entries
      | i > count =
          if distance > 0
            then Right (ArcTable count (listArray (0, count) (reverse (previous : entries))) curve beat)
            else Left ZeroArcLength
      | midpoint <= left || midpoint >= right = Left (UnresolvableInterval (i - 1))
      | otherwise = do
          middleSpeed <- speedAt midpoint
          rightSpeed <- speedAt right
          let nextDistance = distance + (right - left) * (leftSpeed / 6 + (2 / 3) * middleSpeed + rightSpeed / 6)
          if finite nextDistance
            then go (i + 1) (ArcEntry right nextDistance rightSpeed) (previous : entries)
            else Left NonFiniteArcLength
      where
        right = if i == count then end else start + spanU * (fromIntegral i / fromIntegral count)
        midpoint = left + (right - left) / 2

arcLength :: ArcTable -> Double
arcLength (ArcTable count entries _ _) = case entries ! count of
  ArcEntry _ distance _ -> distance

-- | Clamp finite distances to [0, 'arcLength']. Binary search and local
-- monotone cubic inversion take O(log n) time without evaluating the curve.
-- A distance exactly equal to an interior flat span selects its first parameter.
parameterAtDistance :: ArcTable -> Double -> Maybe Double
parameterAtDistance table distance
  | finite distance = Just (parameterAtFiniteDistance table distance)
  | otherwise = Nothing

parameterAtFiniteDistance :: ArcTable -> Double -> Double
parameterAtFiniteDistance table@(ArcTable count entries _ _) distance
  | distance <= 0 = parameter (entries ! 0)
  | distance >= arcLength table = parameter (entries ! count)
  | otherwise = invertCell (entries ! (rightIndex - 1)) (entries ! rightIndex) distance
  where
    parameter (ArcEntry u _ _) = u
    rightIndex = firstAtOrAbove 0 count
    firstAtOrAbove !low !high
      | high - low == 1 = high
      | entryDistance < distance = firstAtOrAbove middle high
      | otherwise = firstAtOrAbove low middle
      where
        middle = low + (high - low) `div` 2
        ArcEntry _ entryDistance _ = entries ! middle

invertCell :: ArcEntry -> ArcEntry -> Double -> Double
invertCell (ArcEntry u0 s0 speed0) (ArcEntry u1 s1 speed1) distance
  | distance == s1 = u1
  | slope0 == 1 && slope1 == 1 = u0 + width * fraction
  | otherwise = u0 + width * bisect 36 0 1
  where
    width = u1 - u0
    fraction = (distance - s0) / (s1 - s0)
    average = (s1 - s0) / width
    -- These nonnegative slopes and the limiter make the derivative's
    -- Bernstein coefficients (a, 3-a-b, b) nonnegative.
    slope0 = if average > 0 && finite average then min 3 (speed0 / average) else 1
    slope1 = if average > 0 && finite average then min 3 (speed1 / average) else 1
    limit = min 1 (3 / (slope0 + slope1))
    a = slope0 * limit
    b = slope1 * limit
    cubic q = let r = 1 - q in (3 - 2 * q) * q * q + a * q * r * r - b * q * q * r
    bisect :: Int -> Double -> Double -> Double
    bisect !remaining !low !high
      | remaining == 0 = middle
      | cubic middle < fraction = bisect (remaining - 1) middle high
      | otherwise = bisect (remaining - 1) low middle
      where middle = (low + high) / 2

data Seam = Open | Closed deriving (Eq, Show)

data SweepFrame = SweepFrame
  { sweepParameter :: !Double
  , sweepDistance :: !Double -- ^ Approximate metres along the curve.
  , sweepPosition :: !V3
  , sweepTangent :: !V3
  , sweepNormal :: !V3
  , sweepBinormal :: !V3 -- ^ Tangent cross normal.
  } deriving (Eq, Show)

-- | Generate count+1 approximately equally spaced frames. 'Nothing'
-- selects the world axis least aligned with the initial tangent. An explicit
-- normal is projected into the plane perpendicular to the initial tangent.
--
-- At each step the shortest rotation between tangents transports the normal.
-- A closed loop distributes any residual twist by distance and repeats its
-- initial position and axes at the endpoint. This is periodic in the path
-- parameter. Choose a consistent seed to maintain orientation across beats.
--
-- Uses O(count) space and O(count * log n) work plus count+1 curve evaluations
-- for a table with n cells. Counts from 1 through 65536 are accepted.
framesAlong :: Seam -> Int -> Maybe V3 -> ArcTable -> Either GeometryError [SweepFrame]
framesAlong seam count seed table@(ArcTable _ _ curve beat)
  | not (validCount count) = Left (InvalidSubdivisionCount count)
  | otherwise = do
      first <- frameAt 0
      endpoint <- frameAt total >>= matchSeam seam first
      normal <- initialNormal seed (sweepTangent first)
      let start = setNormal normal first
      (end, beforeEnd) <- go 1 start [] endpoint
      pure $ case seam of
        Open -> reverse (end : beforeEnd)
        Closed ->
          let tangent = sweepTangent start
              from = sweepNormal end
              to = sweepNormal start
              correction = atan2 (dot tangent (cross from to)) (dot from to)
              spread frame = twistFrame (correction * (sweepDistance frame / total)) frame
          in map spread (reverse beforeEnd) ++ [setNormal to end]
  where
    total = arcLength table

    frameAt distance = do
      let parameter = parameterAtFiniteDistance table distance
          sample = sampleCurve curve parameter beat
          positionAt = curvePosition sample
          derivative = curveDerivative sample
      if finiteV3 positionAt && finiteV3 derivative
        then case unit derivative of
          Just tangent -> Right (SweepFrame parameter distance positionAt tangent zero zero)
          Nothing -> Left (ZeroTangent parameter)
        else Left (NonFiniteCurve parameter)

    go !i previous before endpoint = do
      next <- if i == count then Right endpoint else frameAt (total * (fromIntegral i / fromIntegral count))
      transported <- transport i previous next
      let withNormal = setNormal transported next
      if i == count
        then Right (withNormal, previous : before)
        else go (i + 1) withNormal (previous : before) endpoint

matchSeam :: Seam -> SweepFrame -> SweepFrame -> Either GeometryError SweepFrame
matchSeam Open _ end = Right end
matchSeam Closed start end
  | not (length3 (sub (sweepPosition start) (sweepPosition end)) <= 1e-8 * sweepDistance end) = Left OpenPositionSeam
  | length3 (sub (sweepTangent start) (sweepTangent end)) > 1e-7 = Left OpenTangentSeam
  | otherwise = Right end {sweepPosition = sweepPosition start, sweepTangent = sweepTangent start}

initialNormal :: Maybe V3 -> V3 -> Either GeometryError V3
initialNormal seed tangent@(V3 x y z) =
  case seed of
    Nothing -> project autoAxis
    Just axis -> project axis
  where
    autoAxis
      | abs x <= abs y && abs x <= abs z = V3 1 0 0
      | abs y <= abs z = V3 0 1 0
      | otherwise = V3 0 0 1
    project axis = case unit axis of
      Just direction | length3 (cross tangent direction) > 1e-8 ->
        maybe (Left InvalidInitialNormal) Right (unit (perpendicular tangent direction))
      _ -> Left InvalidInitialNormal

transport :: Int -> SweepFrame -> SweepFrame -> Either GeometryError V3
transport index previous next
  | cosine <= -1 + 1e-8 = Left (AmbiguousTransport index)
  | otherwise = maybe (Left (AmbiguousTransport index)) Right (unit (perpendicular to rotated))
  where
    from = sweepTangent previous
    to = sweepTangent next
    old = sweepNormal previous
    axis = cross from to
    cosine = dot from to
    turn = cross axis old
    -- Rodrigues' formula without computing the angle or dividing by sin(theta).
    rotated = add old (add turn (scale (1 / (1 + cosine)) (cross axis turn)))

setNormal :: V3 -> SweepFrame -> SweepFrame
setNormal normal frame = frame {sweepNormal = normal, sweepBinormal = cross (sweepTangent frame) normal}

twistFrame :: Double -> SweepFrame -> SweepFrame
twistFrame angle frame = setNormal (ribbonDirection angle frame) frame

ribbonDirection :: Double -> SweepFrame -> V3
ribbonDirection angle frame = add (scale (cos angle) (sweepNormal frame)) (scale (sin angle) (sweepBinormal frame))

-- | Evaluate the two edges of a ribbon cross-section, in increasing width
-- order. Supply a nonnegative half-width in metres and a twist in radians
-- around the tangent. Closed ribbons need matching widths and twists at the
-- seam. A pi difference swaps the edges of a half-twist ribbon.
ribbonSection :: Double -> Double -> SweepFrame -> (V3, V3)
ribbonSection halfWidth twist frame = (sub center offset, add center offset)
  where
    center = sweepPosition frame
    offset = scale halfWidth (ribbonDirection twist frame)

validCount :: Int -> Bool
validCount count = 1 <= count && count <= 65536

zero :: V3
zero = V3 0 0 0

finite :: Double -> Bool
finite value = not (isInfinite value || isNaN value)

finiteV3 :: V3 -> Bool
finiteV3 (V3 x y z) = finite x && finite y && finite z

largest :: V3 -> Double
largest (V3 x y z) = max (abs x) (max (abs y) (abs z))

-- Scale before squaring, including for subnormal vectors.
length3 :: V3 -> Double
length3 v@(V3 x y z)
  | not (finiteV3 v) = 0 / 0
  | size == 0 = 0
  | otherwise =
      let scaled = V3 (x / size) (y / size) (z / size)
      in size * sqrt (dot scaled scaled)
  where size = largest v

unit :: V3 -> Maybe V3
unit v@(V3 x y z)
  | not (finiteV3 v) || size == 0 = Nothing
  | otherwise =
      let scaled = V3 (x / size) (y / size) (z / size)
      in Just (scale (1 / sqrt (dot scaled scaled)) scaled)
  where size = largest v

perpendicular :: V3 -> V3 -> V3
perpendicular axis vector = sub vector (scale (dot vector axis) axis)
