module Main (main) where

import Control.Monad (forM_, unless)
import System.Exit (die)
import Utsuroi (Beat, V3 (..), add, cross, dot, norm, scale, sub)
import Utsuroi.Flow
import Utsuroi.Phenomena (Field (..), Kinematics (..), Motion (..), ballistic)

main :: IO ()
main = do
  exactCurl
  compactFields
  timeControls
  particlePaths
  putStrLn "Flow tests passed."

exactCurl :: IO ()
exactCurl = do
  let field = curl (\t x y z -> (t * y * z, x * x * z, (1 + t) * x * y))
      sample = sampleFlow field 2 (V3 4 3 5)
  assert "curl components in right-handed order" (flowVelocity sample == V3 (-4) (-3) 30)
  assert "analytic Jacobian columns" (flowJacobian sample == Jacobian (V3 (-5) 0 10) (V3 0 (-1) 0) (V3 0 0 6))
  assert "partial derivative in time" (flowTimeDerivative sample == V3 4 0 (-5))
  assert "curl has zero divergence" (divergence sample == 0)
  assert "vorticity uses the velocity Jacobian" (vorticity sample == V3 0 (-10) 0)
  assert "material acceleration includes convection" (materialAcceleration sample == V3 24 3 135)
  let pureGauge = curl $ \t x y z ->
        (y * z * sinJet t + 2 * x * y, x * z * sinJet t + x * x, x * y * sinJet t)
      curved = curl $ \t x y z ->
        (sinJet (x + t * y) * z, cosJet (z * x - t) / (3 + y * y), expJet (0.21 * t * x - 0.36 * z) * y)
  forM_ [(-0.71, V3 0.4 (-0.7) 0.3), (0, zero), (1.16, V3 (-0.8) 0.93 0.62)] $ \(beat, point) -> do
    let gauge = sampleFlow pureGauge beat point
    assert "curl of an analytic gradient is zero" (norm (flowVelocity gauge) < 1e-12 && abs (divergence gauge) < 1e-12)
    verifyDerivatives curved beat point
  let a = uniformFlow (V3 1e20 0 0)
      b = uniformFlow (V3 (-1e20) 0 0)
      c = uniformFlow ex
  assert "overlay fixes summation order across parenthesization"
    (sampleFlow ((a <> b) <> c) 2 zero == sampleFlow (a <> (b <> c)) 2 zero)

compactFields :: IO ()
compactFields = do
  let centre = V3 1 (-2) 3
      zAxis = V3 0 0 1e200
  eddy <- right (vortex centre zAxis 2 3.4)
  jet <- right (localWind centre 2 (V3 0.4 1.7 (-0.2)))
  clipped <- right (compactSupport centre 2 (\_ x _ _ -> (0, 0, x)))
  assert "vortex is still on the axis" (flowVelocity (sampleFlow eddy 0 centre) == zero)
  let nearAxis = centre `add` V3 0.5 0 0
      expected = V3 0 (3.4 * 0.5 * (1 - 0.25 / 4) ^ (3 :: Int)) 0
  assert "local swirl matches the signed radial formula" (near 1e-12 (flowVelocity (sampleFlow eddy 2 nearAxis)) expected)
  assert "vorticity at core is twice its angular speed" (near 1e-12 (vorticity (sampleFlow eddy 0 centre)) (V3 0 0 6.8))
  assert "local push specifies centre velocity" (near 1e-12 (flowVelocity (sampleFlow jet 0 centre)) (V3 0.4 1.7 (-0.2)))
  forM_ [eddy, jet, curl clipped] $ \field -> do
    forM_ [2, 2.001, 6] $ \distance -> do
      let point = centre `add` scale distance ex
      assert "a compact flow and its derivatives vanish at and outside the boundary"
        (sampleFlow field 0 point == sampleFlow mempty 0 zero)
    verifyDerivatives field 0 (centre `add` V3 0.34 0.47 (-0.21))
    verifyDerivatives field 0 (centre `add` scale 1.999 ex)
  assert "zero axis is diagnosed" (isLeft (InvalidAxis zero) (vortex centre zero 2 2))
  assert "nonfinite radius is diagnosed" $ case vortex centre ez (1 / 0) 2 of
    Left (InvalidRadius r) -> isInfinite r
    _ -> False
  assert "nonpositive radius is diagnosed" (isLeft (InvalidRadius 0) (localWind centre 0 ex))
  assert "nonfinite centre is diagnosed" $ case compactSupport (V3 (0 / 0) 0 0) 1 (\_ _ _ _ -> (0, 0, 0)) of
    Left (InvalidCentre (V3 x _ _)) -> isNaN x
    _ -> False

timeControls :: IO ()
timeControls = do
  let wind = uniformFlow (V3 0.5 0.9 0.7)
  oscillating <- right (oscillate 2.5 (-1.25) wind)
  forM_ [-1.25, -0.6, 0, 0.91, 2.1] $ \beat -> do
    let first = sampleFlow oscillating beat zero
        next = sampleFlow oscillating (beat + 2.5) zero
    assert "oscillating velocity and rate repeat" (near 1e-12 (flowVelocity first) (flowVelocity next)
      && near 1e-12 (flowTimeDerivative first) (flowTimeDerivative next))
    verifyDerivatives oscillating beat zero
  envelope <- right (gate (-2) (-1) 0 2 wind)
  forM_ [-3, -2, 2, 3] $ \beat ->
    assert "time gate is zero with zero slope on the closed side of each join"
      (sampleFlow envelope beat zero == sampleFlow mempty beat zero)
  assert "time gate reaches half gain at the middle of its release"
    (flowVelocity (sampleFlow envelope 1 zero) == V3 0.25 0.45 0.35)
  forM_ [-2, -1.7, -1, 0, 1.13, 2] $ \beat -> verifyDerivatives envelope beat zero
  eddy <- right (vortex zero ez 2.1 2.4)
  let traverseEddy = ballistic (V3 (-0.05) 0.11 0) (Kinematics (V3 0.32 (-0.12) 0) (V3 0.18 0.31 0.04))
      moving = moveFlow traverseEddy (eddy <> oscillating)
  forM_ [0, 0.52, 1.23] $ \beat -> verifyDerivatives moving beat (V3 0.8 0.48 0.19)
  assert "flow drag relaxes the particle velocity toward the current"
    (near 1e-12 (accelerationAt (flowDrag 2 wind) 7 (Kinematics zero (V3 0.6 0.4 0.7))) (V3 (-0.2) 1 0))
  assert "invalid period has a typed diagnostic" (isLeft (InvalidOscillation 0 7) (oscillate 0 7 wind))
  assert "overlapping time shoulders are diagnosed" (isLeft (InvalidGate 0 2 1 3) (gate 0 2 1 3 wind))

particlePaths :: IO ()
particlePaths = do
  let wind = uniformFlow (V3 0.75 0.5 (-0.25))
      supplied = V3 7 2 (-4)
      stationaryAtStart = Kinematics supplied (V3 0.75 0.5 (-0.25))
  current <- right (advect 16 3 5 wind supplied)
  upstream <- right (advect 16 5 3 wind (V3 8.5 3 (-4.5)))
  assert "constant wind follows the analytic path at absolute beats" (atMotion current 3 == stationaryAtStart
    && position (atMotion current 4.75) == V3 8.3125 2.875 (-4.4375))
  assert "backwards advection shares the same states on a steady path"
    (map (atMotion current) [2, 3, 4.75, 5, 6] == map (atMotion upstream) [2, 3, 4.75, 5, 6])
  let changing = curl $ \t _ y _ -> (0, 0, t * t * y)
  timed <- right (advect 10 4 5 changing zero)
  assert "RK4 samples absolute time at its internal stages"
    (near 1e-12 (position (atMotion timed 5)) (V3 ((125 - 64) / 3) 0 0)
      && velocity (atMotion timed 5) == V3 25 0 0)
  let spin = 1.9
      rotating = curl $ \_ x y _ -> (0, 0, constant (-spin / 2) * (x * x + y * y))
      periodPoint beat = V3 (cos (spin * beat)) (sin (spin * beat)) 0
      endpointError motion = norm (position (atMotion motion 2) `sub` periodPoint 2)
  coarse <- right (advect 12 0 2 rotating ex)
  fine <- right (advect 24 0 2 rotating ex)
  assert "RK4 convergence on a circular orbit" (13 * endpointError fine < endpointError coarse)
  assert "a sample's velocity differentiates its interpolated position"
    (near 2e-8 (velocity (atMotion fine 0.65)) (differentiate (position . atMotion fine) 0.65))
  assert "baked path is independent of seek order"
    (map (atMotion fine) [0, 0.87, 0.25, 2] == reverse (map (atMotion fine) [2, 0.25, 0.87, 0]))
  checkVolume
  assert "invalid grid resolution is diagnosed" (isLeft (InvalidAdvectionSteps 0) (advect 0 2 3 wind zero))
  assert "empty interval is diagnosed" (isLeft (InvalidAdvectionInterval 3 3) (advect 10 3 3 wind zero))
  assert "unresolvable large absolute beat is diagnosed"
    (isLeft (UnresolvableAdvectionStep 0) (advect 12 1e16 (1e16 + 4) wind zero))
  assert "nonfinite initial point is diagnosed"
    (isLeft (NonFiniteAdvectionState 0) (advect 10 0 1 wind (V3 (0 / 0) 0 0)))

checkVolume :: IO ()
checkVolume = do
  swirl <- right (vortex (V3 0.12 0.01 (-0.3)) (V3 0.2 0.4 1) 2.3 2.2)
  push <- right (localWind (V3 0 0.1 0) 2 (V3 0.5 0.2 0.21))
  let field = swirl <> push
      origin = V3 0.31 0.4 0.21
      epsilon = 1e-4
      difference axis = do
        l <- right (advect 120 0 1.1 field (origin `sub` scale epsilon axis))
        r <- right (advect 120 0 1.1 field (origin `add` scale epsilon axis))
        pure (scale (0.5 / epsilon) (position (atMotion r 1.1) `sub` position (atMotion l 1.1)))
  dx <- difference ex
  dy <- difference ey
  dz <- difference ez
  assert "the advection map preserves a small material volume within numerical error"
    (abs (dot dx (cross dy dz) - 1) < 2e-7)

verifyDerivatives :: Flow -> Beat -> V3 -> IO ()
verifyDerivatives field beat point = do
  let sample = sampleFlow field beat point
      reference axis = differentiate (\h -> flowVelocity (sampleFlow field beat (point `add` scale h axis))) 0
      within axis = near 4e-8 (applyJacobian (flowJacobian sample) axis) (reference axis)
      atTime t = flowVelocity (sampleFlow field t point)
  assert "analytical spatial derivatives agree with central differences" (all within [ex, ey, ez])
  assert "analytical temporal derivative agrees with central differences" (near 4e-8 (flowTimeDerivative sample) (differentiate atTime beat))
  assert "composed field has zero divergence" (abs (divergence sample) < 1e-12)

differentiate :: (Double -> V3) -> Double -> V3
differentiate f x = scale (0.5 / epsilon) (f (x + epsilon) `sub` f (x - epsilon))
  where epsilon = 1e-5

near :: Double -> V3 -> V3 -> Bool
near epsilon a b = norm (a `sub` b) < epsilon

zero, ex, ey, ez :: V3
zero = V3 0 0 0
ex = V3 1 0 0
ey = V3 0 1 0
ez = V3 0 0 1

assert :: String -> Bool -> IO ()
assert label condition = unless condition (die label)

right :: Show error => Either error a -> IO a
right = either (die . show) pure

isLeft :: Eq error => error -> Either error a -> Bool
isLeft expected = either (== expected) (const False)
