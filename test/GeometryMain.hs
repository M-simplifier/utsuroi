module Main (main) where

import Control.Monad (forM_, unless)
import Utsuroi (V3 (..), add, cross, dot, norm, scale, sub)
import Utsuroi.Geometry
import qualified Utsuroi.Phenomena as P

main :: IO ()
main = do
  derivatives
  normalProperties
  arcProperties
  frameProperties
  helixTransport
  invalidGeometry
  putStrLn "Parametric derivatives, motion, surfaces, arc inversion and sweep frames passed."

assert :: String -> Bool -> IO ()
assert label ok = unless ok (fail label)

expect :: Show e => Either e a -> IO a
expect = either (fail . show) pure

reject :: GeometryError -> Either GeometryError a -> IO ()
reject expected actual = case actual of
  Left result -> assert ("geometry error: wanted " ++ show expected ++ ", got " ++ show result) (result == expected)
  Right _ -> fail ("expected geometry error " ++ show expected)

near :: Double -> Double -> Double -> Bool
near tolerance a b = abs (a - b) <= tolerance

nearV :: Double -> V3 -> V3 -> Bool
nearV tolerance a b = norm (sub a b) <= tolerance

central :: (Double -> V3) -> Double -> V3
central f x = scale (1 / (2 * h)) (sub (f (x + h)) (f (x - h)))
  where h = 1e-5

derivatives :: IO ()
derivatives = do
  let formula u beat = Point (sin (u * beat)) (u * u / (beat + 2)) (exp (u - beat))
      travel time = 0.2 + time * time / 13
      motion = curveMotion formula travel
  forM_ [(-1.2), -0.01, 0, 0.01, 0.35, 1.2] $ \u ->
    forM_ [(-0.6), 0, 0.13, 0.7, 1.4] $ \t -> do
      let sampled = sampleCurve formula u t
          du = V3 (t * cos (u * t)) (2 * u / (t + 2)) (exp (u - t))
          dt = V3 (u * cos (u * t)) (-u * u / ((t + 2) * (t + 2))) (-exp (u - t))
          local = sampleCurve formula (0.2 + t * t / 13) t
          total = add (curveVelocity local) (scale (2 * t / 13) (curveDerivative local))
      assert "curve parameter derivative" (nearV 1e-12 du (curveDerivative sampled))
      assert "curve time derivative" (nearV 1e-12 dt (curveVelocity sampled))
      assert "motion chain rule" (nearV 1e-12 total (P.velocity (P.atMotion motion t)))

  let base u v t = Point
        (log (2 + u * u) + atan (v / (t + 3)))
        (sqrt (2 + v * v) + tanh (u * t) + asinh (u - v))
        ((2 + u * u) ** (0.3 + v) * cos t + liftJet (\x -> x * x * x) (\x -> 3 * x * x) v)
      warp beat (Point x y z) = Point (cos beat * x - sin beat * z) (y + beat / 2) (sin beat * x + cos beat * z)
      surface = warpSurface warp (reparameterizeSurface (\u v t -> (u + t / 2, v + u * u, t - u * v)) base)
      at u v t = surfacePosition (sampleSurface surface u v t)
  forM_ [1 .. 130 :: Int] $ \i -> do
    let selector offset = fromIntegral ((i * offset) `rem` 137) / 137 - 0.5
        (u, v, t) = (selector 17, selector 37, selector 71)
        sampled = sampleSurface surface u v t
    assert "surface U finite difference" (nearV 1e-7 (central (\u' -> at u' v t) u) (surfaceDerivativeU sampled))
    assert "surface V finite difference" (nearV 1e-7 (central (\v' -> at u v' t) v) (surfaceDerivativeV sampled))
    assert "surface beat finite difference" (nearV 1e-7 (central (at u v) t) (surfaceVelocity sampled))

  let surfMotion = surfaceMotion surface (\t -> (0.25 * t, sin t / 5))
      fixture = P.mark (P.rootId "lamp") "bead" (P.Window 0 2) surfMotion
        (const (P.Look 0.05 (P.Color 1 0.4 0.3) 1 0.7))
      reTimed = reparameterizeCurve (\u t -> (u + t, t / 2)) formula
      reWarped = warpCurve warp reTimed
      reCurveAt u t = curvePosition (sampleCurve reWarped u t)
  forM_ [0, 0.25 .. 1.75] $ \t -> do
    let actual = P.samplePhenomenon fixture t
        expected = at (0.25 * t) (sin t / 5) t
        rate = central (\time -> at (0.25 * time) (sin time / 5) time) t
        checked = sampleCurve reWarped 0.75 t
    case actual of
      [light] -> do
        assert "surface mark position" (nearV 1e-12 expected (P.position (P.markMotion light)))
        assert "surface mark velocity" (nearV 1e-7 rate (P.velocity (P.markMotion light)))
      _ -> fail "expected one animated mark"
    assert "warped curve parameter derivative" (nearV 1e-7 (central (\u -> reCurveAt u t) 0.75) (curveDerivative checked))
    assert "warped curve beat derivative" (nearV 1e-7 (central (reCurveAt 0.75) t) (curveVelocity checked))

normalProperties :: IO ()
normalProperties = do
  let bowl u v t = Point u v (u * u + v * v + sin t)
  forM_ [-2, -0.25, 0, 0.3, 2] $ \u ->
    forM_ [-1.5, 0, 0.63, 2.25] $ \v -> do
      let (expected, actual) = (V3 (-2 * u) (-2 * v) 1, surfaceNormal (sampleSurface bowl u v 1.25))
      assert "oriented surface normal" (maybe False (nearV 1e-13 (scale (recip (norm expected)) expected)) actual)
  assert "degenerate surface partials" (surfaceNormal (sampleSurface (\u v _ -> Point (u + v) (2 * u + 2 * v) 0) 0 0 0) == Nothing)
  assert "nonfinite surface position" (surfaceNormal (sampleSurface (\u v _ -> Point u v (1 / 0)) 0 0 0) == Nothing)
  assert "large and tiny derivatives" (surfaceNormal (sampleSurface (\u v _ -> Point (1e300 * u) (1e-300 * v) 0) 0 0 0) == Just (V3 0 0 1))

arcProperties :: IO ()
arcProperties = do
  let variable u t = Point (u * u) t 0
  table <- expect (buildArcTable 8 (0, 3) variable 0)
  assert "quadratic distance" (near 1e-13 9 (arcLength table))
  forM_ [0 .. 99 :: Int] $ \i -> do
    let fraction = fromIntegral i / 99
        distance = 9 * fraction * fraction
    assert "constant distance progression" (maybe False (near 1e-10 (3 * fraction)) (parameterAtDistance table distance))
  assert "distance clamps at both ends" (parameterAtDistance table (-5) == Just 0 && parameterAtDistance table 100 == Just 3)
  assert "nonfinite distance" (parameterAtDistance table (1 / 0) == Nothing && parameterAtDistance table (0 / 0) == Nothing)
  circleTable <- expect (buildArcTable 16 (-pi, pi) circle 1.5)
  assert "circle perimeter" (near 1e-13 (4 * pi) (arcLength circleTable))
  assert "parameter interval starts below zero" (maybe False (near 1e-10 0) (parameterAtDistance circleTable (2 * pi)))
  let plateau u _ = Point (if jetValue u < 1 then (1 - u) ^ (2 :: Int) else if jetValue u > 2 then (u - 2) ^ (2 :: Int) else 0) 0 0
  plateauTable <- expect (buildArcTable 6 (0, 3) plateau 0)
  assert "interior stationary interval has first inverse" (parameterAtDistance plateauTable 1 == Just 1)

circle :: Curve
circle u _ = Point (2 * cos u) 0 (2 * sin u)

loop :: Curve
loop u beat = Point (r * cos u) y (r * sin u)
  where
    r = 3 + 0.38 * cos (3 * u + 0.26 * sin beat) + 0.13 * sin u
    y = 1.1 * sin (2 * u + 0.2 * cos beat) + 0.45 * cos (3 * u + 0.4 * sin beat) + 0.21 * sin (u + 0.73)

frameProperties :: IO ()
frameProperties = do
  forM_ [-1.2, 0, 0.7, 2.4] $ \beat -> do
    table <- expect (buildArcTable 512 (0, 2 * pi) loop beat)
    let seed = Just (V3 0 1 0)
    open <- expect (framesAlong Open 160 seed table)
    closed <- expect (framesAlong Closed 160 seed table)
    assert "frame count" (length open == 161 && length closed == 161)
    forM_ (zip closed (drop 1 closed)) $ \(left, right) -> do
      let gap = sweepDistance right - sweepDistance left
      assert "uniform arc increments" (near 1e-12 (arcLength table / 160) gap)
      assert "uniform chord lengths for a fine arc sampling" (near 0.002 gap (norm (sub (sweepPosition right) (sweepPosition left))))
    forM_ closed $ \frame -> do
      let (t, n, b) = axes frame
          (p, q) = ribbonSection 0.4 0.72 frame
      assert "unit frame axes" (all (near 1e-12 1 . norm) [t, n, b])
      assert "orthogonal frame axes" (all (near 1e-12 0) [dot t n, dot n b, dot b t])
      assert "right-handed frame" (nearV 1e-12 (cross t n) b)
      assert "ribbon width" (near 1e-12 0.8 (norm (sub q p)))
      assert "ribbon midpoint" (nearV 1e-12 (sweepPosition frame) (scale 0.5 (add p q)))
      assert "ribbon perpendicular to the centreline" (near 1e-12 0 (dot t (sub q p)))
    case (closed, reverse closed, reverse open) of
      (first:_, final:_, openEnd:_) -> do
        assert "closed seam is exact" (sweepPosition first == sweepPosition final && axes first == axes final)
        let correction = signedAngle (sweepTangent first) (sweepNormal openEnd) (sweepNormal first)
        assert "nontrivial seam example" (abs correction > 1e-3)
        forM_ (zip open closed) $ \(a, b) -> do
          let spread = correction * (sweepDistance b / arcLength table)
              actual = signedAngle (sweepTangent b) (sweepNormal a) (sweepNormal b)
          assert "seam rotation is distributed by arc length" (near 1e-10 spread actual)
      _ -> fail "expected open and closed endpoints"
  where
    axes f = (sweepTangent f, sweepNormal f, sweepBinormal f)
    signedAngle tangent from to = atan2 (dot tangent (cross from to)) (dot from to)

helixTransport :: IO ()
helixTransport = do
  let pitch = 0.75
      radius = 2
      rate = sqrt (radius * radius + pitch * pitch)
      coil u _ = Point (constant radius * cos u) (constant pitch * u) (constant radius * sin u)
      expected u = add (scale (cos angle) normal) (scale (sin angle) binormal)
        where
          angle = pitch * u / rate
          normal = V3 (-cos u) 0 (-sin u)
          binormal = scale (1 / rate) (V3 (-pitch * sin u) (-radius) (pitch * cos u))
  table <- expect (buildArcTable 128 (0, 4 * pi) coil 0)
  forM_ [512, 1024] $ \count -> do
    frames <- expect (framesAlong Open count (Just (V3 (-1) 0 0)) table)
    let errors = map (\f -> norm (sub (sweepNormal f) (expected (sweepParameter f)))) frames
        bound = 65 / (fromIntegral count * fromIntegral count)
    assert ("helix transport error at " ++ show count ++ " segments was " ++ show (maximum (0 : errors)))
      (all (< bound) errors)

invalidGeometry :: IO ()
invalidGeometry = do
  reject (InvalidSubdivisionCount 0) (buildArcTable 0 (0, 1) circle 0)
  reject (InvalidSubdivisionCount 65537) (buildArcTable 65537 (0, 1) circle 0)
  reject (InvalidParameterInterval 1 0) (buildArcTable 3 (1, 0) circle 0)
  reject (InvalidSnapshotBeat (1 / 0)) (buildArcTable 3 (0, 1) circle (1 / 0))
  reject (UnresolvableInterval 0) (buildArcTable 1 (1e16, 1e16 + 2) circle 0)
  reject (NonFiniteCurve 0) (buildArcTable 4 (0, 1) (\u _ -> Point (log u) 0 0) 0)
  reject ZeroArcLength (buildArcTable 4 (0, 1) (\_ t -> Point t 4 5) 0)
  line <- expect (buildArcTable 16 (0, 1) (\u _ -> Point u 0 0) 0)
  reject OpenPositionSeam (framesAlong Closed 16 Nothing line)
  reject InvalidInitialNormal (framesAlong Open 16 (Just (V3 1 0 0)) line)
  reject (InvalidSubdivisionCount 0) (framesAlong Open 0 Nothing line)
  stationaryStart <- expect (buildArcTable 16 (0, 1) (\u _ -> Point (u * u) 0 0) 0)
  reject (ZeroTangent 0) (framesAlong Open 16 Nothing stationaryStart)
  mismatched <- expect (buildArcTable 16 (0, 1) (\u _ -> Point (u * (1 - u)) (u * u * (1 - u)) 0) 0)
  reject OpenTangentSeam (framesAlong Closed 16 Nothing mismatched)
  roundTable <- expect (buildArcTable 16 (0, 2 * pi) circle 0)
  reject (AmbiguousTransport 1) (framesAlong Closed 2 Nothing roundTable)
