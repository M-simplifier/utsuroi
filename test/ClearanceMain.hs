module Main (main) where

import Control.Monad (forM_, unless)
import Data.List (find)
import System.Exit (exitFailure)
import Utsuroi
import Utsuroi.Clearance

main :: IO ()
main = do
  instantAndMargin
  movingRunner
  curvedTunnelling
  curvedClearance
  joinedSegments
  inverseTiming
  numericBoundaries
  denseReference
  invalidInput
  putStrLn "Clearance tests passed"

circle :: Score
circle = helix {strands = 1, beads = 1, spanRadius = 4, height = 0, core = 0.125, period = 8}

noSplits :: SweepOptions
noSplits = defaultSweepOptions {sweepMaxSplits = 0}

stationary :: Double -> V3 -> Beat -> Beat -> RunnerPath
stationary size point a b = RunnerPath size [Waypoint a point, Waypoint b point]

instantAndMargin :: IO ()
instantAndMargin = do
  let path = RunnerPath 0.125 [Waypoint 0 (V3 5 0 0)]
      checkAt margin = runSweep (defaultSweepOptions {sweepMargin = margin}) circle path
  clear <- checkAt 0.7
  blocked <- checkAt 0.8
  tangent <- checkAt 0.75
  assert "margin below exact gap passes" (clearanceVerdict clear == Clear)
  assert "margin above exact gap blocks" (clearanceVerdict blocked == Blocked)
  assert "boundary contact never passes" (clearanceVerdict tangent /= Clear)
  encloses "instantaneous exact gap" 0.75 clear
  assert "instant witness is at the supplied time" (witnessTime (clearanceWitness clear) == 0)
  assert "instant check needs no splits" (clearanceSplits clear == 0)
  verifyWitness circle path clear

movingRunner :: IO ()
movingRunner = do
  let start = -0.13
      collision = 0.031
      end = 0.09
      runnerVelocity = V3 70 3 (-1)
  bead <- expectBead circle (Key 0 0) collision
  let runnerPosition time = add (center bead) (scale (time - collision) runnerVelocity)
      path = RunnerPath 0.125 (map (\time -> Waypoint time (runnerPosition time)) [start, end])
  forM_ [start, end] $ \time -> do
    endpoint <- expectBead circle (Key 0 0) time
    assert "moving runner is clear at both endpoints"
      (norm (sub (runnerPosition time) (center endpoint)) > 0.25)
  result <- runSweep defaultSweepOptions circle path
  assert "moving runner hits between endpoints" (clearanceVerdict result == Blocked)
  assert "witness stays near the designed impact beat"
    (abs (witnessTime (clearanceWitness result) - collision) < 0.0001)
  encloses "designed impact in continuous linear runner motion" (-0.25) result
  verifyWitness circle path result

curvedTunnelling :: IO ()
curvedTunnelling = do
  let path = stationary 0.125 (V3 0 0 4) 0 8
  coarse <- runSweep noSplits circle path
  fine <- runSweep defaultSweepOptions circle path
  assert "one full turn between equal endpoints is initially unresolved"
    (clearanceVerdict coarse == Unresolved)
  assert "curve bends out of its chord and hits runner" (clearanceVerdict fine == Blocked)
  encloses "full-turn impact has a known minimum" (-0.25) fine
  assert "splitting tightens lower and upper bounds"
    (clearanceLowerBound fine >= clearanceLowerBound coarse && clearanceUpperBound fine < clearanceUpperBound coarse)
  verifyWitness circle path fine

curvedClearance :: IO ()
curvedClearance = do
  let path = stationary 0.125 (V3 0 0 0) 0 4
  coarse <- runSweep noSplits circle path
  fine <- runSweep defaultSweepOptions circle path
  assert "chord through runner does not report an observed impact" (clearanceVerdict coarse == Unresolved)
  assert "semicircle stays clear across the whole interval" (clearanceVerdict fine == Clear)
  encloses "arc keeps a constant radius" 3.75 fine
  assert "resolves the minimum within the configured tolerance"
    (boundWidth fine <= sweepTolerance defaultSweepOptions)

joinedSegments :: IO ()
joinedSegments = do
  bead <- expectBead circle (Key 0 0) 1
  let high = V3 0 9 0
      path = RunnerPath 0.125 [Waypoint (-1) high, Waypoint 0 high, Waypoint 1 (center bead), Waypoint 2 high]
  result <- runSweep noSplits circle path
  assert "all segments are seeded even when splits are disabled"
    (clearanceVerdict result == Blocked && witnessTime (clearanceWitness result) == 1)
  assert "zero split budget respected" (clearanceSplits result == 0)
  verifyWitness circle path result

inverseTiming :: IO ()
inverseTiming = do
  let score = torus {strands = 1, beads = 1}
      phaseOptions = [Timing 0 [], Timing (period score / 2) []]
  bead <- expectBead score (Key 0 0) 0
  let path = stationary 0.1 (center bead) 0 0.02
      verdict report = clearanceVerdict (timingClearance report)
  reports <- expectRight "phase search" (searchTiming defaultSweepOptions score path phaseOptions)
  assert "phase search tries both the impact and the passing timing in order"
    (map verdict (timingCandidates reports) == [Blocked, Clear])
  assert "phase search selects the passing timing"
    (verdict (timingBest reports) == Clear && phase (timingScore (timingBest reports)) == period score / 2)
  let delayed = circle {strands = 2, offsets = [(0, 0.5), (1, 0.375)], pins = [(Key 0 0, 0.2)]}
      delays = [Timing 0 [], Timing 0 [(0, 1.75)]]
  otherBead <- expectBead delayed (Key 0 0) 0
  let otherPath = RunnerPath 0.125 [Waypoint 0 (center otherBead)]
  edits <- expectRight "strand timing search" (searchTiming defaultSweepOptions delayed otherPath delays)
  let bestScore = timingScore (timingBest edits)
  assert "patching one strand finds a clear alternative" (verdict (timingBest edits) == Clear)
  assert "patching a strand replaces its delay and keeps other delays and pins"
    (lookup 0 (offsets bestScore) == Just 1.75 && lookup 1 (offsets bestScore) == Just 0.375
      && pins bestScore == pins delayed)
  rejected <- expectRight "search without a solution"
    (searchTiming defaultSweepOptions delayed otherPath [Timing 0 [], Timing 0 [(0, 0.51)]])
  assert "best rejected candidate still has an impact witness"
    (verdict (timingBest rejected) == Blocked && witnessGap (clearanceWitness (timingClearance (timingBest rejected))) < 0)
  assert "search ranks rejected candidates by greatest lower bound"
    (timingChoice (timingBest rejected) == Timing 0 [(0, 0.51)])
  tied <- expectRight "equivalent timing search"
    (searchTiming defaultSweepOptions circle path [Timing 0 [(0, 0)], Timing 0 []])
  assert "an exact tie keeps input order" (timingChoice (timingBest tied) == Timing 0 [(0, 0)])

numericBoundaries :: IO ()
numericBoundaries = do
  let distant = RunnerPath 0 [Waypoint 0 (V3 1e210 1e210 0)]
      biggest = encodeFloat (2 ^ (53 :: Int) - 1) 971
      large = RunnerPath 0 [Waypoint 0 (V3 biggest biggest biggest)]
  far <- runSweep defaultSweepOptions circle distant
  assert "normalization keeps a representable distance finite" (clearanceVerdict far == Clear)
  encloses "scaled norm" (sqrt 2 * 1e210) far
  assert "unrepresentable distance has a typed error"
    (sweep defaultSweepOptions circle large == Left EvaluationOutOfRange)
  let closeTimes = stationary 0 (V3 0 8 0) 1 (1 + encodeFloat 1 (-52))
  tiny <- runSweep (defaultSweepOptions {sweepTolerance = 0}) circle closeTimes
  assert "an unsplittable time interval terminates" (clearanceSplits tiny == 0)
  let fast = circle {period = 0.01, phase = 999999.875, offsets = [(0, -900000)], pins = [(Key 0 0, -990000)]}
      time = 999999.95
      turnsExact = (toRational time + toRational (phase fast) + 900000 + 990000) / toRational (period fast)
      fractionalTurn = fromRational (turnsExact - fromInteger (floor turnsExact))
      angle = 2 * pi * fractionalTurn
      runner = RunnerPath 0.125 [Waypoint time (V3 (5 * cos angle) 0 (5 * sin angle))]
  highTime <- runSweep defaultSweepOptions fast runner
  encloses "high-beat case compared to rational time reduction" 0.75 highTime
  verifyWitness fast runner highTime

denseReference :: IO ()
denseReference = forM_ [helix, bloom, torus, orbit] $ \template -> do
  let score = template {strands = 3, beads = 5, phase = -1.7, offsets = [(0, 0.09), (2, -0.21)], pins = [(Key 1 2, 1.6)]}
      a = Waypoint (-0.7) (V3 5 1 (-1))
      b = Waypoint 0.37 (V3 1 (-0.15) 2)
      c = Waypoint 2.3 (V3 (-2) 0.9 2.8)
      path = RunnerPath 0.21 [a, b, c]
      pathSegments = [(a, b), (b, c)]
      samples = 500 :: Int
      sampleSegment (left, right) =
        [ gapAt runnerSize position bead
        | i <- [0 .. samples]
        , let fraction = fromIntegral i / fromIntegral samples
              time = waypointTime left + fraction * (waypointTime right - waypointTime left)
              position = pointBetween fraction left right
        , bead <- sample score time
        ]
      runnerSize = runnerRadius path
      denseMin = foldr min (1 / 0) (concatMap sampleSegment pathSegments)
      missedGap (left, right) =
        let duration = waypointTime right - waypointTime left
            travel = norm (sub (waypointPosition right) (waypointPosition left))
        in (travel + duration * speedBound score) / (2 * fromIntegral samples)
      denseError = max (missedGap (a, b)) (missedGap (b, c))
      options = defaultSweepOptions {sweepMaxSplits = 64}
  result <- runSweep options score path
  let name = show (form score)
  assert (name ++ " lower bound lies below the densely sampled gap") (clearanceLowerBound result <= denseMin + 1e-10)
  assert (name ++ " upper bound agrees with dense sampling plus Lipschitz error")
    (clearanceUpperBound result >= denseMin - denseError - 1e-10)
  assert (name ++ " honors total split budget") (clearanceSplits result <= sweepMaxSplits options)
  verifyWitness score path result

invalidInput :: IO ()
invalidInput = do
  let path = RunnerPath 0 [Waypoint 0 (V3 0 0 0)]
      opts = defaultSweepOptions
      invalidCoordinate = RunnerPath 0 [Waypoint 0 (V3 (0 / 0) 0 0)]
      duplicateTime = stationary 0 (V3 1 0 0) 0 0
      reversedTime = stationary 0 (V3 1 0 0) 3 2
      invalidBeat = RunnerPath 0 [Waypoint 1000001 (V3 0 0 0)]
  forM_
    [ ("empty path", sweep opts circle (RunnerPath 0 []), EmptyRunnerPath)
    , ("negative radius", sweep opts circle (path {runnerRadius = -1}), InvalidRunnerRadius)
    , ("NaN coordinate", sweep opts circle invalidCoordinate, InvalidWaypoint 0)
    , ("time outside Score range", sweep opts circle invalidBeat, InvalidWaypoint 0)
    , ("duplicate time", sweep opts circle duplicateTime, NonIncreasingWaypointTime 1)
    , ("decreasing time", sweep opts circle reversedTime, NonIncreasingWaypointTime 1)
    , ("negative margin", sweep (opts {sweepMargin = -1}) circle path, InvalidSweepMargin)
    , ("infinite tolerance", sweep (opts {sweepTolerance = 1 / 0}) circle path, InvalidSweepTolerance)
    , ("negative budget", sweep (opts {sweepMaxSplits = -1}) circle path, InvalidSweepBudget)
    ] $ \(label, value, expected) -> assert label (value == Left expected)
  assert "empty candidate list has a typed error" (searchTiming opts circle path [] == Left EmptyTimingCandidates)
  case sweep opts (circle {period = 0}) path of
    Left (InvalidScore _) -> pure ()
    other -> failWith ("invalid Score accepted: " ++ show other)
  let invalid = [Timing 0 [], Timing 0 [(0, 0), (0, 1)]]
  case searchTiming opts circle path invalid of
    Left (InvalidTiming 1 _) -> pure ()
    other -> failWith ("candidate with duplicate strand accepted: " ++ show other)

pointBetween :: Double -> Waypoint -> Waypoint -> V3
pointBetween fraction left right =
  add (waypointPosition left) (scale fraction (sub (waypointPosition right) (waypointPosition left)))

gapAt :: Double -> V3 -> Bead -> Double
gapAt size position bead = norm (sub position (center bead)) - size - radius bead

verifyWitness :: Score -> RunnerPath -> ClearanceResult -> IO ()
verifyWitness score path result = do
  let witness = clearanceWitness result
      time = witnessTime witness
      expectedPosition = case runnerWaypoints path of
        [only] -> if time == waypointTime only then Just (waypointPosition only) else Nothing
        points -> do
          let inRange (left, right) = waypointTime left <= time && time <= waypointTime right
          (left, right) <- find inRange (zip points (drop 1 points))
          pure (pointBetween ((time - waypointTime left) / (waypointTime right - waypointTime left)) left right)
  bead <- expectBead score (witnessKey witness) time
  position <- maybe (failWith "witness time outside runner path") pure expectedPosition
  assert "witness bead center replays at its reported time" (center bead == witnessBeadCenter witness)
  assert "witness runner center replays on its original segment" (norm (sub position (witnessRunnerCenter witness)) < 1e-10)
  assert "witness gap replays from both centers and radii" (abs (gapAt (runnerRadius path) position bead - witnessGap witness) < 1e-10)
  assert "upper bound includes the observed gap" (clearanceUpperBound result >= witnessGap witness)

boundWidth :: ClearanceResult -> Double
boundWidth result = clearanceUpperBound result - clearanceLowerBound result

encloses :: String -> Double -> ClearanceResult -> IO ()
encloses label value result =
  assert (label ++ " (bounds " ++ show (clearanceLowerBound result, clearanceUpperBound result) ++ ")")
    (clearanceLowerBound result <= value && value <= clearanceUpperBound result)

expectBead :: Score -> Key -> Beat -> IO Bead
expectBead score address time = maybe (failWith "missing valid bead") pure (atKey score address time)

runSweep :: SweepOptions -> Score -> RunnerPath -> IO ClearanceResult
runSweep options score runner = expectRight "sweep" (sweep options score runner)

expectRight :: Show e => String -> Either e a -> IO a
expectRight label = either (failWith . ((label ++ " failed: ") ++) . show) pure

assert :: String -> Bool -> IO ()
assert label condition = unless condition (failWith label)

failWith :: String -> IO a
failWith label = putStrLn label >> exitFailure
