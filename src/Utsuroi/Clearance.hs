{-# LANGUAGE BangPatterns #-}

-- | Sweep a spherical runner through an animated score, or select a timing from
-- a finite set of choices. See @docs/clearance.md@ for the bounds and examples.
module Utsuroi.Clearance
  ( Waypoint (..)
  , RunnerPath (..)
  , SweepOptions (..)
  , defaultSweepOptions
  , ClearanceError (..)
  , ClearanceVerdict (..)
  , ClearanceWitness (..)
  , ClearanceResult (..)
  , sweep
  , sweepStrand
  , PreparedSweep
  , prepareSweep
  , sweepPrepared
  , sweepStrandPrepared
  , Timing (..)
  , TimingResult (..)
  , TimingSearch (..)
  , searchTiming
  ) where

import qualified Data.Bifunctor as Bifunctor
import qualified Data.Foldable as Foldable
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Utsuroi
  ( Bead (..), Beat, Key, Pattern
  , Score (core, height, offsets, period, phase, pins, spanRadius, strands), V3 (..)
  , accelerationBound, add, check, compile, dot, frame, lookupBead, norm, scale
  , speedBound, strandAtDelay, strandFrame, sub
  )

data Waypoint = Waypoint
  { waypointTime :: !Beat
  , waypointPosition :: !V3
  } deriving (Eq, Show)

-- | Positions are in metres and time is in beats. A single waypoint requests
-- an instantaneous check. Two or more waypoints specify closed linear segments.
data RunnerPath = RunnerPath
  { runnerRadius :: !Double
  , runnerWaypoints :: [Waypoint]
  } deriving (Eq, Show)

data SweepOptions = SweepOptions
  { sweepMargin :: !Double     -- ^ Required gap in metres. Contact at this gap fails.
  , sweepTolerance :: !Double  -- ^ Target width of the min-gap bounds in metres.
  , sweepMaxSplits :: !Int      -- ^ Total number of bisections after checking all segments.
  } deriving (Eq, Show)

defaultSweepOptions :: SweepOptions
defaultSweepOptions = SweepOptions
  { sweepMargin = 0
  , sweepTolerance = 0.002
  , sweepMaxSplits = 256
  }

data ClearanceError
  = InvalidScore !String
  | EmptyRunnerPath
  | InvalidRunnerRadius
  | InvalidWaypoint !Int       -- ^ A non-finite coordinate or an invalid beat, by index.
  | NonIncreasingWaypointTime !Int
  | InvalidSweepMargin
  | InvalidSweepTolerance
  | InvalidSweepBudget
  | InvalidSweepStrand !Int
  | InvalidSweepStrandDelay !Int
  | EmptyTimingCandidates
  | InvalidTiming !Int !String -- ^ Candidate index and score validation error.
  | InconsistentScoreSample
  | EvaluationOutOfRange
  deriving (Eq, Show)

data ClearanceVerdict
  = Clear       -- ^ The entire sweep has a lower bound strictly above the margin.
  | Blocked     -- ^ An observed gap is at or below the margin, including its allowance.
  | Unresolved  -- ^ The bounds span the margin.
  deriving (Eq, Show)

data ClearanceWitness = ClearanceWitness
  { witnessTime :: !Beat
  , witnessKey :: !Key
  , witnessRunnerCenter :: !V3
  , witnessBeadCenter :: !V3
  , witnessGap :: !Double       -- ^ Observed centre distance minus both sphere radii.
  } deriving (Eq, Show)

data ClearanceResult = ClearanceResult
  { clearanceVerdict :: !ClearanceVerdict
  , clearanceLowerBound :: !Double
  , clearanceUpperBound :: !Double
  , clearanceWitness :: !ClearanceWitness
  , clearanceSplits :: !Int
  } deriving (Eq, Show)

-- | An absolute global phase and absolute delays for the given strand indices.
-- Each candidate starts at the supplied score. Its other delays and pins carry over.
data Timing = Timing
  { timingPhase :: !Beat
  , timingStrands :: [(Int, Beat)]
  } deriving (Eq, Show)

data TimingResult = TimingResult
  { timingChoice :: !Timing
  , timingScore :: !Score
  , timingClearance :: !ClearanceResult
  } deriving (Eq, Show)

data TimingSearch = TimingSearch
  { timingBest :: !TimingResult
  , timingCandidates :: [TimingResult]
  } deriving (Eq, Show)

-- | Bound the minimum signed sphere gap over the complete path and all beads.
-- The upper bound comes from an evaluation on the actual curved bead motion.
sweep :: SweepOptions -> Score -> RunnerPath -> Either ClearanceError ClearanceResult
sweep options score = runSweep options (fullView <$> Bifunctor.first InvalidScore (prepareSweep score))

-- | Sweep against one zero-based strand of the original score. Its bead keys,
-- strand placement, local delay and pins are the same as in a full score sweep.
sweepStrand :: SweepOptions -> Score -> Int -> RunnerPath -> Either ClearanceError ClearanceResult
sweepStrand options score strand = runSweep options view
  where
    view = Bifunctor.first InvalidScore (prepareSweep score) >>= strandView strand Nothing

-- | Reuse a score's compiled motion and time bounds across routes and delays.
data PreparedSweep = PreparedSweep !Score !Pattern !Beat !Beat

prepareSweep :: Score -> Either String PreparedSweep
prepareSweep score = do
  compiled <- compile score
  let timeBase = period score + abs (phase score) + largestDelay (pins score)
  pure (PreparedSweep score compiled timeBase (largestDelay (offsets score)))
  where
    largestDelay = Foldable.foldl' (\acc (_, delay) -> max acc (abs delay)) 0

sweepPrepared :: SweepOptions -> PreparedSweep -> RunnerPath -> Either ClearanceError ClearanceResult
sweepPrepared options prepared = runSweep options (Right (fullView prepared))

-- | An optional absolute delay applies to the selected strand for this check.
-- Leaving it absent uses its authored delay.
sweepStrandPrepared
  :: SweepOptions -> PreparedSweep -> Int -> Maybe Beat -> RunnerPath
  -> Either ClearanceError ClearanceResult
sweepStrandPrepared options prepared strand delay = runSweep options (strandView strand delay prepared)

data SweepView = SweepView !Score (Beat -> [Bead]) (Key -> Beat -> Maybe Bead) !Beat

fullView :: PreparedSweep -> SweepView
fullView (PreparedSweep score compiled timeBase delayBound) =
  SweepView score (frame compiled) (lookupBead compiled) (timeBase + delayBound)

strandView :: Int -> Maybe Beat -> PreparedSweep -> Either ClearanceError SweepView
strandView index delay (PreparedSweep score compiled timeBase delayBound)
  | index < 0 || index >= strands score = Left (InvalidSweepStrand index)
  | Just shift <- delay = case strandAtDelay compiled index shift of
      Nothing -> Left (InvalidSweepStrandDelay index)
      Just (beadsAt, beadAt) ->
        Right (SweepView score beadsAt beadAt (timeBase + max delayBound (abs shift)))
  | otherwise = Right (SweepView score (strandFrame compiled index) (lookupBead compiled) (timeBase + delayBound))

runSweep
  :: SweepOptions -> Either ClearanceError SweepView -> RunnerPath
  -> Either ClearanceError ClearanceResult
runSweep options view runner = do
  waypoints <- validateInput options runner
  selected <- view
  sweepChecked options selected (runnerRadius runner) waypoints

-- | Evaluate each candidate in input order. Rank by greatest lower bound, then
-- greatest upper bound, then earliest candidate. Inspect the best candidate's
-- verdict to determine whether the search found a passing timing.
searchTiming
  :: SweepOptions -> Score -> RunnerPath -> [Timing] -> Either ClearanceError TimingSearch
searchTiming options score runner choices = do
  waypoints <- validateInput options runner
  validScore <- either (Left . InvalidScore) Right (check score)
  candidates <- maybe (Left EmptyTimingCandidates) Right (NonEmpty.nonEmpty choices)
  reports <- traverse (evaluate validScore waypoints) (NonEmpty.zip (0 :| [1..]) candidates)
  let first :| rest = reports
  pure (TimingSearch (Foldable.foldl' preferTiming first rest) (NonEmpty.toList reports))
  where
    evaluate validScore waypoints (index, choice) = do
      let timedScore = applyTiming validScore choice
      prepared <- either (Left . InvalidTiming index) Right (prepareSweep timedScore)
      result <- sweepChecked options (fullView prepared) (runnerRadius runner) waypoints
      pure (TimingResult choice timedScore result)
    preferTiming earlier later
      | rank later > rank earlier = later
      | otherwise = earlier
    rank report = let result = timingClearance report
                  in (clearanceLowerBound result, clearanceUpperBound result)

applyTiming :: Score -> Timing -> Score
applyTiming score (Timing newPhase newDelays) = score
  { phase = newPhase
  , offsets = newDelays ++ filter (\(index, _) -> Set.notMember index touched) (offsets score)
  }
  where
    touched = Set.fromList (map fst newDelays)

validateInput :: SweepOptions -> RunnerPath -> Either ClearanceError (NonEmpty Waypoint)
validateInput options runner
  | not (nonnegative (sweepMargin options)) = Left InvalidSweepMargin
  | not (nonnegative (sweepTolerance options)) = Left InvalidSweepTolerance
  | sweepMaxSplits options < 0 = Left InvalidSweepBudget
  | not (nonnegative (runnerRadius runner)) = Left InvalidRunnerRadius
  | otherwise = case runnerWaypoints runner of
      [] -> Left EmptyRunnerPath
      start : rest -> do
        validateWaypoint 0 start
        validateOrder 1 (waypointTime start) rest
        pure (start :| rest)
  where
    validateWaypoint index (Waypoint time (V3 x y z))
      | not (finite time && abs time <= 1e6 && all finite [x, y, z]) = Left (InvalidWaypoint index)
      | otherwise = Right ()
    validateOrder _ _ [] = Right ()
    validateOrder !index previous (point : rest) = do
      validateWaypoint index point
      if waypointTime point <= previous
        then Left (NonIncreasingWaypointTime index)
        else validateOrder (index + 1) (waypointTime point) rest
    nonnegative x = finite x && x >= 0

-- Each queued window covers part of an original path segment. Keeping the
-- original endpoints makes interior witness positions independent of split history.
data Segment = Segment !Waypoint !Waypoint !Double
data Window = Window !Segment !Waypoint !Waypoint
type Pending = Map.Map (Double, Down Beat, Beat) Window

data Motion = Motion
  { motionScore :: !Score
  , motionFrame :: !(Beat -> [Bead])
  , motionLookup :: !(Key -> Beat -> Maybe Bead)
  , motionRunnerRadius :: !Double
  , motionAcceleration :: !Double
  , motionSpeed :: !Double
  , motionTimeScale :: !Beat
  }

data Observation = Observation !Double !ClearanceWitness

data Probe = Probe
  { probeLower :: !Double
  , probeChordDistance :: !Double
  , probeKey :: !Key
  , probeFraction :: !Double
  }

data Estimate = Estimate !Probe !Observation

sweepChecked
  :: SweepOptions -> SweepView -> Double -> NonEmpty Waypoint
  -> Either ClearanceError ClearanceResult
sweepChecked options (SweepView score beadsAt beadAt timeScale) runnerSize waypoints = do
  (pending, best) <- seed motion waypoints
  refine 0 Nothing pending best
  where
    motion = Motion score beadsAt beadAt runnerSize (accelerationBound score) (speedBound score) timeScale

    refine !splits frozen pending best@(Observation upper _) = case Map.minViewWithKey pending of
      Nothing -> finish splits (maybe upper id frozen) best
      Just (((lower, _, _), Window segment left right), rest)
        | splits >= sweepMaxSplits options || upper - lower <= sweepTolerance options ->
            finish splits (maybe lower (min lower) frozen) best
        | midpoint <= waypointTime left || midpoint >= waypointTime right ->
            refine splits (Just (maybe lower (min lower) frozen)) rest best
        | otherwise -> do
            let middle = waypointAt segment midpoint
                leftWindow = Window segment left middle
                rightWindow = Window segment middle right
                midFrame = beadsAt midpoint
            (leftLower, leftBest) <- measure motion leftWindow (frameAt left) midFrame
            (rightLower, rightBest) <- measure motion rightWindow midFrame (frameAt right)
            let updated = enqueue (max lower leftLower) leftWindow
                        (enqueue (max lower rightLower) rightWindow rest)
            refine (splits + 1) frozen updated (closer best (closer leftBest rightBest))
        where
          midpoint = timeAlong left right 0.5

    frameAt point = beadsAt (waypointTime point)
    finish splits lower (Observation upper witness)
      | lower > upper = Left EvaluationOutOfRange
      | otherwise = Right (ClearanceResult verdict lower upper witness splits)
      where
        verdict
          | lower > sweepMargin options = Clear
          | upper <= sweepMargin options = Blocked
          | otherwise = Unresolved

seed :: Motion -> NonEmpty Waypoint -> Either ClearanceError (Pending, Observation)
seed motion (first :| following) = do
  let (second, rest) = case following of
        [] -> (first, [])
        next : remaining -> (next, remaining)
      initial = newWindow first second
      nextFrame = frameAt second
  (lower, best) <- measure motion initial (frameAt first) nextFrame
  go (enqueue lower initial Map.empty) best second nextFrame rest
  where
    frameAt point = motionFrame motion (waypointTime point)
    go !pending !best _ _ [] = Right (pending, best)
    go !pending !best left leftFrame (right : rest) = do
      let window = newWindow left right
          rightFrame = frameAt right
      (lower, witness) <- measure motion window leftFrame rightFrame
      go (enqueue lower window pending) (closer best witness) right rightFrame rest

newWindow :: Waypoint -> Waypoint -> Window
newWindow left right = Window segment left right
  where
    coordinateScale = max (maxComponent (waypointPosition left)) (maxComponent (waypointPosition right))
    segment = Segment left right coordinateScale

enqueue :: Double -> Window -> Pending -> Pending
enqueue lower window@(Window _ left right) =
  Map.insert (lower, Down (waypointTime right - waypointTime left), waypointTime left) window

waypointAt :: Segment -> Beat -> Waypoint
waypointAt (Segment left right _) time
  | time == leftTime = left
  | time == rightTime = right
  | otherwise = Waypoint time (interpolate fraction (waypointPosition left) (waypointPosition right))
  where
    leftTime = waypointTime left
    rightTime = waypointTime right
    fraction = (time - leftTime) / (rightTime - leftTime)

timeAlong :: Waypoint -> Waypoint -> Double -> Beat
timeAlong left right fraction = waypointTime left + fraction * (waypointTime right - waypointTime left)

interpolate :: Double -> V3 -> V3 -> V3
interpolate fraction a b = add (scale (1 - fraction) a) (scale fraction b)

measure :: Motion -> Window -> [Bead] -> [Bead] -> Either ClearanceError (Double, Observation)
measure motion (Window segment left right) (a : as) (b : bs) = do
  initial <- onePair a b
  Estimate probe best <- pairs initial as bs
  let time = timeAlong left right (probeFraction probe)
  if time <= waypointTime left || time >= waypointTime right
    then pure (probeLower probe, best)
    else do
      bead <- maybe (Left InconsistentScoreSample) Right (motionLookup motion (probeKey probe) time)
      let observed = observe motion (allowance motion segment time) (waypointAt segment time) bead
      if validObservation observed
        then pure (probeLower probe, closer best observed)
        else Left EvaluationOutOfRange
  where
    duration = waypointTime right - waypointTime left
    -- Error of the bead centre relative to its chord, in metres.
    curveError = (motionAcceleration motion / 8) * duration * duration * (1 + roundoff)
    padLeft = allowance motion segment (waypointTime left)
    padRight = allowance motion segment (waypointTime right)

    onePair beadLeft beadRight
      | key beadLeft /= key beadRight = Left InconsistentScoreSample
      | not (finite lower && validObservation observedLeft && validObservation observedRight) =
          Left EvaluationOutOfRange
      | otherwise = Right (Estimate (Probe lower chordDistance (key beadLeft) fraction)
                                   (closer observedLeft observedRight))
      where
        relativeLeft = sub (waypointPosition left) (center beadLeft)
        relativeRight = sub (waypointPosition right) (center beadRight)
        (fraction, chordDistance) = chordSupport relativeLeft relativeRight
        reach = motionRunnerRadius motion + radius beadLeft
        lower = max 0 (chordDistance - curveError) - reach - max padLeft padRight
        observedLeft = observe motion padLeft left beadLeft
        observedRight = observe motion padRight right beadRight

    pairs !best [] [] = Right best
    pairs !(Estimate bestProbe bestObservation) (beadLeft : restLeft) (beadRight : restRight) = do
      Estimate nextProbe nextObservation <- onePair beadLeft beadRight
      let preferProbe aProbe bProbe
            | (probeLower aProbe, probeChordDistance aProbe) <= (probeLower bProbe, probeChordDistance bProbe) = aProbe
            | otherwise = bProbe
      pairs (Estimate (preferProbe bestProbe nextProbe) (closer bestObservation nextObservation)) restLeft restRight
    pairs _ _ _ = Left InconsistentScoreSample
measure _ _ _ _ = Left InconsistentScoreSample

-- Projection gives an interior time to try. A supporting plane normal gives a
-- lower bound even if the projected fraction drifts on a nearly constant chord.
chordSupport :: V3 -> V3 -> (Double, Double)
chordSupport start end
  | magnitude == 0 = (0, 0)
  | nearestLength == 0 = (fraction, 0)
  | otherwise = (fraction, magnitude * max 0 (min (dot normal a) (dot normal b)))
  where
    magnitude = max (maxComponent start) (maxComponent end)
    a = divideComponents magnitude start
    b = divideComponents magnitude end
    delta = sub b a
    lengthSquared = dot delta delta
    fraction
      | lengthSquared == 0 = 0
      | otherwise = max 0 (min 1 (negate (dot a delta) / lengthSquared))
    nearest = interpolate fraction a b
    nearestLength = stableNorm nearest
    normal = divideComponents nearestLength nearest

observe :: Motion -> Double -> Waypoint -> Bead -> Observation
observe motion pad (Waypoint time position) bead =
  Observation (gap + pad) (ClearanceWitness time (key bead) position (center bead) gap)
  where
    gap = stableNorm (sub position (center bead)) - (motionRunnerRadius motion + radius bead)

validObservation :: Observation -> Bool
validObservation (Observation upper witness) = finite upper && finite (witnessGap witness)

closer :: Observation -> Observation -> Observation
closer a@(Observation aUpper aWitness) b@(Observation bUpper bWitness)
  | (aUpper, witnessTime aWitness, witnessKey aWitness) <= (bUpper, witnessTime bWitness, witnessKey bWitness) = a
  | otherwise = b

allowance :: Motion -> Segment -> Beat -> Double
allowance motion (Segment _ _ coordinateScale) time = roundoff * spatialScale + timePad
  where
    score = motionScore motion
    spatialScale = maximum [1, coordinateScale, motionRunnerRadius motion, core score, spanRadius score, height score]
    timePad = (roundoff * motionSpeed motion) * (abs time + motionTimeScale motion)

roundoff :: Double
roundoff = 64 * encodeFloat 1 (-52)

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

maxComponent :: V3 -> Double
maxComponent (V3 x y z) = max (abs x) (max (abs y) (abs z))

divideComponents :: Double -> V3 -> V3
divideComponents divisor (V3 x y z) = V3 (x / divisor) (y / divisor) (z / divisor)

stableNorm :: V3 -> Double
stableNorm vector
  | magnitude == 0 = 0
  | otherwise = magnitude * norm (divideComponents magnitude vector)
  where
    magnitude = maxComponent vector
