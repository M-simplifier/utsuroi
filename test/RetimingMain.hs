module Main (main) where

import Control.Monad (forM_, unless)
import Data.List (find)
import qualified Data.List.NonEmpty as NonEmpty
import Utsuroi
import Utsuroi.Clearance
import Utsuroi.Retiming

main :: IO ()
main = do
  preparedSweeps
  floweringPassage
  sharedConstraints
  compareWithEnumeration
  unresolvedChoices
  limitedFullVerification
  invalidInputs
  putStrLn "Retiming tests passed"

circle :: Score
circle = helix {strands = 1, beads = 1, height = 0, spanRadius = 1, core = 0.125, period = 4}

point :: V3 -> RunnerPath
point p = RunnerPath 0.125 [Waypoint 0 p]

preparedSweeps :: IO ()
preparedSweeps = do
  let score = bloom {strands = 4, beads = 12, phase = 982.25, offsets = [(1, -999999.75)], pins = [(Key 1 3, -0.375)]}
      delay = 0.125
      edited = delayStrand 1 delay score
      time = 999999.9375
      opts = defaultSweepOptions
  bead <- maybe (fail "missing authored bead") pure (atKey edited (Key 1 3) time)
  let route = RunnerPath 0.12 [Waypoint time (center bead)]
  prepared <- expectRight (prepareSweep score)
  override <- expectRight (sweepStrandPrepared opts prepared 1 (Just delay) route)
  direct <- expectRight (sweepStrand opts edited 1 route)
  assert "scoped override preserves original strand geometry and pins"
    (clearanceVerdict override == Blocked && clearanceWitness override == clearanceWitness direct)
  assert "scope preserves authored key" (witnessKey (clearanceWitness override) == Key 1 3)
  assert "invalid scope rejected" (sweepStrand opts score 4 route == Left (InvalidSweepStrand 4))
  assert "invalid override rejected"
    (sweepStrandPrepared opts prepared 1 (Just 9999999) route == Left (InvalidSweepStrandDelay 1))
  assert "prepared full sweep matches single-use sweep"
    (sweepPrepared opts prepared route == sweep opts score route)

floweringPassage :: IO ()
floweringPassage = do
  let score = delayBead (Key 0 2) 0.14 (delayStrand 4 0.125 bloom)
      dive x start = RunnerPath 0.47
        [Waypoint start (V3 x 4 0.1), Waypoint (start + 1.5) (V3 x (-4) 0.1)]
      paths = [dive 3.65 0, dive 3.75 0.08]
      choices = [StrandEdits i [-0.5, -0.375, -0.25, -0.125, 0.125, 0.25, 0.375, 0.5] | i <- [0, 1, 4]]
      request = RetimingRequest paths choices [4]
      opts = defaultSweepOptions
  result <- expectRight (retime opts score request)
  assert "both moving runners are blocked by the original full flower"
    (map clearanceVerdict (retimingBaseline result) == [Blocked, Blocked])
  plan <- requirePlan Retimed result
  assert "one quarter-beat advance clears two dives"
    (retimedChanges plan == [StrandChange 0 0 (-0.25)])
  let edited = retimedScore plan
  assert "applying the plan preserves phase, other delays and pins" (edited == delayStrand 0 (-0.25) score)
  assert "a protected strand overrides its allowed changes"
    (maybe False (\report -> not (reportEditable report) && map trialDelay (reportTrials report) == [0.125])
      (find ((== 4) . reportStrand) (retimingStrands result)))
  independently <- expectRight (traverse (sweep opts edited) paths)
  assert "complete post-edit sweep clears both paths"
    (map clearanceVerdict independently == [Clear, Clear] && retimingVerification result == Just independently)
  assert "both lower bounds retain useful margins"
    (and (zipWith (>) (map clearanceLowerBound independently) [0.15, 0.34]))
  protected <- expectRight (retime opts score (request {retimingProtected = [0, 4]}))
  assert "protecting the obstructing petal rules out the permitted edits"
    (retimingStatus protected == Impossible && retimingPlan protected == Nothing)
  again <- expectRight (retime opts edited request)
  planAgain <- requirePlan AlreadyClear again
  assert "a second run requests no edits"
    (null (retimedChanges planAgain) && retimedScore planAgain == edited && null (retimingStrands again))

sharedConstraints :: IO ()
sharedConstraints = do
  let opts = defaultSweepOptions
      score = delayStrand 0 0.125 circle
      atStart position = RunnerPath 0.125 [Waypoint 0.125 position]
      a = atStart (V3 1 0 0)
      b = atStart (V3 0 0 1)
      c = atStart (V3 0 0 (-1))
      authorized = [StrandEdits 0 [-1, 1, 1, 0]]
  two <- expectRight (retime opts score (RetimingRequest [a, b] authorized []))
  plan <- requirePlan Retimed two
  assert "a shift clearing one runner is rejected when it hits a different runner"
    (retimedChanges plan == [StrandChange 0 0.125 1.125]
      && map (map (\trial -> (trialDelay trial, trialVerdict trial, trialRoute trial)) . reportTrials)
        (retimingStrands two) == [[(0.125, Blocked, 0), (-0.875, Blocked, 1), (1.125, Clear, 0)]])
  three <- expectRight (retime opts score (RetimingRequest [a, b, c] authorized []))
  assert "individually clearable paths can have no joint delay"
    (retimingStatus three == Impossible && retimingPlan three == Nothing && retimingVerification three == Nothing)

compareWithEnumeration :: IO ()
compareWithEnumeration = do
  let score = circle {strands = 4, offsets = [(2, 0.125)], pins = [(Key 3 0, 0.0625)]}
      paths = [point (V3 1 0 0), point (V3 0 0 1)]
      firstOptions = [-0.5, -0.25, 0.25, 0.5]
      secondOptions = [-0.5, 0.125, 0.375, 0.5]
      thirdOptions = [0.125, 0.25]
      options = defaultSweepOptions
      query = RetimingRequest paths
        [StrandEdits 0 firstOptions, StrandEdits 1 secondOptions, StrandEdits 2 thirdOptions, StrandEdits 3 firstOptions] [3]
      grid = [[a, b, c] | a <- 0 : firstOptions, b <- 0 : secondOptions, c <- 0 : thirdOptions]
      tested deltas = foldr (uncurry delayStrand) score (zip [0..] (zipWith (+) [0, 0, 0.125] deltas))
      clears deltas = all (\route -> (clearanceVerdict <$> sweep options (tested deltas) route) == Right Clear) paths
      cost deltas = (length (filter (/= 0) deltas), sum (map abs deltas))
  result <- expectRight (retime options score query)
  plan <- requirePlan Retimed result
  cheapest <- maybe (fail "brute reference found no passing combination") (pure . minimum)
    (NonEmpty.nonEmpty (map cost (filter clears grid)))
  let actual = cost (map (\edit -> changeTo edit - changeFrom edit) (retimedChanges plan))
  assert "independent optimum equals the exhaustive joint search" (actual == cheapest)
  assert "ties prefer the numerically smaller delay"
    (retimedChanges plan == [StrandChange 0 0 (-0.25), StrandChange 1 0 0.375])

unresolvedChoices :: IO ()
unresolvedChoices = do
  let opts = defaultSweepOptions
      noSplits = opts {sweepMaxSplits = 0}
      path = RunnerPath 0.125 [Waypoint 0 (V3 0 0 0), Waypoint 2 (V3 0 0 0)]
  coarse <- expectRight (retime noSplits circle (RetimingRequest [path] [] []))
  assert "uncertain fixed strand cannot establish either outcome"
    (retimingStatus coarse == Indeterminate && retimingPlan coarse == Nothing)
  let tangent = point (V3 1.25 0 0)
      options = [StrandEdits 0 [-0.5, 0.5]]
  uncertain <- expectRight (retime opts circle (RetimingRequest [tangent] options []))
  certified <- requirePlan Indeterminate uncertain
  assert "an unresolved cheaper delay permits a verified fallback plan"
    (retimedChanges certified == [StrandChange 0 0 (-0.5)]
      && fmap (map clearanceVerdict) (retimingVerification uncertain) == Just [Clear])
  let fixedObstruction = point (V3 (-1) 0 0)
  decisive <- expectRight (retime opts (circle {strands = 2}) (RetimingRequest [tangent, fixedObstruction] [] []))
  assert "a proved obstruction elsewhere settles an otherwise uncertain request"
    (retimingStatus decisive == Impossible)
  let p0 = V3 1 0 0
      pMinus = V3 (cos (pi / 4)) 0 (sin (pi / 4))
      towardOriginal = sub p0 pMinus
      tangentPosition = add pMinus (scale (0.5 / norm towardOriginal) towardOriginal)
      equalCostTangent = RunnerPath 0.375 [Waypoint 0 tangentPosition]
  equalCost <- expectRight (retime opts circle (RetimingRequest [equalCostTangent] options []))
  exactMinimum <- requirePlan Retimed equalCost
  assert "an unresolved equal-cost choice preserves the proven optimum"
    (retimedChanges exactMinimum == [StrandChange 0 0 0.5]
      && map (map trialVerdict . reportTrials) (retimingStrands equalCost) == [[Blocked, Unresolved, Clear]])

limitedFullVerification :: IO ()
limitedFullVerification = do
  let score = circle {strands = 2}
      halfArc = 1 / pi
      before = halfArc
      after = 4 - halfArc
      transit = [Waypoint (before + fraction * (after - before)) (V3 (0.65 - 1.3 * fraction) 0 0)
                | i <- [0 .. 16 :: Int], let fraction = fromIntegral i / 16]
      start = Waypoint (-halfArc) (V3 0.65 0 0)
      end = Waypoint (4 + halfArc) (V3 (-0.65) 0 0)
      path = RunnerPath 0.125 (start : transit ++ [end])
      singleSplit = defaultSweepOptions {sweepMaxSplits = 1}
      query = RetimingRequest [path] [] []
  limited <- expectRight (retime singleSplit score query)
  assert "strand proofs fit their individual budgets"
    (map (map trialVerdict . reportTrials) (retimingStrands limited) == [[Clear], [Clear]])
  assert "the full verification also has to fit its shared budget"
    (retimingStatus limited == Indeterminate && retimingPlan limited == Nothing
      && fmap (map clearanceVerdict) (retimingVerification limited) == Just [Unresolved])
  withBudget <- expectRight (retime (singleSplit {sweepMaxSplits = 2}) score query)
  _ <- requirePlan AlreadyClear withBudget
  pure ()

invalidInputs :: IO ()
invalidInputs = do
  let request = RetimingRequest [point (V3 1 0 0)] [] []
      run = retime defaultSweepOptions circle
  forM_
    [ (request {retimingPaths = []}, EmptyRetimingPaths)
    , (request {retimingEdits = [StrandEdits 1 [0]]}, InvalidEditableStrand 1)
    , (request {retimingEdits = [StrandEdits 0 [], StrandEdits 0 []]}, DuplicateEditableStrand 0)
    , (request {retimingEdits = [StrandEdits 0 [0, 0 / 0]]}, InvalidStrandDelta 0 1)
    , (request {retimingEdits = [StrandEdits 0 [1000001]]}, InvalidStrandDelta 0 0)
    , (request {retimingProtected = [0, 0]}, DuplicateProtectedStrand 0)
    , (request {retimingProtected = [-1]}, InvalidProtectedStrand (-1))
    , (request {retimingPaths = [point (V3 1 0 0), RunnerPath 0 []]}, RetimingSweepError Nothing 1 EmptyRunnerPath)
    ] $ \(invalid, failure) -> assert (show failure) (run invalid == Left failure)

requirePlan :: RetimingStatus -> RetimingResult -> IO RetimingPlan
requirePlan status result = do
  assert ("expected " ++ show status ++ ", received " ++ show (retimingStatus result)) (retimingStatus result == status)
  maybe (fail "missing verified plan") pure (retimingPlan result)

expectRight :: Show e => Either e a -> IO a
expectRight = either (fail . show) pure

assert :: String -> Bool -> IO ()
assert tag ok = unless ok (fail tag)
