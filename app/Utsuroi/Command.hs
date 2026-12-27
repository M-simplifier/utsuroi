{-# LANGUAGE OverloadedStrings #-}

module Utsuroi.Command
  ( Command (..)
  , Scope (..)
  , execute
  , runnerFromJson
  , sweepOptionsFromJson
  , searchFromJson
  , retimingFromJson
  , retimingPathLimit
  , retimingEditLimit
  , retimingDeltaLimit
  , eventNames
  ) where

import Control.Monad (unless, when)
import Data.Bifunctor (first)
import Data.IntSet qualified as IntSet
import Data.Text (Text)
import Data.Text qualified as T
import Utsuroi
import Utsuroi.Clearance
import Utsuroi.Json
import Utsuroi.Passage qualified as Passage
import Utsuroi.Phenomena qualified as P
import Utsuroi.Phenomena.Examples qualified as Examples
import Utsuroi.Retiming qualified as R

data Command
  = Preset Text
  | Validate Score
  | Sample Score Beat (Maybe Key)
  | SetStrandDelay Score Int Beat
  | SetBeadDelay Score Key Beat
  | Trail Score Key Beat Beat Int
  | Events Text (Maybe (Beat, Beat))
  | Sweep Score RunnerPath SweepOptions
  | Search Score RunnerPath SweepOptions [Timing]
  | Windows Score RunnerPath SweepOptions Beat Beat Int
  | Retime Score SweepOptions R.RetimingRequest

data Scope = LocalCommand | McpTool

execute :: Scope -> Command -> Either String Json
execute _ (Preset name) = scoreToJson <$> presetScore name
execute _ (Validate score) = scoreToJson <$> check score
execute scope (Sample score beat beadKey) = do
  _ <- checkedBeat "beat" beat
  pattern' <- compile score
  selected <- case beadKey of
    Just selectedKey -> pure <$> lookupSelected pattern' selectedKey beat
    Nothing -> do
      let count = strands score * beads score
      case scope of
        LocalCommand -> Right ()
        McpTool -> when (count > 4096) (Left "MCP sample supports up to 4096 beads per frame; specify a key")
      pure (frame pattern' beat)
  pure (Object [("beat", decimal beat), ("beads", Array (map beadToJson selected))])
execute _ (SetStrandDelay score strand dt) = do
  _ <- checkedBeat "delay" dt
  validateKey score (Key strand 0)
  scoreToJson <$> check (delayStrand strand dt score)
execute _ (SetBeadDelay score beadKey dt) = do
  _ <- checkedBeat "delay" dt
  validateKey score beadKey
  scoreToJson <$> check (delayBead beadKey dt score)
execute _ (Trail score beadKey from to points) = do
  validateInterval from to
  unless (points >= 2 && points <= 1024) (Left "points must be in 2..1024")
  pattern' <- compile score
  let sampleTimes = from : [from + (to - from) * fromIntegral i / fromIntegral (points - 1) | i <- [1 .. points - 2]] <> [to]
      trailPoint t = do
        bead <- lookupSelected pattern' beadKey t
        pure (Object [("beat", decimal t), ("position", v3ToJson (center bead)), ("velocity", v3ToJson (velocity bead))])
  samples <- traverse trailPoint sampleTimes
  pure (Object [("key", keyToJson beadKey), ("radius", decimal (core score)), ("samples", Array samples)])
execute _ (Events name interval) = do
  world <- case lookup name eventPresets of
    Just scene -> Right scene
    Nothing -> Left "phenomenon must be scale-wake or seed-lanterns"
  keep <- case interval of
    Nothing -> Right (const True)
    Just (from, to) -> do
      validateInterval from to
      pure (\t -> from <= t && t <= to)
  let events = filter (keep . P.eventBeat) (P.phenomenonEvents world)
  pure (Object [("phenomenon", String name), ("events", Array (map eventToJson events))])
execute scope (Sweep score path options) = do
  checkWork scope score path options 1
  sweepResultToJson <$> first clearanceError (sweep options score path)
execute scope (Search score path options candidates) = do
  when (null candidates || length candidates > candidateLimit)
    (Left "candidates must contain 1..64 timing choices")
  checkWork scope score path options (length candidates)
  result <- first clearanceError (searchTiming options score path candidates)
  pure (Object
    [ ("score", scoreToJson (timingScore (timingBest result)))
    , ("best", timingResultToJson (timingBest result))
    , ("candidates", Array (map timingResultToJson (timingCandidates result)))
    ])
execute scope (Windows score path options from to depth) = do
  validateInterval from to
  unless (depth >= 0 && depth <= 14) (Left "depth must be in 0..14")
  checkWork scope score path options (2 ^ (depth + 1) - 1)
  bands <- Passage.timingWindows options score path Passage.GlobalPhase from to depth
  pure (Object [("bands", Array (map bandToJson bands))])
execute scope (Retime score options request) = do
  checkRetimingWork scope score options request
  retimingResultToJson <$> first retimingError (R.retime options score request)

lookupSelected :: Pattern -> Key -> Beat -> Either String Bead
lookupSelected pattern' selectedKey beat = case lookupBead pattern' selectedKey beat of
  Just bead -> Right bead
  Nothing -> Left "key is outside the score's strand or bead range"

validateKey :: Score -> Key -> Either String ()
validateKey score (Key strand bead) = do
  unless (strand >= 0 && strand < strands score) (Left "strand is outside the score's range")
  unless (bead >= 0 && bead < beads score) (Left "bead is outside the score's range")

checkedBeat :: String -> Beat -> Either String Beat
checkedBeat label t
  | t >= -1000000 && t <= 1000000 = Right t
  | otherwise = Left (label <> " must be in [-1000000, 1000000] beats")

validateInterval :: Beat -> Beat -> Either String ()
validateInterval from to = do
  _ <- checkedBeat "from" from
  _ <- checkedBeat "to" to
  unless (to >= from) (Left "to must be at or after from")

eventPresets :: [(Text, P.Phenomenon)]
eventPresets = [("scale-wake", Examples.scaleWake), ("seed-lanterns", Examples.seedLanterns)]

eventNames :: [Text]
eventNames = map fst eventPresets

eventToJson :: P.PhenomenonEvent -> Json
eventToJson event = Object
  [ ("beat", decimal (P.eventBeat event))
  , ("id", Array (map (String . T.pack) (P.idParts (P.eventId event))))
  , ("action", String action)
  ]
 where
  action = case P.eventAction event of
    P.Born -> "born"
    P.Released -> "released"
    P.Ended -> "ended"

runnerFromJson :: String -> Json -> Either String RunnerPath
runnerFromJson label input = do
  fields <- closedObject label ["radius", "waypoints"] input
  runnerR <- required label "radius" fields asDouble
  when (runnerR < 0) (Left (label <> ".radius must be nonnegative"))
  points <- required label "waypoints" fields (boundedArray waypointLimit readWaypoint)
  when (null points) (Left (label <> ".waypoints must contain at least one point"))
  let nonIncreasing =
        [ i
        | (i, (previous, next)) <- zip [1 :: Int ..] (zip points (drop 1 points))
        , waypointTime previous >= waypointTime next
        ]
  case nonIncreasing of
    bad : _ -> Left (label <> ".waypoints[" <> show bad <> "].beat must exceed the previous beat")
    [] -> Right ()
  pure (RunnerPath runnerR points)
 where
  readWaypoint pointName point = do
    fields <- closedObject pointName ["beat", "position"] point
    Waypoint <$> required pointName "beat" fields (\name value -> asDouble name value >>= checkedBeat name)
      <*> required pointName "position" fields v3FromJson

sweepOptionsFromJson :: String -> Json -> Either String SweepOptions
sweepOptionsFromJson label input = do
  fields <- closedObject label ["margin", "tolerance", "maxSplits"] input
  SweepOptions
    <$> optional label "margin" fields nonnegative (sweepMargin defaultSweepOptions)
    <*> optional label "tolerance" fields nonnegative (sweepTolerance defaultSweepOptions)
    <*> optional label "maxSplits" fields asInt (sweepMaxSplits defaultSweepOptions)
 where
  nonnegative field value = do
    n <- asDouble field value
    if n >= 0 then Right n else Left (field <> " must be nonnegative")

searchFromJson :: String -> [(Text, Json)] -> Either String (RunnerPath, SweepOptions, [Timing])
searchFromJson label fields = do
  path <- required label "runner" fields runnerFromJson
  options <- optional label "options" fields sweepOptionsFromJson defaultSweepOptions
  candidates <- required label "candidates" fields (boundedArray candidateLimit timingFromJson)
  pure (path, options, candidates)

retimingFromJson :: String -> [(Text, Json)] -> Either String (SweepOptions, R.RetimingRequest)
retimingFromJson label fields = do
  paths <- required label "paths" fields (boundedArray retimingPathLimit runnerFromJson)
  edits <- required label "edits" fields (boundedArray retimingEditLimit strandEditsFromJson)
  protected <- optional label "protected" fields (boundedArray 65536 asInt) []
  options <- optional label "options" fields sweepOptionsFromJson defaultSweepOptions
  pure (options, R.RetimingRequest paths edits protected)

strandEditsFromJson :: String -> Json -> Either String R.StrandEdits
strandEditsFromJson label input = do
  fields <- closedObject label ["strand", "deltas"] input
  R.StrandEdits <$> required label "strand" fields asInt
    <*> required label "deltas" fields (boundedArray retimingDeltaLimit asDouble)

retimingPathLimit, retimingEditLimit, retimingDeltaLimit :: Int
retimingPathLimit = 16
retimingEditLimit = 256
retimingDeltaLimit = 32

timingFromJson :: String -> Json -> Either String Timing
timingFromJson label input = do
  fields <- closedObject label ["phase", "offsets"] input
  Timing <$> required label "phase" fields asDouble <*> optional label "offsets" fields offsetsFromJson []

candidateLimit, waypointLimit :: Int
candidateLimit = 64
waypointLimit = 1024

-- Each interval can test a full frame multiple times. Bound the worst-case
-- work before testing an untrusted scene, even if the query would exit early.
checkWork :: Scope -> Score -> RunnerPath -> SweepOptions -> Int -> Either String ()
checkWork scope score path options candidates =
  checkWorkLimit scope options (toInteger candidates * sweepWork options (scoreBeadCount score) path)

scoreBeadCount :: Score -> Integer
scoreBeadCount score = toInteger (strands score) * toInteger (beads score)

sweepWork :: SweepOptions -> Integer -> RunnerPath -> Integer
sweepWork options beadCount path =
  let splitCount = toInteger (sweepMaxSplits options)
      segmentCount = toInteger (max 1 (length (runnerWaypoints path) - 1))
  in (2 * segmentCount + 3 * splitCount) * beadCount + segmentCount + 2 * splitCount

checkWorkLimit :: Scope -> SweepOptions -> Integer -> Either String ()
checkWorkLimit scope options work = do
  let splitCount = sweepMaxSplits options
      workLimit = case scope of
        LocalCommand -> 50000000
        McpTool -> 5000000
  unless (splitCount >= 0 && splitCount <= 10000) (Left "maxSplits must be in 0..10000")
  when (work > workLimit)
    (Left ("sweep work exceeds the budget of " <> show workLimit <> "; reduce maxSplits or the search size"))

checkRetimingWork :: Scope -> Score -> SweepOptions -> R.RetimingRequest -> Either String ()
checkRetimingWork scope score options request = do
  when (null paths) (Left "paths must contain at least one runner path")
  checkWorkLimit scope options (setupWork + sum (map workForPath paths))
 where
  paths = R.retimingPaths request
  protected = IntSet.fromList (R.retimingProtected request)
  extraTrials = sum
    [ toInteger (length (R.editDeltas edit))
    | edit <- R.retimingEdits request
    , not (IntSet.member (R.editStrand edit) protected)
    ]
  strandTrials = toInteger (strands score) + extraTrials
  -- The baseline and final score each compile once. Scoped sweeps share the
  -- baseline pattern. Applying the chosen delays also scans the edits once.
  setupWork = 3 * (toInteger (strands score) + toInteger (length (offsets score)) + toInteger (length (pins score)))
  workForPath path = 2 * sweepWork options (scoreBeadCount score) path
    + strandTrials * sweepWork options (toInteger (beads score)) path

clearanceError :: ClearanceError -> String
clearanceError err = case err of
  InvalidScore message -> "score: " <> message
  EmptyRunnerPath -> "runner path must contain a waypoint"
  InvalidRunnerRadius -> "runner radius must be finite and nonnegative"
  InvalidWaypoint i -> "invalid runner waypoint " <> show i
  NonIncreasingWaypointTime i -> "runner waypoint " <> show i <> " must have a strictly increasing beat"
  InvalidSweepMargin -> "sweep margin must be finite and nonnegative"
  InvalidSweepTolerance -> "sweep tolerance must be finite and nonnegative"
  InvalidSweepBudget -> "sweep split budget must be nonnegative"
  InvalidSweepStrand i -> "strand " <> show i <> " is outside the score's range"
  InvalidSweepStrandDelay i -> "invalid delay for strand " <> show i
  EmptyTimingCandidates -> "at least one timing candidate is required"
  InvalidTiming i message -> "candidates[" <> show i <> "]: " <> message
  InconsistentScoreSample -> "the sweep received inconsistent bead keys from the score"
  EvaluationOutOfRange -> "the sweep exceeded the supported floating-point range"

retimingError :: R.RetimingError -> String
retimingError err = case err of
  R.EmptyRetimingPaths -> "paths must contain at least one runner path"
  R.InvalidRetimingScore message -> "score: " <> message
  R.InvalidEditableStrand i -> "editable strand " <> show i <> " is outside the score's range"
  R.InvalidProtectedStrand i -> "protected strand " <> show i <> " is outside the score's range"
  R.DuplicateEditableStrand i -> "duplicate editable strand " <> show i
  R.DuplicateProtectedStrand i -> "duplicate protected strand " <> show i
  R.InvalidStrandDelta i j -> "strand " <> show i <> " delta " <> show j <> " gives a delay outside [-1000000, 1000000] beats"
  R.RetimingSweepError selected route cause ->
    "paths[" <> show route <> "]" <> maybe "" (\i -> ", strand " <> show i) selected <> ": " <> clearanceError cause

sweepResultToJson :: ClearanceResult -> Json
sweepResultToJson result = Object
  [ ("verdict", verdictToJson (clearanceVerdict result))
  , ("lowerBound", decimal (clearanceLowerBound result))
  , ("upperBound", decimal (clearanceUpperBound result))
  , ("witness", witnessToJson (clearanceWitness result))
  , ("splits", integral (clearanceSplits result))
  ]

verdictToJson :: ClearanceVerdict -> Json
verdictToJson Clear = String "clear"
verdictToJson Blocked = String "blocked"
verdictToJson Unresolved = String "unresolved"

bandToJson :: Passage.Band -> Json
bandToJson band = Object
  [ ("startBeat", decimal (Passage.startBeat band))
  , ("endBeat", decimal (Passage.endBeat band))
  , ("verdict", verdictToJson (Passage.verdict band))
  , ("lowerGap", decimal (Passage.lowerGap band))
  , ("upperGap", decimal (Passage.upperGap band))
  ]

witnessToJson :: ClearanceWitness -> Json
witnessToJson witness = Object
  [ ("beat", decimal (witnessTime witness))
  , ("key", keyToJson (witnessKey witness))
  , ("runnerCenter", v3ToJson (witnessRunnerCenter witness))
  , ("beadCenter", v3ToJson (witnessBeadCenter witness))
  , ("gap", decimal (witnessGap witness))
  ]

timingResultToJson :: TimingResult -> Json
timingResultToJson result = Object
  [ ("phase", decimal (timingPhase choice))
  , ("offsets", Array [Array [integral index, decimal dt] | (index, dt) <- timingStrands choice])
  , ("clearance", sweepResultToJson (timingClearance result))
  ]
 where
  choice = timingChoice result

retimingResultToJson :: R.RetimingResult -> Json
retimingResultToJson result = Object
  [ ("status", String status)
  , ("baseline", Array (map sweepResultToJson (R.retimingBaseline result)))
  , ("strands", Array (map reportToJson (R.retimingStrands result)))
  , ("plan", maybe Null planToJson (R.retimingPlan result))
  , ("verification", maybe Null (Array . map sweepResultToJson) (R.retimingVerification result))
  ]
 where
  status = case R.retimingStatus result of
    R.AlreadyClear -> "already-clear"
    R.Retimed -> "retimed"
    R.Impossible -> "impossible"
    R.Indeterminate -> "indeterminate"

  reportToJson report = Object
    [ ("strand", integral (R.reportStrand report))
    , ("editable", Boolean (R.reportEditable report))
    , ("trials", Array (map trialToJson (R.reportTrials report)))
    ]
  trialToJson trial = Object
    [ ("delay", decimal (R.trialDelay trial))
    , ("verdict", verdictToJson (R.trialVerdict trial))
    , ("path", integral (R.trialRoute trial))
    , ("clearance", sweepResultToJson (R.trialClearance trial))
    ]
  planToJson plan = Object
    [ ("score", scoreToJson (R.retimedScore plan))
    , ("changes", Array (map changeToJson (R.retimedChanges plan)))
    ]
  changeToJson change = Object
    [ ("strand", integral (R.changeStrand change))
    , ("from", decimal (R.changeFrom change))
    , ("to", decimal (R.changeTo change))
    ]
