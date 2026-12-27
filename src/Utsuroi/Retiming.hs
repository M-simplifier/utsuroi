-- | Find a small set of strand delay edits that clears fixed runner paths.
module Utsuroi.Retiming
  ( RetimingRequest (..)
  , StrandEdits (..)
  , RetimingError (..)
  , RetimingStatus (..)
  , RetimingResult (..)
  , RetimingPlan (..)
  , StrandChange (..)
  , StrandReport (..)
  , RetimingTrial (..)
  , retime
  ) where

import Control.Monad (foldM, unless)
import Data.Bifunctor (first)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.List (find, sortOn)
import qualified Data.List as List
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Set as Set
import Utsuroi (Beat, Score (offsets, strands))
import Utsuroi.Clearance

data RetimingRequest = RetimingRequest
  { retimingPaths :: [RunnerPath]
  , retimingEdits :: [StrandEdits]
  , retimingProtected :: [Int]  -- ^ Protected strands take precedence over edits.
  } deriving (Eq, Show)

data StrandEdits = StrandEdits
  { editStrand :: !Int
  , editDeltas :: [Beat]  -- ^ Signed changes from the score's delay. Zero is implicit.
  } deriving (Eq, Show)

data RetimingError
  = EmptyRetimingPaths
  | InvalidRetimingScore !String
  | InvalidEditableStrand !Int
  | InvalidProtectedStrand !Int
  | DuplicateEditableStrand !Int
  | DuplicateProtectedStrand !Int
  | InvalidStrandDelta !Int !Int  -- ^ Strand and candidate index.
  | RetimingSweepError !(Maybe Int) !Int !ClearanceError  -- ^ Strand (if scoped) and route index.
  deriving (Eq, Show)

data RetimingStatus
  = AlreadyClear   -- ^ The baseline clears every route.
  | Retimed        -- ^ Full verification passed and the edit cost is minimal.
  | Impossible     -- ^ Some strand is blocked at every available delay.
  | Indeterminate  -- ^ Feasibility, optimality or the full recheck remains unresolved.
  deriving (Eq, Show)

data RetimingResult = RetimingResult
  { retimingStatus :: !RetimingStatus
  , retimingBaseline :: [ClearanceResult]
  , retimingStrands :: [StrandReport]
  , retimingPlan :: !(Maybe RetimingPlan)  -- ^ Present when all routes passed a full sweep.
  , retimingVerification :: !(Maybe [ClearanceResult])
  } deriving (Eq, Show)

data RetimingPlan = RetimingPlan
  { retimedScore :: !Score
  , retimedChanges :: [StrandChange]
  } deriving (Eq, Show)

data StrandChange = StrandChange
  { changeStrand :: !Int
  , changeFrom :: !Beat
  , changeTo :: !Beat
  } deriving (Eq, Show)

data StrandReport = StrandReport
  { reportStrand :: !Int
  , reportEditable :: !Bool
  , reportTrials :: [RetimingTrial]  -- ^ Tested in order of increasing edit cost.
  } deriving (Eq, Show)

data RetimingTrial = RetimingTrial
  { trialDelay :: !Beat
  , trialVerdict :: !ClearanceVerdict
  , trialRoute :: !Int
  , trialClearance :: !ClearanceResult
  } deriving (Eq, Show)

-- | Minimize the number of changed strands, then the sum of absolute changes,
-- over the supplied delays. Each strand can be solved independently because
-- changing its delay only moves its own beads. A final full sweep verifies any
-- assembled proposal. 'Indeterminate' may carry a verified plan whose minimum
-- edit cost is still in question.
retime :: SweepOptions -> Score -> RetimingRequest -> Either RetimingError RetimingResult
retime options score request = do
  prepared <- first InvalidRetimingScore (prepareSweep score)
  paths <- maybe (Left EmptyRetimingPaths) Right (NonEmpty.nonEmpty (retimingPaths request))
  candidates <- foldM addEditable IntMap.empty (retimingEdits request)
  protected <- foldM addProtected IntSet.empty (retimingProtected request)
  let indexedPaths = NonEmpty.zip (0 :| [1..]) paths
      fullSweep compiled = checkPaths Nothing indexedPaths (sweepPrepared options compiled)
  baseline <- fullSweep prepared
  if allClear baseline
    then pure (result AlreadyClear baseline [] (Just (RetimingPlan score [])) (Just baseline))
    else do
      reports <- traverse (evaluateStrand prepared indexedPaths candidates protected) [0 .. strands score - 1]
      case traverse choose reports of
        Just chosen -> do
          let changes = [edit | (Just edit, _) <- chosen]
              proposal = applyChanges changes
              provenMinimum = all snd chosen
          verification <- if null changes
            then pure baseline
            else first InvalidRetimingScore (prepareSweep proposal) >>= fullSweep
          let verified = allClear verification
              plan = if verified then Just (RetimingPlan proposal changes) else Nothing
              status = if verified && provenMinimum then Retimed else Indeterminate
          pure (result status baseline reports plan (Just verification))
        Nothing ->
          let status = if any ruledOut reports then Impossible else Indeterminate
          in pure (result status baseline reports Nothing Nothing)
  where
    baseDelays = IntMap.fromList (offsets score)
    original index = IntMap.findWithDefault 0 index baseDelays
    validStrand index = 0 <= index && index < strands score

    addEditable known (StrandEdits index deltas) = do
      unless (validStrand index) (Left (InvalidEditableStrand index))
      unless (IntMap.notMember index known) (Left (DuplicateEditableStrand index))
      let old = original index
      delays <- traverse (uncurry (candidateDelay index old)) (zip [0..] deltas)
      let ranked = sortOn (\delay -> (effort old delay, delay)) (Set.toList (Set.fromList (old : delays)))
      pure (IntMap.insert index ranked known)

    addProtected known index = do
      unless (validStrand index) (Left (InvalidProtectedStrand index))
      unless (IntSet.notMember index known) (Left (DuplicateProtectedStrand index))
      pure (IntSet.insert index known)

    candidateDelay index old ordinal delta
      | -1000000 <= delay && delay <= 1000000 = Right delay
      | otherwise = Left (InvalidStrandDelta index ordinal)
      where
        delay = old + delta

    checkPaths strand indexedPaths sweepPath = traverse checkPath indexedPaths
      where
        checkPath (route, path) = first (RetimingSweepError strand route) (sweepPath path)

    evaluateStrand prepared indexedPaths candidates protected index = do
      let permitted = if IntSet.member index protected then Nothing else IntMap.lookup index candidates
          delays = maybe [original index] id permitted
      trials <- testDelays prepared indexedPaths index delays
      pure (StrandReport index (maybe False (const True) permitted) trials)

    testDelays _ _ _ [] = Right []
    testDelays prepared indexedPaths index (delay : rest) = do
      let override = if delay == original index then Nothing else Just delay
          sweepPath = sweepStrandPrepared options prepared index override
      checks <- checkPaths (Just index) indexedPaths sweepPath
      let (route, clearance) = limitingRoute checks
          verdict = clearanceVerdict clearance
          trial = RetimingTrial delay verdict route clearance
      if verdict == Clear
        then pure [trial]
        else (trial :) <$> testDelays prepared indexedPaths index rest

    choose report = do
      passing <- find ((== Clear) . trialVerdict) (reportTrials report)
      let index = reportStrand report
          old = original index
          new = trialDelay passing
          change = if old == new then Nothing else Just (StrandChange index old new)
          cheaper trial = trialVerdict trial == Unresolved && effort old (trialDelay trial) < effort old new
      pure (change, not (any cheaper (reportTrials report)))

    applyChanges changes = score {offsets = replacements ++ originalOffsets}
      where
        replacements = [(changeStrand change, changeTo change) | change <- changes, changeTo change /= 0]
        touched = IntSet.fromList (map changeStrand changes)
        originalOffsets = filter (\(index, _) -> IntSet.notMember index touched) (offsets score)
    ruledOut report = all ((== Blocked) . trialVerdict) (reportTrials report)
    allClear = all ((== Clear) . clearanceVerdict)
    result status baseline reports plan verification =
      RetimingResult status (NonEmpty.toList baseline) reports plan (NonEmpty.toList <$> verification)

-- Compare the exact difference of representable delays even when subtraction
-- in Double would round two distinct changes to the same cost.
effort :: Beat -> Beat -> Rational
effort old new = abs (toRational new - toRational old)

limitingRoute :: NonEmpty ClearanceResult -> (Int, ClearanceResult)
limitingRoute (start :| rest) = List.foldl' prefer (0, start) (zip [1..] rest)
  where
    prefer a b
      | priority (snd b) < priority (snd a) = b
      | otherwise = a
    priority :: ClearanceResult -> (Int, Double)
    priority clearance = case clearanceVerdict clearance of
      Blocked -> (0, clearanceUpperBound clearance)
      Unresolved -> (1, clearanceLowerBound clearance)
      Clear -> (2, clearanceLowerBound clearance)
