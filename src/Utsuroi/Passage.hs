-- | Inverse design. Bound whole intervals of timings against a swept path.
-- The dial is a production control, not time along the runner's trajectory.
module Utsuroi.Passage
  ( Dial(..), Band(..), timingWindows, setDial, widestClear ) where

import Data.Bifunctor (first)
import qualified Data.List as List
import Utsuroi
import Utsuroi.Clearance

-- | All settings are absolute, in beats. Other edits stay in effect.
data Dial = GlobalPhase | StrandDelay !Int | BeadDelay !Key deriving (Eq,Show)

-- | Every timing in this closed interval has minimum surface gap between
-- 'lowerGap' and 'upperGap'. Neighbouring bands share a boundary.
data Band = Band
  { startBeat :: !Beat, endBeat :: !Beat
  , verdict :: !ClearanceVerdict
  , lowerGap :: !Double, upperGap :: !Double
  } deriving (Eq,Show)

setDial :: Dial -> Beat -> Score -> Either String Score
setDial dial t s = do
  _ <- check s
  case dial of
    GlobalPhase -> check s { phase = t }
    StrandDelay i | good i -> check (delayStrand i t s)
    BeadDelay k@(Key i j) | good i && j >= 0 && j < beads s -> check (delayBead k t s)
    _ -> Left "unknown dial address"
  where good i = i >= 0 && i < strands s

-- | Search a continuous timing range. A frame sampled at the best timing
-- alone cannot establish that a human can also pass a little early or late.
-- The minimum gap is Lipschitz in the dial with constant 'speedBound'.
-- Hence one swept-path query at a midpoint can classify an entire interval.
-- Depth d requires at most 2^(d+1)-1 sweeps. Budget exhaustion preserves
-- uncertainty. Subject to the floating-point model of 'sweep'.
timingWindows :: SweepOptions -> Score -> RunnerPath -> Dial
              -> Beat -> Beat -> Int -> Either String [Band]
timingWindows opts s path dial a b depth
  | depth < 0 || depth > 14 = Left "depth must be in 0..14"
  | not (a < b) = Left "expected a strictly increasing timing range"
  | otherwise = do
      _ <- setDial dial a s
      _ <- setDial dial b s
      bands <- split depth a b
      pure (foldr coalesce [] bands)
  where
    tolerance = sweepMargin opts
    split d x y = do
      let m = x + (y-x)*0.5
      candidate <- setDial dial m s
      result <- first show (sweep opts candidate path)
      let slack = 64 * encodeFloat 1 (-52) * (1 + abs x + abs y)
          pad = speedBound s * (max (m-x) (y-m) + slack)
          lo = clearanceLowerBound result - pad
          hi = clearanceUpperBound result + pad
          label | lo > tolerance = Clear
                | hi <= tolerance = Blocked
                | otherwise = Unresolved
      if label == Unresolved && d > 0 && x < m && m < y
        then (++) <$> split (d-1) x m <*> split (d-1) m y
        else pure [Band x y label lo hi]
    coalesce l (r:rest) | verdict l == verdict r =
      Band (startBeat l) (endBeat r) (verdict l)
        (min (lowerGap l) (lowerGap r)) (max (upperGap l) (upperGap r)) : rest
    coalesce l rs = l : rs

-- | Prefer the largest verified continuous timing allowance, ties to the
-- first. For a cyclic dial, choose a search origin away from a desired gap.
widestClear :: [Band] -> Maybe Band
widestClear = List.foldl' choose Nothing
  where
    choose old x | verdict x /= Clear = old
    choose (Just y) x | width y >= width x = Just y
    choose _ x = Just x
    width band = endBeat band - startBeat band
