-- | Relate score beats to elapsed seconds, simulation ticks and audio
-- frames. Scheduling stays exact until a frame or a pose is requested.
module Utsuroi.Clock
  ( Clock, ClockError(..), clock
  , beatToSeconds, secondsToBeat
  , tickToSeconds, tickToBeat, tickAtOrAfterBeat
  , frameToSeconds, frameToBeat, secondsToFrame, beatToFrame
  , scoreAtTick, lightsAtTick, segmentsBetweenTicks
  , Event(..), Events, events, eventsBetween
  , Loop, LoopError(..), loop, loopPosition, loopWindows
  , Occurrence(..), loopEventsBetween
  ) where

import Control.Monad (foldM)
import qualified Data.Map.Strict as Map
import Data.Ratio ((%))
import Utsuroi (Bead, Pattern)
import qualified Utsuroi as U
import Utsuroi.Cue (Cue, Light)
import qualified Utsuroi.Cue as Cue

-- Each segment carries its beat, accumulated seconds and seconds per beat.
data Segment = Segment !Rational !Rational !Rational

data Clock = Clock
  { tickRate :: !Integer
  , frameRate :: !Integer
  , firstSegment :: !Segment
  , byBeat :: !(Map.Map Rational Segment)
  , bySeconds :: !(Map.Map Rational Segment)
  }

data ClockError
  = InvalidTickRate !Integer
  | InvalidFrameRate !Integer
  | InvalidInitialBpm !Rational
  | InvalidBpmAt !Rational !Rational
  | TempoBeatOrder !Rational !Rational -- ^ Previous and offending beat.
  deriving (Eq, Show)

-- | Ticks per second, frames per second, initial BPM and changes as
-- @(beat, BPM)@. Change beats must increase strictly from zero. The first
-- tempo extends before beat zero, and the last tempo extends indefinitely.
-- Both counters are relative to their shared zero in the score.
clock :: Integer -> Integer -> Rational -> [(Rational, Rational)]
      -> Either ClockError Clock
clock ticks frames initialBpm changes
  | ticks <= 0 = Left (InvalidTickRate ticks)
  | frames <= 0 = Left (InvalidFrameRate frames)
  | initialBpm <= 0 = Left (InvalidInitialBpm initialBpm)
  | otherwise = do
      (_, reversed) <- foldM addSegment (origin, []) changes
      let segments = reverse reversed
      pure Clock
        { tickRate = ticks, frameRate = frames, firstSegment = origin
        , byBeat = Map.fromDistinctAscList [(b, s) | s@(Segment b _ _) <- segments]
        , bySeconds = Map.fromDistinctAscList [(t, s) | s@(Segment _ t _) <- segments]
        }
  where
    origin = Segment 0 0 (60 / initialBpm)
    addSegment (Segment previousBeat previousTime pace, past) (beat, bpm)
      | beat <= previousBeat = Left (TempoBeatOrder previousBeat beat)
      | bpm <= 0 = Left (InvalidBpmAt beat bpm)
      | otherwise =
          let time = previousTime + (beat - previousBeat) * pace
              next = Segment beat time (60 / bpm)
          in Right (next, next : past)

-- | A tempo change is continuous in position and takes effect at its beat.
beatToSeconds :: Clock -> Rational -> Rational
beatToSeconds c beat = startTime + (beat - startBeat) * pace
  where
    Segment startBeat startTime pace =
      maybe (firstSegment c) snd (Map.lookupLE beat (byBeat c))

-- | The exact inverse of 'beatToSeconds'.
secondsToBeat :: Clock -> Rational -> Rational
secondsToBeat c time = startBeat + (time - startTime) / pace
  where
    Segment startBeat startTime pace =
      maybe (firstSegment c) snd (Map.lookupLE time (bySeconds c))

tickToSeconds, frameToSeconds :: Clock -> Integer -> Rational
tickToSeconds c tick = tick % tickRate c
frameToSeconds c frame = frame % frameRate c

tickToBeat, frameToBeat :: Clock -> Integer -> Rational
tickToBeat c = secondsToBeat c . tickToSeconds c
frameToBeat c = secondsToBeat c . frameToSeconds c

-- | The first tick whose instant is at or after this beat.
tickAtOrAfterBeat :: Clock -> Rational -> Integer
tickAtOrAfterBeat c beat = ceiling (beatToSeconds c beat * fromInteger (tickRate c))

-- | Nearest frame to this time, with exact half ties rounded to even.
secondsToFrame :: Clock -> Rational -> Integer
secondsToFrame c time = round (time * fromInteger (frameRate c))

-- | Project the absolute beat to a frame exactly once.
beatToFrame :: Clock -> Rational -> Integer
beatToFrame c = secondsToFrame c . beatToSeconds c

-- | Sample the compiled score at the given tick. Its beat is converted
-- to the geometry API's 'Double' for this call.
scoreAtTick :: Clock -> Pattern -> Integer -> [Bead]
scoreAtTick c pattern' tick = U.frame pattern' (fromRational (tickToBeat c tick))

lightsAtTick :: Clock -> Cue -> Integer -> [Light]
lightsAtTick c cue tick = Cue.lights cue (fromRational (tickToBeat c tick))

-- | Same-key chords for the solid portion of @[fromTick,toTick)@.
-- The exclusive live endpoint is a limit. See 'Cue.activeSegments'.
segmentsBetweenTicks :: Clock -> Cue -> Integer -> Integer -> [(Bead, Bead)]
segmentsBetweenTicks c cue fromTick toTick =
  Cue.activeSegments cue (toBeat fromTick) (toBeat toTick)
  where toBeat = fromRational . tickToBeat c

-- | A point event at an exact time in seconds on the track's timeline.
data Event a = Event
  { eventSeconds :: !Rational
  , eventValue :: a
  } deriving (Eq, Show)

newtype Events a = Events (Map.Map Rational [a])

-- | Index a finite event list. Times may be in any order. Simultaneous
-- events retain their input order and multiplicity.
events :: [Event a] -> Events a
events rows = Events (Map.fromListWith (++)
  [(time, [value]) | Event time value <- reverse rows])

-- | Events in @[from,to)@, in time order. Empty and backwards windows
-- yield no events. Adjacent forward windows deliver each event in their
-- union exactly once.
eventsBetween :: Events a -> Rational -> Rational -> [Event a]
eventsBetween (Events index) from to =
  [Event time value | (time, values) <- Map.toAscList (within from to index), value <- values]

within :: Rational -> Rational -> Map.Map Rational a -> Map.Map Rational a
within from to = Map.takeWhileAntitone (< to) . Map.dropWhileAntitone (< from)

data Loop a = Loop !Rational !Rational !(Events a)

data LoopError = InvalidLoopInterval !Rational !Rational
  deriving (Eq, Show)

-- | Repeat the exact seconds interval @[start,end)@. Only events in that
-- interval recur. A source event at @end@ is outside the loop.
loop :: Rational -> Rational -> Events a -> Either LoopError (Loop a)
loop start end (Events index)
  | end <= start = Left (InvalidLoopInterval start end)
  | otherwise = Right (Loop start (end - start) (Events (within start end index)))

-- | Return the iteration and the source time within the loop. Iteration
-- zero starts at the source start. Seeking before it gives a negative
-- iteration. The exact seam belongs to the incoming iteration.
loopPosition :: Loop a -> Rational -> (Integer, Rational)
loopPosition (Loop start duration _) time = (cycleIndex, time - shift)
  where
    cycleIndex = floor ((time - start) / duration)
    shift = fromInteger cycleIndex * duration

-- | Split an unwrapped window into @(iteration, sourceFrom, sourceTo)@
-- spans. Sample each span independently to handle a collision step that
-- crosses the loop seam.
loopWindows :: Loop a -> Rational -> Rational -> [(Integer, Rational, Rational)]
loopWindows source@(Loop start duration _) from to
  | from >= to = []
  | otherwise =
      [(i, max start (from - shift), min (start + duration) (to - shift))
      | i <- [firstCycle .. lastCycle], let shift = fromInteger i * duration]
  where
    firstCycle = fst (loopPosition source from)
    lastCycle = ceiling ((to - start) / duration) - 1

data Occurrence a = Occurrence
  { occurrenceCycle :: !Integer
  , occurrenceEvent :: !(Event a) -- ^ The timestamp is in unwrapped seconds.
  } deriving (Eq, Show)

-- | Repeating events in @[from,to)@. Results include every occurrence in a
-- window spanning several iterations. A backwards seek emits nothing.
loopEventsBetween :: Loop a -> Rational -> Rational -> [Occurrence a]
loopEventsBetween source@(Loop _ duration track@(Events index)) from to
  | Map.null index = []
  | otherwise =
      [Occurrence i (Event (time + fromInteger i * duration) value)
      | (i, a, b) <- loopWindows source from to
      , Event time value <- eventsBetween track a b]
