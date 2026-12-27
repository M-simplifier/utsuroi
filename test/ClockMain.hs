module Main (main) where

import Control.Monad (forM_, unless)
import Data.List (sortOn)
import Data.Ratio ((%))
import qualified Utsuroi as U
import Utsuroi.Clock
import qualified Utsuroi.Cue as Cue

assert :: String -> Bool -> IO ()
assert label ok = unless ok (fail label)

equal :: (Eq a, Show a) => String -> a -> a -> IO ()
equal label expected actual =
  assert (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)
    (expected == actual)

check :: Show e => Either e a -> IO a
check = either (fail . show) pure

main :: IO ()
main = do
  rejectedInputs
  tempoLaws
  windows
  loopLaws
  ayaPlan
  cueAtTicks
  putStrLn "Exact tempo, random seek, event windows, loop seams and cue integration passed."

rejectedInputs :: IO ()
rejectedInputs = do
  equal "reject zero tick rate" (Left (InvalidTickRate 0)) (() <$ clock 0 48000 120 [])
  equal "reject negative frame rate" (Left (InvalidFrameRate (-1)))
    (() <$ clock 120 (-1) 120 [])
  equal "reject zero initial tempo" (Left (InvalidInitialBpm 0))
    (() <$ clock 120 48000 0 [])
  equal "reject negative tempo change" (Left (InvalidBpmAt 3 (-60)))
    (() <$ clock 120 48000 120 [(3, -60)])
  forM_ [0, -1] $ \b ->
    equal "reject first change at or before origin" (Left (TempoBeatOrder 0 b))
      (() <$ clock 120 48000 120 [(b, 100)])
  forM_ [2, 1] $ \b ->
    equal "reject duplicate or out-of-order change" (Left (TempoBeatOrder 2 b))
      (() <$ clock 120 48000 120 [(2, 108), (b, 100)])
  let empty = events ([] :: [Event ()])
  forM_ [1, 0] $ \end ->
    equal "reject empty or backwards loop" (Left (InvalidLoopInterval 1 end))
      (() <$ loop 1 end empty)

tempoLaws :: IO ()
tempoLaws = do
  let cases = [(137, []), (120, [(4, 80), (8, 160)]),
               (93%2, [(1%3, 440%3), (17%9, 91), (11, 91)])]
  forM_ cases $ \(initial, changes) -> do
    c <- check (clock 120 48000 initial changes)
    let fractions = [n % d | n <- [-40 .. 100], d <- [1, 3, 9, 23]]
        probes = fractions ++ map fst changes ++ [10^(18 :: Int) + 2%3]
    forM_ probes $ \b -> do
      let t = beatToSeconds c b
      equal "tempo integration vs sum of spans" (referenceSeconds initial changes b) t
      equal "beat-second-beat" b (secondsToBeat c t)
      let tick = tickAtOrAfterBeat c b
      assert "ceiling tick brackets beat" (tickToBeat c (tick - 1) < b && tickToBeat c tick >= b)
    forM_ fractions $ \t -> do
      equal "second-beat-second" t (beatToSeconds c (secondsToBeat c t))
      let frame = secondsToFrame c t
      assert "nearer audio frame" (abs (frameToSeconds c frame - t) <= 1%96000)
    forM_ [-1000001, -1, 0, 1, 239, 240, 241, 601, 10^(21 :: Int)] $ \tick ->
      equal "120 Hz ticks align with every 400th 48 kHz frame"
        (tickToBeat c tick) (frameToBeat c (400 * tick))

referenceSeconds :: Rational -> [(Rational, Rational)] -> Rational -> Rational
referenceSeconds initial changes b
  | b < 0 = b * 60 / initial
  | otherwise = sum
      [max 0 (min b finish - start) * 60 / bpm
      | ((start, bpm), finish) <- zip ((0, initial) : changes) (map fst changes ++ [b])]

windows :: IO ()
windows = do
  let a = Event 0 "first"
      b = Event 1 "simultaneous A"
      c = Event 1 "simultaneous B"
      d = Event 2 "exclusive end"
      track = events [b, d, c, a, b]
  equal "include start and preserve equal-time input order and duplicates"
    [a, b, c, b] (eventsBetween track 0 2)
  equal "end belongs to incoming window" [d] (eventsBetween track 2 3)
  equal "partition at event time" (eventsBetween track 0 3)
    (eventsBetween track 0 1 ++ eventsBetween track 1 3)
  equal "empty event window" [] (eventsBetween track 1 1)
  equal "backwards seek" [] (eventsBetween track 3 0)

loopLaws :: IO ()
loopLaws = do
  let start = 2%3
      end = 7%3
      duration = end - start
      marks = [Event end "end", Event (start + 1%2) "half", Event start "open",
               Event (start + 1%2) "another", Event 0 "outside"]
      points = [n % 6 | n <- [-20 .. 30]]
  l <- check (loop start end (events marks))
  forM_ points $ \a -> do
    let (i, source) = loopPosition l a
    assert "seek stays in the source loop" (start <= source && source < end)
    equal "seek reprojects exactly" a (source + fromInteger i * duration)
    forM_ points $ \b -> do
      let found = loopEventsBetween l a b
          spans = loopWindows l a b
          reference = sortOn (eventSeconds . occurrenceEvent)
            [Occurrence iteration (Event observed value)
            | iteration <- [-8 .. 8], Event t value <- marks
            , start <= t, t < end
            , let observed = t + fromInteger iteration * duration
            , a <= observed, observed < b]
      equal "loop events agree with expanded copies" reference found
      equal "partition at arbitrary time" found
        (loopEventsBetween l a ((a+b)/2) ++ loopEventsBetween l ((a+b)/2) b)
      equal "loop source windows cover precisely the elapsed duration"
        (max 0 (b - a)) (sum [stop - begin | (_, begin, stop) <- spans])
      assert "loop source windows have valid endpoints"
        (all (\(_, begin, stop) -> start <= begin && begin < stop && stop <= end) spans)
  equal "split source span at seam" [(0, end - 1%6, end), (1, start, start + 1%6)]
    (loopWindows l (end - 1%6) (end + 1%6))
  equal "seam belongs to incoming cycle" (1, start) (loopPosition l end)
  let far = 10^(20 :: Int)
      seek = start + fromInteger far * duration
  equal "direct seek after many periods" (far, start) (loopPosition l seek)
  equal "no reset replay after distant seek" [Occurrence far (Event seek "open")]
    (loopEventsBetween l seek (seek + 1%3))
  empty <- check (loop start end (events ([] :: [Event ()])))
  equal "empty loop over many turns" [] (loopEventsBetween empty (-seek) seek)

ayaPlan :: IO ()
ayaPlan = do
  -- The inspected effective tempos include the anchor at beat 2.
  anchored <- check (clock 120 48000 100 [(2, 120), (4, 80)])
  equal "Aya effective tempos match conductor marker frames"
    [28800, 57600, 105600] (map (beatToFrame anchored) [1, 2, 4])
  c <- check (clock 120 48000 128 [(4, 80)])
  -- Aya 0.5.0 inspect + loop (plan only), using three markers and zero notes.
  let manifestStart = 6562
      manifestLength = 155438
      markerOffsets = [(0, "Open"), (83438, "Change")]
      seconds = frameToSeconds c
  equal "Aya ties to even" manifestStart (beatToFrame c (7%24))
  equal "the other half-tie rounds up to even" 6564 (secondsToFrame c (13127%96000))
  equal "negative half-tie" (-2) (secondsToFrame c (-3%96000))
  equal "Aya manifest ranges use absolute frame positions" manifestLength
    (beatToFrame c 6 - beatToFrame c (7%24))
  equal "Aya manifest offset is observed frame minus start" [0, 83438]
    [beatToFrame c beat - manifestStart | beat <- [7%24, 4]]
  let track = events [Event (seconds offset) name | (offset, name) <- markerOffsets]
  l <- check (loop 0 (seconds manifestLength) track)
  equal "one simulation step straddles the audio seam" [Occurrence 1 (Event (seconds manifestLength) "Open")]
    (loopEventsBetween l (tickToSeconds c 388) (tickToSeconds c 389))
  let seekFrame = 9 * manifestLength + 83438
      (iteration, sourceTime) = loopPosition l (seconds seekFrame)
  equal "audio loop uses exported frame length" 9 iteration
  equal "source beat is at the rendered marker" 4
    (secondsToBeat c (seconds manifestStart + sourceTime))

cueAtTicks :: IO ()
cueAtTicks = do
  c <- check (clock 120 48000 120 [(4, 80)])
  let score = U.delayStrand 2 0.5 U.bloom
  p <- check (U.compile score)
  q <- check (Cue.cue score Cue.Solid 4 1 2 1)
  equal "score at a random tick" (U.frame p 5) (scoreAtTick c p 330)
  equal "telegraph at tick" [Cue.Forecast] (stages (lightsAtTick c q 200))
  equal "onset at tempo change" [Cue.Live] (stages (lightsAtTick c q 240))
  equal "at exclusive live end" [Cue.Afterglow] (stages (lightsAtTick c q 420))
  equal "no chord before onset" [] (segmentsBetweenTicks c q 239 240)
  equal "no chord after live end" [] (segmentsBetweenTicks c q 420 421)
  brief <- check (Cue.cue score Cue.Solid (4+1/512) 0 (1/1024) 0)
  let chords = segmentsBetweenTicks c brief 240 241
  equal "short live interval between ticks" (U.strands score * U.beads score) (length chords)
  assert "same-key endpoints" (all (\(a,b) -> U.key a == U.key b) chords)
  equal "no sweep when seeking backwards" [] (segmentsBetweenTicks c brief 241 240)
  where
    stages [] = []
    stages (light:_) = [Cue.stage light]
