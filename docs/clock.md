# Synchronize cues with game ticks and audio frames

With `Utsuroi.Clock`, give each clock a shared origin and ask for any
position directly. A retry at the same elapsed tick samples the same
pose. A pause, a seek and a tempo change require no replay of earlier
ticks.

```hs
import qualified Utsuroi as U
import qualified Utsuroi.Clock as Clock
import qualified Utsuroi.Cue as Cue

main :: IO ()
main = do
  timing <- either (fail . show) pure (Clock.clock 120 48000 128 [(4, 80)])
  let flower = U.delayStrand 2 0.5 U.bloom
  showing <- either fail pure (Cue.cue flower Cue.Solid 4 1 2 1)
  let lights = Clock.lightsAtTick timing showing 225
      chords = Clock.segmentsBetweenTicks timing showing 225 226
  print (Clock.tickToBeat timing 225, length lights, length chords)
```

Tick 225 falls exactly at beat 4, when the flower becomes solid and the
tempo switches from 128 to 80 BPM. The clock keeps beats and seconds as
`Rational` and looks up the applicable segment in either direction. Use
`tickToBeat` or `frameToBeat` for another beat-based API, then convert to
`Double` at the geometry call. The score and cue retain their documented
beat range, and geometry uses floating-point precision at cue boundaries.

Subtract the host's starting tick or frame before converting. Both
counters, beat zero and elapsed second zero refer to the same chosen
instant. The initial BPM covers negative elapsed times for a count-in.
Tempo changes must have positive BPM and strictly increasing positive
beat positions. The final tempo continues after the last change.

`segmentsBetweenTicks` applies `Cue.activeSegments` over the mapped
beat interval. The exclusive live endpoint is a limit of the chord.
Use `Cue.interval` with the same beat endpoints when a collision query
needs the clipped time interval.

## Deliver events across steps, seeks and loop wraps

Create an event track with `Clock.events`. For a marker at an authored
beat, store `Clock.Event (Clock.beatToSeconds timing beat) marker`.
For a marker with a rendered frame, use `Clock.frameToSeconds`.
Query `eventsBetween track start end` with consecutive half-open
elapsed-time windows. A marker exactly at a shared boundary goes in
the incoming window. Simultaneous markers keep their input order.
An equal or backwards window is empty. After a seek, sample the
destination and start a new window there. Query a larger forward window
when you want all intervening events delivered.

Create a repeating range with `Clock.loop start end track`. A source
marker at the end is outside the range. `loopEventsBetween` returns
unwrapped timestamps with their iteration numbers. `loopPosition` maps
an unwrapped time to its iteration and source time, so seeking a pose
needs one lookup. The source start is iteration zero. The same mapping
continues into negative iterations before that start. Use `loopWindows`
to split a step at each seam before sampling source collision chords.

## Use the frame offsets from Aya

Aya 0.5.0's `aya-score inspect PROJECT.aya` gives effective BPM in
`tempos`, including any conductor synchronization anchors. Use the BPM
of the beat-zero entry as `clock`'s initial tempo and the remaining
entries as its changes. Preserve decimal and fraction-string times as
exact rationals. `beatToFrame` uses Aya's nearest-frame rounding
with ties to even. Look up the absolute frame before subtracting the
export start frame. [Aya's conductor implementation](https://github.com/M-simplifier/aya-daw/blob/v0.5.0/src/Aya/Conductor.hs)

For `aya-score loop`, take the `sampleRate`, `startFrame`, `lengthFrames`
and `markers[].offsetFrame` from the manifest. Use zero as the source
start for the file, `frameToSeconds timing lengthFrames` as its exclusive
end and `frameToSeconds timing offsetFrame` for each marker. Convert
source seconds back to project beats with
`secondsToBeat timing (frameToSeconds timing startFrame + sourceSeconds)`.
The `beats` entries list integer beat landmarks. To recover fractional
beats and tempo changes throughout the period, retain the effective
tempo map from `inspect`. [Aya's loop manifest](https://github.com/M-simplifier/aya-daw/blob/v0.5.0/docs/loop.en.md)

For `aya-score export`, the `markers[].offsetFrame` entries with
`inFile == true` are relative to the beginning of the WAV.
`markers[].frame` counts from project zero. `selection.startOffsetFrame`
identifies the selected start within a file with additional lead-in.
The manifest's frame position is the authority for triggering a visual
event on a rendered sample. Its original authored beat can be up to
half a sample away. [Aya's export marker fields](https://github.com/M-simplifier/aya-daw/blob/v0.5.0/docs/export.md)

The [runnable example](../examples/Clock.hs) uses a note-free timing plan
with a 48 kHz frame rate, initial 128 BPM and a change to 80 BPM at
beat 4. Aya placed a loop over beats `[7/24, 6)`. The loop starts at
project frame 6,562, lasts 155,438 frames and contains two markers.

| Marker | Project beat | Offset in the loop |
| --- | ---: | ---: |
| Open | 7/24 | 0 |
| Change | 4 | 83,438 |

Tick interval `[388,389)` in file time crosses the first seam. The
example returns one `Open` at unwrapped frame 155,438 in iteration 1.
It then seeks to `Change` in that iteration and samples the flower
at project beat 4.

```sh
runghc -XGHC2021 -isrc examples/Clock.hs
```

The host owns pauses, playback offsets, device latency and any drift
between physical devices. The calculations here map positions on the
nominal timeline. Use the actual played-frame position for audio-led
visuals. Per-track timing transformations and DSP effect history stay
with the rendered audio.
