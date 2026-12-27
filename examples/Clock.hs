module Main (main) where

import System.Exit (die)
import qualified Utsuroi as U
import qualified Utsuroi.Clock as Clock
import qualified Utsuroi.Cue as Cue

main :: IO ()
main = do
  timing <- either (die . show) pure (Clock.clock 120 48000 128 [(4, 80)])
  let flower = U.delayStrand 2 0.5 U.bloom
  showing <- either die pure (Cue.cue flower Cue.Solid 4 1 2 1)
  let lights = Clock.lightsAtTick timing showing 225
      chords = Clock.segmentsBetweenTicks timing showing 225 226
  print (Clock.tickToBeat timing 225, length lights, length chords)

  -- Selected fields from the plan of a synthetic Aya loop.
  let startFrame = 6562
      lengthFrames = 155438
      markers = [(0, "Open"), (83438, "Change")]
      seconds = Clock.frameToSeconds timing
      track = Clock.events [Clock.Event (seconds offset) name | (offset, name) <- markers]
  playback <- either (die . show) pure (Clock.loop 0 (seconds lengthFrames) track)

  -- Tick 388 to 389 straddles the first wrap. Emit the incoming Open once.
  let tick = Clock.tickToSeconds timing
      asFrame (Clock.Occurrence iteration (Clock.Event t name)) =
        (iteration, Clock.secondsToFrame timing t, name)
  print (map asFrame (Clock.loopEventsBetween playback (tick 388) (tick 389)))

  -- Seek to Change in the second iteration and read the corresponding pose.
  let (_, localSeconds) = Clock.loopPosition playback (seconds (lengthFrames + 83438))
      projectSeconds = seconds startFrame + localSeconds
      scoreBeat = Clock.secondsToBeat timing projectSeconds
  print (scoreBeat, length (Cue.lights showing (fromRational scoreBeat)))
