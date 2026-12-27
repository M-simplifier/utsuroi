-- | Generate the timing plate on the public page with the actual library.
-- ghc -O2 -isrc examples/Passage.hs -o passage
module Main (main) where

import Data.List (intercalate)
import Utsuroi
import Utsuroi.Clearance
import Utsuroi.Passage

path :: RunnerPath
path = RunnerPath 0.47 [Waypoint 0 (V3 3.65 4 0.1), Waypoint 1.5 (V3 3.65 (-4) 0.1)]

main :: IO ()
main = do
  let cfg = defaultSweepOptions { sweepTolerance = 0.0005 }
      render band = "[" ++ intercalate "," [show (startBeat band), show (endBeat band),
        show (show (verdict band)), show (lowerGap band), show (upperGap band)] ++ "]"
  bands <- either fail pure (timingWindows cfg bloom path GlobalPhase 0 1 7)
  putStrLn ("[" ++ intercalate "," (map render bands) ++ "]")
