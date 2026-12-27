module Main (main) where
import Control.Monad (forM_,unless)
import Data.Either (isLeft)
import Utsuroi
import Utsuroi.Clearance
import Utsuroi.Passage

assert :: String -> Bool -> IO ()
assert tag ok = unless ok (fail tag)

main :: IO ()
main = do
  let circle = helix { strands=1, beads=1, height=0, spanRadius=1, core=0.25, period=4 }
      eye = RunnerPath 0.25 [Waypoint 0 (V3 1 0 0)]
      search = timingWindows defaultSweepOptions circle eye
  forM_ [GlobalPhase,StrandDelay 0,BeadDelay (Key 0 0)] $ \dial -> do
    bs <- either fail pure (search dial 0 4 10)
    assert "every phase covered" (case bs of
      [] -> False
      first:rest -> startBeat first == 0 && all (\(a,b) -> endBeat a == startBeat b)
        (zip bs rest) && foldl (\_ item -> endBeat item) 0 bs == 4)
    assert "five bands" (map verdict bs == [Blocked,Unresolved,Clear,Unresolved,Blocked])
    -- Exact distance on a unit circle to the fixed point (1,0,0).
    forM_ bs $ \band -> forM_ [0..128::Int] $ \i -> do
      let t = startBeat band + (endBeat band - startBeat band)*fromIntegral i/128
          gap = 2*abs (sin (pi*t/4)) - 0.5
      assert "contain analytic minimum" (lowerGap band <= gap && gap <= upperGap band)
      case verdict band of
        Clear -> assert "all pass" (gap > 0)
        Blocked -> assert "all touch" (gap <= 0)
        Unresolved -> pure ()
    assert "best covers half-turn" (maybe False (\b -> startBeat b < 2 && endBeat b > 2) (widestClear bs))
  assert "address even if delay zero" (isLeft (setDial (BeadDelay (Key 1 1)) 0 circle))
  assert "excessive depth" (isLeft (search GlobalPhase 0 2 15))
  let path = RunnerPath 0.47 [Waypoint 0 (V3 3.65 4 0.1), Waypoint 1.5 (V3 3.65 (-4) 0.1)]
      result p = clearanceVerdict <$> sweep defaultSweepOptions (bloom {phase=p}) path
  assert "dive first" (result 0 == Right Blocked)
  assert "dive after edit" (result 0.28 == Right Clear)
  putStrLn "Passage: three dials, analytic orbit and full moving flower passed."
