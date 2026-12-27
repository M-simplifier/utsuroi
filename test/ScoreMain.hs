module Main (main) where

import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import Utsuroi
import Utsuroi.Cue

assert :: String -> Bool -> IO ()
assert label ok = unless ok (fail label)

main :: IO ()
main = do
  assert "helix starts at +X, base" (fmap center (atKey helix (Key 0 0) 0) == Just (V3 4 (-7) 0))
  assert "turn at quarter period" (maybe False (\b -> norm (sub (center b) (V3 0 (-7) 4)) < 1e-12)
    (atKey helix (Key 0 0) 2))
  assert "invalid inputs" (all (isLeft . compile)
    [helix { beads = 0 }, helix { core = 0/0 }, bloom { phase = 1/0 },
     bloom { pins = [(Key 0 0,1),(Key 0 0,2)] }, orbit { offsets = [(-1,0)] }])
  forM_ [helix,bloom,torus,orbit] $ \s -> do
    let k = Key 1 5
        marked = delayBead k 0.125 (delayStrand 1 0.5 s)
        local = delayBead k 0.125 s
        other = filter ((/= k) . key)
    assert "individual edit" (other (sample local 1) == other (sample s 1))
    assert "delay sum" (atKey marked k 1 == atKey s k 0.375)
    forM_ [-2.5,0,0.75,7.5] $ \t -> do
      let xs = sample marked t
      assert "count" (length xs == strands s * beads s)
      forM_ (zip xs (sample marked (t+period s))) $ \(a,b) ->
        assert "period" (key a == key b && norm (sub (center a) (center b)) < 1e-10)
      let h = 0.00001
      forM_ (zip xs (segments marked (t-h) (t+h))) $ \(m,(u,v)) -> do
        let d f = scale (0.5/h) (sub (f v) (f u))
        assert "derivative" (norm (sub (d center) (velocity m)) < 1e-7)
        assert "speed" (norm (velocity m) <= speedBound s + 1e-10)
        assert "curvature" (norm (d velocity) <= accelerationBound s + 1e-7)
  q <- either fail pure (cue helix Solid 1 1 1 1)
  decoration <- either fail pure (cue helix Decorative 1 0 1 0)
  assert "timeline" (map (stageAt q) [-1,0,1,2,3] == [Nothing,Just Forecast,Just Live,Just Afterglow,Nothing])
  assert "short exposure" (interval q 0 3 == Just (1,2) && activeSegments q 0 3 == segments helix 0 1)
  assert "half open" (null (activeSegments q 2 3) && null (activeSegments q 0 1))
  assert "decoration" (not (any solid (lights decoration 1)) && null (activeSegments decoration 0 3))
  putStrLn "Geometry, derivatives, bounds, stable edits and activation passed."
