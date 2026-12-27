module Main (main) where
import Control.Monad (unless, forM_)
import qualified Utsuroi.Layer as L
import Utsuroi.Signal
import Utsuroi.Trace

expect :: String -> Bool -> IO ()
expect desc p = unless p (fail desc)

main :: IO ()
main = do
  let ops = cpu :: Ops Double
  expect "hard edges" (map (envelope ops 1 0 0 3) [0,1,2,3] == [0,1,1,0])
  expect "negative cycle" (cycleAt ops 2 1 0.5 == 0.75)
  forM_ [-3,-1.25,0,0.5,1,1.25,3::Double] $ \t -> do
    expect "radians" (abs (sinAt pi (pi/2) t - cosAt pi 0 t) < 1e-12)
    expect "cycles" (wave 0.5 0.1 t == sinAt pi 0.1 t)
  expect "no cancellation of angular speed" (angleAt 0.000001 1000 (1000000::Float) == 1001)
  expect "smooth" (smooth ops 0 1 0.5 == 0.5 && smoothSlope ops 0 1 0.5 == 1.5)
  expect "overlap" (envelope ops 0 1 1 1 0.5 == 0.25)
  let branchless = ops { chooseLT = \_ _ _ _ -> error "unexpected dynamic branch" }
  forM_ [-3,0,0.125,0.5,0.75,1,1.125,2,3] $ \t -> do
    expect "positive ramp" (rampPositive branchless 0 1 t == ramp ops 0 1 t)
    expect "positive smooth" (smoothPositive branchless 0 1 t == smooth ops 0 1 t)
    expect "positive slope" (smoothSlopePositive branchless 0 1 t == smoothSlope ops 0 1 t)
    expect "positive cycle" (cycleAtPositive branchless 1 0.5 t == cycleAt ops 1 0.5 t)
    expect "positive envelope" (envelopePositive branchless 0 1 1 1 t == envelope ops 0 1 1 1 t)
    let native a b x = let u = max 0 (min 1 ((x-a)/(b-a))) in u*u*(3-2*u)
    expect "native smoothstep" (smoothPositiveWith native (-1) 3 t == smooth ops (-1) 3 t)
    expect "native envelope" (envelopePositiveWith native 0 1 1.25 2 t == envelope ops 0 1 1.25 2 t)
  forM_ [0,0.125,0.37,2.5::Double] $ \dt ->
    forM_ [-1,0,0.125,0.5,1,3,7,12.25,35] $ \time -> do
      let ps = burst 2 18 dt 1.5 time
      expect "direct seek" (map index ps == [i | i <- [0..17],let t=time-fromIntegral i*dt,t>=0,t<1.5])
      expect "stable IDs" (all (\p -> randomX p == scatter 2 (3*index p) && randomY p>=0 && randomZ p<1) ps)
  expect "sparse burst" (map index (burst 3 1000000000 1 1 (999999999::Double)) == [999999999])
  let xs = trailBy (\a b -> b-a<5) (2::Double) (1-) id [(1::Int,0),(2,1),(12,1.1),(13,1.5),(14,3)]
  expect "no teleport" (map (point . front) xs == [1,12] && map (width . back) xs == [0.5,0.25])
  let t = L.Times 1 2 (120::Float)
      a = L.base 'a'
      b = (L.base 'b') { L.priority = 1, L.clock = L.Beats, L.life = L.During 2 3 }
      c = (L.base 'c') { L.minimumQuality = L.High, L.essential = True }
      d = (L.base 'd') { L.clock = L.Ticks, L.life = L.During 100 120 }
      layers = [a,b,c,d]
      names n = map L.payload (L.plan t L.Low n layers)
  expect "painter order and admission" (names 0 == "c" && names 2 == "bc" && names 3 == "abc")
  expect "local time" (L.localTime t b == 0 && L.localTime t d == 20)
  expect "projection" (fmap L.payload (L.project (\_ ch -> Just [ch]) c) == Just "c")
  putStrLn "Shared signals, emitter seeks, breaks and essential layers passed."
