module Main (main) where

import Control.Monad (forM_, unless)
import Data.List (isSubsequenceOf)
import Utsuroi
import qualified Utsuroi.Array as A
import Utsuroi.Contact
import Utsuroi.Cue

assert :: String -> Bool -> IO ()
assert message valid = unless valid (fail message)

zero :: V3
zero = V3 0 0 0

-- Brute force clipped detection. Deliberately bypass all spatial pruning.
reference :: Cue -> Beat -> Beat -> Double -> V3 -> V3 -> [Key]
reference q a b r p h = case interval q a b of
  Nothing -> []
  Just (lo,hi) ->
    let at t = let u = (t-a)/(b-a) in add (scale (1-u) p) (scale u h)
    in [key x | (x,y) <- activeSegments q a b,
         swept (r+radius x) (sub (at lo) (center x)) (sub (at hi) (center y))]

compareIndex :: Cue -> IO ()
compareIndex q = do
  let cases = [(-1,0),(0,0.001),(0.01,1.25),(0.23,0.24),(10.9,11.5),
               (11,12),(3.78125,3.78126)] ++
              [(a,a+1/60) | i <- [0..72::Int],let a = fromIntegral i/7]
  forM_ cases $ \(a,b) -> do
    let pairs = activeSegments q a b
        near = candidateSegments q a b zero 0.5
    assert "stable order" (isSubsequenceOf near pairs)
    let test p h r = assert ("index mismatch " ++ show (a,b,p,h,r))
          (contacts q a b r p h == reference q a b r p h)
    test zero zero 0
    test (V3 2 1 3) (V3 2 0 3) 0.39
    test (V3 10 1 0.125) (V3 (-11) 0 1) 0.125
    unless (null pairs) $ do
      let i = mod (floor (abs a * 7411)) (length pairs)
          (x,y) = pairs !! i
      test (center x) (center y) 0.125
      test (add (center x) (V3 0 0.125 0)) (center x) 0.15

main :: IO ()
main = do
  let pos x = V3 x 0 0
      top x = V3 x 1 0
  assert "half open" (swept 1 (pos 1) (pos 2) && not (swept 1 (pos 2) (pos 1)))
  assert "interior" (swept 0 (pos (-2)) (pos 1) && swept 1 (pos 2) (pos 0.99))
  assert "stationary" (swept 0 zero zero && not (swept 0 zero (pos (1/0))) &&
                       not (swept 0 (pos 1) (pos 1)) && not (swept (-1) zero zero))
  assert "tangency" (swept 1 (top (-1)) (top 1) && not (swept 1 (top 1) (top 0)))
  assert "dynamic range" (and [swept r (pos (2*r)) zero &&
                   not (swept r (pos (2*r)) (pos r)) | r <- [1e-300,1e300]])
  let k = Key 7 3
  dotShape <- either fail pure (A.arrange [(k,zero,0.125)])
  pulse <- either fail pure (arrayCue dotShape Solid 0 0 0.25 0)
  assert "born after reset" (loopContacts pulse 4 3.5 4.5 0 (pos (-1)) (pos 1) == [k])
  assert "end excluded" (null (loopContacts pulse 4 3.5 4 0 (pos (-1)) zero))
  assert "clip runner" (null (loopContacts pulse 4 3 4.25 0 (pos (-1)) (pos 1)))
  assert "multiple cycles" (loopContacts pulse 4 (-4) 5 0 zero zero == replicate 3 k)
  assert "invalid loops" (null (loopContacts pulse 0 0 1 0 zero zero))
  line <- either fail pure (A.line 500 0.12 (pos (-20)) (pos 20))
  static <- either fail pure (arrayCue line Solid 0 0.5 11 1)
  compareIndex static
  assert "cull distant tube" (length (candidateSegments static 2 2.01 zero 0.1) < 50)
  fan <- either fail pure (A.fan 8 32 0.2 1 12 (2*pi) >>= A.move (pos 1) (pos 0.7) (top 1) (-1.6))
  rotating <- either fail pure (arrayCue fan Solid 0.25 0.5 11 1)
  compareIndex rotating
  forM_ [helix,bloom,torus,orbit] $ \s -> do
    let edited = delayStrand 1 0.5 (delayBead (Key 1 13) 0.125 s)
        extreme = edited {phase=986512.6,period=0.0125,turns=63.625}
    forM_ [s,edited,extreme] $ \v -> do
      q <- either fail pure (cue v Solid 0.125 0.25 10.875 1)
      compareIndex q
      assert "cull empty frame" (null (candidateSegments q 1 1.00001 (pos 200000) 1))
      p <- either fail pure (compile v)
      forM_ [-1e6,0,0.23,9.5,1e6] $ \t -> do
        assert "single and batch agree" (all (\b -> lookupBead p (key b) t == Just b) (frame p t))
        assert "row order" (concatMap (\i -> strandFrame p i t) [0..strands v-1] == frame p t)
        case strandAtDelay p 1 0.75 of
          Nothing -> fail "override unavailable"
          Just (allAt,oneAt) -> do
            let full = filter (\b -> case key b of Key i _ -> i == 1) (sample (delayStrand 1 0.75 v) t)
            assert "row override" (allAt t == full && all (\b -> oneAt (key b) t == Just b) full)
            assert "different strand" (oneAt (Key 0 0) t == Nothing && null (allAt (1/0)))
  let many = bloom {strands=10000,beads=6}
      chosen = Key 4321 3
  p <- either fail pure (compile (delayStrand 4321 0.5 many))
  assert "ten thousand petals" (lookupBead p chosen 1 == atKey many chosen 0.5 &&
    lookupBead p (Key 4322 3) 1 == atKey many (Key 4322 3) 1 && length (frame p 1) == 60000)
  putStrLn "Swept contacts, clipped loops, spatial pruning and compiled score parity passed."
