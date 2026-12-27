module Main (main) where

import Control.Monad (forM_, unless)
import Utsuroi (V3(..), dot, norm, scale, sub)
import Utsuroi.Polytope

type Point = (V3, Double)

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

identity :: Spin
identity = Spin 0 0 0 0

indices :: [Int]
indices = [0..599]

delta :: Point -> Point -> Double
delta (a,u) (b,v) = let d = sub a b in sqrt (dot d d + (u-v)*(u-v))

-- Separate plane rotations, applied to coordinates one plane at a time.
reference :: Spin -> Point -> Point
reference (Spin u v w l) (V3 x y z,d) =
  let turn a b t = (cos t*a - sin t*b, sin t*a + cos t*b)
      (x1,d1) = turn x d u
      (y1,z1) = turn y z v
      (z2,d2) = turn z1 d1 w
      (x2,y2) = turn x1 y1 l
  in (V3 x2 y2 z2,d2)

main :: IO ()
main = do
  let vs = [v | i <- indices, Just v <- [vertex120 identity i]]
      edge = (3-sqrt 5)/sqrt 8
      inside a b = delta a b < 1e-12
  check "stable cardinality" (length vs == 600 && vertex120 identity (-1) == Nothing && vertex120 identity 600 == Nothing)
  check "first vertex" (maybe False (inside (V3 (-(3+sqrt 5)/sqrt 32) (-1/sqrt 8) 0,-edge/2)) (vertex120 identity 0))
  check "last vertex" (maybe False (inside (V3 0 0 (1/sqrt 2),1/sqrt 2)) (vertex120 identity 599))
  forM_ vs $ \p@(xyz,w) -> do
    let ds = map (delta p) vs
    check "distinct and four incident edges" (length (filter (< edge+1e-12) ds) == 5 &&
      length (filter (\d -> abs (d-edge) < 1e-12) ds) == 4)
    check "unit sphere" (abs (dot xyz xyz + w*w - 1) < 1e-12)
  forM_ [identity,Spin 0.4 0.7 (-1.1) 3,Spin 0 0 pi 0,Spin 11 (-23) 5 15] $ \rot -> do
    let allPts = map (reference rot) vs
    check "rotation and order" (and [maybe False (inside p) (vertex120 rot i) | (i,p) <- zip indices allPts])
    forM_ [(0,0,0.25),(2,0.1,0.08),(1,-0.25,0.3),(3,0,2)] $ \(r,c,b) -> do
      let rows = slice120 rot r c b
          accumulate acc i p w s = Section i p w s:acc
          wanted = [i | (i,(_,w)) <- zip indices allPts, abs (w-c)<b]
      check "list agrees with strict fold" (rows == reverse (foldSlice120 accumulate [] rot r c b))
      check "slice membership" ([i | Section i _ _ _ <- rows] == wanted)
      forM_ rows $ \(Section i p w s) -> case vertex120 rot i of
        Just (base,h) -> check "local scale and section circle" (norm (sub p (scale r base)) < 1e-12 &&
          h == w && abs (s*s + ((w-c)/b)^ (2::Int) - 1) < 1e-12 && s > 0 && s <= 1)
        Nothing -> fail "lost id"
      let save xs i p h q k = (i,(p,h),(q,k)):xs
          chords = reverse (foldChords120 save [] identity rot c b)
          matches = [(i,p,q) | (i,(p@(_,h),q@(_,k))) <- zip indices (zip vs allPts),
                     min h k - c < b && max h k - c > negate b]
      check "clipped frame correspondence" (chords == matches)
  let crossing = foldChords120 (\n _ _ h _ k -> if h*k < 0 && min (abs h) (abs k) > 0.1 then n+1 else n)
                   (0::Int) identity (Spin 0 0 pi 0) 0 0.1
  check "both endpoints outside" (crossing > 0)
  let zeroes = [i | (i,(_,w)) <- zip indices vs, w == 0]
  check "exact tangency has no area" (not (null zeroes) && all (\(Section i _ _ _) -> notElem i zeroes)
         (slice120 identity 1 0.25 0.25))
  let bad = Spin 0 (0/0) 1 0
  check "bad inputs" (vertex120 bad 1 == Nothing && all null
    [slice120 identity 1 0 0,slice120 identity (-1) 0 0.2,slice120 bad 1 0 1,
     slice120 identity 1 (1/0) 1, slice120 identity 0 0 (0/0)])
  putStrLn "120-cell geometry, order, aperture, clipping and folds passed"
