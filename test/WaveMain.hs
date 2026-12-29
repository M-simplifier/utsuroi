module Main (main) where

import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import Data.List (isSubsequenceOf)
import Utsuroi (Key(..), V3(..), add, dot, scale, sub)
import Utsuroi.Contact (swept)
import Utsuroi.Wave

type Chord = (Key,V3,V3,Double)

collect :: [Chord] -> Key -> V3 -> V3 -> Double -> [Chord]
collect xs k p q r = (k,p,q,r) : xs

allChords :: Wave -> Pose -> Pose -> [Chord]
allChords w a b = reverse (foldChords collect [] w a b)

check :: String -> Bool -> IO ()
check what ok = unless ok (fail what)

-- Independent of the candidate selector. Compare keys and ordering,
-- including all simultaneous hits along the entire step.
compareAll :: Wave -> Pose -> Pose -> Double -> V3 -> V3 -> IO Int
compareAll w a b body p q = do
  let full = allChords w a b
      nearby = reverse (foldCandidates collect [] w a b body p q)
      expected = [k | (k,x,y,r) <- full, swept (body+r) (sub p x) (sub q y)]
      result = contacts w a b body p q
      label = show (a,b,body,p,q)
  check ("candidate order or geometry " ++ label) (nearby `isSubsequenceOf` full)
  check ("different contacts " ++ label) (result == expected)
  pure (length nearby)

zero :: V3
zero = V3 0 0 0

edgeCases :: IO ()
edgeCases = do
  let invalid = [wave 0 1 1 0, wave 1 0 1 0, wave 1 1 (-1) 0,
                 wave 5 0.001 1 999, wave 2 1 1 (0/0), wave 1 1 1 (1/0)]
  check "invalid wave" (all isLeft invalid)
  w <- either fail pure (wave 1 1 0.5 3.5)
  let p = Pose zero 0 0 0
      z h = V3 4 0 h
      hit = contacts w p p 0.5
      k = Key 0 0
  check "open end" (null (hit (z 2) (z 1)))
  check "closed start" (hit (z 1) (z 2) == [k])
  check "instant tangency" (k `elem` hit (V3 5 0 (-2)) (V3 5 0 2))
  check "through between samples" (k `elem` hit (z 100) (z (-100)))
  check "zero radius" (contacts w p p 0 (z 0) (z 0) == [k])
  check "invalid input" (null (contacts w p p (-1) zero zero) &&
                         null (hit (z (0/0)) zero) &&
                         null (allChords w (Pose zero (1/0) 0 0) p))
  check "radius" (outerRadius w == 4.5 && clearRadius w p p > 3.499999)
  let halfTurn = Pose zero pi 0 0
  check "closing diameter" (clearRadius w p halfTurn == 0 &&
                            length (contacts w p halfTurn 0 zero zero) == count w)
  _ <- compareAll w p halfTurn 0 zero zero
  _ <- compareAll w p p 0.65 (z 0) (z 0)
  check "seam includes last key" (Key 0 (count w - 1) `elem` contacts w p p 0.65 (z 0) (z 0))
  pure ()

-- The runner moves with the opening, straight ahead or high above it.
-- This is a geometric example. Input, body dynamics and timing belong to
-- the host. The same 120 steps are also searched without culling.
crossing :: IO ()
crossing = do
  w <- either fail pure (wave 48 1.25 0.65 4)
  let centre t = V3 (9*cos (2*pi*t)) (6*sin (2*pi*t)) 0
      pose t = Pose (add (centre t) (V3 0 0 (25-50*t))) (0.37*t) (2*sin t) (-18)
      path = [fromIntegral i / 120 | i <- [0..120::Int]]
      steps = zip path (drop 1 path)
      radius = 0.45
      hits f = [contacts w (pose t) (pose u) radius (f t) (f u) | (t,u) <- steps]
      follows = hits centre
      straight = hits (const zero)
      high = hits (const (V3 0 32 0))
      checkStep (t,u) = do
        let a = pose t
            b = pose u
        check "inner bound" (clearRadius w a b > 3.99)
        n <- compareAll w a b radius (centre t) (centre u)
        m <- compareAll w a b radius zero zero
        k <- compareAll w a b radius (V3 0 32 0) (V3 0 32 0)
        pure (n+m+k)
  check "route through opening" (all null follows)
  check "straight path crosses a core" (any (not . null) straight)
  check "high path crosses a core" (any (not . null) high)
  visited <- sum <$> mapM checkStep steps
  let full = count w * 3 * length steps
  check "too many candidates" (visited * 100 < full)
  putStrLn ("Wave: " ++ show (count w) ++ " cores, " ++ show visited ++ "/" ++ show full
            ++ " candidates, contact steps " ++ show (map (length . filter (not . null)) [follows,straight,high]))

-- Minimum squared XY distance to the moving axis along a chord.
minimumXY :: V3 -> V3 -> Double
minimumXY (V3 x y _) (V3 u v _) =
  let p = V3 x y 0
      d = V3 (u-x) (v-y) 0
      t = if dot d d == 0 then 0 else max 0 (min 1 (-dot p d / dot d d))
      m = add p (scale t d)
  in dot m m

stress :: IO ()
stress = do
  w <- either fail pure (wave 9 0.75 0.31 1)
  let at t turn = Pose (V3 (cos t) (sin (3*t)) (4*cos (0.1*t))) turn (3*cos t) (6*sin (2*t))
      trials = [0..199 :: Int]
  forM_ trials $ \i -> do
    let t = 0.31 * fromIntegral i
        turn = if i `mod` 7 == 0 then 1e6 else 0.8*t
        dt = if even i then 0.01 else 0.88
        a@(Pose origin _ _ _) = at t turn
        b@(Pose target _ _ _) = at (t+dt) (turn - dt)
        chords = allChords w a b
        gap = clearRadius w a b
        outside (_,p,q,r) = gap == 0 || minimumXY (sub p origin) (sub q target) >= (gap+r)*(gap+r)
        pos x = V3 (8*sin (7*x)) (6*cos (2*x)) (3*cos x)
    check "stable complete keys" (length chords == count w)
    check "overstated clearance" (all outside chords)
    _ <- compareAll w a b 0.4 (pos t) (pos (t+dt))
    -- A deliberately short segment through one chosen moving core.
    case drop ((i*83) `mod` count w) chords of
      (_,p,q,_):_ -> do
        _ <- compareAll w a b 0 (add p (V3 0 0 3)) (add q (V3 0 0 (-3)))
        pure ()
      [] -> fail "missing stable key"

main :: IO ()
main = edgeCases >> crossing >> stress
