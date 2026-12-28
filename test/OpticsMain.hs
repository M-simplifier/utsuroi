module Main (main) where

import Control.Monad (forM_, unless)
import Data.Ratio ((%))
import Utsuroi.Optics (grid, iridescence, line, stripe)
import Utsuroi.Signal (Ops(..), cpu)

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

-- Both arms are forced, as in a shader select. A hidden divide by zero
-- would throw for Rational even when the other arm is chosen.
exact :: Ops Rational
exact = Ops (max 0 . min 1) (\x -> x - fromInteger (floor x)) select
  where select x y a b = a `seq` b `seq` if x < y then a else b

-- Clip one explicit interval at a time, without folding or reducing phase.
reference :: Rational -> Rational -> Rational -> Rational
reference t spanWidth x
  | w == 0 = if abs x < t/2 then 1 else 0
  | otherwise = max 0 (min (t/2) (x+w/2) - max (-t/2) (x-w/2)) / w
  where w = abs spanWidth

repeated :: Rational -> Rational -> Rational -> Rational
repeated t w x
  | t >= 1 = 1
  | otherwise = sum [reference t w (x - fromInteger i) | i <- [start..end]]
  where
    start = floor (x - abs w/2)
    end   = ceiling (x + abs w/2)

coverage :: IO ()
coverage = do
  forM_ (map (% 8) [-1..9]) $ \t ->
    forM_ (map (% 8) [-9,-1,0,1,2,3,5,6,7,8,9,11,15,16,17,23,24,33,82]) $ \w ->
      forM_ (map (% 16) [-33..33]) $ \x -> do
        let label = show (t,w,x)
            a = line exact t w x
            b = stripe exact t w x
        check ("line " ++ label) (a == reference t w x)
        check ("stripe " ++ label) (b == repeated t w x)
        check ("period " ++ label) (b == stripe exact t w (x+1))
        let fp = stripe cpu (fromRational t) (fromRational w) (fromRational x) :: Float
        check ("Float " ++ label) (abs (fp - fromRational b) < 3e-7)
  check "one thin stroke" (line exact 0.01 1 0 == 0.01)
  check "grid union" (grid exact (0.5,0.25) (1,2) (0.2,0.9) == 0.625)
  check "one full axis" (grid exact (0.05,1) (2,0) (0.4,0.5) == 1)
  check "many periods" (stripe cpu 0.125 1000000 (-0.18) == (0.125 :: Float))
  check "very narrow footprint at edge"
    (line cpu 0.25 1e-9 0.125 == (0.5 :: Float)
     && stripe cpu 0.25 1e-9 0.125 == (0.5 :: Float))
  check "tiny unit duty" (stripe cpu 1 1e-9 0.5 == (1 :: Float))
  check "thin line across a negative phase"
    (stripe cpu 1e-9 2e-9 (-1e-10) == (0.5 :: Float))
  -- Summing adjacent pixels must recover the average across the whole row.
  forM_ [1,7,23,61] $ \n -> do
    let step = 13 / fromInteger n
        total x = sum [stripe exact (1/17) step (x + (fromInteger i+0.5)*step)
                      | i <- [0..n-1]]
    forM_ [0,1/19,-2/11] $ \x ->
      check "conservation across a pan" (total x == fromInteger n/17)

-- Independent numerical quadrature of the three point waves.
waveMean :: Double -> Double -> Double
waveMean w phase = sum [0.5 + 0.5 * cos (2*pi*(phase+w*((fromIntegral i+0.5)/n-0.5)))
                       | i <- [0..steps-1]] / n
  where
    steps = 8192 :: Int
    n = fromIntegral steps

colour :: IO ()
colour = do
  forM_ [-1.5,-0.01,0,0.000001,0.4,1,1.35,2,3.8] $ \w ->
    forM_ [-0.83,0,1/3,0.425,2/3,15.3] $ \x -> do
      let (r,g,b) = iridescence cpu w x
          expected = map (waveMean w) [x,x-1/3,x-2/3]
          actual = [r,g,b]
      check ("colour " ++ show (w,x))
        (and (zipWith (\u v -> abs (u-v) < 2e-8) actual expected)
          && abs (r+g+b-1.5) < 1e-14 && all (\v -> v>=0 && v<=1) actual)
  forM_ [1,2,65,1000000] $ \w ->
    check "no residual hue" (iridescence cpu (w :: Float) 0.178 == (0.5,0.5,0.5))

main :: IO ()
main = do
  coverage
  colour
  putStrLn "Optics: 14003 exact boxes, sweep conservation and colour quadrature passed."
