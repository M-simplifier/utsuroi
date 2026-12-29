-- ghc -O1 -XGHC2021 -isrc examples/Wave.hs -o wave
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (forM, unless)
import Data.List (sort)
import GHC.Clock (getMonotonicTimeNSec)
import Text.Printf (printf)
import Utsuroi (V3(..), add, sub)
import Utsuroi.Contact (swept)
import Utsuroi.Wave qualified as W

-- Three linear tracks per tick. The first follows the moving aperture.
centre :: Double -> V3
centre t = V3 (9*cos (2*pi*t)) (6*sin (2*pi*t)) 0

pose :: Double -> W.Pose
pose t = W.Pose (add (centre t) (V3 0 0 (25-50*t))) (0.37*t) (2*sin t) (-18)

type Search = W.Wave -> W.Pose -> W.Pose -> Double -> V3 -> V3 -> Int

every, nearby :: Search
every w a b body x y =
  let visit n _ p q r = if swept (body+r) (sub x p) (sub y q) then n+1 else n
  in W.foldChords visit 0 w a b
nearby w a b body x y = length (W.contacts w a b body x y)

-- Vary the starting tick each run. Force the sum of all hit counts.
trial :: Search -> W.Wave -> Int -> Int
trial search w offset = sum
  [ search w (pose t) (pose u) 0.45 (track t) (track u)
  | i <- [offset .. offset+119]
  , let tick = i `mod` 120
        t = fromIntegral tick / 120
        u = fromIntegral (tick+1) / 120
  , track <- [centre, const (V3 0 0 0), const (V3 0 32 0)] ]
{-# NOINLINE trial #-}

measure :: W.Wave -> Int -> Search -> IO Double
measure w expected search = do
  samples <- forM [1..5] $ \i -> do
    start <- getMonotonicTimeNSec
    hits <- evaluate (trial search w i)
    end <- getMonotonicTimeNSec
    unless (hits == expected) (fail "different hit counts")
    pure (fromIntegral (end-start) / 360000)
  case sort samples of
    (_:_:median:_) -> pure median
    _ -> fail "missing samples"

main :: IO ()
main = do
  w <- either fail pure (W.wave 48 1.25 0.65 4)
  print (W.count w, W.outerRadius w)
  baseline <- evaluate (trial every w 0)
  warm <- evaluate (trial nearby w 0)
  unless (warm == baseline) (fail "warmup disagrees")
  full <- measure w baseline every
  pruned <- measure w baseline nearby
  printf "Median elapsed microseconds per query: all %.3f, selected %.3f\n" full pruned
