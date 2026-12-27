{-# LANGUAGE BangPatterns #-}
-- ghc -O2 -rtsopts -XGHC2021 -isrc examples/Measure.hs -o measure
-- ./measure +RTS -T
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (forM_)
import Data.Foldable qualified as F
import Data.List (sort)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (allocated_bytes, getRTSStats, getRTSStatsEnabled)
import System.Mem (performGC)
import Text.Printf (printf)
import Utsuroi
import Utsuroi.Contact (contacts, swept)
import qualified Utsuroi.Cue as C

-- Force each coordinate, key and radius without constructing a display list.
readBead :: Bead -> Double
readBead (Bead (Key i j) (V3 x y z) r (V3 u v w)) =
  x + 2*y + 3*z + r + 4*u + 5*v + 6*w + fromIntegral (i+j)
{-# INLINE readBead #-}

measure :: String -> Int -> (Beat -> Double) -> IO ()
measure name n f = do
  stats <- getRTSStatsEnabled
  let loops = max 8 (div 1200000 n)
      run !k !acc | k == 0 = acc
                  | otherwise = run (k-1) (acc + f (fromIntegral k / 60))
      allocated = if stats then toInteger . allocated_bytes <$> getRTSStats else pure 0
      trial offset = do
        performGC
        a <- allocated
        t <- getMonotonicTimeNSec
        value <- evaluate (run (loops+offset) 0)
        u <- getMonotonicTimeNSec
        performGC
        b <- allocated
        let frames = fromIntegral (loops+offset) :: Double
        pure (fromIntegral (u-t)/frames/1000, fromIntegral (b-a)/frames :: Double, value)
  _ <- evaluate (run (3 :: Int) 0)
  first@(_,_,checkSum) <- trial 0
  next <- mapM trial [1,2]
  let (micros,bytes,_) = sort (first:next) !! 1
  printf "%-14s %6d %9.2f %8.2f %8.2f  %.13g\n" name n micros
    (micros * 1000 / fromIntegral n) (bytes / fromIntegral n) checkSum

main :: IO ()
main = do
  putStrLn "query           count  us/frame  ns/core   B/core  checksum"
  forM_ [helix,bloom,torus,orbit,delayStrand 3 0.5 bloom {beads=128},
         delayBead (Key 2 15) 0.125 orbit {strands=64,beads=256}] $ \s -> do
    p <- either fail pure (compile s)
    measure (show (form s)) (strands s * beads s) $ \t ->
      F.foldl' (\acc b -> acc + readBead b) 0 (frame p t)
  let s = delayStrand 3 0.5 bloom {beads=128}
      n = strands s * beads s
  q <- either fail pure (C.cue s C.Solid 0 0 100000 0)
  measure "lights" n $ \t ->
    F.foldl' (\acc b -> acc + C.intensity b * readBead (C.body b)) 0 (C.lights q t)
  measure "segments" n $ \t ->
    F.foldl' (\acc (a,b) -> acc + readBead a + readBead b) 0 (C.activeSegments q t (t+1/60))
  let start = V3 3.25 0 0.1
      end = V3 3.25 (-0.1) 0.1
      size = 0.27
      brute t = [key a | (a,b) <- C.activeSegments q t (t+1/60),
                  swept (size+radius a) (sub start (center a)) (sub end (center b))]
      fast t = contacts q t (t+1/60) size start end
      hits = fromIntegral . length
  measure "all contacts" n (hits . brute)
  measure "spatial index" n (hits . fast)
