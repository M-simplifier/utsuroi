-- Run from the source root with runghc -XGHC2021 -isrc examples/Sheet.hs
module Main (main) where

import Utsuroi (V3 (..))
import qualified Utsuroi.Sheet as S
import qualified Utsuroi.Signal as U

amplitude :: Fractional a => U.Ops a -> a -> a
amplitude ops = U.envelopePositive ops (-4) 1 1 4

-- The pattern moves two metres per beat. Each dot stays at its XZ.
standing :: Floating a => U.Ops a -> a -> a -> a -> a
standing ops t x z = amplitude ops z * sin (x-2*t)

-- Same shape at every beat. Each dot travels with the pattern.
sliding :: Floating a => U.Ops a -> a -> a -> a -> (a,a,a)
sliding ops t u v = (u+2*t, amplitude ops v * sin u, v)

main :: IO ()
main = do
  let sheet = S.parametric (sliding S.jetOps)
      t = 0.25
      require = maybe (fail "No support at this point") pure
  first <- require (S.locateXZ sheet 1e-8 0 (0,0) (0,0))
  here <- require (S.heightAt (standing S.jetOps) t 0 0)
  passing <- require (S.locateXZ sheet 1e-8 t (0,0) (S.uv first))
  carried <- require (S.atUV sheet t (S.uv first))
  let (u,v) = S.uv first
      (x,y,z) = sliding U.cpu t u v
  putStrLn "Two dots at the same place now have different velocities."
  print (S.position here, S.velocity here)
  print (S.position passing, S.velocity passing)
  putStrLn "The original sliding dot has taken its passenger along."
  print (S.position carried, V3 x y z)
