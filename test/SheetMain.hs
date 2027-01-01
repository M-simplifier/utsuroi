module Main (main) where

import Control.Monad (forM_, unless)
import Data.Maybe (isNothing)
import Utsuroi (V3 (..), dot, norm, scale, sub)
import qualified Utsuroi.Geometry as G
import qualified Utsuroi.Sheet as S
import qualified Utsuroi.Signal as U

main :: IO ()
main = do
  sameShape
  signals
  material
  inverseChecks
  putStrLn "Sheet: height, clock, seams, material motion and local inverse passed."

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

get :: Maybe a -> IO a
get = maybe (fail "missing support") pure

near :: Double -> Double -> Bool
near x y = abs (x-y) < 1e-8

nearV :: V3 -> V3 -> Bool
nearV a b = norm (sub a b) < 1e-8

-- Identical geometry at every instant, different transport.
sameShape :: IO ()
sameShape = do
  let graph t x _ = sin (x-2*t)
      slide = S.parametric (\t u v -> (u+2*t,sin u,v))
  forM_ [-2,-0.5,0,0.125,1,2] $ \t -> do
    let u = 0.3
        x = u+2*t
        n = scale (1 / sqrt (1+cos u*cos u)) (V3 (negate (cos u)) 1 0)
    a <- get (S.heightAt graph t x 4)
    b <- get (S.locateXZ slide 1e-10 t (x,4) (-1,7))
    check "shape" (nearV (S.position a) (S.position b) && nearV (S.normal a) n && nearV (S.normal b) n)
    check "graph" (S.uv a == (x,4) && nearV (S.velocity a) (V3 0 (-2*cos u) 0))
    check "carried" (nearV (S.velocity b) (V3 2 0 0))
    check "same normal speed" (near (dot n (S.velocity b)) (dot n (S.velocity a)))
    c <- get (S.atUV slide (t+0.25) (S.uv b))
    check "hold material label" (nearV (sub (S.position c) (S.position b)) (V3 0.5 0 0))

signals :: IO ()
signals = do
  let h ops t x z = U.envelopePositive ops (-2) 1 1 2 x *
                     S.maxWith ops (-1) (S.minWith ops 2 z) *
                     sin (2*pi*U.cycleAtPositive ops 4 0 t)
  forM_ [-4,-3.5,-1,0,0.5,4] $ \t ->
    forM_ [-3,-2,-1.5,-1,0,1,1.5,2,3] $ \x ->
      forM_ [-2,-0.4,0.5,3] $ \z -> do
        p <- get (S.heightAt (h S.jetOps) t x z)
        let (y,(_,ny,_),(vx,vy,vz)) = S.unpack p
            f = h U.cpu
            dt = 1e-5
            dy = (f (t+dt) x z - f (t-dt) x z)/(2*dt)
        check "signal values" (near y (f t x z) && ny > 0 && vx == 0 && vz == 0)
        check "wrapped slope" (near vy dy)
        check "flat ends" (abs x < 2 || S.normal p == V3 0 1 0)
  p <- get (S.heightAt (\t _ _ -> S.minWith S.jetOps (3*t) (4*t)) 0 0 0)
  check "tie" (S.velocity p == V3 0 3 0)

material :: IO ()
material = do
  let orbit t u v =
        let a = u+0.4*v-1.2*t
        in (u+0.31*cos a, 0.31*sin a+0.1*v, v+0.17*sin (a+v))
      sheet = S.parametric orbit
      point t u v = case orbit t u v of (x,y,z) -> V3 x y z
      d f t = scale 50000 (sub (f (t+1e-5)) (f (t-1e-5)))
  forM_ [0..1023 :: Int] $ \i -> do
    let t = fromIntegral i / 120
        u = 4*sin (9*t)
        v = 6*cos (7*t)
        xyz@(V3 x _ z) = point t u v
        context = " at " ++ show i
    p <- get (S.locateXZ sheet 1e-10 t (x,z) (x,z))
    let (a,b) = S.uv p
        n@(V3 _ ny _) = S.normal p
    check ("inverse" ++ context) (near a u && near b v && nearV (S.position p) xyz)
    check ("up" ++ context) (ny > 0 && near (norm n) 1)
    check ("tangents" ++ context)
      (near (dot n (d (\q -> point t q v) u)) 0 && near (dot n (d (point t u) v)) 0)
    check ("velocity" ++ context) (nearV (S.velocity p) (d (\q -> point q u v) t))

inverseChecks :: IO ()
inverseChecks = do
  let foldX = S.parametric (\_ u v -> (u*u,u,v))
      at x seed = S.locateXZ foldX 1e-10 0 (x,0) (seed,0)
      flat = S.parametric (\_ u v -> (u,2,v))
      bad = [0/0,1/0,-1/0]
  forM_ [-0.1,0.1] $ \seed -> do
    p <- get (at 1 seed)
    check "backtrack on seeded branch" (near (S.height p) (signum seed))
  check "singular even at exact target" (isNothing (at 0 0))
  check "no root" (isNothing (at (-1) 1))
  check "vertical" (isNothing (S.atUV foldX 0 (0,0)))
  let scaled = S.parametric (\_ u v -> (1e-150*v,4,1e150*u))
  q <- get (S.locateXZ scaled 1e-12 0 (1,2) (0,0))
  check "swapped unequal units" (nearV (S.position q) (V3 1 4 2) && S.normal q == V3 0 1 0)
  check "unusable derivative" (isNothing (S.heightAt (\t _ _ -> sqrt t) 0 0 0))
  check "singular XZ columns" (isNothing (S.locateXZ (S.parametric (\_ u v -> (u+v,u,v*1e-15))) 1e-5 0 (0,0) (0,0)))
  forM_ (0:(-1):bad) $ \tol -> check "tolerance" (isNothing (S.locateXZ flat tol 0 (0,0) (0,0)))
  forM_ bad $ \b -> do
    check "time" (isNothing (S.atUV flat b (0,0)))
    check "target" (isNothing (S.locateXZ flat 1e-4 0 (0,b) (0,0)))
    check "seed" (isNothing (S.locateXZ flat 1e-4 0 (0,0) (b,0)))
    check "height" (isNothing (S.heightAt (\_ _ _ -> G.constant b) 0 0 0))
