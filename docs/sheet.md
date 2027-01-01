# Ride a dot on a moving surface

At beat zero, mark a dot at the origin of a wave. A quarter of a beat later the dot could be half a metre farther along, or nearly half a metre lower. Both waves have exactly the same shape at every instant.

Run [the example](../examples/Sheet.hs) from the source directory with `runghc -XGHC2021 -isrc examples/Sheet.hs`. It compares these two descriptions in the middle of the strip.

| Surface | Position of the original dot at beat 0.25 | Velocity at the origin at beat 0 |
| --- | --- | --- |
| Height at each fixed XZ, `sin (x-2*t)` | (0, −0.4794, 0) | (0, −2, 0) |
| Moving dots, `(u+2*t, sin u, v)` | (0.5, 0, 0) | (2, 0, 0) |

At fixed XZ the height agrees in both descriptions. The normal component of the velocity also agrees. The tangential movement tells you which dot to carry along. The distinction comes up in [Fournier and Reeves' description of moving water particles](https://ohiostate.pressbooks.pub/app/uploads/sites/45/2017/09/fournier-reeves.pdf).

## Query a height field

~~~haskell
import qualified Utsuroi.Signal as U
import qualified Utsuroi.Sheet as S

h :: Floating a => U.Ops a -> a -> a -> a -> a
h ops t x z = U.envelopePositive ops (-4) 1 1 4 z * sin (x-2*t)

drawHeight :: Float -> Float -> Float -> Float
drawHeight = h U.cpu

probe :: Double -> Double -> Double -> Maybe S.Support
probe = S.heightAt (h S.jetOps)
~~~

Use `h shaderOps` with a typed shader's scalar operations. Supply the same time, origin and coordinates to both paths. Large offsets can lose precision in Float. Keep the formula local to the patch. Treat the rendered particles as samples of the analytic surface. Discrete triangles between samples can deviate from it.

`heightAt` evaluates the formula once using [forward derivatives](geometry.md). `S.unpack <$> probe t x z` returns the height, upward unit normal and material velocity as plain triples and a scalar. The velocity is in metres per beat for a beat clock, or metres per second when the formula takes seconds. The two horizontal components are zero. The height derivative while walking also depends on the slope.

For periodic animation, `U.cycleAtPositive` uses the right derivative at a wrap. Make both value and slope meet there. Clamps have zero slope at their endpoints. `S.minWith` and `S.maxWith` select the first argument on ties. Branch derivatives describe the selected side. A sharp corner has no unique physical slope. Use finite inputs and smooth joins.

## Follow a point that moves sideways

~~~haskell
slide :: Floating a => a -> a -> a -> (a,a,a)
slide t u v = (u + 2*t, sin u, v)

ride :: Double -> Double -> (Double,Double) -> (Double,Double) -> Maybe S.Support
ride now later xz seed = do
  let sheet = S.parametric slide
  p <- S.locateXZ sheet 1e-7 now xz seed
  S.atUV sheet later (S.uv p)
~~~

1. Draw dots with `slide t u v`. Give each dot a stable pair `(u,v)`.
2. To board, find a point beneath the desired XZ. Seed the solve with a nearby UV on the intended patch. Check the returned UV, height and slope against the allowed region. A faded edge at height zero still defines a surface.
3. To ride, keep that UV. Subtract the old `S.position` from the new one for the exact displacement between samples. To walk, query the new XZ after the host applies motion. Resolve obstructions and decide when to detach in the host. [Celeste and TowerFall](https://www.maddymakesgames.com/articles/celeste_and_towerfall_physics/) give a useful account of carrying and pushing.

## What can fail

A height field takes a direct path. Horizontal motion requires a local inverse. [Bowles' GDC talk](https://media.gdcvault.com/gdc2016/Presentations/Bowles_Huw_Fixed%20Point%20Iteration.pdf) shows how displacement affects wave queries. Here the two horizontal derivatives are already available, so `locateXZ` solves the two-by-two Newton system. It scales the two columns separately, keeps the sign of the projected determinant at accepted samples and only accepts a smaller XZ residual. The bound is eight corrections, with at most five trials each. The positive tolerance measures Euclidean XZ error in metres. It does not bound height error on a steep slope.

As [Toth explains](https://www.cs.drexel.edu/~deb39/Classes/CS586/Papers/p171-toth.pdf), local Newton iteration needs a good initial guess. This implementation does no interval search. It can miss a root or find a different layer on a fold. The formula must be safe at trial points outside the patch. A bad seed, singular projection or exhausted step budget can return `Nothing`. All support queries reject nonfinite output, degenerate tangents and near-vertical planes.

A query describes a single instant. A wave at `sin (pi*t)^2` crosses height 0.5 twice between beats 0 and 1. Checking just the endpoints misses both crossings. Use a separate time-of-impact test for fast motion. [Recent work on continuous collision detection](https://www.alexandremercieraubin.com/Work/papers/RealTimeTriSDFCCD/) illustrates this distinction for triangle and signed distance geometry.

## 日本語で試す

[作例](../examples/Sheet.hs)の二つの波は、どの時刻に眺めても同じ形です。最初に原点にいた光の粒を目で追ってみてください。片方はその場で沈み、もう片方は乗っている人を前に運びます。

上下に動く面は `heightAt` で足元の高さ・上向きの単位法線・速度をまとめて読めます。横にも動く面は、乗るときに `locateXZ` で足元の点の座標を探し、乗っている間は同じ座標を `atUV` に渡します。折り重なった面のどこに乗せるか、縁を越えたか、二つの時刻の間にぶつかったかは、作品側で決めます。
