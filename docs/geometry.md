# Animated curves, surfaces and ribbons

Use `Utsuroi.Geometry` to give a light a route, orient a decoration on an animated surface, or sweep a strip along a curve. Write the position formula in Haskell. The samplers evaluate it with first-order forward-mode automatic differentiation.

## Write a position and read its derivatives

```haskell
import Utsuroi (V3(..))
import Utsuroi.Geometry
import qualified Utsuroi.Phenomena as P

rail :: Curve
rail u beat = Point (3 * cos theta) (u + 0.2 * sin beat) (3 * sin theta)
  where theta = 2 * pi * (u + beat / 8)

sheet :: Surface
sheet u v beat = Point (2 * u) (0.3 * sin (4 * u + beat) * cos (3 * v)) (2 * v)

-- Reverse the rail parameter and delay its animation by half a beat.
turnedRail :: Curve
turnedRail = reparameterizeCurve (\u beat -> (1 - u, beat - 0.5)) rail

-- Translate and stretch the sheet in a world-space formula.
liftedSheet :: Surface
liftedSheet = warpSurface (\beat (Point x y z) -> Point x (y + sin beat) (1.5 * z)) sheet

-- Rate along the rail and movement of the rail both contribute to velocity.
lamp :: P.Phenomenon
lamp = P.mark (P.rootId "lamp") "light" (P.Window 0 8)
  (curveMotion turnedRail (\beat -> beat / 8))
  (const (P.Look 0.07 (P.Color 1 0.8 0.3) 1 0.7))
```

`sampleCurve rail 0.25 2` returns metres, metres per parameter unit, and metres per beat at a fixed parameter. `sampleSurface liftedSheet 0.25 0.5 2` returns both spatial partials and the time partial. Use `surfaceNormal` for a unit normal in increasing-`u` cross increasing-`v` order. For the flat equation `Point u 0 v`, this convention points in negative Y. Reverse one parameter to flip the orientation.

`Point` holds three `Jet` values in X, Y and Z order. The samplers seed `u`, `v` and `beat` as independent directions. A product carries the usual `a db + b da` derivative in each direction. Use numeric literals, `constant` for an existing `Double`, and `constantPoint` for an existing `V3`. For an external scalar function with a known derivative, lift the pair with `liftJet`. `curveMotion` and `surfaceMotion` seed the beat once, so they carry the derivative through the parameter path and the animated geometry together.

Choose a smooth formula wherever a tangent, normal or velocity is used. A branch on `jetValue` differentiates the selected branch and requires a smooth join for derivatives at the boundary. `(**)` has the real-power domain when the exponent varies. Use `(^)` with an integral exponent for polynomial terms. Direct samplers expose ordinary `Double` results, including nonfinite values at invalid arguments. `surfaceNormal` validates the point and its spatial partials.

## Travel by distance and sweep a strip

```haskell
circle :: Curve
circle u _ = Point (3 * cos u) 0 (3 * sin u)

ribbon :: Either GeometryError [(V3, V3)]
ribbon = do
  table <- buildArcTable 256 (0, 2 * pi) circle 0
  frames <- framesAlong Closed 128 (Just (V3 0 1 0)) table
  pure (map (ribbonSection 0.2 0) frames)
```

The arc table describes one beat of one curve over an increasing parameter interval. `arcLength` reports the sampled total in metres. Give `parameterAtDistance` a distance that grows linearly with elapsed time to follow the frozen curve at approximately constant speed. It clamps finite requests at the two endpoints. For repeated laps around a closed curve, wrap the distance before lookup. Moving curves require a fresh table for each beat where the distance distribution changes.

The integrator evaluates the speed at each cell endpoint and midpoint. Simpson's rule gives each cell's length. A monotone cubic within the cell uses the two endpoint speeds to interpolate distance. A fixed number of bisections then converts distance back to a parameter. Raise the table resolution when the curve turns or changes speed sharply. Narrow features can sit entirely between quadrature nodes, so compare resolutions when relying on a distance estimate. Arc length can remain well-defined when the derivative vanishes. An interior stationary interval gives its first parameter at the shared distance.

`framesAlong` places `count + 1` frames by approximate arc distance, including both endpoints. Give it an initial normal, or pass `Nothing` to start with the world axis least aligned with the initial tangent. An explicit seed that stays away from the tangent helps keep the orientation stable across animated snapshots. Each step moves the previous normal by the shortest rotation between the two tangent directions. The result is a right-handed frame ordered as tangent, normal and binormal.

Use `Open` for an interval or `Closed` for a loop. A closed loop requires endpoint positions within `1e-8` times the total length and unit tangents within `1e-7` of each other. It distributes the shortest residual rotation across the loop by distance and returns the first position and axes again at the final parameter. For animation, the shortest correction can change branch if the residual twist crosses half a turn. Choose a seam and seed suited to the range of shapes in the shot.

`ribbonSection` gives the two edge positions from a frame, half-width in metres, and twist in radians. Vary the width or twist along `sweepDistance`. When building a welded mesh from `Closed` frames, use the first row as the successor to the last distinct row. Match the edge parameters across the seam. A half-turn swaps the edge correspondence.

### Sampling costs and failures

| Operation | Work and storage |
| --- | --- |
| Build an arc table with `n` cells | `2n + 1` formula evaluations and `O(n)` memory |
| Look up a distance | `O(log n)` for the table search, then up to 36 bisections |
| Build a sweep with `m` segments | `m + 1` formula evaluations, `O(m log n)` table work, and `O(m)` output |

Both subdivision counts accept 1 through 65,536. Retain a table for repeated queries of a fixed shape. The bounds assume a bounded amount of work per formula evaluation.

`GeometryError` reports an invalid count, interval or beat, a nonfinite curve sample or length, and curves whose sampled arc length is zero. A parameter interval whose midpoint rounds to an endpoint needs a different scale or lower resolution. If a sampled sweep tangent is zero, split the sweep at the stationary point or use a regular parameterization. For nearly opposite consecutive tangents, increase the sweep's resolution or split the curve at the corner. If a closed seam fails, check the formula's endpoint positions and directions.

## Render Silk

```sh
cabal run silk -- silk.svg 2
cabal run silk -- silk.obj 2
```

[Silk](../examples/Silk.hs) winds three cambered ribbons around a trefoil that changes shape over twelve beats. The SVG shades the strips and lights fireflies driven by `surfaceMotion`. The OBJ contains three welded groups of quads in metres. Try beats `0`, `2`, and `8` to see the moving crossings and light pulses.
