# Shaping a current with Utsuroi.Flow

Use `Utsuroi.Flow` to steer leaves, spray and sparks through an authored 3D
current. Give a vortex a centre, rotation axis, radius and speed. Add a
background wind and a timed gust, then follow the resulting motion from any
beat. The same flow supplies local velocity, vorticity and acceleration.
Coordinates are right-handed with Y up. Distances are in metres and time is
in beats.

## Draw the tide and its rising embers

[Tide Threads](../examples/Flow.hs) pulls blue-green tracers over a trough and
crest. Amber embers rise through the crest and cool to coral. The tracers
take their velocity straight from the flow. The embers carry momentum and
gradually turn into the current through drag.

From the checkout, write both kinds of particle at 97 uniformly spaced beats.

```sh
runghc -XGHC2021 -isrc examples/Flow.hs > tide.json
```

Draw the XY plane with a view centred near `(0.55, 0.95)` and about 13 metres
across. The crest and embers are visible together at beat `3.75`. Connect
recent positions of the same `id` for short trails. The export carries the
beat, ID path, tag, position, sRGB color, radius, opacity and glow. The tags
`current` and `ember` distinguish the blue-green tracers and warm sparks.

## Give one particle a path

This scene creates a short path for a drop entering an eddy. `vortex` takes
the centre, axis, support radius and signed angular speed at the core. Point
the axis toward the viewer on the XY plane and a positive speed turns
counterclockwise. `(<>)` combines velocities pointwise.

```haskell
import Utsuroi (V3 (..))
import Utsuroi.Flow
import Utsuroi.Phenomena

dropInWind :: Either String Phenomenon
dropInWind = do
  eddy <- either (Left . show) Right (vortex (V3 0 0 0) (V3 0 0 1) 2.3 4.7)
  let current = uniformFlow (V3 1.1 0.12 0) <> eddy
  path <- either (Left . show) Right (advect 144 1 4 current (V3 (-2.1) (-0.38) 0))
  let light = Look 0.07 (Color 0.62 0.94 1) 0.9 0.7
  pure (mark (rootId "drop") "spray" (Window 1 4) path (const light))
```

`advect` integrates the first-order path equation `dx/dt = flow(t,x)` on a
fixed fourth-order Runge–Kutta grid. The two beats are absolute scene times.
The point starts at the first beat. Supply a decreasing interval to trace
upstream. The resulting `Motion` stores the grid states and uses cubic
Hermite interpolation between them. Its velocity is the derivative of the
interpolated position. At either end its tangent extends beyond the history.
The enclosing `Window` selects the span where the mark is drawn.

Baking takes time and storage linear in the step count. A seek uses binary
search in that grid without advancing the path. `AdvectionError` reports an
invalid interval, a time step too small to represent on that interval, or
the first nonfinite state. The numerical trajectory approaches the exact
flow as the step becomes smaller. Use a smaller step for narrow gusts and
fast vortices.

Use `flowDrag` when the particle has its own initial velocity. It is a
`Phenomena.Field` that accelerates the particle toward the local current.
Compose it with forces such as gravity, then run `bakeMotion`. When the flow
is timed in scene beats, add the particle's birth beat to the elapsed time
supplied by `bakeMotion`, as the embers do in the example.

## Put a gust exactly where it belongs

- `vortex centre axis radius speed` turns fluid around an axis within a ball.
- `localWind centre radius velocity` gives the centre a velocity and allows
  recirculation near the surrounding edge.
- `moveFlow motion field` moves the region in which a field acts. Its
  analytic time derivative follows the motion of that region.
- `gate start full fade end field` rises smoothly to full strength, holds
  and then falls back to zero. All four beats are absolute.
- `oscillate period crest field` multiplies a field by a cosine whose crest
  is at the given beat. With a steady field this makes a periodic flow.
- `modulate` accepts a custom time envelope giving the gain and its slope.

For a formula of your own, `curl` uses a vector potential `A` with components
in X, Y and Z order. The formula takes differential scalar arguments `Jet`
for time, X, Y and Z. Arithmetic propagates spatial derivatives and mixed
time derivatives. `sinJet`, `cosJet`, `expJet` and `liftJet` extend the same
arithmetic to smooth functions. For instance, `A_z = y sin(t)` gives a
horizontal wind of velocity `sin(t)`.

```haskell
wavePotential :: Potential
wavePotential t _ y _ = (0, 0, y * sinJet t)

localizedWave :: Either FlowError Flow
localizedWave = curl <$> compactSupport (V3 0 0 0) 2.5 wavePotential
```

The curl identity `div(curl(A)) = 0` gives incompressibility wherever the
potential has continuous second spatial derivatives. `compactSupport`
multiplies the potential by a smooth radial window before taking its curl.
The curl then includes the boundary motion needed for recirculation.
Likewise, a gain that varies only in time preserves zero divergence.

`sampleFlow` returns velocity, its spatial Jacobian in columns, and its partial
time derivative at a fixed point. `materialAcceleration` adds the change in
velocity along the tracer's own displacement. `vorticity` measures local
rotation and `divergence` measures local expansion. The library tests compare
these analytic derivatives with finite differences and check the volume of a
small advected region numerically.
