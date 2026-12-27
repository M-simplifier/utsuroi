# Composing 3D effects with Utsuroi.Phenomena

Use `samplePhenomenon` to draw a scene at any beat. Each `Mark` carries an ID,
a renderer tag, position and velocity, plus a radius, sRGB color, opacity and
glow. The renderer chooses what those marks look like on screen. Positions
are in metres in right-handed Y-up space. Velocities are in metres per beat.

## Run the fish and lantern examples

A blue-green fish with a copper tail swims away, leaving a luminous figure
at beat `2`. The figure lingers where the scales came free. Its tail lifts
once starting at beat `2.5`, then settles as the scales fade. The lantern
example opens as it rises and releases its seeds one by one into a current.

```haskell
import Utsuroi.Phenomena (samplePhenomenon)
import Utsuroi.Phenomena.Examples (scaleWake, seedLanterns)

fishAtThree = samplePhenomenon scaleWake 3
seedsAtThree = samplePhenomenon seedLanterns 3
```

To precompute animation frames, run the included exporter from the checkout.
It writes both scenes as JSON to standard output, with 81 samples per scene
and the fish's release and tail-beat cues.

```sh
runghc -XGHC2021 -isrc examples/Wake.hs > wake.json
```

Frames carry their beat and a list of marks. Use the whole `id` path to
match a mark across frames. `xyz` and `rgb` are triples. The exporter rounds
visual values to four decimal places. The library exposes the full `Double`
values and velocities for rendering directly from Haskell.

## Attach a mark and let a copy go

A `Motion` supplies a point and its derivative at any finite beat. `attach`
carries a local motion with a moving frame. The combined velocity includes
the frame's translation and the tangent velocity from its rotation. In the
example below a lamp turns as it moves. A copy of its light releases at beat
`1` and slows through drag.

```haskell
import Utsuroi (V3 (..))
import Utsuroi.Phenomena

lamp, copy, effect :: Phenomenon
lamp = mark (rootId "lamp") "light" (Window 0 3) tip (const look)
  where
    zero = V3 0 0 0
    travel = ballistic zero (Kinematics zero (V3 0.5 0 0))
    carrier = rotatingZ travel (\beat -> (2 * beat, 2))
    tip = attach carrier (stationary (V3 0 0.6 0))
    look = Look 0.08 (Color 0.65 0.85 1) 0.9 0.8

copy = branchAt "echo" (Window 1 3.5) lamp
effect = lamp <> releaseAt 1 (\_ -> damped 2 (V3 0 0 0)) copy
```

At beat `1` the light and its echo have the same position and velocity. The
echo's ID path is `["lamp","echo"]`. Its continuation receives the inherited
state and evaluates subsequent motion in beats since release. Utsuroi
anchors the continuation's starting position and velocity to that state.
The fish adds a second motion to its damped wake tail. That motion has zero
displacement and velocity through the first half beat, then plays one stroke.

Each `Window birth end` is active from `birth` up to `end`, with birth
included. `branchAt` copies the marks active at the child's birth, and the
child can outlive the source. `phenomenonEvents` returns birth, release and
end beats in order. Use those events to split interpolation at a mark's
lifetime boundary. Opacity remains a visual property, so a transparent mark
can still have an active lifetime.

Overlay with `(<>)`. At a shared ID the left operand supplies the entire track.
Use `scope` to prefix distinct copies and `selectMarks` to work on a subset.
`delayMarks` moves a track's lifetime, motion, look and releases together.
For example, this gives only the echo a half-beat delay.

```haskell
delayMarks (\ident -> if idParts ident == ["lamp", "echo"] then 0.5 else 0) effect
```

`variation seed ident channel` supplies a repeatable number in `[0,1)`.
Adding marks, seeking backwards or changing the order of sampling leaves the
same seed, ID and channel on the same value. The fish uses one channel for
which scales reflect and another for their shimmer.

## Bake a force-driven release

For a flight through a time-varying field, combine `Field` values with `(<>)`
to add their accelerations. Use `prepareReleaseAt` to build and splice the
history from the exact point of release. Here `copy` is the effect created by
`branchAt` in the preceding example.

```haskell
drift = linearDrag 0.7 (V3 0.12 0 0)
gravity = uniformField (V3 0 (-0.45) 0)
released = prepareReleaseAt 1 (\_ -> bakeMotion 240 (1 / 120) (drift <> gravity)) copy
```

`bakeMotion` uses a fixed grid of explicit midpoint steps with a cubic
Hermite curve between positions. A query returns the curve and its
derivative, independent of earlier queries. It costs linear time and memory
to bake the states and constant time to sample the resulting motion. Each
boundary continues at its boundary velocity outside the baked period.
The function checks the step count, step duration, history duration and
finite states, returning an `IntegrationError` when a history cannot be built.
Choose the step size to resolve the fastest motion you expect in the field.

## Use the samples in a renderer

The examples use `Look.lookRadius` as the radius of a visible mark in metres,
with opacity in `[0,1]` and a nonnegative glow multiplier. The look functions
provide the color and intensity at the queried beat. For the fish, view the
XY plane and sort by Z to draw the pupil and glint above the forward scales.
A winding trail, camera motion and any physical collision model belong to
the caller. Tools that need physical spheres can use the score and clearance
APIs alongside the visual marks.
