# One trajectory for drawing and contact

A score lives in right-handed local space with Y up. Use metres for position and radius, beats for time and metres per beat for velocity. Apply the same rigid placement to the lights and their cores. Translation acts on centres only. If placement changes during a step, include its motion in velocity and contact bounds.

## Schedule a moving shape

~~~haskell
import Utsuroi (V3(..))
import qualified Utsuroi.Array as A
import qualified Utsuroi.Cue as C

main :: IO ()
main = do
  wall <- either fail pure $ A.curtain 0.5 0.3 (V3 (-4) 0 0) (V3 4 0 0)
  moving <- either fail pure $ A.move (V3 0 2 0) (V3 0 0 (-1)) (V3 0 1 0) (pi/4) wall
  event <- either fail pure $ C.arrayCue moving C.Solid 4 2 8 1
  print (A.count moving, C.stageAt event 3, C.stageAt event 12)
  print (C.interval event 3.99 4.01, length (C.activeSegments event 3.99 4.01))
~~~

The first line gives 11 beads, a forecast and an afterglow. The step straddles the onset. Only its second half is live. A simulation tick can span a whole short event without ever seeing a live frame.

| Global beat | Stage | Score beat | Can touch a solid core |
| --- | --- | --- | --- |
| [2,4) | Forecast | [−2,0) | No |
| [4,12) | Live | [0,8) | Yes |
| [12,13) | Afterglow | [8,9) | No |
| Outside | Nothing | — | No |

Use `C.cue` for a score or `C.arrayCue` for a formation. `C.lights` suggests linear RGB and intensity. Give each stage a distinct silhouette too. `Decorative` never yields a contact interval. Prefix the local key with your own event and repetition IDs. Derive beats from the original start tick to make retries reproducible.

For contact, clip **both** the moving body and the runner to the same interval returned by `C.interval`. Each pair from `C.activeSegments` has one key. The second endpoint is a limit. A hit only at the exclusive end does not count. A chord can miss a bowing trajectory. For a twice differentiable centre with acceleration bounded by A, linear interpolation over h beats misses by at most A h²/8 in exact arithmetic. Use `accelerationBound` or `arrayAccelerationBound` to expand a broad phase and refine near a candidate. Add an allowance for numerical error. [Clearance](clearance.md) works on scores and piecewise linear runners.

## Cover a line or open a fan

For sphere radius r and required tube radius a, the worst cross-section lies halfway between adjacent centres. At pitch p it has radius √(r² − p²/4). This gives `maxPitch r a` = 2√((r−a)(r+a)), with 0 ≤ a < r. A curtain of length L uses 1 + ⌈L/p⌉ beads, includes both endpoints and rejects oversized requests. Leave slack for numerical rounding. This covers a tube along **one** line. Separate spokes can have gaps between them.

`line` takes a fixed count. `fan` places spokes around +X in the XZ plane and counts a circular seam once. `arrange` accepts custom unique keys. `move` replaces the placement with a translating origin and a right-handed rotation about that origin, measured in radians per beat.

## Share a signal between a CPU and a shader

~~~haskell
import qualified Utsuroi.Signal as S

glow :: Floating a => S.Ops a -> a -> a
glow ops t = S.envelope ops 0 0.25 0.75 4 t * (0.7 + 0.3 * S.sinAt 3 0 t)

main :: IO ()
main = print (glow S.cpu (1 :: Double))
~~~

With t in seconds, `sinAt 3 0 t` uses three radians per second. `wave` takes a frequency in cycles per unit time. Both start angles are radians. For symbolic expressions supply saturation, floor-based fractional part and a less-than selection through `Ops`. [HGIO](hgio.md) provides a working shader example. Keep gameplay timing independent of GPU precision.

When a width is provably positive at the **target** precision, use `rampPositive`, `smoothPositive`, `smoothSlopePositive`, `cycleAtPositive` or `envelopePositive` with the same arguments to avoid dynamic selection. For an envelope both attack and release must produce distinct, increasing endpoints after rounding. Keep the general versions for hard edges and unknown widths.

If the backend supplies a native cubic smoothstep, pass it as `smoothPositiveWith smoothstep lo hi x` or `envelopePositiveWith smoothstep start attack release end x`. The kernel must take the two edges first, clamp the normalized input, and interpolate with 3t² − 2t³. These adapters trust the same width preconditions. Check generated shader instructions and rendered output when changing backends.

For short simulation steps, [swept contact](contact.md) performs both clipping and local spatial pruning. For a solver that can edit selected strands, see [retiming](retiming.md).

## Bound work while preserving the drawing order

* `Trace.trail lifetime widthAt powerAt history` expects newest-first pairs of position and age. Profiles receive normalized age. `trailBy` can reject edges across teleports. Invalid ages break a strip.
* `Trace.burst seed count step lifetime age` seeks to the active range of birth indices. Zero step releases everything together. Each index keeps its own three deterministic draws.
* Start with `Layer.base payload`. Choose world or screen space, blend mode, time base, lifespan, quality, integer cost and priority. `Layer.plan` keeps live essential layers even over budget, admits remaining layers by descending priority and returns them in input order. Lazy payloads let rejected work stay unevaluated. `Layer.project` can cull a payload and keeps the original space tag.

Do collision work independently of display budgets. A lower quality setting must preserve the path and all live cores.
