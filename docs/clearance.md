# Sweeping a runner through a score

Give `sweep` a sphere radius and timed positions in the score's world coordinates. It checks the entire route against the physical spheres of the animated beads. Times are in beats between −1,000,000 and 1,000,000. Coordinates, radii and gaps are in metres. Supply a single waypoint to check one instant. For a longer path, provide strictly increasing times. The runner moves linearly between each consecutive pair of waypoints.

The report encloses the minimum signed sphere gap as `[clearanceLowerBound, clearanceUpperBound]`. The gap is the distance between centres minus both radii. A negative gap means overlap. `sweepMargin` is the gap the runner must retain throughout its route.

| Verdict | What the report establishes |
| --- | --- |
| `Clear` | The lower bound is greater than the margin throughout the sweep. |
| `Blocked` | The witness is at or below the margin, including its numerical allowance. |
| `Unresolved` | The bounds span the margin. A larger split budget or a smaller tolerance can refine the result. |

The witness gives a beat, bead `Key`, both centres and the observed gap. Replay these values to see which pair drove the upper bound. The witness comes from an evaluation of the actual score at that time. The lower bound covers every bead and every instant in the route.

## Choosing phase and strand delays

This runner holds its position for the first 0.02 beats. The initial torus timing overlaps it immediately. A half-period phase shift opens clearance for the same path.

```haskell
import Utsuroi (Score(..), V3(..), torus)
import Utsuroi.Clearance

example :: Either ClearanceError TimingSearch
example = searchTiming defaultSweepOptions score runner timings
  where
    score = torus {strands = 1, beads = 1}
    point = V3 5 0 0
    runner = RunnerPath 0.1 [Waypoint 0 point, Waypoint 0.02 point]
    timings = [Timing 0 [], Timing (period score / 2) []]
```

`Timing 0.5 [(2, 0.25)]` sets the global phase to 0.5 beats and the absolute delay of strand 2 to 0.25 beats. A positive phase advances the score and a positive strand delay retards that strand. Existing delays for unlisted strands and per-bead pins carry over. Each timing starts from the supplied score. The strand indices are zero-based and must be unique within a candidate.

`timingCandidates` contains each candidate's report in input order. `timingBest` maximizes the lower bound, then the upper bound, then takes the earliest candidate in case of a tie. A `Clear` candidate therefore ranks above every candidate that cannot establish passage. Read the verdict before applying the returned `timingScore`. When none passes, the same reports show the bead and time that limited each candidate. The search covers the discrete choices supplied, so increase or change that set to explore additional timings.

To find an interval of timings with room for an early or late start, use `timingWindows`. It widens each swept gap estimate by `speedBound` times the distance from the tested phase, strand delay or bead delay, and subdivides until it can classify a band or reaches the requested depth. [Utsuroi.Passage](../src/Utsuroi/Passage.hs)

## How the sweep bounds curved motion

On a single time interval `[a,b]`, let `P(t)` be the affine runner centre, `B(t)` the bead centre, and `L(t)` the chord joining `B(a)` and `B(b)`. `P(t) − L(t)` is an affine segment. Its minimum distance to the origin can be found by projecting the origin onto the relative segment and clamping the projection to its endpoints. The implementation also uses the direction of the projected point as a supporting plane. For any unit direction `n`, the distance to the origin is at least `min(n · (P(a) − B(a)), n · (P(b) − B(b)))` throughout the relative segment.

`accelerationBound` supplies a uniform bound `A` on `‖B''(t)‖` for the score. For a twice differentiable curve,

```
‖B(t) − L(t)‖ ≤ (A / 2) (t − a) (b − t) ≤ A (b − a)² / 8
```

To see this, project `B − L` onto any unit direction. The scalar error vanishes at both endpoints and its second derivative has magnitude at most `A`. The two parabolas `±(A / 2)(t − a)(b − t)` bound the error by convexity. Taking the largest projection yields the norm bound. Subtract the error and both radii from the relative segment distance to obtain a lower bound on the true minimum gap. The sampled endpoints and an interior projection time provide upper-bound candidates on the true curve.

The sweep starts with every runner segment. It bisects the interval with the smallest lower bound first and keeps the best observed upper bound. On a tie it splits the longer interval first. It stops refining when the bounds reach the requested tolerance, the budget is spent or further splitting is limited by representable beats. The defaults target a 0.002 m bound width and allow 256 bisections after the initial intervals. Each bisection and each initial interval take a pass over the score's beads. The search runs a sweep per supplied timing.

The inequalities describe real arithmetic. The implementation evaluates the score and the geometry in `Double` and widens the bounds with a scale-aware allowance for spatial and time evaluation. The allowance uses the score's speed bound to account for phase arithmetic. Formal machine-level bounds would require certified trigonometric evaluation and directed rounding. At the margin, rounding or a wide interval can leave the verdict `Unresolved`.

The swept volume is defined by the supplied piecewise linear runner path and the score's continuously moving physical beads. For a spline or other curved runner motion, a known uniform deviation from the polyline can be added to the runner radius to obtain a conservative passage check for the curved route. Apply the sweep over the beats when the effect is active in the game.
