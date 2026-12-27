# Open a route by retiming a few strands

`retime` takes a score, a set of fixed timed runner paths and delay choices for the strands you are willing to move. It finds a passing combination with the fewest changed strands and then the least total change in beats.

The [Bloom example](../examples/Retiming.hs) sends two runners through the same flower at different times and positions. Both are blocked with the authored delays. The search allows up to half a beat of change, then finds that advancing strand 0 by a quarter beat opens both routes. The full recheck gives lower gap bounds of 0.1506 m and 0.3464 m. The edited score carries forward the authored pin on strand 0 and the protected delay on strand 4.

```sh
runghc -XGHC2021 -isrc examples/Retiming.hs
```

## Specify the edits you allow

```haskell
request = RetimingRequest
  { retimingPaths = [firstRunner, secondRunner]
  , retimingEdits = [StrandEdits 0 [-0.5, -0.25, 0.25, 0.5], StrandEdits 1 [-0.25, 0.25]]
  , retimingProtected = [1, 4]
  }

result = retime defaultSweepOptions score request
```

`StrandEdits` names a zero-based strand and lists signed changes from its authored delay. A positive change retards that strand and a negative change advances it. The original delay is always a candidate. Repeated effective delays are tested once. Strand indices must be in range and unique within each list. Protection takes precedence over an edit entry. Each candidate must produce a valid absolute delay between −1,000,000 and 1,000,000 beats.

Each `RunnerPath` uses world coordinates in metres, a physical radius and strictly increasing beat times. The route and its timing are fixed during the search. The clearance model applies to each runner against the beads. If runners coexist in a game, check their mutual clearance in the movement system. See [the sweep model](clearance.md).

## Read the plan and the evidence

| `retimingStatus` | Meaning |
| --- | --- |
| `AlreadyClear` | Every route passes on the original score. The plan has zero changes. |
| `Retimed` | The edited score passes the full sweep on every route, and no cheaper allowed combination can pass. |
| `Impossible` | One strand is demonstrably blocked on at least one route at each of its allowed delays. |
| `Indeterminate` | The sweeps could not establish feasibility, minimal cost or full verification. Look for a verified plan and check the unresolved trials or the full recheck. |

Every plan includes the complete score and the changed strand delays before and after the edit. A plan appears only when a full sweep clears every route with that score. `Indeterminate` can carry such a plan when a cheaper choice still has an unresolved sweep. Switch to a tighter tolerance or a larger split budget to investigate that choice. The baseline and full verification lists follow the original route order.

The strand reports list the trials through the first proved passing delay, or every allowed delay if none passed. Each trial names its absolute delay and a zero-based limiting route. A blocked route takes precedence and provides an observed witness. When there is no blocked route, the result uses the unresolved or clear route with the lowest lower bound. The already-clear fast path returns the baseline verification and skips the strand trials.

## Why each strand can be solved independently

For a given strand and delay, take the minimum sphere gap over all beads on that strand, over every instant on each route, and then across all routes. That minimum must exceed the sweep margin. Each minimum depends only on its strand's delay, so the set of passing combinations is the product of the per-strand passing choices. Both costs are additive across strands. The first counts delays that changed and the second sums their absolute changes. Picking a minimum feasible cost for each strand therefore minimizes the pair over the product. Among equally costly proved passing delays, the numerically smaller delay is tried first.

A sweep can prove a choice passes or supply a witness that it fails. An unresolved choice of strictly smaller cost prevents a claim of optimality. A fixed or protected strand has one choice, the original delay. If every choice for any strand is known to fail, the whole request fails even if another strand has uncertain results.

The original score is prepared once. Each trial samples only its strand, using the original layout and pins. The work grows with the sum of candidate counts across the strands and the number of routes. A proposal is then checked as a complete score. A full sweep can need a larger split budget than individual strands because its refinements cover all beads. The bounds use the `Double` model and numerical allowance described in the sweep guide. The optimality claim applies to the supplied delay candidates. To inspect a continuous range of one timing control, use [timing windows](../src/Utsuroi/Passage.hs).
