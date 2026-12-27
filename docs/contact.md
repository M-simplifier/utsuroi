# How five frames can bound every beat

A long helix can fill a screen while most of its beads remain far from a moving hand. A game needs to check the cores within reach. Each cue can build one spatial tree and reuse it at **any** clock position, even immediately after a seek.

## Step a spherical runner

~~~haskell
import Utsuroi (V3(..), helix)
import qualified Utsuroi.Cue as C
import qualified Utsuroi.Contact as H

main :: IO ()
main = do
  q <- either fail pure (C.cue helix C.Solid 0 0 8 0)
  let start = V3 4 (-7) 0
      stop  = V3 4 (-7) 0.1
  print (H.contacts q 0 (1/60) 0.15 start stop)
  print (H.loopContacts q 8 7.99 8.01 0.15 start stop)
~~~

The first key is `Key 0 0`. The second step crosses the reset. Pass the **unwrapped** end beat, so the library can split the runner and start a new test at the seam. Multiple cycles can return the same key more than once. Use `null` to stop on the first hit.

Supply positions in the cue's local space. The runner moves linearly between the supplied points. A clock step and a cue's live interval both include their lower endpoint and exclude the upper one. Contact at the start counts. Tangency only at the end belongs to the next step. A decorative cue always returns an empty list.

* `swept summedRadius relativeStart relativeEnd` handles one pair, without a cue. Subtract each core centre from the corresponding runner centre.
* `contacts cue from to radius start end` clips both motions to the live interval and tests the resulting chords. Valid runner coordinates have magnitude at most 10⁵⁰. Use nonnegative radii up to 10⁵⁰ and beats within ±10⁶. Invalid requests return an empty list.
* `loopContacts cue length from to radius start end` repeats the source interval [0,length). The length must be positive and at most 10⁶ beats. A step spanning many cycles costs work on each cycle it visits.
* `C.candidateSegments cue from to centre radius` retrieves a broad-phase subset, in the same order as `C.activeSegments`. Supply a ball containing the whole query. It can return extra keys.

The tree is lazy. Reuse a cue across steps and force a first live query during loading if latency matters. Display-only use never needs the index. If the cue changes, build a fresh cue.

## Why five positions suffice

For each of the four built-in scores, fix a single bead. With θ = 2πt/period its centre has the form

~~~text
p(θ) = A + B cos θ + C sin θ + D cos 2θ + E sin 2θ
~~~

Helix rotates once. Bloom and Torus each multiply a rotating frame by a sinusoid. Orbit uses two rotation rates directly. Winding, phase and individual delays alter the five **vector coefficients**. They do not introduce a third temporal harmonic.

Store five positions at angles θₖ = 2πk/5. At any query angle the exact real-arithmetic trajectory is

~~~text
Lₖ(θ) = (1 + 2 cos(θ−θₖ) + 2 cos(2θ−2θₖ)) / 5
p(θ)  = Σₖ Lₖ(θ) p(θₖ)
~~~

Orthogonality on the five equally spaced angles gives Σₖ Lₖ² = 1. Stack a bead's five triples into one point in 15-dimensional Euclidean space. By Cauchy–Schwarz, projecting a difference of two such points at **any** beat cannot increase its length. This also holds for the centre of a bounding ball assembled from several keys.

The index combines neighbouring balls in that space and includes the physical core radii. At query time it projects node centres at the middle beat. A whole node can be rejected when its projected ball misses the runner's enclosing ball expanded by the maximum core speed times half the duration. Both chord endpoints and everything between them are covered. Rigid arrays use the same construction in ordinary 3D because the transform preserves distances.

At a leaf the **original motion** supplies both endpoint samples. Editing delays and scrubbing time do not accumulate integration error. The five-frame argument applies to the four score forms only. It cannot be assumed for arbitrary moving fields or user-defined motions.

## What the answer means

`Double` arithmetic uses a scale-dependent allowance in the broad phase. There is no formal rounding proof. The real-time narrow phase tests straight chords. For a curved bead path with acceleration bounded by A, chord error in exact arithmetic is at most A h²/8 over h beats. Subdivide the step or use [continuous clearance](clearance.md) when the error is significant. A moving host coordinate system may add further curvature.

Run [Measure](../examples/Measure.hs) with GHC optimization and RTS statistics to compare identical queries with and without pruning. The program reports the median of three warmed runs. Compare hit checksums before timing. The [contact tests](../test/ContactMain.hs) also compare the actual ordered key lists against exhaustive detection.
