# A wave with a moving opening

A wave is a disc of concentric rings in local XY. Each ring carries equally spaced spherical cores. Move the centre of the opening, turn the whole disc, twist the outer rings and bend the front along Z. You supply the clock, the two poses and the runner's two positions. The same pair of positions for each core drives drawing and contact.

## One crossing

~~~haskell
import Utsuroi (V3(..), add)
import qualified Utsuroi.Wave as W

centre :: Double -> V3
centre t = V3 (9*cos (2*pi*t)) (6*sin (2*pi*t)) 0

pose :: Double -> W.Pose
pose t = W.Pose (add (centre t) (V3 0 0 (25-50*t))) (0.37*t) (2*sin t) (-18)

main :: IO ()
main = do
  w <- either fail pure (W.wave 48 1.25 0.65 4)
  print (W.count w, W.outerRadius w)
  let t = 0.5
      u = t + 1/120
      a = pose t
      b = pose u
      hit f = W.contacts w a b 0.45 (f t) (f u)
  print (W.clearRadius w a b)
  print (hit centre)
  print (hit (const (V3 0 0 0)))
~~~

The aperture travels in an ellipse. The wave has 8,484 cores and an outer XY radius of 64.05 m. Over 120 steps of this example, a sphere following the centre gets through. A sphere on the original axis touches a core in six steps. A sphere at Y = 32 m touches one in five steps. These are counts of intervals with contact. The host decides how a player moves and how a hit affects play.

## Build once and query by key

`wave rings pitch core gap` takes the ring count, pitch in metres, physical sphere radius and the clear radius **inside** the first ring. Evaluate `count` before the first frame to prepare the direction tables. The radius at ring i is gap + core + i × pitch. Each count rounds up to a multiple of twelve, keeping the arc pitch at most the supplied pitch. Odd rings rotate by half a bead spacing.

`Pose centre spin twist depth` places the centre in metres. At fraction u from the innermost to the outermost ring the angle in radians is spin + u × twist, and the Z displacement is u² × depth. Positive spin takes +X toward +Y. A single ring has u = 0. The rotation and depth can be functions of any clock.

- `foldChords step seed w a b` calls `step acc (Key ring bead) start end radius` in increasing key order. At a single pose, pass it twice. For a warning, use future poses. For a trail, join the matching endpoints. Several waves can share one compiled layout. Give each instance its own identity in the host.
- `foldCandidates step seed w a b bodyRadius p q` visits a conservative subset for custom tests. The positions and radius are identical to those in the full fold. A candidate can miss.
- `contacts w a b bodyRadius p q` filters these with [swept spheres](contact.md). Use `not (null hits)` for the first positive answer. The start of the step belongs to it, a tangency exactly at the end belongs to the next. The test includes crossings between samples.
- `clearRadius w a b` gives a lower bound for a moving open cylinder through the wave. Zero means there is no positive guarantee. Use a strict comparison, including the runner's radius.

All queries interpolate **positions linearly** across one step. Split a curved flight into simulation steps. Split at any teleport, loop seam, activation or cut. An entire turn with identical endpoints is a stationary chord. Use the same local coordinates at both ends. If your frame rotates, the linear model applies in that frame.

## Why the opening stays clear

Subtract the moving centre at each end. Every bead on a ring now travels along a rotation of one chord. The endpoint radii are equal, so the midpoint is the closest point to the axis. The distance is r × |cos(Δangle/2)|. A half turn can close a hole that looks wide open at both endpoints. The code measures the midpoint on every ring, takes the smallest radius and subtracts the core radius and a numerical allowance.

The norm of a linearly interpolated XY offset cannot exceed the larger endpoint norm. If that larger norm plus the runner radius is smaller than `clearRadius`, every point in the step clears the wave. This test is sufficient. It leaves the whole Z axis available to the runner.

A large outer radius alone cannot close the other exits. At one flat pose, between the first and last centre radii, a point is within half a pitch of a ring and at most another half pitch along it from a core. Setting pitch at or below the sum of the body and core radii therefore covers this planar annulus. This is a conservative spacing rule for a flat pose. With depth, changing twist or a finite play area, check the actual paths and the moving rim.

## Why very few cores need a sweep

First reject rings whose relative Z interval cannot reach the sphere. In XY, work in the translating frame. Let m be the runner's midpoint and ρ its distance to the axis. The radius of the search disc is the sum of the two physical radii, half the runner's relative XY travel, a rounding allowance and r × min(2, |Δangle|). That last term bounds the core's travel from the start of its chord.

If a hit is possible, the core's **starting** centre must lie in the disc. Reject the ring when |ρ − r| exceeds the search radius. For angular separation d in [0, π], the distance to m is at least 2 × min(r, ρ) × d / π. This gives an interval of bead indices around the direction of m, with an extra index at each end for rounding. Split it into two ordered ranges if it crosses key zero. At the axis or for a very large step the whole ring can be necessary.

After preparation, the search takes work proportional to rings plus candidates, with no spatial rebuild. The [crossing test](../test/WaveMain.hs) checks the selected results against all 3,054,240 chords across the three tracks. Only 164 candidates reach the sphere test for those inputs. This count depends on motion, spacing and the length of the step.

Run the [timing example](../examples/Wave.hs) on your own hardware. It measures the median elapsed time per query over five runs for each method, after warming the tables. It includes position evaluation and contact, excludes drawing, and checks that the hit totals agree.

~~~sh
ghc -O1 -XGHC2021 -isrc examples/Wave.hs -o wave
./wave
~~~

## Limits

The constructor accepts 1 to 1,024 rings and up to 1,048,576 cores. Pitch and core radius must be in [10⁻⁶, 10⁶] m, gap must be nonnegative, and outer radius at most 10⁶ m. Pose and runner coordinates must each have magnitude at most 10⁷ m. Angles and depth have magnitude at most 10⁶ in their respective units. Body radius is in [0, 10⁶] m. Use finite inputs. Invalid poses or runner arguments yield an empty traversal or no hits, and invalid poses have zero guaranteed clearance. Treat these as input errors in a host that requires validated routes.

Arithmetic uses Double with engineering margins. Near tangency, rounding can affect the result. Check the clearance of the actual path with headroom for control error. Decorative light and tails add no collision radius.
