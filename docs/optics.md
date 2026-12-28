# Thin lines and changing colour

A glass edge can catch a sliver of colour while the view through the glass stays clear. Use `Utsuroi.Optics` to decide how much of a pixel the edge covers and how its light changes with angle. The renderer controls transmission, depth and exposure. The core package has no renderer dependency.

## Move one pixel across a grating

A line occupies one sixteenth of each period. A pixel spans exactly one period. Sweep its centre across the pattern, first sampling a point, then integrating over the footprint.

~~~haskell
import qualified Utsuroi.Optics as O
import Utsuroi.Signal (cpu)

main :: IO ()
main = do
  let sample w i = O.stripe cpu (1/16) w ((i+0.5)/64) :: Double
      range w = foldr (\x (lo,hi) -> (min x lo, max x hi))
                      (1,0) [sample w i | i <- [0..63]]
  print (range 0, range 1)
  print (O.line cpu 0.06 0.2 0 :: Double)
  print (O.grid cpu (0.5,0.25) (1,2) (0,0) :: Double)
  print (O.iridescence cpu 1 0.73 :: (Double,Double,Double))
~~~

Point samples jump from 0 to 1. The integrated sample stays at 0.0625 for all 64 positions. The single line covers 30% of the pixel, the grid covers 62.5%, and a full turn of colour gives neutral (0.5, 0.5, 0.5).

## A glass edge in a fragment shader

The optional [HGIO adapter](hgio.md) provides `selectOps` for eager scalar selection. The following expression produces a **linear RGB contribution** to add to transmitted light. Keep the glass transmission independent of this colour. The parameter `d` is signed distance to the centre of the rim in local units. `mu` is the cosine of the angle between the normal and the view direction.

~~~haskell
import qualified GameIO.Graphics.Surface as S
import Utsuroi.HGIO.Signal (selectOps)
import qualified Utsuroi.Optics as O

rim d mu =
  let p = 0.1 + 2 * (1 - abs mu)
      (r,g,b) = O.iridescence selectOps (S.fwidth p) p
      cover = O.line selectOps 0.012 (S.fwidth d) d
  in S.scale cover (S.v3 r g b)
~~~

Use derivatives in uniform control flow. For an unsigned crease such as `abs mu`, the derivative can cancel across the crease. A conservative alternative here is `2 * S.fwidth mu`. For a lattice use `O.grid selectOps (0.04,0.06) (S.fwidth u,S.fwidth v) (u,v)`. Take derivatives of unwrapped coordinates, before `fract`. Keep phases local so the fractional bits survive conversion to Float.

## What the width means

All widths are **full spans**. The footprint is centred on the supplied coordinate. Its sign is ignored. Zero span gives the point value, and a sample exactly on an open line edge is outside. Use finite inputs with intermediate values representable on the target.

| Function after the operations argument | Measure |
| --- | --- |
| `line thickness footprint distance` | Intersection length of two intervals divided by the footprint. Nonpositive thickness gives zero. Thickness, distance and footprint use the same units. |
| `stripe duty footprint phase` | One line at each integer phase. Measure phase and footprint in cycles. Duty is the fraction lit, clipped to [0,1]. Duty one always fills the pixel. |
| `grid (du,dv) (wu,wv) (u,v)` | Union of two stripe families. Over an axis-aligned UV rectangle, fractions a and b cover a + (1−a)b. The crossing counts once. |
| `iridescence footprint phase` | Three cosine waves separated by a third of a turn. Red peaks at zero, green at 1/3 and blue at 2/3. The channels sum to 1.5 up to rounding. This is an artistic colour model. |

For a stripe footprint of length **n + r**, remove n whole periods from one end. They contribute n times the duty. If n is odd, the remaining interval has shifted half a turn. Its overlap with the stripe is the overlap of two circular arcs. For duty t and centre separation d in [0, 1/2], clamp (t + r)/2 − d between max(0, t + r − 1) and min(t, r). The cost stays constant even for a million periods. Separating the complete periods also avoids subtracting large cumulative areas.

For colour, the box average multiplies each wave's contrast by sin(πw)/(πw), with limit one at zero. Whole turns cancel exactly. Fractional spans beyond a turn can have small negative contrast, as predicted by the box integral.

A box in the supplied coordinate is the model. A curved edge or a tilted screen pixel projected into UV space can have a different footprint. Multiplying two independently averaged signals also approximates their product if they vary together. This filter does not address flicker from geometry, visibility, depth conflicts or frame timing.

[Exact interval checks and numerical integration](../test/OpticsMain.hs) · [CPU and Vulkan comparison](../integrations/hgio/test/SignalMain.hs)
