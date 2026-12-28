-- | Box-filtered detail shared by numbers and shader expressions. Widths are
-- full spans in the coordinate being sampled. Pass derivatives of continuous
-- coordinates, before taking an absolute value or wrapping into a period.
-- All inputs and intermediates must be finite in the target precision.
module Utsuroi.Optics (line, stripe, grid, iridescence) where

import Utsuroi.Signal (Ops(..))

smaller, larger :: Ops a -> a -> a -> a
smaller o a b = chooseLT o a b a b
larger  o a b = chooseLT o a b b a

-- Both sides of a shader select can execute, including at a zero footprint.
average :: Fractional a => Ops a -> a -> a -> a -> a
average o w area point = chooseLT o 0 w (area / divisor) point
  where divisor = chooseLT o 0 w w 1
{-# INLINE average #-}

-- | @line ops thickness footprint distance@. Fraction of the box covered
-- by a band centred at zero. A nonpositive thickness is empty. A zero
-- footprint samples the open band. The sign of the footprint is ignored.
line :: Fractional a => Ops a -> a -> a -> a -> a
line o thickness footprint distance =
  saturate o (average o w (smaller o thickness overlap) inside)
  where
    w = abs footprint
    half = 0.5 * thickness
    d = abs distance
    -- Subtract first: even a very narrow box centred on an edge is half lit.
    overlap = (half - d) + 0.5 * w
    inside = chooseLT o d half 1 0
{-# INLINE line #-}

-- Select by the parity of the number of complete periods in a width.
byParity :: Fractional a => Ops a -> a -> a -> a -> a
byParity o w = chooseLT o (fract o (0.5*w)) 0.5
{-# INLINE byParity #-}

-- | @stripe ops duty footprint phase@. Lines centred at every integer.
-- Duty is full thickness in cycles, clipped to [0,1]. Footprint is the
-- (unsigned) span in cycles. A point on an edge is outside, except that
-- duty one fills the entire period. Cost is independent of the span.
stripe :: Fractional a => Ops a -> a -> a -> a -> a
stripe o duty footprint phase =
  saturate o (average o w (whole * t + residual) inside)
  where
    t = saturate o duty
    w = abs footprint
    r = fract o w
    whole = w - r
    x = fract o (abs phase)
    nearest = smaller o x (1-x)
    inside = chooseLT o t 1 (chooseLT o nearest (0.5*t) 1 0) 1
    -- Remove whole periods from one end. Each shifts the remaining
    -- arc's centre by half a turn, so only the parity matters.
    d = byParity o w nearest (abs (x-0.5))
    -- Two arcs of lengths t and r on a unit circle can overlap by at
    -- least max(0, r+t-1), and at most min(t,r). In between it is linear.
    low = saturate o (r - (1-t))
    high = smaller o t r
    residual = smaller o high (larger o low ((0.5*t - d) + 0.5*r))
{-# INLINE stripe #-}

-- | @grid ops (du,dv) (wu,wv) (u,v)@. Union of two 'stripe' families
-- over an axis-aligned UV box. Crossings count once. A screen pixel
-- mapping to a sheared or rotated footprint is approximated by this box.
grid :: Fractional a => Ops a -> (a,a) -> (a,a) -> (a,a) -> a
grid o (du,dv) (wu,wv) (u,v) = a + (1-a)*b
  where
    a = stripe o du wu u
    b = stripe o dv wv v
{-# INLINE grid #-}

-- | @iridescence ops footprint phase@. Box average of three linear RGB
-- cosine waves a third of a cycle apart. Red peaks at zero, green at
-- one third, blue at two thirds. Their sum stays 1.5 up to roundoff.
-- Integral nonzero spans return neutral grey. At zero span use the exact
-- point colour. These are light multipliers, independent of opacity.
iridescence :: Floating a => Ops a -> a -> a -> (a,a,a)
iridescence o footprint phase =
  (saturate o (0.5+c), saturate o (base+s), saturate o (base-s))
  where
    w = abs footprint
    -- sinc(pi*w), reducing the argument before evaluating the sine.
    halfWave = sin (pi * fract o w) / pi
    contrast = average o w (byParity o w halfWave (negate halfWave)) 1
    angle = 2*pi * fract o phase
    c = 0.5 * contrast * cos angle
    s = 0.4330127018922193 * contrast * sin angle  -- sqrt 3 / 4
    base = 0.5 - 0.5*c
{-# INLINE iridescence #-}
