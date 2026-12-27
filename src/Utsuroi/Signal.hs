-- | Scalar building blocks for CPU numbers and typed shader expressions.
-- In strict shader languages both branches may run. General ramps protect
-- their divisors. The Positive variants assume a known positive width.
module Utsuroi.Signal
  ( Ops(..), cpu, mix, rgbMix, ramp, smooth, smoothSlope, window, cycleAt
  , rampPositive, smoothPositive, smoothSlopePositive, cycleAtPositive, envelopePositive
  , smoothPositiveWith, envelopePositiveWith
  , envelope, decay, pulse, wave, angleAt, sinAt, cosAt, orbit2, scatter, fractal, ring
  ) where

import Data.Bits (shiftR, xor)
import Data.Word (Word32)

-- | @chooseLT a b yes no@ chooses yes iff a < b. 'fract' uses floor.
data Ops a = Ops
  { saturate :: a -> a
  , fract :: a -> a
  , chooseLT :: a -> a -> a -> a -> a
  }

-- | For finite inputs. A nonfinite phase has no fractional part here.
cpu :: RealFloat a => Ops a
cpu = Ops (max 0 . min 1) fractional (\x y a b -> if x < y then a else b)
  where
    fractional x
      | isNaN x || isInfinite x = 0
      | otherwise = x - fromInteger (floor x)

mix :: Num a => a -> a -> a -> a
mix x y t = x + (y-x)*t

rgbMix :: Num a => (a,a,a) -> (a,a,a) -> a -> (a,a,a)
rgbMix (r,g,b) (u,v,w) t = (mix r u t, mix g v t, mix b w t)

positive :: Num a => Ops a -> a -> a
positive o x = chooseLT o 0 x x 1

-- | Rising linear ramp. Reversed or equal edges give a step at lo.
ramp :: Fractional a => Ops a -> a -> a -> a -> a
ramp o lo hi x = chooseLT o lo hi (saturate o ((x-lo) / positive o (hi-lo))) (chooseLT o x lo 0 1)

smooth :: Fractional a => Ops a -> a -> a -> a -> a
smooth o lo hi x = let t = ramp o lo hi x in t*t*(3-2*t)

-- | First derivative, defined as zero at a hard edge.
smoothSlope :: Fractional a => Ops a -> a -> a -> a -> a
smoothSlope o lo hi x = let t = ramp o lo hi x in 6*t*(1-t) / positive o (hi-lo)

-- | Rising ramp for a known finite positive width @hi - lo@.
-- Generates no 'chooseLT' nodes, even when applied to symbolic values.
rampPositive :: Fractional a => Ops a -> a -> a -> a -> a
rampPositive o lo hi x = saturate o ((x-lo)/(hi-lo))
{-# INLINE rampPositive #-}

-- | As 'smooth', assuming @lo < hi@ in the target precision.
smoothPositive :: Fractional a => Ops a -> a -> a -> a -> a
smoothPositive o lo hi x = let t = rampPositive o lo hi x in t*t*(3-2*t)
{-# INLINE smoothPositive #-}

-- | Delegate a positive-width Hermite ramp to a native backend.
-- Supply @smoothstep(lo,hi,x)@ with clamped, cubic 0-to-1 interpolation.
-- The host guarantees @lo < hi@ after conversion to shader precision.
-- This adapter deliberately emits no arithmetic of its own.
smoothPositiveWith :: (a -> a -> a -> a) -> a -> a -> a -> a
smoothPositiveWith kernel lo hi x = kernel lo hi x
{-# INLINE smoothPositiveWith #-}

-- | As 'smoothSlope', assuming @lo < hi@ in the target precision.
smoothSlopePositive :: Fractional a => Ops a -> a -> a -> a -> a
smoothSlopePositive o lo hi x = let t = rampPositive o lo hi x in 6*t*(1-t)/(hi-lo)
{-# INLINE smoothSlopePositive #-}

-- | As 'cycleAt', assuming a finite positive period.
cycleAtPositive :: Fractional a => Ops a -> a -> a -> a -> a
cycleAtPositive o period offset t = fract o ((t-offset)/period)
{-# INLINE cycleAtPositive #-}

-- | The smooth edges alone enforce the time window when both widths
-- are strictly positive after rounding the endpoint expressions.
envelopePositive :: Fractional a => Ops a -> a -> a -> a -> a -> a -> a
envelopePositive o = envelopePositiveWith (smoothPositive o)
{-# INLINE envelopePositive #-}

-- | The two widths must remain positive in the target type. Use
-- 'smoothPositive' with CPU operations or pass a native smoothstep.
-- Attack and release are durations. Overlap remains multiplicative.
envelopePositiveWith :: Num a => (a -> a -> a -> a) -> a -> a -> a -> a -> a -> a
envelopePositiveWith kernel start attack release end t =
  smoothPositiveWith kernel start (start+attack) t *
    (1 - smoothPositiveWith kernel (end-release) end t)
{-# INLINE envelopePositiveWith #-}

window :: Num a => Ops a -> a -> a -> a -> a
window o start end t = chooseLT o t start 0 (chooseLT o t end 1 0)

-- | Phase in [0,1), measured from offset. Nonpositive periods freeze at 0.
cycleAt :: Fractional a => Ops a -> a -> a -> a -> a
cycleAt o period offset t = chooseLT o 0 period (fract o ((t-offset)/positive o period)) 0

-- | Start and exclusive end are absolute times. Attack and release are
-- durations. Overlap is multiplicative. Zero-length edges are steps.
envelope :: Fractional a => Ops a -> a -> a -> a -> a -> a -> a
envelope o start attack release end t =
  window o start end t * smooth o start (start+attack) t *
    (1-smooth o (end-release) end t)

decay :: Floating a => a -> a -> a
decay rate age = exp (negate rate * age)

pulse :: Floating a => a -> a -> a -> a
pulse centre sharpness x = let d = x-centre in exp (negate sharpness*d*d)

wave :: Floating a => a -> a -> a -> a
wave cycles = sinAt (2*pi*cycles)
{-# INLINE wave #-}

-- | Angular speed in radians per time unit, initial angle, time.
-- No conversion to cycles. Suitable for a single multiply and add in
-- a shader, without subtracting two nearly equal angles.
angleAt :: Num a => a -> a -> a -> a
angleAt speed initial t = initial + speed*t
{-# INLINE angleAt #-}

sinAt, cosAt :: Floating a => a -> a -> a -> a
sinAt speed initial t = sin (angleAt speed initial t)
cosAt speed initial t = cos (angleAt speed initial t)
{-# INLINE sinAt #-}
{-# INLINE cosAt #-}

orbit2 :: Floating a => a -> (a,a) -> (a,a)
orbit2 angle (x,y) = (c*x-s*y,s*x+c*y)
  where c = cos angle; s = sin angle

ring :: Floating a => a -> a -> (a,a) -> a
ring r sharpness (x,y) = pulse r sharpness (sqrt (x*x+y*y))

-- | Sum a small, fixed number of octaves. The octave count is host-side,
-- so a shader can unroll it. At most sixteen calls to the supplied kernel.
fractal :: Num a => Int -> a -> a -> (a -> a) -> a -> a
fractal n gain scale f = go (min 16 n)
  where
    go k x | k <= 0 = 0
           | otherwise = f x + gain * go (k-1) (scale*x)

-- | Deterministic 24-bit unit samples in [0,1). No mutable generator.
scatter :: RealFloat a => Int -> Int -> a
scatter seed i = fromIntegral (shiftR v3 8) / 16777216
  where
    v0 = fromIntegral i + 0x9e3779b9 * (fromIntegral seed+1) :: Word32
    v1 = xor v0 (shiftR v0 16) * 0x7feb352d
    v2 = xor v1 (shiftR v1 15) * 0x846ca68b
    v3 = xor v2 (shiftR v2 16)
