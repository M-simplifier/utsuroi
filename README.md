# Utsuroi · うつろい

Compose motion, light and the spaces between them. A pure Haskell library for time-varying 3D effects. Metres, beats, right-handed Y up, zero-based strand and bead indices.

```hs
import qualified Utsuroi as U
import qualified Utsuroi.Cue as C

petals = U.delayStrand 3 0.5 U.bloom
preview = U.sample petals 1.25
showing = C.cue petals C.Solid 4 2 8 1
```

`C.lights` includes forecasts and fading decoration. Only `C.solid` cores can touch. Use `C.interval` to clip a step to the live half-open interval and `C.activeSegments` for its same-key chords. For curved motion a chord can miss the centre by up to `U.accelerationBound petals * dt * dt / 8` metres in exact arithmetic. Subdivide ambiguous steps. Use `U.compile` once then `U.frame` for repeated sampling.

Run `cabal test` with GHC 9.6 or later. [MIT](LICENSE) · [Feedback](CONTRIBUTING.md)
