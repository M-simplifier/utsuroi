# Heliotrope, an Utsuroi Score sculpture in Vulkan

Two copper strands wind through a flower of six moving petals. The lavender petal runs half a beat late. Pause the sculpture, step the score and look at the same bead from a different angle.

## Run the sculpture

Use Windows x64, a Vulkan driver, GHC 9.14.1 or 9.6.7, and Cabal. The [integration project](../integrations/hgio/cabal.project) builds the local Utsuroi package and pins Haskell Game IO 0.4.1.0. A checkout path with ASCII characters avoids Windows archiver issues when building the dependency.

```powershell
cd integrations/hgio
cabal run exe:utsuroi-hgio -- view
```

| Key | Action |
| --- | --- |
| Arrows, `+` and `-` | Orbit and zoom |
| Space | Pause or resume at 90 beats per minute |
| Page Up or `]`, Page Down or `[` | Pause and move forward or backward by 1/8 beat |
| `P` | Toggle a half-beat delay on petal 2 |
| `I`, Tab | Inspect the selected core or select the next core |
| Home, Esc | Reset the scene or close the window |

In inspection mode, the lavender chord joins the selected key's centres at `beat - 0.25` and `beat + 0.25`. The amber line starts at the current centre and follows its velocity, scaled by 0.32 beat. The same key `(strand, bead)` survives a pause or phase edit, with both indices starting at zero. The position and radius are in metres, and the speed is in metres per beat.

## Capture a frame

```powershell
cabal run exe:utsuroi-hgio -- still heliotrope.png --beat 2.25 --size 1280x800 --inspect
cabal run exe:utsuroi-hgio -- still heliotrope-aligned.png --beat 2.25 --size 1280x800 --inspect --aligned
```

The capture command renders the viewer's scene at the exact requested beat on a Vulkan offscreen target and saves a new PNG. The viewer and capture use the system Segoe UI font for labels when available.

If Haskell Game IO is already available as a local checkout, write a project file alongside the demo's `cabal.project` with the following package entries. Adjust the last path to your checkout and pass `--project-file=cabal.local.project --offline` to Cabal.

```cabal
packages: . ../.. ../../../haskell-game-io
```

## Draw your own score

The optional `utsuroi-hgio` library exposes `Utsuroi.HGIO`. The host supplies a beat, a renderer and a matrix from score space to clip space. Allocate the painter once on the renderer thread and use its draws within the callback. Compile the score once per edit. This example generates one depth-tested `WorldDraw` for the whole pattern.

```haskell
import GameIO.Graphics (Mat4, Renderer, Vec3 (..), WorldDraw)
import Utsuroi qualified as U
import Utsuroi.HGIO (drawCores, withCorePainter)

withFlower
  :: Renderer -> Mat4 -> U.Beat -> (WorldDraw -> IO a) -> IO a
withFlower renderer clipFromScore beat submit =
  case U.compile (U.delayStrand 2 0.5 U.bloom) of
    Left problem -> fail problem
    Right pattern -> withCorePainter renderer $ \painter ->
      submit (drawCores painter clipFromScore (const (Vec3 0.35 0.89 0.83)) (U.frame pattern beat))
```

Pass the draw in a `GameIO.Graphics.Frame` or render pass. For a live scene, keep the render loop inside `withCorePainter` and compute `U.frame pattern beat` on demand. `clipFromScore` can include a rigid placement in your scene before the view and projection. The adapter places a tessellated sphere at each sampled centre using the sampled physical radius, and converts the score's `Double` coordinates to HGIO's `Float` at the drawing boundary. Its lighting is local to the score.

[Sculpture.hs](../integrations/hgio/app/Sculpture.hs) adds the platform, strands and afterimages around the spheres. The original beads still carry the centres and radii for collision. Use the score library's interval queries or a host collision system for curved motion across a simulation step.

## Share formulas with a shader

Use `shaderOps` from `Utsuroi.HGIO.Signal` wherever an `Utsuroi.Signal` formula runs in an HGIO vertex or fragment shader. The same formula can use `Utsuroi.Signal.cpu` for a numeric result in Haskell. Heliotrope's glow and line falloffs use `Signal.smooth shaderOps` to evaluate the curve per fragment on the GPU. The shader binding provides `saturate`, `fract` and a less-than branch. Evaluate shader derivatives outside a branch that varies per pixel.

For [thin strokes and iridescent glass](optics.md), pass `selectOps` from the same module. It uses `S.choose` so both sides are evaluated. Keep `S.fwidth` in uniform control flow. The adapter test compares stroke coverage and colour as well as the original signals.

Run `cabal test shader-signal --test-show-details=direct` from `integrations/hgio` to compare the HGIO CPU evaluator and a Vulkan readback with the reference scalar operations. The Vulkan comparison allows for RGBA8 quantization.
