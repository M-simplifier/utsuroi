# Utsuroi · うつろい

[Studio](https://m-simplifier.github.io/utsuroi/studio/?lang=en&form=bloom) · [Interactive studies](https://m-simplifier.github.io/utsuroi/?lang=en) · [Windows x64 and source](https://github.com/M-simplifier/utsuroi/releases/latest) · [日本語](README.ja.md)

A sphere dives through a flower of 384 moving lights. Start on the beat and it hits a petal. Give the flower a 0.28-beat head start and the sphere clears the same path. [Change the timing yourself.](https://m-simplifier.github.io/utsuroi/?lang=en#passage)

Utsuroi is a pure Haskell library for 3D effects, an offline visual editor and a set of local tools for people and AI agents. Write a motion once and use it for light, trails and physical contact. Only your host decides what contact means.

## Edit one petal

Open [the flower](https://m-simplifier.github.io/utsuroi/studio/?lang=en&form=bloom) or open `studio/index.html` from a checkout or extracted ZIP and choose **Bloom**. No install, server, account or API key is required.

1. Click a bead to pause. Set **Strand delay** to `0.5`. Give just that bead another `0.125`.
2. Choose **Compare** and slide the dividing line. Scrub time, orbit the camera or switch off the trails.
3. Save the score as JSON. Use **PNG** for a transparent still or **Sequence** for a ZIP of transparent frames. [Studio controls](docs/studio.md)

Try [one petal among ten thousand](https://m-simplifier.github.io/utsuroi/studio/?lang=en&study=petals). Type a strand number, give it a half-beat delay and use **Solo strand**. The active strand remains editable even when the preview draws only a sample of the 60,000 beads.

The display is a preview. Studio samples the path at discrete instants and can thin dense drawings. Use the CLI to check the intervals between samples.

## Find a whole interval of starting times

The Windows ZIP includes an unsigned CLI. Keep `libgmp-10.dll` beside it. In PowerShell, from the extracted folder, run

~~~powershell
.\utsuroi.exe windows examples/dive.json examples/dive-runner.json 0 1 7 examples/dive-options.json
~~~

The clear band runs from 0.203125 to 0.359375 beats. Adjacent **unresolved** bands stay visible. The computation bounds the minimum surface gap between a piecewise linear spherical runner and continuous curved bead trajectories. It uses a floating-point allowance. It does not prove a player can execute the path. [Derivation and limits](docs/clearance.md) · [Edit this dive](https://m-simplifier.github.io/utsuroi/studio/?lang=en&study=dive&entry=0.28)

Use `utsuroi mcp` as a local stdio server with an MCP client. Tools take inline JSON. No language model is required to run the calculations. [Commands, wire format and examples](docs/cli.md)

## Keep both routes open

What if two runners approach from different sides? Give the solver fixed routes, a list of protected strands and the timing changes you will allow. In the [Bloom study](examples/Retiming.hs), advancing a single petal by a quarter beat opens both paths. Their verified lower gap bounds are 0.1506 m and 0.3464 m. A pin on that same petal survives the edit.

The following CLI example uses a different shape that needs **two** edits. The solver minimizes the number of changed strands, then total absolute adjustment, over the supplied choices. It rechecks the edited score as a whole and flags unresolved comparisons. [How retiming works](docs/retiming.md)

~~~powershell
.\utsuroi.exe retime examples/retime-score.json examples/retime-paths.json
~~~

## Use the library

~~~haskell
import qualified Utsuroi as U
import qualified Utsuroi.Cue as C

main :: IO ()
main = do
  let flower = U.delayStrand 3 0.5 U.bloom
  showOnce <- either fail pure (C.cue flower C.Solid 4 2 8 1)
  print (C.stageAt showOnce 3, length (filter C.solid (C.lights showOnce 4)))
  print (U.atKey flower (U.Key 3 12) 1.25)
~~~

The score is right-handed, Y up, in metres and beats. The fourth petal is strand 3. Its local beat is `time + phase − strand delay − bead delay`. For repeated queries keep the result of `U.compile` and call `U.frame`. A cue compiles its score once.

| I want to… | Start here |
| --- | --- |
| Render a timed effect or fit a line of cores across a gap | [Cues, formations, signals, trails and layers](docs/runtime.md) |
| Check a moving sphere across a loop boundary | [Swept contact and the five-frame spatial index](docs/contact.md) |
| Send thousands of lights through a scene around a moving opening | [Wave geometry and swept contacts](docs/wave.md) |
| Follow a dot on a moving surface and read its height, normal and velocity | [Ride a moving surface](docs/sheet.md) |
| Keep fine grids steady and shift the colour of a glass edge | [Pixel coverage and iridescence](docs/optics.md) |
| Turn a cloud of 600 points through a fourth dimension | [A slice of the 120-cell](docs/polytope.md) |
| Move sparks through a vortex and sample its vorticity | [Incompressible flow](docs/flow.md) |
| Carry a glow on a fin, release it into a current, or branch into sparks | [Motion and release](docs/phenomena.md) |
| Orient a ribbon on a moving curve or take a surface normal | [Differentiable geometry and Silk](docs/geometry.md) |
| Drive a cue from simulation ticks, tempo changes and audio frames | [Clock and Aya](docs/clock.md) |
| Render an instanced sculpture or share formulas with Vulkan | [HGIO adapter](docs/hgio.md) |
| Compare many timings, or bound all timings in an interval | [Clearance](docs/clearance.md) · [Passage example](examples/Passage.hs) |

The JSON score covers four editable forms. Custom Haskell geometry, physics and host shader code remain Haskell. The separate HGIO sample targets Windows x64 with Vulkan.

## Build and check

With GHC 9.6.7 or 9.14.1 and Cabal, the main package uses only libraries supplied with GHC. On Windows, use a short ASCII checkout path if LLVM tools reject a Unicode path.

~~~sh
cabal build all
cabal test all
cabal run exe:utsuroi -- sample examples/dive.json 0.28 3 12
cabal run exe:silk -- knot.svg 2
~~~

Use `cabal list-bin exe:utsuroi` to find the executable. Pass its path to `python test/cli_smoke.py` and `node test/parity.cjs`. Run `node --test test/studio-preview.cjs` for the editor geometry. `node tools/site.mjs` builds the website in a new directory under `.work/site` and prints its path. It compiles the Haskell studies locally. [Windows packaging](tools/windows/README.md)

## Project

[MIT](LICENSE) · [Distribution notices](licenses/README.md) · [Issues and contribution policy](CONTRIBUTING.md). The project uses AI-assisted development. Reports, questions and requests are welcome via Issues. The maintainers implement changes in-house. Version 0.x APIs may change.
