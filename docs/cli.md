# Utsuroi command line and MCP tools

Use `cabal run exe:utsuroi -- COMMAND` from the repository or install the executable with `cabal install exe:utsuroi`. The examples below use the installed command. Every data command writes one UTF-8 JSON value followed by a newline. Invalid input sends a diagnostic to stderr and exits with status 1. `-` reads a JSON document from stdin and can appear once per command.

## Edit and sample a score

```sh
utsuroi preset bloom > petals.json
utsuroi delay-strand petals.json 1 0.35 | utsuroi delay-bead - 1 7 0.2 > delayed.json
utsuroi sample delayed.json 1.25 1 7
utsuroi trail delayed.json 1 7 0 8 33 > trail.json
```

`preset` emits a complete score. `validate SCORE` expands missing fields and checks the result. `delay-strand` and `delay-bead` each replace one timing entry in the emitted score. A delay of `0` removes the entry.

`sample SCORE BEAT` returns a `beads` array in strand and bead order. Supplying both indices returns the same shape with one bead. Each bead has a `key`, `center`, `radius` and `velocity`. `trail SCORE STRAND BEAD FROM TO POINTS` returns the key, physical radius and 2 to 1,024 evenly spaced samples including both ends. Each trail sample contains its `beat`, `position` and `velocity`.

Space is right-handed with Y up. Position and radius are in metres, time is in beats and velocity is in metres per beat. Indices are zero-based. At beat `t`, a bead uses local time `t + phase - strandDelay - beadDelay`. The extra bead delay acts on top of the strand delay.

## Score JSON

```json
{
  "form": "bloom",
  "strands": 5,
  "beads": 32,
  "offsets": [[1, 0.35]],
  "pins": [[1, 7, 0.2]]
}
```

`form` chooses defaults for every unspecified field. The built-in forms are `helix`, `bloom`, `torus` and `orbit`.

| Field | Allowed values |
| --- | --- |
| `strands` | Integer, 1 to 65,536 |
| `beads` | Integer per strand, 1 to 2,048. The product with `strands` is at most 65,536. |
| `spanRadius` | 0.001 to 10,000 metres |
| `height` | 0 to 10,000 metres |
| `turns` | −64 to 64 |
| `period` | 0.01 to 100,000 beats |
| `core` | Physical bead radius, 0.0001 to 1,000 metres |
| `phase` | Global phase, ±1,000,000 beats |
| `offsets` | `[strand, beats]` entries with unique strand indices |
| `pins` | `[strand, bead, beats]` entries with unique keys |

Times and delays are within ±1,000,000 beats. Number fields take finite numbers. Field names are case-sensitive. Unknown fields, repeated JSON keys and invalid indices produce errors. CLI numbers use JSON decimal syntax, so write `0.25` for a fraction.

## Inspect lifecycle events

```sh
utsuroi events scale-wake 2 5
```

`events PHENOMENON [FROM TO]` reads the event timeline of `scale-wake` or `seed-lanterns`. Each event has a `beat`, hierarchical `id` as an array of path components, and an `action` of `born`, `released` or `ended`. Supply both beats for an inclusive interval.

## Find room along a runner path

```sh
utsuroi sweep examples/passage-score.json examples/passage-runner.json
utsuroi search examples/passage-score.json examples/passage-search.json
utsuroi windows examples/passage-score.json examples/passage-runner.json 0 12 8
```

The example runner crosses the bead's path between beat `0` and `0.1`. Both endpoint positions have room, and `sweep` finds a blocked witness near beat `0.043`. The result gives bounds on minimum signed surface gap in metres, the witness beat and bead key, both centres and the observed gap. A negative gap means the spheres overlap.

- `clear` certifies that the lower bound exceeds the requested margin everywhere along the path.
- `blocked` reports a witness within the margin, including contact.
- `unresolved` means the remaining bounds span the margin. A larger split budget or tighter tolerance can refine the check.

The runner JSON describes a sphere centred on a piecewise linear trajectory. Its radius is nonnegative. A single waypoint checks one instant. Multiple waypoints must increase strictly in beat. Studio runner exports use this format.

```json
{
  "radius": 0.12,
  "waypoints": [
    {"beat": 0, "position": [5, -0.5, 0]},
    {"beat": 0.1, "position": [5, 0.5, 0]}
  ]
}
```

`search SCORE SEARCH` accepts an object with a `runner`, a `candidates` array, and optional `options`. Each candidate needs an absolute `phase` and may supply `offsets` to replace individual strand delays. Unspecified strand delays and bead pins carry into every candidate. `candidates` in the result stays in input order. `best` maximizes the lower bound, then the upper bound, then chooses the earlier entry on ties. `score` contains the winning edit. Check `best.clearance.verdict` to see whether that timing passes. In the example, phase `6` clears the crossing.

`windows SCORE RUNNER FROM TO DEPTH [OPTIONS]` classifies continuous bands of the **global phase** over a strictly increasing range. Each band gives `startBeat`, `endBeat`, a verdict and gap bounds `lowerGap` and `upperGap`. The classification applies to every phase in a band. Adjacent bands share an endpoint. The runner's beat schedule stays fixed. Depth `0` checks one interval. Higher depths allow more subdivision where the result is unresolved.

`sweep SCORE RUNNER [OPTIONS]` and `windows` take an optional file containing a JSON object with some or all of `margin`, `tolerance` and `maxSplits`. `search` accepts the same object under `options`. Defaults are a margin of `0` metres, a tolerance of `0.002` metres and up to `256` bisections per sweep. See [clearance and inverse timing](clearance.md) for the geometry and floating-point bounds.

## Retime selected strands for several paths

```sh
utsuroi retime examples/retime-score.json examples/retime-paths.json
```

The example has two runners crossing different petals. Each path starts at the authored beat and follows its own waypoints. The retiming request supplies a `paths` array of runner objects and an `edits` array such as the one below. Strand indices are zero-based.

```json
{
  "edits": [{"strand": 0, "deltas": [0.0625, 0.25, 0.5]}, {"strand": 1, "deltas": [0.0625, 0.25, 0.5]}],
  "protected": [2],
  "options": {"margin": 0.025}
}
```

Each delta adds to the strand's original delay in beats. Zero is always an available choice. The automatic edit uses the supplied choices for editable strands and respects the optional `protected` list even if a strand also has an `edits` entry. It minimizes the number of changed strands, then the sum of absolute changes. Every resulting delay must be within ±1,000,000 beats. The same `options` apply to every path.

`baseline` reports all paths in input order. When present, `plan.score` is the edited score and `plan.changes` gives the original and proposed delays. `verification` gives fresh sweeps for the edited score. Each reported strand trial includes its candidate `delay`, the limiting path index and the clearance witness for that path. An unavailable plan or verification is `null`.

| Status | Meaning |
| --- | --- |
| `already-clear` | The authored score certifies clearance on every path. |
| `retimed` | The selected edit certifies clearance and the checked choices establish its optimality. |
| `impossible` | The supplied choices contain no passing combination. |
| `indeterminate` | The bounds leave a decision unresolved. Inspect `verification` for a certified plan and `strands` for the remaining trials. |

## Call the same functions over MCP

Point a stdio MCP client at the `utsuroi` executable with argument `mcp`. The process exchanges newline-delimited UTF-8 JSON-RPC messages. It supports protocol versions `2025-11-25` and `2025-06-18`. All tools perform local computations on inline JSON arguments. [MCP stdio transport](https://modelcontextprotocol.io/specification/2025-11-25/basic/transports#stdio) · [MCP tools](https://modelcontextprotocol.io/specification/2025-11-25/server/tools)

After initialization, `tools/list` returns the available tools and their argument schemas. Here is a `tools/call` request for the first bead of a preset.

```json
{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"utsuroi_sample","arguments":{"score":{"form":"bloom"},"beat":1.25,"key":[0,0]}}}
```

A successful call includes the same object that the matching CLI command emits in `structuredContent`, plus a JSON text block. `utsuroi_retime` takes an inline `score` and the fields of the retiming request. Invalid tool arguments or geometry produce a tool result with `isError: true`. Other protocol errors use the JSON-RPC error response.

## Input and work limits

Each JSON input is limited to 8 MiB, 32 levels of nesting and 600,000 values. One string may use 65,536 source characters and one numeric token may use 128 characters. A path may have up to 1,024 waypoints. A search may compare up to 64 timings. Automatic retiming accepts up to 16 paths, 256 edit entries and 32 deltas per entry. `maxSplits` is limited to 10,000 and window subdivision depth to 14. CLI queries allow up to 50 million estimated bead evaluations per sweep, search, retiming or window request. The retiming estimate also counts score preparation. MCP allows up to 5 million, limits the data in a result to 8 MiB and restricts whole-frame samples to 4,096 beads. A keyed sample selects one bead of any valid score.

To exercise the executable and an interactive MCP session from this repository, pass the binary path to `python test/cli_smoke.py`. `cabal list-bin exe:utsuroi` prints its location after building.
