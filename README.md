# Functional Print Controller Fleetholm

Author: Carter Schonwald

A Haskell rearchitecture of Klipper's host compiler and runtime. MCU firmware is
outside this project's scope. Interfaces remain under design review.

## Build and test

```powershell
cabal build all --offline
cabal test all --offline --test-show-details=failures
cabal run fleetholm --offline -- klipper examples/modal.gcode
cabal run fleetholm --offline -- compile-demo examples/mixed-timeline.gcode
```

The `klipper` command currently interprets G-code into requested-motion IR. It
does not communicate with a printer.

`compile-demo` runs G-code through planning, nominal actuator crossings, clock
quantization, compression, and firmware-command encoding. It prints a command
listing for four simulated motors; the integration suite checks that the CLI and
library agree and that decoding/decompressing preserves the requested ticks.
The profile assumes a homed Cartesian machine at zero, permits extrusion, uses
80 steps/mm on every motor and a 1 MHz clock, and supplies synthetic command IDs.
It is an offline experiment, not a measured printer configuration or a transport.
Input shaping, pressure advance and driver timing constraints are not composed
into this entry point yet. All channels compile successfully before any command
listing is printed. Warnings retain their source locations.

## Code organization

One Cabal package contains a common library and internal sublibraries:

| Component | Source | Responsibility |
|---|---|---|
| Common library | `src/core` | IR, diagnostics, units, clock domains, vector and polynomial primitives |
| `frontend` | `src/frontend` | Klipper-dialect syntax and interpretation |
| `motion` | `src/motion` | Planning, kinematics, shaping, pressure compensation, steps and compression |
| `backend` | `src/backend` | Klipper command and wire codecs |
| `runtime` | `src/runtime` | History, delivery, transport ownership, retry and thermal control |
| `host` | `src/host` | Library composition and an explicit offline simulation profile |
| `reference` | `reference` | Alternative API and numerical experiments outside the execution path |

The executable is in `app/fleetholm`. Tests live under `test/frontend`,
`test/unit`, `test/integration`, `test/numerics`, and `test/compile-fail`. Production library code
does not import test fixtures.

## Design and evidence

[Reference notes](docs/reference-notes.md) describe the existing experiments and
their limits. These are working notes, not a finished architecture specification.
Passing tests is evidence about behavior, not approval of a design.

Exact arithmetic in a reference implementation does not establish physical
accuracy or a production representation requirement. Printer-scale numerical
error, physical calibration, timing and runtime performance need separate evidence.

`tools` contains upstream comparison and verification tooling. Python is used by
those tools; it is not part of the Haskell host implementation. Existing fixtures
are under `research/generated`, and local algebraic checks under `research/proofs`.
Git records the history. Build output is ignored; routine work does not require
timestamped review bundles.
