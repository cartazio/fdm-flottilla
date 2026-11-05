# Functional Print Controller Fleetholm

Author: Carter Schonwald

A Haskell rearchitecture of Klipper's host compiler and runtime. MCU firmware is
outside this project's scope. Interfaces remain under design review.

## Build and test

```powershell
cabal build all --offline
cabal test all --offline --test-show-details=failures
cabal run fleetholm --offline -- klipper examples/modal.gcode
```

The `klipper` command currently interprets G-code into requested-motion IR. It
does not communicate with a printer.

## Code organization

One Cabal package contains a common library and internal sublibraries:

| Component | Source | Responsibility |
|---|---|---|
| Common library | `src/core` | IR, diagnostics, units, clock domains, vector and polynomial primitives |
| `frontend` | `src/frontend` | Klipper-dialect syntax and interpretation |
| `motion` | `src/motion` | Planning, kinematics, shaping, pressure compensation, steps and compression |
| `backend` | `src/backend` | Klipper command and wire codecs |
| `runtime` | `src/runtime` | History, delivery, transport ownership, retry and thermal control |
| `reference` | `reference` | Alternative API and numerical experiments outside the execution path |

The executable is in `app/fleetholm`. Tests live under `test/frontend`,
`test/unit`, `test/numerics`, and `test/compile-fail`. Production library code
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
