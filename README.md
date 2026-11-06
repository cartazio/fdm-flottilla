# Functional Print Controller Fleetholm

Author: Carter Schonwald

A Haskell sibling of Klipper, built to make it easier to explore and improve
controller subsystem designs while retaining the benefits of the Klipper
ecosystem.

The host is designed as an embeddable compiler/runtime library. Compatibility
at the UI, configuration and MCU-protocol boundaries leaves internal
representations and algorithms free to evolve. Existing MCU firmware is outside
the reimplementation. Printers are the starting point, with more general
machines—including six-axis machine tools—in view.

**Work in progress.**

## Build

Compiler and dependency requirements are in the
[Cabal package](functional-print-controller-fleetholm.cabal).

```sh
cabal update
cabal build all
cabal test all --test-show-details=failures
```

## Run

Interpret G-code or compile an offline firmware-command listing:

```sh
cabal run fleetholm -- klipper examples/modal.gcode
cabal run fleetholm -- compile-demo examples/mixed-timeline.gcode
```

For the Mainsail simulation demo, extract the
[Mainsail distribution](https://github.com/mainsail-crew/mainsail/releases/tag/v2.19.0)
and supply its directory:

```sh
cabal run fleetholm-desktop -- --mainsail ../upstream/mainsail-v2.19.0
```

Open [the console](http://127.0.0.1:7125/console).

## Libraries and design

The Cabal sublibraries separate the frontend, motion compiler, firmware backend,
runtime, host composition and compatibility chrome. The executables in
[app](app) are library clients; alternative implementations live in
[reference](reference).

- [Host architecture](docs/host-completion.md)
- [Machine geometry and motion](docs/motion-and-kinematics.md)
- [Clock models](docs/clock-tracking.md)
- [Device-resource accounting](docs/resource-reservations.md)
- [Reference experiments](docs/reference-notes.md)
