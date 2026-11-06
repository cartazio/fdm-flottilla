# Fleetholm project instructions

Author: Carter Schonwald

Build a Haskell rearchitecture of Klipper's host-side controller. MCU firmware
is outside the rearchitecture's scope.

Klipper is a runtime system and compiler. RTS means runtime system here, as
Carter explicitly clarified. Timing constraints belong to that system; do not
reinterpret RTS as real-time strategy or ask Carter to disambiguate it again.
Organize exploration around compilation, intermediate representations, runtime
services, and their contracts. Keep the whole host in the design pipeline.

Carter's explicit architecture clarifications:
- Monads structure the Haskell implementation's computations.
- ASTs describe what the compiler consumes and emits. Do not confuse these
  with an AST of the Haskell implementation's own runtime operations.
- Analysis takes place in the host, not the controller MCU.
- A free-monad runtime DSL was proposed without justification and rejected.
  Do not revive that as the default architecture.
- Dybvig-level performance taste is a soft goal, not a mandate for Nanopass
  or any other framework. Compiler/RTS is the governing lens; individual
  representations and implementation mechanisms still require approval.
- Give implementation monads named newtypes; hide transformer representations.
- Explore validation-style accumulation of independent errors, alongside
  warnings. Make diagnostic retention and state-on-failure semantics explicit.
- The core is an embeddable Haskell library. The executable is a thin client.
- The first vertical slice is a working G-code interpreter in that library.
  G-code is an embeddable source language, not the definition of the shared IR.
- Keep multiple denotations distinct: frontend state effects, geometry,
  time-indexed motion, runtime interaction, and device execution. State which
  observations each transformation preserves; do not force a single semantics.
- Dialects are explicit. The first frontend is Fleetholm.GCode.Klipper,
  grounded in the pinned upstream revision, not a universal G-code definition.
- Distinguish Klipper's front/back chrome from internals. Input syntax and
  configuration/status presentation, and output firmware schemas/wire/transports,
  are compatibility surfaces. They provide requirements where compatibility is
  selected, but do not dictate internal IR, analyses, algorithms or runtime
  ontology. Make boundary requirements versus inherited machinery explicit.
- Improve factorization on our side. Respect domain complexity without
  preserving inherited coupling or awkward mechanisms. Design better semantic
  boundaries; upstream behavior is evidence for explicit compatibility choices.
- Physical units must be coherent in the types and calculations. Compare small
  newtype vocabularies with units libraries; a general dimensional framework is
  not required merely because units matter. Edward Kmett's linear is suggested
  design material, not an automatic dependency decision.
- Numerical design arguments need credible physical operating ranges and a
  consequential observation. Unrestricted floating-point counterexamples at
  irrelevant magnitudes do not justify architecture or reject optimizations.
  Keep defensive invalid-input tests distinct from engineering evidence.
- "From the book" refers to Proofs from THE BOOK: illuminating structure and
  economy of explanation, with Carter's judgment deciding whether we found it.
- Git carries the history. Keep maintained code, tests and documents at stable
  paths; do not generate routine per-iteration review ZIPs or duplicate captures.
- Klipper UI compatibility is chrome around internals that generalize beyond
  Klipper. The current XYZE printer slice is not the target common ontology.
- Use six-axis machine tools as the first generalization case. Robots and machine
  tools share the core architecture; mechanism and task constraints, including
  balance where relevant, belong in models rather than separate architecture families.
- Carter grades abstraction and composition quality. Passing tests does not make
  an awkward abstraction good. Distinguish defects introduced by this work,
  missing implementation, proposed semantics, and demonstrated upstream behavior.

Every analogue of the internal data structures, algorithms, and APIs must receive
Carter's explicit approval before it is finalized. Competing API designs and
executable bake-offs are welcome. A successful build or experiment is evidence,
not design approval.

C FFI bindings and cbits are permitted. Their use does not settle which host
components will eventually be implemented in Haskell.

Use Carter's canonical .agent preferences and design standard. On this Windows
machine, use native Windows tools. Do not use Git worktrees without explicit
authorization for the concrete task.

The `fleetholm` executable offers the G-code interpreter and an offline nominal compiler
listing using an explicitly synthetic simulation profile. It performs no device
I/O. `compile-demo --config` can read motion and motor settings from a file while
retaining explicit offline homing, extrusion-permission and device assumptions.
`fleetholm-desktop` serves stock Mainsail through a development HTTP/WebSocket
adapter. Its clocked backend samples compiled nominal trajectories; it does not
execute firmware, simulate a physical plant, or connect to a physical printer.
The demonstrated desktop connection does not discharge the remaining full-host
services or hardware execution requirements. See README for the supported surface.
The library/API and experimental representations remain provisional until
Carter approves them.
