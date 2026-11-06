# Revision history for functional-print-controller-fleetholm

Author: Carter Schonwald

## 0.1.0.0 -- Unreleased

* Add provisional value-held G-code modal saves for library owners, sharing
  restoration semantics with named saves without capturing their namespace.
  Admit return motion and restored frontend state together. Check extrusion
  continuity, modal restoration and return policy independently of the named
  entry point. This supplies a pause/resume prerequisite; file feeding and job
  lifecycle remain unimplemented.

* Connect stock Mainsail to a Haskell development service through HTTP and
  WebSocket JSON-RPC. Project admitted and nominal live positions separately;
  run the existing planner's timed trajectories against a host clock. Retain
  per-command failure semantics, source line numbers, field-selective status,
  reconnect state and stop/restart cancellation. Serve history routes on direct
  navigation. This is a nominal development backend, not MCU or plant execution;
  printing, homing, thermal services and complete Moonraker compatibility remain open.

* Connect shaping and pressure compensation through an offline drained schedule
  and `compile-demo --compensated`. Share barrier partitioning and nominal time;
  retain separate spatial/extrusion admission and source attribution. Check
  identity preservation, unequal support placement, accumulated violations and
  actual CLI output. Drained-batch timing is provisional, not native M400 parity.

* Split frontend, motion, backend, runtime and reference experiments into Cabal
  sublibraries. Add a host composition library and `compile-demo`, connecting
  G-code to nominal motion, four motor streams and encoded stepper commands.
  Keep machine kinematics with the plan, split compression at barriers, retain
  diagnostics across stages, and test the actual CLI against the library.
  The simulation profile is synthetic; shaping, pressure compensation, driver
  timing constraints and hardware transport remain outside this entry point.

* Add exact admission of pressure-transformed position, speed and acceleration
  through polynomial nonnegativity, with physical violation witnesses, accumulated
  errors and retained join warnings. Share the velocity-join policy, retain the
  admitted curve for stepping, separate compiled-curve lowering from frontend
  attribution, and encode pressure coefficient nonemptiness in the type.

* Add an exact scalar polynomial root-isolation reference and a general
  polynomial step-crossing candidate. Preserve endpoint/plateau/tangency policy,
  compare with quadratic crossings, and connect emitted pressure polynomials to
  attributed crossings and existing tick quantization. Retain a coarse-enclosure
  ambiguity witness and verify explicit refinement. This is provisional finite
  reference work; quartic admission and joint scheduling remain open.

* Preserve admitted pressure eligibility through scheduled motion and exact path
  lowering. Connect nominal extrusion to pressure compilation with source
  attribution and nominal barrier retention. Compare symbolic triangular-kernel
  integration with exact quartic interpolation, replay 850 native-reference
  samples, and retain coherent normalized position/derivative units. Quartic
  execution, admission and joint Cartesian/extruder scheduling remain open.

* Add exact admission of transformed quadratic motion with attained extrema,
  Cartesian/actuator bounds, vector-norm limits and accumulated diagnostics.
  Translate machine workspace/Z limits without duplicating configuration;
  distinguish warning and strict velocity-join policies. Retain the checked
  path/transform in an admitted-step adapter and demonstrate shaped overshoot
  beyond a nominally valid 235 mm endpoint. Repair/retiming remains open.

* Compile finite Cartesian input shaping into exact continuous quadratic pieces
  before actuator crossings. Retain weighted source contributions and source/output
  schedule placements; compare whole-program nominal barrier annotations with
  independently drained batches. Check 288 lowering/program/kernel/policy cases, signed
  reversals, barrier ordering and three local polynomial/interval obligations.
  Machine admission, online history and physical execution remain open.

* Connect the finite compiler to exact continuous XYZE phases and actuator
  crossings. Compare stored-coefficient integration with endpoint/timeline
  preservation through velocity knots; retain typed numerical changes, dwell
  events and completion barriers. Share one Cartesian/CoreXY map across units.
  Keep transformed limits, cross-motion velocities, shaping and pressure
  advance integration open; neither lowering policy is finalized.

* Integrate framing, ledger, sampling, retry alarms and replay under an opaque
  transport session and newtyped computation. Handle one active write, paced
  queue cancellation/revalidation, retained effects and deadline suspension;
  fix delayed-callback RTT attribution and check a 64-frame loss/replay peer.
  Keep deterministic backend timing and lifecycle assumptions explicit.

* Explore generation-tagged retry alarms and duplicate-NAK suppression in full
  ticket coordinates. Compare 48 native-branch traces / 3,840 transitions, check
  256 alarm histories, and compose admitted replay with timeout backoff and RTT
  invalidation. Live ownership, queued-write reconciliation and rearm policy stay open.

* Explore contiguous and paced replay timing from original ledger entries and
  cached bytes. Add host-window translation/intersection and byte-level UART
  service; check 1,536 cases, a physical dispatch composition and three interval
  obligations. Shared resource reservations and live retry ownership remain open.

* Explore duration-valued RTT estimation with measured/tenfold first-sample
  alternatives and separate ticket-correlated sampling. Check 222 native
  arithmetic sequences / 898 observations, preserve zero-sentinel and cumulative
  ACK attribution differences, and connect framing through ledger acceptance.

* Explore chunk-independent incremental frame recovery with explicit partial EOF
  and corruption spans, bounded retained prefixes, and native recovered-frame
  comparison across 92 cases / 840 read partitions. Preserve the native parser's
  chunk-dependent EOF residual as a deliberate semantic difference.

* Explore an established-link frame ledger with separate acceptance and
  notification frontiers, retained replay bytes, bounded frame/byte credit and
  response preservation. Check 8,192 sequence cases and a 300-frame loss/replay
  simulation; retain the stale-ACK alias across sequence reuse explicitly.

* Compose clock/latency dispatch with link service and conservative slot
  reservations. Compare separated-arrival and FIFO-channel contracts, check
  ordered uncertain realizations, and share the nonempty slot pool with delivery
  admission. Include a framed UART serialization model and FIFO conflict recovery.

* Explore robust host-send windows by inverting correlated clock envelopes and
  quantified latency bounds. Distinguish continuous coordinates from half-open
  counter cells; check 864 dispatch cases, 495 inverse projections and three
  local real-arithmetic obligations. Batch resource/transport integration remains open.

* Separate fixed-order delivery admission into explicit arrival windows, slot
  occupancy and a structurally nonempty availability pool. Check 864 exhaustive
  schedules and 204 native synchronization commands; preserve earlier admission
  of nonallocating commands as an explicit alternative to native coupling.

* Explore bounded wire integer/frame codecs and a separate typed stepper command
  language. Preserve native/Python encoding differences, compare 237 scalar cases
  and 960 native frames, and roundtrip compressed pulse times through bytes.
  Dictionary negotiation, transport and scheduling policy remain separate.

* Explore exact integer compression by feasible increment ranges per first
  interval, with latest-end and smallest-magnitude-increment choices. Preserve
  decoded timing bounds and request provenance; compare 7,200 native input pulses
  and connect actuator crossings through quantization and selection into runs.

* Separate certified crossing quantization from explicit pulse-selection policies.
  Compare keep-all with pending opposite-pair cancellation, preserve cancellation
  provenance and commitment boundaries, and verify 2,916 native state transitions.

* Explore typed quadratic-actuator compilation into half-step crossings with
  exact root brackets. Check subdivision and 6,570 analytic crossings; compare
  2,976 raw native solver requests. Retain endpoint, tangent and plateau tie-policy
  differences explicitly, separately from pulse cancellation and command encoding.

* Explore constant-rate clock bounds from explicit observation brackets and rate
  bands. Preserve feasible rate/offset regions, degeneracy and conflict provenance;
  check 495 projections against independent constraint intersections. Transport
  timestamp validity and varying-rate estimation remain separate obligations.

* Explore nominally separated host/print/device clocks, exact anchored affine
  conversion, explicit integer rounding and bounded 32-bit counter lifting.
  Share the print domain with trajectory history. Retain one-tick differences
  from upstream floating conversions as observations, not implicit compatibility.

* Close record-update escapes through 29 exported accessors of opaque motion,
  timing, pressure, machine and compiler candidates. Preserve getter names/types
  while using ordinary functions; verify each boundary with an external GHC probe.

* Explore a trajectory-history contract with typed print times, explicit
  per-consumer support and completion, publication readiness, and whole-piece
  reclamation. Check 5,460 interleaved transitions against an independent oracle
  and stream exact input shaping while reclaiming old trajectory pieces.

* Explore centered finite input-shaping kernels with exact convolution composition,
  explicit past/future support and Cartesian-before-actuator ordering. Compare
  11,970 native Cartesian/CoreXY positions and 1,260 support values, including
  impulse inputs from all six upstream preset families.

* Explore pressure advance as exact triangular convolution over nominal quadratic
  extrusion pieces, with explicit coefficient units, eligibility and exterior
  support. Compare 850 observations with the actual native host C calculation;
  retain compiler/source provenance and exact discrepancy witnesses.

* Separate Cartesian-space admission, axis reference knowledge and Cartesian/CoreXY
  actuator maps. Require machine context in the finite compiler, accumulate its
  failures with extrusion failures, and apply Z path limits before planning.
  Verify 192 host admission and 54 inverse-coordinate cases; homing remains separate.

* Libraryify finite shared-IR compilation in an opaque newtyped Haskell monad.
  Emit relative motion, hold and completion-wait events with source locations;
  preserve fragment composition and tentative failure. Retain a mixed G-code
  example and timeline observations. The batch-envelope choice remains provisional.

* Explore a coordinated exact boundary envelope: two sweeps produce the greatest
  feasible squared-speed vector below proposals, with explicit reductions and
  fixed-endpoint failures. Check local lemmas with Z3 and complete-path lowering
  against both lookahead corpora. Preserve the original strict-contract witnesses;
  no rounding-repair or runtime representation policy is finalized.

* Compose extrusion admission with geometric limiting and mixed spatial/filament
  lookahead. Preserve the original auxiliary acceleration ceiling when physical
  limits tighten. Check raw XYZE inputs against 18 upstream mixed-motion scenarios,
  plus a G-code-to-lookahead integration witness; interfaces remain provisional.

* Add a provisional extrusion admission boundary with role-specific filament
  newtypes, coherent area/length quantities, accumulating typed faults and
  surviving small-deposit notices. Compare 630 cases against the pinned host;
  connect its speed-jump ceiling to geometric junction constraints in a test.

* Initialize the Cabal executable scaffold. Controller designs remain pending approval.
* Inventory the complete pinned Klipper host source; semantic coverage remains open.
* Add an experimental embeddable Klipper-dialect G-code frontend and shared IR.
* Preserve source diagnostics, accumulating independent errors and retaining warnings.
* Add a thin JSON-lines client, incremental sessions and embedded-language lowering.
* Check accepted modal sequences against upstream Python handlers and test client error recovery.
* Retain provisional newtyped monad and look-ahead representation bake-offs separately.
* Add quoted extended parameters, named modal state save/restore and G-code offsets.
* Keep saved modal records separate from the frontend's named-state environment.
* Expand upstream differential checks to 305 sequences and expose frontend homing offsets.
* Record the distinction between frontend/backend compatibility surfaces and internals.
* Compare fragment-returning and monadic-emission frontend interfaces in a separate
  composition experiment, with local-state, cursor and failure-boundary witnesses.
* Factor a thermal candidate into control demand, time-stamped authorization and
  output scheduling; keep normalized gains and explicit initialization in the core.
* Compare upstream coalescing with an explicit zero-on-inhibition policy using
  Haskell witnesses and archived upstream thermal traces.
* Add a provisional dimensioned newtype vocabulary and normalized exact braking
  algebra; check dimension separation with GHC and exact laws with Z3.
* Record physical-envelope requirements and units-library alternatives without
  selecting a dependency or claiming floating-point equivalence.
* Factor G-code decoding from modal execution and expose a provisional opaque
  prepared-block API. Accumulate independent whole-block diagnostics during
  preparation while retaining execution-time state obligations and the existing
  incremental interpreter's failure behavior.
* Compare exact and floating braking expressions on printer-scale workloads;
  retain per-strategy exact witnesses and report stopping-distance and speed
  discrepancy bounds. Archive source/compiler provenance and a solver check of
  the speed-error reporting inequality. No runtime number type is selected.
* Add a provisional scalar trajectory candidate: exact squared-speed distance
  partition, typed floating phase lowering, and direct/phase-sequence sampling.
  Connect braking bounds without intermediate square roots; compare 381 timing
  cases with the actual upstream method and check phase continuity and integrals.
* Add a pure lookahead-window candidate with auxiliary cruise bounds, backward
  annotations, forward peak propagation and explicit lazy-release suffixes.
  Compare 2,688 actual upstream queue events and retain the measured numeric
  contract mismatch between floating choices and strict exact trajectory inputs.
* Derive junction constraints independently from typed XYZ geometry and physical
  policy. Compose those constraints with lookahead across 3,312 upstream events,
  including 3D paths, explicit external limits, and retained predecessor state.
