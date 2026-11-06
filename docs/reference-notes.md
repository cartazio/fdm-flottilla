# Functional Print Controller Fleetholm

Author: Carter Schonwald

A Haskell host compiler and runtime system, developed as an embeddable library.
The current working slice is a Klipper-dialect G-code frontend that elaborates
into shared IR. All API and representation designs remain provisional for
Carter's review. Passing tests is not design approval.

## Run the first slice

From this directory, with native GHC 9.14.1 and Cabal:

```powershell
cabal build all --offline
cabal run fleetholm --offline -- klipper examples/modal.gcode
cabal test all --offline --test-show-details=direct
```

The client emits JSON lines for motion requests, dwell, synchronization and the
final frontend state. It reads stdin when the file is omitted or `-`. Diagnostics
include filename, line and column on stderr. Errors produce a nonzero exit code.
Default execution stops at the first failed input line; `--keep-going` resumes
from the last successfully accepted session and still exits nonzero.

This is interpretation and IR emission, not physical execution. Nothing connects
to a printer. Machine positions are virtual frontend coordinates initialized to
zero, not measurements or assertions about a homed machine.

## Library surface under review

- `Fleetholm.GCode.Klipper`: source syntax, parsing, the opaque `GCode` implementation
  monad, opaque sessions, session snapshots, interpretation and embedding lowering.
- `Fleetholm.IR`: a small shared IR with an explicit extension parameter. This
  slice provides motion requests, dwell, synchronization and embedded payloads.
  `Program Block` can contain native operations and embedded G-code together;
  lowering produces `Program Void`. G-code does not define the IR's vocabulary.
- `Fleetholm.Diagnostic`: source locations, warnings, errors and an accumulating
  `Validate` applicative. Its constructor is hidden and it has no `Monad` instance.

For example, `run initial (interpretText "part.gcode" source)` returns a report
containing either errors or `(Program Void, Session)`. The computation is pure.
Applications can retain sessions between calls and consume IR without the CLI.
`parseBlock` makes G-code syntax available independently of interpretation.

An additional provisional boundary separates state-independent preparation from
modal execution:

```haskell
prepareBlock      :: Block -> Report PreparedBlock
interpretPrepared :: PreparedBlock -> GCode (Program Void)
```

`PreparedBlock` is opaque. Preparation decodes supported command forms and checks
their independently meaningful parameters across the whole block, accumulating
errors and warnings. Conditional fields retain dialect semantics: for example,
`MOVE=0` does not require a meaningful `MOVE_SPEED`. Preparation does not resolve
relative coordinates, modal feed, saved-state names or arithmetic involving the
entry session. A prepared block may be reused with different sessions; it captures
no session. Execution retains the same tentative-state contract as other `GCode`
computations, and prepared fragments compose through that implementation monad.

Warnings belong to the preparation report and are not replayed by execution.
Clients retain that report separately from reports for each execution, including
failed executions. Parsing diagnostics likewise belong to `parseBlock`'s report.
This staged API deliberately permits different diagnostic timing: it can report a
bad parameter in a later command even when an earlier command would fail on a
missing saved state. Existing `interpretBlock` decodes and executes one command at
a time, stopping at the first failed command; it has not been switched to eager
whole-block preparation. The CLI continues to use incremental interpretation.

The named `GCode` newtype hides a strict state/error/warning implementation.
A failed `run` returns warnings and errors but no tentative session or emitted
IR. Run per command to accept commands incrementally, or per block to expand a
block atomically in frontend state. This is not a rollback mechanism for physical
effects. Integration with a planner and live runtime still needs design work.

## Dialect and coverage

The reference is Klipper commit
`0cee841e31d701595b3e509a0b502f6e320f52a8`, in the sibling reference checkout
`../upstream/klipper`.

Implemented in this slice:

- `G0`, `G1`: XYZE modal motion, omitted coordinates, inherited feed, compact
  words, lowercase spelling, ordinary signed decimal spellings, semicolon comments.
- `G90`, `G91`, `M82`, `M83`: Klipper's coordinate/extrusion mode interaction.
- `G92`: partial or all-axis logical origin changes without motion.
- `M220`, `M221`: feed and extrusion override, including continuity of logical E.
- `G21`: millimeter mode; `G20` is rejected, as in the reference dialect.
- `G4 P...`: dwell in milliseconds; `M400`: synchronization request.
- `SAVE_GCODE_STATE`, `RESTORE_GCODE_STATE`: named modal snapshots, optional
  XYZ repositioning and continuity of extrusion across restoration.
- `SET_GCODE_OFFSET`: direct/relative logical offsets with optional motion.
- Extended `KEY=value` parameters preserve case-sensitive values, quoted spaces,
  escaped characters and comments outside quotes. Extended numeric values admit
  exponent notation; traditional word syntax retains its separate E word.
- Traditional line-number/checksum syntax is retained. Checksums are not verified,
  matching the reference dispatcher's behavior for this slice.
- Duplicate words use the last value, with a warning. Unused parameters warn.
  Independent numeric field failures accumulate; warnings survive failure.

Macros, additional axes,
homing, heaters, configuration linking, status requests,
look-ahead integration and live runtime services are not implemented here.
Unsupported commands are diagnosed explicitly. Homing offsets in frontend state
do not imply a homing implementation or knowledge of physical position.

The Haskell frontend rejects nonfinite values and arithmetic overflow. Diagnostic
accumulation and warning emission are deliberate candidate behavior, not claims
of exact upstream error-message or failure-state compatibility. Accepted-command
comparison is separate from those choices.

## Several denotations

Klipper's front and back chrome are distinct from the internals. G-code syntax,
configuration and status presentation belong to frontend adapters; firmware
schemas, wire formats and transports belong to backend adapters. Selected
compatibility requirements constrain those boundaries without prescribing the
internal representation. For example, saved G-code state is frontend bookkeeping;
restoring with movement emits an ordinary shared motion request.

Frontend elaboration includes modal state and diagnostics. The shared IR contains
requested motion, not an already planned velocity profile. `IR.geometry` yields
ordered straight segments, erasing feed, dwell, barriers and source locations.
Tests explicitly demonstrate that two programs can have the same geometric view
and different temporal/execution information. A scalar timed-trajectory candidate
is explored below; it is not yet connected to shared IR lowering. Device-execution
denotations remain future work, not implied by geometric agreement.

The four-component `XYZE` type and validated finite `Double` wrappers are initial
representation candidates. They are not decisions about all-axis or final numeric
representation. Native IR moves update the frontend's current position but retain
its logical origin and modal feed; that embedding contract is also under review.

Exact reference arithmetic establishes properties of the chosen mathematical
command model. It does not establish physical positioning accuracy. In particular,
converting a finite `Double` to `Rational` preserves that floating encoding; it
does not recover an exact intended real value or remove calibration/model error.
Fine root enclosures can certify a nominal tick-rounding decision, but their width
is not a measured timing or positioning accuracy. No physical error budget or
production requirement for rational arithmetic has been established.

## Evidence and reproducibility

`tools/inventory.py` inventories every tracked `klippy/` file, hashes its bytes,
extracts Python definitions, field writes and selected registration/lookup sites,
and lists supporting scripts/test fixtures. C extraction is lexical only. The
inventory records 214 host files and 3,797 Python definitions; this is syntactic
coverage, not a claim of complete semantic review or completed analogue designs.

`tools/gcode_oracle.py` executes upstream's actual `gcode.py` and
`extras/gcode_move.py` against a captured motion sink, then compares the built
Haskell client on 305 deterministic sequences, including named state restoration,
offset adjustment and quoted parameters. The oracle checks requested motion
and final frontend state (including homing offset), not the planner, physical
behavior or error recovery. Five separate client checks exercise candidate
diagnostics and error recovery without claiming upstream failure equivalence.
The numeric comparison uses relative tolerance `1e-12`, absolute tolerance `1e-10`.
Every generated case, expected result, actual result and stderr is archived.

```powershell
uvx ruff check tools
uvx pyright
uv run --no-project --with tzdata python tools/inventory.py ../upstream/klipper
uv run --no-project --with tzdata python tools/gcode_oracle.py ../upstream/klipper
```

Generated artifacts live in `research/generated`, named with New York time and
SHA3-256 content hashes. New reports preserve earlier reports.

The private `candidates` library retains the earlier one-axis diagnostic/monad
bake-off and three look-ahead boundary variants. Those experiments are separate
from the working frontend. The look-ahead experiment covers only the scalar
backward braking-bound recurrence, not Klipper's full planning algorithm.
Its 22,143 path/terminal cases are bounded exhaustive tests, not a universal proof.

`Fleetholm.Reference.Composition` adds two experimental frontend interfaces: returning a
complete IR fragment, or emitting through an opaque `Compile` implementation
monad with a separate `Frontend state` newtype for local state. A relative-path
input frontend exercises both, interleaved with native movement. The compiler
owns the cursor at this experiment's interpretation stage and derives it from
emitted motion; frontend-local feed state is passed and returned separately.
The tests compare outputs, state, warnings, source partitioning and failure
boundaries. This experiment does not change the working G-code implementation,
choose a complete coordinate model, or submit output to a runtime. Its source
comments explain the competing interfaces and their costs for review.

The private thermal experiment separates three meanings: sampled control-law
demand, authorization at the observation time, and output scheduling. PID gains
are normalized in `Fleetholm.Runtime.Thermal.Control`; the `/255` Klipper convention is
in the fixture adapter. PID initialization takes an explicit sample. Relay
hysteresis is a separate pure kernel. Independent parameter errors accumulate.

`Fleetholm.Runtime.Thermal.Output` retains inhibition as an explicit authorization
result, stamped with the time at which it was checked. Scheduling consumes that
result rather than accepting a second, potentially mismatched observation time.
Two policies remain available: `CoalesceInhibited` reproduces the inspected
upstream suppression behavior; `EmitInhibited` emits a zero transition when
authorization is withdrawn and the previous output is nonzero, even when the
change is below the ordinary suppression threshold. It uses the configured
output delay; it does not claim instantaneous physical actuation.

The Haskell tests consume an archived fixture captured from actual upstream PID,
relay and PWM-gate methods: 53 sequences, 3,887 observations. They compare power
demand, derivative/integral state, relay state and scheduled output decisions,
with relative/absolute numeric tolerance `1e-12` and exact suppression decisions.
Separate examples distinguish the two inhibition policies. Python is used only
to regenerate upstream reference data; the Haskell test run reads the archived
text fixture and does not invoke Python.

The thermal candidate rejects non-increasing PID sample times, nonfinite
arithmetic and invalid parameter domains explicitly. These are proposed policies,
not claims of upstream failure compatibility. Sensor conversion, temperature
display smoothing, heater verification, plant dynamics, live lifecycle handling
and physical output remain outside this experiment. Reference generation is
`uv run --no-project --with tzdata python tools/thermal_reference.py ../upstream/klipper`.

`Fleetholm.Mechanics` is a small newtype alternative for coherent mechanical
quantities, parameterized separately by dimension and scalar representation.
Its current calculation units are millimetres and seconds. It provides explicit
conversions and dimension-changing operations such as `squareSpeed` and
`brakingBudget`; it has no `Num` instance for quantities. Dimensions have nominal
roles. The Haskell tests invoke GHC on negative fixtures to verify that both
mixed-dimension addition and cross-dimension `coerce` are rejected. Quantity
construction assigns units; admissible physical ranges are separate checks.

`Fleetholm.Reference.Braking` gives the exact nonnegative braking recurrence a normal
form: a summary's squared-speed budget is capped by its squared-speed limit.
The boundary constructor enforces the nonnegative domain. The test workload
uses speed/acceleration scales from the pinned Ender 3 V2 configuration, and
checks exact recurrence agreement and partitioning. The four counterexample
queries in `research/proofs/braking-normal-form.smt2` returned `unsat` with
Z3 5.3.3: normalization, composition denotation, canonical bounds and canonical
associativity. Reproduce with `z3 research/proofs/braking-normal-form.smt2`.
These are exact-arithmetic results, not floating-point, timing or full-planner
equivalence.

The numerical probe in `test/numerics/BrakingProbe.hs` compares those exact
braking bounds with native `Double` calculations. The workload scale comes from
the pinned Ender 3 V2 configuration: speeds up to 300 mm/s, accelerations from
100 to 3000 mm/s², and at most 235 mm total length in a workload. The generated
67 workloads include uniform subdivisions, 4096 short segments, changing caps
and accelerations, a decimal cap-equality case and an empty input. They are
scalar recurrence inputs, not claims about feasible complete toolpaths.

The packed sequential calculation and right-associated normalized summaries
are checked at every suffix boundary. Left-associated, balanced and four
chunked reductions are checked at each workload's entry boundary. Each grouped
expression is also evaluated exactly and checked against `Fleetholm.Reference.Braking`.
No floating `Semigroup` or `Monoid` instance is asserted.

With GHC 9.14.1, all 202,244 numerical observations were finite and inside the
speed envelope. Across these samples the largest equivalent stopping-distance
discrepancy was approximately `6.91216e-13 mm`, and the largest conservative
speed-error upper bound was approximately `9.78499e-12 mm/s`. The former is
about `5.52973e-11` of the reference XY microstep distance, `0.0125 mm`. That
comparison supplies physical scale; it does not prove equal step sequences.
Results and exact worst-case witnesses are recorded separately for each strategy.
The strategy sample sets differ as described above; their global maxima are not
a uniform all-boundaries comparison or a performance benchmark.

Discrepancies are calculated as exact rationals from the actual binary floating
encodings, including input conversion and arithmetic. Equivalent stopping-distance
error is `abs(delta(v²))/(2*a)` at the inspected segment's acceleration. For
squared-speed bounds `x,y` in `[0,U²]`, the speed discrepancy is bounded by
`U*abs(x-y)/(x+y)` when `x+y>0`; both zero gives zero error. The probe uses
`U=300 mm/s`. `research/proofs/speed-error-bound.smt2` checks this inequality over
exact reals; Z3 returned `unsat` for its negation. It is a bound on each observed
discrepancy, not an a priori bound on all possible floating-point executions.

Run `cabal test numerics --offline --test-show-details=direct` to reproduce the
Haskell experiment. After building, `tools/braking_probe.py` captures its output,
the solver result, compiler version, executable hash, source hashes and reference
configuration hashes:

```powershell
uv run --no-project --with tzdata python tools/braking_probe.py ../upstream/klipper --solver PATH_TO_Z3
```

This sampled evidence gives no engineering reason to reject these `Double`
expressions at the inspected scale. Numeric representation remains a design
choice for review; full trajectory, clock conversion and device observations
still need their own analysis.

`Fleetholm.Motion.Trajectory` connects squared-speed analysis to a single-segment
time-indexed trajectory candidate. Its opaque request validates positive path
length and acceleration, nonnegative squared endpoint speeds, a positive squared
speed limit, and endpoint reachability. Independent field errors accumulate;
dependent checks follow valid fields. A zero-length source operation belongs to
the frontend/geometry adapter rather than this nonempty path-segment constructor.

For length `d`, acceleration magnitude `a`, squared endpoint speeds `u,w`, and
squared limit `c`, the exact reference partition uses:

```text
peak² = min(c, a*d + (u+w)/2)
accel_distance = (peak²-u)/(2*a)
decel_distance = (peak²-w)/(2*a)
cruise_distance = d - accel_distance - decel_distance
```

The endpoint inputs are already squared-speed quantities: braking analysis can
feed this boundary without an intermediate square root or velocity rounding.
The plan is an exact reference representation, not a decision to use rational
arithmetic in the runtime. Z3 returned `unsat` for the negated partition
invariants in `research/proofs/trajectory-partition.smt2`: nonnegative phase
lengths, total-distance conservation, valid peak bounds, and either zero cruise
distance or reaching the speed limit.

`timePlan` lowers the partition to typed `Double` phase durations, taking square
roots at this boundary. Ramp duration uses distance divided by mean speed.
The emitted `Phase` sequence carries local start time, duration, path offset,
start speed and signed acceleration; zero-duration phases are omitted. Mechanical
quantity operations now include time, distance integration and velocity advance.
`sample` evaluates the three-part profile directly; `samplePhases` evaluates its
explicit phase sequence. Both reject times outside the segment and define the
final endpoint explicitly. Tests additionally integrate phases and check their
endpoint velocities, so endpoint observations cannot conceal a bad integral.

The laws suite compares 381 cases with actual pinned `Move.set_junction` timing
calculations, using relative tolerance `1e-11` with the same absolute floor.
The fixture generator compiles only that upstream method from its AST, supplies
its distance/acceleration fields, and records its phase durations and velocities.
Peak selection is the stated analytic scalar construction, not a comparison
against Klipper's full lookahead or minimum-cruise-ratio selection. The suite also
checks phase time/position/speed continuity, sampled path bounds, two evaluation
forms, and direct braking-bound integration. Regenerate reference observations
with `uv run --no-project --with tzdata python tools/trajectory_reference.py ../upstream/klipper`.
This candidate does not yet project the scalar path onto axes, generate device
steps, place segments on a runtime clock, or manage queue/history ownership.

`Fleetholm.Motion.Window` is a separate pure candidate for lookahead selection,
including minimum-cruise-ratio bounds and lazy prefix release. Geometry supplies
five squared-speed constraints per input: entry/peak limits, acceleration budget,
and the auxiliary cruise-entry limit and cruise budget. The constructor checks
independent field domains before relationships between those bounds.

The backward pass emits annotations with either a selected peak or a dependency
on a preceding peak. A forward pass resolves those dependencies. `select Lazy`
returns the settled prefix and untouched retained suffix; `select Drain` requests
the whole window. The result carries caller payloads alongside selected entry,
peak and exit squared speeds. It does not mutate an owned queue, assign timestamps
or submit device work. A window that would emit a nonpositive peak is rejected
explicitly rather than yielding an unusable positive-length trajectory.

The reference experiment executes the actual pinned `Move` and `LookAheadQueue`
classes, with their startup dependencies excluded. It appends real geometric
segments, requests lazy release every one or three additions, then drains twice.
The 120 scenarios cover short/long straight segments, reversals, corners, shallow
zigzags and varying feed, with acceleration 100 or 3000 mm/s² and minimum-cruise
ratios 0, 0.5 or 0.9. Upstream geometric/junction constraints are the candidate's
inputs; this does not establish an independent Haskell geometry implementation.

Across 2,688 events the candidate matches release counts, ordering, retained
suffixes and 3,708 selected speed triples. The corpus includes 1,272 holds and
1,176 partial releases. Numeric comparison uses tolerance `1e-11 * max(1,abs(x),abs(y))`;
release decisions and retained payloads are compared exactly. Regenerate with
`uv run --no-project --with tzdata python tools/lookahead_reference.py ../upstream/klipper`.

The composition experiment also exposes a remaining numeric-contract mismatch:
3,622 choices lower through the strict exact trajectory constructor and match
upstream phase durations, while 86 are rejected by its exact reachability check.
The largest excess, measured as `abs(entry²-exit²)/(2*a) - distance`, is
approximately `5.68434e-15 mm`. Actual upstream observations include a tiny negative
cruise duration in the retained worst-case witness. These are floating rounding
effects at a physical scale far below the inspected machine resolution; they
do not justify rejecting `Double`. The tests explicitly characterize the mismatch
and preserve it. They do not claim that all selected moves currently compose
through the exact constructor. The relationship between the floating analysis
contract and exact reference contract remains for design review; no tolerance,
rounding repair or final runtime number type has been selected.

`Fleetholm.Motion.Junction` independently derives those constraints from a nonzero XYZ
displacement and physical policy. Its validated segment contains Euclidean length
and a dimensionless direction, with typed speed, acceleration and junction-deviation
limits. Joining a segment to a predecessor computes forward reachability, the
corner-deviation constraint, the mid-segment contact constraint and the auxiliary
cruise bound. Additional squared-speed ceilings are explicit inputs for other
axes or machine-specific rules; zero can require a stop. A new pending chain is
explicitly distinguished from a chain with a predecessor.

The segment constructor accumulates independent invalid fields. Zero XYZ travel
is rejected at this geometric boundary; it is not silently reinterpreted as an
extrusion-only move. Machine admission and extrusion-only motion are separate
passes described below; tool transforms, additional axis implementations and
runtime ownership remain separate work.

The geometry reference mode supplies raw displacements and policy values to the
Haskell candidate. Upstream-derived constraints are used only as expected results.
The replay carries our retained segments across flushes, derives newly appended
segments from our predecessor state, and feeds our constraints into `Window`.
All 144 scenarios, 3,312 append/flush events and 4,572 selected moves agree with
the reference, including 3D turns and vertical reversals. Release identities and
retained suffix identities are checked exactly; constraints and selected speeds
use tolerance `1e-11 * max(1,abs(x),abs(y))`. Direct tests also cover normalized
directions, axis permutation, short-segment contact limits and external stops.
Regenerate with `uv run --no-project --with tzdata python tools/lookahead_reference.py ../upstream/klipper --geometry`.
This extends independent Haskell coverage through geometry and lookahead; the
floating-to-exact trajectory composition issue described above remains open.

`tools/capture_test.py COMPONENT` archives the output of a built native Cabal test
component, with compiler/executable, Haskell source and reference-fixture hashes.
The window/trajectory witness is retained in the generated laws-test output as
well as the upstream fixture. A successful characterization test does not mean
the documented composition gap is resolved.

Units-library research remains provisional. The inspected sources include
[linear's affine interface](https://raw.githubusercontent.com/ekmett/linear/master/src/Linear/Affine.hs)
and [metric operations](https://raw.githubusercontent.com/ekmett/linear/master/src/Linear/Metric.hs),
[dimensional 1.6.2](https://hackage-content.haskell.org/package/dimensional),
[units and its linear integration](https://raw.githubusercontent.com/goldfirere/units/master/units/README.md),
[units-list](https://github.com/ashokkimmel/units-list),
[simple-units](https://hackage-content.haskell.org/package/simple-units), and
[uom-plugin](https://github.com/adamgundry/uom-plugin).
No units library has been adopted or locally build-tested in this comparison.
The newtype alternative is executable; package suitability still requires API,
toolchain and domain review. Numerical tests outside plausible operating ranges
serve invalid-input rejection, not engineering arguments for a representation.

The newtype alternative now also covers extrusion admission in
`Fleetholm.Motion.Extrusion`. `FilamentTravel` names the role of a signed length;
an opaque internal `FilamentPerPath` is derived from that amount and the path.
`Spatial Segment` and `FilamentOnly` choose the path interpretation explicitly.
The mechanics vocabulary adds area and same-dimension division, without a
general units dependency or a `Num` instance for quantities.

The policy is supplied as validated physical values: nozzle diameter, filament
area, maximum deposited cross-section, filament speed/acceleration/travel limits,
and instantaneous filament-speed allowance. It intentionally does not parse
configuration or infer its defaults. Thermal permission is an explicit input;
this pure operation does not own temperature observations or their freshness.
Admission returns typed faults and notices without fabricated G-code locations.
Independent cold/distance/cross-section failures accumulate, and the small-deposit
exception remains visible even when an independent failure prevents admission.
This differs deliberately from upstream's first-error reporting, while matching
its accept/reject decisions on the reference corpus.

For admitted motion, filament speed is `r*v_path`. At a junction, its jump is
`(r_next-r_previous)*v_junction`; limiting the jump yields a squared-speed ceiling.
The function intersects that ceiling with a finite caller-supplied bound, so equal
ratios require no infinity sentinel. A composition test feeds this ceiling into
the geometric junction analysis. Retractions and moves with no XY travel receive
filament-derived path limits; callers must apply these before geometric planning.
The prototype exposes pressure-advance eligibility, but implements neither its
filter nor queue projection. Zero filament displacement requires no thermal
permission and supplies ratio zero for travel/deposition junctions.

The reference fixture executes the pinned upstream `PrinterExtruder.check_move`
and `calc_junction` methods with mocked policy and thermal permission. All 630
admission cases agree; speed/acceleration caps and junction bounds agree for the
225 accepted cases at tolerance `1e-11 * max(1,abs(x),abs(y))`. Cases include
retraction, pure extrusion, vertical-only travel, planar/3D travel, zero extrusion,
small-deposit and distance/cross-section boundaries, and zero corner allowance.
Our accumulating failures include the upstream first failure; extra diagnostics
are independently checked by direct tests. Generate the immutable fixture with
`uv run --no-project --with tzdata python tools/extrusion_reference.py ../upstream/klipper`.
Python is only the source-reference harness; the candidate and its replay are
Haskell. This does not cover upstream's sub-nanometre XYZ fallback, normalization
across multiple extra axes, heater ownership, pressure advance, device output,
or an end-to-end extrusion-only planner. API and policy choices await Carter's
approval alongside the other candidates.

`Fleetholm.Motion.Prepare` composes extrusion admission, physical limiting, geometric
junctions and scalar lookahead constraints. Its input distinguishes a spatial
request (geometry policy plus filament travel) from a filament-only request
(requested speed, auxiliary cruise-acceleration ceiling and filament travel).
The extruder policy supplies the latter's physical speed/acceleration limits;
there is no artificial large acceleration placeholder. A zero filament-only
request produces no planner input. Filament-only adjacency imposes a stop at
both ends, while spatial adjacency combines geometry with the extrusion
speed-jump constraint. Callers retain ownership of predecessor selection and
lazy-release state.

This composition exposed a distinction in acceleration limiting. A segment
starts with physical acceleration `a` and auxiliary ceiling `(1-mcr)*a`.
Applying an independent acceleration limit `b` yields physical `min(a,b)` and
auxiliary `min((1-mcr)*a,b)`; recomputing `(1-mcr)*min(a,b)` would tighten the
auxiliary bound a second time. `Junction.limitSegment` therefore stores and clips
the two ceilings separately. Physical limits intersect, commute and are
idempotent on the tested inputs. This operation also preserves geometric length
and direction rather than reconstructing them after admission.

The mixed reference harness executes actual upstream extrusion admission,
geometric junctions and lookahead over deposition, retraction, vertical travel,
filament-only moves, small deposits and 3D/planar paths. The Haskell replay starts
from raw XYZE displacements and original policy, derives its own constraints,
and carries its own retained moves between flushes. It matches all 18 scenarios
and 396 append/flush events; expected constraints are assertions, never inputs
to the candidate. Numeric comparisons use the same `1e-11` relative/absolute
tolerance as the geometry fixture; released/retained identities match exactly.
Regenerate with `uv run --no-project --with tzdata python tools/motion_reference.py ../upstream/klipper`.

A separate Haskell test feeds ordinary modal G-code through the library
interpreter and a fixed-policy test adapter into mixed-motion lookahead. That
adapter handles the motion-only test program, not dwell/barrier scheduling or
the complete shared IR. The candidate remains a pure compiler pass, with no
new execution monad or runtime ownership model selected. Its original reference
corpus excludes machine admission, multiple extruders, timed trajectory lowering,
pressure advance and hardware. The passes below extend some of those boundaries;
the strict floating-to-exact trajectory mismatch remains separately observed.

`Fleetholm.Motion.Envelope` is a separate exact whole-path alternative for the numeric
contract mismatch. Proposed squared speeds are ceilings. Each positive-length
segment supplies its unchanged distance and acceleration, hence an exact budget
`b_i = 2*a_i*d_i`. The shared boundary ceiling is the minimum of the two adjacent
proposals. A backward sweep computes `r_i = min(c_i,r_(i+1)+b_i)`; a forward sweep
computes `u_(i+1) = min(r_(i+1),u_i+b_i)` beginning at `u_0=r_0`.

The result is the greatest componentwise vector under the supplied ceilings
with `abs(u_(i+1)-u_i) <= b_i`. Backward induction bounds every feasible competitor
by `r`; forward induction bounds it by `u`. The forward step also preserves the
backward inequality, establishing feasibility. Exact segment partition then
chooses a peak no larger than the proposed one. No distance or acceleration is
changed. Each resolution exposes entry/peak/exit reductions as squared-speed
quantities. Optional fixed endpoints are commitments: if the greatest envelope
cannot meet one, reconciliation reports failure instead of changing it.

Tests compare 648 three-segment cases with an exhaustive integer oracle and
check fixed endpoints, adjacent proposal disagreement, idempotence, exact shared
boundaries and nonnegative distance partitions. Z3 verifies four local exact-real
lemmas in `research/proofs/envelope-sweeps.smt2`; the induction above relates them
to finite paths. This is an algebraic argument with implementation tests, not a
machine-checked refinement proof of the Haskell code. `tools/verify_smt.py` archives
solver/query hashes and rejects parser errors, stderr, wrong result counts and
nonzero exits, even when some `unsat` results were printed.

All 3,708 selected moves from the 120 complete lookahead paths lower through this
alternative. It changes 312 moves, with maximum squared-speed reduction
`1.1368683772161603e-12 mm^2/s^2` and maximum equivalent local stopping-distance
reduction `5.684341886080802e-15 mm`. The separate 18-path mixed-motion corpus
also lowers completely. Exact reductions and the worst witness are archived in
the laws-test output. Timed final phases are integrated independently of the
sampler's pinned endpoint and checked against length and exit speed using the
existing numeric comparison tolerance. The G-code composition test now also
passes through this envelope alternative to timed phases.

This does not replace the strict constructor or silently repair its callers.
It is a candidate policy for complete paths, not a selected runtime number type.
The corpus reassembles lazy-release outputs before reconciliation; it therefore
does not establish suitability for online emission with committed boundaries.
It proves neither preservation of the exact minimum-cruise fraction nor device
output equivalence, and has no performance claim. A streaming design must carry
its commitment boundary explicitly and handle the documented infeasibility result.
The original 86 strict-contract rejections remain tested as observations of the
unmodified floating-to-exact interface.

`Fleetholm.Motion.Compile` moves the finite-program composition into an embeddable
library candidate. Its opaque newtyped `Compile` monad is ordinary Haskell over
fixed settings, a tentative cursor, pending motion and output. `emit` accepts
located shared-IR nodes; `emitProgram` composes fragments; `position` exposes the
tentative cursor to native clients. There is no reified AST of Haskell effects
and no G-code dependency in this compiler module. The input and emitted timeline
are data languages, while host composition uses the monad.

This particular candidate chooses the exact envelope alternative for each
completed batch. It emits `Motion`, `Hold` and `AwaitCompletion` events, retaining
source locations. Dwell drains pending motion at rest and advances the relative
print timeline; a completion barrier drains and emits a wait target without
inventing elapsed time. These distinctions come from inspecting the pinned
host's `dwell`, `wait_moves`, `cmd_G4` and `cmd_M400` implementations. They are not
a claim of reactor or MCU compatibility. Final success drains the remaining
batch, but simply composing fragments inside a run adds no planning boundary.
Zero-displacement motion emits no trajectory; zero-duration dwell and empty
completion barriers remain observable.

`PrintOffset` is a distinct newtype for relative print time, separate from local
phase duration, host monotonic time and MCU ticks. Scheduled motion retains its
source endpoints, scalar profile and XYZE projection. Interior position samples
use the scalar path parameter; source endpoints are explicit observations.
Timeline accumulation rejects nonfinite results and a positive interval that
cannot advance its floating representation. No device clock conversion is chosen.

All compiler output remains tentative until `run` succeeds. On failure, notices
survive and no partial trace or updated cursor is returned, including when an
earlier dwell already caused an internal batch drain. Batch-level failures are
located at the first statement of the affected batch, not attributed solely to
that statement. Settings and thermal permission are explicit fixed inputs to this
finite compiler run. This is not an implementation of live heater authorization,
configuration changes, bounded-memory streaming, or runtime submission.
The Cartesian-space machine admission described below is now required explicitly
by compiler settings. Selecting this candidate would also select its batch-envelope policy;
neither choice has received Carter's design approval.

Tests exercise native Haskell emission and G-code input, every fragment split of
the mixed program, source-location retention, nonzero shared motion speed,
rest at explicit boundaries, dwell/wait timing, 3D/process-axis interior projection,
zero motion and tentative failure after a prior drain. The reviewable input is
`examples/mixed-timeline.gcode`; its emitted event observations are retained in
the captured laws-test output. The existing CLI continues to emit its earlier
frontend IR and does not execute this experimental timeline.

`Fleetholm.Motion.Machine` separates configured axis intervals, caller-supplied reference
knowledge, tool coordinates, actuator coordinates and motion ceilings. Cartesian
and CoreXY share the inspected host's destination-admission rule. A moving axis
must be referenced and its destination must lie within its configured interval;
an unmoved unknown axis neither becomes known nor prevents an independent move.
Failures on independent axes accumulate. This is explicitly destination checking:
the source permits an already-out-of-range coordinate to move back into range,
and ignores an out-of-range coordinate that remains unchanged. The candidate
matches that surface rather than claiming whole-path containment or collision
checking. Whether to retain or replace that policy remains a design decision.

The opaque `Knowledge` value begins unknown. `establish` and `forget` update
specific axes as pure caller-supplied observations; neither performs homing or
proves a physical reference was acquired. Configured intervals never double as
unknown-state sentinels. Homing procedures, loss of position, carriage activation
and their runtime evidence remain outside this module.

`ToolPosition` and `ActuatorPosition` are distinct scalar-polymorphic newtypes
over coherent lengths. Cartesian is the identity map. CoreXY uses
`A=X+Y`, `B=X-Y`, `Z=Z`, with the inverse half-sum/half-difference map. These are
distance-coordinate transforms before step-count and rotation-distance conversion.
Exact rational roundtrip tests accompany comparison with actual upstream inverse
methods. The forward definitions were checked against the host-side C kinematics
source; no C step-generation implementation is claimed here. `Vector3` now lives
in a small shared module, so machine geometry does not depend on the planner.

For Z travel, `path_distance / abs(delta_Z)` converts Z speed and acceleration
ceilings into path ceilings. The compiler's settings require both a machine model
and explicit reference knowledge. Machine and extrusion admission failures
accumulate before dependent limiting and junction analysis; extrusion notices
survive a simultaneous machine failure. Limits intersect the prepared motion
while preserving the original auxiliary acceleration ceiling. A vertical G-code
test verifies the emitted profile's speed and 2.05-second duration for a 10 mm
move under 5 mm/s and 100 mm/s² Z limits.

`tools/machine_reference.py` captures actual `check_move`, `_check_endstops` and
`calc_position` behavior for both inspected host kinematics classes. The 192
admission cases span all eight reference-knowledge subsets, bounds, partial-axis
movement and recovery destinations; 54 inverse-coordinate cases cover both maps.
Acceptance and first-error classes agree, and path limits match at tolerance
`1e-11 * max(1,abs(x),abs(y))`. The candidate additionally reports independent
faults. The fixture mocks rails and limit application and excludes dual carriage,
homing motion, calibration, C iteration, MCU and hardware. Regenerate with
`uv run --no-project --with tzdata python tools/machine_reference.py ../upstream/klipper`.
Machine APIs and the compiler's admission policy remain provisional.

`Fleetholm.Motion.Pressure.Advance` gives pressure advance a separate exact trajectory
denotation. A nominal piece has positive duration, signed starting velocity and
acceleration, a nonnegative advance coefficient measured in seconds, and explicit
eligibility. Adjacent nominal positions are accumulated exactly from one initial
filament position. The `restExtended` constructor explicitly chooses stationary
exterior support; it does not infer that a live queue has the required future.
`Disabled` returns nominal motion. `Smoothed window` convolves
`p(t) + K*v(t)` with the normalized triangular kernel, with the advance term
disabled on ineligible pieces. Nominal motion on such pieces is still smoothed.

The caller supplies the full smoothing width; `halfWidth` reports the required
support on both sides of an observation. Normalize integration by
`u = (x-t)/h`, where `h` is the half-width. The kernel becomes `1-abs(u)`, and all
three coefficients of the transformed quadratic have length units. Integrating
the polynomial against this dimensionless weight therefore returns a length
without hidden time powers or a numerical quadrature grid. `travelDistance`
adds the coherent speed-times-time operation to the quantity vocabulary.

Exact tests cover constant preservation, the `K*v` displacement under constant
velocity, the triangular second moment, translation equivariance, piece refinement,
eligibility and anticipatory future support. `tools/pressure_oracle.c` includes
the actual pinned `kin_extruder.c` and `trapq.c` from the separate upstream checkout.
The native harness constructs explicit consecutive moves, parameter changes and
stationary exterior support, then calls the actual position calculation.
It performs no printer, queue-owner, MCU or step-generation activity.

All 850 native C observations across 70 scenarios agree with the exact Haskell
reference at tolerance `1e-11 * max(1,abs(expected))` mm. The maximum absolute
discrepancy is `3.6758744196655847e-14 mm`; its exact value and witness are retained.
Scenarios cover stationary, accelerating, cruising, decelerating and retracting
motion; eligibility and coefficient changes; five smoothing settings including
disabled; support crossing phase boundaries; and position translation. The
comparison includes conversion of exact input recipes into C floating encodings,
not just arithmetic on identical real inputs. These are kernel recipes, including
velocity discontinuities, not a claim that every recipe has passed machine
admission or the full motion planner.

Regenerate with `uv run --no-project --with tzdata python tools/pressure_reference.py ../upstream/klipper PATH_TO_NATIVE_CLANG`.
The generator first syntax-checks the complete C translation unit with warnings
as errors, then builds and records compiler, harness, upstream-source and executable
hashes. Ordinary Cabal tests replay the immutable observations without a C build
or Python dependency. The reference harness suppresses only unused-parameter and
unknown-attribute warnings from the included upstream translation unit.

This remains a kernel-level reference choice, not a hot-path representation or a
compiler/backend integration. The explicit global smoothing mode is separate from
the Python host's activation policy, which may disable smoothing when advance is
zero. Per-piece coefficients are already selected inputs; live parameter timing,
past/future retention, completion barriers, step quantization and device output
remain separate design obligations. The noncausal support requirement must be
preserved when that integration is designed. No pressure-advance API or execution
policy is finalized.

`Fleetholm.Motion.InputShaper` treats input shaping as a finite weighted sum of translated
trajectory observations. Its opaque exact `Kernel` contains canonical nonzero
weights keyed by time offsets. Given traditional delays `d_i` and weights `a_i`,
the constructor normalizes the weights to `w_i`, computes
`mu = sum (w_i * d_i)`, and evaluates:

```text
shape k p t = sum_i w_i * p(t + mu - d_i)
```

Unit total weight preserves constant position; zero first moment preserves
constant velocity. The constructor rejects zero total weight, combines coincident
impulses, removes zero coefficients and ignores irrelevant input order and delay
origin. Signed coefficients remain expressible. `isConvex` identifies nonnegative
normalized kernels; only those receive the sampled-position convex-hull claim.
There is no silent coefficient clipping or implicit vibration-tuning policy.

Kernel composition is exact finite convolution: offsets add and weights multiply.
Collecting equal offsets gives a canonical representation and a commutative
`Monoid`; its identity samples at offset zero. If two kernels have mass one and
first moment zero, the product has mass `1*1` and first moment `0*1 + 1*0`.
The law tests compare fused and sequential evaluations, associativity, identity,
commutativity, affine preservation, normalization invariances and sampled convex
hulls. These are exact-rational reference laws, not floating reassociation or
runtime performance claims.

`support` reports nonnegative past and future input requirements. The required
interval at time `t` is `[t-past,t+future]`; it encloses all nonzero sampling
offsets and also `t`. Composition requires at most the sum of the two requirements.
The minimum and maximum nonzero offsets always add exactly in finite convolution:
each extreme coefficient is a product of two nonzero extreme coefficients.
For convex centered kernels these extrema straddle zero, so past/future
requirements also add exactly. Signed centered kernels can be one-sided; opposing
one-sided offsets can need less than the sum of the nonnegative requirements.
A test witnesses that distinction. Future support means output may begin before nominal motion, while
past support extends its tail. These are trajectory facts for a runtime to honor,
not evidence that a live queue currently owns those intervals.

`shapeVector` applies independent kernels in Cartesian coordinates. The existing
machine map then converts the result to actuator distances. A checkable example
shows why different X/Y kernels generally cannot be moved after CoreXY mixing.
This factorization does not inherit the upstream dummy-move/callback-wrapper
mechanism. It does preserve the tested position observations of that mechanism.

`tools/shaper_oracle.c` compiles the actual pinned `kin_shaper.c`, Cartesian and
CoreXY callbacks with `trapq.c` from the separate upstream checkout. The generator
extracts the actual upstream preset definitions and their matrix helpers without
importing the host application. All six families (ZV, ZVD, MZV, EI, 2hump EI and
3hump EI) supply impulse inputs at three frequency/damping settings. Disabled,
asymmetric and signed kernels, three axis layouts and two trajectory recipes
complete 126 scenarios. The Haskell implementation consumes those impulses; this
does not claim a Haskell port of preset synthesis or calibration.

All 11,970 Cartesian/CoreXY position observations agree at tolerance
`1e-11 * max(1,abs(expected))` mm; the maximum absolute discrepancy is
`5.684341886080802e-14 mm`, with its exact witness retained. All 1,260 native
generation-window values agree within `1e-14` seconds, with maximum discrepancy
`1.295260195396016e-18` seconds. Native activation lead corresponds to future
input support, and native output tail to past support. Tests exercise both
optimized single-axis and general mixed-axis callbacks. One trajectory recipe
deliberately changes velocity direction discontinuously to examine kernel
boundaries; these recipes are not all machine-admitted motion plans.

Regenerate with `uv run --no-project --with tzdata python tools/shaper_reference.py ../upstream/klipper PATH_TO_NATIVE_CLANG`.
The generator syntax-checks C before compilation/execution and retains source,
compiler, executable, preset-input and output provenance. The harness locally
suppresses two upstream signed/unsigned size-comparison warnings; its compile
flags also suppress upstream unused-parameter and unknown-attribute warnings.
Cabal tests replay the immutable fixture without Python or C compilation.
Library builds and tests have no such warning suppression. Kernel APIs, numeric
representation, online queue ownership, live configuration changes, preset
synthesis and step generation remain open.

`Fleetholm.Runtime.History` makes trajectory publication, consumer progress and retention
separate operations. An opaque `PrintTime` wraps a coherent time quantity; it is
neither a host monotonic clock reading nor an MCU tick. Positive-duration payloads
are published into contiguous half-open intervals. The publisher chooses the
initial print coordinate and supplies every piece, including any stationary
exterior support. Closing publication forbids further appends and supplies no
implicit extrapolation or infinite timestamp sentinel.

A registered consumer has fixed nonnegative past/future requirements `(p,f)` and
an output cursor `c`. Reading output `[c,t)` requires input `[c-p,t+f)`. The request
must lie within retained, published input; a successful read does not advance
progress. `completeThrough` is the caller's report that the output prefix has
been completed. It validates monotonicity and availability, but performs no IO
and establishes no fact about device transmission, acknowledgement or physical
execution. Failed work can retry its read against the unchanged immutable state.

Readiness has three explicit cases: `ReadyThrough t`, `AwaitPublication`, and
`Exhausted`. The last means a closed publisher cannot supply another positive
output interval with this consumer's fixed support. It is not job completion.
The ready frontier is `publishedUntil - f`, so a noncausal transform cannot turn
unpublished future motion into an available read.

The retention boundary is `min_i (cursor_i - past_i)`, bounded by publication's
end. `reclaim` removes only complete pieces ending at or before that boundary;
it preserves the entire piece crossing it. Thus every remaining consumer's next
input interval is still present, provided that consumer's future has been
published. An inspection/history consumer can retain older data through the same
contract. With no consumers all published pieces are reclaimable; intended
readers must be registered first. Retiring a reader releases its retention claim
and does not cancel submitted motion. New readers cannot resurrect reclaimed
history. Old immutable states and returned batches can still retain payloads
under Haskell GC; this is a reference-lifetime model, not measured heap behavior.

The independent test model places integer-labelled pieces in 10 ms intervals and
enumerates all publication, fast-reader completion, slow-reader completion and
reclamation sequences through depth six: 5,460 checked transitions. It compares
read contents, reclaimable payloads, publication boundaries and consumer progress
against its own discrete state. Other checks cover accumulated invalid support,
late and duplicate subscribers, cursor regression, empty reads, closure and
reader retirement. An external-client check exposed that hiding a constructor
while exporting its record labels still permitted invalid record updates.
The candidate now exports ordinary accessor functions instead. GHC compile-fail
checks reject both negative-support forgery and fabricated publication progress.

A second test publishes a 2.5 mm accelerate/cruise/decelerate trajectory in 10 ms
pieces, with explicit stationary padding. An asymmetric input shaper begins
before nominal motion and retains its output tail. All 68 sampled streamed
positions equal the exact whole-trajectory denotation while 17 input pieces are
reclaimed during the run. This exercises the actual `InputShaper` candidate
against windows furnished by the history candidate; it is not a mock read count.

The source review motivating this boundary includes pinned
`extras/motion_queuing.py`, `chelper/trapq.c` and `chelper/itersolve.c`. Upstream
uses a shared maximum scan delay for active-queue retention and separately expires
diagnostic history. This candidate is a semantic alternative, not a behavioral
port of those queues or an implementation of their stepcompress flush policy.
Its read intervals exclude their right endpoint; algorithms that sample a flush
endpoint need an explicit endpoint contract in their adapter. Consumer support
is fixed for its registration. Live configuration transitions, mutable/C buffer
ownership, asynchronous workers, host/device clocks, step generation and motion
cancellation remain open. The finite compiler and CLI have not been wired to a
device runtime, and none of these APIs is finalized.

The history abstraction check prompted an audit of the earlier opaque candidate
types. External record updates could bypass pressure-window positivity, change
validated segment geometry, replace trajectory timing, and make compiler
schedule/trace fields inconsistent. A concrete external client compiled those
updates before the fix; hiding the constructors alone was insufficient.

All 29 exported record labels found on opaque types across `PressureAdvance`,
`Junction`, `Motion`, `Machine`, `Trajectory`, `Envelope` and `Compile` are now
ordinary accessor functions with the same getter names and types. Public input
specifications and explicitly public data records retain their record interfaces.
The law suite invokes GHC on an external parameterized record-update probe for
each of those 29 accessors. Each must fail specifically at the record-field
boundary; a public `IR.Motion.target` update is the positive control and must
compile. The concrete pre-fix examples are retained in
`test/compile-fail/CandidateRecordForgery.hs`. Existing semantic and differential
tests continue to check behavior after this representation repair. This closes
the audited construction escape; it does not finalize any candidate API.

`Fleetholm.Clock` separates host and print instants with nominal domain tags, and
device tick values with nominal device tags. It shares its print instant with
`History.PrintTime`. These are small opaque representations with ordinary
accessors; GHC checks reject `coerce` between host/print instants or between ticks
of distinct device types. Device tags distinguish statically identified devices;
dynamic identity assignment and validation remain an adapter responsibility.

A positive rate is measured in device ticks per second. A `Clock domain device`
is an anchored affine correspondence from a time domain to continuous tick
coordinates. `toTicks` and `fromTicks` are exact inverses, and `reanchor` changes
the chosen origin without changing the correspondence. `transfer` maps between
devices through a shared time domain. `align` composes primary print-to-ticks,
primary ticks-to-host and secondary host-to-ticks correspondences. It does not
sample a clock or choose a regression/recalibration policy. The exact Rational
representation is a reference choice, not the selected runtime numeric format.

Continuous tick coordinates and integer ticks are distinct. Integer conversion
requires an explicit `floorTick`, `ceilingTick` or `truncateTick`; the last matches
the rounding direction of the pinned Python conversions. Integer clock
coordinates are relative to an externally supplied epoch and are not a proof of
nonnegative uptime. Wire values are typed 32-bit unsigned counters.

The two upstream counter-lifting assumptions remain separate:

- `forwardRepresentative` chooses the next modulo-2^32 representative. Its
  interpretation requires ordered samples separated by less than a full period.
- `nearestRepresentative` chooses a representative within the signed half-range,
  with the earlier representative at the exact half-period tie. Its normal
  interpretation requires a distance strictly smaller than half a period.
- `resolve` accepts an explicit inclusive tick range and reports no candidate,
  one candidate or ambiguity. Ambiguity retains the first/last candidate, with
  known spacing 2^32, without enumerating an unbounded list. Its conclusion is
  conditional on the supplied range; it does not manufacture a timing guarantee.

The bounded resolver matches independently enumerated epochs for 252 ranges.
The affine tests cover inverse laws, reanchoring, cross-device transfer,
primary/secondary composition and directed integer-rounding bounds.
`tools/clock_reference.py` extracts the actual pinned `ClockSync` and
`SecondarySync` class definitions without starting the host application. It
executes both counter-lifting paths and conversion methods on supplied estimates.
The ordered path uses `_handle_clock`'s unknown-send-time return after counter
extension, so it performs no regression or serialqueue effects.

All 40 rollover cases agree exactly. The 300 affine cases use 12, 16, 72 and
168 MHz nominal clocks, one-minute to six-hour uptimes, and host rate variations
of -50, 0 and +50 ppm. Exact conversion and the source's floating evaluation
produce different integer ticks in 38 cases, always by one tick; the first
witness and maximum discrepancy are retained. Inverse-time discrepancies are
checked below half a device tick; the largest observed absolute time discrepancy
is `1.6858048288067085e-12` seconds. These differences include source floating
arithmetic and integer quantization and are not claimed as bit-for-bit
compatibility. No integer rounding or numeric representation has been finalized.

Regenerate with `uv run --no-project --with tzdata python tools/clock_reference.py ../upstream/klipper`.
Ordinary Cabal tests replay immutable observations. The timer-query owner below
adds sample acquisition; observation uncertainty, weighted regression, RTT/outlier policy, secondary synchronization
transitions, connection epochs and actual device/transport integration remain
open. In particular, exact affine composition is not a port of the upstream
secondary clock's gradual recalibration policy.

`Fleetholm.Runtime.ClockBounds` explores conditional observation bounds separately from
the clock regression estimator. Its input is an explicit positive rate band and
observations carrying a host sample-time bracket and a closed device-reading
interval. `counterObservation` conservatively encloses the floor-counter cell
`[k,k+1)` by `[k,k+1]`. An ordinary `observation` can express an exact reading or
a different uncertainty interval; reversed time and reading bounds accumulate
as independent errors. These inputs are assertions supplied by a caller.

For a constant-rate clock `c(t) = b + r*(t-anchor)`, an observation `[l,u]`
sampled somewhere in `[s,e]` is compatible exactly when `c(s) <= u` and
`c(e) >= l`, since `r > 0`. The candidate keeps the resulting feasible region
of rates and offsets as an exact Rational convex polygon. Each observation
intersects two half-planes; projection at a requested time takes extrema over
the vertices. Degenerate lines and points remain valid. An empty intersection
returns the rejected observation, all accepted observations and the assumed
rate band; this is conflict provenance, not a minimal unsatisfiable core.
There is no implicit sample rejection, reset, midpoint estimate or outlier policy.

The bounds are conditional on a constant rate over all observations **and the
requested prediction time**. A varying-rate oscillator requires another model.
Raw Klipper transport timestamps are not promoted to certified sample brackets:
the pinned `klippy/chelper/serialqueue.c` adjusts receive timestamps by estimated
wire time (lines 301-302), and constructs send timestamps using estimated
transmission completion (lines 520-525). Establishing physical observation
brackets remains an adapter obligation.

Tests compare 495 projections with an independent oracle that solves pairs of
constraint boundary equations and filters their intersections. The scenarios
use a 12 MHz clock, a +/-100 ppm prior, -25/0/+25 ppm true rates, 0.5/1/4 ms
sample brackets and eleven one-second samples. They also check truth enclosure,
observation-order independence, repeated-evidence idempotence, exact point/line
intersections, explicit contradictions and feeding a projected range into the
existing counter resolver. This is finite experimental evidence, not a general
machine-checked proof. Rational geometry and retained observation histories are
reference choices without a runtime cost claim; neither this API nor a clock
estimation policy is finalized.

`Fleetholm.Motion.Steps` explores the backend boundary from continuous actuator paths
to discrete half-step crossings. It accepts positive-duration quadratic phases
with signed velocity and acceleration. A cursor retains the continuous endpoint,
print time and commanded step index on a positive-pitch actuator grid. Each phase
continues the cursor's position exactly; velocity may change at its boundary.
Initial position must lie within the commanded index's closed half-step cell.
Grid, cursor, crossing and step index carry nominal actuator tags; GHC rejects
coercion of step indices between different actuator types. Counts remain signed
integers, distinct from MCU clock ticks and physical length quantities.

The proposed tie semantics retain the current index at a half-step boundary.
Only motion beyond that boundary creates a crossing. A stationary tangent touch
therefore produces no event; a plateau at a boundary delays the event until its
departure beyond the boundary. An event's time denotes the infimum of that
departure, not a claim that the path has already exceeded the boundary at the
exact infimum. This policy needs Carter's approval independently of any upstream
compatibility choice.

The implementation splits a quadratic at its exact stationary point, then walks
the grid boundaries in each monotone part. Rational bisection returns closed root
enclosures no wider than the supplied positive time precision. Ordinary accessor
functions expose direction, destination index, boundary coordinate and earliest/
latest print times. No midpoint or clock-rounding choice is hidden. Coarse
precision can produce overlapping enclosures; list order preserves crossing
order, but distinct hardware ticks and pulse spacing require later lowering.
The Rational representation and per-root bisection are reference choices, with
no hot-path performance claim.

The tests enumerate roots independently with the quadratic formula for 162
phases and 6,570 crossings, check exact polynomial sign certificates at each
root bracket, and verify that subdivision preserves crossing sequences and
final cursors. Cases use 80/160 steps per millimetre, signed velocities up to
20 mm/s, accelerations up to 1,000 mm/s^2, 5/10/40 ms durations and initial
quarter-step residuals. Separate exact examples exercise boundary endpoints,
plateaus and tangency. A rounded independent root calculation is compared with
an explicit 1e-10 second tolerance; the certificates use exact arithmetic.

`tools/steps_oracle.c` includes the pinned `itersolve.c`, `trapq.c` and Cartesian
kinematics, replacing only the stepcompress sink with a recorder. It observes
actual raw calls to `stepcompress_append` and counts commit calls. Forty ordinary
scenarios agree on all 2,976 crossing counts and directions; the maximum time
discrepancy is about `2.59694e-10` seconds, below the checked `1e-8` second bound.
This does **not** exercise stepcompress filtering, command compression or clocks.

Three retained boundary witnesses expose the different tie policies:

| Path | Native raw solver requests | Proposed crossing trace |
| --- | --- | --- |
| Stop exactly at the first half-step | One forward request on arrival | No crossing |
| Quadratic tangent at the first half-step | Forward/backward requests about 3.79 microseconds apart | No crossing |
| Arrive at the boundary, wait 10 ms, continue beyond | Forward request on arrival | Forward crossing on departure |

In the inspected source, `stepcompress_append` can cancel a pending opposite
pair separated by less than 750 microseconds; `itersolve` can also commit pending
steps before cancellation. The recording sink does not implement either effect,
so the table makes no claim about pulses emitted by the complete upstream host.
Regenerate with `uv run --no-project --with tzdata python tools/steps_reference.py ../upstream/klipper C:/ghcup/ghc/9.14.1/mingw/bin/clang.exe`.

`Fleetholm.Motion.Path` now connects the finite compiler's floating timed phases to
these crossings through the two explicit policies described below. Finite input
shaping is connected by `Fleetholm.Motion.ShapedPath`; `Fleetholm.Motion.Pressure.Path` now
connects nominal extrusion to pressure polynomial compilation and general
polynomial crossings. `Fleetholm.Motion.Pressure.Audit` supplies transformed-curve admission.
Pressure-advance smoothing can produce quartic phases. The pulse-selection
and quantization candidates below expose the next boundaries; their integration
with the complete upstream search/commit policy remains open. The compression
candidate below covers arithmetic-progression runs; direction setup/hold and
the firmware command boundary remain open, as do non-Cartesian actuator laws.

`Fleetholm.Motion.Pulse` separates crossing quantization from pending-pulse selection.
`quantize` takes an explicit floor, ceiling or nearest-with-ties-up rounding rule
and a print-time/device-clock correspondence. It maps both bounds of a crossing's
time enclosure. If they round to the same tick, every time in the enclosure does
too; otherwise it returns both possible extreme ticks as `AmbiguousTicks`. It
never chooses a midpoint, nudges a timestamp or silently discards uncertainty.
Successful requests retain the original crossing payload and its actuator tag.
The tests connect the quadratic crossing compiler to a 12 MHz clock, exercise
the rounding rules at exact ties (including signed epoch-relative coordinates),
and retain ambiguity for a deliberately coarse root enclosure.

Pulse-selection policies are explicit alternatives. `keepAll` releases each
request immediately. `cancelWithin rate width` holds at most one request and
cancels an opposite-direction pair only when their tick separation is strictly
less than the rate-scaled duration. A same-direction or sufficiently separated
request releases its predecessor and becomes pending. Cancellation returns both
original requests, including their payloads, as a `Cancelled` decision. Released
requests cannot be cancelled retroactively. The threshold comparison is exact;
the inspected Klipper value is 750 microseconds, not an imposed universal policy.

`commitPending` releases the pending request from this compiler buffer's
cancellation policy. `releaseThrough` does so only if its timestamp is at or
before the supplied deadline. That deadline is not a publication watermark or
a stream-close operation. Neither function claims transmission or physical
execution. Input timestamps must increase strictly, including across cancelled
requests; duplicates and regressions return `NonIncreasingTicks`. Tick zero is
an ordinary relative coordinate, represented separately from absence by `Maybe`.
No pulse-width or direction-setup admissibility is inferred from this ordering.

`tools/pulse_oracle.c` executes the actual pinned `stepcompress_append`,
`stepcompress_commit` and `stepcompress_flush`, with real message construction
and compression but no serial transport. The configured compression error is
zero. After every action, the harness observes pending state and reconstructs
released pulses from native compressed history plus the remaining native queue.
It checks that the source's clock-conversion expression reproduces the supplied
ticks for these inputs, separating this comparison from general rounding policy.
Three pre-existing signed/unsigned-comparison warnings are suppressed only around
the unchanged upstream `stepcompress.c` inclusion; the harness retains
warnings-as-errors.

All 2,916 transitions in 441 scenarios agree with the candidate on exact released
pulse sequences and pending state. The corpus uses 12/16/72 MHz clocks, every
four-request direction word, separations one tick below/at/above 750 microseconds,
several commit patterns and flush deadlines around a pending timestamp. The
candidate preserves 105 cancellation-pair witnesses. Each transition checks that
released, cancelled and pending requests partition the input and that cancelled
pairs preserve net commanded displacement. The same inputs check `keepAll` as
the identity on request streams. These are finite checks, not a proof of every
stream or a choice of final policy.

Regenerate with `uv run --no-project --with tzdata python tools/pulse_reference.py ../upstream/klipper C:/ghcup/ghc/9.14.1/mingw/bin/clang.exe`.
Ordinary Cabal tests replay the immutable observations without Python or native
reference processes. The experiment does not port nonzero-error compression,
Klipper's search-dependent placement of commit calls, direction timing, live
clock-rate changes, restart epochs, or hardware execution. All APIs remain
provisional for Carter's review.

`Fleetholm.Motion.Compression` explores the next compiler boundary: selected integer
pulse times to arithmetic-progression command runs. A run with initial interval
`I`, pulse count `n` and interval increment `A` denotes pulse `j` at
`anchor + j*I + j*(j-1)*A/2`, for `j = 1..n`. The opaque, device-tagged `Run`
validates 1..65,535 pulses, a signed 16-bit increment and every executed interval
in 1..2^31-1 ticks. Checking the first and last intervals suffices for this linear
interval sequence. Analysis uses unbounded integer arithmetic; it does not rely
on overflow or silently narrow integers into wire fields. These are nominal
scheduled times, not a simulation of firmware pulse-width adjustments.

Timing allowances are an independent input to the search. `Window device`
contains closed lower/upper tick bounds. The inspected host's one-sided policy
is available as `earlyWindows`: a pulse may occur no later than requested and
no earlier than the smaller of the configured error and half its preceding
requested gap. The first gap uses the actual emitted anchor. A separate
`fitPrefix` can consume explicitly constructed windows.

The exact-search candidate retains integer lattice slices. For each admissible
first interval `I`, the allowed increments form an integer interval. At pulse
`j > 1`, with `T = j*(j-1)/2`, the timing constraint is:

```text
ceil((lower_j - anchor - j*I) / T) <= A
A <= floor((upper_j - anchor - j*I) / T)
```

Intersect this with the previous increment range and the positive/bounded
executed-interval constraints. Empty slices disappear. The first empty frontier
ends the feasible prefix; later constraints cannot restore it. The initial
frontier enumerates first intervals only within the first timing window, rather
than enumerating every signed 16-bit increment. Its cost still grows with that
window's width, and this is a reference algorithm without a hot-path performance
claim. Input ordering is validated once; bounds for successive runs are built
lazily rather than rescanning every remaining suffix.

Two explicit choices select among equally long feasible runs:

- `LatestEnd` maximizes the final emitted tick, then the first interval.
- `SmallestIncrement` minimizes the increment's absolute magnitude, then maximizes
  the final tick and first interval. Single-pulse runs use canonical increment zero.

`compress` greedily takes longest feasible prefixes, splitting at direction
changes and the command count limit. Each opaque `Chunk` retains its actual
anchor, direction, run, original requests/payloads and timing bounds. Its emitted
endpoint becomes the next anchor. Neither choice claims a globally minimum
number of commands. Empty input produces no commands; invalid request ordering
and an unencodable first interval are explicit errors.

The law suite compares both searches with exhaustive enumeration in 486 small
integer cases. It independently decodes runs by repeated interval addition,
checks timing allowances from the original requests, verifies anchor composition
and source provenance, and exercises a 65,536-pulse sequence that must split into
65,535 and one. A connected example runs a quadratic actuator phase through
crossing isolation, clock quantization, keep-all selection and compression while
retaining all eight crossing payloads and exact pulse times.

`tools/compression_oracle.c` invokes the actual pinned `compress_bisect_add` and
`check_line` on supplied integer queues. It does not invoke clock conversion or
pulse cancellation. The 45 scenarios contain 7,200 requests using 12/16/72 MHz
clocks, 0/2/25 microsecond error limits, constant intervals, increasing/decreasing
interval ramps, acceleration from rest at 1,000 mm/s^2 and 80 steps/mm, and small
periodic tick perturbations. The two candidate searches and every native command
are decoded and independently checked against timing bounds.

Observed total run counts are 504 for the native heuristic, 504 for `LatestEnd`,
and 491 for `SmallestIncrement`. At all 504 native suffix anchors, the exact
search found the same maximum prefix length as the native heuristic; this corpus
does not demonstrate a missed longer native prefix. Choosing different emitted
endpoints changes later anchors, so equal local prefix lengths do not imply
equal whole-stream command counts. Individual differing scenario identifiers
are retained in the law-test output. These observations select neither the final
tie policy nor a performance winner.

Regenerate with `uv run --no-project --with tzdata python tools/compression_reference.py ../upstream/klipper C:/ghcup/ghc/9.14.1/mingw/bin/clang.exe`.
The command profile here deliberately excludes the upstream far-clock path and
clock-reset/reanchoring protocol. Long idle gaps require that additional boundary;
an unencodable interval is not a claim that the physical motion is impossible.
Direction setup/hold, dynamic device epochs, online flush
policy and the floating/shaped trajectory adapters remain open. No compression
API, timing allowance or run-selection policy is finalized.

## Wire and stepper-command candidates

`Fleetholm.Backend.Klipper.Wire` separates scalar encoding from bounded frame parsing.
`NativeBits` reproduces the native encoder's 32-bit bit-pattern interpretation;
`PythonInteger` reproduces the Python encoder's logical signed/unsigned integer
argument. These are observable alternatives: unsigned 4,294,967,295 occupies
one byte in the native writer and five in the Python writer. Five-byte negative
values also differ in sign extension. The decoder reads at most five groups,
checks the signed/unsigned 32-bit union before conversion, accepts representable
nonminimal encodings, and returns the untouched suffix. Its signed result is an
Int32 interpretation of the bits. Python's signed parser can instead return an
integer above Int32's maximum for a native five-byte negative encoding; the
reference fixtures preserve that discrepancy. This bounded parser does not
reproduce arbitrary native overflow on malformed wider integers.

Opaque sequence and payload types enforce the four-bit sequence and 59-byte
payload limits. Frames add length, destination, CRC and synchronization bytes.
Parsing consumes one complete frame, retains trailing bytes, and accumulates
independent destination, synchronization and checksum errors. Stream recovery,
acknowledgements, retransmission and the timing of partial-input diagnostics are
separate from this frame operation.

`Fleetholm.Backend.Klipper.StepperCommand` is an AST for consumed/emitted firmware commands:
queue a validated progression, set direction, or reset a wire clock. Device tags
and actuator/object tags are nominal. Command IDs are explicit inputs, since the
actual IDs come from a device dictionary; supplying them does not certify that
negotiation occurred. Decoding checks object identity and the selected command
profile. Directions accept only zero/one, an explicit restriction relative to
firmware's nonzero convention. Constructing a reset command does not establish
that a reset is schedulable. Concatenation and frame payload checking are separate
operations, so command encoding does not silently choose batching policy.

The law suite checks 237 scalar observations from both actual upstream encoders
and 960 native frames (all 16 sequences at all 60 payload lengths). It checks
every proper prefix, every single-bit corruption of empty and maximum-sized
frames at all sequences, malformed integer bounds, command/profile failures,
and compression through command encoding and frame decoding back to pulse times.
The native harness receives valid inputs only; malformed-input behavior is tested
against the bounded Haskell parser, not the unchecked native scalar parser.

Regenerate with `uv run --no-project --with tzdata python tools/wire_reference.py ../upstream/klipper C:/ghcup/ghc/9.14.1/mingw/bin/clang.exe`.
The generator hashes its sources, compiler and executable, checks native C before
compilation, and extracts the actual Python scalar classes and CRC function.
Python is reference tooling; neither candidate library calls it.

Long-gap scheduling remains open. The pinned native `stepcompress_flush_far` can emit
a single wrapped interval while retaining full-width clock history; `add_move`
sets a different requested clock for that case, and `serialqueue_send_batch`
limits the delivery horizon to avoid 31-bit MCU comparison overflow. This is
evidence against assuming that every long gap requires a reset. The current
compression profile and these codec candidates do not yet model that scheduling
contract, device discovery, or physical execution. All APIs remain provisional.

## Fixed-order delivery admission candidate

`Fleetholm.Runtime.Delivery` separates arrival constraints from resource use and command
ordering. `Window device` is a closed interval of permitted device-arrival ticks;
intersection combines constraints. `Horizon device` is a positive anticipation
bound strictly smaller than half a 32-bit counter period. `beforeTarget` supplies
the interval from target minus horizon through target. This resolves that integer
comparison ambiguity, without asserting clock-estimation accuracy or transport
latency. Times remain full-width typed integers until a wire boundary.

A `Job device payload` carries its window, payload, and either `NoSlot` or
`SlotUntil tick`. The latter must acquire a slot on arrival and releases it at
the later of arrival and the declared tick. An immediately released allocation
still needs a slot during command processing. This is a caller-supplied resource
contract, not a fact inferred from the final pulse or an acknowledgement. In the
pinned firmware, `stepper_load_next` frees queued move storage as it loads the
active move, before that move finishes. These two milestones must stay separate.

The pool is a nonempty counted multiset of slot availability ticks: its minimum
and positive multiplicity are stored explicitly, with larger distinct times in
a map. Allocation inspects the minimum and replaces one occurrence; equal times
share one map entry. Construction requires a `NonEmpty` list, and all internal
updates preserve cardinality. There is no sentinel time for resource ownership
and no empty-pool exception path. The map has at most one entry per slot, and
an update takes logarithmic time in the number of distinct availability ticks.

`admit` retains the declared order. For a buffered job it chooses the maximum of
the preceding arrival, the window's lower bound and the earliest slot availability.
For `NoSlot` it omits the resource bound. Arrival beyond the window's upper bound
returns the conflicting bounds and preceding arrival. `plan` composes this
transition over a batch, returning a zero-based failing index when infeasible.
Only a successful batch returns new state; the caller's original immutable state
remains available. Chosen arrival times are a plan, not independently adjustable
per-command jitter allowances. Reordering policies are an input to this operation.

An independent occupancy account explains the transition. At any candidate tick
after all preceding arrivals, unavailable slots are the initial availability times
still in the future plus previous buffered jobs whose declared retention times
are still in the future. A new allocation requires this count below capacity.
Removing a slot already available cannot change that future count; inserting
`max(arrival, retention)` contributes exactly the new job's future occupancy.
The four integer queries in `research/proofs/delivery-admission.smt2` check these
local facts and minimum-arrival bounds. They do not prove implementation refinement.

The law suite exhaustively enumerates every feasible integer arrival vector in
864 bounded cases, using an occupancy counter that assigns no slot identities and
maintains no heap. Each admitted vector must be feasible and componentwise no
later than every enumerated alternative. Infeasible cases must be rejected.
Other checks cover window intersection, horizon boundaries across counter wrap,
simultaneous acquire/release, batch splitting, capacity retention and payload
order. A three-move example carries typed commands through admission and wire
roundtrips; it explicitly assumes the initial device is idle.

`tools/delivery_reference.py` extracts the actual pinned `heap_replace` and
`steppersync_flush` function bodies. The C harness supplies minimal structural
views and observes the batch boundary before serial transport's horizon clamp;
it starts no native worker or device. Twenty-seven cases produce 204 commands
across three lanes, capacities 1/2/4, flush horizons, nonallocating commands and
a 400-second idle offset at 12 MHz. Native lane order and resource-release bounds
are retained. The candidate admits 30 commands earlier in that corpus because
`NoSlot` does not inherit the native pool delay. This is a semantic alternative,
not a physical latency benchmark or a claim that every command may bypass its
ordering constraints.

Regenerate with `uv run --no-project --with tzdata python tools/delivery_reference.py ../upstream/klipper C:/ghcup/ghc/9.14.1/mingw/bin/clang.exe`.
Clock uncertainty, byte transmission time, command batching, acknowledgements,
retransmission, queue-order selection and online delivery remain open. In
particular, the native `req_clock` is also used for priority; mapping it to a hard
arrival deadline must be justified for each command family. This candidate's
explicit windows and slot contracts remain subject to Carter's approval.

## Conditional host dispatch windows

`Fleetholm.Runtime.ClockBounds.timeAt` inverts the entire feasible affine-clock envelope.
For a target tick coordinate it returns the earliest and latest host times at
which any feasible clock reaches that coordinate. It preserves the correlation
between rate and offset. With strictly positive rate, the inverse
`anchor + (target-offset)/rate` is linear-fractional on the feasible polygon and
has extrema at its vertices; degenerate segments and points remain meaningful.
For a mixture of two clocks, the inverse time is a mixture of their inverse
times with weights proportional to their positive rates. Thus interpolation
cannot create an inverse extremum beyond the endpoint values.
The law suite compares 495 inverse projections against independently enumerated
constraint intersections, as well as the existing 495 forward projections.

`Fleetholm.Runtime.Dispatch` combines that inverse with an explicit end-to-end latency
interval. Latency measures host initiation through device command processing;
the constructor validates nonnegative ordered durations but does not certify a
channel's behavior. Sequential stage bounds compose by interval addition, with
a zero-delay monoidal identity. This enclosure does not require independent
delays, although correlations can make it conservative.

For an arrival target `[L,U]` and delays `[dmin,dmax]`, the robust send bounds are:

```text
earliest send = latest feasible timeAt(L) - dmin
latest send   = earliest feasible timeAt(U) - dmax
```

These quantify over every clock in the envelope and every delay in the supplied
interval. A send that is too early can violate a resource/horizon lower bound;
a send that is too late can miss the upper target. The resulting opaque window
has an inclusive lower endpoint and an explicitly inclusive or exclusive upper
endpoint. Empty intervals return both conflicting bounds. `notBefore` intersects
the result with host availability, including a caller-supplied current time.

Two interpretations remain explicit alternatives. `ContinuousCoordinate` asks
for the continuous clock coordinate in closed `[L,U]`. `FloorCounter` asks for
the integer floor-counter in inclusive `[L,U]`, corresponding to continuous
`[L,U+1)`; its latest send is excluded. A single counter value therefore describes
a nonzero half-open cell even when an exact continuous instant is a singleton.
Uncertain latency can make the latter infeasible without making a wider counter
window infeasible. No endpoint is silently rounded to hide that distinction.

The dispatch laws cover 864 combinations of feasible-clock shapes, target bounds,
delay intervals and interpretations. The independent forward oracle evaluates
the clock at send plus delay, using vertices and interpolated clocks. Critical
constraint boundaries partition the send line; tests check those boundaries,
interiors and outer regions, along with availability intersections and latency
composition. A separate 12 MHz example uses +/-10 ppm rate bounds, a one-tick
observation interval, 0.5-1 ms latency and a nominal five-millisecond target window.
Additional evidence only widens permissible sends, while additional latency
uncertainty only narrows them, in the tested cases.

`research/proofs/dispatch-window.smt2` checks closed/open containment under the
inverted inequalities and that inverse times stay between their endpoint values
along a convex segment of positive-rate clocks. Three negated obligations are
UNSAT. These are local mathematical checks, not implementation refinement or
evidence that an actual operating system/transport has bounded latency.

This operation is a conditional single-command analysis. Applying it separately
to the original windows of a `Delivery.plan` batch does not establish buffer
safety: that plan selected exact ordered arrivals, while independent send
uncertainty can change their realized times. The transmission candidate below
provides explicit joint planning contracts for reservations, ordering and link
service. Actual acknowledgement/retransmission behavior and live transport remain
open. All APIs and interpretations remain provisional; no device traffic is emitted.

## Joint transmission and buffer planning

`Fleetholm.Runtime.Transmission` combines a clock envelope, device arrival constraints,
slot retention, link service and remaining latency. The pure state retains its
clock assumptions, link availability, preceding arrival bounds and a nonempty
pool of latest slot-release times in host coordinates. The same internal counted
multiset now implements `Delivery`'s device-tick pool, preserving that public
candidate API and its previous tests. Time domains remain distinct in the types.

A `Transfer` contains one delivery job, a nonnegative deterministic `Service`,
and latency after that service. Service is represented as an opaque point latency,
so total latency composes through the existing monoid without an unreachable
validation-error branch. The next transfer cannot start before the current link
service ends. `uart8N1Service` computes the service of a complete encoded frame,
including header, CRC and synchronization, at ten serial bits per byte. This is
explicitly a UART wire model; driver queues, USB/CAN behavior and retries are not
implied by a frame's byte length.

Two ordering contracts remain separate candidates:

- `SeparatedArrivals` requires the next earliest arrival to be no earlier than
  the preceding latest arrival. It establishes order for every combination of
  delays within the supplied bounds, without relying on FIFO delivery.
- `FIFOChannel` assumes the channel processes commands in issued order. Arrival
  intervals may overlap. The next latest arrival must reach the preceding earliest
  arrival, which supplies a causal lower bound on send time. The planner delays
  a send to meet that bound, then reports a conflict if the deadline excludes it.
  It never obtains an ordering guarantee from an empty set of possible traces.

For a slot-consuming job, the planner chooses the earliest available reserved
slot and constrains arrival to follow that slot's latest release. Under FIFO,
a preceding guaranteed arrival lower bound can already discharge this condition.
The replacement slot release is the maximum of the job's latest arrival and the
latest clock-envelope inverse of its declared retention tick. This accommodates
immediate acquire/release while preserving transient capacity. `NoSlot` imposes
no pool constraint. Reservations deliberately discard some correlations, so a
rejection is not a proof that every schedule under a richer model is infeasible.

The chosen send is the earliest allowed by target, link, ordering and resource
constraints. Scheduled results retain their transfer, send time and arrival
enclosure. `availableAfter` adds host availability without discarding reservations.
Batch failure returns the zero-based failing index and conflicting send bounds;
only successful batches return new state. These are planned sends, not evidence
that the operating system or a device performed them.

Tests examine 512 three-command cases across both ordering contracts, both target
interpretations and capacities one/two. For admitted cases they enumerate delay
endpoints and midpoints and three concrete clock rates, retain only FIFO-consistent
traces for that contract, and independently count live buffer occupancy. They
also check target membership, link exclusion, enclosure containment, payload order
and equality under batch splitting. Separate cases cover initially occupied slots,
invalid service/rate inputs, contradictory FIFO deadlines and conflicts resolved
by a later send. These are finite executable checks, not an optimality claim.

A concrete bake-off uses an eight-byte 8N1 frame at 250 kbit/s: service is exactly
320 microseconds in the declared wire model. With 0..1 ms additional delay and
otherwise unconstraining jobs, the second send is at 1 ms for separated arrivals
and at 320 microseconds for FIFO. The distinction comes from the ordering contract,
not a benchmark or an assumed property of every transport.

Four local real-arithmetic obligations in `research/proofs/transmission-bounds.smt2`
check separated order, nonempty FIFO continuation bounds, conservative slot-release
reuse and the FIFO resource-bound implication. They do not establish implementation
refinement or measured latency. Packet aggregation, multiple commands' simultaneous
buffer demands, coupling to the acknowledgement ledger below, retry scheduling,
adaptive clock updates and a live transport adapter remain open. No ordering
contract or API is finalized.

## Established-link frame ledger

`Fleetholm.Runtime.Reliable` tracks outgoing frame identity and protocol progress separately
from execution scheduling. Opaque link-tagged tickets have unbounded local ordinals;
the wire sequence still has four bits. `start` requires an already established
peer next-sequence value. It performs neither discovery nor bootstrap resynchronization.
The pinned native host has a startup exception that can accept a sequence beyond
its sent frontier; this established-link candidate deliberately rejects that case.

Three positions describe the retained sequence: next issue, next unaccepted frame,
and next notification. A validated incoming sequence is lifted into the inclusive
interval from next-unaccepted to next-issue. The configured outstanding-frame
limit is 1..15, so this interval has at most one representative of each wire value.
The inspected native implementation uses 12 outstanding frames; the candidate
makes that policy an input. A separate byte budget counts complete retained frames.
Issue fails explicitly on exhausted frame or byte credit, without modifying state.

Each entry retains its typed ticket, caller metadata, frame and encoded bytes.
Encoding happens once at issue. `replayBytes` returns the original unaccepted
frames in order, preceded by one synchronization byte; it returns nothing when
there is no replay obligation. Issuing an entry does not perform an OS write, and
a failed write does not silently remove the obligation. Retry timing remains a
separate decision, which must also respect the commands' scheduling constraints.

Acceptance and notification eligibility follow the inspected native distinction.
An empty acknowledgement makes all accepted-prefix entries notification-ready.
A data-bearing response conservatively leaves its last accepted frame pending
notification, unless an earlier empty acknowledgement already made it ready.
The ledger therefore retains that entry's metadata and byte reservation even when
it no longer needs replay. This follows the `wake_seq` behavior in the pinned
`serialqueue.c`; neither event establishes that scheduled motion has completed.

Incoming response sequences describe the peer's next expected HOST frame, not
unique response identities. Every data payload remains observable, including
multiple data frames carrying the same sequence. Repeating a frontier produces
no duplicate acceptance or notification events. Repeated empty acknowledgements
with outstanding frames expose a retry hint; this is not the native fast-retry
suppression/timer policy and does not itself initiate a retransmission.

The sequence representative is unique only within the current window. The wire
does not encode enough information to distinguish an arbitrarily stale ACK after
sequence reuse. A test demonstrates an old sequence-one ACK aliasing the current
ACK after sixteen advances. The live adapter must establish the fresh ordered
receive-stream and connection-lifetime contract; nominal local ticket types do
not manufacture evidence of wire freshness.

Tests exercise all 16 starting sequences, outstanding lengths 0..15, all 16
incoming sequence values and empty/data interpretations: 8,192 combinations.
They check accepted/notification prefixes, repeated responses, credit retention,
out-of-window rejection, and replay bytes. An independent peer model accepts only
its expected wire sequence over 300 outgoing frames. Each batch loses an initial
transmission, receives later frames out of order, recovers through replay, and
then loses an ACK and receives a second replay. The simulated peer accepts each
payload once in order, and every notification occurs once across repeated wraps.
This is a model execution, not a native firmware run.

Three local SMT obligations in `research/proofs/reliable-frontiers.smt2` check
modulo uniqueness within the bounded window, notification-frontier preservation,
and the concrete stale alias. They do not prove protocol freshness or Haskell
refinement. Bootstrap negotiation, RTT/RTO policy,
duplicate-NAK suppression, live writes and joint retry/deadline scheduling remain
open. The ledger API and its notification policy remain provisional.

## Incremental frame recovery

`Fleetholm.Runtime.Stream` is a pure byte-stream consumer over `Fleetholm.Backend.Klipper.Wire` frames.
Its opaque state either holds an incomplete frame prefix or counts bytes in an
unfinished recovery region. `feed` emits validated frames with absolute offsets,
corruption diagnostics, and complete discarded spans. `finish` inspects whether
the stream ends at a boundary, inside a frame, or inside recovery; it does not
invent missing bytes. It neither interprets payload commands nor updates the
reliable-link ledger.

The candidate's contract is exact composition: feeding `x <> y` produces the
same events and final state as feeding `x` and then `y`. A valid frame can contain
sync bytes in its payload. After detecting corruption, recovery discards through
the first sync byte, including one already examined inside a failed frame.
Corruption is diagnosed as soon as the available prefix determines it; its full
discarded span is emitted once the recovery delimiter arrives. Padding sync bytes
at a frame boundary produce discard events without corruption diagnostics.

State retains at most 63 bytes of an incomplete frame and no bytes of an
unbounded corrupt region. Retained prefixes and accepted frames are copied from
input chunks so a small slice does not retain an arbitrarily large read buffer.
Returned event lists still grow with the number of events; this is not a claim
of bounded memory for an entire returned batch or a performance measurement.

The native oracle calls the pinned `msgblock_check` itself over 92 input cases
and 840 chunk variants. Tests match recovered frame bytes and absolute offsets,
and independently check the candidate's full event/state composition, byte
accounting, empty-input identity and retained-prefix bound. Cases include every
proper prefix of a maximum-length frame, nested frame-looking payloads, corrupt
headers/CRC/trailers, sync padding, and noise. All partitions of several short
streams are also checked, plus recovery from 100,000 corrupt bytes.

Native residual state is deliberately a separate observation: its parser waits
for five bytes even when already seeking synchronization. Eight zero bytes in
one read leave no native residual; reads of five and three leave three bytes.
Both leave the candidate at the same counted recovery state. Diagnostics and
their timing are therefore not native-compatible, while the recovered-frame
projection matches this corpus. These finite tests are not a general refinement
proof. OS reads, connection lifetime and integration with ledger/retry policy
remain open, and the stream API remains provisional.

## Round-trip estimation and sample correlation

`Fleetholm.Runtime.RoundTrip` separates duration estimation from selecting an eligible
observation. Its policy takes positive minimum/maximum timeout and granularity
durations, accumulating independent configuration faults. The numeric state uses
exact rational quantities; it is a reference candidate, not a measured hot path.
Absence of statistics is `Nothing`, so a zero-valued coarse-clock observation
remains a measurement. Negative observed durations are rejected.

For sample `r`, old mean `m` and old deviation `d`, the recurrence is
`d' = (3*d + abs(m-r))/4` and `m' = (7*m+r)/8`. Both use the old mean. The timeout
is `clamp minimum maximum (m' + max granularity (4*d'))`. Timeout backoff doubles
the timeout up to the configured maximum without changing sample statistics.
Two initialization policies remain in the bakeoff: `MeasuredFirst` starts the
mean at `r`, while `TenfoldFirst` uses Klipper's `10*r`; both start deviation at
`r/2`. With native 25 ms / 5 s bounds and 1 ms granularity, a 3 ms initial sample
gives timeouts of 25 ms and 36 ms respectively. These are heuristics, not upper
bounds on channel latency, arrival guarantees, or permission to retry a command
whose scheduling window has expired.

The separate opaque `Sampling link` retains one selected ledger ticket and its
transmission-completion timestamp. `transmitted` requires the caller's evidence
of an original transmission; allocating a ticket or scheduling a write is not
that evidence. A timestamp must have a defined transmission-completion meaning;
successful OS submission alone does not establish physical channel completion.
`acknowledged` consumes the probe only when a ledger receipt newly accepts that
ticket. A data-bearing response can do so; delayed notification eligibility and
duplicate acknowledgements cannot produce another sample. `replayed` clears the
probe before any replay attempt, including a partial or failed write. A subsequent
original transmission can establish another probe. The eventual transport owner
must enforce these calls and the ledger's fresh-connection contract; this pure
API does not enforce linear use of state or perform I/O.

For cumulative acknowledgements this candidate uses the selected ticket's own
completion timestamp. The inspected native `update_receive_seq` instead uses
the last newly accepted frame's completion timestamp once its sample threshold
has been crossed. The test witness completes two original frames at 1 ms and
2 ms and receives their cumulative ACK at 5 ms: selecting the first frame yields
4 ms here, versus the native attribution's 3 ms. This is an explicit design
alternative, not an assertion of native sample-selection equivalence.

The native oracle extracts the actual estimator and backoff arithmetic from the
pinned `serialqueue.c`, preserving the extracted spans and source/compiler hashes.
It checks 222 sequences / 898 observations. Nonzero sample cases agree within
1.78e-15 seconds across means, deviations and timeouts; two zero-sample cases
preserve the native zero-as-uninitialized discrepancy. The oracle excludes the
sampling guard, timestamp attribution, event loop and device traffic. Independent
Haskell tests cover 512 exact sample sequences, bounded backoff, explicit zero
initialization and the framing-to-ledger-to-sample path. Retry alarm ownership,
duplicate-NAK suppression and admission of replay against command deadlines are
still open. The estimator and sampling APIs remain provisional.

## Replay timing: contiguous and paced alternatives

`Fleetholm.Runtime.Replay` plans the ledger's unaccepted suffix without allocating new
tickets or re-encoding frames. Each entry's caller metadata supplies zero or
more admissible frame-initiation windows. Multiple windows can represent the
commands packed into one frame; they must all hold. No windows means no timing
restriction. These windows must already account for the complete frame's service
and downstream delay when derived from device-processing deadlines.

Two policies remain explicit alternatives. `Contiguous` emits one sync-prefixed
byte string. For frame `i`, let `o_i` be the sync byte's service plus the service
of preceding frames. A permitted frame-start interval `W_i` becomes the burst
start interval `W_i - o_i`; intersect all such intervals and host availability,
then choose the earliest point. `Paced` emits the sync byte followed by individual
original frames, allowing gaps. Each frame starts at the maximum of current link
availability and all its lower bounds, provided that point respects every upper
bound. The next frame becomes available when the previous frame finishes.

`Fleetholm.Runtime.Dispatch` now supplies translation and intersection with correct
exclusive-upper-bound handling. `Fleetholm.Runtime.Transmission.uart8N1Bytes` computes
the service for arbitrary cached bytes, including the leading sync byte and an
empty byte string. Frame service uses the same operation. The replay candidate
assumes UART 8N1 with a supplied positive bit rate; it does not silently apply
that serialization model to USB or CAN.

The policies differ materially. A first frame permitted only early and a second
permitted much later may admit a paced replay but no contiguous burst. Pacing's
greedy prefix finishes no later than any other feasible prefix under these same
independent windows and fixed service durations, so failure is decisive within
that model. The burst policy instead solves one intersection of translated
windows. Neither claim establishes that the caller's windows are valid. In
particular, clock/latency windows alone do not prove shared device-buffer
availability or preserve resource reservations from a previous send plan.

The opaque plan exposes per-frame starts/finishes, original entries, constraints,
and timestamped byte writes. It returns no plan when no unaccepted frames remain,
so an empty ledger does not produce a synchronization-only retry. Partial
acknowledgement causes a fresh plan to use only the remaining original suffix.
A plan is a snapshot: the eventual event-loop owner must replan from the current
ledger, current time and still-valid scheduling assumptions before executing it.
The candidate neither initiates I/O nor flushes/cancels already queued output.
An OS write's submission time does not by itself establish the proposed channel
start time.

Tests compare 1,536 policy/case combinations against an independently enumerated
two-frame schedule oracle. They include multiple constraints, unrestricted frames,
empty intersections, open endpoints, variable frame sizes, expired windows,
sync service and partial ACKs. A composed 250 kbaud / 12 MHz example checks actual
device arrival coordinates: with a 40 microsecond sync byte, 240 microsecond
frames and 100..300 microseconds of post-frame latency, the burst starts its
frames at 2.42 ms and 2.66 ms after the chosen origin; pacing starts them at
0.66 ms and 2.66 ms. Both satisfy the supplied device windows. Three local SMT
queries check interval translation, intersection and the greedy-prefix step;
they do not prove Haskell refinement, live transport behavior or resource safety.
Runtime integration of retry alarms and joint reservation maintenance remains
open. Both replay policies and their API remain provisional.

## Retry alarm generations and NAK suppression

`Fleetholm.Runtime.Retry` is a pure alarm/suppression component. `arm` creates a fresh
generation even when the deadline is unchanged; `cancel` removes the active
alarm. `due` requires both the current token and a host time at or after its
deadline. Old callbacks remain stale after replacement, cancellation or retry
consumption. Generations are unbounded local integers under a nominal link tag.
The owner must use one continuous state history per connection lifetime: these
types do not prevent forking a pure state or resetting to `empty` under the same
tag and accidentally reusing a token identity.

`requestFast` consumes the ledger receipt's duplicate-empty-ACK indication. It
requires pending frames and a frontier beyond the suppressed range, and coalesces
further NAKs while a fast-retry alarm is already pending. Suppression uses full
ticket coordinates, so its order is preserved across four-bit wire sequence
wraps. Recording a timeout attempt suppresses NAKs through the current issued
frontier. Recording a fast attempt suppresses through the maximum of the current
accepted frontier and the previous replay's issued frontier. This retains the
native distinction between a first and a second fast retry of a batch.

`attempted` checks that the callback is current and due, that the ledger still
has unaccepted frames, and that the next wake is strictly later than the attempt.
It consumes the old token, updates suppression, and installs a fresh timeout
alarm. The caller performs replay admission before this transition and records
the attempt immediately before output; partial or failed writes still count as
attempts. Merely observing a due timer does not alter backoff, sampling or the
ledger. A failed replay plan must be reported to the runtime owner, not converted
into a pretend attempt or an unbounded immediate-callback loop.

Rearm time remains an explicit input. Native contiguous replay uses first-frame
completion plus RTO, which is not automatically a suitable policy for a paced
batch with long gaps. The composition test chooses full-batch completion plus
the timeout: it admits a replay, doubles the timeout for a timeout-triggered
attempt, commits the alarm transition, and invalidates the old RTT probe. Fast
retry does not double the timeout. Neither choice is finalized. The owner must
also cancel or rearm on acknowledgement progress and reconcile queued writes;
the helper does not own threads, clocks, a reactor, an OS handle or buffer slots.

An oracle extracts the pinned native empty-ACK selection and retry
suppression/backoff branches. Across 48 traces / 3,840 transitions, the candidate
matches alarm kind and timeout backoff. The harness explicitly models ledger
counters, pending counts, progress rearming/cancellation and timer kind; it does
not execute native timestamp arithmetic, queues, the event loop or hardware.
The fixture also retains native suppression and replay frontiers for inspection;
those private fields are not directly compared against the opaque Haskell state.
Separate tests cover 256 replacement/cancellation histories, identical-deadline
replacement, early callbacks, stale callbacks, single consumption, empty-ledger
rejection, a second-fast-retry suppression witness across wrap, and the
replay/RTT composition. The API remains provisional. The integrated owner below
composes these cross-component contracts; a live driver must satisfy its timing
and connection-lifetime assumptions.

## Integrated transport owner candidate

`Fleetholm.Runtime.Link` brings the decoder, established-link ledger, RTT estimator,
replay planner and retry alarms into one opaque `Session link device a`.
`Control link device a result` is a newtyped strict state computation. It exposes
domain operations rather than a free instruction language or a public state
transformer. Each operation returns its own `Either` result. A later failure in
a monadic sequence retains an earlier output attempt: effects already declared
to the driver are not rolled back. Explicit receive notices retain framing
diagnostics, invalid protocol sequences, accepted/notification-ready tickets,
response payloads and rejected timing observations.

An original `send` first checks link availability, ledger credit and all of its
frame-initiation windows. It allocates the ledger ticket only when it releases
an output attempt. A future lower bound returns `WaitUntil` with no issued ticket;
rejected admission likewise retains the existing ledger. One write may be active
at a time, while multiple completed transmissions can remain unacknowledged.
Each `Output` has an opaque link-tagged write identifier, bytes, declared start
and declared finish. Stale or duplicate completion identifiers cannot retire a
later active write. All observation times are required to be nondecreasing.

This candidate uses a deterministic UART service contract. `Written` attests
that the output met its declared start/service timing; notification of completion
may arrive later. A backend unable to meet that timing reports `Failed`. This is
a backend obligation, not a claim that an OS write establishes those facts.
RTT sampling uses the declared frame finish, not delayed callback delivery time.
An ACK received before that callback still advances the ledger; the callback
does not subsequently install a probe for an already accepted frame. The added
late-callback test exposed and fixed an initial implementation that measured
from callback time. Production adapters with uncertain start/service timing need
an explicit different timing contract and its corresponding analysis.

`nextWake` exposes either queued-write readiness or the current retry token and
its effective wake time. While a write is active, completion is the required
next output-side event; incoming bytes can still be processed. A retry callback
recomputes admission from the current ledger before consuming its alarm. Timeout
backoff, RTT-probe invalidation and replay output are adopted together. Future
replay admission defers the wake without pretending an attempt occurred.

Paced replay releases the sync byte and each frame separately. The owner drops
queued frames already covered by an ACK and rechecks every remaining frame's
window at release time. A backend delay can therefore cause a later frame to
fail admission after earlier bytes were already transmitted. A failed replay
plan or queued release suspends further output, clears queued writes and cancels
the retry alarm. Receives continue to expose ACKs and responses, and an ACK does
not silently resume the session. This suspension policy is a candidate for
review, not a finalized printer shutdown policy.

A partial or failed write clears queued replay parts and invalidates sampling.
With pending frames, further original sends require replay first. If no frames
remain pending, the next original write includes synchronization padding. The
owner retains original frame identity across recovery and never reissues a
replayed payload under a fresh ticket. Completion events cannot undo acceptance.

One lifecycle interaction narrows the replay bakeoff: because original tickets
are allocated at attempted release, every previously attempted frame's fixed
lower send bound is already past when replay begins. Under unchanged independent
windows and fixed service times, pacing cannot improve timing feasibility over
the earliest contiguous replay. The local SMT implication in
`research/proofs/link-open-windows.smt2` verifies the per-frame step. Earlier
examples where pacing helps concern staged-but-unattempted entries or revised
windows, which this lifecycle does not model. Both replay modes remain exposed
to inspect driver behavior and compare lifecycle alternatives.

Tests cover ACK/completion ordering, duplicate completions, retained effects
after a later failed operation, deferred original admission, partial-write
recovery, expired retries, paced cancellation/revalidation, repeated data
responses, diagnostic retention, RTT attribution and same-timestamp read
partitioning. An independent expected-sequence peer accepts 64 payloads exactly
once over repeated wraps: every two-frame batch loses its first original frame,
then loses an ACK and receives another replay. Both burst and paced paths run;
acceptance and notification occur once and each settled batch has no retry wake.
This is a model execution using the separately checked frame decoder, not a
firmware or live-driver run.

The API does not enforce linear use of pure state; callers must maintain one
continuous owner history and a fresh connection lifetime. It does not implement
discovery, OS scheduling, physical timing evidence, dynamic clock/window revision,
joint buffer-reservation maintenance, external cancellation of an active write,
or the printer's shutdown/restart policy. It is an integrated executable design
candidate, and remains subject to Carter's approval.

## Floating profiles to continuous paths: two provisional denotations

`Fleetholm.Motion.Path` supplies the missing finite-program bridge from `Compile.Trace`
to continuous XYZE quadratics and then to `Steps` crossings. It is an exact
reference boundary, not a decision to use Rational on the production hot path.
Its private newtyped `Lower` computation retains warnings on failure and returns
a track only after the dependent lowering succeeds. Source locations survive
phase expansion and actuator crossing generation.

The input compiler has floating coefficients, separately stored endpoints and
an accumulated floating timeline. These observations need not describe exactly
the same polynomial after conversion to exact arithmetic. Two alternatives
make the choice explicit:

* `IntegrateCoefficients` converts the stored finite phase coefficients, durations
  and cached projection factors to their exact rational encodings. Each phase
  starts at the preceding integrated endpoint. It never snaps to a source
  endpoint; typed `EndpointResidual` and `TimelineResidual` notices expose drift.
* `EndpointKnots` preserves the encoded source endpoints and accumulated schedule
  by reconstructing velocity-knot phases. It reports changes in duration,
  velocity and acceleration, with physical units and no epsilon suppression.

For source durations `dt_i`, start-speed knots `v_i`, and the final explicit
speed knot `v_n`, let `S = sum ((v_i + v_(i+1))/2 * dt_i)` and
`alpha = (encodedEndTime - encodedStartTime) / sum dt_i`. Both denominators
must be positive. For each axis let `r = (encodedEnd - encodedStart) / S`.
The new phase has:

```text
duration     = alpha * dt_i
velocity     = r * v_i / alpha
acceleration = r * (v_(i+1) - v_i) / (dt_i * alpha^2)
```

Integrating gives displacement `r * (v_i + v_(i+1))/2 * dt_i`; summing gives
the desired axis displacement. Durations sum to the requested compiled interval.
Positions are evaluated by the same polynomial at interior points and endpoints;
there is no endpoint special case. A dwell uses the difference between encoded
floating schedule boundaries, preserving the compiler's accumulated timeline.
Completion barriers remain explicit events at the current relative offset.

This transformation does not automatically preserve earlier speed or acceleration
limits. Nor does separate normalization of adjacent motions establish their
velocity join. Revalidation/retiming and a joint boundary policy remain open;
the reports do not claim those obligations are discharged. Coefficient integration
also inherits any floating velocity disagreement between phase observations.

`steps` takes an explicit print-clock origin, actuator grid and initial cell.
`Machine.actuatorComponents` supplies the same Cartesian/CoreXY linear map for
length, speed and acceleration; extrusion remains a separate channel. Holds
advance time without manufacturing pulses, and barriers survive as `Await`.
Input shaping, pressure advance, quantization, compression and transmission are
separate from this adapter. In particular, pressure smoothing can produce higher
polynomial degrees and cannot silently be passed to the quadratic step solver.

`PathLaws` checks 34 programs in both modes, exact polynomial endpoints,
continuous position joins, complete elapsed-time accounting, source locations,
and normalized endpoint/timeline preservation. Its coefficient corpus has maximum
endpoint residual about `6.0855e-15 mm`; this is a measured numerical distinction,
not evidence of practical positioning error. Integration cases check Cartesian
and CoreXY channels, reversal, extrusion, a nonzero initial position, invalid
initial-cell rejection and an exact half-step endpoint touch. The three Z3 queries
in `research/proofs/path-knots.smt2` check local integration, final-knot velocity
and time-scaling identities. They do not prove the Haskell implementation,
floating-point equivalence, transformed limits or cross-motion joins.

## Finite input shaping compiled into polynomial pieces

`Fleetholm.Motion.ShapedPath` compiles independent Cartesian kernels over a `Path.Track`.
It merges their offsets into one table of XYZE weights; extrusion has an identity
kernel. Every source phase boundary is shifted by every retained sampling offset.
The resulting ordered partition has a fixed source polynomial for each contribution
on each interval. Translating those polynomials to the interval origin and summing
their position/velocity/acceleration coefficients yields another quadratic.
Kinematics is applied after this Cartesian convolution, before step crossings.

This is a finite exact reference compiler, not a runtime callback over a sample
function. It uses the same `Path.Phase` representation and certified crossing
solver. `Path` now exposes a positive-duration phase constructor and ordinary
velocity/acceleration accessors. No new units framework or scalar representation
has been selected.

Rest extension is an explicit finite-batch semantics: positions before the batch
equal its initial position, and positions after it equal its final position.
This does not assert that the separate publication history contains those values.
There is currently no online `History` adapter or device execution in this module.
Zero-duration batches receive no support padding. Positive-duration batches receive
the full declared support even when their coordinates happen to remain stationary.

Two barrier policies are executable alternatives:

| Policy | Shaping domain | Meaning of retained barrier |
|---|---|---|
| `ContinuousAnnotations` | Entire finite program, with one leading/trailing support interval | `NominalBoundary`: source annotation at shifted nominal time; may occur during shaped motion |
| `DrainAtBarriers` | Each barrier-delimited batch independently rest-extended, padded and concatenated | `DrainedBoundary`: planned end of that batch's complete shaped tail |

A drain marker is a planned boundary, not a report that a device has executed it.
The step adapter preserves the marker kind; it never silently converts a nominal
annotation into an execution-completion guarantee. The drained policy adds another
lead/tail interval between positive-duration batches and can change the motion near
their shared boundary. It is not claimed to reproduce native `wait_moves` timing.
The pinned upstream `kin_shaper.c` supports the finite shifted-position convolution;
its `toolhead.py` wait path also involves runtime clock/state behavior outside this
finite compiler. These observations do not select either proposed policy.

Each output piece carries nonempty weighted contributions: sampling offset,
Cartesian XYZE weights, and either a source span or the identified batch's exterior
rest boundary. A placement table maps source time `t` in each batch to
`outputFrom + leadTime + (t - sourceFrom)`, with explicit source/output bounds and
lead/tail durations. The print-clock origin supplied to the step adapter refers to
the beginning of emitted output, not the nominal source start. Signed kernels are
retained: their overshoot and direction reversals are not clipped.

`ShapedPathLaws` checks 288 lowering/program/kernel/policy combinations, including both
coefficient and endpoint-knot lowering and composed
and signed kernels, XYZ motion, extrusion, dwells, reversals and repeated empty
barriers. Every output interval is compared exactly with independent direct
convolution at its endpoints and three interior points. Tests also check exact
piece continuity, elapsed-time coverage, schedule placement, source attribution
and reconstruction from weighted contribution metadata, CoreXY crossings,
signed-kernel reverse crossings, and the distinction between moving nominal
barriers and rest-separated drain boundaries. Crossing certificates remain on the
proper side of each emitted boundary. Three Z3 obligations check local polynomial
translation, weighted-sum closure and translated-interval containment. They do not
prove the implementation's partition construction or whole-program refinement.

`Fleetholm.Motion.Audit` below now supplies explicit workspace and transformed-limit
admission for these quadratic paths. Endpoint preservation alone does not imply
the shaped intermediate motion is admissible. Policy selection and any repair or
retiming remain design work.
The pressure polynomial compiler below remains a separate branch. Its joint
schedule with Cartesian shaping, online
publication, runtime waiting and hardware integration remain open boundaries.

## Exact admission of transformed quadratic motion

`Fleetholm.Motion.Audit` checks the emitted geometry and piecewise dynamics after
shaping. Its constraints independently specify coordinate position intervals,
coordinate speed/acceleration caps, and XYZ spatial speed/acceleration norm caps.
Coordinates include Cartesian tool axes, extrusion, and Cartesian/CoreXY actuator
coordinates. Limits are coherent exact quantities; zero speed or acceleration
limits are meaningful and malformed constraints accumulate before analysis.
Validated collections form a conjunction monoid: composition retains all
constraints, and the empty collection imposes no numerical constraints. This
allows join-only analysis and independent assembly of machine, extrusion and
motor policies without artificial bounds. Admission remains relative to exactly
the supplied collection, including when it is empty.

For a quadratic coordinate, extrema occur at its endpoints or at the interior
zero of its affine velocity. The pass returns attained extrema with exact local
time and value witnesses. Signed velocity extrema occur at endpoints, and maximum
absolute speed selects the appropriate attained endpoint. Squared spatial speed
is a convex quadratic, so its maximum also occurs at an endpoint. Acceleration is
constant within a piece. Norm comparisons use exact squared quantities or
same-dimension ratios; no floating square root or numerical sampling decides
admission. Equality with a declared bound is admitted.

The pass accumulates independent violations and retains their contributing source
metadata. `observedAt` maps each local witness into the emitted timeline. Empty
programs still check their initial position against any requested workspace
constraints. This is an audit of represented coordinates, not evidence of homing
or measured physical position.

`fromMachine` translates the existing validated machine's Cartesian workspace and
Z speed/acceleration limits to exact encodings. Ordinary read accessors expose the
source intervals and vertical limits without exporting mutable record fields.
This translation deliberately establishes a stronger geometric contract than
nominal `Machine.admit`: all represented coordinates must remain inside their
workspace intervals, including stationary coordinates. The source machine model
does not contain general spatial, extrusion or motor limits, so the translation
does not invent them. Callers validate additional constraints through `limits`
and compose the resulting collections.

Velocity joins are a separate choice:

* `WarnVelocityJumps` reports exact jumps, including exterior-rest joins, while
  admitting according to the other constraints. Acceleration caps under this
  policy apply within pieces; they do not establish a global bounded-acceleration
  trajectory. Warnings survive independent admission failures.
* `RequireContinuousVelocity` turns the same joins into failures. It requires
  exact continuity of XYZE velocity, with no epsilon suppression. A nominal
  planner's nonzero-speed geometric corner can fail this contract even when each
  adjacent phase satisfies its acceleration cap. This policy is not selected as
  the default interpretation of upstream motion.

An opaque `Admitted` value retains the exact path, limits, transform and join
policy. Its `steps` adapter uses that retained transform, so an actuator mapping
cannot be silently replaced between admission and crossing generation. This is
relative admission under the supplied constraints, not an all-purpose safety
certificate. Collision geometry, jerk, homing, physical tracking and MCU timing
are outside this pass. It reports violations; it does not clip or automatically
retime the transformed motion.

`MotionAuditLaws` checks 81 scalar quadratic families with attained-extremum and
independent interior-sample checks, an interior maximum whose endpoints both equal
zero, exact vector-norm equality, zero limits, Cartesian/CoreXY differences,
configuration/error accumulation, retained warnings and admission-to-step
composition. An artificial signed kernel, with weights 2 and -1 separated by
0.01 s, drives to a test fixture's 235 mm X boundary. The mathematical shaped
command reaches approximately 235.075 mm and fails that fixture's bound. This
tests an allowed non-convex filter; the kernel was not selected from a measured
printer resonance, and the bound is not a measurement of Carter's printer.
It establishes neither physical printhead overshoot nor a need for exact
arithmetic. A normalized nonnegative kernel stays within the coordinate range of
its source samples; actual mechanical ringing is a separate plant response.
Join-policy tests distinguish
a nonzero-speed corner from a continuously joined straight move. Three Z3 queries
establish local quadratic range containment and the convex squared-speed argument;
they do not prove Haskell refinement or physical execution.

## Pressure advance as an emitted polynomial language

`Fleetholm.Motion.Compile.Scheduled` now retains the extrusion admission that accompanied
the prepared move. `Fleetholm.Motion.Path.Travel` carries its derived pressure-advance
participation alongside the geometric phase. The geometric `Phase` itself remains
independent of this metadata. Eligibility is not reconstructed from filtered
Cartesian geometry or from source-span identity. The inspected upstream
`extruder.py` likewise decides participation from positive extrusion and planar
motion before placing the eligibility flag in its extrusion queue.

`Fleetholm.Motion.Pressure.Path.prepare` projects nominal E velocity/acceleration and
participation into the existing pressure-advance reference. It accepts a constant
nonnegative advance coefficient, retains source spans by piece index, and keeps
barriers as nominal annotations. Positive dwells contribute stationary intervals;
zero-duration events need no fabricated phase. An empty-motion track has an
explicit stationary denotation. The compiler does not use the Cartesian-shaped
trajectory as the source of pressure compensation.

The pressure reference now has two polynomial compilers:

* `Symbolic` integrates the triangular kernel against each overlapping source
  polynomial. Source-centered integration coordinates make the compensated
  coefficients explicit; clipped integration limits are affine on each output
  interval.
* `Interpolated` reconstructs the degree-at-most-four polynomial from five exact
  values of the integral evaluator at normalized coordinates `0, 1/4, 1/2, 3/4, 1`.
  This is exact reconstruction within an analytically partitioned polynomial
  family, not approximation of an arbitrary sampled function.

Both methods share the partition and contribution-region calculation, while their
coefficient construction differs. Partition knots are source boundaries shifted
by `-h`, `0` and `h`, where `h` is the smoothing half-width. The finite output
domain includes leading and trailing support, `[-h, nominalDuration+h]`, with
explicit stationary exterior extension. Disabled mode emits nominal quadratic
pieces without compensation or smoothing. Empty motion emits no pieces or padding.

Each polynomial uses `u = (t-start)/duration`; its nonempty coefficient sequence
therefore contains only length quantities. Velocity and acceleration evaluation
explicitly convert normalized derivatives using the positive physical duration.
Coefficients are canonicalized
by removing trailing zeros. A demonstrated quartic case prevents treating the
result as another `Path.Phase`; the existing quadratic crossing and admission
APIs cannot accept this distinct type directly.

Pressure smoothing acts on the compensated nominal position, including its nominal
component. Ineligible moves still participate in smoothing when the filter is
active. Core `Smoothed` with zero advance can therefore differ from `Disabled`.
The inspected native setter disables smoothing when advance is zero; reproducing
that setting behavior is an explicit chrome decision, not an identity between
the two core denotations. The reference already supports per-piece coefficient
changes; the new G-code/path adapter currently supplies a constant coefficient.
Frontend parameter updates and their runtime activation semantics remain open.

An output retains its prepared source and compiled curve. Region attribution maps
each polynomial's initial rest, source-piece indices and final rest to the proper
source spans. Attribution rejects a polynomial outside that output. Barriers keep
their nominal source timestamps; this branch does not claim they drain the
pressure tail or jointly synchronize with independently shaped Cartesian motion.

Verification replays the existing 70-scenario / 850-sample native-C corpus.
Both compilers agree exactly with the integral evaluator at those samples and
with each other's coefficients. Additional comparisons inside every native-scenario
interval use points away from the interpolation nodes. Tests check a quartic
witness, normalized derivative units, exact first-derivative joins under smoothing,
eligibility through both earlier lowering modes, retraction/filament-only/vertical
motion, source attribution, nominal barriers and empty tracks. The native
floating-point discrepancy remains measured separately from these exact checks.
Three Z3 queries establish local interpolation uniqueness and differentiated
kernel-primitive identities; they do not prove the implementation's partition
construction or whole-pipeline equivalence.

Both implementations are finite exact references, not measured production hot
paths. The crossing candidate below supplies exact quartic root isolation;
the subsequent admission candidate checks bounds through exact nonnegativity.
Shared batch scheduling and online support/publication remain downstream work.

## Polynomial crossings and pressure execution lowering

`Fleetholm.Polynomial` is a scalar reference calculus on normalized time `[0,1]`.
Its opaque polynomial stores rational coefficients in increasing powers, with
trailing zeros removed. The zero polynomial has the root-set denotation
`Everywhere`; a nonzero constant has `Finite []`. These cases must not be conflated
when motion remains exactly on a half-step plane.

Distinct roots are isolated through a square-free polynomial and its Sturm
sequence. A root is either an exact rational point or a rational interval with
nonroot endpoints containing exactly one distinct root. The original polynomial
is retained to recover the signs immediately before and after that root, including
even-multiplicity tangencies and odd-multiplicity stationary crossings. Explicit
`refine` preserves the root. `compareRoots` checks a polynomial gcd for equality
inside the interval intersection, then refines distinct roots until they separate.
It does not equate overlapping enclosures or compare rounded representatives.
The implementation is a new exact reference; the distinction between isolation,
refinement and root counting is also documented in the
[SymPy polynomial reference](https://docs.sympy.org/latest/modules/polys/reference.html).
No SymPy dependency enters the Haskell library or these tests.

`Fleetholm.Motion.Steps.polynomialPhase` accepts a positive duration and nonempty absolute
position coefficients, each with the coordinate's units (length for pressure;
the shared grid also supports angular coordinates). `advancePolynomial` checks that the
initial coefficient equals the cursor position. It normalizes position to grid
steps and time to `[0,1]`, then uses a Bernstein coefficient hull to bound the
finite set of possible half-step planes. For each plane it isolates roots and
orders them algebraically. Root-side signs and the current cell implement the
existing policy: interior tangent touches emit nothing; endpoint ties retain the
cell; departure from a boundary can emit at the next phase's start. A constant
boundary plateau creates no artificial roots or steps. This API handles finite
polynomial degree generally; the pressure compiler's current use is degree at most four.

The resulting values use the existing opaque `Steps.Crossing` type. Their closed
print-time enclosures satisfy the supplied physical time precision, and enter the
existing `Pulse.quantize` boundary. Precision does not itself guarantee a unique
rounded tick: a retained witness at 12 MHz has a 1 ns enclosure straddling adjacent
ticks. Recompiling that finite output at 1 ps preserves the crossing sequence,
narrows each enclosure, and resolves the fixture's ambiguity. This is explicit
refinement evidence, not a claim that any fixed precision resolves every tick tie.

`Fleetholm.Motion.Pressure.Path.steps` now lowers the pressure compiler's emitted pieces,
attaching their source-region contributions to each crossing. Its print origin is
the beginning of emitted pressure support, including the leading smoothing tail.
The final cursor includes both tails and ends at the nominal final E coordinate.
This origin convention is explicit; nominal barrier annotations still supply no
joint synchronization or drain guarantee with Cartesian shaping.

Tests cover 144 factored quartics with known rational roots and multiplicities,
irrational quartic roots, equality of shared irrational roots across polynomials,
27 comparisons against the independent quadratic crossing implementation, and
36 quartic subdivision cases. A fourth-order tangent and a stationary cubic
crossing exercise the distinction between touching and passing a plane. Pressure
integration checks both earlier path lowerings, exact integral values at crossing
enclosures, source attribution, empty tracks, and certified tick conversion.
Three local SMT queries check quartic power-to-Bernstein conversion, nonnegative
partition-of-unity weights, and the half-step enumeration inequality. They do not
prove the root-isolation implementation or whole-pipeline execution.

This enumeration and rational arithmetic form a finite correctness reference.
Production costs, retained-root refinement instead of recompilation, and joint
scheduling remain design work. Pressure limits are checked by the candidate below.

## Admission of pressure-transformed motion

`Fleetholm.Motion.Pressure.Audit` admits the emitted pressure curve against explicit
position intervals, absolute speed limits and absolute acceleration limits.
Limits compose by conjunction; the empty collection is the identity. Independent
malformed constraints accumulate, zero caps remain meaningful, and equality with
a valid bound is accepted.

The core question is polynomial nonnegativity on `[0,1]`. For a lower position
bound `lo`, check `p-lo >= 0`; for an upper bound `hi`, check `hi-p >= 0`.
An absolute derivative cap is the conjunction `cap+q >= 0` and `cap-q >= 0`.
Derivatives use the physical duration, so coefficients are coherent lengths,
speeds or accelerations before their same-dimension residual is passed to scalar
root analysis. No rounded extrema or numerical tolerance enters admission.

`Fleetholm.Polynomial.negativeWitness` first accepts a nonnegative Bernstein hull
when available. Otherwise it isolates the residual's distinct roots. Nonroot
endpoints of each isolating interval witness the signs on either side; rational
midpoints cover the gaps between intervals and exact point roots. The closed
domain endpoints are checked too. A negative result carries an exact rational
point. A successful result permits tangent equality and the identically zero
residual. The witness is a violating observation, with no promise of an attained
extremum, earliest failure, or maximal violation.

Findings retain physical time, the typed bound and actual value, and the original
polynomial or neighboring pair. Times use the pressure curve's nominal coordinate,
including negative leading support. Polynomial region indices can be resolved
through `PressurePath.attribute` when frontend source spans are available. Empty
stationary curves still check their coordinate.

`Fleetholm.Motion.Policy.JoinPolicy` now holds the shared velocity-join meaning
used by both motion audits. `WarnVelocityJumps` checks piecewise acceleration and
retains jumps as warnings, including when independent bounds fail.
`RequireContinuousVelocity` makes jumps admission errors. Both include the joins
to exterior rest. This does not turn a piecewise acceleration bound into a jerk
bound or certify other machine behavior.

The opaque admission value retains the exact curve, limits and join policy.
Its stepping operation lowers that retained curve. `PressurePath.stepsCompiled`
is now the frontend-independent lowering layer and returns each crossing with its
emitting polynomial; `PressurePath.steps` adds source-span attribution. Pressure
polynomial coefficients are `NonEmpty`, removing the earlier adapter's impossible
missing-coefficients branch. The audit can therefore operate on a library-created
pressure compilation without G-code input.

Verification includes 81 independent comparisons with the quadratic audit's
attained-extrema calculation, exact replay of all violation witnesses, limit
equality and conjunction, accumulated errors, retained warnings, exterior joins,
stationary input and admitted stepping. A nominal 1 mm accelerating extrusion
satisfies `[0,1]` mm, while the transformed curve reaches a witnessed
`15877/15000` mm (about 1.05847 mm) at 0.98 s with 0.05 s advance and a 0.04 s
smoothing window. This is a synthetic bound-checking test, not evidence of an
extruder fault: advance deliberately adds filament displacement to build pressure,
and the nominal final E coordinate is not an independently justified physical
travel limit. Scalar tests also
check 144 known-factor quartic sign partitions, narrow negative intervals and
negative gaps between exact endpoint roots. Three local SMT queries establish
derivative scaling, signed-cap equivalence and the nonnegative Bernstein shortcut;
they do not prove the entire decision procedure or Haskell implementation.

Shared Cartesian/extruder placement, joint barrier semantics, online publication
and measured production costs remain open. These admissions describe the emitted
continuous trajectory; tick, pulse and physical execution contracts remain
separate stages.

## Compiler-to-link publication witness

`test/integration/Publication.hs` connects the G-code compiler, per-channel
lowering, command encoding, runtime link owner and a simulated accepting peer.
The source makes a short X/Y move and returns to the origin. All four channels
compile before the session is created; a finite round-robin interleaving
preserves each channel's command order. One command occupies each frame.

The fixture declares an established sequence-zero connection, initially idle
steppers, 64 available move slots, an exact 1 MHz clock and a 250 kbit/s UART
8N1 service model with no additional processing delay. It checks that all queued
moves fit at once without crediting any storage release. Device processing must
finish before tick 500,000, and every generated pulse lies after that deadline.
Per-frame send windows subtract encoded frame service from the declared arrival
window. These assumptions make a finite preload experiment; they do not supply
an online replenishment policy or characterize a physical connection.

Prepared frames enter `Runtime.Outbox` before publication. The runtime permits
two unacknowledged frames and 128 outstanding bytes. The
32-command trace crosses the four-bit wire sequence wrap. A frame in a batch
containing queued motion is dropped; its successor reaches the peer out of
sequence. Timeout replay supplies the missing commands. Its acknowledgement
is then lost, provoking a second replay of already accepted commands. The peer
uses its own expected sequence to prevent duplicate command execution, and
receives writes split inside their frame headers.

Checks compare the entire accepted command sequence and host acceptance notices
with the original publication order. Reconstructing each stepper's clock and
direction from accepted commands must yield precisely the compiler's requested
ticks: 32 X pulses, 16 Y pulses and none on Z/E. Every batch releases link credit
and its retry obligation. The whole preload, including recovery, finishes before
the declared deadline. Acknowledgement establishes peer frame acceptance here;
the reconstructed future pulses are a command-model observation, not a physical
execution acknowledgement.

The next publication boundary must accommodate finite-buffer refill, timing
uncertainty, source barriers and ownership of initialized steppers. This witness
does not promote its preload policy into that general API. The existing runtime
contracts and the shared host lowering remain provisional.

## Outbox and issued-frame ownership

`Runtime.Outbox` retains prepared frames in FIFO order. Each item carries its
wire payload, host-send constraints and caller metadata. `enqueue` appends;
`pending` observes only unissued metadata. Frame packing, machine-buffer
admission and selection of publication order remain upstream responsibilities.

The candidate publication operation uses the existing implementation monad:

```haskell
publish :: Instant Host -> Outbox device a
        -> Link.Control link device a
             (Either (Link.Problem link) (Link.Decision link), Outbox device a)
```

It attempts only the head item. `Link.send` returning `Emit` transfers that item
to the link's issued-frame ledger and returns the remaining outbox. A future
send window, an active driver write, exhausted frame credit, recovery requirement
or any other rejection retains the original queue. An expired head is not silently
discarded or overtaken. Link state retains its usual semantics, including time
observations on rejected attempts; the caller threads both resulting values.

This gives a simple partition of publication work: the outbox contains unissued
items, while the link owns issued entries and retransmission. A failed driver
write does not put its item back into the outbox. Retry and completion operations
continue through `Link.Control`; replay consumes no new outbox item. An empty
outbox therefore establishes neither peer acceptance nor physical execution.
An empty publication attempt is an inert `NoOutput`, not a service operation for
outstanding link work.

`Outbox.service` adds an explicit candidate arbitration policy. It first asks
`Link.service` to service existing obligations. An active driver write retains
exclusive output ownership; queued replay parts continue their previously chosen
plan; a due retry is considered before a fresh original. Only when the link has
no existing work ready now does the outbox attempt its head. A future retry
deadline does not by itself prevent a new original from using available credit.
The replay mode argument selects a newly started retry; it does not rewrite an
already queued replay plan.

The implementation uses the link's effective `nextWake`, including any deferred
retry start, and retains the existing clock-regression and suspension behavior.
It remains a computation in `Link.Control`, with no I/O or separate runtime DSL.
The embedding event loop supplies reads and write-completion callbacks and wakes
at the earlier of a publication `WaitUntil` and `Link.nextWake`. Credit exhaustion
may also require an incoming acknowledgement. `NoOutput` means no output now,
not that all timers or acceptance obligations have disappeared.

The compiled-motion integration witness uses this boundary for all 32 frames.
Focused laws check FIFO transfer, no consumption while a write is active, frame
credit remaining occupied after write completion, release by acknowledgement,
deferred and expired head windows, and retention while partial-write recovery
owns both active and queued replay parts. Arbitration checks give the link spare
credit and still require a due retry to precede new work; future retries permit
new publication. Empty outboxes continue servicing issued replay obligations,
and paced replay retains both its frame plan and the unissued outbox head.
The public API remains a candidate. Producer memory bounds, online device-buffer
refill and the actual event-loop I/O adapter remain unfinished.

## Configuration and motion elaboration

`Fleetholm.Config.Klipper` is a raw configuration frontend; it does not define
the internal machine ontology. Its current single-source parser accepts complete
`[section]` headers, `:` or `=` options, indented continuation lines and blank
lines within values. Section names retain case; option names are lowercased.
Repeated sections and options apply later values, and the winning option keeps
its source span. No string interpolation occurs. Klipper's unconditional `#`
suffix removal and whitespace-sensitive `;` comments are handled separately.
Syntax errors accumulate with their original source lines.

The boundary is based on the pinned
[configuration reader](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/configfile.py).
It is a supported syntax slice, not a complete replacement for Python's
`RawConfigParser`: trailing text after an ordinary section header is rejected;
DEFAULT inheritance produces an explicit unsupported-layer diagnostic. The raw
`parse` and `parseWithIncludes` entry points reject `#*#` autosave content; the
main-file `parseMain` entry point handles that layer separately. The single-source
`parse` also rejects includes. The document
retains other raw options for later consumers; parsing is not whole-config
semantic validation.

### Include expansion

`parseWithIncludes` accepts an effectful resolver from the containing filename
and located include pattern to either an error or a list of `File key` values.
Each file separates its lookup/diagnostic name, identity and contents. The
resolver owns relative-path resolution, glob matching and reading;
the parser owns lexical filename order, textual override order and recursion.
This keeps the same parser usable with an in-memory source collection or a
filesystem adapter.

The root and returned identities must use one stable equality relation.
Equality against the active ancestry detects a recursive include. Lookup names
still determine override order and the parent directory of relative includes;
canonicalizing an identity must not silently canonicalize those observations.
Completed visits do not prevent later inclusions: a repeated include reapplies
its values.
An empty wildcard expansion is valid; an empty literal expansion is a located
error. Resolver failures and syntax errors accumulate, and any error prevents
returning a document. Resolver exceptions are not caught by this polymorphic
entry point; a filesystem adapter must translate expected read failures into its
explicit error result.

The subtle compatibility rule is the parsing chunk boundary. The pinned reader
calls `RawConfigParser.read_file` separately on each chunk between includes.
Accumulated sections and fields survive, but the current section and pending
multiline option do not. An included file cannot borrow its parent's current
section, and options following an include need a new section header. The parser
flushes and clears exactly that local context on entering and leaving each
expansion. Winning options retain their actual source file and original line,
including lines after an include in the parent.

Include recognition follows the pinned loader's preprocessing: column-one `[`,
an `include ` prefix, `#` suffix removal, and the last closing bracket. Trailing
text after that include header is ignored; ordinary section parsing remains
stricter. Indented include headers are explicitly unsupported, rather than
silently expanding them or claiming full `RawConfigParser` compatibility.

Integration checks cover textual overrides, lexical wildcard order, repeated
and recursive includes, nested resolver context, missing/unreadable files,
unmatched wildcards, bracket patterns, source locations and both section and
continuation boundaries. The configured 1 mm motion witness below now reads its
drive scale from an included file before compiling and reconstructing 80 pulses.
The main-file layer below supplies autosave precedence. These interfaces remain
candidates for review.

### Filesystem boundary

`Host.Configuration.File.load` reads a root file and invokes `parseMain`
with the exported filesystem `resolve` callback. It uses strict UTF-8 decoding,
normalizes CRLF and lone CR line endings, and converts I/O and decoding failures
to diagnostics. Cancellation is not caught. UTF-8 is an explicit file-format
choice here; the pinned Python reader uses its process's text encoding.

Lookup names are absolute paths; identities are canonical paths, case-folded on
Windows. This detects aliases without changing their include context or ordering.
Canonical identity is stronger than the pinned reader's lexical `abspath` cycle
key. Integration checks demonstrate a `..` alias on the actual filesystem and
independent identity/order/context behavior with an in-memory resolver; they do
not constitute an OS symlink test.

The private filename matcher follows Python's ordinary nonrecursive
[glob](https://github.com/python/cpython/blob/3.12/Lib/glob.py) and
[fnmatch](https://github.com/python/cpython/blob/3.12/Lib/fnmatch.py) syntax.
Patterns are split into native path components before matching. `*` and `?`
stay within a component; `**` has ordinary star behavior. Brackets support
character ranges and `!` negation; `^` is literal. An unmatched opening bracket
is literal. Hidden names require a leading literal dot, and a trailing separator
selects directories. Windows matching lowercases names and patterns. Directory
enumeration failures are reported rather than silently treated as empty matches.

Matching uses suffix dynamic programming. For pattern suffix \(p\) and filename
suffix \(s\), a literal/class consumes one character, while a star accepts any
suffix accepted by the remainder of the pattern. Its row is therefore the
suffix disjunction of the following row. This bounds work by the product of
pattern and filename lengths and avoids recursive star-allocation backtracking.
The implementation is confined to configuration file lookup.

The [Glob 0.10.2 sources](https://hackage.haskell.org/package/Glob-0.10.2/Glob-0.10.2.tar.gz)
were inspected but the dependency was not adopted: its default syntax adds
extensions, and its primitive `[.]` is optimized in isolation before composition.
That makes the primitive constructor unsuitable for building `name[.]cfg`
compositionally. This is evidence about that API, not a claim about every possible
adapter around the package.

Disk fixtures exercise nested relative paths, ordered overrides, wildcard/range
semantics, hidden files, nonrecursive double stars, filename brackets, missing
files, directory-read failures and invalid UTF-8 at both root and include sites.
The configuration-to-firmware witness now starts at `File.load`: workspace limits
and drive pitch come from actual included files, followed by compilation and
reconstruction of the expected 80 pulses for 1 mm. The fixture is synthetic and
does not establish calibration or machine readiness. No device I/O is performed.

### Autosave reading and precedence

The pinned [ConfigAutoSave loader](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/configfile.py)
does not let the saved block override ordinary configuration. It first loads the
ordinary text with its includes, suppresses saved fields already defined there,
then parses and appends the remaining saved text. Suppression happens before
syntax parsing, including the shadowed field's indented continuation lines.
This distinction matters even for malformed duplicates: parsing everything and
then taking a left-biased union would reject text the pinned loader suppresses.

`parseMain` implements that order. Its opaque `Configuration` exposes the
`effective` document and the surviving `saved` document. In field-map terms,
the effective value is the ordinary map left-biased over the surviving saved
map. Keeping the saved document supports later configuration/status consumers
that need to distinguish saved fields. `File.loadConfiguration` returns both;
`File.load` projects the effective document without dropping warnings.

The exact main-file SAVE_CONFIG header introduces the prefixed block. Extraction
retains physical line numbers, and parsing adds the four stripped prefix columns
back to source spans. A saved value's later numeric error therefore points to
its actual file location. Saved-looking comments in included files are ordinary
comments, not additional layers. DEFAULT inheritance and include-like saved
section headers remain outside the supported saved syntax slice.

A corrupted envelope produces an `autosave-corrupt` warning and falls back to
ordinary parsing of the whole file, with prefixed lines treated as comments.
This follows the pinned loader's warning/fallback policy. Unprefixed ordinary
text below a damaged header can therefore still supply ordinary values. Warnings
survive even if that fallback encounters a syntax error. The candidate also
warns on orphan markers at the first line or with leading whitespace; these are
stricter corruption observations than upstream's specific newline search.

Integration checks cover precedence from both root and included values,
pre-parse suppression of malformed duplicates, multiline saved values, physical
line/column attribution, multiple or missing headers, malformed saved syntax,
fallback warning retention and numeric validation after loading. A disk fixture
supplies a saved full-step count of 400; the resulting 1 mm command stream
reconstructs to 160 pulses instead of the ordinary fixture's 80. This is nominal
configured scaling, not evidence of physical calibration accuracy.

This change reads saved state. Pending SAVE_CONFIG edits, conflict checks during
writing, backup/replace behavior and restart requests are still unimplemented.

### Motion limits

`Fleetholm.Host.Configuration.motion` consumes the motion-limit fields for
Cartesian and CoreXY machines. It validates finite positive global velocity and
acceleration, optional positive Z limits no greater than their global limits,
and strictly increasing axis position ranges. Missing Z limits inherit the global
limits; missing axis minima default to zero. The limit/default rules follow the
pinned [Cartesian kinematics](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/kinematics/cartesian.py),
[CoreXY kinematics](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/kinematics/corexy.py)
and [rail configuration](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/stepper.py).
The result contains the existing typed `Machine`, speed and acceleration values.
Decimal spelling is normalized before `Double` conversion, accepting ASCII digit
separators, optional signs, exponents and leading/trailing decimal points while
rejecting nonfinite values and malformed spellings. Independent scalar failures
accumulate before dependent range and cross-limit validation.

This deliberately does not validate endstop positions, pins,
extrusion or thermal/connection configuration, and it establishes no physical
reference knowledge. The integration fixture supplies those unrelated compiler
inputs explicitly. A configured 235 mm X range then admits `G1 X235` and rejects
`G1 X236` through the existing compiler. Other checks cover located overrides,
multiline macro text, comment conventions, accumulated failures, CoreXY/default
limits and retained unknown-position rejection. This is a candidate library API;
the existing CLI still selects its synthetic simulation profile.

### Configured linear step pitch

`Host.Configuration.linearPitch` consumes one explicitly selected configuration
section and returns `Steps.Pitch Length`. Its nominal coordinate scale is

\[
  p = \frac{r}{N\,\mu\,\prod_i(g_i/h_i)},
\]

where \(r\) is `rotation_distance` in millimetres, \(N\) is
`full_steps_per_rotation`, \(\mu\) is `microsteps`, and each gear pair is
dimensionless. The pinned
[step-distance reader](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/stepper.py#L287)
supplies the conversion and defaults: microsteps are required and positive,
full steps default to 200 and must be positive and divisible by four, and absent
or empty gearing has product one. Those integer rules belong to the Klipper
adapter rather than the generic step-grid representation.

The candidate additionally requires every gear quantity to be positive. This
is an explicit admissibility choice, stricter than upstream's unchecked float
division in `parse_gear_ratio`; direction inversion is not encoded as a negative
gear quantity. Independent distance, count and gear errors accumulate before a
pitch can be produced. The caller still supplies the commanded grid origin and
step index, and no physical position knowledge is established.

Configuration numeric spelling now lives in a private shared helper. Motion
limits convert to `Double`; nominal rotation distance and gear ratios convert
directly from decimal spelling to `Rational` for the existing reference step
kernel. This avoids an incidental binary-float round trip, but is neither
bit-for-bit compatibility with upstream floating arithmetic nor a claim that the
configured mechanical scale is physically exact. For example, `34.406` mm,
200 full steps and 16 microsteps describe the nominal pitch
\(17203/1600000\) mm; calibration error and microstep nonlinearity are outside
that arithmetic identity.

The integration test compiles a 1 mm move using a configured 40 mm rotation
distance and 16 microsteps, then decodes/interprets its emitted firmware commands
and checks for 80 forward pulses. A compound `50:17, 80:16` gear train with
400 full steps yields \(17/40000\) mm per step. Invalid count spellings, the
full-step divisibility rule, malformed gear pairs and nonpositive quantities are
also exercised. Rotary configuration conversion remains open: its \(2\pi\)
radians per revolution requires a declared numerical treatment, not an exact
rational fiction. Existing rotary grids continue to accept explicit typed
angular pitches.

### Configured extrusion admission

`Host.Configuration.extrusion` takes the selected `Motion`, an explicit extruder
section name and the raw document, and constructs the existing `Extrusion.Policy`.
It does not create a heater or infer runtime permission. Scalar fields share the
same finite-decimal reader as motion limits, and independent invalid options
accumulate before dependent geometry and policy checks.

The [pinned extruder constructor](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/kinematics/extruder.py)
requires positive nozzle diameter and filament diameter at least as large. With
nozzle diameter \(d_n\) and filament diameter \(d_f\), the default calculations are

\[
  A_f = \pi(d_f/2)^2,\qquad A_0 = 4d_n^2,\qquad
  v_{E,0} = v_{\max} A_0/A_f,\qquad
  a_{E,0} = a_{\max} A_0/A_f.
\]

The implementation carries lengths, areas, speeds and accelerations in their
existing quantity types; only the area ratio is dimensionless. These are nominal
`Double` geometry calculations, including the approximation to pi, not exact
physical measurements. `max_extrude_cross_section` defaults to \(A_0\), but
overriding it does **not** change the defaults for extrusion-only speed and
acceleration. Those remain based on \(A_0\). Explicit speed and acceleration
limits must be positive; the travel limit defaults to 50 mm and may be zero;
instantaneous corner velocity defaults to 1 mm/s and may also be zero.

Integration tests distinguish the two uses of area: increasing cross-section
permits a previously rejected deposition while preserving the extrusion-only
defaults. They also check explicit limits, independent numeric failures, the
diameter relation and its source location, and zero/default travel limits.
The compiler fixture now obtains its extrusion policy from an included file.
With explicit runtime permission, `G1 E4 F6000` is limited to 20 mm/s and
200 mm/s². The rest-to-rest trapezoid takes \(4/20 + 20/200 = 0.3\) seconds.
The configured 8 mm rotation distance, 200 full steps and 16 microsteps yield
1600 reconstructed pulses. The same request with `Cold` permission is rejected.

That connected test exposed an avoidable ambiguity in the quadratic step
kernel's constant-velocity branch: bisection left a nominal crossing enclosure
straddling a half-tick. For zero acceleration the crossing is directly
\(t=(x_{\mathrm{boundary}}-x_0)/v\), with nonzero \(v\) guaranteed by the
monotone range that requested the crossing. The kernel now returns that rational
point. Regression checks cover both directions and nearest-ties-up rounding at
1 MHz, even with a coarse requested enclosure width. Quadratic roots still use
enclosures and still report genuine quantization ambiguity; the clock policy
has not changed. The law and integration suites passed after this correction.

Heater configuration, driver registration and
runtime extruder activation remain separate unfinished work. This elaborator and
its choice to accept the selected `Motion` for default dependencies are provisional.

### Configured startup pressure advance

`Host.Configuration.pressure` reads an explicitly selected extruder section.
Its opaque result retains the advance coefficient and smoothing window; both
are time quantities. The coefficient defaults to zero and must be nonnegative.
The full window defaults to 40 ms and must lie in (0, 200 ms]. Independent
invalid fields accumulate diagnostics at their source locations.

These are the startup rules in the
[pinned extruder stepper constructor](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/kinematics/extruder.py#L9).
A zero coefficient selects disabled compensation while retaining and validating
the configured window. The runtime `SET_PRESSURE_ADVANCE` command accepts a zero
smoothing time and coordinates changes with queued motion; that transition is
not implemented by this startup reader. Decimal rationals here describe nominal
configured times, not exact physical pressure response or bit-for-bit Python
floating-point behavior.

The integration fixture reads 50 ms advance and a 40 ms full smoothing window
from an included file, then compiles `G1 X1 E0.02 F600` through scheduling,
extrusion step crossings, clock quantization, compression and firmware commands.
The enabled schedule includes the 40 ms of total smoothing support. Its emitted
pulses include retraction and finish at a net eight forward steps on the configured
400 steps/mm extrusion grid. Disabling advance preserves the nominal command
sequence. The test explicitly supplies transformed-law speed and acceleration
bounds: extrusion-only admission defaults do not implicitly become bounds on
all pressure-compensated deposition. These checks establish command behavior,
not filament dynamics or measured extrusion accuracy.

### Configured cornering and cruise policy

The motion elaborator now consumes `square_corner_velocity` (nonnegative,
default 5 mm/s) and `minimum_cruise_ratio` (in [0, 1), default 0.5). These follow
the [pinned toolhead settings and conversion](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/toolhead.py#L534).
The configuration chrome translates the corner-speed convention into the
planner's existing junction-deviation length:

\[
  d_j = (\sqrt{2}-1)\frac{v_{\square}^2}{a_{\max}}.
\]

The implementation uses typed squared speed and stopping distance to preserve
the dimensional relationship. At a right-angle junction with otherwise inactive
limits, the junction rule recovers the configured speed. This is a nominal
planning convention, not a bound on measured tool-path deviation. Finite input
fields that overflow the derived distance produce a located diagnostic.

The configuration integration path now supplies these values to the compiler
instead of injecting a 0.1 mm deviation and a fixed cruise ratio. Two consecutive
100 mm orthogonal G-code moves check default 5 mm/s, explicit 12 mm/s, and zero
junction speed. A separate 1 mm rest-to-rest move at 3000 mm/s² and a 0.75 cruise
ratio reaches a peak squared speed of 750 mm²/s²: the ramps cover 0.25 mm and
cruising covers 0.75 mm, giving a duration of \(1.25/\sqrt{750}\) seconds.
The integration test checks that duration after interpretation and planning.
Invalid corner and cruise fields accumulate diagnostics at their option lines.
Runtime velocity-limit changes remain separate work; the new configuration
accessors are provisional alongside the rest of the host API.

### Configured offline executable

`compile-demo --config CONFIG` connects the existing file reader and elaborators
to the same host compilation and command-listing path used by the synthetic demo.
The adapter selects `stepper_x`, `stepper_y`, `stepper_z`, and `extruder` as the four
motor sections. Each contributes its own linear pitch. Their association is with
motor channels: in CoreXY, the first two receive X+Y and X-Y motion before their
respective pitches are applied. No new internal machine representation is added.

The command retains explicit offline assumptions: zero initial position,
established XYZ reference knowledge, permission to extrude, synthetic command IDs
and a 1 MHz device clock. The configured output header names these assumptions.
The example configuration is deliberately a partial offline input, without pins,
heaters or an MCU connection. This path does not validate unused configuration
options. File and elaboration diagnostics are rendered with their locations;
all channels must compile before the first output line is written.

`--compensated` selects configured pressure advance and spatial kernels.
The existing schedule supplies the common support interval and spatial admission.
No additional transformed-extrusion limits are supplied: neither extrusion-only
limits nor arbitrary demo limits are inferred to be actuator limits. The caller
can supply such limits through the library API. Runtime pressure updates,
parameterized shaper expressions and physical machine execution remain unimplemented.

The CLI integration tests parse its hexadecimal command bytes and independently
execute the decoded commands. For a move to X=1, Y=0.5, Z=0.01, E=0.02 mm, the
example's 80/160/400/400 steps/mm pitches produce 80/80/4/8 net steps with Cartesian
mapping and 120/80/4/8 with CoreXY. A pressure-compensated deposition checks the
extrusion reversal and unchanged endpoint, and verifies that spatial pulse times
shift by precisely the configured 20 ms lead at the synthetic clock rate.
Missing motor scale, rejected workspace motion and invalid G-code each produce
no command listing. Existing synthetic CLI/library equivalence tests continue
to exercise the original mode.

### Presets at the input-shaper configuration boundary

`Host.Configuration.Shaper.shapers` translates the six plain preset names into
the existing `Vector3 Kernel`. Names and preset formulas remain in the host
configuration layer; the motion kernel still denotes centered finite convolution.
The [pinned input-shaper reader](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/extras/input_shaper.py)
configures X, Y and Z, defaults to MZV at zero frequency and damping ratio 0.1,
and lets each axis override the common preset name. The candidate follows these
startup rules, including validation of the preset and damping when its frequency
is zero. Supported damping maxima are 0.99 for ZV/ZVD/MZV, 0.4 for EI, 0.3 for
2HUMP_EI and 0.2 for 3HUMP_EI. Parameterized expressions, tuning, status rendering
and live changes remain separate work.

The [preset definitions](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/extras/shaper_defs.py)
provide the damped pulse formulas and EI approximation coefficients. Frequency
is converted to a typed period at the boundary; subsequent delays carry time
units. The default three-pulse MZV has a small closed-form derivation. Center its
undamped pulses at phases \(-3\pi/4,0,3\pi/4\). For symmetric outer weight \(a\)
and middle weight \(b\), zero response and unit mass require

\[
 b + 2a\cos(3\pi/4)=0,\qquad 2a+b=1.
\]

Thus \(a=1-1/\sqrt{2}\) and \(b=\sqrt{2}-1\). The candidate applies the same
damping factors and period scaling as the pinned default, avoiding a general
pseudoinverse for this fixed three-pulse case. It does not generalize this formula
to parameterized MZV. The other plain presets use their explicit pulse formulas.

Preset construction uses approximate `Double` calculations. Finite delays and
weights are then encoded into the existing rational kernel, whose normalization
and centering establish unit mass and zero first moment exactly for those
encoded coefficients. This does not recover exact resonance measurements.
The existing upstream oracle fixture supplies 18 preset/frequency/damping cases:
normalized impulse weights agree within 1e-12 and offsets within 1e-13 seconds.
Separate checks cover undamped periods, overrides, enabled Z shaping, disabled
axes and located errors. `Diagnostic.fromReport` permits each axis to complete
dependent checks before independent axis errors accumulate, preserving warnings.

The configured CLI now carries those kernels through scheduling, spatial
admission, kinematics and firmware commands. The CoreXY integration witness
shapes Cartesian X before forming A=X+Y and B=X-Y and before applying unequal
motor pitches. At the slower feed, A's pulses change while B's crossings remain
outside the transient; at the faster feed, both motors' pulses change. Both
retain the commanded endpoints. This distinguishes a changed continuous law
from a necessarily changed quantized pulse sequence. Nominal CLI mode remains
explicit and ignores compensation when emitting motion.

### Firmware dictionary resolution

`Backend.Klipper.Dictionary` accepts either uncompressed JSON (`parse`) or a
complete zlib-compressed identify payload (`identify`). This follows the data
boundary in the [pinned message parser](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/msgproto.py#L414).
It does not yet fetch chunks, manage connection epochs or establish an MCU
session. The original uncompressed bytes are retained, including enumerations
and other metadata not interpreted by this slice.

The command and response tables are required; output and constant tables may be
absent. Message IDs must be signed 32-bit integers, and duplicate IDs across
the message tables are rejected. The stepper codec is resolved using complete
schemas from the [firmware command declarations](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/stepper.c):
`queue_step oid=%c interval=%u count=%hu add=%hi`,
`set_next_step_dir oid=%c dir=%c`, and `reset_step_clock oid=%c clock=%u`.
Matching only a command name would fail to establish compatibility with its
typed fields. A JSON-number `CLOCK_FREQ` must be positive and becomes a typed
device rate; string-valued constants are not coerced by this accessor. The rate
is nominal firmware data, not a measured oscillator or a host/device clock fit.

JSON decoding uses Aeson. Zlib's incremental interface returns decompression
errors as data, including a checksum failure after output chunks have appeared.
The reader waits for successful termination before publishing a dictionary.
It also rejects trailing compressed bytes and duplicate message IDs, stronger
validation than the pinned Python reader's permissive trailing-data/table behavior.
These are explicit candidate boundary choices, not claimed equivalence on
malformed input. No independent size limit is imposed by this whole-buffer reader;
ownership and resource policy for identification belong to the pending session layer.

The integration fixture is synthetic, with command IDs -32, 42 and 320 and a
12 MHz nominal clock. Tests compare compressed and uncompressed decoding,
every truncated prefix, a corrupted checksum, trailing input, duplicate IDs,
invalid ID domains, incompatible schemas and invalid clock constants. Compiled
motion is encoded with resolved IDs and decoded using independently specified
expected IDs. The resulting 80 forward steps are compared with the 1 MHz
baseline, allowing only the nearest-tick rounding difference after scaling.
The CLI still uses its explicitly synthetic device profile. Enumeration
resolution, firmware configuration and live transport remain open. The following
collector supplies the next identify-exchange boundary.

### Identify collection and transport ownership

`Backend.Klipper.Identify` describes the bootstrap messages from the
[pinned default dictionary](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/msgproto.py#L8):
request tag 1 with `offset=%u count=%c`, and response tag 0 with
`offset=%u data=%.*s`. The distinction between the final fields matters:
request count uses the protocol's variable-length integer encoding, while the
response buffer has one raw length byte followed by uninterpreted bytes. The
codecs preserve following messages and reject truncated fields or narrowing
beyond the count/buffer domains. Frame-size admission remains the wire layer's
responsibility.

`Runtime.Identify.Transfer` owns a collected prefix and its next offset, or a
completed dictionary. It requests forty bytes, following the
[pinned collector](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/serialhdl.py#L70).
Only a matching offset advances the prefix; stale and out-of-order offsets leave
it unchanged. A short nonempty response advances by its actual size. A matching
empty response terminates collection and invokes decompression and dictionary
validation. Chunks accumulate in a sequence and are concatenated once at the
end. Oversized matching chunks and wire-offset exhaustion are explicit failures;
no wraparound silently restarts the transfer. Completion prevents further requests.

Frame acknowledgement and application response are separate observations.
`Link` retains ownership of an unacknowledged request and its replay. Once an
ACK releases that ownership, an absent identify response still leaves the
collector's offset unchanged. A caller may issue a fresh request at that offset.
This corresponds to the distinction in the
[pinned response waiter](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/serialhdl.py#L325),
without embedding its delay/backoff policy in byte collection. The candidate
collector has no timer or transport effects; it does not silently enqueue work
when its current request is inspected.

`Runtime.Identify.Exchange` supplies that application retry policy around the
collector. Its selected schedule follows the pinned response waiter: an initial
attempt and five fresh retries, with waits of 10, 20, 40, 80 and 160 milliseconds
after acknowledgements without useful responses. The sixth unanswered ACK
permits immediate exhaustion. This is a per-chunk policy; the whole connection's
startup deadline is separately owned by `Runtime.Klipper.Connection`.

An offered request does not consume an attempt. The serial owner carries its
opaque attempt identifier as link metadata and commits submission only when
`Link.send` emits the original frame. Sending and recording submission belong
to one owner turn, without intervening input processing. A blocked send leaves
the offer available. Unacknowledged frames have no application response timer:
the link owns their replay. Only an ACK for the current attempt arms its response
deadline; duplicate and stale ACKs cannot move it. Response progress invalidates
both the old deadline and any offered but unsubmitted retry, and resets the
budget for the next offset. A late response from an earlier attempt remains
useful when its offset matches: the firmware wire message has no attempt token.

The owner processes an entire receive batch before inspecting the next request.
This matters when the final permitted attempt delivers its ACK and response in
one frame: inspecting exhaustion between those observations would reject a
successful exchange. `nextWake` is a scheduling hint; waking the owner causes it
to inspect current state, rather than authorizing a captured request to run.
The component takes monotone host timestamps from that owner and performs no I/O.

The integration harness begins with an established link and a synthetic peer.
It loses the first request frame, exercises link replay, then loses one or five
responses while delivering their ACKs. It services the exchange's deadlines;
no fixture delay chooses when to retry. The five-loss case succeeds on the sixth
attempt. Frame sequence numbers cross their wrap, fragmented responses pass
through the stream decoder, and the completed dictionary matches the original
uncompressed fixture. Separate checks cover retry exhaustion, stale ACKs and
offers, every chunk size from one through forty, short-chunk progress, duplicate
and out-of-order offsets, terminal behavior and binary response data. A
regression witness caught and now checks invalidation of an unsubmitted retry
offer when a delayed response advances the offset. These codecs, collector and
exchange APIs are provisional.

### Established connection ownership

`Runtime.Klipper.Connection` now composes the exchange and link in one newtyped
`Control` computation. Its `Session` keeps identification-attempt metadata
distinct from application metadata while retaining one transport ledger through
the transition. Dictionary discovery does not restart sequence numbers, replace
the stream decoder, or erase replay and timing history. The `Identified` notice
exposes the discovered dictionary; subsequent raw publication carries the
caller's application metadata through normal link acknowledgements. This gate
establishes identification only, not device configuration or motion permission.

`service` gives existing transport work priority over new identification
requests, prepares submission before emitting, and commits it only on original
emission. Response progress cannot consume credit still owned by an older frame.
`receive` handles the complete notice batch without exposing an intermediate
retry decision. Unknown bootstrap payloads are returned as `Unparsed` bytes,
because their message boundaries cannot be recovered from an unknown schema.
Bytes following the terminal identification response are likewise preserved for
the next protocol consumer. Malformed identification or retry exhaustion latches
failure; earlier link effects are retained. Identification failure is reported in
the received notices so earlier notices from the same batch are not discarded.

Acknowledgement and driver completion remain separate even when the peer ACKs
before the driver callback arrives. `Link.activeOutput` exposes that outstanding
write without duplicating its state in the connection owner. While a write is
outstanding, `nextWake` suppresses transmission and response-retry wakeups;
the callback must settle before further publication. The startup deadline
remains observable independently of that callback.
Identification failure prevents publication but still permits that callback.
The wrapper does not own an application queue: as with `Link.send`, callers
service existing work before attempting an application original.

The connected identification test now uses this owner rather than reproducing
the composition in its harness. After dictionary discovery, it sends a command
encoded from the discovered schema, checks the continuing sequence number, loses
the command frame, and verifies its application metadata after replay and ACK.
Additional witnesses cover response progress before credit release, ACK before
write completion, failure before write completion, unknown bootstrap bytes,
the terminal response's trailing bytes, and six unanswered attempts. Physical
opening, firmware configuration and device I/O
remain unfinished. The owner is an
executable design candidate, not an approved API.

The connection's `start` requires a host-clock deadline strictly later than its
creation instant. This belongs to caller policy: the
[pinned startup operation](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/serialhdl.py#L87)
waits five seconds for dictionary acquisition, while the candidate library does
not hard-code that duration. Its chosen boundary is explicit: identification
must complete strictly before the deadline. Input observed at or after it cannot
complete identification, even if it contains the terminal chunk. Successful
identification removes that deadline from application operation.

Each connection operation first observes monotone time through `Link.advance`,
which emits no bytes and retires no transport work. Expiry is checked before
servicing retransmission or interpreting application input. A newly observed
expiry produces a `Failed` notice on receive; subsequent receive
batches preserve their unparsed bytes without repeating the notice. Publication
returns the latched failure. A driver completion still reports its own result,
and the connection's `failure` inspection exposes any expiry it observed. This
keeps callback settlement distinct from successful startup. Already-issued
output is not retracted, and no new output may be issued after expiry.

The deadline is included in `nextWake` even while a write is outstanding, so a
missing callback cannot suppress it. Tests exercise a wholly silent peer through
actual link backoff until the exact deadline, an unreturned driver callback,
late callback settlement, clock regression after expiry, and terminal dictionary
delivery just before, at and after the boundary. Existing application-traffic
tests run well after that startup deadline, checking its removal on success.

### Unknown-sequence startup

`Connection.discover` starts with an open transport but no known peer sequence.
Its seed is only the sequence on an empty probe, not a claim about firmware
state. The same startup deadline covers discovery and identification. The link
owns discovery writes, completion identifiers, the input decoder and probe
backoff; the connection does not duplicate these resources in a second owner.

The wire requirement comes from the pinned firmware's
[frame admission](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/command.c#L276)
and dispatch loop. An empty valid command frame executes no commands. If its
sequence matches, the peer advances once and acknowledges; if it differs, the
peer rejects it and reports the sequence it expects. Either response supplies
the sequence for the first identification request. Repeating the same probe
after losing its response works in both cases, including sequence wrap.

The link's sequence state is explicitly `Seeking` or `Known`. While seeking,
ordinary `send` rejects publication, and `service` emits a synchronization byte
followed by the empty probe. Probes own physical writes but no application ledger
entries. Their retry delay uses the existing timeout estimate and exponential
backoff; input acknowledgements during discovery are not RTT samples for an
application request. A complete valid received frame establishes the peer's
reported sequence, initializes the still-unused ledger, and emits `SequenceEstablished`.
The stream decoder and outstanding write are retained. Subsequent frames use
the established ledger's normal receive-window rules; discovery cannot be
re-entered to excuse an out-of-window sequence.

The fresh, ordered, exclusively owned transport assumption remains explicit.
Four wire sequence bits cannot establish that an arbitrary queued response
belongs to a new physical connection. Physical opening, draining/reset policy
and transport-specific service contracts remain separate work.

An independent test peer applies the firmware's empty-frame sequence rule for
all sixteen initial sequences, probe seeds zero and fifteen, and three delivery
cases: no loss, a lost probe, or a lost probe reply. Every one of these 96 cases
continues through dictionary acquisition, identification-response loss,
dictionary-encoded application publication and application replay. Fragmented
discovery input, a partial following frame, and ACK-before-write-completion
exercise preservation of decoder and driver ownership across the transition.
Corrupt input cannot establish a sequence, and silent discovery expires under
the shared startup deadline. These remain executable candidates for approval.

### Configuration status and identity boundary

`Backend.Klipper.Configuration` describes the firmware control language:
`get_config`, `allocate_oids count=%c`, `finalize_config crc=%u`, and
`config is_config=%c crc=%u is_shutdown=%c move_count=%hu`.
Command and response identifiers are resolved from their respective dictionary
tables by complete schema. `Dictionary` now retains the response table and
exposes separate lookup operations; a response cannot accidentally be resolved
as a command just because its text is present elsewhere.

The consumed `Status` retains the configured flag, stored identity, shutdown
flag and move capacity independently. The codec rejects narrowing beyond the
declared byte/unsigned-short fields and flag values other than zero or one.
These flag domains agree with the pinned firmware's `is_finalized` and
`sched_is_shutdown`, both of which explicitly return boolean values. Successful
decoding does not decide whether attachment or new configuration is appropriate.

`Identity` is a newtype over the firmware's stored 32-bit token. Its semantics
come from [configuration finalization](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/basecmd.c#L242):
the MCU stores the host-supplied value after finalizing allocation. It does not
compute a checksum of the received object definitions. Python Klipper's
[configuration builder](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/mcu.py#L1013)
computes that value from UTF-8 configuration command text joined with newlines,
after pin-name resolution and before appending `finalize_config`.

There are two still-open attachment contracts. Reattaching to Python-Klipper
configuration requires matching its identity construction, object numbering,
setup semantics and restart initialization. A Fleetholm-owned configuration can
choose its own identity construction but must still establish the object image
and its initialization obligations. The common wire codec settles neither.
This choice has been surfaced to Carter for review. No identity policy is
inferred from the synthetic fixture's stored token.

The pinned host's [connection procedure](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/mcu.py#L1042)
first queries configuration and rejects shutdown. An unconfigured MCU receives
allocation, object setup, finalization and initialization commands. An already
configured MCU with the expected identity receives restart and initialization
commands. Another query checks configuration and supplies the move count from
which reserved slots are deducted. Identity equality therefore does not erase
the initialization phase or establish current motion state.

The integration path now configures an initially unconfigured peer after
dictionary discovery in all 96 unknown-sequence cases. It queries status,
allocates one object slot, defines stepper object zero, finalizes with an
explicit fixture token, and queries again. The peer's status follows its
executed commands: initially unconfigured with zero capacity, then configured
with the stored token and a fixture allocation of 64 move slots. Subsequent
application traffic addresses the object that setup actually established.

The setup ACK is lost after the peer executes the definition. Link replay must
retain the original sequence: the peer suppresses re-execution, whereas a fresh
allocation of the same object would fail. The test checks the exact object
image, execution count, command metadata and released credit. Its peer is an
independent model of this small control-language subset, using fixed fixture
tags rather than the host setup decoder. It does not model GPIO timing, heap
capacity or firmware execution generally. Configuration orchestration now lives
in the runtime owner described below. Complete image compilation, identity
construction and physical restart/recovery policy remain unfinished.

### Stepper setup: names, wire values and nominal pulse timing

`Backend.Klipper.StepperConfiguration` describes the canonical host forms of
`config_stepper`: object identity, step/direction pins, rising/falling/both-edge
selection, and pulse ticks. Its object identity is shared with subsequent
stepper commands. Construction does not prove pin ownership, driver capability,
homing or readiness to move.

Firmware pin names are resolved through dictionary enumerations. A range such
as `PA0: [0,16]` denotes `PA0` through `PA15`; lookup computes the offset without
expanding the range. Numeric suffix origins and canonical decimal names follow
the pinned [enumeration expansion](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/msgproto.py).
Different names may denote the same numeric pin. Conflicting overlapping
definitions are rejected; this deliberately differs from Python's iteration-order
overwrite. Host board aliases, reservations and sharing rules are separate work.

The `%c` spelling does **not** make a pin an eight-bit value. The firmware's
[command decoder](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/command.c#L110)
preserves 32-bit arguments, and `config_stepper` passes them to GPIO setup.
In the [Linux pin numbering](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/linux/internal.h#L9),
`gpiochip1/gpio3` is `1*288+3 = 291`. That concrete regression caught and removed
an erroneous `Word8` narrowing in the candidate implementation. Similarly,
the canonical both-edge discriminator is signed `-1` despite its `%c` schema;
it cannot be represented by a Boolean inversion flag.

Pulse quantization keeps two explicit candidates: truncate nominal ticks, or
round upward at the supplied nominal frequency. At 12 MHz, 1.4 microseconds is
16.8 ticks: these produce 16 and 17 respectively. Two microseconds is exactly
24 nominal ticks under either rule. Truncation follows the pinned host's
nonnegative conversion rule, without claiming identical floating-point input
rounding. Upward rounding avoids shortening at that rate; neither variant
establishes a physical minimum without frequency bounds and GPIO timing
semantics. The signal-selection candidate below handles both-edge eligibility
and older firmware's zero-width convention. The wire AST and both quantizers remain
provisional candidates for Carter's approval.

### Configuration execution ownership

`Runtime.Klipper.Configure` executes an already compiled `Plan`. Its three
command lists have different meanings: creation establishes the object image
(including allocation and finalization); restart reinitializes an existing
image; common initialization follows either path. The lists contain firmware
command payloads. They are not a language of Haskell runtime effects. The
producer remains responsible for their schemas, object identities, pin ownership,
hardware capabilities and configuration identity. The executor checks protocol
progress and reported status; it cannot recover those compilation obligations
from opaque bytes.

The phase structure follows the pinned host's
[configuration connection procedure](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/mcu.py#L1042):

| Phase | Observation or work | Successor |
|---|---|---|
| Inspect | Query configured/shutdown state and identity | Select creation or matching attachment |
| Mutate | Deliver creation + initialization, or restart + initialization | Verify after the last acknowledgement |
| Verify | Query configuration again; check identity and reserved move capacity | Return established status and available slots |

`RequireUnconfigured` rejects an already configured device. `AttachMatching`
permits attachment only when the reported identity matches the plan. Either
policy creates an image when the reported state is unconfigured. These are
executable alternatives, not approval of an identity algorithm or a claim that
an unconfigured flag proves a pristine allocator. An interrupted earlier setup
may have allocated objects without finalizing; recovery from that condition
requires an explicit device-reset policy.

Two retry mechanisms must remain distinct. A mutation is published once as
an original frame; its phase advances only on that frame's acceptance. The
existing link owner retransmits the same sequence and bytes if delivery is
uncertain. It is never converted into a fresh mutation request. Status queries,
however, may be accepted without yielding a response. The configuration owner
then issues a fresh `get_config`, following the pinned synchronous
[query retry schedule](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/serialhdl.py#L325):
10, 20, 40, 80 and 160 milliseconds after successive acknowledgements. Exhaustion
is inspected after the complete receive batch, so a final-attempt response in
the same batch as its ACK succeeds.

A received status does not carry a request identifier. Sending a query alone
is therefore insufficient evidence that a queued status answers it. The owner
requires acceptance of at least one query in the current phase. Connection
notices report frame acceptance before its response payload. On a fresh ordered
transport, this rejects a status at the old receive frontier while allowing a
late response to an earlier retry in the same phase. Such a response cannot
settle the newer retry's driver callback or link credit. Both remain with the
connection, and new commands wait for them. This reasoning shares the existing
ledger's fresh-stream assumption; it does not solve arbitrary stale-frame aliasing
after reuse of the four sequence bits.

`Control` is a newtype over the execution state. The owner adopts an identified
connection with no unaccepted frames and returns it after verification and retirement
of outstanding frames. It preserves decoder state, sequence history and any
remaining physical-write callback. A caller-supplied deadline bounds the entire
execution, including a silent peer or missing callback. At the deadline, no
further commands are emitted and late status cannot establish success. Receive
and completion still settle transport ownership. This is not rollback: mutations
already executed on the peer remain executed.

The connected test driver now only supplies peer responses, time and physical
write completions. Across all 96 startup cases it loses an inspection response,
a setup ACK and a verification response; checks the exact installed object;
and separately exercises matching attachment. Focused checks cover shutdown,
identity mismatch, unconfigured final status, insufficient move capacity,
response-retry exhaustion, last-attempt success, pre-query queued status, late
response during a retry, and expiry with an outstanding write. A compiler probe
also caught an exported record selector that allowed external rewriting of
failure state. Both connection and configuration owners now expose ordinary
read-only accessor functions; GHC rejection probes protect that boundary.

All of these APIs remain provisional. The executor is an embeddable protocol
owner, not yet the complete configuration compiler, machine readiness model or
physical transport driver.

### Compiling declarations into a configuration image

`Backend.Klipper.Configuration.Image` supplies the first object-language compiler,
currently for steppers. A declaration contains a located label, two located
firmware pin names, a selected step-edge mode, direction polarity and a located
nominal pulse duration. It contains no Cartesian/printer geometry. A declaration
for a rotary actuator and one for a linear actuator use the same mechanism.

The builder is an applicative Haskell computation, with representation
`Context -> State Inventory (Validate a)`. The outer state assigns object slots
in declaration order; the inner validation accumulates independent errors.
`pure` allocates nothing, and application sequences both declaration computations
before combining their validations. Its result can be a typed heterogeneous
record, for example `(,) <$> stepper linearSpec <*> stepper rotarySpec`, with
distinct actuator types retained in the two returned bindings. The consumed
`Stepper` values and emitted firmware commands are the source and target data;
there is no free-monad AST of the builder's Haskell implementation.

Successful pin resolutions are collected independently of other field results.
If one declaration has a valid step pin but an invalid direction pin, its step
claim still participates in collision analysis. Claims are keyed by resolved
firmware number, so different enumeration names cannot conceal a shared pad.
Every claimant receives a located diagnostic. The initial policy requires
exclusive step/direction pins; explicit pin-sharing arrangements and host board
aliases remain separate work. Firmware `RESERVE_PINS_*` constants are also
resolved into numeric identities and checked against claims. Reserved names
absent from the exported pin namespace cannot be selected by these declarations
and are omitted from that numeric map.

Object IDs range from zero through 254: the firmware's allocation *count* is
eight bits, so allocating 256 slots to use ID 255 is unavailable. Capacity
errors are diagnosed before an image can be published. Complete validation
precedes publication of allocation, object definitions, finalization and restart
payloads. Independent errors do not suppress nominal pulse-rounding warnings.
Identity is supplied by the caller; compilation does not silently choose a
checksum algorithm or Python-compatible object ordering.

Each returned `Binding actuator device` retains its object ID, resolved command
schemas and direction polarity. Its encoder flips `SetDirection` for reversed
bindings and preserves other command meanings. This follows the host-side
[direction inversion](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/stepper.py#L50)
boundary; `config_stepper` has no direction-inversion field. Bindings and images
are opaque, with ordinary read-only accessors. GHC probes reject both external
record updates and coercions between actuator/device identities.
`Configure.fromImage` carries the image's device parameter into `Plan device`
and the execution owner. The explicitly low-level plan constructor remains
available for additional supplied commands; it is not a compiler-validation proof.

`Host.Configuration.Stepper` keeps Klipper spelling at the frontend. It reads
`[!] [mcu_name:] pin_name`, requires both pins on the selected MCU, and interprets
`step_pulse_duration` in seconds with the pinned source's zero-to-one-millisecond
range. Unqualified pins mean the chip named `mcu`. The caller supplies the
driver-specific default pulse duration; the frontend does not invent a TMC or
other driver profile. It retains step-pin polarity; the image compiler selects
the wire mode from explicit driver capability and firmware metadata. Resolving a firmware pin name
alone does not establish output capability or physical timing.

Integration now connects configuration text, this elaborator, image compilation,
runtime execution, wire delivery and application traffic through the returned
binding. The fresh image contains a stepper at object zero and a single-wire
UART bus at object one. Matching attachment
executes its compiled zero-clock restart before a distinct fixture initialization
clock, making ordering observable. Separate checks compile an `X/Y/Z/A/B/C`
roster, verify heterogeneous bindings, polarity, alias conflicts, reservations,
warning retention and object-count limits. The six labels exercise object
compilation only; they do not claim completion of six-axis motion planning.
Other firmware object families, board aliases, enable-pin sharing, driver
configuration and hardware readiness remain unfinished. This builder is an
executable design candidate awaiting Carter's approval.

### Step signal selection and driver obligations

`Backend.Klipper.StepperSignal` is a provisional compatibility policy, kept in
the Klipper backend. Its input separates three facts: the nominal duration
requested by the frontend, pin polarity, and whether the embedding driver can
be programmed for either single-edge or both-edge operation. The firmware
dictionary supplies capabilities. `Selection device` returns the MCU edge
mode, encoded ticks, original duration, encoding interpretation and selection
reason. Its required driver mode is derived from the MCU mode; there are no two
independently mutable mode fields that could disagree.

The policy follows the pinned host's
[selection predicate](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/stepper.py#L78):
a single-edge driver stays single-edge; switchable drivers fall back above
500 ns, above 150 ns with the legacy flag, when neither both-edge capability
is advertised, or when optimized unstep is advertised. The original polarity
survives every fallback. At exactly 150 ns and 500 ns, the respective duration
test permits both edges. The legacy flag causes zero pulse ticks to be emitted
when both edges are selected, even when the modern flag is also present.
Missing numeric constants mean zero; malformed present constants produce a
diagnostic rather than silently disabling a feature. This strict metadata
handling deliberately does not reproduce Python's permissive integer conversion.

Selection and quantization answer different questions. At 12 MHz a 100 ns
request is 1.2 nominal ticks. The two rounding candidates encode one or two
ticks without changing the selected edge mode. A legacy selection instead
encodes a tagged zero sentinel and retains the original 100 ns request.
Its warning is `legacy-step-pulse`, not `pulse-rounded`: zero here is a protocol
convention, not a claim that the electrical requirement vanished. This old
encoding is supported by the pinned host's compatibility branch; no old firmware
execution has been validated by these tests.

Nor does nominal rounding establish a physical pulse-width bound. The current
[firmware's optimized paths](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/stepper.c#L131)
can select event routines that do not schedule `step_pulse_ticks` directly.
Oscillator bounds, GPIO transitions, driver setup/hold and minimum intervening
step times require their own physical account. This selector does not alter the
motion planner or certify those constraints.

`Image.stepper` declares a single-edge driver. `Image.stepperWith` accepts an
explicit driver capability and compiles the selected signal. `Image.signal`
retains that selection on the resulting typed binding; fallback and legacy
encoding warnings survive the image compiler's validation. The embedding
driver must program the returned mode before motion. This is a concrete
unfinished dependency: upstream's
[TMC connect handler](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/extras/tmc.py#L497)
sets `dedge` after learning the selection. The register operation below now
implements that field update over an embedding exchange service; live execution
ownership and a motion-readiness contract remain unfinished.

Tests exercise 192 combinations of firmware profile, polarity, driver capability
and nominal duration, plus explicit threshold and malformed-metadata cases.
Image integration independently decodes the emitted setup fields for modern,
legacy and fallback cases and checks the driver obligation retained by the
binding. GHC rejects cross-device coercion of selections and record updates
through their accessors. These witnesses support the executable candidate;
they do not finalize its API or establish physical driver behavior.

### Driver register operations and the UART boundary

The TMC2209 candidate separates the chip's datagrams, Klipper's MCU envelope,
and the Haskell computation that performs an operation. `Driver.TMC2209` lives
in the backend sublibrary without importing Klipper modules. Its current
vocabulary is deliberately small: reads of IFCNT/CHOPCONF and ordinary CHOPCONF
assignment. `Runtime.Driver.TMC2209.Driver transport m` is a newtype over reader
and error transformers, parameterized by the embedding effect `m`. Its request
values describe chip transactions, not an AST of Haskell control flow.

The [TMC2209 datasheet, revision 1.09](https://www.analog.com/media/en/technical-documentation/data-sheets/tmc2209_datasheet_rev1.09.pdf)
specifies the relevant observations: IFCNT increments for accepted writes and
wraps modulo 256; CHOPCONF bit 29 is DEDGE. UART packets contain a node address,
register discriminator, optional big-endian data and CRC8. Reply packets address
the host (`0xff`), so they do not identify the originating node. That last fact
is why response correlation and exclusive access belong to the exchange owner.

`configureEdges` reads CHOPCONF, changes only bit 29, reads IFCNT, performs the
assignment, reads IFCNT again and finally checks CHOPCONF against the desired
word. For observed counters `before` and `after`, the calculation is
`delta = after - before` in `Word8`. Under exclusive access, delta one observes
the write; delta zero permits another assignment, up to five total attempts.
Other deltas fail as inconsistent counter movement. This check is conditional:
modulo counting cannot establish exclusive access or distinguish every reset
or interfering-write history. The embedding service must provide ownership.
Readback supplies an additional, different observation: the actual register word
at that point equals the desired word. It is not a persistent motion permit or
evidence that all other driver registers are initialized.

The pinned host's
[register-write routine](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/extras/tmc_uart.py#L246)
also uses IFCNT and five write attempts. This candidate deliberately adds
CHOPCONF readback and stops on counter movement inconsistent with its ownership
contract. Invalid chip replies permit five read attempts. Transport failures
stop immediately, preserving the underlying effect history; a lost completion
after an executed write neither rolls the write back nor yields verification.
No generic retry facility is exported for OTP or write-to-clear registers.

The callback supplied to `Driver.run` completes an entire UART exchange. It must
bound its waits, serialize access for the whole operation, and prevent stale
responses from satisfying later requests. The step source must be quiescent
while the edge mode changes. These are embedding obligations, not properties
established by the callback's Haskell type. Tests now instantiate this effect
both with a register peer and through the established protocol connection, as
described below. Physical I/O and whole-operation bus arbitration remain work.

`Backend.Klipper.TMCUART` resolves the exact `tmcuart_send` and `tmcuart_response`
schemas, adds UART start/stop bits, and handles Klipper's length-prefixed buffer
fields. Four/eight chip bytes become five/ten packed firmware bytes. The adapter
uses the pinned host's extended sync byte `0xf5`; the chip CRC includes that
byte. Incoming data must match the expected object and response length, and
every character's framing is checked before chip header/CRC validation. A
malformed MCU envelope is an adapter failure; it is not silently converted to
an empty successful chip reply. As in
[the firmware implementation](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/tmcuart.c#L190),
a host-frame acknowledgement and UART completion are separate events.

The integrated test starts with a compiled actuator signal, selects the matching
chip edge mode, and executes the register operation through actual command and
response codecs. A bit-list encoder independently checks the UART layout. The
peer injects a dropped write and IFCNT rollover. Other tests cover every single
bit corruption of representative chip replies, all UART framing bits, bounded
read/write failures, wrong register readback, counter interference, and transport
failure after a side effect. GHC checks bus/schema device roles and accessor
opacity. The bus binding now comes from the same compiled object image as the
stepper. A separate startup witness executes that image through the existing
connection owner. The register peer substitutes for physical driver behavior;
the additional connection-backed witness below covers response ownership.
Live bus/mux arbitration and physical driver timing remain integration work,
along with the rest of driver initialization.

### UART objects in the configuration compiler

`Image.uart` takes a located object name, wiring, pull-up choice and nominal bit
period. `SingleWire pin` owns one physical resource and emits it in both RX and
TX fields. `TwoWire rx tx` owns two distinct resources; aliases resolving to the
same physical pin are rejected for this explicit two-wire declaration. A future
Klipper frontend must normalize equal resolved RX/TX settings to `SingleWire`.
This distinction follows the firmware's
[single-wire selection](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/tmcuart.c#L173),
which compares the numeric pin identities. Multiple addressed drivers should
reuse the resulting bus binding; redeclaring a bus does not bypass pin ownership.
Address uniqueness and mux-channel admission are not yet implemented.

The common builder now factors object-number reservation, name validation,
pin claims and validated command emission. Steppers and UARTs use the same
allocation sequence and resource inventory. Known pin claims remain visible
when another field fails, so an invalid UART period or unknown TX pin does not
hide an RX collision with a stepper. No image or bindings are published when
any declaration fails. Empty and duplicate names use the general diagnostic
codes `empty-object` and `duplicate-object`. The builder remains applicative;
these internal helpers do not introduce a runtime-effect AST or expose a new
monadic dependency between declarations.

`Backend.Klipper.Pin` now carries the shared nominal device-indexed pin type.
The stepper codec reexports its previous pin API, while UART setup uses the same
identity directly. `TMCUART.BitTime` separately represents a positive uint32
tick count. Conversion follows the pinned host's truncation of the nominal bit
period and reports any rounding. At 12 MHz, 40 kbaud gives exactly 300 ticks;
9 kbaud gives 1333 ticks after truncation. Nonpositive periods and positive
periods below one tick are rejected. This establishes a representable nominal
configuration, not baud accuracy under oscillator variation or firmware latency.
The step-pulse rounding choice does not control UART timing.

The 96 unknown-sequence startup cases now configure both object families,
verify the final status, and retain the existing bus on matching attachment.
The independent peer checks their common object namespace. The register
integration uses the allocated bus identity and checks its emitted setup bytes.
Additional tests cover one/two-wire wiring, cross-family pin and label conflicts,
reserved pins, retained claims on failure, and bit-period diagnostics. GHC
checks the shared pin, setup tag and bit-time device roles. UART setup and these
builder changes remain provisional candidates for Carter's review.

### Owning one UART exchange on the established connection

`Runtime.Klipper.UART.Session` retains the existing `Connection.Session`; its
newtyped `Control` computation advances that owner without constructing a new
link or resetting its sequence. Starting requires an identified dictionary,
no unaccepted host commands, no outstanding physical-write callback, and a
future deadline. The caller additionally attests that the bus has no earlier
UART operation outstanding. An idle host link does not establish an idle bus.

There are three distinct observations. A host-frame acknowledgement permits
the exchange to consume its bus's UART response. That response supplies the
UART bytes. The local physical-write callback settles the transport's output
ownership. A successful result, and release of the connection for another
operation, require all three. Responses received before acknowledgement do
not answer the pending request; acknowledgement and response in one frame
work because the connection reports acceptance before its payload.

The MCU response boundary differs from the host command boundary. The pinned
firmware's [`command_encode_and_frame`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/command.c#L215)
frames one response, and the host's
[`MessageParser.parse`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/msgproto.py#L285)
rejects trailing data after that response. Several response frames may arrive
in one transport read; this does not put several responses in one frame.
The UART owner interprets only its tag and bus, rejects trailing bytes on a
matching response, and returns all connection notices to its caller. The
existing stream decoder already handles unrelated frames and fragmented reads.
Object numbers are checked before narrowing to a byte. The earlier synthetic
same-payload batching example was not evidence of firmware behavior; its
recursive scanner and extra envelope API have been removed. A generic schema
decoder is not a prerequisite for this exchange.

Identification and configuration status handling enforce the same frame
boundary before updating their semantic state. In particular, an otherwise
complete final identify reply with trailing bytes cannot publish a dictionary,
and a status reply with trailing bytes cannot advance inspection or establish
configuration. A separate response frame after dictionary completion remains
available as an uninterpreted notice. Low-level codecs still return a suffix;
the frame-owning caller is responsible for requiring it to be empty.

Link replay resends the original command under the original sequence. This
candidate does not issue fresh UART requests after an acknowledged command.
That is an explicit compatibility gap: the pinned host's
[`RetryAsyncCommand`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/mcu.py#L40)
issues fresh retries while waiting. The firmware
[silently drops requests while its UART is active](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/tmcuart.c#L191),
and its completion report contains an object number and data, without an
attempt identifier. Retry and recovery must therefore account for operations
whose completion was lost, and for responses to prior attempts. This owner
only covers a single original transaction under the stated idle-bus assumption.

Expiry occurs at deadline equality, before processing the arriving event.
Failure is retained; late input and physical callbacks may settle the link
but cannot turn the operation into success. A failed owner does not release a
connection through the successful-release API. Reset, recovery and fresh
application retry remain unimplemented, not discharged by this restriction.
The clock continues to reject regression after failure.

The startup harness supplies the allocated bus and configured connection to
this owner. Its register callback runs `Driver.configureEdges` through five
successive exchanges on that same connection. An independent bit-list peer
interprets each emitted request; starting with CHOPCONF `0x10000053` and IFCNT
255, it observes the write to `0x30000053`, counter rollover to zero, and the
final readback. Other cases cover reply-before-write-callback, old-frontier
responses, interleaved response frames at every transport-read split, link replay, an ACK
without UART completion, malformed data, write failure and late completion
after expiry. These are protocol execution witnesses with a synthetic peer,
not hardware timing measurements. The owner and its contracts remain
provisional candidates for Carter's review.

### Buffered submission and actual host I/O

The physical backend cannot certify a planned UART interval merely because an
OS write returned. In particular, [`hFlush`](https://hackage-content-origin.haskell.org/package/base-4.22.0.0/docs/System-IO.html#v:hFlush)
flushes the Haskell handle buffer to the operating system; it is not a UART
drain or an MCU acknowledgement. The provisional link now selects one service
contract for its lifetime:

| Session | Completion evidence | Delivery windows | RTT observation |
|---|---|---|---|
| `start` / `discover` | `Written`: the declared transmission interval was met | admitted against the supplied model | original frame's attested transmission completion |
| `startBuffered` / `discoverBuffered` | `Submitted`: bytes accepted by an ordered buffered driver | rejected before issuing work | no wire-completion sample |

Both retain unaccepted frames until the MCU acknowledges them. `Failed` retains
the existing partial-write recovery semantics. The owner rejects a completion
for the wrong contract without releasing the active output. Buffered submission
may complete before nominal serialization ends; the nominal baud rate still
informs retry and pacing policy, but supplies no physical delivery guarantee.
The mode is retained in each opaque output so an I/O adapter can reject work
whose contract it cannot satisfy before writing bytes.

`Runtime.Transport.Handle.Transport link` is a newtype over a private reader
environment in `IO`. `withHandles` supplies a fresh link brand, takes exclusive
ownership of the input/output handles, and starts separate readers and writers.
There is one pending write and a bounded event queue of sixteen entries; each
input chunk is at most 4096 bytes. A write remains owned until its completion
event is consumed. The consumer observes input, submission, write/read failure,
EOF and deadline wakeups. Event timestamps are sampled when delivered to the
serial protocol owner, avoiding an assumption that enqueue timestamps from two
workers already form a monotone history. Converting the observed nanosecond
counter to rational seconds preserves its value, not a claim of clock accuracy.

Cancellation is a concrete backend obligation. The first prototype reached
dictionary completion over in-process pipes but hung while cancelling its idle
reader. This occurred with GHC 9.14.1's default `mio` and with verified `winio`;
unmasking the worker did not fix it. That failed prototype is preserved in
commit `4f8d914`. The current scope requires an explicit shutdown action that
unblocks both reads and writes. It runs shutdown, cancels and joins both
workers, then closes the handles, including on an exception from the caller.
The supplied shutdown must work under exception masking. Generic `Handle`
operations do not establish that contract; a concrete serial/socket/process
backend must supply it. Protocol state must be discarded on scope exit because
cancellation can leave a write's outcome uncertain.

The executable witness uses an owned subprocess as the peer, with termination
as its shutdown operation. Actual OS pipe I/O carries discovery and all
compressed-dictionary chunks through `Connection`; the peer decodes requests
and separately writes response-frame fragments. Additional cases exercise a
deadline while the reader is blocked, EOF, write failure after the peer closes
its input, refusal of further writes after failure, and exceptional scope exit.
Link tests separately reject timed obligations on buffered sessions, reject
contract-mismatched completion, and show that submission neither retires a
command nor creates a wire-completion RTT sample. This connects real I/O to
startup; serial-port opening and a physical motion transport contract remain
work. All APIs are provisional.

The subprocess witness passes on native Windows with GHC 9.14.1's default
`mio` manager. A separate run with `--io-manager=winio` hung even after the
subprocess peer was gone; the exact remaining blocked operation has not been
isolated. The fixture now rejects that manager explicitly instead of hanging.
This is an unresolved backend limitation, not evidence that all WinIO handles
are unusable or that thread cancellation is generally sufficient under `mio`.
The generic adapter still requires a concrete shutdown action whose unblock
contract is verified by its embedding backend.

### Running protocol owners through I/O

`Runtime.Klipper.Run` supplies provisional library entry points:
`identify`, `configure`, `uart`, `query` and `publish`. Each interprets the existing
owner's service, receive and completion transitions through `Transport.Handle`; their common
loop is private. The protocol owners still choose commands, retries and phase
transitions. The runner submits emitted bytes, waits for transport events, and
forwards every returned connection notice to the embedding caller.

There are two completion obligations: the protocol answer and the outstanding
driver callback. For example, `Configure.result` can be established before that
callback arrives. The runner waits for both before returning `Completed`, so its
caller can begin a UART exchange without an outstanding local write. An explicit
runner deadline bounds this wait even after the protocol owner's deadline has
ceased to apply. Deadline equality expires the run; a callback or input already
dequeued is processed before returning, preserving the event in the retained
state. The next clock observation prevents late success. Notice-handler effects
and backend shutdown are caller obligations, not bounded by this deadline.

`Stopped` returns the current owner alongside the reason. A failed OS write is
first delivered to the owner as `Link.Failed`; EOF and read failure do not invent
an acknowledgement. Submission rejection retains the issued output so the
caller can distinguish it from a successful operation. No failure rolls state
back or reconnects automatically. A thrown exception from caller code escapes
to the enclosing transport scope, whose shutdown contract still applies.

The subprocess test now continues from dictionary acquisition through compiled
UART object allocation/setup/finalization and status verification. It then runs
the driver's five exchanges, preserving unrelated CHOPCONF bits and checking
IFCNT rollover and readback. The peer reuses the independent fixture interpreters
for configuration commands and UART packets, and injects an unrelated response
frame on each exchange; all five reach the notice handler. Additional runner
cases check expiry before publication, expiry with an outstanding command, EOF
after a request, and a failed write that settles the callback while retaining
the unaccepted command. These are executable composition checks, not physical
device evidence or approval of the proposed API.

### Timer queries and causal sample brackets

The pinned firmware reads the timer while handling
[`get_clock` and `get_uptime`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/basecmd.c#L284).
The former returns a 32-bit word; the latter also returns the high word maintained
by firmware. `Backend.Klipper.Query.Query device value` records this difference:
`Uptime` returns `Tick device`, while `Counter` returns `WireTick device`.
Dictionary resolution checks the complete command and response schemas.
Decoding requires the entire response frame, and combines uptime words in
`Integer` before constructing the tick. The uint64-maximum test is a codec-domain
check, not an argument about a machine's plausible operating lifetime.

`Runtime.Klipper.Query` owns a single outstanding query through a newtyped
computation. It separates request acceptance, response arrival and local write
completion. A reply cannot answer before the request is acknowledged, and an
answer does not release the connection until the callback settles. Timeout,
malformed reply and failed write retain the owner; a late reply cannot revive
an expired operation. Unrelated response frames remain in the notice stream.

Let `s` be the host time before the first command submission and `r` the host
time when its response is delivered. If the response belongs to this query on
the continuing, ordered connection, the firmware sampling event lies between
those events. A transport replay can cause later execution or recover an ACK;
it cannot justify replacing `s` with the replay's issue time. The owner therefore
retains the original `s`. This gives a causal bracket, not a midpoint estimate,
an oscillator accuracy bound, or a measurement of one-way latency. Pure callers
must supply truthful timestamps; the I/O runner obtains them from its monotonic
clock. The firmware protocol has no query identifier: absence of an earlier
outstanding query of the same response kind and continuity of the MCU epoch
are explicit caller obligations, not properties inferred from an ACK alone.

The subprocess witness samples a synthetic timer at request execution:
`ticks(ns) = 2^32 + floor(12,000,300 * ns / 10^9)`, using the same machine's
monotonic clock source as the host runner. It verifies that full uptime lies
between the bracket's endpoint readings and that the subsequent wrapped word
has one representative in its bracket. The fixture runs 25 ppm above its
advertised nominal frequency. This checks the acquisition path with
a coherent timer model; it does not measure a physical MCU oscillator.
Pure tests separately exercise reply-before-callback ordering, a pre-ACK reply,
replay framing and timestamp retention, malformed responses, deadline equality,
late completion and write failure. The replay test initially compared whole
writes and failed because replay prepends a resynchronization byte; its corrected
observation is identity of the decoded command frame.

No sample is automatically inserted into `ClockBounds`. Its constant-rate and
rate-band assumptions remain explicit, and neither a regression estimator nor
Klipper's secondary-clock recalibration policy has been selected. Fresh query
retries, periodic service, reconnect epochs and shared connection scheduling
remain open. These interfaces are provisional.

The alternative `ClockTracking` candidate now consumes non-overlapping sample
brackets under a possibly varying rate band. `ClockObservation` supplies their
shared evidence types; `ClockBounds` re-exports its original interface. The
[derivation](clock-tracking.md) gives the endpoint-elimination argument, the two
solver-checked obligations, numerical interpretation and executable comparison.
The subprocess test explicitly supplies its rate band and feeds its acquired
samples through the varying-rate path; this does not infer hardware bounds.

### Per-stepper position observations

The typed query vocabulary now includes `StepperPosition objectId`. The same
query owner and I/O runner handle it; the former `Klipper.Clock` modules have
been renamed to `Klipper.Query`, and `Run.clock` to `Run.query`. These provisional
interfaces describe firmware queries, not a language of Haskell runtime effects.

The codec resolves the full `stepper_get_position oid=%c` and
`stepper_position oid=%c pos=%i` schemas. `Position actuator device` retains the
signed 32-bit wire value with nominal actuator/device roles. It does not unwrap
the counter, identify a homed coordinate, or become a planner `StepIndex`.
Another valid object's reply remains unrelated traffic; an object outside the
byte domain is malformed. The selected reply must consume its whole frame.

The pinned [position query](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/stepper.c#L321)
reports the firmware's pulse-accounting state, not a physical encoder. A position
can repeat during reversals, and a stationary reading can coexist with queued
future motion. It therefore does not establish queue completion or a move-record
release bound. The pipe test makes that distinction concrete by reading zero
before publication and again after queuing the future out-and-back program.

Codec/owner tests cover signed wire extrema, object routing, malformed framing,
response-before-write-callback ordering and causal sample brackets. Compile-fail
probes reject actuator/device coercions and mismatched query-result identities.
Existing clock replay, expiry and failure tests continue through the shared owner.

### Publishing compiled motion on the established connection

`Runtime.Klipper.Publish` owns a finite `Outbox` and the identified connection.
Its newtyped computation services existing transport work before attempting the
next original publication. `Outbox.publishWith` shares the queue transition
between the bare link and the connection: only original emission removes the
head. Replay, waits and rejected sends leave the unissued suffix untouched.
The supplied publication action must therefore attempt original issuance, not
service replay. The representation remains private.

Frame acceptance and byte-credit release are distinct. A data response can
accept the last frame while leaving its bytes reserved until notification
eligibility advances. The publisher waits in that state even with zero frames
in flight. For a byte-limit rejection, subtracting the ledger's current reserved
bytes from the requested total gives this head's encoded size. If that size
exceeds the entire budget, waiting cannot help: publication fails with the head
retained. Simultaneous frame pressure must not hide this permanent rejection.
The pure tests exercise both cases and acknowledgement before the final write
callback. Both completion choices require an empty outbox, no unaccepted frames,
no pending write and no latched failure. `Processed` additionally requires the
notification frontier to cover the last frame; `Accepted` can finish earlier.
Neither choice establishes completion of scheduled device motion.

The subprocess witness composes dictionary acquisition, image configuration
(UART object zero and stepper object one), driver mode/readback, clock sampling,
and publication on the same connection. It compiles four repetitions of
`G1 X0.2 F60` followed by `G1 X0`, with the explicitly homed synthetic Cartesian
profile and 80 steps/mm. The image binding selects the stepper's command tags,
object ID and matching driver edge mode. The finite preload fits the fixture's
verified 64 move slots and emits more than 16 frames. The peer drops the first
step-queue acknowledgement, checks sequence deduplication through replay, and
reconstructs 128 pulses from received bytes. It checks increasing ticks, position
range 0 through 16 and return to zero; it does not receive compiler chunks or
expected step times.

The host projects the acquired tracker to a publication deadline five seconds
ahead. If `U` is the upper reachable tick coordinate there, it chooses the start
`floor(U)+1`. Every admitted clock remains below that tick at the deadline;
the runner must finish publication before the same deadline. The host placement
does not read the peer's timer. Independent assertions use the known +25 ppm
fixture clock to check the start bound and that the whole preload arrived
before its epoch. The [clock note](clock-tracking.md#placing-a-future-start)
derives this choice and distinguishes it from duration calibration.
This is conditional on the supplied rate band and causal sample brackets,
not a bound on OS latency. The publisher assumes the caller has admitted
device resources and chosen command order and timing requirements. Continuous
queue refill, source barriers, homing/enable permission, execution completion
and a physical serial backend remain separate work. This witness establishes
library composition through real pipe I/O, not physical motion accuracy. The
publisher and its interfaces remain provisional.

## Connection-wide firmware shutdown

The pinned firmware emits two different reports in
[`sched.c`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/sched.c#L296):
`shutdown clock=%u static_string_id=%hu` records the shutdown timer word and
reason, while `is_shutdown static_string_id=%hu` reports an already-stopped
firmware instance without a clock field. The backend codec preserves that
distinction. Its timer word is diagnostic data, not an unwrapped instant or
a clock-calibration sample. Reason identifiers remain identifiers.

The provisional connection requires both complete schemas when identification
finishes. Before that point, it cannot interpret arbitrary numeric response tags
as shutdown reports. After acquisition, a valid report latches `DeviceShutdown`;
a malformed report latches `MalformedFirmware`, without claiming a shutdown
occurred. Missing schemas fail acquisition with `ShutdownSchema`. The first
failure cause persists, and every later valid shutdown report remains visible
through `ShutdownReported`. `Unavailable` and `Failed` replace the earlier
identification-specific failure wrappers.

The composition rule is that failure prohibits new publication and successful
operation results, but does not erase transport obligations. Connection receive
processing applies acknowledgements and consumes the entire batch before an
enclosing owner can return a result. Query, UART, configuration and publication
owners consult connection health when exposing success; input and write callbacks
can still settle after failure. Their deadline checks use the pre-event completion
state after validating event time, so a final callback exactly at the deadline
cannot retroactively make an unfinished exchange timely.

Integration witnesses exercise both query-reply/shutdown orders in one read,
shutdown before callback completion in all four owners, retained first causes,
raw field bounds and malformed reports, and a subprocess peer that shuts down
instead of answering an uptime query. The I/O runner returns the firmware failure
and forwards the report. These tests establish host protocol behavior; they do
not implement recovery, clear-shutdown, reconnect, or physical machine stopping.
The design remains subject to Carter's approval.

## Library-owned finite preloads

`Host.Klipper.Preload` connects compiled actuator output to the existing runtime.
Its boundary is deliberately after geometric admission and pulse lowering:
`channel` pairs an `Image.Binding actuator device` with
`Host.Output dimension source actuator device`. Only after this pairing does it
hide the actuator, dimension and source types, allowing one batch to contain both
linear and rotary coordinates. The device parameter retains a nominal role.
`assemble` accumulates duplicate-object, source-barrier, payload and move-capacity
faults. A source barrier cannot silently disappear into an all-at-once preload.
`publish` performs clock admission and invokes the normal I/O runner; there is no
second transport owner or independent replay mechanism.

For a finite preload, concatenating the channel streams is sufficient. Each
stream preserves its own reset/direction/step-command order, and the successful
publication contract places every handler's dispatch before the earliest reset
anchor. Device timers, rather than host frame interleaving, then determine the
intended step times. The producer remains responsible for generating the channels
on the intended common time coordinate. No new geometric representation is implied.

The resource argument is conservative and independent of nominal execution time.
Let `n_i` be the number of `QueueSteps` commands in channel `i`. The pinned
[`command_queue_step`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/stepper.c#L259)
allocates one move node per command. At every dispatch prefix, the number of nodes
this batch can hold is at most `sum n_i`. Consequently that many currently free,
exclusively reserved slots suffice even if no node is reclaimed during loading.
This includes the allocation that occurs before an idle stepper immediately
loads and frees its first node. Admission therefore uses run counts, not pulse
counts, and takes no credit for that early release. It does not infer current
availability from the firmware's total pool size or a commanded position sample.

The time argument depends on processing evidence. `Publish.begin` now selects
`Accepted` or `Processed`. Under the latter, the final result also requires the
connection's reserved-byte ledger to be empty. That ledger retains every frame
until its notification frontier is crossed; a data response accepting the last
frame leaves it reserved. An empty acknowledgement can discharge it after the
handler returns. This reuses the [dispatch evidence](resource-reservations.md)
already represented by the link, without introducing a duplicate progress counter.
If the final processing evidence is lost, the runner may time out; acceptance is
never silently promoted to dispatch completion.

Let `D` be the exclusive host publication deadline, `U(D)` the tracker's upper
reachable device coordinate, and `a` the earliest reset anchor. Admission requires
`U(D) < a`. Success requires dispatch evidence and the local write callbacks before
`D`. Causality and the clock assumptions then place every dispatch before `a`.
`startAfter` supplies `floor(U(D))+1`, including when `U(D)` is integral. This is
placement of a program whose duration has already been lowered; it does not turn
the nominal frequency used for duration into a measured oscillator rate.

The wrapped timer needs a second check. The first move on an idle stepper is
scheduled immediately by its command handler, and
[`sched_add_timer`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/sched.c#L85)
orders raw clocks using signed modular comparisons. For each first step `f_i`,
admission requires `f_i - L(now) < 2^31`, where `L(now)` is the current lower
reachable coordinate. Together with dispatch-before-anchor and positive clock
rates, this puts the first timer strictly in the future and inside the signed
half-range at dispatch. It avoids interpreting a far-future unwrapped integer as
a usable low-word timer. Subsequent runs use the compression layer's admitted
positive interval domain; physical pulse spacing and tracking remain distinct.

The integration fixture now calls this library path with the move capacity
returned by configuration and the clock tracker acquired on the same connection.
Its independent peer still checks bytes and reconstructs pulses, including the
lost-ACK replay. Separate tests cover heterogeneous channels, capacity equality,
simultaneous barrier/resource errors, duplicate objects, strict deadline equality,
and timer-horizon rejection. Compiler probes reject actuator/device mismatches
and cross-device coercions of channels and batches.

This contract assumes configured idle steppers, appropriate enable/reference
state, one continuing MCU epoch, exclusive resource ownership, and valid clock
bounds. A failed publication may have dispatched a prefix; it returns the actual
publication owner and does not roll back device effects. Continuous refill,
barrier execution, hardware readiness acquisition and physical completion are
still separate unfinished work. The representations and APIs remain provisional.

## Endstop observation before reference establishment

An endstop object is an input identified by a sensor and MCU type. It is not an
axis, and it is not proof of a coordinate reference. `Configuration.Image.endstop`
allocates it using the same object namespace, pin claims and firmware reservations
as steppers and UARTs. The declaration carries a physical pin and pull-up choice.
It deliberately does not identify an electrical high level with a logical hit;
the selected input polarity remains an interpretation by the caller or frontend.
`Backend.Klipper.Endstop` encodes its setup and restart-disable commands using
complete schemas from the acquired dictionary.

The disable encoding follows a concrete firmware branch: in
[`command_endstop_home`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/endstop.c#L76),
`sample_count=0` removes the timer and clears the input's trigger pointer and flags
before any trigger-object lookup. Thus zero in the remaining fields is padding
for this command form, not an invented timestamp or a claim that trigger object
zero exists. The sampling-arm encoding is described below.

The typed query result preserves `reportedHoming`, `reportedNextClock`, and
`pinHigh`. The names distinguish wire observations from stronger conclusions:

- [`endstop_oversample_event`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/endstop.c#L45)
  can trigger the coordinated stop and return without clearing `ESF_HOMING`.
  A set flag therefore does not prove that sampling is still active.
- `next_clock` is the retained `nextwake` field. It can be zero before sampling,
  or remain from a previous sampling attempt. Its low word is retained with MCU
  identity; no epoch lifting or trigger-time inference happens in the query codec.
- [`command_endstop_query_state`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/endstop.c#L102)
  snapshots flags and `nextwake` with interrupts disabled, then reads the pin
  separately. The returned fields are not an atomic physical sample. The query
  owner's causal host-time bracket encloses their acquisition, rather than
  assigning them a fabricated common device timestamp.

The existing query owner routes by response schema and object number, retains
unrelated reports, and waits for its outstanding write callback before releasing
the result. No new event loop or retry mechanism was introduced. Tests exercise
both pin levels, both flag values, raw clock extrema, malformed fields, wrong
objects, and response-before-callback ordering. Compiler probes reject cross-sensor
and cross-MCU coercions. The subprocess startup now configures an endstop alongside
the UART and motor, then reads the fixture's independently supplied high input
over the same live I/O connection used for motion publication.

The runtime activation owner and commanded-counter reconciliation are described
below. Kinematic reconciliation, retract/reprobe policy, and reference
establishment remain unfinished.
In particular, no endstop query updates `Machine.Knowledge`.
The input/configuration/query APIs are provisional candidates for Carter's review.

## Trigger groups: effects and observations

A coordinated stop is a firmware effect with a retained reason. The host prepares
the group, registers each motor's stop callback, establishes a timeout, then arms
the endstop against that group. `Backend.Klipper.Trigger` provides these wire
commands and a report decoder; `Configuration.Image.trigger` allocates the group
in the existing object namespace. Group identity and MCU identity survive in the
report type. They do not identify a particular activation: the wire protocol has
no cycle identifier, and reusing an object therefore requires lifecycle ownership.

The pinned implementation makes the ordering consequential:

- [`command_trsync_start`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/trsync.c#L118)
  removes previous timers and callback registrations, clears the old reason, and
  enables triggering. Starting a group after attaching motors would lose those
  attachments. A zero report period requests silence; it does not disable the
  group. Starting alone establishes no expiry timer.
- [`trsync_add_signal`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/trsync.c#L88)
  rejects an already registered motor callback. This is ownership across groups,
  not just a duplicate check within one list of motors.
- [`trsync_do_trigger`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/trsync.c#L28)
  is first-wins within a cycle: the first trigger retains its reason and invokes
  each registered callback once. Subsequent triggers preserve that reason.
  [`stepper_stop`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/stepper.c#L350)
  cancels the motor timer, discards queued moves, retains its commanded counter,
  and requires a clock reset before resumption. That counter is not an encoder.

Reports must remain distinct from request completion. The same `trsync_state`
schema carries both unsolicited task reports and the response to an explicit
trigger command. [`trsync_task`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/trsync.c#L174)
reads a clock when reporting; it does not save the trigger instant. The explicit
[`command_trsync_trigger`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/trsync.c#L158)
response sets clock to zero. Zero cannot discriminate these origins, since a task
report's low clock word can also wrap to zero. Accordingly the decoder preserves
the raw clock, flag and reason, and is not added to the ordinary `Query` GADT.
All reason bytes survive decoding; the four named reasons are Klipper host
conventions rather than an exhaustive firmware enumeration.

`Endstop.sampling` describes raw timer periods in device ticks, sample count and
the electrical level to match. It prevents a zero count from accidentally selecting
the disable command and prevents zero-period sampling loops. With one sample,
the oversampling period is unused and may be zero. These are representation
checks, not timing admission: the host still owes nominal-to-device conversion,
timer-horizon checks, feasible sampling cadence and an appropriate watchdog.

The connected witness configures a group alongside its motor and switch, preloads
compiled motion, arms the future sampling/expiry timers, then waits for a scheduled
host cancellation through the library activation owner. The peer checks that
sampling was disabled before firing and the registered motor queue was discarded. This scenario finishes
before the first scheduled report: the peer admits its timer fields but does not
execute periodic reports, sampled pin transitions or expiry timers. Mechanical
stopping is not simulated or claimed as tested.

## Owning a trigger activation

`Runtime.Klipper.Trigger.Protocol` owns the lifecycle without owning a connection.
Its implementation computation is a newtyped state monad. The exclusive
`Runtime.Klipper.Trigger` adapter composes it with the existing publication owner;
exactly one adapter stage holds the connection. `Run.trigger` supplies the existing
transport interpreter. A shared machine service can embed that same lifecycle
without maintaining a different trigger algorithm.

The protocol has a useful sequence of effects:

1. Start the group and wait for its processed frontier. Reports received during
   this stage belong to an unestablished activation and are discarded. Under
   the ordered-stream contract, this frontier separates earlier reports from
   the new cycle; the group number alone does not make that distinction.
2. Register all motor callbacks and wait for processing. Neither sampling nor
   the expiry timer has been armed yet. A stop report here violates the expected
   activation protocol and cannot authorize successful cleanup.
3. Set the initial timeout, then arm the endstop. A stop may occur during this
   publication. The owner records it, drains the issued commands, then cleans up.
4. While monitoring, active reports can advance the timeout. An inactive report
   or an explicit cancellation request starts cleanup.
5. Disable endstop sampling and explicitly fire the group. Release requires an
   inactive report, the processed frontier for both commands, and settlement of
   the outstanding local write. A processed command without a report does not
   invent a stop reason. Contradictory reasons fail the operation.

Cancellation before arming still completes motor registration before firing;
simply abandoning the setup queue would leave preloaded motion uncancelled.
Cancellation during arming withdraws commands that have not been issued, retains
that outbox in the operation state, and drains issued commands and callbacks
before cleanup. This matters at the arming boundary: a cancellation must not
schedule an unsent sampling timer merely because its batch was constructed.
`Publish.withdraw` transfers only unissued work; it cannot revoke a firmware
command or remove its replay obligation. An issued renewal also drains before cleanup.
The source supports draining already-issued motion too:
[`command_queue_step`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/stepper.c#L259)
discards incoming moves while `SF_NEED_RESET` is set by the stop callback.
An explicit clock reset permits subsequent motion. This owner does not issue
such a reset: resumption needs a newly admitted trajectory and clock anchor.

For one MCU, renewal is a small calculation. Let `r` be an active report's low
clock word, `L` the lease in device ticks, and `d` the latest desired expiry.
The candidate is `c = r + L (mod 2^32)`. It advances the desired expiry only when
`0 < (c - d mod 2^32) < 2^31`. This is the firmware's signed half-range ordering,
not an epoch reconstruction. The schedule requires a positive report period
strictly shorter than `L`, with `L < 2^31`. Stale and repeated reports therefore
do not renew the lease from their host delivery time. Reports arriving while a
renewal is being processed coalesce into the latest desired expiry. Transport
delay can still cause the MCU to expire; the retained communication-timeout reason
is a valid operation outcome, distinct from a switch hit. The multi-MCU mutual
liveness policy in upstream `trdispatch.c` is not implemented by this calculation.

The caller must supply configured, exclusively owned objects, an initially
disabled input, and an admitted first sampling/report time. Timer widths and
period ordering do not establish that setup will finish before motion begins.
The owner validates object disjointness but cannot discover registrations made
by another producer. Its deadline is exclusive: failure retains the operation
and connection state without claiming cleanup or returning a reusable connection.

Transition tests exercise cancellation before setup, old reports at the start
fence, renewal across timer wrap, stale/unrelated reports, early timeout during
renewal, malformed or contradictory reports, missing cleanup reports, deadline
equality and firmware shutdown beside a valid stop report. Type probes reject
cross-group, cross-sensor, cross-device and cross-connection coercions. These
tests supply protocol events; they are not a physical timing or mechanical model.

Initial timer admission and a separate setup deadline are now implemented below.
The remaining host composition must integrate finite or streamed search motion,
request completion when the search
ends without a hit, query stopped positions, reconcile them with kinematics, and
establish a reference. The lifecycle and its APIs remain provisional candidates.
The exclusive adapter remains available for finite operations. Shared machine
services embed the protocol core instead, as described next. A complete machine
service with heater-control arbitration is still unfinished.

## Separating protocol progress from connection ownership

An activation's state and a connection's obligations have different lifetimes.
The activation can wait for a switch for seconds while the connection carries
clock queries, heater commands or other admitted work. Keeping the connection
inside that activation would prevent the required composition. Conversely,
copying or rebuilding a connection for each operation would split its sequence,
replay and callback history. The separation keeps one connection and several
independently owned protocol states.

The trigger core now emits firmware command batches. These are data for the wire
boundary, not a language of Haskell implementation effects. `prepare` returns the
initial batch and its waiting state together; subsequent `offer` calls transfer
each available batch at most once. Each batch has an opaque ticket carrying the
trigger-group and MCU type tags. A repeated receipt, or a receipt for an earlier
batch while a newer one is waiting, fails without advancing the lifecycle.
The tags prevent cross-type coercions; they do not manufacture fresh activation
identity. Tickets belong to one prepared state lineage, and the driver must not
mix independently prepared activations of the same types.

The driver owns the batch after it is offered. To call `processed ticket`, it
must establish that all issued commands in that batch finished firmware dispatch.
An arming suffix may instead have been withdrawn before issue, in which case the
driver retains it and waits for the issued prefix. This is an evidence obligation
on the driver, not a fact established by possession of the ticket. In the exclusive
adapter, `Publish.Processed` supplies that evidence after local callbacks settle.
A shared driver associates the batch with its own `Link.NotificationReady`
receipts; unrelated receipts or global queue emptiness are insufficient.

Incoming report routing is independent of batch completion. The connection first
validates monotone host time and consumes the entire wire input. Each relevant
operation then observes the reports intended for it. In particular, a trigger
report received while another service is querying the clock still advances the
trigger protocol. Its cleanup batch can become ready while the query finishes;
the connection owner arbitrates when that batch is published. Scheduling that
traffic must respect the watchdog and other services' deadlines. The protocol
core does not prescribe fairness, priority or physical transmission bounds.

The composition witness uses one established connection and its real framing,
receipt and callback machinery. It processes trigger setup, runs a clock query
while the trigger has no outgoing work, delivers a switch-hit report and the
clock response in one read, and then publishes cleanup. Both operations retain
their respective observations. It also checks duplicate/stale batch receipts.
The same core continues to pass the exclusive adapter's cancellation, withdrawal,
watchdog, deadline and shutdown cases. This verifies the separation needed by a
shared service; it does not claim an implemented thermal scheduler or a physical
machine model. The batch interface and the embedding remain provisional.

## Admitting the initial trigger timers

A valid period is not a valid absolute timer placement. Starting a group schedules
its report timer immediately; setting the timeout schedules another absolute timer;
arming the endstop schedules its first sample. These are separate command handlers
in the pinned firmware:
[`trsync_start` and `trsync_set_timeout`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/trsync.c#L118),
and [`endstop_home`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/endstop.c#L76).
The host must retain an unwrapped clock coordinate until it has checked placement.
Reducing to a low word first erases the distinction between a nearby future time
and a time one counter revolution away.

`Host.Klipper.Trigger.admit` uses the existing varying-rate clock tracker. Let
`n` be the earliest host dispatch time and `d` the exclusive setup deadline.
The tracker supplies a lower reachable device-clock coordinate `l(n)` and an
upper coordinate `u(d)`. Let `s` be the common first report/sample tick and `L`
the watchdog lease. The initial expiry is `e = s + L`. Admission requires:

```
n < d
s > u(d)
e - floor(l(n)) < 2^31
```

Positive clock rates make the endpoints sufficient: every dispatch in `[n,d)`
occurs before `s`, and the furthest initial timer, `e`, is within the signed
timer horizon even from the earliest possible counter value. The schedule
constructor already establishes `0 < report period < L < 2^31`. The encoder
then reduces `s` and `e` to their low words. This is conditional on the supplied
rate band and continuing MCU epoch; nominal `CLOCK_FREQ` is not that evidence.

The floor in the last inequality matters. Firmware compares integer clock words
using [signed subtraction](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/generic/timer_irq.c#L27).
If `l(n) = 0.5` and `e = 2^31`, subtracting the fractional coordinate would accept
the placement even though the actual counter can still be zero. The new regression
reproduced this error in the existing finite-motion preload admission, which now
also uses the floor counter. This is a counter-representation boundary, not a
claim of sub-tick physical measurement accuracy.

`Host.Klipper.Trigger.begin` admits the schedule and passes the setup deadline to
the protocol. The deadline remains a wakeup while starting, attaching or arming;
missing it latches `SetupExpired`. In the exclusive adapter, arming must have both
firmware processing receipts and settled local writes before the deadline.
Monitoring, renewal and cleanup use the separate activation deadline. Cancellation
can bypass unsent arming and proceed to cleanup; expiry never certifies cleanup.

Tests cover strict deadline equality, the initial expiry crossing the timer
horizon while the first report remains inside it, fractional counter bounds, and
translations across low-word wraps. Transition tests cover late arming callbacks
and monitoring beyond the setup deadline. The pipe scenario now uses a fresh
clock observation to admit the trigger before cancelling preloaded motion.
That scenario still cancels before sampling; it does not simulate a timed switch
hit. Neither this admission nor the deadline monitor proves a transmission-latency
bound. Sampling-period validity, subsequent renewal admission, motion ordering,
and recovery after a partial setup remain separate obligations. APIs remain
provisional.

## Requesting a stop when a search interval has elapsed

A finite search needs a normal stop request when its time interval ends, in
addition to a deadline for a failed operation. `Trigger.cancelAt` adds that
request to the existing protocol state and wakeup calculation. The I/O runner
needs no second loop: an idle activation wakes, requests cancellation, disables
sampling and fires the trigger through the usual processed-command path. The
activation deadline remains exclusive and takes precedence over a request due
at that same instant. A request does not manufacture a successful result.

The earliest scheduled request is retained, with the first request winning ties.
An immediate cancellation supersedes an unfired timer. An observed stop removes
the pending request from the wakeup calculation. If an endstop hit races a host
request, the final firmware report retains the actual first reason; requesting
`PAST_END_TIME` does not turn an `ENDSTOP_HIT` into an exhausted search.

`ClockTracking.pastTick` supplies one way to choose a request time. If the tracker
has anchor time `a`, lower reachable coordinate `l`, and minimum rate `r`, then
the first host time at which its floor counter is certainly beyond integer tick
`k` is:

```
tau = a + max(0, (k + 1 - l) / r)
```

For every `t >= a`, `tau <= t` exactly when the tracker's lower reachable floor
counter at `t` exceeds `k`. The clock tests check this forward/inverse law across
fractional bounds, rate bands and counter wraps. A caller can compose
`cancelAt (ClockTracking.pastTick tracked searchEnd) pastEndTime`. This uses the
continuing epoch and supplied rate band. It predicts clock passage; it is not
evidence that all motor steps executed or that a physical position was reached.

This candidate differs from the pinned host's
[`_handle_trsync_state`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/mcu.py#L233),
which requests `PAST_END_TIME` after lifting an active report's clock past its
search end. Our clock-bound request avoids requiring another report solely to
wake the host, but depends on the explicit rate/epoch assumptions already used
for admission. No equivalence of request timing is claimed.

The cancellation pipe witness waits idle until a scheduled host cancellation,
completes cleanup and queries the stopped command counter before motion starts.
The finite-search witness described below additionally executes a short motion
before the end-derived request. Additional timer-driven variants below exercise
contact and renewal during motion. The request API and cutoff policy remain provisional.

## Retaining a finite program's end through lowering

The last pulse does not delimit the whole program. A trailing dwell advances the
timeline without emitting pulses, and a stationary actuator can share the full
duration of other moving axes. Compensation also adds support before and after
nominal motion. The lowering stage still knows the print-to-device clock map;
discarding that map without retaining the end coordinate forces later runtime
code to reconstruct information it no longer has.

`Host.Output` now retains `endTick`, an inclusive unwrapped device-clock bound.
It is the maximum of the reset anchor, the ceiling of the final cursor's mapped
time, and every encoded run's final tick. Taking the ceiling covers a fractional
timeline endpoint. The current compression policy allows early movement only;
the command bound records the actual emitted representation without asserting a
new late-compression behavior. This bound is computed once during lowering.

`Preload.channel` retains that bound when it binds and erases a channel's
coordinate type. `Preload.assemble` takes the maximum across its nonempty input,
including channels without pulses. Linear and rotary channels therefore share
the same device-time calculation without mixing their spatial units. Publication
order does not change the batch's end. The runtime can now compute
`ClockTracking.pastTick tracker (Preload.endTick batch)` from the actual compiled
batch rather than a separately supplied duration.

The integration witnesses cover different linear/rotary durations, a wholly
stationary fractional-tick dwell, trailing dwell after the last pulse, unwrapped
ends beyond counter rollover, and shared compensation support on stationary axes.
They also check that encoded pulses lie within the retained bound. Compile-fail
probes reject external record updates that forge either output or batch ends.

The bound describes the compiled timeline and command stream. It does not prove
that hardware executed them. Source barriers remain explicit events and finite
preloading still rejects them; this change does not turn an unresolved wait into
a finite physical completion time. Search publication, trigger ownership and
stopped-counter reconciliation remain separate obligations. The representation
and accessor remain provisional.

## Composing a finite monitored move

`Host.Klipper.Search.run` is an ordinary library computation using the existing
transport monad and protocol runners. Its input is a compiled finite batch, a
trigger plan, clock evidence and two deadlines. The shared setup deadline bounds
both publication and trigger setup. The finish deadline includes cleanup and all
counter queries. There is no second event loop or language of host effects.

Three cross-stage conditions supplement each component's own admission checks:

- The batch's object list and trigger's motor list agree as sorted lists.
  This rejects missing, additional and duplicate attachments. Stationary channels
  belong to the list because publishing them still resets their motor clocks.
- The first sample is no later than the earliest motion anchor. Both publication
  and trigger admission place that anchor/sample after the setup deadline.
- The clock-derived request time beyond the batch end precedes the finish
  deadline. This leaves a positive budget; it does not prove a latency bound.

Independent timing and identity errors accumulate. Before publication, the
operation also checks that trigger setup and every position query can be built
against the identified dictionary and current connection. Those pure checks
cannot ensure that later I/O succeeds. In particular, after publication has
started, returning an error cannot undo queued firmware commands. An activation
failure after publication retains the connection with that queued motion; it
does not claim an attached stop mechanism or successful cleanup.

After activation, the existing trigger runner requests `PAST_END_TIME` at
`pastTick tracker (endTick batch)`. Firmware's reported first reason remains the
result, including contact or communication failure. Only settled trigger cleanup
permits position queries. Each readback keeps its own request/receipt interval;
the observations are sequential, not simultaneous encoder measurements. The
opaque device-indexed counter collection is queried using a typed motor object
identifier. Values remain signed firmware counters, with no implicit coordinate
reference or epoch unwrapping. A later query failure retains earlier counter
observations, the stop report and the actual failing query owner.

The subprocess witness compiles `G1 X1 F60`, transmits the resulting commands
with lost-ACK replay, reconstructs 80 pulses from the received bytes, stops after
the retained end and reads counter 80. A second run injects firmware shutdown
during that readback and checks retention of the stop report and failed owner.
Those two cases withhold periodic reports and use a lease longer than the motion;
its independent clock checks that successful readback precedes initial expiry.
These are no-contact protocol execution witnesses, not evidence of mechanical
accuracy. Timer-driven and multi-motor variants follow below. The API and
finite-preloading policy remain provisional pending Carter's review.

## Stopping time and observation time in connected execution

The pipe fixture now has a small independent timer model in
`test/integration/TriggerTimers.hs`. It accepts the fixed fixture's wire fields;
it does not call the host trigger protocol to decide when to stop. The subprocess
polls for input with a bounded wait, advancing virtual firmware timers even when
the host sends nothing. Pulse cancellation uses the timer event's coordinate;
the later report task samples its own current clock. OS polling latency therefore
delays observation without silently moving the modeled stopping point.

The distinction follows the pinned firmware's
[`trsync_do_trigger`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/trsync.c#L28)
and [`trsync_task`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/trsync.c#L174):
the first invokes stop callbacks and wakes a task; the second reports a clock
read when that task runs. Multiple timer wakeups can coalesce into one report.
Its timestamp is not a replacement for the contact or stop instant.

Endstop sampling also has two timescales. A first matching sample at `c` starts
confirmation samples spaced by `s`; with `n` successful samples, the callback
fires at `c + (n-1)s`. A failed confirmation returns to `c + r`, the next regular
sampling deadline, where `r` is the rest period. This is the behavior of
[`endstop_event` and `endstop_oversample_event`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/endstop.c#L28).
The fixture tests bounce, complete confirmation, expiry replacement, preservation
of the first reason, and counter-epoch translation. Partitioning the same virtual
time interval into different observations preserves the stop event, although it
can change report coalescing. Fixtures keep confirmation spans below the rest
period and do not claim MCU interrupt-latency or tied-timer ordering equivalence.

The connected scenarios exercise the existing `Search.run` without a separate
host-side control path:

- A scripted switch changes after the fortieth received pulse. Repeated sampling
  stops the queue at counter 40; cleanup and readback finish before the motion end.
- A no-contact move crosses several initial lease lengths. The peer requires
  actual timeout-update commands and returns counter 80 after normal completion.
- Losing active reports prevents renewal. Firmware expiry stops the queue during
  motion, and the host returns the retained `COMMS_TIMEOUT` report and counter.
- Losing unsolicited inactive reports hides an earlier contact until the host's
  end-derived stop request. The final firmware reply still reports `ENDSTOP_HIT`,
  and readback remains 40. Host request time cannot overwrite the earlier event.
- A two-motor variant compiles `G1 X1 Y0.5 F60` once and lowers both channels on
  the same clock mapping. The trigger attaches the motors in the reverse of
  publication/readback order. One trigger event stops both independently
  decoded streams at raw counters 40 and -20 (the second binding reverses its
  direction). Their commanded indices reconcile to 40 and 20. The second sample's request follows the
  first sample's receipt; their observation intervals remain distinct.
- Injecting firmware shutdown on the second motor's query retains the first
  sample, the `ENDSTOP_HIT` report and the actual failed query owner. Lookup of
  the second counter returns `Nothing`. A missing observation is not zero, and
  a later failure cannot retroactively erase an earlier completed observation.

The peer stores step streams by configured firmware object number, validates
each incoming command's target, and discards each attached motor's future queue
at the same event coordinate. The compiler-side fixture retains distinct typed
bindings until each channel is lowered and bound. No list-position association
or repeated single-motor peer substitutes for group stopping.

The switch is a deterministic fixture input derived from commanded pulses, not a
model of mechanical compliance, missed steps, electrical noise or physical
position accuracy. These tests establish the composition's protocol behavior;
kinematic reconciliation, repeated homing/probing and physical calibration need
their own semantics and evidence.

## From a counter observation to a commanded step index

`Host.Klipper.Position` retains a proposed correspondence between a pre-move
counter observation and the starting index of one compiled channel. Its caller
asserts that the motor was idle at that index, the supplied program is the one
published, no other producer moved it, and the firmware epoch continues. These
are execution obligations; a counter sample alone cannot establish them or a
physical reference.

Let `n0` be the compiled starting index, `c0` its observed firmware counter, and
`sigma` be +1 for a normal binding or -1 for a reversed binding. For a later
counter `c`, the corresponding commanded index is

```text
n = n0 + sigma * (c - c0).
```

Subtracting integer counts precedes direction correction. Counter origin and
host grid origin need not agree. The pinned host likewise corrects direction
before updating its commanded-position offset in
[`_query_mcu_position`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/stepper.py#L212).
Our operation returns a typed index with the original readback interval; it does
not silently reset a cursor, extrapolate a contact time or assign machine coordinates.

The consistency check must include every possible stopping prefix. For each
encoded run, take its signed pulse count `dj`, and let `pj` be the cumulative
sum, including the initial zero. Each run walks consecutive integer indices in
one direction. Consequently all its intermediate values lie between its two
endpoints, and the entire trace lies in

```text
[n0 + minimum pj, n0 + maximum pj].
```

The final cursor supplies `nEnd`, so `n0 = nEnd - sum dj`; no extra independently
maintained starting index is needed. A strict fold over runs computes these
bounds without expanding pulses. A returning move can have `sum dj = 0` and a
nonzero excursion. Conversely, several prefixes may have the same index: this
check cannot reconstruct which prefix executed or when it stopped.

There is also a firmware representation condition, separate from machine travel
limits. The pinned [`stepper.c`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/stepper.c#L319)
uses a bias `B = 2^30` and the stored value's high bit to encode direction. In the
strict interior `-B < c < B`, the two representations `+(B+c)` and `-(B+c)` have
the intended opposite high bits, and position decoding recovers `c`. The operation
requires the predicted raw-counter range over all prefixes to remain in that
interior. It does not invent a modulo-counter unwrapping rule at the boundary.
These large constants describe a wire/firmware representation check, not credible
machine travel or an argument about physical precision.

Tests cover counter-offset translation, reversed wiring, shifted grid indices,
returning motion, out-of-trace readings, overlapping observation brackets and
representation-domain rejection. Compile-fail probes preserve actuator/device
identity. The connected two-axis test now obtains baselines before publication
and applies this operation to the actual stopped readbacks, including the retained
first sample after second-query shutdown. Missing readbacks remain explicit errors.
The mapping and its API remain provisional; turning a commanded index into a
calibrated tool pose is a further operation with different evidence requirements.

The connected single-motor contact test also consumes this result. On the same
configured connection, it refreshes the clock observation and compiles a reverse
move from the reconciled index using `Host.fromIR` and `Host.channel`. In the
fixture's zero-origin Cartesian grid at 80 steps/mm, index 40 corresponds to the
commanded coordinate 0.5 mm. The requested 0.25 mm retraction therefore emits
20 reverse steps and finishes at index/counter 20. The starting coordinate is
fixture bookkeeping; the test does not establish a physical reference.

The peer retains the stopped count while accepting the next `reset_step_clock`.
This matches the pinned
[`command_reset_step_clock`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/stepper.c#L307):
it sets the timer anchor and clears `SF_NEED_RESET`, leaving the position counter
alone. Each new fixture batch must start with that reset. Its decoded pulse trace
starts afresh, with the retained counter as its origin. The second publication
again loses its first queue acknowledgment, exercising replay across the reused
connection. Every monitored operation settles cleanup and readback. This test first
failed at the peer's unsupported post-stop reset and then passed with counter
preservation; resetting the count to zero would produce -20 instead of 20 and
fail reconciliation.

### A watchdog does not imply an endstop condition

An endstop may remain pressed while a motor starts retracting. Arming the same
contact condition for that move would immediately stop it. The first fixture
missed this: its switch changed on the fortieth pulse of each batch, so resetting
the batch inadvertently erased contact. Replacing that law with a threshold on
the retained counter exposed the immediate stop in the connected test. The host
needed a real distinction, not a special case that made the fixture pass.

The provisional trigger plan therefore contains one sum:

```haskell
data Detection sensor device
    = NoEndstop
    | OnEndstop (Input sensor device) (Sampling device)
```

Both alternatives start the trigger group, attach its motors, install and renew
the watchdog, and settle an explicit stop. Only `OnEndstop` resolves the endstop
schemas, arms sampling, and disables that sampling before cleanup. `NoEndstop`
does not touch an unrelated input. Pairing the input with its sampling settings
also avoids states with one but not the other. The schedule accessor is now
`startTick`: reporting starts there even when there is no input to sample.
Existing deadline, receipt, cancellation, and retained-failure semantics are shared.

The connected test now executes this sequence on one configured connection:

| Operation | Detection | Commanded count | Switch query afterward |
|---|---|---|---|
| First approach at 1 mm/s | Endstop | 0 to 40; requested endpoint 80 | Pressed |
| Retract 0.25 mm at 1 mm/s | Watchdog only | 40 to 20 | Released |
| Approach at 0.5 mm/s | Endstop | 20 to 40; requested endpoint 60 | Pressed |

Timer sampling and direct pin queries use the same persistent counter threshold.
The third row distinguishes this model from the old per-batch ordinal: the
second contact follows 20 new pulses, not 40. Counter queries, host-index
reconciliation, and compilation of the next leg all use the actual previous
result. No physical-reference assignment is implied. A production homing policy
still needs explicit treatment of missing release/contact, permitted travel,
kinematic reconstruction, calibration, and uncertainty.

The cycle requires no additional runtime language: its control flow is ordinary
Haskell composition of the existing library operations. Tests check the exact
watchdog-only command sequence and successful preparation against a dictionary
with no endstop schemas; selecting `OnEndstop` against that dictionary fails.
This sum and the surrounding APIs remain subject to Carter's design approval.

## Recovering a successful endstop sampling candidate

The stopped motor counter, the first qualifying input sample, the final confirming
sample, and the report task's timestamp are different observations. A coordinate
reference must say which one it uses. `Host.Klipper.Contact` supplies the scheduled
sampling coordinates needed for that discussion; it does not assign a reference.

In the pinned
[`endstop_event`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/endstop.c#L29),
a matching candidate stores `nextwake = candidate + rest_time` before oversampling.
A failed confirmation keeps that value until a later candidate replaces it.
A successful confirmation leaves it intact, and `command_endstop_home`'s disable
branch clears the flags without clearing `nextwake`. Thus a post-cleanup query
can have `homing = 0` while still retaining the successful candidate. The pinned
[`MCU_endstop.home_wait`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/mcu.py#L392)
uses precisely this retained field after disabling sampling and checking the
trigger reason.

Let `r` be the rest interval, `s` the oversampling period, and `n` the positive
sample count, all in device ticks. Let `[L,U]` bound the scheduled samples for
this activation in one continuing MCU epoch. For a successful candidate `c`,

```text
c = nextwake - r (mod 2^32)
d = (n - 1) * s
L <= c <= U - d
confirmation = c + d
```

This reduces historical recovery to the existing bounded clock-congruence
resolver. Zero candidates means inconsistent evidence; multiple candidates mean
an ambiguous epoch. Neither licenses a nearest-counter guess. Subtraction uses
the wire's modular arithmetic; the confirmation span is calculated in `Integer`
before restricting the window, avoiding intermediate overflow.

The connected client takes `L` from activation start and `U` from the tracked upper
clock bound at endstop-query delivery. The query's lower time bound is **not** a
lower bound on the historical candidate. The result is conditional on exclusive
cycle ownership: the selected input caused this `ENDSTOP_HIT`, the query follows
the stop, and no later sampling candidate or MCU reset replaced the evidence.
An active report, host cancellation, or watchdog timeout does not establish that
condition, even if `nextwake` contains a plausible older value. The current pin
level and report clock are not used to infer history.

These are scheduled callback coordinates. Interrupt latency, electrical response,
mechanical compliance, and the calibration of the switch remain outside this
calculation. The nominal difference between first and last samples is not an
uncertainty bound on physical contact or final tool position.

Tests translate the same case across low-word rollover, vary report clocks,
retain evidence after disable and rearm, replace it after a later matching
candidate, reject stale evidence with other stop reasons, and reject ambiguous
epochs or a window too short for confirmation. Connected single/multi-motor cases
compare the recovered candidate against the independently scheduled fixture
samples, including delayed discovery through the final stop reply. Compile-fail
probes protect sensor/device identity and the recovered tick fields. The operation
and API remain provisional.

## Querying the emitted schedule at a sampling tick

Recovering a sampling tick becomes useful to homing only when we can relate it
to motion. `Host.scheduledIndexAt` gives the commanded step index at a tick in
an existing `Host.Output`. Its denotation includes a pulse exactly at that tick
and holds the initial/final index outside the scheduled pulses. This is a query
of the emitted schedule, conditional on execution when used to interpret an
observation. It is not an encoder reading or an execution receipt.

For a compressed run with initial interval `a`, interval increment `b`, and `N`
pulses, the offset of pulse `k` from the run anchor is

```text
T(k) = k*a + k*(k-1)*b/2,       0 <= k <= N.
T(k+1) - T(k) = a + k*b > 0,    0 <= k < N.
```

The second line follows from the command constructor's positive-interval
invariant, including when `b` is negative. Therefore the number of pulses through
relative tick `u` is `max ({0} union {k | 1 <= k <= N, T(k) <= u})`.
`Compression.countThrough` finds it by integer binary search. At most 16 refinements suffice for the
protocol's maximum 65535-pulse run. Ticks before the first pulse or after the
last pulse take constant work. No pulse list or floating-point root is needed.
This exactness belongs to the discrete command language, not to physical motion.

Let `sigma_j` be the direction sign of run `j`, `N_j` its pulse count and
`rank_j(t)` its count through tick `t`. The final cursor already supplies `nEnd`,
so the whole output's index is

```text
n(t) = nEnd - sum_j sigma_j * (N_j - rank_j(t)).
```

Counting future signed pulses backward from the final index avoids independently
storing another starting index. The fold visits compressed runs, not individual
pulses. Dwell and source barriers preserve the scheduled coordinates; barriers
still impose execution obligations. The query does not say that any command was
submitted, that motion continued after a stop, or how simultaneous GPIO and
endstop callbacks were ordered.

The pinned
[`stepcompress_find_past_position`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/chelper/stepcompress.c#L591)
answers a related query over retained history, using division or a quadratic
root within a run. Our query presently covers one compiled output. It does not
yet provide the persistent history, retirement, or position-reset markers of a
running controller; a successful local query is not evidence that those runtime
responsibilities are complete.

The unit oracle independently adds successive intervals and counts prefixes at
every pulse boundary and adjacent tick, with both signs of interval increment
and translated clock epochs. Integration compares the output query with decoded
commands across reversal, dwell, a source barrier, stationary channels and a
shifted grid origin. Neither oracle infers a physical coordinate from a counter.

The connected witness requests a 5 mm/s approach with 80 steps/mm, sampling every
1 ms and requiring four matching samples. That deliberately selected 3 ms
confirmation span makes the distinction observable: the recovered first sample
maps to index 40, while confirmation and the independently queried stopped counter
map to 41. The difference is 12.5 micrometres of commanded travel. It is not a
claim about Klipper's default sampling period, physical contact accuracy or
interrupt-latency bounds. Reference assignment and homing policy remain separate
unfinished operations, and these query APIs remain provisional.

## Acquiring probe evidence as a library operation

The pinned
[`HomingMove.homing_move`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/extras/homing.py#L78)
combines monitored movement, endstop completion, historical step positions,
kinematic reconstruction and coordinate assignment. Our current connected
retract/reprobe fixture exercises only a Cartesian instance. Its fixed grid and
coordinate conversion are fixture assumptions, not a general homing interface.

`Host.Klipper.Probe.run` extracts the reusable acquisition sequence. It accepts
the compiled batch, tracked clock, search deadlines, and a plan containing one
endstop input, its sampling settings, one trigger group, and the timer schedule.
Motor attachments are derived from the batch's existing object set. Thus the
probe caller cannot accidentally supply a second, inconsistent attachment list.
Multi-input and multi-MCU coordination remain separate unfinished work.

The function preflights the final endstop query, then invokes `Search.run`. Search
already owns publication, trigger monitoring, cleanup and counter readback. Only
an `ENDSTOP_HIT` proceeds to the final input query and `Contact.locate`; another
stop reason returns without contact evidence. A completed operation is therefore
not necessarily a successful probe. The caller must interpret the stop reason.
The original finish deadline covers all these stages, rather than restarting a
budget after motion.

Acquisition and interpretation can fail after motion has finished. The result
retains the established stop report and counters when the final query fails,
together with that query's actual owner. If a reply arrives but its historical
timestamp cannot be interpreted, it retains the raw sample, the interpretation
error, and the settled connection. Earlier search failures retain Search's own
outcome, including partial counter observations. No branch fabricates rollback
or a contact coordinate from the current pin level.

Successful evidence pairs the original endstop sample with its recovered contact
coordinates, behind an opaque sensor/device-indexed type. The composition uses
ordinary Haskell in the existing newtyped transport monad. It adds neither a
runtime DSL nor another protocol runner. Its ownership contract requires this
input to be the source of the group's hit, with no intervening sampling cycle or
MCU reset; it does not establish those physical/session facts from a wire reply.

The connected client now consumes this library result before retraction. Fault
cases shut down the MCU during the final input query or shift its reported
`next_clock` ten seconds outside the activation window. They check preservation
of the stopped counter and owner/raw evidence respectively. Deadline rejection
checks the unchanged input connection before publication, and compile-fail probes
prevent sensor/device coercion and replacement of the paired readback. The API
remains provisional; successful acquisition still leaves homing policy, reference
assignment and kinematic reconciliation to be designed and implemented.

## Continuing from the caller's step grid

Counter reconciliation yields an index; compiling another motion needs a
coordinate. `Steps.gridPosition` exposes the existing map `x(n) = origin + n*pitch`
used by the step generator. It preserves both the actuator identity and the
coordinate dimension. The operation returns a commanded cell center, not the
continuous trajectory's position within that cell or a physical measurement.
An angular grid likewise denotes an unwrapped joint coordinate.

The connected continuation previously duplicated this map as `n/80`, assuming
zero origin. It now receives the caller's grid and uses the same grid to lower
the subsequent motion. Conversion to the current planner's `Double` coordinates
uses the existing checked `approximate` operation. It does not change the grid,
the counter/index correspondence, or reference knowledge.

A second connected case uses a 0.01 mm pitch and 0.2 mm origin. Its initial index
is -20 although the initial firmware counter is zero. The scripted input still
triggers at raw count 40; the fixture's expected values are:

| Stage | Raw counter | Grid index | Commanded cell center |
|---|---:|---:|---:|
| Before approach | 0 | -20 | 0 mm |
| First stop | 40 | 20 | 0.4 mm |
| After 0.25 mm retraction | 15 | -5 | 0.15 mm |
| Second stop | 40 | 20 | 0.4 mm |

The retraction assertion expects 25 reverse steps independently of compilation.
The same persistent switch must release and trigger again. Reusing `n/80` would
start the next path at 0.25 mm while index 20's cell is centered on 0.4 mm, so it
cannot satisfy the step compiler's initial-cell contract. The case checks removal
of that fixed-grid assumption; the original zero-origin, 80 steps/mm case remains
valid. An exact rational grid does not establish physical calibration. Kinematic reconstruction still
has to map the resulting joint coordinates through the selected machine model.

## Reconstructing a coupled commanded pose after stopping

A motor coordinate is not generally a tool coordinate. The connected CoreXY
case composes the existing operations in order: counter reconciliation corrects
the binding's direction, each grid maps its index to an actuator coordinate, and
`Machine.fromActuators` applies the configured inverse kinematics. For CoreXY,
with all four coordinates expressed in millimetres,

```text
A = X + Y,        B = X - Y,
X = (A + B)/2,    Y = (A - B)/2.
```

The synthetic case has 80 steps/mm on both motors, zero grid origins, and reversed
B wiring. It approaches `X1 Y0.5`, with the persistent input triggering at A's
raw counter 40. A shared stop yields raw counters `(40,-13)`. Reconciliation gives
logical indices `(40,13)`, hence `(A,B) = (0.5,0.1625)` mm and
`(X,Y) = (0.33125,0.16875)` mm. The readbacks occur sequentially; the fixture's
stopped motors remain unchanged between them. Z and extrusion retain their
explicitly supplied zero coordinates.

The next motion requests a 0.25 mm tool-X retraction while holding tool Y.
It is compiled from that reconstructed start through the same CoreXY model, with
both motors monitored by a watchdog-only trigger group. The expected final
logical indices are `(20,-7)`, while reversed B wiring produces raw counters
`(20,7)`. Mapping back yields `(0.08125,0.16875)` mm: X has decreased by 0.25 mm
and Y is unchanged. The persistent input must also report release. This checks
the sign conversion across zero and the coupled next-move compilation, beyond
an isolated forward/inverse matrix identity.

The reconstructed pose describes commanded grid centers. Quantization can put
that point off the original continuous path; the reconstruction does not recover
sub-step trajectory phase or establish a measured tool pose. Calibration,
reference knowledge, and physical tracking remain separate. `Simulation.coreXY`
shares the synthetic settings with `Simulation.cartesian`; the connected fixture
now passes the selected profile explicitly into planning and clock lowering.
No production homing policy is selected by this example.

The first connected attempt failed admission: zero-error compression of the
approach required 78 move records, exceeding the fixture's 64-slot pool. The
diagonal tool path produces nonintegral nominal motor intervals at the selected
clock, so exact reproduction of quantized request ticks can fragment runs.
The test retains that rejection and explicitly selects a one-tick early-error
allowance for this approach, reducing demand to 57 records. It decodes the emitted command recurrence and checks
every pulse's direction and `0 <= requestedTick - emittedTick <= 1`; the finite
pool remains unchanged. One tick is nominally 83.3 ns at 12 MHz. This allowance
is relative to the already quantized request, so root enclosure and initial tick
rounding remain separate contributors. Neither timing arithmetic nor a successful
finite preload establishes physical accuracy. Programs that exceed the pool under
their chosen timing contract still need continuous refill; this example does not
implement it or silently relax their timing contract.

## Remaining review and work

Approve or revise the frontend/IR boundary, embedding state contract, diagnostic
API, transaction granularity, numeric types and four-axis starting representation.
Then expand the dialect and extend the integrated planning/runtime paths beyond
their current synthetic profiles and finite publication witnesses.
The whole-host inventory remains the coverage reference for that larger effort.

Licensing has not yet been selected (`license: NONE`), and no remote repository is
configured. Consequently `cabal check` reports distribution metadata issues even
though local builds and tests pass. No source has been published.
