# Completing the host: behaviour, boundaries, and candidate types

Author: Carter Schonwald

Status: proposal for interactive review, 2026-11-06. Implementation evidence was
initially inspected at `c67d7fc`; later implementation notes below identify additions.
Nothing in this document constitutes approval of an API.
The goal remains a full Haskell host compiler/runtime with Klipper compatibility
chrome and internals suitable for six-axis machine tools.

## What is missing

“Implemented” below means executable code exists, not that it is approved,
production-ready, or independently verified against hardware. A model, an
algorithm, and a running service are different deliverables.

| Area | Existing executable substance | Missing host behaviour | Evidence of completion to seek |
|---|---|---|---|
| G-code frontend | Linear XYZE moves, coordinate/extrusion modes, origins, overrides, saved state, offsets, dwell and completion barriers; whole-file preparation of typed heater/fan/homing/motor requests and source-aligned modal analysis | Execution routing for all prepared service requests, probing/calibration, tool selection, runtime tuning, optional arcs; command registration | Supported commands run through their real host services; unsupported commands remain explicit diagnostics; dialect comparisons cover observable state and ordering |
| Macros | Prepared frontend blocks and persistent modal/save state | Klipper template evaluation, parameters, status access, variables, command overrides and delayed execution | Examples distinguish template-expansion time from command-execution time, nested calls, failure and status visibility |
| Configuration | Parsing, includes/globs, override/autosave reading, selected motion/extrusion/shaper/stepper/heater elaborators; typed PWM object declarations in the firmware image | Full running service construction, sensor and fan configuration, connection wiring, remaining pin/board resolution and sections; saved calibration writes | A concrete machine configuration constructs the running services, with located diagnostics and deliberate handling of unsupported sections |
| UI/API chrome | Library results/diagnostics; stock Mainsail connected to a Haskell development HTTP/WebSocket service, nominal motion status, console commands, stop/restart and subscriptions | Complete Moonraker service surface or actual Moonraker attachment; file/job management, writable UI preferences, production lifecycle/device integration | Existing clients submit work, observe progress/faults and reconnect to the actual device-backed host; subscriptions have specified ordering and lifetime |
| Persistent planning | Finite compiler, lookahead selector, feasibility reconciliation, paths, shaping, pressure advance, typed steps and compression | Incremental compiler ownership, committed boundary conditions, transformed history across input batches, bounded backpressure and runtime parameter changes | Chunking input alone does not change motion; earlier output cannot be revised; sustained jobs use bounded retained work under an explicit admission policy |
| Continuous device execution | Connection/replay/clock owners, outbox, finite publication and resource-accounting candidates; reactive publication admits commands from pure application handlers while retaining one writer | Sustained planner refill and production service arbitration; execution completion, idle/restart and cancellation policy for a job | A job larger than MCU capacity runs continuously on one connection; barriers and failures preserve the distinction between accepted, dispatched and executed work |
| Homing/probing | Bounded monitored moves, trigger stops, counter readback, contact evidence and tested retract/continuation compositions | Full approach/retract/re-approach procedures, reference assignment/invalidation, G-code binding, mesh and gantry-calibration workflows | A procedure produces a reference tied to its observations and machine geometry, and subsequent admitted motion uses it; failed/partial procedures retain what actually happened |
| Thermal and auxiliary services | Configured sampled heater state composes PID/relay control, smoothing, authorization and output refresh; resolved heater selections and wait predicates; PWM and periodic ADC codecs/object declarations; beta thermistor conversion; encoded sensor report through heater regulation to PWM tested together; periodic acquisition and shared publication over the handle transport; conditional PWM admission | Sensor configuration/presets, other sensor curves, production thermal/motion IO ownership and fault shutdown, heater verification, script-worker temperature waits/cancellation, transport timing and allocation release evidence for sustained PWM, live extrusion permission, fans | Temperature commands affect a running service; waits and faults have defined outcomes; motion admission reads current permission rather than a synthetic constant |
| General machine planning | Linear/rotary joint-path admission and lowering; executable pose/head/derivative experiments | Common task-space program, frame/tool handling, kinematic branch selection, coordinated timing under joint constraints, spindle/tool/cycle semantics | A six-axis machine-tool program compiles through machine geometry into coordinated joint commands, including a case with a stationary tip and moving joints |
| Multi-MCU and host lifecycle | Device-indexed clocks/connections and local shutdown/configuration handling | Cross-device timeline and stop coordination, subsystem arbitration, job/session restart/recovery and connection loss policy | Mixed-device execution and a one-device failure produce specified whole-job outcomes without inventing completion or reference knowledge |

Source anchors:

- [Frontend command cases](../src/frontend/Fleetholm/GCode/Decode.hs),
  [frontend transaction/state semantics](../src/frontend/Fleetholm/GCode/Interpret.hs).
- [Current XYZE IR](../src/core/Fleetholm/IR.hs),
  [finite compiler](../src/motion/Fleetholm/Motion/Compile.hs),
  [lookahead selection](../src/motion/Fleetholm/Motion/Window.hs),
  [feasibility reconciliation](../src/motion/Fleetholm/Motion/Envelope.hs).
- [Finite transformed schedule](../src/motion/Fleetholm/Motion/Schedule.hs),
  [consumer history](../src/runtime/Fleetholm/Runtime/History.hs),
  [host lowering](../src/host/Fleetholm/Host.hs).
- [Publication owner](../src/runtime/Fleetholm/Runtime/Klipper/Publish.hs),
  [I/O runners](../src/runtime/Fleetholm/Runtime/Klipper/Run.hs),
  [probing composition](../src/host/Fleetholm/Host/Klipper/Probe.hs).
- [Thermal laws](../src/runtime/Fleetholm/Runtime/Thermal/Control.hs),
  [thermal output policy](../src/runtime/Fleetholm/Runtime/Thermal/Output.hs),
  [sampled heater service](../src/runtime/Fleetholm/Runtime/Thermal/Heater.hs),
  [heater selection and waits](../src/host/Fleetholm/Host/Klipper/Heaters.hs),
  [heater configuration](../src/host/Fleetholm/Host/Configuration/Heater.hs),
  [PWM command encoding](../src/backend/Fleetholm/Backend/Klipper/PWM.hs),
  [periodic ADC protocol](../src/backend/Fleetholm/Backend/Klipper/ADC.hs),
  [periodic acquisition owner](../src/runtime/Fleetholm/Runtime/Klipper/ADC.hs),
  [subprocess acquisition checks](../test/integration/Acquisition.hs),
  [shared motion/thermal publication check](../test/integration/ReactivePublication.hs),
  [beta thermistor conversion](../src/runtime/Fleetholm/Runtime/Thermal/Thermistor.hs),
  [encoded sensor-to-heater integration](../test/integration/ADC.hs),
  [firmware object construction](../src/backend/Fleetholm/Backend/Klipper/Configuration/Image.hs),
  [joint-path admission](../src/motion/Fleetholm/Motion/JointPath.hs),
  [generalized-motion experiments](motion-and-kinematics.md).

The emulator work supplies an implementation-level firmware peer for these
checks. It does not implement missing host semantics. Handwritten models remain
useful for exhaustive small cases; firmware execution checks a different boundary.

The provisional ADC codec follows the full schemas in the pinned
[firmware acquisition implementation](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/adccmds.c)
and the legacy schema retained by its host. Reports retain raw integer sums and
the next-period device clock. Epoch resolution is supplied by the caller;
reconstructed sample starts are nominal, because batched firmware reports have
no per-sample timestamps or loss counter. Object construction leaves acquisition
disabled, and attachment disables the previous acquisition. The provisional
acquisition owner starts a configured schedule on an exclusively owned connection,
delivers reports without retaining their history, and preserves other connection
notices. Its precondition is a disabled input with previous reports drained;
the protocol cannot prove a new acquisition generation from a receipt ACK.

An orderly stop sends disable followed by an uptime query in the same command
payload. Completion requires that query's response and settlement of the write;
a receipt alone is insufficient. The subprocess checks exercise periodic reports,
malformed input, timeout, resumed cleanup and a fresh query after release. A failed
or expired runner retains state and does not claim to have disabled sampling.
The owner is an exclusive acquisition scope. The separate reactive-publication
candidate below composes services without handing the connection between owners.
The peer is a protocol fixture, not executed MCU firmware or a plant.

`Run.reactive` carries application state alongside one `Publish.Session`. Its
ordinary Haskell handlers process time and connection notices in `Publish.Control`
and may enqueue already-admitted commands. Application completion and publication
quiescence are separate: an idle outbox can keep receiving reports, and an application
that has finished still drains its admitted commands. Application failure retains
both state and unissued work; the runner does not issue that work after the failure.
Admission, bounded retention, routing and interpretation of observations belong
to the application; the transport remains the single owner of writes and replay.

The shared subprocess check configures an ADC, a heater PWM output and a stepper.
ADC sums initialize and update the sampled heater; its output is enqueued while a
motion record remains allocated. Both consume the same two-slot reservation pool,
and retirement requires processing evidence plus observed device-clock passage
under this peer's explicit assumption that due events have already been serviced.
The peer independently checks allocation capacity and the eventual on/off updates.
This is a connected library composition with a synthetic clock correspondence;
production clock/deadline admission, arbitrary configured heater sets, fault shutdown,
continuous planner feeding and UI command integration remain unfinished. The
handler API is provisional; this test does not select it as the final host architecture.

[PWM admission](../src/host/Fleetholm/Host/Klipper/PWM.hs) now supplies a separate
provisional boundary for ordered output updates, quantized-value watchdog gaps,
shared move-slot reservations, and conditional publication windows. It uses the
constant-rate affine clock envelope and supplied end-to-end latency bounds; it
does not establish those assumptions from a connection. An admitted update
retains its window and allocation ticket through the publisher. The buffered
handle transport rejects that timing obligation rather than discarding it.
Independent admission failures accumulate without returning advanced state.

Its allocation waits for explicit release evidence. In the pinned firmware,
`pwm_event` and `digital_load_event` free their move records inside the timer
handler; merely reaching the scheduled counter value is not that observation.
The [admission checks](../test/integration/PWMAdmission.hs) cover this distinction,
clock wrap, active-low defaults, watchdog equality and late publication. Production
transport timing and PWM release evidence remain missing, so this boundary does
not yet replace the synthetic peer's release assumption or enable sustained
hardware output on its own.

The thermistor model uses a resistance at a reference temperature, beta in kelvin,
and explicit pullup/inline resistances. It rejects rail or nonphysical conversions
instead of copying upstream's ADC clamping. This policy is provisional. The
integration fixture checks conversion and scheduled output, not physical sensor
accuracy, heater fault response, or a live feedback loop. Three-point calibration,
sensor presets and other temperature interfaces remain unimplemented.

## First connected result

Analyze the full G-code program on the host, then execute through bounded device
publication. Carter explicitly distinguished these on 2026-11-06: analyzing all
the source does not mean sending all the work. My earlier source-feeder-first
proposal conflated the scope of analysis with the scope of execution commitment;
it is not the organizing design for file jobs.

There are already separate pieces to compose. `GCode.prepareBlock` validates a
whole parsed block without an interpreter session. `GCode.run` can interpret that
block against a supplied session, purely; `Host.gcode` interprets and plans a
complete input against the initial session and configured machine, also without
device effects. The desktop worker currently interprets console commands one at
a time. It does not yet connect whole-program analysis to job execution.

Whole-program analysis must state its inputs and dependencies. Known modal
state can resolve relative moves and named saves before execution; those are
not inherently runtime unknowns. Machine observations, status-dependent macro
expansion and interactive changes need their own semantics. Do not respond to
those dependencies by abandoning analysis of the rest of the program, or by
claiming an analyzed trajectory remains valid after its assumptions change.
The representation of conditional results and their dependencies is still open
for Carter's review; no residual host-language API is selected here.

Connect those analysis results to planning/transformation, finite MCU refill,
completion barriers and retained state after failure. Reading chunks from disk
or transmitting chunks to a device must not introduce motion stops. Keep the
larger map above active; this result is a dependency of the full host, not a
redefinition of it.

The useful public operation is accepting a command into a running host. Its
implementation crosses several different commitment boundaries:

1. **Admission:** frontend meaning and machine admission agree. A rejected move
   must not advance the modal position while leaving the planner behind.
2. **Planning:** a released motion prefix has fixed boundary conditions. Future
   input can change only the unresolved suffix.
3. **Publication:** device commands have been issued. A later host error cannot
   roll them back.
4. **Execution:** the relevant device obligations have finished, or a stop has
   changed the outcome. A protocol acknowledgement alone does not establish this.

These are facts about different work. Do not turn them into one monotonically
increasing enum for the whole controller: a host can be accepting one command,
planning another and observing a third simultaneously.

## Candidate 1: persistent planning with explicit release

The existing `Compile` is already a named newtype. Keep its programming model;
make its retained session available instead of adding another runtime language.
The following signatures now have a provisional executable implementation; the
API choice remains open for Carter's review:

```haskell
data Session                       -- constructor hidden

begin :: Settings -> IR.Position -> Session

resume :: Session -> Compile a
       -> Compilation (a, [Located Event], Session)

emit    :: Located (IR.Node Void) -> Compile () -- existing shape
release :: Window.FlushMode -> Compile ()
```

`resume` returns only newly released events and the new session. Its tentative
computation either returns all three results or diagnostics; the caller retains
the input session on failure. It does not retain every historical output event.
`emit` admits input without interpreting the end of an input buffer as a stop.
Explicit dwell/barrier semantics can still drain motion. `Lazy` releases a stable
prefix; `Drain` closes the unresolved path at rest. Closing the source job is a
separate host operation: an at-rest planner can accept later work.

The private session needs settings, admitted endpoint, unresolved moves, print
time and the actual released boundary. It must retain the joining context needed
by the next move. Merely exporting the old private `State` was insufficient:
at `c67d7fc`, `flush` always used zero entry/exit anchors and emptied the queue.
The finite `run` adapter continues to drain on return.

The candidate carries the resolved squared exit speed into the next release's
fixed entry anchor. Existing mixed-program tests now compare every split across
separate sessions; a ten-move straight path exercises lazy releases with input
batches of one through five moves, nonzero joining speed, final draining and
failure retention. These checks do not establish behaviour for every mixed
geometry or floating-point reconciliation boundary. Joint frontend admission now
has the candidate below; online transformation and device execution remain unfinished.

### Why release is explicit

Two alternatives are worth comparing:

| Candidate | Input operation | Benefit | Cost |
|---|---|---|---|
| A: explicit release | `emit` admits; `release` chooses output | Input packetization is separate from scheduling; easy to replay the same release decisions | The host must supply a real release policy |
| B: automatic pumping | `offer` admits and releases according to a configured policy | Smaller ordinary client API | Policy must be driven by semantic quantities, not arbitrary buffer boundaries; its decisions must remain inspectable |

Proposed direction: A as the library kernel, with B as an ordinary host client of
it. This is one mechanism plus a policy, not two incompatible planner engines.
Carter has not selected it.

For the same initial session and the same explicit release points, splitting or
joining accepted input batches should preserve the event stream and final
session. Changing planning-release points may change the available lookahead;
that is a different experiment. This observation about an online planner does
not justify restricting whole-program analysis. In particular, partitioning an
already planned trajectory for transmission must preserve that trajectory.

### The boundary that needs real work

Lookahead selects squared speeds. Reconciliation currently enforces, for each
segment of length `d` and acceleration limit `a`, the two constraints

```text
u <= w + 2 a d
w <= u + 2 a d
```

where `u` and `w` are entry/exit squared speeds. Once a prefix is released, its
exit is the next suffix's fixed entry. Reconciliation must honour that actual
value; it may not silently lower already released motion. The current compiler
carries the reconciled exit in `committedSpeed` and supplies it as the next
release's fixed entry. This is implemented, correcting the earlier stale claim
that it was absent. The retained lookahead joining/peak context still needs
continuation evidence across mixed geometry; a queue split alone proves nothing.

The checkable question is whether each released prefix remains feasible and
unchanged for every admissible continuation under the chosen policy. If exact
reconciliation changes a proposed joining value, carry the resolved value into
the suffix, or retain more work before committing. An infeasible continuation
must produce an explicit result; changing the past is unavailable.

### Shaping and pressure have their own retention boundary

Do not reuse motion-queue emptiness as permission to discard trajectory history.
A consumer with future support `f` can only produce through `publishedUntil - f`
unless a defined source-boundary rule supplies exterior data. Past support also
retains input behind the output cursor. The existing `History` module already
represents these requirements; connect consumers to it rather than rebuilding
the concept inside each transform.

Today `Schedule.compile` handles finite batches with rest extension and drains
at barriers. Online composition must specify which source boundaries establish
rest, which merely wait for prior work, and how transform tails affect completion.
Input chunks supply no such semantic boundary. Runtime transform changes need
an explicit effective boundary and treatment of overlapping support.

## Candidate 2: admission shared by frontend and planner

The frontend and planner remain separate libraries. Their candidate host
composition now commits their new states together for each accepted command:

```haskell
-- Fleetholm.Host.Admission (qualified as Admission)
data Session                      -- private frontend + planner state

command
  :: GCode.Command
  -> Session
  -> Report ([Located Compile.Event], Session)

program
  :: IR.Program GCode.Block
  -> Session
  -> Report ([Located Compile.Event], Session)
```

This sketch reuses the existing diagnostic report shape. Decode/preparation can
accumulate independent errors; state-dependent commands execute in order. On
rejection, neither new session escapes. Already published work remains untouched.
Release is a subsequent operation; successful admission is not execution.

`command` is the compatibility adapter, not the sole entry to the planner.
Native library callers submit typed IR through `program` without encoding
G-code. This candidate uses the existing `GCode.lower` contract: native moves
update the frontend's accepted position while preserving its modal settings.
Both states remain private to one admission session. Separate sessions with a
checked handover remain an alternative for review.

Integration checks cover a valid move, rejected relative move and valid relative
continuation; native motion followed by relative G-code; warning retention on
machine rejection; an atomic embedded block that tentatively drains, saves state
and then fails; ordered completion barriers; and lazy release before source EOF.
The emitted events are planning output, not device-execution evidence.

Default proposal: command-by-command admission for an interactive host. Atomic
prepared blocks remain available for callers who deliberately want them. Macro
expansion is a separate issue: Klipper's expansion-time status snapshot and later
command execution must be investigated before selecting block transactions there.

### Saved modal state for a library job owner

The provisional value interface is now executable:

```haskell
-- Fleetholm.GCode.Klipper
data SavedState                     -- constructor hidden; modal state only
data RestoreMotion = KeepPosition | ReturnToSaved (Maybe IR.FeedRate)
capture :: Session -> SavedState
restore :: Span -> RestoreMotion -> SavedState -> GCode (IR.Program Void)
```

`Host.Admission` provides corresponding operations on its joint session. The
frontend's restored state and the return move are accepted together. A saved
value from another machine context does not bypass the current machine's bounds
or reference requirements.

Why a value? Upstream [pause/resume](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/extras/pause_resume.py)
uses the public name `PAUSE_STATE`. A library owner should be able to hold its
own saved state while user code freely uses the named-save environment. Copying
the entire frontend session would introduce another error: restoring it would
also roll back named saves created during the pause. `SavedState` contains only
modal fields, and both named and value-based restoration share one implementation.

Extrusion makes restoration more than assignment. Write the saved machine E
coordinate, origin and extrusion factor as `e_saved`, `b_saved`, and `s_saved`.
The [selected dialect's restoration](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/extras/gcode_move.py)
retains the current machine coordinate `e_now` and sets
`b_new = b_saved + (e_now - e_saved)`. In the real-number semantics this gives
`(e_now - b_new) / s_saved = (e_saved - b_saved) / s_saved`: the saved logical E
coordinate returns without generating a reverse extrusion move. The Haskell
implementation continues to use checked finite modal arithmetic. A return move
changes XYZ only; its explicit speed does not replace the restored modal feed.

The frontend tests compare both entry points and check extrusion, feed, source
attribution and independence from later named saves. Independent restoration-law
checks cover 108 combinations of coordinate/extrusion modes, decimal extrusion
factors, retraction/no extrusion/forward extrusion, and return policies. They
check saved logical E, retained machine E, restored modal fields, generated
motion and observational idempotence. Their coordinate tolerance measures
floating-point arithmetic, not physical positioning accuracy. Joint-admission tests
exercise an XYZ return and rejection under a different workspace. None of this
restores physical reference knowledge, rewinds queued motion, stores a file
cursor, or supplies the accounting history/reconciliation requested below. The
job owner's feeding, pause and completion transitions remain to be implemented.

## Candidate 3: the consumed host language

Thermal, reference and tool operations need meanings in the host program. They
must not be represented as an AST of Haskell continuations. Two possible source
representations are:

```haskell
-- A: explicit domain sum; motion and reference axes are parameters.
data Operation motion axis
  = Traverse motion
  | WaitForMotion
  | Dwell Duration
  | Thermal ThermalCommand
  | Reference (ReferenceCommand axis)

-- B: retain the existing embedding construction.
-- Existing printer specialization:
type PrinterProgram = IR.Program HostOperation
-- Embedded HostOperation carries domain requests; it is not a Free DSL.
```

These are competing sketches. `ThermalCommand` and `ReferenceCommand` require
their own concrete designs before implementation. Their eventual values should
express such things as a typed temperature target or axes to reference, not raw
firmware commands. Klipper spellings and defaults are elaboration at the edge.

A makes the common operation vocabulary visible and permits a new motion
representation without pretending XYZE is universal. B offers a smaller
extension to the existing library, but its current `Move` constructor remains
printer-specific. An extensible payload alone does not generalize those built-in
constructors. Neither variant yet resolves tool/work frames or six-axis motion.

The implementation continues to use named Haskell monads (`GCode`, `Compile`,
connection `Control`, `Transport`). We do not need a new universal monad merely
to put these source-language operations in a sum type.

## Execution ownership and observable completion

Keep one authority for each connection's sequence, writes, replay and byte
credit. A persistent device owner must service publication and eligible queries
without handing the same connection state to independent actors. Existing
exclusive-operation runners are useful finite compositions; repeatedly waiting
for each to finish is not by itself continuous arbitration.

For a completion barrier, capture the relevant per-device command/time
obligations after transformations and lowering. Discharge each against its own
clock/execution evidence. The completed result must distinguish normal completion
from stop, shutdown or loss of correspondence. Do not expose a generic `Done`
based solely on an empty outbox, acknowledgement, or freed move records.

The first implementation can keep these obligations private. We should not mint
another public ticket abstraction until a caller needs identity or waiting on
individual submissions. Reservation tickets currently name capacity obligations;
they are not execution-completion handles.

Cancellation must distinguish unpublished source/plans from commands already
submitted. After a device stop, retain counters and failures and establish the
next planning origin using the selected machine/reference policy. Restoring the
old pure session is not a physical rollback.

## Durable state: reconciliation as of a revision, at an effective time

Carter requested versioned SQLite tables and reconciliation-based state with
"as of / at" queries, including recovery from undoing an undo. His definition is
the accounting notion: **at time A we believed that time B had state Y**.
`asOf` selects the recorded belief history available at A; `at` selects the
subject time B that the belief concerns. This does not assert that Y was the
physical truth at B. A correction recorded at C can change the present view of B
while leaving the as-of-A view unchanged. SQLite is a storage candidate; the
application must define reconciliation and historical-query semantics.

```haskell
newtype Revision = Revision Int64
newtype ChangeId = ChangeId Int64

data View recorded subject = View { asOf :: recorded, at :: subject }
data Change a = Assert a | Retract ChangeId
```

The constructor names are sketches, not approved APIs. Each stored change also
has its recorded revision/time, provenance, and an interval of subject times to
which it applies. An as-of timestamp must resolve to a definite committed
history; revision order provides an unambiguous cut, including timestamp ties.
The stored revision is an implementation coordinate, not a replacement for
Carter's accounting meaning. The subject-time coordinate must belong to the
domain being queried. It is not silently interchangeable with host-monotonic,
print or MCU time.

State is reconciled from visible contributions. At a fixed view, consider only
changes recorded by `asOf` whose subject-time intervals contain `at`. A proposed
retraction refers to an earlier change, and may itself be retracted. A candidate
activation rule is:

```text
active(e) = eligible(e) and
            no active retraction targets e
```

Requiring targets to precede their retractors makes this finite and acyclic; it
can be evaluated from newest to oldest. This is a proposal for selective undo,
not a claim that bitemporal SQL automatically provides it.

For changes whose effective intervals all contain the queried time:

| Recorded revision | Added contribution | Reconciled effect |
|---|---|---|
| r1 | A: assert a calibration | A contributes |
| r2 | B: retract A | A does not contribute |
| r3 | C: retract B | A contributes again |

All three remain available for historical queries. Querying as of r2 continues
to show the retraction after r3 exists. If another active retraction D also
targets A, retracting B alone does not restore A. Undo is therefore not a global
boolean toggle and does not overwrite an old snapshot.

Reconciliation still needs domain rules for conflicting assertions. Restoring
one contribution need not restore the entire old state: other independent
changes remain in effect. Preserve conflicts and their provenance instead of
silently treating the newest value as universally authoritative. Related changes
across tables must become visible atomically at one revision.

Candidate storage responsibilities: immutable recorded changes, references and
effective intervals; transactionally maintained materialized views/indexes;
schema migration history distinct from content revisions. A cached current view
must be rebuildable from the retained history. No schema or database dependency
has been selected yet, and the scope (controller state, design inventory, or
both) still needs Carter's clarification.

Recorded retractions change the model's interpretation. They do not erase raw
observations or physically reverse executed motion. Recovery of a live controller
still requires device/epoch reconciliation before reusing execution state.

Background: [SQLite transactions](https://www.sqlite.org/lang_transaction.html),
[SQLite changesets](https://www.sqlite.org/sessionintro.html), and
[XTDB's valid/system-time account](https://docs.xtdb.com/tutorials/immutability-walkthrough/part-4.html).
These describe storage/time mechanisms; the selective-retraction rule above is
our candidate semantics, not a mechanism attributed to those systems.

## Concrete implementation sequence for review

1. Exercise persistent nominal planning: session retention, explicit release,
   nonzero boundary continuity, warning/error retention and no lost/duplicated
   events. Include a failing case for resetting each input chunk to rest.
2. Compose frontend/planner admission. A valid command, rejected move, then valid
   relative move must continue from the accepted state in both components.
3. Connect online transformed history and per-motor lowering cursors. Check
   support crossing input boundaries and preservation of original step grids.
4. Connect continuous publication/refill with clock observations and source
   backpressure. Test programs exceeding MCU capacity, query traffic, replay,
   stalls and source EOF; then run the same host against actual firmware.
5. Close completion/stop semantics and expose the persistent library operation
   through a thin executable. No completion claim until the connected path works.
6. Add the next domain service through that path: homing/reference or thermal
   targets/waits. Choose with Carter; keep macros, API chrome and generalized
   machine planning visible as separate unfinished work.

The first review decisions are the explicit-release kernel, command-level joint
admission, and the host-language representation. The remaining signatures are
discussion material. The persistent compiler has the limited candidate
implementation described above; no design is finalized.
