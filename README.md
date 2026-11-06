# Functional Print Controller Fleetholm

Author: Carter Schonwald

A Haskell rearchitecture of Klipper's host compiler and runtime. MCU firmware is
outside this project's scope. Interfaces remain under design review.

## Desktop Mainsail integration

`fleetholm-desktop` serves an unmodified Mainsail distribution and a selected
Moonraker-compatible API on loopback. It runs the Haskell interpreter/planner and
samples its actual timed trajectories as a **nominal simulation**. No MCU, heater,
or physical printer is attached. The synthetic CoreXY profile is not a Voron
configuration, and its assumed reference state is not a homing result.

Extract the official [Mainsail v2.19.0 release](https://github.com/mainsail-crew/mainsail/releases/tag/v2.19.0)
outside this repository, then run:

```powershell
cabal run fleetholm-desktop -- --mainsail ..\upstream\mainsail-v2.19.0
```

Open `http://127.0.0.1:7125/console` in Firefox or another desktop browser.
`--port PORT` selects a different port. Direct navigation and refresh work on
Mainsail's history routes; missing assets remain HTTP 404.

For example, submit `G1 X20 Y10 F600`, `M400`, and `M114`. The first command is
admitted and planned; `M400` waits for nominal execution; `M114` reports the
frontend's admitted coordinate. `motion_report.live_position` follows the timed
trajectory, while `gcode_move.position` and `toolhead.position` retain commanded
position semantics. `M112` stops the simulation; `RESTART` resets it to the declared
initial state. Stop/restart invalidate earlier queued scripts. Reconnecting a
browser preserves the running controller.

The executable is a thin client of the `chrome` sublibrary. The transport-free
clocked controller lives in `Host.Simulation.Controller`; JSON-RPC envelopes,
status projection and human-facing diagnostics stay in the compatibility layer.
Script commands commit individually. A later rejected move preserves prior
accepted work; the development service drains at each interactive script end.
This policy deliberately does not claim production streaming/lookahead behaviour.

The adapter implements the connection/status/subscription and console subset of
the [Moonraker printer API](https://moonraker.readthedocs.io/en/latest/external_api/printer/).
It is not Moonraker itself or a complete replacement for its services. UI
preferences are read-only development defaults. File printing, pause/resume,
macros, homing, thermal/fan services, runtime limit updates, durable history and
the production device owner remain unfinished. Mainsail's missing-configuration
notice reflects those omissions. Unsupported commands fail explicitly.

`cabal test desktop --offline --test-show-details=direct` checks clocked motion,
idle-time rebasing, stop, admission rollback, HTTP history routing, JSON-RPC
identity, real WebSocket command handling, field-selective subscriptions,
reconnection and emergency stop while a completion barrier is pending.

## Build and test

```powershell
cabal build all --offline
cabal test all --offline --test-show-details=failures
cabal run fleetholm --offline -- klipper examples/modal.gcode
cabal run fleetholm --offline -- compile-demo examples/mixed-timeline.gcode
cabal run fleetholm --offline -- compile-demo --compensated examples/compensated.gcode
cabal run fleetholm --offline -- compile-demo --compensated --config examples/demo-machine.cfg examples/compensated.gcode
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
All channels compile successfully before any command listing is printed.
Warnings retain their source evidence.

`--compensated` composes a synthetic two-pulse X shaper with pressure advance and
triangular smoothing. Spatial and extrusion curves undergo their separate limit
checks, share a nominal time origin, and retain source attribution through step
compression. The profile's filament limits are 20 mm/s and 200 mm/s²; the faster
`mixed-timeline.gcode` example exceeds the latter after compensation and is rejected.

`--config CONFIG` reads the selected Cartesian/CoreXY motion settings, cornering
policy, extrusion policy and individual motor pitches from a configuration file,
including its includes and autosave layer. The example `demo-machine.cfg` uses
different X, Y and Z pitches to make that distinction visible. These example
values are not a calibrated machine or a complete Klipper configuration.
The command still assumes all axes are homed at zero, permits extrusion, and
uses the synthetic 1 MHz clock and command IDs. Its output header identifies
those assumptions. Configuration errors and failed compilation produce diagnostics
without a partial command listing.

With both `--config` and `--compensated`, pressure settings and spatial shaping
come from the file. `Host.Configuration.Shaper.shapers` translates the plain
`zv`, `zvd`, `mzv`, `ei`, `2hump_ei` and `3hump_ei` presets into kernels for X/Y/Z.
Axis-specific types override `shaper_type`; absent settings or zero frequencies
leave the corresponding axes unshaped. Parameterized preset expressions and
runtime shaper changes remain unsupported.
The machine's spatial limits still apply. This path supplies no additional
speed/acceleration bounds on the transformed extrusion law: extrusion-only
admission limits are not repurposed as those bounds. Without `--compensated`, the
command emits nominal motion even if the configuration enables compensation.
Only the implemented configuration fields are consumed; this is not whole-file
Klipper validation or device execution.

This finite experiment interprets each barrier as an independent rest-extended
batch and waits through both transformed tails. That is a provisional scheduling
choice, **not established Klipper M400 timing compatibility**. In the pinned
[toolhead implementation](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/toolhead.py#L422),
`wait_moves` flushes lookahead and waits against nominal print time. Scan support,
flush progress and restart timing belong to
[motion queuing](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/extras/motion_queuing.py#L122).
The online scheduler and driver timing constraints remain unfinished.

The integration suite also connects compiled multi-channel motion to the runtime
link owner. A finite preload fixture interleaves 32 commands from four channels,
uses two-frame link credit, loses a queued-motion frame and then a replay ACK,
and checks the simulated peer's accepted commands and reconstructed pulses.
It declares an initially idle device, 64 available move slots, an exact 1 MHz
clock and a 250 kbit/s UART model. This exercises compilation, framing and replay
together; it performs no device I/O and does not implement online queue refill.

`Backend.Klipper.Dictionary` reads an uncompressed firmware JSON dictionary or
the complete zlib-compressed identify result. It resolves stepper command IDs by
their full schemas and exposes numeric `CLOCK_FREQ` as a typed nominal tick rate.
An integration fixture uses different command IDs and a 12 MHz rate to encode
and reconstruct compiled motion. `Runtime.Identify` collects matching-offset
responses using the bootstrap codecs, then hands the complete stream to that
reader. `Runtime.Identify.Exchange` adds acknowledgement-relative response
deadlines and a bounded fresh-request retry schedule, separately from link
retransmission. Integration tests connect both layers with request loss and up
to five lost responses whose requests were acknowledged.
`Runtime.Klipper.Connection` owns that composition and retains the same link
ledger when moving to dictionary-encoded application traffic. Its newtyped
control computation consumes whole input batches, gates application sends on
identification, and preserves outstanding driver callbacks on connection
failure. Identification also resolves the complete `shutdown` and `is_shutdown`
response schemas. Subsequent reports latch connection failure, prevent new sends
and successful operation results, and remain visible as typed notices. The first
failure cause is retained; outstanding callbacks and incoming acknowledgements
can still settle. The diagnostic timer word is not an unwrapped clock observation.
Tests cover reply/shutdown ordering within one read and a subprocess peer shutting
down during a query. Recovery and reset remain separate, unimplemented contracts.
A caller-supplied startup deadline bounds identification even when the
peer never acknowledges or a driver callback stalls. Its `discover` entry point
learns an unknown peer sequence using empty command frames, then proceeds through
identification without replacing the decoder or write owner. Connected tests
exercise every initial peer sequence, lost probes/replies, stepper configuration
with a lost setup acknowledgement, and application traffic.
`Backend.Klipper.Configuration` resolves the configuration control schemas and
retains configured/shutdown state, the stored
host identity token, and move capacity. `Backend.Klipper.StepperConfiguration`
resolves firmware pin enumerations and encodes stepper setup with explicit
nominal pulse rounding. Pin identities retain 32 bits, including Linux GPIO
numbers above 255. The connected test establishes a stepper object on an initially
unconfigured peer and verifies its status before addressing that object.
`Runtime.Klipper.Configure` executes supplied creation, restart and initialization
command lists on that same connection. It owns status-query retries, serialized
mutations, identity/capacity verification and an overall deadline. Tests lose
both inspection and verification responses as well as the setup acknowledgement;
matching attachment exercises restart and common initialization without creating
objects again. Requiring an unconfigured device and attaching on matching identity
remain explicit alternatives. Compilation of the complete configuration image,
board capability selection, pin ownership, identity construction and physical
reset/recovery policy are still unfinished.
`Backend.Klipper.Configuration.Image` now compiles stepper declarations into
allocation, setup, finalization and restart commands, returning typed actuator
bindings for later command generation. Its applicative builder accumulates field
errors and pulse-rounding warnings, checks pin conflicts through firmware aliases,
honors firmware pin reservations, and publishes no partial image on failure.
`Host.Configuration.Stepper` elaborates Klipper pin qualifiers, inversion and
nominal pulse seconds into those declarations. The startup test now begins with
that configuration text and uses the compiled binding for application traffic.
The image compiler currently supports steppers and TMC UART buses through shared
object allocation, pin ownership and diagnostic accumulation. Single-wire UART
owns one pin; two-wire UART owns separate RX/TX pins. Its Klipper signal selector
combines declared driver capability, pin polarity and firmware metadata, and
retains the required driver mode in each binding. Both-edge selection and nominal
pulse rounding are separate choices; legacy zero-tick mode sentinels are explicit
and diagnosed. `Runtime.Driver.TMC2209` now supplies a newtyped register operation
over an embedding UART exchange service: update DEDGE, check IFCNT, then verify
CHOPCONF readback. The Klipper UART adapter supplies bit-packed command payloads
and validates response framing. Tests connect a compiled signal to this operation
through a register peer, using a bus binding allocated by the image compiler.
Startup tests execute both object configurations on the same connection.
`Runtime.Klipper.UART` owns one exchange on that established connection, separating
host-frame acceptance, UART completion and the physical-write callback. Tests
run the full register operation through this owner and a peer that interprets
the emitted bytes. Identification, status and UART owners require one complete
response per frame while preserving adjacent frames across fragmented reads.
Link replay retains the original command; fresh UART retries,
failed-exchange recovery and shared-bus arbitration remain work, along with full
driver initialization, board aliases and other firmware object families.
`Runtime.Transport.Handle` now performs bounded asynchronous reads and writes on
owned handles. `Runtime.Klipper.Run` drives identification, configuration,
single UART/clock exchanges and finite publication through that transport,
returning the protocol state on success or failure. Its explicit I/O deadline also bounds waiting for an
outstanding write callback after a protocol answer arrives. A subprocess-pipe
test runs discovery, dictionary acquisition, compiled UART/stepper configuration,
the five-exchange driver register program, clock queries and compiled G-code
motion on one connection. Its peer interprets emitted bytes; unrelated response
frames reach the caller's notice
handler. This exercises actual OS I/O, not device electronics or mechanics.
`Runtime.Klipper.Publish` transfers a finite FIFO into that connection's replay
ledger, waits for credit, and retains the unissued suffix on failure. Its explicit
completion choice is `Accepted` or `Processed`: the latter also waits for the
firmware dispatch-notification frontier. Both require settled write callbacks;
neither means scheduled motion has finished.
The pipe peer reconstructs 128 steps from four 0.2 mm out-and-back moves,
including a lost acknowledgement and frame-sequence wrap. The host selects a
future origin from acquired clock bounds; the peer's independently known timer
checks that the batch arrives before it. The fixture now uses
`Host.Klipper.Preload`: a library adapter that binds heterogeneous actuator outputs,
accumulates duplicate-object/barrier/resource faults, checks a conservative shared
move-slot budget, and runs dispatch to a deadline before the earliest start.
It checks the first scheduled timer against firmware's signed 32-bit horizon.
The caller supplies idle configured steppers, current exclusive resource capacity,
and clock evidence. Continuous refill and source-barrier execution remain work.
The buffered link variant reports submission
separately from timed transmission and rejects delivery-window guarantees.
Scope shutdown requires a backend operation that unblocks pending I/O; generic
thread cancellation alone failed on the tested Windows handles. Serial-port
opening/settings, physical timing contracts and the live machine-service loop
remain unfinished; the CLI still uses its synthetic device. These APIs remain
provisional. The Windows subprocess fixture currently requires GHC's default
`mio` manager; its `winio` shutdown case remains unresolved.

`Backend.Klipper.Query` distinguishes full uptime, wrapped timer counters,
per-stepper position and endstop observations in their result types.
`Configuration.Image.endstop` allocates typed inputs through the shared pin/object
checks and emits sampling-disable commands for restart. The endstop result retains
raw pin level, the firmware's `homing` flag and its wrapped `next_clock` field.
Those last two fields can remain set/stale after a trigger; no query establishes
a coordinate reference. `Backend.Klipper.Trigger` now encodes trigger-group
creation, start, motor-stop attachment, timeout and explicit firing, and decodes
typed reports. Endstop sampling can target a group. `Runtime.Klipper.Trigger`
owns one activation through start, attachment, sampling, watchdog renewal and
cleanup; `Run.trigger` uses the shared I/O runner. Its `Trigger.Protocol` core
owns no connection: a machine service can route reports and processed batch
receipts while interleaving other traffic. A composition test runs a clock query
during trigger monitoring and routes both responses from the same input read.
The pipe fixture cancels
preloaded motion through this library operation. Report clocks do not identify
the trigger instant, and unsolicited reports are not ordinary query replies.
`Host.Klipper.Trigger` admits the initial timers against tracked clock bounds;
the runtime enforces a separate setup deadline. Scheduled cancellation shares
the existing runner and cleanup path; `ClockTracking.pastTick` can derive a
conservative request time beyond a search tick. Compiled batches retain an end
bound that includes dwell and stationary channels. `Host.Klipper.Search` now
composes finite publication, trigger monitoring, settled cleanup and per-motor
counter readback on one connection. It checks matching motor sets and monitoring
placement before sending, and retains the current owner and earlier observations
on failure. Pipe witnesses cover no contact, timer-driven contact at counter 40,
renewal through a complete 80-pulse move, firmware expiry when active reports are
lost, an earlier contact recovered only through the final stop reply, and shutdown
during readback. The fixture advances firmware timers independently of host
traffic; it models commanded pulses and a scripted switch. A two-motor case stops
at raw counters 40 and -20 with the second direction reversed; failure on the
second query preserves the first sample and stop report while leaving the second
counter absent. `Host.Klipper.Position` reconciles those observations to commanded
indices 40 and 20 using a pre-move counter/index correspondence, binding direction,
and bounds over all compiled prefixes. It preserves observation intervals and
rejects missing, out-of-order or out-of-trace readings. Kinematic reconciliation,
retract/reprobe policy and physical reference establishment remain unfinished host
work. A connected Cartesian test feeds the reconciled index into retraction and
a slower second approach through the same library operations and connection.
It observes the pressed switch at count 40, retracts to 20, queries release, then
reprobes to 40. `Trigger.Detection` separates `NoEndstop` from `OnEndstop input sampling`;
both retain watchdog protection and motor stop cleanup. The scripted switch uses
the persistent counter, so a reset or a new batch cannot manufacture release.
This establishes command/protocol continuity, not homing accuracy.
Continuation now uses `Steps.gridPosition` with the caller's grid instead of a
fixed steps/mm conversion. A second connected case uses 100 steps/mm, origin
0.2 mm and initial index -20: raw counter 40 maps to index 20 and commanded
coordinate 0.4 mm. Retraction reaches counter 15/index -5 at 0.15 mm, and reprobe
returns to counter 40/index 20. The grid is supplied, not calibrated by this test.
A CoreXY case reconstructs tool coordinates from both stopped motor grids and
then compiles a tool-X retraction on the same connection. Reversed B wiring is
handled before the inverse map: raw counters (40,-13) become logical indices
(40,13), then tool coordinates (0.33125,0.16875) mm. Retraction by 0.25 mm in X
ends at raw counters (20,7), logical indices (20,-7), and (0.08125,0.16875) mm.
These are commanded grid-center coordinates under the supplied machine model.
The CoreXY approach uses an explicit one-tick early-compression allowance relative
to quantized requests; zero error requires more records than its 64-slot pool.
Every decoded pulse is checked against that allowance. This finite case does not
implement continuous queue refill.
`Host.Klipper.Contact` interprets a successful endstop cycle's retained
`next_clock` using its sampling parameters and explicit clock bounds. It separates
the first qualifying sample's scheduled tick from the confirming sample's tick,
rejects ambiguous epochs, and does not substitute the report-delivery clock.
Connected tests recover this evidence after cleanup, including delayed discovery
of the stop. These coordinates do not measure mechanical contact or interrupt latency.
`Host.scheduledIndexAt` queries the emitted command schedule at either recovered
tick without expanding its pulses. A connected 5 mm/s approach with a deliberately
chosen 3 ms confirmation span places the first sample at index 40 and confirmation
and stopped readback at 41: 12.5 micrometres of commanded travel at 80 steps/mm.
This distinguishes contact sampling from stopped position; it does not establish
physical positioning accuracy or identify execution from the schedule alone.
`Host.Klipper.Probe.run` composes finite monitored motion, stopped-counter readback,
and contact-evidence acquisition in the library. Its plan supplies one input and
trigger group; motor attachments come from the compiled batch. The original finish
deadline also covers endstop readback. Non-contact stop reasons remain explicit,
and a failed query or inconsistent timestamp retains the earlier motion evidence
and the actual protocol owner or settled connection. The connected tests use this
operation, including shutdown during the final query and rejected contact history.
Machine-specific retract/reprobe policy and coordinate-reference assignment remain
caller work; the operation introduces no runtime instruction language.
`Runtime.Klipper.Query` owns
one such exchange; `Runtime.Klipper.Run.query` executes it through I/O. Samples retain the host time
before the first submission and the time the response was delivered. Link replay
does not move that lower bound forward. Their interpretation requires a fresh,
exclusively owned query on an ordered connection within one MCU epoch. The pipe
test checks these brackets against its synthetic timer running 25 ppm above
the advertised 12 MHz nominal frequency.
This is sample acquisition, not a selected clock estimator: regression, drift
policy, periodic querying and multi-MCU synchronization remain unfinished.
Stepper positions retain both actuator and MCU identity around the signed wire
counter. They are commanded pulse counts, not encoder measurements or evidence
that a queue is empty. The pipe test reads position before and after queuing
future motion; both readings are zero while the latter has motion pending.

`Runtime.ClockTracking` is a second clock-model candidate: forward reachable
ticks with a rate that may vary inside an explicit band. It consumes serial,
non-overlapping observations, resolves wrapped words only when their epoch is
unique, and reports conflicts without resetting itself. It shares observation
types with the constant-rate model. The pipe test now feeds acquired samples
through this path. [The derivation and model comparison](docs/clock-tracking.md)
include the checked update rule and its limits; no estimator default is selected.

`Runtime.Reservation` is a provisional device-resource ledger, separate from
transport byte credit. Reservations survive delayed delivery and retire only
after processing confirmation and release evidence: either a justified device-time
bound or an explicit observation that the original allocation is already free. Its
[contract and checked traces](docs/resource-reservations.md) distinguish this
accounting from the firmware-specific release bounds still needed for live refill.
`Runtime.Klipper.Reservation` connects the receipt ledger's dispatch-completion
notices to those reservations, including multiple allocations in one frame.
Data acceptance alone cannot release slots.

`Motion.StepProgress` computes the earliest command-stream prefix consistent
with ordered step-index observations, including reversals and repeated indices.
It works directly on compressed runs. In Klipper, proof that a run's first pulse
occurred also proves its move record was freed when loaded; that backend argument
is distinct from the generic progress analysis. The [derivation and limits](docs/resource-reservations.md#progress-without-a-release-deadline)
explain the correspondence required. This analysis is exercised against the
pipe peer's readbacks. `Host.Klipper.MoveReservations` associates each original
run with its allocation ticket and converts newly established progress into
release evidence. Motor streams share one pool while retaining distinct index
origins; packed-frame receipt and partial-run refill tests exercise the component.
Composing it with publication/query ownership for continuous refill remains unfinished.
An in-memory streaming experiment now exercises repeated publication/query
handoffs over 40 runs and a three-record pool, alongside the existing `Delivery`
planner on the same bounded peer model without counter queries. Both reconstruct
the emitted pulse schedule. This is a test of the compositions under stated timing
assumptions; the polling variant is not vanilla Klipper's normal pacing algorithm
or a selected production strategy. See the [experiment and limits](docs/resource-reservations.md#streaming-composition-experiment).

## Code organization

One Cabal package contains a common library and internal sublibraries:

| Component | Source | Responsibility |
|---|---|---|
| Common library | `src/core` | IR, diagnostics, units, clock domains, vector and polynomial primitives |
| `frontend` | `src/frontend` | Klipper-dialect syntax and interpretation |
| `motion` | `src/motion` | Planning, kinematics, shaping, pressure compensation, steps and compression |
| `backend` | `src/backend` | Klipper dictionary resolution, command and wire codecs |
| `runtime` | `src/runtime` | History, delivery, transport ownership, retry and thermal control |
| `host` | `src/host` | Library composition, explicit simulation profile and clocked nominal controller |
| `chrome` | `src/chrome` | Selected Moonraker-compatible protocol, status projection and development service |
| `reference` | `reference` | Alternative API and numerical experiments outside the execution path |

The executable is in `app/fleetholm`. Tests live under `test/frontend`,
`test/unit`, `test/integration`, `test/numerics`, and `test/compile-fail`. Production library code
does not import test fixtures.

The configuration library retains located raw options. `Config.Klipper.parse`
accepts a single source; `parseWithIncludes` expands includes using a caller-supplied
resolver, preserving override order and detecting active recursion. A disk/glob
adapter is available as `Host.Configuration.File.load`, with strict UTF-8 input,
relative includes, filename-pattern matching and the main file's autosave layer.
`loadConfiguration` also retains the surviving saved fields separately.
File identity is separate from
the name used for lookup and diagnostics. `Host.Configuration.motion`
elaborates Cartesian/CoreXY workspace and velocity/acceleration limits. These
values feed the existing machine model and compiler settings. It also translates
square-corner velocity into a typed junction deviation and reads the minimum
cruise ratio. `linearPitch`
elaborates rotation distance, microsteps, full steps and compound gearing into
a typed linear step pitch. `extrusion` elaborates nozzle/filament geometry and
extrusion admission limits, using the selected motion limits for Klipper defaults.
`pressure` elaborates startup pressure advance and smoothing time into typed
settings, retaining the window when a zero coefficient disables compensation.
Reading these values does
not establish homing or thermal readiness. Ordinary values take precedence over
saved values; malformed autosave envelopes produce retained warnings and fall
back to ordinary parsing. DEFAULT inheritance remains unsupported. Pins,
rotary scale conversion, runtime pressure updates, heaters and connection settings still need their own
elaborators. The CLI can use these settings with its explicit offline runtime
assumptions through `compile-demo --config`.

## Design and evidence

[Host completion and candidate types](docs/host-completion.md) records missing
compatibility surfaces, missing controller semantics, and concrete proposals for
persistent planning/admission/execution. It distinguishes implemented components
from connected services and keeps the full-host and six-axis goals visible.

`Host.Admission` is a provisional persistent frontend/planner composition. It
accepts a command or an atomic mixed native-IR/G-code program, returning newly
released planning events and both updated states together. Rejection retains
diagnostics without exposing either tentative state. Explicit lazy/draining
release uses the retained compiler session; this is not yet a live job runner.

`GCode.Klipper.SavedState` is a provisional opaque modal value for library owners.
`capture` does not reserve a name in user G-code or copy the named-save map.
`restore` chooses `KeepPosition` or `ReturnToSaved (Maybe FeedRate)`; the latter
uses the saved feed when no explicit return speed is supplied. Named G-code
restoration uses the same implementation. Intervening machine-coordinate E
displacement is retained. `Host.Admission.capture/restore` expose this through
joint frontend/planner admission, so an invalid return move cannot install the
restored frontend state. This is a prerequisite for job pause/resume, not an
implemented job runner or a durable controller checkpoint.

[Reference notes](docs/reference-notes.md) describe the existing experiments and
their limits. These are working notes, not a finished architecture specification.
Passing tests is evidence about behavior, not approval of a design.

[A stationary tool tip can require moving joints](docs/motion-and-kinematics.md)
develops the generalized motion experiment: an XYZ/ABC rotary head, alternative
kinematic implementations, and dimensionally separate path/time derivatives.
Its compensated joint polynomials now run through whole-path admission and
`Host.jointChannel` to firmware commands in the integration suite. This library
entry accepts linear or rotary coordinates and caller-defined attribution;
it shares quantization, compression and instruction emission with the printer
entry points. The five-second rest-to-rest head witness and a rotary return
with an interior hold are checked by decoding and interpreting emitted commands.
The G-code compiler still uses the printer model; general machine planning and
live execution remain unfinished.

Exact arithmetic in a reference implementation does not establish physical
accuracy or a production representation requirement. Printer-scale numerical
error, physical calibration, timing and runtime performance need separate evidence.

`tools` contains upstream comparison and verification tooling. Python is used by
those tools; it is not part of the Haskell host implementation. Existing fixtures
are under `research/generated`, and local algebraic checks under `research/proofs`.
Git records the history. Build output is ignored; routine work does not require
timestamped review bundles.
