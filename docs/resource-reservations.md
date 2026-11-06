# Reserving capacity before a command arrives

Author: Carter Schonwald

`Runtime.Reservation` is a provisional runtime candidate for one finite resource
pool. It accounts for allocations that have not yet reached the device as well
as allocations that may still be live there. It does not derive firmware release
bounds, choose publication order, or infer resource use from transport byte counts.

## Two pieces of evidence

Reservations choose a release condition: `ByTime r` or `ByObservation`. Both
require processing confirmation as well as release evidence before retirement.

For `ByTime r`, suppose an allocating command finishes processing at device coordinate `p`, and
the caller can establish that its allocation is free by `max(p,r)`. Here `r` is
a supplied release bound, in full device ticks. Let `w` be a lower bound on the
device's current coordinate. The ledger retires the reservation only when:

1. Processing completion has been confirmed.
2. `r ≤ w`.

At retirement, confirmation gives `p ≤ c(now)`, and the clock evidence gives
`r ≤ w ≤ c(now)`. Therefore `max(p,r) ≤ c(now)`: the allocation is already free.
This argument needs neither a processing-time point estimate nor a bound on
one-way delivery latency. It does need the caller's resource-release contract.

The two inputs may arrive in either order. A command can remain undelivered
after `r`; forgetting its reservation then would permit another allocation to
use the same capacity before the delayed command arrives. Conversely, confirmed
processing does not imply that a resource retained until a future `r` is free.

For `ByObservation`, the caller instead supplies a witness through `released`:
this particular original allocation has occurred and is already free. A free
slot observed before its allocating command arrives is not such a witness.
Neither clock passage nor processing alone can satisfy this condition. An
observed release may also discharge a `ByTime` reservation before its bound.

Release evidence can arrive before its processing notification. The ledger then
retains the ticket until that notification arrives. Physically, a release witness
already establishes that allocation occurred; retaining the processing obligation
also keeps the receipt adapter's later notification meaningful. This design trades
earlier slot reuse for one accounting lifetime per original command, without a
separate set of retired-but-unnotified tickets. The alternative would return
capacity immediately and retain that notification obligation separately. Neither
choice permits treating mere acceptance as processing or a prediction as release.

## State and ownership

`start` establishes an empty pool and a device-time lower bound. `reserve` takes
one available slot before the allocating command is published and generates an
opaque ticket. The ticket belongs in the command's retained metadata. A replay
retains that ticket rather than reserving another slot. `processed` records the
first piece of evidence; `advance` supplies a monotone lower bound, and `released`
records the explicit witness. All three return the tickets they retire.
`nextRelease` considers only processed `ByTime` reservations. Other entries need
an incoming notification or release witness, not merely a timer wake.

The private entry states describe the outstanding obligations:

| State | Processing notification | Release evidence |
|---|---|---|
| `InTransit condition` | Pending | Pending |
| `Processed condition` | Received | Pending |
| `ReleaseObserved` | Pending | Received |
| Entry absent after retirement | Received | Received |

Repetition while the ticket remains live is idempotent. Once retired, either
notification is rejected as `Unknown`; it cannot retire a later allocation.

Ticket identities increase throughout one pool lineage. Retired identities are
not reused, and stale confirmation cannot increase capacity or retire a later
occupant. As with the transport ledger, immutable branches are alternatives,
not separately authorized owners of the same physical pool. Tickets must not
cross pool lifetimes. The API does not claim linear ownership enforced by GHC.

If each original allocation has exactly one reservation before publication and
each retirement meets the two conditions above, every live device allocation
has a distinct live reservation. The ledger permits at most `capacity` live
reservations. Thus device occupancy cannot exceed that capacity, including the
instantaneous acquisition of an allocation immediately freed during processing.

The implementation stores only live entries and a monotonically increasing
identity counter. Lookup/insertion use a map; advancing time and finding the next
release currently scan its live entries. No throughput claim or optimized release
calendar has been selected.

## What Klipper contributes, and what remains open

The pinned [`command_queue_step`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/stepper.c#L259)
allocates a move record; [`stepper_load_next`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/stepper.c#L63)
frees that record when loading it into active stepper state. Move-record lifetime
is consequently distinct from pulse execution. Scheduled pulse coordinates alone
do not prove a wall-clock release bound: the selected stepping mode and scheduling
behavior matter.

The ordinary [`command_find_and_dispatch`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/command.c#L365)
path sends its empty acknowledgement after dispatch. A data response can be
emitted during dispatch, so the existing `Accepted` notice alone is insufficient
for this ledger's `processed` input. The generic serial task likewise
[dispatches before sending its ACK](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/generic/serial_irq.c#L75).

`Runtime.Klipper.Reservation.observe` now supplies that processing adapter. It
uses `NotificationReady`, retaining the receipt ledger's distinction between
accepted frames and completed dispatch. A response carrying frontier `n` can
confirm dispatch before frame `n-1`, but that latest accepted frame may still be
executing. An empty acknowledgement at `n` confirms that frame too. This relies
on the established ordered connection and continuing dispatch epoch; four wire
sequence bits alone cannot establish either condition.

The caller selects this pool's reservation tickets from retained frame metadata.
One frame can carry several allocating commands, or no allocations for this
pool. `Connection.LinkNotice` preserves these notices for connection-level users.
The adapter checks all selected tickets atomically; on error the caller retains
the notice and original pool for reconciliation. Other notice kinds leave the
pool unchanged, and the embedding caller still owns their handling.

The firmware-specific release-bound derivation remains unfinished. The connected
pipe motion test still uses finite-preload admission; automatic live refill
remains open.

Vanilla Klipper's ordinary streaming path is schedule-based, not a loop that
polls stepper counters to earn each replacement slot. Its pinned
[`steppersync_flush`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/chelper/steppersync.c#L300)
merges motor queues by required clock, replaces the earliest availability in a
move-slot heap, and passes the resulting minimum transmission clock to
`serialqueue`. In
[`add_move`](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/klippy/chelper/stepcompress.c#L346),
the queued message initially carries the preceding step clock in the overloaded
`min_clock` field. These source facts describe the upstream algorithm; they do
not by themselves establish a deadline theorem for every timer implementation.

Our `Delivery` and `Transmission` planners already contain schedule-based slot
accounting, using a counted availability multiset rather than an array heap.
Their command-release and transport-delay contracts remain explicit. The
counter-progress path explored below is an alternative source of evidence,
useful also for observed execution and stopping; it has not been selected as the
normal streaming strategy or shown superior to the schedule-based baseline.

The existing `Delivery`/`Transmission` planners assign conditional future arrivals
and resource releases. This ledger instead records reservations against evidence
as execution proceeds. It complements those models without turning their planned
times into observations.

## Executable evidence

[`ReservationLaws`](../test/unit/ReservationLaws.hs) drives 972 independent device
event traces: capacities one through three, lagging clock observations, varying
delivery/confirmation delays, and ordered/reversed/already-passed release bounds.
Each parameter setting is checked with a time bound and with explicit release
reports delayed by zero, two or five trace ticks. Delayed evidence can postpone
admission of later commands; device occupancy is checked against the actual
arrival and release events of each resulting trace.
The simulated device counts occupancy from arrival and release events, without
consulting the host ledger. Tests check acquisition capacity and eventual unique
retirement. Separate cases exercise both evidence orders, stale identities, full
capacity and clock regression. These normalized traces check the accounting law;
they are not measurements of MCU scheduling or physical release latency.

[`ReservationReceipt`](../test/integration/ReservationReceipt.hs) connects the
adapter to the actual frame decoder and receipt ledger. Two outgoing frames
carry three reservations, including two queue commands packed into one frame.
Fragmented data responses advance acceptance before processing eligibility;
the later frontier retires only the prior frame's tickets. An empty ACK retires
the last ticket, and a duplicate ACK cannot retire it again. The supplied release
bounds are already past so that confusing acceptance with processing would make
this test fail immediately. This is a protocol-composition witness, not a claim
that those bounds were derived from stepper firmware timing.

A second case associates three compiled forward/reverse/forward runs with their
original tickets before publication. Controlled index observations establish
successive entered-run counts, and the corresponding release witnesses arrive
on both sides of the wire processing frontier. A packed frame's confirmation
retires only its witnessed allocation; another allocation in that same frame
remains reserved. An ambiguous return coordinate alone supplies no credit.
This connects the progress analysis to actual reservation retirement and receipt
decoding, using synthetic index inputs rather than position-query acquisition.

## Progress without a release deadline

There is another source of release evidence: an observation of execution that
must occur after release. For Klipper's move records, loading the run frees the
record before any of that run's pulses occur. We can therefore ask how many runs
must have reached their first pulse, without estimating interrupt latency or
treating nominal pulse times as actual execution times.

[`Motion.StepProgress`](../src/motion/Fleetholm/Motion/StepProgress.hs) is a
provisional analysis of this narrower question. Its inputs are compressed runs
in execution order, an initial commanded step index, and ordered observations
of that index. Its outputs are lower bounds on the number of executed pulses
and the number of runs entered. These are ordinals in a command stream, not
motor coordinates or measurements of physical position.

### The earliest compatible prefix

Write `q(k)` for the commanded index after `k` pulses, including `q(0)` at the
start. Suppose the preceding observations have earliest compatible prefix `m`.
On observing index `z`, update by

```
m' = min { k | k >= m and q(k) = z }.
```

An empty set means the observation is inconsistent with the registered stream
and its correspondence assumptions. It does not identify which assumption failed.

Why is one minimum enough? Inductively, there is an ordered history ending at
`m` that realizes all earlier observations, and every such history ends at or
after `m`. Any candidate `k >= m` can extend the earliest history; conversely,
any extension of any compatible history ends at or after `m` and must satisfy
`q(k) = z`. Thus the recurrence gives exactly the earliest compatible prefix
under this order-only model. It is a lower bound on the actual prefix, not a
claim that this earliest history is what happened.

The distinction matters after reversal. A stream that moves `0 -> 2 -> 0 -> 2`
can execute four pulses and return an observation of zero. That observation
alone also fits the empty prefix, so it proves no progress. Observations
`2, 0, 2` in that order instead establish minima `2, 4, 6`. No division of net
displacement by steps-per-move can recover this information.

Within a run of `n` pulses and direction `s` in `{-1,+1}`, the index is
`q(b+j) = q(b) + s*j` for `0 <= j <= n`. Solve for
`j = s*(z-q(b))`. If `0 < j <= n`, the earliest matching prefix lies in this
run; otherwise continue through the run. Equality at the current cursor is
handled first and grants no new credit. Runs with positive counts are guaranteed
by the compression API. The implementation traverses run summaries without
expanding pulses, discards passed prefixes, and keeps at most one partially
consumed run. A successful observation costs the number of traversed runs plus
constant work. Failed searches do not consume state and may scan it again.

`enteredRuns` counts run first-pulse ordinals at or below `m'`. It is deliberately
named for execution. The separate backend implication is:

```
first pulse of run r occurred
    => stepper_load_next loaded r
    => r's queued move record was already freed.
```

The implication follows from the pinned `stepper_load_next` source linked above.
It grants no credit for a run loaded but not yet pulsed, or for queued records
discarded by a stop. Those cases can release memory sooner than this analysis
can establish. The counter is firmware-commanded progress; it says nothing about
lost mechanical steps or actual tool position.

### Correspondence and composition

Each appended run must be an original allocating command, registered once in
execution order. Transport replay does not append a run. Observations must be
ordered and belong to the same motor, device, motion epoch and index origin;
the relevant registered commands must have been dispatched. Nominal actuator
and device roles prevent cross-identity coercions, but the API does not prove
these temporal or ownership conditions. A reset, foreign producer, or changed
reference invalidates the correspondence. When a stop abandons queued commands,
start a new trace before appending a new batch; the abandoned suffix cannot be
treated as having executed.

The connected test obtains a baseline, publishes a finite batch, obtains stopped
counter readbacks, reconciles their origin through `Host.Klipper.Position`, and
feeds the primary motor's index to this analysis. This checks composition with
real protocol acquisition through the pipe peer. It does not test continuous
refill or physical hardware.

[`Host.Klipper.MoveReservations`](../src/host/Fleetholm/Host/Klipper/MoveReservations.hs)
now maintains the run-to-ticket association. Each motor has a `Stream` with its
own progress cursor and pending ticket sequence; multiple streams use the same
pool state. `reserve` first acquires a slot and then appends both the run summary
and ticket. Failure returns neither an advanced stream nor a changed pool. The
caller retains the ticket in original publication metadata, including on replay.

The representation invariant is simple: pending tickets correspond in order to
exactly the runs whose first pulses have not yet been established. If an
observation advances the entered-run count by `d`, precisely the first `d`
tickets supply release evidence. Those tickets leave the stream; any awaiting
processing notifications remain represented by the shared ledger. Thus repeated
observations do not resubmit already retired tickets. Also, `d` is bounded by the
pending sequence's length, so converting it to the sequence's `Int` index does
not impose a limit on the lifetime pulse or run ordinals.

An observation applies all of its ticket updates atomically. An impossible index
or an unknown ticket returns no updated states, including when earlier tickets
in that same prefix could have retired. The pool argument remains separate from
the motor stream so interleaving streams cannot each spend a private copy of the
physical capacity. As elsewhere, callers must use one state lineage; immutable
branches do not create independent ownership.

`ReservationReceipt` now exercises this library component through the packed
wire receipts described above. It also checks two motor types with distinct index
origins sharing a two-slot pool, refusal at capacity, appending a successor while
the preceding run is partially executed, and retirement of a newly allocated
ticket after slot reuse. An intentionally stale second ticket checks rejection
of the whole observation. Compile-fail probes reject coercions across pool,
motor and device identities.

Publication and query ownership still need to be composed with these states in
a streaming runner. This component neither sends commands nor acquires counters;
its correspondence assumptions are the ones stated above. After an abort, the
caller must reconcile outstanding tickets and any pending notifications before
discarding the old stream. Automatic live refill and the policy for keeping
sufficient future motion queued remain unfinished. Progress inference alone does
not guarantee liveness: an out-and-back trace can withhold credit until a more
informative observation arrives, possibly indefinitely after motion ends.

[`StepProgressLaws`](../test/unit/StepProgressLaws.hs) compares the run analysis
with an independently expanded pulse-prefix oracle for 341 direction/count
traces at three origins. It checks every ordered pair of actual observation
prefixes and the full per-pulse history of each trace. Separate witnesses cover
repeated coordinates, impossible continuations, appending after partial progress,
and two maximum-sized firmware runs. These check the recurrence and representation;
the firmware release implication still depends on the source argument and the
caller-maintained correspondence above.

## Streaming composition experiment

[`MoveStreaming`](../test/integration/MoveStreaming.hs) is a test client and
bounded firmware model, not a production streaming runner. It hands one
identified connection repeatedly between `Publish.Processed` and `Query` while
40 original runs traverse a three-record pool. A successful publication supplies
processing evidence; a typed counter reply supplies a commanded index for
`MoveReservations`. The model decodes the transmitted command payloads before
acknowledging them and derives occupancy and pulses independently of the host's
progress and reservation states.

Each run contains two forward pulses; intervals alternate between 10 and 20 ms
at 12 MHz. The initial clock anchor is 100 ms after the experiment starts. The model uses ideal
single-edge timer execution and frees a queued record when loading it into active
state. Even immediate loading must first acquire a record. Transactions take
2 ms: dispatch/sample at 1 ms and reply delivery at 2 ms. Encoded request and
response sizes are checked against the respective 1 ms budgets for a 250-kbit/s
8N1 link. These are declared model parameters, not measured OS/USB/MCU latencies.
The polling client waits an additional 0.5 ms before each counter query.

A second client runs the same commands through `Delivery` without counter
queries, against a fresh instance of the same peer and connection model. In this
ideal timer model, `max(arrival, chunkAnchor)` bounds record release: an already
queued successor loads at the preceding run's last pulse, while late-arriving
idle work loads during dispatch. The planner combines that bound with the next
transaction opportunity and the requirement to arrive before the first pulse.
This exercises the schedule-based baseline without asserting that the model's
release bound covers every real stepping mode or interrupt delay.

Both clients must attain but never exceed the three-record capacity and reproduce
all 80 requested pulse ticks and directions. The polling case must retain queued
motion while unissued runs remain. It also demonstrates that all move records can
be retired while the final run still has a pulse pending: resource release is not
motion completion. Query count is printed to make this particular polling policy's
traffic cost visible; this is neither a throughput benchmark nor a general
scheduler comparison. Reversals, delayed/lost traffic, cross-motor arbitration,
and a production I/O owner are not covered by this experiment. Those omissions
prevent treating its success as general streaming readiness.

The checked run produced:

| Client | Original runs | Pool capacity / peak allocation | Reconstructed pulses | Counter queries |
|---|---:|---:|---:|---:|
| Fixed-interval observational polling | 40 | 3 / 3 | 80, all ticks matched | 480 |
| Schedule-based `Delivery` admission | 40 | 3 / 3 | 80, all ticks matched | 0 |

The query cost belongs to this explicit polling policy, not a lower bound for
all observation-driven strategies. The result establishes an executable baseline
and a cost to explain before choosing a strategy; it does not select a default.
