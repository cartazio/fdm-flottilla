# Reserving capacity before a command arrives

Author: Carter Schonwald

`Runtime.Reservation` is a provisional runtime candidate for one finite resource
pool. It accounts for allocations that have not yet reached the device as well
as allocations that may still be live there. It does not derive firmware release
bounds, choose publication order, or infer resource use from transport byte counts.

## Two pieces of evidence

Suppose an allocating command finishes processing at device coordinate `p`, and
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

## State and ownership

`start` establishes an empty pool and a device-time lower bound. `reserve` takes
one available slot before the allocating command is published and generates an
opaque ticket. The ticket belongs in the command's retained metadata. A replay
retains that ticket rather than reserving another slot. `processed` records the
first piece of evidence; `advance` supplies a monotone lower bound. Both return
the tickets they retire. `nextRelease` considers only processed reservations;
an in-transit allocation needs an incoming confirmation, not merely a timer wake.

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

The existing `Delivery`/`Transmission` planners assign conditional future arrivals
and resource releases. This ledger instead records reservations against evidence
as execution proceeds. It complements those models without turning their planned
times into observations.

## Executable evidence

[`ReservationLaws`](../test/unit/ReservationLaws.hs) drives 243 independent device
event traces: capacities one through three, lagging clock observations, varying
delivery/confirmation delays, and ordered/reversed/already-passed release bounds.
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
