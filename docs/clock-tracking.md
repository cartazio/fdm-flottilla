# Tracking an oscillator without assuming one constant slope

Author: Carter Schonwald

This is a provisional alternative to the affine feasible-set model in
`Runtime.ClockBounds`. It addresses one question: given serial timer observations
and an explicit range of possible clock rates, which device ticks remain possible
now? It does not choose a point estimate or establish an oscillator specification.

## What an observation says

Write `c(t)` for the continuous device clock coordinate, in ticks, at host time
`t`, in seconds. A rate band `[r₋,r₊]`, in ticks/second, asserts that for every
`t₂ ≥ t₁` in the modeled epoch,

```
r₋ (t₂ − t₁) ≤ c(t₂) − c(t₁) ≤ r₊ (t₂ − t₁),     0 < r₋ ≤ r₊.
```

This implies continuity and strict increase. It allows the rate to change; it
does not bound how quickly that rate changes. No derivative representation is
needed. A constant-rate clock is a special case, but observations of earlier
rates do not constrain future rates beyond the band.

An observation `([s,e],[l,u])` says that `c(τ) ∈ [l,u]` for some sampling time
`τ ∈ [s,e]`. A floor-counter value `k` denotes `[k,k+1)`; the shared observation
type conservatively closes that cell to `[k,k+1]`. Rational arithmetic preserves
this model's calculations. It supplies no additional physical precision.

The [Klipper timer handlers](https://github.com/Klipper3d/klipper/blob/0cee841e31d701595b3e509a0b502f6e320f52a8/src/basecmd.c#L284)
read the counter while executing their query. The
[sampling owner](../src/runtime/Fleetholm/Runtime/Klipper/Clock.hs) retains a host
timestamp before first submission and another at response delivery. Interpreting
those as a bracket requires the response to belong to that query on a continuing,
ordered connection. Neither nominal `CLOCK_FREQ` nor an acknowledgement alone
establishes a physical rate band or response freshness.

## Why one interval can suffice

Suppose all accepted observations end by time `a`, and their possible current
coordinates are exactly `[L,U]`. Future rate choices are unrestricted within the
band. Every compatible past can therefore be continued by every admissible future
rate history. The endpoint interval is a sufficient state for forward prediction:

```
c(t) ∈ [L + r₋(t−a), U + r₊(t−a)],     t ≥ a.
```

This argument would fail with an acceleration bound on clock rate: current rate
would then also matter. It also does not justify forgetting history when a new
sample bracket overlaps earlier brackets. The candidate explicitly rejects that
ordering. Its intended input is the non-overlapping sequence produced by serial
query ownership.

For the first observation, with no earlier anchor, the possible coordinates at
`e` are `[l, u+r₊(e−s)]`. The lower endpoint is possible when sampling occurs at
`e`; the upper endpoint is possible when sampling occurs at `s` followed by the
maximum rate.

## Assimilating the next observation

Let the next bracket be `[s,e]`, with `a ≤ s ≤ e`. Propagate the previous state to
`s`, obtaining `[A,B]`. Put `p=r₋(e−s)` and `q=r₊(e−s)`. Let `x=c(s)` and `y=c(e)`.
Continuity and positive rate mean that the clock intersects `[l,u]` during this
bracket exactly when `x ≤ u` and `y ≥ l`. The remaining constraints are

```
A ≤ x ≤ B,      x ≤ u,
x+p ≤ y ≤ x+q,  y ≥ l.
```

Eliminating `x` gives a particularly small update:

```
A ≤ u,
max(A+p,l) ≤ y ≤ min(B,u)+q.
```

The first condition must not be lost. A clock already above `u` at `s` cannot
produce this observation, even if a naive intersection at `e` looks nonempty.
For sufficiency, take `x=max(A,y−q)`. The displayed inequalities show that this
choice satisfies every constraint. Straight-line interpolation from `x` to `y`
then realizes the endpoint with an admissible rate; zero-duration brackets reduce
to equality. This supplies a constructive witness rather than merely a necessary
outer bound.

[The SMT file](../research/proofs/clock-tracking.smt2) checks necessity and that
explicit sufficiency witness as quantifier-free linear real arithmetic. Native
Z3 5.3.3 returned `unsat` for both negated obligations. This is a proof of those
local algebraic implications, not a machine-checked refinement of the Haskell
implementation or proof that a particular physical oscillator satisfies the band.

## Wrapped counters and retained uncertainty

Before lifting a wrapped word, project the minimum possible coordinate at `s`
and maximum at `e`. Their floors bound all possible counter values during the
bracket. The existing counter resolver enumerates representatives arithmetically.
A unique representative supplies the next counter observation. No candidate or
multiple candidates are explicit results; the tracker does not guess an epoch
or interpret conflict as permission to reset its state.

The [implementation](../src/runtime/Fleetholm/Runtime/ClockTracking.hs) retains a
rate band, anchor time and coordinate interval. An inconsistent observation
returns both that prior state and the rejected observation. This is a sufficient
forward state, not a historical evidence log; an embedding application retains
the observations if it needs diagnosis or retrospective smoothing.

At a nominal 12 MHz, a chosen ±100 ppm band permits 2,400 ticks of additional
interval width over one second without new evidence: 200 microseconds at the
nominal rate. A one-millisecond sampling bracket can contribute substantially
more uncertainty. Arithmetic exactness cannot remove either uncertainty. Whether
those bounds are useful for a machine's motion requirements is an engineering
question about its oscillator, transport observations and scheduling policy.

## Placing a future start

Choose a host deadline `d` after the tracker's anchor and predict `[L(d),U(d)]`.
The smallest integer tick strictly beyond every admitted coordinate at `d` is

```
k = floor(U(d)) + 1.
```

For every admitted clock, `c(d) ≤ U(d) < k`. Strict increase therefore puts its
crossing of `k` after `d`. A plain ceiling would lose strictness when `U(d)` is
integral. The extra tick expresses this ordering; it does not improve knowledge
of the physical clock. The uncertainty in the sample brackets and rate band
remains in `U(d)`.

The [connected publication test](../test/integration/BufferedMotion.hs) uses
this rule and requires command acceptance before the same host deadline. The
peer's timer is used only for independent assertions, including checking that
the entire preload arrived before its start. Completion of a buffered OS write
alone would not establish arrival. A missed deadline also does not undo commands
already accepted; this finite fixture's failure behavior is not a live machine's
recovery policy.

Start placement and duration calibration remain separate. The current test uses
the dictionary's nominal rate to lower print-time differences to tick differences.
Its peer runs 25 ppm faster, so those nominal durations are correspondingly short
in host time. Correct placement of the start does not correct that scale error
or synchronize multiple devices. No production rate estimator is selected here.

## Executable comparison

[The law tests](../test/unit/ClockTrackingLaws.hs) compare 972 normalized cases
against enumeration of piecewise-linear trajectories. They check both feasibility
and extremal endpoints, including zero-width brackets and observations passed
before the bracket starts. These are local arithmetic checks, not oscillator
measurements. A separate 12 MHz trace changes from −25 ppm to +25 ppm within an
explicit ±100 ppm band: the varying-rate tracker accepts it, while one constant
slope cannot explain all three exact synthetic observations. That difference is
the intended distinction between the models.

The [pipe integration test](../test/integration/HandleTransport.hs) acquires full
uptime and a wrapped counter from the existing subprocess peer, then feeds those
samples to this tracker with an explicit fixture band. Its independently known
synthetic clock remains enclosed. The established constant-rate model continues
to use the same extracted `ClockObservation` types, with its API re-exported for
existing callers. Neither model has been selected as the production estimator.
