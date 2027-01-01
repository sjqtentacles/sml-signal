# sml-signal

[![CI](https://github.com/sjqtentacles/sml-signal/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-signal/actions/workflows/ci.yml)

A tiny, pure **functional-reactive-programming (FRP)** core in Standard ML:
time-varying **signals** and discrete **event** streams with `map` / `combine` /
`filter` / `foldp`, plus a deterministic trace runner. On top of that core:
left-limit sampling (the value just before an instant), timed traces, state
machines over events (`mapAccumE`, `mealyE`), and a second structure,
`SignalFn`, for feeding inputs one at a time.

Reactive systems are usually riddled with clocks, callbacks, and shared mutable
state — none of which survive a byte-identical dual-compiler guarantee. This
library keeps the whole model **pure and deterministic**: there is no clock, no
threads, and no I/O anywhere. Time and external occurrences are *injected* by
the caller (you pass `sampleAt`'s instant and `fromList`'s timestamps), so the
same program produces the same trace on **MLton** and **Poly/ML**, every run.

It is the reactive-state foundation for the pure-SML GUI stack (`sml-ui`,
`sml-tea`): widget state is a `foldp` over an input-event stream.

- A **`'a signal`** is a value defined at every instant `t : real`. Sample it
  with `sampleAt`; signals also remember the instants ("breaks") where they may
  change, so a whole run can be traced with `runUntil`.
- An **`'a event`** is a finite, explicitly time-stamped list of occurrences,
  kept sorted by time with a documented stable tie-break.

No dependencies, no FFI, no clock — same inputs in, same trace out.

## API

```sml
structure Signal : sig
  type 'a signal                          (* a time-varying value *)
  type 'a event                           (* discrete occurrences  *)

  (* signals *)
  val const    : 'a -> 'a signal
  val map      : ('a -> 'b) -> 'a signal -> 'b signal
  val combine  : ('a * 'b -> 'c) -> 'a signal -> 'b signal -> 'c signal
  val sampleAt : 'a signal -> real -> 'a
  val breaks   : 'a signal -> real list

  (* events *)
  val never       : 'a event
  val mapE        : ('a -> 'b) -> 'a event -> 'b event
  val filterE     : ('a -> bool) -> 'a event -> 'a event
  val merge       : 'a event * 'a event -> 'a event   (* sorted; left wins ties *)
  val countE      : 'a event -> int
  val occurrences : 'a event -> (real * 'a) list
  val foldp       : ('a * 's -> 's) -> 's -> 'a event -> 's signal
  exception InvalidTime                               (* a NaN timestamp *)
  val fromList    : (real * 'a) list -> 'a event      (* stable sort by time *)
  val runUntil    : real -> 's signal -> 's list      (* deterministic trace *)

  (* hold the latest event value as a stepwise signal *)
  val hold        : 'a -> 'a event -> 'a signal
  val stepper     : 'a -> 'a event -> 'a signal

  (* event <-> signal interaction *)
  val snapshot    : 'b signal -> 'a event -> ('a * 'b) event
  val tag         : 'b signal -> 'a event -> 'b event
  val gate        : bool signal -> 'a event -> 'a event
  val accumE      : ('a * 's -> 's) -> 's -> 'a event -> 's event
  val scanlE      : ('a * 's -> 's) -> 's -> 'a event -> 's event

  (* dynamic switching *)
  val switcher    : 'a signal -> 'a signal event -> 'a signal
  val switch      : 'a signal signal -> 'a signal

  (* applicative lifting *)
  val lift2       : ('a * 'b -> 'c) -> 'a signal -> 'b signal -> 'c signal
  val lift3       : ('a * 'b * 'c -> 'd)
                    -> 'a signal -> 'b signal -> 'c signal -> 'd signal
  val apply       : ('a -> 'b) signal -> 'a signal -> 'b signal

  (* left limits: the value just before an instant *)
  val sampleBefore   : 'a signal -> real -> 'a
  val snapshotBefore : 'b signal -> 'a event -> ('a * 'b) event
  val tagBefore      : 'b signal -> 'a event -> 'b event
  val gateBefore     : bool signal -> 'a event -> 'a event

  (* same results as foldp / hold / switcher; faster to sample when long *)
  val foldpIndexed    : ('a * 's -> 's) -> 's -> 'a event -> 's signal
  val holdIndexed     : 'a -> 'a event -> 'a signal
  val switcherIndexed : 'a signal -> 'a signal event -> 'a signal

  (* more ways to build a signal *)
  val fromFunction  : (real -> 'a) -> 'a signal       (* no breaks; assumed continuous *)
  val time          : real signal                     (* the value at t is t *)
  val steps         : 'a -> (real * 'a) list -> 'a signal
  val dropRepeatsBy : ('a * 'a -> bool) -> 'a signal -> 'a signal

  (* timed traces *)
  val trace       : real * real -> 'a signal -> (real * 'a) list
  val sampleOn    : real list -> 'a signal -> (real * 'a) list
  exception InvalidStep
  val sampleEvery : { from : real, step : real, until : real }
                    -> 'a signal -> (real * 'a) list

  (* signal -> event *)
  val updates   : 'a signal -> 'a event               (* the value at each break *)
  val changesBy : ('a * 'a -> bool) -> 'a signal -> 'a event

  (* event queries *)
  val isEmptyE : 'a event -> bool
  val firstE   : 'a event -> (real * 'a) option
  val lastE    : 'a event -> (real * 'a) option
  val timesE   : 'a event -> real list

  (* structural event combinators *)
  val takeE      : int -> 'a event -> 'a event
  val dropE      : int -> 'a event -> 'a event
  val takeWhileE : ('a -> bool) -> 'a event -> 'a event
  val dropWhileE : ('a -> bool) -> 'a event -> 'a event
  val filterMapE : ('a -> 'b option) -> 'a event -> 'b event
  val partitionE : ('a -> bool) -> 'a event -> 'a event * 'a event
  val mergeAll   : 'a event list -> 'a event
  val unionWith  : ('a * 'a -> 'a) -> 'a event * 'a event -> 'a event
  val collectE   : 'a event -> 'a list event          (* group equal times *)
  val withTime   : 'a event -> (real * 'a) event
  val sliceE     : real * real -> 'a event -> 'a event   (* t0 <= time <= t1 *)
  val zipWithE   : ('a * 'b -> 'c) -> 'a event * 'b event -> 'c event

  (* state machines over events *)
  val mapAccumE : ('a * 's -> 's * 'b) -> 's -> 'a event -> 'b event * 's signal
  val mealyE    : ('a * 's -> 's * 'b option) -> 's -> 'a event -> 'b event
  val switchE   : 'a event signal -> 'a event
end
```

`SignalFn` is the online counterpart: a signal function is a pure state
machine stepped with one input at a time, so the inputs need not be known in
advance.

```sml
structure SignalFn : sig
  type ('a, 'b) sf

  (* (elapsed time since the previous step, input) -> (output, next sf) *)
  val step     : ('a, 'b) sf -> real * 'a -> 'b * ('a, 'b) sf
  val run      : ('a, 'b) sf -> (real * 'a) list -> 'b list
  val runTimed : ('a, 'b) sf -> (real * 'a) list -> (real * 'b) list  (* absolute times *)

  val arr      : ('a -> 'b) -> ('a, 'b) sf
  val identity : ('a, 'a) sf
  val constant : 'b -> ('a, 'b) sf

  val >>>      : ('a, 'b) sf * ('b, 'c) sf -> ('a, 'c) sf
  val compose  : ('a, 'b) sf * ('b, 'c) sf -> ('a, 'c) sf      (* = >>> *)
  val first    : ('a, 'b) sf -> ('a * 'c, 'b * 'c) sf
  val second   : ('a, 'b) sf -> ('c * 'a, 'c * 'b) sf
  val &&&      : ('a, 'b) sf * ('a, 'c) sf -> ('a, 'b * 'c) sf
  val fanout   : ('a, 'b) sf * ('a, 'c) sf -> ('a, 'b * 'c) sf  (* = &&& *)
  val parallel : ('a, 'b) sf * ('c, 'd) sf -> ('a * 'c, 'b * 'd) sf

  val accum    : ('a * 's -> 's) -> 's -> ('a, 's) sf
  val mealy    : ('a * 's -> 's * 'b) -> 's -> ('a, 'b) sf
  val stateful : (real * 'a * 's -> 's * 'b) -> 's -> ('a, 'b) sf
  val holdSF   : 'a -> ('a option, 'a) sf
  val feedback : 's -> ('a * 's, 'b * 's) sf -> ('a, 'b) sf
  val integralSF : (real, real) sf                    (* trapezoid rule *)

  val switchSF  : ('a, 'b * 'c option) sf -> ('c -> ('a, 'b) sf) -> ('a, 'b) sf
  val dSwitchSF : ('a, 'b * 'c option) sf -> ('c -> ('a, 'b) sf) -> ('a, 'b) sf
end
```

`>>>` and `&&&` are ordinary identifiers: call them as `SignalFn.>>> (f, g)`,
use `compose`/`fanout`, or declare `infix 1 >>>` and `infix 3 &&&` yourself.

### Determinism rules

- **Time is injected, never sampled.** `sampleAt s t` and `fromList [(t, x), …]`
  take their instants from you; there is no `now ()`.
- **Stable, documented ordering.** `fromList` and `merge` sort by time; when two
  occurrences share a timestamp the earlier one (within a stream, and the left
  stream in `merge`) comes first.
- **`runUntil` traces a step function**: the value at instant `0.0` followed by
  the value at each break point `t` with `0.0 < t <= tMax`, in time order
  (`[]` when `tMax < 0.0`) — identical bytes on
  both compilers. `trace (t0, t1)` is the same walk from any start instant,
  with the instants attached.
- **At an instant versus just before it.** `sampleAt`, `snapshot`, `tag` and
  `gate` see a signal *after* every occurrence at that instant has been folded
  in. `sampleBefore`, `snapshotBefore`, `tagBefore` and `gateBefore` see it
  just before the instant, which is what an event needs to read the state it
  is about to change.
- **Grids are multiplied, not accumulated.** `sampleEvery` computes its k-th
  instant as `from + k * step`, so rounding does not build up along the grid.
  The instants are not adjusted: `3 * 0.1` is just above `0.3`, so a grid from
  `0.0` by `0.1` until `0.3` stops at `0.2`, and a step below the resolution of
  the times (`1.0` at `1E16`) can repeat an instant. Put `until` half a step
  past the last instant you want.
- **Real arithmetic is spelled out.** Three functions compute with reals:
  `sampleEvery` (`from + k * step`), `SignalFn.runTimed` (the difference of two
  timestamps) and `SignalFn.integralSF`, which adds
  `dt * ((previous + current) / 2.0)` per step, and `dt * current` on the first.
  The results have the same bits wherever each operation is rounded by itself.
  `sampleEvery` and `integralSF` add a product to a sum, and a C compiler may
  fuse that into one multiply-add on hardware that has the instruction (GCC
  does by default); an MLton build made that way can differ from Poly/ML in the
  last bits. Values whose products are exact, such as multiples of 0.25 of
  moderate size, are not affected.

### Example

```sml
open Signal

(* mouse clicks at t = 1, 2, 3 (injected timestamps) *)
val clicks  = fromList [(1.0, ()), (2.0, ()), (3.0, ())]

(* fold them into a running count: the classic FRP counter *)
val counter = foldp (fn ((), n) => n + 1) 0 clicks

val 0 = sampleAt counter 0.0        (* before any click *)
val 2 = sampleAt counter 2.5        (* after the 2nd click *)
val [0, 1, 2, 3] = runUntil 5.0 counter   (* the whole trace *)

(* signals compose pointwise *)
val doubled = map (fn n => n * 2) counter
val [0, 2, 4, 6] = runUntil 5.0 doubled

(* event <-> signal interaction: hold a value, snapshot a signal at events *)
val temperature = hold 20 (fromList [(1.0, 25), (3.0, 18)])  (* stepwise signal *)
val sampled     = snapshot counter (fromList [(0.5, "a"), (2.5, "b")])
(* sampled = [(0.5, ("a", 0)), (2.5, ("b", 2))] : the click count at each ping *)

(* accumulate events into events (a scan that emits each new state) *)
val totals = accumE (fn (x, acc) => acc + x) 0 (fromList [(1.0, 10), (2.0, 5)])
(* totals = [(1.0, 10), (2.0, 15)] *)

(* dynamic switching: follow one signal, then another after a switch event *)
val switched = switcher (const 0) (fromList [(2.0, counter)])
val 3 = sampleAt switched 9.0    (* after t=2, tracks the live counter *)

(* applicative lifting generalizes combine *)
val sum3 = lift3 (fn (a, b, c) => a + b + c) (const 4) (const 5) (const 6)
val 15 = sampleAt sum3 0.0

(* the value just before an instant: the count each click is about to change *)
val 1 = sampleBefore counter 2.0
val 2 = sampleAt counter 2.0
val seen = snapshotBefore counter clicks
(* seen = [(1.0, ((), 0)), (2.0, ((), 1)), (3.0, ((), 2))] *)

(* a trace with its instants, from any start *)
val tr = trace (1.5, 5.0) counter
(* tr = [(1.5, 1), (2.0, 2), (3.0, 3)] *)

(* a long stream, traced: foldpIndexed gives what foldp gives *)
val long = fromList (List.tabulate (10000, fn i => (Real.fromInt i, 1)))
val total = foldpIndexed (op +) 0 long
val 10000 = List.last (runUntil 1.0E6 total)

(* a state machine whose output depends on its own state *)
val (numbered, total) =
  mapAccumE (fn (w, n) => (n + 1, Int.toString n ^ w)) 0
    (fromList [(1.0, "a"), (2.0, "b")])
(* numbered = [(1.0, "0a"), (2.0, "1b")];  runUntil 5.0 total = [0, 1, 2] *)
```

Online stepping with `SignalFn`: the same fold, one input at a time.

```sml
structure F = SignalFn

val sum = F.accum (fn (x, acc) => acc + x) 0
val (1, sum1) = F.step sum  (0.5, 1)     (* elapsed time, input *)
val (3, sum2) = F.step sum1 (0.5, 2)
val (1, _)    = F.step sum  (0.5, 1)     (* `sum` itself is unchanged *)

val [1, 3, 6] = F.run sum [(0.5, 1), (0.5, 2), (0.5, 3)]

(* serial and fan-out composition *)
val both = F.&&& (sum, F.arr (fn x => x * 2))
val [(1, 2), (3, 4)] = F.run both [(0.5, 1), (0.5, 2)]

(* feedback: the previous step's state comes back in as an input *)
val fib = F.feedback (0, 1) (F.arr (fn ((), (a, b)) => (a, (b, a + b))))
val [0, 1, 1, 2, 3] = F.run fib [(1.0, ()), (1.0, ()), (1.0, ()), (1.0, ()), (1.0, ())]

(* over an event's occurrences, stepping agrees with the list-based model *)
(* F.runTimed (F.accum f init) (occurrences ev) = occurrences (accumE f init ev) *)
```

Running [`examples/demo.sml`](examples/demo.sml) with `make example` writes
[`assets/trace.txt`](assets/trace.txt) (byte-identical on both compilers):

```
sml-signal demo - click-counter trace

t=0.0   count=0     doubled=0
t=1.0   count=1     doubled=2
t=2.0   count=2     doubled=4
t=3.0   count=3     doubled=6
t=5.0   count=4     doubled=8
```

The same command then runs [`examples/machine.sml`](examples/machine.sml),
which prints an account that refuses overdrafts (`mapAccumE`, with the balance
just before and at each instant), the same machine fed one request at a time
through `SignalFn.step`, a turnstile (`mealyE`), a long trace (`foldpIndexed`)
and a distance integrated from speed readings (`integralSF`). Its first lines:

```
account: receipts (mapAccumE)
  t=1.00  deposit 50
  t=2.00  withdraw 30
  t=3.00  REFUSED withdraw 40 (balance 20)
  t=3.00  deposit 25
  t=4.50  withdraw 40
```

## Scope and limitations

- **Pure and deterministic by construction.** No clock, no threads, no I/O:
  time and external occurrences are injected by the caller, so every run is
  byte-identical on MLton and Poly/ML.
- A `signal` is a `(sample function, breaks)` pair. `breaks` is a *conservative*
  set of instants where the value may change; combinators take the union of
  their operands' breaks (and switch times), so `runUntil` never misses a step
  but `breaks` may list an instant where the value happens not to change.
- `foldp`/`hold` are **incremental**: the running value at each unique event
  time is precomputed once, so a sample is a search rather than a re-fold of the
  whole stream. Output (values and `breaks`) is identical to the naive fold.
  The search is a scan from the front, so a sample costs as many comparisons as
  there are steps before it, and anything that samples at every step
  (`runUntil`, `trace`, `updates`, `snapshot`, ...) is quadratic in the number
  of steps. `switcher` scans its switches the same way.
- `foldpIndexed`, `holdIndexed` and `switcherIndexed` give the same results
  from a vector built once with the signal and searched by bisection, about
  log2 n comparisons per sample. `steps` and the state signal of `mapAccumE`
  are indexed too. Use the plain versions for short step lists, for signals
  sampled once or twice and for samples near the front; use the indexed ones
  for long signals that are traced or sampled all over. Measured on one arm64
  machine with samples spread over the whole signal, the two broke even
  between 16 and 64 steps; at 1,000 steps the indexed one took under a tenth
  of the cycles, and at the first step of a 100,000-step signal four to five
  times as many.
- `foldp`, `foldpIndexed`, `mapAccumE` and `mealyE` run their function over the whole stream
  when they are called, once per occurrence, not when the result is sampled.
- Left limits are exact for step signals and for anything built from them.
  `fromFunction f` has no way to know where `f` jumps, so it reports `f`
  itself as its left limit and has no breaks.
- `switchE` takes its signal to be constant between breaks, and looks at each
  held stream from its start, so its cost is the total length of the streams
  held: one long stream held across many breaks is quadratic. If sampling the
  signal at minus infinity raises, no stream is held before the first break and
  the exception is dropped; for a signal made from `time` or `fromFunction`,
  which has no breaks, that means an empty result.
- Events are finite, fully-materialized, time-stamped lists — not lazy or
  infinite streams. Ties at equal timestamps follow the documented stable rule
  (left-before-right in `merge`, list order within a stream).
- `switcher`/`switch` resolve the active inner signal by timestamp at sample
  time; there is no occurrence-level memoization, and the result's `breaks`
  over-approximate by unioning every candidate signal's breaks.
- `SignalFn` is a separate, self-contained model: a signal function is a
  closure that returns its successor, so a long `run` uses constant stack and
  an old successor can be stepped again. There is no clock here either; the
  elapsed time of each step is an argument.
- Single-threaded; everything is immutable.

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo (writes assets/trace.txt)
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-signal
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-signal/signal.mlb` from your own
`.mlb` (MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                       smlpkg manifest
Makefile                                      MLton + Poly/ML targets
.github/workflows/ci.yml                      CI: MLton + Poly/ML (Variant A)
lib/github.com/sjqtentacles/sml-signal/
  signal.sig     SIGNAL and SIGNAL_FN signatures
  signal.sml     Signal (pure FRP) and SignalFn (online stepping)
  sources.mlb    ordered source list
  signal.mlb     public basis
examples/
  demo.sml       click-counter trace -> assets/trace.txt
  machine.sml    account and turnstile state machines, online stepping
test/
  harness.sml    shared assertion harness
  test.sml       signal/event/foldp/runUntil vectors (62 checks)
  more.sml       edge cases, left limits, traces, event combinators,
                 state machines (247 checks)
  props.sml      SignalFn, laws over generated streams, 100,000-occurrence
                 inputs (163 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

`test/test.sml` holds 62 deterministic checks: `const`/`map`/`combine`/`sampleAt`; `fromList` stable
time-sorting (including equal-time ties); `mapE`/`filterE`; `merge` ordering
with the left-wins-ties rule; the `foldp` click counter (`[0,1,2,3]`), running
totals, mapped and combined `foldp` signals, and `runUntil` traces bounded by
`tMax`; `hold`/`stepper` step semantics; `snapshot`/`tag`/`gate` event-signal
interaction; `accumE`/`scanlE` running scans; `switcher`/`switch` dynamic
swapping; and `lift2`/`lift3`/`apply` applicative lifting.

`test/more.sml` adds hand-worked checks for what came later and for the edges
of the original functions: simultaneous occurrences, `never`, exact break
lists of `switcher`/`switch`, samples at NaN and the infinities, left limits
through every combinator, `trace`/`sampleOn`/`sampleEvery` (including the
grid instants bit for bit and every `InvalidStep` case), the event
combinators with out-of-range counts and empty streams, `mapAccumE`, `mealyE`
and `switchE`.

`test/props.sml` covers `SignalFn` and then checks laws on streams drawn from a
fixed-seed generator, each against a brute-force computation over
`occurrences`: `foldp` and `sampleBefore` against a plain fold, `fromList` and
`merge` against an insertion sort, the indexed constructors against the
originals (samples, left limits, and breaks down to the sign of zero),
staircases of every length from 1 to 140, `switcher`, `switchE`,
`unionWith`, `zipWithE`, `collectE`, and that stepping with
`SignalFn.runTimed (accum f init)` equals `accumE f init`. It ends with
inputs of 100,000 occurrences through every new function.

472 checks in all. Run `make all-tests` to verify identical output under both
compilers.

## License

MIT. See [LICENSE](LICENSE).
