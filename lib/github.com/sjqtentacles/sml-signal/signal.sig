(* signal.sig

   A tiny, pure functional-reactive-programming (FRP) core: time-varying
   `signal`s and discrete `event` streams with the usual `map`/`combine`/`fold`
   combinators.

   Everything is DETERMINISTIC and byte-identical across MLton and Poly/ML
   because there is NO clock, NO threads, and NO external I/O anywhere: time and
   external occurrences are *injected* by the caller.

     - A `'a signal` is a value defined for every instant `t : real`. Sample it
       with `sampleAt`. Signals also remember the discrete instants ("breaks")
       at which they may change, so a whole run can be traced with `runUntil`.
     - An `'a event` is a finite, explicitly time-stamped list of occurrences,
       kept sorted by time with a documented, stable tie-break (see `merge`).

   The classic worked example is a click counter: feed clicks as an event
   stream, `foldp` them into a running total, and `runUntil` yields the trace
   `[0, 1, 2, 3]`. *)

signature SIGNAL =
sig
  type 'a signal                          (* a time-varying value *)
  type 'a event                           (* discrete occurrences  *)

  (* ---- signals ---- *)

  (* A constant signal: the same value at every instant; no break points. *)
  val const   : 'a -> 'a signal

  (* Map a pure function over a signal (break points preserved). *)
  val map     : ('a -> 'b) -> 'a signal -> 'b signal

  (* Combine two signals pointwise; the result changes at the union of both
     operands' break points. *)
  val combine : ('a * 'b -> 'c) -> 'a signal -> 'b signal -> 'c signal

  (* Sample a signal at an injected instant (time is an argument, never a
     clock). *)
  val sampleAt : 'a signal -> real -> 'a

  (* The sorted, de-duplicated instants at which a signal may change value.
     `const` has none; `foldp` exposes its event times. *)
  val breaks  : 'a signal -> real list

  (* ---- events ---- *)

  (* The empty event stream (no occurrences ever). *)
  val never   : 'a event

  (* Map a pure function over each occurrence's payload (times unchanged). *)
  val mapE    : ('a -> 'b) -> 'a event -> 'b event

  (* Keep only the occurrences whose payload satisfies the predicate. *)
  val filterE : ('a -> bool) -> 'a event -> 'a event

  (* Merge two streams into one, sorted by time. Tie-break rule (stable and
     documented): occurrences with equal timestamps keep the LEFT stream's
     occurrences before the RIGHT stream's, and within a stream their original
     order is preserved. *)
  val merge   : 'a event * 'a event -> 'a event

  (* The number of occurrences in a stream (handy for tests). *)
  val countE  : 'a event -> int

  (* Read a stream back out as a sorted (time, value) list. *)
  val occurrences : 'a event -> (real * 'a) list

  (* Accumulate a stream into a stepwise signal (the FRP `foldp`). The value at
     instant `t` is `init` folded over every occurrence whose time is <= `t`, in
     time order. Its break points are the (unique) occurrence times. *)
  val foldp   : ('a * 's -> 's) -> 's -> 'a event -> 's signal

  (* `hold init ev` is a stepwise signal that starts at `init` and jumps to the
     payload of the most recent occurrence at or before the sample time.
     `stepper` is a synonym. *)
  val hold    : 'a -> 'a event -> 'a signal
  val stepper : 'a -> 'a event -> 'a signal

  (* ---- event <-> signal interaction ---- *)

  (* Sample a signal at each occurrence, pairing the event payload with the
     signal's value at that instant. *)
  val snapshot : 'b signal -> 'a event -> ('a * 'b) event
  (* Replace each occurrence's payload with the signal's value at that time. *)
  val tag      : 'b signal -> 'a event -> 'b event
  (* Keep only occurrences for which the boolean signal is true at that time. *)
  val gate     : bool signal -> 'a event -> 'a event

  (* `accumE f init ev` threads state through the stream, emitting the new state
     after each occurrence (a stateful scan that *outputs events*, not a
     signal). `scanlE` is a synonym matching the list `scanl` naming. *)
  val accumE   : ('a * 's -> 's) -> 's -> 'a event -> 's event
  val scanlE   : ('a * 's -> 's) -> 's -> 'a event -> 's event

  (* ---- dynamic switching ---- *)

  (* `switcher init ev` behaves as `init` until the first signal-carrying
     occurrence at or before the sample time, then as the most recent such
     signal. Break points include the switch times and the active signal's
     breaks. *)
  val switcher : 'a signal -> 'a signal event -> 'a signal
  (* Flatten a signal-of-signals: at instant `t` sample the inner signal that
     the outer signal currently holds. Break points include the outer signal's
     breaks and those of every inner signal it holds. *)
  val switch   : 'a signal signal -> 'a signal

  (* ---- applicative lifting ---- *)

  (* Generalize `combine` to two/three signals. *)
  val lift2 : ('a * 'b -> 'c) -> 'a signal -> 'b signal -> 'c signal
  val lift3 : ('a * 'b * 'c -> 'd) -> 'a signal -> 'b signal -> 'c signal -> 'd signal
  (* Applicative `<*>`: apply a signal of functions to a signal of values. *)
  val apply : ('a -> 'b) signal -> 'a signal -> 'b signal

  (* Build a stream from an explicitly time-stamped list (sorted stably by
     time; equal-time entries keep their list order). Raises `InvalidTime` if
     a timestamp is NaN, which has no place in the order. *)
  exception InvalidTime
  val fromList : (real * 'a) list -> 'a event

  (* A deterministic trace of a signal up to (and including) `tMax`: the value
     at instant 0.0 followed by the value at each break point t with
     0.0 < t <= tMax, in time order; [] when tMax < 0.0. The same list comes out on MLton and Poly/ML. *)
  val runUntil : real -> 's signal -> 's list

  (* ================================================================== *)
  (* Additions: timed traces, signals from functions, left limits, a     *)
  (* wider event vocabulary. Nothing above this line changed meaning.    *)
  (* ================================================================== *)

  (* ---- left limits ---- *)

  (* The value a signal has JUST BEFORE instant `t` (its left limit), where
     `sampleAt` gives the value AT `t`. For a `foldp`/`hold` signal with an
     occurrence at `t` this is the state the occurrence is about to update:
     with clicks at 1, 2, 3 folded into a counter, `sampleAt counter 2.0` is 2
     and `sampleBefore counter 2.0` is 1. Away from a jump the two agree.
     Pointwise combinators (`map`, `combine`, `lift2`, `lift3`, `apply`)
     apply their function to the operands' left limits; `switcher`/`switch`
     use the signal that was active just before `t`. *)
  val sampleBefore : 'a signal -> real -> 'a

  (* `snapshot`, `tag` and `gate` read the signal AT each occurrence, i.e.
     after every occurrence at that instant has been folded in. These read
     it just before the instant instead, so an event can see the state it is
     about to change. *)
  val snapshotBefore : 'b signal -> 'a event -> ('a * 'b) event
  val tagBefore      : 'b signal -> 'a event -> 'b event
  val gateBefore     : bool signal -> 'a event -> 'a event

  (* ---- indexed step signals ---- *)

  (* `foldp`, `hold` and `switcher` with a different cost. They take the same
     arguments and give the same samples, left limits and breaks, and call
     `f` the same number of times in the same order, when the signal is
     built.

     A sample of a `foldp`/`hold`/`switcher` signal scans its steps from the
     front, so it costs as many comparisons as there are steps up to the
     sample instant. That is cheapest for short step lists, for a signal
     sampled once or twice, and for samples near the front. But anything
     that samples at every step (`runUntil`, `trace`, `updates`, `changesBy`,
     `dropRepeatsBy`, `snapshot`, `snapshotBefore`, `tag`, `gate`,
     `switchE`, ...) then takes time QUADRATIC in the number of steps.

     The `...Indexed` versions copy the steps into a vector when the signal
     is built and bisect it: about log2 n comparisons per sample for n
     steps, wherever it falls. Choose them for signals of a hundred steps or
     more that are sampled many times or traced. The signal is immutable,
     with no cache inside. `switcherIndexed` indexes the switch list only;
     each candidate signal is sampled at its own cost. *)
  val foldpIndexed    : ('a * 's -> 's) -> 's -> 'a event -> 's signal
  val holdIndexed     : 'a -> 'a event -> 'a signal
  val switcherIndexed : 'a signal -> 'a signal event -> 'a signal

  (* ---- more ways to build a signal ---- *)

  (* A signal given directly as a function of time, with no break points.
     The function is assumed continuous: `sampleBefore` calls the same
     function, so a jump inside it is invisible to the left-limit functions
     and to `runUntil`/`trace`. Use `sampleOn`/`sampleEvery` to trace it. *)
  val fromFunction : (real -> 'a) -> 'a signal

  (* The identity signal: its value at instant `t` is `t`. *)
  val time : real signal

  (* `steps init [(t1, v1), ...]` is the step function that is `init` before
     the earliest instant and `vk` from `tk` on (the same as
     `holdIndexed init (fromList ...)`; raises `InvalidTime` on a NaN
     instant). *)
  val steps : 'a -> (real * 'a) list -> 'a signal

  (* The same signal with every break removed at which `eq (valueBefore,
     valueAt)` holds, so `runUntil`/`trace`/`updates` report real changes
     only. Samples are unchanged. The signal is sampled at each break when
     this is called. *)
  val dropRepeatsBy : ('a * 'a -> bool) -> 'a signal -> 'a signal

  (* ---- timed traces ---- *)

  (* `trace (t0, t1) s` pairs instants with values: the value at `t0`, then
     the value at each break `b` with `t0 < b <= t1`, in time order. It is
     [] when `t1 < t0` or either bound is NaN. For `tMax >= 0.0`,
     `runUntil tMax s` is the values of `trace (0.0, tMax) s`. *)
  val trace : real * real -> 'a signal -> (real * 'a) list

  (* The signal's value at each listed instant, in list order. *)
  val sampleOn : real list -> 'a signal -> (real * 'a) list

  (* The signal's value on a regular grid: the k-th instant is computed as
     `from + k * step` (never by repeated addition, so rounding does not
     accumulate), for k = 0, 1, 2, ... while the instant is `<= until`; the
     count never runs more than one step past `(until - from) / step`, which
     matters only when `step` is below the resolution of the times. It is []
     when `until < from`. Raises `InvalidStep` unless `from`, `step` and
     `until` are finite and `step > 0.0`, and when `(until - from) / step`
     is 2^30 or more.
     Instants are not adjusted: with `step = 0.1`, `3 * step` is just above
     0.3, so `until = 0.3` stops at 0.2, and a `step` below the resolution
     of the times can repeat an instant. Put `until` half a step past the
     last instant you want. A compiler that fuses the product and the sum
     into one multiply-add can change the last bit of an instant. *)
  exception InvalidStep
  val sampleEvery : { from : real, step : real, until : real }
                    -> 'a signal -> (real * 'a) list

  (* ---- signal -> event ---- *)

  (* One occurrence per break of the signal, carrying the value at it. *)
  val updates : 'a signal -> 'a event

  (* As `updates`, but only for the breaks at which the value changed:
     those where `eq (valueBefore, valueAt)` is false. *)
  val changesBy : ('a * 'a -> bool) -> 'a signal -> 'a event

  (* ---- event queries ---- *)

  val isEmptyE : 'a event -> bool
  (* The earliest / latest occurrence (among equal times: the first / last
     in stream order), or NONE for an empty stream. *)
  val firstE   : 'a event -> (real * 'a) option
  val lastE    : 'a event -> (real * 'a) option
  (* The occurrence times, in order, with repeats for simultaneous ones. *)
  val timesE   : 'a event -> real list

  (* ---- structural event combinators ---- *)

  (* The first `n` occurrences / all but the first `n`. A count of zero or
     less takes nothing and drops nothing; a count past the end takes
     everything and drops everything. Neither raises. *)
  val takeE : int -> 'a event -> 'a event
  val dropE : int -> 'a event -> 'a event

  (* The longest prefix whose payloads satisfy the predicate / the rest. *)
  val takeWhileE : ('a -> bool) -> 'a event -> 'a event
  val dropWhileE : ('a -> bool) -> 'a event -> 'a event

  (* Map and filter in one pass: keep the `SOME` results. *)
  val filterMapE : ('a -> 'b option) -> 'a event -> 'b event

  (* (occurrences satisfying the predicate, the others), order preserved. *)
  val partitionE : ('a -> bool) -> 'a event -> 'a event * 'a event

  (* Merge any number of streams; on equal times an earlier stream in the
     list comes first. `mergeAll [a, b, c]` equals
     `merge (merge (a, b), c)`. *)
  val mergeAll : 'a event list -> 'a event

  (* Merge two streams so that the result has at most ONE occurrence per
     instant: the occurrences sharing an instant (the left stream's first,
     then the right's, each in stream order) are folded left to right with
     `f (earlier, later)`. Simultaneous occurrences inside one stream are
     folded too. *)
  val unionWith : ('a * 'a -> 'a) -> 'a event * 'a event -> 'a event

  (* Group simultaneous occurrences: one occurrence per distinct instant,
     carrying that instant's payloads in stream order. *)
  val collectE : 'a event -> 'a list event

  (* Pair every payload with its own timestamp. *)
  val withTime : 'a event -> (real * 'a) event

  (* The occurrences with `t0 <= time <= t1` (both ends included); empty
     when `t1 < t0` or a bound is NaN. *)
  val sliceE : real * real -> 'a event -> 'a event

  (* Pair occurrences that share an instant: at each instant present in
     both streams, the i-th occurrence of the left with the i-th of the
     right, for as many as the shorter side has. Everything else is
     dropped. *)
  val zipWithE : ('a * 'b -> 'c) -> 'a event * 'b event -> 'c event

  (* ---- state machines over events ---- *)

  (* Thread a state through the stream, in stream order. Each occurrence is
     given the state left by the one before it (so simultaneous occurrences
     see each other's effect, in order) and yields the new state and an
     output. Returns the outputs, one per occurrence at the same time, and
     the state as a stepwise signal whose value at `t` is the state after
     every occurrence with time `<= t` (`sampleBefore` gives the state
     before that instant) and which is indexed, as by `foldpIndexed`. The
     function runs exactly once per occurrence, when `mapAccumE` is
     called. *)
  val mapAccumE : ('a * 's -> 's * 'b) -> 's -> 'a event -> 'b event * 's signal

  (* A Mealy machine that may stay silent: as `mapAccumE`, keeping only the
     `SOME` outputs and discarding the final state signal. *)
  val mealyE : ('a * 's -> 's * 'b option) -> 's -> 'a event -> 'b event

  (* Flatten a signal of event streams: the occurrences, at each instant,
     of whichever stream the signal holds AT that instant. The signal is
     taken to be constant between its breaks: the stream held from break
     `b` contributes its occurrences with `b <= time < next break`, and the
     stream held before the first break (the signal sampled at
     `Real.negInf`) contributes those before it.
     CAUTION: if that first sample raises, whatever the exception, no
     stream is held before the first break and the exception is dropped. A
     signal made from `time` or `fromFunction` has no breaks at all, so if
     its function cannot take `Real.negInf` (`Real.floor` cannot) the
     result is silently empty.
     Each held stream is read from its start, so the cost is the sum of
     their lengths: one stream of n occurrences held across n breaks (as by
     `map (fn _ => e) s`) takes time quadratic in n. *)
  val switchE : 'a event signal -> 'a event
end

(* ------------------------------------------------------------------ *)
(* SIGNAL_FN: online stepping.

   `Signal` needs every event as a complete list before anything can be
   sampled. A signal function `('a, 'b) sf` is the other style: a pure
   state machine fed ONE input at a time. `step sf (dt, a)` gives the
   output for input `a`, where `dt` is the time elapsed since the previous
   step, together with the machine to use for the next step. Nothing is
   mutated: stepping the same `sf` value twice gives the same answer.

   The combinators follow the arrow vocabulary of Hughes, "Generalising
   monads to arrows" (2000), and the stepping representation of Nilsson,
   Courtney and Peterson, "Functional reactive programming, continued"
   (2002). `>>>` and `&&&` are ordinary (nonfix) identifiers here; write
   `SignalFn.>>> (f, g)`, use the alphabetic synonyms `compose`/`fanout`,
   or declare `infix 1 >>>` and `infix 3 &&&` after opening the
   structure. *)

signature SIGNAL_FN =
sig
  type ('a, 'b) sf

  (* ---- running ---- *)

  (* One step: (elapsed time since the previous step, input) to (output,
     the signal function for the next step). *)
  val step : ('a, 'b) sf -> real * 'a -> 'b * ('a, 'b) sf

  (* Feed a list of (elapsed time, input) pairs in order; one output per
     input. Uses constant stack. *)
  val run : ('a, 'b) sf -> (real * 'a) list -> 'b list

  (* As `run`, for inputs stamped with absolute times instead of elapsed
     times, such as `Signal.occurrences ev`: one step per entry, in list
     order. The elapsed time is 0.0 for the first entry and for an entry
     with the same timestamp as the one before it, otherwise the
     difference of the two timestamps. Outputs keep the timestamps, so
     `Signal.fromList (runTimed sf (Signal.occurrences ev))` is an event
     again. Uses constant stack. *)
  val runTimed : ('a, 'b) sf -> (real * 'a) list -> (real * 'b) list

  (* ---- stateless building blocks ---- *)

  val arr      : ('a -> 'b) -> ('a, 'b) sf      (* apply a pure function *)
  val identity : ('a, 'a) sf
  val constant : 'b -> ('a, 'b) sf

  (* ---- composition ---- *)

  (* Serial: feed the left one's output to the right one, in the same
     step. `compose` is a synonym. *)
  val >>>     : ('a, 'b) sf * ('b, 'c) sf -> ('a, 'c) sf
  val compose : ('a, 'b) sf * ('b, 'c) sf -> ('a, 'c) sf

  (* Run on one half of a pair and pass the other half through. *)
  val first  : ('a, 'b) sf -> ('a * 'c, 'b * 'c) sf
  val second : ('a, 'b) sf -> ('c * 'a, 'c * 'b) sf

  (* Fan out: both see the same input; outputs are paired. The left one
     is stepped first. `fanout` is a synonym. *)
  val &&&    : ('a, 'b) sf * ('a, 'c) sf -> ('a, 'b * 'c) sf
  val fanout : ('a, 'b) sf * ('a, 'c) sf -> ('a, 'b * 'c) sf

  (* Side by side on the two halves of a pair; left stepped first. *)
  val parallel : ('a, 'b) sf * ('c, 'd) sf -> ('a * 'c, 'b * 'd) sf

  (* ---- state ---- *)

  (* Fold the inputs: the output is the state AFTER the current input, as
     `Signal.accumE` emits and `Signal.foldp` holds. *)
  val accum : ('a * 's -> 's) -> 's -> ('a, 's) sf

  (* A Mealy machine: (input, state) to (new state, output). *)
  val mealy : ('a * 's -> 's * 'b) -> 's -> ('a, 'b) sf

  (* The general stateful block, which also sees the elapsed time:
     (elapsed, input, state) to (new state, output). *)
  val stateful : (real * 'a * 's -> 's * 'b) -> 's -> ('a, 'b) sf

  (* Remember the latest `SOME` input; `init` until the first one. *)
  val holdSF : 'a -> ('a option, 'a) sf

  (* Close a loop: the inner function receives, next to each input, the
     state it produced on the PREVIOUS step (`init` on the first). *)
  val feedback : 's -> ('a * 's, 'b * 's) sf -> ('a, 'b) sf

  (* Running integral of the input by the trapezoid rule: each step adds
     `dt * ((previous input + input) / 2.0)`, evaluated in that order; the
     first step has no previous input and adds `dt * input`. Only `+`, `*`
     and `/` on reals are used, so the output has the same bits wherever
     each operation is rounded by itself. A compiler that fuses the product
     and the sum into one multiply-add rounds once instead of twice, and
     the last bits of a total can then differ. *)
  val integralSF : (real, real) sf

  (* ---- switching ---- *)

  (* Run the first function, which outputs a value and an optional switch
     request. On `SOME c` the function `k c` takes over for good: with
     `switchSF` it starts at once, stepped with elapsed time 0.0 on the
     same input, and ITS output is the output of that step; with
     `dSwitchSF` (delayed) the old function's output is used for that step
     and `k c` starts on the next one. *)
  val switchSF  : ('a, 'b * 'c option) sf -> ('c -> ('a, 'b) sf) -> ('a, 'b) sf
  val dSwitchSF : ('a, 'b * 'c option) sf -> ('c -> ('a, 'b) sf) -> ('a, 'b) sf
end
