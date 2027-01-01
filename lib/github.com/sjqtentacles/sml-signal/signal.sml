(* signal.sml

   Implementation of `signature SIGNAL`.

   Representation:
     - `'a signal` is a sampling function `real -> 'a` paired with the sorted,
       de-duplicated list of instants at which the value may change ("breaks").
       Keeping the breaks lets `runUntil` produce a deterministic step trace
       without ever consulting a clock. A second sampling function, `before`,
       gives the left limit (the value just before an instant); it is only
       called by the `...Before` functions, `dropRepeatsBy` and `changesBy`.
     - `'a event` is a list of `(time, payload)` occurrences kept sorted by time
       with a stable tie-break (earlier list position wins). Every constructor
       and combinator preserves that invariant, so internal code may assume the
       list is sorted. *)

structure Signal :> SIGNAL =
struct

  type 'a signal = { at : real -> 'a, before : real -> 'a, breaks : real list }
  type 'a event  = (real * 'a) list

  exception InvalidTime
  exception InvalidStep

  (* ---- sorted-unique union of two break lists ---- *)
  fun mergeBreaks (xs, ys) =
    let
      fun go ([], bs) = bs
        | go (as_, []) = as_
        | go (a :: as_, b :: bs) =
            if Real.< (a, b) then a :: go (as_, b :: bs)
            else if Real.> (a, b) then b :: go (a :: as_, bs)
            else a :: go (as_, bs)        (* equal: keep a single copy *)
    in go (xs, ys) end

  (* ---- signals ---- *)
  fun const x = { at = fn _ => x, before = fn _ => x, breaks = [] }

  fun map f (s : 'a signal) : 'b signal =
    { at = fn t => f (#at s t)
    , before = fn t => f (#before s t)
    , breaks = #breaks s }

  fun combine f (a : 'a signal) (b : 'b signal) : 'c signal =
    { at = fn t => f (#at a t, #at b t)
    , before = fn t => f (#before a t, #before b t)
    , breaks = mergeBreaks (#breaks a, #breaks b) }

  fun sampleAt (s : 'a signal) t = #at s t
  fun breaks (s : 'a signal) = #breaks s

  (* ---- events ---- *)
  val never = []
  fun mapE f xs = List.map (fn (t, x) => (t, f x)) xs
  fun filterE p xs = List.filter (fn (_, x) => p x) xs
  fun countE xs = List.length xs
  fun occurrences xs = xs

  (* Stable merge by time: on a tie the left operand's occurrence comes first. *)
  fun merge (xs, ys) =
    let
      fun go ([], bs) = bs
        | go (as_, []) = as_
        | go ((x as (tx, _)) :: xs', (y as (ty, _)) :: ys') =
            if Real.<= (tx, ty) then x :: go (xs', y :: ys')
            else y :: go (x :: xs', ys')
    in go (xs, ys) end

  (* Stable top-down mergesort by time (contiguous halves preserve order).
     This is the only way times enter an event, so rejecting NaN here keeps
     every event totally ordered. *)
  fun fromList xs =
    let
      val () = if List.exists (fn (t, _) => Real.isNan t) xs
               then raise InvalidTime else ()
      fun sort lst =
        let val n = List.length lst
        in
          if n <= 1 then lst
          else
            let
              val half = n div 2
              val l = List.take (lst, half)
              val r = List.drop (lst, half)
            in merge (sort l, sort r) end
        end
    in sort xs end

  (* Drop consecutive duplicate times (input already sorted ascending). *)
  fun dedup [] = []
    | dedup [x] = [x]
    | dedup (x :: y :: rest) =
        if Real.== (x, y) then dedup (y :: rest) else x :: dedup (y :: rest)

  (* Incremental foldp: precompute the running accumulator at each unique
     occurrence time once, then a sample is a search for the last break <= t.
     This avoids re-folding the whole event list on every `sampleAt` while
     producing byte-identical results (breaks and values) to the naive fold. *)
  fun foldp f init ev =
    let
      (* steps : (time, accAfterThisTime) list, one entry per UNIQUE time, in
         ascending time order. For ties at the same time we fold every
         occurrence (in stream order) before recording the step. *)
      val steps =
        let
          fun build (acc, []) = []
            | build (acc, (t, x) :: rest) =
                let
                  (* fold all occurrences sharing this exact time t *)
                  fun same (acc, (t', y) :: more) =
                        if Real.== (t', t)
                        then same (f (y, acc), more)
                        else (acc, (t', y) :: more)
                    | same (acc, []) = (acc, [])
                  val (acc', rest') = same (f (x, acc), rest)
                in
                  (t, acc') :: build (acc', rest')
                end
        in
          build (init, ev)
        end

      (* value at t: last step whose time <= t, else init *)
      fun at t =
        let
          fun go (best, []) = best
            | go (best, (tt, v) :: more) =
                if Real.<= (tt, t) then go (v, more) else best
        in
          go (init, steps)
        end

      (* just before t: last step whose time < t, else init *)
      fun leftAt t =
        let
          fun go (best, []) = best
            | go (best, (tt, v) :: more) =
                if Real.< (tt, t) then go (v, more) else best
        in
          go (init, steps)
        end
    in
      { at = at, before = leftAt, breaks = List.map #1 steps }
    end

  (* hold/stepper: keep the most recent occurrence's payload (no folding). *)
  fun hold init ev = foldp (fn (x, _) => x) init ev
  val stepper = hold

  (* ---- event <-> signal interaction ---- *)

  fun snapshot (s : 'b signal) (ev : 'a event) : ('a * 'b) event =
    List.map (fn (t, x) => (t, (x, #at s t))) ev

  fun tag (s : 'b signal) (ev : 'a event) : 'b event =
    List.map (fn (t, _) => (t, #at s t)) ev

  fun gate (s : bool signal) (ev : 'a event) : 'a event =
    List.filter (fn (t, _) => #at s t) ev

  (* accumE/scanlE: emit the post-occurrence state as a new event each time. *)
  fun accumE f init ev =
    let
      fun go (_, []) = []
        | go (acc, (t, x) :: rest) =
            let val acc' = f (x, acc)
            in (t, acc') :: go (acc', rest) end
    in
      go (init, ev)
    end
  val scanlE = accumE

  (* ---- dynamic switching ---- *)

  (* switcher: a `hold`-like signal over signals. At time t, find the latest
     switch occurrence whose time <= t and sample that signal; before any
     switch, use `init`. Breaks include the switch times plus the breaks of
     every candidate signal (a safe over-approximation that keeps `runUntil`
     deterministic). *)
  fun switcher (init : 'a signal) (ev : 'a signal event) : 'a signal =
    let
      fun activeAt t =
        let
          fun go (best, []) = best
            | go (best, (tt, sg) :: more) =
                if Real.<= (tt, t) then go (sg, more) else best
        in
          go (init, ev)
        end
      (* the signal active just before t: the latest switch strictly before
         it (among simultaneous switches, the last in order) *)
      fun activeBefore t =
        let
          fun go (best, []) = best
            | go (best, (tt, sg) :: more) =
                if Real.< (tt, t) then go (sg, more) else best
        in
          go (init, ev)
        end
      val switchTimes = List.map #1 ev
      val innerBreaks =
        List.foldl (fn ((_, sg), acc) => mergeBreaks (#breaks sg, acc))
          (#breaks init) ev
    in
      { at = fn t => #at (activeAt t) t
      , before = fn t => #before (activeBefore t) t
      , breaks = mergeBreaks (dedup switchTimes, innerBreaks) }
    end

  (* switch: flatten a signal-of-signals. The candidate inner signals are the
     one held before the first outer break and the one held from each outer
     break on; breaks are unioned over all of them, as in `switcher`. An outer
     signal that raises at one of those instants adds no inner breaks there; the
     exception still reaches whoever samples that instant. *)
  fun switch (ss : 'a signal signal) : 'a signal =
    let
      fun breaksAt t = #breaks (#at ss t) handle _ => []
      val innerBreaks =
        List.foldl (fn (t, acc) => mergeBreaks (breaksAt t, acc))
          (breaksAt Real.negInf) (#breaks ss)
    in
      { at = fn t => #at (#at ss t) t
      , before = fn t => #before (#before ss t) t
      , breaks = mergeBreaks (#breaks ss, innerBreaks) }
    end

  (* ---- applicative lifting ---- *)

  fun lift2 f a b = combine f a b

  fun lift3 f (a : 'a signal) (b : 'b signal) (c : 'c signal) : 'd signal =
    { at = fn t => f (#at a t, #at b t, #at c t)
    , before = fn t => f (#before a t, #before b t, #before c t)
    , breaks = mergeBreaks (#breaks a, mergeBreaks (#breaks b, #breaks c)) }

  fun apply (sf : ('a -> 'b) signal) (sx : 'a signal) : 'b signal =
    { at = fn t => (#at sf t) (#at sx t)
    , before = fn t => (#before sf t) (#before sx t)
    , breaks = mergeBreaks (#breaks sf, #breaks sx) }

  fun runUntil tMax (s : 's signal) =
    if tMax < 0.0 then []
    else
      let
        val within =
          List.filter (fn t => t > 0.0 andalso Real.<= (t, tMax)) (#breaks s)
      in
        List.map (#at s) (0.0 :: within)
      end

  (* ================================================================== *)
  (* Additions. Everything below is new; nothing above calls into it.    *)
  (* ================================================================== *)

  (* In-order map / filter / mapPartial with constant stack. *)
  fun mapT f xs =
    let fun go ([], acc) = List.rev acc
          | go (x :: r, acc) = go (r, f x :: acc)
    in go (xs, []) end

  fun filterT p xs =
    let fun go ([], acc) = List.rev acc
          | go (x :: r, acc) = go (r, if p x then x :: acc else acc)
    in go (xs, []) end

  (* ---- left limits ---- *)

  fun sampleBefore (s : 'a signal) t = #before s t

  fun snapshotBefore (s : 'b signal) (ev : 'a event) : ('a * 'b) event =
    mapT (fn (t, x) => (t, (x, #before s t))) ev

  fun tagBefore (s : 'b signal) (ev : 'a event) : 'b event =
    mapT (fn (t, _) => (t, #before s t)) ev

  fun gateBefore (s : bool signal) (ev : 'a event) : 'a event =
    filterT (fn (t, _) => #before s t) ev

  (* ---- indexed step signals ----

     `foldp` and `switcher` keep their steps in a list and scan it from the
     front on every sample. The `...Indexed` constructors put the steps in a
     vector, once, when the signal is built, and bisect it: about log2 n
     comparisons per sample for n steps, wherever the sample falls. *)

  (* The number of leading entries of `v` with time <= t (countLe) or < t
     (countLt). Times ascend, repeats allowed, none is NaN; a NaN `t` makes
     every comparison false, so the count is 0. Entries below lo qualify;
     the one at hi does not, or hi is the length. *)
  fun countLe (v : (real * 'a) vector, t : real) =
    let
      fun go (lo, hi) =
        if lo >= hi then lo
        else
          let val mid = lo + (hi - lo) div 2
          in
            if Real.<= (#1 (Vector.sub (v, mid)), t) then go (mid + 1, hi)
            else go (lo, mid)
          end
    in go (0, Vector.length v) end

  fun countLt (v : (real * 'a) vector, t : real) =
    let
      fun go (lo, hi) =
        if lo >= hi then lo
        else
          let val mid = lo + (hi - lo) div 2
          in
            if Real.< (#1 (Vector.sub (v, mid)), t) then go (mid + 1, hi)
            else go (lo, mid)
          end
    in go (0, Vector.length v) end

  (* the payload of the k-th entry counting from 1, or `init` for k = 0 *)
  fun entry (init, v : (real * 'a) vector, k) =
    if k = 0 then init else #2 (Vector.sub (v, k - 1))

  (* The step function that is `init` before the first step and the k-th
     value from the k-th time on. `stepsR` is in DESCENDING time order, one
     entry per distinct time. *)
  fun indexedSteps (init : 's, stepsR : (real * 's) list) : 's signal =
    let val v = Vector.fromList (List.rev stepsR)
    in
      { at = fn t => entry (init, v, countLe (v, t))
      , before = fn t => entry (init, v, countLt (v, t))
      , breaks = List.rev (List.map #1 stepsR) }
    end

  (* Push the state `st` reached at time `t` onto a descending step list. A
     step at an equal time is replaced but keeps its own time, as in `foldp`
     (it matters for 0.0 and -0.0). *)
  fun pushStep (t, st, stepsR) =
    case stepsR of
      (t0, _) :: older =>
        if Real.== (t0, t) then (t0, st) :: older else (t, st) :: stepsR
    | [] => [(t, st)]

  fun foldpIndexed f init (ev : 'a event) : 's signal =
    let
      fun go (_, [], stepsR) = stepsR
        | go (acc, (t, x) :: rest, stepsR) =
            let val acc' = f (x, acc)
            in go (acc', rest, pushStep (t, acc', stepsR)) end
    in
      indexedSteps (init, go (init, ev, []))
    end

  fun holdIndexed init ev = foldpIndexed (fn (x, _) => x) init ev

  (* `mergeBreaks` with constant stack *)
  fun unionBreaks (xs : real list, ys : real list) =
    let
      fun go ([], bs, acc) = List.revAppend (acc, bs)
        | go (as_, [], acc) = List.revAppend (acc, as_)
        | go (l as (a :: as_), r as (b :: bs), acc) =
            if Real.< (a, b) then go (as_, r, a :: acc)
            else if Real.> (a, b) then go (l, bs, b :: acc)
            else go (as_, bs, a :: acc)
    in go (xs, ys, []) end

  (* As `switcher`, breaks included. The candidates' break lists are united
     in a balanced way, by a stack of (rank, union of 2^rank lists) with the
     latest candidate on top, so N breaks over k switches cost O(N log k)
     and only O(log k) partial unions are alive at once. On equal instants
     `switcher` keeps the switch time, else the latest candidate's break;
     the argument order of each union here does the same. *)
  fun switcherIndexed (init : 'a signal) (ev : 'a signal event) : 'a signal =
    let
      val v = Vector.fromList ev
      fun push (rank : int, bs, (rank', older) :: stack) =
            if rank = rank' then push (rank + 1, unionBreaks (bs, older), stack)
            else (rank, bs) :: (rank', older) :: stack
        | push (rank, bs, []) = [(rank, bs)]
      val stack =
        List.foldl (fn ((_, sg), st) => push (0, #breaks sg, st))
          [(0, #breaks init)] ev
      val innerBreaks =
        List.foldl (fn ((_, older), acc) => unionBreaks (acc, older)) [] stack
      (* distinct switch times; like `dedup`, the last of a tie is kept *)
      fun times ([], acc) = List.rev acc
        | times ((t, _) :: rest, last :: acc) =
            times (rest, if Real.== (last, t) then t :: acc else t :: last :: acc)
        | times ((t, _) :: rest, []) = times (rest, [t])
    in
      { at = fn t => #at (entry (init, v, countLe (v, t))) t
      , before = fn t => #before (entry (init, v, countLt (v, t))) t
      , breaks = unionBreaks (times (ev, []), innerBreaks) }
    end

  (* ---- more ways to build a signal ---- *)

  fun fromFunction (f : real -> 'a) : 'a signal =
    { at = f, before = f, breaks = [] }

  val time : real signal = fromFunction (fn t => t)

  fun steps init xs = holdIndexed init (fromList xs)

  fun dropRepeatsBy eq (s : 'a signal) : 'a signal =
    { at = #at s
    , before = #before s
    , breaks = filterT (fn b => not (eq (#before s b, #at s b))) (#breaks s) }

  (* ---- timed traces ---- *)

  fun trace (t0, t1) (s : 'a signal) =
    if Real.<= (t0, t1) then
      let
        val head = (t0, #at s t0)
        (* breaks are ascending, so the scan stops at the first one past t1 *)
        fun go ([], acc) = List.rev acc
          | go (b :: bs, acc) =
              if Real.> (b, t1) then List.rev acc
              else if Real.> (b, t0) then go (bs, (b, #at s b) :: acc)
              else go (bs, acc)
      in
        go (#breaks s, [head])
      end
    else []

  fun sampleOn ts (s : 'a signal) = mapT (fn t => (t, #at s t)) ts

  fun sampleEvery { from, step, until } (s : 'a signal) =
    if not (Real.isFinite from andalso Real.isFinite step
            andalso Real.isFinite until andalso step > 0.0)
    then raise InvalidStep
    else if until < from then []
    else
      let
        val span = (until - from) / step
        val () = if Real.isFinite span andalso span < 1073741824.0 then ()
                 else raise InvalidStep
        val kMax = Real.floor span + 1
        fun go (k, acc) =
          if k > kMax then List.rev acc
          else
            let val t = from + Real.fromInt k * step
            in
              if t <= until then go (k + 1, (t, #at s t) :: acc)
              else List.rev acc
            end
      in
        go (0, [])
      end

  (* ---- signal -> event ---- *)

  fun updates (s : 'a signal) : 'a event =
    mapT (fn b => (b, #at s b)) (#breaks s)

  fun changesBy eq (s : 'a signal) : 'a event =
    let
      fun go ([], acc) = List.rev acc
        | go (b :: bs, acc) =
            let val v = #at s b
            in go (bs, if eq (#before s b, v) then acc else (b, v) :: acc) end
    in
      go (#breaks s, [])
    end

  (* ---- event queries ---- *)

  fun isEmptyE [] = true
    | isEmptyE _ = false

  fun firstE [] = NONE
    | firstE (x :: _) = SOME x

  fun lastE [] = NONE
    | lastE [x] = SOME x
    | lastE (_ :: r) = lastE r

  fun timesE (xs : 'a event) = mapT #1 xs

  (* ---- structural event combinators ---- *)

  fun takeE n (xs : 'a event) : 'a event =
    let fun go (_, [], acc) = List.rev acc
          | go (k, x :: r, acc) =
              if k <= 0 then List.rev acc else go (k - 1, r, x :: acc)
    in go (n, xs, []) end

  fun dropE n (xs : 'a event) : 'a event =
    let fun go (_, []) = []
          | go (k, l as (_ :: r)) = if k <= 0 then l else go (k - 1, r)
    in go (n, xs) end

  fun takeWhileE p (xs : 'a event) : 'a event =
    let fun go ([], acc) = List.rev acc
          | go ((x as (_, v)) :: r, acc) =
              if p v then go (r, x :: acc) else List.rev acc
    in go (xs, []) end

  fun dropWhileE p (xs : 'a event) : 'a event =
    let fun go [] = []
          | go (l as ((_, v) :: r)) = if p v then go r else l
    in go xs end

  fun filterMapE f (xs : 'a event) : 'b event =
    let fun go ([], acc) = List.rev acc
          | go ((t, x) :: r, acc) =
              (case f x of
                 SOME y => go (r, (t, y) :: acc)
               | NONE => go (r, acc))
    in go (xs, []) end

  fun partitionE p (xs : 'a event) : 'a event * 'a event =
    let fun go ([], yes, no) = (List.rev yes, List.rev no)
          | go ((x as (_, v)) :: r, yes, no) =
              if p v then go (r, x :: yes, no) else go (r, yes, x :: no)
    in go (xs, [], []) end

  (* The stable merge of `merge`, with constant stack. *)
  fun mergeT (xs : 'a event, ys : 'a event) : 'a event =
    let
      fun go ([], bs, acc) = List.revAppend (acc, bs)
        | go (as_, [], acc) = List.revAppend (acc, as_)
        | go (l as ((x as (tx, _)) :: xs'), r as ((y as (ty, _)) :: ys'), acc) =
            if Real.<= (tx, ty) then go (xs', r, x :: acc)
            else go (l, ys', y :: acc)
    in go (xs, ys, []) end

  (* Balanced rounds of pairwise merges: O(N log k) for k streams holding N
     occurrences. Neighbours are merged left-before-right, so the result is
     the same as folding `merge` from the left. *)
  fun mergeAll (evs : 'a event list) : 'a event =
    let
      fun pairs ([], acc) = List.rev acc
        | pairs ([e], acc) = List.rev (e :: acc)
        | pairs (a :: b :: r, acc) = pairs (r, mergeT (a, b) :: acc)
      fun rounds [] = []
        | rounds [e] = e
        | rounds es = rounds (pairs (es, []))
    in rounds evs end

  (* Fold each run of equal-time occurrences of a sorted stream into one:
     `start` makes the accumulator from the run's first payload, `add`
     folds in each later one, `finish` turns it into the output payload. *)
  fun groupRuns (start, add, finish) (xs : 'a event) =
    let
      fun go ([], acc) = List.rev acc
        | go ((t, x) :: r, acc) =
            let
              fun same (a, (t', y) :: more) =
                    if Real.== (t', t) then same (add (a, y), more)
                    else (a, (t', y) :: more)
                | same (a, []) = (a, [])
              val (a, rest) = same (start x, r)
            in
              go (rest, (t, finish a) :: acc)
            end
    in go (xs, []) end

  fun unionWith f (a : 'a event, b : 'a event) : 'a event =
    groupRuns (fn x => x, f, fn x => x) (mergeT (a, b))

  fun collectE (xs : 'a event) : 'a list event =
    groupRuns (fn x => [x], fn (l, y) => y :: l, List.rev) xs

  fun withTime (xs : 'a event) : (real * 'a) event =
    mapT (fn (t, x) => (t, (t, x))) xs

  fun sliceE (t0, t1) (xs : 'a event) : 'a event =
    let
      fun go ([], acc) = List.rev acc
        | go ((x as (t, _)) :: r, acc) =
            if Real.> (t, t1) then List.rev acc
            else if Real.>= (t, t0) then go (r, x :: acc)
            else go (r, acc)
    in
      if Real.<= (t0, t1) then go (xs, []) else []
    end

  fun zipWithE f (xs : 'a event, ys : 'b event) : 'c event =
    let
      fun go ([], _, acc) = List.rev acc
        | go (_, [], acc) = List.rev acc
        | go (l as ((tx, x) :: xs'), r as ((ty, y) :: ys'), acc) =
            if Real.< (tx, ty) then go (xs', r, acc)
            else if Real.> (tx, ty) then go (l, ys', acc)
            else go (xs', ys', (tx, f (x, y)) :: acc)
    in go (xs, ys, []) end

  (* ---- state machines over events ---- *)

  fun mapAccumE f init (ev : 'a event) : 'b event * 's signal =
    let
      (* outs: one output per occurrence, reversed. stepsR: (time, state
         after the last occurrence at that time), reversed, one entry per
         distinct time. *)
      fun go (_, [], outs, stepsR) = (List.rev outs, stepsR)
        | go (st, (t, x) :: rest, outs, stepsR) =
            let
              val (st', y) = f (x, st)
            in
              go (st', rest, (t, y) :: outs, pushStep (t, st', stepsR))
            end
      val (outs, stepsR) = go (init, ev, [], [])
    in
      (outs, indexedSteps (init, stepsR))
    end

  fun mealyE f init (ev : 'a event) : 'b event =
    let
      fun go (_, [], acc) = List.rev acc
        | go (st, (t, x) :: rest, acc) =
            (case f (x, st) of
               (st', SOME y) => go (st', rest, (t, y) :: acc)
             | (st', NONE) => go (st', rest, acc))
    in
      go (init, ev, [])
    end

  fun switchE (se : 'a event signal) : 'a event =
    let
      (* push (reversed) the occurrences of `ev` with lo <= time < hi; an
         absent bound is no bound *)
      fun window (lo, hi, ev : 'a event, acc) =
        let
          fun early t = case lo of NONE => false | SOME l => Real.< (t, l)
          fun late t = case hi of NONE => false | SOME h => Real.>= (t, h)
          fun go ([], acc) = acc
            | go ((occ as (t, _)) :: r, acc) =
                if late t then acc
                else if early t then go (r, acc)
                else go (r, occ :: acc)
        in go (ev, acc) end
      fun segs (lo, ev, [], acc) = List.rev (window (lo, NONE, ev, acc))
        | segs (lo, ev, b :: bs, acc) =
            let val acc' = window (lo, SOME b, ev, acc)
            in segs (SOME b, #at se b, bs, acc') end
      val initial = #at se Real.negInf handle _ => []
    in
      segs (NONE, initial, #breaks se, [])
    end
end

(* ------------------------------------------------------------------ *)
(* SignalFn: online stepping. See `signature SIGNAL_FN` in signal.sig.

   Representation: a signal function is its own step function, returning
   the output and the continuation (the "transition function" encoding of
   Nilsson, Courtney and Peterson, "Functional reactive programming,
   continued", Haskell Workshop 2002). All state lives in closures. *)

structure SignalFn :> SIGNAL_FN =
struct
  datatype ('a, 'b) sf = SF of real * 'a -> 'b * ('a, 'b) sf

  fun step (SF f) input = f input

  fun run sf inputs =
    let
      fun go (_, [], acc) = List.rev acc
        | go (SF f, x :: rest, acc) =
            let val (y, sf') = f x
            in go (sf', rest, y :: acc) end
    in
      go (sf, inputs, [])
    end

  fun runTimed sf inputs =
    let
      fun go (_, _, [], acc) = List.rev acc
        | go (SF f, prev, (t, a) :: rest, acc) =
            let
              val dt =
                case prev of
                  NONE => 0.0
                | SOME p => if Real.== (t, p) then 0.0 else t - p
              val (b, sf') = f (dt, a)
            in
              go (sf', SOME t, rest, (t, b) :: acc)
            end
    in
      go (sf, NONE, inputs, [])
    end

  (* ---- stateless building blocks ---- *)

  fun arr f = SF (fn (_, a) => (f a, arr f))
  fun constant b = SF (fn _ => (b, constant b))

  (* ---- composition ---- *)

  fun compose (SF f, SF g) =
    SF (fn (dt, a) =>
          let
            val (b, f') = f (dt, a)
            val (c, g') = g (dt, b)
          in
            (c, compose (f', g'))
          end)

  fun first (SF f) =
    SF (fn (dt, (a, c)) =>
          let val (b, f') = f (dt, a)
          in ((b, c), first f') end)

  fun second (SF f) =
    SF (fn (dt, (c, a)) =>
          let val (b, f') = f (dt, a)
          in ((c, b), second f') end)

  fun fanout (SF f, SF g) =
    SF (fn (dt, a) =>
          let
            val (b, f') = f (dt, a)
            val (c, g') = g (dt, a)
          in
            ((b, c), fanout (f', g'))
          end)

  fun parallel (SF f, SF g) =
    SF (fn (dt, (a, c)) =>
          let
            val (b, f') = f (dt, a)
            val (d, g') = g (dt, c)
          in
            ((b, d), parallel (f', g'))
          end)

  (* ---- state ---- *)

  fun stateful f st =
    SF (fn (dt, a) =>
          let val (st', b) = f (dt, a, st)
          in (b, stateful f st') end)

  fun mealy f st =
    SF (fn (_, a) =>
          let val (st', b) = f (a, st)
          in (b, mealy f st') end)

  fun accum f st =
    SF (fn (_, a) =>
          let val st' = f (a, st)
          in (st', accum f st') end)

  fun holdSF init =
    SF (fn (_, x) =>
          let val v = case x of SOME y => y | NONE => init
          in (v, holdSF v) end)

  fun feedback st (SF f) =
    SF (fn (dt, a) =>
          let val ((b, st'), f') = f (dt, (a, st))
          in (b, feedback st' f') end)

  (* Trapezoid rule; see the signature for the exact operation order. The
     divisor is read through a ref that is never assigned: Poly/ML 5.7.1's
     code generator is fragile when a real literal is inlined into a small
     function. *)
  val two = ref 2.0
  fun integralFrom (total : real, prev : real option) =
    SF (fn (dt, x) =>
          let
            (* no (x + x) / 2.0 on the first step: it can overflow *)
            val mean = case prev of SOME p => (p + x) / !two | NONE => x
            val slice = dt * mean
            val total' = total + slice
          in
            (total', integralFrom (total', SOME x))
          end)

  val integralSF : (real, real) sf = integralFrom (0.0, NONE)

  (* ---- switching ---- *)

  fun switchSF (SF f) k =
    SF (fn (dt, a) =>
          case f (dt, a) of
            ((b, NONE), f') => (b, switchSF f' k)
          | ((_, SOME c), _) => step (k c) (0.0, a))

  fun dSwitchSF (SF f) k =
    SF (fn (dt, a) =>
          case f (dt, a) of
            ((b, NONE), f') => (b, dSwitchSF f' k)
          | ((b, SOME c), _) => (b, k c))

  val >>> = compose
  val &&& = fanout
  val identity = SF (fn (_, a) => (a, arr (fn x => x)))
end
