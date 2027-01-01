(* More tests for sml-signal: edge cases of the original combinators, the
   left-limit samplers, timed traces, the wider event vocabulary, the state
   machines, and online stepping with SignalFn.

   All expected values are worked out by hand or by an independent
   brute-force computation written here. Times are compared exactly with
   `Real.==`; no real is ever printed. *)

structure MoreTests =
struct
  open Harness
  open Signal

  (* ---- comparison helpers ---- *)

  fun sameTimes (xs : real list, ys : real list) =
    List.length xs = List.length ys andalso ListPair.all Real.== (xs, ys)

  fun sameOcc eq (xs : (real * 'a) list, ys : (real * 'a) list) =
    List.length xs = List.length ys
    andalso ListPair.all (fn ((t, x), (u, y)) => Real.== (t, u) andalso eq (x, y))
                         (xs, ys)

  fun sameE (a : int event, b : int event) =
    sameOcc (op =) (occurrences a, occurrences b)

  fun checkTimes name (expected, actual) = check name (sameTimes (expected, actual))
  fun checkOcc name (expected : (real * int) list, actual : int event) =
    check name (sameOcc (op =) (expected, occurrences actual))
  fun checkTrace name (expected : (real * int) list, actual : (real * int) list) =
    check name (sameOcc (op =) (expected, actual))

  val nan = Math.sqrt ~1.0

  (* real constants used in arithmetic are read through refs (the code
     generator of Poly/ML 5.7.1, which CI uses, is fragile when real
     literals are inlined into small functions) *)
  val tenthR = ref 0.1
  val zeroR = ref 0.0
  fun tenths k = !zeroR + Real.fromInt k * !tenthR
  val inf = Real.posInf
  val ninf = Real.negInf

  fun payloads e = List.map #2 (occurrences e)

  (* "raises exactly this exception", by name *)
  fun raisesNamed expected thunk =
    ((ignore (thunk ()); "no exception") handle e => exnName e) = expected

  val clicks = fromList [(1.0, ()), (2.0, ()), (3.0, ())]
  val counter = foldp (fn ((), n) => n + 1) 0 clicks

  (* ================================================================ *)
  (* Edge cases of the original combinators                            *)
  (* ================================================================ *)

  fun edgeTests () =
    let
      val () = section "edges: simultaneous occurrences"
      val ties = fromList [(1.0, 1), (1.0, 2), (2.0, 4), (1.0, 3)]
      val digits = foldp (fn (x, acc) => acc * 10 + x) 0 ties
      val () = checkInt "foldp folds every tie before the step is visible"
                 (123, sampleAt digits 1.0)
      val () = checkInt "foldp after the later instant" (1234, sampleAt digits 2.0)
      val () = checkInt "foldp before the tied instant" (0, sampleAt digits 0.999)
      val () = checkTimes "foldp breaks list a tied instant once"
                 ([1.0, 2.0], breaks digits)
      val () = checkIntList "runUntil shows one step per instant"
                 ([0, 123, 1234], runUntil 5.0 digits)
      val h = hold 0 ties
      val () = checkInt "hold keeps the last of several ties" (3, sampleAt h 1.0)
      val () = checkInt "hold after the later instant" (4, sampleAt h 2.5)
      val () = checkIntList "accumE emits once per tied occurrence"
                 ([1, 12, 123, 1234],
                  payloads (accumE (fn (x, acc) => acc * 10 + x) 0 ties))

      val () = section "edges: never"
      val none : int event = never
      val () = checkInt "foldp over never is constant"
                 (7, sampleAt (foldp (fn (x, a) => a + x) 7 none) 3.0)
      val () = checkTimes "foldp over never has no breaks"
                 ([], breaks (foldp (fn (x, a) => a + x) 7 none))
      val () = checkIntList "runUntil of foldp over never" ([7],
                 runUntil 9.0 (foldp (fn (x, a) => a + x) 7 none))
      val () = checkInt "hold over never is the initial value"
                 (5, sampleAt (hold 5 none) ~3.0)
      val () = checkInt "accumE over never is empty"
                 (0, countE (accumE (fn (x, a) => a + x) 0 none))
      val () = checkInt "snapshot over never is empty"
                 (0, countE (snapshot counter none))
      val () = checkInt "tag over never is empty" (0, countE (tag counter none))
      val () = checkInt "gate over never is empty"
                 (0, countE (gate (const true) none))
      val e3 = fromList [(1.0, 10), (2.0, 20), (2.0, 21)]
      val () = checkOcc "merge (never, e) is e"
                 ([(1.0, 10), (2.0, 20), (2.0, 21)], merge (never, e3))
      val () = checkOcc "merge (e, never) is e"
                 ([(1.0, 10), (2.0, 20), (2.0, 21)], merge (e3, never))
      val () = checkInt "merge (never, never) is empty"
                 (0, countE (merge (none, none)))

      val () = section "edges: exact times"
      val left  = fromList [(1.0, 1), (3.0, 3)]
      val right = fromList [(1.0, 100), (2.0, 200)]
      val () = checkOcc "merge times and payloads, exactly"
                 ([(1.0, 1), (1.0, 100), (2.0, 200), (3.0, 3)], merge (left, right))
      val () = checkOcc "accumE keeps times exactly"
                 ([(0.25, 1), (0.5, 3), (1.0E10, 6)],
                  accumE (fn (x, a) => a + x) 0
                    (fromList [(1.0E10, 3), (0.25, 1), (0.5, 2)]))
      val () = checkOcc "fromList orders infinities"
                 ([(ninf, 1), (0.0, 2), (inf, 3)],
                  fromList [(inf, 3), (ninf, 1), (0.0, 2)])
      val () = checkOcc "fromList treats -0.0 and 0.0 as one instant (stable)"
                 ([(0.0, 1), (0.0, 2), (0.0, 3)],
                  fromList [(0.0, 1), (~0.0, 2), (0.0, 3)])
      val () = checkTimes "const has no breaks" ([], breaks (const 1))
      val () = checkTimes "foldp breaks are the event times"
                 ([1.0, 2.0, 3.0], breaks counter)
      val () = checkTimes "combine breaks are the union"
                 ([0.5, 1.0, 2.0, 2.5, 3.0],
                  breaks (combine (op +) counter
                            (hold 0 (fromList [(0.5, 1), (2.0, 2), (2.5, 3)]))))

      val () = section "edges: breaks of switcher and switch"
      val late = hold 0 (fromList [(4.0, 40), (6.0, 60)])
      val sw = switcher counter (fromList [(2.5, late)])
      val () = checkTimes "switcher breaks: switch time and every candidate's"
                 ([1.0, 2.0, 2.5, 3.0, 4.0, 6.0], breaks sw)
      val () = checkIntList "switcher trace" ([0, 1, 2, 0, 0, 40, 60], runUntil 9.0 sw)
      val sw2 = switch (hold counter (fromList [(2.5, late)]))
      val () = checkTimes "switch breaks equal switcher's"
                 (breaks sw, breaks sw2)
      val () = checkIntList "switch trace equals switcher's"
                 (runUntil 9.0 sw, runUntil 9.0 sw2)
      val () = checkTimes "switch (const s) has the breaks of s"
                 ([1.0, 2.0, 3.0], breaks (switch (const counter)))
      val twice = switcher (const 1)
                    (fromList [(2.0, const 2), (2.0, const 3), (5.0, const 4)])
      val () = checkInt "simultaneous switches: the last one wins"
                 (3, sampleAt twice 2.0)
      val () = checkTimes "simultaneous switches: one break"
                 ([2.0, 5.0], breaks twice)
      val () = checkInt "switcher sampled at NaN uses the initial signal"
                 (1, sampleAt twice nan)
      val () = checkInt "foldp sampled at NaN is the initial value"
                 (0, sampleAt counter nan)
      val () = checkInt "foldp sampled at +inf is the final value"
                 (3, sampleAt counter inf)
      val () = checkInt "foldp sampled at -inf is the initial value"
                 (0, sampleAt counter ninf)

      val () = section "edges: runUntil"
      val atZero = foldp (fn ((), n) => n + 1) 0 (fromList [(0.0, ()), (1.0, ())])
      val () = checkIntList "an occurrence at 0.0 is folded into the first sample"
                 ([1, 2], runUntil 5.0 atZero)
      val () = checkIntList "runUntil with a NaN bound is just the start"
                 ([0], runUntil nan counter)
      val () = checkIntList "runUntil to +inf takes every break"
                 ([0, 1, 2, 3], runUntil inf counter)

      val () = section "edges: snapshot / tag / gate at a step"
      val () = checkIntList "snapshot at the stepping instant sees the new value"
                 ([1, 2, 3], List.map (#2 o #2) (occurrences (snapshot counter clicks)))
      val () = checkIntList "tag at the stepping instant sees the new value"
                 ([1, 2, 3], payloads (tag counter clicks))
      val openAt2 = hold false (fromList [(2.0, true), (3.0, false)])
      val pings = fromList [(1.0, 1), (2.0, 2), (2.5, 25), (3.0, 3)]
      val () = checkIntList "gate at the stepping instant uses the new value"
                 ([2, 25], payloads (gate openAt2 pings))
    in
      ()
    end

  (* ================================================================ *)
  (* Left limits                                                       *)
  (* ================================================================ *)

  fun leftLimitTests () =
    let
      val () = section "sampleBefore"
      val () = checkInt "const" (7, sampleBefore (const 7) 1.0)
      val () = checkInt "foldp at a break: the state before it"
                 (1, sampleBefore counter 2.0)
      val () = checkInt "foldp at the first break: the initial value"
                 (0, sampleBefore counter 1.0)
      val () = checkInt "foldp between breaks equals sampleAt"
                 (2, sampleBefore counter 2.5)
      val () = checkInt "foldp before everything" (0, sampleBefore counter ~5.0)
      val () = checkInt "foldp at +inf" (3, sampleBefore counter inf)
      val () = checkInt "foldp at -inf" (0, sampleBefore counter ninf)
      val () = checkInt "foldp at NaN is the initial value"
                 (0, sampleBefore counter nan)
      val atInf = hold 0 (fromList [(inf, 9)])
      val () = checkInt "a step at +inf is visible at +inf" (9, sampleAt atInf inf)
      val () = checkInt "and not just before it" (0, sampleBefore atInf inf)
      val ties = foldp (fn (x, acc) => acc * 10 + x) 0
                   (fromList [(1.0, 1), (1.0, 2), (2.0, 3)])
      val () = checkInt "ties: the left limit skips the whole instant"
                 (0, sampleBefore ties 1.0)
      val () = checkInt "ties: later instant sees all of them"
                 (12, sampleBefore ties 2.0)
      val () = checkInt "map applies to the left limit"
                 (10, sampleBefore (map (fn n => n * 10) counter) 2.0)
      val other = hold 100 (fromList [(2.0, 200), (2.5, 300)])
      val () = checkInt "combine: both operands' left limits"
                 (101, sampleBefore (combine (op +) counter other) 2.0)
      val () = checkInt "combine: only one operand steps here"
                 (202, sampleBefore (combine (op +) counter other) 2.5)
      val () = checkInt "lift2" (101, sampleBefore (lift2 (op +) counter other) 2.0)
      val () = checkInt "lift3"
                 (1101, sampleBefore
                          (lift3 (fn (a, b, c) => a + b + c) counter other (const 1000))
                          2.0)
      val fs = hold (fn x => x + 1) (fromList [(2.0, fn x => x * 50)])
      val () = checkInt "apply: old function, old argument"
                 (2, sampleBefore (apply fs counter) 2.0)
      val () = checkInt "apply: at the instant, new function and argument"
                 (100, sampleAt (apply fs counter) 2.0)

      val () = section "sampleBefore through switching"
      val late = hold 50 (fromList [(2.0, 60), (4.0, 70)])
      val sw = switcher counter (fromList [(2.0, late)])
      val () = checkInt "switcher at the switch: value of the new signal"
                 (60, sampleAt sw 2.0)
      val () = checkInt "switcher before the switch: old signal's left limit"
                 (1, sampleBefore sw 2.0)
      val () = checkInt "switcher before a later break of the new signal"
                 (60, sampleBefore sw 4.0)
      val () = checkInt "switcher well before" (0, sampleBefore sw 0.5)
      val sw2 = switch (hold counter (fromList [(2.0, late)]))
      val () = checkInt "switch before the switch" (1, sampleBefore sw2 2.0)
      val () = checkInt "switch at the switch" (60, sampleAt sw2 2.0)
      val () = checkInt "switch before a later inner break" (60, sampleBefore sw2 4.0)
      val () = checkInt "switch (const s)" (2, sampleBefore (switch (const counter)) 3.0)

      val () = section "snapshotBefore / tagBefore / gateBefore"
      val () = checkIntList "snapshot sees the count after each click"
                 ([1, 2, 3], List.map (#2 o #2) (occurrences (snapshot counter clicks)))
      val () = checkIntList "snapshotBefore sees the count before each click"
                 ([0, 1, 2],
                  List.map (#2 o #2) (occurrences (snapshotBefore counter clicks)))
      val pings = fromList [(0.5, 5), (2.0, 20), (2.5, 25), (9.0, 90)]
      val snap = snapshotBefore counter pings
      val () = checkIntList "snapshotBefore keeps payloads"
                 ([5, 20, 25, 90], List.map (#1 o #2) (occurrences snap))
      val () = checkIntList "snapshotBefore values" ([0, 1, 2, 3],
                 List.map (#2 o #2) (occurrences snap))
      val () = checkTimes "snapshotBefore keeps times"
                 ([0.5, 2.0, 2.5, 9.0], List.map #1 (occurrences snap))
      val () = checkOcc "tagBefore"
                 ([(0.5, 0), (2.0, 1), (2.5, 2), (9.0, 3)], tagBefore counter pings)
      val openAt2 = hold false (fromList [(2.0, true), (2.5, false)])
      val () = checkIntList "gate uses the value at the instant"
                 ([20], payloads (gate openAt2 pings))
      val () = checkIntList "gateBefore uses the value before the instant"
                 ([25], payloads (gateBefore openAt2 pings))
      val () = checkInt "the ...Before functions over never are empty"
                 (0, countE (snapshotBefore counter (never : int event))
                     + countE (tagBefore counter (never : int event))
                     + countE (gateBefore openAt2 (never : int event)))
    in
      ()
    end

  (* ================================================================ *)
  (* Constructors, traces, signal -> event                             *)
  (* ================================================================ *)

  fun traceTests () =
    let
      val () = section "fromFunction / time / steps"
      val sq = fromFunction (fn t => Real.floor (t * t))
      val () = checkInt "fromFunction samples the function" (6, sampleAt sq 2.5)
      val () = checkInt "fromFunction left limit is the function too"
                 (6, sampleBefore sq 2.5)
      val () = checkTimes "fromFunction has no breaks" ([], breaks sq)
      val () = check "time at 2.5 is 2.5" (Real.== (sampleAt time 2.5, 2.5))
      val () = check "time at -inf" (Real.== (sampleAt time ninf, ninf))
      val () = checkTimes "time has no breaks" ([], breaks time)
      (* a continuous part plus a jump: 2 * t + count, all exact in binary *)
      val ramp = combine (fn (t, n) => Real.round (t + t) + n) time counter
      val () = checkInt "continuous + step, at the jump" (6, sampleAt ramp 2.0)
      val () = checkInt "continuous + step, just before the jump"
                 (5, sampleBefore ramp 2.0)
      val st = steps 10 [(3.0, 30), (1.0, 11), (1.0, 12)]
      val () = checkInt "steps before the first instant" (10, sampleAt st 0.0)
      val () = checkInt "steps: last of equal instants wins" (12, sampleAt st 1.0)
      val () = checkInt "steps after the last" (30, sampleAt st 3.5)
      val () = checkTimes "steps breaks" ([1.0, 3.0], breaks st)
      val () = checkIntList "steps with no entries is constant"
                 ([4], runUntil 9.0 (steps 4 []))
      val () = check "steps rejects NaN with InvalidTime"
                 (raisesNamed "InvalidTime" (fn () => steps 0 [(nan, 1)]))

      val () = section "trace"
      val () = checkTrace "trace over the whole run"
                 ([(0.0, 0), (1.0, 1), (2.0, 2), (3.0, 3)], trace (0.0, 5.0) counter)
      val () = checkTrace "trace starts with the value at the start instant"
                 ([(1.5, 1), (2.0, 2), (3.0, 3)], trace (1.5, 5.0) counter)
      val () = checkTrace "a break exactly at the start is not repeated"
                 ([(2.0, 2), (3.0, 3)], trace (2.0, 3.0) counter)
      val () = checkTrace "a break exactly at the end is included"
                 ([(0.5, 0), (1.0, 1), (2.0, 2)], trace (0.5, 2.0) counter)
      val () = checkTrace "negative start" ([(~3.0, 0), (1.0, 1)],
                 trace (~3.0, 1.5) counter)
      val () = checkTrace "start = end" ([(2.5, 2)], trace (2.5, 2.5) counter)
      val () = checkTrace "end before start is empty" ([], trace (3.0, 1.0) counter)
      val () = checkTrace "NaN start is empty" ([], trace (nan, 1.0) counter)
      val () = checkTrace "NaN end is empty" ([], trace (0.0, nan) counter)
      val () = checkTrace "infinite range"
                 ([(ninf, 0), (1.0, 1), (2.0, 2), (3.0, 3)], trace (ninf, inf) counter)
      val () = checkTrace "trace of a constant" ([(0.0, 8)], trace (0.0, 9.0) (const 8))
      val () = checkIntList "runUntil is the values of trace from 0.0"
                 (runUntil 2.5 counter, List.map #2 (trace (0.0, 2.5) counter))

      val () = section "sampleOn"
      val () = checkTrace "sampleOn keeps list order and repeats"
                 ([(3.0, 3), (0.0, 0), (1.0, 1), (1.0, 1), (2.5, 2)],
                  sampleOn [3.0, 0.0, 1.0, 1.0, 2.5] counter)
      val () = checkTrace "sampleOn [] is empty" ([], sampleOn [] counter)
      val () = checkIntList "sampleOn a function of time"
                 ([0, 2, 6], List.map #2 (sampleOn [0.5, 1.5, 2.5]
                                            (fromFunction (fn t => Real.floor (t * t)))))

      val () = section "sampleEvery"
      val grid = sampleEvery { from = 0.0, step = 0.1, until = 1.0 } time
      val () = checkInt "0.0 to 1.0 by 0.1 is 11 instants" (11, List.length grid)
      (* `from` is 0.0 here, so adding it changes nothing and the instants are
         the same bits whether or not the platform fuses `from + k * step` *)
      val () = check "instant k is from + k * step, exactly"
                 (List.all (fn x => x)
                    (List.tabulate (11, fn k =>
                       Real.== (#1 (List.nth (grid, k)), tenths k))))
      (* repeated addition drifts: eight additions of 0.1 do not give 0.8 *)
      val drift = List.foldl (fn (_, a) => a + !tenthR) (!zeroR) [1, 2, 3, 4, 5, 6, 7, 8]
      val () = check "repeated addition would have drifted at k = 8"
                 (not (Real.== (drift, 0.8)))
      val () = check "the grid has not" (Real.== (#1 (List.nth (grid, 8)), 0.8))
      (* with another start the last bit depends on that, so use a tolerance *)
      val offGrid = sampleEvery { from = ~0.3, step = 0.1, until = 1.05 } time
      val () = checkInt "-0.3 to 1.05 by 0.1 is 14 instants" (14, List.length offGrid)
      val () = check "a grid from -0.3 by 0.1, to within rounding"
                 (#2 (List.foldl (fn ((t, _), (k, ok)) =>
                        (k + 1, ok andalso Real.abs (t - tenths (k - 3)) < 1.0E~12))
                        (0, true) offGrid))
      val () = checkInt "3 * 0.1 is above 0.3, so until = 0.3 stops at 0.2"
                 (3, List.length (sampleEvery { from = 0.0, step = 0.1,
                                                until = 0.3 } counter))
      val () = check "the sampled value is the instant (time signal)"
                 (List.all (fn (t, v) => Real.== (t, v)) grid)
      val () = checkTrace "sampleEvery over a step signal"
                 ([(0.5, 0), (1.25, 1), (2.0, 2), (2.75, 2), (3.5, 3)],
                  sampleEvery { from = 0.5, step = 0.75, until = 3.5 } counter)
      val () = checkTrace "until short of the next instant"
                 ([(0.5, 0), (1.25, 1)],
                  sampleEvery { from = 0.5, step = 0.75, until = 1.9 } counter)
      val () = checkTrace "from = until is one sample" ([(2.0, 2)],
                 sampleEvery { from = 2.0, step = 1.0, until = 2.0 } counter)
      val () = checkTrace "until < from is empty" ([],
                 sampleEvery { from = 2.0, step = 1.0, until = 1.0 } counter)
      val () = checkTrace "negative times"
                 ([(~1.0, 0), (0.0, 0), (1.0, 1)],
                  sampleEvery { from = ~1.0, step = 1.0, until = 1.5 } counter)
      fun bad r = raisesNamed "InvalidStep" (fn () => sampleEvery r counter)
      val () = check "step 0.0 raises InvalidStep"
                 (bad { from = 0.0, step = 0.0, until = 1.0 })
      val () = check "negative step raises InvalidStep"
                 (bad { from = 0.0, step = ~1.0, until = 1.0 })
      val () = check "NaN step raises InvalidStep"
                 (bad { from = 0.0, step = nan, until = 1.0 })
      val () = check "infinite step raises InvalidStep"
                 (bad { from = 0.0, step = inf, until = 1.0 })
      val () = check "NaN from raises InvalidStep"
                 (bad { from = nan, step = 1.0, until = 1.0 })
      val () = check "infinite until raises InvalidStep"
                 (bad { from = 0.0, step = 1.0, until = inf })
      val () = check "infinite from raises InvalidStep"
                 (bad { from = ninf, step = 1.0, until = 0.0 })
      val () = check "a grid of 2^30 instants or more raises InvalidStep"
                 (bad { from = 0.0, step = 1.0, until = 1073741824.0 })
      val () = check "a step too small for the range raises InvalidStep"
                 (bad { from = 0.0, step = 1.0E~300, until = 1.0 })
      val () = check "a range too wide to subtract raises InvalidStep"
                 (bad { from = ~1.0E308, step = 1.0, until = 1.0E308 })
      val () = check "InvalidStep is raised even when until < from"
                 (bad { from = 2.0, step = 0.0, until = 1.0 })
      (* (-0.8 - -1.0) / 0.1 rounds to just under 2, yet -1.0 + 2 * 0.1 is
         exactly -0.8 *)
      val () = checkInt "a quotient that rounds down does not lose the last instant"
                 (3, List.length (sampleEvery { from = ~1.0, step = 0.1,
                                                until = ~0.8 } counter))
      (* a step below the resolution of the times cannot loop for long *)
      val () = checkInt "step below the time resolution: at most one extra"
                 (2, List.length (sampleEvery { from = 1.0E20, step = 1.0,
                                                until = 1.0E20 } counter))

      val () = section "updates / changesBy / dropRepeatsBy"
      val () = checkOcc "updates: the value at each break"
                 ([(1.0, 1), (2.0, 2), (3.0, 3)], updates counter)
      val () = checkInt "updates of a constant is empty" (0, countE (updates (const 1)))
      val level = hold 5 (fromList [(1.0, 5), (2.0, 6), (3.0, 6), (4.0, 5)])
      val () = checkOcc "updates keeps breaks where nothing changed"
                 ([(1.0, 5), (2.0, 6), (3.0, 6), (4.0, 5)], updates level)
      val () = checkOcc "changesBy keeps only real changes"
                 ([(2.0, 6), (4.0, 5)], changesBy (op =) level)
      val () = checkOcc "changesBy with a never-equal test is updates"
                 ([(1.0, 5), (2.0, 6), (3.0, 6), (4.0, 5)],
                  changesBy (fn _ => false) level)
      val () = checkInt "changesBy with an always-equal test is empty"
                 (0, countE (changesBy (fn _ => true) level))
      val seen = ref []
      val _ = changesBy (fn p => (seen := p :: !seen; false)) level
      val () = check "changesBy passes (value before, value at)"
                 (List.rev (!seen) = [(5, 5), (5, 6), (6, 6), (6, 5)])
      val quiet = dropRepeatsBy (op =) level
      val () = checkTimes "dropRepeatsBy removes breaks without a change"
                 ([2.0, 4.0], breaks quiet)
      val () = checkIntList "dropRepeatsBy leaves samples alone"
                 (List.map #2 (sampleOn [0.0, 1.0, 2.0, 3.0, 4.0, 9.0] level),
                  List.map #2 (sampleOn [0.0, 1.0, 2.0, 3.0, 4.0, 9.0] quiet))
      val () = checkIntList "dropRepeatsBy leaves left limits alone"
                 ([5, 5, 6, 6], List.map (sampleBefore quiet) [1.0, 2.0, 3.0, 4.0])
      val () = checkIntList "runUntil after dropRepeatsBy shows changes only"
                 ([5, 6, 5], runUntil 9.0 quiet)
      val parity = map (fn n => n mod 2) (foldp (fn (x, a) => a + x) 0
                     (fromList [(1.0, 2), (2.0, 1), (3.0, 4), (4.0, 3)]))
      val () = checkOcc "changesBy on a mapped signal"
                 ([(2.0, 1), (4.0, 0)], changesBy (op =) parity)
      val () = checkTimes "dropRepeatsBy on a mapped signal"
                 ([2.0, 4.0], breaks (dropRepeatsBy (op =) parity))
    in
      ()
    end

  (* ================================================================ *)
  (* Event queries and structural combinators                          *)
  (* ================================================================ *)

  fun eventTests () =
    let
      val none : int event = never
      val e = fromList [(1.0, 10), (2.0, 20), (2.0, 21), (3.0, 30), (5.0, 50)]
      val all = [(1.0, 10), (2.0, 20), (2.0, 21), (3.0, 30), (5.0, 50)]

      val () = section "event queries"
      val () = checkBool "isEmptyE never" (true, isEmptyE none)
      val () = checkBool "isEmptyE of a stream" (false, isEmptyE e)
      val () = checkBool "isEmptyE after filtering everything out"
                 (true, isEmptyE (filterE (fn _ => false) e))
      val () = check "firstE" (case firstE e of
                                 SOME (t, 10) => Real.== (t, 1.0) | _ => false)
      val () = check "lastE" (case lastE e of
                                SOME (t, 50) => Real.== (t, 5.0) | _ => false)
      val () = check "firstE never" (not (isSome (firstE none)))
      val () = check "lastE never" (not (isSome (lastE none)))
      val tie = fromList [(4.0, 1), (4.0, 2)]
      val () = check "firstE / lastE among ties follow stream order"
                 (Option.map #2 (firstE tie) = SOME 1
                  andalso Option.map #2 (lastE tie) = SOME 2)
      val () = checkTimes "timesE repeats tied instants"
                 ([1.0, 2.0, 2.0, 3.0, 5.0], timesE e)
      val () = checkTimes "timesE never" ([], timesE none)

      val () = section "takeE / dropE"
      val () = checkOcc "takeE 2" ([(1.0, 10), (2.0, 20)], takeE 2 e)
      val () = checkOcc "dropE 2" ([(2.0, 21), (3.0, 30), (5.0, 50)], dropE 2 e)
      val () = checkOcc "takeE 0" ([], takeE 0 e)
      val () = checkOcc "dropE 0" (all, dropE 0 e)
      val () = checkOcc "takeE negative takes nothing" ([], takeE ~3 e)
      val () = checkOcc "dropE negative drops nothing" (all, dropE ~3 e)
      val () = checkOcc "takeE past the end" (all, takeE 99 e)
      val () = checkOcc "dropE past the end" ([], dropE 99 e)
      val () = checkOcc "takeE the exact length" (all, takeE 5 e)
      val () = checkOcc "dropE the exact length" ([], dropE 5 e)
      val big = ref (valOf Int.maxInt)
      val small = ref (valOf Int.minInt)
      val () = checkOcc "takeE maxInt" (all, takeE (!big) e)
      val () = checkOcc "dropE maxInt" ([], dropE (!big) e)
      val () = checkOcc "takeE minInt" ([], takeE (!small) e)
      val () = checkOcc "dropE minInt" (all, dropE (!small) e)
      val () = checkOcc "takeE on never" ([], takeE 3 none)
      val () = checkOcc "dropE on never" ([], dropE 3 none)

      val () = section "takeWhileE / dropWhileE"
      val () = checkOcc "takeWhileE" ([(1.0, 10), (2.0, 20)],
                 takeWhileE (fn x => x mod 10 = 0) e)
      val () = checkOcc "dropWhileE" ([(2.0, 21), (3.0, 30), (5.0, 50)],
                 dropWhileE (fn x => x mod 10 = 0) e)
      val () = checkOcc "takeWhileE always" (all, takeWhileE (fn _ => true) e)
      val () = checkOcc "takeWhileE never true" ([], takeWhileE (fn _ => false) e)
      val () = checkOcc "dropWhileE always" ([], dropWhileE (fn _ => true) e)
      val () = checkOcc "dropWhileE never true" (all, dropWhileE (fn _ => false) e)
      val calls = ref 0
      val _ = takeWhileE (fn x => (calls := !calls + 1; x < 20)) e
      val () = checkInt "takeWhileE stops testing at the first failure" (2, !calls)

      val () = section "filterMapE / partitionE"
      val () = checkOcc "filterMapE keeps and transforms"
                 ([(1.0, 1), (2.0, 2), (3.0, 3), (5.0, 5)],
                  filterMapE (fn x => if x mod 10 = 0 then SOME (x div 10) else NONE) e)
      val () = checkOcc "filterMapE all NONE" ([], filterMapE (fn _ => NONE : int option) e)
      val () = checkStringList "filterMapE may change the payload type"
                 (["10", "30", "50"],
                  payloads (filterMapE (fn x => if x = 20 orelse x = 21 then NONE
                                                else SOME (Int.toString x)) e))
      val (evens, odds) = partitionE (fn x => x mod 2 = 0) e
      val () = checkOcc "partitionE: satisfying"
                 ([(1.0, 10), (2.0, 20), (3.0, 30), (5.0, 50)], evens)
      val () = checkOcc "partitionE: the rest" ([(2.0, 21)], odds)
      val () = checkOcc "merging the two parts gives the stream back"
                 (all, merge (partitionE (fn x => x <> 21) e))
      val (p0, p1) = partitionE (fn _ => true) none
      val () = checkInt "partitionE never" (0, countE p0 + countE p1)

      val () = section "mergeAll"
      val a = fromList [(1.0, 1), (3.0, 3)]
      val b = fromList [(1.0, 100), (2.0, 200)]
      val c = fromList [(1.0, 1000), (3.0, 3000), (4.0, 4000)]
      val () = checkOcc "mergeAll [] is never" ([], mergeAll [])
      val () = checkOcc "mergeAll [a] is a" ([(1.0, 1), (3.0, 3)], mergeAll [a])
      val () = checkOcc "mergeAll of three: earlier streams first on ties"
                 ([(1.0, 1), (1.0, 100), (1.0, 1000), (2.0, 200), (3.0, 3),
                   (3.0, 3000), (4.0, 4000)], mergeAll [a, b, c])
      val () = check "mergeAll [a, b, c] = merge (merge (a, b), c)"
                 (sameE (mergeAll [a, b, c], merge (merge (a, b), c)))
      val () = check "mergeAll of five, odd count, with empties"
                 (sameE (mergeAll [c, never, b, a, never],
                         merge (merge (merge (c, never), b), merge (a, never))))

      val () = section "unionWith"
      val () = checkOcc "unionWith adds simultaneous occurrences"
                 ([(1.0, 101), (2.0, 200), (3.0, 3)], unionWith (op +) (a, b))
      val () = checkOcc "unionWith passes (left, right)"
                 ([(1.0, 1 - 100), (2.0, 200), (3.0, 3)], unionWith (op -) (a, b))
      val () = checkOcc "unionWith with never" ([(1.0, 1), (3.0, 3)],
                 unionWith (op +) (a, never))
      val () = checkOcc "unionWith of never and never" ([],
                 unionWith (op +) (none, none))
      val () = checkOcc "unionWith folds ties inside one stream, in order"
                 ([(1.0, 10), (2.0, 2021), (3.0, 30), (5.0, 50)],
                  unionWith (fn (x, y) => x * 100 + y) (e, never))
      val () = checkOcc "unionWith: left's ties, then right's"
                 ([(2.0, ((20 * 100 + 21) * 100 + 7) * 100 + 8)],
                  unionWith (fn (x, y) => x * 100 + y)
                    (fromList [(2.0, 20), (2.0, 21)], fromList [(2.0, 7), (2.0, 8)]))

      val () = section "collectE / withTime"
      val groups = occurrences (collectE e)
      val () = checkTimes "collectE: one occurrence per instant"
                 ([1.0, 2.0, 3.0, 5.0], List.map #1 groups)
      val () = check "collectE: payloads in stream order"
                 (List.map #2 groups = [[10], [20, 21], [30], [50]])
      val () = checkInt "collectE never" (0, countE (collectE none))
      val () = check "collectE of one instant"
                 (List.map #2 (occurrences (collectE (fromList [(7.0, 1), (7.0, 2), (7.0, 3)])))
                  = [[1, 2, 3]])
      val () = check "withTime pairs payloads with their times"
                 (sameOcc (fn ((t, x), (u, y)) => Real.== (t, u) andalso x = y)
                    ([(1.0, (1.0, 10)), (2.0, (2.0, 20)), (2.0, (2.0, 21)),
                      (3.0, (3.0, 30)), (5.0, (5.0, 50))], occurrences (withTime e)))

      val () = section "sliceE"
      val () = checkOcc "sliceE includes both ends"
                 ([(2.0, 20), (2.0, 21), (3.0, 30)], sliceE (2.0, 3.0) e)
      val () = checkOcc "sliceE strictly inside" ([(3.0, 30)], sliceE (2.5, 4.5) e)
      val () = checkOcc "sliceE of one instant" ([(2.0, 20), (2.0, 21)], sliceE (2.0, 2.0) e)
      val () = checkOcc "sliceE outside is empty" ([], sliceE (6.0, 9.0) e)
      val () = checkOcc "sliceE with reversed bounds is empty" ([], sliceE (3.0, 2.0) e)
      val () = checkOcc "sliceE with a NaN bound is empty" ([], sliceE (nan, 9.0) e)
      val () = checkOcc "sliceE with the other NaN bound is empty" ([], sliceE (0.0, nan) e)
      val () = checkOcc "sliceE over everything" (all, sliceE (ninf, inf) e)
      val () = checkOcc "sliceE keeps an occurrence at +inf"
                 ([(inf, 1)], sliceE (0.0, inf) (fromList [(inf, 1), (~1.0, 0)]))

      val () = section "zipWithE"
      val xs = fromList [(1.0, 1), (2.0, 2), (2.0, 3), (4.0, 4)]
      val ys = fromList [(0.5, 5), (2.0, 20), (2.0, 30), (2.0, 40), (4.0, 40), (9.0, 9)]
      val () = checkOcc "zipWithE pairs equal instants, i-th with i-th"
                 ([(2.0, 22), (2.0, 33), (4.0, 44)], zipWithE (op +) (xs, ys))
      val () = checkOcc "zipWithE passes (left, right)"
                 ([(2.0, 2 - 20), (2.0, 3 - 30), (4.0, 4 - 40)], zipWithE (op -) (xs, ys))
      val () = checkOcc "zipWithE with never on the right" ([], zipWithE (op +) (xs, never))
      val () = checkOcc "zipWithE with never on the left" ([], zipWithE (op +) (never, xs))
      val () = checkOcc "zipWithE with no common instant" ([],
                 zipWithE (op +) (xs, fromList [(3.0, 1), (5.0, 2)]))
      val () = checkStringList "zipWithE may mix payload types"
                 (["a1", "b4"],
                  payloads (zipWithE (fn (s, n) => s ^ Int.toString n)
                              (fromList [(1.0, "a"), (4.0, "b")], xs)))
    in
      ()
    end

  (* ================================================================ *)
  (* State machines over events                                        *)
  (* ================================================================ *)

  fun machineTests () =
    let
      val () = section "mapAccumE"
      (* a numbered log: the output is built from the state BEFORE the input *)
      val words = fromList [(1.0, "a"), (2.0, "b"), (2.0, "c"), (4.0, "d")]
      val (numbered, count) =
        mapAccumE (fn (w, n) => (n + 1, Int.toString n ^ w)) 0 words
      val () = checkStringList "outputs see the state before their input"
                 (["0a", "1b", "2c", "3d"], payloads numbered)
      val () = checkTimes "outputs keep the input times"
                 ([1.0, 2.0, 2.0, 4.0], timesE numbered)
      val () = checkIntList "the state signal after each instant"
                 ([0, 1, 3, 4], runUntil 9.0 count)
      val () = checkTimes "the state signal breaks once per instant"
                 ([1.0, 2.0, 4.0], breaks count)
      val () = checkInt "state at a tied instant: after both" (3, sampleAt count 2.0)
      val () = checkInt "state before a tied instant" (1, sampleBefore count 2.0)
      val () = checkInt "state before anything" (0, sampleAt count 0.0)
      val calls = ref 0
      val (out2, st2) =
        mapAccumE (fn (x, s) => (calls := !calls + 1; (s + x, s))) 100
          (fromList [(1.0, 1), (2.0, 2), (3.0, 3)])
      val _ = (sampleAt st2 1.0, sampleAt st2 2.0, sampleAt st2 3.0, runUntil 5.0 st2)
      val () = checkInt "the function runs once per occurrence, however often sampled"
                 (3, !calls)
      val () = checkOcc "outputs: running state before each input"
                 ([(1.0, 100), (2.0, 101), (3.0, 103)], out2)
      val () = checkIntList "final state trace" ([100, 101, 103, 106], runUntil 5.0 st2)
      val (o3, s3) = mapAccumE (fn (x : int, s : int) => (s + x, x)) 9 never
      val () = checkInt "mapAccumE over never: no output" (0, countE o3)
      val () = checkIntList "mapAccumE over never: constant state" ([9], runUntil 5.0 s3)

      val zeros = fromList [(0.0, 1), (~0.0, 2)]
      fun positiveZero s =
        case breaks s of [b] => Real.== (b, 0.0) andalso not (Real.signBit b) | _ => false
      val () = check "a tie of 0.0 and -0.0 breaks at the first of them, as in foldp"
                 (positiveZero (hold 0 zeros) andalso positiveZero (holdIndexed 0 zeros)
                  andalso positiveZero (#2 (mapAccumE (fn (x, _) => (x, ())) 0 zeros)))

      val () = section "mealyE"
      (* a turnstile: coins unlock, pushes pass only when unlocked *)
      datatype input = Coin | Push
      val inputs = fromList [(1.0, Push), (2.0, Coin), (3.0, Push), (4.0, Push),
                             (5.0, Coin), (5.0, Coin), (6.0, Push)]
      val turnstile =
        mealyE (fn (Coin, false) => (true, NONE)
                 | (Coin, true)  => (true, SOME "refund")
                 | (Push, true)  => (false, SOME "pass")
                 | (Push, false) => (false, SOME "blocked")) false inputs
      val () = checkStringList "mealyE outputs"
                 (["blocked", "pass", "blocked", "refund", "pass"], payloads turnstile)
      val () = checkTimes "mealyE output times" ([1.0, 3.0, 4.0, 5.0, 6.0], timesE turnstile)
      val () = checkInt "mealyE over never"
                 (0, countE (mealyE (fn (x : int, s : int) => (s, SOME x)) 0 never))
      val () = checkInt "mealyE that never speaks"
                 (0, countE (mealyE (fn (_ : input, s : int) => (s + 1, NONE : int option))
                               0 inputs))
      (* a debouncer written as a machine: emit a value only when it changes *)
      val readings = fromList [(1.0, 5), (2.0, 5), (3.0, 7), (4.0, 7), (5.0, 5)]
      val () = checkOcc "mealyE as change detector"
                 ([(1.0, 5), (3.0, 7), (5.0, 5)],
                  mealyE (fn (x, last) => (SOME x, if last = SOME x then NONE else SOME x))
                    NONE readings)

      val () = section "switchE"
      val ea = fromList [(1.0, 1), (2.0, 2), (3.0, 3), (4.0, 4)]
      val eb = fromList [(1.5, 15), (2.0, 20), (3.0, 30), (3.5, 35), (9.0, 90)]
      val ec = fromList [(0.0, 100), (3.0, 300), (8.0, 800)]
      val () = checkOcc "switchE of a constant signal is its stream"
                 ([(1.0, 1), (2.0, 2), (3.0, 3), (4.0, 4)], switchE (const ea))
      val sel = hold ea (fromList [(2.0, eb), (3.0, ec)])
      val () = checkOcc "switchE takes each stream while it is held"
                 ([(1.0, 1), (2.0, 20), (3.0, 300), (8.0, 800)], switchE sel)
      val () = checkOcc "switchE back and forth"
                 ([(1.0, 1), (1.5, 15), (2.0, 20), (3.0, 3), (4.0, 4)],
                  switchE (hold ea (fromList [(1.25, eb), (2.5, ea)])))
      val () = checkOcc "switchE with simultaneous switches: the last holds"
                 ([(1.0, 1), (3.0, 300), (8.0, 800)],
                  switchE (hold ea (fromList [(2.0, eb), (2.0, ec)])))
      val () = checkOcc "switchE holding never for a while"
                 ([(1.0, 1), (4.0, 4)],
                  switchE (hold ea (fromList [(1.5, never), (3.5, ea)])))
      val () = checkOcc "switchE of never" ([], switchE (const (never : int event)))
      val () = checkOcc "switchE keeps occurrences at the infinities"
                 ([(ninf, 1), (inf, 2)],
                  switchE (hold (fromList [(ninf, 1), (inf, 7)])
                             (fromList [(5.0, fromList [(inf, 2), (0.0, 9)])])))
      (* an outer signal that is undefined before its first break *)
      val streams = [ea, eb]
      val picked = map (fn i => List.nth (streams, i))
                     (hold ~1 (fromList [(1.5, 0), (2.5, 1)]))
      val () = checkOcc "switchE: nothing before an undefined start"
                 ([(2.0, 2), (3.0, 30), (3.5, 35), (9.0, 90)], switchE picked)
      (* whatever the first sample raises is dropped, as documented *)
      fun undefined ex =
        map (fn i => if i < 0 then raise ex else ea) (hold ~1 (fromList [(2.5, 0)]))
      val () = check "switchE: any exception before the first break is dropped"
                 (List.all (fn ex => sameOcc (op =) ([(3.0, 3), (4.0, 4)],
                                                     occurrences (switchE (undefined ex))))
                    [Div, Overflow, Fail "user"])
      val () = checkOcc "switchE over a function that cannot take -inf is empty" ([],
                 switchE (map (fn t => if Real.floor t >= 0 then ea else never) time))
      (* gating through switchE agrees with gate *)
      val on = hold false (fromList [(1.5, true), (3.0, false)])
      val () = check "switchE over (if on then e else never) = gate on e"
                 (sameE (switchE (map (fn b => if b then eb else never) on), gate on eb))
    in
      ()
    end

  fun runAll () =
    ( edgeTests ()
    ; leftLimitTests ()
    ; traceTests ()
    ; eventTests ()
    ; machineTests () )
end
