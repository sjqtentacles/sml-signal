(* Online stepping (SignalFn), law checks over generated streams, and
   large-input checks.

   The generated streams come from a fixed-seed linear congruential
   generator written here (x' = 1664525 x + 1013904223 mod 2^32, which has
   full period because the increment is odd and the multiplier is 1 mod 4),
   so every run and both compilers see the same cases.
   Each law is checked against an independent brute-force computation
   over `occurrences`, never against the function under test. *)

structure PropTests =
struct
  open Harness
  structure S = Signal
  structure F = SignalFn

  val nan = Math.sqrt ~1.0

  (* Real arithmetic with constants is kept in these few small functions,
     with the constants read through refs: the code generator of Poly/ML
     5.7.1 (which CI uses) is fragile when real literals are inlined into
     small functions. All of these values are exact in binary. *)
  val quarterR = ref 0.25
  val fourR = ref 4.0
  val oneR = ref 1.0
  val threeR = ref 3.0
  val twoTo30R = ref 1073741824.0
  val tenthR = ref 0.1
  val tinyR = ref 1.0E~9
  val hugeR = ref 1.0E308
  fun qs k = Real.fromInt k * !quarterR            (* k quarters *)
  fun hs k = qs (2 * k)                            (* k halves *)
  fun inQuarters r = Real.round (r * !fourR)       (* for exact multiples *)
  fun plusTiny (base, k) = base + Real.fromInt k / !twoTo30R   (* base + k * 2^-30 *)

  (* ---- generator ---- *)

  val seed = ref (0wx5EED1234 : Word32.word)
  fun rnd n =
    ( seed := Word32.+ (Word32.* (!seed, 0w1664525), 0w1013904223)
    ; Word32.toInt (Word32.>> (!seed, 0w16)) mod n )

  (* up to 12 occurrences on a half-unit grid in [-2.0, 7.5]: ties are
     common, and some times are negative *)
  fun genList () =
    List.tabulate (rnd 13, fn _ => (hs (rnd 20 - 4), rnd 100))
  fun genEvent () = S.fromList (genList ())

  (* instants to compare signals at: a quarter-unit grid that covers every
     generated time and the gaps between them, plus the infinities and NaN *)
  val probes =
    Real.negInf :: Real.posInf :: nan
    :: List.tabulate (50, fn i => qs (i - 12))

  fun sameTimes (xs : real list, ys : real list) =
    List.length xs = List.length ys andalso ListPair.all Real.== (xs, ys)
  fun sameOcc (xs : (real * int) list, ys : (real * int) list) =
    List.length xs = List.length ys
    andalso ListPair.all (fn ((t, x), (u, y)) => Real.== (t, u) andalso x = y) (xs, ys)
  fun sameE (a : int S.event, b : int S.event) =
    sameOcc (S.occurrences a, S.occurrences b)
  fun sameSamples (a : int S.signal, b : int S.signal) =
    List.all (fn t => S.sampleAt a t = S.sampleAt b t
                      andalso S.sampleBefore a t = S.sampleBefore b t) probes
  fun sameSig (a, b) = sameTimes (S.breaks a, S.breaks b) andalso sameSamples (a, b)

  (* as sameTimes, but 0.0 and -0.0 are different *)
  fun sameBits (xs : real list, ys : real list) =
    sameTimes (xs, ys)
    andalso ListPair.all (fn (x, y) => Real.signBit x = Real.signBit y) (xs, ys)

  (* a law holds on `n` generated cases *)
  fun forAll name n prop =
    let
      fun go (i, bad) = if i >= n then bad
                        else go (i + 1, if prop () then bad else bad + 1)
    in
      checkInt name (0, go (0, 0))
    end

  (* an order-sensitive fold step, so a wrong order cannot pass *)
  fun mix (x, acc) = (acc * 31 + x + 7) mod 1000003

  (* brute force: fold every occurrence with time <= t (or < t) *)
  fun bruteAt (e, init) t =
    List.foldl (fn ((u, x), acc) => if u <= t then mix (x, acc) else acc)
      init (S.occurrences e)
  fun bruteBefore (e, init) t =
    List.foldl (fn ((u, x), acc) => if u < t then mix (x, acc) else acc)
      init (S.occurrences e)

  (* distinct times of a sorted time list *)
  fun distinct [] = []
    | distinct [t] = [t]
    | distinct (t :: (r as (u :: _))) =
        if Real.== (t, u) then distinct r else t :: distinct r

  (* ================================================================ *)
  (* SignalFn                                                          *)
  (* ================================================================ *)

  fun sfTests () =
    let
      infix 1 >>>
      infix 3 &&&
      val op >>> = F.>>>
      val op &&& = F.&&&
      fun unit xs = List.map (fn x => (1.0, x)) xs

      val () = section "SignalFn: step / run / arr"
      val double = F.arr (fn x => x * 2)
      val (y, double') = F.step double (0.5, 21)
      val () = checkInt "step gives the output" (42, y)
      val () = checkInt "the continuation keeps working" (10, #1 (F.step double' (0.5, 5)))
      val () = checkIntList "run maps in order" ([2, 4, 6], F.run double (unit [1, 2, 3]))
      val () = checkIntList "run on no input" ([], F.run double [])
      val () = checkIntList "identity" ([1, 2, 3], F.run F.identity (unit [1, 2, 3]))
      val () = checkStringList "identity at another type"
                 (["a"], F.run F.identity (unit ["a"]))
      val () = checkIntList "constant" ([9, 9], F.run (F.constant 9) (unit ["a", "b"]))

      val () = section "SignalFn: composition"
      val inc = F.arr (fn x => x + 1)
      val () = checkIntList ">>> runs left then right"
                 ([4, 6], F.run (inc >>> double) (unit [1, 2]))
      val () = checkIntList "the other order differs"
                 ([3, 5], F.run (double >>> inc) (unit [1, 2]))
      val () = checkIntList "compose is >>>"
                 ([4, 6], F.run (F.compose (inc, double)) (unit [1, 2]))
      val () = check "first acts on the left half"
                 (F.run (F.first inc) (unit [(1, "a"), (2, "b")]) = [(2, "a"), (3, "b")])
      val () = check "second acts on the right half"
                 (F.run (F.second inc) (unit [("a", 1), ("b", 2)]) = [("a", 2), ("b", 3)])
      val () = check "&&& feeds both the same input"
                 (F.run (inc &&& double) (unit [1, 2, 3]) = [(2, 2), (3, 4), (4, 6)])
      val () = check "fanout is &&&"
                 (F.run (F.fanout (inc, double)) (unit [5]) = [(6, 10)])
      val () = check "parallel acts on both halves"
                 (F.run (F.parallel (inc, double)) (unit [(1, 10), (2, 20)])
                  = [(2, 20), (3, 40)])
      val order = ref []
      fun note tag = F.arr (fn x => (order := tag :: !order; x))
      val _ = F.run (note "l" &&& note "r") (unit [0])
      val _ = F.run (F.parallel (note "pl", note "pr")) (unit [(0, 0)])
      val () = checkStringList "&&& and parallel step the left one first"
                 (["l", "r", "pl", "pr"], List.rev (!order))

      val () = section "SignalFn: state"
      val sum = F.accum (fn (x, acc) => acc + x) 0
      val () = checkIntList "accum outputs the state after each input"
                 ([1, 3, 6, 10], F.run sum (unit [1, 2, 3, 4]))
      val (_, sum1) = F.step sum (1.0, 5)
      val (_, sum2) = F.step sum1 (1.0, 6)
      val () = checkInt "a signal function is a value: stepping does not mutate it"
                 (5, #1 (F.step sum (1.0, 5)))
      val () = checkInt "an old continuation can be resumed" (12, #1 (F.step sum1 (1.0, 7)))
      val () = checkInt "and a later one too" (18, #1 (F.step sum2 (1.0, 7)))
      val () = checkStringList "mealy outputs from the state before the input"
                 (["0a", "1b", "2c"],
                  F.run (F.mealy (fn (w, n) => (n + 1, Int.toString n ^ w)) 0)
                    (unit ["a", "b", "c"]))
      val () = check "first keeps the inner function's state between steps"
                 (F.run (F.first sum) (unit [(1, "a"), (2, "b"), (3, "c")])
                  = [(1, "a"), (3, "b"), (6, "c")])
      val () = check "second keeps the inner function's state between steps"
                 (F.run (F.second sum) (unit [("a", 1), ("b", 2), ("c", 3)])
                  = [("a", 1), ("b", 3), ("c", 6)])
      val () = check "parallel keeps both states"
                 (F.run (F.parallel (sum, sum)) (unit [(1, 10), (2, 20), (3, 30)])
                  = [(1, 10), (3, 30), (6, 60)])
      val () = check "&&& keeps both states"
                 (F.run (sum &&& (double >>> sum)) (unit [1, 2, 3])
                  = [(1, 2), (3, 6), (6, 12)])
      val () = checkIntList "accum after >>> sees transformed inputs"
                 ([2, 6, 12], F.run (double >>> sum) (unit [1, 2, 3]))
      val () = checkIntList "holdSF keeps the latest SOME"
                 ([0, 5, 5, 7, 7],
                  F.run (F.holdSF 0) (unit [NONE, SOME 5, NONE, SOME 7, NONE]))
      (* elapsed time in quarters, so every sum is exact *)
      val clock = F.stateful (fn (dt, (), t) => (t + dt, inQuarters (t + dt))) 0.0
      val () = checkIntList "stateful sees the elapsed time"
                 ([1, 3, 3, 11],
                  F.run clock [(0.25, ()), (0.5, ()), (0.0, ()), (2.0, ())])

      val () = section "SignalFn: feedback"
      (* the loop carries the previous output: a running sum built from arr *)
      val loopSum = F.feedback 0 (F.arr (fn (x, prev) => (prev + x, prev + x)))
      val () = checkIntList "feedback: running sum"
                 ([1, 3, 6, 10], F.run loopSum (unit [1, 2, 3, 4]))
      val delay1 = F.feedback ~1 (F.arr (fn (x, prev) => (prev, x)))
      val () = checkIntList "feedback: one-step delay"
                 ([~1, 10, 20], F.run delay1 (unit [10, 20, 30]))
      (* Fibonacci: the fed-back state is a pair *)
      val fib = F.feedback (0, 1) (F.arr (fn ((), (a, b)) => (a, (b, a + b))))
      val () = checkIntList "feedback: Fibonacci"
                 ([0, 1, 1, 2, 3, 5, 8, 13], F.run fib (unit [(), (), (), (), (), (), (), ()]))
      val nested = F.feedback 0 (F.first sum >>> F.arr (fn (s, prev) => (s + prev, s)))
      val () = checkIntList "feedback around a stateful inner function"
                 ([1, 4, 9, 16], F.run nested (unit [1, 2, 3, 4]))

      val () = section "SignalFn: integralSF"
      fun exact (expected, actual) =
        List.length expected = List.length actual
        andalso ListPair.all Real.== (expected, actual)
      val () = check "integral of a constant is value * time"
                 (exact ([1.5, 3.0, 6.0],
                         F.run F.integralSF [(0.5, 3.0), (0.5, 3.0), (1.0, 3.0)]))
      val () = check "trapezoids of a ramp are exact"
                 (exact ([0.0, 0.5, 2.0, 4.5],
                         F.run F.integralSF [(1.0, 0.0), (1.0, 1.0), (1.0, 2.0), (1.0, 3.0)]))
      val () = check "the first step has no earlier input: dt * input"
                 (exact ([8.0], F.run F.integralSF [(2.0, 4.0)]))
      val () = check "zero elapsed time adds nothing"
                 (exact ([0.0, 0.0, 2.5],
                         F.run F.integralSF [(0.0, 5.0), (0.0, 7.0), (0.5, 3.0)]))
      val () = check "uneven steps"
                 (exact ([0.5, 1.25, 7.25],
                         F.run F.integralSF [(0.25, 2.0), (0.25, 4.0), (2.0, 2.0)]))
      (* inputs whose products are NOT exact: the last bits depend on whether
         the platform fuses the product and the sum, so allow for that. With
         a = 1 + 2^-30 the second total is a * a - (1 + 2^-29): 0.0 when the
         product is rounded first, 2^-60 when it is not. *)
      fun near (expected, actual) = Real.abs (actual - expected) <= !tinyR
      val a = plusTiny (!oneR, 1)
      val c = ~(plusTiny (!oneR, 2))
      val () = check "inexact products: right to within rounding"
                 (case F.run F.integralSF [(!oneR, c), (a, plusTiny (!threeR, 4))] of
                    [x, y] => Real.== (x, c) andalso near (0.0, y)
                  | _ => false)
      (* the integral of t over [0, 10] in 100 steps of 0.1 is 50 *)
      val ramp = F.run F.integralSF
                   (List.tabulate (101, fn k =>
                      (if k = 0 then 0.0 else !tenthR, Real.fromInt k * !tenthR)))
      val () = check "integral of a ramp in steps of 0.1" (near (50.0, List.last ramp))
      (* (x + x) / 2.0 would overflow here *)
      val () = check "a first input near the largest real does not overflow"
                 (exact ([!hugeR], F.run F.integralSF [(!oneR, !hugeR)])
                  andalso exact ([~(!hugeR)], F.run F.integralSF [(!oneR, ~(!hugeR))]))

      val () = section "SignalFn: switching"
      (* add up the inputs; ask to switch once the total reaches 10 *)
      val watch = F.accum (fn (x, acc) => acc + x) 0
                  >>> F.arr (fn total => (total, if total >= 10 then SOME total else NONE))
      fun countdown from = F.accum (fn (_, n) => n - 1) from
      val inputs = unit [4, 5, 6, 1, 1, 1]
      val () = checkIntList "switchSF: the new function answers the switching step"
                 ([4, 9, 14, 13, 12, 11], F.run (F.switchSF watch countdown) inputs)
      val () = checkIntList "dSwitchSF: the old function answers it, the new one starts next"
                 ([4, 9, 15, 14, 13, 12], F.run (F.dSwitchSF watch countdown) inputs)
      val () = checkIntList "no request, no switch"
                 ([1, 2, 3], F.run (F.switchSF watch countdown) (unit [1, 1, 1]))
      val () = checkIntList "a switch on the very first step"
                 ([49, 48], F.run (F.switchSF watch countdown) (unit [50, 1]))
      val seenDt = F.stateful (fn (dt, _, ()) => ((), inQuarters dt)) ()
      val always = F.arr (fn () => (~1, SOME ()))
      val () = checkIntList "switchSF starts the new function with elapsed time 0.0"
                 ([0, 2, 3],
                  F.run (F.switchSF always (fn () => seenDt))
                    [(0.25, ()), (0.5, ()), (0.75, ())])
      val () = checkIntList "dSwitchSF: the new function sees the next real elapsed time"
                 ([~1, 2, 3],
                  F.run (F.dSwitchSF always (fn () => seenDt))
                    [(0.25, ()), (0.5, ()), (0.75, ())])
      (* the request's payload picks the continuation; later requests from
         the old function are gone with it *)
      val pick = F.arr (fn x => (x, if x < 0 then SOME (~x) else NONE))
      val () = checkIntList "the continuation is built from the request"
                 ([1, 2, ~900, ~1200, 1500],
                  F.run (F.switchSF pick (fn k => F.arr (fn x => x * k * 100)))
                    (unit [1, 2, ~3, ~4, 5]))

      val () = section "SignalFn: runTimed"
      val stamps = [(1.0, 1), (1.5, 2), (1.5, 3), (4.0, 4)]
      val dts = F.runTimed (F.stateful (fn (dt, _, ()) => ((), inQuarters dt)) ())
                  stamps
      val () = checkIntList "elapsed time: 0.0 first, differences after, 0.0 on a tie"
                 ([0, 2, 0, 10], List.map #2 dts)
      val () = check "runTimed keeps the timestamps"
                 (sameTimes ([1.0, 1.5, 1.5, 4.0], List.map #1 dts))
      val () = check "runTimed on no input" (null (F.runTimed F.identity ([] : (real * int) list)))
      val atInf = F.runTimed (F.stateful (fn (dt, _, ()) => ((), Real.== (dt, 0.0))) ())
                    [(Real.posInf, ()), (Real.posInf, ())]
      val () = check "two inputs at +inf are zero time apart, not NaN"
                 (List.map #2 atInf = [true, true])
      val ev = S.fromList [(3.0, 30), (1.0, 10), (2.0, 20), (2.0, 21)]
      val () = check "runTimed (accum f init) over occurrences is accumE f init"
                 (sameOcc (S.occurrences (S.accumE mix 5 ev),
                           F.runTimed (F.accum mix 5) (S.occurrences ev)))
    in
      ()
    end

  (* ================================================================ *)
  (* Laws over generated streams                                       *)
  (* ================================================================ *)

  fun genSignal () = S.foldp mix (rnd 50) (genEvent ())

  fun signalLaws () =
    let
      val () = section "laws: signals"
      val () = forAll "map with the identity changes nothing" 200 (fn () =>
        let val s = genSignal () in sameSig (S.map (fn x => x) s, s) end)
      val () = forAll "map f (map g s) = map (f o g) s" 200 (fn () =>
        let
          val s = genSignal ()
          fun f x = x * 3 + 1
          fun g x = x mod 17
        in sameSig (S.map f (S.map g s), S.map (f o g) s) end)
      val () = forAll "apply (const f) s = map f s" 200 (fn () =>
        let val s = genSignal () fun f x = x * 7 - 2
        in sameSig (S.apply (S.const f) s, S.map f s) end)
      val () = forAll "foldp = brute-force fold of the occurrences <= t" 300 (fn () =>
        let val e = genEvent () val init = rnd 50 val s = S.foldp mix init e
        in List.all (fn t => S.sampleAt s t = bruteAt (e, init) t) probes end)
      val () = forAll "sampleBefore (foldp) = brute-force fold of the occurrences < t" 300
        (fn () =>
        let val e = genEvent () val init = rnd 50 val s = S.foldp mix init e
        in List.all (fn t => S.sampleBefore s t = bruteBefore (e, init) t) probes end)
      (* staircases: every length from 1 up, so every shape of bisection *)
      fun stair n = S.steps 0 (List.tabulate (n, fn i => (Real.fromInt i, i + 1)))
      fun clamp (n, k) = if k < 0 then 0 else if k > n then n else k
      fun stairOk n =
        let
          val s = stair n
          val ts = List.tabulate (2 * n + 8, fn j => hs (j - 4))
        in
          List.all (fn t =>
            S.sampleAt s t = clamp (n, Real.floor t + 1)
            andalso S.sampleBefore s t = clamp (n, Real.ceil t)) ts
          andalso S.sampleAt s nan = 0 andalso S.sampleBefore s nan = 0
          andalso S.sampleAt s Real.posInf = n andalso S.sampleBefore s Real.posInf = n
          andalso S.sampleAt s Real.negInf = 0 andalso S.sampleBefore s Real.negInf = 0
        end
      val () = check "staircases of 1 to 140 steps, at and before, every half step"
                 (List.all stairOk (List.tabulate (140, fn i => i + 1)))
      val () = check "staircases of 1,000 and 4,097 steps"
                 (stairOk 1000 andalso stairOk 4097)
      fun genLong () =
        S.fromList (List.tabulate (20 + rnd 130, fn _ =>
          (qs (rnd 400 - 120), rnd 100)))
      val wide =
        nan :: Real.posInf :: Real.negInf
        :: List.tabulate (220, fn i => hs (i - 65))
      val () = forAll "long foldp, foldpIndexed = brute force, at and before" 60
        (fn () =>
        let
          val e = genLong () val init = rnd 50
          fun ok s =
            List.all (fn t => S.sampleAt s t = bruteAt (e, init) t
                              andalso S.sampleBefore s t = bruteBefore (e, init) t) wide
        in ok (S.foldp mix init e) andalso ok (S.foldpIndexed mix init e) end)
      val () = forAll "long switcher, switcherIndexed = brute force, at and before" 60
        (fn () =>
        let
          (* candidate k is the constant k; several switches may share an instant *)
          val sw = List.tabulate (20 + rnd 130, fn _ =>
                     (qs (rnd 400 - 120), rnd 1000))
          val ev = S.fromList sw
          fun last ok t =
            List.foldl (fn ((u, k), best) => if ok (u, t) then k else best) ~1
              (S.occurrences ev)
          fun ok s =
            List.all (fn t => S.sampleAt s t = last Real.<= t
                              andalso S.sampleBefore s t = last Real.< t) wide
        in
          ok (S.switcher (S.const ~1) (S.mapE S.const ev))
          andalso ok (S.switcherIndexed (S.const ~1) (S.mapE S.const ev))
        end)

      (* the indexed constructors against the originals, on streams where
         0.0 and -0.0 both occur: samples, left limits, and the very bits
         of the breaks *)
      fun genSigned () =
        S.fromList (List.tabulate (rnd 13, fn _ =>
          (case rnd 4 of 0 => 0.0 | 1 => ~0.0 | _ => hs (rnd 20 - 4), rnd 100)))
      fun identical (a, b) =
        sameBits (S.breaks a, S.breaks b) andalso sameSamples (a, b)
      val () = forAll "foldpIndexed = foldp, same calls in the same order" 300 (fn () =>
        let
          val e = genSigned () val init = rnd 50
          fun logged make =
            let val log = ref []
                val s = make (fn (x, acc) => (log := (x, acc) :: !log; mix (x, acc))) init e
            in (s, log) end
          val (a, la) = logged S.foldp
          val (b, lb) = logged S.foldpIndexed
        in identical (a, b) andalso !la = !lb end)
      val () = forAll "holdIndexed = hold" 300 (fn () =>
        let val e = genSigned () in identical (S.holdIndexed 3 e, S.hold 3 e) end)
      val () = forAll "switcherIndexed = switcher" 300 (fn () =>
        let
          val pool = Vector.tabulate (4, fn _ => S.foldp mix 1 (genSigned ()))
          fun pick k = Vector.sub (pool, k mod 4)
          val init = S.foldp mix 2 (genSigned ())
          val sw = S.mapE pick (genSigned ())
        in identical (S.switcherIndexed init sw, S.switcher init sw) end)
      val () = forAll "mapAccumE's state has foldp's breaks, bit for bit" 300 (fn () =>
        let val e = genSigned ()
        in identical (#2 (S.mapAccumE (fn (x, acc) => (mix (x, acc), ())) 5 e),
                      S.foldp mix 5 e) end)
      val () = forAll "foldp breaks = the distinct occurrence times" 200 (fn () =>
        let val e = genEvent ()
        in sameTimes (S.breaks (S.foldp mix 0 e), distinct (S.timesE e)) end)
      val () = forAll "hold = foldp that keeps the payload" 200 (fn () =>
        let val e = genEvent ()
        in sameSig (S.hold 3 e, S.foldp (fn (x, _) => x) 3 e) end)
      val () = forAll "steps init l = hold init (fromList l)" 200 (fn () =>
        let val l = genList () in sameSig (S.steps 3 l, S.hold 3 (S.fromList l)) end)
      val () = forAll "combine is pointwise, at and before; breaks are the union" 200
        (fn () =>
        let
          val ea = genEvent () val eb = genEvent ()
          val a = S.foldp mix 1 ea val b = S.foldp mix 2 eb
          fun f (x, y) = x * 3 - y
          val c = S.combine f a b
        in
          List.all (fn t => S.sampleAt c t = f (S.sampleAt a t, S.sampleAt b t)
                            andalso S.sampleBefore c t
                                    = f (S.sampleBefore a t, S.sampleBefore b t)) probes
          andalso sameTimes (S.breaks c, distinct (S.timesE (S.merge (ea, eb))))
          andalso sameSig (c, S.lift2 f a b)
        end)
      val () = forAll "lift3 is pointwise, at and before" 200 (fn () =>
        let
          val a = genSignal () val b = genSignal () val c = genSignal ()
          fun f (x, y, z) = x * 5 - y * 3 + z
          val l = S.lift3 f a b c
        in
          List.all (fn t =>
            S.sampleAt l t = f (S.sampleAt a t, S.sampleAt b t, S.sampleAt c t)
            andalso S.sampleBefore l t
                    = f (S.sampleBefore a t, S.sampleBefore b t, S.sampleBefore c t))
            probes
        end)
      val () = forAll "switcher s never = s" 200 (fn () =>
        let val s = genSignal () in sameSig (S.switcher s S.never, s) end)
      val () = forAll "switch (const s) = s" 200 (fn () =>
        let val s = genSignal () in sameSig (S.switch (S.const s), s) end)
      val () = forAll "switcher: a before the switch time, b from it on" 300 (fn () =>
        let
          val a = genSignal () val b = genSignal ()
          val ts = hs (rnd 20 - 4)
          val sw = S.switcher a (S.fromList [(ts, b)])
          val sw2 = S.switch (S.hold a (S.fromList [(ts, b)]))
          fun ok s =
            List.all (fn t =>
              S.sampleAt s t = (if t >= ts then S.sampleAt b t else S.sampleAt a t)
              andalso S.sampleBefore s t
                      = (if t > ts then S.sampleBefore b t else S.sampleBefore a t))
              probes
        in
          ok sw andalso ok sw2 andalso sameTimes (S.breaks sw, S.breaks sw2)
        end)
      val () = forAll "runUntil has 1 + (distinct breaks in (0, tMax]) values" 300 (fn () =>
        let
          val s = genSignal ()
          val tMax = qs (rnd 40 - 8)
          val inside = List.filter (fn b => b > 0.0 andalso b <= tMax) (S.breaks s)
          val n = List.length (S.runUntil tMax s)
        in
          if tMax < 0.0 then n = 0 else n = 1 + List.length inside
        end)
      val () = forAll "runUntil tMax = the values of trace (0.0, tMax)" 300 (fn () =>
        let val s = genSignal () val tMax = qs (rnd 40)
        in S.runUntil tMax s = List.map #2 (S.trace (0.0, tMax) s) end)
      val () = forAll "trace = start, then breaks in (t0, t1], with sampled values" 300
        (fn () =>
        let
          val s = genSignal ()
          val t0 = qs (rnd 40 - 12)
          val t1 = qs (rnd 40 - 12)
          val expected =
            if t1 < t0 then []
            else List.map (fn t => (t, S.sampleAt s t))
                   (t0 :: List.filter (fn b => b > t0 andalso b <= t1) (S.breaks s))
        in sameOcc (expected, S.trace (t0, t1) s) end)
      val () = forAll "updates / changesBy / dropRepeatsBy agree with each other" 300
        (fn () =>
        let
          val s = S.map (fn x => x mod 2) (S.hold 0 (genEvent ()))
          val d = S.dropRepeatsBy (op =) s
          val changed =
            List.filter (fn b => S.sampleBefore s b <> S.sampleAt s b) (S.breaks s)
        in
          sameOcc (List.map (fn b => (b, S.sampleAt s b)) (S.breaks s),
                   S.occurrences (S.updates s))
          andalso sameTimes (changed, S.breaks d)
          andalso sameSamples (s, d)
          andalso sameE (S.changesBy (op =) s, S.updates d)
          andalso sameTimes (changed, S.timesE (S.changesBy (op =) s))
        end)
    in
      ()
    end

  (* insertion sort by time, stable: the specification of fromList *)
  fun insertionSort l =
    let
      fun ins (x, []) = [x]
        | ins (x as (t, _), (y as (u, _)) :: r) =
            if t < u then x :: y :: r else y :: ins (x, r)
    in List.foldl ins [] l end

  fun eventLaws () =
    let
      val () = section "laws: events"
      val () = forAll "fromList is a stable sort by time" 300 (fn () =>
        let val l = genList () in sameOcc (insertionSort l, S.occurrences (S.fromList l)) end)
      val () = forAll "fromList (occurrences e) = e" 200 (fn () =>
        let val e = genEvent () in sameE (S.fromList (S.occurrences e), e) end)
      val () = forAll "merge (a, b) = stable sort of a's then b's occurrences" 300 (fn () =>
        let val a = genEvent () val b = genEvent ()
        in sameOcc (insertionSort (S.occurrences a @ S.occurrences b),
                    S.occurrences (S.merge (a, b))) end)
      val () = forAll "merge is associative" 300 (fn () =>
        let val a = genEvent () val b = genEvent () val c = genEvent ()
        in sameE (S.merge (S.merge (a, b), c), S.merge (a, S.merge (b, c))) end)
      val () = forAll "never is the identity of merge" 200 (fn () =>
        let val e = genEvent ()
        in sameE (S.merge (S.never, e), e) andalso sameE (S.merge (e, S.never), e) end)
      val () = forAll "mergeAll = merge folded from the left" 300 (fn () =>
        let val es = List.tabulate (rnd 7, fn _ => genEvent ())
        in sameE (S.mergeAll es, List.foldl (fn (e, acc) => S.merge (acc, e)) S.never es) end)
      val () = forAll "accumE = brute-force running fold" 300 (fn () =>
        let
          val e = genEvent ()
          fun scan (_, []) = []
            | scan (acc, (t, x) :: r) = (t, mix (x, acc)) :: scan (mix (x, acc), r)
        in sameOcc (scan (4, S.occurrences e), S.occurrences (S.accumE mix 4 e)) end)
      val () = forAll "the last accumE payload = foldp sampled at the last time" 300 (fn () =>
        let val e = genEvent ()
        in
          case S.lastE (S.accumE mix 4 e) of
            NONE => S.isEmptyE e
          | SOME (t, v) => v = S.sampleAt (S.foldp mix 4 e) t
        end)
      val () = forAll "snapshot / tag / gate = brute force over occurrences" 300 (fn () =>
        let
          val e = genEvent () val s = genSignal ()
          val snap = S.occurrences (S.snapshot s e)
          val occ = S.occurrences e
        in
          sameOcc (List.map (fn (t, x) => (t, x * 1000003 + S.sampleAt s t)) occ,
                   List.map (fn (t, (x, v)) => (t, x * 1000003 + v)) snap)
          andalso sameE (S.tag s e, S.mapE #2 (S.snapshot s e))
          andalso sameOcc (List.filter (fn (t, _) => S.sampleAt s t mod 2 = 0) occ,
                           S.occurrences (S.gate (S.map (fn v => v mod 2 = 0) s) e))
        end)
      val () = forAll "gate (const true) e = e and gate (const false) e = never" 200
        (fn () =>
        let val e = genEvent ()
        in sameE (S.gate (S.const true) e, e)
           andalso S.isEmptyE (S.gate (S.const false) e) end)
      val () = forAll "snapshotBefore / tagBefore / gateBefore = brute force" 300 (fn () =>
        let
          val e = genEvent () val s = genSignal ()
          val occ = S.occurrences e
        in
          sameOcc (List.map (fn (t, x) => (t, x * 1000003 + S.sampleBefore s t)) occ,
                   List.map (fn (t, (x, v)) => (t, x * 1000003 + v))
                     (S.occurrences (S.snapshotBefore s e)))
          andalso sameE (S.tagBefore s e, S.mapE #2 (S.snapshotBefore s e))
          andalso sameOcc (List.filter (fn (t, _) => S.sampleBefore s t mod 2 = 0) occ,
                           S.occurrences (S.gateBefore (S.map (fn v => v mod 2 = 0) s) e))
        end)
      val () = forAll "takeE n e followed by dropE n e is e" 300 (fn () =>
        let val e = genEvent () val n = rnd 18 - 3
            val k = Int.max (0, Int.min (n, S.countE e))
        in
          S.countE (S.takeE n e) = k
          andalso sameOcc (S.occurrences (S.takeE n e) @ S.occurrences (S.dropE n e),
                           S.occurrences e)
        end)
      val () = forAll "takeWhileE p e followed by dropWhileE p e is e" 300 (fn () =>
        let
          val e = genEvent ()
          fun p x = x mod 4 <> 0
          val front = S.occurrences (S.takeWhileE p e)
          val back = S.occurrences (S.dropWhileE p e)
        in
          sameOcc (front @ back, S.occurrences e)
          andalso List.all (p o #2) front
          andalso (case back of [] => true | (_, x) :: _ => not (p x))
        end)
      val () = forAll "partitionE p = (filterE p, filterE (not o p))" 300 (fn () =>
        let val e = genEvent () fun p x = x mod 3 = 0
            val (yes, no) = S.partitionE p e
        in sameE (yes, S.filterE p e) andalso sameE (no, S.filterE (not o p) e) end)
      val () = forAll "filterMapE = mapE after filterE" 300 (fn () =>
        let val e = genEvent ()
        in sameE (S.filterMapE (fn x => if x mod 3 = 0 then SOME (x + 1) else NONE) e,
                  S.mapE (fn x => x + 1) (S.filterE (fn x => x mod 3 = 0) e)) end)
      val () = forAll "sliceE = the occurrences with t0 <= time <= t1" 300 (fn () =>
        let
          val e = genEvent ()
          val t0 = qs (rnd 40 - 12)
          val t1 = qs (rnd 40 - 12)
        in sameOcc (List.filter (fn (t, _) => t0 <= t andalso t <= t1) (S.occurrences e),
                    S.occurrences (S.sliceE (t0, t1) e)) end)
      (* per-instant brute force for the grouping combinators *)
      fun at (e, t) =
        List.map #2 (List.filter (fn (u, _) => Real.== (u, t)) (S.occurrences e))
      fun glue (x, y) = (x * 101 + y) mod 1000003
      val () = forAll "collectE: one group per distinct time, payloads in order" 300
        (fn () =>
        let val e = genEvent () val groups = S.occurrences (S.collectE e)
        in
          sameTimes (distinct (S.timesE e), List.map #1 groups)
          andalso List.all (fn (t, g) => g = at (e, t)) groups
        end)
      val () = forAll "unionWith: per instant, left's then right's, folded in order" 300
        (fn () =>
        let
          val a = genEvent () val b = genEvent ()
          val u = S.occurrences (S.unionWith glue (a, b))
          fun fold1 [] = ~1
            | fold1 (x :: r) = List.foldl (fn (y, acc) => glue (acc, y)) x r
        in
          sameTimes (distinct (S.timesE (S.merge (a, b))), List.map #1 u)
          andalso List.all (fn (t, v) => v = fold1 (at (a, t) @ at (b, t))) u
        end)
      val () = forAll "zipWithE: per common instant, i-th with i-th" 300 (fn () =>
        let
          val a = genEvent () val b = genEvent ()
          fun f (x, y) = x * 1000 + y
          val expected =
            List.concat
              (List.map (fn t => List.map (fn p => (t, f p))
                                   (ListPair.zip (at (a, t), at (b, t))))
                 (distinct (S.timesE a)))
        in sameOcc (expected, S.occurrences (S.zipWithE f (a, b))) end)
      val () = forAll "withTime then timesE; firstE / lastE / isEmptyE" 200 (fn () =>
        let val e = genEvent () val occ = S.occurrences e
        in
          List.all (fn (t, (u, _)) => Real.== (t, u)) (S.occurrences (S.withTime e))
          andalso sameTimes (List.map #1 occ, S.timesE e)
          andalso S.isEmptyE e = null occ
          andalso (case (S.firstE e, occ) of
                     (NONE, []) => true
                   | (SOME (t, x), (u, y) :: _) => Real.== (t, u) andalso x = y
                   | _ => false)
          andalso (case (S.lastE e, List.rev occ) of
                     (NONE, []) => true
                   | (SOME (t, x), (u, y) :: _) => Real.== (t, u) andalso x = y
                   | _ => false)
        end)
    in
      ()
    end

  fun machineLaws () =
    let
      val () = section "laws: state machines and stepping"
      fun f (x, s) = (mix (x, s), s * 2 + x)
      val () = forAll "mapAccumE: outputs = brute-force scan, state = foldp" 300 (fn () =>
        let
          val e = genEvent ()
          val (outs, st) = S.mapAccumE f 6 e
          fun scan (_, []) = []
            | scan (s, (t, x) :: r) = (t, s * 2 + x) :: scan (mix (x, s), r)
        in
          sameOcc (scan (6, S.occurrences e), S.occurrences outs)
          andalso sameSig (st, S.foldp mix 6 e)
        end)
      val () = forAll "mealyE with SOME everywhere = the outputs of mapAccumE" 300 (fn () =>
        let val e = genEvent ()
        in sameE (S.mealyE (fn p => let val (s, y) = f p in (s, SOME y) end) 6 e,
                  #1 (S.mapAccumE f 6 e)) end)
      val () = forAll "mealyE = mapAccumE then keep the SOMEs" 300 (fn () =>
        let
          val e = genEvent ()
          fun g (x, s) = (mix (x, s), if (s + x) mod 3 = 0 then NONE else SOME (s + x))
        in sameE (S.mealyE g 6 e,
                  S.filterMapE (fn y => y) (#1 (S.mapAccumE g 6 e))) end)
      val () = forAll "with distinct times, mapAccumE sees what snapshotBefore sees" 300
        (fn () =>
        let
          val e = S.unionWith #2 (genEvent (), S.never)      (* one per instant *)
          val st = S.foldp mix 6 e
        in sameE (#1 (S.mapAccumE f 6 e),
                  S.mapE (fn (x, s) => s * 2 + x) (S.snapshotBefore st e)) end)
      val () = forAll "switchE (const e) = e" 200 (fn () =>
        let val e = genEvent () in sameE (S.switchE (S.const e), e) end)
      val () = forAll "switchE: a's occurrences before the switch, b's from it on" 300
        (fn () =>
        let
          val a = genEvent () val b = genEvent ()
          val ts = hs (rnd 20 - 4)
          val expected =
            List.filter (fn (t, _) => t < ts) (S.occurrences a)
            @ List.filter (fn (t, _) => t >= ts) (S.occurrences b)
        in sameOcc (expected, S.occurrences (S.switchE (S.hold a (S.fromList [(ts, b)])))) end)
      val () = forAll "switchE over three holders = brute force per occurrence" 300 (fn () =>
        let
          val es = Vector.fromList [genEvent (), genEvent (), genEvent ()]
          val sel = S.hold 0 (S.fromList
                      (List.tabulate (rnd 5, fn _ => (hs (rnd 20 - 4), rnd 3))))
          (* tag every occurrence with its stream, merge, keep those whose
             stream is the one selected at that instant *)
          val tagged =
            S.mergeAll (List.tabulate (3, fn i =>
              S.mapE (fn x => (i, x)) (Vector.sub (es, i))))
          val kept =
            List.filter (fn (t, (i, _)) => S.sampleAt sel t = i) (S.occurrences tagged)
          val actual = S.switchE (S.map (fn i => Vector.sub (es, i)) sel)
        in
          (* per instant only one stream is selected, so order is stream order *)
          sameOcc (List.map (fn (t, (_, x)) => (t, x)) kept, S.occurrences actual)
        end)
      val () = forAll "runTimed (accum f init) = accumE f init" 300 (fn () =>
        let val e = genEvent ()
        in sameOcc (S.occurrences (S.accumE mix 9 e),
                    F.runTimed (F.accum mix 9) (S.occurrences e)) end)
      val () = forAll "run (accum f init) agrees with foldp f init at each instant" 300
        (fn () =>
        let
          val e = genEvent ()
          val occ = S.occurrences e
          val outs = F.run (F.accum mix 9) (List.map (fn (_, x) => (0.5, x)) occ)
          val s = S.foldp mix 9 e
          (* the output for the last occurrence of an instant is the signal there *)
          fun ok ((t, _) :: (rest as ((u, _) :: _)), y :: ys) =
                (Real.== (t, u) orelse y = S.sampleAt s t) andalso ok (rest, ys)
            | ok ([(t, _)], [y]) = y = S.sampleAt s t
            | ok ([], []) = true
            | ok _ = false
        in ok (occ, outs) end)
      val () = forAll "runTimed (mealy f init) = the outputs of mapAccumE f init" 300
        (fn () =>
        let val e = genEvent ()
        in sameOcc (S.occurrences (#1 (S.mapAccumE f 6 e)),
                    F.runTimed (F.mealy f 6) (S.occurrences e)) end)
      fun genInputs () = List.tabulate (rnd 20, fn _ => (0.25, rnd 100))
      val acc = F.accum mix 3
      val inc = F.arr (fn x => x + 1)
      val () = forAll "arrow laws: identity, arr composition, first, fanout" 200 (fn () =>
        let
          val xs = genInputs ()
          val pairs = List.map (fn (dt, x) => (dt, (x, x * 2))) xs
          fun g x = x * 3
          fun h x = x - 5
        in
          F.run (F.>>> (F.identity, acc)) xs = F.run acc xs
          andalso F.run (F.>>> (acc, F.identity)) xs = F.run acc xs
          andalso F.run (F.>>> (F.arr g, F.arr h)) xs = F.run (F.arr (h o g)) xs
          andalso F.run (F.>>> (F.>>> (inc, acc), inc)) xs
                  = F.run (F.>>> (inc, F.>>> (acc, inc))) xs
          andalso F.run (F.first acc) pairs
                  = ListPair.zip (F.run acc xs, List.map (#2 o #2) pairs)
          andalso F.run (F.&&& (acc, inc)) xs
                  = F.run (F.>>> (F.arr (fn x => (x, x)), F.parallel (acc, inc))) xs
          andalso F.run (F.parallel (acc, inc)) pairs
                  = F.run (F.>>> (F.first acc, F.second inc)) pairs
        end)
      val () = forAll "feedback of a pure step = accum" 200 (fn () =>
        let val xs = genInputs ()
        in F.run (F.feedback 3 (F.arr (fn (x, s) => (mix (x, s), mix (x, s))))) xs
           = F.run acc xs end)
      val () = forAll "holdSF = Signal.hold over the SOME inputs" 200 (fn () =>
        let
          val n = rnd 15
          val xs = List.tabulate (n, fn i => if rnd 3 = 0 then NONE else SOME (rnd 100))
          val e = S.filterMapE (fn x => x)
                    (S.fromList (List.tabulate (n, fn i => (Real.fromInt i, List.nth (xs, i)))))
          val s = S.hold ~1 e
        in
          F.run (F.holdSF ~1) (List.map (fn x => (1.0, x)) xs)
          = List.tabulate (n, fn i => S.sampleAt s (Real.fromInt i))
        end)
    in
      ()
    end

  (* ================================================================ *)
  (* Large inputs: 100,000 occurrences                                 *)
  (* ================================================================ *)

  val n = 100000
  val p = 1000003

  (* sum of g i over 0 <= i < k, mod p: the expected side of each check *)
  fun sumTo k g =
    let fun go (i, acc) = if i >= k then acc else go (i + 1, (acc + g i mod p) mod p)
    in go (0, 0) end
  fun sumOf xs = List.foldl (fn (x, acc) => (acc + x mod p) mod p) 0 xs

  fun scaleTests () =
    let
      val () = section "large inputs: signals"
      (* occurrence i at time i div 2: 50,000 instants, each with two ties *)
      val ev = S.fromList (List.tabulate (n, fn i => (Real.fromInt (i div 2), i)))
      val plain = S.foldp (fn (_, k) => k + 1) 0 ev
      val () = checkInt "foldp: 50,000 breaks" (n div 2, List.length (S.breaks plain))
      val () = checkInt "foldp: counter after everything" (n, S.sampleAt plain 1.0E9)
      (* everything below samples at every step, which is quadratic over a
         long plain `foldp`: use the indexed constructors *)
      val counter = S.foldpIndexed (fn (_, k) => k + 1) 0 ev
      val () = checkInt "100,000 occurrences" (n, S.countE ev)
      val () = checkInt "50,000 breaks" (n div 2, List.length (S.breaks counter))
      val () = checkInt "counter after everything" (n, S.sampleAt counter 1.0E9)
      val run = S.runUntil 1.0E9 counter
      val () = checkInt "runUntil over 50,000 breaks: length" (n div 2, List.length run)
      val () = checkInt "runUntil over 50,000 breaks: values"
                 (sumTo (n div 2) (fn j => 2 * (j + 1)), sumOf run)
      val tr = S.trace (~1.0, 1.0E9) counter
      val () = checkInt "trace: length" (n div 2 + 1, List.length tr)
      val () = checkInt "trace: values" (sumTo (n div 2) (fn j => 2 * (j + 1)),
                                         sumOf (List.map #2 tr))
      val quarter = S.sampleOn (List.tabulate (n, fn i => qs i)) counter
      val () = checkInt "sampleOn 100,000 instants"
                 (sumTo n (fn i => 2 * (i div 4 + 1)), sumOf (List.map #2 quarter))
      val every = S.sampleEvery { from = 0.0, step = 0.25, until = 24999.75 } counter
      val () = checkInt "sampleEvery: 100,000 instants" (n, List.length every)
      val () = checkInt "sampleEvery: values"
                 (sumTo n (fn i => 2 * (i div 4 + 1)), sumOf (List.map #2 every))
      val () = checkInt "snapshot of 100,000 occurrences against 50,000 steps"
                 (sumTo n (fn i => 2 * (i div 2 + 1)),
                  sumOf (List.map (#2 o #2) (S.occurrences (S.snapshot counter ev))))
      val () = checkInt "snapshotBefore likewise"
                 (sumTo n (fn i => 2 * (i div 2)),
                  sumOf (List.map (#2 o #2) (S.occurrences (S.snapshotBefore counter ev))))
      val () = checkInt "tagBefore" (sumTo n (fn i => 2 * (i div 2)),
                                     sumOf (List.map #2 (S.occurrences (S.tagBefore counter ev))))
      val () = checkInt "gateBefore keeps the instants whose earlier count is a multiple of 4"
                 (n div 2,
                  S.countE (S.gateBefore (S.map (fn k => k mod 4 = 0) counter) ev))
      val () = checkInt "updates" (n div 2, S.countE (S.updates counter))
      val halves = S.map (fn k => k div 4) counter
      val () = checkInt "changesBy" (n div 4, S.countE (S.changesBy (op =) halves))
      val () = checkInt "dropRepeatsBy" (n div 4,
                 List.length (S.breaks (S.dropRepeatsBy (op =) halves)))
      val big = S.steps 0 (List.tabulate (n, fn i => (Real.fromInt i, i)))
      val () = checkInt "holdIndexed, traced over 50,000 breaks"
                 (sumTo (n div 2) (fn j => 2 * j + 1),
                  sumOf (S.runUntil 1.0E9 (S.holdIndexed 0 ev)))
      val sw = S.switcherIndexed (S.const 0)
                 (S.fromList (List.tabulate (1000, fn i => (Real.fromInt (i * 100), big))))
      val () = checkInt "switcherIndexed: 1,000 switches to one 100,000-step signal"
                 (sumTo n (fn i => i), sumOf (S.runUntil 1.0E9 sw))
      (* switch i happens at time i, to a signal that steps at i + 1/2 *)
      val many = S.switcherIndexed (S.const 0)
                   (S.fromList (List.tabulate (n, fn i =>
                      (Real.fromInt i, S.hold i (S.fromList [(hs (2 * i + 1), i + 1)])))))
      val () = checkInt "switcherIndexed: 100,000 switches, each with its own break"
                 (2 * n, List.length (S.breaks many))
      val () = checkInt "switcherIndexed: and traced"
                 ((2 * sumTo n (fn i => i) + n) mod p, sumOf (S.runUntil 1.0E9 many))

      val () = section "large inputs: events"
      val () = checkInt "takeE" (70000, S.countE (S.takeE 70000 ev))
      val () = checkInt "dropE" (30000, S.countE (S.dropE 70000 ev))
      val () = checkInt "takeWhileE" (60000, S.countE (S.takeWhileE (fn x => x < 60000) ev))
      val () = checkInt "dropWhileE" (40000, S.countE (S.dropWhileE (fn x => x < 60000) ev))
      val () = checkInt "filterMapE" (sumTo n (fn i => if i mod 3 = 0 then i else 0),
                 sumOf (List.map #2 (S.occurrences
                   (S.filterMapE (fn x => if x mod 3 = 0 then SOME x else NONE) ev))))
      val (yes, no) = S.partitionE (fn x => x mod 5 = 0) ev
      val () = checkInt "partitionE: satisfying" (n div 5, S.countE yes)
      val () = checkInt "partitionE: the rest" (n - n div 5, S.countE no)
      val () = checkInt "timesE / withTime" (n, List.length (S.timesE (S.withTime ev)))
      val () = checkInt "lastE" (n - 1, case S.lastE ev of SOME (_, x) => x | NONE => ~1)
      val () = checkInt "sliceE" (20002, S.countE (S.sliceE (10000.0, 20000.0) ev))
      val groups = S.occurrences (S.collectE ev)
      val () = checkInt "collectE: 50,000 groups of two" (n div 2, List.length groups)
      val () = check "collectE: every group is its two ties, in order"
                 (#2 (List.foldl (fn ((_, g), (j, ok)) =>
                        (j + 1, ok andalso g = [2 * j, 2 * j + 1])) (0, true) groups))
      val () = checkInt "collectE of one instant holding everything"
                 (n, case S.occurrences (S.collectE (S.mapE (fn x => x)
                           (S.fromList (List.tabulate (n, fn i => (1.0, i)))))) of
                       [(_, g)] => List.length g
                     | _ => ~1)
      val odd = S.fromList (List.tabulate (n, fn i => (hs i, 1)))
      val u = S.unionWith (op +) (ev, odd)
      (* ev covers 0..49999 twice; odd covers 0, 0.5, ..., 49999.5 once *)
      val () = checkInt "unionWith: one occurrence per instant" (n, S.countE u)
      val () = checkInt "unionWith: nothing lost"
                 ((sumTo n (fn i => i) + n) mod p, sumOf (List.map #2 (S.occurrences u)))
      val z = S.zipWithE (fn (a, b) => a + b) (ev, odd)
      val () = checkInt "zipWithE: the 50,000 shared instants, first tie of each"
                 (sumTo (n div 2) (fn j => 2 * j + 1), sumOf (List.map #2 (S.occurrences z)))
      val () = checkInt "zipWithE: count" (n div 2, S.countE z)
      val many = List.tabulate (100, fn k =>
                   S.fromList (List.tabulate (1000, fn i => (Real.fromInt i, k))))
      val all = S.mergeAll many
      val () = checkInt "mergeAll of 100 streams of 1,000" (n, S.countE all)
      val () = check "mergeAll: at every instant, streams in list order"
                 (#2 (List.foldl (fn ((t, k), (i, ok)) =>
                        (i + 1, ok andalso k = i mod 100
                                andalso Real.== (t, Real.fromInt (i div 100))))
                      (0, true) (S.occurrences all)))
      val () = checkInt "mergeAll of 100,000 one-occurrence streams"
                 (n, S.countE (S.mergeAll (List.tabulate (n, fn i =>
                        S.fromList [(Real.fromInt (n - i), i)]))))

      val () = section "large inputs: state machines and stepping"
      val (outs, st) = S.mapAccumE (fn (x, s) => (s + 1, s)) 0 ev
      val () = checkInt "mapAccumE: outputs" (sumTo n (fn i => i),
                                              sumOf (List.map #2 (S.occurrences outs)))
      val () = checkInt "mapAccumE: state signal" (n, S.sampleAt st 1.0E9)
      val () = checkInt "mapAccumE: state breaks" (n div 2, List.length (S.breaks st))
      val () = checkInt "mealyE" (n div 2,
                 S.countE (S.mealyE (fn (x, s) => (s + 1, if s mod 2 = 0 then SOME x else NONE))
                             0 ev))
      (* 100,000 segments, each holding a two-occurrence stream; only the
         first of the two falls inside its segment *)
      val sel = S.steps S.never
                  (List.tabulate (n, fn i =>
                     (Real.fromInt i,
                      S.fromList [(hs (2 * i + 1), i), (hs (2 * i + 3), ~1)])))
      val flat = S.switchE sel
      val () = checkInt "switchE over 100,000 segments: count" (n + 1, S.countE flat)
      val () = checkInt "switchE over 100,000 segments: payloads"
                 ((sumTo n (fn i => i) + p - 1) mod p,
                  sumOf (List.map (fn (_, x) => x + p) (S.occurrences flat)) )
      val pipeline =
        F.>>> (F.&&& (F.accum (fn (x, s) => (s + x) mod p) 0, F.arr (fn x => x mod 7)),
               F.feedback 0 (F.arr (fn ((a, b), prev) => ((a + b + prev) mod p, b))))
      val stepped = F.run pipeline (List.tabulate (n, fn i => (0.5, i)))
      val () = checkInt "SignalFn.run: 100,000 steps through a composed pipeline"
                 (n, List.length stepped)
      val () = checkInt "SignalFn.run: last output"
                 ((sumTo n (fn i => i) + (n - 1) mod 7 + (n - 2) mod 7) mod p,
                  List.last stepped)
      val timed = F.runTimed (F.accum (fn (_, k) => k + 1) 0) (S.occurrences ev)
      val () = checkInt "SignalFn.runTimed over 100,000 occurrences"
                 (n, #2 (List.last timed))
      val integ = F.run F.integralSF (List.tabulate (n, fn _ => (0.5, 4.0)))
      val () = check "integralSF over 100,000 steps (exact: all values are dyadic)"
                 (Real.== (List.last integ, 200000.0))
    in
      ()
    end

  fun runAll () =
    ( sfTests ()
    ; signalLaws ()
    ; eventLaws ()
    ; machineLaws ()
    ; scaleTests () )
end
