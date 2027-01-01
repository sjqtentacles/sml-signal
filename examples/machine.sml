(* machine.sml - state machines over events, left limits, timed traces and
   online stepping with SignalFn.

   Prints only. Every number printed is an int, or a real put through a
   fixed two-decimal format, so the output is byte-identical on MLton and
   Poly/ML. *)

structure MachineDemo =
struct
  structure S = Signal
  structure F = SignalFn

  fun fmt r =
    (if r < 0.0 then "-" else "") ^ Real.fmt (StringCvt.FIX (SOME 2)) (Real.abs r)
  fun line s = print (s ^ "\n")

  (* ---- an account that refuses overdrafts ---- *)

  datatype request = Deposit of int | Withdraw of int

  (* (request, balance) -> (new balance, receipt): the receipt depends on
     the balance BEFORE the request, which `foldp` + `snapshot` cannot see *)
  fun serve (Deposit n, bal) = (bal + n, "deposit " ^ Int.toString n)
    | serve (Withdraw n, bal) =
        if n <= bal then (bal - n, "withdraw " ^ Int.toString n)
        else (bal, "REFUSED withdraw " ^ Int.toString n
                   ^ " (balance " ^ Int.toString bal ^ ")")

  val requests =
    S.fromList [ (1.0, Deposit 50), (2.0, Withdraw 30), (3.0, Withdraw 40)
               , (3.0, Deposit 25), (4.5, Withdraw 40) ]

  val (receipts, balance) = S.mapAccumE serve 0 requests

  val () = line "account: receipts (mapAccumE)"
  val () =
    List.app (fn (t, r) => line ("  t=" ^ fmt t ^ "  " ^ r)) (S.occurrences receipts)

  val () = line "account: balance trace (trace (0.0, 5.0))"
  val () =
    List.app (fn (t, b) => line ("  t=" ^ fmt t ^ "  balance=" ^ Int.toString b))
      (S.trace (0.0, 5.0) balance)

  (* the same instants seen from both sides *)
  val () = line "account: balance just before and at each instant"
  val () =
    List.app
      (fn t => line ("  t=" ^ fmt t
                     ^ "  before=" ^ Int.toString (S.sampleBefore balance t)
                     ^ "  at=" ^ Int.toString (S.sampleAt balance t)))
      (S.breaks balance)

  val () = line "account: balance on a regular grid (sampleEvery, step 1.25)"
  val () =
    List.app (fn (t, b) => line ("  t=" ^ fmt t ^ "  balance=" ^ Int.toString b))
      (S.sampleEvery { from = 0.0, step = 1.25, until = 5.0 } balance)

  (* ---- the same machine, fed one request at a time ---- *)

  val () = line "account: online (SignalFn.step, one request per step)"
  val _ =
    List.foldl
      (fn ((t, req), machine) =>
          let val (receipt, machine') = F.step machine (0.0, req)
          in line ("  t=" ^ fmt t ^ "  " ^ receipt); machine' end)
      (F.mealy serve 0)
      (S.occurrences requests)

  (* ---- a turnstile that stays silent on a coin ---- *)

  datatype input = Coin | Push
  val turnstile =
    S.mealyE (fn (Coin, _)     => (true, NONE)
               | (Push, true)  => (false, SOME "pass")
               | (Push, false) => (false, SOME "blocked"))
      false
      (S.fromList [(1.0, Push), (2.0, Coin), (3.0, Push), (4.0, Push)])
  val () = line "turnstile (mealyE)"
  val () =
    List.app (fn (t, r) => line ("  t=" ^ fmt t ^ "  " ^ r)) (S.occurrences turnstile)

  (* ---- a long stream, traced: foldpIndexed instead of foldp ---- *)

  (* 20,000 ticks; every trace entry is a sample, and a plain `foldp` would
     scan its steps from the front for each one *)
  val ticks = S.fromList (List.tabulate (20000, fn i => (Real.fromInt i, i mod 7)))
  val running = S.trace (0.0, 1.0E6) (S.foldpIndexed (op +) 0 ticks)
  val () = line "long trace (foldpIndexed)"
  val () = line ("  entries=" ^ Int.toString (List.length running)
                 ^ "  last=" ^ Int.toString (#2 (List.last running)))

  (* ---- distance from speed readings, by the trapezoid rule ---- *)

  (* (seconds since the previous reading, speed); all values are exact in
     binary, so the sums are too *)
  val readings = [(0.5, 2.0), (0.5, 4.0), (1.0, 4.0), (0.25, 0.0)]
  val () = line "distance travelled (integralSF)"
  val () =
    ListPair.app
      (fn ((dt, v), d) =>
          line ("  dt=" ^ fmt dt ^ "  speed=" ^ fmt v ^ "  distance=" ^ fmt d))
      (readings, F.run F.integralSF readings)
end
