(* Tests for sml-bench: deterministic operation counting (comparisons in
   insertion sort and merge sort over fixed inputs give exact known counts),
   op-count ratios, pure summary statistics, the seeded LCG, and byte-stable
   report formatting. Reference counts are computed by hand. *)

structure Tests =
struct
  open Harness
  structure B = Bench
  structure C = Bench.Counter

  val eps = 1E~9
  fun approx (a, b) = Real.abs (a - b) <= eps

  (* instrumented insertion sort: counts element comparisons *)
  fun insSort counter xs =
    let
      fun ins y [] = [y]
        | ins y (z :: zs) =
            (C.tick counter; if y <= z then y :: z :: zs else z :: ins y zs)
      fun go [] = []
        | go (x :: xs) = ins x (go xs)
    in go xs end

  (* instrumented merge sort: counts element comparisons *)
  fun mergeSort counter xs =
    let
      fun merge ([], ys) = ys
        | merge (xs, []) = xs
        | merge (x :: xs, y :: ys) =
            (C.tick counter;
             if x <= y then x :: merge (xs, y :: ys) else y :: merge (x :: xs, ys))
      fun split zs = let val n = List.length zs div 2 in (List.take (zs, n), List.drop (zs, n)) end
      fun go [] = []
        | go [x] = [x]
        | go zs = let val (l, r) = split zs in merge (go l, go r) end
    in go xs end

  fun sumList xs = List.foldl op+ 0 xs

  (* a benchmark counting comparisons for `sorter` over a fixed input *)
  fun sortBench (name, sorter, input) : B.benchmark =
    { name = name,
      body = fn () =>
        let
          val c = C.new ()
          val sorted = sorter c input
        in { ops = C.count c, checksum = sumList sorted } end }

  fun runAll () =
    let
      val reversed = [5,4,3,2,1]
      val ascending = [1,2,3,4,5]

      (* -------------------- exact comparison counts -------------------- *)
      val () = section "operation counting (exact, deterministic)"
      val rIns = B.run (sortBench ("insertion", insSort, reversed))
      val aIns = B.run (sortBench ("insertion", insSort, ascending))
      val rMrg = B.run (sortBench ("merge", mergeSort, reversed))
      val () = checkInt "insertion sort comparisons on [5,4,3,2,1] = 10" (10, #ops rIns)
      val () = checkInt "insertion sort comparisons on [1,2,3,4,5] = 4 (best)" (4, #ops aIns)
      val () = checkInt "merge sort comparisons on [5,4,3,2,1] = 7" (7, #ops rMrg)
      val () = checkInt "checksum insertion (sum 1..5)" (15, #checksum rIns)
      val () = checkInt "checksum merge (sum 1..5)" (15, #checksum rMrg)
      val () = check "both sorts agree on result checksum" (#checksum rIns = #checksum rMrg)
      (* re-running is identical: fully deterministic *)
      val () = checkInt "re-run identical op count" (10, #ops (B.run (sortBench ("insertion", insSort, reversed))))

      (* -------------------- ratios -------------------- *)
      val () = section "op-count ratios (exact)"
      val suite = B.runSuite [sortBench ("insertion", insSort, reversed),
                              sortBench ("merge", mergeSort, reversed)]
      val rs = B.ratios suite
      val () = check "baseline ratio is 1.0"
                 (case rs of (_, r) :: _ => approx (r, 1.0) | _ => false)
      val () = check "merge/insertion = 0.7"
                 (case rs of _ :: (_, r) :: _ => approx (r, 0.7) | _ => false)
      (* reversed-vs-ascending insertion sort: 10/4 = 2.5 *)
      val rs2 = B.ratios (B.runSuite [sortBench ("asc", insSort, ascending),
                                      sortBench ("rev", insSort, reversed)])
      val () = check "rev/asc insertion = 2.5"
                 (case rs2 of _ :: (_, r) :: _ => approx (r, 2.5) | _ => false)

      (* -------------------- statistics -------------------- *)
      val () = section "summary statistics over op-counts"
      val xs = [10, 7, 4]
      val () = checkInt "min" (4, B.Stats.min xs)
      val () = checkInt "max" (10, B.Stats.max xs)
      val () = checkInt "sum" (21, B.Stats.sum xs)
      val () = check "mean = 7.0" (approx (B.Stats.mean xs, 7.0))
      val () = check "median (odd) = 7.0" (approx (B.Stats.median xs, 7.0))
      val () = check "median (even) = 8.5" (approx (B.Stats.median [4,7,10,13], 8.5))
      val () = check "mean (even) = 8.5" (approx (B.Stats.mean [4,7,10,13], 8.5))
      val () = check "median unsorted input" (approx (B.Stats.median [13,4,10,7], 8.5))
      val () = checkInt "min singleton" (42, B.Stats.min [42])
      val () = checkRaises "min [] raises" (fn () => B.Stats.min [])

      (* -------------------- seeded LCG (pure, no clock) -------------------- *)
      val () = section "seeded LCG (deterministic)"
      val (v1, _) = B.Lcg.next (B.Lcg.seed 1)
      val () = checkInt "first value from seed 1" (1015568748, v1)
      val list1 = B.Lcg.ints 5 100 (B.Lcg.seed 7)
      val list2 = B.Lcg.ints 5 100 (B.Lcg.seed 7)
      val () = checkIntList "same seed -> same sequence" (list1, list2)
      val () = checkInt "ints length" (5, List.length list1)
      val () = check "all values in [0,100)"
                 (List.all (fn v => v >= 0 andalso v < 100) list1)
      val (_, s2) = B.Lcg.next (B.Lcg.seed 7)
      val (w1, _) = B.Lcg.next s2
      val (u1, _) = B.Lcg.next (B.Lcg.seed 7)
      val () = check "advancing state changes value" (w1 <> u1)

      (* -------------------- report formatting (byte-stable) -------------- *)
      val () = section "report formatting"
      val () = checkString "result table"
                 ("benchmark  ops  checksum\n\
                  \---------  ---  --------\n\
                  \insertion   10        15\n\
                  \merge        7        15\n",
                  B.report suite)
      val () = checkString "ratio table"
                 ("benchmark  ratio\n\
                  \---------  -----\n\
                  \insertion  1.00x\n\
                  \merge      0.70x\n",
                  B.reportRatios suite)
    in
      Harness.run ()
    end

  val run = runAll
end
