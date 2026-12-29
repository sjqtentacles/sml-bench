(* bench.sig

   A deterministic micro-benchmark harness in pure Standard ML.

   The "cost" metric here is an explicit *operation count*, NOT elapsed time.
   A benchmark body runs the work being measured and reports how many basic
   operations it performed (e.g. comparisons in a sort) plus a checksum of its
   result. Because nothing reads a clock, results are exactly reproducible: the
   same benchmark yields the same op-count on every machine and under both
   MLton and Poly/ML. This is what makes the suite testable in CI.

   Pieces:

     - `Counter`  a tiny counter you thread/increment inside an algorithm to
                  tally operations; `count` reads the total.
     - `benchmark`/`run`/`runSuite`  define and execute benchmarks, producing a
                  result table of `{name, ops, checksum}`.
     - `Stats`    pure summary statistics (min/max/sum/mean/median) over
                  op-counts.
     - `ratios`   relative comparison of op-counts against a baseline.
     - `Lcg`      a pure, seeded linear-congruential generator for deterministic
                  "random" trial inputs (a seed you pass in, never a clock).
     - `report`/`reportRatios`  byte-stable textual tables. *)

signature BENCH =
sig
  (* ---- a counter for instrumenting algorithms ----
     Counts and the `ops` field are default `int`, so results agree between
     compilers only up to 2^31-1: past that, MLton's 32-bit `int` raises
     Overflow. *)
  structure Counter :
  sig
    type t
    val new   : unit -> t
    val tick  : t -> unit          (* add 1 *)
    val add   : t -> int -> unit   (* add n *)
    val count : t -> int
  end

  (* a single deterministic measurement: how much work, and a result checksum
     (so the work cannot be optimized away and results stay comparable). *)
  type measure   = { ops : int, checksum : int }
  type benchmark = { name : string, body : unit -> measure }
  type result    = { name : string, ops : int, checksum : int }

  val run      : benchmark -> result
  val runSuite : benchmark list -> result list

  (* ---- pure summary statistics over op-counts ---- *)
  structure Stats :
  sig
    val min    : int list -> int      (* raises Empty on [] *)
    val max    : int list -> int
    val sum    : int list -> int      (* raises Overflow if it does not fit *)
    val sumLarge : int list -> IntInf.int   (* exact at any size *)
    val mean   : int list -> real     (* from the exact sum, never Overflow *)
    val median : int list -> real
  end

  (* relative op-count comparison against the first result as baseline:
     (name, ops / baselineOps). The baseline itself is 1.0. Raises
     ZeroBaseline when the first result has ops = 0; `ratios [] = []`. *)
  exception ZeroBaseline
  val ratios : result list -> (string * real) list

  (* ---- pure seeded RNG for deterministic trial inputs ---- *)
  structure Lcg :
  sig
    type t
    val seed    : int -> t
    val next    : t -> int * t           (* value in [0, 2^31), new state *)
    val nextMod : int -> t -> int * t      (* value in [0, m); raises Domain
                                               unless 1 <= m <= 2^31 *)
    val ints    : int -> int -> t -> int list  (* n values, each in [0, m);
                                               raises Size when n < 0 *)
  end

  (* ---- byte-stable textual reports ---- *)
  val report       : result list -> string   (* name | ops | checksum table *)
  val reportRatios : result list -> string    (* name | ratio table; raises
                                                 ZeroBaseline like `ratios` *)
end
