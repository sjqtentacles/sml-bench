# sml-bench

[![CI](https://github.com/sjqtentacles/sml-bench/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-bench/actions/workflows/ci.yml)

A **deterministic, count-based** micro-benchmark harness in pure Standard ML.

> **This measures operation counts / iteration budgets, NOT wall-clock time —
> on purpose.** A benchmark body runs the work being measured and reports how
> many basic operations it performed (e.g. comparisons in a sort), plus a
> checksum of its result. Because nothing ever reads a clock, every result is
> *exactly reproducible* on any machine and under both **MLton** and
> **Poly/ML** — which is what makes the benchmarks testable in CI.

No dependencies, no FFI, no threads, no clock, and no environment randomness.
The only mutable state is a local per-run `Counter` (an `int ref`), which does
not affect determinism. Summary statistics and the seeded RNG are implemented
locally (dependency-free); reals are printed via a forced-decimal formatter so
reports are byte-identical across compilers.

- **`Bench.Counter`** — a counter you increment inside an algorithm to tally
  operations (`new`, `tick`, `add`, `count`). Counts are default `int`: keep them
  at or below 2^31-1, where MLton's 32-bit `int` raises `Overflow`.
- **`benchmark` / `run` / `runSuite`** — define and execute benchmarks,
  producing a `result` table of `{name, ops, checksum}`.
- **`Bench.Stats`** — pure `min`/`max`/`sum`/`mean`/`median` over op-counts, plus
  `sumLarge` for totals that do not fit in `int`.
- **`ratios`** — relative op-count comparison against a baseline; raises
  `ZeroBaseline` when the baseline did 0 operations.
- **`Bench.Lcg`** — a pure, seeded linear-congruential generator for
  deterministic "random" trial inputs (you pass a seed; it never reads a clock).
- **`report` / `reportRatios`** — byte-stable textual tables.

## Why op-counts instead of timing?

Wall-clock timing is non-deterministic: it varies with CPU, load, JIT/GC, and
compiler. That makes timed benchmarks impossible to assert on in CI. By
measuring a **caller-supplied operation count** (comparisons, swaps, iterations
to a fixed budget, …), the result is a pure function of the input and the
algorithm, so it is identical everywhere and can be unit-tested exactly. Use it
to compare algorithmic cost (e.g. "merge sort does 0.67× the comparisons of
insertion sort on this input"), not nanoseconds.

## API

```sml
structure Bench : sig
  structure Counter : sig
    type t
    val new   : unit -> t
    val tick  : t -> unit
    val add   : t -> int -> unit
    val count : t -> int
  end

  type measure   = { ops : int, checksum : int }
  type benchmark = { name : string, body : unit -> measure }
  type result    = { name : string, ops : int, checksum : int }

  val run      : benchmark -> result
  val runSuite : benchmark list -> result list

  structure Stats : sig
    val min    : int list -> int
    val max    : int list -> int
    val sum    : int list -> int
    val sumLarge : int list -> IntInf.int
    val mean   : int list -> real
    val median : int list -> real
  end

  exception ZeroBaseline
  val ratios : result list -> (string * real) list

  structure Lcg : sig
    type t
    val seed    : int -> t
    val next    : t -> int * t
    val nextMod : int -> t -> int * t
    val ints    : int -> int -> t -> int list
  end

  val report       : result list -> string
  val reportRatios : result list -> string
end
```

## Example

```sml
(* count comparisons inside any algorithm by threading a Counter *)
fun insSort counter xs =
  let fun ins y [] = [y]
        | ins y (z :: zs) =
            (Bench.Counter.tick counter; if y <= z then y::z::zs else z :: ins y zs)
      fun go [] = [] | go (x :: xs) = ins x (go xs)
  in go xs end

val bench = { name = "insertion",
              body = fn () => let val c = Bench.Counter.new ()
                                  val s = insSort c [5,4,3,2,1]
                              in { ops = Bench.Counter.count c,
                                   checksum = foldl op+ 0 s } end }

val { ops = 10, ... } = Bench.run bench   (* exactly 10 comparisons, always *)
```

Running [`examples/demo.sml`](examples/demo.sml) with `make example` prints:

```
Input: 20 LCG-generated ints in [0,1000)

Comparison-count benchmark (deterministic, NOT wall-clock):
benchmark  ops  checksum
---------  ---  --------
insertion   89     10596
merge       60     10596

Relative cost (op-count ratio vs baseline 'insertion'):
benchmark  ratio
---------  -----
insertion  1.00x
merge      0.67x

Op-count statistics across the suite:
  min    = 60
  max    = 89
  mean   = 74.50
  median = 74.50
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-bench
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-bench/bench.mlb` from your own `.mlb`
(MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                     smlpkg manifest
Makefile                                    MLton + Poly/ML targets
.github/workflows/ci.yml                    CI: MLton + Poly/ML
lib/github.com/sjqtentacles/sml-bench/
  bench.sig    BENCH signature
  bench.sml    Counter + run/runSuite + Stats + Lcg + reports
  sources.mlb
  bench.mlb
examples/
  demo.sml     two sorts compared by comparison count
test/
  harness.sml
  test.sml     exact op-counts, ratios, stats, LCG, reports (48 checks)
  entry.sml / main.sml
tools/polybuild
```

## Tests

48 deterministic checks: exact comparison counts for insertion sort
(`[5,4,3,2,1]` → 10, best-case `[1,2,3,4,5]` → 4) and merge sort
(`[5,4,3,2,1]` → 7) on fixed inputs; exact op-count ratios (`merge/insertion =
0.7`, `rev/asc = 2.5`); `min`/`max`/`sum`/`mean`/`median` (odd and even lengths,
unsorted input, empty-list `raise Empty`); seeded LCG determinism and range; and
byte-stable result/ratio report tables. Run `make all-tests` to verify identical
output under both compilers.

## License

MIT. See [LICENSE](LICENSE).
