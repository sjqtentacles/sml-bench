(* bench.sml - a deterministic, count-based micro-benchmark harness.

   No wall clock, FFI, threads or environment randomness anywhere: the measured
   quantity is an explicit operation count reported by each benchmark body, so
   every result is exactly reproducible under MLton and Poly/ML. The only
   mutable state is a local per-run Counter (an int ref), which does not affect
   determinism. *)

structure Bench :> BENCH =
struct

  (* real formatter: forced decimal, '-' instead of '~' *)
  fun fmtReal n r =
    let val s = Real.fmt (StringCvt.FIX (SOME n)) r
    in if String.isPrefix "~" s then "-" ^ String.extract (s, 1, NONE) else s end

  (* same sign convention for integers *)
  fun fmtInt n =
    String.map (fn #"~" => #"-" | c => c) (Int.toString n)

  (* ---- Counter ---- *)
  structure Counter =
  struct
    type t = int ref
    fun new () = ref 0
    fun tick c = c := !c + 1
    fun add c n = c := !c + n
    fun count c = !c
  end

  type measure   = { ops : int, checksum : int }
  type benchmark = { name : string, body : unit -> measure }
  type result    = { name : string, ops : int, checksum : int }

  fun run ({ name, body } : benchmark) : result =
    let val { ops, checksum } = body ()
    in { name = name, ops = ops, checksum = checksum } end

  fun runSuite bs = List.map run bs

  (* ---- Stats ---- *)
  structure Stats =
  struct
    fun min [] = raise Empty
      | min (x :: xs) = List.foldl Int.min x xs
    fun max [] = raise Empty
      | max (x :: xs) = List.foldl Int.max x xs
    fun sum xs = List.foldl op+ 0 xs
    fun sumLarge xs =
      List.foldl (fn (x, acc) => IntInf.fromInt x + acc) (0 : IntInf.int) xs
    fun mean [] = raise Empty
      | mean xs = Real.fromLargeInt (sumLarge xs) / Real.fromInt (List.length xs)

    (* uninstrumented insertion sort for the median *)
    fun isort [] = []
      | isort (x :: xs) =
          let
            fun ins y [] = [y]
              | ins y (z :: zs) = if y <= z then y :: z :: zs else z :: ins y zs
          in ins x (isort xs) end

    fun median [] = raise Empty
      | median xs =
          let
            val s = isort xs
            val n = List.length s
            fun nth k = List.nth (s, k)
          in
            if n mod 2 = 1 then Real.fromInt (nth (n div 2))
            else (Real.fromInt (nth (n div 2 - 1)) + Real.fromInt (nth (n div 2))) / 2.0
          end
  end

  fun ratios (results : result list) =
    case results of
        [] => []
      | ({ ops = base, ... } :: _) =>
          let
            val b = Real.fromInt base
            (* a zero baseline: equal cost is 1.0, any other is infinite *)
            fun ratio ops =
              if ops = base then 1.0 else Real.fromInt ops / b
          in List.map (fn { name, ops, ... } => (name, ratio ops)) results end

  (* ---- Lcg (Numerical-Recipes constants, modulo 2^32 via Word32) ---- *)
  structure Lcg =
  struct
    type t = Word32.word
    fun seed n = Word32.fromInt n
    fun step s = Word32.+ (Word32.* (s, 0w1664525), 0w1013904223)
    fun next s =
      let
        val s' = step s
        val v = Word32.toInt (Word32.andb (s', 0wx7FFFFFFF))   (* [0, 2^31) *)
      in (v, s') end
    (* The low bits of a power-of-two-modulus LCG have tiny periods (bit 0 just
       alternates), and v mod m passes them on when m is even or near 2^31. For
       those m take the top k bits, k = bit length of m-1, and redraw while the
       value is not below m. A small odd m mixes in the high bits, so it keeps
       v mod m and with it the sequences of earlier releases. *)
    fun nextMod m s =
      if m < 1 orelse Int.toLarge m > 2147483648 then raise Domain
      else if m <= 65535 andalso m mod 2 = 1 then
        let val (v, s') = next s in (v mod m, s') end
      else
        let
          fun bits (0w0 : Word32.word, k) = k
            | bits (w, k) = bits (Word32.>> (w, 0w1), k + 0w1)
          val shift = Word.- (0w32, bits (Word32.fromInt (m - 1), 0w0))
          fun draw st =
            let
              val st' = step st
              val v = Word32.toInt (Word32.>> (st', shift))
            in if v < m then (v, st') else draw st' end
        in draw s end
    fun ints n m s =
      let
        fun go (0, _, acc) = List.rev acc
          | go (k, st, acc) =
              let val (v, st') = nextMod m st
              in go (k - 1, st', v :: acc) end
      in if n < 0 then raise Size else go (n, s, []) end
  end

  (* ---- reporting ---- *)
  (* width in UTF-8 code points: every byte but the continuation bytes *)
  fun width s =
    CharVector.foldl
      (fn (c, n) => if c >= #"\128" andalso c <= #"\191" then n else n + 1) 0 s
  fun spaces n = String.implode (List.tabulate (Int.max (n, 0), fn _ => #" "))
  fun padR w s = s ^ spaces (w - width s)
  fun padL w s = spaces (w - width s) ^ s
  fun dashes w = String.implode (List.tabulate (w, fn _ => #"-"))

  fun maxLen strs = List.foldl Int.max 0 (List.map width strs)

  fun report (results : result list) =
    let
      val names = List.map #name results
      val opsS  = List.map (fn r => fmtInt (#ops r)) results
      val chkS  = List.map (fn r => fmtInt (#checksum r)) results
      val nameW = maxLen ("benchmark" :: names)
      val opsW  = maxLen ("ops" :: opsS)
      val chkW  = maxLen ("checksum" :: chkS)
      val header = padR nameW "benchmark" ^ "  " ^ padL opsW "ops" ^ "  " ^ padL chkW "checksum"
      val sep    = dashes nameW ^ "  " ^ dashes opsW ^ "  " ^ dashes chkW
      fun row (r : result) =
        padR nameW (#name r) ^ "  " ^ padL opsW (fmtInt (#ops r))
        ^ "  " ^ padL chkW (fmtInt (#checksum r))
      val lines = header :: sep :: List.map row results
    in String.concatWith "\n" lines ^ "\n" end

  fun reportRatios (results : result list) =
    let
      val rs = ratios results
      val names = List.map #1 rs
      fun rstr r = fmtReal 2 r ^ "x"
      val ratS = List.map (fn (_, r) => rstr r) rs
      val nameW = maxLen ("benchmark" :: names)
      val ratW  = maxLen ("ratio" :: ratS)
      val header = padR nameW "benchmark" ^ "  " ^ padL ratW "ratio"
      val sep    = dashes nameW ^ "  " ^ dashes ratW
      fun row (name, r) = padR nameW name ^ "  " ^ padL ratW (rstr r)
      val lines = header :: sep :: List.map row rs
    in String.concatWith "\n" lines ^ "\n" end
end
