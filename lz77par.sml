structure LZ77Par :> COMPRESSOR =
struct

  open LZ77Common

  type compressed = token Seq.t

  val name = "lz77-par"

  val grain = 2048
  val block_size = 128
  val chain_block = 4096

  fun tab n f = SeqBasis.tabulate grain (0, n) f
  fun parfor (lo, hi) f = ForkJoin.parfor grain (lo, hi) f
  fun pow2 k = Word64.toInt (Word64.<< (0w1, Word.fromInt k))

  type sparse_table = {levels: int array array, logs: int array}

  fun build_sparse_table (a: int array) =
    let
      val n = Array.length a

      fun build (prev, k, acc) =
        if 2 * pow2 k > n then
          Array.fromList (List.rev acc)
        else
          let
            val half = pow2 k
            val next = tab (n - 2 * half + 1) (fn j => Int.min (Array.sub (prev, j), Array.sub (prev, j + half)))
          in
            build (next, k + 1, next :: acc)
          end

      val levels =
        if n = 0 then
          Array.fromList []
        else
          build (a, 0, [a])

      val logs = ForkJoin.alloc (n + 1)
      val _ = Array.update (logs, 0, 0)
      val _ = Util.for (0, Array.length levels) (fn k =>
        parfor (pow2 k, Int.min (pow2 (k + 1), n + 1)) (fn x => Array.update (logs, x, k)))
    in
      {levels = levels, logs = logs}
    end

  fun sparse_min ({levels, logs}: sparse_table) (lo, hi) =
    let
      val k = Array.sub (logs, hi - lo + 1)
      val level = Array.sub (levels, k)
    in
      Int.min (Array.sub (level, lo), Array.sub (level, hi - pow2 k + 1))
    end

  type blocks = {a: int array, pre: int array, suf: int array, mins: int array, st: sparse_table}

  fun build_blocks (a: int array) =
    let
      val n = Array.length a
      val num_blocks = (n + block_size - 1) div block_size
      val pre = ForkJoin.alloc n
      val suf = ForkJoin.alloc n

      fun fill_block b =
        let
          val lo = b * block_size
          val hi = Int.min (n, lo + block_size)
        in
          Array.update (pre, lo, Array.sub (a, lo));
          Util.for (lo + 1, hi) (fn i => Array.update (pre, i, Int.min (Array.sub (pre, i - 1), Array.sub (a, i))));
          Array.update (suf, hi - 1, Array.sub (a, hi - 1));
          Util.forBackwards (lo, hi - 1) (fn i => Array.update (suf, i, Int.min (Array.sub (suf, i + 1), Array.sub (a, i))))
        end

      val _ = ForkJoin.parfor 16 (0, num_blocks) fill_block
      val mins = tab num_blocks (fn b => Array.sub (suf, b * block_size))
    in
      {a = a, pre = pre, suf = suf, mins = mins, st = build_sparse_table mins}
    end

  fun range_min ({a, pre, suf, st, ...}: blocks) (lo, hi) =
    let
      val bl = lo div block_size
      val bh = hi div block_size

      fun scan (i, m) =
        if i > hi then
          m
        else
          scan (i + 1, Int.min (m, Array.sub (a, i)))
    in
      if bl = bh then
        scan (lo + 1, Array.sub (a, lo))
      else if bh - bl >= 2 then
        Int.min (Int.min (Array.sub (suf, lo), Array.sub (pre, hi)), sparse_min st (bl + 1, bh - 1))
      else
        Int.min (Array.sub (suf, lo), Array.sub (pre, hi))
    end

  fun nearest_smaller ({a = sa, pre, suf, mins, st = {levels = bst, ...}}: blocks) =
    let
      val n = Array.length sa
      val num_blocks = Array.length mins
      val num_levels = Array.length bst
      val left = ForkJoin.alloc n
      val right = ForkJoin.alloc n

      fun block_left (b, v) =
        let
          fun go (k, pos) =
            if k < 0 then
              pos - 1
            else if pos - pow2 k >= 0 andalso Array.sub (Array.sub (bst, k), pos - pow2 k) > v then
              go (k - 1, pos - pow2 k)
            else
              go (k - 1, pos)
        in
          go (num_levels - 1, b)
        end

      fun block_right (b, v) =
        let
          fun go (k, pos) =
            if k < 0 then
              (if pos >= num_blocks then ~1 else pos)
            else if pos + pow2 k <= num_blocks andalso Array.sub (Array.sub (bst, k), pos) > v then
              go (k - 1, pos + pow2 k)
            else
              go (k - 1, pos)
        in
          go (num_levels - 1, b + 1)
        end

      fun last_below (b, v) =
        let
          fun go (lo, hi) =
            if hi - lo <= 1 then
              lo
            else if Array.sub (suf, (lo + hi) div 2) < v then
              go ((lo + hi) div 2, hi)
            else
              go (lo, (lo + hi) div 2)
        in
          go (b * block_size, Int.min (n, (b + 1) * block_size))
        end

      fun first_below (b, v) =
        let
          fun go (lo, hi) =
            if hi - lo <= 1 then
              hi
            else if Array.sub (pre, (lo + hi) div 2) < v then
              go (lo, (lo + hi) div 2)
            else
              go ((lo + hi) div 2, hi)
        in
          go (b * block_size - 1, Int.min (n, (b + 1) * block_size) - 1)
        end

      fun do_block b =
        let
          val lo = b * block_size
          val hi = Int.min (n, lo + block_size)
          val stack = Array.array (hi - lo, 0)

          fun pop (v, s, top) =
            if top > 0 andalso Array.sub (sa, Array.sub (stack, top - 1)) > v then
              (Array.update (right, Array.sub (stack, top - 1), s); pop (v, s, top - 1))
            else
              top

          fun step (s, top) =
            if s >= hi then
              Util.for (0, top) (fn k => Array.update (right, Array.sub (stack, k), ~2))
            else
              let
                val top = pop (Array.sub (sa, s), s, top)
              in
                Array.update (left, s, if top > 0 then Array.sub (stack, top - 1) else ~2);
                Array.update (stack, top, s);
                step (s + 1, top + 1)
              end

          fun fix_left s =
            case block_left (b, Array.sub (sa, s)) of
              ~1 => ~1
            | b' => last_below (b', Array.sub (sa, s))

          fun fix_right s =
            case block_right (b, Array.sub (sa, s)) of
              ~1 => ~1
            | b' => first_below (b', Array.sub (sa, s))
        in
          step (lo, 0);
          Util.for (lo, hi) (fn s =>
            (if Array.sub (left, s) = ~2 then Array.update (left, s, fix_left s) else ();
             if Array.sub (right, s) = ~2 then Array.update (right, s, fix_right s) else ()))
        end
    in
      ForkJoin.parfor 16 (0, num_blocks) do_block;
      (left, right)
    end

  fun lpf_and_src (sa, rank, lcp_min, left, right) =
    let
      val n = Array.length sa
      val lpf = ForkJoin.alloc n
      val src = ForkJoin.alloc n

      fun one i =
        let
          val s = Array.sub (rank, i)
          val l = Array.sub (left, s)
          val r = Array.sub (right, s)
          val len_l = if l < 0 then 0 else lcp_min (l + 1, s)
          val len_r = if r < 0 then 0 else lcp_min (s + 1, r)
        in
          if len_l >= len_r then
            (Array.update (lpf, i, len_l); Array.update (src, i, if l < 0 then ~1 else Array.sub (sa, l)))
          else
            (Array.update (lpf, i, len_r); Array.update (src, i, Array.sub (sa, r)))
        end
    in
      parfor (0, n) one;
      (lpf, src)
    end

  fun next_array (lpf: int array) =
    let
      val n = Array.length lpf
    in
      tab (n + 1) (fn i =>
        if i = n then
          n
        else
          Int.min (i + Int.max (Array.sub (lpf, i), 1), n))
    end

  fun factor_starts (next: int array) =
    let
      val n = Array.length next - 1
      val num_blocks = (n + chain_block - 1) div chain_block
      val exit = ForkJoin.alloc n
      val cnt = ForkJoin.alloc n

      fun block_hi i = Int.min (n, (i div chain_block + 1) * chain_block)

      fun chain_block_counts b =
        let
          val lo = b * chain_block
          val hi = block_hi lo
        in
          Util.forBackwards (lo, hi) (fn i =>
            if Array.sub (next, i) >= hi then
              (Array.update (exit, i, Array.sub (next, i)); Array.update (cnt, i, 1))
            else
              (Array.update (exit, i, Array.sub (exit, Array.sub (next, i)));
               Array.update (cnt, i, Array.sub (cnt, Array.sub (next, i)) + 1)))
        end

      val _ = ForkJoin.parfor 1 (0, num_blocks) chain_block_counts

      fun entries (e, acc) =
        if e >= n then
          List.rev acc
        else
          entries (Array.sub (exit, e), e :: acc)

      val ents = Array.fromList (entries (0, []))
      val num_ents = Array.length ents

      val offs = Array.array (num_ents + 1, 0)
      val _ = Util.for (0, num_ents) (fn k =>
        Array.update (offs, k + 1, Array.sub (offs, k) + Array.sub (cnt, Array.sub (ents, k))))

      val starts = ForkJoin.alloc (Array.sub (offs, num_ents))

      fun walk_chain (p, j, hi) =
        if p >= hi then
          ()
        else
          (Array.update (starts, j, p); walk_chain (Array.sub (next, p), j + 1, hi))

      val _ = ForkJoin.parfor 1 (0, num_ents) (fn k =>
        walk_chain (Array.sub (ents, k), Array.sub (offs, k), block_hi (Array.sub (ents, k))))
    in
      starts
    end

  fun tokens (t: Word8.word Seq.t) (starts: int array, lpf, src) =
    Seq.tabulate (fn k =>
      let
        val p = Array.sub (starts, k)
        val len = Array.sub (lpf, p)
      in
        if len = 0 then
          Lit (Seq.nth t p)
        else
          Copy (Array.sub (src, p), len)
      end) (Array.length starts)

  fun compress (t: Word8.word Seq.t) =
    if Seq.length t = 0 then
      Seq.empty ()
    else
      let
        val sa = SuffixArray.par t
        val rank = SuffixArray.inverse sa
        val lcp = SuffixArray.lcp_par t sa

        val (sa_blocks, lcp_blocks) = ForkJoin.par(
          fn _ => build_blocks sa,
          fn _ => build_blocks lcp
        )

        val (left, right) = nearest_smaller sa_blocks
        val (lpf, src) = lpf_and_src (sa, rank, range_min lcp_blocks, left, right)
        val starts = factor_starts (next_array lpf)
      in
        tokens t (starts, lpf, src)
      end

  val decompress = decode

end
