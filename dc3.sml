structure DC3 :>
sig
  val sa: Word8.word Seq.t -> int array
end =
struct

  val base_cutoff = 32768
  val merge_cutoff = 2048
  val grain = 8192
  val sort_block = 65536
  val digit_bits = 12

  val sub = Array.sub
  val upd = Array.update

  fun parfor (lo, hi) f = ForkJoin.parfor grain (lo, hi) f

  fun bits_for x = Int.max (1, Util.log2 x)
  fun shl (x, b) = Word64.toInt (Word64.<< (Word64.fromInt x, Word.fromInt b))
  fun shr (x, b) = Word64.toInt (Word64.>> (Word64.fromInt x, Word.fromInt b))
  fun low_mask b = Word64.- (Word64.<< (0w1, Word.fromInt b), 0w1)
  fun get_bits (x, lo, mask) = Word64.toInt (Word64.andb (Word64.>> (Word64.fromInt x, Word.fromInt lo), mask))
  fun ceil_div (a, b) = (a + b - 1) div b

  fun key_groups (kb, ib) =
    if 3 * kb <= 62 - ib then
      [[0, 1, 2]]
    else if 2 * kb <= 62 - ib then
      [[2], [0, 1]]
    else
      [[2], [1], [0]]

  fun sais_into (sym: int -> int, n, sigma, out: int array) =
    let
      val sa = SAIS.sais (Array.tabulate (n + 1, fn i => if i < n then sym i else 0), sigma + 1)
    in
      Util.for (0, n) (fn i => upd (out, i, sub (sa, i + 1)))
    end

  fun radix_pass (src: int array, dst: int array, m, shift, d) =
    let
      val num_buckets = Util.pow2 d
      val stride = Int.max (num_buckets, 16)
      val mask = low_mask d
      val num_blocks = Int.max (1, m div sort_block)
      val block_len = ceil_div (m, num_blocks)
      val cnt = ForkJoin.alloc (num_blocks * stride)

      fun digit x = get_bits (x, shift, mask)
      fun range b = (b * block_len, Int.min (m, (b + 1) * block_len))

      fun count_block b =
        let
          val base = b * stride
          val (lo, hi) = range b
        in
          Util.for (base, base + num_buckets) (fn k => upd (cnt, k, 0));
          Util.for (lo, hi) (fn i =>
            let
              val k = base + digit (sub (src, i))
            in
              upd (cnt, k, sub (cnt, k) + 1)
            end)
        end

      fun scatter_block b =
        let
          val base = b * stride
          val (lo, hi) = range b
        in
          Util.for (lo, hi) (fn i =>
            let
              val x = sub (src, i)
              val k = base + digit x
              val p = sub (cnt, k)
            in
              upd (cnt, k, p + 1);
              upd (dst, p, x)
            end)
        end

      val _ = ForkJoin.parfor 1 (0, num_blocks) count_block

      val totals = ForkJoin.alloc num_buckets
      val _ = ForkJoin.parfor 256 (0, num_buckets) (fn k =>
        upd (totals, k, Util.loop (0, num_blocks) 0 (fn (acc, b) => acc + sub (cnt, b * stride + k))))
      val _ = Util.loop (0, num_buckets) 0 (fn (acc, k) =>
        let
          val c = sub (totals, k)
        in
          upd (totals, k, acc);
          acc + c
        end)
      val _ = ForkJoin.parfor 256 (0, num_buckets) (fn k =>
        ignore (Util.loop (0, num_blocks) (sub (totals, k)) (fn (acc, b) =>
          let
            val c = sub (cnt, b * stride + k)
          in
            upd (cnt, b * stride + k, acc);
            acc + c
          end)))
    in
      ForkJoin.parfor 1 (0, num_blocks) scatter_block
    end

  fun radix_sort (a: int array, b: int array, m, lo, bits) =
    let
      val passes = ceil_div (bits, digit_bits)
      val d = ceil_div (bits, passes)

      fun go (k, a, b) =
        if k >= passes then
          (a, b)
        else
          (radix_pass (a, b, m, lo + k * d, Int.min (d, bits - k * d)); go (k + 1, b, a))
    in
      go (0, a, b)
    end

  fun blocked_scan (m, count: int -> int, emit: int * int -> unit) =
    let
      val num_blocks = Int.max (1, ceil_div (m, grain))
      val sums = ForkJoin.alloc num_blocks

      fun range b = (b * grain, Int.min (m, (b + 1) * grain))

      val _ = ForkJoin.parfor 1 (0, num_blocks) (fn b =>
        let
          val (lo, hi) = range b
        in
          upd (sums, b, Util.loop (lo, hi) 0 (fn (c, i) => c + count i))
        end)

      val total = Util.loop (0, num_blocks) 0 (fn (acc, b) =>
        let
          val c = sub (sums, b)
        in
          upd (sums, b, acc);
          acc + c
        end)

      val _ = ForkJoin.parfor 1 (0, num_blocks) (fn b =>
        let
          val (lo, hi) = range b
        in
          ignore (Util.loop (lo, hi) (sub (sums, b)) (fn (c, i) =>
            let
              val c' = c + count i
            in
              emit (i, c');
              c'
            end))
        end)
    in
      total
    end

  fun merge_into less (A: int array, alo, ahi, B: int array, blo, bhi, out: int array, at0) =
    let
      val na = ahi - alo
      val nb = bhi - blo

      fun merge_serial (i, j, k) =
        if i = ahi then
          Util.for (j, bhi) (fn q => upd (out, k + q - j, sub (B, q)))
        else if j = bhi then
          Util.for (i, ahi) (fn q => upd (out, k + q - i, sub (A, q)))
        else
          let
            val a = sub (A, i)
            val b = sub (B, j)
          in
            if less (a, b) then
              (upd (out, k, a); merge_serial (i + 1, j, k + 1))
            else
              (upd (out, k, b); merge_serial (i, j + 1, k + 1))
          end

      fun search (p, lo, hi) =
        if lo >= hi then
          lo
        else if p (lo + (hi - lo) div 2) then
          search (p, lo, lo + (hi - lo) div 2)
        else
          search (p, lo + (hi - lo) div 2 + 1, hi)

      fun split () =
        if na >= nb then
          (alo + na div 2, search (fn q => less (sub (A, alo + na div 2), sub (B, q)), blo, bhi))
        else
          (search (fn q => not (less (sub (A, q), sub (B, blo + nb div 2))), alo, ahi), blo + nb div 2)
    in
      if na + nb <= merge_cutoff then
        merge_serial (alo, blo, at0)
      else
        let
          val (i, j) = split ()
        in
          ForkJoin.par(
            fn _ => merge_into less (A, alo, i, B, blo, j, out, at0),
            fn _ => merge_into less (A, i, ahi, B, j, bhi, out, at0 + (i - alo) + (j - blo))
          );
          ()
        end
    end

  fun level (sym: int -> int, n, sigma, out: int array, W: int array, T: int array) =
    if n <= base_cutoff then
      sais_into (sym, n, sigma, out)
    else
      let
        val n0 = (n + 2) div 3
        val n02 = n0 + n div 3

        fun pos j = if j < n0 then 3 * j + 1 else 3 * (j - n0) + 2

        val kb = bits_for sigma
        val ib = bits_for (n02 - 1)
        val imask = low_mask ib
        fun idx x = Word64.toInt (Word64.andb (Word64.fromInt x, imask))

        val groups = key_groups (kb, ib)
        val single = List.length groups = 1
        fun group_key (g, p) = List.foldl (fn (c, acc) => shl (acc, kb) + sym (p + c)) 0 g

        val _ = parfor (0, n02) (fn j => upd (W, j, shl (group_key (hd groups, pos j), ib) + j))

        fun sort_group (g, (W, T)) =
          (if g = hd groups then
             ()
           else
             parfor (0, n02) (fn i =>
               let
                 val j = idx (sub (W, i))
               in
                 upd (W, i, shl (group_key (g, pos j), ib) + j)
               end);
           radix_sort (W, T, n02, ib, kb * List.length g))

        val (W, T) = List.foldl sort_group (W, T) groups

        fun triple_differs (a, b) =
          sym a <> sym b orelse sym (a + 1) <> sym (b + 1) orelse sym (a + 2) <> sym (b + 2)

        fun differs i =
          if i = 0 then
            true
          else if single then
            shr (sub (W, i), ib) <> shr (sub (W, i - 1), ib)
          else
            triple_differs (pos (idx (sub (W, i))), pos (idx (sub (W, i - 1))))

        val s12 = ForkJoin.alloc (n02 + 3)
        val _ = Util.for (n02, n02 + 3) (fn i => upd (s12, i, 0))
        val num_names = blocked_scan (n02, fn i => if differs i then 1 else 0, fn (i, c) => upd (s12, idx (sub (W, i)), c))

        val sa12 = ForkJoin.alloc n02
        val _ =
          if num_names < n02 then
            level (fn i => sub (s12, i), n02, num_names, sa12, W, T)
          else
            parfor (0, n02) (fn j => upd (sa12, sub (s12, j) - 1, j))

        val rk = ForkJoin.alloc (n + 3)
        val _ = Util.for (n, n + 3) (fn i => upd (rk, i, 0))
        val _ = parfor (0, n02) (fn i =>
          let
            val p = pos (sub (sa12, i))
          in
            upd (sa12, i, p);
            if p < n then upd (rk, p, i + 1) else ()
          end)

        val pb = bits_for (n - 1)
        val pmask = low_mask pb

        fun emit_mod0 (i, c) =
          if sub (sa12, i) mod 3 = 1 then
            upd (W, c - 1, shl (sym (sub (sa12, i) - 1), pb) + (sub (sa12, i) - 1))
          else
            ()

        val m0 = blocked_scan (n02, fn i => if sub (sa12, i) mod 3 = 1 then 1 else 0, emit_mod0)
        val (B, _) = radix_sort (W, T, m0, pb, kb)
        val _ = parfor (0, m0) (fn i => upd (B, i, Word64.toInt (Word64.andb (Word64.fromInt (sub (B, i)), pmask))))

        fun less (a, b) =
          let
            val ca = sym a
            val cb = sym b
          in
            if ca <> cb then
              ca < cb
            else if a mod 3 = 1 then
              sub (rk, a + 1) < sub (rk, b + 1)
            else
              let
                val da = sym (a + 1)
                val db = sym (b + 1)
              in
                if da <> db then
                  da < db
                else
                  sub (rk, a + 2) < sub (rk, b + 2)
              end
          end

        val a_start = if n mod 3 = 1 then 1 else 0
      in
        merge_into less (sa12, a_start, n02, B, 0, m0, out, 0)
      end

  fun sa (t: Word8.word Seq.t) =
    let
      val n = Seq.length t
      val n02 = (n + 2) div 3 + n div 3
      val out = ForkJoin.alloc n
    in
      level (fn i => if i < n then Word8.toInt (Seq.nth t i) + 1 else 0, n, 256, out, ForkJoin.alloc n02, ForkJoin.alloc n02);
      out
    end

end
