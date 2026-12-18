structure SuffixArray :>
sig
  val seq: Word8.word Seq.t -> int array
  val par: Word8.word Seq.t -> int array
  val inverse: int array -> int array
  val lcp_par: Word8.word Seq.t -> int array -> int array
end =
struct

  val grain = 2048

  fun parfor (lo, hi) f = ForkJoin.parfor grain (lo, hi) f

  fun seq (t: Word8.word Seq.t) =
    let
      val n = Seq.length t
    in
      if n = 0 then
        Array.array (0, 0)
      else
        let
          val s = Array.tabulate (n + 1, fn i => if i = n then 0 else Word8.toInt (Seq.nth t i) + 1)
          val sa = SAIS.sais (s, 257)
        in
          Array.tabulate (n, fn i => Array.sub (sa, i + 1))
        end
    end

  val par = DC3.sa

  fun inverse (sa: int array) =
    let
      val rank = ForkJoin.alloc (Array.length sa)
    in
      parfor (0, Array.length sa) (fn s => Array.update (rank, Array.sub (sa, s), s));
      rank
    end

  fun lcp_range (t, sa, rank, plcp) (lo, hi) =
    let
      val n = Seq.length t

      fun extend (i, j, h) =
        if i + h < n andalso j + h < n andalso Seq.nth t (i + h) = Seq.nth t (j + h) then
          extend (i, j, h + 1)
        else
          h

      fun go (i, h) =
        if i >= hi then
          ()
        else if Array.sub (rank, i) = 0 then
          (Array.update (plcp, i, 0); go (i + 1, 0))
        else
          let
            val j = Array.sub (sa, Array.sub (rank, i) - 1)
            val h = extend (i, j, h)
          in
            Array.update (plcp, i, h);
            go (i + 1, Int.max (h - 1, 0))
          end
    in
      go (lo, 0)
    end

  fun lcp_par (t: Word8.word Seq.t) (sa: int array) =
    let
      val n = Array.length sa
      val rank = inverse sa
      val plcp = ForkJoin.alloc n

      val num_blocks = Int.max (1, Int.min (n div 4096, 8 * Concurrency.numberOfProcessors))
      val block_size = (n + num_blocks - 1) div num_blocks
      val _ = ForkJoin.parfor 1 (0, num_blocks) (fn b =>
        lcp_range (t, sa, rank, plcp) (b * block_size, Int.min (n, (b + 1) * block_size)))

      val lcp = ForkJoin.alloc n
    in
      parfor (0, n) (fn i => Array.update (lcp, Array.sub (rank, i), Array.sub (plcp, i)));
      lcp
    end

end
