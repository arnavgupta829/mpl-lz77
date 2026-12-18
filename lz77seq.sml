structure LZ77Seq :> COMPRESSOR =
struct

  open LZ77Common

  type compressed = token Seq.t

  val name = "lz77-seq"

  fun inverse (sa: int array) =
    let
      val rank = Array.array (Array.length sa, 0)
    in
      Array.appi (fn (s, p) => Array.update (rank, p, s)) sa;
      rank
    end

  fun nearest_smaller (sa: int array) =
    let
      val n = Array.length sa
      val left = Array.array (n, ~1)
      val right = Array.array (n, ~1)
      val stack = Array.array (n, 0)

      fun pop (v, s, top) =
        if top > 0 andalso Array.sub (sa, Array.sub (stack, top - 1)) > v then
          (Array.update (right, Array.sub (stack, top - 1), s); pop (v, s, top - 1))
        else
          top

      fun step (s, top) =
        if s >= n then
          ()
        else
          let
            val top = pop (Array.sub (sa, s), s, top)
          in
            if top > 0 then
              Array.update (left, s, Array.sub (stack, top - 1))
            else
              ();
            Array.update (stack, top, s);
            step (s + 1, top + 1)
          end
    in
      step (0, 0);
      (left, right)
    end

  fun walk (t: Word8.word Seq.t) (sa, rank, left, right) =
    let
      val n = Seq.length t

      fun match_at (i, s) =
        if s < 0 then
          (0, ~1)
        else
          (lcp t (i, Array.sub (sa, s)), Array.sub (sa, s))

      fun loop (i, acc) =
        if i >= n then
          acc
        else
          let
            val s = Array.sub (rank, i)
            val (len_l, src_l) = match_at (i, Array.sub (left, s))
            val (len_r, src_r) = match_at (i, Array.sub (right, s))
            val (len, src) = if len_l >= len_r then (len_l, src_l) else (len_r, src_r)
          in
            if len = 0 then
              loop (i + 1, Lit (Seq.nth t i) :: acc)
            else
              loop (i + len, Copy (src, len) :: acc)
          end
    in
      Seq.fromList (List.rev (loop (0, [])))
    end

  fun compress (t: Word8.word Seq.t) =
    let
      val sa = SuffixArray.seq t
      val rank = inverse sa
      val (left, right) = nearest_smaller sa
    in
      walk t (sa, rank, left, right)
    end

  val decompress = decode

end
