structure LZ77Common =
struct

  datatype token = Lit of Word8.word | Copy of int * int

  fun token_len (Lit _) = 1 | token_len (Copy (_, len)) = len

  fun decoded_length (toks: token Seq.t) =
    let
      fun loop (k, acc) =
        if k >= Seq.length toks then
          acc
        else
          loop (k + 1, acc + token_len (Seq.nth toks k))
    in
      loop (0, 0)
    end

  fun decode (toks: token Seq.t) =
    let
      val n = decoded_length toks
      val out = Array.array (n, 0w0: Word8.word)

      fun copy (src, dst, len) =
        Util.for (0, len) (fn k => Array.update (out, dst + k, Array.sub (out, src + k)))

      fun loop (k, pos) =
        if k >= Seq.length toks then
          ()
        else
          case Seq.nth toks k of
            Lit c => (Array.update (out, pos, c); loop (k + 1, pos + 1))
          | Copy (src, len) => (copy (src, pos, len); loop (k + 1, pos + len))
    in
      loop (0, 0);
      Seq.fromArraySeq (ArraySlice.full out)
    end

  fun lcp (t: Word8.word Seq.t) (i, j) =
    let
      val n = Seq.length t

      fun loop k =
        if i + k < n andalso j + k < n andalso Seq.nth t (i + k) = Seq.nth t (j + k) then
          loop (k + 1)
        else
          k
    in
      loop 0
    end

  fun size_bits_huffman (toks: token Seq.t) =
    let
      val litlen = Array.array (256 + SizeModel.max_buckets, 0)
      val dist = Array.array (SizeModel.max_buckets, 0)

      fun inc (a, i) = Array.update (a, i, Array.sub (a, i) + 1)

      fun loop (k, pos, extra) =
        if k >= Seq.length toks then
          extra
        else
          case Seq.nth toks k of
            Lit c => (inc (litlen, Word8.toInt c); loop (k + 1, pos + 1, extra))
          | Copy (src, len) =>
              let
                val bl = SizeModel.bucket len
                val bd = SizeModel.bucket (pos - src)
              in
                inc (litlen, 256 + bl);
                inc (dist, bd);
                loop (k + 1, pos + len, extra + bl + bd)
              end

      val extra = loop (0, 0, 0)
    in
      SizeModel.huffman_bits litlen + SizeModel.huffman_bits dist + extra
    end

end
