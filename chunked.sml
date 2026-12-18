functor Chunked
  (structure C: COMPRESSOR
   val name: string
   val chunk_size: unit -> int) :> COMPRESSOR =
struct

  type compressed = {parts: C.compressed array, lens: int array}

  val name = name

  val header_bits = 32

  fun compress (t: Word8.word Seq.t) =
    let
      val n = Seq.length t
      val b = chunk_size ()
      val k = (n + b - 1) div b

      val lens = Array.tabulate (k, fn j => Int.min (b, n - j * b))
      val parts = SeqBasis.tabulate 1 (0, k) (fn j => C.compress (Seq.subseq t (j * b, Array.sub (lens, j))))
    in
      {parts = parts, lens = lens}
    end

  fun decompress ({parts, ...}: compressed) =
    let
      val outs = SeqBasis.tabulate 1 (0, Array.length parts) (fn j => C.decompress (Array.sub (parts, j)))
    in
      Seq.flatten (Seq.fromArraySeq (ArraySlice.full outs))
    end

  fun sum_sizes f ({parts, ...}: compressed) =
    SeqBasis.reduce 1 op+ 0 (0, Array.length parts) (fn j => f (Array.sub (parts, j)) + header_bits)

  val size_bits_huffman = sum_sizes C.size_bits_huffman

end
