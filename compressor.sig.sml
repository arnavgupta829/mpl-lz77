signature COMPRESSOR =
sig
  type compressed
  val name: string
  val compress: Word8.word Seq.t -> compressed
  val decompress: compressed -> Word8.word Seq.t
  val size_bits_huffman: compressed -> int
end
