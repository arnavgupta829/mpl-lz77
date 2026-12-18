structure CLA = CommandLineArgs

val impl = CLA.parseString "impl" "lz77-seq"
val input_file = CLA.parseString "input" ""
val n = CLA.parseInt "n" 1000000
val alphabet = CLA.parseInt "alphabet" 4
val seed = CLA.parseInt "seed" 15210
val chunk_bytes = CLA.parseInt "chunk" (1024 * 1024)
val do_check = CLA.parseFlag "check" orelse List.exists (fn a => a = "-check") (CommandLine.arguments ())

val _ =
  if chunk_bytes < 1 then
    Util.die "bad -chunk"
  else
    ()

fun read_file path =
  let
    val ins = BinIO.openIn path
    val v = BinIO.inputAll ins
  in
    BinIO.closeIn ins;
    Seq.tabulate (fn i => Word8Vector.sub (v, i)) (Word8Vector.length v)
  end

fun random_input len =
  Seq.tabulate (fn i => Word8.fromInt (Char.ord #"a" + Util.hash (seed + i) mod alphabet)) len

val (input_name, input) =
  if input_file <> "" then
    (OS.Path.file input_file, read_file input_file)
  else
    ("random n=" ^ Int.toString n ^ " alphabet=" ^ Int.toString alphabet, random_input n)

val len = Seq.length input

fun say s = print (s ^ "\n")
fun secs tm = Time.fmt 4 tm ^ "s"

fun ok_or_fail b =
  if b then
    "ok"
  else
    "FAIL"

fun bits_per_byte b =
  if len = 0 then
    "0"
  else
    Real.fmt (StringCvt.FIX (SOME 3)) (real b / real len)

fun same_bytes (a: Word8.word Seq.t, b: Word8.word Seq.t) =
  Seq.length a = Seq.length b
  andalso SeqBasis.reduce 10000 (fn (x, y) => x andalso y) true (0, Seq.length a) (fn i => Seq.nth a i = Seq.nth b i)

structure LZ77Chunk = Chunked
  (structure C = LZ77Seq
   val name = "lz77-chunk"
   fun chunk_size () = chunk_bytes)

fun print_header () =
  (say ("impl " ^ impl);
   say ("input " ^ input_name);
   say ("n " ^ Int.toString len);
   say ("procs " ^ Int.toString Concurrency.numberOfProcessors))

fun run (compress, decompress, size_huffman, check) =
  let
    val (c, compress_time) = Util.getTime (fn _ => compress input)
    val (out, decompress_time) = Util.getTime (fn _ => decompress c)
    val bits_huffman = size_huffman c
  in
    print_header ();
    say ("compress " ^ secs compress_time);
    say ("decompress " ^ secs decompress_time);
    say ("round trip: " ^ ok_or_fail (same_bytes (input, out)));
    say ("size huffman " ^ Int.toString bits_huffman ^ " bits (" ^ bits_per_byte bits_huffman ^ " bits/byte)");
    if check andalso do_check then
      say ("check vs lz77-seq: " ^ ok_or_fail (same_bytes (out, LZ77Seq.decompress (LZ77Seq.compress input))))
    else
      ()
  end

val _ =
  case impl of
    "lz77-seq" => run (LZ77Seq.compress, LZ77Seq.decompress, LZ77Seq.size_bits_huffman, false)
  | "lz77-par" => run (LZ77Par.compress, LZ77Par.decompress, LZ77Par.size_bits_huffman, true)
  | "lz77-chunk" => run (LZ77Chunk.compress, LZ77Chunk.decompress, LZ77Chunk.size_bits_huffman, true)
  | _ => Util.die ("unknown -impl " ^ impl)
