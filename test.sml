fun bytes_of_string s =
  Seq.fromList (List.map (Word8.fromInt o Char.ord) (String.explode s))

fun tab_bytes n f =
  Seq.tabulate (fn i => Word8.fromInt (f i)) n

fun random_bytes {n, alpha, seed} =
  tab_bytes n (fn i =>
    if alpha <= 26 then
      Char.ord #"a" + Util.hash (seed * 1000003 + i) mod alpha
    else
      Util.hash (seed * 1000003 + i) mod alpha)

fun fib_string len =
  let
    fun build (a, b) =
      if String.size b >= len then
        b
      else
        build (b, b ^ a)
  in
    bytes_of_string (String.substring (build ("b", "a"), 0, len))
  end

fun aaaa n = tab_bytes n (fn _ => Char.ord #"a")
fun abab n = tab_bytes n (fn i => Char.ord #"a" + i mod 2)

fun first_diff (a: Word8.word Seq.t, b: Word8.word Seq.t) =
  let
    fun go i =
      if i >= Seq.length a then
        NONE
      else if Seq.nth a i = Seq.nth b i then
        go (i + 1)
      else
        SOME ("differ at " ^ Int.toString i)
  in
    if Seq.length a <> Seq.length b then
      SOME ("lengths " ^ Int.toString (Seq.length a) ^ " vs " ^ Int.toString (Seq.length b))
    else
      go 0
  end

fun compare (label, out, expected) =
  case first_diff (out, expected) of
    NONE => []
  | SOME msg => [label ^ ": " ^ msg]

val failures = ref 0

fun run_group name cases =
  let
    val results = List.map (fn (case_name, f) => (case_name, f () handle e => ["raised " ^ exnMessage e])) cases
    val bad = List.filter (fn (_, errs) => not (List.null errs)) results
  in
    if List.null bad then
      print ("ok    " ^ name ^ " (" ^ Int.toString (List.length cases) ^ ")\n")
    else
      (failures := !failures + 1;
       print ("FAIL  " ^ name ^ " (" ^ Int.toString (List.length bad) ^ "/" ^ Int.toString (List.length cases) ^ ")\n");
       List.app (fn (case_name, errs) => List.app (fn e => print ("        " ^ case_name ^ ": " ^ e ^ "\n")) errs) bad)
  end

val edge_inputs =
  [ ("empty", bytes_of_string "")
  , ("1 byte", bytes_of_string "x")
  , ("2 bytes same", bytes_of_string "aa")
  , ("2 bytes distinct", bytes_of_string "ab")
  , ("abbaabbbaaabab", bytes_of_string "abbaabbbaaabab")
  , ("no repeats (a-z)", bytes_of_string "abcdefghijklmnopqrstuvwxyz")
  , ("256 distinct bytes", tab_bytes 256 (fn i => i))
  , ("256 distinct bytes, descending", tab_bytes 256 (fn i => 255 - i))
  , ("all 256 twice", tab_bytes 512 (fn i => i mod 256))
  , ("zero bytes (1000)", tab_bytes 1000 (fn _ => 0))
  , ("aaaa (2000)", aaaa 2000)
  , ("abab (2000)", abab 2000)
  , ("fibonacci (1597)", fib_string 1597)
  ]

fun small_random alpha n seed =
  ("alphabet " ^ Int.toString alpha ^ " n=" ^ Int.toString n ^ " seed=" ^ Int.toString seed,
   random_bytes {n = n, alpha = alpha, seed = seed})

val small_inputs =
  List.concat (List.map (fn alpha =>
    List.concat (List.map (fn n =>
      List.map (small_random alpha n) [1, 2])
    [2, 3, 7, 10, 100, 1000, 2000]))
  [2, 4, 26, 256])

fun large_group n =
  [ ("random alphabet 2 (" ^ Int.toString n ^ ")", random_bytes {n = n, alpha = 2, seed = n})
  , ("random alphabet 4 (" ^ Int.toString n ^ ")", random_bytes {n = n, alpha = 4, seed = n + 1})
  , ("random alphabet 256 (" ^ Int.toString n ^ ")", random_bytes {n = n, alpha = 256, seed = n + 2})
  , ("aaaa (" ^ Int.toString n ^ ")", aaaa n)
  , ("abab (" ^ Int.toString n ^ ")", abab n)
  , ("fibonacci (" ^ Int.toString n ^ ")", fib_string n)
  ]

val large_inputs =
  List.concat (List.map large_group [30000, 30001, 30002])
  @ [ ("zero bytes (20000)", tab_bytes 20000 (fn _ => 0))
    , ("random alphabet 26 (200000)", random_bytes {n = 200000, alpha = 26, seed = 23})
    , ("fibonacci (300001)", fib_string 300001)
    , ("random alphabet 4 (300002)", random_bytes {n = 300002, alpha = 4, seed = 9})
    ]

val all_inputs = edge_inputs @ small_inputs @ large_inputs

val test_chunk = ref 1

structure LZ77Chunk = Chunked
  (structure C = LZ77Seq
   val name = "lz77-chunk"
   fun chunk_size () = !test_chunk)

fun seq_out t = LZ77Seq.decompress (LZ77Seq.compress t)

fun check_par t =
  let
    val expected = seq_out t
  in
    compare ("seq vs input", expected, t)
    @ compare ("par vs seq", LZ77Par.decompress (LZ77Par.compress t), expected)
  end

fun check_chunk (t, b) =
  (test_chunk := b;
   compare ("chunk vs seq", LZ77Chunk.decompress (LZ77Chunk.compress t), seq_out t))

val chunk_inputs =
  [ ("empty", bytes_of_string "")
  , ("1 byte", bytes_of_string "x")
  , ("random alphabet 4 (10007)", random_bytes {n = 10007, alpha = 4, seed = 11})
  , ("random alphabet 256 (5000)", random_bytes {n = 5000, alpha = 256, seed = 12})
  , ("aaaa (3000)", aaaa 3000)
  , ("fibonacci (4181)", fib_string 4181)
  ]

fun chunk_cases (name, t) =
  List.map (fn b => (name ^ ", chunk " ^ Int.toString b, fn _ => check_chunk (t, b)))
    [1, 3, 100, 1000, 4096, Int.max (1, Seq.length t), Seq.length t + 5]

val _ = run_group "lz77-par" (List.map (fn (name, t) => (name, fn _ => check_par t)) all_inputs)
val _ = run_group "lz77-chunk" (List.concat (List.map chunk_cases chunk_inputs))

val _ =
  if !failures = 0 then
    print "all ok\n"
  else
    (print (Int.toString (!failures) ^ " groups failed\n");
     OS.Process.exit OS.Process.failure)
