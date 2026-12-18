structure SizeModel =
struct

  fun bucket v =
    let
      fun loop (k, x) =
        if x <= 1 then
          k
        else
          loop (k + 1, x div 2)
    in
      loop (0, v)
    end

  val max_buckets = 64

  fun huffman_lengths (counts: int array) =
    let
      val sigma = Array.length counts
      val lens = Array.array (sigma, 0)
      val used = List.filter (fn s => Array.sub (counts, s) > 0) (List.tabulate (sigma, fn s => s))
      val m = List.length used
    in
      if m = 0 then
        lens
      else if m = 1 then
        (Array.update (lens, hd used, 1); lens)
      else
        let
          val total = 2 * m - 1
          val weight = Array.array (total, 0)
          val parent = Array.array (total, ~1)
          val alive = Array.array (total, false)
          val leaves = Array.fromList used

          val _ = Util.for (0, m) (fn i =>
            (Array.update (weight, i, Array.sub (counts, Array.sub (leaves, i)));
             Array.update (alive, i, true)))

          fun take_min limit =
            let
              fun is_better (i, best) =
                Array.sub (alive, i) andalso (best < 0 orelse Array.sub (weight, i) < Array.sub (weight, best))

              fun go (i, best) =
                if i >= limit then
                  best
                else if is_better (i, best) then
                  go (i + 1, i)
                else
                  go (i + 1, best)

              val b = go (0, ~1)
            in
              Array.update (alive, b, false);
              b
            end

          val _ = Util.for (m, total) (fn node =>
            let
              val a = take_min node
              val b = take_min node
            in
              Array.update (weight, node, Array.sub (weight, a) + Array.sub (weight, b));
              Array.update (parent, a, node);
              Array.update (parent, b, node);
              Array.update (alive, node, true)
            end)

          fun depth i =
            if Array.sub (parent, i) < 0 then
              0
            else
              1 + depth (Array.sub (parent, i))
        in
          Util.for (0, m) (fn i => Array.update (lens, Array.sub (leaves, i), depth i));
          lens
        end
    end

  fun huffman_bits (counts: int array) =
    let
      val lens = huffman_lengths counts

      fun loop (s, acc) =
        if s >= Array.length counts then
          acc
        else
          let
            val c = Array.sub (counts, s)
          in
            if c > 0 then
              loop (s + 1, acc + c * Array.sub (lens, s) + 5)
            else
              loop (s + 1, acc)
          end
    in
      loop (0, 0)
    end

end
