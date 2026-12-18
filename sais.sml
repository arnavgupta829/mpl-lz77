structure SAIS =
struct

  fun sais (s: int array, sigma: int) =
    let
      val n = Array.length s
      val sub = Array.sub
      val upd = Array.update
    in
      if n = 1 then
        Array.array (1, 0)
      else
        let
          val is_s = Array.array (n, true)
          val _ = Util.forBackwards (0, n - 1) (fn i =>
            upd (is_s, i, sub (s, i) < sub (s, i + 1) orelse (sub (s, i) = sub (s, i + 1) andalso sub (is_s, i + 1))))

          fun is_lms i = i > 0 andalso sub (is_s, i) andalso not (sub (is_s, i - 1))

          val counts = Array.array (sigma, 0)
          val _ = Util.for (0, n) (fn i => upd (counts, sub (s, i), sub (counts, sub (s, i)) + 1))

          val bkt = Array.array (sigma, 0)
          val sa = Array.array (n, ~1)

          fun bucket_heads () =
            ignore (Array.foldli (fn (c, k, acc) => (upd (bkt, c, acc); acc + k)) 0 counts)

          fun bucket_tails () =
            ignore (Array.foldli (fn (c, k, acc) => (upd (bkt, c, acc + k); acc + k)) 0 counts)

          fun put_front j =
            let
              val c = sub (s, j)
            in
              upd (sa, sub (bkt, c), j);
              upd (bkt, c, sub (bkt, c) + 1)
            end

          fun put_back j =
            let
              val c = sub (s, j)
            in
              upd (bkt, c, sub (bkt, c) - 1);
              upd (sa, sub (bkt, c), j)
            end

          fun induce () =
            (bucket_heads ();
             Util.for (0, n) (fn i =>
               let
                 val j = sub (sa, i) - 1
               in
                 if j >= 0 andalso not (sub (is_s, j)) then
                   put_front j
                 else
                   ()
               end);
             bucket_tails ();
             Util.forBackwards (0, n) (fn i =>
               let
                 val j = sub (sa, i) - 1
               in
                 if j >= 0 andalso sub (is_s, j) then
                   put_back j
                 else
                   ()
               end))

          val _ = bucket_tails ()
          val _ = Util.for (1, n) (fn i => if is_lms i then put_back i else ())
          val _ = induce ()

          val n1 = Array.foldl (fn (p, k) => if is_lms p then (upd (sa, k, p); k + 1) else k) 0 sa
          val _ = Util.for (n1, n) (fn i => upd (sa, i, ~1))

          fun same_lms (a, b) =
            let
              fun go d =
                if sub (s, a + d) <> sub (s, b + d) orelse sub (is_s, a + d) <> sub (is_s, b + d) then
                  false
                else if d > 0 andalso (is_lms (a + d) orelse is_lms (b + d)) then
                  true
                else
                  go (d + 1)
            in
              go 0
            end

          val names = ref 0
          val _ = Util.for (0, n1) (fn i =>
            let
              val p = sub (sa, i)
            in
              if i = 0 orelse not (same_lms (sub (sa, i - 1), p)) then
                names := !names + 1
              else
                ();
              upd (sa, n1 + p div 2, !names - 1)
            end)

          val s1 = Array.array (n1, 0)
          val _ = Util.loop (n1, n) 0 (fn (k, i) =>
            if sub (sa, i) >= 0 then
              (upd (s1, k, sub (sa, i)); k + 1)
            else
              k)

          val sa1 =
            if !names < n1 then
              sais (s1, !names)
            else
              let
                val a = Array.array (n1, 0)
              in
                Util.for (0, n1) (fn i => upd (a, sub (s1, i), i));
                a
              end

          val lms_pos = Array.array (n1, 0)
          val _ = Util.loop (1, n) 0 (fn (k, i) =>
            if is_lms i then
              (upd (lms_pos, k, i); k + 1)
            else
              k)

          val _ = Util.for (0, n) (fn i => upd (sa, i, ~1))
          val _ = bucket_tails ()
          val _ = Util.forBackwards (0, n1) (fn i => put_back (sub (lms_pos, sub (sa1, i))))
        in
          induce ();
          sa
        end
    end

end
