(* test_paths.sml -- valid streams that reach the paths the single-block
   fixtures do not: several blocks in one stream, a stored block that starts
   in the middle of a byte, 15-bit codes, the longest match and the largest
   distance, stored data longer than one block, every gzip header flag. *)

structure PathTests =
struct
  structure I = Inflate
  open Support

  (* 1, 1, 2, 3, 5, ... copies of 'a', 'b', 'c', ... (20 letters) *)
  val fibPlain =
    let
      fun loop (k, a, b, acc) =
        if k >= 20 then String.concat (List.rev acc)
        else loop (k + 1, b, a + b,
                   CharVector.tabulate (a, fn _ => Char.chr (97 + k)) :: acc)
    in
      loop (0, 1, 1, [])
    end

  (* the stored-block framing zlib uses at level 0: 65535 bytes per block *)
  fun storedStream data =
    let
      val n = Word8Vector.length data
      fun w16 x = bytes [Word8.fromInt (x mod 256), Word8.fromInt (x div 256)]
      fun blocks (i, acc) =
        let
          val len = Int.min (65535, n - i)
          val last = i + len >= n
          val acc = slice (data, i, len) :: w16 (65535 - len) :: w16 len
                    :: bytes [if last then 0w1 else 0w0] :: acc
        in
          if last then cat (List.rev acc) else blocks (i + len, acc)
        end
    in
      blocks (0, [])
    end

  fun run () =
    let
      val _ = Harness.section "several blocks in one stream"
      val () = checkBytes "stored + fixed + dynamic + fixed, with empty stored blocks between"
                 (Fixtures.mixed_plain, I.inflate Fixtures.mixed_comp)
      val () = Harness.checkInt "first block is stored and not final"
                 (0, Word8.toInt (Word8Vector.sub (Fixtures.mixed_comp, 0)))
      val () = checkBytes "match that ends exactly at its distance"
                 (Fixtures.ok_dist_edge_plain, I.inflate Fixtures.ok_dist_edge_comp)

      val _ = Harness.section "long Huffman codes"
      val () = Harness.checkInt "plaintext length" (17710, String.size fibPlain)
      val () = Harness.check "Fibonacci symbol counts (codes up to 15 bits)"
                 (toStr (I.inflate Fixtures.longcode_comp) = fibPlain)

      val _ = Harness.section "zlib at levels 0, 1, 6, 9"
      val () = List.app
                 (fn (lv, z) =>
                    checkBytes ("level " ^ Int.toString lv)
                      (Fixtures.dynamic_plain, I.zlib z))
                 Fixtures.zlib_levels
      val () = List.app
                 (fn (lv, z) =>
                    checkResult ("level " ^ Int.toString lv ^ ", zlibWith")
                      ("Ok " ^ Fixtures.dynamic_plain) (I.zlibWith noLimit z))
                 Fixtures.zlib_levels

      val _ = Harness.section "gzip header flags (FTEXT, FHCRC, FEXTRA, FNAME, FCOMMENT)"
      val () = List.app
                 (fn (flg, g) =>
                    checkBytes ("FLG = " ^ Int.toString flg)
                      (Fixtures.stored_plain, I.gunzip g))
                 Fixtures.gzip_flags
      val () = Harness.checkInt "all 32, gunzipWith (header CRC and ISIZE verified)"
                 (0, List.length
                       (List.filter
                          (fn (_, g) => showResult (I.gunzipWith noLimit g)
                                        <> "Ok " ^ Fixtures.stored_plain)
                          Fixtures.gzip_flags))
      val () = checkBytes "all 32 as one multi-member file"
                 (String.concat (List.map (fn _ => Fixtures.stored_plain) Fixtures.gzip_flags),
                  I.gunzip (cat (List.map #2 Fixtures.gzip_flags)))

      val _ = Harness.section "1,000,000 bytes of 0xFF (length-258 matches at distance 1)"
      val ff = I.inflate Fixtures.ff_comp
      val () = Harness.checkInt "length" (1000000, Word8Vector.length ff)
      val () = Harness.check "every byte is 0xFF" (Word8Vector.all (fn b => b = 0wxFF) ff)
      val () = checkW32 "crc32" (0wx13FBDA0D, I.crc32 ff)
      val () = checkW32 "adler32" (0wx3843E1BE, I.adler32 ff)

      val _ = Harness.section "match at distance 32768"
      val farPlain =
        CharVector.tabulate (32768, fn i => Char.chr (97 + i mod 3)) ^ "abc!"
      val far = I.inflate Fixtures.far_comp
      val () = Harness.checkInt "length" (32772, Word8Vector.length far)
      val () = Harness.check "output" (toStr far = farPlain)
      val () = checkW32 "crc32 as computed by zlib" (Fixtures.far_plain_crc32, I.crc32 far)

      val _ = Harness.section "70,000 incompressible bytes (two stored blocks)"
      val plain = lcgBytes (70000, 1)
      val stream = storedStream plain
      val () = checkW32 "plaintext is the generator's (crc32)"
                 (Fixtures.lcg_plain_crc32, I.crc32 plain)
      val () = checkW32 "plaintext is the generator's (adler32)"
                 (Fixtures.lcg_plain_adler32, I.adler32 plain)
      val () = Harness.checkInt "stream length is zlib's"
                 (Fixtures.lcg_stored_len, Word8Vector.length stream)
      val () = checkW32 "stream is zlib's (crc32)"
                 (Fixtures.lcg_stored_crc32, I.crc32 stream)
      val () = Harness.check "inflate" (I.inflate stream = plain)
      val () = Harness.check "in a zlib container"
                 (I.zlib (cat [bytes [0wx78, 0wx01], stream, be32 (I.adler32 plain)]) = plain)
      val () = Harness.check "in a gzip container"
                 (I.gunzip (cat [bytes [0wx1F,0wx8B,0w8,0w0,0w0,0w0,0w0,0w0,0w0,0w3],
                                 stream, le32 (I.crc32 plain), le32 0w70000]) = plain)

      val _ = Harness.section "bytes after the final block"
      val junk = bytes [0wxDE, 0wxAD, 0wxBE, 0wxEF, 0wx00]
      val () = List.app
                 (fn (name, plain, comp) =>
                    checkBytes ("inflate ignores them: " ^ name)
                      (plain, I.inflate (cat [comp, junk])))
                 [ ("stored", Fixtures.stored_plain, Fixtures.stored_comp)
                 , ("fixed", Fixtures.fixed_plain, Fixtures.fixed_comp)
                 , ("dynamic", Fixtures.dynamic_plain, Fixtures.dynamic_comp)
                 , ("empty", Fixtures.empty_plain, Fixtures.empty_comp)
                 , ("mixed", Fixtures.mixed_plain, Fixtures.mixed_comp) ]
    in
      ()
    end
end
