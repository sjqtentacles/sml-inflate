(* test_errors.sml -- every `Inflate` message, reached on purpose.

   Harness.checkRaises passes on any exception, so a test meant for one check
   can pass because an earlier one fired. These use Support.checkInflate, which
   requires the exact message. The malformed raw streams come from
   bin/gen_fixtures.py, which confirms that zlib rejects each of them. *)

structure ErrorTests =
struct
  structure I = Inflate
  open Support

  val zhello = bytes [0wx78,0wx9C,0wxCB,0wx48,0wxCD,0wxC9,0wxC9,0wx07,0wx00,0wx06,0wx2C,0wx02,0wx15]
  val ghello = bytes [0wx1F,0wx8B,0wx08,0wx00,0wx00,0wx00,0wx00,0wx00,0wx00,0wx03,
                      0wxCB,0wx48,0wxCD,0wxC9,0wxC9,0wx07,0wx00,
                      0wx86,0wxA6,0wx10,0wx36,0wx05,0wx00,0wx00,0wx00]
  fun set (v, i, b) = Word8Vector.mapi (fn (j, x) => if j = i then b else x) v

  (* all proper prefixes of v fail with `Inflate`, and as `Truncated` *)
  fun prefixFailures (legacy, typed) v =
    countFailures (Word8Vector.length v, fn n =>
      let val p = prefix (v, n)
      in
        String.isPrefix "Inflate: " (outcome (fn () => legacy p))
        andalso showResult (typed noLimit p) = "Error Truncated"
      end)

  fun run () =
    let
      val _ = Harness.section "malformed DEFLATE, by message"
      val () = List.app
                 (fn (name, msg, v) => checkInflate name msg (fn () => I.inflate v))
                 Fixtures.bad_raw
      val () = List.app
                 (fn (name, msg, v) =>
                    checkResult (name ^ ", inflateWith")
                      (if msg = "unexpected end of input" then "Error Truncated"
                       else "Error Corrupt: " ^ msg)
                      (I.inflateWith noLimit v))
                 Fixtures.bad_raw
      val () = checkInflate "reserved block type" "invalid block type"
                 (fn () => I.inflate (bytes [0wx07, 0wx00]))
      val () = checkInflate "no input at all" "unexpected end of input"
                 (fn () => I.inflate (bytes []))
      val () = checkInflate "stored block shorter than its LEN" "unexpected end of input"
                 (fn () => I.inflate (prefix (Fixtures.stored_comp, 16)))
      val () = checkInflate "stored block header cut" "unexpected end of input"
                 (fn () => I.inflate (prefix (Fixtures.stored_comp, 3)))
      val () = checkInflate "match into a dictionary that was not given"
                 "invalid back-reference distance"
                 (fn () => I.inflate Fixtures.dict_raw_comp)

      val _ = Harness.section "malformed zlib, by message"
      val () = checkInflate "under 6 bytes" "zlib: too short"
                 (fn () => I.zlib (prefix (zhello, 5)))
      val () = checkInflate "compression method 9" "zlib: not DEFLATE"
                 (fn () => I.zlib (set (zhello, 0, 0wx79)))
      val () = checkInflate "CMF/FLG not a multiple of 31" "zlib: bad header check"
                 (fn () => I.zlib (set (zhello, 1, 0wx9D)))
      val () = checkInflate "all-zero header, long enough to reach the method check"
                 "zlib: not DEFLATE"
                 (fn () => I.zlib (bytes [0w0,0w0,0wx03,0wx00,0w0,0w0,0w0,0w1]))
      val () = checkInflate "last byte of the Adler-32 changed" "zlib: Adler-32 mismatch"
                 (fn () => I.zlib (flipBit (zhello, 12, 0)))
      val () = checkInflate "first byte of the Adler-32 changed" "zlib: Adler-32 mismatch"
                 (fn () => I.zlib (flipBit (zhello, 9, 7)))
      val () = checkInflate "damaged body" "invalid block type"
                 (fn () => I.zlib (set (zhello, 2, 0wxCF)))

      val _ = Harness.section "malformed gzip, by message"
      val () = checkInflate "under 18 bytes" "gzip: too short"
                 (fn () => I.gunzip (prefix (ghello, 17)))
      val () = checkInflate "first magic byte wrong" "gzip: bad magic"
                 (fn () => I.gunzip (set (ghello, 0, 0wx00)))
      val () = checkInflate "second magic byte wrong" "gzip: bad magic"
                 (fn () => I.gunzip (set (ghello, 1, 0wx8C)))
      val () = checkInflate "compression method 7" "gzip: not DEFLATE"
                 (fn () => I.gunzip (set (ghello, 2, 0wx07)))
      val () = checkInflate "reserved flag" "gzip: reserved flag bits set"
                 (fn () => I.gunzip (set (ghello, 3, 0wx20)))
      val () = checkInflate "FCOMMENT without a terminator" "gzip: truncated header"
                 (fn () => I.gunzip (cat [set (prefix (ghello, 10), 3, 0wx10),
                                          Word8Vector.tabulate (20, fn _ => 0wx41)]))
      val () = checkInflate "first byte of the CRC-32 changed" "gzip: CRC-32 mismatch"
                 (fn () => I.gunzip (flipBit (ghello, 17, 0)))
      val () = checkInflate "last byte of the CRC-32 changed" "gzip: CRC-32 mismatch"
                 (fn () => I.gunzip (flipBit (ghello, 20, 7)))
      val () = checkInflate "trailer cut by one byte" "gzip: truncated"
                 (fn () => I.gunzip (prefix (ghello, 24)))

      val _ = Harness.section "every proper prefix is rejected as truncated"
      val () = List.app
                 (fn (name, v) =>
                    Harness.checkInt ("raw: " ^ name)
                      (0, prefixFailures (I.inflate, I.inflateWith) v))
                 [ ("stored", Fixtures.stored_comp)
                 , ("fixed", Fixtures.fixed_comp)
                 , ("dynamic", Fixtures.dynamic_comp)
                 , ("backref", Fixtures.backref_comp)
                 , ("empty", Fixtures.empty_comp)
                 , ("mixed", Fixtures.mixed_comp)
                 , ("far", Fixtures.far_comp)
                 , ("large", Fixtures.large_comp) ]
      val () = List.app
                 (fn (name, v) =>
                    Harness.checkInt ("zlib: " ^ name)
                      (0, prefixFailures (I.zlib, I.zlibWith) v))
                 (("zlibw", Fixtures.zlibw_comp)
                  :: List.map (fn (lv, z) => ("level " ^ Int.toString lv, z))
                       Fixtures.zlib_levels)
      val () = Harness.checkInt "gzip: gz"
                 (0, prefixFailures (I.gunzip, I.gunzipWith) Fixtures.gz_comp)
      val () = Harness.checkInt "gzip: all 32 flag combinations"
                 (0, List.foldl
                       (fn ((_, g), bad) => bad + prefixFailures (I.gunzip, I.gunzipWith) g)
                       0 Fixtures.gzip_flags)
    in
      ()
    end
end
