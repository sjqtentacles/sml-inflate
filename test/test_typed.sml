(* test_typed.sml -- inflateWith / zlibWith / gunzipWith: errors as values,
   the output limit, and the checks only these functions make. *)

structure TypedTests =
struct
  structure I = Inflate
  open Support

  val zhello = ErrorTests.zhello
  val ghello = ErrorTests.ghello
  val gworld = bytes [0wx1F,0wx8B,0wx08,0wx00,0wx00,0wx00,0wx00,0wx00,0wx00,0wx03,
                      0wx2B,0wxCF,0wx2F,0wxCA,0wx49,0wx01,0wx00,
                      0wx43,0wx11,0wx77,0wx3A,0wx05,0wx00,0wx00,0wx00]
  val set = ErrorTests.set
  fun max n = { maxOutput = SOME n }

  (* FLG = 2: a member with a header CRC, from the generator *)
  val withHcrc = #2 (List.nth (Fixtures.gzip_flags, 2))

  fun run () =
    let
      val _ = Harness.section "Ok on valid input"
      val () = checkResult "inflateWith" ("Ok " ^ Fixtures.fixed_plain)
                 (I.inflateWith noLimit Fixtures.fixed_comp)
      val () = checkResult "zlibWith" ("Ok " ^ Fixtures.zlibw_plain)
                 (I.zlibWith noLimit Fixtures.zlibw_comp)
      val () = checkResult "gunzipWith" ("Ok " ^ Fixtures.gz_plain)
                 (I.gunzipWith noLimit Fixtures.gz_comp)
      val () = checkResult "gunzipWith, two members and padding" "Ok helloworld"
                 (I.gunzipWith noLimit (cat [ghello, gworld, bytes [0w0, 0w0]]))
      val () = checkResult "inflateWith, empty stream" "Ok "
                 (I.inflateWith noLimit Fixtures.empty_comp)

      val _ = Harness.section "Truncated"
      val () = checkResult "inflateWith, no input" "Error Truncated"
                 (I.inflateWith noLimit (bytes []))
      val () = checkResult "inflateWith, half a dynamic block" "Error Truncated"
                 (I.inflateWith noLimit (prefix (Fixtures.dynamic_comp, 120)))
      val () = checkResult "zlibWith, 5 bytes" "Error Truncated"
                 (I.zlibWith noLimit (prefix (zhello, 5)))
      val () = checkResult "zlibWith, trailer cut" "Error Truncated"
                 (I.zlibWith noLimit (prefix (zhello, 12)))
      val () = checkResult "gunzipWith, trailer cut" "Error Truncated"
                 (I.gunzipWith noLimit (prefix (ghello, 24)))
      val () = checkResult "gunzipWith, second member cut" "Error Truncated"
                 (I.gunzipWith noLimit (cat [ghello, prefix (gworld, 12)]))

      val () = checkResult "gunzipWith, cut one byte into the second member" "Error Truncated"
                 (I.gunzipWith noLimit (cat [ghello, prefix (gworld, 1)]))
      val () = checkResult "gunzipWith, cut two bytes into the second member" "Error Truncated"
                 (I.gunzipWith noLimit (cat [ghello, prefix (gworld, 2)]))
      val () = checkInflate "gunzip keeps its message for that one-byte cut" "gzip: trailing bytes"
                 (fn () => I.gunzip (cat [ghello, prefix (gworld, 1)]))
      val () = checkResult "gunzipWith, a lone 0x1F after zero padding is still corrupt"
                 "Error Corrupt: gzip: trailing bytes"
                 (I.gunzipWith noLimit (cat [ghello, bytes [0w0, 0wx1F]]))
      val () = checkResult "gunzipWith, 0x1F then another byte is corrupt"
                 "Error Corrupt: gzip: trailing bytes"
                 (I.gunzipWith noLimit (cat [ghello, bytes [0wx1F, 0w0]]))

      val _ = Harness.section "Corrupt"
      val () = checkResult "inflateWith, reserved block type" "Error Corrupt: invalid block type"
                 (I.inflateWith noLimit (bytes [0wx07, 0wx00]))
      val () = checkResult "zlibWith, wrong method" "Error Corrupt: zlib: not DEFLATE"
                 (I.zlibWith noLimit (set (zhello, 0, 0wx79)))
      val () = checkResult "zlibWith, header check" "Error Corrupt: zlib: bad header check"
                 (I.zlibWith noLimit (set (zhello, 1, 0wx9D)))
      val () = checkResult "zlibWith, trailing byte" "Error Corrupt: zlib: trailing bytes"
                 (I.zlibWith noLimit (cat [zhello, bytes [0w0]]))
      val () = checkResult "gunzipWith, bad magic" "Error Corrupt: gzip: bad magic"
                 (I.gunzipWith noLimit (set (ghello, 0, 0w0)))
      val () = checkResult "gunzipWith, wrong method" "Error Corrupt: gzip: not DEFLATE"
                 (I.gunzipWith noLimit (set (ghello, 2, 0w7)))
      val () = checkResult "gunzipWith, reserved flag"
                 "Error Corrupt: gzip: reserved flag bits set"
                 (I.gunzipWith noLimit (set (ghello, 3, 0wx80)))
      val () = checkResult "gunzipWith, trailing junk" "Error Corrupt: gzip: trailing bytes"
                 (I.gunzipWith noLimit (cat [ghello, bytes [0w1]]))

      val _ = Harness.section "ChecksumMismatch"
      val () = checkResult "zlibWith: stored Adler-32, then the computed one"
                 "Error ChecksumMismatch expected=062C0214 actual=062C0215"
                 (I.zlibWith noLimit (flipBit (zhello, 12, 0)))
      val () = checkW32 "the computed one is adler32 \"hello\""
                 (0wx062C0215, I.adler32 (str "hello"))
      val () = checkResult "gunzipWith: stored CRC-32, then the computed one"
                 "Error ChecksumMismatch expected=3610A687 actual=3610A686"
                 (I.gunzipWith noLimit (flipBit (ghello, 17, 0)))
      val () = checkW32 "the computed one is crc32 \"hello\""
                 (0wx3610A686, I.crc32 (str "hello"))

      val _ = Harness.section "checks only the ...With functions make"
      (* ISIZE *)
      val badIsize = flipBit (ghello, 24, 0)
      val () = checkResult "gunzipWith: ISIZE off by one" "Error Corrupt: gzip: ISIZE mismatch"
                 (I.gunzipWith noLimit badIsize)
      val () = checkResult "gunzipWith: ISIZE high byte" "Error Corrupt: gzip: ISIZE mismatch"
                 (I.gunzipWith noLimit (flipBit (ghello, 24, 7)))
      val () = checkBytes "gunzip still accepts a wrong ISIZE" ("hello", I.gunzip badIsize)
      val () = checkResult "gunzipWith: ISIZE checked on a later member too"
                 "Error Corrupt: gzip: ISIZE mismatch"
                 (I.gunzipWith noLimit (cat [ghello, flipBit (gworld, 21, 1)]))
      (* FHCRC: bytes 10 and 11 of a member with FLG = 2 *)
      val () = Harness.checkInt "the FLG = 2 member has the flag set"
                 (2, Word8.toInt (Word8Vector.sub (withHcrc, 3)))
      val hcrc = Word32.andb (I.crc32 (prefix (withHcrc, 10)), 0wxFFFF)
      val () = checkResult "gunzipWith: header CRC low byte changed"
                 ("Error ChecksumMismatch expected="
                  ^ hex8 (Word32.xorb (hcrc, 0w1)) ^ " actual=" ^ hex8 hcrc)
                 (I.gunzipWith noLimit (flipBit (withHcrc, 10, 0)))
      val () = checkResult "gunzipWith: header CRC high byte changed"
                 ("Error ChecksumMismatch expected="
                  ^ hex8 (Word32.xorb (hcrc, 0wx8000)) ^ " actual=" ^ hex8 hcrc)
                 (I.gunzipWith noLimit (flipBit (withHcrc, 11, 7)))
      val () = checkResult "gunzipWith: header byte covered by the CRC changed (MTIME)"
                 ("Error ChecksumMismatch expected=" ^ hex8 hcrc ^ " actual="
                  ^ hex8 (Word32.andb (I.crc32 (prefix (flipBit (withHcrc, 4, 0), 10)), 0wxFFFF)))
                 (I.gunzipWith noLimit (flipBit (withHcrc, 4, 0)))
      val () = checkBytes "gunzip still accepts a wrong header CRC"
                 (Fixtures.stored_plain, I.gunzip (flipBit (withHcrc, 10, 0)))
      (* FHCRC of a member that is not the first: the CRC starts at that
         member's own header, not at the start of the file *)
      val all32 = cat (List.map #2 Fixtures.gzip_flags)
      val () = checkResult "gunzipWith: all 32 flag combinations as one file"
                 ("Ok " ^ String.concat (List.map (fn _ => Fixtures.stored_plain) Fixtures.gzip_flags))
                 (I.gunzipWith noLimit all32)
      val () = checkResult "gunzipWith: header CRC checked on a later member too"
                 ("Error ChecksumMismatch expected="
                  ^ hex8 (Word32.xorb (hcrc, 0w1)) ^ " actual=" ^ hex8 hcrc)
                 (I.gunzipWith noLimit (cat [ghello, flipBit (withHcrc, 10, 0)]))
      (* CINFO *)
      val () = checkResult "zlibWith: CINFO = 8" "Error Corrupt: zlib: invalid window size"
                 (I.zlibWith noLimit Fixtures.cinfo8_comp)
      val () = checkBytes "zlib still accepts CINFO = 8"
                 (Fixtures.cinfo8_plain, I.zlib Fixtures.cinfo8_comp)
      val () = checkResult "zlibWith: CINFO = 0 (a 256-byte window) is valid" "Ok hello"
                 (I.zlibWith noLimit (cat [bytes [0wx08, 0wx1D], slice (zhello, 2, 11)]))
      (* FDICT *)
      val () = checkResult "zlibWith: FDICT stream"
                 ("Error NeedDict " ^ hex8 (I.adler32 (str Fixtures.dict_small)))
                 (I.zlibWith noLimit Fixtures.dict_zlib_comp)
      val () = checkResult "zlibWith: FDICT stream that never uses its dictionary"
                 ("Error NeedDict " ^ hex8 (I.adler32 (str "zzzzzzzzzzzzzzzzyyyyyyyyyyyyyyyy")))
                 (I.zlibWith noLimit Fixtures.nodictref_zlib_comp)
      val () = checkBytes "zlib still decodes that one without checking DICTID"
                 (Fixtures.nodictref_zlib_plain, I.zlib Fixtures.nodictref_zlib_comp)

      val _ = Harness.section "maxOutput"
      val n = String.size Fixtures.fixed_plain
      val () = checkResult "exactly the output size" ("Ok " ^ Fixtures.fixed_plain)
                 (I.inflateWith (max n) Fixtures.fixed_comp)
      val () = checkResult "one byte less" "Error OutputLimit"
                 (I.inflateWith (max (n - 1)) Fixtures.fixed_comp)
      val () = checkResult "far more" ("Ok " ^ Fixtures.fixed_plain)
                 (I.inflateWith (max 1000000000) Fixtures.fixed_comp)
      val () = checkResult "zero, empty stream" "Ok " (I.inflateWith (max 0) Fixtures.empty_comp)
      val () = checkResult "zero, non-empty stream" "Error OutputLimit"
                 (I.inflateWith (max 0) Fixtures.stored_comp)
      val () = checkResult "negative, empty stream" "Ok " (I.inflateWith (max ~1) Fixtures.empty_comp)
      val () = checkResult "negative, non-empty stream" "Error OutputLimit"
                 (I.inflateWith (max ~1) Fixtures.stored_comp)
      val () = checkResult "the largest int" ("Ok " ^ Fixtures.stored_plain)
                 (I.inflateWith (max (valOf Int.maxInt handle Option => 1073741823))
                    Fixtures.stored_comp)
      val () = checkResult "stored block, exact" ("Ok " ^ Fixtures.stored_plain)
                 (I.inflateWith (max 12) Fixtures.stored_comp)
      val () = checkResult "stored block, one less" "Error OutputLimit"
                 (I.inflateWith (max 11) Fixtures.stored_comp)
      val () = checkResult "match that crosses the limit" "Error OutputLimit"
                 (I.inflateWith (max 100) Fixtures.backref_comp)
      val () = checkResult "match that ends on the limit" ("Ok " ^ Fixtures.backref_plain)
                 (I.inflateWith (max 128) Fixtures.backref_comp)
      val () = checkResult "1 MB bomb stopped at 1000 bytes" "Error OutputLimit"
                 (I.inflateWith (max 1000) Fixtures.ff_comp)
      val () = Harness.check "1 MB bomb allowed at exactly 1,000,000"
                 (case I.inflateWith (max 1000000) Fixtures.ff_comp of
                      I.Ok v => Word8Vector.length v = 1000000
                    | I.Error _ => false)
      val () = checkResult "1 MB bomb stopped at 999,999" "Error OutputLimit"
                 (I.inflateWith (max 999999) Fixtures.ff_comp)
      val () = checkResult "zlibWith, exact" "Ok hello" (I.zlibWith (max 5) zhello)
      val () = checkResult "zlibWith, one less" "Error OutputLimit" (I.zlibWith (max 4) zhello)
      val () = checkResult "gunzipWith, exact" "Ok hello" (I.gunzipWith (max 5) ghello)
      val () = checkResult "gunzipWith, one less" "Error OutputLimit" (I.gunzipWith (max 4) ghello)
      val two = cat [ghello, gworld]
      val () = checkResult "gunzipWith: the limit is on all members together" "Ok helloworld"
                 (I.gunzipWith (max 10) two)
      val () = checkResult "gunzipWith: second member crosses it" "Error OutputLimit"
                 (I.gunzipWith (max 9) two)
      val () = checkResult "gunzipWith: first member uses it up" "Error OutputLimit"
                 (I.gunzipWith (max 5) two)
      val () = checkResult "limit reached before the damage: OutputLimit" "Error OutputLimit"
                 (I.zlibWith (max 4) (flipBit (zhello, 12, 0)))
      val () = checkResult "damage before the limit: the damage" "Error Corrupt: zlib: not DEFLATE"
                 (I.zlibWith (max 4) (set (zhello, 0, 0wx79)))

      val _ = Harness.section "errorMessage"
      val () = Harness.checkStringList "one line per constructor"
                 ( [ "unexpected end of input"
                   , "zlib: not DEFLATE"
                   , "checksum mismatch: expected 000000FF, got DEADBEEF"
                   , "preset dictionary 0000ABCD required"
                   , "output too large" ]
                 , List.map I.errorMessage
                     [ I.Truncated
                     , I.Corrupt "zlib: not DEFLATE"
                     , I.ChecksumMismatch { expected = 0wxFF, actual = 0wxDEADBEEF }
                     , I.NeedDict 0wxABCD
                     , I.OutputLimit ] )
      val () = Harness.check "Corrupt carries the message Inflate carries"
                 (List.all
                    (fn (_, msg, v) =>
                       msg = "unexpected end of input"
                       orelse (case I.inflateWith noLimit v of
                                   I.Error e => I.errorMessage e = msg
                                 | I.Ok _ => false))
                    Fixtures.bad_raw)
    in
      ()
    end
end
