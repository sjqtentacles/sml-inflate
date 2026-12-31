(* test_dict.sml -- preset dictionaries (RFC 1950 FDICT). The streams were
   compressed by zlib with `zdict`; see bin/gen_fixtures.py. *)

structure DictTests =
struct
  structure I = Inflate
  open Support

  val dict = str Fixtures.dict_small
  val empty = bytes []

  fun run () =
    let
      val _ = Harness.section "inflateWithDict"
      val () = checkBytes "matches reach into the dictionary"
                 (Fixtures.dict_plain, I.inflateWithDict dict Fixtures.dict_raw_comp)
      val () = checkInflate "the same stream with an empty dictionary"
                 "invalid back-reference distance"
                 (fn () => I.inflateWithDict empty Fixtures.dict_raw_comp)
      val () = checkInflate "the same stream with a dictionary that is too short"
                 "invalid back-reference distance"
                 (fn () => I.inflateWithDict (prefix (dict, 5)) Fixtures.dict_raw_comp)
      val () = Harness.check "a different dictionary of the same length gives different output"
                 (let val other = Word8Vector.map (fn b => b + 0w1) dict
                      val out = I.inflateWithDict other Fixtures.dict_raw_comp
                  in Word8Vector.length out = String.size Fixtures.dict_plain
                     andalso toStr out <> Fixtures.dict_plain
                  end)
      val () = List.app
                 (fn (name, plain, comp) =>
                    checkBytes ("empty dictionary is inflate: " ^ name)
                      (plain, I.inflateWithDict empty comp))
                 [ ("stored", Fixtures.stored_plain, Fixtures.stored_comp)
                 , ("dynamic", Fixtures.dynamic_plain, Fixtures.dynamic_comp)
                 , ("large", Fixtures.large_plain, Fixtures.large_comp)
                 , ("empty", Fixtures.empty_plain, Fixtures.empty_comp) ]
      val () = checkBytes "an unused dictionary changes nothing"
                 (Fixtures.dynamic_plain, I.inflateWithDict dict Fixtures.dynamic_comp)
      val () = checkBytes "the dictionary is not part of the output (empty stream)"
                 ("", I.inflateWithDict dict Fixtures.empty_comp)

      val _ = Harness.section "inflateWithDict: the 32768-byte window"
      (* dictfar is one match of length 3 at distance 32768 *)
      val win = lcgBytes (32768, 11)
      val () = Harness.check "32768-byte dictionary: reaches its first byte"
                 (I.inflateWithDict win Fixtures.dictfar_comp = prefix (win, 3))
      val () = checkInflate "32767-byte dictionary: out of reach"
                 "invalid back-reference distance"
                 (fn () => I.inflateWithDict (prefix (win, 32767)) Fixtures.dictfar_comp)
      val () = Harness.check "32769-byte dictionary: only the last 32768 count"
                 (I.inflateWithDict (cat [bytes [0wx2A], win]) Fixtures.dictfar_comp
                  = prefix (win, 3))
      val () = Harness.check "40000-byte dictionary: only the last 32768 count"
                 (let val big = lcgBytes (40000, 7)
                  in I.inflateWithDict big Fixtures.dictfar_comp = slice (big, 40000 - 32768, 3) end)

      val _ = Harness.section "zlibWithDict"
      val () = checkBytes "FDICT stream with its dictionary"
                 (Fixtures.dict_plain, I.zlibWithDict dict Fixtures.dict_zlib_comp)
      val () = checkW32 "DICTID in the stream is adler32 of the dictionary"
                 (I.adler32 dict,
                  Word32.fromInt (Word8.toInt (Word8Vector.sub (Fixtures.dict_zlib_comp, 5)))
                  + Word32.<< (Word32.fromInt (Word8.toInt (Word8Vector.sub (Fixtures.dict_zlib_comp, 4))), 0w8)
                  + Word32.<< (Word32.fromInt (Word8.toInt (Word8Vector.sub (Fixtures.dict_zlib_comp, 3))), 0w16)
                  + Word32.<< (Word32.fromInt (Word8.toInt (Word8Vector.sub (Fixtures.dict_zlib_comp, 2))), 0w24))
      val () = checkInflate "wrong dictionary" "zlib: wrong preset dictionary"
                 (fn () => I.zlibWithDict (str "some other dictionary") Fixtures.dict_zlib_comp)
      val () = checkInflate "empty dictionary" "zlib: wrong preset dictionary"
                 (fn () => I.zlibWithDict empty Fixtures.dict_zlib_comp)
      val () = checkInflate "dictionary one byte short" "zlib: wrong preset dictionary"
                 (fn () => I.zlibWithDict (prefix (dict, Word8Vector.length dict - 1))
                             Fixtures.dict_zlib_comp)
      val () = checkBytes "stream without FDICT: decoded as usual, dictionary unused"
                 (Fixtures.zlibw_plain, I.zlibWithDict dict Fixtures.zlibw_comp)
      val () = checkBytes "FDICT stream that never uses its dictionary"
                 (Fixtures.nodictref_zlib_plain,
                  I.zlibWithDict (str "zzzzzzzzzzzzzzzzyyyyyyyyyyyyyyyy") Fixtures.nodictref_zlib_comp)
      val () = checkInflate "that stream with the wrong dictionary" "zlib: wrong preset dictionary"
                 (fn () => I.zlibWithDict dict Fixtures.nodictref_zlib_comp)
      val () = checkInflate "Adler-32 trailer is still checked" "zlib: Adler-32 mismatch"
                 (fn () => I.zlibWithDict dict
                             (flipBit (Fixtures.dict_zlib_comp,
                                       Word8Vector.length Fixtures.dict_zlib_comp - 1, 0)))
      val () = checkInflate "trailing bytes are still rejected" "zlib: trailing bytes"
                 (fn () => I.zlibWithDict dict (cat [Fixtures.dict_zlib_comp, bytes [0w0]]))
      val () = checkInflate "truncated" "zlib: truncated"
                 (fn () => I.zlibWithDict dict (prefix (Fixtures.dict_zlib_comp, 8)))
      val () = checkInflate "CINFO = 8" "zlib: invalid window size"
                 (fn () => I.zlibWithDict dict Fixtures.cinfo8_comp)

      val _ = Harness.section "zlibWithDict: dictionary longer than the window"
      val big = lcgBytes (40000, 7)
      val () = checkW32 "DICTID covers all 40000 bytes" (Fixtures.bigdict_id, I.adler32 big)
      val expected = cat [slice (big, 39000, 900), str " / ", slice (big, 39950, 50)]
      val out = I.zlibWithDict big Fixtures.bigdict_zlib_comp
      val () = Harness.checkInt "length" (Fixtures.bigdict_plain_len, Word8Vector.length out)
      val () = checkW32 "crc32 as computed by zlib" (Fixtures.bigdict_plain_crc32, I.crc32 out)
      val () = Harness.check "output" (out = expected)
      val () = checkInflate "its last 32768 bytes alone are a different dictionary"
                 "zlib: wrong preset dictionary"
                 (fn () => I.zlibWithDict (slice (big, 40000 - 32768, 32768))
                             Fixtures.bigdict_zlib_comp)

      val _ = Harness.section "plain zlib on FDICT streams (unchanged behaviour)"
      val () = checkInflate "a match into the missing dictionary"
                 "invalid back-reference distance"
                 (fn () => I.zlib Fixtures.dict_zlib_comp)
    in
      ()
    end
end
