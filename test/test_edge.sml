(* test_edge.sml -- malformed inputs must raise Inflate, not loop or segfault. *)

structure EdgeTests =
struct
  structure I = Inflate
  open Support

  fun bytes l = Word8Vector.fromList l

  (* drop the trailing n bytes of a vector *)
  fun truncEnd (v, n) =
    Word8VectorSlice.vector
      (Word8VectorSlice.slice (v, 0, SOME (Word8Vector.length v - n)))

  fun run () =
    let
      val _ = Harness.section "round-trip identity (decode is total on valid input)"
      val () = checkBytes "empty stays empty"
                 (Fixtures.empty_plain, I.inflate Fixtures.empty_comp)

      val _ = Harness.section "malformed DEFLATE"
      val () = Harness.checkRaises "truncated stored block"
                 (fn () => I.inflate (truncEnd (Fixtures.stored_comp, 4)))
      val () = Harness.checkRaises "truncated dynamic block"
                 (fn () => I.inflate (truncEnd (Fixtures.dynamic_comp, 5)))
      val () = Harness.checkRaises "reserved block type (BTYPE=11)"
                 (fn () => I.inflate (bytes [0wx07, 0wx00]))
      val () = Harness.checkRaises "empty input vector"
                 (fn () => I.inflate (bytes []))

      val _ = Harness.section "malformed zlib"
      val () = Harness.checkRaises "bad zlib CMF/FLG check bits"
                 (fn () => I.zlib (bytes [0wx00, 0wx00, 0wx03, 0wx00]))
      val () = Harness.checkRaises "zlib adler32 mismatch"
                 (fn () =>
                    let
                      val n = Word8Vector.length Fixtures.zlibw_comp
                      val corrupt =
                        Word8Vector.mapi
                          (fn (i, b) => if i = n - 1 then b + 0w1 else b)
                          Fixtures.zlibw_comp
                    in I.zlib corrupt end)

      val _ = Harness.section "malformed gzip"
      val () = Harness.checkRaises "bad gzip magic"
                 (fn () => I.gunzip (bytes [0wx00, 0wx8B, 0wx08, 0wx00]))
      val () = Harness.checkRaises "gzip crc32 mismatch"
                 (fn () =>
                    let
                      val n = Word8Vector.length Fixtures.gz_comp
                      val corrupt =
                        Word8Vector.mapi
                          (fn (i, b) => if i = n - 5 then b + 0w1 else b)
                          Fixtures.gz_comp
                    in I.gunzip corrupt end)
    in
      ()
    end
end
