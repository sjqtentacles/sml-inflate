(* test_decode.sml -- DEFLATE/zlib/gzip decoding against Python-zlib fixtures. *)

structure DecodeTests =
struct
  structure I = Inflate
  open Support

  fun run () =
    let
      val _ = Harness.section "raw DEFLATE blocks"
      val () = checkBytes "stored (uncompressed) block"
                 (Fixtures.stored_plain, I.inflate Fixtures.stored_comp)
      val () = checkBytes "fixed Huffman block"
                 (Fixtures.fixed_plain, I.inflate Fixtures.fixed_comp)
      val () = checkBytes "dynamic Huffman block"
                 (Fixtures.dynamic_plain, I.inflate Fixtures.dynamic_comp)
      val () = checkBytes "large payload (window + dynamic stress)"
                 (Fixtures.large_plain, I.inflate Fixtures.large_comp)
      val () = checkBytes "back-references (LZ77 matches)"
                 (Fixtures.backref_plain, I.inflate Fixtures.backref_comp)
      val () = checkBytes "empty input"
                 (Fixtures.empty_plain, I.inflate Fixtures.empty_comp)

      val _ = Harness.section "zlib wrapper"
      val () = checkBytes "zlib decode + adler32 check"
                 (Fixtures.zlibw_plain, I.zlib Fixtures.zlibw_comp)

      val _ = Harness.section "gzip wrapper"
      val () = checkBytes "gunzip decode + crc32 check"
                 (Fixtures.gz_plain, I.gunzip Fixtures.gz_comp)
    in
      ()
    end
end
