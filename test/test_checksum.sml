(* test_checksum.sml -- CRC-32 and Adler-32 against published constants. *)

structure ChecksumTests =
struct
  structure I = Inflate
  open Support

  fun run () =
    let
      val _ = Harness.section "CRC-32"
      (* the canonical CRC-32 check value of "123456789" is 0xCBF43926 *)
      val () = checkW32 "crc32 \"123456789\"" (0wxCBF43926, I.crc32 (str "123456789"))
      val () = checkW32 "crc32 empty" (0wx00000000, I.crc32 (str ""))
      (* "The quick brown fox jumps over the lazy dog" -> 0x414FA339 *)
      val () = checkW32 "crc32 fox"
                 (0wx414FA339, I.crc32 (str "The quick brown fox jumps over the lazy dog"))

      val _ = Harness.section "Adler-32"
      (* adler32 of "123456789" is 0x091E01DE; empty string is 0x00000001 *)
      val () = checkW32 "adler32 \"123456789\"" (0wx091E01DE, I.adler32 (str "123456789"))
      val () = checkW32 "adler32 empty" (0wx00000001, I.adler32 (str ""))
      (* adler32 of "Wikipedia" is 0x11E60398 (classic example) *)
      val () = checkW32 "adler32 Wikipedia" (0wx11E60398, I.adler32 (str "Wikipedia"))
    in
      ()
    end
end
