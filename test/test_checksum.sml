(* test_checksum.sml -- CRC-32 and Adler-32 against published constants. *)

structure ChecksumTests =
struct
  structure I = Inflate
  open Support

  (* Adler-32 straight from RFC 1950: both sums reduced after every byte *)
  fun adlerRef v =
    let
      val (a, b) =
        Word8Vector.foldl
          (fn (byte, (a, b)) =>
             let val a = (a + Word32.fromInt (Word8.toInt byte)) mod 0w65521
             in (a, (b + a) mod 0w65521) end)
          (0w1 : Word32.word, 0w0 : Word32.word) v
    in
      Word32.orb (Word32.<< (b, 0w16), a)
    end

  (* CRC-32 without a table: one shift and conditional xor per bit *)
  fun crcRef v =
    let
      fun bit (c, 0) = c
        | bit (c, k) =
            bit (if Word32.andb (c, 0w1) = 0w1
                 then Word32.xorb (Word32.>> (c, 0w1), 0wxEDB88320)
                 else Word32.>> (c, 0w1), k - 1)
    in
      Word32.notb
        (Word8Vector.foldl
           (fn (byte, c) => bit (Word32.xorb (c, Word32.fromInt (Word8.toInt byte)), 8))
           0wxFFFFFFFF v)
    end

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

      val _ = Harness.section "Adler-32 against a byte-at-a-time reference"
      (* adler32 reduces its sums once per 3854 bytes; 0xFF bytes make them as
         large as they can get, so an overflow would show here under MLton *)
      val () = List.app
                 (fn n =>
                    let val v = Word8Vector.tabulate (n, fn _ => 0wxFF)
                    in checkW32 (Int.toString n ^ " bytes of 0xFF") (adlerRef v, I.adler32 v) end)
                 [1, 3853, 3854, 3855, 3856, 5552, 5553, 7708, 7709, 65521, 100000]
      val () = List.app
                 (fn n =>
                    let val v = lcgBytes (n, 3)
                    in checkW32 (Int.toString n ^ " pseudo-random bytes") (adlerRef v, I.adler32 v) end)
                 [2, 255, 3854, 3855, 11562, 70000]
      val () = checkW32 "one zero byte" (0wx00010001, I.adler32 (Word8Vector.fromList [0w0]))
      val () = checkW32 "one 0xFF byte" (0wx01000100, I.adler32 (Word8Vector.fromList [0wxFF]))
      val () = checkW32 "1,000,000 bytes of 0xFF (zlib's value)"
                 (0wx3843E1BE, I.adler32 (Word8Vector.tabulate (1000000, fn _ => 0wxFF)))

      val _ = Harness.section "CRC-32 against a bit-at-a-time reference"
      val () = List.app
                 (fn n =>
                    let val v = lcgBytes (n, 5)
                    in checkW32 (Int.toString n ^ " pseudo-random bytes") (crcRef v, I.crc32 v) end)
                 [1, 2, 255, 256, 4096, 70000]
      val () = checkW32 "one zero byte" (0wxD202EF8D, I.crc32 (Word8Vector.fromList [0w0]))
      val () = checkW32 "1,000,000 bytes of 0xFF (zlib's value)"
                 (0wx13FBDA0D, I.crc32 (Word8Vector.tabulate (1000000, fn _ => 0wxFF)))
      (* a CRC-32 followed by itself, least significant byte first, always
         leaves the residue 0x2144DF1C *)
      val () = checkW32 "residue"
                 (0wx2144DF1C,
                  let val v = str "123456789"
                  in I.crc32 (cat [v, le32 (I.crc32 v)]) end)
    in
      ()
    end
end
