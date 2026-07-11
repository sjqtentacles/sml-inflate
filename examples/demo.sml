(* demo.sml - decompress raw-DEFLATE and zlib streams and compute the two
   checksums, all from fixed literal byte vectors (the same shapes the test
   suite verifies against Python's reference zlib). Deterministic and
   byte-identical across MLton and Poly/ML. *)

structure I = Inflate

fun bytes l = Word8Vector.fromList l

(* Uppercase, zero-padded 8-digit hex for a Word32 (byte-identical across
   compilers; Word formatting, unlike Real.toString, does not diverge). *)
fun hex8 w =
  String.map Char.toUpper (StringCvt.padLeft #"0" 8 (Word32.fmt StringCvt.HEX w))

(* A raw DEFLATE "stored" (uncompressed) block encoding "hello, world". *)
val storedComp =
  bytes [0wx01,0wx0C,0wx00,0wxF3,0wxFF,0wx68,0wx65,0wx6C,0wx6C,0wx6F,0wx2C,
         0wx20,0wx77,0wx6F,0wx72,0wx6C,0wx64]

(* A zlib stream: 2-byte header + fixed-Huffman DEFLATE + Adler-32 trailer. *)
val zlibComp =
  bytes [0wx78,0wxDA,0wx0B,0wxC9,0wx48,0wx55,0wx28,0wx2C,0wxCD,0wx4C,0wxCE,
         0wx56,0wx48,0wx2A,0wxCA,0wx2F,0wxCF,0wx53,0wx48,0wxCB,0wxAF,0wx50,
         0wxC8,0wx2A,0wxCD,0wx2D,0wx28,0wx56,0wxC8,0wx2F,0wx4B,0wx2D,0wx52,
         0wx28,0wx01,0wx4A,0wxE7,0wx24,0wx56,0wx55,0wx2A,0wxA4,0wxE4,0wxA7,
         0wxEB,0wx29,0wx84,0wx8C,0wx2A,0wx26,0wx57,0wx31,0wx00,0wx65,0wx31,
         0wx81,0wx39]

val () = print "=== sml-inflate demo ===\n\n"

val () = print "Raw DEFLATE (stored block):\n"
val plain = Byte.bytesToString (I.inflate storedComp)
val () = print ("  inflate(" ^ Int.toString (Word8Vector.length storedComp)
                ^ " bytes) = \"" ^ plain ^ "\"\n\n")

val () = print "zlib stream (header + fixed-Huffman body + Adler-32 trailer):\n"
val z = Byte.bytesToString (I.zlib zlibComp)
val () = print ("  zlib(" ^ Int.toString (Word8Vector.length zlibComp)
                ^ " bytes) -> " ^ Int.toString (String.size z) ^ " bytes\n")
val () = print ("  first 43 chars: \"" ^ String.substring (z, 0, 43) ^ "\"\n")
val () = print "  (Adler-32 trailer verified during decode)\n\n"

val () = print "Checksums (standard test vectors):\n"
val () = print ("  crc32   \"123456789\" = " ^ hex8 (I.crc32 (Byte.stringToBytes "123456789")) ^ "\n")
val () = print ("  adler32 \"123456789\" = " ^ hex8 (I.adler32 (Byte.stringToBytes "123456789")) ^ "\n")
val () = print ("  adler32 \"Wikipedia\" = " ^ hex8 (I.adler32 (Byte.stringToBytes "Wikipedia")) ^ "\n")
