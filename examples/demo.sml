(* demo.sml - decompress raw-DEFLATE and zlib streams, compute the two
   checksums, and show typed errors, the output limit and a preset
   dictionary, all from fixed literal byte vectors (the same shapes the test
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

(* The ...With functions return errors as values and take an output limit. *)
fun show (I.Ok v) = "Ok, " ^ Int.toString (Word8Vector.length v) ^ " bytes"
  | show (I.Error e) = "Error: " ^ I.errorMessage e

val truncatedZlib =
  Word8VectorSlice.vector (Word8VectorSlice.slice (zlibComp, 0, SOME 40))
val badChecksum =
  Word8Vector.mapi (fn (i, b) => if i = 56 then b + 0w1 else b) zlibComp

val () = print "\nTyped errors and an output limit (zlibWith):\n"
val () = print ("  whole stream, no limit    : " ^ show (I.zlibWith { maxOutput = NONE } zlibComp) ^ "\n")
val () = print ("  whole stream, limit 100   : " ^ show (I.zlibWith { maxOutput = SOME 100 } zlibComp) ^ "\n")
val () = print ("  first 40 bytes only       : " ^ show (I.zlibWith { maxOutput = NONE } truncatedZlib) ^ "\n")
val () = print ("  last trailer byte changed : " ^ show (I.zlibWith { maxOutput = NONE } badChecksum) ^ "\n")

(* A preset dictionary: text both sides hold, which the stream may refer to.
   This stream is zlib's compression of "hello, hello!" with the dictionary
   "hello, world". *)
val dict = Byte.stringToBytes "hello, world"
val dictComp =
  bytes [0wx78,0wxF9,0wx1D,0wx54,0wx04,0wx89,0wxCB,0wx80,0wxB0,0wxC1,0wx94,
         0wx22,0wx00,0wx21,0wx70,0wx04,0wx96]

val () = print "\nPreset dictionary (zlibWithDict):\n"
val () = print ("  without the dictionary    : " ^ show (I.zlibWith { maxOutput = NONE } dictComp) ^ "\n")
val () = print ("  with it                   : \""
                ^ Byte.bytesToString (I.zlibWithDict dict dictComp) ^ "\"\n")
