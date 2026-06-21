(* support.sml -- shared helpers for inflate tests. *)

structure Support =
struct
  structure I = Inflate

  fun str s = Byte.stringToBytes s
  fun toStr v = Byte.bytesToString v

  fun checkBytes name (expected, actual) =
    Harness.checkString name (expected, toStr actual)

  fun checkW32 name (expected, actual) =
    Harness.checkString name
      (Word32.fmt StringCvt.HEX expected, Word32.fmt StringCvt.HEX actual)
end
