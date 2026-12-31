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

  (* What a decoder call did, as a string: the output, or the exception. *)
  fun outcome f =
    toStr (f ())
    handle I.Inflate msg => "Inflate: " ^ msg
         | Oracle.Inflate msg => "Inflate: " ^ msg
         | e => "exception " ^ exnName e

  (* Unlike Harness.checkRaises, which accepts any exception, this requires
     `Inflate` with exactly the given message. *)
  fun checkInflate name msg thunk =
    Harness.checkString name
      ("Inflate: " ^ msg,
       (ignore (thunk ()); "no exception")
       handle I.Inflate m => "Inflate: " ^ m
            | e => "exception " ^ exnName e)

  fun hex8 w =
    String.map Char.toUpper (StringCvt.padLeft #"0" 8 (Word32.fmt StringCvt.HEX w))

  fun showError I.Truncated = "Truncated"
    | showError (I.Corrupt msg) = "Corrupt: " ^ msg
    | showError (I.ChecksumMismatch { expected, actual }) =
        "ChecksumMismatch expected=" ^ hex8 expected ^ " actual=" ^ hex8 actual
    | showError (I.NeedDict id) = "NeedDict " ^ hex8 id
    | showError I.OutputLimit = "OutputLimit"

  fun showResult (I.Ok v) = "Ok " ^ toStr v
    | showResult (I.Error e) = "Error " ^ showError e

  (* a typed call must give exactly this result *)
  fun checkResult name expected r = Harness.checkString name (expected, showResult r)

  val noLimit = { maxOutput = NONE : int option }

  (* The generator's LCG (bin/gen_fixtures.py, lcg_bytes): n bytes from
     x' = (1103515245 x + 12345) mod 2^31, taking bits 16..23. *)
  fun lcgBytes (n, seed) =
    let
      val x = ref (Word32.fromInt seed)
    in
      Word8Vector.tabulate (n, fn _ =>
        ( x := Word32.andb (!x * 0w1103515245 + 0w12345, 0wx7FFFFFFF)
        ; Word8.fromLargeWord (Word32.toLargeWord (Word32.>> (!x, 0w16))) ))
    end

  fun slice (v, i, n) = Word8VectorSlice.vector (Word8VectorSlice.slice (v, i, SOME n))
  fun prefix (v, n) = slice (v, 0, n)
  fun cat vs = Word8Vector.concat vs
  fun bytes l = Word8Vector.fromList l : Word8Vector.vector
  fun flipBit (v, i, bit) =
    Word8Vector.mapi
      (fn (j, b) => if j = i then Word8.xorb (b, Word8.<< (0w1, Word.fromInt bit)) else b) v

  fun be32 (w : Word32.word) =
    bytes (List.map (fn s => Word8.fromLargeWord (Word32.toLargeWord (Word32.>> (w, s))))
             [0w24, 0w16, 0w8, 0w0])
  fun le32 (w : Word32.word) =
    bytes (List.map (fn s => Word8.fromLargeWord (Word32.toLargeWord (Word32.>> (w, s))))
             [0w0, 0w8, 0w16, 0w24])

  (* count the i in [0, n) for which p i is false *)
  fun countFailures (n, p) =
    let fun loop (i, bad) = if i >= n then bad else loop (i + 1, if p i then bad else bad + 1)
    in loop (0, 0) end
end
