(* oracle.sml -- the original bit-at-a-time decoder, kept as a test oracle.

   This is the raw-DEFLATE decoder the library shipped before it switched to
   table-driven symbol decoding and bulk copies: one `getBits r 1` per code
   bit, one `pushByte` per output byte. It is slow and obviously faithful to
   puff.c, so the suite checks that the library gives the same output and
   the same error message on every stream. *)

structure Oracle :
sig
  exception Inflate of string
  (* output, and the offset of the first byte after the stream *)
  val inflateFrom : Word8Vector.vector * int -> Word8Vector.vector * int
  val inflate : Word8Vector.vector -> Word8Vector.vector
end =
struct
  exception Inflate of string

  structure W8 = Word8
  structure W8V = Word8Vector
  structure W32 = Word32

  (* ---------- bit reader ---------- *)
  (* state: input vector, byte position, current bit buffer, #bits in buffer *)
  type reader = { data : W8V.vector, pos : int ref, bitbuf : int ref, bitcnt : int ref }

  fun newReader (data, start) =
    { data = data, pos = ref start, bitbuf = ref 0, bitcnt = ref 0 }

  fun nextByte (r : reader) =
    let val p = !(#pos r)
    in if p >= W8V.length (#data r) then raise Inflate "unexpected end of input"
       else (#pos r := p + 1; W8.toInt (W8V.sub (#data r, p)))
    end

  (* read n bits, LSB-first *)
  fun getBits (r : reader) n =
    let
      fun ensure () =
        if !(#bitcnt r) >= n then ()
        else ( #bitbuf r := !(#bitbuf r) + nextByte r * (Word.toInt (Word.<< (0w1, Word.fromInt (!(#bitcnt r)))))
             ; #bitcnt r := !(#bitcnt r) + 8
             ; ensure () )
      val () = if n = 0 then () else ensure ()
      val mask = Word.toInt (Word.<< (0w1, Word.fromInt n)) - 1
      val v = Word.toInt (Word.andb (Word.fromInt (!(#bitbuf r)), Word.fromInt mask))
    in
      #bitbuf r := Word.toInt (Word.>> (Word.fromInt (!(#bitbuf r)), Word.fromInt n));
      #bitcnt r := !(#bitcnt r) - n;
      v
    end

  fun alignByte (r : reader) = ( #bitbuf r := 0; #bitcnt r := 0 )

  (* ---------- output buffer (also the sliding window) ---------- *)
  type outbuf = { arr : W8.word array ref, len : int ref }

  fun newOut () : outbuf = { arr = ref (Array.array (1024, 0w0)), len = ref 0 }

  fun ensureCap (ob : outbuf) extra =
    let
      val cap = Array.length (!(#arr ob))
      val () = if extra > Array.maxLen - !(#len ob)
               then raise Inflate "output too large" else ()
      val need = !(#len ob) + extra
    in
      if need <= cap then ()
      else
        let
          (* double, but never past maxLen (`c * 2` could overflow int) *)
          fun grow c =
            if c >= need then c
            else if c > Array.maxLen div 2 then Array.maxLen
            else grow (c * 2)
          val a' = Array.array (grow cap, 0w0)
                   handle Size => raise Inflate "output too large"
        in
          Array.copy { src = !(#arr ob), dst = a', di = 0 };
          #arr ob := a'
        end
    end

  fun pushByte (ob : outbuf) (b : W8.word) =
    ( ensureCap ob 1
    ; Array.update (!(#arr ob), !(#len ob), b)
    ; #len ob := !(#len ob) + 1 )

  fun copyMatch (ob : outbuf) (dist, len) =
    let
      val start = !(#len ob) - dist
    in
      if start < 0 then raise Inflate "invalid back-reference distance"
      else
        let
          fun loop 0 = ()
            | loop k =
                let val src = !(#len ob) - dist
                in pushByte ob (Array.sub (!(#arr ob), src)); loop (k - 1) end
        in loop len end
    end

  fun outToVector (ob : outbuf) =
    W8V.tabulate (!(#len ob), fn i => Array.sub (!(#arr ob), i))

  (* ---------- Huffman tables ---------- *)
  (* A canonical Huffman decoder built from a list of code lengths. We use the
     classic counts/offsets scheme (as in puff.c): `count.(len)` = number of
     codes of that length, `symbols` = symbols sorted by (len, symbol). *)
  type huffman = { counts : int array, symbols : int array }

  val maxBits = 15

  fun buildHuffman (lengths : int vector) : huffman =
    let
      val n = Vector.length lengths
      val counts = Array.array (maxBits + 1, 0)
      val () = Vector.app
        (fn l => if l > 0 then Array.update (counts, l, Array.sub (counts, l) + 1) else ())
        lengths
      (* offsets for each length *)
      val offsets = Array.array (maxBits + 2, 0)
      fun fillOffsets l =
        if l > maxBits then ()
        else ( Array.update (offsets, l + 1, Array.sub (offsets, l) + Array.sub (counts, l))
             ; fillOffsets (l + 1) )
      val () = fillOffsets 1
      val symbols = Array.array (n, 0)
      fun place s =
        if s >= n then ()
        else
          let val l = Vector.sub (lengths, s)
          in (if l > 0 then
                ( Array.update (symbols, Array.sub (offsets, l), s)
                ; Array.update (offsets, l, Array.sub (offsets, l) + 1) )
              else ())
           ; place (s + 1)
          end
      val () = place 0
    in
      { counts = counts, symbols = symbols }
    end

  (* Unused codes left by a set of code lengths (Kraft sum, as in puff.c):
     negative if over-subscribed, 0 if complete, positive if incomplete. An
     empty set counts as complete; decoding any symbol with it fails. *)
  fun codesLeft ({counts, ...} : huffman) =
    let
      fun loop (len, left) =
        if len > maxBits orelse left < 0 then left
        else loop (len + 1, left * 2 - Array.sub (counts, len))
      val total = Array.foldl (op +) 0 counts
    in
      if total = 0 then 0 else loop (1, 1)
    end

  (* An incomplete code is accepted only if it is a single one-bit code, which
     RFC 1951 allows for distances and zlib also for literals/lengths. *)
  fun checkCode (h as {counts, ...} : huffman, what) =
    let
      val left = codesLeft h
      val single = Array.sub (counts, 1) = 1 andalso Array.foldl (op +) 0 counts = 1
    in
      if left < 0 orelse (left > 0 andalso not single)
      then raise Inflate ("invalid " ^ what ^ " code lengths") else ()
    end

  (* decode one symbol using bit-at-a-time canonical decoding *)
  fun decodeSym (r : reader) ({counts, symbols} : huffman) =
    let
      fun loop (len, code, first, index) =
        if len > maxBits then raise Inflate "invalid Huffman code"
        else
          let
            val code = code + getBits r 1     (* one more (LSB) bit *)
            val cnt = Array.sub (counts, len)
          in
            if code - first < cnt
            then Array.sub (symbols, index + (code - first))
            else
              loop (len + 1, code * 2, (first + cnt) * 2, index + cnt)
          end
    in
      loop (1, 0, 0, 0)
    end

  (* length / distance base tables (RFC 1951) *)
  val lenBase = Vector.fromList [3,4,5,6,7,8,9,10,11,13,15,17,19,23,27,31,
                  35,43,51,59,67,83,99,115,131,163,195,227,258]
  val lenExtra = Vector.fromList [0,0,0,0,0,0,0,0,1,1,1,1,2,2,2,2,
                   3,3,3,3,4,4,4,4,5,5,5,5,0]
  val distBase = Vector.fromList [1,2,3,4,5,7,9,13,17,25,33,49,65,97,129,193,
                   257,385,513,769,1025,1537,2049,3073,4097,6145,
                   8193,12289,16385,24577]
  val distExtra = Vector.fromList [0,0,0,0,1,1,2,2,3,3,4,4,5,5,6,6,7,7,8,8,
                    9,9,10,10,11,11,12,12,13,13]

  fun inflateBlockData (r : reader) (ob : outbuf) (litHuff, distHuff) =
    let
      fun loop () =
        let val sym = decodeSym r litHuff
        in
          if sym = 256 then ()                 (* end of block *)
          else if sym < 256 then ( pushByte ob (W8.fromInt sym); loop () )
          else
            let
              val li = sym - 257
              val () = if li >= Vector.length lenBase
                       then raise Inflate "invalid length symbol" else ()
              val len = Vector.sub (lenBase, li) + getBits r (Vector.sub (lenExtra, li))
              val dsym = decodeSym r distHuff
              val () = if dsym >= Vector.length distBase
                       then raise Inflate "invalid distance symbol" else ()
              val dist = Vector.sub (distBase, dsym) + getBits r (Vector.sub (distExtra, dsym))
            in
              copyMatch ob (dist, len); loop ()
            end
        end
    in
      loop ()
    end

  (* fixed Huffman tables (RFC 1951 3.2.6) *)
  val fixedLit : huffman =
    buildHuffman (Vector.tabulate (288, fn s =>
      if s < 144 then 8 else if s < 256 then 9 else if s < 280 then 7 else 8))
  val fixedDist : huffman =
    buildHuffman (Vector.tabulate (30, fn _ => 5))

  fun storedBlock (r : reader) (ob : outbuf) =
    let
      val () = alignByte r
      val len = nextByte r + nextByte r * 256
      val nlen = nextByte r + nextByte r * 256
      val () = if W32.andb (W32.fromInt len, 0wxFFFF)
                  <> W32.andb (W32.notb (W32.fromInt nlen), 0wxFFFF)
               then raise Inflate "stored block length mismatch" else ()
      fun loop 0 = ()
        | loop k = ( pushByte ob (W8.fromInt (nextByte r)); loop (k - 1) )
    in
      loop len
    end

  fun dynamicBlock (r : reader) (ob : outbuf) =
    let
      val hlit = getBits r 5 + 257
      val hdist = getBits r 5 + 1
      val hclen = getBits r 4 + 4
      val () = if hlit > 286 orelse hdist > 30
               then raise Inflate "too many length or distance codes" else ()
      val clOrder = Vector.fromList [16,17,18,0,8,7,9,6,10,5,11,4,12,3,13,2,14,1,15]
      val clLens = Array.array (19, 0)
      fun readCl i =
        if i >= hclen then ()
        else ( Array.update (clLens, Vector.sub (clOrder, i), getBits r 3)
             ; readCl (i + 1) )
      val () = readCl 0
      val clHuff = buildHuffman (Vector.tabulate (19, fn i => Array.sub (clLens, i)))
      val () = if codesLeft clHuff <> 0
               then raise Inflate "invalid code-length code lengths" else ()
      (* read hlit+hdist code lengths using the code-length Huffman *)
      val total = hlit + hdist
      val lens = Array.array (total, 0)
      fun checkRepeat (i, rep) =
        if rep > total - i then raise Inflate "code length repeat too long" else ()
      fun readLens i =
        if i >= total then ()
        else
          let val sym = decodeSym r clHuff
          in
            if sym < 16 then ( Array.update (lens, i, sym); readLens (i + 1) )
            else if sym = 16 then
              let
                val () = if i = 0 then raise Inflate "bad repeat at start" else ()
                val prev = Array.sub (lens, i - 1)
                val rep = getBits r 2 + 3
                val () = checkRepeat (i, rep)
                fun put j = if j >= rep then ()
                            else ( Array.update (lens, i + j, prev); put (j + 1) )
                val () = put 0
              in readLens (i + rep) end
            else if sym = 17 then
              let val rep = getBits r 3 + 3
                  val () = checkRepeat (i, rep)
              in readLens (i + rep) end           (* zeros (already 0) *)
            else (* 18 *)
              let val rep = getBits r 7 + 11
                  val () = checkRepeat (i, rep)
              in readLens (i + rep) end
          end
      val () = readLens 0
      val () = if Array.sub (lens, 256) = 0
               then raise Inflate "missing end-of-block code" else ()
      val litHuff = buildHuffman (Vector.tabulate (hlit, fn i => Array.sub (lens, i)))
      val distHuff = buildHuffman (Vector.tabulate (hdist, fn i => Array.sub (lens, hlit + i)))
      val () = checkCode (litHuff, "literal/length")
      val () = checkCode (distHuff, "distance")
    in
      inflateBlockData r ob (litHuff, distHuff)
    end

  fun inflateInto (r : reader) (ob : outbuf) =
    let
      fun loop () =
        let
          val bfinal = getBits r 1
          val btype = getBits r 2
        in
          (case btype of
               0 => storedBlock r ob
             | 1 => inflateBlockData r ob (fixedLit, fixedDist)
             | 2 => dynamicBlock r ob
             | _ => raise Inflate "invalid block type");
          if bfinal = 1 then () else loop ()
        end
    in
      loop ()
    end

  (* Decode the DEFLATE stream that begins at byte `start`: the output and the
     offset of the first byte after the stream. *)
  fun inflateFrom (data, start) =
    let
      val r = newReader (data, start)
      val ob = newOut ()
    in
      inflateInto r ob; (outToVector ob, !(#pos r))
    end

  fun inflate data = #1 (inflateFrom (data, 0))
end
