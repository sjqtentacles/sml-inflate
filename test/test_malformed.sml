(* test_malformed.sml -- container framing and DEFLATE header validation.

   Unlike Harness.checkRaises these checks require the `Inflate` exception and
   its message, so that a stray Size or Subscript does not pass. The dynamic
   block headers were built by hand and run through the reference zlib (via
   Python), which accepts the valid ones and rejects each malformed one. *)

structure MalformedTests =
struct
  structure I = Inflate
  open Support

  fun bytes l = Word8Vector.fromList l : Word8Vector.vector

  fun outcome f =
    toStr (f ())
    handle I.Inflate msg => "Inflate: " ^ msg
         | e => "exception " ^ exnName e

  fun gives name expected f = Harness.checkString name (expected, outcome f)
  fun fails name msg f = gives name ("Inflate: " ^ msg) f

  fun gz l () = I.gunzip (bytes l)
  fun zl l () = I.zlib (bytes l)
  fun raw v () = I.inflate v

  val zeros8 = List.tabulate (8, fn _ => 0w0) : Word8.word list
  fun header flg = [0wx1F,0wx8B,0wx08,flg,0w0,0w0,0w0,0w0,0w0,0wx03] : Word8.word list

  (* "hello" and "world" as gzip: a 10-byte header, 7 bytes of DEFLATE data and
     the 8-byte trailer; then "hello" as zlib. *)
  val hello = header 0w0 @
    [0wxCB,0wx48,0wxCD,0wxC9,0wxC9,0wx07,0wx00,0wx86,0wxA6,0wx10,0wx36,0wx05,0wx00,0wx00,0wx00]
  val world = header 0w0 @
    [0wx2B,0wxCF,0wx2F,0wxCA,0wx49,0wx01,0wx00,0wx43,0wx11,0wx77,0wx3A,0wx05,0wx00,0wx00,0wx00]
  val zhello = [0wx78,0wx9C,0wxCB,0wx48,0wxCD,0wxC9,0wxC9,0wx07,0wx00,0wx06,0wx2C,0wx02,0wx15] : Word8.word list

  fun insertAt (i, new, l) = List.take (l, i) @ new @ List.drop (l, i)

  (* blocks that zlib accepts: (name, plaintext, stream) *)
  val valid =
    [ ("single one-bit distance code", "aaaa",
       bytes
            [0wx0D,0wxE0,0wx01,0wx01,0wx00,0wx00,0wx00,0wx80,0wx10,
            0wx6C,0wxF5,0wxFF,0wx44,0wxB1,0wx00])
    , ("no distance codes", "aa",
       bytes
            [0wx05,0wxE0,0wx01,0wx05,0wx00,0wx00,0wx00,0wx00,0wx20,
            0wx6C,0wxED,0wxFF,0wx89,0wx10])
    , ("single one-bit literal/length code", "",
       bytes
            [0wx05,0wxE0,0wx01,0wx05,0wx00,0wx00,0wx00,0wx00,0wx20,
            0wxFC,0wx7F,0wx1D])
    , ("286 literal/length and 30 distance codes", String.implode (List.tabulate (259, fn _ => #"a")),
       bytes
            [0wxED,0wxFD,0wx01,0wx01,0wx00,0wx00,0wx00,0wx80,0wx10,
            0wx6C,0wxF5,0wxFF,0wx44,0wx47,0wx72,0wx84,0wx05])
    , ("repeats that end exactly at the end", "a",
       bytes
            [0wx05,0wxE2,0wx21,0wx01,0wx00,0wx00,0wx00,0wx00,0wx10,
            0wx6C,0wxF5,0wxFF,0wx84,0wx20]) ]

  (* blocks that zlib rejects: (name, our message, stream) *)
  val invalid =
    [ ("over-subscribed literal/length code", "invalid literal/length code lengths",
       bytes
            [0wx05,0wxE0,0wx81,0wx00,0wx00,0wx00,0wx00,0wx00,0wx10,
            0wxB4,0wxF2,0wx1F,0wx01,0wx00])
    , ("incomplete literal/length code", "invalid literal/length code lengths",
       bytes
            [0wx05,0wxE0,0wx01,0wx01,0wx00,0wx00,0wx00,0wx80,0wx10,
            0wx6C,0wxED,0wxFF,0wx89,0wx20])
    , ("over-subscribed distance code", "invalid distance code lengths",
       bytes
            [0wx0D,0wxE2,0wx01,0wx01,0wx00,0wx00,0wx00,0wx80,0wx10,
            0wx6C,0wxF5,0wxFF,0wx44,0wx41])
    , ("incomplete distance code", "invalid distance code lengths",
       bytes
            [0wx0D,0wxE0,0wx01,0wx01,0wx00,0wx00,0wx00,0wx80,0wx10,
            0wx6C,0wxF5,0wxFF,0wx44,0wx65,0wx02])
    , ("287 literal/length codes", "too many length or distance codes",
       bytes
            [0wxF5,0wxE0,0wx81,0wx00,0wx00,0wx00,0wx00,0wx00,0wx10,
            0wxB4,0wxFA,0wx9F,0wx70,0wx42])
    , ("31 distance codes", "too many length or distance codes",
       bytes
            [0wx05,0wxFE,0wx81,0wx00,0wx00,0wx00,0wx00,0wx00,0wx10,
            0wxB4,0wxFA,0wx9F,0wxE0,0wx44])
    , ("no end-of-block code", "missing end-of-block code",
       bytes
            [0wx05,0wxE0,0wx81,0wx00,0wx00,0wx00,0wx00,0wx00,0wx10,
            0wxB4,0wxF2,0wx3F,0wx01,0wx00,0wx00])
    , ("code 16 runs past the end", "code length repeat too long",
       bytes
            [0wx05,0wxE1,0wx05,0wx01,0wx00,0wx00,0wx00,0wx00,0wx10,
            0wx6C,0wxF5,0wxFF,0wx84,0wx10])
    , ("code 17 runs past the end", "code length repeat too long",
       bytes
            [0wx05,0wxE1,0wx21,0wx01,0wx00,0wx00,0wx00,0wx00,0wx10,
            0wx6C,0wxF5,0wxFF,0wx84,0wx20])
    , ("code 18 runs past the end", "code length repeat too long",
       bytes
            [0wx05,0wxE0,0wx81,0wx00,0wx00,0wx00,0wx00,0wx00,0wx10,
            0wxB4,0wxFA,0wx9F,0wxF0,0wx2F])
    , ("incomplete code-length code", "invalid code-length code lengths",
       bytes
            [0wx05,0wxE0,0wx01,0wx01,0wx00,0wx00,0wx00,0wx00,0wx20,
            0wx68,0wxC5,0wxBF,0wx09,0wx10])
    , ("over-subscribed code-length code", "invalid code-length code lengths",
       bytes
            [0wx05,0wxE0,0wx81,0wx04,0wx00,0wx00,0wx00,0wx00,0wx10,
            0wxB0,0wxF6,0wx97,0wx58]) ]

  fun run () =
    let
      val _ = Harness.section "short containers"
      val () = fails "zlib FDICT header without room for a trailer"
                 "zlib: truncated" (zl [0wx78,0wxBB,0w0,0w0,0w0,0w0])
      val () = fails "zlib trailer cut short" "zlib: truncated"
                 (zl (List.take (zhello, List.length zhello - 1)))
      val () = fails "gzip FEXTRA longer than the input" "gzip: truncated header"
                 (gz (header 0wx04 @ [0wxFF,0wxFF] @ zeros8))
      val () = fails "gzip FHCRC leaves no room" "gzip: truncated header"
                 (gz (header 0wx02 @ zeros8))
      val () = fails "gzip FNAME leaves no room" "gzip: truncated header"
                 (gz (header 0wx08 @ List.tabulate (7, fn _ => 0w97) @ [0w0]))
      val () = fails "gzip trailer cut short" "gzip: truncated"
                 (gz (List.take (hello, List.length hello - 1)))

      val _ = Harness.section "trailer position / gzip members"
      val () = gives "one member" "hello" (gz hello)
      val () = gives "two equal members" "hellohello" (gz (hello @ hello))
      val () = gives "two different members" "helloworld" (gz (hello @ world))
      val () = gives "three members and zero padding" "helloworldhello"
                 (gz (hello @ world @ hello @ zeros8))
      val () = gives "one zero byte of padding" "hello" (gz (hello @ [0w0]))
      val () = fails "junk before the gzip trailer" "gzip: CRC-32 mismatch"
                 (gz (insertAt (17, [0w1,0w2,0w3,0w4,0w5], hello)))
      val () = fails "junk after the gzip trailer" "gzip: trailing bytes"
                 (gz (hello @ [0w1]))
      val () = fails "junk after gzip zero padding" "gzip: trailing bytes"
                 (gz (hello @ [0w0,0w0,0w1]))
      val () = fails "truncated second member" "gzip: too short"
                 (gz (hello @ List.take (world, 12)))
      val () = fails "corrupt second member" "gzip: CRC-32 mismatch"
                 (gz (hello @ insertAt (17, [0w1], world)))
      val () = gives "zlib" "hello" (zl zhello)
      val () = fails "junk before the zlib trailer" "zlib: trailing bytes"
                 (zl (insertAt (List.length zhello - 4, [0w1,0w2], zhello)))
      val () = fails "junk after the zlib trailer" "zlib: trailing bytes"
                 (zl (zhello @ [0w0]))

      val _ = Harness.section "gzip reserved flags"
      fun withFlag f = List.take (hello, 3) @ [f] @ List.drop (hello, 4)
      val () = List.app
                 (fn (n, f) => fails n "gzip: reserved flag bits set" (gz (withFlag f)))
                 [ ("bit 5", 0wx20), ("bit 6", 0wx40), ("bit 7", 0wx80) ]
      val () = gives "FTEXT is ignored" "hello" (gz (withFlag 0wx01))

      val _ = Harness.section "dynamic block headers: valid"
      val () = List.app (fn (n, plain, v) => gives n plain (raw v)) valid

      val _ = Harness.section "dynamic block headers: malformed"
      val () = List.app (fn (n, msg, v) => fails n msg (raw v)) invalid
    in
      ()
    end
end
