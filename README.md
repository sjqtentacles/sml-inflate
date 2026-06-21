# sml-inflate

Pure-Standard-ML **DEFLATE / zlib / gzip decompression** plus **CRC-32** and
**Adler-32** checksums. No FFI, no C, no external dependencies — just the
Basis Library. Deterministic and byte-identical across
[MLton](http://mlton.org/) and [Poly/ML](https://www.polyml.org/).

Implements the relevant standards:

- **RFC 1951** — DEFLATE compressed data format (stored, fixed-Huffman, and
  dynamic-Huffman blocks; LZ77 back-references)
- **RFC 1950** — zlib container (2-byte header + Adler-32 trailer)
- **RFC 1952** — gzip container (header with optional FNAME/FCOMMENT/etc. +
  CRC-32 / ISIZE trailer)

## Installation

With [`smlpkg`](https://github.com/diku-dk/smlpkg):

```sh
smlpkg add github.com/sjqtentacles/sml-inflate
smlpkg sync
```

Then reference `lib/github.com/sjqtentacles/sml-inflate/inflate.mlb` from your
`.mlb`.

## API

```sml
signature INFLATE =
sig
  exception Inflate of string

  val crc32   : Word8Vector.vector -> Word32.word
  val adler32 : Word8Vector.vector -> Word32.word

  val inflate : Word8Vector.vector -> Word8Vector.vector   (* raw DEFLATE  *)
  val zlib    : Word8Vector.vector -> Word8Vector.vector   (* RFC 1950     *)
  val gunzip  : Word8Vector.vector -> Word8Vector.vector   (* RFC 1952     *)
end
```

Malformed, truncated, or checksum-failing input raises `Inflate msg` rather
than a generic `Match` or `Subscript`. The `zlib` and `gunzip` wrappers verify
the trailer checksum and raise on mismatch.

## Example

```sml
(* Decompress a gzip blob read from disk. *)
val raw   = (* ... read a .gz file into a Word8Vector.vector ... *)
val plain = Inflate.gunzip raw
val text  = Byte.bytesToString plain

(* Checksums on their own. *)
val () = print (Word32.fmt StringCvt.HEX (Inflate.crc32 (Byte.stringToBytes "123456789")))
(* prints CBF43926 *)
```

## Building & testing

```sh
make test        # build + run under MLton
make test-poly   # run under Poly/ML
make all-tests   # both compilers
make fixtures    # regenerate test/fixtures.sml from python's zlib
```

### Test fixtures

The golden fixtures in `test/fixtures.sml` are produced **outside this repo**
by the reference zlib implementation (via Python's `zlib` module in
`bin/gen_fixtures.py`) and committed as byte arrays. This validates the decoder
against an independent encoder, covering stored, fixed-Huffman, and
dynamic-Huffman blocks, LZ77 back-references, a large window-stressing payload,
the zlib and gzip wrappers, and the empty input. The edge-case suite confirms
that truncated streams, reserved block types, bad container headers, and
checksum mismatches all raise `Inflate`.

## License

See [LICENSE](LICENSE).
