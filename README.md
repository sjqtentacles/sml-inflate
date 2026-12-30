# sml-inflate

[![CI](https://github.com/sjqtentacles/sml-inflate/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-inflate/actions/workflows/ci.yml)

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
the trailer checksum and raise on mismatch. `gunzip` concatenates the members
of a multi-member file and ignores zero padding after the last one; any other
trailing bytes raise, in `zlib` too.

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
decompresses a raw-DEFLATE stored block and a zlib stream, then computes CRC-32
and Adler-32 over standard test vectors — all from fixed literal byte vectors,
so the output is byte-identical under MLton and Poly/ML:

```
=== sml-inflate demo ===

Raw DEFLATE (stored block):
  inflate(17 bytes) = "hello, world"

zlib stream (header + fixed-Huffman body + Adler-32 trailer):
  zlib(57 bytes) -> 360 bytes
  first 43 chars: "The quick brown fox jumps over the lazy dog"
  (Adler-32 trailer verified during decode)

Checksums (standard test vectors):
  crc32   "123456789" = CBF43926
  adler32 "123456789" = 091E01DE
  adler32 "Wikipedia" = 11E60398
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
