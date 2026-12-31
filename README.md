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

  (* preset dictionaries: dictionary first, then the stream *)
  val inflateWithDict : Word8Vector.vector -> Word8Vector.vector -> Word8Vector.vector
  val zlibWithDict    : Word8Vector.vector -> Word8Vector.vector -> Word8Vector.vector

  (* errors as values, and an output limit *)
  datatype error =
      Truncated
    | Corrupt of string
    | ChecksumMismatch of { expected : Word32.word, actual : Word32.word }
    | NeedDict of Word32.word
    | OutputLimit
  datatype 'a result = Ok of 'a | Error of error
  val errorMessage : error -> string

  val inflateWith : { maxOutput : int option } -> Word8Vector.vector -> Word8Vector.vector result
  val zlibWith    : { maxOutput : int option } -> Word8Vector.vector -> Word8Vector.vector result
  val gunzipWith  : { maxOutput : int option } -> Word8Vector.vector -> Word8Vector.vector result
end
```

### `inflate`, `zlib`, `gunzip`

Malformed, truncated, or checksum-failing input raises `Inflate msg` rather
than a generic `Match` or `Subscript`.

- `inflate` stops at the end of the final block and ignores any bytes after
  it.
- `zlib` verifies the Adler-32 trailer and raises on a mismatch and on bytes
  after the trailer.
- `gunzip` verifies the CRC-32 trailer, concatenates the members of a
  multi-member file and ignores zero padding after the last one; any other
  trailing bytes raise.

### `inflateWith`, `zlibWith`, `gunzipWith`

The same decoders, returning `Error e` instead of raising, with a cap on the
output:

```sml
case Inflate.gunzipWith { maxOutput = SOME 10000000 } bytes of
    Inflate.Ok data => use data
  | Inflate.Error Inflate.Truncated => (* wait for the rest of the file *)
  | Inflate.Error Inflate.OutputLimit => (* more than 10 MB: refuse *)
  | Inflate.Error e => fail (Inflate.errorMessage e)
```

| `error` | meaning |
|---|---|
| `Truncated` | the input ended early; the same bytes with more appended may decode (also given for any input shorter than the smallest container: 6 bytes for zlib, 18 for gzip) |
| `Corrupt msg` | not a valid stream; `msg` is the text `Inflate` would carry |
| `ChecksumMismatch {expected, actual}` | `expected` is stored in the stream, `actual` was computed (Adler-32, CRC-32, or the 16-bit gzip header CRC) |
| `NeedDict id` | a zlib stream that needs the preset dictionary whose Adler-32 is `id` |
| `OutputLimit` | the output would be longer than `maxOutput` (or than the compiler's largest vector) |

`maxOutput = NONE` means no limit; an output of exactly `maxOutput` bytes is
allowed; for gzip the limit covers all members together. `SOME 0` (or a
negative number) is not "no limit": it allows only an empty output. A highly compressed
stream expands about 1000 times, so set a limit when the input is not
trusted.

`zlibWith` and `gunzipWith` also make the checks that zlib (the C library)
makes and that `zlib` and `gunzip` here do not, so that streams those two
accept today keep decoding:

| check | `zlib` / `gunzip` | `zlibWith` / `gunzipWith` |
|---|---|---|
| gzip ISIZE equals the output length modulo 2^32 | not checked | `Corrupt "gzip: ISIZE mismatch"` |
| gzip header CRC (FHCRC), when present | skipped | `ChecksumMismatch` |
| zlib window size field (CINFO) at most 7 | not checked | `Corrupt "zlib: invalid window size"` |
| zlib stream asking for a preset dictionary (FDICT) | decoded without one | `NeedDict id` |

### Preset dictionaries

A zlib stream may be compressed against a dictionary both sides already hold
(RFC 1950, FDICT). `zlibWithDict dict stream` decodes one, after checking
that `adler32 dict` is the DICTID the stream names (otherwise
`Inflate "zlib: wrong preset dictionary"`); a stream without FDICT is decoded
as usual and `dict` is not used. `inflateWithDict dict stream`
is the same for raw DEFLATE, which has no DICTID to check. Only the last
32768 bytes of a dictionary can be referenced.

### `Inflate` messages

| source | messages |
|---|---|
| DEFLATE | `unexpected end of input`, `invalid block type`, `stored block length mismatch`, `too many length or distance codes`, `invalid code-length code lengths`, `bad repeat at start`, `code length repeat too long`, `missing end-of-block code`, `invalid literal/length code lengths`, `invalid distance code lengths`, `invalid Huffman code`, `invalid length symbol`, `invalid distance symbol`, `invalid back-reference distance`, `output too large` |
| zlib | `zlib: too short`, `zlib: not DEFLATE`, `zlib: bad header check`, `zlib: truncated`, `zlib: trailing bytes`, `zlib: Adler-32 mismatch`; from `zlibWithDict` also `zlib: invalid window size`, `zlib: wrong preset dictionary` |
| gzip | `gzip: too short`, `gzip: bad magic`, `gzip: not DEFLATE`, `gzip: reserved flag bits set`, `gzip: truncated header`, `gzip: truncated`, `gzip: CRC-32 mismatch`, `gzip: trailing bytes` |

### Memory and speed

Everything is one-shot: the whole input is passed in and the whole output is
built in memory, in a byte buffer that doubles as it fills and is copied once
into the result, so the peak can reach about three times the output size.
There is no streaming interface.

Symbols are decoded with a 9-bit lookup table per Huffman code (longer codes
fall back to a bit-by-bit walk), stored blocks and non-overlapping matches
are copied in bulk, and Adler-32 reduces its sums once per 3854 bytes.

### Which package?

This is the `Word8Vector` **decoder**: it is what `sml-image` (PNG) and
`sml-gzip` build on. Compression lives in `sml-deflate`. Note that
`sml-deflate` also defines a structure called `Inflate`, with a different type
(`string -> string option`), so the two cannot both be visible in one MLB
scope; hide one with `local ... in ... end`.

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
decompresses a raw-DEFLATE stored block and a zlib stream, computes CRC-32
and Adler-32 over standard test vectors, then shows the typed errors, the
output limit and a preset dictionary — all from fixed literal byte vectors,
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

Typed errors and an output limit (zlibWith):
  whole stream, no limit    : Ok, 360 bytes
  whole stream, limit 100   : Error: output too large
  first 40 bytes only       : Error: unexpected end of input
  last trailer byte changed : Error: checksum mismatch: expected 6531813A, got 65318139

Preset dictionary (zlibWithDict):
  without the dictionary    : Error: preset dictionary 1D540489 required
  with it                   : "hello, hello!"
```

## Building & testing

```sh
make test        # build + run under MLton
make test-poly   # run under Poly/ML
make all-tests   # both compilers
make fixtures    # regenerate test/fixtures.sml from python's zlib
```

### Test fixtures

The suite has 355 checks and prints the same bytes under both compilers
(`make verify-identical`).

The golden fixtures in `test/fixtures.sml` are produced **outside this repo**
by the reference zlib implementation (via Python's `zlib` module in
`bin/gen_fixtures.py`) and committed as byte arrays. This validates the decoder
against an independent encoder, covering stored, fixed-Huffman, and
dynamic-Huffman blocks, LZ77 back-references, a large window-stressing payload,
the zlib and gzip wrappers, and the empty input; several blocks in one stream
(including a stored block that starts in the middle of a byte), Huffman codes
up to 15 bits, zlib at levels 0/1/6/9, all 32 combinations of the gzip header
flags, 1,000,000 bytes of `0xFF`, 70,000 incompressible bytes in two stored
blocks, and preset dictionaries shorter and longer than the window.

A few streams zlib never emits are assembled bit by bit by the same script and
then checked against zlib's *decoder*: a match at the largest distance
(32768), and the malformed blocks, each of which zlib must reject.

`test/oracle.sml` keeps the original bit-at-a-time decoder. The suite requires
the library to agree with it, in output and in error message, on every
fixture, on every proper prefix, and after every single-bit flip of the
smaller fixtures.

The negative tests name the `Inflate` message they expect, so a test cannot
pass because some other check fired first, and every proper prefix of the
raw, zlib and gzip fixtures must be reported as `Truncated`.

## License

See [LICENSE](LICENSE).
