#!/usr/bin/env python3
# gen_fixtures.py -- regenerate test/fixtures.sml from python's zlib.
#
# The golden fixtures are authored OUTSIDE this repo (by the reference zlib
# implementation) and checked in as byte arrays, so the decoder is validated
# against an independent encoder. Run:  python3 bin/gen_fixtures.py
import zlib, os, struct
import gzip as gzipmod

def raw_deflate(data, level, strategy=zlib.Z_DEFAULT_STRATEGY):
    c = zlib.compressobj(level, zlib.DEFLATED, -15, 9, strategy)
    return c.compress(data) + c.flush()

def gzip_bytes(data):
    c = zlib.compressobj(6, zlib.DEFLATED, 31)
    return c.compress(data) + c.flush()

plain_small = b"hello, world"
plain_text = (b"The quick brown fox jumps over the lazy dog. " * 8)
plain_repeat = b"AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA" * 4

# Varied, low-redundancy English prose forces zlib to emit a *dynamic*
# Huffman block (a custom code table) rather than the fixed table.
plain_dyn = (
    b"Standard ML is a general-purpose, modular, functional programming "
    b"language with compile-time type checking and type inference. "
    b"It is popular among compiler writers and programming-language "
    b"researchers, as well as in the development of theorem provers. "
    b"DEFLATE combines LZ77 with Huffman coding; zlib and gzip wrap it "
    b"with checksums (Adler-32 and CRC-32 respectively)."
)
# A larger payload (>32 KiB window stress) mixing prose and repetition.
plain_large = (plain_dyn + b" " + plain_text) * 64

stored = raw_deflate(plain_small, 0)
fixed = raw_deflate(plain_text, 9, zlib.Z_FIXED)
dynamic = raw_deflate(plain_dyn, 9)
zlibw = zlib.compress(plain_text, 9)
gz = gzip_bytes(plain_text)
backref = raw_deflate(plain_repeat, 9)
large = raw_deflate(plain_large, 9)
empty_raw = raw_deflate(b"", 9)

assert dynamic[0] & 0x06 == 0x04, "expected a dynamic Huffman block (BTYPE=10)"

# ---------------------------------------------------------------------------
# Second generation of fixtures: paths the single-block streams above never
# reach. Streams come from zlib where zlib can be made to produce them; the
# few it never emits (a match at distance 32768, optional gzip header fields,
# malformed blocks) are assembled here bit by bit and then checked against
# zlib's own decoder, which must accept the valid ones and reject the rest.

def raw_inflate(data, zdict=None):
    d = zlib.decompressobj(-15, zdict) if zdict is not None else zlib.decompressobj(-15)
    out = d.decompress(data)
    assert d.eof, "stream did not end"
    return out, len(data) - len(d.unused_data)

def zlib_rejects(data):
    d = zlib.decompressobj(-15)
    try:
        d.decompress(data)
    except zlib.error:
        return True
    return False

def lcg_bytes(n, seed=1):
    # x' = (1103515245 x + 12345) mod 2^31, byte = bits 16..23; the tests
    # regenerate the same sequence.
    out = bytearray()
    x = seed
    for _ in range(n):
        x = (x * 1103515245 + 12345) & 0x7FFFFFFF
        out.append((x >> 16) & 0xFF)
    return bytes(out)

class Bits:
    """LSB-first bit writer (RFC 1951 3.1.1)."""
    def __init__(self):
        self.out = bytearray(); self.acc = 0; self.n = 0
    def bits(self, value, count):          # data elements: LSB first
        for k in range(count):
            self.acc |= ((value >> k) & 1) << self.n
            self.n += 1
            if self.n == 8:
                self.out.append(self.acc); self.acc = 0; self.n = 0
    def code(self, value, count):          # Huffman codes: MSB first
        for k in range(count - 1, -1, -1):
            self.bits((value >> k) & 1, 1)
    def done(self):
        if self.n:
            self.out.append(self.acc); self.acc = 0; self.n = 0
        return bytes(self.out)

LEN_BASE = [3,4,5,6,7,8,9,10,11,13,15,17,19,23,27,31,35,43,51,59,67,83,99,115,
            131,163,195,227,258]
LEN_EXTRA = [0,0,0,0,0,0,0,0,1,1,1,1,2,2,2,2,3,3,3,3,4,4,4,4,5,5,5,5,0]
DIST_BASE = [1,2,3,4,5,7,9,13,17,25,33,49,65,97,129,193,257,385,513,769,1025,
             1537,2049,3073,4097,6145,8193,12289,16385,24577]
DIST_EXTRA = [0,0,0,0,1,1,2,2,3,3,4,4,5,5,6,6,7,7,8,8,9,9,10,10,11,11,12,12,13,13]

class Fixed(Bits):
    """Encoder for one final fixed-Huffman block (RFC 1951 3.2.6)."""
    def __init__(self):
        Bits.__init__(self)
        self.bits(1, 1); self.bits(1, 2)
    def sym(self, s):
        if s < 144: self.code(0x30 + s, 8)
        elif s < 256: self.code(0x190 + s - 144, 9)
        elif s < 280: self.code(s - 256, 7)
        else: self.code(0xC0 + s - 280, 8)
    def lit(self, data):
        for b in data: self.sym(b)
    def dist_sym(self, s):
        self.code(s, 5)
    def match(self, dist, length):
        li = max(i for i in range(29) if LEN_BASE[i] <= length)
        if length == 258: li = 28
        self.sym(257 + li); self.bits(length - LEN_BASE[li], LEN_EXTRA[li])
        di = max(i for i in range(30) if DIST_BASE[i] <= dist)
        self.dist_sym(di); self.bits(dist - DIST_BASE[di], DIST_EXTRA[di])
    def end(self):
        self.sym(256)
        return self.done()

# --- several blocks in one stream: stored, fixed, dynamic -------------------
# A full flush ends the block, emits an empty stored block (which starts in
# the middle of a byte after a Huffman block) and forgets the window, so
# pieces from separate compressors concatenate into one valid stream.
def piece(data, level, strategy, last):
    c = zlib.compressobj(level, zlib.DEFLATED, -15, 9, strategy)
    return c.compress(data) + c.flush(zlib.Z_FINISH if last else zlib.Z_FULL_FLUSH)

mixed_plain = plain_small + plain_text + plain_dyn + plain_text
mixed = (piece(plain_small, 0, zlib.Z_DEFAULT_STRATEGY, False)
         + piece(plain_text, 9, zlib.Z_FIXED, False)
         + piece(plain_dyn, 9, zlib.Z_DEFAULT_STRATEGY, False)
         + piece(plain_text, 9, zlib.Z_FIXED, True))
assert raw_inflate(mixed) == (mixed_plain, len(mixed))

# --- zlib container at several levels (different FLEVEL header bits) --------
zlib_levels = [(lv, zlib.compress(plain_dyn, lv)) for lv in (0, 1, 6, 9)]
assert len(set(z[:2] for _, z in zlib_levels)) >= 3

# --- gzip: all 32 combinations of the five header flags ---------------------
FTEXT, FHCRC, FEXTRA, FNAME, FCOMMENT = 1, 2, 4, 8, 16
def gzip_member(data, flg):
    h = bytearray([0x1F, 0x8B, 8, flg, 0x78, 0x56, 0x34, 0x12, 2, 3])
    if flg & FEXTRA:
        extra = b"AP\x03\x00sml"            # one subfield: id "AP", 3 bytes
        h += struct.pack("<H", len(extra)) + extra
    if flg & FNAME: h += b"hello.txt\x00"
    if flg & FCOMMENT: h += b"a comment\x00"
    if flg & FHCRC: h += struct.pack("<H", zlib.crc32(bytes(h)) & 0xFFFF)
    return (bytes(h) + raw_deflate(data, 9)
            + struct.pack("<II", zlib.crc32(data), len(data) & 0xFFFFFFFF))
gzip_flags = [(flg, gzip_member(plain_small, flg)) for flg in range(32)]
for flg, g in gzip_flags:
    assert zlib.decompress(g, 31) == plain_small, flg
    assert gzipmod.decompress(g) == plain_small, flg

# --- long codes: Fibonacci symbol counts force 15-bit Huffman codes ---------
def fib_plain():
    out = bytearray(); a, b = 1, 1
    for k in range(20):
        out += bytes([97 + k]) * a
        a, b = b, a + b
    return bytes(out)
longcode_plain = fib_plain()
longcode = raw_deflate(longcode_plain, 9, zlib.Z_HUFFMAN_ONLY)
assert raw_inflate(longcode) == (longcode_plain, len(longcode))

# --- runs: 1,000,000 bytes of 0xFF (length-258 matches at distance 1) -------
ff_plain = b"\xff" * 1000000
ff = raw_deflate(ff_plain, 9)
assert zlib.adler32(ff_plain) == 0x3843E1BE and zlib.crc32(ff_plain) == 0x13FBDA0D

# --- a match at the largest distance, 32768 (zlib stops at 32506) -----------
f = Fixed()
f.lit(b"abc")
for _ in range(126): f.match(3, 258)
f.match(3, 257)                      # 32768 bytes so far
f.match(32768, 3)                    # "abc" again, from the very first bytes
f.lit(b"!")
far = f.end()
far_plain = (b"abc" * 10923)[:32768] + b"abc!"
assert raw_inflate(far) == (far_plain, len(far))

# --- incompressible data longer than one stored block -----------------------
# Not embedded (70 KiB): the test rebuilds both the data and the stored-block
# framing and compares lengths and CRC-32s with the ones recorded here.
lcg_plain = lcg_bytes(70000)
lcg_stored = raw_deflate(lcg_plain, 0)
def stored_stream(data):
    out = bytearray(); i = 0
    while True:
        chunk = data[i:i + 65535]; i += len(chunk)
        last = i >= len(data)
        out += bytes([1 if last else 0]) + struct.pack("<HH", len(chunk), len(chunk) ^ 0xFFFF) + chunk
        if last: return bytes(out)
assert lcg_stored == stored_stream(lcg_plain), "zlib's stored framing changed"

# --- preset dictionaries (RFC 1950 FDICT) -----------------------------------
dict_small = b"the quick brown fox jumps over the lazy dog; pack my box with five dozen liquor jugs"
dict_plain = b"pack my box with the quick brown fox; five dozen lazy dog jugs"
def with_dict(data, zdict, wbits):
    c = zlib.compressobj(9, zlib.DEFLATED, wbits, 9, zlib.Z_DEFAULT_STRATEGY, zdict)
    return c.compress(data) + c.flush()
dict_raw = with_dict(dict_plain, dict_small, -15)
dict_zlib = with_dict(dict_plain, dict_small, 15)
assert dict_zlib[1] & 0x20 and dict_zlib[2:6] == struct.pack(">I", zlib.adler32(dict_small))
assert raw_inflate(dict_raw, dict_small)[0] == dict_plain
assert zlib_rejects(dict_raw), "expected matches that reach into the dictionary"
# a dictionary longer than the window: only its tail can be referenced, but
# DICTID is the Adler-32 of all of it. The tests rebuild it with the LCG.
dict_big = lcg_bytes(40000, seed=7)
bigdict_plain = dict_big[39000:39900] + b" / " + dict_big[39950:40000]
bigdict_zlib = with_dict(bigdict_plain, dict_big, 15)
assert len(bigdict_zlib) < 100
d = zlib.decompressobj(15, dict_big); assert d.decompress(bigdict_zlib) == bigdict_plain
# an FDICT stream with no match into the dictionary at all
nodictref_plain = b"0123456789"
nodictref_zlib = with_dict(nodictref_plain, b"zzzzzzzzzzzzzzzzyyyyyyyyyyyyyyyy", 15)
assert nodictref_zlib[1] & 0x20

# a match at distance 32768 as the very first thing: reaches the first byte
# of a 32768-byte dictionary, and nothing at all of a shorter one
f = Fixed(); f.match(32768, 3); dictfar = f.end()
dict_win = lcg_bytes(32768, seed=11)
assert raw_inflate(dictfar, dict_win)[0] == dict_win[:3]
assert zlib_rejects(dictfar)

# --- the optional checks: zlib (the library) rejects each of these ----------
def rejected(data, wbits):
    try:
        zlib.decompress(data, wbits)
    except zlib.error:
        return True
    return False
g = bytearray(gzip_flags[0][1]); g[-1] ^= 1          # ISIZE
assert rejected(bytes(g), 31)
g = bytearray(gzip_flags[FHCRC][1]); g[10] ^= 1      # FHCRC
assert rejected(bytes(g), 31)
z = zlib.compress(plain_small, 9)
cinfo8 = bytes([0x88, 0x1C]) + z[2:]                 # CINFO = 8
assert (0x88 * 256 + 0x1C) % 31 == 0 and rejected(cinfo8, 15)

# --- malformed raw streams: (name, the message this library gives, bytes) ---
pad = bytes(4)
f = Fixed(); f.match(1, 3); bad_dist_start = f.end()
f = Fixed(); f.lit(b"ab"); f.match(3, 3); bad_dist_far = f.end()
f = Fixed(); f.lit(b"a"); f.sym(257); f.dist_sym(30); bad_dcode30 = f.done() + pad
f = Fixed(); f.lit(b"a"); f.sym(257); f.dist_sym(31); bad_dcode31 = f.done() + pad
f = Fixed(); f.lit(b"a"); f.sym(257); f.dist_sym(30); bad_dcode_short = f.done()
f = Fixed(); f.lit(b"a"); f.sym(286); bad_len286 = f.done() + pad
f = Fixed(); f.lit(b"a"); f.sym(287); bad_len287 = f.done() + pad
bad_stored_len = bytes([1, 5, 0, 0, 0]) + b"hello"
bad_stored_len2 = bytes([1, 5, 0, 0xFA, 0xFE]) + b"hello"
b = Bits(); b.bits(1, 1); b.bits(2, 2); b.bits(0, 5); b.bits(0, 5); b.bits(0, 4)
for l in (1, 0, 0, 1): b.bits(l, 3)       # code lengths for symbols 16,17,18,0
b.code(1, 1)                              # symbol 16 first: nothing to repeat
bad_repeat_first = b.done() + pad
bad_raw = [
    ("match before any output", "invalid back-reference distance", bad_dist_start),
    ("match one byte too far back", "invalid back-reference distance", bad_dist_far),
    ("fixed distance code 30", "invalid Huffman code", bad_dcode30),
    ("fixed distance code 31", "invalid Huffman code", bad_dcode31),
    ("fixed distance code 30 at the end of input", "unexpected end of input", bad_dcode_short),
    ("fixed length symbol 286", "invalid length symbol", bad_len286),
    ("fixed length symbol 287", "invalid length symbol", bad_len287),
    ("stored LEN/NLEN both zero-complement wrong", "stored block length mismatch", bad_stored_len),
    ("stored NLEN off by one bit", "stored block length mismatch", bad_stored_len2),
    ("repeat code 16 first", "bad repeat at start", bad_repeat_first),
]
for name, msg, data in bad_raw:
    assert zlib_rejects(data), name
# the neighbouring valid stream for the "one byte too far" case
f = Fixed(); f.lit(b"ab"); f.match(2, 3); ok_dist_edge = f.end()
assert raw_inflate(ok_dist_edge)[0] == b"ababa"


def sml_list(bs):
    return "[" + ",".join("0wx%02X" % b for b in bs) + "]"

def sml_str(bs):
    return '"' + "".join("\\%03d" % b if (b < 32 or b > 126 or b in (34, 92)) else chr(b) for b in bs) + '"'

here = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
out = os.path.join(here, "test", "fixtures.sml")
with open(out, "w") as f:
    f.write("(* fixtures.sml -- GENERATED by bin/gen_fixtures.py (python zlib). Do not edit.\n")
    f.write("   Each fixture is (compressed bytes as Word8 vector, expected plaintext). *)\n\n")
    f.write("structure Fixtures =\nstruct\n")
    f.write("  fun bytes l = Word8Vector.fromList l\n\n")
    def emit(name, comp, plain):
        f.write("  val %s_comp = bytes %s\n" % (name, sml_list(comp)))
        f.write("  val %s_plain = %s\n\n" % (name, sml_str(plain)))
    emit("stored", stored, plain_small)
    emit("fixed", fixed, plain_text)
    emit("dynamic", dynamic, plain_dyn)
    emit("zlibw", zlibw, plain_text)
    emit("gz", gz, plain_text)
    emit("backref", backref, plain_repeat)
    emit("large", large, plain_large)
    emit("empty", empty_raw, b"")
    def emit_list(name, items):
        # (int * Word8Vector.vector) list
        f.write("  val %s = [\n" % name)
        f.write(",\n".join("    (%d, bytes %s)" % (k, sml_list(v)) for k, v in items))
        f.write(" ]\n\n")
    def emit_bytes(name, v):
        f.write("  val %s = bytes %s\n\n" % (name, sml_list(v)))
    def emit_w32(name, w):
        f.write("  val %s : Word32.word = 0wx%08X\n" % (name, w))
    f.write("  (* --- several blocks; long codes; containers --- *)\n\n")
    emit("mixed", mixed, mixed_plain)
    emit_bytes("longcode_comp", longcode)
    emit_list("zlib_levels", zlib_levels)
    emit_list("gzip_flags", gzip_flags)
    f.write("  (* --- streams whose plaintext the tests rebuild --- *)\n\n")
    emit_bytes("ff_comp", ff)
    emit_bytes("far_comp", far)
    emit_w32("far_plain_crc32", zlib.crc32(far_plain))
    f.write("  val lcg_stored_len = %d\n" % len(lcg_stored))
    emit_w32("lcg_stored_crc32", zlib.crc32(lcg_stored))
    emit_w32("lcg_plain_crc32", zlib.crc32(lcg_plain))
    emit_w32("lcg_plain_adler32", zlib.adler32(lcg_plain))
    f.write("\n  (* --- preset dictionaries --- *)\n\n")
    f.write("  val dict_small = %s\n" % sml_str(dict_small))
    f.write("  val dict_plain = %s\n" % sml_str(dict_plain))
    emit_bytes("dict_raw_comp", dict_raw)
    emit_bytes("dict_zlib_comp", dict_zlib)
    emit_bytes("bigdict_zlib_comp", bigdict_zlib)
    emit_w32("bigdict_plain_crc32", zlib.crc32(bigdict_plain))
    f.write("  val bigdict_plain_len = %d\n" % len(bigdict_plain))
    emit_w32("bigdict_id", zlib.adler32(dict_big))
    emit("nodictref_zlib", nodictref_zlib, nodictref_plain)
    emit_bytes("dictfar_comp", dictfar)
    emit("cinfo8", cinfo8, plain_small)
    f.write("  (* --- malformed raw streams: (name, message, bytes) --- *)\n\n")
    f.write("  val bad_raw = [\n")
    f.write(",\n".join('    ("%s", "%s", bytes %s)' % (n, m, sml_list(v)) for n, m, v in bad_raw))
    f.write(" ]\n\n")
    emit("ok_dist_edge", ok_dist_edge, b"ababa")
    f.write("end\n")
print("wrote", out)
