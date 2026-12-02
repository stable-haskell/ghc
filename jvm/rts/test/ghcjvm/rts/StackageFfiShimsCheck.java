// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.List;
import java.util.Objects;

/**
 * Lane 26 gate: {@code +} / {@code -} / regression triad for {@link
 * StackageFfiShims} (Stackage C-FFI {@code zlib}, {@code cborg}, and
 * {@code sqlite-simple} shims).
 *
 * <ul>
 *   <li>Regression: CRC-32/Adler-32 of {@code "123456789"} pinned to
 *       the C {@code zlib} check values, a pinned zlib stream for a
 *       fixed vector, RFC 8949 Appendix A CBOR goldens (integers plus
 *       the half/single/double float vectors, including canonical
 *       NaN {@code f97e00}), and the {@code cborg}
 *       {@code Tests.Reference.TestVectors} float vectors.</li>
 *   <li>Positive ({@code +}): zlib roundtrips (levels 1/6/9, empty and
 *       1 MiB inputs, chunked streams), CBOR encode/decode roundtrips
 *       (integer edges, binary floats across all three widths with an
 *       exhaustive 65536-pattern half roundtrip, nested
 *       array/map/tag, empty payloads), the SQLite bridge script
 *       (insert/select with every binding type, WHERE filtering,
 *       reset/reuse, {@code SELECT *}), POSIX {@code getenv} parity
 *       against the host lookup, and the Wave-6 POSIX bridge (ordered
 *       monotonic samples, positive wall clock, known clock ids,
 *       positive pid, stat size over a pinned fixture,
 *       code-point-ordered directory listing pinned by an
 *       astral-plane pair).</li>
 *   <li>Negative ({@code -}): corrupt/truncated zlib streams, tiny
 *       decompression caps, truncated CBOR (including truncated
 *       half/single/double payloads), invalid UTF-8, oversized
 *       and non-shortest-form length prefixes, wrong major types
 *       (including integer/float cursor mismatches), still-unsupported
 *       simple values, trailing bytes, SQLite misuse (bad SQL,
 *       unbound/step-past/ closed-statement, arity mismatch),
 *       malformed {@code getenv} names (null, empty, NUL, {@code
 *       '='}, over-cap), malformed stat/readdir paths (null, empty,
 *       NUL, over-cap, missing, not-a-directory), unknown/null clock
 *       ids, and spawn attempts (process-free refusal) all refused
 *       fail-closed with {@link StackageFfiShims.ShimException}.</li>
 * </ul>
 *
 * <p>Differential CLI for {@code
 * tests/foundation/test_stackage_ffi_shims_triad.py} (Python {@code
 * zlib} / independent CBOR oracle / stdlib {@code sqlite3}), {@code
 * tests/foundation/test_stackage_w6_cbor_uint64_triad.py} (high-bit
 * uints), and {@code
 * tests/foundation/test_stackage_w6_posix_parity_triad.py} (POSIX
 * time/clock/stat/directory parity):
 * {@code --compress-hex <hex> <level>}, {@code --decompress-hex
 * <hex>}, {@code --cbor-decode-hex <hex>}, {@code --cbor-encode-uint64
 * <unsigned-decimal>}, {@code --cbor-encode-double <decimal>},
 * {@code --posix-stat-hex <hex>}, {@code --posix-size-hex <hex>},
 * {@code --posix-ls-hex <hex>}, {@code --clock-res <id>}, {@code
 * --pid}, {@code --refuse-spawn [prog]}; each prints one result line
 * or exits nonzero with {@code REFUSED <reason>}. With no arguments
 * the full self-check runs and prints machine-readable goldens
 * ({@code ZLIB_LEVEL<n>_HEX}, {@code CBOR_GOLDEN}, {@code
 * SQLITE_ROWS}) followed by {@code SHIMSCHECK PASS n=<count>}.
 */
public final class StackageFfiShimsCheck {
  private StackageFfiShimsCheck() {}

  private static int passed = 0;

  private static void check(String label, boolean cond, String detail) {
    if (!cond) {
      throw new AssertionError("FAIL " + label + ": " + detail);
    }
    passed++;
  }

  private static void checkBytes(String label, byte[] got, byte[] want) {
    check(label, Arrays.equals(got, want),
        "got " + hexOf(got) + " want " + hexOf(want));
  }

  private static void expectRefused(String label, Runnable r) {
    try {
      r.run();
    } catch (StackageFfiShims.ShimException e) {
      passed++;
      return;
    } catch (RuntimeException e) {
      throw new AssertionError("FAIL " + label + ": wrong refusal: " + e);
    }
    throw new AssertionError("FAIL " + label + ": no refusal");
  }

  static String hexOf(byte[] raw) {
    StringBuilder sb = new StringBuilder(raw.length * 2);
    for (byte b : raw) {
      sb.append(Character.forDigit((b >>> 4) & 0xF, 16));
      sb.append(Character.forDigit(b & 0xF, 16));
    }
    return sb.toString();
  }

  static byte[] parseHex(String hex) {
    if (hex == null || (hex.length() & 1) != 0) {
      throw new IllegalArgumentException("bad hex length");
    }
    byte[] out = new byte[hex.length() / 2];
    for (int i = 0; i < out.length; i++) {
      int hi = Character.digit(hex.charAt(2 * i), 16);
      int lo = Character.digit(hex.charAt(2 * i + 1), 16);
      if (hi < 0 || lo < 0) {
        throw new IllegalArgumentException("bad hex digit");
      }
      out[i] = (byte) ((hi << 4) | lo);
    }
    return out;
  }

  // Pinned zlib stream under test: compress("ghc-ghc... vector", 9).
  private static final byte[] REGRESSION_VECTOR =
      "ghc-jvm lane26 regression vector: zlib/cbor/sqlite shims"
          .getBytes(StandardCharsets.US_ASCII);
  private static final byte[] REGRESSION_STREAM = new byte[] {
      (byte) 0x78, (byte) 0xda, (byte) 0x4b, (byte) 0xcf, (byte) 0x48,
      (byte) 0xd6, (byte) 0xcd, (byte) 0x2a, (byte) 0xcb, (byte) 0x55,
      (byte) 0xc8, (byte) 0x49, (byte) 0xcc, (byte) 0x4b, (byte) 0x35,
      (byte) 0x32, (byte) 0x53, (byte) 0x28, (byte) 0x4a, (byte) 0x4d,
      (byte) 0x2f, (byte) 0x4a, (byte) 0x2d, (byte) 0x2e, (byte) 0xce,
      (byte) 0xcc, (byte) 0xcf, (byte) 0x53, (byte) 0x28, (byte) 0x4b,
      (byte) 0x4d, (byte) 0x2e, (byte) 0xc9, (byte) 0x2f, (byte) 0xb2,
      (byte) 0x52, (byte) 0xa8, (byte) 0xca, (byte) 0xc9, (byte) 0x4c,
      (byte) 0xd2, (byte) 0x4f, (byte) 0x4e, (byte) 0xca, (byte) 0x2f,
      (byte) 0xd2, (byte) 0x2f, (byte) 0x2e, (byte) 0xcc, (byte) 0xc9,
      (byte) 0x2c, (byte) 0x49, (byte) 0x55, (byte) 0x28, (byte) 0xce,
      (byte) 0xc8, (byte) 0xcc, (byte) 0x2d, (byte) 0x06, (byte) 0x00,
      (byte) 0x46, (byte) 0x13, (byte) 0x14, (byte) 0xce,
  };

  private static byte[] corpus() {
    byte[] line = "the quick brown fox jumps over the lazy dog 0123456789\n"
        .getBytes(StandardCharsets.US_ASCII);
    byte[] out = new byte[line.length * 1024];
    for (int i = 0; i < 1024; i++) {
      System.arraycopy(line, 0, out, i * line.length, line.length);
    }
    return out;
  }

  private static void regression() {
    // C zlib check values for "123456789" (zlib.h: crc32/adler32).
    byte[] digits = "123456789".getBytes(StandardCharsets.US_ASCII);
    check("crc32:check-value",
        StackageFfiShims.crc32(digits) == 0xCBF43926L, "crc32");
    check("adler32:check-value",
        StackageFfiShims.adler32(digits) == 0x091E01DEL, "adler32");
    checkBytes("zlib:pinned-stream",
        StackageFfiShims.decompress(REGRESSION_STREAM.clone()), REGRESSION_VECTOR);
    // RFC 8949 Appendix A goldens.
    checkBytes("cbor:0", StackageFfiShims.encodeInt(0), parseHex("00"));
    checkBytes("cbor:23", StackageFfiShims.encodeInt(23), parseHex("17"));
    checkBytes("cbor:24", StackageFfiShims.encodeInt(24), parseHex("1818"));
    checkBytes("cbor:1000", StackageFfiShims.encodeInt(1000), parseHex("1903e8"));
    checkBytes("cbor:1000000",
        StackageFfiShims.encodeInt(1000000), parseHex("1a000f4240"));
    checkBytes("cbor:max32",
        StackageFfiShims.encodeInt(4294967295L), parseHex("1affffffff"));
    // Positive boundary regression pinning the 8-byte width edges:
    // first 8-byte width at 2^32, top of the positive signed-long
    // range, bottom of the negative range, then the full unsigned
    // high-bit-set range (uint 2^63..2^64-1) via encodeUint64 (see
    // Note [Unsigned 64-bit CBOR integers] in StackageFfiShims).
    // Shorter widths would be non-shortest form here, so these goldens
    // guard the width-selection boundary on both sides of 2^63.
    checkBytes("cbor:first64",
        StackageFfiShims.encodeInt(4294967296L),
        parseHex("1b0000000100000000"));
    checkBytes("cbor:int63max",
        StackageFfiShims.encodeInt(9223372036854775807L),
        parseHex("1b7fffffffffffffff"));
    checkBytes("cbor:uint63min",
        StackageFfiShims.encodeUint64(Long.parseUnsignedLong("9223372036854775808")),
        parseHex("1b8000000000000000"));
    checkBytes("cbor:uint64max",
        StackageFfiShims.encodeUint64(-1L),
        parseHex("1bffffffffffffffff"));
    check("cbor:uint64max:decode",
        StackageFfiShims.CborValue.decode(parseHex("1bffffffffffffffff"))
            .uintValue().toString().equals("18446744073709551615"),
        "uint64max magnitude");
    check("cbor:uint63min:decode",
        StackageFfiShims.CborValue.decode(parseHex("1b8000000000000000"))
            .describe().equals("int(9223372036854775808)"),
        "uint63min describe");
    checkBytes("cbor:nint63min",
        StackageFfiShims.encodeInt(-9223372036854775808L),
        parseHex("3b7fffffffffffffff"));
    checkBytes("cbor:-1", StackageFfiShims.encodeInt(-1), parseHex("20"));
    checkBytes("cbor:-24", StackageFfiShims.encodeInt(-24), parseHex("37"));
    checkBytes("cbor:-25", StackageFfiShims.encodeInt(-25), parseHex("3818"));
    checkBytes("cbor:-257", StackageFfiShims.encodeInt(-257), parseHex("390100"));
    checkBytes("cbor:h-ietf", StackageFfiShims.encodeBytes(
        new byte[] {'I', 'E', 'T', 'F'}), parseHex("4449455446"));
    checkBytes("cbor:t-ietf",
        StackageFfiShims.encodeText("IETF"), parseHex("6449455446"));
    checkBytes("cbor:empty-array",
        StackageFfiShims.encodeArrayHeader(0), parseHex("80"));
    checkBytes("cbor:123", StackageFfiShims.concat(
        StackageFfiShims.encodeArrayHeader(3),
        StackageFfiShims.encodeInt(1),
        StackageFfiShims.encodeInt(2),
        StackageFfiShims.encodeInt(3)), parseHex("83010203"));
    checkBytes("cbor:empty-map",
        StackageFfiShims.encodeMapHeader(0), parseHex("a0"));
    checkBytes("cbor:1-2-3-4", StackageFfiShims.concat(
        StackageFfiShims.encodeMapHeader(2),
        StackageFfiShims.encodeInt(1), StackageFfiShims.encodeInt(2),
        StackageFfiShims.encodeInt(3), StackageFfiShims.encodeInt(4)),
        parseHex("a201020304"));
    checkBytes("cbor:tag0-time", StackageFfiShims.concat(
        StackageFfiShims.encodeTag(0),
        StackageFfiShims.encodeText("2013-03-21T20:04:00Z")),
        parseHex("c074323031332d30332d32315432303a30343a30305a"));
    // Wave-5 regression: RFC 8949 Appendix A float vectors plus the
    // cborg Tests.Reference.TestVectors float vectors. Before the
    // binary-float bridge every one of these decoded to REFUSED
    // (unsupported simple value 0xf9/0xfa/0xfb); the canonical encoder
    // emits the shortest width and the decoder accepts all three.
    checkBytes("cbor:float-0", StackageFfiShims.encodeDouble(0.0),
        parseHex("f90000"));
    checkBytes("cbor:float-n0", StackageFfiShims.encodeDouble(-0.0),
        parseHex("f98000"));
    checkBytes("cbor:float-1", StackageFfiShims.encodeDouble(1.0),
        parseHex("f93c00"));
    checkBytes("cbor:float-1.5", StackageFfiShims.encodeDouble(1.5),
        parseHex("f93e00"));
    checkBytes("cbor:float-65504", StackageFfiShims.encodeDouble(65504.0),
        parseHex("f97bff"));
    checkBytes("cbor:float-100000",
        StackageFfiShims.encodeDouble(100000.0), parseHex("fa47c35000"));
    checkBytes("cbor:float-3.4e38",
        StackageFfiShims.encodeDouble(3.4028234663852886e38),
        parseHex("fa7f7fffff"));
    checkBytes("cbor:float-1e300", StackageFfiShims.encodeDouble(1.0e300),
        parseHex("fb7e37e43c8800759c"));
    checkBytes("cbor:float-minsub",
        StackageFfiShims.encodeDouble(5.960464477539063e-8),
        parseHex("f90001"));
    checkBytes("cbor:float-6103515625e-14",
        StackageFfiShims.encodeDouble(0.00006103515625),
        parseHex("f90400"));
    checkBytes("cbor:float-n4", StackageFfiShims.encodeDouble(-4.0),
        parseHex("f9c400"));
    checkBytes("cbor:float-n4.1", StackageFfiShims.encodeDouble(-4.1),
        parseHex("fbc010666666666666"));
    checkBytes("cbor:float-1.1", StackageFfiShims.encodeDouble(1.1),
        parseHex("fb3ff199999999999a"));
    checkBytes("cbor:float-tagged", StackageFfiShims.concat(
        StackageFfiShims.encodeTag(1),
        StackageFfiShims.encodeDouble(1363896240.5)),
        parseHex("c1fb41d452d9ec200000"));
    checkBytes("cbor:float-inf",
        StackageFfiShims.encodeDouble(Double.POSITIVE_INFINITY),
        parseHex("f97c00"));
    checkBytes("cbor:float-ninf",
        StackageFfiShims.encodeDouble(Double.NEGATIVE_INFINITY),
        parseHex("f9fc00"));
    checkBytes("cbor:float-nan-canonical",
        StackageFfiShims.encodeDouble(Double.NaN), parseHex("f97e00"));
    check("cbor:float-1.5:decode",
        StackageFfiShims.CborValue.decode(parseHex("f93e00"))
            .describe().equals("float(1.5)"), "float(1.5)");
    check("cbor:float-n0:decode",
        StackageFfiShims.CborValue.decode(parseHex("f98000"))
            .describe().equals("float(-0.0)"), "float(-0.0)");
    check("cbor:float-nan:decode",
        StackageFfiShims.CborValue.decode(parseHex("f97e00"))
            .describe().equals("float(NaN)"), "float(NaN)");
  }

  private static void positiveFloats() {
    // Canonical widths (See Note [CBOR binary floats] in
    // StackageFfiShims): half when the half roundtrip is bit-identical
    // (this keeps 0.0, -0.0, and both infinities in two bytes), single
    // when the float roundtrip is bit-identical, else double.
    double[] halves = {0.0, -0.0, 1.0, 1.5, -4.0, 65504.0,
        5.960464477539063e-8, Double.POSITIVE_INFINITY,
        Double.NEGATIVE_INFINITY};
    for (double v : halves) {
      byte[] enc = StackageFfiShims.encodeDouble(v);
      check("cbor:float:half-width:" + v,
          enc.length == 3 && (enc[0] & 0xFF) == 0xF9, hexOf(enc));
      check("cbor:float:half-rt:" + v,
          Double.doubleToLongBits(
              StackageFfiShims.CborValue.decode(enc).doubleValue())
              == Double.doubleToLongBits(v), hexOf(enc));
    }
    double[] singles = {100000.0, 3.4028234663852886e38, 0.1f};
    for (double v : singles) {
      byte[] enc = StackageFfiShims.encodeDouble(v);
      check("cbor:float:single-width:" + v,
          enc.length == 5 && (enc[0] & 0xFF) == 0xFA, hexOf(enc));
      check("cbor:float:single-rt:" + v,
          Double.doubleToLongBits(
              StackageFfiShims.CborValue.decode(enc).doubleValue())
              == Double.doubleToLongBits(v), hexOf(enc));
    }
    double[] doubles = {1.1, -4.1, 1.0e300, 1363896240.5, Math.PI};
    for (double v : doubles) {
      byte[] enc = StackageFfiShims.encodeDouble(v);
      check("cbor:float:double-width:" + v,
          enc.length == 9 && (enc[0] & 0xFF) == 0xFB, hexOf(enc));
      check("cbor:float:double-rt:" + v,
          Double.doubleToLongBits(
              StackageFfiShims.CborValue.decode(enc).doubleValue())
              == Double.doubleToLongBits(v), hexOf(enc));
    }
    // NaN payloads decode to NaN and canonicalize on encode.
    check("cbor:float:nan-payload",
        Double.isNaN(StackageFfiShims.CborValue.decode(
            parseHex("fb7ff8000000000000")).doubleValue()), "payload");
    checkBytes("cbor:float:nan-encode-canonical",
        StackageFfiShims.encodeDouble(Double.longBitsToDouble(
            0x7FF8000000000001L)), parseHex("f97e00"));
    // Exhaustive half roundtrip: every 16-bit pattern decodes and
    // re-encodes byte-identically, except NaN payloads, which decode
    // to NaN and canonicalize to f97e00.
    for (int h = 0; h < 65536; h++) {
      byte[] e = new byte[] {
        (byte) 0xF9, (byte) (h >>> 8), (byte) h
      };
      double v = StackageFfiShims.CborValue.decode(e).doubleValue();
      boolean isNan = (h & 0x7C00) == 0x7C00 && (h & 0x03FF) != 0;
      byte[] rt = StackageFfiShims.encodeDouble(v);
      if (isNan) {
        check("cbor:float:half-nan:" + h,
            Double.isNaN(v) && rt.length == 3
                && (rt[0] & 0xFF) == 0xF9
                && (rt[1] & 0xFF) == 0x7E && rt[2] == 0,
            hexOf(e));
      } else {
        check("cbor:float:half-exact:" + h,
            rt.length == 3 && rt[1] == e[1] && rt[2] == e[2],
            hexOf(e) + "->" + v + "->" + hexOf(rt));
      }
    }
    // Cursor-level reads with headers, plus a tagged float and a
    // float nested in an array.
    StackageFfiShims.CborReader r =
        new StackageFfiShims.CborReader(StackageFfiShims.concat(
            StackageFfiShims.encodeDouble(1.5),
            StackageFfiShims.encodeDouble(100000.0),
            StackageFfiShims.encodeDouble(1.1)));
    check("cbor:cursor:floats",
        r.readDouble() == 1.5 && r.readDouble() == 100000.0
            && r.readDouble() == 1.1 && r.atEnd(), "cursor");
    StackageFfiShims.CborReader rh =
        new StackageFfiShims.CborReader(StackageFfiShims.concat(
            StackageFfiShims.encodeArrayHeader(2),
            StackageFfiShims.encodeDouble(-0.0),
            StackageFfiShims.encodeTag(1)));
    check("cbor:cursor:float-array", rh.readArrayHeader() == 2
        && Double.doubleToLongBits(rh.readDouble())
            == Double.doubleToLongBits(-0.0)
        && rh.readTag() == 1 && rh.atEnd(), "mixed");
    check("cbor:rt:float-array",
        StackageFfiShims.CborValue.decode(StackageFfiShims.concat(
            StackageFfiShims.encodeArrayHeader(2),
            StackageFfiShims.encodeDouble(1.5),
            StackageFfiShims.encodeDouble(
                Double.POSITIVE_INFINITY)))
            .describe().equals("array[float(1.5), float(Infinity)]"),
        "nested");
  }

  private static void positiveZlib() {
    byte[] data = corpus();
    for (int level : new int[] {1, 6, 9}) {
      byte[] c = StackageFfiShims.compress(data, level);
      check("zlib:rt:level" + level,
          Arrays.equals(StackageFfiShims.decompress(c), data), "roundtrip");
      check("zlib:rfc1950:level" + level, c.length > 6
          && (c[0] & 0xFF) == 0x78
          && (((c[0] & 0xFF) << 8 | (c[1] & 0xFF)) % 31 == 0),
          "CMF/FLG framing " + hexOf(Arrays.copyOf(c, 2)));
    }
    check("zlib:rt:empty", StackageFfiShims.decompress(
        StackageFfiShims.compress(new byte[0], 6)).length == 0, "empty");
    // 1 MiB patterned input exercises multi-block deflate.
    byte[] big = new byte[1 << 20];
    for (int i = 0; i < big.length; i++) {
      big[i] = (byte) ((i * 31 + 7) & 0xFF);
    }
    check("zlib:rt:1mib", Arrays.equals(
        StackageFfiShims.decompress(StackageFfiShims.compress(big, 6)), big),
        "1mib");
    // Chunked streaming matches one-shot on identical input.
    byte[] oneShot = StackageFfiShims.compress(data, 6);
    byte[] streamed;
    try (StackageFfiShims.DeflateStream ds =
        new StackageFfiShims.DeflateStream(6)) {
      int off = 0;
      while (off < data.length) {
        int n = Math.min(777, data.length - off);
        ds.addInput(Arrays.copyOfRange(data, off, off + n));
        off += n;
      }
      streamed = ds.finish();
    }
    check("zlib:stream:deflate-eq",
        Arrays.equals(streamed, oneShot), "stream==oneshot");
    byte[] inflated;
    try (StackageFfiShims.InflateStream is =
        new StackageFfiShims.InflateStream()) {
      int off = 0;
      while (off < oneShot.length) {
        int n = Math.min(13, oneShot.length - off);
        is.addInput(Arrays.copyOfRange(oneShot, off, off + n));
        off += n;
      }
      inflated = is.finish(StackageFfiShims.MAX_ZLIB_OUTPUT_BYTES);
    }
    check("zlib:stream:inflate-eq", Arrays.equals(inflated, data), "inflate");
  }

  private static void positiveCbor() {
    long[] ints = {0, 1, 23, 24, 255, 256, 65535, 65536,
        4294967295L, 4294967296L, Long.MAX_VALUE, -1, -24, -25, -256,
        -257, -65536, Long.MIN_VALUE};
    for (long v : ints) {
      byte[] enc = StackageFfiShims.encodeInt(v);
      check("cbor:rt:int:" + v,
          StackageFfiShims.CborValue.decode(enc).num == v, hexOf(enc));
    }
    // Full unsigned 64-bit roundtrips, crossing the 2^63 bit-pattern
    // boundary (See Note [Unsigned 64-bit CBOR integers]).
    long[] upatterns = {0L, 24L, 256L, 65536L, 4294967295L, 4294967296L,
        Long.MAX_VALUE, Long.MIN_VALUE, -2L, -1L};
    for (long bits : upatterns) {
      byte[] enc = StackageFfiShims.encodeUint64(bits);
      StackageFfiShims.CborValue got =
          StackageFfiShims.CborValue.decode(enc);
      check("cbor:rt:uint:" + Long.toUnsignedString(bits),
          got.kind == StackageFfiShims.CborValue.Kind.UINT
              && got.num == bits
              && got.uintValue().toString()
                  .equals(Long.toUnsignedString(bits))
              && got.describe().equals(
                  "int(" + Long.toUnsignedString(bits) + ")"),
          hexOf(enc));
    }
    check("cbor:rt:uint64max-hex",
        hexOf(StackageFfiShims.encodeUint64(-1L))
            .equals("1bffffffffffffffff"), "uint64max");
    check("cbor:rt:uint63min-hex",
        hexOf(StackageFfiShims.encodeUint64(Long.MIN_VALUE))
            .equals("1b8000000000000000"), "uint63min");
    byte[] payload = new byte[256];
    for (int i = 0; i < payload.length; i++) {
      payload[i] = (byte) i;
    }
    check("cbor:rt:bytes", Arrays.equals(
        StackageFfiShims.CborValue.decode(
            StackageFfiShims.encodeBytes(payload)).bytes, payload), "bytes");
    check("cbor:rt:empty-bytes", StackageFfiShims.CborValue.decode(
        StackageFfiShims.encodeBytes(new byte[0])).bytes.length == 0, "h''");
    String uni = "héllo wörld ✓";
    check("cbor:rt:text", StackageFfiShims.CborValue.decode(
        StackageFfiShims.encodeText(uni)).text.equals(uni), "text");
    check("cbor:rt:empty-text", StackageFfiShims.CborValue.decode(
        StackageFfiShims.encodeText("")).text.isEmpty(), "t''");
    byte[] nested = StackageFfiShims.concat(
        StackageFfiShims.encodeArrayHeader(2),
        StackageFfiShims.encodeInt(1),
        StackageFfiShims.concat(
            StackageFfiShims.encodeMapHeader(1),
            StackageFfiShims.encodeText("k"),
            StackageFfiShims.encodeBytes(new byte[] {1, 2})));
    StackageFfiShims.CborValue tree =
        StackageFfiShims.CborValue.decode(nested);
    check("cbor:rt:nested",
        tree.describe().equals("array[int(1), map{text(k): bytes(0102)}]"),
        tree.describe());
    byte[] tagged = StackageFfiShims.concat(
        StackageFfiShims.encodeTag(1),
        StackageFfiShims.encodeInt(42));
    check("cbor:rt:tag", StackageFfiShims.CborValue.decode(tagged)
        .describe().equals("tag(1):int(42)"), "tag");
    check("cbor:rt:null",
        StackageFfiShims.CborValue.decode(
            StackageFfiShims.encodeNull()).describe().equals("null"), "null");
    check("cbor:rt:bool",
        StackageFfiShims.CborValue.decode(
            StackageFfiShims.encodeBool(true)).describe().equals("bool(true)")
        && StackageFfiShims.CborValue.decode(
            StackageFfiShims.encodeBool(false)).describe().equals("bool(false)"),
        "bool");
    // Cursor-level reads with headers.
    StackageFfiShims.CborReader r =
        new StackageFfiShims.CborReader(StackageFfiShims.concat(
            StackageFfiShims.encodeArrayHeader(2),
            StackageFfiShims.encodeInt(7),
            StackageFfiShims.encodeInt(8)));
    check("cbor:cursor:array", r.readArrayHeader() == 2
        && r.readInt() == 7 && r.readInt() == 8 && r.atEnd(), "cursor");
  }

  private static void fillBridge(StackageFfiShims.MemDb db) {
    db.createTable("kv", "id", "name", "blob", "note");
    try (StackageFfiShims.Stmt ins =
        db.prepare("INSERT INTO kv VALUES (?, ?, ?, ?)")) {
      Object[][] rows = {
          {1L, "ada", new byte[] {1, 2, 3}, null},
          {2L, "bob", new byte[0], "even"},
          {3L, "ada", null, "odd"},
      };
      for (Object[] row : rows) {
        ins.bindLong(1, (Long) row[0]);
        ins.bindText(2, (String) row[1]);
        if (row[2] == null) {
          ins.bindNull(3);
        } else {
          ins.bindBlob(3, (byte[]) row[2]);
        }
        if (row[3] == null) {
          ins.bindNull(4);
        } else {
          ins.bindText(4, (String) row[3]);
        }
        check("sqlite:insert:row", !ins.step(), "insert");
        ins.reset();
        ins.clearBindings();
      }
    }
  }

  static String bridgeRows() {
    StringBuilder sb = new StringBuilder();
    try (StackageFfiShims.MemDb db = new StackageFfiShims.MemDb()) {
      fillBridge(db);
      try (StackageFfiShims.Stmt q =
          db.prepare("SELECT id, name, blob, note FROM kv WHERE name = ?")) {
        check("sqlite:columns", q.columnCount() == 4, "projection");
        q.bindText(1, "ada");
        while (q.step()) {
          long id = q.columnLong(0);
          String name = q.columnText(1);
          String blob = q.columnIsNull(2) ? "NULL" : hexOf(q.columnBlob(2));
          String note = q.columnIsNull(3) ? "NULL" : q.columnText(3);
          sb.append(id).append('|').append(name).append('|')
              .append(blob).append('|').append(note).append('\n');
        }
        // Reset + rebind proves statement reuse.
        q.reset();
        q.clearBindings();
        q.bindText(1, "bob");
        check("sqlite:reuse", q.step() && q.columnLong(0) == 2L
            && !q.step(), "reuse");
      }
      try (StackageFfiShims.Stmt all = db.prepare("SELECT * FROM kv")) {
        int n = 0;
        while (all.step()) {
          n++;
        }
        check("sqlite:select-star", n == 3, "star");
      }
    }
    return sb.toString();
  }

  private static void positiveSqlite() {
    String rows = bridgeRows();
    check("sqlite:rows", rows.equals("1|ada|010203|NULL\n3|ada|NULL|odd\n"),
        rows.replace("\n", ";"));
    // Probe is informational only; the bridge works either way.
    boolean probe = StackageFfiShims.sqliteNativeAvailable();
    check("sqlite:probe-bool", probe == true || probe == false, "probe");
  }

  private static void negativeZlib() {
    byte[] good = StackageFfiShims.compress(corpus(), 6);
    byte[] corrupt = good.clone();
    corrupt[good.length / 2] ^= 0x08;
    final byte[] corruptFinal = corrupt;
    expectRefused("zlib:corrupt", () -> StackageFfiShims.decompress(corruptFinal));
    final byte[] truncated = Arrays.copyOf(good, good.length - 3);
    expectRefused("zlib:truncated",
        () -> StackageFfiShims.decompress(truncated));
    expectRefused("zlib:garbage",
        () -> StackageFfiShims.decompress(
            new byte[] {0x11, 0x22, 0x33, 0x44}));
    expectRefused("zlib:empty",
        () -> StackageFfiShims.decompress(new byte[0]));
    expectRefused("zlib:null", () -> StackageFfiShims.decompress(null));
    expectRefused("zlib:level",
        () -> StackageFfiShims.compress(new byte[] {1}, 10));
    // Decompression bomb: 1 MiB of zeros compresses tiny; a 64-byte
    // cap must refuse rather than expand.
    byte[] zeros = new byte[1 << 20];
    final byte[] bomb = StackageFfiShims.compress(zeros, 9);
    check("zlib:bomb:compresses",
        bomb.length < 2048, "bomb size " + bomb.length);
    expectRefused("zlib:bomb:cap",
        () -> StackageFfiShims.decompress(bomb, 64));
    expectRefused("zlib:trailing",
        () -> StackageFfiShims.decompress(
            StackageFfiShims.concat(good, new byte[] {0x00})));
    expectRefused("zlib:stream:truncated", () -> {
      try (StackageFfiShims.InflateStream is =
          new StackageFfiShims.InflateStream()) {
        is.addInput(Arrays.copyOf(good, good.length - 5));
        is.finish(StackageFfiShims.MAX_ZLIB_OUTPUT_BYTES);
      }
    });
    expectRefused("zlib:stream:double-finish", () -> {
      try (StackageFfiShims.DeflateStream ds =
          new StackageFfiShims.DeflateStream(6)) {
        ds.addInput(new byte[] {1});
        ds.finish();
        ds.finish();
      }
    });
  }

  private static void negativeCbor() {
    expectRefused("cbor:truncated-head",
        () -> StackageFfiShims.CborValue.decode(new byte[] {(byte) 0x19}));
    byte[] txt = StackageFfiShims.encodeText("hello");
    final byte[] cutText = Arrays.copyOf(txt, txt.length - 1);
    expectRefused("cbor:truncated-text",
        () -> StackageFfiShims.CborValue.decode(cutText));
    expectRefused("cbor:invalid-utf8", () -> StackageFfiShims.CborValue.decode(
        new byte[] {(byte) 0x62, (byte) 0xFF, (byte) 0xFE}));
    expectRefused("cbor:oversized-bytes", () -> StackageFfiShims.CborValue.decode(
        new byte[] {(byte) 0x5B, (byte) 0xFF, (byte) 0xFF,
            (byte) 0xFF, (byte) 0xFF}));
    expectRefused("cbor:non-shortest",
        () -> StackageFfiShims.CborValue.decode(
            new byte[] {(byte) 0x18, (byte) 0x00}));
    expectRefused("cbor:indefinite",
        () -> StackageFfiShims.CborValue.decode(
            new byte[] {(byte) 0x5F}));
    expectRefused("cbor:wrong-major", () -> {
      StackageFfiShims.CborReader r = new StackageFfiShims.CborReader(
          StackageFfiShims.encodeInt(5));
      r.readText();
    });
    expectRefused("cbor:trailing", () -> StackageFfiShims.CborValue.decode(
        StackageFfiShims.concat(
            StackageFfiShims.encodeInt(1), StackageFfiShims.encodeInt(2))));
    expectRefused("cbor:unsupported-simple", () -> StackageFfiShims.CborValue
        .decode(new byte[] {(byte) 0xF8, (byte) 0x00}));
    expectRefused("cbor:undefined", () -> StackageFfiShims.CborValue
        .decode(new byte[] {(byte) 0xF7}));
    expectRefused("cbor:break", () -> StackageFfiShims.CborValue
        .decode(new byte[] {(byte) 0xFF}));
    expectRefused("cbor:null-doc",
        () -> StackageFfiShims.CborValue.decode(null));
    // Unsigned-64 fail-closed edges: a negative-integer argument >=
    // 2^63 exceeds the signed-long range, a high-bit-set length
    // exceeds every cap, and sub-2^32 magnitudes in an 8-byte head
    // violate shortest form.
    expectRefused("cbor:nint-out-of-range", () -> StackageFfiShims.CborValue
        .decode(parseHex("3bffffffffffffffff")));
    expectRefused("cbor:bytes-huge-length", () -> StackageFfiShims.CborValue
        .decode(parseHex("5bffffffffffffffff")));
    expectRefused("cbor:uint-non-shortest-8b", () -> StackageFfiShims.CborValue
        .decode(parseHex("1b00000000ffffffff")));
    expectRefused("cbor:uint-zero-wide", () -> StackageFfiShims.CborValue
        .decode(parseHex("1b0000000000000000")));
    expectRefused("cbor:uint-truncated-8b", () -> StackageFfiShims.CborValue
        .decode(parseHex("1bffffffff")));
    expectRefused("cbor:float-truncated-half",
        () -> StackageFfiShims.CborValue.decode(parseHex("f93e")));
    expectRefused("cbor:float-truncated-single",
        () -> StackageFfiShims.CborValue.decode(parseHex("fa47c350")));
    expectRefused("cbor:float-truncated-double",
        () -> StackageFfiShims.CborValue
            .decode(parseHex("fb3ff19999999999")));
    expectRefused("cbor:float-wrong-major-int", () -> {
      StackageFfiShims.CborReader reader = new StackageFfiShims.CborReader(
          StackageFfiShims.encodeInt(5));
      reader.readDouble();
    });
    expectRefused("cbor:int-wrong-major-float", () -> {
      StackageFfiShims.CborReader reader = new StackageFfiShims.CborReader(
          StackageFfiShims.encodeDouble(1.5));
      reader.readInt();
    });
    expectRefused("cbor:float-not-float", () -> StackageFfiShims.CborValue
        .decode(parseHex("f93e00")).uintValue());
    expectRefused("cbor:uint-not-float", () -> StackageFfiShims.CborValue
        .decode(parseHex("00")).doubleValue());
    expectRefused("cbor:float-trailing", () -> StackageFfiShims.CborValue.decode(
        StackageFfiShims.concat(
            StackageFfiShims.encodeDouble(1.5),
            StackageFfiShims.encodeInt(1))));
  }

  private static void negativeSqlite() {
    try (StackageFfiShims.MemDb db = new StackageFfiShims.MemDb()) {
      fillBridge(db);
      expectRefused("sqlite:bad-sql",
          () -> db.prepare("DROP TABLE kv"));
      expectRefused("sqlite:bad-where",
          () -> db.prepare("SELECT id FROM kv WHERE id > ?"));
      expectRefused("sqlite:unknown-table",
          () -> db.prepare("SELECT id FROM missing"));
      expectRefused("sqlite:unknown-col",
          () -> db.prepare("SELECT nope FROM kv"));
      expectRefused("sqlite:arity", () -> {
        try (StackageFfiShims.Stmt s =
            db.prepare("INSERT INTO kv VALUES (?, ?)")) {
          s.bindLong(1, 9L);
          s.bindLong(2, 9L);
          s.step();
        }
      });
      expectRefused("sqlite:unbound", () -> {
        try (StackageFfiShims.Stmt s =
            db.prepare("INSERT INTO kv VALUES (?, ?, ?, ?)")) {
          s.bindLong(1, 9L);
          s.step();
        }
      });
      expectRefused("sqlite:param-oob", () -> {
        try (StackageFfiShims.Stmt s =
            db.prepare("INSERT INTO kv VALUES (?, ?, ?, ?)")) {
          s.bindLong(5, 1L);
        }
      });
      // Repeat step after completion is sticky-DONE (no re-execution).
      try (StackageFfiShims.Stmt s =
          db.prepare("INSERT INTO kv VALUES (?, ?, ?, ?)")) {
        s.bindLong(1, 9L);
        s.bindText(2, "zed");
        s.bindNull(3);
        s.bindNull(4);
        check("sqlite:sticky-done", !s.step() && !s.step(), "sticky");
      }
      try (StackageFfiShims.Stmt s = db.prepare("SELECT * FROM kv")) {
        int n = 0;
        while (s.step()) {
          n++;
        }
        check("sqlite:no-reexec", n == 4 && !s.step(), "rows=" + n);
      }
      expectRefused("sqlite:closed-stmt", () -> {
        StackageFfiShims.Stmt s = db.prepare("SELECT * FROM kv");
        s.close();
        s.step();
      });
      expectRefused("sqlite:wrong-type", () -> {
        try (StackageFfiShims.Stmt s = db.prepare("SELECT id FROM kv")) {
          if (s.step()) {
            s.columnText(0);
          }
        }
      });
      // Over-bound TEXT binding refused without allocating it twice:
      // the refusal happens before any copy.
      final byte[] bigBlob = new byte[StackageFfiShims.MAX_SQLITE_BLOB + 1];
      expectRefused("sqlite:blob-cap", () -> {
        try (StackageFfiShims.Stmt s =
            db.prepare("INSERT INTO kv VALUES (?, ?, ?, ?)")) {
          s.bindBlob(3, bigBlob);
        }
      });
      // WHERE NULL never matches (SQLite comparison semantics).
      try (StackageFfiShims.Stmt s =
          db.prepare("SELECT id FROM kv WHERE note = ?")) {
        s.bindNull(1);
        check("sqlite:null-nomatch", !s.step(), "null where");
      }
    }
    expectRefused("sqlite:closed-db", () -> {
      StackageFfiShims.MemDb db = new StackageFfiShims.MemDb();
      db.close();
      db.prepare("SELECT * FROM kv");
    });
    expectRefused("sqlite:bad-ident", () -> {
      try (StackageFfiShims.MemDb db = new StackageFfiShims.MemDb()) {
        db.createTable("bad name", "a");
      }
    });
  }

  private static void positivePosixEnv() {
    // Parity oracle is the host lookup itself: whatever the host
    // reports for PATH, the bridge must report byte-identically.
    String path = System.getenv("PATH");
    check("posix:getenv:parity-path",
        Objects.equals(StackageFfiShims.getenv("PATH"), path), "PATH");
    check("posix:getenv:unset-null",
        StackageFfiShims.getenv(
            "STACKAGE_W6_DEFINITELY_UNSET_VAR_XYZ") == null, "unset");
  }

  private static void negativePosixEnv() {
    expectRefused("posix:getenv:null",
        () -> StackageFfiShims.getenv(null));
    expectRefused("posix:getenv:empty",
        () -> StackageFfiShims.getenv(""));
    expectRefused("posix:getenv:nul",
        () -> StackageFfiShims.getenv("A\0B"));
    expectRefused("posix:getenv:equals",
        () -> StackageFfiShims.getenv("A=B"));
    char[] big = new char[StackageFfiShims.MAX_ENV_NAME_BYTES + 1];
    Arrays.fill(big, 'Q');
    final String overlong = new String(big);
    expectRefused("posix:getenv:overlong",
        () -> StackageFfiShims.getenv(overlong));
  }

  private static void positivePosixFiles() {
    // Clocks: monotonic samples are ordered, the wall clock is
    // positive, and both known clock ids resolve deterministically.
    long t0 = StackageFfiShims.monotonicNanos();
    long t1 = StackageFfiShims.monotonicNanos();
    check("posix:clock:mono-order", t1 >= t0, t0 + ">" + t1);
    check("posix:clock:wall-positive",
        StackageFfiShims.wallSeconds() > 0, "wall");
    check("posix:clock:res-mono",
        StackageFfiShims.clockResolutionNanos("monotonic") == 1L, "mono");
    check("posix:clock:res-wall",
        StackageFfiShims.clockResolutionNanos("realtime") == 1L, "wall");
    check("posix:pid:positive",
        StackageFfiShims.currentPid() > 0, "pid");
    // Stat/directory over a pinned scratch fixture (sizes and sorted
    // names are deterministic; no absolute paths escape the check).
    try {
      Path tmp = Files.createTempDirectory("w6posix");
      tmp.toFile().deleteOnExit();
      byte[] payload =
          "w6-stat-fixture-0123456789abcdef".getBytes(
              StandardCharsets.US_ASCII);
      Path file = tmp.resolve("w6stat.txt");
      Files.write(file, payload);
      Files.write(tmp.resolve("b.txt"), new byte[] {2});
      Files.write(tmp.resolve("a.txt"), new byte[] {1});
      // Astral-plane regression pair (see Note [Code-point directory
      // order] in StackageFfiShims): U+E000 (BMP, one UTF-16 unit)
      // sorts before U+10000 (surrogate pair) by code point, but
      // UTF-16 code-unit order puts the astral name first. ASCII
      // escapes keep the fixture encoding-independent.
      String bmpName = "n-\uE000.txt";
      String astralName = "n-\uD800\uDC00.txt";
      Files.write(tmp.resolve(bmpName), new byte[] {3});
      Files.write(tmp.resolve(astralName), new byte[] {4});
      String fp = file.toString();
      String dp = tmp.toString();
      check("posix:stat:exists",
          StackageFfiShims.pathExists(fp), "exists");
      check("posix:stat:size",
          StackageFfiShims.fileSize(fp) == payload.length,
          "size=" + StackageFfiShims.fileSize(fp));
      check("posix:stat:file-not-dir",
          !StackageFfiShims.isDirectory(fp), "file");
      check("posix:stat:dir",
          StackageFfiShims.isDirectory(dp), "dir");
      check("posix:stat:missing-false", !StackageFfiShims.pathExists(
          tmp.resolve("w6-no-such-file").toString()), "missing");
      List<String> names = StackageFfiShims.listDirectory(dp);
      // Exact code-point order (See Note [Code-point directory order]
      // in StackageFfiShims): U+E000 before U+10000. Under the old
      // UTF-16-unit sort the astral name came first and this failed.
      List<String> want = List.of("a.txt", "b.txt",
          "n-\uE000.txt", "n-\uD800\uDC00.txt",
          "w6stat.txt");
      check("posix:ls:sorted-pinned", names.equals(want),
          names.toString());
    } catch (IOException e) {
      throw new AssertionError("FAIL posix:fixture: " + e);
    }
  }

  private static void negativePosixFiles() {
    expectRefused("posix:stat:null-path",
        () -> StackageFfiShims.pathExists(null));
    expectRefused("posix:stat:empty-path",
        () -> StackageFfiShims.fileSize(""));
    expectRefused("posix:stat:nul-path",
        () -> StackageFfiShims.isDirectory("a\0b"));
    char[] big = new char[StackageFfiShims.MAX_PATH_BYTES + 1];
    Arrays.fill(big, 'x');
    final String overlong = new String(big);
    expectRefused("posix:stat:overlong",
        () -> StackageFfiShims.pathExists(overlong));
    expectRefused("posix:stat:missing-size", () -> StackageFfiShims
        .fileSize("/definitely/missing/w6-no-such-file-xyz"));
    expectRefused("posix:stat:dir-size", () -> StackageFfiShims
        .fileSize(System.getProperty("java.io.tmpdir")));
    expectRefused("posix:ls:missing", () -> StackageFfiShims
        .listDirectory("/definitely/missing/w6-no-such-dir-xyz"));
    try {
      Path tmpFile = Files.createTempFile("w6posixfile", ".txt");
      tmpFile.toFile().deleteOnExit();
      final String fp = tmpFile.toString();
      expectRefused("posix:ls:on-file",
          () -> StackageFfiShims.listDirectory(fp));
    } catch (IOException e) {
      throw new AssertionError("FAIL posix:fixture: " + e);
    }
    expectRefused("posix:clock:unknown",
        () -> StackageFfiShims.clockResolutionNanos("bogus-clock"));
    expectRefused("posix:clock:null",
        () -> StackageFfiShims.clockResolutionNanos(null));
    expectRefused("posix:spawn:refused",
        () -> StackageFfiShims.refuseSpawn("/bin/sh"));
    expectRefused("posix:spawn:null",
        () -> StackageFfiShims.refuseSpawn(null));
  }

  private static void runAll() {
    regression();
    positiveZlib();
    positiveCbor();
    positiveFloats();
    positiveSqlite();
    positivePosixEnv();
    positivePosixFiles();
    negativeZlib();
    negativeCbor();
    negativeSqlite();
    negativePosixEnv();
    negativePosixFiles();
  }

  /** Emits stable goldens consumed by the Python differential triad. */
  private static void emitGoldens() {
    byte[] data = corpus();
    for (int level : new int[] {1, 6, 9}) {
      System.out.println("ZLIB_LEVEL" + level + "_HEX "
          + hexOf(StackageFfiShims.compress(data, level)));
    }
    System.out.println("ZLIB_VECTOR_HEX " + hexOf(REGRESSION_STREAM));
    long[] ints = {0, 23, 24, 1000, -1, -25, -257, 4294967295L};
    for (long v : ints) {
      System.out.println("CBOR_GOLDEN int(" + v + ")="
          + hexOf(StackageFfiShims.encodeInt(v)));
    }
    System.out.println("CBOR_GOLDEN uint(9223372036854775808)="
        + hexOf(StackageFfiShims.encodeUint64(
            Long.parseUnsignedLong("9223372036854775808"))));
    System.out.println("CBOR_GOLDEN uint(18446744073709551615)="
        + hexOf(StackageFfiShims.encodeUint64(-1L)));
    System.out.println("CBOR_GOLDEN text(IETF)="
        + hexOf(StackageFfiShims.encodeText("IETF")));
    double[] goldenFloats = {0.0, 1.5, 100000.0, 1.1,
        Double.POSITIVE_INFINITY, Double.NEGATIVE_INFINITY};
    for (double v : goldenFloats) {
      System.out.println("CBOR_GOLDEN float(" + v + ")="
          + hexOf(StackageFfiShims.encodeDouble(v)));
    }
    System.out.println("CBOR_GOLDEN float(NaN)="
        + hexOf(StackageFfiShims.encodeDouble(Double.NaN)));
    System.out.println("CBOR_GOLDEN array123="
        + hexOf(StackageFfiShims.concat(StackageFfiShims.encodeArrayHeader(3),
            StackageFfiShims.encodeInt(1), StackageFfiShims.encodeInt(2),
            StackageFfiShims.encodeInt(3))));
    System.out.print("SQLITE_ROWS_BEGIN\n" + bridgeRows()
        + "SQLITE_ROWS_END\n");
  }

  /**
   * Runs the self-check (no arguments) or one differential probe.
   *
   * @param args CLI arguments
   */
  public static void main(String[] args) {
    try {
      if (args.length == 0) {
        runAll();
        emitGoldens();
        System.out.println("SHIMSCHECK PASS n=" + passed);
        return;
      }
      if (args[0].equals("--compress-hex") && args.length == 3) {
        System.out.println(hexOf(StackageFfiShims.compress(
            parseHex(args[1]), Integer.parseInt(args[2]))));
        return;
      }
      if (args[0].equals("--decompress-hex") && args.length == 2) {
        System.out.println(hexOf(
            StackageFfiShims.decompress(parseHex(args[1]))));
        return;
      }
      if (args[0].equals("--cbor-decode-hex") && args.length == 2) {
        System.out.println(StackageFfiShims.CborValue
            .decode(parseHex(args[1])).describe());
        return;
      }
      if (args[0].equals("--cbor-encode-uint64") && args.length == 2) {
        System.out.println(hexOf(StackageFfiShims.encodeUint64(
            Long.parseUnsignedLong(args[1]))));
        return;
      }
      if (args[0].equals("--cbor-encode-double") && args.length == 2) {
        System.out.println(hexOf(StackageFfiShims.encodeDouble(
            Double.parseDouble(args[1]))));
        return;
      }
      if (args[0].equals("--getenv-hex") && args.length == 2) {
        String value = StackageFfiShims.getenv(
            new String(parseHex(args[1]), StandardCharsets.UTF_8));
        System.out.println(value == null ? "UNSET"
            : hexOf(value.getBytes(StandardCharsets.UTF_8)));
        return;
      }
      if (args[0].equals("--posix-stat-hex") && args.length == 2) {
        String path = new String(parseHex(args[1]), StandardCharsets.UTF_8);
        System.out.println("exists=" + StackageFfiShims.pathExists(path)
            + " dir=" + StackageFfiShims.isDirectory(path));
        return;
      }
      if (args[0].equals("--posix-size-hex") && args.length == 2) {
        String path = new String(parseHex(args[1]), StandardCharsets.UTF_8);
        System.out.println(StackageFfiShims.fileSize(path));
        return;
      }
      if (args[0].equals("--posix-ls-hex") && args.length == 2) {
        String path = new String(parseHex(args[1]), StandardCharsets.UTF_8);
        System.out.println(String.join(",",
            StackageFfiShims.listDirectory(path)));
        return;
      }
      if (args[0].equals("--clock-res") && args.length == 2) {
        System.out.println(StackageFfiShims.clockResolutionNanos(args[1]));
        return;
      }
      if (args[0].equals("--pid") && args.length == 1) {
        System.out.println(StackageFfiShims.currentPid() > 0
            ? "PID_POSITIVE" : "PID_BAD");
        return;
      }
      if (args[0].equals("--refuse-spawn") && args.length <= 2) {
        StackageFfiShims.refuseSpawn(args.length == 2 ? args[1] : null);
        System.out.println("SPAWNED");
        return;
      }
      System.err.println("usage: StackageFfiShimsCheck [--compress-hex HEX LEVEL"
          + " | --decompress-hex HEX | --cbor-decode-hex HEX"
          + " | --cbor-encode-uint64 DEC | --cbor-encode-double DEC"
          + " | --getenv-hex HEX | --posix-stat-hex HEX"
          + " | --posix-size-hex HEX | --posix-ls-hex HEX"
          + " | --clock-res ID | --pid | --refuse-spawn [PROG]]");
      System.exit(2);
    } catch (StackageFfiShims.ShimException e) {
      System.out.println("REFUSED " + e.getMessage());
      System.exit(1);
    }
  }
}
