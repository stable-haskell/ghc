// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.lang.foreign.Arena;
import java.lang.foreign.SymbolLookup;
import java.math.BigInteger;
import java.nio.ByteBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.CharsetDecoder;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.zip.Adler32;
import java.util.zip.CRC32;
import java.util.zip.DataFormatException;
import java.util.zip.Deflater;
import java.util.zip.Inflater;

/**
 * Managed Stackage C-FFI and POSIX shims: zlib, CBOR, SQLite, and the
 * Wave-6 POSIX time/clock/stat/directory/process-free bridge (lane 26).
 *
 * <p>Provides pure-JDK-25 replacements for the C FFI surface used by the
 * {@code zlib}, {@code cborg}, and {@code sqlite-simple} Stackage packages,
 * so guest Haskell code can run without JNI, {@code Unsafe}, or a native
 * toolchain (INV-FFI-001). All compression uses {@link Deflater}/{@link
 * Inflater} with the standard zlib wrapper (RFC 1950 framing around an RFC
 * 1951 deflate stream), which is byte-level compatible with C zlib:
 * streams produced here decompress with C {@code zlib}, and C {@code
 * zlib} streams decompress here.
 *
 * <p>CBOR follows RFC 8949 with deterministic (shortest-form) encoding;
 * the decoder rejects indefinite lengths, non-shortest length prefixes,
 * over-bound allocations, and invalid UTF-8 fail-closed. Binary
 * floating-point (half/single/double, major type 7) is supported: the
 * encoder emits the canonical shortest width (see Note [CBOR binary
 * floats]) and the decoder accepts all three widths, matching
 * {@code cborg}; unsupported simple values stay refused.
 *
 * <p>SQLite is a bounded in-memory prepared-statement bridge over a
 * documented SQL subset ({@code CREATE TABLE}, {@code INSERT INTO ...
 * VALUES (?, ...)}, {@code SELECT ... FROM ... [WHERE c = ?]}); {@link
 * #sqliteNativeAvailable()} probes for a system {@code libsqlite3} via
 * FFM for diagnostics, and the managed bridge is the fail-closed
 * fallback used when the native library is absent.
 *
 * <p>POSIX environment access ({@code getenv}) is a bounded bridge over
 * {@link System#getenv(String)} for the {@code unix}-profile Wave-6
 * differential legs ({@code System.Posix.Env} / {@code
 * System.Environment}): names are validated fail-closed (null, empty,
 * embedded NUL or {@code '='}, over-cap) and an unset variable reads
 * back as {@code null}, mirroring C {@code getenv}.
 *
 * <p>Every entry point fails closed with {@link ShimException} (an
 * unchecked exception) on corrupt, truncated, oversized, or misused
 * input; no path throws raw JNI errors, crashes, or allocates
 * unboundedly.
 */
public final class StackageFfiShims {
  private StackageFfiShims() {}

  /** Refusal for every corrupt/truncated/oversized/misused shim input. */
  public static final class ShimException extends RuntimeException {
    private static final long serialVersionUID = 1L;

    /** Creates a refusal with the given reason. */
    public ShimException(String reason) {
      super(reason);
    }
  }

  /** Hard cap on a single zlib input (fail closed above it). */
  public static final int MAX_ZLIB_INPUT_BYTES = 64 << 20;
  /** Hard cap on a single zlib output (stops decompression bombs). */
  public static final int MAX_ZLIB_OUTPUT_BYTES = 256 << 20;
  /** Hard cap on any single CBOR item payload. */
  public static final int MAX_CBOR_ITEM_BYTES = 16 << 20;
  /** Hard cap on CBOR nesting depth when decoding a value tree. */
  public static final int MAX_CBOR_NESTING = 64;
  /** Mask recovering the unsigned {@code 0..2^64-1} magnitude of a bit pattern. */
  private static final BigInteger MASK_UINT64 =
      BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE);

  // ------------------------------------------------------------------
  // zlib (RFC 1950/1951) via java.util.zip (which is itself zlib).
  // ------------------------------------------------------------------

  private static void requireInput(byte[] src, String what) {
    if (src == null) {
      throw new ShimException(what + ": null input");
    }
    if (src.length > MAX_ZLIB_INPUT_BYTES) {
      throw new ShimException(what + ": input " + src.length + " bytes exceeds cap");
    }
  }

  /**
   * Compresses {@code src} with the standard zlib wrapper at the given
   * level (0-9, mirroring C {@code compress2}). Byte-compatible with C
   * {@code zlib} at the same level and strategy.
   */
  public static byte[] compress(byte[] src, int level) {
    requireInput(src, "compress");
    if (level < 0 || level > 9) {
      throw new ShimException("compress: level " + level + " out of range 0..9");
    }
    Deflater def = new Deflater(level, false);
    try {
      def.setInput(src);
      def.finish();
      ByteArrayOutputStream out = new ByteArrayOutputStream(Math.min(src.length + 32, 1 << 20));
      byte[] buf = ioBuffer();
      while (!def.finished()) {
        int n = def.deflate(buf);
        if (n <= 0) {
          break;
        }
        out.write(buf, 0, n);
        if (out.size() > MAX_ZLIB_OUTPUT_BYTES) {
          throw new ShimException("compress: output exceeds cap");
        }
      }
      return out.toByteArray();
    } finally {
      def.end();
    }
  }

  /** Compresses {@code src} at the default level. */
  public static byte[] compress(byte[] src) {
    return compress(src, Deflater.DEFAULT_COMPRESSION == -1 ? 6 : Deflater.DEFAULT_COMPRESSION);
  }

  /**
   * Decompresses one standard zlib stream, refusing truncated, corrupt,
   * trailing-garbage, or over-cap outputs fail-closed.
   */
  public static byte[] decompress(byte[] src, int maxOut) {
    requireInput(src, "decompress");
    if (maxOut < 0 || maxOut > MAX_ZLIB_OUTPUT_BYTES) {
      throw new ShimException("decompress: maxOut out of range");
    }
    Inflater inf = new Inflater(false);
    try {
      inf.setInput(src);
      ByteArrayOutputStream out = new ByteArrayOutputStream(Math.min(src.length * 2, 1 << 20));
      byte[] buf = ioBuffer();
      while (!inf.finished()) {
        int n;
        try {
          n = inf.inflate(buf);
        } catch (DataFormatException e) {
          throw new ShimException("decompress: corrupt stream (" + e.getMessage() + ")");
        }
        if (n > 0) {
          out.write(buf, 0, n);
          if (out.size() > maxOut) {
            throw new ShimException("decompress: output exceeds maxOut " + maxOut);
          }
        } else if (inf.finished()) {
          break;
        } else if (inf.needsDictionary()) {
          throw new ShimException("decompress: preset dictionary not supported");
        } else if (inf.needsInput()) {
          throw new ShimException("decompress: truncated stream");
        } else {
          throw new ShimException("decompress: stalled stream");
        }
      }
      if (inf.getRemaining() != 0) {
        throw new ShimException("decompress: " + inf.getRemaining() + " trailing bytes");
      }
      return out.toByteArray();
    } finally {
      inf.end();
    }
  }

  /** Decompresses one zlib stream with the default output cap. */
  public static byte[] decompress(byte[] src) {
    return decompress(src, MAX_ZLIB_OUTPUT_BYTES);
  }

  /** CRC-32 of {@code src} as an unsigned 32-bit value (C {@code crc32}). */
  public static long crc32(byte[] src) {
    if (src == null) {
      throw new ShimException("crc32: null input");
    }
    CRC32 c = new CRC32();
    c.update(src);
    return c.getValue();
  }

  /** Adler-32 of {@code src} as an unsigned 32-bit value (C {@code adler32}). */
  public static long adler32(byte[] src) {
    if (src == null) {
      throw new ShimException("adler32: null input");
    }
    Adler32 a = new Adler32();
    a.update(src);
    return a.getValue();
  }

  /** Incremental zlib compressor (RFC 1950 wrapper) over chunked input. */
  public static final class DeflateStream implements AutoCloseable {
    private final Deflater def;
    private final ByteArrayOutputStream out = new ByteArrayOutputStream();
    private long totalIn;
    private boolean finished;
    private boolean closed;

    /** Creates a stream at the given level (0-9). */
    public DeflateStream(int level) {
      if (level < 0 || level > 9) {
        throw new ShimException("DeflateStream: level " + level + " out of range 0..9");
      }
      this.def = new Deflater(level, false);
    }

    /** Feeds one chunk; refused after {@link #finish()} or {@link #close()}. */
    public void addInput(byte[] chunk) {
      if (closed) {
        throw new ShimException("DeflateStream: stream is closed");
      }
      if (chunk == null) {
        throw new ShimException("DeflateStream: null chunk");
      }
      if (finished) {
        throw new ShimException("DeflateStream: addInput after finish");
      }
      if (totalIn + chunk.length > MAX_ZLIB_INPUT_BYTES) {
        throw new ShimException("DeflateStream: input exceeds cap");
      }
      totalIn += chunk.length;
      def.setInput(chunk);
      drain(false);
    }

    /** Finishes the stream and returns the compressed bytes. */
    public byte[] finish() {
      if (closed) {
        throw new ShimException("DeflateStream: stream is closed");
      }
      if (finished) {
        throw new ShimException("DeflateStream: double finish");
      }
      finished = true;
      def.finish();
      drain(true);
      return out.toByteArray();
    }

    private void drain(boolean atEnd) {
      byte[] buf = ioBuffer();
      while ((atEnd && !def.finished()) || (!atEnd && !def.needsInput())) {
        int n = def.deflate(buf);
        if (n <= 0) {
          if (def.finished() || (!atEnd && def.needsInput())) {
            break;
          }
          throw new ShimException("DeflateStream: stalled stream");
        }
        out.write(buf, 0, n);
        if (out.size() > MAX_ZLIB_OUTPUT_BYTES) {
          throw new ShimException("DeflateStream: output exceeds cap");
        }
      }
    }

    @Override
    public void close() {
      closed = true;
      def.end();
    }
  }

  /** Incremental zlib decompressor over chunked input. */
  public static final class InflateStream implements AutoCloseable {
    private final Inflater inf = new Inflater(false);
    private final ByteArrayOutputStream out = new ByteArrayOutputStream();
    private boolean finished;
    private boolean closed;

    /** Creates an empty decompression stream. */
    public InflateStream() {}

    /** Feeds one chunk; refused after {@link #finish(int)} or {@link #close()}. */
    public void addInput(byte[] chunk) {
      if (closed) {
        throw new ShimException("InflateStream: stream is closed");
      }
      if (chunk == null) {
        throw new ShimException("InflateStream: null chunk");
      }
      if (finished) {
        throw new ShimException("InflateStream: addInput after finish");
      }
      inf.setInput(chunk);
      pump(Integer.MAX_VALUE, false);
    }

    /**
     * Finishes the stream, refusing truncated/corrupt/over-cap output,
     * and returns the decompressed bytes.
     */
    public byte[] finish(int maxOut) {
      if (closed) {
        throw new ShimException("InflateStream: stream is closed");
      }
      if (maxOut < 0 || maxOut > MAX_ZLIB_OUTPUT_BYTES) {
        throw new ShimException("InflateStream: maxOut out of range");
      }
      if (finished) {
        throw new ShimException("InflateStream: double finish");
      }
      finished = true;
      pump(maxOut, true);
      if (!inf.finished()) {
        throw new ShimException("InflateStream: truncated stream");
      }
      return out.toByteArray();
    }

    private void pump(int maxOut, boolean atEnd) {
      byte[] buf = ioBuffer();
      while (!inf.finished()) {
        int n;
        try {
          n = inf.inflate(buf);
        } catch (DataFormatException e) {
          throw new ShimException("InflateStream: corrupt stream (" + e.getMessage() + ")");
        }
        if (n > 0) {
          out.write(buf, 0, n);
          if (out.size() > maxOut || out.size() > MAX_ZLIB_OUTPUT_BYTES) {
            throw new ShimException("InflateStream: output exceeds cap");
          }
        } else if (inf.finished()) {
          return;
        } else if (inf.needsDictionary()) {
          throw new ShimException("InflateStream: preset dictionary not supported");
        } else if (inf.needsInput()) {
          if (atEnd) {
            throw new ShimException("InflateStream: truncated stream");
          }
          return;
        } else {
          throw new ShimException("InflateStream: stalled stream");
        }
      }
    }

    @Override
    public void close() {
      closed = true;
      inf.end();
    }
  }

  // ------------------------------------------------------------------
  // CBOR (RFC 8949) deterministic primitives.
  // ------------------------------------------------------------------
  //
  // Note [Unsigned 64-bit CBOR integers]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // CBOR major type 0 carries an unsigned 64-bit argument
  // ({@code 0..2^64-1}), but Java {@code long} is signed, so values
  // {@code 2^63..2^64-1} have no positive {@code long} literal. They
  // travel through this API as raw 64-bit patterns (a negative {@code
  // long} holding the two's-complement bits): {@link #encodeUint64}
  // encodes any pattern with unsigned width selection, {@link
  // #readArgument} validates shortest form with unsigned comparison,
  // and {@link CborValue#uintValue} / {@link #toUnsignedBigInteger}
  // recover the {@code 0..2^64-1} magnitude. High-bit-set length
  // arguments exceed every cap ({@code requireLength}) and negative
  // integers with arguments {@code >= 2^63} exceed the signed-long
  // range; both fail closed rather than overflowing or truncating.

  private static final int MAJOR_UINT = 0;
  private static final int MAJOR_NINT = 1;
  private static final int MAJOR_BYTES = 2;
  private static final int MAJOR_TEXT = 3;
  private static final int MAJOR_ARRAY = 4;
  private static final int MAJOR_MAP = 5;
  private static final int MAJOR_TAG = 6;
  private static final int MAJOR_SIMPLE = 7;

  /**
   * B3: one thread-shared 8 KiB scratch lane for the chunked
   * deflate/inflate pumps (see {@link #ioBuffer}). The lane never
   * escapes: it rides only synchronous {@code deflate}/{@code inflate}
   * calls and synchronous buffer writes within one pump, with no
   * re-entrant use. Zero per-call allocation on every compression and
   * decompression path, 100% general-purpose.
   * See Note [B3 RTS Stack-Ops Inline Budget] in StackOverflowReportOps.
   */
  private static final ThreadLocal<byte[]> IO_BUFFER =
      ThreadLocal.withInitial(() -> new byte[8192]);

  /** B3: the shared pump scratch lane (see {@link #IO_BUFFER}). */
  private static byte[] ioBuffer() {
    return IO_BUFFER.get();
  }

  private static byte[] encodeHead(int major, long value) {
    if (value < 0) {
      throw new ShimException("cbor: negative head argument");
    }
    // B3: exact-size direct allocation — no ByteArrayOutputStream
    // temporary and no virtual write calls on this per-item hot path
    // (byte-identical output on every width).
    // See Note [B3 RTS Stack-Ops Inline Budget] in StackOverflowReportOps.
    int mt = major << 5;
    if (value < 24) {
      return new byte[] {(byte) (mt | (int) value)};
    }
    if (value < 256) {
      return new byte[] {(byte) (mt | 24), (byte) value};
    }
    if (value < 65536) {
      return new byte[] {
        (byte) (mt | 25), (byte) (value >>> 8), (byte) value
      };
    }
    if (value < 4294967296L) {
      return new byte[] {
        (byte) (mt | 26),
        (byte) (value >>> 24), (byte) (value >>> 16),
        (byte) (value >>> 8), (byte) value
      };
    }
    byte[] out = new byte[9];
    out[0] = (byte) (mt | 27);
    for (int i = 0; i < 8; i++) {
      out[1 + i] = (byte) (value >>> (56 - 8 * i));
    }
    return out;
  }

  /**
   * Encodes any 64-bit signed integer (major type 0 for {@code v >= 0},
   * major type 1 with argument {@code -1 - v} for {@code v < 0}).
   */
  public static byte[] encodeInt(long v) {
    if (v >= 0) {
      return encodeHead(MAJOR_UINT, v);
    }
    // -1 - Long.MIN_VALUE == Long.MAX_VALUE: no overflow on this path.
    return encodeHead(MAJOR_NINT, -1 - v);
  }

  /**
   * Encodes a full-range unsigned 64-bit integer (major type 0, {@code
   * 0..2^64-1}; See Note [Unsigned 64-bit CBOR integers]) from its raw
   * 64-bit pattern. Width selection uses unsigned comparison, so
   * patterns {@code >= 2^63} (negative as a signed {@code long}, e.g.
   * {@code -1L} for {@code 2^64-1}) encode to the canonical 8-byte
   * head. The low half duplicates {@link #encodeInt}.
   */
  public static byte[] encodeUint64(long bits) {
    int mt = MAJOR_UINT << 5;
    if (Long.compareUnsigned(bits, 24) < 0) {
      return new byte[] {(byte) (mt | (int) bits)};
    }
    if (Long.compareUnsigned(bits, 256) < 0) {
      return new byte[] {(byte) (mt | 24), (byte) (int) bits};
    }
    if (Long.compareUnsigned(bits, 65536) < 0) {
      return new byte[] {
        (byte) (mt | 25), (byte) (int) (bits >>> 8), (byte) (int) bits
      };
    }
    if (Long.compareUnsigned(bits, 4294967296L) < 0) {
      return new byte[] {
        (byte) (mt | 26),
        (byte) (int) (bits >>> 24),
        (byte) (int) (bits >>> 16),
        (byte) (int) (bits >>> 8),
        (byte) (int) bits
      };
    }
    byte[] out = new byte[9];
    out[0] = (byte) (mt | 27);
    for (int i = 0; i < 8; i++) {
      out[1 + i] = (byte) (int) (bits >>> (56 - 8 * i));
    }
    return out;
  }

  /**
   * Recovers the unsigned {@code 0..2^64-1} magnitude of a raw 64-bit
   * CBOR uint pattern (See Note [Unsigned 64-bit CBOR integers]).
   */
  public static BigInteger toUnsignedBigInteger(long bits) {
    return BigInteger.valueOf(bits).and(MASK_UINT64);
  }

  /** Encodes a byte string (major type 2) with a definite length. */
  public static byte[] encodeBytes(byte[] payload) {
    if (payload == null) {
      throw new ShimException("cbor: null byte string");
    }
    if (payload.length > MAX_CBOR_ITEM_BYTES) {
      throw new ShimException("cbor: byte string exceeds cap");
    }
    return concat(encodeHead(MAJOR_BYTES, payload.length), payload);
  }

  /** Encodes a text string (major type 3) as strict UTF-8. */
  public static byte[] encodeText(String text) {
    if (text == null) {
      throw new ShimException("cbor: null text");
    }
    byte[] utf8 = text.getBytes(StandardCharsets.UTF_8);
    if (utf8.length > MAX_CBOR_ITEM_BYTES) {
      throw new ShimException("cbor: text exceeds cap");
    }
    return concat(encodeHead(MAJOR_TEXT, utf8.length), utf8);
  }

  /** Encodes a definite-length array header for {@code size} items. */
  public static byte[] encodeArrayHeader(long size) {
    if (size < 0 || size > MAX_CBOR_ITEM_BYTES) {
      throw new ShimException("cbor: array size out of range");
    }
    return encodeHead(MAJOR_ARRAY, size);
  }

  /** Encodes a definite-length map header for {@code size} pairs. */
  public static byte[] encodeMapHeader(long size) {
    if (size < 0 || size > MAX_CBOR_ITEM_BYTES) {
      throw new ShimException("cbor: map size out of range");
    }
    return encodeHead(MAJOR_MAP, size);
  }

  /** Encodes a tag header (major type 6). */
  public static byte[] encodeTag(long tag) {
    if (tag < 0) {
      throw new ShimException("cbor: negative tag");
    }
    return encodeHead(MAJOR_TAG, tag);
  }

  /** Encodes CBOR null ({@code 0xF6}). */
  public static byte[] encodeNull() {
    return new byte[] {(byte) 0xF6};
  }

  /** Encodes a CBOR boolean ({@code 0xF4} / {@code 0xF5}). */
  public static byte[] encodeBool(boolean v) {
    return new byte[] {(byte) (v ? 0xF5 : 0xF4)};
  }

  // ------------------------------------------------------------------
  // CBOR binary floating-point (RFC 8949 section 5.4, major type 7).
  // ------------------------------------------------------------------
  //
  // Note [CBOR binary floats]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~
  // Half (ai 25), single (ai 26), and double (ai 27) precision floats
  // cover the {@code cborg} reference vectors (Appendix A and
  // {@code Tests.Reference.TestVectors}: {@code 0.0} as {@code
  // f90000}, {@code 100000.0} as {@code fa47c35000}, {@code 1.1} as
  // {@code fb3ff199999999999a}, canonical NaN {@code f97e00}). The
  // encoder emits the canonical shortest width: every NaN maps to
  // {@code f97e00} (NaN payloads never survive a canonical encode),
  // then half when the half roundtrip is bit-identical (this keeps
  // signed zero and both infinities in two bytes), then single when
  // the {@code float} roundtrip is bit-identical, else double. The
  // decoder accepts all three widths (matching {@code cborg}): a
  // wider-than-shortest float is well-formed CBOR, so refusing it
  // would false-diverge against real encoders. Half conversion rounds
  // ties-to-even, mirroring IEEE 754.
  //
  // Half-precision layout: 1 sign bit, 5 exponent bits (bias 15),
  // 10 significand bits.

  /**
   * Converts a {@code double} to raw 16-bit half-precision bits
   * (round-to-nearest-even; overflow maps to infinity).
   */
  private static int doubleToHalfBits(double v) {
    long bits = Double.doubleToLongBits(v);
    int sign = (int) ((bits >>> 63) << 15);
    int exp = (int) ((bits >>> 52) & 0x7FFL);
    long mant = bits & 0xFFFFFFFFFFFFFL;
    if (exp == 0x7FF) {
      return sign | 0x7C00 | (mant == 0 ? 0 : 0x0200);
    }
    int unbiased = exp - 1023;
    if (unbiased > 15) {
      return sign | 0x7C00;
    }
    if (unbiased >= -14) {
      int hexp = unbiased + 15;
      long shifted = mant >>> 42;
      long rest = mant & 0x3FFFFFFFFFFL;
      long halfway = 1L << 41;
      if (rest > halfway || (rest == halfway && (shifted & 1L) == 1L)) {
        shifted++;
      }
      if (shifted == 0x400L) {
        shifted = 0;
        hexp++;
        if (hexp == 31) {
          return sign | 0x7C00;
        }
      }
      return sign | (hexp << 10) | (int) shifted;
    }
    if (unbiased < -24) {
      return sign;
    }
    long sig = mant | 0x10000000000000L;
    int shift = 28 - unbiased;
    long kept = sig >>> shift;
    long rest = sig & ((1L << shift) - 1L);
    long halfway = 1L << (shift - 1);
    if (rest > halfway || (rest == halfway && (kept & 1L) == 1L)) {
      kept++;
    }
    if (kept == 0x400L) {
      return sign | 0x0400;
    }
    return sign | (int) kept;
  }

  /**
   * Expands raw 16-bit half-precision bits to a {@code double}.
   */
  private static double halfBitsToDouble(int h) {
    int sign = (h >>> 15) & 1;
    int exp = (h >>> 10) & 0x1F;
    int mant = h & 0x3FF;
    long dbits;
    if (exp == 0) {
      if (mant == 0) {
        dbits = ((long) sign) << 63;
      } else {
        int e = -14;
        while ((mant & 0x400) == 0) {
          mant <<= 1;
          e--;
        }
        mant &= 0x3FF;
        dbits = ((long) sign << 63) | ((long) (e + 1023) << 52)
            | ((long) mant << 42);
      }
    } else if (exp == 31) {
      dbits = ((long) sign << 63) | (0x7FFL << 52) | ((long) mant << 42);
    } else {
      dbits = ((long) sign << 63) | ((long) (exp - 15 + 1023) << 52)
          | ((long) mant << 42);
    }
    return Double.longBitsToDouble(dbits);
  }

  /**
   * Encodes a {@code double} in the canonical shortest floating-point
   * width (See Note [CBOR binary floats]): NaN as {@code 0xF97E00},
   * then half, single, or double whichever is the narrowest
   * bit-identical roundtrip.
   */
  public static byte[] encodeDouble(double v) {
    if (Double.isNaN(v)) {
      return new byte[] {(byte) 0xF9, (byte) 0x7E, (byte) 0x00};
    }
    int half = doubleToHalfBits(v);
    if (Double.doubleToLongBits(halfBitsToDouble(half))
        == Double.doubleToLongBits(v)) {
      return new byte[] {
        (byte) 0xF9, (byte) (half >>> 8), (byte) half
      };
    }
    float f = (float) v;
    if (Double.doubleToLongBits((double) f) == Double.doubleToLongBits(v)) {
      int bits = Float.floatToIntBits(f);
      return new byte[] {
        (byte) 0xFA,
        (byte) (bits >>> 24), (byte) (bits >>> 16),
        (byte) (bits >>> 8), (byte) bits
      };
    }
    long bits = Double.doubleToLongBits(v);
    return new byte[] {
      (byte) 0xFB,
      (byte) (bits >>> 56), (byte) (bits >>> 48),
      (byte) (bits >>> 40), (byte) (bits >>> 32),
      (byte) (bits >>> 24), (byte) (bits >>> 16),
      (byte) (bits >>> 8), (byte) bits
    };
  }

  /**
   * B3: two-part concatenation without the varargs array temporary.
   * Overload resolution prefers this fixed-arity entry over {@link
   * #concat(byte[]...)} for exactly-two-part joins (byte/text string
   * assembly), with identical bytes and identical cap behavior.
   * See Note [B3 RTS Stack-Ops Inline Budget] in StackOverflowReportOps.
   */
  public static byte[] concat(byte[] first, byte[] second) {
    if (first == null || second == null) {
      throw new ShimException("cbor: null concat part");
    }
    if ((long) first.length + second.length > MAX_CBOR_ITEM_BYTES + 9L) {
      throw new ShimException("cbor: concatenation exceeds cap");
    }
    byte[] out = new byte[first.length + second.length];
    System.arraycopy(first, 0, out, 0, first.length);
    System.arraycopy(second, 0, out, first.length, second.length);
    return out;
  }

  /** Concatenates already-encoded CBOR items (array/map bodies). */
  public static byte[] concat(byte[]... parts) {
    int total = 0;
    for (byte[] p : parts) {
      if (p == null) {
        throw new ShimException("cbor: null concat part");
      }
      total += p.length;
      if (total > MAX_CBOR_ITEM_BYTES + 9) {
        throw new ShimException("cbor: concatenation exceeds cap");
      }
    }
    byte[] out = new byte[total];
    int pos = 0;
    for (byte[] p : parts) {
      System.arraycopy(p, 0, out, pos, p.length);
      pos += p.length;
    }
    return out;
  }

  /**
   * Strict cursor decoder over one definite-length CBOR document.
   * Rejects indefinite lengths (additional information 31),
   * non-shortest-form arguments, over-bound lengths, major-type
   * mismatches, invalid UTF-8, and trailing bytes, all fail-closed.
   */
  public static final class CborReader {
    private final byte[] buf;
    private int pos;

    /** Creates a reader over {@code doc} (the reference is retained). */
    public CborReader(byte[] doc) {
      if (doc == null) {
        throw new ShimException("cbor: null document");
      }
      this.buf = doc;
    }

    /** True when every byte has been consumed. */
    public boolean atEnd() {
      return pos == buf.length;
    }

    /** Major type (0-7) of the next item without consuming it. */
    public int peekMajor() {
      if (pos >= buf.length) {
        throw new ShimException("cbor: truncated head");
      }
      return (buf[pos] & 0xFF) >>> 5;
    }

    private int peekByte() {
      if (pos >= buf.length) {
        throw new ShimException("cbor: truncated head");
      }
      return buf[pos] & 0xFF;
    }

    private long readArgument(int major) {
      if (pos >= buf.length) {
        throw new ShimException("cbor: truncated head");
      }
      int head = buf[pos++] & 0xFF;
      if ((head >>> 5) != major) {
        throw new ShimException("cbor: major-type mismatch");
      }
      int ai = head & 0x1F;
      if (ai < 24) {
        return ai;
      }
      if (ai == 31) {
        throw new ShimException("cbor: indefinite length not supported");
      }
      if (ai > 27) {
        throw new ShimException("cbor: reserved additional information");
      }
      int width = 1 << (ai - 24);
      if (pos + width > buf.length) {
        throw new ShimException("cbor: truncated argument");
      }
      long v = 0;
      for (int i = 0; i < width; i++) {
        v = (v << 8) | (buf[pos++] & 0xFF);
      }
      // Shortest-form enforcement (RFC 8949 §4.2.1 core determinism).
      // Unsigned comparison: an 8-byte argument with the high bit set
      // (uint 2^63..2^64-1) is a large magnitude, never a negative
      // value (See Note [Unsigned 64-bit CBOR integers]).
      long min;
      if (width == 1) {
        min = 24;
      } else if (width == 2) {
        min = 256;
      } else if (width == 4) {
        min = 65536;
      } else {
        min = 4294967296L;
      }
      if (Long.compareUnsigned(v, min) < 0) {
        throw new ShimException("cbor: non-shortest-form argument");
      }
      return v;
    }

    private void requireLength(long n, String what) {
      // A signed-negative pattern is an unsigned magnitude >= 2^63,
      // far above every cap: refuse fail-closed (see Note [Unsigned
      // 64-bit CBOR integers]).
      if (n < 0 || n > MAX_CBOR_ITEM_BYTES) {
        throw new ShimException("cbor: " + what + " length "
            + Long.toUnsignedString(n) + " exceeds cap");
      }
    }

    /**
     * Reads an unsigned integer (major type 0) or a negative integer
     * (major type 1) as a signed long. A major-type-0 value {@code >=
     * 2^63} returns its raw 64-bit pattern (negative as a signed
     * {@code long}; recover the magnitude with {@link
     * StackageFfiShims#toUnsignedBigInteger}). A major-type-1 argument
     * {@code >= 2^63} exceeds the signed-long range and is refused.
     */
    public long readInt() {
      if (pos >= buf.length) {
        throw new ShimException("cbor: truncated head");
      }
      int major = (buf[pos] & 0xFF) >>> 5;
      if (major == MAJOR_UINT) {
        return readArgument(MAJOR_UINT);
      }
      if (major == MAJOR_NINT) {
        long n = readArgument(MAJOR_NINT);
        if (n < 0) {
          throw new ShimException("cbor: nint argument out of long range");
        }
        if (n == Long.MAX_VALUE) {
          return Long.MIN_VALUE;
        }
        return -1 - n;
      }
      throw new ShimException("cbor: expected int, found major " + major);
    }

    /** Reads a byte string (major type 2). */
    public byte[] readBytes() {
      long n = readArgument(MAJOR_BYTES);
      requireLength(n, "byte string");
      int len = (int) n;
      if (pos + len > buf.length) {
        throw new ShimException("cbor: truncated byte string");
      }
      byte[] out = Arrays.copyOfRange(buf, pos, pos + len);
      pos += len;
      return out;
    }

    /** Reads a text string (major type 3) as strict UTF-8. */
    public String readText() {
      long n = readArgument(MAJOR_TEXT);
      requireLength(n, "text");
      int len = (int) n;
      if (pos + len > buf.length) {
        throw new ShimException("cbor: truncated text");
      }
      CharsetDecoder dec = StandardCharsets.UTF_8.newDecoder()
          .onMalformedInput(CodingErrorAction.REPORT)
          .onUnmappableCharacter(CodingErrorAction.REPORT);
      try {
        String s = dec.decode(ByteBuffer.wrap(buf, pos, len)).toString();
        pos += len;
        return s;
      } catch (CharacterCodingException e) {
        throw new ShimException("cbor: invalid UTF-8 text");
      }
    }

    /** Reads an array header (major type 4), returning the item count. */
    public long readArrayHeader() {
      long n = readArgument(MAJOR_ARRAY);
      requireLength(n, "array");
      return n;
    }

    /** Reads a map header (major type 5), returning the pair count. */
    public long readMapHeader() {
      long n = readArgument(MAJOR_MAP);
      requireLength(n, "map");
      return n;
    }

    /** Reads a tag header (major type 6), returning the tag number. */
    public long readTag() {
      return readArgument(MAJOR_TAG);
    }

    /** Reads CBOR null ({@code 0xF6}). */
    public void readNull() {
      if (pos >= buf.length) {
        throw new ShimException("cbor: truncated simple");
      }
      if ((buf[pos++] & 0xFF) != 0xF6) {
        throw new ShimException("cbor: expected null");
      }
    }

    /** Reads a CBOR boolean ({@code 0xF4} / {@code 0xF5}). */
    public boolean readBool() {
      if (pos >= buf.length) {
        throw new ShimException("cbor: truncated simple");
      }
      int b = buf[pos++] & 0xFF;
      if (b == 0xF5) {
        return true;
      }
      if (b == 0xF4) {
        return false;
      }
      throw new ShimException("cbor: expected bool");
    }

    /**
     * Reads a binary floating-point value (major type 7 with additional
     * information 25/26/27: half, single, or double; see Note [CBOR
     * binary floats]). All three widths are accepted; truncated
     * payloads and non-float simples are refused fail-closed.
     */
    public double readDouble() {
      if (pos >= buf.length) {
        throw failTruncatedFloat();
      }
      int head = buf[pos] & 0xFF;
      if ((head >>> 5) != MAJOR_SIMPLE) {
        throw failExpectedFloat(head);
      }
      int ai = head & 0x1F;
      if (ai == 25) {
        if (pos + 3 > buf.length) {
          throw failTruncatedHalf();
        }
        int h = ((buf[pos + 1] & 0xFF) << 8) | (buf[pos + 2] & 0xFF);
        pos += 3;
        return halfBitsToDouble(h);
      }
      if (ai == 26) {
        if (pos + 5 > buf.length) {
          throw failTruncatedSingle();
        }
        int w = ((buf[pos + 1] & 0xFF) << 24)
            | ((buf[pos + 2] & 0xFF) << 16)
            | ((buf[pos + 3] & 0xFF) << 8)
            | (buf[pos + 4] & 0xFF);
        pos += 5;
        return (double) Float.intBitsToFloat(w);
      }
      if (ai == 27) {
        if (pos + 9 > buf.length) {
          throw failTruncatedDouble();
        }
        long w = 0;
        for (int i = 1; i <= 8; i++) {
          w = (w << 8) | (buf[pos + i] & 0xFF);
        }
        pos += 9;
        return Double.longBitsToDouble(w);
      }
      throw failSimpleFloat(ai);
    }

    /**
     * Cold float-decode refusals, outlined (See Note [B3 RTS Stack-Ops
     * Inline Budget] in {@link StackOverflowReportOps}): the hot
     * width dispatch keeps only bounds checks and conversions, with
     * byte-identical diagnostics on every refusal path.
     */
    private static ShimException failTruncatedFloat() {
      return new ShimException("cbor: truncated float");
    }

    /** Cold major-mismatch refusal, outlined (see {@link #failTruncatedFloat}). */
    private static ShimException failExpectedFloat(int head) {
      return new ShimException("cbor: expected float, found major " + (head >>> 5));
    }

    /** Cold truncated-half refusal, outlined (see {@link #failTruncatedFloat}). */
    private static ShimException failTruncatedHalf() {
      return new ShimException("cbor: truncated half float");
    }

    /** Cold truncated-single refusal, outlined (see {@link #failTruncatedFloat}). */
    private static ShimException failTruncatedSingle() {
      return new ShimException("cbor: truncated single float");
    }

    /** Cold truncated-double refusal, outlined (see {@link #failTruncatedFloat}). */
    private static ShimException failTruncatedDouble() {
      return new ShimException("cbor: truncated double float");
    }

    /** Cold non-float-simple refusal, outlined (see {@link #failTruncatedFloat}). */
    private static ShimException failSimpleFloat(int ai) {
      return new ShimException("cbor: expected float, found simple ai " + ai);
    }
  }

  /** Decoded CBOR value tree (definite lengths only). */
  public static final class CborValue {
    /** Value kinds. */
    public enum Kind { UINT, NINT, BYTES, TEXT, ARRAY, MAP, TAG, NULL, BOOL, FLOAT }

    /** Kind of this value. */
    public final Kind kind;
    /** Integer payload for UINT/NINT, tag number for TAG. */
    public final long num;
    /** Payload for BYTES. */
    public final byte[] bytes;
    /** Payload for TEXT. */
    public final String text;
    /** Items for ARRAY, pairs (key, value flattened) for MAP, content for TAG. */
    public final List<CborValue> children;
    /** Boolean payload for BOOL. */
    public final boolean flag;
    /** Floating-point payload for FLOAT. */
    public final double dbl;

    private CborValue(Kind kind, long num, byte[] bytes, String text,
        List<CborValue> children, boolean flag, double dbl) {
      this.kind = kind;
      this.num = num;
      this.bytes = bytes;
      this.text = text;
      this.children = children;
      this.flag = flag;
      this.dbl = dbl;
    }

    /** Decodes exactly one value; trailing bytes are refused. */
    public static CborValue decode(byte[] doc) {
      CborReader r = new CborReader(doc);
      CborValue v = decodeInto(r, 0);
      if (!r.atEnd()) {
        throw new ShimException("cbor: trailing bytes after value");
      }
      return v;
    }

    private static CborValue decodeInto(CborReader r, int depth) {
      if (depth > MAX_CBOR_NESTING) {
        throw new ShimException("cbor: nesting exceeds cap");
      }
      int major = r.peekMajor();
      if (major == MAJOR_UINT) {
        return new CborValue(Kind.UINT, r.readInt(), null, null, null, false, 0.0);
      }
      if (major == MAJOR_NINT) {
        return new CborValue(Kind.NINT, r.readInt(), null, null, null, false, 0.0);
      }
      if (major == MAJOR_BYTES) {
        return new CborValue(Kind.BYTES, 0, r.readBytes(), null, null, false, 0.0);
      }
      if (major == MAJOR_TEXT) {
        return new CborValue(Kind.TEXT, 0, null, r.readText(), null, false, 0.0);
      }
      if (major == MAJOR_ARRAY) {
        long n = r.readArrayHeader();
        List<CborValue> items = new ArrayList<>((int) Math.min(n, 1024));
        for (long i = 0; i < n; i++) {
          items.add(decodeInto(r, depth + 1));
        }
        return new CborValue(Kind.ARRAY, n, null, null, items, false, 0.0);
      }
      if (major == MAJOR_MAP) {
        long n = r.readMapHeader();
        List<CborValue> pairs = new ArrayList<>((int) Math.min(n * 2, 2048));
        for (long i = 0; i < n; i++) {
          pairs.add(decodeInto(r, depth + 1));
          pairs.add(decodeInto(r, depth + 1));
        }
        return new CborValue(Kind.MAP, n, null, null, pairs, false, 0.0);
      }
      if (major == MAJOR_TAG) {
        long tag = r.readTag();
        CborValue content = decodeInto(r, depth + 1);
        List<CborValue> inner = new ArrayList<>(1);
        inner.add(content);
        return new CborValue(Kind.TAG, tag, null, null, inner, false, 0.0);
      }
      if (major == MAJOR_SIMPLE) {
        // Null, booleans, and binary floats (half/single/double) are
        // supported; every other simple value stays refused (see Note
        // [CBOR binary floats]).
        int b = r.peekByte();
        if (b == 0xF6) {
          r.readNull();
          return new CborValue(Kind.NULL, 0, null, null, null, false, 0.0);
        }
        if (b == 0xF4 || b == 0xF5) {
          boolean v = r.readBool();
          return new CborValue(Kind.BOOL, 0, null, null, null, v, 0.0);
        }
        if (b == 0xF9 || b == 0xFA || b == 0xFB) {
          return new CborValue(Kind.FLOAT, 0, null, null, null, false,
              r.readDouble());
        }
        throw new ShimException("cbor: unsupported simple value 0x"
            + Integer.toHexString(b));
      }
      throw new ShimException("cbor: bad major type");
    }

    private static String hexOf(byte[] raw) {
      StringBuilder sb = new StringBuilder(raw.length * 2);
      for (byte b : raw) {
        sb.append(Character.forDigit((b >>> 4) & 0xF, 16));
        sb.append(Character.forDigit(b & 0xF, 16));
      }
      return sb.toString();
    }

    /**
     * Unsigned {@code 0..2^64-1} magnitude of a {@link Kind#UINT}
     * value (See Note [Unsigned 64-bit CBOR integers]); refused for
     * every other kind.
     */
    public BigInteger uintValue() {
      if (kind != Kind.UINT) {
        throw new ShimException("cbor: not a uint");
      }
      return toUnsignedBigInteger(num);
    }

    /**
     * Floating-point payload of a {@link Kind#FLOAT} value (see Note
     * [CBOR binary floats]); refused for every other kind.
     */
    public double doubleValue() {
      if (kind != Kind.FLOAT) {
        throw new ShimException("cbor: not a float");
      }
      return dbl;
    }

    /**
     * Canonical one-line description used by the differential CLI
     * (for example {@code array[int(1), int(2)]}). Unsigned integers
     * print their {@code 0..2^64-1} magnitude, so {@code
     * 0x1bffffffffffffffff} describes as {@code
     * int(18446744073709551615)}.
     */
    public String describe() {
      switch (kind) {
        case UINT:
          return "int(" + Long.toUnsignedString(num) + ")";
        case NINT:
          return "int(" + num + ")";
        case BYTES:
          return "bytes(" + hexOf(bytes) + ")";
        case TEXT:
          return "text(" + text + ")";
        case ARRAY: {
          StringBuilder sb = new StringBuilder("array[");
          for (int i = 0; i < children.size(); i++) {
            if (i > 0) {
              sb.append(", ");
            }
            sb.append(children.get(i).describe());
          }
          return sb.append(']').toString();
        }
        case MAP: {
          StringBuilder sb = new StringBuilder("map{");
          for (int i = 0; i < children.size(); i += 2) {
            if (i > 0) {
              sb.append(", ");
            }
            sb.append(children.get(i).describe()).append(": ")
                .append(children.get(i + 1).describe());
          }
          return sb.append('}').toString();
        }
        case TAG:
          return "tag(" + num + "):" + children.get(0).describe();
        case NULL:
          return "null";
        case FLOAT:
          return "float(" + dbl + ")";
        default:
          return "bool(" + flag + ")";
      }
    }
  }

  // ------------------------------------------------------------------
  // SQLite-compatible bounded in-memory bridge.
  // ------------------------------------------------------------------

  /** Hard cap on tables per database. */
  public static final int MAX_SQLITE_TABLES = 64;
  /** Hard cap on columns per table. */
  public static final int MAX_SQLITE_COLUMNS = 64;
  /** Hard cap on rows per table. */
  public static final int MAX_SQLITE_ROWS = 65536;
  /** Hard cap on bound parameters per statement. */
  public static final int MAX_SQLITE_PARAMS = 127;
  /** Hard cap on TEXT payload characters. */
  public static final int MAX_SQLITE_TEXT = 1 << 20;
  /** Hard cap on BLOB payload bytes. */
  public static final int MAX_SQLITE_BLOB = 1 << 20;

  /**
   * FFM probe for a system {@code libsqlite3} (diagnostic only).
   * Returns true when a native library exposing {@code sqlite3_open}
   * can be resolved through {@link SymbolLookup}; the managed bridge
   * below is always available as the fail-closed fallback, so guest
   * code never depends on the probe outcome.
   */
  @SuppressWarnings("restricted")
  public static boolean sqliteNativeAvailable() {
    for (String name : new String[] {"sqlite3", "libsqlite3"}) {
      try {
        SymbolLookup lib = SymbolLookup.libraryLookup(name, Arena.ofAuto());
        if (lib.find("sqlite3_open").isPresent()) {
          return true;
        }
      } catch (Throwable ignored) {
        // Absent library, missing symbol, or restricted lookup:
        // fall through to the managed bridge.
      }
    }
    return false;
  }

  /**
   * Bounded in-memory database modelling the {@code sqlite-simple}
   * prepared-statement lifecycle (prepare, bind, step, column, reset,
   * finalize) over a documented SQL subset:
   *
   * <ul>
   *   <li>{@code CREATE TABLE t (a, b, ...)} (column type words ignored).</li>
   *   <li>{@code INSERT INTO t VALUES (?, ?, ...)} (one {@code ?} per column).</li>
   *   <li>{@code SELECT c1, c2 FROM t [WHERE c = ?]} (or {@code SELECT *}).</li>
   * </ul>
   *
   * <p>Cell typing is strict: a column bound as TEXT reads back as TEXT
   * only (no SQLite affinity conversions). {@code NULL = ?} never
   * matches, mirroring SQLite comparison semantics.
   */
  public static final class MemDb implements AutoCloseable {
    private final Map<String, Table> tables = new LinkedHashMap<>();
    private boolean closed;

    /** Creates an empty database. */
    public MemDb() {}

    private void requireOpen() {
      if (closed) {
        throw new ShimException("sqlite: database is closed");
      }
    }

    /** Creates a table; duplicate names are refused. */
    public void createTable(String name, String... cols) {
      requireOpen();
      if (name == null || cols == null) {
        throw new ShimException("sqlite: null table definition");
      }
      checkIdent(name);
      if (tables.size() >= MAX_SQLITE_TABLES) {
        throw new ShimException("sqlite: too many tables");
      }
      if (cols.length == 0 || cols.length > MAX_SQLITE_COLUMNS) {
        throw new ShimException("sqlite: bad column count " + cols.length);
      }
      if (tables.containsKey(name)) {
        throw new ShimException("sqlite: duplicate table " + name);
      }
      List<String> columns = new ArrayList<>(cols.length);
      for (String c : cols) {
        checkIdent(c);
        if (columns.contains(c)) {
          throw new ShimException("sqlite: duplicate column " + c);
        }
        columns.add(c);
      }
      tables.put(name, new Table(columns));
    }

    /** Prepares a statement over the documented SQL subset. */
    public Stmt prepare(String sql) {
      requireOpen();
      return new Stmt(this, sql);
    }

    Table table(String name) {
      Table t = tables.get(name);
      if (t == null) {
        throw new ShimException("sqlite: no such table " + name);
      }
      return t;
    }

    private static void checkIdent(String id) {
      if (id == null || !id.matches("[A-Za-z_][A-Za-z0-9_]*")) {
        throw new ShimException("sqlite: bad identifier " + id);
      }
    }

    @Override
    public void close() {
      closed = true;
    }
  }

  private static class Table {
    final List<String> columns;
    final List<Object[]> rows = new ArrayList<>();

    Table(List<String> columns) {
      this.columns = columns;
    }

    int columnIndex(String name) {
      for (int i = 0; i < columns.size(); i++) {
        if (columns.get(i).equals(name)) {
          return i;
        }
      }
      throw new ShimException("sqlite: no such column " + name);
    }
  }

  private static final class TableRef extends Table {
    final String refName;
    final int arity;

    TableRef(String refName, int arity) {
      super(List.of());
      this.refName = refName;
      this.arity = arity;
    }
  }

  private static final class SelectPlan {
    Table table;
    int[] outCols;
    int whereCol = -1;
  }

  /** Prepared statement over the documented SQL subset. */
  public static final class Stmt implements AutoCloseable {
    private final MemDb db;
    private final boolean isSelect;
    private final Table table;
    private final int[] outCols;
    private final int whereCol;
    private final int paramCount;
    private final Object[] params;
    private final boolean[] bound;
    private List<Object[]> cursor;
    private int cursorPos;
    private boolean done;
    private boolean closed;

    Stmt(MemDb db, String sql) {
      this.db = db;
      List<String> toks = tokenize(sql);
      if (toks.isEmpty()) {
        throw new ShimException("sqlite: empty statement");
      }
      String head = toks.get(0).toUpperCase(Locale.ROOT);
      if (head.equals("INSERT")) {
        this.isSelect = false;
        this.table = parseInsert(toks);
        this.outCols = null;
        this.whereCol = -1;
        this.paramCount = table instanceof TableRef
            ? ((TableRef) table).arity : table.columns.size();
      } else if (head.equals("SELECT")) {
        this.isSelect = true;
        SelectPlan plan = parseSelect(db, toks);
        this.table = plan.table;
        this.outCols = plan.outCols;
        this.whereCol = plan.whereCol;
        this.paramCount = plan.whereCol >= 0 ? 1 : 0;
      } else {
        throw new ShimException("sqlite: unsupported statement " + toks.get(0));
      }
      if (paramCount > MAX_SQLITE_PARAMS) {
        throw new ShimException("sqlite: too many parameters");
      }
      this.params = new Object[paramCount];
      this.bound = new boolean[paramCount];
    }

    private static List<String> tokenize(String sql) {
      if (sql == null) {
        throw new ShimException("sqlite: null SQL");
      }
      String spaced = sql.replace("(", " ( ").replace(")", " ) ")
          .replace(",", " , ").replace("=", " = ").replace(";", " ; ")
          .replace("*", " * ").replace("?", " ? ");
      List<String> toks = new ArrayList<>();
      for (String t : spaced.trim().split("\\s+")) {
        if (!t.isEmpty()) {
          toks.add(t);
        }
      }
      // Tolerate one trailing semicolon.
      if (!toks.isEmpty() && toks.get(toks.size() - 1).equals(";")) {
        toks.remove(toks.size() - 1);
      }
      for (String t : toks) {
        if (t.equals(";")) {
          throw new ShimException("sqlite: multiple statements not supported");
        }
      }
      return toks;
    }

    private static Table parseInsert(List<String> toks) {
      // INSERT INTO t VALUES ( ? , ? , ... )
      if (toks.size() < 5 || !toks.get(1).equalsIgnoreCase("INTO")
          || !toks.get(3).equalsIgnoreCase("VALUES")) {
        throw new ShimException("sqlite: bad INSERT shape");
      }
      MemDb.checkIdent(toks.get(2));
      int i = 4;
      if (i >= toks.size() || !toks.get(i).equals("(")) {
        throw new ShimException("sqlite: INSERT needs VALUES (...)");
      }
      i++;
      int placeholders = 0;
      boolean expectValue = true;
      while (true) {
        if (i >= toks.size()) {
          throw new ShimException("sqlite: unterminated VALUES");
        }
        String t = toks.get(i);
        if (t.equals(")")) {
          if (expectValue && placeholders > 0) {
            throw new ShimException("sqlite: trailing comma in VALUES");
          }
          i++;
          break;
        }
        if (expectValue) {
          if (!t.equals("?")) {
            throw new ShimException("sqlite: only ? placeholders allowed");
          }
          placeholders++;
          expectValue = false;
        } else {
          if (!t.equals(",")) {
            throw new ShimException("sqlite: expected comma in VALUES");
          }
          expectValue = true;
        }
        i++;
      }
      if (i != toks.size()) {
        throw new ShimException("sqlite: trailing tokens after INSERT");
      }
      if (placeholders == 0) {
        throw new ShimException("sqlite: INSERT needs placeholders");
      }
      return new TableRef(toks.get(2), placeholders);
    }

    private static SelectPlan parseSelect(MemDb db, List<String> toks) {
      // SELECT c1 , c2 FROM t [ WHERE c = ? ]
      SelectPlan plan = new SelectPlan();
      int from = -1;
      for (int i = 1; i < toks.size(); i++) {
        if (toks.get(i).equalsIgnoreCase("FROM")) {
          from = i;
          break;
        }
      }
      if (from < 0 || from == 1) {
        throw new ShimException("sqlite: bad SELECT shape");
      }
      if (from + 1 >= toks.size()) {
        throw new ShimException("sqlite: SELECT needs a table");
      }
      MemDb.checkIdent(toks.get(from + 1));
      Table table = db.table(toks.get(from + 1));
      List<String> cols = new ArrayList<>();
      for (int i = 1; i < from; i++) {
        String t = toks.get(i);
        if (!t.equals(",")) {
          cols.add(t);
        }
      }
      if (cols.isEmpty()) {
        throw new ShimException("sqlite: SELECT needs columns");
      }
      int[] out;
      if (cols.size() == 1 && cols.get(0).equals("*")) {
        out = new int[table.columns.size()];
        for (int i = 0; i < out.length; i++) {
          out[i] = i;
        }
      } else {
        out = new int[cols.size()];
        for (int i = 0; i < cols.size(); i++) {
          MemDb.checkIdent(cols.get(i));
          out[i] = table.columnIndex(cols.get(i));
        }
      }
      plan.table = table;
      plan.outCols = out;
      int rest = from + 2;
      if (rest < toks.size()) {
        if (rest + 4 != toks.size() || !toks.get(rest).equalsIgnoreCase("WHERE")
            || !toks.get(rest + 2).equals("=") || !toks.get(rest + 3).equals("?")) {
          throw new ShimException("sqlite: only WHERE c = ? supported");
        }
        MemDb.checkIdent(toks.get(rest + 1));
        plan.whereCol = table.columnIndex(toks.get(rest + 1));
      }
      return plan;
    }

    private void requireOpen() {
      if (closed) {
        throw new ShimException("sqlite: statement is closed");
      }
      // A statement dies with its database: stepping, binding, or reading
      // columns after MemDb.close() fails closed instead of silently
      // operating on a retired database.
      if (db.closed) {
        throw new ShimException("sqlite: database is closed");
      }
    }

    private void requireParam(int i) {
      requireOpen();
      if (i < 1 || i > paramCount) {
        throw new ShimException("sqlite: parameter " + i + " out of range 1.."
            + paramCount);
      }
    }

    private Table target() {
      if (table instanceof TableRef) {
        TableRef ref = (TableRef) table;
        Table real = db.table(ref.refName);
        if (real.columns.size() != ref.arity) {
          throw new ShimException("sqlite: INSERT arity mismatch for "
              + ref.refName);
        }
        return real;
      }
      return table;
    }

    /** Binds an integer parameter (1-based). */
    public void bindLong(int i, long v) {
      requireParam(i);
      params[i - 1] = Long.valueOf(v);
      bound[i - 1] = true;
    }

    /** Binds a text parameter (1-based). */
    public void bindText(int i, String v) {
      requireParam(i);
      if (v == null) {
        throw new ShimException("sqlite: null TEXT binding (use bindNull)");
      }
      if (v.length() > MAX_SQLITE_TEXT) {
        throw new ShimException("sqlite: TEXT binding exceeds cap");
      }
      params[i - 1] = v;
      bound[i - 1] = true;
    }

    /** Binds a blob parameter (1-based, defensively copied). */
    public void bindBlob(int i, byte[] v) {
      requireParam(i);
      if (v == null) {
        throw new ShimException("sqlite: null BLOB binding (use bindNull)");
      }
      if (v.length > MAX_SQLITE_BLOB) {
        throw new ShimException("sqlite: BLOB binding exceeds cap");
      }
      params[i - 1] = Arrays.copyOf(v, v.length);
      bound[i - 1] = true;
    }

    /** Binds a NULL parameter (1-based). */
    public void bindNull(int i) {
      requireParam(i);
      params[i - 1] = null;
      bound[i - 1] = true;
    }

    /** Clears all bindings so the statement can be rebound. */
    public void clearBindings() {
      requireOpen();
      Arrays.fill(params, null);
      Arrays.fill(bound, false);
    }

    /**
     * Advances the statement: for INSERT, executes once and returns
     * false; for SELECT, returns true per matching row. Stepping past
     * completion is sticky-DONE (returns false without re-executing,
     * mirroring {@code sqlite3_step} after {@code SQLITE_DONE});
     * {@link #reset()} starts a fresh execution.
     */
    public boolean step() {
      requireOpen();
      if (done) {
        return false;
      }
      for (int i = 0; i < paramCount; i++) {
        if (!bound[i]) {
          throw new ShimException("sqlite: unbound parameter " + (i + 1));
        }
      }
      if (!isSelect) {
        Table real = target();
        if (real.rows.size() >= MAX_SQLITE_ROWS) {
          throw new ShimException("sqlite: table is full");
        }
        Object[] row = new Object[real.columns.size()];
        for (int i = 0; i < row.length; i++) {
          Object v = params[i];
          row[i] = v instanceof byte[]
              ? Arrays.copyOf((byte[]) v, ((byte[]) v).length) : v;
        }
        real.rows.add(row);
        done = true;
        return false;
      }
      if (cursor == null) {
        cursor = new ArrayList<>();
        Object wanted = paramCount == 1 ? params[0] : null;
        for (Object[] row : table.rows) {
          if (whereCol >= 0 && !cellEquals(row[whereCol], wanted)) {
            continue;
          }
          Object[] projected = new Object[outCols.length];
          for (int i = 0; i < outCols.length; i++) {
            Object v = row[outCols[i]];
            projected[i] = v instanceof byte[]
                ? Arrays.copyOf((byte[]) v, ((byte[]) v).length)
                : v;
          }
          cursor.add(projected);
        }
        cursorPos = 0;
      }
      if (cursorPos < cursor.size()) {
        cursorPos++;
        if (cursorPos == cursor.size()) {
          done = true;
        }
        return true;
      }
      done = true;
      return false;
    }

    private static boolean cellEquals(Object cell, Object wanted) {
      if (cell == null || wanted == null) {
        return false;
      }
      if (cell instanceof byte[] && wanted instanceof byte[]) {
        return Arrays.equals((byte[]) cell, (byte[]) wanted);
      }
      return cell.equals(wanted);
    }

    /** Number of projected columns (SELECT); 0 for INSERT. */
    public int columnCount() {
      requireOpen();
      return isSelect ? outCols.length : 0;
    }

    private Object current(int i) {
      requireOpen();
      if (!isSelect || cursor == null || cursorPos == 0
          || cursorPos > cursor.size()) {
        throw new ShimException("sqlite: no current row");
      }
      if (i < 0 || i >= outCols.length) {
        throw new ShimException("sqlite: column " + i + " out of range");
      }
      return cursor.get(cursorPos - 1)[i];
    }

    /** Reads the current row column as an integer. */
    public long columnLong(int i) {
      Object v = current(i);
      if (!(v instanceof Long)) {
        throw new ShimException("sqlite: column " + i + " is not INTEGER");
      }
      return ((Long) v).longValue();
    }

    /** Reads the current row column as text. */
    public String columnText(int i) {
      Object v = current(i);
      if (!(v instanceof String)) {
        throw new ShimException("sqlite: column " + i + " is not TEXT");
      }
      return (String) v;
    }

    /** Reads the current row column as a blob (defensive copy). */
    public byte[] columnBlob(int i) {
      Object v = current(i);
      if (!(v instanceof byte[])) {
        throw new ShimException("sqlite: column " + i + " is not BLOB");
      }
      return Arrays.copyOf((byte[]) v, ((byte[]) v).length);
    }

    /** True when the current row column is NULL. */
    public boolean columnIsNull(int i) {
      return current(i) == null;
    }

    /** Resets the statement so it can be rebound and re-stepped. */
    public void reset() {
      requireOpen();
      cursor = null;
      cursorPos = 0;
      done = false;
    }

    @Override
    public void close() {
      closed = true;
    }
  }

  // ------------------------------------------------------------------
  // POSIX environment (Wave-6 unix-profile legs) via System.getenv.
  // ------------------------------------------------------------------

  /** Hard cap on an environment variable name (fail closed above it). */
  public static final int MAX_ENV_NAME_BYTES = 1024;

  /**
   * Reads an environment variable, mirroring C {@code getenv}: returns
   * the value, or {@code null} when the variable is unset. Names are
   * validated fail-closed ({@link ShimException} on null, empty,
   * embedded NUL, embedded {@code '='}, or over-cap names) so a
   * malformed guest query can never reach the host lookup.
   *
   * @param name variable name (UTF-8, at most {@link #MAX_ENV_NAME_BYTES} bytes)
   * @return the variable value, or {@code null} when unset
   */
  public static String getenv(String name) {
    if (name == null) {
      throw new ShimException("getenv: null name");
    }
    if (name.isEmpty()) {
      throw new ShimException("getenv: empty name");
    }
    if (name.indexOf('\0') >= 0 || name.indexOf('=') >= 0) {
      throw new ShimException("getenv: bad name");
    }
    if (name.getBytes(StandardCharsets.UTF_8).length > MAX_ENV_NAME_BYTES) {
      throw new ShimException("getenv: name exceeds cap");
    }
    return System.getenv(name);
  }

  // ------------------------------------------------------------------
  // POSIX time/clock/stat/directory, process-free (Wave-6 posix-unix legs).
  // ------------------------------------------------------------------
  //
  // Note [Wave-6 POSIX surface]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // The {@code unix}-profile Wave-6 legs ({@code System.Posix.Files},
  // {@code System.Posix.Process}, {@code System.Directory},
  // {@code Data.Time.Clock}) run through this bounded bridge on the JVM:
  // monotonic/wall clocks, file status, sorted directory listing, and
  // the current process id, all over plain JDK APIs (no JNI, no
  // {@code Unsafe}, no native toolchain). The profile is process-free:
  // no spawn/exec/wait entry point exists; {@link #refuseSpawn} is the
  // deterministic refusal for guest code that attempts one. Every entry
  // point fails closed with {@link ShimException} on malformed paths,
  // unknown clocks, missing files, or over-cap listings, so a malformed
  // guest argument can never reach the host lookup.
  //
  // The differential probes print only orderings, booleans, and sizes
  // over pinned fixtures -- never raw timestamps, pids, or absolute
  // paths -- so the native and JVM legs agree byte-identically.
  //
  // Note [Code-point directory order]
  // ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  // {@link #listDirectory} returns names in Unicode code-point order
  // (matching guest {@code Data.List.sort} and Python {@code sorted}),
  // not UTF-16 code-unit order. Java {@code String.compareTo} compares
  // UTF-16 units, so an astral-plane name (lead surrogate {@code
  // 0xD800..0xDBFF} first) sorts before every BMP name at or above the
  // surrogate range -- while the guest compares code points and sorts
  // it after. Concretely, {@code "n-\uE000.txt"} (U+E000) sorts before
  // {@code "n-\uD800\uDC00.txt"} (U+10000) for the guest but after it
  // under {@code Collections.sort}. The bridge therefore sorts by
  // code-point arrays (see {@code #listDirectory}); ASCII-only fixtures
  // agree under either order, so the regression pins an astral pair.

  /** Hard cap on a filesystem path in bytes (fail closed above it). */
  public static final int MAX_PATH_BYTES = 4096;
  /** Hard cap on entries returned by {@link #listDirectory}. */
  public static final int MAX_DIR_ENTRIES = 65536;

  private static void requirePath(String path, String what) {
    if (path == null) {
      throw new ShimException(what + ": null path");
    }
    if (path.isEmpty()) {
      throw new ShimException(what + ": empty path");
    }
    if (path.indexOf('\0') >= 0) {
      throw new ShimException(what + ": embedded NUL");
    }
    if (path.getBytes(StandardCharsets.UTF_8).length > MAX_PATH_BYTES) {
      throw new ShimException(what + ": path exceeds cap");
    }
  }

  /**
   * Wall-clock seconds since the Unix epoch (C {@code time}).
   *
   * @return current epoch seconds, always positive on a sane clock
   */
  public static long wallSeconds() {
    return Instant.now().getEpochSecond();
  }

  /**
   * Monotonic nanoseconds (C {@code clock_gettime(CLOCK_MONOTONIC)}).
   *
   * @return a value comparable only against other samples from this method
   */
  public static long monotonicNanos() {
    return System.nanoTime();
  }

  /**
   * Clock resolution in nanoseconds for a known clock id
   * ({@code "monotonic"} or {@code "realtime"}).
   *
   * @param clockId clock name
   * @return resolution nanos (1 on this bridge)
   */
  public static long clockResolutionNanos(String clockId) {
    if (clockId == null) {
      throw new ShimException("clock: null id");
    }
    if (clockId.equals("monotonic") || clockId.equals("realtime")) {
      return 1L;
    }
    throw new ShimException("clock: unknown clock " + clockId);
  }

  /**
   * Tests whether a path exists (C {@code access(F_OK)} shape).
   *
   * @param path filesystem path
   * @return true when the path exists, false when it is absent
   */
  public static boolean pathExists(String path) {
    requirePath(path, "stat");
    return Files.exists(Path.of(path));
  }

  /**
   * Size in bytes of a regular file (C {@code stat.st_size}).
   *
   * @param path filesystem path
   * @return the file size
   */
  public static long fileSize(String path) {
    requirePath(path, "stat");
    Path p = Path.of(path);
    if (!Files.isRegularFile(p)) {
      throw new ShimException("stat: not a regular file");
    }
    try {
      return Files.size(p);
    } catch (IOException e) {
      throw new ShimException("stat: unreadable (" + e.getMessage() + ")");
    }
  }

  /**
   * Tests whether a path is a directory (C {@code S_ISDIR} shape).
   * Absent paths report false; only malformed paths are refused.
   *
   * @param path filesystem path
   * @return true when the path is a directory
   */
  public static boolean isDirectory(String path) {
    requirePath(path, "stat");
    return Files.isDirectory(Path.of(path));
  }

  /**
   * Sorted entry names of a directory (C {@code readdir} shape, without
   * {@code .} and {@code ..}), in Unicode code-point order to match
   * guest {@code Data.List.sort} (see Note [Code-point directory
   * order]).
   *
   * @param path directory path
   * @return sorted, unmodifiable entry names
   */
  public static List<String> listDirectory(String path) {
    requirePath(path, "readdir");
    Path dir = Path.of(path);
    if (!Files.isDirectory(dir)) {
      throw new ShimException("readdir: not a directory");
    }
    List<String> names = new ArrayList<>();
    try (var stream = Files.list(dir)) {
      var it = stream.iterator();
      while (it.hasNext()) {
        if (names.size() >= MAX_DIR_ENTRIES) {
          throw new ShimException("readdir: too many entries");
        }
        Path entry = it.next();
        Path leaf = entry.getFileName();
        if (leaf == null) {
          throw new ShimException("readdir: bad entry");
        }
        names.add(leaf.toString());
      }
    } catch (IOException e) {
      throw new ShimException("readdir: unreadable (" + e.getMessage() + ")");
    }
    // Code-point order (See Note [Code-point directory order]):
    // UTF-16-unit order would mis-sort astral-plane names against BMP
    // names at or above the surrogate range.
    names.sort((a, b) -> Arrays.compare(
        a.codePoints().toArray(), b.codePoints().toArray()));
    return Collections.unmodifiableList(names);
  }

  /**
   * Current process id (C {@code getpid}).
   *
   * @return the pid, always positive
   */
  public static long currentPid() {
    return ProcessHandle.current().pid();
  }

  /**
   * Deterministic refusal for process spawn attempts
   * ({@code posix_spawn} / {@code exec} shape). The Wave-6 profile is
   * process-free: guest code that attempts to spawn always fails
   * closed here instead of reaching the host.
   *
   * @param argv0 attempted program name (may be null)
   */
  public static void refuseSpawn(String argv0) {
    if (argv0 == null) {
      throw new ShimException("process: spawn refused (process-free profile)");
    }
    throw new ShimException(
        "process: spawn refused (process-free profile): " + argv0);
  }
}
