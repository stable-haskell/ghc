// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.cas;

import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.Arrays;
import java.util.HexFormat;
import java.util.Objects;

/**
 * Immutable 256-bit SHA-256 digest used as the content address of a canonical
 * MSTG SCC ({@code H_mstg}), an ADT component ({@code H_adt}), or any other
 * canonical byte stream in the {@code cas} package.
 *
 * <p>The digest runs over the JDK {@link MessageDigest} {@code "SHA-256"}
 * provider (hardware-accelerated on Apple Silicon ARMv8 SHA2, zero external
 * JARs), so {@code jvm/compiler} builds without BouncyCastle on its
 * classpath.
 *
 * <p>Ordering is unsigned lexicographic over the 32 bytes so canonical SCC
 * member sorting is declaration-order independent.
 *
 * <p>Note [B3 CAS Hash Inline Budget]
 * See Note [B3 CAS Hash Inline Budget] in MstgSccHasher, TyConHasher,
 * CasStore, CasCondyEmitter, CasHotEvalWorker, SccAddress, and
 * SymbolSidecar: the per-node SHA-256 / SCC hashing and CAS condy emission
 * paths must not allocate per node. Every domain tag is pre-encoded once
 * as a shared ASCII constant (no per-hasher {@code getBytes} or
 * {@code clone}); the {@link MessageDigest} is a thread-local reused across
 * all digests; variable-length fields frame through the reusable builder
 * buffer. All byte streams stay byte-identical to the pre-B3 layout and
 * every store read still re-verifies (fail-closed), so this note only
 * removes allocations, never bytes.
 */
public final class Hash256 implements Comparable<Hash256> {
  /** Digest length in bytes (SHA-256). */
  public static final int LEN = 32;

  private final byte[] bytes;

  private Hash256(byte[] bytes) {
    this.bytes = bytes;
  }

  /** Shared formatter: {@code HexFormat.of()} is stateless, so one instance serves all. */
  static final HexFormat HEX = HexFormat.of();

  /** Single zero domain tag shared by {@link #hash} (the builder copies it, never retains). */
  private static final byte[] TAG_SINGLE_ZERO = new byte[] {0x00};

  /** Pre-encoded {@code CAS-CC-v1} domain tag (See Note [B3 CAS Hash Inline Budget]). */
  private static final byte[] TAG_CC = ascii("CAS-CC-v1");

  private static byte[] ascii(String tag) {
    return tag.getBytes(java.nio.charset.StandardCharsets.US_ASCII);
  }

  /** Copies exactly 32 bytes. */
  public static Hash256 of(byte[] bytes) {
    Objects.requireNonNull(bytes, "bytes");
    if (bytes.length != LEN) {
      throw new IllegalArgumentException("Hash256 needs 32 bytes, not " + bytes.length);
    }
    return new Hash256(bytes.clone());
  }

  /**
   * Adopts a fresh 32-byte array without copying (package-private hot-path
   * helper; the caller must pass an array it never touches again).
   */
  static Hash256 adopt(byte[] bytes) {
    Objects.requireNonNull(bytes, "bytes");
    if (bytes.length != LEN) {
      throw new IllegalArgumentException("Hash256 needs 32 bytes, not " + bytes.length);
    }
    return new Hash256(bytes);
  }

  /** Parses 64 lowercase (or uppercase) hex digits. */
  public static Hash256 ofHex(String hex) {
    Objects.requireNonNull(hex, "hex");
    if (hex.length() != 2 * LEN) {
      throw new IllegalArgumentException("Hash256 hex needs 64 digits");
    }
    byte[] raw = HEX.parseHex(hex);
    if (raw.length != LEN) {
      throw new IllegalArgumentException("Hash256 hex needs 64 digits");
    }
    return new Hash256(raw);
  }

  /** Domain-tagged SHA-256 of a single byte string (tag {@code 0x00}). */
  public static Hash256 hash(byte[] input) {
    // Shared tag constant: no per-call single-byte array.
    Hasher h = new Hasher(TAG_SINGLE_ZERO);
    h.mixBytes(input);
    return h.digest();
  }

  /** Plain SHA-256 of a byte string with no domain separation. */
  public static Hash256 hashRaw(byte[] input) {
    Objects.requireNonNull(input, "input");
    return new Hash256(sha256(input, 0, input.length));
  }

  /**
   * 64-bit cost-center id for {@code (unit, module, binderKey, H_mstg)}:
   * big-endian {@code long} of the first 8 digest bytes of the domain-tagged
   * SHA-256, normalized so it is never zero. Two &alpha;-identical top-level
   * definitions in the same module have distinct {@code binderKey}s, so they
   * hash to distinct ids even when they share {@code H_mstg}.
   */
  public static long hash64(String unit, String module, String binderKey, Hash256 hMstg) {
    Objects.requireNonNull(binderKey, "binderKey");
    Objects.requireNonNull(hMstg, "hMstg");
    // Pre-encoded tag: no per-call String.getBytes (See Note [B3 CAS Hash Inline Budget]).
    Hasher h = newHasher(TAG_CC);
    h.mixString(unit == null ? "" : unit);
    h.mixString(module == null ? "" : module);
    h.mixString(binderKey);
    h.mixHash(hMstg);
    byte[] d = h.digest().bytes;
    long id =
        ((d[0] & 0xFFL) << 56)
            | ((d[1] & 0xFFL) << 48)
            | ((d[2] & 0xFFL) << 40)
            | ((d[3] & 0xFFL) << 32)
            | ((d[4] & 0xFFL) << 24)
            | ((d[5] & 0xFFL) << 16)
            | ((d[6] & 0xFFL) << 8)
            | (d[7] & 0xFFL);
    return id == 0L ? 1L : id;
  }

  /** Returns a defensive copy of the 32 digest bytes. */
  public byte[] bytes() {
    return bytes.clone();
  }

  /**
   * The live 32 digest bytes without copying (package-private hot-path helper
   * for pre-hash lists that only read the array; the wrapper must not escape
   * while the array is shared). See Note [B3 CAS Hash Inline Budget].
   */
  byte[] bytesNoCopy() {
    return bytes;
  }

  /** Lowercase hex rendering (64 digits). */
  public String toHex() {
    return HEX.formatHex(bytes);
  }

  /**
   * Truncated 64-bit cost-center id: big-endian {@code long} of the first 8
   * digest bytes, normalized so it is never zero ({@code 0L -> 1L}).
   */
  public long truncatedCostCenterId() {
    long id =
        ((bytes[0] & 0xFFL) << 56)
            | ((bytes[1] & 0xFFL) << 48)
            | ((bytes[2] & 0xFFL) << 40)
            | ((bytes[3] & 0xFFL) << 32)
            | ((bytes[4] & 0xFFL) << 24)
            | ((bytes[5] & 0xFFL) << 16)
            | ((bytes[6] & 0xFFL) << 8)
            | (bytes[7] & 0xFFL);
    return id == 0L ? 1L : id;
  }

  @Override
  public int compareTo(Hash256 o) {
    return Arrays.compareUnsigned(bytes, o.bytes);
  }

  @Override
  public boolean equals(Object o) {
    return o instanceof Hash256 h && Arrays.equals(bytes, h.bytes);
  }

  @Override
  public int hashCode() {
    return Arrays.hashCode(bytes);
  }

  @Override
  public String toString() {
    return toHex();
  }

  /** Starts a domain-separated SHA-256 builder with a single tag byte. */
  public static Hasher newHasher(byte domainTag) {
    return new Hasher(new byte[] {domainTag});
  }

  /** Starts a domain-separated SHA-256 builder with an ASCII tag. */
  public static Hasher newHasher(String domainTag) {
    Objects.requireNonNull(domainTag, "domainTag");
    byte[] tag = domainTag.getBytes(java.nio.charset.StandardCharsets.US_ASCII);
    if (tag.length == 0 || tag.length > 64) {
      throw new IllegalArgumentException("domain tag must be 1..64 ASCII bytes");
    }
    return new Hasher(tag);
  }

  private static final ThreadLocal<MessageDigest> SHA256_DIGEST =
      ThreadLocal.withInitial(
          () -> {
            try {
              return MessageDigest.getInstance("SHA-256");
            } catch (NoSuchAlgorithmException e) {
              throw new IllegalStateException("JDK lacks SHA-256", e);
            }
          });

  /**
   * Starts a domain-separated SHA-256 builder over pre-encoded ASCII tag
   * bytes. The array is copied into the builder buffer immediately and never
   * retained, so shared tag constants need no per-call {@code clone}
   * (See Note [B3 CAS Hash Inline Budget]).
   */
  public static Hasher newHasher(byte[] asciiDomainTag) {
    Objects.requireNonNull(asciiDomainTag, "asciiDomainTag");
    return new Hasher(asciiDomainTag);
  }

  private static byte[] sha256(byte[] input, int off, int len) {
    MessageDigest md = SHA256_DIGEST.get();
    md.reset();
    md.update(input, off, len);
    return md.digest();
  }

  /**
   * Incremental, domain-separated SHA-256 builder with unambiguous framing:
   * every variable-length field is length-prefixed (unsigned LEB128) and
   * every fixed-width integer is big-endian, so distinct field sequences
   * never collide on the byte stream.
   *
   * <p>The builder buffers the exact domain-tagged byte stream; {@link
   * #byteStream()} exposes that stream so callers can persist canonical
   * bytes whose plain SHA-256 ({@link #hashRaw}) is the content address.
   */
  public static final class Hasher {
    // Plain growable byte buffer: ByteArrayOutputStream's synchronized
    // methods and per-byte bounds checks were a hot-spot sample source.
    // Layout and growth are identical in effect (initial 64, doubling).
    private byte[] buf;
    private int count;

    private Hasher(byte[] domainTag) {
      buf = new byte[64];
      // Domain separation first: tag length + tag bytes.
      mixLen(domainTag.length);
      writeBytes(domainTag, 0, domainTag.length);
    }

    private Hasher(Hasher other) {
      buf = Arrays.copyOf(other.buf, Math.max(64, other.count + 16));
      count = other.count;
    }

    /** Forks this builder state; the original is unaffected. */
    public Hasher fork() {
      return new Hasher(this);
    }

    private void ensure(int need) {
      if (count + need > buf.length) {
        int next = buf.length * 2;
        if (next < count + need) {
          next = count + need;
        }
        buf = Arrays.copyOf(buf, next);
      }
    }

    private void writeBytes(byte[] src, int off, int len) {
      ensure(len);
      System.arraycopy(src, off, buf, count, len);
      count += len;
    }

    /** Mixes one raw tag byte. */
    public Hasher mixByte(int v) {
      ensure(1);
      buf[count++] = (byte) v;
      return this;
    }

    /** Mixes a 4-byte big-endian integer. */
    public Hasher mixInt(int v) {
      ensure(4);
      buf[count] = (byte) (v >>> 24);
      buf[count + 1] = (byte) (v >>> 16);
      buf[count + 2] = (byte) (v >>> 8);
      buf[count + 3] = (byte) v;
      count += 4;
      return this;
    }

    /** Mixes an 8-byte big-endian long. */
    public Hasher mixLong(long v) {
      ensure(8);
      buf[count] = (byte) (v >>> 56);
      buf[count + 1] = (byte) (v >>> 48);
      buf[count + 2] = (byte) (v >>> 40);
      buf[count + 3] = (byte) (v >>> 32);
      buf[count + 4] = (byte) (v >>> 24);
      buf[count + 5] = (byte) (v >>> 16);
      buf[count + 6] = (byte) (v >>> 8);
      buf[count + 7] = (byte) v;
      count += 8;
      return this;
    }

    /** Mixes a boolean as one byte ({@code 0}/{@code 1}). */
    public Hasher mixBool(boolean v) {
      ensure(1);
      buf[count++] = (byte) (v ? 1 : 0);
      return this;
    }

    /** Mixes a byte array as LEB128 length + raw bytes. */
    public Hasher mixBytes(byte[] v) {
      Objects.requireNonNull(v, "bytes");
      mixLen(v.length);
      writeBytes(v, 0, v.length);
      return this;
    }

    /** Mixes a UTF-8 string as LEB128 byte-length + raw bytes. */
    public Hasher mixString(String v) {
      Objects.requireNonNull(v, "string");
      int n = v.length();
      // ASCII fast path (the overwhelmingly common case: identifiers, rep
      // names, ticks, tags): single scan validates, then length-prefix plus
      // a direct copy with no Charset lookup and no temporary array.
      // Non-ASCII falls back to the exact previous behavior.
      for (int i = 0; i < n; i++) {
        if (v.charAt(i) >= 0x80) {
          return mixBytes(v.getBytes(java.nio.charset.StandardCharsets.UTF_8));
        }
      }
      mixLen(n);
      ensure(n);
      for (int i = 0; i < n; i++) {
        buf[count++] = (byte) v.charAt(i);
      }
      return this;
    }

    /**
     * Mixes a US-ASCII string as LEB128 byte-length + raw bytes, without the
     * temporary array of {@code mixBytes(s.getBytes(US_ASCII))}. Pure-ASCII
     * input (representation names, the overwhelmingly common case) copies
     * straight into the builder buffer; non-ASCII input falls back to the
     * exact previous {@code US_ASCII} encoding (unmappable chars become
     * {@code '?'}), so the byte stream is identical either way (see Note
     * [B3 CAS Hash Inline Budget]).
     */
    public Hasher mixAscii(String v) {
      Objects.requireNonNull(v, "string");
      int n = v.length();
      boolean ascii = true;
      for (int i = 0; i < n; i++) {
        if (v.charAt(i) >= 0x80) {
          ascii = false;
          break;
        }
      }
      if (!ascii) {
        return mixBytes(v.getBytes(java.nio.charset.StandardCharsets.US_ASCII));
      }
      mixLen(n);
      ensure(n);
      for (int i = 0; i < n; i++) {
        buf[count++] = (byte) v.charAt(i);
      }
      return this;
    }

    /** Mixes another digest as its raw 32 bytes (fixed width, no framing). */
    public Hasher mixHash(Hash256 h) {
      Objects.requireNonNull(h, "hash");
      writeBytes(h.bytes, 0, LEN);
      return this;
    }

    private void mixLen(long n) {
      // Unsigned LEB128; terminates for every n >= 0.
      ensure(10);
      long v = n;
      while ((v & ~0x7FL) != 0L) {
        buf[count++] = (byte) ((v & 0x7F) | 0x80);
        v >>>= 7;
      }
      buf[count++] = (byte) v;
    }

    /** Returns a copy of the exact domain-tagged byte stream hashed. */
    public byte[] byteStream() {
      return Arrays.copyOf(buf, count);
    }

    /** Finalizes and returns the 256-bit digest. */
    public Hash256 digest() {
      return new Hash256(digestBytes());
    }

    /**
     * Finalizes and returns the fresh 32-byte digest array directly, without
     * the defensive copy of {@link #digest()}{@code .bytes()}. The caller
     * takes ownership: the array is newly allocated and never shared.
     */
    byte[] digestBytes() {
      return sha256(buf, 0, count);
    }
  }
}
