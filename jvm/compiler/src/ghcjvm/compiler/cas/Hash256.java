// SPDX-License-Identifier: Apache-2.0
package ghcjvm.compiler.cas;

import java.util.Arrays;
import java.util.HexFormat;
import java.util.Objects;
import org.bouncycastle.crypto.digests.Blake3Digest;

/**
 * Immutable 256-bit BLAKE3 digest used as the content address of a canonical
 * MSTG SCC ({@code H_mstg}), an ADT component ({@code H_adt}), or any other
 * canonical byte stream in the {@code cas} package.
 *
 * <p>Ordering is unsigned lexicographic over the 32 bytes so canonical SCC
 * member sorting is declaration-order independent.
 */
public final class Hash256 implements Comparable<Hash256> {
  /** Digest length in bytes (BLAKE3-256). */
  public static final int LEN = 32;

  private final byte[] bytes;

  private Hash256(byte[] bytes) {
    this.bytes = bytes;
  }

  /** Copies exactly 32 bytes. */
  public static Hash256 of(byte[] bytes) {
    Objects.requireNonNull(bytes, "bytes");
    if (bytes.length != LEN) {
      throw new IllegalArgumentException("Hash256 needs 32 bytes, not " + bytes.length);
    }
    return new Hash256(bytes.clone());
  }

  /** Parses 64 lowercase (or uppercase) hex digits. */
  public static Hash256 ofHex(String hex) {
    Objects.requireNonNull(hex, "hex");
    if (hex.length() != 2 * LEN) {
      throw new IllegalArgumentException("Hash256 hex needs 64 digits");
    }
    byte[] raw = HexFormat.of().parseHex(hex);
    if (raw.length != LEN) {
      throw new IllegalArgumentException("Hash256 hex needs 64 digits");
    }
    return new Hash256(raw);
  }

  /** BLAKE3-256 of a single byte string. */
  public static Hash256 hash(byte[] input) {
    Hasher h = newHasher((byte) 0x00);
    h.mixBytes(input);
    return h.digest();
  }

  /** Returns a defensive copy of the 32 digest bytes. */
  public byte[] bytes() {
    return bytes.clone();
  }

  /** Lowercase hex rendering (64 digits). */
  public String toHex() {
    return HexFormat.of().formatHex(bytes);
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

  /** Starts a domain-separated BLAKE3 builder with a single tag byte. */
  public static Hasher newHasher(byte domainTag) {
    return new Hasher(new byte[] {domainTag});
  }

  /** Starts a domain-separated BLAKE3 builder with an ASCII tag. */
  public static Hasher newHasher(String domainTag) {
    Objects.requireNonNull(domainTag, "domainTag");
    byte[] tag = domainTag.getBytes(java.nio.charset.StandardCharsets.US_ASCII);
    if (tag.length == 0 || tag.length > 64) {
      throw new IllegalArgumentException("domain tag must be 1..64 ASCII bytes");
    }
    return new Hasher(tag);
  }

  /**
   * Incremental, domain-separated BLAKE3-256 builder with unambiguous
   * framing: every variable-length field is length-prefixed (unsigned LEB128)
   * and every fixed-width integer is big-endian, so distinct field sequences
   * never collide on the byte stream.
   */
  public static final class Hasher {
    private final Blake3Digest digest;

    private Hasher(byte[] domainTag) {
      digest = new Blake3Digest();
      if (digest.getDigestSize() != LEN) {
        throw new IllegalStateException("BLAKE3 is not 256-bit: " + digest.getDigestSize());
      }
      // Domain separation first: tag length + tag bytes.
      mixLen(domainTag.length);
      digest.update(domainTag, 0, domainTag.length);
    }

    private Hasher(Hasher other) {
      digest = new Blake3Digest(other.digest);
    }

    /** Forks this builder state; the original is unaffected. */
    public Hasher fork() {
      return new Hasher(this);
    }

    /** Mixes one raw tag byte. */
    public Hasher mixByte(int v) {
      digest.update((byte) v);
      return this;
    }

    /** Mixes a 4-byte big-endian integer. */
    public Hasher mixInt(int v) {
      byte[] b = new byte[4];
      b[0] = (byte) (v >>> 24);
      b[1] = (byte) (v >>> 16);
      b[2] = (byte) (v >>> 8);
      b[3] = (byte) v;
      digest.update(b, 0, 4);
      return this;
    }

    /** Mixes an 8-byte big-endian long. */
    public Hasher mixLong(long v) {
      byte[] b = new byte[8];
      b[0] = (byte) (v >>> 56);
      b[1] = (byte) (v >>> 48);
      b[2] = (byte) (v >>> 40);
      b[3] = (byte) (v >>> 32);
      b[4] = (byte) (v >>> 24);
      b[5] = (byte) (v >>> 16);
      b[6] = (byte) (v >>> 8);
      b[7] = (byte) v;
      digest.update(b, 0, 8);
      return this;
    }

    /** Mixes a boolean as one byte ({@code 0}/{@code 1}). */
    public Hasher mixBool(boolean v) {
      digest.update(v ? (byte) 1 : (byte) 0);
      return this;
    }

    /** Mixes a byte array as LEB128 length + raw bytes. */
    public Hasher mixBytes(byte[] v) {
      Objects.requireNonNull(v, "bytes");
      mixLen(v.length);
      digest.update(v, 0, v.length);
      return this;
    }

    /** Mixes a UTF-8 string as LEB128 byte-length + raw bytes. */
    public Hasher mixString(String v) {
      Objects.requireNonNull(v, "string");
      return mixBytes(v.getBytes(java.nio.charset.StandardCharsets.UTF_8));
    }

    /** Mixes another digest as its raw 32 bytes (fixed width, no framing). */
    public Hasher mixHash(Hash256 h) {
      Objects.requireNonNull(h, "hash");
      digest.update(h.bytes, 0, LEN);
      return this;
    }

    private void mixLen(long n) {
      // Unsigned LEB128; terminates for every n >= 0.
      long v = n;
      while ((v & ~0x7FL) != 0L) {
        digest.update((byte) ((v & 0x7F) | 0x80));
        v >>>= 7;
      }
      digest.update((byte) v);
    }

    /** Finalizes and returns the 256-bit digest. */
    public Hash256 digest() {
      byte[] out = new byte[LEN];
      new Blake3Digest(digest).doFinal(out, 0);
      return new Hash256(out);
    }
  }
}
