// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Address profiles (Goal 0011 / W1.14). Native addresses wrap a segment offset;
 * pure addresses are opaque tokens. Cross-profile operations fail closed with a
 * loud REFUSED diagnostic. {@code int2Addr#}/{@code addr2Int#} are UNRESOLVED
 * target-defined edges and are refused rather than silently emulated.
 *
 * <p>GHC lowers Addr compares and {@code remAddr#} as unsigned word ops
 * ({@code mo_wordULt}/{@code URem}); this class matches that contract via
 * {@link Long#compareUnsigned} / {@link Long#remainderUnsigned}. Native
 * {@code remAddr#} uses the absolute FFM address, not the segment offset
 * (alignPtr / modulus above base alignment).
 */
public final class Addr {
  public enum Profile {
    NATIVE,
    PURE,
    /**
     * Immutable static bytes (H0 / H1). Top-level and expression-level string
     * literals, and {@code TrNameS} {@code Addr#} fields, point here. Not a
     * machine address: arithmetic and {@code eqAddr#} are refused.
     * {@code indexCharOffAddr#} is not this profile.
     */
    STATIC
  }

  public final Profile profile;
  public final long token; // pure identity or native offset
  public final Object owner; // NativeSegment or null for pure

  private Addr(Profile profile, long token, Object owner) {
    this.profile = profile;
    this.token = token;
    this.owner = owner;
  }

  public static Addr pure(long token) {
    return new Addr(Profile.PURE, token, null);
  }

  public static Addr nativeAddr(NativeSegment seg, long offset) {
    if (seg == null || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: nativeAddr on closed or null segment");
    }
    return new Addr(Profile.NATIVE, offset, seg);
  }

  /** GHC {@code nullAddr#} — pure zero token (not a native null). */
  public static Addr nullAddr() {
    return pure(0L);
  }

  /**
   * A static {@code Addr#} over an immutable copy of {@code payload}.
   * The bytes are the string literal (or other static region), not a native
   * mapping and not a pure token.
   */
  public static Addr staticBytes(byte[] payload) {
    byte[] copy = payload == null ? new byte[0] : payload.clone();
    return new Addr(Profile.STATIC, 0L, copy);
  }

  /** A copy of the static payload. Refuses a native or pure address. */
  public byte[] staticPayload() {
    if (profile != Profile.STATIC) {
      throw new IllegalStateException("REFUSED: staticPayload on " + profile + " Addr");
    }
    return ((byte[]) owner).clone();
  }

  public long asNativeOffset() {
    refuseIfStatic("asNativeOffset");
    require(Profile.NATIVE);
    return token;
  }

  public long asPureToken() {
    refuseIfStatic("asPureToken");
    require(Profile.PURE);
    return token;
  }

  /**
   * Machine word for unsigned Addr ops: pure token, or native absolute address
   * ({@code segment.address() + offset}).
   */
  long wordBits() {
    refuseIfStatic("wordBits");
    if (profile == Profile.NATIVE) {
      requireOpenOwner();
      return ((NativeSegment) owner).baseAddress() + token;
    }
    return token;
  }

  /**
   * {@code plusAddr#}. Same-profile only; native requires a live owner.
   */
  public Addr plus(long bytes) {
    refuseIfStatic("plusAddr#");
    if (profile == Profile.NATIVE) {
      requireOpenOwner();
      return new Addr(Profile.NATIVE, token + bytes, owner);
    }
    return new Addr(Profile.PURE, token + bytes, null);
  }

  /**
   * {@code minusAddr#}. Same profile and (for native) same owner; otherwise REFUSED.
   */
  public long minus(Addr other) {
    refuseIfStatic("minusAddr#");
    requireCompatible(other, "minusAddr#");
    return token - other.token;
  }

  /**
   * {@code remAddr#}: unsigned address modulo (GHC {@code mo_wordURem}). Native
   * uses the absolute address, not the segment offset.
   */
  public long rem(long modulus) {
    refuseIfStatic("remAddr#");
    if (modulus == 0L) {
      throw new IllegalStateException("REFUSED: remAddr# by zero");
    }
    if (profile == Profile.NATIVE) {
      requireOpenOwner();
    }
    return Long.remainderUnsigned(wordBits(), modulus);
  }

  /**
   * {@code eqAddr#}. Cross-profile is REFUSED (target-defined; nullAddr# is PURE).
   * Distinct native owners compare absolute addresses (GHC: usually {@code 0#}).
   */
  public boolean eq(Addr other) {
    if (profile == Profile.STATIC || (other != null && other.profile == Profile.STATIC)) {
      throw new IllegalStateException("REFUSED: eqAddr# on a static Addr# byte region");
    }
    if (other == null) {
      throw new IllegalStateException("REFUSED: eqAddr# with null Addr");
    }
    if (profile != other.profile) {
      throw new IllegalStateException(
          "REFUSED: eqAddr# cross-profile: " + profile + " vs " + other.profile);
    }
    if (profile == Profile.NATIVE) {
      requireOpenOwner();
      if (!(other.owner instanceof NativeSegment oseg) || oseg.isClosed()) {
        throw new IllegalStateException("REFUSED: eqAddr# other owner closed or missing");
      }
      // GHC eqAddr#: compare machine words; cross-segment → 0# unless aliases.
      return wordBits() == other.wordBits();
    }
    return token == other.token;
  }

  /** {@code ltAddr#} (unsigned). */
  public boolean lt(Addr other) {
    refuseIfStatic("ltAddr#");
    requireCompatible(other, "ltAddr#");
    return Long.compareUnsigned(wordBits(), other.wordBits()) < 0;
  }

  /** {@code leAddr#} (unsigned). */
  public boolean le(Addr other) {
    refuseIfStatic("leAddr#");
    requireCompatible(other, "leAddr#");
    return Long.compareUnsigned(wordBits(), other.wordBits()) <= 0;
  }

  /** {@code gtAddr#} (unsigned). */
  public boolean gt(Addr other) {
    refuseIfStatic("gtAddr#");
    requireCompatible(other, "gtAddr#");
    return Long.compareUnsigned(wordBits(), other.wordBits()) > 0;
  }

  /** {@code geAddr#} (unsigned). */
  public boolean ge(Addr other) {
    refuseIfStatic("geAddr#");
    requireCompatible(other, "geAddr#");
    return Long.compareUnsigned(wordBits(), other.wordBits()) >= 0;
  }

  /**
   * Target-defined / UNRESOLVED: refuse rather than invent a machine pointer.
   * See COMPATIBILITY-CONTRACT §2 target-defined (pure-profile Addr# numeric
   * conversion) and Goal 0003/0004 interface maps.
   */
  public static Addr fromInt(long ignored) {
    throw new IllegalStateException(
        "REFUSED: int2Addr# is target-defined/UNRESOLVED on jvm-ghc (no silent machine-address emulation)");
  }

  /**
   * Target-defined / UNRESOLVED: refuse rather than expose a host pointer bit
   * pattern as Haskell {@code Int#}.
   */
  public long toInt() {
    refuseIfStatic("addr2Int#");
    throw new IllegalStateException(
        "REFUSED: addr2Int# is target-defined/UNRESOLVED on jvm-ghc (no silent machine-address emulation)");
  }

  /** Native {@code writeInt8OffAddr#} at {@code this + offset}. */
  public void writeInt8Off(long offset, byte v) {
    refuseIfStatic("writeInt8OffAddr#");
    require(Profile.NATIVE);
    requireOpenOwner();
    ((NativeSegment) owner).setByte(token + offset, v);
  }

  /** Native {@code readInt8OffAddr#} at {@code this + offset}. */
  public byte readInt8Off(long offset) {
    refuseIfStatic("readInt8OffAddr#");
    require(Profile.NATIVE);
    requireOpenOwner();
    return ((NativeSegment) owner).getByte(token + offset);
  }

  private void refuseIfStatic(String op) {
    if (profile == Profile.STATIC) {
      throw new IllegalStateException("REFUSED: " + op + " on a static Addr# byte region");
    }
  }

  private void require(Profile want) {
    if (profile != want) {
      throw new IllegalStateException(
          "REFUSED: wrong-profile Addr op: have " + profile + " want " + want);
    }
  }

  private void requireOpenOwner() {
    if (!(owner instanceof NativeSegment seg) || seg.isClosed()) {
      throw new IllegalStateException("REFUSED: native Addr owner closed or missing");
    }
  }

  private void requireCompatible(Addr other, String op) {
    if (other == null) {
      throw new IllegalStateException("REFUSED: " + op + " with null Addr");
    }
    if (profile != other.profile) {
      throw new IllegalStateException(
          "REFUSED: " + op + " cross-profile: " + profile + " vs " + other.profile);
    }
    if (profile == Profile.NATIVE) {
      requireOpenOwner();
      if (owner != other.owner) {
        throw new IllegalStateException(
            "REFUSED: " + op + " across distinct NativeSegment owners");
      }
    }
  }
}
