// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Address profiles (Goal 0011 / W1.14). Native addresses wrap a segment offset;
 * pure addresses are opaque tokens. Cross-profile operations fail closed with a
 * loud REFUSED diagnostic. {@code int2Addr#}/{@code addr2Int#} are UNRESOLVED
 * target-defined edges and are refused rather than silently emulated.
 */
public final class Addr {
  public enum Profile {
    NATIVE,
    PURE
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

  public long asNativeOffset() {
    require(Profile.NATIVE);
    return token;
  }

  public long asPureToken() {
    require(Profile.PURE);
    return token;
  }

  /**
   * {@code plusAddr#}. Same-profile only; native requires a live owner.
   */
  public Addr plus(long bytes) {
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
    requireCompatible(other, "minusAddr#");
    return token - other.token;
  }

  /**
   * {@code remAddr#}: address modulo; same profile rules as {@link #minus}.
   */
  public long rem(long modulus) {
    if (modulus == 0L) {
      throw new IllegalStateException("REFUSED: remAddr# by zero");
    }
    if (profile == Profile.NATIVE) {
      requireOpenOwner();
    }
    return token % modulus;
  }

  /**
   * {@code eqAddr#}. Cross-profile is REFUSED (not a quiet false).
   */
  public boolean eq(Addr other) {
    requireCompatible(other, "eqAddr#");
    return token == other.token;
  }

  /** {@code ltAddr#}. */
  public boolean lt(Addr other) {
    requireCompatible(other, "ltAddr#");
    return token < other.token;
  }

  /** {@code leAddr#}. */
  public boolean le(Addr other) {
    requireCompatible(other, "leAddr#");
    return token <= other.token;
  }

  /** {@code gtAddr#}. */
  public boolean gt(Addr other) {
    requireCompatible(other, "gtAddr#");
    return token > other.token;
  }

  /** {@code geAddr#}. */
  public boolean ge(Addr other) {
    requireCompatible(other, "geAddr#");
    return token >= other.token;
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
    throw new IllegalStateException(
        "REFUSED: addr2Int# is target-defined/UNRESOLVED on jvm-ghc (no silent machine-address emulation)");
  }

  /** Native {@code writeInt8OffAddr#} at {@code this + offset}. */
  public void writeInt8Off(long offset, byte v) {
    require(Profile.NATIVE);
    requireOpenOwner();
    ((NativeSegment) owner).setByte(token + offset, v);
  }

  /** Native {@code readInt8OffAddr#} at {@code this + offset}. */
  public byte readInt8Off(long offset) {
    require(Profile.NATIVE);
    requireOpenOwner();
    return ((NativeSegment) owner).getByte(token + offset);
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
