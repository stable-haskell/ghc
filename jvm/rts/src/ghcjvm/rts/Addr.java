// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * Address profiles (Goal 0011). Native addresses wrap a segment offset; pure
 * addresses are opaque tokens. Cross-profile operations fail closed.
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
      throw new IllegalStateException("closed segment");
    }
    return new Addr(Profile.NATIVE, offset, seg);
  }

  public long asNativeOffset() {
    require(Profile.NATIVE);
    return token;
  }

  public long asPureToken() {
    require(Profile.PURE);
    return token;
  }

  private void require(Profile want) {
    if (profile != want) {
      throw new IllegalStateException("wrong-profile: have " + profile + " want " + want);
    }
  }
}
