// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * ADR 0015 allowlist version 3: the ghc-internal {@code ccall unsafe}
 * {@code localeEncoding} row ({@code const char *localeEncoding(void)}).
 *
 * <p>Returns the NUL-terminated ASCII bytes of {@code UTF-8}. The pinned
 * oracle answers UTF-8 on this profile under every tested locale environment
 * (C.UTF-8, C, POSIX, en_US.UTF-8, unset, en_SG.ISO8859-1, en_US.US-ASCII),
 * including genuinely installed non-UTF-8 locales, because this libiconv
 * build answers UTF-8 unconditionally on Darwin. A locale-name parser would
 * diverge from the oracle here, so v3 does not parse. Re-measure per
 * INV-COMP-003 profile: on a profile whose oracle varies, this row must grow
 * a decision procedure. Never {@code java.nio.charset}. Sets no errno.
 *
 * <p>Decoding refusals (w188-04): {@link #decodeCodeset} strictly validates
 * an incoming NUL-terminated codeset before any consumer decodes with it.
 * Malformed inputs (null, empty, unterminated, embedded NUL, non-ASCII)
 * and well-formed but unsupported names refuse loudly instead of decoding
 * under a misread codeset; on this profile only {@code UTF-8} is
 * supported, matching the oracle above. The validator builds the name by
 * hand from validated ASCII bytes (still never {@code java.nio.charset})
 * and sets no errno.
 */
public final class DeviceLocale {
  private DeviceLocale() {}

  /** {@code UTF-8} plus the C string terminator. */
  private static final byte[] UTF8_NUL = new byte[] {'U', 'T', 'F', '-', '8', 0};

  /**
   * A fresh copy of the NUL-terminated codeset name.
   * B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link PosixFdOps}):
   * anchor: the six-byte clone is the whole entry (no probe, no errno).
   */
  public static byte[] encodingBytes() {
    return UTF8_NUL.clone();
  }

  /**
   * Strictly decode a NUL-terminated codeset name (w188-04).
   *
   * @param cstring the candidate codeset bytes, NUL-terminated
   * @return the codeset name ({@code "UTF-8"}: the only supported codeset
   *     on this profile)
   * @throws IllegalStateException with a {@code REFUSED} diagnostic when
   *     the input is null, empty, not NUL-terminated, has an empty name,
   *     carries an embedded NUL, holds a non-ASCII byte, or names an
   *     unsupported codeset. Sets no errno on any path.
   */
  public static String decodeCodeset(byte[] cstring) {
    String got = decodeName(cstring, "locale codeset");
    if (!"UTF-8".equals(got)) {
      throw refuseCodeset("unsupported locale codeset " + clippedName(got));
    }
    return got;
  }

  /**
   * Strictly decode a NUL-terminated <em>handle</em> encoding name (w276-s3b):
   * the same shape validation as {@link #decodeCodeset}, but the supported
   * set is the {@code hSetEncoding} family (UTF-8/UTF-16/UTF-16LE/UTF-16BE/
   * ISO-8859-1/US-ASCII plus, since W302, CP936 and CP1251 for
   * {@code encoding004}; aliases canonicalised, any {@code //mode} suffix
   * validated by {@link IconvOps#parseEncoding}). The locale row above stays
   * UTF-8-only: a locale codeset is not a handle encoding. Sets no errno.
   *
   * @return the canonical codeset name (mode suffix dropped)
   */
  public static String decodeHandleEncoding(byte[] cstring) {
    String got = decodeName(cstring, "handle encoding");
    try {
      return IconvOps.parseEncoding(got).codeset();
    } catch (IllegalStateException e) {
      throw refuseCodeset("unsupported handle encoding " + clippedName(got));
    }
  }

  /** Shared NUL/ASCII validation; {@code what} prefixes every diagnostic. */
  private static String decodeName(byte[] cstring, String what) {
    if (cstring == null) {
      throw refuseCodeset(what + " is null");
    }
    if (cstring.length == 0) {
      throw refuseCodeset(what + " is empty");
    }
    if (cstring[cstring.length - 1] != 0) {
      throw refuseCodeset(what + " is not NUL-terminated");
    }
    if (cstring.length == 1) {
      throw refuseCodeset(what + " name is empty");
    }
    for (int i = 0; i < cstring.length - 1; i++) {
      byte b = cstring[i];
      if (b == 0) {
        throw refuseCodeset(what + " has embedded NUL at index " + i);
      }
      if ((b & 0x80) != 0) {
        throw refuseCodeset(what + " byte 0x" + hexByte(b)
            + " at index " + i + " is not ASCII");
      }
    }
    // All bytes are validated ASCII: a hand widen is exact (no decoder,
    // no replacement, still never java.nio.charset).
    char[] name = new char[cstring.length - 1];
    for (int i = 0; i < name.length; i++) {
      name[i] = (char) (cstring[i] & 0x7F);
    }
    return new String(name);
  }

  /** Two lowercase hex digits for one byte value. */
  private static String hexByte(byte b) {
    char[] hex = "0123456789abcdef".toCharArray();
    int v = b & 0xFF;
    return new String(new char[] {hex[v >>> 4], hex[v & 0xF]});
  }

  /**
   * The refusal rendering of a well-formed but unsupported name: ASCII by
   * construction, clipped so a hostile long name cannot bloat the log.
   */
  private static String clippedName(String name) {
    if (name.length() <= 32) {
      return "'" + name + "'";
    }
    return "'" + name.substring(0, 32) + "...'";
  }

  /** Cold decoding-refusal constructor (kept off the clone entry path). */
  private static IllegalStateException refuseCodeset(String why) {
    return new IllegalStateException("REFUSED: " + why);
  }
}
