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
}
