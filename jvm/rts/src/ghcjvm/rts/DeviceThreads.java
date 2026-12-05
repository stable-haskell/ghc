// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * ADR 0015 allowlist version 3: the {@code ccall unsafe}
 * {@code rtsSupportsBoundThreads} row
 * ({@code HsBool rtsSupportsBoundThreads(void)}).
 *
 * <p>Returns true: this RTS is the threaded profile (the differential oracle
 * is GHC {@code -threaded}, which answers True). A pure function of no
 * arguments, matching the pure Haskell import. Sets no errno. One row covers
 * every importing ghc-internal module; each wrapper label still needs its own
 * census pin before admission.
 */
public final class DeviceThreads {
  private DeviceThreads() {}

  /**
   * True: the threaded profile.
   * B3 Posix-IO (See Note [B3 Posix IO Inline Budget] in {@link PosixFdOps}):
   * anchor: constant-time, allocation-free, errno-free.
   */
  public static boolean boundThreads() {
    return true;
  }
}
