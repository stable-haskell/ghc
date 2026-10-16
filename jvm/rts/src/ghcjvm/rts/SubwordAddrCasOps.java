// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * 8/16-bit native {@code Addr#} CAS over aligned 32-bit covers.
 *
 * <p>Shape mirrors {@link NarrowAddrCasOps}: NATIVE-only lanes, closed-owner
 * and read-only refusals, absolute-alignment checks, full-cover lifted-cell
 * intersection refusal, and unsigned witnesses. The envelope-backed gate
 * (Goal 0024 narrow-Addr gate) replaced the held tail limit: exact 1/2-byte
 * owners and {@code size % 4} remainder tails are positive acceptance with
 * neighbor/padding preservation, while unpadded raw borrows keep the cover
 * refusal. Inputs truncate to the low 8/16 bits; witnesses zero-extend
 * (Word8#/Word16#).
 *
 * <p>Both entry points delegate to {@link NarrowAddrCasOps}, the single
 * gated implementation shared with the compiler family emitters; there is
 * exactly one narrow-CAS path, never a forked copy.
 */
public final class SubwordAddrCasOps {
  private SubwordAddrCasOps() {}

  /** One narrow 8-bit CAS; the returned witness is unsigned. */
  public static long casWord8(Addr address, long expected, long update) {
    return NarrowAddrCasOps.casWord8(address, expected, update);
  }

  /** One narrow 16-bit CAS; the returned witness is unsigned. */
  public static long casWord16(Addr address, long expected, long update) {
    return NarrowAddrCasOps.casWord16(address, expected, update);
  }
}
