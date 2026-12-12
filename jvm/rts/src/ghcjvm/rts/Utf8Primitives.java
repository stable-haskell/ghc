// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

/**
 * {@code bytestring_is_valid_utf8} (pinned bytestring-0.12.2.0,
 * {@code cbits/is-valid-utf8.c}; {@code Data/ByteString/Internal/Type.hs}
 * imports it as {@code cIsValidUtf8BA}/{@code cIsValidUtf8} over
 * {@code ByteArray#} and {@code Ptr Word8} with a {@code CSize} length).
 *
 * <p>Exact entry: {@link #isValidUtf8(Object, long)}. The carrier must be a
 * genuine {@link Addr} or a genuine {@link ByteArray}; {@code len} counts
 * bytes from the carrier origin (the {@code Addr} token for addresses, byte
 * 0 for byte arrays), exactly as the C length counts from the pointer /
 * array base. Only two verdicts may cross the C ABI,
 * {@code 1} valid, {@code 0} well-bounded span holding malformed UTF-8
 * (stray continuation, overlong form, UTF-16 surrogate half, code point
 * above U+10FFFF, truncated sequence). Invalid spans raise an exception (null or other
 * carrier, negative or over-long {@code len}, out-of-span base, closed or
 * pure/managed address) — fail closed, never a guessed verdict and never
 * a read outside the proven span.
 *
 * <p>Addr carriers delegate to the existing proven lane
 * {@link AddrCopyOps#isValidUtf8Addr} (STATIC {@code byte[]} owners and
 * open NATIVE segments, subtraction-form bounds, reachability fence on the
 * address). ByteArray carriers run the same scalar sequence table as the
 * C fallback ({@code is_valid_utf8_fallback}): lead {@code C2..DF} takes
 * one continuation, {@code E0} requires second byte {@code A0..BF},
 * {@code E1..EC}/{@code EE..EF} take {@code 80..BF}, {@code ED} requires
 * {@code 80..9F} (no surrogates), {@code F0} requires {@code 90..BF},
 * {@code F1..F3} take {@code 80..BF}, {@code F4} requires {@code 80..8F}
 * (cap U+10FFFF); every later byte must be {@code 80..BF}, and a sequence
 * cut by {@code len} is invalid. Zero length over a genuine, in-span
 * carrier is valid ({@code 1}), matching the C early return; an exotic
 * carrier refuses even at zero length. The operand is reachability-fenced
 * across the reads so the backing owner cannot be reclaimed mid-scan.
 */
public final class Utf8Primitives {
  private Utf8Primitives() {}

  // A negative refusal sentinel from the optional RTS fast path must
  // never cross the C interface, where nonzero means valid UTF-8.
  public static int isValidUtf8(Object carrier, long len) {
    try {
      if (carrier instanceof Addr) {
        int verdict = AddrCopyOps.isValidUtf8Addr(carrier, len);
        if (verdict == 0 || verdict == 1) {
          return verdict;
        }
      } else if (carrier instanceof ByteArray ba && len >= 0 && len <= ba.length()) {
        return validate(ba, (int) len);
      }
      throw new IllegalArgumentException("REFUSED: invalid UTF-8 input carrier or span");
    } finally {
      java.lang.ref.Reference.reachabilityFence(carrier);
    }
  }

  /** Scalar C-fallback table over {@code ba[0, n)}; caller proved n in span. */
  private static int validate(ByteArray ba, int n) {
    int i = 0;
    while (i < n) {
      int b0 = ba.readInt8(i) & 0xFF;
      if (b0 < 0x80) {
        i++;
        continue;
      }
      int need;
      int lo = 0x80;
      int hi = 0xBF;
      if (b0 >= 0xC2 && b0 <= 0xDF) {
        need = 1;
      } else if (b0 == 0xE0) {
        need = 2;
        lo = 0xA0;
      } else if ((b0 >= 0xE1 && b0 <= 0xEC) || b0 == 0xEE || b0 == 0xEF) {
        need = 2;
      } else if (b0 == 0xED) {
        need = 2;
        hi = 0x9F;
      } else if (b0 == 0xF0) {
        need = 3;
        lo = 0x90;
      } else if (b0 >= 0xF1 && b0 <= 0xF3) {
        need = 3;
      } else if (b0 == 0xF4) {
        need = 3;
        hi = 0x8F;
      } else {
        return 0;
      }
      if (need > n - 1 - i) {
        return 0;
      }
      int b1 = ba.readInt8(i + 1) & 0xFF;
      if (b1 < lo || b1 > hi) {
        return 0;
      }
      for (int k = 2; k <= need; k++) {
        int bk = ba.readInt8(i + k) & 0xFF;
        if (bk < 0x80 || bk > 0xBF) {
          return 0;
        }
      }
      i += need + 1;
    }
    return 1;
  }
}
