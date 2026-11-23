// SPDX-License-Identifier: Apache-2.0
package ghcjvm.rts;

import java.nio.ByteOrder;
import java.util.Arrays;

// W34AL: single-pass truncating-to-flooring divMod derivation for BigNatOps.
//
// Keeps BigNatOps hot entrypoints under HotSpot C2's FreqInlineSize budget
// while eliminating input long[] clones, re-division, BigInteger fallbacks,
// and intermediate Con[] array allocations when deriving (div, mod) from a
// cached (quot, rem) pair on the same operands.
final class BigNatFastArithShow {
  private BigNatFastArithShow() {}

  private static final boolean HEAP_WORDS_LE =
      ByteOrder.nativeOrder() == ByteOrder.LITTLE_ENDIAN;

  private static final int INVALID = Integer.MIN_VALUE;

  private static int conSign(Con c) {
    if (c instanceof Con.W1 w) {
      if (c.info == null || c.info.tag != 1) {
        return INVALID;
      }
      return Long.signum(w.w0);
    }
    if (c instanceof Con.R1 r && c.info != null && r.r0 instanceof ByteArray ba) {
      int tag = c.info.tag;
      if (tag != 2 && tag != 3) {
        return INVALID;
      }
      int raw = ba.length();
      if (raw == 0 || (raw & 7) != 0) {
        return INVALID;
      }
      int n = raw >>> 3;
      while (n > 0 && ba.readInt64((n - 1) << 3) == 0L) {
        n--;
      }
      if (n == 0) {
        return INVALID;
      }
      return tag == 2 ? 1 : -1;
    }
    return INVALID;
  }

  private static int conEff(Con c) {
    if (c instanceof Con.W1 w) {
      if (c.info == null || c.info.tag != 1) {
        return -1;
      }
      return w.w0 == 0L ? 0 : 1;
    }
    if (c instanceof Con.R1 r && c.info != null && r.r0 instanceof ByteArray ba) {
      int tag = c.info.tag;
      if (tag != 2 && tag != 3) {
        return -1;
      }
      int raw = ba.length();
      if (raw == 0 || (raw & 7) != 0) {
        return -1;
      }
      int n = raw >>> 3;
      while (n > 0 && ba.readInt64((n - 1) << 3) == 0L) {
        n--;
      }
      return n;
    }
    return -1;
  }

  private static long conLimb(Con c, int i) {
    if (c instanceof Con.W1 w) {
      if (i != 0) {
        return 0L;
      }
      long x = w.w0;
      return x >= 0L ? x : -x;
    }
    ByteArray ba = (ByteArray) ((Con.R1) c).r0;
    int raw = ba.length() >>> 3;
    if (i >= raw) {
      return 0L;
    }
    long[] vw = HEAP_WORDS_LE ? ba.wordsIfUnpinned() : null;
    if (vw != null && i < vw.length) {
      return vw[i];
    }
    return ba.readInt64(i << 3);
  }

  private static Con packExact(Info is, Info ip, Info in, int sign, long[] out, int eff) {
    int e = eff;
    while (e > 0 && out[e - 1] == 0L) {
      e--;
    }
    if (e == 0 || sign == 0) {
      return is == null ? null : BigNatOps.boxIS(null, 0L, is);
    }
    if (e == 1) {
      long m = out[0];
      if (sign > 0) {
        if (m >= 0L) {
          return is == null ? null : BigNatOps.boxIS(null, m, is);
        }
      } else {
        if (m == Long.MIN_VALUE) {
          return is == null ? null : BigNatOps.boxIS(null, Long.MIN_VALUE, is);
        }
        if (m > 0L) {
          return is == null ? null : BigNatOps.boxIS(null, -m, is);
        }
      }
      Info use = sign > 0 ? ip : in;
      if (use == null) {
        return null;
      }
      return new Con.R1(use, ByteArray.wrapWords(new long[] {m}, 8));
    }
    Info use = sign > 0 ? ip : in;
    if (use == null) {
      return null;
    }
    return new Con.R1(use, ByteArray.wrapWords(
        out.length == e ? out : Arrays.copyOf(out, e), e << 3));
  }

  // W34AL: truncating-to-flooring pair derivation without re-dividing,
  // input limb-cloning, or intermediate Con[] wrapper allocation.
  static UnboxedRet.RetRR deriveFloorFromTrunc(Con ca, Con cb, Con q, Con r,
      Info is, Info ip, Info in) {
    if (is == null || ip == null || in == null || q == null || r == null) {
      return null;
    }
    int rs = conSign(r);
    if (rs == INVALID || conSign(q) == INVALID) {
      return null;
    }
    if (rs == 0) {
      return new UnboxedRet.RetRR(q, r);
    }
    int sa = conSign(ca);
    int sb = conSign(cb);
    if (sa == INVALID || sb == INVALID || sa == 0 || sb == 0) {
      return null;
    }
    if (sa == sb) {
      return new UnboxedRet.RetRR(q, r);
    }
    int qn = conEff(q);
    int bn = conEff(cb);
    int rn = conEff(r);
    if (qn < 0 || bn <= 0 || rn <= 0 || bn < rn) {
      return null;
    }
    if (bn == rn) {
      int top = 0;
      for (int i = bn - 1; i >= 0; i--) {
        top = Long.compareUnsigned(conLimb(cb, i), conLimb(r, i));
        if (top != 0) {
          break;
        }
      }
      if (top <= 0) {
        return null;
      }
    }
    long[] qm = new long[qn + 1];
    long carry = 1L;
    for (int i = 0; i < qn; i++) {
      long x = conLimb(q, i);
      long s = x + carry;
      carry = Long.compareUnsigned(s, x) < 0 ? 1L : 0L;
      qm[i] = s;
    }
    qm[qn] = carry;
    Con q2 = packExact(is, ip, in, -1, qm, qn + 1);
    if (q2 == null) {
      return null;
    }
    long[] mm = new long[bn];
    long borrow = 0L;
    for (int i = 0; i < bn; i++) {
      long x = conLimb(cb, i);
      long y = i < rn ? conLimb(r, i) : 0L;
      long d = x - y - borrow;
      borrow = Long.compareUnsigned(x, y) < 0
          || (borrow != 0L && x - y == 0L) ? 1L : 0L;
      mm[i] = d;
    }
    if (borrow != 0L) {
      return null;
    }
    Con m = packExact(is, ip, in, sb, mm, bn);
    if (m == null) {
      return null;
    }
    return new UnboxedRet.RetRR(q2, m);
  }
}
