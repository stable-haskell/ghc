#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad w282-s4a: 1-2 limb BigNat mul/quotRem/show zero-temp.

Regression: 2x2 mul staged a 5-slot array then trim-copied in pack;
quotRemSmall 1-2 limb legs staged vn/un/prod/q/r arrays plus trim copies;
quotRemWordInto/QuotWord/QuotRemWord allocated new long[an] then trim-copied
at 2 limbs; eff<=2 decimal rendered decimalSmall4 twice (measure+render).
(+): 1-2 limb mul/quotRem/show match BigInteger oracle on edges+random.
(-): zero divisor declines with registers untouched; zero operands/mags
answer canonical zero/"0"; a<b quotRem answers (0,a). Run after
``make rts-build-fast``."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
BO = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
FS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java"
JAVA = r'''
package ghcjvm.rts;
import java.math.BigInteger;
import java.util.*;
public final class W282S4aCheck {
  static List<String> bad = new ArrayList<>();
  static void ck(boolean c, String n) { System.out.println((c ? "ok " : "FAIL ") + n); if (!c) bad.add(n); }
  static BigInteger mag(long[] le) { BigInteger r = BigInteger.ZERO;
    for (int i = le.length - 1; i >= 0; i--) r = r.shiftLeft(64).add(new BigInteger(1, longBytes(le[i]))); return r; }
  static byte[] longBytes(long u) { byte[] b = new byte[8];
    for (int i = 7; i >= 0; i--) { b[i] = (byte) u; u >>>= 8; } return b; }
  static BigInteger magOf(ByteArray ba) { int n = ba.length() >>> 3; long[] l = new long[n];
    for (int i = 0; i < n; i++) l[i] = ba.readInt64(i << 3); return mag(l); }
  static ByteArray ba(long... le) { return le.length == 0 ? new ByteArray(0) : ByteArray.wrapWords(le.clone(), le.length << 3); }
  static int eff(long[] le) { int n = le.length; while (n > 0 && le[n - 1] == 0L) n--; return n; }
  static String str(byte[] b) { return new String(b, java.nio.charset.StandardCharsets.US_ASCII); }
  public static void main(String[] x) {
    Fiber f = new Fiber(1L << 20, 1024, false);
    long e19m1 = 0x8AC7230489E7FFFFL, e19 = 0x8AC7230489E80000L;
    long[][] v2 = {{0, 0}, {1, 0}, {3, 0}, {-1L, 0}, {e19m1, 0}, {e19, 0}, {0, 1}, {5, 7}, {-1L, -1L}, {0x8000000000000000L, 0x8000000000000000L}};
    List<long[]> cases = new ArrayList<>(Arrays.asList(v2));
    Random rnd = new Random(42L);
    for (int i = 0; i < 120; i++) cases.add(new long[] {rnd.nextLong(), rnd.nextLong()});
    boolean mulOk = true, qrOk = true, qwOk = true, decOk = true, singleOk = true;
    for (long[] a : cases) for (long[] b : cases) {
      BigInteger A = mag(a), B = mag(b);
      if (BigNatOps.bigNatMul(f, ba(a), ba(b))) mulOk &= magOf((ByteArray) f.r[0]).equals(A.multiply(B));
      int un = eff(a), vn = eff(b);
      if (vn > 0 && un <= 2 && vn <= 2) {
        long[][] qr = BigNatOps.quotRemSmall(a[0], un > 1 ? a[1] : 0L, 0L, 0L, un, b[0], vn > 1 ? b[1] : 0L, 0L, 0L, vn);
        qrOk &= qr != null && mag(qr[0]).equals(A.divide(B)) && mag(qr[1]).equals(A.remainder(B));
      }
      if (eff(a) == 2 && eff(b) == 1) {
        BigNatOps.bigNatQuotRem(f, ba(a), ba(b));
        qwOk &= magOf((ByteArray) f.r[0]).equals(A.divide(B)) && magOf((ByteArray) f.r[1]).equals(A.remainder(B));
        BigNatOps.bigNatQuotRemWord(f, ba(a), b[0]);
        qwOk &= magOf((ByteArray) f.r[0]).equals(A.divide(B)) && Long.toUnsignedString(f.w[0]).equals(A.remainder(B).toString());
        BigNatOps.bigNatQuotWord(f, ba(a), b[0]);
        qwOk &= magOf((ByteArray) f.r[0]).equals(A.divide(B));
      }
    }
    for (long[] a : cases) {
      int e = eff(a); if (e == 0 || e > 2) continue;
      long[] m = e == 1 ? new long[] {a[0]} : a;
      decOk &= str(BigNatOps.decimalBytesFromEff(m, e)).equals(mag(a).toString());
      String want = Long.toUnsignedString(a[0]);
      singleOk &= str(BigNatFastArithShow.decimalBytesSingleUnsigned(a[0], false)).equals(want);
      singleOk &= str(BigNatFastArithShow.decimalBytesSingleUnsigned(a[0], true)).equals(a[0] == 0L ? "0" : "-" + want);
    }
    ck(mulOk, "plus 1-2 limb mul vs BigInteger");
    ck(qrOk, "plus quotRemSmall 1-2 limb vs BigInteger");
    ck(qwOk, "plus quot-word 2-limb legs vs BigInteger");
    ck(decOk, "plus eff<=2 decimal vs BigInteger");
    ck(singleOk, "plus singleUnsigned pair render");
    // (-): zero divisor declines, registers untouched (word + pair entries).
    Object keep = f.r[0];
    ck(!BigNatOps.bigNatQuotWord(f, ba(1L, 2L), 0L) && f.r[0] == keep, "minus quotWord zero divisor declines");
    ck(!BigNatOps.bigNatQuotRemWord(f, ba(1L, 2L), 0L) && f.r[0] == keep, "minus quotRemWord zero divisor declines");
    BigNatOps.bigNatMul(f, ba(), ba(5L));
    ck(((ByteArray) f.r[0]).length() == 0, "minus mul zero operand canonical zero");
    ck(str(BigNatOps.decimalBytesFromEff(new long[] {0L}, 1)).equals("0"), "minus decimal zero mag");
    ck(str(BigNatFastArithShow.decimalBytesSingleUnsigned(0L, true)).equals("0"), "minus singleUnsigned zero");
    long[][] qr = BigNatOps.quotRemSmall(5L, 0L, 0L, 0L, 1, 7L, 9L, 0L, 0L, 2);
    ck(mag(qr[0]).equals(BigInteger.ZERO) && mag(qr[1]).equals(BigInteger.valueOf(5L)), "minus quotRemSmall a<b");
    ck(str(BigNatOps.decimalBytesFromEff(new long[] {-1L, -1L}, 2)).equals("340282366920938463463374607431768211455"), "regression 2^128-1 decimal");
    System.out.println(bad.isEmpty() ? "ALL OK" : "FAILURES " + bad);
    if (!bad.isEmpty()) System.exit(1);
  }
}
'''
class W282S4a(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS / "ghcjvm/rts/BigNatOps.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w282-s4a-")
        cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W282S4aCheck.java"
        src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS])
    def test_regression_shape(self) -> None:
        bo, fs = BO.read_text(), FS.read_text()
        self.assertIn("mul22Into(f,", bo); self.assertGreaterEqual(bo.count("quotRemSmall12"), 2)
        self.assertGreaterEqual(bo.count("decimalBytesSmall12"), 3)
        self.assertIn("% 100", fs)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_negative(self) -> None:
        p = subprocess.run([shutil.which("java") or "java", "-cp", f"{self.cp}{os.pathsep}{RTS}", "ghcjvm.rts.W282S4aCheck"],
                           capture_output=True, text=True, timeout=300, cwd=str(ROOT))
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn("ALL OK", p.stdout)
if __name__ == "__main__":
    unittest.main()
