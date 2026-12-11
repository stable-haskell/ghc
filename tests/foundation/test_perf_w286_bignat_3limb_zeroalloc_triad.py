#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad w286-e04: 3-limb BigNat add/mul/quotRem/show zero-temp.

Regression: 3x3 mul rode mul44 (long[9] staging + pack trim-copy),
mulLimbsSchoolbookRange <=3 shapes staged acc[alen+blen], quotRemSmall
un==3 staged vn/un/prod/q arrays plus trim copies, and eff==3 decimal
rode decimalBytesBase / the decimalSmall4 measure+render double pass.
(+): 1-3 limb add/mul/sqr/quotRem/show match the BigInteger oracle on
edges + seeded random. (-): quotRemSmall3 zero/ragged-top divisor
declines null; mul by zero and decimal of zero answer canonical
zero/"0"; a<b quotRem answers (0,a). Run after ``make rts-build-fast``."""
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
public final class W286E04Check {
  static List<String> bad = new ArrayList<>();
  static void ck(boolean c, String n) { System.out.println((c ? "ok " : "FAIL ") + n); if (!c) bad.add(n); }
  static BigInteger mag(long[] le) { BigInteger r = BigInteger.ZERO;
    for (int i = le.length - 1; i >= 0; i--) r = r.shiftLeft(64).add(new BigInteger(Long.toUnsignedString(le[i]))); return r; }
  static BigInteger magOf(ByteArray ba) { int n = ba.length() >>> 3; long[] l = new long[n];
    for (int i = 0; i < n; i++) l[i] = ba.readInt64(i << 3); return mag(l); }
  static ByteArray ba(long... le) { ByteArray b = new ByteArray(le.length << 3);
    for (int i = 0; i < le.length; i++) b.writeInt64(i << 3, le[i]); return b; }
  static int eff(long[] le) { int n = le.length; while (n > 0 && le[n - 1] == 0L) n--; return n; }
  static long at(long[] le, int i) { return i < le.length ? le[i] : 0L; }
  static String str(byte[] b) { return b == null ? "<null>" : new String(b, java.nio.charset.StandardCharsets.US_ASCII); }
  static Info info(int tag) { return new Info(null, 0, 0, "T", 1, 0, 1, 0, tag, new byte[0]); }
  public static void main(String[] x) {
    Fiber f = new Fiber(1L << 20, 1024, false);
    long e19 = 0x8AC7230489E80000L;
    long[][] v3 = {{0,0,0},{1,0,0},{-1L,0,0},{5,7,0},{-1L,-1L,-1L},{0,-1L,3},{e19,0,1},
      {0x8000000000000000L,0x8000000000000000L,0x8000000000000000L},{9,0,Long.MIN_VALUE}};
    List<long[]> cases = new ArrayList<>(Arrays.asList(v3));
    Random rnd = new Random(286L);
    for (int i = 0; i < 90; i++) cases.add(new long[] {rnd.nextLong(), rnd.nextLong(), rnd.nextLong()});
    boolean addOk = true, mulOk = true, sqrOk = true, sbOk = true, qrOk = true, decOk = true;
    for (long[] a : cases) for (long[] b : cases) {
      BigInteger A = mag(a), B = mag(b);
      BigNatOps.bigNatAdd(f, ba(a), ba(b)); addOk &= magOf((ByteArray) f.r[0]).equals(A.add(B));
      if (BigNatOps.bigNatMul(f, ba(a), ba(b))) mulOk &= magOf((ByteArray) f.r[0]).equals(A.multiply(B));
      int un = eff(a), vn = eff(b);
      if (un >= 1 && un <= 3 && vn >= 1 && vn <= 3) {
        long[][] qr = BigNatOps.quotRemSmall(at(a,0),at(a,1),at(a,2),0L,un,at(b,0),at(b,1),at(b,2),0L,vn);
        qrOk &= qr != null && mag(qr[0]).equals(A.divide(B)) && mag(qr[1]).equals(A.remainder(B));
        long[] sb = BigNatOps.mulLimbsSchoolbookRange(a, 0, un, b, 0, vn);
        sbOk &= mag(sb).equals(A.multiply(B));
      }
      if (un == 3 && vn >= 2 && vn <= 3) {
        BigNatOps.bigNatQuotRem(f, ba(a), ba(b));
        qrOk &= magOf((ByteArray) f.r[0]).equals(A.divide(B)) && magOf((ByteArray) f.r[1]).equals(A.remainder(B));
      }
    }
    for (long[] a : cases) {
      int e = eff(a);
      if (e == 3) {
        BigNatOps.bigNatSqr(f, ba(a)); sqrOk &= magOf((ByteArray) f.r[0]).equals(mag(a).multiply(mag(a)));
        decOk &= str(BigNatOps.decimalBytesFromEff(a, 3)).equals(mag(a).toString());
        decOk &= str(BigNatOps.integerToStringBytes(new Con.R1(info(2), ba(a)))).equals(mag(a).toString());
        decOk &= str(BigNatOps.integerToStringBytes(new Con.R1(info(3), ba(a)))).equals("-" + mag(a));
        decOk &= BigNatOps.integerShowLength(new Con.R1(info(2), ba(a))) == mag(a).toString().length();
      }
    }
    ck(addOk, "plus 3-limb add vs BigInteger");
    ck(mulOk, "plus 3x3 mul vs BigInteger");
    ck(sqrOk, "plus 3-limb sqr vs BigInteger");
    ck(sbOk, "plus schoolbookRange <=3 vs BigInteger");
    ck(qrOk, "plus quotRemSmall/bigNatQuotRem 3-limb vs BigInteger");
    ck(decOk, "plus eff==3 decimal/show/length vs BigInteger");
    // (-): zero/ragged divisors decline, zero shapes canonical.
    ck(BigNatOps.quotRemSmall(5L,6L,7L,0L,3, 0L,0L,0L,0L,1) == null, "minus quotRemSmall3 div0 word");
    ck(BigNatOps.quotRemSmall(5L,6L,7L,0L,3, 1L,0L,0L,0L,3) == null, "minus quotRemSmall3 ragged top");
    ck(BigNatFastArithShow.quotRemSmall3(5L,6L,7L,3, 0L,0L,0L,1) == null, "minus Fast quotRemSmall3 div0");
    BigNatOps.bigNatMul(f, ba(1L,2L,3L), ba());
    ck(((ByteArray) f.r[0]).length() == 0, "minus mul zero operand canonical zero");
    ck(str(BigNatOps.decimalBytesFromEff(new long[] {0L,0L,0L}, 3)).equals("0"), "minus decimal zero mag3");
    long[][] qr = BigNatOps.quotRemSmall(5L,0L,0L,0L,1, 7L,9L,11L,0L,3);
    ck(mag(qr[0]).equals(BigInteger.ZERO) && mag(qr[1]).equals(BigInteger.valueOf(5L)), "minus quotRemSmall a<b");
    ck(mag(BigNatOps.mulLimbsSchoolbookRange(new long[] {0L,0L,0L}, 0, 3, new long[] {7L}, 0, 1)).equals(BigInteger.ZERO), "minus schoolbook zero");
    ck(str(BigNatOps.decimalBytesFromEff(new long[] {-1L,-1L,-1L}, 3)).equals(mag(new long[] {-1L,-1L,-1L}).toString()), "regression 2^192-1 decimal");
    System.out.println(bad.isEmpty() ? "ALL OK" : "FAILURES " + bad);
    if (!bad.isEmpty()) System.exit(1);
  }
}
'''
class W286E04(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS / "ghcjvm/rts/BigNatOps.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w286-e04-")
        cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W286E04Check.java"
        src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS])
    def test_regression_shape(self) -> None:
        bo, fs = BO.read_text(), FS.read_text()
        self.assertIn("static long[] mul33(", fs)
        self.assertIn("quotRemSmall3(", fs)
        self.assertIn("BigNatFastArithShow.mul33(", bo)
        self.assertIn("BigNatFastArithShow.quotRemSmall3(", bo)
        self.assertGreaterEqual(bo.count("decimalBytesSmall123"), 3)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_negative(self) -> None:
        p = subprocess.run([shutil.which("java") or "java", "-cp", f"{self.cp}{os.pathsep}{RTS}", "ghcjvm.rts.W286E04Check"],
                           capture_output=True, text=True, timeout=300, cwd=str(ROOT))
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn("ALL OK", p.stdout)
if __name__ == "__main__":
    unittest.main()
