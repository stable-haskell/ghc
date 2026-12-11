#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad for w281-s4a bignum:arith/show perf (BigNatOps/IntegerFastOps/Word64Ops).
Regression: Karatsuba copyOfRange hi halves, sqrLimbs double addShifted128,
D&C show ArrayList/per-block byte[]/copy/wrappers, division twice.
Positive (+): BigInteger parity for range Karatsuba/schoolbook, doubled
squares, D&C show 128..256 limbs, single-word division, digit ladder.
Negative (-): zero sides empty, zero divisors decline, registers untouched.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
OPS, FAST, W64 = (ROOT / "jvm/rts/src/ghcjvm/rts" / n for n in ("BigNatOps.java", "IntegerFastOps.java", "Word64Ops.java"))
_OUT: dict[str, str] = {}
JAVA = r"""
package ghcjvm.rts;
import java.math.BigInteger; import java.nio.charset.StandardCharsets;
import java.util.Arrays; import java.util.Random;
public final class W281Probe {
  static int bad;
  static void ck(boolean c, String n) { if (!c) { bad++; System.out.println("FAIL " + n); } }
  static long[] lim(BigInteger x) {
    if (x.signum() == 0) return new long[0];
    long[] t = new long[(x.bitLength() + 63) / 64];
    for (int i = 0; i < t.length; i++) { t[i] = x.longValue(); x = x.shiftRight(64); } return t;
  }
  static BigInteger val(long[] a) {
    BigInteger r = BigInteger.ZERO;
    for (int i = a.length - 1; i >= 0; i--) r = r.shiftLeft(64).add(new BigInteger(Long.toUnsignedString(a[i]))); return r;
  }
  static void eq(long[] g, BigInteger w, String n) { ck(g != null && val(g).equals(w), n); }
  static ByteArray ba(long... ls) {
    ByteArray b = new ByteArray(ls.length << 3);
    for (int i = 0; i < ls.length; i++) b.writeInt64(i << 3, ls[i]); return b;
  }
  static Info info(int tag) { return new Info(null, 0, 0, "T", 1, 0, 1, 0, tag, new byte[0]); }
  static BigInteger conVal(Object o, Info ipI) {
    if (o instanceof Con.W1 w) return BigInteger.valueOf(w.w0);
    BigInteger m = BigNatOps.toBigInteger((ByteArray) ((Con.R1) o).r0);
    return ((Con.R1) o).info == ipI ? m : m.negate();
  }
  static long[] rnd(Random r, int n, boolean sparse) {
    long[] a = new long[n];
    for (int i = 0; i < n; i++) a[i] = sparse && (i & 1) == 0 ? 0L : r.nextLong();
    if (a[n - 1] == 0L) a[n - 1] = 1L; return a;
  }
  public static void main(String[] z) throws Exception {
    Random rnd = new Random(281281);
    for (int n : new int[] {1, 2, 5, 16, 31}) for (boolean sp : new boolean[] {false, true}) {
      long[] a = rnd(rnd, n, sp); if (n > 2) Arrays.fill(a, -1L);
      long[] fz = a.clone();
      eq(BigNatOps.sqrLimbs(a, a.length), val(a).multiply(val(a)), "sqr" + n + sp);
      ck(Arrays.equals(a, fz), "sqr-frozen" + n);
    }
    long[] sp1 = new long[31]; sp1[0] = -1L; sp1[30] = -1L; sp1[15] = 1L << 63;
    eq(BigNatOps.sqrLimbs(sp1, 31), val(sp1).multiply(val(sp1)), "sqr-sparse31");
    eq(BigNatOps.sqrLimbs(new long[0], 0), BigInteger.ZERO, "sqr-zero");
    for (int[] sz : new int[][] {{32, 32}, {63, 32}, {40, 17}, {33, 33}, {63, 63}, {32, 2}}) {
      long[] a = rnd(rnd, sz[0], false), b = rnd(rnd, sz[1], sz[0] % 2 == 0);
      long[] af = a.clone(), bf = b.clone();
      eq(BigNatOps.mulLimbs(a, a.length, b, b.length), val(a).multiply(val(b)), "mul" + sz[0] + "x" + sz[1]);
      ck(Arrays.equals(a, af) && Arrays.equals(b, bf), "mul-frozen");
    }
    long[] oa = new long[43], ob = new long[38]; Arrays.fill(oa, 777L); Arrays.fill(ob, -99L);
    long[] ia = rnd(rnd, 40, false), ib = rnd(rnd, 35, true);
    System.arraycopy(ia, 0, oa, 3, 40); System.arraycopy(ib, 0, ob, 3, 35);
    long[] oaf = oa.clone(), obf = ob.clone();
    eq(BigNatOps.mulLimbsRange(oa, 3, 40, ob, 3, 35), val(ia).multiply(val(ib)), "mul-range");
    eq(BigNatOps.mulLimbsSchoolbookRange(oa, 3, 40, ob, 3, 35), val(ia).multiply(val(ib)), "sb-range");
    ck(Arrays.equals(oa, oaf) && Arrays.equals(ob, obf), "range-frozen");
    eq(BigNatOps.mulLimbs(new long[0], 0, ia, ia.length), BigInteger.ZERO, "mul-zero");
    for (int n : new int[] {128, 129, 192, 256}) {
      long[] a = rnd(rnd, n, n == 192);
      ck(new String(BigNatOps.decimalBytesFromMag(a), StandardCharsets.US_ASCII).equals(val(a).toString()), "dc-show" + n);
      ck(BigNatOps.decimalStringFromMag(a).equals(val(a).toString()), "dc-str" + n);
    }
    for (BigInteger v : new BigInteger[] {BigInteger.TEN.pow(2500), BigInteger.TEN.pow(4000),
        BigInteger.ONE.shiftLeft(8192).subtract(BigInteger.ONE)}) {
      ck(new String(BigNatOps.decimalBytesFromMag(lim(v)), StandardCharsets.US_ASCII).equals(v.toString()), "dc-pow10");
    }
    Fiber f = new Fiber(1L << 20, 1024, false);
    Info isI = info(1), ipI = info(2), inI = info(3);
    for (long[] c : new long[][] {{-7, 2}, {7, -2}, {-7, -2}, {Long.MIN_VALUE, -1}, {Long.MIN_VALUE, 3}, {0, 5}, {5, Long.MIN_VALUE}}) {
      for (int pair = 0; pair < 2; pair++) {
        boolean ok = IntegerFastOps.evalPairToScratch(f, pair, new Con.W1(isI, c[0]), new Con.W1(isI, c[1]), isI, ipI, inI);
        BigInteger x = BigInteger.valueOf(c[0]), y = BigInteger.valueOf(c[1]);
        BigInteger[] qr = x.divideAndRemainder(y); BigInteger q = qr[0], r = qr[1];
        if (pair == 1 && r.signum() != 0 && ((r.signum() < 0) != (y.signum() < 0))) { q = q.subtract(BigInteger.ONE); r = r.add(y); }
        ck(ok && conVal(f.r[0], ipI).equals(q) && conVal(f.r[1], ipI).equals(r), "pair" + pair + ":" + c[0] + "/" + c[1]);
      }
      Con q1 = IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.QUOT, new Con.W1(isI, c[0]), new Con.W1(isI, c[1]), isI, ipI, inI);
      ck(q1 != null && conVal(q1, ipI).equals(BigInteger.valueOf(c[0]).divide(BigInteger.valueOf(c[1]))), "quot:" + c[0]);
      ck(IntegerFastOps.evalPairIS(f, 0, c[0], c[1], isI, ipI, inI), "pairIS:" + c[0]);
    }
    ck(IntegerFastOps.evalPairToScratch(f, 0, new Con.R1(ipI, ba(-1L)), new Con.W1(isI, 10L), isI, ipI, inI)
        && conVal(f.r[0], ipI).equals(new BigInteger("1844674407370955161"))
        && conVal(f.r[1], ipI).equals(BigInteger.valueOf(5)), "pair-wide1");
    for (long v : new long[] {0, 1, 9, 10, 99, 100, 9999, 10000, Long.MAX_VALUE, -1L, -1000000000000000000L}) {
      String s = Long.toUnsignedString(v);
      byte[] buf = new byte[s.length() + 2];
      int end = Word64Ops.formatUnsigned64(v, buf, 1);
      ck(Word64Ops.decimalDigitsUnsigned64(v) == s.length()
          && end == s.length() + 1
          && new String(buf, 1, s.length(), StandardCharsets.US_ASCII).equals(s), "digits" + v);
    }
    Object keep = new Object(); f.r[0] = keep; f.r[1] = keep;
    ck(!IntegerFastOps.evalPairIS(f, 0, 5L, 0L, isI, ipI, inI) && f.r[0] == keep && f.r[1] == keep, "pairIS-div0");
    ck(!IntegerFastOps.evalPairToScratch(f, 0, new Con.W1(isI, 5L), new Con.W1(isI, 0L), isI, ipI, inI) && f.r[0] == keep && f.r[1] == keep, "pair-div0");
    ck(IntegerFastOps.evalBinaryOrNull(f, IntegerFastOps.QUOT, new Con.W1(isI, 5L), new Con.W1(isI, 0L), isI, ipI, inI) == null, "quot-div0");
    System.out.println(bad == 0 ? "ALL OK" : bad + " FAILURES"); if (bad != 0) System.exit(1);
  }
}
"""
def _probe() -> str:
    if "out" in _OUT: return _OUT["out"]
    cp = ROOT / ".build/jvm/rts"
    if not (cp / "ghcjvm/rts/BigNatOps.class").is_file(): raise AssertionError("run make rts-build-fast first")
    java = shutil.which("java") or str(Path(os.environ.get("JAVA_HOME", "")) / "bin/java")
    tmp = Path(tempfile.mkdtemp(prefix="w281-"))
    try:
        d = tmp / "ghcjvm/rts"; d.mkdir(parents=True)
        src = d / "W281Probe.java"; src.write_text(JAVA, encoding="utf-8")
        classes = cached_javac([src], classpath=[cp])
        p = subprocess.run([java, "-cp", str(classes) + ":" + str(cp), "ghcjvm.rts.W281Probe"], cwd=ROOT, capture_output=True, timeout=300, check=False)
        out = p.stdout.decode() + p.stderr.decode()
        if p.returncode != 0: raise AssertionError("probe rc=%d %s" % (p.returncode, out[-3000:]))
    finally: shutil.rmtree(tmp, ignore_errors=True)
    _OUT["out"] = out; return out
class W281Files(unittest.TestCase):
    def test_regression_pins(self) -> None:
        t, fa, w = OPS.read_text(), FAST.read_text(), W64.read_text()
        for n in ("mulLimbsKaratsubaRange", "addShifted128Doubled", "DC_CHUNKS", "decimalFixedBlockInto"):
            self.assertIn(n, t)
        self.assertNotIn("Arrays.copyOfRange(a, aLoN, alen)", t)
        self.assertNotIn("Long.remainderUnsigned(ua, ub)", fa)
        self.assertIn("ua - qmag * ub", fa); self.assertIn("10000000000L", w)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive(self) -> None: self.assertIn("ALL OK", _probe())
    def test_negative(self) -> None: self.assertIn("ALL OK", _probe())
if __name__ == "__main__": unittest.main()
