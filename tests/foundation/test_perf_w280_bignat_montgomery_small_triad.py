#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad for w280-s4b 1-2 limb Montgomery/GCD/show scalar lanes.
Regression: 2-limb odd powMod staged quotRemMag R^2 + padLimbs copies;
gcdPair staged u/v arrays + 3-limb shlPair + trimming copyOf; 2-limb
decimalBytesFromEff rented ShowScratch work copy + chunk vector;
IntegerFastOps 2-limb gcd declined to the cloning BigNatOps chain.
Positive (+): BigInteger-oracle parity over deterministic pseudo-random
128-bit moduli/bases/exponents (powModLimbs, mulModLimbs incl. operands
>= m), gcdPair/Word64Ops.gcdWord128/evalGcdOrNull 2-limb shapes,
decimalBytesFromEff 1-2 limb incl. 10^19/2^64-1/2^128-1, Word64Ops
mulMod/powMod/format word lanes; inputs frozen.
Negative (-): zero modulus throws fail-closed in word lanes; gcd(0,0)
answers length 0 without crashing; zero base/operands answer empty.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
IFAST = ROOT / "jvm/rts/src/ghcjvm/rts/IntegerFastOps.java"
W64 = ROOT / "jvm/rts/src/ghcjvm/rts/Word64Ops.java"
_OUT: dict[str, str] = {}
JAVA = r"""
package ghcjvm.rts;
import java.math.BigInteger; import java.nio.charset.StandardCharsets; import java.util.Arrays;
public final class W280Probe {
  static int bad; static long rng = 0x9E3779B97F4A7C15L;
  static void ck(boolean c, String n) { if (!c) { bad++; System.out.println("FAIL " + n); } }
  static long nx() { rng = rng * 6364136223846793005L + 1442695040888963407L; return rng; }
  static BigInteger mag(long[] m, int n) { BigInteger r = BigInteger.ZERO;
    for (int i = n - 1; i >= 0; i--) r = r.shiftLeft(64).add(new BigInteger(Long.toUnsignedString(m[i]))); return r; }
  static BigInteger pair(long hi, long lo) { return mag(new long[] {lo, hi}, 2); }
  static long[] limbs(BigInteger v) { long[] o = new long[4]; BigInteger m = BigInteger.ONE.shiftLeft(64);
    for (int i = 0; i < 4 && v.signum() != 0; i++) { BigInteger[] q = v.divideAndRemainder(m); o[i] = q[1].longValue(); v = q[0]; } return o; }
  static ByteArray ba(long... ls) { ByteArray b = new ByteArray(ls.length << 3);
    for (int i = 0; i < ls.length; i++) b.writeInt64(i << 3, ls[i]); return b; }
  static BigInteger val(ByteArray b) { BigInteger r = BigInteger.ZERO;
    for (int i = BigNatOps.nLimbs(b) - 1; i >= 0; i--) r = r.shiftLeft(64).add(new BigInteger(Long.toUnsignedString(b.readInt64(i << 3)))); return r; }
  static BigInteger dec(Con c) { return c instanceof Con.W1 w ? BigInteger.valueOf(w.w0) : val((ByteArray) ((Con.R1) c).r0); }
  static Info info(int tag) { return new Info(null, 0, 0, "T", 1, 0, 1, 0, tag, new byte[0]); }
  public static void main(String[] z) throws Exception {
    Fiber f = new Fiber(1L << 20, 1024, false);
    Info isI = info(2), ipI = info(3), inI = info(4);
    // {%PLUS%} scalar 2-limb Montgomery powMod + mulMod vs BigInteger (random odd m).
    for (int k = 0; k < 160; k++) {
      long m1 = nx() | 1L << 62, m0 = nx() | 1L;
      long[] m = {m0, m1}; BigInteger mv = pair(m1, m0);
      long[] b = {nx(), nx()}, e = {nx(), nx() | 1L << 61};
      long[] r = BigNatOps.powModLimbs(b, 2, e, 2, m, 2);
      ck(r != null && mag(r, r.length).equals(mag(b, 2).modPow(mag(e, 2), mv)), "powmod2-" + k);
      long[] a1 = {nx(), nx()}, b1 = {nx(), nx()};
      long[] mm = BigNatOps.mulModLimbs(a1, 2, b1, 2, m, 2);
      ck(mag(mm, mm.length).equals(mag(a1, 2).multiply(mag(b1, 2)).mod(mv)), "mulmod2-" + k);
    }
    // {%PLUS%} gcdPair / gcdWord128 / evalGcdOrNull 2-limb vs BigInteger.
    BigInteger i64 = BigInteger.ONE.shiftLeft(64);
    BigInteger[][] gp = {{i64.pow(2).subtract(BigInteger.ONE), i64.subtract(BigInteger.ONE)},
      {BigInteger.valueOf(6).multiply(i64), BigInteger.valueOf(35).multiply(i64)},
      {BigInteger.ZERO, i64.pow(2).subtract(BigInteger.ONE)}, {i64.add(BigInteger.ONE), BigInteger.valueOf(97)}};
    for (int k = 0; k < gp.length; k++) {
      long[] a = limbs(gp[k][0]), b = limbs(gp[k][1]);
      long[] gr = BigNatOps.gcdPair(a[1], a[0], b[1], b[0]);
      ck(mag(gr, gr.length).equals(gp[k][0].gcd(gp[k][1])), "gcdpair" + k);
      ck(val(Word64Ops.gcdWord128(a[1], a[0], b[1], b[0])).equals(gp[k][0].gcd(gp[k][1])), "gcd128w" + k);
      Object ca = gp[k][0].signum() == 0 ? new Con.W1(isI, 0L)
          : new Con.R1(ipI, ba(Arrays.copyOf(a, Math.max(1, (gp[k][0].bitLength() + 63) / 64))));
      Object cb = new Con.R1(ipI, ba(Arrays.copyOf(b, Math.max(1, (gp[k][1].bitLength() + 63) / 64))));
      Con g = IntegerFastOps.evalGcdOrNull(f, ca, cb, isI, ipI, inI);
      ck(g != null && dec(g).equals(gp[k][0].gcd(gp[k][1])), "gcdnull" + k);
    }
    Con gneg = IntegerFastOps.evalGcdOrNull(f, new Con.R1(inI, ba(18L, 12L)), new Con.R1(ipI, ba(30L, 18L)), isI, ipI, inI);
    ck(gneg != null && dec(gneg).equals(mag(new long[] {18L, 12L}, 2).gcd(mag(new long[] {30L, 18L}, 2))), "gcdneg");
    // {%PLUS%} 1-2 limb decimal bytes + Word64Ops word lanes vs BigInteger.
    BigInteger[] sv = {BigInteger.ZERO, BigInteger.valueOf(9), new BigInteger("10000000000000000000"),
      i64.subtract(BigInteger.ONE), i64, i64.pow(2).subtract(BigInteger.ONE), i64.pow(2).add(BigInteger.valueOf(12345))};
    for (BigInteger v : sv) {
      long[] ls = limbs(v); int n = Math.max(0, (v.bitLength() + 63) / 64);
      byte[] got = BigNatOps.decimalBytesFromEff(ls, n);
      ck(new String(got, StandardCharsets.US_ASCII).equals(v.toString()), "dec:" + v);
    }
    for (int k = 0; k < 40; k++) {
      long x = nx(), y = nx(), mm = nx() | 1L;
      BigInteger xv = new BigInteger(Long.toUnsignedString(x)), yv = new BigInteger(Long.toUnsignedString(y));
      BigInteger mv = new BigInteger(Long.toUnsignedString(mm));
      ck(new BigInteger(Long.toUnsignedString(Word64Ops.mulModWord64(x, y, mm))).equals(xv.multiply(yv).mod(mv)), "mulw" + k);
      ck(new BigInteger(Long.toUnsignedString(Word64Ops.powModWord64(x, y >>> 32, mm))).equals(xv.modPow(BigInteger.valueOf(y >>> 32), mv)), "poww" + k);
      ck(Word64Ops.gcdWord64(x, y) == 0L || new BigInteger(Long.toUnsignedString(Word64Ops.gcdWord64(x, y))).equals(xv.gcd(yv)), "gcdw" + k);
      byte[] buf = new byte[24]; int end = Word64Ops.formatUnsigned64(x, buf, 2);
      ck(end - 2 == Word64Ops.decimalDigitsUnsigned64(x) && new String(buf, 2, end - 2, StandardCharsets.US_ASCII).equals(xv.toString()), "fmtw" + k);
    }
    // {%MINUS%} refusals fail closed; zero shapes answer canonical empties.
    boolean threw = false;
    try { Word64Ops.mulModWord64(3L, 5L, 0L); } catch (ArithmeticException e) { threw = true; }
    ck(threw, "mulmod0");
    threw = false;
    try { Word64Ops.powModWord64(3L, 5L, 0L); } catch (ArithmeticException e) { threw = true; }
    ck(threw, "powmod0");
    long[] out = new long[2];
    ck(BigNatOps.gcd128Into(0L, 0L, 0L, 0L, out) == 0, "gcd00");
    ck(BigNatOps.powModLimbs(new long[] {0L}, 1, new long[] {5L}, 1, new long[] {7L}, 1).length == 0, "powbase0");
    ck(BigNatOps.mulModLimbs(new long[] {0L}, 1, new long[] {9L}, 1, new long[] {7L, 3L}, 2).length == 0, "mulzero");
    ck(new String(BigNatOps.decimalBytesFromEff(new long[] {9L}, 0), StandardCharsets.US_ASCII).equals("0"), "dec0");
    System.out.println(bad == 0 ? "ALL OK" : bad + " FAILURES");
    if (bad != 0) System.exit(1);
  }
}
"""
def _probe() -> str:
    if "out" in _OUT: return _OUT["out"]
    cp = ROOT / ".build/jvm/rts"
    if not (cp / "ghcjvm/rts/BigNatOps.class").is_file():
        raise AssertionError("missing built RTS; run make rts-build-fast first")
    java = shutil.which("java") or str(Path(os.environ.get("JAVA_HOME", "")) / "bin/java")
    tmp = Path(tempfile.mkdtemp(prefix="w280-"))
    try:
        d = tmp / "ghcjvm/rts"; d.mkdir(parents=True)
        src = d / "W280Probe.java"; src.write_text(JAVA, encoding="utf-8")
        classes = cached_javac([src], classpath=[cp])
        p = subprocess.run([java, "-cp", str(classes) + ":" + str(cp), "ghcjvm.rts.W280Probe"],
                           cwd=ROOT, capture_output=True, timeout=300, check=False)
        out = p.stdout.decode() + p.stderr.decode()
        if p.returncode != 0: raise AssertionError("probe rc=%d %s" % (p.returncode, out[-3000:]))
    finally: shutil.rmtree(tmp, ignore_errors=True)
    _OUT["out"] = out; return out
class MontSmallFiles(unittest.TestCase):
    def test_regression_pins(self) -> None:
        t, i, w = OPS.read_text(), IFAST.read_text(), W64.read_text()
        self.assertIn("powModOdd2Into", t); self.assertIn("montMul2Into", t); self.assertIn("gcd128Packed", t)
        self.assertIn("evalGcdFast128", i); self.assertIn("mulModWord64", w); self.assertIn("formatUnsigned64", w)
        self.assertNotIn("new long[] {a0, a1}", t); self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class MontSmallProbe(unittest.TestCase):
    def test_positive(self) -> None: self.assertIn("ALL OK", _probe())
    def test_negative(self) -> None: self.assertIn("ALL OK", _probe())
if __name__ == "__main__": unittest.main()
