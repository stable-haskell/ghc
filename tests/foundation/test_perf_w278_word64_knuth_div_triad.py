#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad for w278-s1c fused multi-limb quotRem/gcd/powMod (BigNatOps).

Regression: Knuth D5 materialized a per-digit prod[] temp (knuthMulProd
store+load pass) and gcd subLimbsInPlace paid a per-limb vlen branch plus
a redundant trim; pins require the fused step and split loops.
Positive (+): quotRemMag/gcdLimbsPure/powModLimbs exact vs BigInteger
oracle on seeded multi-limb shapes (2..17 limbs, odd/even moduli,
same-length, add-back-prone), inputs frozen.
Negative (-): quotRemMag zero divisor throws; powModLimbs declines
(null) above the 32-limb crossover / 256 cap without mutating inputs.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402

OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
_OUT: dict[str, str] = {}

JAVA = r"""
package ghcjvm.rts;
import java.math.BigInteger; import java.util.Arrays; import java.util.Random;
public final class W278KnuthProbe {
  static int bad;
  static void ck(boolean c, String n) { if (!c) { bad++; System.out.println("FAIL " + n); } }
  static BigInteger val(long[] m, int n) {
    BigInteger r = BigInteger.ZERO;
    for (int i = n - 1; i >= 0; i--) r = r.shiftLeft(64).add(new BigInteger(Long.toUnsignedString(m[i])));
    return r;
  }
  static long[] limbs(BigInteger v) {
    long[] t = new long[Math.max(0, (v.bitLength() + 63) / 64)];
    for (int i = 0; i < t.length; i++) { t[i] = v.longValue(); v = v.shiftRight(64); }
    return t;
  }
  static void qr(long[] u, long[] v, String n) {
    long[] u0 = u.clone(), v0 = v.clone();
    BigInteger U = val(u, u.length), V = val(v, v.length);
    long[][] r = BigNatOps.quotRemMag(u, u.length, v, v.length);
    ck(val(r[0], r[0].length).equals(U.divide(V)) && val(r[1], r[1].length).equals(U.remainder(V)), "qr-" + n);
    ck(Arrays.equals(u, u0) && Arrays.equals(v, v0), "qr-frozen-" + n);
  }
  public static void main(String[] z) {
    Random rnd = new Random(278278L);
    // {%PLUS%} seeded multi-limb quotRem: 1..17-limb divisor/dividend shapes.
    for (int t = 0; t < 400; t++) {
      int vn = 1 + rnd.nextInt(17), extra = rnd.nextInt(9);
      long[] v = new long[vn]; v[vn - 1] = rnd.nextLong() | 1L;
      for (int i = 0; i < vn - 1; i++) v[i] = rnd.nextLong();
      long[] u = new long[vn + extra];
      for (int i = 0; i < u.length; i++) u[i] = rnd.nextLong();
      if (u[u.length - 1] == 0L) u[u.length - 1] = 1L;
      qr(u, v, "seed" + t);
    }
    // {%PLUS%} boundaries: same-length (divSameLenInto), all-ones, tiny quotients.
    qr(new long[]{-1L, -1L, -1L}, new long[]{-1L, -1L, -1L}, "same-max");
    qr(new long[]{5L, 0L, 0L, 1L}, new long[]{-1L, -1L}, "sparse");
    qr(new long[]{0L, 1L}, new long[]{-1L}, "one-limb-div");
    qr(new long[]{-1L}, new long[]{2L}, "word");
    // {%PLUS%} gcd vs oracle (Stein split-subtract + strip paths, wide limbs).
    for (int t = 0; t < 200; t++) {
      int an = 1 + rnd.nextInt(12), bn = 1 + rnd.nextInt(12);
      long[] a = new long[an], b = new long[bn];
      for (int i = 0; i < an; i++) a[i] = rnd.nextLong();
      for (int i = 0; i < bn; i++) b[i] = rnd.nextLong();
      a[an - 1] |= 1L; b[bn - 1] |= 1L;
      long[] a0 = a.clone(), b0 = b.clone();
      long[] g = BigNatOps.gcdLimbsPure(a, an, b, bn);
      ck(g != null && val(g, g.length).equals(val(a, an).gcd(val(b, bn))), "gcd" + t);
      ck(Arrays.equals(a, a0) && Arrays.equals(b, b0), "gcd-frozen" + t);
    }
    ck(BigNatOps.gcdLimbsPure(new long[]{0L}, 1, new long[]{7L}, 1)[0] == 7L, "gcd-zero");
    ck(BigNatOps.gcdLimbsPure(new long[]{12L}, 1, new long[]{18L}, 1)[0] == 6L, "gcd-word");
    // {%PLUS%} powMod vs oracle: odd/even multi-limb moduli (Montgomery path).
    for (int t = 0; t < 120; t++) {
      int mn = 2 + rnd.nextInt(6);
      long[] m = new long[mn];
      for (int i = 0; i < mn; i++) m[i] = rnd.nextLong();
      m[mn - 1] |= 1L << 63; m[0] |= 1L;
      if (t % 3 == 0) m[0] -= 1L; // even modulus every third case
      BigInteger M = val(m, mn);
      long[] bs = new long[mn]; for (int i = 0; i < mn; i++) bs[i] = rnd.nextLong();
      long[] ex = {rnd.nextLong() & 0xFFFFL, rnd.nextInt(1 << 20)};
      long[] m0 = m.clone();
      long[] r = BigNatOps.powModLimbs(bs, bs.length, ex, 2, m, mn);
      ck(r != null && val(r, r.length).equals(val(bs, mn).modPow(val(ex, 2), M)), "pow" + t);
      ck(Arrays.equals(m, m0), "pow-frozen" + t);
    }
    // {%MINUS%} zero divisor throws (fail closed, no silent quotient).
    boolean threw = false;
    try { BigNatOps.quotRemMag(new long[]{1L, 2L}, 2, new long[]{0L}, 1); }
    catch (ArithmeticException e) { threw = true; }
    ck(threw, "qr-div0");
    // {%MINUS%} powMod declines wide modulus with null, inputs untouched.
    long[] wide = new long[40]; wide[39] = 1L; wide[0] = 3L;
    long[] w0 = wide.clone();
    ck(BigNatOps.powModLimbs(new long[]{5L}, 1, new long[]{7L}, 1, wide, 40) == null
        && Arrays.equals(wide, w0), "pow-decline");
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
    tmp = Path(tempfile.mkdtemp(prefix="w278k-"))
    try:
        d = tmp / "ghcjvm/rts"; d.mkdir(parents=True)
        src = d / "W278KnuthProbe.java"; src.write_text(JAVA, encoding="utf-8")
        classes = cached_javac([src], classpath=[cp])
        p = subprocess.run([java, "-cp", str(classes) + ":" + str(cp), "ghcjvm.rts.W278KnuthProbe"],
                           cwd=ROOT, capture_output=True, timeout=300, check=False)
        out = p.stdout.decode() + p.stderr.decode()
        if p.returncode != 0: raise AssertionError("probe rc=%d %s" % (p.returncode, out[-3000:]))
    finally: shutil.rmtree(tmp, ignore_errors=True)
    _OUT["out"] = out; return out

class KnuthFiles(unittest.TestCase):
    def test_regression_pins(self) -> None:
        t = OPS.read_text()
        self.assertIn("knuthStep64", t)
        self.assertNotIn("knuthMulProd", t)
        self.assertIn("prodLimb", t)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

class KnuthProbe(unittest.TestCase):
    def test_positive(self) -> None: self.assertIn("ALL OK", _probe())
    def test_negative(self) -> None: self.assertIn("ALL OK", _probe())

if __name__ == "__main__": unittest.main()
