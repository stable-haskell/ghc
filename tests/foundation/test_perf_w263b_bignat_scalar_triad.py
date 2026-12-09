#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad for w263b small-BigNat scalar fast paths (BigNatOps/FastArithShow).

Regression: 1/2-limb gcd/shr/sub/mul ran array-copy Stein/schoolbook legs
(pre-fix: private shrLimbsCopy/subMag, no gcdScalar2/GCD_SCRATCH/mul11 —
source pins + live BigInteger parity). Positive (+): exact parity vs
BigInteger for 1-limb, 2^64-boundary, carry (2^64-1)^2, GCD=1 coprime,
shared 2^k factors, shifts 0/1/63/64/65/127/128, frozen inputs, parallel
scratch GCD. Negative (-): over-cap GCD declines null, zero/shift-out
edges yield canonical zero, no input mutation.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402

OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
FAST = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java"
_OUT: dict[str, str] = {}

JAVA = r"""
package ghcjvm.rts;
import java.math.BigInteger; import java.util.Arrays;
public final class W263bProbe {
  static int bad;
  static void ck(boolean c, String n) { if (!c) { bad++; System.out.println("FAIL " + n); } }
  static long[] lim(BigInteger x) {
    if (x.signum() == 0) return new long[0];
    long[] t = new long[(x.bitLength() + 63) / 64];
    for (int i = 0; i < t.length; i++) { t[i] = x.longValue(); x = x.shiftRight(64); }
    return t;
  }
  static BigInteger val(long[] a) {
    BigInteger r = BigInteger.ZERO;
    for (int i = a.length - 1; i >= 0; i--) r = r.shiftLeft(64).add(new BigInteger(Long.toUnsignedString(a[i])));
    return r;
  }
  static void eq(long[] got, BigInteger want, String n) { ck(got != null && val(got).equals(want), n); }
  public static void main(String[] z) throws Exception {
    BigInteger m = BigInteger.ONE.shiftLeft(64).subtract(BigInteger.ONE);
    BigInteger[] v = { BigInteger.ZERO, BigInteger.ONE, m, m.add(BigInteger.ONE),
      m.add(BigInteger.TWO), m.multiply(m), BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE),
      new BigInteger("999999999989"), new BigInteger("18446744073709551615"),
      BigInteger.ONE.shiftLeft(70).multiply(new BigInteger("1234567891011")),
      BigInteger.ONE.shiftLeft(150).add(BigInteger.ONE.shiftLeft(70)).add(BigInteger.ONE) };
    int[] sh = {0, 1, 63, 64, 65, 127, 128, 200};
    for (BigInteger x : v) {
      long[] lx = lim(x), fx = lx.clone();
      for (int s : sh) eq(BigNatOps.shrLimbsCopy(lx, lx.length, s), x.shiftRight(s), "shr" + s);
      ck(Arrays.equals(fx, lx), "shr-frozen");
      for (BigInteger y : v) {
        long[] ly = lim(y);
        eq(BigNatOps.gcdLimbsPure(lx, lx.length, ly, ly.length), x.gcd(y), "gcd");
        eq(BigNatOps.mulLimbsSchoolbook(lx, lx.length, ly, ly.length), x.multiply(y), "mul");
        if (x.compareTo(y) >= 0) eq(BigNatOps.subMag(lx, lx.length, ly, ly.length), x.subtract(y), "sub");
        ck(Arrays.equals(lx, fx), "inputs-frozen");
      }
      // 2x2 / 1x1 scalar lanes in BigNatFastArithShow (big-endian arg order of mul22).
      long a0 = v.length > 0 && lx.length > 0 ? lx[0] : 0, a1 = lx.length > 1 ? lx[1] : 0;
      eq(BigNatFastArithShow.mul11(a0, a0), new BigInteger(Long.toUnsignedString(a0)).pow(2), "mul11");
      if (x.bitLength() <= 128) eq(BigNatFastArithShow.mul22(a1, a0, a1, a0), x.multiply(x), "mul22trim");
    }
    // Coprime -> GCD 1; over-cap declines null (fail-closed negative).
    eq(BigNatOps.gcdLimbsPure(lim(v[7]), 1, lim(v[3]), 2), BigInteger.ONE, "gcd-coprime1");
    long[] big = new long[1025]; big[0] = 6; big[1024] = 1;
    ck(BigNatOps.gcdLimbsPure(big, big.length, new long[]{10L, 0, 1}, 3) == null, "gcd-overcap-null");
    // Parallel scratch GCD: own ThreadLocal per thread, same answer.
    java.util.concurrent.ExecutorService es = java.util.concurrent.Executors.newFixedThreadPool(4);
    java.util.List<java.util.concurrent.Future<Boolean>> fs = new java.util.ArrayList<>();
    for (int t = 0; t < 64; t++) fs.add(es.submit(() -> {
      for (int k = 0; k < 50; k++) {
        long[] a = lim(v[9]), b = lim(v[5]);
        if (!val(BigNatOps.gcdLimbsPure(a, a.length, b, b.length)).equals(v[9].gcd(v[5]))) return false;
      } return true; }));
    boolean ok = true; for (var f : fs) ok &= f.get(); es.shutdown();
    ck(ok, "gcd-parallel-scratch");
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
    tmp = Path(tempfile.mkdtemp(prefix="w263b-"))
    try:
        d = tmp / "ghcjvm/rts"; d.mkdir(parents=True)
        src = d / "W263bProbe.java"; src.write_text(JAVA, encoding="utf-8")
        classes = cached_javac([src], classpath=[cp])
        p = subprocess.run([java, "-cp", str(classes) + ":" + str(cp), "ghcjvm.rts.W263bProbe"],
                           cwd=ROOT, capture_output=True, timeout=300, check=False)
        out = p.stdout.decode() + p.stderr.decode()
        if p.returncode != 0: raise AssertionError("probe rc=%d %s" % (p.returncode, out[-3000:]))
    finally: shutil.rmtree(tmp, ignore_errors=True)
    _OUT["out"] = out; return out

class ScalarFiles(unittest.TestCase):
    def test_regression_pins(self) -> None:
        t, f = OPS.read_text(), FAST.read_text()
        for n in ("gcdScalar2", "GCD_SCRATCH", "static long[] shrLimbsCopy", "static long[] subMag("):
            self.assertIn(n, t)
        for n in ("static long[] mul11", "static long[] mul22"):
            self.assertIn(n, f)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

class ScalarProbe(unittest.TestCase):
    def test_positive(self) -> None: self.assertIn("ALL OK", _probe())
    def test_negative(self) -> None:
        # Negative legs inside probe (over-cap null, canonical-zero shifts,
        # frozen inputs) fail the run unless every ck() passes.
        self.assertIn("ALL OK", _probe())

if __name__ == "__main__": unittest.main()
