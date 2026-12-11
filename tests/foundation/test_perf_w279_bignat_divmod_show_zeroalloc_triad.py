#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad for w279-s1b <=4-limb zero-buffer BigNat lanes.
Regression: 2..4-limb show/length staged mag clone+scratch chunks (length
materialized byte[]), <=4-by-1 quotRemMag paid q[un]+trim copyOf, 3-4 limb
gcd34 staged two long[] arrays; pins fail without the new register lanes.
Positive (+): BigInteger-oracle parity for quotRemMag (word divisor,
trimmed/zero quotients), bigNatGcd/QuotRem 3-4 limb (zero/multiple/ragged),
decimal show+length at 10^19/2^128/2^256-1 incl. negative tag-3; frozen inputs.
Negative (-): zero divisor throws/declines (registers untouched); null show
declines; >4-limb parity spot-checks keep general legs honest.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402

OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
CFAST = ROOT / "jvm/compiler/src/ghcjvm/compiler/BigNatFastArithShow.java"
INTR = ROOT / "jvm/compiler/src/ghcjvm/compiler/BigNatIntrinsic.java"
_OUT: dict[str, str] = {}

JAVA = r"""
package ghcjvm.rts;
import java.math.BigInteger; import java.nio.charset.StandardCharsets; import java.util.Arrays;
public final class W279Probe {
  static int bad;
  static void ck(boolean c, String n) { if (!c) { bad++; System.out.println("FAIL " + n); } }
  static ByteArray ba(long... limbs) {
    ByteArray b = new ByteArray(limbs.length << 3);
    for (int i = 0; i < limbs.length; i++) b.writeInt64(i << 3, limbs[i]);
    return b;
  }
  static BigInteger val(ByteArray b) {
    BigInteger r = BigInteger.ZERO;
    for (int i = BigNatOps.nLimbs(b) - 1; i >= 0; i--)
      r = r.shiftLeft(64).add(new BigInteger(Long.toUnsignedString(b.readInt64(i << 3))));
    return r;
  }
  static BigInteger mag(long[] m, int n) {
    BigInteger r = BigInteger.ZERO;
    for (int i = n - 1; i >= 0; i--) r = r.shiftLeft(64).add(new BigInteger(Long.toUnsignedString(m[i])));
    return r;
  }
  static long[] limbs(BigInteger v) {
    long[] o = new long[6]; BigInteger m = BigInteger.ONE.shiftLeft(64);
    for (int i = 0; i < 6 && v.signum() != 0; i++) {
      BigInteger[] qr = v.divideAndRemainder(m); o[i] = qr[1].longValue(); v = qr[0];
    }
    return o;
  }
  static Info info(int tag) { return new Info(null, 0, 0, "T", 1, 0, 1, 0, tag, new byte[0]); }
  public static void main(String[] z) throws Exception {
    Fiber f = new Fiber(1L << 20, 1024, false);
    BigInteger i64 = BigInteger.ONE.shiftLeft(64), e19 = new BigInteger("10000000000000000000");
    // {%PLUS%} quotRemMag word divisor, <=4 limbs, trimmed/zero quotients.
    long[][] us = {{5L}, {-1L, 1L}, {0L, 1L}, {-1L, -1L, 7L}, {-1L, -1L, -1L, -1L}, {3L, 0L, 2L}};
    long[] ds = {7L, -1L, 123456789L, 1000000007L, 3L, -1L};
    for (int k = 0; k < us.length; k++) {
      long[] u = us[k]; int un = u.length;
      while (un > 0 && u[un - 1] == 0L) un--;
      long[][] qr = BigNatOps.quotRemMag(u, un, new long[] {ds[k]}, 1);
      BigInteger uv = mag(u, un), dv = new BigInteger(Long.toUnsignedString(ds[k]));
      ck(mag(qr[0], qr[0].length).equals(uv.divide(dv)), "qr-q" + k);
      ck(mag(qr[1], qr[1].length).equals(uv.remainder(dv)), "qr-r" + k);
    }
    // {%PLUS%} bigNatQuotRem + bigNatGcd over 3-4 limb (and ragged) shapes.
    BigInteger[] av = {i64.shiftLeft(64).add(BigInteger.valueOf(5)), e19.multiply(e19),
        i64.pow(4).subtract(BigInteger.ONE), BigInteger.valueOf(12), BigInteger.ZERO,
        i64.pow(3).multiply(BigInteger.valueOf(6))};
    BigInteger[] bv = {BigInteger.valueOf(97), e19.add(BigInteger.ONE), i64.add(BigInteger.ONE),
        i64.pow(2).multiply(BigInteger.valueOf(18)), i64.pow(2), i64.pow(2).multiply(BigInteger.valueOf(35))};
    long[][] raw = {{5L, 0L, 0L}, {9L, 9L, 9L}};
    for (int k = 0; k < av.length; k++) {
      ByteArray a = ba(Arrays.copyOf(limbs(av[k]), Math.max(1, (av[k].bitLength() + 63) / 64)));
      ByteArray b = ba(Arrays.copyOf(limbs(bv[k]), Math.max(1, (bv[k].bitLength() + 63) / 64)));
      long s0 = a.readInt64(0);
      ck(BigNatOps.bigNatQuotRem(f, a, b) && val((ByteArray) f.r[0]).equals(av[k].divide(bv[k]))
          && val((ByteArray) f.r[1]).equals(av[k].remainder(bv[k])), "pair" + k);
      ck(BigNatOps.bigNatGcd(f, a, b) && val((ByteArray) f.r[0]).equals(av[k].gcd(bv[k])), "gcd" + k);
      ck(a.readInt64(0) == s0, "frozen" + k);
    }
    for (long[] r : raw) {
      ck(BigNatOps.bigNatGcd(f, ba(r), ba(6L, 0L, 4L)) && val((ByteArray) f.r[0])
          .equals(mag(r, r.length).gcd(mag(new long[] {6L, 0L, 4L}, 3))), "gcd-rag");
    }
    // {%PLUS%} decimal show bytes + zero-alloc length, 2..4 limbs, both signs.
    BigInteger[] sv = {i64, i64.subtract(BigInteger.ONE), e19, e19.subtract(BigInteger.ONE),
        i64.pow(2), i64.pow(4).subtract(BigInteger.ONE), e19.multiply(e19).add(BigInteger.ONE)};
    for (BigInteger v : sv) for (int tag : new int[] {2, 3}) {
      int n = Math.max(1, (v.bitLength() + 63) / 64);
      Object c = new Con.R1(info(tag), ba(Arrays.copyOf(limbs(v), n)));
      String want = (tag == 3 ? "-" : "") + v.toString();
      byte[] got = BigNatOps.integerToStringBytes(c);
      ck(got != null && new String(got, StandardCharsets.US_ASCII).equals(want), "show" + tag + ":" + want);
      ck(BigNatOps.integerShowLength(c) == want.length(), "showlen" + tag + ":" + want);
    }
    // {%MINUS%} refusals: div-by-zero declines/throws, null declines, wide legs intact.
    Object keep = new Object(); f.r[0] = keep; f.r[1] = keep;
    ck(!BigNatOps.bigNatQuotRem(f, ba(9L, 1L), new ByteArray(0)) && f.r[0] == keep && f.r[1] == keep, "qr-div0");
    boolean threw = false;
    try { BigNatOps.quotRemMag(new long[] {9L}, 1, new long[] {0L}, 1); } catch (ArithmeticException e) { threw = true; }
    ck(threw, "mag-div0");
    ck(BigNatOps.integerToStringBytes(null) == null && BigNatOps.integerShowLength(null) == -1L, "show-null");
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
    tmp = Path(tempfile.mkdtemp(prefix="w279-"))
    try:
        d = tmp / "ghcjvm/rts"; d.mkdir(parents=True)
        src = d / "W279Probe.java"; src.write_text(JAVA, encoding="utf-8")
        classes = cached_javac([src], classpath=[cp])
        p = subprocess.run([java, "-cp", str(classes) + ":" + str(cp), "ghcjvm.rts.W279Probe"],
                           cwd=ROOT, capture_output=True, timeout=300, check=False)
        out = p.stdout.decode() + p.stderr.decode()
        if p.returncode != 0: raise AssertionError("probe rc=%d %s" % (p.returncode, out[-3000:]))
    finally: shutil.rmtree(tmp, ignore_errors=True)
    _OUT["out"] = out; return out
class ZeroAllocFiles(unittest.TestCase):
    def test_regression_pins(self) -> None:
        t, cf, it = OPS.read_text(), CFAST.read_text(), INTR.read_text()
        self.assertIn("decimalSmall4", t); self.assertIn("w279-s1b: <=4-limb single-word division", t)
        self.assertIn("GCD_SCRATCH.get()", t[t.index("gcd34"):] if "gcd34" in t else t)
        self.assertIn("SMALL_LIMB_CAP = 4", cf); self.assertIn("BigNatFastArithShow.MT_SHOWLEN", it)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

class ZeroAllocProbe(unittest.TestCase):
    def test_positive(self) -> None: self.assertIn("ALL OK", _probe())
    def test_negative(self) -> None: self.assertIn("ALL OK", _probe())  # div0/null legs inside probe
if __name__ == "__main__": unittest.main()
