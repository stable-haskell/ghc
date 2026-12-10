#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad for w278 BigNat scalar fast path (BigNatOps/FastArithShow).

Regression: <=1-limb add/sub/mul/quotRemWord and compare/show staged a
limbsOf copy (missing quotRemWordScalar/addWordLeg/mulWordLeg/
subWordUnsafeLeg/singleLimbMagnitude/decimalBytesSingleUnsigned pins).
Positive (+): exact unsigned parity vs BigInteger oracle for 0/1-limb,
2^63/2^64-1 boundaries, carry-out, multi-limb and ragged [5,0] shapes,
raw-shape compare ([0] > []), decimal show/length incl Long.MIN_VALUE.
Negative (-): sub-word underflow and word div-by-zero decline with
registers untouched; inputs never mutated.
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
import java.math.BigInteger; import java.nio.charset.StandardCharsets; import java.util.Arrays;
public final class W278Probe {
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
  static BigInteger u(long w) { return new BigInteger(Long.toUnsignedString(w)); }
  static Info info(int tag) { return new Info(null, 0, 0, "T", 1, 0, 1, 0, tag, new byte[0]); }
  public static void main(String[] z) throws Exception {
    Fiber f = new Fiber(1L << 20, 1024, false);
    long[] vals = {0L, 1L, -1L, Long.MAX_VALUE, Long.MIN_VALUE, 1000000000000000000L};
    long[] words = {0L, 1L, -1L, Long.MIN_VALUE, 1000000007L, 0x8AC7230489E80000L};
    ByteArray[] multi = {ba(5L), ba(-1L, 1L), ba(-1L, -1L), ba(5L, 0L), ba(0L, 1L)};
    BigInteger[] multiV = {BigInteger.valueOf(5),
      BigInteger.ONE.shiftLeft(65).subtract(BigInteger.ONE),
      BigInteger.ONE.shiftLeft(128).subtract(BigInteger.ONE),
      BigInteger.valueOf(5), BigInteger.ONE.shiftLeft(64)};
    // {%PLUS%} single-limb scalar lanes vs oracle, inputs frozen.
    for (long a : vals) for (long w : words) {
      ByteArray x = ba(a);
      ck(BigNatOps.bigNatAddWord(f, x, w) && val((ByteArray) f.r[0]).equals(u(a).add(u(w))), "addW");
      ck(BigNatOps.bigNatMulWord(f, x, w) && val((ByteArray) f.r[0]).equals(u(a).multiply(u(w))), "mulW");
      if (u(a).compareTo(u(w)) >= 0)
        ck(BigNatOps.bigNatSubWord(f, x, w) && val((ByteArray) f.r[0]).equals(u(a).subtract(u(w))), "subW");
      if (w != 0L) {
        ck(BigNatOps.bigNatQuotRemWord(f, x, w) && val((ByteArray) f.r[0]).equals(u(a).divide(u(w)))
            && u(f.w[0]).equals(u(a).remainder(u(w))), "qrW");
      }
      ck(x.readInt64(0) == a, "frozen");
    }
    // {%PLUS%} multi-limb general legs ride the same view-driven loops.
    for (int i = 0; i < multi.length; i++) for (long w : words) {
      ByteArray x = multi[i]; long s0 = x.readInt64(0);
      ck(BigNatOps.bigNatAddWord(f, x, w) && val((ByteArray) f.r[0]).equals(multiV[i].add(u(w))), "addM");
      ck(BigNatOps.bigNatMulWord(f, x, w) && val((ByteArray) f.r[0]).equals(multiV[i].multiply(u(w))), "mulM");
      if (multiV[i].compareTo(u(w)) >= 0)
        ck(BigNatOps.bigNatSubWordUnsafe(f, x, w) && val((ByteArray) f.r[0]).equals(multiV[i].subtract(u(w))), "subM");
      ck(x.readInt64(0) == s0, "frozenM");
    }
    // {%PLUS%} raw-shape compare: [0] > [] (no trim), unsigned 1-limb order.
    Object lt = new Object(), eq = new Object(), gt = new Object();
    ck(BigNatOps.bigNatCompare(f, ba(0L), new ByteArray(0), lt, eq, gt) && f.r[0] == gt, "cmp-raw0");
    ck(BigNatOps.bigNatCompare(f, ba(-1L), ba(1L), lt, eq, gt) && f.r[0] == gt, "cmp-unsigned");
    ck(BigNatOps.bigNatCompare(f, ba(7L), ba(7L), lt, eq, gt) && f.r[0] == eq, "cmp-eq");
    ck(BigNatOps.bigNatCompare(f, ba(7L), ba(9L), lt, eq, gt) && f.r[0] == lt, "cmp-lt");
    // {%PLUS%} scalar decimal show bytes + length (W1 incl MIN_VALUE, R1 1-limb).
    Object[][] show = {
      {new Con.W1(info(1), 0L), "0"}, {new Con.W1(info(1), -1L), "-1"},
      {new Con.W1(info(1), Long.MIN_VALUE), "-9223372036854775808"},
      {new Con.W1(info(1), 1000000000000000000L), "1000000000000000000"},
      {new Con.W1(info(1), 10000000000L), "10000000000"},
      {new Con.W1(info(1), -9999999999L), "-9999999999"},
      {new Con.R1(info(2), ba(-1L)), "18446744073709551615"},
      {new Con.R1(info(3), ba(42L)), "-42"}};
    for (Object[] row : show) {
      byte[] got = BigNatOps.integerToStringBytes(row[0]);
      ck(got != null && new String(got, StandardCharsets.US_ASCII).equals(row[1]), "showB:" + row[1]);
      ck(BigNatOps.integerShowLength(row[0]) == ((String) row[1]).length(), "showL:" + row[1]);
    }
    // {%MINUS%} refusals leave registers untouched (STG fallback contract).
    Object keep = new Object(); f.r[0] = keep; f.w[0] = 77L;
    ck(!BigNatOps.bigNatSubWord(f, ba(3L), 4L) && f.r[0] == keep, "sub-underflow");
    ck(!BigNatOps.bigNatQuotRemWord(f, ba(9L), 0L) && f.r[0] == keep && f.w[0] == 77L, "qr-div0");
    ck(!BigNatOps.bigNatQuotWord(f, ba(9L), 0L) && f.r[0] == keep, "quot-div0");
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
    tmp = Path(tempfile.mkdtemp(prefix="w278-"))
    try:
        d = tmp / "ghcjvm/rts"; d.mkdir(parents=True)
        src = d / "W278Probe.java"; src.write_text(JAVA, encoding="utf-8")
        classes = cached_javac([src], classpath=[cp])
        p = subprocess.run([java, "-cp", str(classes) + ":" + str(cp), "ghcjvm.rts.W278Probe"],
                           cwd=ROOT, capture_output=True, timeout=300, check=False)
        out = p.stdout.decode() + p.stderr.decode()
        if p.returncode != 0: raise AssertionError("probe rc=%d %s" % (p.returncode, out[-3000:]))
    finally: shutil.rmtree(tmp, ignore_errors=True)
    _OUT["out"] = out; return out

class ScalarFiles(unittest.TestCase):
    def test_regression_pins(self) -> None:
        t, f = OPS.read_text(), FAST.read_text()
        for n in ("quotRemWordScalar", "addWordLeg", "mulWordLeg", "subWordUnsafeLeg", "singleLimbMagnitude"):
            self.assertIn(n, t)
        for n in ("decimalBytesSingleUnsigned", "decimalDigitsUnsigned"):
            self.assertIn(n, f)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

class ScalarProbe(unittest.TestCase):
    def test_positive(self) -> None: self.assertIn("ALL OK", _probe())
    def test_negative(self) -> None:
        # Negative legs inside probe (underflow/div0 decline, untouched
        # registers, null show) fail the run unless every ck() passes.
        self.assertIn("ALL OK", _probe())

if __name__ == "__main__": unittest.main()
