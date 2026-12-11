#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Triad for w288-e02 bignum-arith-show: 1-4 limb view snapshot + quad write19.

Regression: small kernels re-read limbs via guarded readInt64 per limb,
write19 ignored DEC_QUADS (10 divisions/chunk), 4-limb show took the
scratch/double-division legs. Pins: source shapes fail pre-fix.
Positive (+): 1-4 limb add/sub/mul/sqr/quot/rem and 1-4 limb show
(via mag bytes and Integer Cons, +/-) equal BigInteger oracle, inputs frozen.
Negative (-): div-by-zero and sub-underflow refuse with registers
untouched; pinned backings take the exact fallback; null show refuses.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
OPS = ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java"
JAVA = r"""
package ghcjvm.rts;
import java.math.BigInteger; import java.nio.charset.StandardCharsets;
import java.util.Arrays; import java.util.Random;
public final class W288Probe {
  static int bad;
  static void ck(boolean c, String n) { if (!c) { bad++; System.out.println("FAIL " + n); } }
  static ByteArray ba(long... ls) { ByteArray b = new ByteArray(ls.length << 3);
    for (int i = 0; i < ls.length; i++) b.writeInt64(i << 3, ls[i]); return b; }
  static ByteArray pinned(long... ls) { ByteArray b = new ByteArray(ls.length << 3, true);
    for (int i = 0; i < ls.length; i++) b.writeInt64(i << 3, ls[i]); return b; }
  static BigInteger val(long[] a) { BigInteger r = BigInteger.ZERO;
    for (int i = a.length - 1; i >= 0; i--) r = r.shiftLeft(64).add(new BigInteger(Long.toUnsignedString(a[i]))); return r; }
  static BigInteger res(Fiber f, int i) { return BigNatOps.toBigInteger((ByteArray) f.r[i]); }
  static Info info(int tag) { return new Info(null, 0, 0, "T", 1, 0, 1, 0, tag, new byte[0]); }
  static long[] rnd(Random r, int n) { long[] a = new long[n];
    for (int i = 0; i < n; i++) a[i] = r.nextLong();
    if (n > 0 && a[n - 1] == 0L) a[n - 1] = 1L; return a; }
  static int eff(long[] a) { int n = a.length; while (n > 0 && a[n - 1] == 0L) n--; return n; }
  public static void main(String[] z) {
    Random rnd = new Random(288288);
    Fiber f = new Fiber(1L << 20, 1024, false);
    Info ipI = info(2), inI = info(3);
    for (int n = 1; n <= 4; n++) for (int m = 1; m <= 4; m++) {
      long[] a = rnd(rnd, n), b = rnd(rnd, m);
      ByteArray ab = ba(a), bb = ba(b);
      BigInteger av = val(a), bv = val(b);
      ck(BigNatOps.bigNatAdd(f, ab, bb) && res(f, 0).equals(av.add(bv)), "add" + n + "x" + m);
      ck(BigNatOps.bigNatMul(f, ab, bb) && res(f, 0).equals(av.multiply(bv)), "mul" + n + "x" + m);
      boolean ge = av.compareTo(bv) >= 0;
      Object keep = f.r[0];
      boolean ok = BigNatOps.bigNatSubUnsafe(f, ab, bb);
      ck(ge ? ok && res(f, 0).equals(av.subtract(bv)) : !ok && f.r[0] == keep, "sub" + n + "x" + m);
      if (eff(b) > 0) { ck(BigNatOps.bigNatQuotRem(f, ab, bb) && res(f, 0).equals(av.divide(bv))
          && res(f, 1).equals(av.remainder(bv)), "qr" + n + "x" + m); }
      ck(BigNatOps.bigNatSqr(f, ab) && res(f, 0).equals(av.multiply(av)), "sqr" + n);
      String want = av.toString();
      ck(new String(BigNatOps.decimalBytesFromMag(a), StandardCharsets.US_ASCII).equals(want), "showmag" + n);
      byte[] sb = BigNatOps.integerToStringBytes(new Con.R1(ipI, ba(a)));
      ck(sb != null && new String(sb, StandardCharsets.US_ASCII).equals(want), "showpos" + n);
      ck(BigNatOps.integerShowLength(new Con.R1(ipI, ba(a))) == want.length(), "showlen" + n);
      if (av.signum() != 0) {
        byte[] nb = BigNatOps.integerToStringBytes(new Con.R1(inI, ba(a)));
        ck(nb != null && new String(nb, StandardCharsets.US_ASCII).equals(av.negate().toString()), "showneg" + n);
      }
      // pinned fallback: identical answers off the readInt64 lane
      ck(BigNatOps.bigNatAdd(f, pinned(a), pinned(b)) && res(f, 0).equals(av.add(bv)), "pin-add" + n + "x" + m);
      ck(BigNatOps.bigNatMul(f, pinned(a), pinned(b)) && res(f, 0).equals(av.multiply(bv)), "pin-mul" + n + "x" + m);
      byte[] pb = BigNatOps.integerToStringBytes(new Con.R1(ipI, pinned(a)));
      ck(pb != null && new String(pb, StandardCharsets.US_ASCII).equals(want), "pin-show" + n);
    }
    for (long[] c : new long[][] {{0}, {-1L}, {0, 0, 0, 0}, {-1L, -1L, -1L, -1L},
        {0, 0, 0, 1}, {Long.MIN_VALUE, -1L, 7L, -9L}}) {
      String want = val(c).toString();
      ck(new String(BigNatOps.decimalBytesFromMag(c), StandardCharsets.US_ASCII).equals(want), "edge" + Arrays.toString(c));
    }
    Object keep = new Object(); f.r[0] = keep; f.r[1] = keep;
    ByteArray one = ba(5L), zero = ba();
    ck(!BigNatOps.bigNatQuotRem(f, one, zero) && f.r[0] == keep && f.r[1] == keep, "div0-qr");
    ck(!BigNatOps.bigNatQuot(f, one, zero) && f.r[0] == keep, "div0-q");
    ck(!BigNatOps.bigNatRem(f, one, zero) && f.r[0] == keep, "div0-r");
    ck(!BigNatOps.bigNatSubUnsafe(f, zero, one) && f.r[0] == keep, "sub-underflow");
    ck(BigNatOps.integerToStringBytes(null) == null, "show-null");
    long[] a = rnd(rnd, 4), b = rnd(rnd, 4);
    ByteArray ab = ba(a), bb = ba(b); long[] ac = a.clone(), bc = b.clone();
    BigNatOps.bigNatAdd(f, ab, bb); BigNatOps.bigNatMul(f, ab, bb); BigNatOps.bigNatQuotRem(f, ab, bb);
    BigNatOps.integerToStringBytes(new Con.R1(ipI, ab));
    ck(Arrays.equals(a, ac) && Arrays.equals(b, bc), "inputs-frozen");
    System.out.println(bad == 0 ? "ALL OK" : bad + " FAILURES");
    if (bad != 0) System.exit(1);
  }
}
"""
_OUT: dict[str, str] = {}
def _probe() -> str:
    if "out" in _OUT: return _OUT["out"]
    cp = ROOT / ".build/jvm/rts"
    if not (cp / "ghcjvm/rts/BigNatOps.class").is_file(): raise AssertionError("run make rts-build-fast first")
    java = shutil.which("java") or str(Path(__import__("os").environ.get("JAVA_HOME", "")) / "bin/java")
    tmp = Path(tempfile.mkdtemp(prefix="w288-"))
    try:
        d = tmp / "ghcjvm/rts"; d.mkdir(parents=True)
        src = d / "W288Probe.java"; src.write_text(JAVA, encoding="utf-8")
        classes = cached_javac([src], classpath=[cp])
        p = subprocess.run([java, "-cp", str(classes) + ":" + str(cp), "ghcjvm.rts.W288Probe"], cwd=ROOT, capture_output=True, timeout=300, check=False)
        out = p.stdout.decode() + p.stderr.decode()
        if p.returncode != 0: raise AssertionError("probe rc=%d %s" % (p.returncode, out[-3000:]))
    finally: shutil.rmtree(tmp, ignore_errors=True)
    _OUT["out"] = out; return out
class W288Triad(unittest.TestCase):
    def test_regression_source_pins(self) -> None:
        t = OPS.read_text(encoding="utf-8")
        self.assertIn("smallView(", t); self.assertIn("limbAtView(", t)
        self.assertIn("decimalBytesSmall1234", t)
        self.assertIn("putQuad(buf, off + 3", t)  # write19 quad split, not pair split
        self.assertNotIn("decimalSmall4(w0, w1, w2, w3, eff, neg, null);\n      decimalSmall4", t)
    def test_positive_oracle_parity(self) -> None:
        self.assertIn("ALL OK", _probe())
    def test_negative_fail_closed(self) -> None:
        out = _probe()
        for n in ("div0-qr", "div0-q", "div0-r", "sub-underflow", "show-null", "inputs-frozen"):
            self.assertNotIn("FAIL " + n, out)
    def test_no_banned_git_scan(self) -> None:
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
