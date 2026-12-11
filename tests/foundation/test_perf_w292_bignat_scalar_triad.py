#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w292-e10): BigNat decimal-radix + AddrCopy trims.
Regression: per-digit divide-by-10 top-chunk/single-limb tails and the
16-deep unsigned threshold cascade in decimalDigitsUnsigned; AddrCopy
generic (wantArgs,wantResults) wrapper + checkSlots scan per emit.
Fix: binary-search digit count over 10^1..10^19 thresholds, shared pair-wise
writeTopDecimal (one divmod-by-100 per two digits), specialized checked3 AddrCopy.
Positive: unsigned-oracle parity at power-of-ten boundaries, 2/3/4-limb show.
Negative: negated zero stays "0"; AddrCopy null/arity/slot refusals keep
their attributed IllegalArgumentException texts.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT))
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
RTS = ROOT / ".build" / "jvm" / "rts"; COMP = ROOT / ".build" / "jvm" / "compiler"
JAVA = r'''
package ghcjvm.rts;
import java.lang.classfile.*; import java.lang.constant.*; import java.lang.invoke.*;
import java.math.BigInteger; import java.nio.charset.StandardCharsets; import java.util.*;
import static java.lang.constant.ConstantDescs.*;
public final class W292Check {
  static Info info(int tag) { return new Info(null, 0, 0, "T", 1, 0, 1, 0, tag, new byte[0]); }
  static ByteArray ba(long... limbs) { ByteArray b = new ByteArray(limbs.length << 3);
    for (int i = 0; i < limbs.length; i++) b.writeInt64(i << 3, limbs[i]); return b; }
  static long[] limbsOf(BigInteger v) {
    int n = Math.max(1, (v.bitLength() + 63) / 64); long[] o = new long[n];
    BigInteger m = BigInteger.ONE.shiftLeft(64);
    for (int i = 0; i < n; i++) { BigInteger[] qr = v.divideAndRemainder(m); o[i] = qr[1].longValue(); v = qr[0]; }
    return o; }
  static String thr(Runnable r) { try { r.run(); return "none"; }
    catch (Throwable t) { return t.getClass().getSimpleName() + ":" + t.getMessage(); } }
  public static void main(String[] a) throws Exception {
    List<String> bad = new ArrayList<>();
    java.util.function.BiConsumer<String, Boolean> ck = (n, b) -> {
      System.out.println((b ? "ok w292: " : "FAIL ") + n); if (!b) bad.add(n); };
    long[] bounds = {0L, 1L, 9L, 10L, 99L, 100L, 101L, 999999999L, 1000000000L, 1000000001L,
        999999999999999999L, 1000000000000000000L, 0x8AC7230489E7FFFFL, 0x8AC7230489E80000L,
        Long.MAX_VALUE, Long.MIN_VALUE, -1L, 1234567890123456789L, 1000000007L};
    // Regression: single-limb unsigned render oracle parity (chunk + tail).
    boolean reg = true;
    for (long u : bounds) {
      String got = new String(BigNatFastArithShow.decimalBytesSingleUnsigned(u, false), StandardCharsets.US_ASCII);
      reg &= got.equals(Long.toUnsignedString(u));
      reg &= BigNatFastArithShow.decimalDigitsUnsigned(u) == Long.toUnsignedString(u).length();
    }
    Random rnd = new Random(292);
    for (int i = 0; i < 200; i++) {
      long u = rnd.nextLong();
      String got = new String(BigNatFastArithShow.decimalBytesSingleUnsigned(u, false), StandardCharsets.US_ASCII);
      reg &= got.equals(Long.toUnsignedString(u));
      reg &= BigNatFastArithShow.decimalDigitsUnsigned(u) == got.length();
    }
    ck.accept("r-single-unsigned-oracle", reg);
    // Positive: negated render, digit counts at the 10^19 seam.
    ck.accept("p-neg-render", new String(BigNatFastArithShow.decimalBytesSingleUnsigned(42L, true), StandardCharsets.US_ASCII).equals("-42")
        && BigNatFastArithShow.decimalDigitsUnsigned(0x8AC7230489E7FFFFL) == 19
        && BigNatFastArithShow.decimalDigitsUnsigned(-1L) == 20);
    // Positive: 2/3/4-limb show bytes vs BigInteger oracle (top-chunk pairs).
    boolean show = true;
    BigInteger e19 = new BigInteger("10000000000000000000");
    BigInteger[] vals = {new BigInteger("18446744073709551616"), e19.multiply(e19).add(BigInteger.ONE),
        BigInteger.ONE.shiftLeft(256).subtract(BigInteger.ONE), BigInteger.valueOf(987654321098765432L), BigInteger.ZERO};
    for (BigInteger v : vals) for (int tag : new int[] {2, 3}) { if (tag == 3 && v.signum() == 0) continue;
      Object c = v.bitLength() <= 63 && tag == 2 ? new Con.W1(info(1), v.longValue())
          : new Con.R1(info(tag), ba(limbsOf(v)));
      String want = tag == 3 && v.signum() != 0 ? "-" + v.toString() : v.toString();
      byte[] got = BigNatOps.integerToStringBytes(c);
      show &= got != null && new String(got, StandardCharsets.US_ASCII).equals(want);
      show &= BigNatOps.integerShowLength(c) == want.length();
    }
    ck.accept("p-multilimb-show", show);
    // Negative: negated zero is "0", never "-0"; fresh buffer per call.
    byte[] z1 = BigNatFastArithShow.decimalBytesSingleUnsigned(0L, true);
    byte[] z2 = BigNatFastArithShow.decimalBytesSingleUnsigned(0L, true);
    ck.accept("n-neg-zero", z1.length == 1 && z1[0] == '0' && z1 != z2);
    // AddrCopy lowering: generated class links frozen copy entry.
    var emit = new ghcjvm.compiler.AddrCopyFamily().emitters().get("copyAddrToAddr#");
    byte[] cls = ClassFile.of().build(ClassDesc.of("ghcjvm.rts.W292Cpy"), cb -> cb.withMethodBody("m",
        MethodTypeDesc.of(CD_void, CD_Object, CD_Object, CD_long), ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC,
        code -> { emit.emit(code, new int[] {0, 1, 2}, new int[] {}); code.return_(); }));
    Class<?> gen = MethodHandles.lookup().defineClass(cls);
    var m = gen.getMethod("m", Object.class, Object.class, long.class);
    ck.accept("p-copy-emit-links", thr(() -> {
      try { m.invoke(null, Addr.pure(0), Addr.pure(0), 0L); } catch (Exception e) { throw (RuntimeException) e.getCause(); }
    }).startsWith("IllegalStateException"));
    // Negative: null/arity/slot refusals keep attributed texts.
    ck.accept("n-copy-null", thr(() -> emit.emit(null, new int[] {0, 1, 2}, new int[] {})).contains("saw null carrier"));
    ck.accept("n-copy-arity", refuseGen(emit, new int[] {0, 1}, new int[] {}, "W292Arity").contains("want (3,0)"));
    ck.accept("n-copy-slot", refuseGen(emit, new int[] {0, 1, 65536}, new int[] {}, "W292Slot").contains("slot index out of bounds"));
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
    System.out.println("w292 all cases passed");
  }
  static String refuseGen(ghcjvm.compiler.Primops.Emitter e, int[] a, int[] r, String name) {
    return thr(() -> ClassFile.of().build(ClassDesc.of("ghcjvm.rts." + name), cb -> cb.withMethodBody("m",
        MethodTypeDesc.of(CD_void), ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> e.emit(code, a, r))));
  }
}
'''
def _run() -> str:
    if not (COMP / "ghcjvm/compiler/AddrCopyFamily.class").is_file():
        p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT),
                           capture_output=True, text=True, timeout=900)
        assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
    src = ROOT / ".build" / "test-javac-cache" / "w292e10-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W292Check.java"; f.write_text(JAVA, encoding="utf-8")
    cp = [RTS, COMP]; classes = cached_javac([f], classpath=cp)
    p = subprocess.run([shutil.which("java") or "java", "-cp",
                        ":".join(str(q) for q in (classes, *cp)), "ghcjvm.rts.W292Check"],
                       capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    assert p.returncode == 0, p.stdout + p.stderr
    return p.stdout
class BignatScalarTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_regression_single_unsigned(self) -> None:
        self.assertIn("ok w292: r-single-unsigned-oracle", self.out)
    def test_positive_show_and_copy(self) -> None:
        for leg in ("p-neg-render", "p-multilimb-show", "p-copy-emit-links"):
            self.assertIn("ok w292: " + leg, self.out, leg)
    def test_negative_and_source_guards(self) -> None:
        for leg in ("n-neg-zero", "n-copy-null", "n-copy-arity", "n-copy-slot"):
            self.assertIn("ok w292: " + leg, self.out, leg)
        fast = (ROOT / "jvm/rts/src/ghcjvm/rts/BigNatFastArithShow.java").read_text()
        ops = (ROOT / "jvm/rts/src/ghcjvm/rts/BigNatOps.java").read_text()
        self.assertIn("static void writeTopDecimal(byte[] buf, int start, int end, long v)", fast)
        self.assertIn("POW10_THRESHOLDS", fast)
        self.assertNotIn("divideUnsigned(v, 10L)", ops)
        self.assertEqual(ops.count("BigNatFastArithShow.writeTopDecimal(out, start, start + topDigits, topChunk)"), 4)
        acf = (ROOT / "jvm/compiler/src/ghcjvm/compiler/AddrCopyFamily.java").read_text()
        self.assertIn("checked3(String op", acf); self.assertNotIn("checkSlots(String", acf)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
