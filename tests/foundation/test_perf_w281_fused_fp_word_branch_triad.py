#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w281-s2d: dual-target fused FP/word branches.
Regression: pre-fix only single-target fused branches existed, so a ``case`` on a comparison materialized a 0/1 word then ``tagToEnum#`` to Bool (allocation per n-body/spectral-norm loop test); dual forms jump straight to isTrue/isFalse.
(+): lt/eqFloat/mul-lt/add-ge and carry/borrow oracles incl. NaN, -0.0, infinities, unsigned edges. (-): bogus names, null labels, bad word slots refuse pre-emission."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FLOAT = ROOT / "jvm/compiler/src/ghcjvm/compiler/FloatLaneLowering.java"
WORD = ROOT / "jvm/compiler/src/ghcjvm/compiler/WordArithmeticFamily.java"
COMP = ROOT / ".build/jvm/compiler"
POS = ("fp-lt2-differential", "fp-eqf2-differential", "fp-bin-lt2-differential",
       "fp-bin-ge2-differential", "word-carry2-differential")
NEG = ("fp2-refuses-bogus", "fp2-refuses-null-label", "word2-refuses-bad-slot")
HARNESS = r"""
package ghcjvm.compiler;
import java.lang.classfile.*;
import java.lang.constant.*;
import java.lang.reflect.Method;
import java.util.Arrays;
import java.util.function.BiConsumer;
public final class W281S2dCheck {
  static final ClassDesc CD = ClassDesc.of("ghcjvm.compiler.W281Gen");
  static final MethodTypeDesc DD_I = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_double, ConstantDescs.CD_double), FF_I = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_float, ConstantDescs.CD_float);
  static final MethodTypeDesc DDD_I = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_double, ConstantDescs.CD_double, ConstantDescs.CD_double), LL_I = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_long, ConstantDescs.CD_long);
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Object call(Method m, Object... a) { try { return m.invoke(null, a); } catch (ReflectiveOperationException e) { throw new RuntimeException(e); } }
  static void twoRet(CodeBuilder code, BiConsumer<Label, Label> emit) {
    Label t = code.newLabel(), f = code.newLabel();
    emit.accept(t, f); code.labelBinding(t); code.bipush(10); code.ireturn();
    code.labelBinding(f); code.bipush(20); code.ireturn();
  }
  static byte[] gen() {
    return ClassFile.of().build(CD, cb -> {
      cb.withMethodBody("ltD2", DD_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
        code.dload(0); code.dload(2);
        twoRet(code, (t, f) -> FloatLaneLowering.emitFpCmpBranches("<##", code, t, f));
      });
      cb.withMethodBody("eqF2", FF_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> { code.fload(0); code.fload(1); twoRet(code, (t, f) -> FloatLaneLowering.emitFpCmpBranches("eqFloat#", code, t, f)); });
      cb.withMethodBody("mulLt2", DDD_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> { code.dload(4); code.dload(0); code.dload(2); twoRet(code, (t, f) -> FloatLaneLowering.emitFpBinaryCmpBranches("*##", "<##", code, t, f)); });
      cb.withMethodBody("addGe2", DDD_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> { code.dload(4); code.dload(0); code.dload(2); twoRet(code, (t, f) -> FloatLaneLowering.emitFpBinaryCmpBranches("+##", ">=##", code, t, f)); });
      cb.withMethodBody("carry2", LL_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code ->
        twoRet(code, (t, f) -> WordArithmeticFamily.emitWordCarryBranches(code, false, 0, 2, t, f)));
      cb.withMethodBody("borrow2", LL_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code ->
        twoRet(code, (t, f) -> WordArithmeticFamily.emitWordCarryBranches(code, true, 0, 2, t, f)));
    });
  }
  static final class L extends ClassLoader { Class<?> def(byte[] b) { return defineClass("ghcjvm.compiler.W281Gen", b, 0, b.length); } }
  public static void main(String[] args) throws Exception {
    byte[] bytes = gen();
    String asText = new String(bytes, java.nio.charset.StandardCharsets.ISO_8859_1);
    Class<?> g = new L().def(bytes);
    Method ltD2 = g.getMethod("ltD2", double.class, double.class), eqF2 = g.getMethod("eqF2", float.class, float.class);
    Method mulLt2 = g.getMethod("mulLt2", double.class, double.class, double.class), addGe2 = g.getMethod("addGe2", double.class, double.class, double.class);
    Method carry2 = g.getMethod("carry2", long.class, long.class), borrow2 = g.getMethod("borrow2", long.class, long.class);
    for (Method m : new Method[] {ltD2, eqF2, mulLt2, addGe2, carry2, borrow2}) m.setAccessible(true);
    leg("fp-lt2-differential", () -> {
      double[] vs = {-2.0, -0.0, 0.0, 1.5, Double.NaN, Double.POSITIVE_INFINITY, Double.NEGATIVE_INFINITY};
      for (double x : vs) for (double y : vs)
        yes((Integer) call(ltD2, x, y) == (x < y ? 10 : 20), "lt " + x + " " + y);
      yes(!asText.contains("valueOf") && !asText.contains("java/lang/Double") && !asText.contains("java/lang/Float") && !asText.contains("tagToEnum"), "alloc shape in bytecode");
    });
    leg("fp-eqf2-differential", () -> {
      float[] vs = {-0.0f, 0.0f, 1.5f, Float.NaN, Float.POSITIVE_INFINITY};
      for (float x : vs) for (float y : vs)
        yes((Integer) call(eqF2, x, y) == (x == y ? 10 : 20), "eq " + x + " " + y);
    });
    leg("fp-bin-lt2-differential", () -> {
      double[][] cs = {{2, 3, 7}, {2, 3, 6}, {-1, 3, -4}, {Double.NaN, 1, 0}, {1, Double.NaN, 0}, {1e308, 10, 1}, {-0.0, -1, 0.0}};
      for (double[] c : cs) yes((Integer) call(mulLt2, c[0], c[1], c[2]) == (c[0] * c[1] < c[2] ? 10 : 20), Arrays.toString(c));
    });
    leg("fp-bin-ge2-differential", () -> {
      double[][] cs = {{2, 3, 5}, {2, 3, 6}, {Double.NaN, 1, 0}, {1, 2, Double.NaN}, {0.0, -0.0, 0.0}};
      for (double[] c : cs) yes((Integer) call(addGe2, c[0], c[1], c[2]) == (c[0] + c[1] >= c[2] ? 10 : 20), Arrays.toString(c));
    });
    leg("word-carry2-differential", () -> {
      long[] vs = {0, 1, -1, Long.MIN_VALUE, Long.MAX_VALUE, 0x123456789ABCDEFL, -3};
      for (long a : vs) for (long b : vs) {
        yes((Integer) call(carry2, a, b) == (Long.compareUnsigned(a + b, a) < 0 ? 10 : 20), "carry " + a + " " + b);
        yes((Integer) call(borrow2, a, b) == (Long.compareUnsigned(a, b) < 0 ? 10 : 20), "borrow " + a + " " + b);
      }
    });
    leg("fp2-refuses-bogus", () -> {
      for (String bad : new String[] {"bogus", "<#", ""}) {
        try { FloatLaneLowering.emitFpCmpBranches(bad, null, null, null); throw new AssertionError("accepted " + bad); }
        catch (IllegalArgumentException expected) { }
      }
      try { FloatLaneLowering.emitFpBinaryCmpBranches("bogus", "<##", null, null, null); throw new AssertionError("accepted arith"); } catch (IllegalArgumentException expected) { }
      try { FloatLaneLowering.emitFpBinaryCmpBranches("+##", "bogus", null, null, null); throw new AssertionError("accepted cmp"); } catch (IllegalArgumentException expected) { }
    });
    leg("fp2-refuses-null-label", () -> {
      try { FloatLaneLowering.emitFpCmpBranches("<##", null, null, null); throw new AssertionError("accepted nulls"); }
      catch (NullPointerException expected) { }
      try { FloatLaneLowering.emitFpBinaryCmpBranches("+##", "<##", null, null, null); throw new AssertionError("accepted nulls2"); }
      catch (NullPointerException expected) { }
    });
    leg("word2-refuses-bad-slot", () -> {
      try { WordArithmeticFamily.emitWordCarryBranches(null, false, -1, 2, null, null); throw new AssertionError("accepted slot"); }
      catch (IllegalArgumentException expected) { }
      try { WordArithmeticFamily.emitWordCarryBranches(null, true, 0, 0x10000, null, null); throw new AssertionError("accepted slot2"); }
      catch (IllegalArgumentException expected) { }
      try { WordArithmeticFamily.emitWordCarryBranches(null, false, 0, 2, null, null); throw new AssertionError("accepted null"); }
      catch (NullPointerException expected) { }
    });
    System.out.println(fails == 0 ? "W281 SUMMARY ok" : "W281 SUMMARY failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class SourcePins(unittest.TestCase):
    def test_dual_helpers_present(self) -> None:
        f, w = FLOAT.read_text(), WORD.read_text()
        for tok in ("emitFpCmpBranches", "emitFpBinaryCmpBranches"): self.assertIn(tok, f)
        self.assertIn("emitWordCarryBranches", w)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    def test_harness_differential(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        if not (COMP / "ghcjvm/compiler/FloatLaneLowering.class").is_file():
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
        with tempfile.TemporaryDirectory(prefix="w281-s2d-") as tmp:
            src = Path(tmp) / "ghcjvm" / "compiler" / "W281S2dCheck.java"; src.parent.mkdir(parents=True)
            src.write_text(HARNESS, encoding="utf-8")
            classes = cached_javac([src], classpath=[COMP])
            proc = subprocess.run([shutil.which("java"), "-cp", f"{classes}:{COMP}", "ghcjvm.compiler.W281S2dCheck"],
                                  cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:] + proc.stdout[-4000:])
        for marker in POS + NEG:
            self.assertIn("ok " + marker, proc.stdout, "missing leg: " + marker)
        self.assertNotIn("FAIL ", proc.stdout, proc.stdout[-4000:])
if __name__ == "__main__":
    unittest.main()
