#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w282-s2b: branchless FP/signed/word compare-selects + fused signed/word unsigned dual branches.
Regression: pre-fix FP compares in value position materialized branch-over-0/1 then tagToEnum# Bool, signed Int# had only materializing signed(), Word# had only carry dual; new forms fold cmp to 0/1 ALU-only or jump straight to isTrue/isFalse.
(+): all six Double relations, Float lt/ge, signed edges incl MIN/MAX, unsigned lt/ge/eq edges over NaN/-0/infinities. (-): bogus names, null builders, bad slots refuse pre-emission."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
COMP = ROOT / ".build/jvm/compiler"
SRC = [ROOT / f"jvm/compiler/src/ghcjvm/compiler/{n}.java" for n in
       ("FloatLaneLowering", "WordArithmeticFamily", "CompareFamily")]
POS = ("fp-select-differential", "signed-select-differential",
       "signed-branch-differential", "word-select-differential", "word-branch-differential")
NEG = ("fp-select-refuses-bogus", "signed-refuses-bad-shape", "word-refuses-bad-shape")
HARNESS = r"""
package ghcjvm.compiler;
import java.lang.classfile.*;
import java.lang.constant.*;
import java.lang.reflect.Method;
import java.util.function.BiConsumer;
public final class W282S2bCheck {
  static final ClassDesc CD = ClassDesc.of("ghcjvm.compiler.W282Gen");
  static final MethodTypeDesc DD_I = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_double, ConstantDescs.CD_double), FF_I = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_float, ConstantDescs.CD_float);
  static final MethodTypeDesc LL_I = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_long, ConstantDescs.CD_long);
  static final String[] DN = {"==##", "/=##", "<##", "<=##", ">##", ">=##"};
  static final String[] SN = {"==#", "/=#", "<#", "<=#", ">#", ">=#"};
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Object call(Method m, Object... a) { try { return m.invoke(null, a); } catch (ReflectiveOperationException e) { throw new RuntimeException(e); } }
  static void twoRet(CodeBuilder code, BiConsumer<Label, Label> emit) {
    Label t = code.newLabel(), f = code.newLabel();
    emit.accept(t, f); code.labelBinding(t); code.bipush(10); code.ireturn();
    code.labelBinding(f); code.bipush(20); code.ireturn();
  }
  static boolean drel(int i, double x, double y) { return switch (i) { case 0 -> x == y; case 1 -> x != y; case 2 -> x < y; case 3 -> x <= y; case 4 -> x > y; default -> x >= y; }; }
  static boolean srel(int i, long x, long y) { return switch (i) { case 0 -> x == y; case 1 -> x != y; case 2 -> x < y; case 3 -> x <= y; case 4 -> x > y; default -> x >= y; }; }
  static boolean urel(int i, long x, long y) { int c = Long.compareUnsigned(x, y); return switch (i) { case 0 -> c == 0; case 1 -> c != 0; case 2 -> c < 0; case 3 -> c <= 0; case 4 -> c > 0; default -> c >= 0; }; }
  static byte[] gen() {
    return ClassFile.of().build(CD, cb -> {
      for (int i = 0; i < 6; i++) { final int k = i; final String nm = DN[i];
        cb.withMethodBody("d" + k, DD_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> { code.dload(0); code.dload(2); FloatLaneLowering.emitFpCmpSelect(nm, code); code.ireturn(); }); }
      cb.withMethodBody("flt", FF_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> { code.fload(0); code.fload(1); FloatLaneLowering.emitFpCmpSelect("ltFloat#", code); code.ireturn(); });
      cb.withMethodBody("fge", FF_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> { code.fload(0); code.fload(1); FloatLaneLowering.emitFpCmpSelect("geFloat#", code); code.ireturn(); });
      for (int i = 0; i < 6; i++) { final String nm = SN[i];
        cb.withMethodBody("s" + i, LL_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> { code.lload(0); code.lload(2); code.lcmp(); CompareFamily.selectCmp(code, nm); code.ireturn(); }); }
      cb.withMethodBody("slt2", LL_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code ->
        twoRet(code, (t, f) -> CompareFamily.emitSignedCmpBranches(code, "<#", 0, 2, t, f)));
      for (int i = 0; i < 6; i++) { final String nm = new String[] {"eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#"}[i];
        cb.withMethodBody("w" + i, LL_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> { WordArithmeticFamily.emitWordUnsignedCmpSelect(code, nm, 0, 2); code.ireturn(); }); }
      cb.withMethodBody("wlt2", LL_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code ->
        twoRet(code, (t, f) -> WordArithmeticFamily.emitWordUnsignedCmpBranches(code, "ltWord#", 0, 2, t, f)));
    });
  }
  static final class L extends ClassLoader { Class<?> def(byte[] b) { return defineClass("ghcjvm.compiler.W282Gen", b, 0, b.length); } }
  public static void main(String[] args) throws Exception {
    byte[] bytes = gen();
    String asText = new String(bytes, java.nio.charset.StandardCharsets.ISO_8859_1);
    Class<?> g = new L().def(bytes);
    Method[] dm = new Method[6], sm = new Method[6], wm = new Method[6];
    for (int i = 0; i < 6; i++) { dm[i] = g.getMethod("d" + i, double.class, double.class); sm[i] = g.getMethod("s" + i, long.class, long.class); wm[i] = g.getMethod("w" + i, long.class, long.class); }
    Method flt = g.getMethod("flt", float.class, float.class), fge = g.getMethod("fge", float.class, float.class);
    Method slt2 = g.getMethod("slt2", long.class, long.class), wlt2 = g.getMethod("wlt2", long.class, long.class);
    for (Method m : new Method[] {flt, fge, slt2, wlt2}) m.setAccessible(true);
    for (Method[] arr : new Method[][] {dm, sm, wm}) for (Method m : arr) m.setAccessible(true);
    leg("fp-select-differential", () -> {
      double[] vs = {-2.0, -0.0, 0.0, 1.5, Double.NaN, Double.POSITIVE_INFINITY, Double.NEGATIVE_INFINITY};
      for (int i = 0; i < 6; i++) for (double x : vs) for (double y : vs)
        yes((Integer) call(dm[i], x, y) == (drel(i, x, y) ? 1 : 0), DN[i] + " " + x + " " + y);
      float[] fv = {-0.0f, 0.0f, 1.5f, Float.NaN, Float.POSITIVE_INFINITY};
      for (float x : fv) for (float y : fv) {
        yes((Integer) call(flt, x, y) == (x < y ? 1 : 0), "ltF " + x + " " + y);
        yes((Integer) call(fge, x, y) == (x >= y ? 1 : 0), "geF " + x + " " + y);
      }
      yes(!asText.contains("valueOf") && !asText.contains("tagToEnum") && !asText.contains("java/lang/Double") && !asText.contains("java/lang/Float"), "boxed shape in bytecode");
    });
    leg("signed-select-differential", () -> { long[] vs = {0, 1, -1, Long.MIN_VALUE, Long.MAX_VALUE, -3, 0x123456789ABCDEFL};
      for (int i = 0; i < 6; i++) for (long x : vs) for (long y : vs) yes((Integer) call(sm[i], x, y) == (srel(i, x, y) ? 1 : 0), SN[i] + " " + x + " " + y); });
    leg("signed-branch-differential", () -> { long[] vs = {0, 1, -1, Long.MIN_VALUE, Long.MAX_VALUE};
      for (long x : vs) for (long y : vs) yes((Integer) call(slt2, x, y) == (x < y ? 10 : 20), "slt2 " + x + " " + y); });
    leg("word-select-differential", () -> { long[] vs = {0, 1, -1, Long.MIN_VALUE, Long.MAX_VALUE, -3, 0x123456789ABCDEFL};
      for (int i = 0; i < 6; i++) for (long x : vs) for (long y : vs) yes((Integer) call(wm[i], x, y) == (urel(i, x, y) ? 1 : 0), "word" + i + " " + x + " " + y); });
    leg("word-branch-differential", () -> { long[] vs = {0, 1, -1, Long.MIN_VALUE, Long.MAX_VALUE};
      for (long x : vs) for (long y : vs) yes((Integer) call(wlt2, x, y) == (Long.compareUnsigned(x, y) < 0 ? 10 : 20), "wlt2 " + x + " " + y); });
    leg("fp-select-refuses-bogus", () -> {
      for (String bad : new String[] {"bogus", "<#", ""}) {
        try { FloatLaneLowering.emitFpCmpSelect(bad, null); throw new AssertionError("accepted " + bad); }
        catch (IllegalArgumentException expected) { }
      }
      try { FloatLaneLowering.emitFpCmpSelect("<##", null); throw new AssertionError("accepted null"); } catch (NullPointerException expected) { }
    });
    leg("signed-refuses-bad-shape", () -> {
      try { CompareFamily.selectCmp(null, "<#"); throw new AssertionError("accepted null"); } catch (IllegalArgumentException expected) { }
      try { CompareFamily.emitSignedCmpBranches(null, "bogus", 0, 2, null, null); throw new AssertionError("accepted bogus"); } catch (RuntimeException expected) { }
      try { CompareFamily.emitSignedCmpBranches(null, "<#", -1, 2, null, null); throw new AssertionError("accepted slot"); } catch (IllegalArgumentException expected) { }
    });
    leg("word-refuses-bad-shape", () -> {
      try { WordArithmeticFamily.emitWordUnsignedCmpSelect(null, "bogus", 0, 2); throw new AssertionError("accepted bogus"); } catch (RuntimeException expected) { }
      try { WordArithmeticFamily.emitWordUnsignedCmpBranches(null, "ltWord#", 0, 0x10000, null, null); throw new AssertionError("accepted slot"); } catch (IllegalArgumentException expected) { }
      try { WordArithmeticFamily.emitWordUnsignedCmpBranches(null, "ltWord#", 0, 2, null, null); throw new AssertionError("accepted nulls"); } catch (NullPointerException expected) { }
    });
    System.out.println(fails == 0 ? "W282 SUMMARY ok" : "W282 SUMMARY failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class SourcePins(unittest.TestCase):
    def test_helpers_present(self) -> None:
        f, w, c = (p.read_text() for p in SRC)
        self.assertIn("emitFpCmpSelect", f)
        self.assertIn("emitWordUnsignedCmpBranches", w); self.assertIn("emitWordUnsignedCmpSelect", w)
        self.assertIn("emitSignedCmpBranches", c); self.assertIn("selectCmp", c)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    def test_harness_differential(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        if not (COMP / "ghcjvm/compiler/FloatLaneLowering.class").is_file():
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
        with tempfile.TemporaryDirectory(prefix="w282-s2b-") as tmp:
            src = Path(tmp) / "ghcjvm" / "compiler" / "W282S2bCheck.java"; src.parent.mkdir(parents=True)
            src.write_text(HARNESS, encoding="utf-8")
            classes = cached_javac([src], classpath=[COMP])
            proc = subprocess.run([shutil.which("java"), "-cp", f"{classes}:{COMP}", "ghcjvm.compiler.W282S2bCheck"],
                                  cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:] + proc.stdout[-4000:])
        for marker in POS + NEG:
            self.assertIn("ok " + marker, proc.stdout, "missing leg: " + marker)
        self.assertNotIn("FAIL ", proc.stdout, proc.stdout[-4000:])
if __name__ == "__main__":
    unittest.main()

