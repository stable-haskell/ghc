#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""W279-s1d triad (INV-QUAL-007): unboxed FP/word lane fused sequences.
Regression: fused ``emitFpCmpBranchFused``/``emitFpBinaryCmpBranch`` (dcmp+branch, no boxing around ``<##`` after ``+##``/``*##``), ``emitWordCarryBranch`` (no flag materialization), ``dup2_x2`` reuse in ``carryOp``/``timesWord2#``; pre-fix absent.
Positive (+): oracles match (lt incl. NaN/-0.0, mul-lt, unsigned carry/borrow, wide mul). Negative (-): bogus names, bad slots/arity refuse pre-emission."""
from __future__ import annotations
import shutil, subprocess, tempfile, unittest
from pathlib import Path
import sys
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FLOAT = ROOT / "jvm/compiler/src/ghcjvm/compiler/FloatLaneLowering.java"
WORD = ROOT / "jvm/compiler/src/ghcjvm/compiler/WordArithmeticFamily.java"
POS = ("fp-lt-differential", "fp-mul-lt-differential", "word-carry-borrow-differential", "word-times2-differential", "word-carry-emitter-differential")
NEG = ("fp-refuses-bogus", "word-refuses-bad-slot", "word-refuses-bad-arity")
HARNESS = r"""
package ghcjvm.compiler;
import java.lang.classfile.*;
import java.lang.constant.*;
import java.lang.reflect.Method;
import java.util.Arrays;
public final class W279Check {
  static final ClassDesc CD = ClassDesc.of("ghcjvm.compiler.W279Gen");
  static final MethodTypeDesc DD_I = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_double, ConstantDescs.CD_double); static final MethodTypeDesc DDD_I = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_double, ConstantDescs.CD_double, ConstantDescs.CD_double); static final MethodTypeDesc LL_I = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_long, ConstantDescs.CD_long); static final MethodTypeDesc LL_A = MethodTypeDesc.of(ConstantDescs.CD_long.arrayType(), ConstantDescs.CD_long, ConstantDescs.CD_long);
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Object call(Method m, Object... a) { try { return m.invoke(null, a); } catch (ReflectiveOperationException e) { throw new RuntimeException(e); } }
  static void intRetBody(CodeBuilder code, java.util.function.Consumer<Label> emit) {
    Label t = code.newLabel(), e = code.newLabel();
    emit.accept(t); code.iconst_0(); code.goto_(e); code.labelBinding(t); code.iconst_1(); code.labelBinding(e); code.ireturn();
  }
  static void pairBody(CodeBuilder code, Primops.Emitter e, int r0, int r1) { e.emit(code, new int[] {0, 2}, new int[] {r0, r1}); code.bipush(2); code.newarray(TypeKind.LONG); code.astore(8); code.aload(8); code.iconst_0(); code.lload(r0); code.lastore(); code.aload(8); code.iconst_1(); code.lload(r1); code.lastore(); code.aload(8); code.areturn(); }
  static byte[] gen() {
    Primops.Emitter tw = new WordArithmeticFamily().emitters().get("timesWord2#");
    return ClassFile.of().build(CD, cb -> {
      cb.withMethodBody("ltD", DD_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
        code.dload(0); code.dload(2);
        intRetBody(code, t -> FloatLaneLowering.emitFpCmpBranchFused("<##", code, t));
      });
      cb.withMethodBody("mulLt", DDD_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
        code.dload(4); code.dload(0); code.dload(2);
        intRetBody(code, t -> FloatLaneLowering.emitFpBinaryCmpBranch("*##", "<##", code, t));
      });
      cb.withMethodBody("addCarry", LL_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
        intRetBody(code, t -> WordArithmeticFamily.emitWordCarryBranch(code, false, 0, 2, t));
      });
      cb.withMethodBody("subBorrow", LL_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
        intRetBody(code, t -> WordArithmeticFamily.emitWordCarryBranch(code, true, 0, 2, t));
      });
      cb.withMethodBody("tw", LL_A, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> pairBody(code, tw, 4, 6));
      java.util.Map<String, Primops.Emitter> em = new WordArithmeticFamily().emitters();
      cb.withMethodBody("addC", LL_A, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> pairBody(code, em.get("addWordC#"), 4, 6));
      cb.withMethodBody("subC", LL_A, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> pairBody(code, em.get("subWordC#"), 4, 6));
      cb.withMethodBody("plus2", LL_A, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> pairBody(code, em.get("plusWord2#"), 4, 6));
    });
  }
  static final class L extends ClassLoader { Class<?> def(byte[] b) { return defineClass("ghcjvm.compiler.W279Gen", b, 0, b.length); } }
  public static void main(String[] args) throws Exception {
    byte[] bytes = gen();
    String asText = new String(bytes, java.nio.charset.StandardCharsets.ISO_8859_1);
    Class<?> g = new L().def(bytes);
    Method ltD = g.getMethod("ltD", double.class, double.class), mulLt = g.getMethod("mulLt", double.class, double.class, double.class), addCarry = g.getMethod("addCarry", long.class, long.class), subBorrow = g.getMethod("subBorrow", long.class, long.class);
    Method tw = g.getMethod("tw", long.class, long.class), addC = g.getMethod("addC", long.class, long.class), subC = g.getMethod("subC", long.class, long.class), plus2 = g.getMethod("plus2", long.class, long.class); ltD.setAccessible(true); mulLt.setAccessible(true); addCarry.setAccessible(true); subBorrow.setAccessible(true); tw.setAccessible(true); addC.setAccessible(true); subC.setAccessible(true); plus2.setAccessible(true);
    leg("fp-lt-differential", () -> {
      double[] vs = {-2.0, -0.0, 0.0, 1.5, Double.NaN, Double.POSITIVE_INFINITY, Double.NEGATIVE_INFINITY};
      for (double x : vs) for (double y : vs)
        yes((Integer) call(ltD, x, y) == (x < y ? 1 : 0), "lt " + x + " " + y);
      yes(!asText.contains("valueOf") && !asText.contains("java/lang/Double"), "boxing in fp bytecode");
    });
    leg("fp-mul-lt-differential", () -> {
      double[][] cs = {{2, 3, 7}, {2, 3, 6}, {-1, 3, -4}, {Double.NaN, 1, 0}, {1e308, 10, 1}};
      for (double[] c : cs) yes((Integer) call(mulLt, c[0], c[1], c[2]) == (c[0] * c[1] < c[2] ? 1 : 0), Arrays.toString(c));
    });
    leg("word-carry-borrow-differential", () -> {
      long[] vs = {0, 1, -1, Long.MIN_VALUE, Long.MAX_VALUE, 0x123456789ABCDEFL};
      for (long a : vs) for (long b : vs) {
        yes((Integer) call(addCarry, a, b) == (Long.compareUnsigned(a + b, a) < 0 ? 1 : 0), "carry " + a + " " + b);
        yes((Integer) call(subBorrow, a, b) == (Long.compareUnsigned(a, b) < 0 ? 1 : 0), "borrow " + a + " " + b);
      }
    });
    leg("word-times2-differential", () -> {
      long[] vs = {0, 1, -1, Long.MIN_VALUE, Long.MAX_VALUE, 0x123456789ABCDEFL, -3};
      for (long a : vs) for (long b : vs) {
        long[] r = (long[]) call(tw, a, b);
        yes(r[0] == Math.unsignedMultiplyHigh(a, b) && r[1] == a * b, "timesWord2 " + a + " " + b);
      }
    });
    leg("word-carry-emitter-differential", () -> { long[] vs = {0, 1, -1, Long.MIN_VALUE, Long.MAX_VALUE, 0x123456789ABCDEFL};
      for (long a : vs) for (long b : vs) {
        long[] rc = (long[]) call(addC, a, b), rs = (long[]) call(subC, a, b), rp = (long[]) call(plus2, a, b);
        yes(rc[0] == a + b && rc[1] == (Long.compareUnsigned(a + b, a) < 0 ? 1 : 0), "addWordC");
        yes(rs[0] == a - b && rs[1] == (Long.compareUnsigned(a, b) < 0 ? 1 : 0), "subWordC");
        yes(rp[0] == (Long.compareUnsigned(a + b, a) < 0 ? 1 : 0) && rp[1] == a + b, "plusWord2");
      }
    });
    leg("fp-refuses-bogus", () -> {
      for (String bad : new String[] {"bogus", "<#", ""}) {
        try { FloatLaneLowering.emitFpCmpBranchFused(bad, null, null); throw new AssertionError("accepted " + bad); }
        catch (IllegalArgumentException expected) { }
      }
      try { FloatLaneLowering.emitFpBinaryCmpBranch("bogus", "<##", null, null); throw new AssertionError("accepted arith"); } catch (IllegalArgumentException expected) { }
      try { FloatLaneLowering.emitFpBinaryCmpBranch("+##", "bogus", null, null); throw new AssertionError("accepted cmp"); } catch (IllegalArgumentException expected) { }
    });
    leg("word-refuses-bad-slot", () -> {
      try { WordArithmeticFamily.emitWordCarryBranch(null, false, -1, 2, null); throw new AssertionError("accepted slot"); }
      catch (IllegalArgumentException expected) { }
      try { WordArithmeticFamily.emitWordCarryBranch(null, true, 0, 0x10000, null); throw new AssertionError("accepted slot2"); } catch (IllegalArgumentException expected) { }
      try { WordArithmeticFamily.emitWordCarryBranch(null, false, 0, 2, null); throw new AssertionError("accepted null"); } catch (NullPointerException expected) { }
    });
    leg("word-refuses-bad-arity", () -> {
      Primops.Emitter twE = new WordArithmeticFamily().emitters().get("timesWord2#");
      try { twE.emit(null, new int[] {0}, new int[] {4, 6}); throw new AssertionError("accepted arity"); } catch (IllegalArgumentException expected) { }
    });
    System.out.println(fails == 0 ? "W279 SUMMARY ok" : "W279 SUMMARY failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class SourcePins(unittest.TestCase):
    def test_fused_helpers_and_dup2(self):
        f = FLOAT.read_text(encoding="utf-8"); w = WORD.read_text(encoding="utf-8")
        for tok in ("emitFpCmpBranchFused", "emitFpBinaryCmpBranch"):
            self.assertIn(tok, f, "FloatLaneLowering missing: " + tok)
        for tok in ("emitWordCarryBranch", "dup2"):
            self.assertIn(tok, w, "WordArithmeticFamily missing: " + tok)
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    def test_harness_differential(self):
        comp = ROOT / ".build" / "jvm" / "compiler"
        if not (shutil.which("java") and shutil.which("javac") and (comp / "ghcjvm/compiler/FloatLaneLowering.class").is_file()):
            self.skipTest("no JDK or compiler-build-fast classes: W279 run deferred")
        with tempfile.TemporaryDirectory(prefix="w279-check-") as tmp:
            src = Path(tmp) / "ghcjvm" / "compiler" / "W279Check.java"; src.parent.mkdir(parents=True)
            src.write_text(HARNESS, encoding="utf-8")
            classes = cached_javac([src], classpath=[comp])
            proc = subprocess.run([shutil.which("java"), "-cp", f"{classes}:{comp}", "ghcjvm.compiler.W279Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:] + proc.stdout[-4000:])
        for marker in POS + NEG: self.assertIn("ok " + marker, proc.stdout, "missing leg: " + marker)
        self.assertNotIn("FAIL ", proc.stdout, proc.stdout[-4000:])
if __name__ == "__main__": unittest.main()
