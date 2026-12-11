#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w288-e06: fused Int#/Word# case scrutinees without 0/1 store hops.
Regression: signed cmp had only stack-top selectCmp, add/sub overflow + mulIntMayOflo# materialized a flag word, word carry had no stack select, word shifts/timesWord2# needed a result store; New slot forms leave the 0/1 (or shifted/product word) on the stack or branch straight to isTrue/isFalse; dup2_x2 reuses stacked operand pairs. (+): all six signed relations, add/sub overflow edges, mul-oflo branch, word carry/borrow, logical shifts, wide multiply halves vs Java oracles. (-): bogus names, null builders/labels, bad slots refuse pre-emission."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
COMP = ROOT / ".build/jvm/compiler"
SRC = [ROOT / f"jvm/compiler/src/ghcjvm/compiler/{n}.java" for n in
       ("CompareFamily", "IntFamily", "WordArithmeticFamily")]
POS = ("signed-select-slots", "int-overflow-select", "muloflo-branch-differential", "word-carry-select", "word-shift-times-select", "registered-emitter-regression")
NEG = ("fused-refuses-bad-shape",)
HARNESS = r"""
package ghcjvm.compiler;
import java.lang.classfile.*; import java.lang.constant.*; import java.lang.reflect.Method;
import java.math.BigInteger; import java.util.function.BiConsumer;
public final class W288Check {
  static final ClassDesc CD = ClassDesc.of("ghcjvm.compiler.W288Gen");
  static final MethodTypeDesc LL_I = MethodTypeDesc.of(ConstantDescs.CD_int, ConstantDescs.CD_long, ConstantDescs.CD_long);
  static final MethodTypeDesc LL_L = MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long);
  static final String[] SN = {"==#", "/=#", "<#", "<=#", ">#", ">=#"};
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } } static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Object call(Method m, Object... a) { try { return m.invoke(null, a); } catch (ReflectiveOperationException e) { throw new RuntimeException(e); } }
  static boolean srel(int i, long x, long y) { return switch (i) { case 0 -> x == y; case 1 -> x != y; case 2 -> x < y; case 3 -> x <= y; case 4 -> x > y; default -> x >= y; }; }
  static boolean fits(BigInteger r) { return r.compareTo(BigInteger.valueOf(Long.MAX_VALUE)) <= 0 && r.compareTo(BigInteger.valueOf(Long.MIN_VALUE)) >= 0; }
  static boolean ovf(boolean sub, long x, long y) { return !fits(sub ? BigInteger.valueOf(x).subtract(BigInteger.valueOf(y)) : BigInteger.valueOf(x).add(BigInteger.valueOf(y))); } static boolean mulOvf(long x, long y) { return !fits(BigInteger.valueOf(x).multiply(BigInteger.valueOf(y))); }
  static void twoRet(CodeBuilder code, BiConsumer<Label, Label> emit) {
    Label t = code.newLabel(), f = code.newLabel();
    emit.accept(t, f); code.labelBinding(t); code.bipush(10); code.ireturn();
    code.labelBinding(f); code.bipush(20); code.ireturn();
  }
  static void emitReg(String fam, String op, int[] a, int[] r, CodeBuilder code) { Primops.Emitter e = fam.equals("int") ? new IntFamily().emitters().get(op) : new WordArithmeticFamily().emitters().get(op); if (e == null) throw new AssertionError("no emitter " + op); e.emit(code, a, r); }
  static Method m(Class<?> g, String n) throws Exception { Method r = g.getMethod(n, long.class, long.class); r.setAccessible(true); return r; }
  static byte[] gen() {
    return ClassFile.of().build(CD, cb -> {
      for (int i = 0; i < 6; i++) { final String nm = SN[i];
        cb.withMethodBody("s" + i, LL_L, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> { CompareFamily.emitSignedCmpSelect(code, nm, 0, 2); code.lreturn(); }); }
      for (boolean sub : new boolean[] {false, true}) { final boolean s2 = sub; final String suf = sub ? "sub" : "add";
        cb.withMethodBody("ovfF" + suf, LL_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> { IntFamily.emitAddSubIntCSelect(code, s2, 0, 2, 4); code.ireturn(); });
        cb.withMethodBody("ovfR" + suf, LL_L, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> { IntFamily.emitAddSubIntCSelect(code, s2, 0, 2, 4); code.pop(); code.lload(4); code.lreturn(); });
        cb.withMethodBody("wc" + suf, LL_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> { WordArithmeticFamily.emitWordCarrySelect(code, s2, 0, 2); code.ireturn(); }); }
      cb.withMethodBody("mulBr", LL_I, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code ->
        twoRet(code, (t, f) -> IntFamily.emitMulIntMayOfloBranches(code, 0, 2, 4, t, f)));
      cb.withMethodBody("shr", LL_L, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> { WordArithmeticFamily.emitWordShiftSelect(code, true, 0, 2); code.lreturn(); }); cb.withMethodBody("shl", LL_L, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> { WordArithmeticFamily.emitWordShiftSelect(code, false, 0, 2); code.lreturn(); });
      cb.withMethodBody("thi", LL_L, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> { WordArithmeticFamily.emitTimesWord2Select(code, true, 0, 2); code.lreturn(); }); cb.withMethodBody("tlo", LL_L, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> { WordArithmeticFamily.emitTimesWord2Select(code, false, 0, 2); code.lreturn(); });
      String[][] regs = {{"regMulFlag", "int", "mulIntMayOflo#", "4", "4"}, {"regTimesHi", "int", "timesInt2#", "6", "4,6,8"}, {"regTimesLo", "int", "timesInt2#", "8", "4,6,8"}, {"regSubLo", "word", "subWordC#", "4", "4,6"}, {"regSubBo", "word", "subWordC#", "6", "4,6"}, {"regThi", "word", "timesWord2#", "4", "4,6"}, {"regTlo", "word", "timesWord2#", "6", "4,6"}};
      for (String[] rg : regs) {
        cb.withMethodBody(rg[0], LL_L, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, code -> {
          int[] rr = java.util.Arrays.stream(rg[4].split(",")).mapToInt(Integer::parseInt).toArray();
          emitReg(rg[1], rg[2], new int[] {0, 2}, rr, code); code.lload(Integer.parseInt(rg[3])); code.lreturn(); }); }
    });
  }
  static final class L extends ClassLoader { Class<?> def(byte[] b) { return defineClass("ghcjvm.compiler.W288Gen", b, 0, b.length); } }
  public static void main(String[] args) throws Exception {
    byte[] bytes = gen();
    String asText = new String(bytes, java.nio.charset.StandardCharsets.ISO_8859_1);
    Class<?> g = new L().def(bytes);
    long[] vs = {0, 1, -1, 2, -3, Long.MIN_VALUE, Long.MAX_VALUE, 0x123456789ABCDEFL, -0x7FFFFFFFFFFFFFFFL};
    Method[] sm = new Method[6];
    for (int i = 0; i < 6; i++) sm[i] = m(g, "s" + i);
    Method addF = m(g, "ovfFadd"), subF = m(g, "ovfFsub"), addR = m(g, "ovfRadd"), subR = m(g, "ovfRsub"), mulBr = m(g, "mulBr");
    Method wcAdd = m(g, "wcadd"), wcSub = m(g, "wcsub"), shr = m(g, "shr"), shl = m(g, "shl"), thi = m(g, "thi"), tlo = m(g, "tlo");
    Method regMul = m(g, "regMulFlag"), regHi = m(g, "regTimesHi"), regLo = m(g, "regTimesLo"), regSubLo = m(g, "regSubLo"), regSubBo = m(g, "regSubBo"), regThi = m(g, "regThi"), regTlo = m(g, "regTlo");
    leg("signed-select-slots", () -> { for (int i = 0; i < 6; i++) for (long x : vs) for (long y : vs) yes((Long) call(sm[i], x, y) == (srel(i, x, y) ? 1L : 0L), SN[i] + " " + x + " " + y); });
    leg("int-overflow-select", () -> { for (long x : vs) for (long y : vs) {
      yes((Integer) call(addF, x, y) == (ovf(false, x, y) ? 1 : 0), "addF " + x + " " + y);
      yes((Integer) call(subF, x, y) == (ovf(true, x, y) ? 1 : 0), "subF " + x + " " + y);
      yes((Long) call(addR, x, y) == x + y, "addR " + x + " " + y); yes((Long) call(subR, x, y) == x - y, "subR " + x + " " + y); } });
    leg("muloflo-branch-differential", () -> { for (long x : vs) for (long y : vs) yes((Integer) call(mulBr, x, y) == (mulOvf(x, y) ? 10 : 20), "mulBr " + x + " " + y); });
    leg("word-carry-select", () -> { for (long x : vs) for (long y : vs) {
      yes((Integer) call(wcAdd, x, y) == (Long.compareUnsigned(x + y, x) < 0 ? 1 : 0), "wcadd " + x + " " + y);
      yes((Integer) call(wcSub, x, y) == (Long.compareUnsigned(x, y) < 0 ? 1 : 0), "wcsub " + x + " " + y); } });
    leg("word-shift-times-select", () -> { long[] ns = {0, 1, 31, 63, 64, 65, -1};
      for (long x : vs) for (long n : ns) { yes((Long) call(shr, x, n) == x >>> (int) n, "shr " + x + " " + n); yes((Long) call(shl, x, n) == x << (int) n, "shl " + x + " " + n); }
      for (long x : vs) for (long y : vs) { yes((Long) call(thi, x, y) == Math.unsignedMultiplyHigh(x, y), "thi " + x + " " + y); yes((Long) call(tlo, x, y) == x * y, "tlo " + x + " " + y); }
      yes(!asText.contains("valueOf") && !asText.contains("tagToEnum"), "boxed shape in bytecode"); });
    leg("registered-emitter-regression", () -> { for (long x : vs) for (long y : vs) {
      yes((Long) call(regMul, x, y) == (mulOvf(x, y) ? 1L : 0L), "regMul " + x + " " + y);
      yes((Long) call(regHi, x, y) == Math.multiplyHigh(x, y), "regHi " + x + " " + y);
      yes((Long) call(regLo, x, y) == x * y, "regLo " + x + " " + y);
      yes((Long) call(regSubLo, x, y) == x - y, "regSubLo " + x + " " + y);
      yes((Long) call(regSubBo, x, y) == (Long.compareUnsigned(x, y) < 0 ? 1L : 0L), "regSubBo " + x + " " + y);
      yes((Long) call(regThi, x, y) == Math.unsignedMultiplyHigh(x, y), "regThi " + x + " " + y);
      yes((Long) call(regTlo, x, y) == x * y, "regTlo " + x + " " + y); } });
    leg("fused-refuses-bad-shape", () -> {
      Runnable[] bad = {
        () -> CompareFamily.emitSignedCmpSelect(null, "bogus", 0, 2),
        () -> CompareFamily.emitSignedCmpSelect(null, "<#", -1, 2),
        () -> CompareFamily.emitSignedCmpSelect(null, "<#", 0, 2),
        () -> IntFamily.emitAddSubIntCSelect(null, false, 0, 2, 0x10000),
        () -> IntFamily.emitAddSubIntCSelect(null, true, 0, 2, 4),
        () -> IntFamily.emitMulIntMayOfloBranches(null, 0, 2, 4, null, null),
        () -> IntFamily.emitMulIntMayOfloBranches(null, -1, 2, 4, null, null),
        () -> WordArithmeticFamily.emitWordCarrySelect(null, false, 0, 0x10000),
        () -> WordArithmeticFamily.emitWordCarrySelect(null, true, 0, 2),
        () -> WordArithmeticFamily.emitWordShiftSelect(null, true, -1, 2),
        () -> WordArithmeticFamily.emitWordShiftSelect(null, false, 0, 2),
        () -> WordArithmeticFamily.emitTimesWord2Select(null, true, 0, -1),
        () -> WordArithmeticFamily.emitTimesWord2Select(null, false, 0, 2)};
      for (Runnable r : bad) { try { r.run(); throw new AssertionError("accepted bad shape"); } catch (RuntimeException expected) { } }
    });
    System.out.println(fails == 0 ? "W288 SUMMARY ok" : "W288 SUMMARY failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class SourcePins(unittest.TestCase):
    def test_helpers_present(self) -> None:
        c, i, w = (p.read_text() for p in SRC)
        for frag in ("emitSignedCmpSelect", "checkCmpName"):
            self.assertIn(frag, c)
        for frag in ("emitAddSubIntCSelect", "emitMulIntMayOfloBranches", "overflowFlag"):
            self.assertIn(frag, i)
        for frag in ("emitWordCarrySelect", "emitWordShiftSelect", "emitTimesWord2Select"):
            self.assertIn(frag, w)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    def test_harness_differential(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        if not (COMP / "ghcjvm/compiler/IntFamily.class").is_file():
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
        with tempfile.TemporaryDirectory(prefix="w288-e06-") as tmp:
            src = Path(tmp) / "ghcjvm" / "compiler" / "W288Check.java"; src.parent.mkdir(parents=True)
            src.write_text(HARNESS, encoding="utf-8")
            classes = cached_javac([src], classpath=[COMP])
            proc = subprocess.run([shutil.which("java"), "-cp", f"{classes}:{COMP}", "ghcjvm.compiler.W288Check"],
                                  cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:] + proc.stdout[-4000:])
        for marker in POS + NEG:
            self.assertIn("ok " + marker, proc.stdout, "missing leg: " + marker)
        self.assertNotIn("FAIL ", proc.stdout, proc.stdout[-4000:])
if __name__ == "__main__":
    unittest.main()
