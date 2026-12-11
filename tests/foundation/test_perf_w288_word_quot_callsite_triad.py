#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w288-e07: inlined quotRemWord2#/popCnt/clz/ctz call-sites + fixnum integer fastpaths.
Regression: quotRemWord2# restoring loop called Long.compareUnsigned 64x with branchy sub/next arms; realOp NPEd on a null name (totality break). (+): quotRemWord2# vs BigInteger 128/64 oracle (zero/large high words), word-bit opcode tables, integer binary/eager/unary/guard classification. (-): zero divisor, high word >= divisor, bad slots, near-miss/null names fail closed."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
COMP = ROOT / ".build/jvm/compiler"
SRC = [ROOT / f"jvm/compiler/src/ghcjvm/compiler/{n}.java" for n in
       ("WordQuotRem2Family", "WordBitCallSiteIntrinsic", "IntegerCallSiteIntrinsic")]
POS = ("wordquotrem2-branchless-regression", "wordquotrem2-differential", "wordbit-classification", "integer-fixnum-classification")
NEG = ("quotrem-refusals", "classification-fail-closed")
HARNESS = r"""
package ghcjvm.compiler;
import java.lang.classfile.*; import java.lang.constant.*; import java.math.BigInteger;
public final class W288Check {
  static final ClassDesc CD = ClassDesc.of("ghcjvm.compiler.W288Gen");
  static final MethodTypeDesc LLL_L = MethodTypeDesc.of(ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long, ConstantDescs.CD_long);
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Jstg.Ident id(String u, String m, String n) { return new Jstg.Ident("k", "binding", u, m, "v", n, null, -1); }
  static long[][] PAIRS = {{0,0,1},{0,-1L,1},{0,-1L,-1L},{0,123456789L,987654321L},{0,Long.MIN_VALUE,7},{1,0,3},{1,-1L,3},{5,-1L,7},{99,-1L,100},{0x7FFFFFFFFFFFFFFFL,Long.MIN_VALUE,Long.MIN_VALUE},{Long.MIN_VALUE,12345L,-5L},{1,Long.MIN_VALUE,-1L},{-6L,-1L,-5L},{-2L,0,-1L},{3,999L,1_000_000_007L}};
  static Class<?> gen() {
    byte[] b = ClassFile.of().build(CD, cb -> {
      Primops.Emitter e = new WordQuotRem2Family().emitters().get("quotRemWord2#");
      cb.withMethodBody("q", LLL_L, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, c -> { e.emit(c, new int[]{0,2,4}, new int[]{6,8}); c.lload(6); c.lreturn(); });
      cb.withMethodBody("r", LLL_L, ClassFile.ACC_PUBLIC | ClassFile.ACC_STATIC, c -> { e.emit(c, new int[]{0,2,4}, new int[]{6,8}); c.lload(8); c.lreturn(); });
    });
    return new ClassLoader() { Class<?> d(byte[] x) { return defineClass("ghcjvm.compiler.W288Gen", x, 0, x.length); } }.d(b);
  }
  static Object call(java.lang.reflect.Method m, long h, long l, long d) { try { return m.invoke(null, h, l, d); } catch (java.lang.reflect.InvocationTargetException e) { throw new RuntimeException(e.getCause()); } catch (ReflectiveOperationException e) { throw new RuntimeException(e); } }
  public static void main(String[] a) throws Exception {
    Class<?> g = gen();
    java.lang.reflect.Method q = g.getMethod("q", long.class, long.class, long.class), r = g.getMethod("r", long.class, long.class, long.class);
    leg("wordquotrem2-branchless-regression", () -> {
      String src; try { src = java.nio.file.Files.readString(java.nio.file.Path.of("jvm/compiler/src/ghcjvm/compiler/WordQuotRem2Family.java")); } catch (java.io.IOException e) { throw new RuntimeException(e); }
      yes(src.contains("emitUnsignedGeCmp"), "loop cmp helper missing");
      long n = src.split("compareUnsigned", -1).length - 1;
      yes(n == 1, "compareUnsigned sites=" + n + " want guard-only 1");
      for (long[] p : PAIRS) if (p[0] != 0) {
        BigInteger m64 = new BigInteger("FFFFFFFFFFFFFFFF", 16); BigInteger n128 = BigInteger.valueOf(p[0]).and(m64).shiftLeft(64).add(BigInteger.valueOf(p[1]).and(m64));
        BigInteger dd = BigInteger.valueOf(p[2]).and(new BigInteger("FFFFFFFFFFFFFFFF", 16));
        yes((Long) call(q, p[0], p[1], p[2]) == n128.divide(dd).longValue(), "q hi=" + p[0]);
        yes((Long) call(r, p[0], p[1], p[2]) == n128.remainder(dd).longValue(), "r hi=" + p[0]); } });
    leg("wordquotrem2-differential", () -> { for (long[] p : PAIRS) {
      BigInteger mask = new BigInteger("FFFFFFFFFFFFFFFF", 16);
      BigInteger n128 = BigInteger.valueOf(p[0]).and(mask).shiftLeft(64).add(BigInteger.valueOf(p[1]).and(mask));
      BigInteger dd = BigInteger.valueOf(p[2]).and(mask);
      yes((Long) call(q, p[0], p[1], p[2]) == n128.divide(dd).longValue(), "q " + p[0] + "," + p[1] + "," + p[2]);
      yes((Long) call(r, p[0], p[1], p[2]) == n128.remainder(dd).longValue(), "r " + p[0] + "," + p[1] + "," + p[2]); } });
    leg("quotrem-refusals", () -> {
      try { call(q, 0, 5, 0); throw new AssertionError("zero divisor accepted"); } catch (RuntimeException e) { yes(e.getCause() instanceof ArithmeticException, "zero cause " + e.getCause()); }
      try { call(q, 3, 5, 3); throw new AssertionError("hi>=d accepted"); } catch (RuntimeException e) { yes(e.getCause() instanceof ArithmeticException, "hi cause " + e.getCause()); }
      Primops.Emitter e = new WordQuotRem2Family().emitters().get("quotRemWord2#");
      Runnable[] bad = {() -> e.emit(null, new int[]{0,2,4}, new int[]{6,8}), () -> e.emit(null, new int[]{0,2}, new int[]{6,8}),
        () -> e.emit(null, new int[]{-1,2,4}, new int[]{6,8}), () -> e.emit(null, new int[]{0,2,4}, new int[]{0x10000,8}),
        () -> e.emit(null, null, new int[]{6,8}), () -> e.emit(null, new int[]{0,2,4}, null)};
      for (Runnable x : bad) { try { x.run(); throw new AssertionError("accepted bad shape"); } catch (IllegalArgumentException expected) { } } });
    leg("wordbit-classification", () -> {
      Object[][] sb = {{"byteSwap64", WordBitCallSiteIntrinsic.BSWAP64}, {"bitReverse64", WordBitCallSiteIntrinsic.BREV64}, {"byteSwap", WordBitCallSiteIntrinsic.BSWAP}, {"bitReverse", WordBitCallSiteIntrinsic.BREV}, {"byteSwap32", WordBitCallSiteIntrinsic.BSWAP32}, {"byteSwap16", WordBitCallSiteIntrinsic.BSWAP16}};
      for (Object[] p : sb) yes(WordBitCallSiteIntrinsic.sameBoxOp((String) p[0]) == (Integer) p[1], "sameBox " + p[0]);
      Object[][] io = {{"$fBitsWord64_$cpopCount", WordBitCallSiteIntrinsic.POPCOUNT64}, {"$fFiniteBitsWord64_$ccountLeadingZeros", WordBitCallSiteIntrinsic.CLZ64}, {"$fFiniteBitsWord64_$ccountTrailingZeros", WordBitCallSiteIntrinsic.CTZ64}, {"$fBitsWord_$cpopCount", WordBitCallSiteIntrinsic.POPCOUNT}, {"$fFiniteBitsWord_$ccountLeadingZeros", WordBitCallSiteIntrinsic.CLZ}, {"$fFiniteBitsWord_$ccountTrailingZeros", WordBitCallSiteIntrinsic.CTZ}};
      for (Object[] p : io) yes(WordBitCallSiteIntrinsic.intOp((String) p[0]) == (Integer) p[1], "intOp " + p[0]);
      for (Object[] p : sb) yes(WordBitCallSiteIntrinsic.isWordBitOp((String) p[0]), "isWordBitOp " + p[0]);
      for (Object[] p : io) yes(WordBitCallSiteIntrinsic.isWordBitOp((String) p[0]), "isWordBitOp " + p[0]);
      yes(WordBitCallSiteIntrinsic.isKnownWordFun(id(WordBitCallSiteIntrinsic.UNIT, WordBitCallSiteIntrinsic.MODULE, "byteSwap64")), "known fun");
      yes(!WordBitCallSiteIntrinsic.isWordBitSite(id(WordBitCallSiteIntrinsic.UNIT, WordBitCallSiteIntrinsic.MODULE, "$fBitsWord_$cpopCount"), java.util.List.of()), "site arity0 accepted");
      yes(!WordBitCallSiteIntrinsic.isWordBitSite(id(WordBitCallSiteIntrinsic.UNIT, WordBitCallSiteIntrinsic.MODULE, "$fBitsWord_$cpopCount"), null), "site null args"); });
    leg("integer-fixnum-classification", () -> {
      Object[][] bin = {{"integerAdd", IntegerCallSiteIntrinsic.ADD}, {"integerSub", IntegerCallSiteIntrinsic.SUB}, {"integerMul", IntegerCallSiteIntrinsic.MUL}, {"integerXor", IntegerCallSiteIntrinsic.XOR}, {"integerAnd", IntegerCallSiteIntrinsic.AND}, {"integerOr", IntegerCallSiteIntrinsic.OR}, {"orInteger", IntegerCallSiteIntrinsic.OR}, {"andInteger", IntegerCallSiteIntrinsic.AND}, {"xorInteger", IntegerCallSiteIntrinsic.XOR}, {"integerQuot", IntegerCallSiteIntrinsic.QUOT}, {"integerRem", IntegerCallSiteIntrinsic.REM}, {"integerDiv", IntegerCallSiteIntrinsic.DIV}, {"integerMod", IntegerCallSiteIntrinsic.MOD}, {"integerGcd", IntegerCallSiteIntrinsic.GCD}};
      for (Object[] p : bin) yes(IntegerCallSiteIntrinsic.binaryOp((String) p[0]) == (Integer) p[1], "binaryOp " + p[0]);
      for (int op : new int[]{IntegerCallSiteIntrinsic.ADD, IntegerCallSiteIntrinsic.SUB, IntegerCallSiteIntrinsic.MUL, IntegerCallSiteIntrinsic.XOR, IntegerCallSiteIntrinsic.AND, IntegerCallSiteIntrinsic.OR}) yes(IntegerCallSiteIntrinsic.isBinaryTotal(op), "total " + op);
      for (int op : new int[]{IntegerCallSiteIntrinsic.QUOT, IntegerCallSiteIntrinsic.REM, IntegerCallSiteIntrinsic.DIV, IntegerCallSiteIntrinsic.MOD, IntegerCallSiteIntrinsic.GCD}) yes(!IntegerCallSiteIntrinsic.isBinaryTotal(op), "not total " + op);
      for (int op : new int[]{IntegerCallSiteIntrinsic.QUOT, IntegerCallSiteIntrinsic.REM, IntegerCallSiteIntrinsic.DIV, IntegerCallSiteIntrinsic.MOD}) { yes(IntegerCallSiteIntrinsic.needsDivisorGuard(op), "divguard " + op); yes(!IntegerCallSiteIntrinsic.needsOverflowGuard(op), "no ovf " + op); }
      for (int op : new int[]{IntegerCallSiteIntrinsic.ADD, IntegerCallSiteIntrinsic.SUB, IntegerCallSiteIntrinsic.MUL}) { yes(IntegerCallSiteIntrinsic.needsOverflowGuard(op), "ovf " + op); yes(!IntegerCallSiteIntrinsic.needsDivisorGuard(op), "no divguard " + op); }
      String[] eager = {"integerAdd","integerSub","integerMul","integerXor","integerAnd","integerOr","integerAbs","integerNegate","integerSignum","integerFromInt","integerFromInt#","integerFromWord#"};
      for (String n : eager) yes(IntegerCallSiteIntrinsic.isEagerWorker(n), "eager " + n);
      yes(IntegerCallSiteIntrinsic.eagerArity("integerAdd") == 2 && IntegerCallSiteIntrinsic.eagerArity("integerAbs") == 1 && IntegerCallSiteIntrinsic.eagerArity("integerFromWord#") == 1, "eager arity");
      yes(IntegerCallSiteIntrinsic.unaryOp("integerNegate") == IntegerCallSiteIntrinsic.NEGATE, "unary negate");
      yes(IntegerCallSiteIntrinsic.unaryOp("integerAbs") == IntegerCallSiteIntrinsic.ABS, "unary abs");
      yes(IntegerCallSiteIntrinsic.unaryOp("integerSignum") == IntegerCallSiteIntrinsic.SIGNUM, "unary signum");
      yes(IntegerCallSiteIntrinsic.realOp(id(IntegerCallSiteIntrinsic.UNIT, IntegerCallSiteIntrinsic.REAL_MODULE, "$w$sreduce")) == IntegerCallSiteIntrinsic.REAL_REDUCE, "real reduce");
      yes(IntegerCallSiteIntrinsic.realOp(id(IntegerCallSiteIntrinsic.UNIT, IntegerCallSiteIntrinsic.REAL_MODULE, "$w$s%")) == IntegerCallSiteIntrinsic.REAL_PERCENT, "real percent");
      yes(IntegerCallSiteIntrinsic.realOp(id(IntegerCallSiteIntrinsic.UNIT, IntegerCallSiteIntrinsic.REAL_MODULE, "$w$s$c+")) == IntegerCallSiteIntrinsic.REAL_PLUS, "real plus");
      yes(IntegerCallSiteIntrinsic.pairOp("quotRemInteger") == IntegerCallSiteIntrinsic.QUOT_REM && IntegerCallSiteIntrinsic.pairOp("divModInteger") == IntegerCallSiteIntrinsic.DIV_MOD, "pair ops"); });
    leg("classification-fail-closed", () -> {
      String[] miss = {"byteSwap64 ", "ByteSwap64", "$fBitsWord32_$cpopCount", "$fFiniteBitsWord32_$ccountLeadingZeros", "", "popCount", "integerAd", "integerQuotRem", "quotRemWord2#"};
      for (String n : miss) { yes(WordBitCallSiteIntrinsic.sameBoxOp(n) == -1 && WordBitCallSiteIntrinsic.intOp(n) == -1 && !WordBitCallSiteIntrinsic.isWordBitOp(n), "word miss " + n);
        yes(IntegerCallSiteIntrinsic.unaryOp(n) == -1, "unary miss " + n); }
      yes(WordBitCallSiteIntrinsic.sameBoxOp(null) == -1 && WordBitCallSiteIntrinsic.intOp(null) == -1 && !WordBitCallSiteIntrinsic.isWordBitOp(null), "word null");
      yes(IntegerCallSiteIntrinsic.binaryOp(null) == -1 && IntegerCallSiteIntrinsic.binaryOp("integerMulx") == -1 && !IntegerCallSiteIntrinsic.isEagerWorker(null) && !IntegerCallSiteIntrinsic.isEagerWorker("integerQuot"), "int miss");
      yes(IntegerCallSiteIntrinsic.realOp(null) == -1, "real null fun");
      yes(IntegerCallSiteIntrinsic.realOp(id(IntegerCallSiteIntrinsic.UNIT, IntegerCallSiteIntrinsic.REAL_MODULE, null)) == -1, "real null name");
      yes(IntegerCallSiteIntrinsic.realOp(id(IntegerCallSiteIntrinsic.UNIT, "GHC.Internal.Word", "$w$sreduce")) == -1, "real wrong module");
      yes(!WordBitCallSiteIntrinsic.isKnownWordFun(null) && !IntegerCallSiteIntrinsic.isKnownIntegerFun(null), "known null");
      yes(!IntegerCallSiteIntrinsic.needsDivisorGuard(-1) && !IntegerCallSiteIntrinsic.needsOverflowGuard(999), "guard range"); });
    System.out.println(fails == 0 ? "W288 SUMMARY ok" : "W288 SUMMARY failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class SourcePins(unittest.TestCase):
    def test_helpers_present(self) -> None:
        w, b, i = (p.read_text() for p in SRC)
        for frag in ("emitUnsignedGeCmp", "quotRemWord2#"):
            self.assertIn(frag, w)
        for frag in ("isWordBitOp3", "sameBoxOp"):
            self.assertIn(frag, b)
        for frag in ("unaryOp", "needsDivisorGuard", "needsOverflowGuard", "NEGATE"):
            self.assertIn(frag, i)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    def test_harness_differential(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        self.assertTrue((COMP / "ghcjvm/compiler/Primops.class").is_file(), "prebuilt compiler classes missing")
        with tempfile.TemporaryDirectory(prefix="w288-e07-") as tmp:
            src = Path(tmp) / "ghcjvm" / "compiler" / "W288Check.java"; src.parent.mkdir(parents=True)
            src.write_text(HARNESS, encoding="utf-8")
            classes = cached_javac([src, *SRC], classpath=[COMP, ROOT / ".build/jvm/rts"])
            proc = subprocess.run([shutil.which("java"), "-cp", f"{classes}:{COMP}:{ROOT / '.build/jvm/rts'}", "ghcjvm.compiler.W288Check"],
                                  cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0, proc.stderr[-4000:] + proc.stdout[-4000:])
        for marker in POS + NEG:
            self.assertIn("ok " + marker, proc.stdout, "missing leg: " + marker)
        self.assertNotIn("FAIL ", proc.stdout, proc.stdout[-4000:])
if __name__ == "__main__":
    unittest.main()
