#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w287-e02): scalarized FP compare lanes in $pure workers.
Regression: FP comparisons materialized via a branch-to-0L/1L tail and FP-cmp
case scrutinees spilled into a word temp before dispatch; sqrtFloat# bits are
pinned. Positive: branchless emitFpCmpSelect + fused dual-target branches match
Haskell ordered/NaN polarity over NaN/-0.0/infinity corpus. Negative: bogus names
and null builder/labels refuse before any emission."""
from __future__ import annotations

import os, subprocess, sys, unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac

ROOT = Path(__file__).resolve().parents[2]
WORK = ROOT / ".build" / "w287-e02"
SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
JAVA = r'''
import ghcjvm.compiler.FloatLaneLowering; import java.lang.classfile.*; import java.lang.constant.*; import java.util.function.*;
import static java.lang.constant.ConstantDescs.*;
public class Harness {
  static final class L extends ClassLoader { Class<?> def(String n, byte[] b) { return defineClass(n, b, 0, b.length); } }
  static final L LOADER = new L();
  static void ck(String n, boolean c, String d) { if (!c) throw new AssertionError(n + ": " + d); }
  static int SEQ;
  static byte[] build(String name, MethodTypeDesc mt, Consumer<CodeBuilder> body) {
    return ClassFile.of().build(ClassDesc.of(name + (++SEQ)), cb -> cb.withMethodBody(
        "m", mt, java.lang.reflect.AccessFlag.PUBLIC.mask() | java.lang.reflect.AccessFlag.STATIC.mask(), body)); }
  static final java.util.Map<String, Class<?>> CACHE = new java.util.HashMap<>();
  static Object call(byte[] b, Class<?>[] sig, Object... args) {
    try { String nm = ClassFile.of().parse(b).thisClass().asSymbol().displayName();
      Class<?> g = CACHE.computeIfAbsent(nm, k -> LOADER.def(k, b));
      return g.getMethod("m", sig).invoke(null, args);
    } catch (ReflectiveOperationException e) { throw new AssertionError("gen", e); } }
  static final double[] DC = {0.0, -0.0, 1.0, -1.0, 2.5, -7.25, 1e300, Double.POSITIVE_INFINITY,
      Double.NEGATIVE_INFINITY, Double.NaN, Double.MIN_VALUE, Double.MAX_VALUE};
  static final String[] CMPS = {"==##", "/=##", "<##", "<=##", ">##", ">=##"},
      FCMPS = {"eqFloat#", "neFloat#", "ltFloat#", "leFloat#", "gtFloat#", "geFloat#"};
  static int expectD(String n, double a, double b) { return switch (n) {
    case "==##", "eqFloat#" -> a == b ? 1 : 0; case "/=##", "neFloat#" -> a != b ? 1 : 0;
    case "<##", "ltFloat#" -> a < b ? 1 : 0; case "<=##", "leFloat#" -> a <= b ? 1 : 0;
    case ">##", "gtFloat#" -> a > b ? 1 : 0; default -> a >= b ? 1 : 0; }; }
  static Consumer<CodeBuilder> dual(String name, boolean binaryCmp) { return cb -> {
    Label t = cb.newLabel(), f = cb.newLabel();
    if (binaryCmp) { String[] pr = name.split(" "); boolean fl = pr[1].endsWith("Float#");
      if (fl) { cb.fload(0); cb.fload(1); cb.fload(2); } else { cb.dload(0); cb.dload(2); cb.dload(4); }
      FloatLaneLowering.emitFpBinaryCmpBranches(pr[0], pr[1], cb, t, f); }
    else { cb.dload(0); cb.dload(2); FloatLaneLowering.emitFpCmpBranches(name, cb, t, f); }
    cb.labelBinding(t); cb.iconst_1(); cb.ireturn();
    cb.labelBinding(f); cb.iconst_0(); cb.ireturn(); }; }
  public static void main(String[] args) {
    var ddI = MethodTypeDesc.of(CD_int, CD_double, CD_double);
    var ffI = MethodTypeDesc.of(CD_int, CD_float, CD_float);
    switch (args[0]) {
      case "sqrt-corpus" -> {
        byte[] b = build("Gen", MethodTypeDesc.of(CD_float, CD_float), cb -> {
          cb.fload(0); FloatLaneLowering.emitFpUnary("sqrtFloat#", cb); cb.freturn(); });
        int[] pats = {0, 0x80000000, 0x3f800000, 0x40000000, 1, 0x007fffff, 0x7f7fffff, 0x7f800000,
            0xff800000, 0xbf800000, 0x7fc00000, 0xffc00001, 0x7f800001, 0x3fc00000};
        for (int p : pats) { float f = Float.intBitsToFloat(p); float want = (float) Math.sqrt((double) f);
          float got = (Float) call(b, new Class<?>[]{float.class}, f);
          ck("sqrtFloat#", Float.floatToRawIntBits(want) == Float.floatToRawIntBits(got), Integer.toHexString(p)); } }
      case "cmp-select" -> {
        for (String n : CMPS) { byte[] b = build("Gen", ddI, cb -> {
            cb.dload(0); cb.dload(2); FloatLaneLowering.emitFpCmpSelect(n, cb); cb.ireturn(); });
          for (double a : DC) for (double c : DC) {
            int got = (Integer) call(b, new Class<?>[]{double.class, double.class}, a, c);
            ck("cmpSelect " + n, got == expectD(n, a, c), a + " vs " + c); } }
        for (String n : FCMPS) { byte[] b = build("Gen", ffI, cb -> {
            cb.fload(0); cb.fload(1); FloatLaneLowering.emitFpCmpSelect(n, cb); cb.ireturn(); });
          for (double a : DC) for (double c : DC) { float fa = (float) a, fc = (float) c;
            int got = (Integer) call(b, new Class<?>[]{float.class, float.class}, fa, fc);
            ck("cmpSelect " + n, got == expectD(n, fa, fc), fa + " vs " + fc); } } }
      case "cmp-branches" -> {
        for (String n : CMPS) { byte[] b = build("Gen", ddI, dual(n, false));
          for (double a : DC) for (double c : DC) {
            int got = (Integer) call(b, new Class<?>[]{double.class, double.class}, a, c);
            ck("cmpBranches " + n, got == expectD(n, a, c), a + " vs " + c); } }
        String[][] bc = {{"+##", "<##"}, {"*##", ">=##"}, {"/##", "==##"}, {"minusFloat#", "gtFloat#"}};
        var dddI = MethodTypeDesc.of(CD_int, CD_double, CD_double, CD_double); var fffI = MethodTypeDesc.of(CD_int, CD_float, CD_float, CD_float);
        for (String[] pr : bc) { boolean fl = pr[1].endsWith("Float#");
          byte[] b = build("Gen", fl ? fffI : dddI, dual(pr[0] + " " + pr[1], true));
          for (double z : DC) for (double x : DC) for (double y : new double[]{2.0, -1.0, 0.0, Double.NaN}) {
            double r = switch (pr[0]) { case "+##" -> x + y; case "*##" -> x * y;
              case "/##" -> x / y; default -> x - y; };
            float fz = (float) z, fx = (float) x, fy = (float) y;
            float fr = switch (pr[0]) { case "+##" -> fx + fy; case "*##" -> fx * fy;
              case "/##" -> fx / fy; default -> fx - fy; };
            int got = (Integer) call(b, fl ? new Class<?>[]{float.class, float.class, float.class}
                : new Class<?>[]{double.class, double.class, double.class},
                fl ? new Object[]{fz, fx, fy} : new Object[]{z, x, y});
            int want = fl ? expectD(pr[1], fr, fz) : expectD(pr[1], r, z);
            ck("binCmp " + pr[0] + pr[1], got == want, z + " " + x + " " + y); } } }
      case "negative" -> {
        byte[] b = build("Gen", ddI, cb -> { cb.iconst_0(); cb.ireturn(); });
        try { build("Gen", ddI, cb -> FloatLaneLowering.emitFpUnary("bogus#", cb)); throw new AssertionError("bogus unary accepted"); }
        catch (IllegalArgumentException e) { ck("neg", e.getMessage().contains("bogus#"), e.getMessage()); }
        try { FloatLaneLowering.emitFpCmpSelect("<##", null); throw new AssertionError("null builder accepted"); }
        catch (NullPointerException e) { ck("neg", e.getMessage().contains("builder"), "msg"); }
        try { build("Gen", ddI, cb -> { cb.dload(0); cb.dload(2);
              FloatLaneLowering.emitFpCmpBranches("<##", cb, null, cb.newLabel()); cb.ireturn(); }); throw new AssertionError("null label accepted"); }
        catch (NullPointerException e) { ck("neg", e.getMessage().contains("isTrue"), "msg"); }
        try { build("Gen", ddI, cb -> { cb.dload(0); cb.dload(2); cb.dload(0);
              FloatLaneLowering.emitFpBinaryCmpBranches("bogus#", "<##", cb, cb.newLabel(), cb.newLabel()); cb.ireturn(); }); throw new AssertionError("bogus arith accepted"); }
        catch (IllegalArgumentException e) { ck("neg", e.getMessage().contains("bogus#"), e.getMessage()); }
        ck("neg sanity", b.length > 0, "empty"); }
      default -> throw new AssertionError("unknown case " + args[0]); }
    System.out.println("CASE-OK " + args[0]); }
}
'''

class W287PureFloatLanesTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.javac = resolve_javac(); cls.java = str(Path(cls.javac).parent / "java")
        assert Path(cls.java).is_file(), "java sibling of javac not found"
        WORK.mkdir(parents=True, exist_ok=True); src = WORK / "Harness.java"; src.write_text(JAVA, encoding="utf-8")
        prebuilt = [ROOT / ".build" / "jvm" / m for m in ("compiler", "rts")]
        assert all(p.is_dir() for p in prebuilt), "prebuilt .build/jvm classes required"
        cls.classes = cached_javac([SRC / "PureWorkerLowering.java", SRC / "FloatLaneLowering.java", src],
                                   classpath=prebuilt, javac_bin=cls.javac, timeout_s=300)
        cls.cp = os.pathsep.join([str(cls.classes), *map(str, prebuilt)])
    def run_case(self, case: str) -> None:
        p = subprocess.run([self.java, "-cp", self.cp, "Harness", case], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout[-2000:] + p.stderr[-2000:]); self.assertIn(f"CASE-OK {case}", p.stdout)
    def test_regression_worker_uses_branchless_and_fused_fp_compare(self) -> None:
        src = (SRC / "PureWorkerLowering.java").read_text(encoding="utf-8")
        self.assertTrue("emitFpCmpSelect" in src, "worker lacks branchless FP cmp select")
        self.assertTrue("emitFpCmpBranches" in src, "worker lacks fused FP cmp case dispatch"); self.run_case("sqrt-corpus")
    def test_positive_cmp_select_and_fused_branches_corpus(self) -> None:
        for case in ("cmp-select", "cmp-branches"):
            with self.subTest(case=case): self.run_case(case)
    def test_negative_refusals_fail_closed(self) -> None:
        self.run_case("negative"); self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
