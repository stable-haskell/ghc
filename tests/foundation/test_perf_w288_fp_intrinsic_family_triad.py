#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w288-e08): exp/log/sin/cos/sqrt route to JDK Math.*.
Regression: exp/log/sin/cos lanes emitted one ghcjvm.rts.NativeMath (J)J edge
(libm downcall stub, REFUSED in pure profile) instead of a direct Math.* call.
Positive: rerouted lanes emit Math.<op>(D)D with bit conversions only (sqrt in
Float/Double families likewise), no NativeMath edge; executed bits match the
Math.* oracle over +/-0, subnormal, infinity and NaN-payload corpus (+float
zero-extension); non-target lanes (tanDouble#, **##) keep the NativeMath edge.
Negative: wrong arity/null/negative slots refuse naming the primop (fail-closed)."""
from __future__ import annotations

import os, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s, resolve_javac

ROOT = Path(__file__).resolve().parents[2]
WORK = ROOT / ".build" / "w288-e08"
SRC = ROOT / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
JAVA = r'''
import ghcjvm.compiler.*; import java.lang.classfile.*; import java.lang.classfile.instruction.*;
import java.lang.constant.*; import java.lang.invoke.*;
import static java.lang.constant.ConstantDescs.CD_long; import static java.lang.constant.ConstantDescs.CD_void;
public class Harness {
  static final class L extends ClassLoader { Class<?> def(String n, byte[] b) { return defineClass(n, b, 0, b.length); } }
  static final L LOADER = new L(); static int SEQ;
  static void ck(String n, boolean c, String d) { if (!c) throw new AssertionError(n + ": " + d); }
  static java.util.Map<String, Primops.Emitter> emitters() {
    var out = new java.util.LinkedHashMap<String, Primops.Emitter>();
    out.putAll(new FloatFamily().emitters()); out.putAll(new DoubleFamily().emitters());
    out.putAll(new NativeMathFamily().emitters()); return out; }
  static byte[] build(Primops.Emitter e, boolean ret) { return build(e, ret, 1); }
  static byte[] build(Primops.Emitter e, boolean ret, int n) {
    var mt = ret ? MethodTypeDesc.of(CD_long, CD_long) : MethodTypeDesc.of(CD_void, n == 2 ? new ClassDesc[]{CD_long, CD_long} : new ClassDesc[]{CD_long});
    return ClassFile.of().build(ClassDesc.of("Gen" + (++SEQ)), cb -> cb.withMethodBody("m", mt,
      java.lang.reflect.AccessFlag.PUBLIC.mask() | java.lang.reflect.AccessFlag.STATIC.mask(), cb2 -> {
        int[] a = new int[n]; for (int i = 0; i < n; i++) a[i] = 2 + i * 2;
        for (int i = 0; i < n; i++) cb2.lload(i * 2);
        for (int i = n - 1; i >= 0; i--) cb2.lstore(a[i]);
        int res = 2 + n * 2; e.emit(cb2, a, new int[]{res});
        if (ret) { cb2.lload(res); cb2.lreturn(); } else cb2.return_(); })); }
  static java.util.List<String> invokes(byte[] b) {
    var out = new java.util.ArrayList<String>();
    for (var el : ClassFile.of().parse(b).methods().stream().flatMap(m -> m.code().stream())
        .flatMap(c -> c.elementStream()).toList())
      if (el instanceof InvokeInstruction iv)
        out.add(iv.method().owner().asInternalName() + "." + iv.method().name().stringValue()
            + iv.method().type().stringValue().replace(" ", ""));
    return out; }
  static MethodHandle stub(Primops.Emitter e) throws Exception {
    byte[] b = build(e, true); ck("verify", ClassFile.of().verify(b).isEmpty(), "verifier");
    Class<?> g = LOADER.def(ClassFile.of().parse(b).thisClass().asSymbol().displayName(), b);
    return MethodHandles.lookup().findStatic(g, "m", MethodType.methodType(long.class, long.class)); }
  static double mathD(String op, double x) { return switch (op) {
    case "exp" -> Math.exp(x); case "log" -> Math.log(x); case "sin" -> Math.sin(x);
    case "cos" -> Math.cos(x); default -> Math.sqrt(x); }; }
  static final String[][] DOPS = {{"expDouble#", "exp"}, {"logDouble#", "log"}, {"sinDouble#", "sin"},
      {"cosDouble#", "cos"}, {"sqrtDouble#", "sqrt"}};
  static final String[][] FOPS = {{"expFloat#", "exp"}, {"logFloat#", "log"}, {"sinFloat#", "sin"},
      {"cosFloat#", "cos"}, {"sqrtFloat#", "sqrt"}};
  static final long[] DC = {0L, 0x8000000000000000L, 0x3FF0000000000000L, 0xBFF0000000000000L,
      0x4004000000000000L, 0xC01D000000000000L, 1L, 0x000FFFFFFFFFFFFFL, 0x7FEFFFFFFFFFFFFFL,
      0x7FF0000000000000L, 0xFFF0000000000000L, 0x7FF8123456789ABCL, 0xFFF0000000000001L};
  static final long[] FC = {0L, 0x80000000L, 0x3F800000L, 0xBF800000L, 0x40200000L, 0xC0E80000L,
      1L, 0x007FFFFFL, 0x7F7FFFFFL, 0x7F800000L, 0xFF800000L, 0x7FC12345L, 0x7F800001L};
  public static void main(String[] args) throws Throwable {
    var em = emitters();
    switch (args[0]) {
      case "regression" -> {
        for (String[] pr : DOPS) {
          var inv = invokes(build(em.get(pr[0]), false));
          ck("reg " + pr[0], inv.contains("java/lang/Math." + pr[1] + "(D)D")
              && inv.stream().noneMatch(s -> s.startsWith("ghcjvm/rts/NativeMath.")), inv.toString()); }
        for (String[] pr : FOPS) {
          var inv = invokes(build(em.get(pr[0]), false));
          ck("reg " + pr[0], inv.contains("java/lang/Math." + pr[1] + "(D)D")
              && inv.stream().noneMatch(s -> s.startsWith("ghcjvm/rts/NativeMath.")), inv.toString()); }
        for (String op : new String[]{"tanDouble#", "tanFloat#"}) {
          var inv = invokes(build(em.get(op), false));
          ck("reg kept " + op, inv.stream().anyMatch(s -> s.startsWith("ghcjvm/rts/NativeMath.")), inv.toString()); }
        var pw = invokes(build(em.get("**##"), false, 2));
        ck("reg kept **##", pw.size() == 1 && pw.get(0).startsWith("ghcjvm/rts/NativeMath.powerDouble(JJ)J"), pw.toString()); }
      case "positive" -> {
        for (String[] pr : DOPS) { var mh = stub(em.get(pr[0]));
          for (long bits : DC) { double x = Double.longBitsToDouble(bits), w = mathD(pr[1], x);
            long got = (long) mh.invokeExact(bits);
            ck("pos " + pr[0], (Double.isNaN(w) && Double.isNaN(Double.longBitsToDouble(got)))
                || got == Double.doubleToRawLongBits(w), Long.toHexString(bits) + " got=" + Long.toHexString(got)); } }
        for (String[] pr : FOPS) { var mh = stub(em.get(pr[0]));
          for (long bits : FC) { float x = Float.intBitsToFloat((int) bits);
            float w = (float) mathD(pr[1], (double) x); long got = (long) mh.invokeExact(bits);
            long want = Float.floatToRawIntBits(w) & 0xFFFFFFFFL;
            ck("pos " + pr[0], (got & 0xFFFFFFFF00000000L) == 0
                && ((Float.isNaN(w) && Float.isNaN(Float.intBitsToFloat((int) got))) || got == want),
                Long.toHexString(bits) + " got=" + Long.toHexString(got)); } } }
      case "negative" -> {
        for (String[] pr : DOPS) for (int[] bad : new int[][]{{0, 1}, {2, 1}, {1, 0}, {1, 2}}) {
          String verdict; try { em.get(pr[0]).emit(null, new int[bad[0]], new int[bad[1]]); verdict = "no-throw"; }
          catch (IllegalArgumentException e) { verdict = e.getMessage(); }
          catch (Throwable t) { verdict = t.getClass().getName(); }
          ck("neg arity " + pr[0], verdict.contains("arity") && verdict.contains(pr[0]), verdict); }
        String v; try { em.get("expDouble#").emit(null, null, new int[]{1}); v = "no-throw"; }
        catch (IllegalArgumentException e) { v = e.getMessage(); }
        ck("neg null", v.contains("arity") && v.contains("expDouble#"), v);
        try { em.get("sinFloat#").emit(null, new int[]{-1}, new int[]{1}); v = "no-throw"; }
        catch (IllegalArgumentException e) { v = e.getMessage(); }
        ck("neg slot", v.contains("slot") && v.contains("sinFloat#"), v);
        ck("neg bogus", em.get("bogus#") == null, "bogus registered"); }
      default -> throw new AssertionError("unknown case " + args[0]); }
    System.out.println("CASE-OK " + args[0]); }
}
'''

class W288FpIntrinsicTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.javac = resolve_javac(); cls.java = str(Path(cls.javac).parent / "java")
        assert Path(cls.java).is_file(), "java sibling of javac not found"
        WORK.mkdir(parents=True, exist_ok=True); src = WORK / "Harness.java"; src.write_text(JAVA, encoding="utf-8")
        prebuilt = [ROOT / ".build" / "jvm" / m for m in ("compiler", "rts")]
        assert all(p.is_dir() for p in prebuilt), "prebuilt .build/jvm classes required"
        cls.classes = cached_javac([SRC / f for f in ("FloatFamily.java", "DoubleFamily.java",
                                   "NativeMathFamily.java")] + [src],
                                   classpath=prebuilt, javac_bin=cls.javac, timeout_s=300)
        cls.cp = os.pathsep.join([str(cls.classes), *map(str, prebuilt)])
    def run_case(self, case: str) -> None:
        p = subprocess.run([self.java, "-cp", self.cp, "Harness", case], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout[-2000:] + p.stderr[-2000:]); self.assertIn(f"CASE-OK {case}", p.stdout)
    def test_regression_math_intrinsic_no_nativemath_edge(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        self.run_case("regression")
    def test_positive_math_oracle_corpus(self) -> None:
        self.run_case("positive")
    def test_negative_refusals_fail_closed(self) -> None:
        self.run_case("negative"); self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

if __name__ == "__main__":
    unittest.main()
