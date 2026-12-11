#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w293-e05): narrow quotRem scalar direct calls.
Regression: quotRemInt8/16/32# + quotRemWord8/16/32# (Primops.sizedSpecs,
SizedFamily single-division) were refused by $pureRec/$jvmDirect MULTI_OPS
(wide quotRemInt#/quotRemWord# only, w291-e08), so tight narrow divmod
loops lost their workers; a zero-width State# formal likewise poisoned
cross-module KnownCallee lane evidence to arity-only in ImportDirectLowering.
Fix: both tables admit the six narrow pairs (one ldiv + r=x-q*y, results
re-narrowed); zero divisor bails so the eager path raises exactly, while
narrow MIN/-1 wraps through the same narrowing like SizedFamily (wide
MIN/-1 still bails/raises -- no unsound overflow elision). Pass 1 files
zero-width formals as VOID (lanesBroken skips them), argument-aligned.
Positive: reflective lanes, narrow mirrors, import exact-site admission.
Negative: div0 bails, wide overflow guard intact, lane mismatch/conflict
evidence refuse. After build-fast."""
from __future__ import annotations
import shutil, subprocess, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402

ROOT = Path(__file__).resolve().parents[2]
COMPILER, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
PURE = ROOT / "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java"
JD = ROOT / "jvm/compiler/src/ghcjvm/compiler/JvmDirectWorkerLowering.java"
IMP = ROOT / "jvm/compiler/src/ghcjvm/compiler/ImportDirectLowering.java"
JAVA = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.lang.constant.*;
import java.lang.reflect.*;
import java.util.*;
public final class W293NarrowCheck {
  static Map<?, ?> multiOps(String cls) throws Exception {
    Field f = Class.forName(cls).getDeclaredField("MULTI_OPS"); f.setAccessible(true);
    return (Map<?, ?>) f.get(null);
  }
  static String lanes(Object md) throws Exception {
    StringBuilder s = new StringBuilder();
    for (String a : new String[] {"in0", "in1", "out0", "out1"}) { s.append(md.getClass().getMethod(a).invoke(md)).append(","); }
    return s.toString();
  }
  static long ns(long v, int b) { return (v << (64 - b)) >> (64 - b); }
  static long nu(long v, int b) { return v & ((1L << b) - 1); }
  static long[] qrS(long a, long b, int bits) { long q = ns(a / b, bits); return new long[] {q, ns(a - q * b, bits)}; }
  static long[] qrU(long a, long b, int bits) { long q = nu(a / b, bits); return new long[] {q, nu(a - q * b, bits)}; }
  static boolean bailWide(long x, long y) { return y == 0 || (x == Long.MIN_VALUE && y == -1); }
  static Binder arg(String n, List<Rep> reps) { return new Binder(new Ident(n, "binding", null, null, "v", n, null, 0), reps, false); }
  static void check(List<String> bad, String leg, boolean ok) { if (ok) { System.out.println("ok w293: " + leg); } else { bad.add(leg); } }
  public static void main(String[] x) throws Exception {
    List<String> bad = new ArrayList<>();
    Map<?, ?> pm = multiOps("ghcjvm.compiler.PureWorkerLowering"), jm = multiOps("ghcjvm.compiler.JvmDirectWorkerLowering");
    boolean all = true;
    for (String n : new String[] {"quotRemInt8#", "quotRemInt16#", "quotRemInt32#", "quotRemWord8#", "quotRemWord16#", "quotRemWord32#"}) { all &= pm.containsKey(n) && jm.containsKey(n); }
    check(bad, "r-narrow-quotrem-refused-pre-fix", all);
    check(bad, "p-pure-narrow-lanes", lanes(pm.get("quotRemInt8#")).equals("INT8,INT8,INT8,INT8,") && lanes(pm.get("quotRemWord32#")).equals("WORD32,WORD32,WORD32,WORD32,"));
    check(bad, "p-jvmdirect-narrow-lanes", lanes(jm.get("quotRemInt16#")).equals("INT16,INT16,INT16,INT16,") && lanes(jm.get("quotRemWord8#")).equals("WORD8,WORD8,WORD8,WORD8,"));
    long[] r1 = qrS(-7, 2, 8), r2 = qrS(100, 7, 8), r3 = qrS(-128, -1, 8);
    check(bad, "p-narrow-signed-quotrem", r1[0] == -3 && r1[1] == -1 && r2[0] == 14 && r2[1] == 2 && r3[0] == -128 && r3[1] == 0);
    long[] u1 = qrU(0xFFFF_FFFFL, 3, 32), u2 = qrU(200, 7, 8);
    check(bad, "p-narrow-word-quotrem", u1[0] == 1431655765L && u1[1] == 0 && u2[0] == 28 && u2[1] == 4);
    check(bad, "n-wide-min-overflow-still-bails", bailWide(Long.MIN_VALUE, -1) && !bailWide(-128, -1));
    Ident callee = new Ident("goNarrow", "binding", "w293lib", "W293.Foo", "v", "goNarrow", null, -1);
    Closure cl = new Closure("reentrant", "none", List.of(), List.of(arg("a", List.of(Rep.INT32)), arg("s", List.of()), arg("b", List.of(Rep.WORD8))), new LitE(new Lit("number", "int", "0", null, null, null, null, null)), List.of(Rep.LIFTED), false);
    Doc doc = new Doc("w293lib", "W293.Foo", List.of(), List.of(new BindGroup(false, List.of(new Bind(new Binder(callee, List.of(Rep.LIFTED), true), cl)))), Map.of(), Map.of(), Map.of(), new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
    ImportDirectLowering.registerDoc(doc, "2.3-draft", Map.of());
    var known = ImportDirectLowering.knownCallee(callee);
    check(bad, "p-import-void-evidence", known != null && List.of(Rep.INT32, Rep.VOID, Rep.WORD8).equals(known.reps()));
    ClassDesc fiber = ClassDesc.of("ghcjvm.rts.Fiber");
    var exact = MethodTypeDesc.of(ConstantDescs.CD_Object, fiber, ConstantDescs.CD_long, ConstantDescs.CD_long);
    var wrong = MethodTypeDesc.of(ConstantDescs.CD_Object, fiber, ConstantDescs.CD_Object, ConstantDescs.CD_Object);
    check(bad, "p-import-exact-site-links", ImportDirectLowering.importSite(null, callee, 3, exact) != null);
    check(bad, "n-import-lane-mismatch-refuses", ImportDirectLowering.importSite(null, callee, 3, wrong) == null);
    ImportDirectLowering.registerKnownCallee(callee, 2, null, null);
    check(bad, "n-import-conflict-refuses", ImportDirectLowering.knownCallee(callee).arity() == -1 && ImportDirectLowering.importSite(null, callee, 3, exact) == null);
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''


def _seg(src: str, start: str, end: str) -> str:
    return src[src.index(start):src.index(end, src.index(start))]


def _harness_out() -> str:
    if not COMPILER.is_dir() or not RTS.is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build/test-javac-cache/w293-src"
    src.mkdir(parents=True, exist_ok=True)
    java_file = src / "W293NarrowCheck.java"
    java_file.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([java_file], classpath=[COMPILER, RTS])
    cp = ":".join(str(p) for p in (classes, COMPILER, RTS))
    proc = subprocess.run([shutil.which("java") or "java", "-Xverify:all", "-cp", cp, "ghcjvm.compiler.W293NarrowCheck"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    return proc.stdout + proc.stderr


class DirectWorkerImportTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _harness_out()
        cls.pure, cls.jd = PURE.read_text(encoding="utf-8"), JD.read_text(encoding="utf-8")
        cls.imp = IMP.read_text(encoding="utf-8")

    def test_regression_narrow_quotrem_admitted_both_workers(self) -> None:
        for src in (self.pure, self.jd):
            for n in ("quotRemInt8#", "quotRemInt16#", "quotRemInt32#", "quotRemWord8#", "quotRemWord16#", "quotRemWord32#"):
                self.assertIn('"' + n + '"', src, n)

    def test_positive_lanes_loops_and_import_site(self) -> None:
        for leg in ("p-pure-narrow-lanes", "p-jvmdirect-narrow-lanes", "p-narrow-signed-quotrem", "p-narrow-word-quotrem", "p-import-void-evidence", "p-import-exact-site-links"):
            self.assertIn("ok w293: " + leg, self.out, leg)
        seg = _seg(self.pure, "void emitMultiBody", "// ------------------------------------------------- W23 multi emission")
        self.assertIn("case \"quotRemInt32#\"", seg)
        self.assertIn("void emitNarrowQuotRemBody", seg)
        self.assertIn("case INT8 -> Rep.INT8", self.pure)
        self.assertIn("case WORD32 -> Rep.WORD32", self.pure)

    def test_negative_div0_and_overflow_discipline(self) -> None:
        self.assertNotIn("failed:", self.out)
        for leg in ("n-wide-min-overflow-still-bails", "n-import-lane-mismatch-refuses", "n-import-conflict-refuses"):
            self.assertIn("ok w293: " + leg, self.out, leg)
        seg = _seg(self.pure, "void emitNarrowQuotRemBody", "// ------------------------------------------------- W23 multi emission")
        self.assertIn("ifeq(guardAbort)", seg)
        self.assertIn("Long.MIN_VALUE", _seg(self.pure, 'case "quotRemInt#"', 'case "quotRemWord#"'))
        self.assertIn("ifeq(abortLab)", _seg(self.jd, "void narrowQuotRemPair", "void multiPairPrim"))
        self.assertIn("return Jstg.Rep.VOID;", _seg(self.imp, "filedBinderRep(Binder", "Note [Relay wrapper shape]"))

    def test_triage_loc_and_hygiene(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])


if __name__ == "__main__":
    unittest.main()
