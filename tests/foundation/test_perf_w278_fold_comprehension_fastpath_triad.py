#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w278-s3d fold/comprehension/show fusion fastpaths.

Gaps repaired (general, fail-closed): ``ComprehensionSumLowering`` refused
every non-zero literal seed, and ``FoldShowLowering`` refused a ``foldl'``
whose accumulator is a case-alt binder or the container closure's formal;
both kept intermediate list nodes. They now fuse; non-literal/mismatched
seeds and lane-less accumulators still refuse precisely. Triad:
regression = zero-seed/let-bound-z; (+) = non-zero seed, alt/formal z;
(-) = VarArg/char seed, empty-rep z. Run after ``make compiler-build-fast``.
"""

from __future__ import annotations

import shutil
import subprocess
import unittest
from pathlib import Path

from tests.foundation._jvm_test_cache import cached_javac

ROOT = Path(__file__).resolve().parents[2]
COMPILER = ROOT / ".build" / "jvm" / "compiler"
RTS = ROOT / ".build" / "jvm" / "rts"

JAVA = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W278FoldCheck {
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Ident con(String n) { return new Ident(n, "data", "u", "GHC.Types", "con", n, null, 0); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static VarArg v(String k) { return new VarArg(id(k)); }
  static LitArg lit(String t, String x) { return new LitArg(new Lit("number", t, x, null, null, null, null, null)); }
  static Closure fn(List<Binder> a, Expr body, List<Rep> res) { return new Closure("reentrant", "none", List.of(), a, body, res, false); }
  static void check(List<String> bad, String leg, boolean ok) { if (ok) { System.out.println("ok w278fold: " + leg); } else { bad.add(leg); } }
  static Map<String, Constructor> listCtors() {
    Map<String, Constructor> m = new LinkedHashMap<>();
    m.put("[]", new Constructor(con("[]"), id("List"), 0, 0, List.of(), null)); m.put("(:)", new Constructor(con("(:)"), id("List"), 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null));
    m.put("I#", new Constructor(con("I#"), id("Int"), 0, 1, List.of(Rep.INT), null)); m.put("C#", new Constructor(con("C#"), id("Char"), 0, 1, List.of(Rep.INT), null));
    return m;
  }
  static LetE compLet(Arg seed) {
    AltType alg = new AltType("alg", 0, null, null);
    Expr prodBody = new CaseE(new App(id("xs"), List.of()), b("pd", Rep.LIFTED), alg, List.of(new Alt("data", con("[]"), null, List.of(), new ConE(con("[]"), List.of(), List.of())),
        new Alt("data", con("(:)"), null, List.of(b("y", Rep.LIFTED), b("ys", Rep.LIFTED)), new App(id("prod"), List.of(v("ys"))))));
    Closure prod = fn(List.of(b("xs", Rep.LIFTED)), prodBody, List.of(Rep.LIFTED));
    OpE plus = new OpE(new Op("primop", "+#", null, null, null, null, null), List.of(v("acc"), v("vf")), List.of(Rep.INT), null);
    Expr step = new CaseE(plus, b("accN", Rep.INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(id("sum"), List.of(v("accN"), v("ws"))))));
    Expr elem = new CaseE(new App(id("w"), List.of()), b("eb", Rep.LIFTED), alg,
        List.of(new Alt("data", con("I#"), null, List.of(b("vf", Rep.INT)), step)));
    Expr sumBody = new CaseE(new App(id("zs"), List.of()), b("sd", Rep.LIFTED), alg, List.of(new Alt("data", con("[]"), null, List.of(), new App(id("acc"), List.of())),
        new Alt("data", con("(:)"), null, List.of(b("w", Rep.LIFTED), b("ws", Rep.LIFTED)), elem)));
    Closure sum = fn(List.of(b("acc", Rep.INT), b("zs", Rep.LIFTED)), sumBody, List.of(Rep.INT));
    Expr inner = new CaseE(new App(id("sum"), List.of(seed, v("l"))), b("r", Rep.INT), new AltType("prim", 0, null, Rep.INT),
        List.of(new Alt("default", null, null, List.of(), new App(id("r"), List.of()))));
    Expr body = new CaseE(new App(id("prod"), List.of(v("xs0"))), b("l", Rep.LIFTED), alg,
        List.of(new Alt("default", null, null, List.of(), inner)));
    return new LetE(true, true, List.of(new Bind(new Binder(id("prod"), List.of(Rep.LIFTED), false), prod),
        new Bind(new Binder(id("sum"), List.of(Rep.INT), false), sum)), body);
  }
  static App foldApp(Arg z) {
    Ident f = new Ident("foldl'-key", "var", "u", "Data.List", "var", "foldl'", null, 0);
    return new App(f, List.of(v("f"), z, v("xs")));
  }
  static LetE foldLet(boolean altZ, boolean formalZ, boolean emptyZ) {
    Ident nilId = new Ident("nil-key", "const", "u", "GHC.Types", "const", "[]", null, 0);
    Closure showCl = fn(List.of(), new App(con("$fShowInteger_integerToString'"), List.of(v("n"), new VarArg(nilId))), List.of(Rep.LIFTED));
    Lit zlit = new Lit("number", "int", "0", null, null, null, null, null);
    List<Bind> binds = new ArrayList<>(List.of(new Bind(new Binder(id("n"), List.of(Rep.LIFTED), false), fn(List.of(), new LitE(zlit), List.of(Rep.LIFTED))), new Bind(new Binder(id("xs"), List.of(Rep.LIFTED), false), showCl)));
    Binder zB = emptyZ ? new Binder(id("z"), List.of(), false) : b("z", Rep.INT);
    Expr body;
    if (formalZ) {
      binds.add(new Bind(new Binder(id("g"), List.of(Rep.INT), false), fn(List.of(zB), foldApp(v("z")), List.of(Rep.INT))));
      body = new LitE(zlit);
    } else if (altZ || emptyZ) {
      body = new CaseE(new LitE(zlit), b("scr", Rep.LIFTED), new AltType("poly", 0, null, null),
          List.of(new Alt("default", null, null, List.of(zB), foldApp(v("z")))));
    } else {
      binds.add(new Bind(zB, fn(List.of(), new LitE(zlit), List.of(Rep.INT))));
      body = foldApp(v("z"));
    }
    return new LetE(false, false, List.copyOf(binds), body);
  }
  public static void main(String[] x) {
    List<String> bad = new ArrayList<>();
    Map<String, Constructor> ctors = listCtors();
    LetE zero = compLet(lit("int", "0"));
    check(bad, "regression zero seed fuses", ComprehensionSumLowering.rewriteLet(zero, ctors, new HashSet<>()) != zero);
    LetE seven = compLet(lit("int", "7"));
    check(bad, "nonzero seed fuses", ComprehensionSumLowering.rewriteLet(seven, ctors, new HashSet<>()) != seven);
    LetE varSeed = compLet(v("seed"));
    LetE varOut = ComprehensionSumLowering.rewriteLet(varSeed, ctors, new HashSet<>());
    check(bad, "var seed refused", varOut == varSeed && ComprehensionSumLowering.drainRefusal().contains("consumer to the seed"));
    LetE charSeed = compLet(new LitArg(new Lit("char", null, "a", null, null, null, null, null)));
    check(bad, "char seed refused", ComprehensionSumLowering.rewriteLet(charSeed, ctors, new HashSet<>()) == charSeed);
    LetE bound = foldLet(false, false, false);
    check(bad, "regression bound z fuses", FoldShowLowering.rewriteLet(bound, ctors, new HashSet<>()) != bound);
    LetE alt = foldLet(true, false, false);
    check(bad, "alt binder z fuses", FoldShowLowering.rewriteLet(alt, ctors, new HashSet<>()) != alt);
    LetE formal = foldLet(false, true, false);
    check(bad, "formal z fuses", FoldShowLowering.rewriteLet(formal, ctors, new HashSet<>()) != formal);
    LetE empty = foldLet(true, false, true);
    LetE emptyOut = FoldShowLowering.rewriteLet(empty, ctors, new HashSet<>());
    check(bad, "empty-rep z refused", emptyOut == empty && FoldShowLowering.drainRefusal().contains("accumulator"));
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''


def _harness_out() -> str:
    if not COMPILER.is_dir() or not RTS.is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build" / "test-javac-cache" / "w278-src"; src.mkdir(parents=True, exist_ok=True)
    java_file = src / "W278FoldCheck.java"; java_file.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([java_file], classpath=[COMPILER, RTS])
    proc = subprocess.run([shutil.which("java") or "java", "-cp", ":".join(str(p) for p in (classes, COMPILER, RTS)), "ghcjvm.compiler.W278FoldCheck"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    return proc.stdout + proc.stderr


class FoldComprehensionFastpath(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _harness_out()

    def test_positive_fusion(self) -> None:
        for leg in ("regression zero seed fuses", "nonzero seed fuses",
                    "regression bound z fuses", "alt binder z fuses", "formal z fuses"):
            self.assertIn("ok w278fold: " + leg, self.out, "positive leg missing: " + leg)

    def test_negative_fail_closed(self) -> None:
        self.assertNotIn("failed:", self.out)
        for leg in ("var seed refused", "char seed refused", "empty-rep z refused"):
            self.assertIn("ok w278fold: " + leg, self.out, "negative leg missing: " + leg)

    def test_triage_loc_budget(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)


if __name__ == "__main__":
    unittest.main()
