#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w286-e02: total leaf chains in PureWorkerLowering.

Regression: $pure/$pureRec refused total scalar leaves over
``negateInt#`` (wide Int# negation; sized twins were admitted),
``mulIntMayOflo#`` (0/1 overflow probe), the four raw-bit FP casts
(``castDoubleToWord64#``/``castWord64ToDouble#``/``castFloatToWord32#``/
``castWord32ToFloat#``), and ``addWordC#`` multi cases, ejecting numeric
kernels from frameless workers. Fix (PureWorkerLowering only): admit all
four groups with emission mirroring the eager families (lneg;
multiplyHigh sign-extension select; java.lang raw-bit statics once at
the cast; compareUnsigned carry), and drop the redundant w278 re-narrow
on the BINARY identity-survivor path (surviving operand already in
canonical lane form). (+): each leaf + an acyclic wrapper chain
($pureRec) admitted; (-) = wrong-lane/wrong-result variants and the
still-unported ``pdep#`` stay refused. Run after
``make compiler-build-fast``."""
from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
PURE = ROOT / "jvm/compiler/src/ghcjvm/compiler/PureWorkerLowering.java"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"

JAVA = r"""
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W286Check {
  static int fails;
  static void leg(String n, boolean ok) { if (ok) System.out.println("ok " + n); else { fails++; System.out.println("FAIL " + n); } }
  static Ident id(String k) { return new Ident(k, "binder", null, null, "var", k, null, 0); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static VarArg v(String k) { return new VarArg(id(k)); }
  static LitArg lit(String x) { return new LitArg(new Lit("number", "int", x, null, null, null, null, null)); }
  static OpE op(String n, List<Arg> a, Rep... r) { return new OpE(new Op("primop", n, null, null, null, null, null), a, List.of(r), null); }
  static Closure fn(List<Binder> a, Expr body, List<Rep> res) { return new Closure("none", "", List.of(), a, body, res, false); }
  static CaseE prim(Expr scrut, String bk, Rep br, Expr rhs) {
    return new CaseE(scrut, b(bk, br), new AltType("prim", 0, null, br), List.of(new Alt("default", null, null, List.of(), rhs)));
  }
  static CaseE multi(Expr scrut, Rep r0, Rep r1, Expr rhs) {
    return new CaseE(scrut, new Binder(id("t"), List.of(r0, r1), false), new AltType("multi", 2, null, null),
        List.of(new Alt("data", null, null, List.of(b("m0", r0), b("m1", r1)), rhs)));
  }
  public static void main(String[] x) {
    Map<String, Closure> fns = new LinkedHashMap<>();
    fns.put(id("neg").key(), fn(List.of(b("a", Rep.INT)), op("negateInt#", List.<Arg>of(v("a")), Rep.INT), List.of(Rep.INT)));
    fns.put(id("negW").key(), fn(List.of(b("a", Rep.INT)), new App(id("neg"), List.<Arg>of(v("a"))), List.of(Rep.INT)));
    fns.put(id("main").key(), fn(List.of(), new App(id("negW"), List.<Arg>of(lit("3"))), List.of(Rep.INT)));
    fns.put(id("mulO").key(), fn(List.of(b("a", Rep.INT), b("c", Rep.INT)), op("mulIntMayOflo#", List.<Arg>of(v("a"), v("c")), Rep.INT), List.of(Rep.INT)));
    fns.put(id("dChain").key(), fn(List.of(b("d", Rep.DOUBLE)),
        prim(op("castDoubleToWord64#", List.<Arg>of(v("d")), Rep.WORD64), "w", Rep.WORD64,
            op("castWord64ToDouble#", List.<Arg>of(v("w")), Rep.DOUBLE)), List.of(Rep.DOUBLE)));
    fns.put(id("fChain").key(), fn(List.of(b("f", Rep.FLOAT)),
        prim(op("castFloatToWord32#", List.<Arg>of(v("f")), Rep.WORD32), "w", Rep.WORD32,
            op("castWord32ToFloat#", List.<Arg>of(v("w")), Rep.FLOAT)), List.of(Rep.FLOAT)));
    fns.put(id("addC").key(), fn(List.of(b("a", Rep.WORD), b("c", Rep.WORD)),
        multi(op("addWordC#", List.<Arg>of(v("a"), v("c")), Rep.WORD, Rep.INT), Rep.WORD, Rep.INT, new App(id("m0"), List.of())), List.of(Rep.WORD)));
    fns.put(id("badNeg").key(), fn(List.of(b("a", Rep.INT64)), op("negateInt#", List.<Arg>of(v("a")), Rep.INT), List.of(Rep.INT)));
    fns.put(id("badMul").key(), fn(List.of(b("a", Rep.INT), b("c", Rep.INT)), op("mulIntMayOflo#", List.<Arg>of(v("a"), v("c")), Rep.WORD), List.of(Rep.WORD)));
    fns.put(id("badCast").key(), fn(List.of(b("d", Rep.DOUBLE)), op("castDoubleToWord64#", List.<Arg>of(v("d")), Rep.DOUBLE), List.of(Rep.DOUBLE)));
    fns.put(id("badAddC").key(), fn(List.of(b("a", Rep.WORD), b("c", Rep.WORD)),
        multi(op("addWordC#", List.<Arg>of(v("a"), v("c")), Rep.WORD, Rep.INT), Rep.INT, Rep.WORD, new App(id("m1"), List.of())), List.of(Rep.WORD)));
    fns.put(id("pdep").key(), fn(List.of(b("a", Rep.WORD), b("c", Rep.WORD)), op("pdep#", List.<Arg>of(v("a"), v("c")), Rep.WORD), List.of(Rep.WORD)));
    var pv = PureWorkerLowering.analyze(fns, fns, k -> List.of(), k -> false);
    leg("reg-negateInt-leaf", pv.get(id("neg").key()).leaf() && pv.get(id("neg").key()).pureSig());
    leg("pos-negateInt-chain-pureRec", pv.get(id("negW").key()).pureRec());
    leg("pos-mulMayOflo-leaf", pv.get(id("mulO").key()).leaf() && pv.get(id("mulO").key()).pureSig());
    leg("pos-double-cast-chain-leaf", pv.get(id("dChain").key()).leaf() && pv.get(id("dChain").key()).pureSig());
    leg("pos-float-cast-chain-leaf", pv.get(id("fChain").key()).leaf() && pv.get(id("fChain").key()).pureSig());
    leg("pos-addWordC-multi-case-leaf", pv.get(id("addC").key()).leaf() && pv.get(id("addC").key()).pureSig());
    leg("neg-negateInt64-arg", !pv.get(id("badNeg").key()).leaf());
    leg("neg-mulMayOflo-word-result", !pv.get(id("badMul").key()).leaf());
    leg("neg-cast-double-result", !pv.get(id("badCast").key()).leaf());
    leg("neg-addWordC-swapped-binders", !pv.get(id("badAddC").key()).leaf());
    leg("neg-pdep-still-refused", !pv.get(id("pdep").key()).leaf());
    System.exit(fails == 0 ? 0 : 1);
  }
}
"""
class Triad(unittest.TestCase):
    def test_source_pins(self) -> None:
        src = PURE.read_text(encoding="utf-8")
        for pin in ('"negateInt#"', '"mulIntMayOflo#"', '"castDoubleToWord64#"',
                    '"castFloatToWord32#"', '"addWordC#"', "emitMulIntMayOflo",
                    "doubleToRawLongBits", "no re-narrow on this path",
                    "m.cb.dup2();\n      storeLocal(low)"):
            self.assertIn(pin, src, f"missing pin: {pin}")
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 135)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    @classmethod
    def setUpClass(cls) -> None:
        if not (COMP.is_dir() and RTS.is_dir()):
            raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
        cls.tmp = tempfile.TemporaryDirectory(prefix="w286pure-")
        cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W286Check.java"
        src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_behavior(self) -> None:
        java = shutil.which("java") or "java"
        cp = ":".join(str(p) for p in (self.cp, COMP, RTS))
        proc = subprocess.run([java, "-cp", cp, "ghcjvm.compiler.W286Check"],
                              capture_output=True, text=True, timeout=120, cwd=str(ROOT))
        out = proc.stdout + proc.stderr
        self.assertEqual(proc.returncode, 0, out)
        for leg in ("reg-negateInt-leaf", "pos-negateInt-chain-pureRec", "pos-mulMayOflo-leaf",
                    "pos-double-cast-chain-leaf", "pos-float-cast-chain-leaf",
                    "pos-addWordC-multi-case-leaf", "neg-negateInt64-arg",
                    "neg-mulMayOflo-word-result", "neg-cast-double-result",
                    "neg-addWordC-swapped-binders", "neg-pdep-still-refused"):
            self.assertIn("ok " + leg, out, f"leg missing: {leg}\n{out}")
if __name__ == "__main__":
    unittest.main()
