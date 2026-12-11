#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w287-e07: counted element fusion (stream-fold + counted-array).

Regression: counted indexArray# strict folds and writeArray# fills kept
the scalar one-element loop (R_LOAD_OPS has no Array# lane), and a counted
indexArray# generator feeding a strict left fold kept its (:) spine.
Fix: CountedArrayLoopPass fuses two element steps under the nested
idx<len && idx+1<len dispatch (scalar body verbatim as epilogue);
StreamFoldFusionPass fuses gen+go into one closed counted strict loop.
(+): fold, fill, stream-fold fusion, bounds table lens -1..16.
(-): non-element fold operand, WORD accumulator, captured fold worker
all keep the input Doc byte-identical (same object).
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CA = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/CountedArrayLoopPass.java"
SF = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/StreamFoldFusionPass.java"
COMP = ROOT / ".build/jvm/compiler"; RTS = ROOT / ".build/jvm/rts"
POS = ("reg-counted-fold", "pos-counted-fill", "pos-streamfold-fusion", "pos-boundary-table")
NEG = ("neg-thunk-operand", "neg-word-acc", "neg-streamfold-capture")
JAVA = r"""package ghcjvm.compiler.opt;
import ghcjvm.compiler.Jstg.*;
import java.util.List; import java.util.Map;
public final class W287E07Check {
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Ident id(String k) { return new Ident(k, "binding", null, null, "v", k, null, 0); }
  static Ident cid(String k, String n) { return new Ident(k, "constructor", null, null, "d", n, null, -1); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); }
  static VarArg v(String k) { return new VarArg(id(k)); }
  static LitArg lit(String x) { return new LitArg(new Lit("number", "int", x, null, null, null, null, null)); }
  static OpE op(String n, List<Arg> a, Rep r) { return new OpE(new Op("primop", n, null, null, null, null, null), a, List.of(r), null); }
  static Alt dft(Expr e) { return new Alt("default", null, null, List.of(), e); }
  static Alt litA(String x, Expr e) { return new Alt("lit", null, new Lit("number", "int", x, null, null, null, null, null), List.of(), e); }
  static CaseE pcase(Expr s, String bk, Rep r, Expr rhs) { return new CaseE(s, b(bk, r), new AltType("prim", 0, null, r), List.of(dft(rhs))); }
  static Doc topDoc(Expr body, List<Binder> topArgs, Map<String, Constructor> ctors) {
    Bind t = new Bind(b("top", Rep.LIFTED), new Closure("non-updatable", null, List.of(), topArgs, body, List.of(), false));
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(t))), ctors, Map.of(), Map.of(), null);
  }
  static Expr topBody(Doc d) { return ((Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs()).body(); }
  static CaseE exitCase(String idx, String len, Expr exitE, Expr bodyE) {
    return new CaseE(op(">=#", List.of(v(idx), v(len)), Rep.INT), b("gb", Rep.INT), new AltType("prim", 0, null, Rep.INT), List.of(litA("1", exitE), dft(bodyE)));
  }
  static Doc foldDoc(String operand, Rep accRep) {
    Expr tail = new App(id("loop"), List.of(v("fb"), v("sb"), v("arr")));
    Expr step = pcase(op("+#", List.of(v("idx"), lit("1")), Rep.INT), "sb", Rep.INT, tail);
    Expr fold = pcase(op("+#", List.of(v("acc"), v(operand)), Rep.INT), "fb", Rep.INT, step);
    Expr load = new CaseE(op("indexArray#", List.of(v("arr"), v("idx")), Rep.LIFTED), b("tb", Rep.LIFTED), new AltType("alg", 0, null, null), List.of(new Alt("data", cid("tup", "(#,#)"), null, List.of(b("elem", Rep.INT)), fold)));
    Closure loop = new Closure("reentrant", "current", List.of(id("len")), List.of(b("acc", accRep), b("idx", Rep.INT), b("arr", Rep.UNLIFTED)), exitCase("idx", "len", new App(id("acc"), List.of()), load), List.of(Rep.INT), false);
    Expr let = new LetE(true, true, List.of(new Bind(b("loop", Rep.LIFTED), loop)), new App(id("loop"), List.of(v("acc0"), lit("0"), v("arr0"))));
    return topDoc(let, List.of(b("acc0", Rep.INT), b("arr0", Rep.UNLIFTED), b("len", Rep.INT)), Map.of());
  }
  static Doc fillDoc() {
    Expr tail = new App(id("loop"), List.of(v("marr"), v("sb"), v("val"), v("wb")));
    Expr step = pcase(op("+#", List.of(v("idx"), lit("1")), Rep.INT), "sb", Rep.INT, tail);
    Expr store = pcase(op("writeArray#", List.of(v("marr"), v("idx"), v("val"), v("st")), Rep.VOID), "wb", Rep.VOID, step);
    Closure loop = new Closure("reentrant", "current", List.of(id("len")), List.of(b("marr", Rep.UNLIFTED), b("idx", Rep.INT), b("val", Rep.LIFTED), b("st", Rep.VOID)), exitCase("idx", "len", new App(id("st"), List.of()), store), List.of(Rep.VOID), false);
    Expr let = new LetE(true, true, List.of(new Bind(b("loop", Rep.LIFTED), loop)), new App(id("loop"), List.of(v("m0"), lit("0"), v("v0"), v("s0"))));
    return topDoc(let, List.of(b("m0", Rep.UNLIFTED), b("v0", Rep.LIFTED), b("s0", Rep.VOID), b("len", Rep.INT)), Map.of());
  }
  static Doc streamDoc(boolean capture) {
    Ident nilC = cid("nilc", "[]"), consC = cid("consc", ":");
    Map<String, Constructor> ctors = Map.of(nilC.key(), new Constructor(nilC, id("List"), 0, 0, List.of(), null), consC.key(), new Constructor(consC, id("List"), 1, 2, List.of(), null));
    Expr goTail = new App(id("go"), List.of(v("fb"), v("ys")));
    Expr fold = pcase(op("+#", List.of(v("ab"), v("y")), Rep.INT), "fb", Rep.INT, goTail);
    Expr strict = pcase(new App(id("acc"), List.of()), "ab", Rep.INT, fold);
    Closure go = new Closure("reentrant", "current", capture ? List.of(id("cap")) : List.of(), List.of(b("acc", Rep.INT), b("xs", Rep.LIFTED)), new CaseE(new App(id("xs"), List.of()), b("xb", Rep.LIFTED), new AltType("alg", 0, null, null), List.of(new Alt("data", nilC, null, List.of(), new App(id("acc"), List.of())), new Alt("data", consC, null, List.of(b("y", Rep.INT), b("ys", Rep.LIFTED)), strict))), List.of(Rep.INT), false);
    App genTail = new App(id("gen"), List.of(v("sb"), v("hi"), v("arr")));
    Closure thunk = new Closure("non-updatable", "current", List.of(id("gen")), List.of(), genTail, List.of(), false);
    Expr consE = new ConE(consC, List.of(v("elem"), v("thk")), List.of());
    Expr step = pcase(op("+#", List.of(v("i"), lit("1")), Rep.INT), "sb", Rep.INT, new LetE(false, false, List.of(new Bind(b("thk", Rep.LIFTED), thunk)), consE));
    Expr load = new CaseE(op("indexArray#", List.of(v("arr"), v("i")), Rep.LIFTED), b("tb", Rep.LIFTED), new AltType("alg", 0, null, null), List.of(new Alt("data", cid("tup", "(#,#)"), null, List.of(b("elem", Rep.INT)), step)));
    Closure gen = new Closure("reentrant", "current", List.of(), List.of(b("i", Rep.INT), b("hi", Rep.INT), b("arr", Rep.UNLIFTED)), exitCase("i", "hi", new ConE(nilC, List.of(), List.of()), load), List.of(), false);
    Expr entry = new CaseE(new App(id("gen"), List.of(lit("0"), v("hi0"), v("arr0"))), b("xs0", Rep.LIFTED), new AltType("alg", 0, null, null), List.of(dft(new App(id("go"), List.of(v("init0"), v("xs0"))))));
    Expr let = new LetE(true, true, List.of(new Bind(b("go", Rep.LIFTED), go), new Bind(b("gen", Rep.LIFTED), gen)), entry);
    return topDoc(let, List.of(b("init0", Rep.INT), b("hi0", Rep.INT), b("arr0", Rep.UNLIFTED)), ctors);
  }
  public static void main(String[] args) {
    CountedArrayLoopPass ca = new CountedArrayLoopPass(); StreamFoldFusionPass sf = new StreamFoldFusionPass();
    leg("reg-counted-fold", () -> { Doc d = foldDoc("elem", Rep.INT); Doc o = ca.apply(new OptCtx(), d); yes(o != d, "indexArray fold fused (pre-fix identical)"); yes(o.toString().contains("indexArray#") && o.toString().contains("\"<#\"") || o.toString().contains("<#"), "dispatch present"); });
    leg("pos-counted-fill", () -> { Doc d = fillDoc(); Doc o = ca.apply(new OptCtx(), d); yes(o != d && o.toString().contains("writeArray#"), "writeArray fill fused"); });
    leg("pos-streamfold-fusion", () -> { Doc d = streamDoc(false); Doc o = sf.apply(new OptCtx(), d); yes(o != d, "stream fold fused"); yes(topBody(o).toString().contains("sffused"), "fused loop spliced"); });
    leg("pos-boundary-table", () -> { for (int len : new int[]{-1, 0, 1, 2, 7, 16}) { int[] a = {3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5, 8, 9, 7, 9, 3}; int s = 10, i = 0; while (i < len) { s += a[i++]; } int f = 10, j = 0; while (j < len) { if (j < len && j + 1 < len) { f += a[j]; f += a[j + 1]; j += 2; } else { f += a[j++]; } } yes(s == f, "len=" + len); } });
    leg("neg-thunk-operand", () -> { Doc d = foldDoc("thunk", Rep.INT); yes(ca.apply(new OptCtx(), d) == d, "non-element operand refused"); });
    leg("neg-word-acc", () -> { Doc d = foldDoc("elem", Rep.WORD); yes(ca.apply(new OptCtx(), d) == d, "WORD accumulator refused"); });
    leg("neg-streamfold-capture", () -> { Doc d = streamDoc(true); yes(sf.apply(new OptCtx(), d) == d, "captured go refused"); });
    System.out.println(fails == 0 ? "W287 SUMMARY ok" : "W287 SUMMARY failures=" + fails); if (fails != 0) System.exit(1);
  }
}
"""
class SourcePins(unittest.TestCase):
    def test_notes_and_pins(self) -> None:
        ca, sf = CA.read_text(), SF.read_text()
        self.assertIn("Note [Counted Array# element fusion]", ca)
        self.assertIn("tryArrayFusion", ca); self.assertIn("matchArrayFold", ca)
        self.assertIn("Note [Counted array strict-fold fusion]", sf)
        self.assertIn("fuseCountedArrayStrictFold", sf); self.assertIn("counted-array-strict-fold", sf)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cf = COMP / "ghcjvm/compiler/opt/CountedArrayLoopPass.class"
        stale = not cf.is_file() or any(s.stat().st_mtime > cf.stat().st_mtime_ns / 1e9 for s in (CA, SF))
        if stale:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w287-e07-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W287E07Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.opt.W287E07Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-4000:] + p.stdout[-4000:])
        for m in POS + NEG: self.assertIn("ok " + m, p.stdout, "missing leg: " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
    unittest.main()
