#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w292-e04: gathers only or#/xor#, unroll stride<=8, stream gen only >=#/+#1/commutative folds.
Fix: and# + shifted plusWord# gathers, stride [1,16] behind 2^60 window; continue-on-true bounds, strides [1,8], strict-head -#.
(+): and#/plusWord# gathers, stride16, strided/continue/minus fusions. (-): minusWord# gather, stride17, >2^60 endpoint, swapped -#, stride0, mismatched <# refuse.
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
POS = ("reg-counted-and-gather", "reg-counted-plusword-gather", "pos-stride16-unroll", "reg-stream-stride", "reg-stream-continue-bound", "reg-stream-minus-fold", "pos-stream-reversed-continue")
NEG = ("neg-counted-minus-gather", "neg-counted-stride17", "neg-counted-overflow-endpoint", "neg-stream-minus-swapped", "neg-stream-stride0", "neg-stream-badbound")
JAVA = r"""package ghcjvm.compiler.opt;
import ghcjvm.compiler.Jstg.*;
import java.util.List; import java.util.Map;
public final class W292E04Check {
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } } static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); } static Ident id(String k) { return new Ident(k, "binding", null, null, "v", k, null, 0); } static Ident cid(String k, String n) { return new Ident(k, "constructor", null, null, "d", n, null, -1); }
  static Binder b(String k, Rep r) { return new Binder(id(k), List.of(r), false); } static VarArg v(String k) { return new VarArg(id(k)); } static LitArg lit(String x) { return new LitArg(new Lit("number", "int", x, null, null, null, null, null)); } static OpE op(String n, List<Arg> a, Rep r) { return new OpE(new Op("primop", n, null, null, null, null, null), a, List.of(r), null); }
  static Alt dft(Expr e) { return new Alt("default", null, null, List.of(), e); } static Alt litA(String x, Expr e) { return new Alt("lit", null, new Lit("number", "int", x, null, null, null, null, null), List.of(), e); } static AltType prim(Rep r) { return new AltType("prim", 0, null, r); } static CaseE pcase(Expr s, String bk, Rep r, Expr rhs) { return new CaseE(s, b(bk, r), prim(r), List.of(dft(rhs))); } static Doc topDoc(Expr body, List<Binder> topArgs, Map<String, Constructor> ctors) { Bind t = new Bind(b("top", Rep.LIFTED), new Closure("non-updatable", null, List.of(), topArgs, body, List.of(), false));
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(t))), ctors, Map.of(), Map.of(), null);
  }
  static CaseE exitCase(String op, String a0, String a1, Expr exitE, Expr bodyE) {
    return new CaseE(op(op, List.of(v(a0), v(a1)), Rep.INT), b("gb", Rep.INT), prim(Rep.INT), List.of(litA("1", exitE), dft(bodyE)));
  }
  static Doc gatherDoc(String foldOp) {
    Expr tail = new App(id("loop"), List.of(v("fb"), v("sb")));
    Expr step = pcase(op("+#", List.of(v("idx"), lit("1")), Rep.INT), "sb", Rep.INT, tail);
    Expr fold = pcase(op(foldOp, List.of(v("acc"), v("sh")), Rep.WORD), "fb", Rep.WORD, step);
    Expr shift = pcase(op("uncheckedShiftL#", List.of(v("zb"), v("am")), Rep.WORD), "sh", Rep.WORD, fold);
    Expr amount = pcase(op("uncheckedIShiftL#", List.of(v("idx"), lit("3")), Rep.INT), "am", Rep.INT, shift);
    Expr zext = pcase(op("word8ToWord#", List.of(v("lb")), Rep.WORD), "zb", Rep.WORD, amount);
    Expr load = new CaseE(op("indexWord8Array#", List.of(v("arr"), v("idx")), Rep.WORD8), b("lb", Rep.WORD8), prim(Rep.WORD8), List.of(dft(zext)));
    Expr exit = exitCase(">=#", "idx", "len", new App(id("acc"), List.of()), load);
    Closure loop = new Closure("reentrant", "current", List.of(id("len"), id("arr")), List.of(b("acc", Rep.WORD), b("idx", Rep.INT)), exit, List.of(Rep.WORD), false);
    Expr let = new LetE(true, true, List.of(new Bind(b("loop", Rep.LIFTED), loop)), new App(id("loop"), List.of(v("acc0"), lit("0"))));
    return topDoc(let, List.of(b("acc0", Rep.WORD), b("arr0", Rep.UNLIFTED), b("len", Rep.INT)), Map.of());
  }
  static Doc streamDoc(String foldOp, boolean foldSwapped, String genOp, boolean genReversed, boolean continueTrue, String stride) {
    Ident nilC = cid("nilc", "[]"), consC = cid("consc", ":");
    Map<String, Constructor> ctors = Map.of(nilC.key(), new Constructor(nilC, id("List"), 0, 0, List.of(), null), consC.key(), new Constructor(consC, id("List"), 1, 2, List.of(), null));
    Expr goTail = new App(id("go"), List.of(v("fb"), v("ys")));
    List<Arg> fargs = foldSwapped ? List.of(v("y"), v("ab")) : List.of(v("ab"), v("y"));
    Expr fold = pcase(op(foldOp, fargs, Rep.INT), "fb", Rep.INT, goTail);
    Expr strict = pcase(new App(id("acc"), List.of()), "ab", Rep.INT, fold);
    Closure go = new Closure("reentrant", "current", List.of(), List.of(b("acc", Rep.INT), b("xs", Rep.LIFTED)), new CaseE(new App(id("xs"), List.of()), b("xb", Rep.LIFTED), new AltType("alg", 0, null, null), List.of(new Alt("data", nilC, null, List.of(), new App(id("acc"), List.of())), new Alt("data", consC, null, List.of(b("y", Rep.INT), b("ys", Rep.LIFTED)), strict))), List.of(Rep.INT), false);
    App genTail = new App(id("gen"), List.of(v("sb"), v("hi"), v("arr")));
    Closure thunk = new Closure("non-updatable", "current", List.of(id("gen")), List.of(), genTail, List.of(), false);
    Expr consE = new ConE(consC, List.of(v("elem"), v("thk")), List.of());
    Expr step = pcase(op("+#", List.of(v("i"), lit(stride)), Rep.INT), "sb", Rep.INT, new LetE(false, false, List.of(new Bind(b("thk", Rep.LIFTED), thunk)), consE));
    Expr load = new CaseE(op("indexArray#", List.of(v("arr"), v("i")), Rep.LIFTED), b("tb", Rep.LIFTED), new AltType("alg", 0, null, null), List.of(new Alt("data", cid("tup", "(#,#)"), null, List.of(b("elem", Rep.INT)), step)));
    Expr nilE = new ConE(nilC, List.of(), List.of());
    List<Arg> bargs = genReversed ? List.of(v("hi"), v("i")) : List.of(v("i"), v("hi"));
    List<Alt> balts = continueTrue ? List.of(litA("1", load), litA("0", nilE)) : List.of(litA("1", nilE), dft(load));
    Expr genExit = new CaseE(op(genOp, bargs, Rep.INT), b("gb", Rep.INT), prim(Rep.INT), balts);
    Closure gen = new Closure("reentrant", "current", List.of(), List.of(b("i", Rep.INT), b("hi", Rep.INT), b("arr", Rep.UNLIFTED)), genExit, List.of(), false);
    Expr entry = new CaseE(new App(id("gen"), List.of(lit("0"), v("hi0"), v("arr0"))), b("xs0", Rep.LIFTED), new AltType("alg", 0, null, null), List.of(dft(new App(id("go"), List.of(v("init0"), v("xs0"))))));
    Expr let = new LetE(true, true, List.of(new Bind(b("go", Rep.LIFTED), go), new Bind(b("gen", Rep.LIFTED), gen)), entry);
    return topDoc(let, List.of(b("init0", Rep.INT), b("hi0", Rep.INT), b("arr0", Rep.UNLIFTED)), ctors);
  }
  static boolean hasLit(Expr e, String val) {
    if (e instanceof OpE o) { for (Arg a : o.args()) if (a instanceof LitArg l && val.equals(l.lit().value())) return true; }
    if (e instanceof App a) { for (Arg ar : a.args()) if (ar instanceof LitArg l && val.equals(l.lit().value())) return true; }
    if (e instanceof CaseE c) { if (hasLit(c.scrut(), val)) return true; for (Alt x : c.alts()) if (hasLit(x.rhs(), val)) return true; }
    if (e instanceof LetE l) { if (hasLit(l.body(), val)) return true; for (Bind x : l.binds()) if (x.rhs() instanceof Closure cl && hasLit(cl.body(), val)) return true; }
    if (e instanceof TickE t) return hasLit(t.body(), val);
    return false;
  }
  static Expr topBody(Doc d) { return ((Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs()).body(); }
  static Doc countDoc(String first, String stride, String last) {
    Expr step = new CaseE(op("+#", List.of(v("idx"), lit(stride)), Rep.INT), b("idx2", Rep.INT), prim(Rep.INT), List.of(dft(new App(id("wgo"), List.of(v("idx2"), v("acc2"))))));
    Expr fold = new CaseE(op("+#", List.of(v("acc"), v("idx")), Rep.INT), b("acc2", Rep.INT), prim(Rep.INT), List.of(dft(step)));
    Expr disp = new CaseE(new App(id("idx"), List.of()), b("wild", Rep.INT), new AltType("alg", 0, null, null), List.of(dft(fold), new Alt("lit", null, new Lit("number", "int", last, null, null, null, null, null), List.of(), new App(id("exit"), List.of(v("acc"))))));
    Expr pre = new CaseE(op("+#", List.of(v("acc"), v("idx")), Rep.INT), b("accPre", Rep.INT), prim(Rep.INT), List.of(dft(disp)));
    Closure w = new Closure("non-updatable", null, List.of(), List.of(b("idx", Rep.INT), b("acc", Rep.INT)), pre, List.of(), false);
    Expr nest = new LetE(false, true, List.of(new Bind(b("wgo", Rep.LIFTED), w)), new App(id("wgo"), List.of(lit(first), lit("0"))));
    return topDoc(nest, List.of(), Map.of());
  }
  public static void main(String[] args) {
    CountedArrayLoopPass ca = new CountedArrayLoopPass(); StreamFoldFusionPass sf = new StreamFoldFusionPass();
    leg("reg-counted-and-gather", () -> { Doc d = gatherDoc("and#"); Doc o = ca.apply(new OptCtx(), d); yes(o != d, "and# gather fused (pre-fix identical)"); yes(o.toString().contains("indexWordArray#") && o.toString().contains("and#"), "word loop with and# present"); });
    leg("reg-counted-plusword-gather", () -> { Doc d = gatherDoc("plusWord#"); Doc o = ca.apply(new OptCtx(), d); yes(o != d, "shifted plusWord# gather fused (pre-fix identical)"); yes(o.toString().contains("indexWordArray#") && o.toString().contains("plusWord#"), "word loop with plusWord# present"); });
    leg("pos-stride16-unroll", () -> { Doc d = countDoc("0", "16", "32"); Doc o = ca.apply(new OptCtx(), d); yes(o != d && hasLit(topBody(o), "16") && hasLit(topBody(o), "32"), "stride-16 unroll indices 0,16,32 (pre-fix identical)"); });
    leg("reg-stream-stride", () -> { Doc d = streamDoc("+#", true, ">=#", false, false, "3"); Doc o = sf.apply(new OptCtx(), d); yes(o != d, "stride-3 generator fused (pre-fix identical)"); yes(o.toString().contains("sffused") && hasLit(topBody(o), "3"), "fused loop steps by 3"); });
    leg("reg-stream-continue-bound", () -> { Doc d = streamDoc("xorI#", true, "<#", false, true, "1"); Doc o = sf.apply(new OptCtx(), d); yes(o != d, "<# continue-on-true generator fused (pre-fix identical)"); yes(o.toString().contains("xorI#"), "fused xorI# loop spliced"); });
    leg("reg-stream-minus-fold", () -> { Doc d = streamDoc("-#", false, ">=#", false, false, "1"); Doc o = sf.apply(new OptCtx(), d); yes(o != d, "strict-head -# fold fused (pre-fix identical)"); yes(o.toString().contains("sffused") && o.toString().contains("-#"), "fused -# loop spliced"); });
    leg("pos-stream-reversed-continue", () -> { Doc d = streamDoc("+#", true, ">#", true, true, "2"); Doc o = sf.apply(new OptCtx(), d); yes(o != d && hasLit(topBody(o), "2"), "reversed ># continue bound with stride 2 fused"); });
    leg("neg-counted-minus-gather", () -> { Doc d = gatherDoc("minusWord#"); yes(ca.apply(new OptCtx(), d) == d, "minusWord# gather refused"); });
    leg("neg-counted-stride17", () -> { Doc d = countDoc("0", "17", "34"); yes(ca.apply(new OptCtx(), d) == d, "stride 17 refused"); });
    leg("neg-counted-overflow-endpoint", () -> { Doc d = countDoc("1152921504606846977", "16", "1152921504606847008"); yes(ca.apply(new OptCtx(), d) == d, "endpoint outside 2^60 window refused"); });
    leg("neg-stream-minus-swapped", () -> { Doc d = streamDoc("-#", true, ">=#", false, false, "1"); yes(sf.apply(new OptCtx(), d) == d, "swapped y -# acc refused (non-commutative)"); });
    leg("neg-stream-stride0", () -> { Doc d = streamDoc("+#", true, ">=#", false, false, "0"); yes(sf.apply(new OptCtx(), d) == d, "stride 0 generator refused"); });
    leg("neg-stream-badbound", () -> { Doc d = streamDoc("+#", true, "<#", false, false, "1"); yes(sf.apply(new OptCtx(), d) == d, "<# with exit-on-true pairing refused"); });
    System.out.println(fails == 0 ? "W292 SUMMARY ok" : "W292 SUMMARY failures=" + fails); if (fails != 0) System.exit(1);
  }
}
"""
class SourcePins(unittest.TestCase):
    def test_notes_and_pins(self) -> None:
        ca, sf = CA.read_text(), SF.read_text()
        self.assertIn("Note [Gather fold widening]", ca); self.assertIn('"or#", "xor#", "and#"', ca)
        self.assertIn("stride > 16", ca); self.assertIn("(1L << 60)", ca); self.assertIn("resolvesGather(gdefs, defs, v1.id().key(), loadBinderKey, h)", ca)
        self.assertIn("Note [Counted generator bound layouts and stride]", sf); self.assertIn("SF_FOLD_OPS", sf); self.assertIn('"andI#", "orI#", "xorI#", "-#"', sf); self.assertIn("exitOnTrue", sf); self.assertIn("sfIntLitValue", sf); self.assertIn("stride < 1 || stride > 8", sf)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cf = COMP / "ghcjvm/compiler/opt/CountedArrayLoopPass.class"
        stale = not cf.is_file() or any(s.stat().st_mtime > cf.stat().st_mtime_ns / 1e9 for s in (CA, SF))
        if stale:
            p = subprocess.run(["javac", "-cp", f"{COMP}:{RTS}", "-d", str(COMP), str(CA), str(SF)], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w292-e04-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W292E04Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.opt.W292E04Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-4000:] + p.stdout[-4000:])
        for m in POS + NEG: self.assertIn("ok " + m, p.stdout, "missing leg: " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
    unittest.main()
