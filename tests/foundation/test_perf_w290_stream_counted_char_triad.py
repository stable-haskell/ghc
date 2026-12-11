#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w290-e10: reversed bounds, bitwise folds, wider unroll.

Regression: counted loops and counted generators spelled only as
(>=# idx len) / (<# idx len) refused the complementary reversed forms
(<=# len idx) / (># len idx); strict counted stream folds admitted only
+#/*# steps; static ASCII unpacks capped at 8 bytes refused 9..16-byte
literals (punctuation, keywords, short format strings).
Fix: CountedArrayLoopPass canonicalizes reversed bound tests (complementary
ops only, exactly one index side); StreamFoldFusionPass admits andI#/orI#/
xorI# folds (commutative) and the reversed <=# generator bound via the
swappedExit flag; CharBuilderSinkPass raises MAX_UNROLL 8 -> 16.
(+): reversed-bound gather, bound-trip table, andI# fold, <=# generator,
16-byte unroll. (-): off-by-one reversed ops (<# len idx, ># hi i with the
exit layout) and a 17-byte static all keep the input Doc identical.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CA = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/CountedArrayLoopPass.java"
SF = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/StreamFoldFusionPass.java"
CB = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/CharBuilderSinkPass.java"
COMP = ROOT / ".build/jvm/compiler"; RTS = ROOT / ".build/jvm/rts"
POS = ("reg-counted-reversed-bound", "pos-bound-trip-table", "reg-streamfold-bitwise", "reg-streamfold-reversed-bound", "pos-char-unroll16")
NEG = ("neg-counted-offbyone", "neg-streamfold-badbound", "neg-char-unroll17")
JAVA = r"""package ghcjvm.compiler.opt;
import ghcjvm.compiler.Jstg.*;
import java.nio.charset.StandardCharsets;
import java.util.List; import java.util.Map;
public final class W290E10Check {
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
  static CaseE exitCase(String op, String a0, String a1, Expr exitE, Expr bodyE) {
    return new CaseE(op(op, List.of(v(a0), v(a1)), Rep.INT), b("gb", Rep.INT), new AltType("prim", 0, null, Rep.INT), List.of(litA("1", exitE), dft(bodyE)));
  }
  static Doc gatherDoc(String exitOp, boolean reversed) {
    Expr tail = new App(id("loop"), List.of(v("fb"), v("sb")));
    Expr step = pcase(op("+#", List.of(v("idx"), lit("1")), Rep.INT), "sb", Rep.INT, tail);
    Expr fold = pcase(op("or#", List.of(v("acc"), v("sh")), Rep.WORD), "fb", Rep.WORD, step);
    Expr shift = pcase(op("uncheckedShiftL#", List.of(v("zb"), v("am")), Rep.WORD), "sh", Rep.WORD, fold);
    Expr amount = pcase(op("uncheckedIShiftL#", List.of(v("idx"), lit("3")), Rep.INT), "am", Rep.INT, shift);
    Expr zext = pcase(op("word8ToWord#", List.of(v("lb")), Rep.WORD), "zb", Rep.WORD, amount);
    Expr load = new CaseE(op("indexWord8Array#", List.of(v("arr"), v("idx")), Rep.WORD8), b("lb", Rep.WORD8), new AltType("prim", 0, null, Rep.WORD8), List.of(dft(zext)));
    Expr exit = reversed ? exitCase(exitOp, "len", "idx", new App(id("acc"), List.of()), load) : exitCase(exitOp, "idx", "len", new App(id("acc"), List.of()), load);
    Closure loop = new Closure("reentrant", "current", List.of(id("len"), id("arr")), List.of(b("acc", Rep.WORD), b("idx", Rep.INT)), exit, List.of(Rep.WORD), false);
    Expr let = new LetE(true, true, List.of(new Bind(b("loop", Rep.LIFTED), loop)), new App(id("loop"), List.of(v("acc0"), lit("0"))));
    return topDoc(let, List.of(b("acc0", Rep.WORD), b("arr0", Rep.UNLIFTED), b("len", Rep.INT)), Map.of());
  }
  static Doc streamDoc(String foldOp, String genOp, boolean genReversed) {
    Ident nilC = cid("nilc", "[]"), consC = cid("consc", ":");
    Map<String, Constructor> ctors = Map.of(nilC.key(), new Constructor(nilC, id("List"), 0, 0, List.of(), null), consC.key(), new Constructor(consC, id("List"), 1, 2, List.of(), null));
    Expr goTail = new App(id("go"), List.of(v("fb"), v("ys")));
    Expr fold = pcase(op(foldOp, List.of(v("y"), v("ab")), Rep.INT), "fb", Rep.INT, goTail);
    Expr strict = pcase(new App(id("acc"), List.of()), "ab", Rep.INT, fold);
    Closure go = new Closure("reentrant", "current", List.of(), List.of(b("acc", Rep.INT), b("xs", Rep.LIFTED)), new CaseE(new App(id("xs"), List.of()), b("xb", Rep.LIFTED), new AltType("alg", 0, null, null), List.of(new Alt("data", nilC, null, List.of(), new App(id("acc"), List.of())), new Alt("data", consC, null, List.of(b("y", Rep.INT), b("ys", Rep.LIFTED)), strict))), List.of(Rep.INT), false);
    App genTail = new App(id("gen"), List.of(v("sb"), v("hi"), v("arr")));
    Closure thunk = new Closure("non-updatable", "current", List.of(id("gen")), List.of(), genTail, List.of(), false);
    Expr consE = new ConE(consC, List.of(v("elem"), v("thk")), List.of());
    Expr step = pcase(op("+#", List.of(v("i"), lit("1")), Rep.INT), "sb", Rep.INT, new LetE(false, false, List.of(new Bind(b("thk", Rep.LIFTED), thunk)), consE));
    Expr load = new CaseE(op("indexArray#", List.of(v("arr"), v("i")), Rep.LIFTED), b("tb", Rep.LIFTED), new AltType("alg", 0, null, null), List.of(new Alt("data", cid("tup", "(#,#)"), null, List.of(b("elem", Rep.INT)), step)));
    Expr genExit = genReversed ? exitCase(genOp, "hi", "i", new ConE(nilC, List.of(), List.of()), load) : exitCase(genOp, "i", "hi", new ConE(nilC, List.of(), List.of()), load);
    Closure gen = new Closure("reentrant", "current", List.of(), List.of(b("i", Rep.INT), b("hi", Rep.INT), b("arr", Rep.UNLIFTED)), genExit, List.of(), false);
    Expr entry = new CaseE(new App(id("gen"), List.of(lit("0"), v("hi0"), v("arr0"))), b("xs0", Rep.LIFTED), new AltType("alg", 0, null, null), List.of(dft(new App(id("go"), List.of(v("init0"), v("xs0"))))));
    Expr let = new LetE(true, true, List.of(new Bind(b("go", Rep.LIFTED), go), new Bind(b("gen", Rep.LIFTED), gen)), entry);
    return topDoc(let, List.of(b("init0", Rep.INT), b("hi0", Rep.INT), b("arr0", Rep.UNLIFTED)), ctors);
  }
  static Doc charDoc(byte[] bs) {
    Ident cons = cid("cons", ":"), nilc = cid("nilc", "[]"), charc = cid("charc", "C#");
    Map<String, Constructor> ctors = Map.of(cons.key(), new Constructor(cons, id("List"), 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null), nilc.key(), new Constructor(nilc, id("List"), 0, 0, List.of(), null), charc.key(), new Constructor(charc, id("Char"), 0, 1, List.of(Rep.LIFTED), null));
    Ident unpack = id("unpackCString#"), nilv = id("nilv");
    Map<String, External> exts = Map.of(unpack.key(), new External(unpack, 1, null, null, null, false), nilv.key(), new External(new Ident("nilv", "binding", null, null, "v", "[]", null, 0), 0, null, null, null, false));
    Bind t = new Bind(b("top", Rep.LIFTED), new Closure("non-updatable", null, List.of(), List.of(), new App(unpack, List.of(v("s0"))), List.of(), false));
    List<Item> items = List.of(new StringItem(b("s0", Rep.LIFTED), bs), new BindGroup(false, List.of(t)));
    return new Doc("u", "M", List.of(), items, ctors, Map.of(), exts, null);
  }
  public static void main(String[] args) {
    CountedArrayLoopPass ca = new CountedArrayLoopPass(); StreamFoldFusionPass sf = new StreamFoldFusionPass(); CharBuilderSinkPass cb = new CharBuilderSinkPass();
    leg("reg-counted-reversed-bound", () -> { Doc d = gatherDoc("<=#", true); Doc o = ca.apply(new OptCtx(), d); yes(o != d, "reversed <=# gather fused (pre-fix identical)"); yes(o.toString().contains("indexWordArray#"), "word loop present"); });
    leg("pos-bound-trip-table", () -> { for (int len : new int[]{-1, 0, 1, 2, 7, 8, 9, 16}) { int fwd = 0, rev = 0; long i = 0; while (!(i >= len)) { fwd++; i++; } long j = 0; while (!(len <= j)) { rev++; j++; } yes(fwd == rev && rev == Math.max(len, 0), "len=" + len); } Doc d = gatherDoc(">#", true); yes(ca.apply(new OptCtx(), d) == d, "reversed ># with exit-on-true is nonstandard layout, refused"); });
    leg("reg-streamfold-bitwise", () -> { Doc d = streamDoc("andI#", ">=#", false); Doc o = sf.apply(new OptCtx(), d); yes(o != d, "andI# stream fold fused (pre-fix identical)"); yes(o.toString().contains("sffused") && o.toString().contains("andI#"), "fused andI# loop spliced"); });
    leg("reg-streamfold-reversed-bound", () -> { Doc d = streamDoc("xorI#", "<=#", true); Doc o = sf.apply(new OptCtx(), d); yes(o != d, "reversed <=# generator fused (pre-fix identical)"); yes(o.toString().contains("xorI#"), "fused xorI# loop spliced"); });
    leg("pos-char-unroll16", () -> { byte[] bs = "hello,world!xy".getBytes(StandardCharsets.UTF_8); yes(bs.length == 14, "14 bytes"); Doc d = charDoc(bs); Doc o = cb.apply(new OptCtx(), d); yes(o != d, "14-byte static unrolled (pre-fix identical)"); String s = o.toString(); yes(s.contains("119") && s.contains("33"), "w/! code points present"); Doc d16 = charDoc("0123456789abcdef".getBytes(StandardCharsets.UTF_8)); yes(cb.apply(new OptCtx(), d16) != d16, "16-byte boundary unrolled"); });
    leg("neg-counted-offbyone", () -> { Doc d = gatherDoc("<#", true); yes(ca.apply(new OptCtx(), d) == d, "reversed <# len idx (idx>len) refused"); Doc e = gatherDoc(">=#", true); yes(ca.apply(new OptCtx(), e) == e, "reversed >=# len idx (idx<=len) refused"); });
    leg("neg-streamfold-badbound", () -> { Doc d = streamDoc("+#", ">#", true); yes(sf.apply(new OptCtx(), d) == d, "reversed ># hi i with exit layout refused"); });
    leg("neg-char-unroll17", () -> { Doc d = charDoc("0123456789abcdefg".getBytes(StandardCharsets.UTF_8)); yes(cb.apply(new OptCtx(), d) == d, "17-byte static refused"); });
    System.out.println(fails == 0 ? "W290 SUMMARY ok" : "W290 SUMMARY failures=" + fails); if (fails != 0) System.exit(1);
  }
}
"""
class SourcePins(unittest.TestCase):
    def test_notes_and_pins(self) -> None:
        ca, sf, cb = CA.read_text(), SF.read_text(), CB.read_text()
        self.assertIn("Note [Reversed counted bound test]", ca); self.assertIn("canonBoundOp", ca)
        self.assertIn("SF_FOLD_OPS", sf); self.assertIn("swappedExit", sf); self.assertIn('"andI#", "orI#", "xorI#"', sf)
        self.assertIn("Note [Static unroll widening]", cb); self.assertIn("MAX_UNROLL = 16", cb)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cf = COMP / "ghcjvm/compiler/opt/CountedArrayLoopPass.class"
        stale = not cf.is_file() or any(s.stat().st_mtime > cf.stat().st_mtime_ns / 1e9 for s in (CA, SF, CB))
        if stale:
            p = subprocess.run(["javac", "-cp", f"{COMP}:{RTS}", "-d", str(COMP), str(CA), str(SF), str(CB)], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w290-e10-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W290E10Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.opt.W290E10Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-4000:] + p.stdout[-4000:])
        for m in POS + NEG: self.assertIn("ok " + m, p.stdout, "missing leg: " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
    unittest.main()
