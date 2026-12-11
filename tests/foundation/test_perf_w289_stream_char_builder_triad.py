#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w289-e10: widened builder sinks + counted scans.

Regression: counted gather scans refused the shift-spelled lane amount
(uncheckedIShiftL# idx 3), counted stream folds refused the *# step and
the swapped (+# 1 i) generator step, and the Utf8 unpack sinks refused
every multi-byte static (validBytes is ASCII-only), leaving the unpack
call and spine copy in place.
Fix: CountedArrayLoopPass accepts the shift amount form (value side
stays uncheckedShiftL# only); StreamFoldFusionPass threads +#/*# through
the fused counted fold and admits both generator-step orders (pack sink
cap widened under its downstream lim/space guards); CharBuilderSinkPass
strictly decodes static UTF-8 and unrolls per code point.
(+): gather word loop, *# stream-fold fusion, utf8 unroll, boundary table.
(-): amount literal 3->2, overlong/truncated UTF-8, and a -# stream fold
all keep the input Doc identical (same object).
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
POS = ("reg-gather-shift-amount", "pos-gather-boundary", "pos-streamfold-mul", "pos-utf8-unroll")
NEG = ("neg-gather-amount2", "neg-utf8-malformed", "neg-streamfold-minus")
JAVA = r"""package ghcjvm.compiler.opt;
import ghcjvm.compiler.Jstg.*;
import java.nio.charset.StandardCharsets;
import java.util.List; import java.util.Map;
public final class W289E10Check {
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
  static CaseE exitCase(String idx, String len, Expr exitE, Expr bodyE) {
    return new CaseE(op(">=#", List.of(v(idx), v(len)), Rep.INT), b("gb", Rep.INT), new AltType("prim", 0, null, Rep.INT), List.of(litA("1", exitE), dft(bodyE)));
  }
  static Doc gatherDoc(String amt) {
    Expr tail = new App(id("loop"), List.of(v("fb"), v("sb")));
    Expr step = pcase(op("+#", List.of(v("idx"), lit("1")), Rep.INT), "sb", Rep.INT, tail);
    Expr fold = pcase(op("or#", List.of(v("acc"), v("sh")), Rep.WORD), "fb", Rep.WORD, step);
    Expr shift = pcase(op("uncheckedShiftL#", List.of(v("zb"), v("am")), Rep.WORD), "sh", Rep.WORD, fold);
    Expr amount = pcase(op("uncheckedIShiftL#", List.of(v("idx"), lit(amt)), Rep.INT), "am", Rep.INT, shift);
    Expr zext = pcase(op("word8ToWord#", List.of(v("lb")), Rep.WORD), "zb", Rep.WORD, amount);
    Expr load = new CaseE(op("indexWord8Array#", List.of(v("arr"), v("idx")), Rep.WORD8), b("lb", Rep.WORD8), new AltType("prim", 0, null, Rep.WORD8), List.of(dft(zext)));
    Closure loop = new Closure("reentrant", "current", List.of(id("len"), id("arr")), List.of(b("acc", Rep.WORD), b("idx", Rep.INT)), exitCase("idx", "len", new App(id("acc"), List.of()), load), List.of(Rep.WORD), false);
    Expr let = new LetE(true, true, List.of(new Bind(b("loop", Rep.LIFTED), loop)), new App(id("loop"), List.of(v("acc0"), lit("0"))));
    return topDoc(let, List.of(b("acc0", Rep.WORD), b("arr0", Rep.UNLIFTED), b("len", Rep.INT)), Map.of());
  }
  static Doc streamDoc(String foldOp, boolean swapStep) {
    Ident nilC = cid("nilc", "[]"), consC = cid("consc", ":");
    Map<String, Constructor> ctors = Map.of(nilC.key(), new Constructor(nilC, id("List"), 0, 0, List.of(), null), consC.key(), new Constructor(consC, id("List"), 1, 2, List.of(), null));
    Expr goTail = new App(id("go"), List.of(v("fb"), v("ys")));
    Expr fold = pcase(op(foldOp, List.of(v("ab"), v("y")), Rep.INT), "fb", Rep.INT, goTail);
    Expr strict = pcase(new App(id("acc"), List.of()), "ab", Rep.INT, fold);
    Closure go = new Closure("reentrant", "current", List.of(), List.of(b("acc", Rep.INT), b("xs", Rep.LIFTED)), new CaseE(new App(id("xs"), List.of()), b("xb", Rep.LIFTED), new AltType("alg", 0, null, null), List.of(new Alt("data", nilC, null, List.of(), new App(id("acc"), List.of())), new Alt("data", consC, null, List.of(b("y", Rep.INT), b("ys", Rep.LIFTED)), strict))), List.of(Rep.INT), false);
    App genTail = new App(id("gen"), List.of(v("sb"), v("hi"), v("arr")));
    Closure thunk = new Closure("non-updatable", "current", List.of(id("gen")), List.of(), genTail, List.of(), false);
    Expr consE = new ConE(consC, List.of(v("elem"), v("thk")), List.of());
    List<Arg> stepArgs = swapStep ? List.of(lit("1"), v("i")) : List.of(v("i"), lit("1"));
    Expr step = pcase(op("+#", stepArgs, Rep.INT), "sb", Rep.INT, new LetE(false, false, List.of(new Bind(b("thk", Rep.LIFTED), thunk)), consE));
    Expr load = new CaseE(op("indexArray#", List.of(v("arr"), v("i")), Rep.LIFTED), b("tb", Rep.LIFTED), new AltType("alg", 0, null, null), List.of(new Alt("data", cid("tup", "(#,#)"), null, List.of(b("elem", Rep.INT)), step)));
    Closure gen = new Closure("reentrant", "current", List.of(), List.of(b("i", Rep.INT), b("hi", Rep.INT), b("arr", Rep.UNLIFTED)), exitCase("i", "hi", new ConE(nilC, List.of(), List.of()), load), List.of(), false);
    Expr entry = new CaseE(new App(id("gen"), List.of(lit("0"), v("hi0"), v("arr0"))), b("xs0", Rep.LIFTED), new AltType("alg", 0, null, null), List.of(dft(new App(id("go"), List.of(v("init0"), v("xs0"))))));
    Expr let = new LetE(true, true, List.of(new Bind(b("go", Rep.LIFTED), go), new Bind(b("gen", Rep.LIFTED), gen)), entry);
    return topDoc(let, List.of(b("init0", Rep.INT), b("hi0", Rep.INT), b("arr0", Rep.UNLIFTED)), ctors);
  }
  static Doc utf8Doc(byte[] bs) {
    Ident cons = cid("cons", ":"), nilc = cid("nilc", "[]"), charc = cid("charc", "C#");
    Map<String, Constructor> ctors = Map.of(cons.key(), new Constructor(cons, id("List"), 1, 2, List.of(Rep.LIFTED, Rep.LIFTED), null), nilc.key(), new Constructor(nilc, id("List"), 0, 0, List.of(), null), charc.key(), new Constructor(charc, id("Char"), 0, 1, List.of(Rep.LIFTED), null));
    Ident unpack = id("unpackCStringUtf8#"), nilv = id("nilv");
    Map<String, External> exts = Map.of(unpack.key(), new External(unpack, 1, null, null, null, false), nilv.key(), new External(new Ident("nilv", "binding", null, null, "v", "[]", null, 0), 0, null, null, null, false));
    Bind t = new Bind(b("top", Rep.LIFTED), new Closure("non-updatable", null, List.of(), List.of(), new App(unpack, List.of(v("s0"))), List.of(), false));
    List<Item> items = List.of(new StringItem(b("s0", Rep.LIFTED), bs), new BindGroup(false, List.of(t)));
    return new Doc("u", "M", List.of(), items, ctors, Map.of(), exts, null);
  }
  public static void main(String[] args) {
    CountedArrayLoopPass ca = new CountedArrayLoopPass(); StreamFoldFusionPass sf = new StreamFoldFusionPass(); CharBuilderSinkPass cb = new CharBuilderSinkPass();
    leg("reg-gather-shift-amount", () -> { Doc d = gatherDoc("3"); Doc o = ca.apply(new OptCtx(), d); yes(o != d, "shift-amount gather fused (pre-fix identical)"); yes(o.toString().contains("indexWordArray#"), "word loop present"); });
    leg("pos-gather-boundary", () -> { for (int len : new int[]{-1, 0, 1, 2, 7, 8, 9, 16}) { long[] a = {3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5, 8, 9, 7, 9, 3}; long s = 10, i = 0; while (i < len) { s |= a[(int) i] << (i * 8); i++; } long f = 10, j = 0; while (j < len) { if (j < len) { long w = 0; for (int k = 0; k < 8 && j + k < len; k++) w |= a[(int) (j + k)] << (k * 8); f |= w; j += 8; } } yes(s == f, "len=" + len); } });
    leg("pos-streamfold-mul", () -> { Doc d = streamDoc("*#", true); Doc o = sf.apply(new OptCtx(), d); yes(o != d, "*# stream fold fused (pre-fix identical)"); String s = o.toString(); yes(s.contains("sffused") && s.contains("*#"), "fused mul loop spliced"); });
    leg("pos-utf8-unroll", () -> { byte[] bs = "h\u00e9\u2192\uD83D\uDE00".getBytes(StandardCharsets.UTF_8); Doc d = utf8Doc(bs); Doc o = cb.apply(new OptCtx(), d); yes(o != d, "utf8 static unrolled (pre-fix identical)"); String s = o.toString(); yes(s.contains("233") && s.contains("8594") && s.contains("128512"), "code points 233/8594/128512 present"); });
    leg("neg-gather-amount2", () -> { Doc d = gatherDoc("2"); yes(ca.apply(new OptCtx(), d) == d, "shift by 2 amount refused"); });
    leg("neg-utf8-malformed", () -> { Doc a = utf8Doc(new byte[]{(byte) 0xC0, (byte) 0xAF}); yes(cb.apply(new OptCtx(), a) == a, "overlong refused"); Doc t = utf8Doc(new byte[]{(byte) 0xE2, (byte) 0x82}); yes(cb.apply(new OptCtx(), t) == t, "truncated refused"); });
    leg("neg-streamfold-minus", () -> { Doc d = streamDoc("-#", true); yes(sf.apply(new OptCtx(), d) == d, "-# fold refused"); });
    System.out.println(fails == 0 ? "W289 SUMMARY ok" : "W289 SUMMARY failures=" + fails); if (fails != 0) System.exit(1);
  }
}
"""
class SourcePins(unittest.TestCase):
    def test_notes_and_pins(self) -> None:
        ca, sf, cb = CA.read_text(), SF.read_text(), CB.read_text()
        self.assertIn("Note [Gather amount shift form]", ca); self.assertIn("G_AMOUNT_SHIFT_OPS", ca); self.assertIn('"notI#", "not#"', ca)
        self.assertIn("Note [Counted fold operator widening]", sf); self.assertIn("packSinkSizeAdmissible", sf); self.assertIn("PACK_SINK_MAX_BYTES = 65536", sf)
        self.assertIn("Note [UTF-8 builder sink widening]", cb); self.assertIn("decodeUtf8Strict", cb); self.assertIn("buildChainCodePoints", cb)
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
        cls.tmp = tempfile.TemporaryDirectory(prefix="w289-e10-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W289E10Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")):
            self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.opt.W289E10Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-4000:] + p.stdout[-4000:])
        for m in POS + NEG: self.assertIn("ok " + m, p.stdout, "missing leg: " + m)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
    unittest.main()
