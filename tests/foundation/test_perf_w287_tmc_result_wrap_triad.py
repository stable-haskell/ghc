#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w287-e05: TMC through strict constructor/wrapper frames.
Regression: ResultWrappedTmcPass chain matcher accepted only cons+pair
lets, and TmcLowering LINK shape only a bare cons wrap, so a single-field
strict frame (F[pair], F[cons], F[val], F[t] inside (:)) refused wholesale.
Fix: linear, alias-free frame binds (distinct binder/arg keys, single use,
frame ctor disjoint from cons/pair/Right/Left) peel to the classic shapes;
the worker rebuilds only an element frame per step and keeps a framed
terminator verbatim. (+): framed pair/elem/terminator rewrites, framed
classify+accumulation. (-): aliased frame binder, doubly-used pair,
word-lane/dup/two-hole framed wraps refuse; decide() stays analysis-only."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
RW = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/ResultWrappedTmcPass.java"
TL = ROOT / "jvm/compiler/src/ghcjvm/compiler/TmcLowering.java"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
POS = ("reg-rw-framed-pair", "pos-rw-framed-elem", "pos-rw-framed-term", "pos-tmc-framed", "pos-rw-framed-skip")
NEG = ("neg-rw-frame-alias", "neg-rw-frame-twice", "neg-tmc-framed")
JAVA = r"""package ghcjvm.compiler.opt;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.compiler.TmcLowering;
import java.util.*;
public final class W287E05Check {
  static int fails; static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } } static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Ident id(String k) { return new Ident(k, "binding", "u", "M", "v", k, null, 0); }
  static Binder B(String k) { return new Binder(id(k), List.of(Rep.LIFTED), false); } static VarArg va(String k) { return new VarArg(id(k)); }
  static App app(String f, Arg... a) { return new App(id(f), List.of(a)); }
  static ConE con(String c, Arg... a) { return new ConE(id(c), List.of(a), null); }
  static Alt alt(String c, List<Binder> bs, Expr r) { return new Alt("data", id(c), null, bs, r); }
  static Alt dalt(String c, Expr r) { return new Alt("default", null, null, List.of(), r); }
  static CaseE cas(Expr s, String b, List<Alt> alts) { return new CaseE(s, B(b), new AltType("alg", 0, null, null), alts); }
  static LetE let(String b, String c, List<Arg> a, Expr body) { return new LetE(false, false, List.of(new Bind(B(b), new ConRhs(null, id(c), a, List.of()))), body); }
  static Constructor ctor(String n, Rep... f) { return new Constructor(id(n), null, 0, f.length, List.of(f), null); } static Map<String, Constructor> ctors() {
    Map<String, Constructor> m = new HashMap<>();
    for (String[] sp : new String[][]{{":", "LL"}, {"[]", ""}, {"(,)", "LL"}, {"Right", "L"}, {"Left", "L"}, {"Just", "L"}, {"Nothing", ""}, {"True", ""}, {"False", ""}, {"F", "L"}, {"G", "L"}, {"Fw", "W"}}) {
      List<Rep> fs = new ArrayList<>(); for (char ch : sp[1].toCharArray()) fs.add(ch == 'W' ? Rep.WORD : Rep.LIFTED);
      m.put(id(sp[0]).key(), new Constructor(id(sp[0]), null, 0, fs.size(), fs, null));
    }
    return m;
  }
  static Doc doc(int mode) {
    Expr chain; Expr term = let("termPair", "(,)", List.of(va("nilExt"), va("t")), con("Right", va("termPair")));
    if (mode == 1) chain = let("consCell", ":", List.of(va("val"), va("more")), let("pairCell", "(,)", List.of(va("consCell"), va("r3")), let("frameCell", "F", List.of(va("pairCell")), con("Right", va("frameCell")))));
    else if (mode == 2) chain = let("elemFrame", "F", List.of(va("val")), let("consCell", ":", List.of(va("elemFrame"), va("more")), let("pairCell", "(,)", List.of(va("consCell"), va("r3")), con("Right", va("pairCell")))));
    else if (mode == 4) chain = let("consCell", ":", List.of(va("val"), va("more")), let("pairCell", "(,)", List.of(va("consCell"), va("r3")), let("val", "F", List.of(va("pairCell")), con("Right", va("val")))));
    else if (mode == 5) chain = let("consCell", ":", List.of(va("val"), va("more")), let("pairCell", "(,)", List.of(va("consCell"), va("r3")), let("f1", "F", List.of(va("pairCell")), let("f2", "G", List.of(va("pairCell")), con("Right", va("f1"))))));
    else if (mode == 6) { chain = let("consCell", ":", List.of(va("val"), va("more")), let("frameCell", "F", List.of(va("consCell")), let("pairCell", "(,)", List.of(va("frameCell"), va("r3")), con("Right", va("pairCell")))));
      Expr guard = cas(con("True"), "gb", List.of(alt("True", List.of(), chain), alt("False", List.of(),
        let("skipPair", "(,)", List.of(va("more"), va("r3")), let("skipFrame", "F", List.of(va("skipPair")), con("Right", va("skipFrame")))))));
      chain = guard;
    } else chain = let("consCell", ":", List.of(va("val"), va("more")), let("pairCell", "(,)", List.of(va("consCell"), va("r3")), con("Right", va("pairCell"))));
    if (mode == 3) term = let("termPair", "(,)", List.of(va("nilExt"), va("t")), let("termFrame", "F", List.of(va("termPair")), con("Right", va("termFrame"))));
    Expr selfCase = cas(app("f", va("rest"), va("t")), "w", List.of(alt("Left", List.of(B("l")), app("w")),
        alt("Right", List.of(B("r2")), cas(app("r2"), "tw", List.of(alt("(,)", List.of(B("more"), B("r3")), chain))))));
    Expr parse = cas(app("parse", va("rest")), "pw", List.of(alt("Left", List.of(B("pl")), app("pw")),
        alt("Right", List.of(B("pr")), cas(app("pr"), "tw2", List.of(alt("(,)", List.of(B("val"), B("r1")), selfCase))))));
    Expr body = cas(app("ds"), "wild", List.of(alt("[]", List.of(), term), alt(":", List.of(B("h"), B("rest")), parse)));
    Bind bind = new Bind(B("f"), new Closure("non-updatable", null, List.of(), List.of(B("ds"), B("t")), body, List.of(), false));
    Map<String, External> exts = Map.of("revExt", new External(new Ident("revExt", "external", "u", "GHC.Internal.List", "v", "reverse", null, 0), 1, null, null, List.of(), false),
        "nilExt", new External(new Ident("nilExt", "external", "u", "M", "v", "[]", null, 0), 0, null, null, List.of(), false));
    return new Doc("u", "M", List.of(), List.of(new BindGroup(true, List.of(bind))), ctors(), Map.of(), exts, null);
  }
  static int count(Expr e, boolean isCon, String k) {
    int n = 0;
    if (e instanceof ConE x) { if (isCon && x.con().key().equals(k)) n++; }
    else if (e instanceof App x) { if (!isCon && x.fun().key().equals(k)) n++; }
    else if (e instanceof CaseE x) { n += count(x.scrut(), isCon, k); for (Alt a : x.alts()) n += count(a.rhs(), isCon, k); }
    else if (e instanceof LetE x) { for (Bind b : x.binds()) { if (b.rhs() instanceof ConRhs cr && isCon && cr.con().key().equals(k)) n++; if (b.rhs() instanceof Closure cl) n += count(cl.body(), isCon, k); } n += count(x.body(), isCon, k); }
    else if (e instanceof TickE x) { n += count(x.body(), isCon, k); }
    return n;
  }
  static Bind worker(Doc d) { for (Item it : d.bindings()) if (it instanceof BindGroup g) for (Bind b : g.binds()) if (b.binder().id().name().contains("$tmc")) return b; return null; } static Expr wbody(Doc d) { Bind w = worker(d); yes(w != null, "worker lifted"); return ((Closure) w.rhs()).body(); }
  public static void main(String[] args) {
    ResultWrappedTmcPass pass = new ResultWrappedTmcPass();
    leg("reg-rw-framed-pair", () -> { Doc d = doc(1); Doc o = pass.apply(new OptCtx(), d); Expr wb = wbody(o);
      yes(o != d && count(wb, true, "Right") == 1 && count(wb, true, "F") == 0, "F[pair] peels, frame discarded"); });
    leg("pos-rw-framed-elem", () -> { Doc d = doc(2); Doc o = pass.apply(new OptCtx(), d); Expr wb = wbody(o);
      yes(o != d && count(wb, true, "F") == 1 && count(wb, true, "Right") == 1, "F[val] rebuilt per step"); });
    leg("pos-rw-framed-term", () -> { Doc d = doc(3); Doc o = pass.apply(new OptCtx(), d); Expr wb = wbody(o);
      yes(o != d && count(wb, true, "F") == 1 && count(wb, true, "Right") == 1, "framed terminator kept verbatim"); });
    leg("pos-rw-framed-skip", () -> { Doc d = doc(6); Doc o = pass.apply(new OptCtx(), d); Expr wb = wbody(o);
      yes(o != d && count(wb, true, "F") == 0, "guarded framed build+skip arms loop, frames discarded"); });
    leg("neg-rw-frame-alias", () -> { Doc d = doc(4); yes(pass.apply(new OptCtx(), d) == d, "frame binder aliases val refuses"); });
    leg("neg-rw-frame-twice", () -> { Doc d = doc(5); yes(pass.apply(new OptCtx(), d) == d, "pair used by two frames refuses"); });
    leg("pos-tmc-framed", () -> {
      var cm = ctors();
      var inner = TmcLowering.classifyFramedWrap(let("wCell", "F", List.of(va("t")), con(":", va("h"), va("wCell"))), "t", cm);
      yes(inner.isPresent() && TmcLowering.isFramedEmitterSupportedWrap(inner.get()) && inner.get().holeIndex() == 1 && inner.get().holeThroughFrame() && inner.get().frameKeys().equals(List.of("F")) && inner.get().siblingKeys().equals(List.of("h")), "inner F[t] in (:)"); var outer = TmcLowering.classifyFramedWrap(let("cCell", ":", List.of(va("h"), va("t")), con("F", va("cCell"))), "t", cm); yes(outer.isPresent() && TmcLowering.isFramedEmitterSupportedWrap(outer.get()) && outer.get().frameKeys().equals(List.of("F")), "outer F[(:) h t]");
      var dbl = TmcLowering.classifyFramedWrap(let("cCell", ":", List.of(va("h"), va("t")), let("mCell", "G", List.of(va("cCell")), con("F", va("mCell")))), "t", cm);
      yes(dbl.isPresent() && dbl.get().frameKeys().equals(List.of("F", "G")), "double outer frame"); Expr linkRhs = let("wCell", "F", List.of(va("res")), con(":", va("h"), va("wCell"))); CaseE link = cas(app("f", va("tl")), "res", List.of(dalt("default", linkRhs)));
      Expr body = cas(app("xs"), "ob", List.of(alt("[]", List.of(), app("nilv")), alt(":", List.of(B("h"), B("tl")), link)));
      var clo = new Closure(null, null, List.of(), List.of(B("xs")), body, null, false);
      var acc = TmcLowering.analyzeFramedAccumulation(id("f"), clo, cm); yes(acc.isPresent() && acc.get().links() == 1 && !acc.get().emitterSealable() && acc.get().headVarKey().equals("h"), "framed accumulation uniform"); yes(!TmcLowering.decide(id("f"), clo, cm).claimed(), "decide still refuses framed (no framed seal)"); });
    leg("neg-tmc-framed", () -> {
      var cm = ctors();
      yes(TmcLowering.classifyFramedWrap(let("wCell", "F", List.of(va("t")), con(":", va("h"), va("h"))), "t", cm).isEmpty(), "dup sibling/no hole via alias refuses");
      yes(TmcLowering.classifyFramedWrap(let("wCell", "F", List.of(va("h")), con(":", va("h"), va("wCell"))), "t", cm).isEmpty(), "frame around sibling refuses");
      var ww = TmcLowering.classifyFramedWrap(let("wCell", "Fw", List.of(va("t")), con(":", va("h"), va("wCell"))), "t", cm);
      yes(ww.isPresent() && ww.get().wordSiblings() == 1 && !TmcLowering.isFramedBinaryWrap(ww.get()), "word frame classifies, not binary");
      yes(TmcLowering.classifyFramedWrap(con(":", va("h"), va("t")), "t", cm).isEmpty(), "plain wrap is not framed");
      yes(TmcLowering.classifyFramedWrap(let("t", "F", List.of(va("t")), con(":", va("h"), va("t"))), "t", cm).isEmpty(), "cell aliases tail refuses");
      yes(TmcLowering.classifyFramedWrap(null, "t", cm).isEmpty() && TmcLowering.classifyFramedWrap(con("F", va("x")), null, cm).isEmpty() && TmcLowering.classifyFramedWrap(con("F", va("x")), "t", null).isEmpty(), "nulls refuse"); });
    System.out.println(fails == 0 ? "W287 SUMMARY ok" : "W287 SUMMARY failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class SourcePins(unittest.TestCase):
    def test_framed_shapes(self) -> None:
        rw, tl = RW.read_text(), TL.read_text()
        for m in ("classifyFramedWrap", "FramedWrap", "analyzeFramedAccumulation", "isFramedEmitterSupportedWrap"):
            self.assertIn(m, tl)
        for m in ("elemFrame", "frameBinderKeys", "matchSkipBind"):
            self.assertIn(m, rw)
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        pairs = ((RW, COMP / "ghcjvm/compiler/opt/ResultWrappedTmcPass.class"), (TL, COMP / "ghcjvm/compiler/TmcLowering.class"))
        stale = any(not f.is_file() or s.stat().st_mtime > f.stat().st_mtime_ns / 1e9 for s, f in pairs)
        if stale:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, timeout=900, text=True)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w287e05-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W287E05Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")): self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.opt.W287E05Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-3000:])
        for marker in POS + NEG: self.assertIn("ok " + marker, p.stdout, "missing leg: " + marker)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
    unittest.main()
