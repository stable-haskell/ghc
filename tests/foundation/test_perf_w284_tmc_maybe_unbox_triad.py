#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w284-s3b: unboxed result-wrapped TMC (Phase-2 PERF).
Regression: ResultWrappedTmcPass only lifted Either/Right recursion; the
Maybe twin rebuilt Just((val:more),r3) per step. Fix: Maybe attempt threads
the slab accumulator, builds Just+pair once at the terminator; Nothing arms
(rebuild 0-ary or propagate case binder) never touch the accumulator, so
abort ordering is unchanged. TmcLowering.classifyWrapOrNull drops the
Optional box/field copy/sibling HashSet on the LINK-leaf hot path.
(+): Maybe+Either rewrites (one wrapper build, one loop call in worker),
wrap classification incl. word sibling. (-): Nothing(val) abort, outer
abort touching state, two-hole/no-hole wraps refuse (same Doc / null)."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
RW = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/ResultWrappedTmcPass.java"
TL = ROOT / "jvm/compiler/src/ghcjvm/compiler/TmcLowering.java"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
POS = ("reg-maybe-just-tmc", "pos-either-right-tmc", "pos-wrap-or-null")
NEG = ("neg-nothing-with-arg", "neg-outer-abort-touch", "neg-wrap-or-null")
JAVA = r"""package ghcjvm.compiler.opt;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.compiler.TmcLowering;
import java.util.*;
public final class W284S3bCheck {
  static int fails;
  static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } }
  static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Ident id(String k) { return new Ident(k, "binding", "u", "M", "v", k, null, 0); }
  static Binder B(String k) { return new Binder(id(k), List.of(Rep.LIFTED), false); }
  static VarArg va(String k) { return new VarArg(id(k)); }
  static App app(String f, Arg... a) { return new App(id(f), List.of(a)); }
  static ConE con(String c, Arg... a) { return new ConE(id(c), List.of(a), null); }
  static Alt alt(String c, List<Binder> bs, Expr r) { return new Alt("data", id(c), null, bs, r); }
  static CaseE cas(Expr s, String b, List<Alt> alts) { return new CaseE(s, B(b), new AltType("alg", 0, null, null), alts); }
  static LetE let(String b, String c, List<Arg> a, Expr body) { return new LetE(false, false, List.of(new Bind(B(b), new ConRhs(null, id(c), a, List.of()))), body); }
  static Constructor ctor(String n, Rep... f) { return new Constructor(id(n), null, 0, f.length, List.of(f), null); }
  static Doc doc(boolean maybe, int badMode) {
    String ok = maybe ? "Just" : "Right", no = maybe ? "Nothing" : "Left";
    Expr abortOuter = badMode == 2 ? app("nope") : maybe ? (Expr) con(no) : app("pw");
    Expr abortSelf = badMode == 1 ? (Expr) con(no, va("val")) : maybe ? (Expr) con(no) : app("w");
    Expr chain = let("consCell", ":", List.of(va("val"), va("more")), let("pairCell", "(,)", List.of(va("consCell"), va("r3")), con(ok, va("pairCell"))));
    Expr selfCase = cas(app("f", va("rest"), va("t")), "w", List.of(
        alt(no, maybe ? List.of() : List.of(B("l")), abortSelf),
        alt(ok, List.of(B("r2")), cas(app("r2"), "tw", List.of(alt("(,)", List.of(B("more"), B("r3")), chain))))));
    Expr parse = cas(app("parse", va("rest")), "pw", List.of(
        alt(no, maybe ? List.of() : List.of(B("pl")), abortOuter),
        alt(ok, List.of(B("pr")), cas(app("pr"), "tw2", List.of(alt("(,)", List.of(B("val"), B("r1")), selfCase))))));
    Expr term = let("termPair", "(,)", List.of(va("nilExt"), va("t")), con(ok, va("termPair")));
    Expr body = cas(app("ds"), "wild", List.of(alt("[]", List.of(), term), alt(":", List.of(B("h"), B("rest")), parse)));
    Bind bind = new Bind(B("f"), new Closure("non-updatable", null, List.of(), List.of(B("ds"), B("t")), body, List.of(), false));
    Map<String, Constructor> ctors = new HashMap<>();
    for (String[] sp : new String[][]{{":", "LL"}, {"[]", ""}, {"(,)", "LL"}, {"Right", "L"}, {"Left", "L"}, {"Just", "L"}, {"Nothing", ""}, {"True", ""}, {"False", ""}}) {
      List<Rep> fs = new ArrayList<>(); for (char ch : sp[1].toCharArray()) fs.add(Rep.LIFTED);
      ctors.put(id(sp[0]).key(), new Constructor(id(sp[0]), null, 0, fs.size(), fs, null));
    }
    Map<String, External> exts = Map.of(
        "revExt", new External(new Ident("revExt", "external", "u", "GHC.Internal.List", "v", "reverse", null, 0), 1, null, null, List.of(), false),
        "nilExt", new External(new Ident("nilExt", "external", "u", "M", "v", "[]", null, 0), 0, null, null, List.of(), false));
    return new Doc("u", "M", List.of(), List.of(new BindGroup(true, List.of(bind))), ctors, Map.of(), exts, null);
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
  static Bind worker(Doc d) {
    for (Item it : d.bindings()) if (it instanceof BindGroup g) for (Bind b : g.binds()) if (b.binder().id().name().contains("$tmc")) return b;
    return null;
  }
  public static void main(String[] args) {
    ResultWrappedTmcPass pass = new ResultWrappedTmcPass();
    leg("reg-maybe-just-tmc", () -> {
      Doc d = doc(true, 0); Doc o = pass.apply(new OptCtx(), d); Bind w = worker(o);
      yes(o != d && w != null, "Maybe twin rewrites (pre-fix refused)");
      Expr wb = ((Closure) w.rhs()).body();
      yes(count(wb, true, "Just") == 1, "one Just build (terminator) got " + count(wb, true, "Just"));
      yes(count(wb, false, w.binder().id().key()) == 1, "one loop call in worker");
      yes(count(wb, true, "Nothing") == 1, "outer abort untouched, self abort replaced");
    });
    leg("pos-either-right-tmc", () -> {
      Doc d = doc(false, 0); Doc o = pass.apply(new OptCtx(), d); Bind w = worker(o);
      yes(o != d && w != null && count(((Closure) w.rhs()).body(), true, "Right") == 1, "Either path intact");
    });
    leg("neg-nothing-with-arg", () -> { Doc d = doc(true, 1); yes(pass.apply(new OptCtx(), d) == d, "Nothing(val) refuses"); });
    leg("neg-outer-abort-touch", () -> { Doc d = doc(true, 2); yes(pass.apply(new OptCtx(), d) == d, "outer abort touch refuses"); });
    leg("pos-wrap-or-null", () -> {
      Constructor kc = ctor(":", Rep.LIFTED, Rep.LIFTED);
      var ws = TmcLowering.classifyWrapOrNull(con(":", va("x"), va("t")), "t", kc);
      yes(ws != null && ws.holeIndex() == 1 && ws.siblingKeys().equals(List.of("x")), "hole@1");
      yes(TmcLowering.classifyWrap(con(":", va("x"), va("t")), "t", kc).isPresent(), "Optional delegate agrees");
      var ww = TmcLowering.classifyWrapOrNull(con("Bin", va("n"), va("t")), "t", ctor("Bin", Rep.INT, Rep.LIFTED));
      yes(ww != null && ww.wordSiblings() == 1, "word sibling still classifies");
    });
    leg("neg-wrap-or-null", () -> {
      Constructor kc = ctor(":", Rep.LIFTED, Rep.LIFTED);
      yes(TmcLowering.classifyWrapOrNull(con(":", va("t"), va("t")), "t", kc) == null, "two holes refuse");
      yes(TmcLowering.classifyWrapOrNull(con(":", va("x"), va("y")), "t", kc) == null, "no hole refuses");
      yes(TmcLowering.classifyWrapOrNull(null, "t", kc) == null, "null refuses");
    });
    System.out.println(fails == 0 ? "W284 SUMMARY ok" : "W284 SUMMARY failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class SourcePins(unittest.TestCase):
    def test_unboxed_maybe_variant(self) -> None:
        rw, tl = RW.read_text(), TL.read_text()
        self.assertIn("Note [Maybe-wrapped TMC]", rw); self.assertIn("maybe-just-tuple-tmc", rw)
        self.assertIn("scope.maybeArmed()", rw); self.assertIn("Note [Unboxed wrap classification]", tl)
        self.assertIn("WrapShape wrap = classifyWrapOrNull", tl)
        self.assertNotIn("Optional<WrapShape> classified = classifyWrap(", tl)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        pairs = ((RW, COMP / "ghcjvm/compiler/opt/ResultWrappedTmcPass.class"), (TL, COMP / "ghcjvm/compiler/TmcLowering.class"))
        stale = any(not f.is_file() or s.stat().st_mtime > f.stat().st_mtime_ns / 1e9 for s, f in pairs)
        if stale:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w284-s3b-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W284S3bCheck.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")): self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.opt.W284S3bCheck"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-4000:] + p.stdout[-4000:])
        for marker in POS + NEG: self.assertIn("ok " + marker, p.stdout, "missing leg: " + marker)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__":
    unittest.main()
