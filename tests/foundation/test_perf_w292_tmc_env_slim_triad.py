#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w292-e07: dead rec-closure env sink + TMC abort rebuild.
Regression: rec-group Closure binds were never sink candidates, so an
unreachable self-recursive worker pinned its captures in every enclosing
environment; the Either Left abort arm accepted only scrutinee propagation
(App wild), refusing the equivalent ConE Left [wild] rebuild wholesale.
Fix: reachability-from-roots sink for rec closures (captures sink with the
bind), duplicate-free dedupe, and payload-rebuild abort arms (payload is the
already-evaluated case binder, used exactly once, strictness unchanged).
(+): live rec closure via non-candidate holder keeps captures, classic TMC,
deduped/shadow-pruned frees verify. (-): wrong-payload/wrong-con rebuilds
refuse identically; shadow-only frees prune; uncaptured refs still fail
JstgVerify before and after slimming."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CB = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt"
SLIM, TMC = CB / "ClosureEnvSlimPass.java", CB / "ResultWrappedTmcPass.java"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
REG = ("reg-slim-rec-dead-closure", "reg-tmc-abort-rebuild")
POS = ("pos-slim-live-rec-closure", "pos-slim-dedupe-shadow", "pos-tmc-classic", "pos-verify-slim-output")
NEG = ("neg-slim-shadow-only", "neg-slim-uncaptured-verify", "neg-tmc-abort-wrong")
JAVA = r"""package ghcjvm.compiler.opt;
import ghcjvm.compiler.Jstg.*;
import java.util.*;
public final class W292E07Check {
  static int fails; static void leg(String n, Runnable r) { try { r.run(); System.out.println("ok " + n); } catch (Throwable t) { fails++; System.out.println("FAIL " + n + " " + t); } } static void yes(boolean b, String m) { if (!b) throw new AssertionError(m); }
  static Ident id(String k) { return new Ident(k, "binding", "u", "M", "v", k, null, 0); }
  static Ident lid(String k) { return new Ident(k, "binding", null, null, "v", k, null, 0); }
  static Binder LB(String k) { return new Binder(lid(k), List.of(Rep.LIFTED), false); }
  static Binder B(String k) { return new Binder(id(k), List.of(Rep.LIFTED), false); } static VarArg va(String k) { return new VarArg(id(k)); }
  static App app(String f, Arg... a) { return new App(id(f), List.of(a)); }
  static ConE con(String c, Arg... a) { return new ConE(id(c), List.of(a), null); }
  static Alt alt(String c, List<Binder> bs, Expr r) { return new Alt("data", id(c), null, bs, r); }
  static Alt dalt(Expr r) { return new Alt("default", null, null, List.of(), r); }
  static CaseE cas(Expr s, String b, List<Alt> alts) { return new CaseE(s, LB(b), new AltType("alg", 0, null, null), alts); }
  static LetE let(String b, String c, List<Arg> a, Expr body) { return new LetE(false, false, List.of(new Bind(B(b), new ConRhs(null, id(c), a, List.of()))), body); }
  static Map<String, External> exts(String... ks) { Map<String, External> m = new LinkedHashMap<>(); for (String k : ks) m.put(k, new External(id(k), 1, null, null, List.of(), false)); return m; }
  static Closure clo(List<Ident> free, List<Binder> args, Expr body) { return new Closure("updatable", null, free, args, body, List.of(), false); }
  static Doc docSlim(List<Ident> free, List<Binder> args, Expr body, String... extKs) {
    Bind top = new Bind(B("top"), clo(free, args, body));
    List<Bind> all = new ArrayList<>(List.of(top)); for (String k : extKs) all.add(new Bind(B(k), new ConRhs(null, id(k + "Con"), List.of(), List.of())));
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, all)), Map.of(), Map.of(), exts(extKs), null); }
  static Closure topCls(Doc d) { return (Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs(); }
  static List<String> freeKeys(Doc d) { List<String> out = new ArrayList<>(); for (Ident f : topCls(d).free()) out.add(f.key()); return out; }
  static Bind workerBind(Expr body) { if (body instanceof LetE l) { for (Bind b : l.binds()) if (b.binder().id().key().equals("worker")) return b; } return null; }
  static Doc recDoc(boolean live) {
    Closure worker = clo(List.of(lid("pin"), lid("worker")), List.of(LB("y")), app("worker", va("y"), va("pin")));
    List<Bind> binds = new ArrayList<>(List.of(new Bind(LB("worker"), worker)));
    Expr body;
    if (live) { binds.add(new Bind(new Binder(lid("holder"), List.of(Rep.LIFTED, Rep.LIFTED), false), new ConRhs(null, id("F"), List.of(va("worker")), List.of()))); body = app("keep", va("holder")); }
    else body = app("keep", va("x"));
    Expr letBody = new LetE(false, true, binds, body);
    return docSlim(List.of(lid("pin"), lid("keep")), List.of(LB("x")), letBody, "pin", "keep"); }
  static Map<String, Constructor> ctors() {
    Map<String, Constructor> m = new HashMap<>();
    for (String[] sp : new String[][]{{":", "LL"}, {"[]", ""}, {"(,)", "LL"}, {"Right", "L"}, {"Left", "L"}, {"Just", "L"}, {"Nothing", ""}, {"True", ""}, {"False", ""}}) {
      List<Rep> fs = new ArrayList<>(); for (char ch : sp[1].toCharArray()) fs.add(Rep.LIFTED);
      m.put(id(sp[0]).key(), new Constructor(id(sp[0]), null, 0, fs.size(), fs, null)); }
    return m; }
  static Doc docTmc(int abortMode) {
    Expr chain = let("consCell", ":", List.of(va("val"), va("more")), let("pairCell", "(,)", List.of(va("consCell"), va("r3")), con("Right", va("pairCell"))));
    Expr term = let("termPair", "(,)", List.of(va("nilExt"), va("t")), con("Right", va("termPair")));
    Expr leftSelf = abortMode == 0 ? app("w") : abortMode == 1 ? con("Left", va("w")) : con("Left", va("r3"));
    Expr leftOuter = abortMode == 1 ? con("Left", va("pw")) : app("pw");
    if (abortMode == 2) leftOuter = app("pw");
    Expr selfCase = cas(app("f", va("rest"), va("t")), "w", List.of(alt("Left", List.of(B("l")), leftSelf),
        alt("Right", List.of(B("r2")), cas(app("r2"), "tw", List.of(alt("(,)", List.of(B("more"), B("r3")), chain))))));
    Expr parse = cas(app("parse", va("rest")), "pw", List.of(alt("Left", List.of(B("pl")), leftOuter),
        alt("Right", List.of(B("pr")), cas(app("pr"), "tw2", List.of(alt("(,)", List.of(B("val"), B("r1")), selfCase))))));
    Expr body = cas(app("ds"), "wild", List.of(alt("[]", List.of(), term), alt(":", List.of(B("h"), B("rest")), parse)));
    Bind bind = new Bind(B("f"), new Closure("non-updatable", null, List.of(), List.of(B("ds"), B("t")), body, List.of(), false));
    Map<String, External> exts = Map.of("revExt", new External(new Ident("revExt", "external", "u", "GHC.Internal.List", "v", "reverse", null, 0), 1, null, null, List.of(), false),
        "nilExt", new External(new Ident("nilExt", "external", "u", "M", "v", "[]", null, 0), 0, null, null, List.of(), false));
    return new Doc("u", "M", List.of(), List.of(new BindGroup(true, List.of(bind))), ctors(), Map.of(), exts, null); }
  static Bind worker(Doc d) { for (Item it : d.bindings()) if (it instanceof BindGroup g) for (Bind b : g.binds()) if (b.binder().id().name().contains("$tmc")) return b; return null; }
  static boolean verifyThrows(Doc d) { try { JstgVerify.verify(d); return false; } catch (JstgVerifyException e) { return true; } }
  public static void main(String[] args) {
    ClosureEnvSlimPass slim = new ClosureEnvSlimPass(); ResultWrappedTmcPass tmc = new ResultWrappedTmcPass();
    leg("reg-slim-rec-dead-closure", () -> { Doc o = slim.apply(new OptCtx(), recDoc(false));
      yes(freeKeys(o).equals(List.of("keep")), "dead worker+pin sunk, free=" + freeKeys(o)); yes(workerBind(topCls(o).body()) == null, "worker gone"); });
    leg("reg-tmc-abort-rebuild", () -> { Doc d = docTmc(1); Doc o = tmc.apply(new OptCtx(), d);
      yes(o != d && worker(o) != null, "payload-rebuild abort arms rewrite"); });
    leg("pos-slim-live-rec-closure", () -> { Doc o = slim.apply(new OptCtx(), recDoc(true));
      yes(workerBind(topCls(o).body()) != null, "live worker kept"); yes(freeKeys(o).equals(List.of("pin", "keep")), "captures kept " + freeKeys(o)); });
    leg("pos-slim-dedupe-shadow", () -> { Doc d = docSlim(List.of(lid("a"), lid("a"), lid("b")), List.of(LB("b"), LB("x")), app("a", va("x")), "a");
      Doc o = slim.apply(new OptCtx(), d); yes(freeKeys(o).equals(List.of("a")), "dedupe+formal-shadow prune " + freeKeys(o)); });
    leg("pos-tmc-classic", () -> { Doc d = docTmc(0); Doc o = tmc.apply(new OptCtx(), d); yes(o != d && worker(o) != null, "classic propagate still fires"); });
    leg("pos-verify-slim-output", () -> { JstgVerify.verify(slim.apply(new OptCtx(), recDoc(true))); JstgVerify.verify(slim.apply(new OptCtx(), recDoc(false)));
      Doc d = docSlim(List.of(lid("a"), lid("a"), lid("b")), List.of(LB("b"), LB("x")), app("a", va("x")), "a"); JstgVerify.verify(slim.apply(new OptCtx(), d)); });
    leg("neg-slim-shadow-only", () -> { Expr body = cas(app("keep", va("x")), "s", List.of(dalt(app("s"))));
      Doc o = slim.apply(new OptCtx(), docSlim(List.of(lid("s"), lid("keep")), List.of(LB("x")), body, "s", "keep"));
      yes(freeKeys(o).equals(List.of("keep")), "shadow-only free pruned " + freeKeys(o)); JstgVerify.verify(o); });
    leg("neg-slim-uncaptured-verify", () -> { Doc d = docSlim(List.of(lid("keep")), List.of(LB("x")), app("ghost", va("x")), "keep");
      yes(verifyThrows(d), "uncaptured refused before"); yes(verifyThrows(slim.apply(new OptCtx(), d)), "still refused after slim"); });
    leg("neg-tmc-abort-wrong", () -> { Doc d2 = docTmc(2); yes(tmc.apply(new OptCtx(), d2) == d2, "wrong-payload rebuild refuses identically");
      Doc d0 = docTmc(1); Doc bad = docTmc(0); yes(tmc.apply(new OptCtx(), bad) != bad, "sanity classic"); yes(worker(d0) == null, "pre body has no worker"); });
    System.out.println(fails == 0 ? "W292E07 OK" : "W292E07 failures=" + fails);
    if (fails != 0) System.exit(1);
  }
}
"""
class SourcePins(unittest.TestCase):
    def test_pins(self) -> None:
        slim, tmc = SLIM.read_text(), TMC.read_text()
        for needle in ("isRecSinkClosure", "dedupFree"): self.assertIn(needle, slim)
        for needle in ("abortRebuildsPayload",): self.assertIn(needle, tmc)
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
class HarnessRun(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w292e07-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W292E07Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src, SLIM, TMC], classpath=[COMP, RTS])
    def test_harness(self) -> None:
        if not (shutil.which("java") and shutil.which("javac")): self.skipTest("no JDK")
        p = subprocess.run([shutil.which("java"), "-cp", f"{self.cp}:{COMP}:{RTS}", "ghcjvm.compiler.opt.W292E07Check"], cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stderr[-3000:] + p.stdout[-3000:])
        for marker in REG + POS + NEG: self.assertIn("ok " + marker, p.stdout, "missing leg: " + marker)
        self.assertNotIn("FAIL ", p.stdout)
if __name__ == "__main__": unittest.main()
