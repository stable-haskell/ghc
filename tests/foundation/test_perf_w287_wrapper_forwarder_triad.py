#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w287-e08): trivial cross-binding wrapper-thunk and
forwarder-stub bypass in SmallWrapperInlinePass + ForwarderCallThroughPass.
Regression: forwarder chains resolved only to an external terminus and
refused tick-wrapped bodies; every zero-formal thunk was refused, so
``w = G.g a`` aliases paid a thunk entry per use.
Fix: Note [Cross-binding terminus and tick-wrapped forwarder] (censused
local same-arity terminus; tick lists composed per hop, re-wrapped at the
site) and Note [Trivial thunk bypass] (reentrant ``w = g args`` over
global/non-string args copied at zero-arg uses, chain-guarded, budgeted).
Positive (+): chain-to-local, tick composition, thunk chain, wrapper pin.
Negative (-): mismatched/twice-bound terminus, updatable/string/local-arg/
shadowed/argful thunk -- all keep the original call."""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT))
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMPILER = ROOT / ".build" / "jvm" / "compiler"; RTS = ROOT / ".build" / "jvm" / "rts"
OPT = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt"
JAVA = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*; import ghcjvm.compiler.opt.*; import java.util.*;
public final class W287WrapFwdCheck {
  static int bad;
  static void ck(boolean c, String n) { System.out.println((c ? "ok " : "FAIL ") + n); if (!c) bad++; }
  static Ident id(String k) { return new Ident(k, "binding", "u", "M", "v", k, null, -1); }
  static Ident loc(String k) { return new Ident(k, "binding", null, null, "v", k, null, 1); }
  static Binder bd(String k, boolean top) { return new Binder(top ? id(k) : loc(k), List.of(), top); }
  static final AltType PRIMI = new AltType("prim", 0, null, Rep.INT);
  static Closure cl(String upd, Expr body, String... fs) {
    List<Binder> a = new ArrayList<>(); for (String f : fs) a.add(bd(f, false));
    return new Closure(upd, "none", List.of(), a, body, List.of(), false); }
  static App app(String fun, String... args) {
    List<Arg> a = new ArrayList<>(); for (String x : args) a.add(new VarArg(loc(x)));
    return new App(id(fun), a); }
  static Bind bind(String name, Closure c) { return new Bind(bd(name, true), c); }
  static Doc doc(Bind... bs) { return new Doc("u", "M", List.of(),
    List.of(new BindGroup(false, List.of(bs))), Map.of(), Map.of(), Map.of(), new Interface("h", Map.of())); }
  static Expr caseBody(String x) { return new CaseE(app("deep", x), bd("s", false), PRIMI,
    List.of(new Alt("default", null, null, List.of(),
      new LitE(new Lit("number", "int", "0", null, null, null, null, null))))); }
  static void walk(Expr e, List<String> out) {
    if (e instanceof App a) { List<String> ks = new ArrayList<>();
      for (Arg x : a.args()) ks.add(x instanceof VarArg v ? v.id().key() : "?");
      out.add(a.fun().key() + "(" + String.join(",", ks) + ")");
    } else if (e instanceof TickE t) { out.add("tick:" + t.tick()); walk(t.body(), out);
    } else if (e instanceof CaseE c) { walk(c.scrut(), out); for (Alt t : c.alts()) walk(t.rhs(), out);
    } else if (e instanceof LetE l) { for (Bind b : l.binds())
        if (b.rhs() instanceof Closure c) walk(c.body(), out); walk(l.body(), out); } }
  static List<String> funs(Doc d, String top) { List<String> out = new ArrayList<>();
    for (Item it : d.bindings()) if (it instanceof BindGroup g) for (Bind b : g.binds())
      if (b.binder().id().key().equals(top) && b.rhs() instanceof Closure c) walk(c.body(), out);
    return out; }
  static Bind main1(Expr body, String... fs) { return bind("main", cl("reentrant", body, fs)); }
  public static void main(String[] z) {
    var fp = new ForwarderCallThroughPass(); var sp = new SmallWrapperInlinePass();
    // Regression: local terminus, tick-wrapped forwarder, thunk bypasses.
    Doc r1 = doc(bind("f", cl("reentrant", app("worker", "x"), "x")),
      bind("worker", cl("reentrant", caseBody("x"), "x")), main1(app("f", "a"), "a"));
    ck(funs(fp.apply(new OptCtx(), r1), "main").equals(List.of("worker(a)")), "reg-fwd-local-terminus");
    Doc r2 = doc(bind("f", cl("reentrant", new TickE("scc:t", app("ext", "x")), "x")), main1(app("f", "a"), "a"));
    ck(funs(fp.apply(new OptCtx(), r2), "main").equals(List.of("tick:scc:t", "ext(a)")), "reg-fwd-tick");
    Doc r3 = doc(bind("w", cl("reentrant", new App(id("ext"), List.of(new VarArg(id("gval")))))),
      bind("main", cl("reentrant", app("w"))));
    ck(funs(sp.apply(new OptCtx(), r3), "main").equals(List.of("ext(gval)")), "reg-thunk-saturated");
    Doc r4 = doc(bind("w", cl("reentrant", app("ext"))), bind("main", cl("reentrant", app("w"))));
    ck(funs(sp.apply(new OptCtx(), r4), "main").equals(List.of("ext()")), "reg-thunk-alias");
    // Positive: chain to local, tick composition, thunk chain, wrapper pin.
    Doc p1 = doc(bind("f", cl("reentrant", app("g", "x"), "x")), bind("g", cl("reentrant", app("worker", "x"), "x")),
      bind("worker", cl("reentrant", caseBody("x"), "x")), main1(app("f", "a"), "a"));
    ck(funs(fp.apply(new OptCtx(), p1), "main").equals(List.of("worker(a)")), "pos-fwd-chain-local");
    Doc p2 = doc(bind("f", cl("reentrant", new TickE("t1", app("g", "x")), "x")),
      bind("g", cl("reentrant", new TickE("t2", app("ext", "x")), "x")), main1(app("f", "a"), "a"));
    ck(funs(fp.apply(new OptCtx(), p2), "main").equals(List.of("tick:t1", "tick:t2", "ext(a)")), "pos-fwd-tick-chain");
    Doc p3 = doc(bind("w1", cl("reentrant", app("w2"))), bind("w2", cl("reentrant", app("ext"))),
      bind("main", cl("reentrant", app("w1"))));
    ck(funs(sp.apply(new OptCtx(), p3), "main").equals(List.of("ext()")), "pos-thunk-chain");
    Doc p4 = doc(bind("wrap", cl("reentrant", app("ext", "y", "x"), "x", "y")),
      bind("main", cl("reentrant", app("wrap", "a", "b"), "a", "b")));
    ck(funs(sp.apply(new OptCtx(), p4), "main").equals(List.of("ext(b,a)")), "pos-wrapper-permuted-pin");
    // Negative: mismatched/twice-bound terminus; bad thunk shapes/sites.
    Doc n1 = doc(bind("f", cl("reentrant", app("worker", "x"), "x")),
      bind("worker", cl("reentrant", caseBody("x"), "x", "y")), main1(app("f", "a"), "a"));
    ck(funs(fp.apply(new OptCtx(), n1), "main").equals(List.of("f(a)")), "neg-fwd-arity-mismatch");
    Doc n2 = doc(bind("f", cl("reentrant", app("worker", "x"), "x")),
      bind("worker", cl("reentrant", caseBody("x"), "x")), bind("worker", cl("reentrant", caseBody("x"), "x")),
      main1(app("f", "a"), "a"));
    ck(funs(fp.apply(new OptCtx(), n2), "main").equals(List.of("f(a)")), "neg-fwd-twice-bound");
    Doc n3 = doc(bind("w", cl("updatable", app("ext"))), bind("main", cl("reentrant", app("w"))));
    ck(funs(sp.apply(new OptCtx(), n3), "main").equals(List.of("w()")), "neg-thunk-updatable");
    Doc n4 = doc(bind("w", cl("reentrant", new App(id("ext"),
      List.of(new LitArg(new Lit("string", null, null, null, "qq".getBytes(), null, null, null)))))), bind("main", cl("reentrant", app("w"))));
    ck(funs(sp.apply(new OptCtx(), n4), "main").equals(List.of("w()")), "neg-thunk-string-arg");
    Doc n5 = doc(bind("w", cl("reentrant", app("ext", "x"))), bind("main", cl("reentrant", app("w"))));
    ck(funs(sp.apply(new OptCtx(), n5), "main").equals(List.of("w()")), "neg-thunk-local-arg");
    Doc n6 = doc(bind("w", cl("reentrant", app("ext"))), bind("main", cl("reentrant", app("w"), "w")));
    ck(funs(sp.apply(new OptCtx(), n6), "main").equals(List.of("w()")), "neg-thunk-shadowed");
    Doc n7 = doc(bind("w", cl("reentrant", app("ext"))), bind("main", cl("reentrant", app("w", "a"), "a")));
    ck(funs(sp.apply(new OptCtx(), n7), "main").equals(List.of("w(a)")), "neg-thunk-argful-site");
    System.out.println(bad == 0 ? "ALL OK" : bad + " FAILURES"); if (bad != 0) System.exit(1); } }
'''
def _run() -> str:
    need = [OPT / "SmallWrapperInlinePass.java", OPT / "ForwarderCallThroughPass.java"]
    classes = [COMPILER / "ghcjvm/compiler/opt/SmallWrapperInlinePass.class",
               COMPILER / "ghcjvm/compiler/opt/ForwarderCallThroughPass.class"]
    if not all(c.is_file() and c.stat().st_mtime >= s.stat().st_mtime for c, s in zip(classes, need)):
        p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
    src = ROOT / ".build" / "test-javac-cache" / "w287e08-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W287WrapFwdCheck.java"; f.write_text(JAVA, encoding="utf-8")
    cp = cached_javac([f], classpath=[COMPILER, RTS])
    p = subprocess.run([shutil.which("java") or "java", "-cp", f"{cp}:{COMPILER}:{RTS}",
                        "ghcjvm.compiler.W287WrapFwdCheck"], capture_output=True, text=True, timeout=300, cwd=str(ROOT))
    assert p.returncode == 0, p.stdout + p.stderr
    return p.stdout
class WrapperForwarderTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_regression(self) -> None:
        for leg in ("reg-fwd-local-terminus", "reg-fwd-tick", "reg-thunk-saturated", "reg-thunk-alias"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_positive(self) -> None:
        for leg in ("pos-fwd-chain-local", "pos-fwd-tick-chain", "pos-thunk-chain", "pos-wrapper-permuted-pin"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_negative_and_loc(self) -> None:
        for leg in ("neg-fwd-arity-mismatch", "neg-fwd-twice-bound", "neg-thunk-updatable",
                    "neg-thunk-string-arg", "neg-thunk-local-arg", "neg-thunk-shadowed", "neg-thunk-argful-site"):
            self.assertIn("ok " + leg, self.out, leg)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertIn("Note [Trivial thunk bypass]", (OPT / "SmallWrapperInlinePass.java").read_text())
        fwd = (OPT / "ForwarderCallThroughPass.java").read_text()
        self.assertIn("Note [Cross-binding terminus and tick-wrapped forwarder]", fwd)
        self.assertIn('"reentrant".equals(cl.update())', fwd)
if __name__ == "__main__":
    unittest.main()
