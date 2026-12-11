#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w283-s3b: trivial-forwarder inline + saturated PAP bypass.

ForwarderCallThroughPass now refuses non-reentrant/dead-end trivial wrappers
and resolves no chain longer than MAX_CHAIN_HOPS (memoised hop counts keep the
verdict order-independent). SaturatedTailCallPass bounds resolveOne recursion
both by visiting-set depth (stack safety) and composed hop counts, and bounds-
checks pattern indices before substitution; saturated sites only are retargeted
directly to the terminus, bypassing the wrapper entry/PAP allocation.
(+): identity forwarder, 3-hop chain, reordered saturated worker, composed chain.
(-): updatable/dead-end forwarder, arity-mismatched links, under-saturated sites.
Regression: 40-hop forwarder chain and 2000-deep saturated chain kept calls
(pre-fix: forwarder collapsed any updatable/dead-end/long chain; saturated
recursion was unbounded)."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
FWD = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/ForwarderCallThroughPass.java"
SAT = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/SaturatedTailCallPass.java"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
JAVA_C = r"""package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*; import ghcjvm.compiler.opt.*; import java.util.*;
public final class W283FwdCheck {
  static int bad;
  static void ck(boolean c, String n) { System.out.println((c ? "ok " : "FAIL ") + n); if (!c) bad++; }
  static Ident id(String k) { return new Ident(k, "binding", "u", "M", "v", k, null, -1); }
  static Ident loc(String k) { return new Ident(k, "binding", null, null, "v", k, null, 1); }
  static Binder bd(String k, boolean top) { return new Binder(top ? id(k) : loc(k), List.of(), top); }
  static Closure cl(String upd, boolean dead, Expr body, String... fs) {
    List<Binder> a = new ArrayList<>(); for (String f : fs) a.add(bd(f, false));
    return new Closure(upd, "none", List.of(), a, body, List.of(), dead); }
  static App app(String fun, String... args) {
    List<Arg> a = new ArrayList<>(); for (String x : args) a.add(new VarArg(loc(x)));
    return new App(id(fun), a); }
  static Bind bind(String name, Closure c) { return new Bind(bd(name, true), c); }
  static Doc doc(Bind... bs) { return new Doc("u", "M", List.of(),
    List.of(new BindGroup(false, List.of(bs))), Map.of(), Map.of(), Map.of(),
    new Interface("h", Map.of())); }
  static void walk(Expr e, List<String> out) {
    if (e instanceof App a) { List<String> ks = new ArrayList<>();
      for (Arg x : a.args()) ks.add(x instanceof VarArg v ? v.id().key() : "?");
      out.add(a.fun().key() + "(" + String.join(",", ks) + ")");
    } else if (e instanceof CaseE c) { walk(c.scrut(), out); for (Alt t : c.alts()) walk(t.rhs(), out);
    } else if (e instanceof LetE l) { for (Bind b : l.binds())
        if (b.rhs() instanceof Closure c) walk(c.body(), out); walk(l.body(), out);
    } else if (e instanceof TickE t) { walk(t.body(), out); } }
  static List<String> funs(Doc d, String top) { List<String> out = new ArrayList<>();
    for (Item it : d.bindings()) if (it instanceof BindGroup g) for (Bind b : g.binds())
      if (b.binder().id().key().equals(top) && b.rhs() instanceof Closure c) walk(c.body(), out);
    return out; }
  static Bind fwdBind(String name, String target, String upd, boolean dead, String... fs) {
    return bind(name, cl(upd, dead, app(target, fs), fs)); }
  static Doc fwdDoc(String upd, boolean dead) {
    return doc(fwdBind("f", "ext", upd, dead, "x"), bind("main", cl("reentrant", false, app("f", "a"), "a"))); }
  static Doc fwdChain(int n) { List<Bind> bs = new ArrayList<>();
    for (int i = 0; i < n; i++) bs.add(fwdBind("f" + i, i + 1 < n ? "f" + (i + 1) : "ext", "reentrant", false, "x"));
    bs.add(bind("main", cl("reentrant", false, app("f0", "a"), "a"))); return doc(bs.toArray(Bind[]::new)); }
  static Doc satChain(int n) { List<Bind> bs = new ArrayList<>();
    for (int i = 0; i < n; i++) bs.add(bind("w" + i, cl("reentrant", false,
        app(i + 1 < n ? "w" + (i + 1) : "ext", "x"), "x")));
    bs.add(bind("main", cl("reentrant", false, app("w0", "a"), "a"))); return doc(bs.toArray(Bind[]::new)); }
  public static void main(String[] z) {
    var fp = new ForwarderCallThroughPass(); var sp = new SaturatedTailCallPass();
    ck(funs(fp.apply(new OptCtx(), fwdDoc("reentrant", false)), "main").equals(List.of("ext(a)")), "fwd-pos-single");
    ck(funs(fp.apply(new OptCtx(), fwdChain(3)), "main").equals(List.of("ext(a)")), "fwd-pos-chain3");
    ck(funs(fp.apply(new OptCtx(), fwdDoc("updatable", false)), "main").equals(List.of("f(a)")), "fwd-reg-updatable-kept");
    ck(funs(fp.apply(new OptCtx(), fwdDoc("reentrant", true)), "main").equals(List.of("f(a)")), "fwd-reg-deadend-kept");
    ck(funs(fp.apply(new OptCtx(), fwdChain(40)), "main").equals(List.of("f0(a)")), "fwd-reg-longchain-kept");
    Doc arity = doc(fwdBind("f", "g", "reentrant", false, "x", "y"), fwdBind("g", "ext", "reentrant", false, "x"),
        bind("main", cl("reentrant", false, app("f", "a", "b"), "a", "b")));
    ck(funs(fp.apply(new OptCtx(), arity), "main").equals(List.of("f(a,b)")), "fwd-neg-arity-link-kept");
    Doc under = doc(fwdBind("f", "ext", "reentrant", false, "x", "y"),
        bind("main", cl("reentrant", false, app("f", "a"), "a")));
    ck(funs(fp.apply(new OptCtx(), under), "main").equals(List.of("f(a)")), "fwd-neg-undersat-kept");
    Doc reord = doc(bind("w", cl("reentrant", false, app("ext", "y", "x"), "x", "y")),
        bind("main", cl("reentrant", false, app("w", "a", "b"), "a", "b")));
    ck(funs(sp.apply(new OptCtx(), reord), "main").equals(List.of("ext(b,a)")), "sat-pos-reordered");
    Doc comp = doc(bind("w", cl("reentrant", false, app("u", "x"), "x")),
        bind("u", cl("reentrant", false, app("ext", "p", "p"), "p")),
        bind("main", cl("reentrant", false, app("w", "a"), "a")));
    ck(funs(sp.apply(new OptCtx(), comp), "main").equals(List.of("ext(a,a)")), "sat-pos-composed-chain");
    Doc mis = doc(bind("w", cl("reentrant", false, app("u", "x"), "x", "y")),
        bind("u", cl("reentrant", false, app("ext", "p", "q"), "p", "q")),
        bind("main", cl("reentrant", false, app("w", "a", "b"), "a", "b")));
    ck(funs(sp.apply(new OptCtx(), mis), "main").equals(List.of("w(a,b)")), "sat-neg-arity-mismatch-kept");
    Doc sunder = doc(bind("w", cl("reentrant", false, app("ext", "x", "y"), "x", "y")),
        bind("main", cl("reentrant", false, app("w", "a"), "a")));
    ck(funs(sp.apply(new OptCtx(), sunder), "main").equals(List.of("w(a)")), "sat-neg-undersat-kept");
    ck(funs(sp.apply(new OptCtx(), satChain(2000)), "main").equals(List.of("w0(a)")), "sat-reg-deepchain-kept-nocrash");
    System.out.println(bad == 0 ? "ALL OK" : bad + " FAILURES"); if (bad != 0) System.exit(1); } }
"""
def _ensure() -> None:
    for cls, src in ((COMP / "ghcjvm/compiler/opt/ForwarderCallThroughPass.class", FWD),
                     (COMP / "ghcjvm/compiler/opt/SaturatedTailCallPass.class", SAT)):
        if not cls.is_file() or cls.stat().st_mtime < src.stat().st_mtime:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT),
                               capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
            return
class W283Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure()
        cls.tmp = tempfile.TemporaryDirectory(prefix="w283-s3b-"); cls.addClassCleanup(cls.tmp.cleanup)
        c = Path(cls.tmp.name) / "W283FwdCheck.java"; c.write_text(JAVA_C, encoding="utf-8")
        cls.cp = cached_javac([c], classpath=[COMP, RTS])
    def test_regression_shape(self) -> None:
        fwd, sat = FWD.read_text(), SAT.read_text()
        self.assertIn("MAX_CHAIN_HOPS", fwd); self.assertIn("MAX_CHAIN_HOPS", sat)
        self.assertIn('"reentrant".equals(cl.update())', fwd)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{COMP}{os.pathsep}{RTS}",
                            "ghcjvm.compiler.W283FwdCheck"], capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr); self.assertIn("ALL OK", p.stdout)
        for leg in ("ok fwd-pos-single", "ok fwd-pos-chain3", "ok sat-pos-reordered",
                    "ok sat-pos-composed-chain", "ok fwd-reg-updatable-kept",
                    "ok sat-reg-deepchain-kept-nocrash"):
            self.assertIn(leg, p.stdout)
if __name__ == "__main__":
    unittest.main()
