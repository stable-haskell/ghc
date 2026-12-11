#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w292-e08: GrinPointsToEvalDevirtPass saturated-chain
bound + ForwarderCallThroughPass let/tick-peel and unused-free registration
for hot recursive workers.

Regression: nullary ConRhs devirt and plain forwarder call-through (pass
before and after). Positive (+): 6-hop saturated wrapper chain devirts to
the terminal ConE by substitution; let-wrapped, tick+let-wrapped, and
unused-capture forwarders collapse saturated call sites to the direct
call (ticks re-wrapped). Negative (-): 20-hop chain (bound), cyclic
saturated chain, updatable forwarder, let-bound callee, let-shadowing a
formal, and a forwarder whose target is captured free all stay untouched.
"""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / ".build" / "jvm"
OPT = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt"
PROBE = r'''
import ghcjvm.compiler.Jstg.*; import ghcjvm.compiler.opt.*; import java.util.*;
public class Probe {
  static int fails;
  static void ck(boolean c, String n) { System.out.println((c ? "ok " : "FAIL ") + n); if (!c) fails++; }
  static Ident top(String n) { return new Ident("k:" + n, "binding", "u", "T", "v", n, null, 1); }
  static Ident loc(String n) { return new Ident("k:" + n, "binding", null, null, "v", n, null, 7); }
  static Binder bd(Ident i) { return new Binder(i, List.of(Rep.LIFTED), false); }
  static VarArg va(Ident i) { return new VarArg(i); }
  static Closure cl(String up, List<Ident> fr, List<Binder> as, Expr b) { return new Closure(up, "none", fr, as, b, List.of(), false); }
  static Bind fn(String n, List<Binder> as, Expr b) { return new Bind(bd(top(n)), cl("reentrant", List.of(), as, b)); }
  static Doc doc(List<Bind> bs, Ident con) {
    var ctor = new Constructor(con, top("Ty"), 0, 2, List.of(Rep.LIFTED, Rep.LIFTED), "boxed");
    return new Doc("u", "T", List.of(), List.of(new BindGroup(false, bs)),
        Map.of(con.key(), ctor), Map.of(), Map.of(), new Interface("h", Map.of())); }
  static Expr bodyOf(Doc d, String n) {
    for (var it : d.bindings()) for (var b : ((BindGroup) it).binds())
      if (b.binder().id().name().equals(n)) return ((Closure) b.rhs()).body();
    throw new IllegalStateException(n); }
  static boolean appTo(Expr e, String key) { return e instanceof App a && a.fun().key().equals(key); }
  public static void main(String[] a) {
    Ident C = top("C"), x = loc("x"), y = loc("y"), p = loc("p"), q = loc("q");
    Ident s = loc("s"), fx = loc("fx"), fy = loc("fy"), z = loc("z"), h = loc("h");
    var alts = List.of(new Alt("data", C, null, List.of(bd(fx), bd(fy)), new ConE(C, List.of(va(fx), va(fy)), List.of())));
    var at = new AltType("data", 2, top("Ty"), Rep.LIFTED);
    var gp = new GrinPointsToEvalDevirtPass(); var fp = new ForwarderCallThroughPass();
    // regression: nullary ConRhs thunk devirt (pre-existing shape)
    var t = new Bind(bd(top("t")), new ConRhs("none", C, List.of(va(p), va(q)), List.of()));
    var gm = fn("gm", List.of(bd(p), bd(q)), new CaseE(new App(top("t"), List.of()), bd(s), at, alts));
    var dg = gp.apply(new OptCtx(), doc(List.of(t, gm), C));
    ck(((CaseE) bodyOf(dg, "gm")).scrut() instanceof ConE, "grin-regression-nullary");
    // positive: 6-hop saturated chain w0->...->w5->Con devirts (bound was 4)
    var chain = new ArrayList<Bind>();
    chain.add(fn("w5", List.of(bd(x)), new ConE(C, List.of(va(x), va(x)), List.of())));
    for (int i = 4; i >= 0; i--) chain.add(fn("w" + i, List.of(bd(x)), new App(top("w" + (i + 1)), List.of(va(x)))));
    chain.add(fn("gmain", List.of(bd(p)), new CaseE(new App(top("w0"), List.of(va(p))), bd(s), at, alts)));
    var dc = gp.apply(new OptCtx(), doc(chain, C));
    Expr scr = ((CaseE) bodyOf(dc, "gmain")).scrut();
    ck(scr instanceof ConE ce && ce.args().size() == 2
        && ce.args().get(0) instanceof VarArg v0 && v0.id().key().equals("k:p")
        && ce.args().get(1) instanceof VarArg v1 && v1.id().key().equals("k:p"), "grin-pos-chain6");
    // negative: 20-hop chain exceeds bound; cyclic wa<->wb fails closed, no hang
    var big = new ArrayList<Bind>();
    big.add(fn("w19", List.of(bd(x)), new ConE(C, List.of(va(x), va(x)), List.of())));
    for (int i = 18; i >= 0; i--) big.add(fn("w" + i, List.of(bd(x)), new App(top("w" + (i + 1)), List.of(va(x)))));
    big.add(fn("bmain", List.of(bd(p)), new CaseE(new App(top("w0"), List.of(va(p))), bd(s), at, alts)));
    big.add(fn("wa", List.of(bd(x)), new App(top("wb"), List.of(va(x)))));
    big.add(fn("wb", List.of(bd(x)), new App(top("wa"), List.of(va(x)))));
    big.add(fn("cmain", List.of(bd(p)), new CaseE(new App(top("wa"), List.of(va(p))), bd(s), at, alts)));
    var dn = gp.apply(new OptCtx(), doc(big, C));
    ck(((CaseE) bodyOf(dn, "bmain")).scrut() instanceof App, "grin-neg-chain20-kept");
    ck(((CaseE) bodyOf(dn, "cmain")).scrut() instanceof App, "grin-neg-cycle-kept");
    // regression: plain forwarder f x = ext x collapses saturated site
    var f0 = fn("f", List.of(bd(x)), new App(top("ext"), List.of(va(x))));
    var m0 = fn("main", List.of(bd(p)), new App(top("f"), List.of(va(p))));
    ck(appTo(bodyOf(fp.apply(new OptCtx(), doc(List.of(f0, m0), C)), "main"), "k:ext"), "fwd-regression-plain");
    // positive: let-wrapped forwarder (unused lazy let bind) peels and collapses
    var letY = new LetE(false, false, List.of(new Bind(bd(y), new ConRhs("none", C, List.of(), List.of()))),
        new App(top("ext"), List.of(va(x))));
    var f1 = fn("f", List.of(bd(x)), letY);
    ck(appTo(bodyOf(fp.apply(new OptCtx(), doc(List.of(f1, m0), C)), "main"), "k:ext"), "fwd-pos-letwrap");
    // positive: tick+let-wrapped forwarder collapses, tick re-wrapped on direct call
    var f2 = fn("f", List.of(bd(x)), new TickE("t1", letY));
    Expr b2 = bodyOf(fp.apply(new OptCtx(), doc(List.of(f2, m0), C)), "main");
    ck(b2 instanceof TickE tk && appTo(tk.body(), "k:ext"), "fwd-pos-ticklet");
    // positive: unused-capture forwarder (free z never referenced by body) collapses
    var f3 = new Bind(bd(top("f")), cl("reentrant", List.of(z), List.of(bd(x)), new App(top("ext"), List.of(va(x)))));
    ck(appTo(bodyOf(fp.apply(new OptCtx(), doc(List.of(f3, m0), C)), "main"), "k:ext"), "fwd-pos-unusedfree");
    // negatives: let-bound callee, let binder shadowing formal key, captured target, updatable
    var f4 = fn("f", List.of(bd(x)), new LetE(false, false,
        List.of(new Bind(bd(h), new ConRhs("none", C, List.of(), List.of()))), new App(h, List.of(va(x)))));
    var f5 = fn("f", List.of(bd(x)), new LetE(false, false,
        List.of(new Bind(bd(x), new ConRhs("none", C, List.of(), List.of()))), new App(top("ext"), List.of(va(x)))));
    var f6 = new Bind(bd(top("f")), cl("reentrant", List.of(top("ext")), List.of(bd(x)), new App(top("ext"), List.of(va(x)))));
    var f7 = new Bind(bd(top("f")), cl("updatable", List.of(), List.of(bd(x)), new App(top("ext"), List.of(va(x)))));
    ck(appTo(bodyOf(fp.apply(new OptCtx(), doc(List.of(f4, m0), C)), "main"), "k:f"), "fwd-neg-letcallee-kept");
    ck(appTo(bodyOf(fp.apply(new OptCtx(), doc(List.of(f5, m0), C)), "main"), "k:f"), "fwd-neg-letshadow-kept");
    ck(appTo(bodyOf(fp.apply(new OptCtx(), doc(List.of(f6, m0), C)), "main"), "k:f"), "fwd-neg-freetarget-kept");
    ck(appTo(bodyOf(fp.apply(new OptCtx(), doc(List.of(f7, m0), C)), "main"), "k:f"), "fwd-neg-updatable-kept");
    if (fails > 0) System.exit(1);
  }
}
'''
def _ensure() -> None:
    for cls, src in ((BUILD / "compiler/ghcjvm/compiler/opt/GrinPointsToEvalDevirtPass.class", OPT / "GrinPointsToEvalDevirtPass.java"),
                     (BUILD / "compiler/ghcjvm/compiler/opt/ForwarderCallThroughPass.class", OPT / "ForwarderCallThroughPass.java")):
        if not cls.is_file() or cls.stat().st_mtime < src.stat().st_mtime:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]; return
class Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        _ensure(); d = ROOT / ".build" / "w292e08"; d.mkdir(parents=True, exist_ok=True)
        src = d / "Probe.java"; src.write_text(PROBE, encoding="utf-8")
        cls.out = cached_javac([src], classpath=[BUILD / "compiler", BUILD / "rts"])
        cp = ":".join([str(cls.out), str(BUILD / "compiler"), str(BUILD / "rts")])
        java = shutil.which("java") or str(Path(shutil.which("javac")).parent / "java")
        cls.proc = subprocess.run([java, "-cp", cp, "Probe"], cwd=str(ROOT), capture_output=True, text=True, timeout=180)
    def test_regression_and_positive(self):
        self.assertEqual(self.proc.returncode, 0, self.proc.stdout[-2000:] + self.proc.stderr[-1000:])
        for n in ("ok grin-regression-nullary", "ok grin-pos-chain6", "ok fwd-regression-plain",
                  "ok fwd-pos-letwrap", "ok fwd-pos-ticklet", "ok fwd-pos-unusedfree"): self.assertIn(n, self.proc.stdout)
    def test_negative_fail_closed(self):
        for n in ("ok grin-neg-chain20-kept", "ok grin-neg-cycle-kept", "ok fwd-neg-letcallee-kept",
                  "ok fwd-neg-letshadow-kept", "ok fwd-neg-freetarget-kept", "ok fwd-neg-updatable-kept"):
            self.assertIn(n, self.proc.stdout)
        self.assertNotIn("FAIL ", self.proc.stdout)
    def test_static_pins(self):
        g = (OPT / "GrinPointsToEvalDevirtPass.java").read_text(encoding="utf-8")
        f = (OPT / "ForwarderCallThroughPass.java").read_text(encoding="utf-8")
        for n in ("MAX_APP_CHAIN = 16", "Note [Bounded saturated-app chain for hot workers]"): self.assertIn(n, g)
        for n in ("Note [Let-wrapped forwarder body]", "letKeys"): self.assertIn(n, f)
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
if __name__ == "__main__":
    unittest.main()
