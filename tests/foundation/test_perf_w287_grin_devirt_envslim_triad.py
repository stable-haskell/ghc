#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w287-e09): let-wrapped known-evaluated devirt + dead-capture sink.

Regression: points-to resolution stopped at TickE wrappers, so a 0-arg thunk or
saturated callee whose body was {@code let y = ... in C a} never devirtualized a
case scrutinee, and ClosureEnvSlimPass kept dead Closure binds in non-rec lets,
pinning their captures in every enclosing environment. (+): let-wrapped nullary
and saturated callees materialize the direct ConE; dead closure binds drop with
their captures sunk. (-): cyclic thunks, let-local constructor args unbound at
the use site, live closure binds, and rec-group closure binds all stay put."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
GRIN = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/GrinPointsToEvalDevirtPass.java"
SLIM = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/ClosureEnvSlimPass.java"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.compiler.opt;
import ghcjvm.compiler.Jstg.*; import java.util.*;
public final class W287Check {
  static int bad;
  static void ck(boolean c, String n) { if (!c) { bad++; System.out.println("FAIL " + n); } }
  static Ident loc(String n) { return new Ident(n, "binding", null, null, "v", n, null, 0); }
  static Ident top(String n) { return new Ident("M." + n, "binding", "u", "M", "v", n, null, 0); }
  static Binder bd(Ident i, Rep... r) { return new Binder(i, List.of(r), false); }
  static VarArg va(Ident i) { return new VarArg(i); }
  static LitArg lit() { return new LitArg(new Lit("number", "Int#", "1", null, null, null, null, null)); }
  static final Ident C = loc("C"), AV = top("av"), T = loc("T");
  static Map<String, Constructor> ctors() {
    return Map.of(C.key(), new Constructor(C, T, 1, 1, List.of(Rep.LIFTED), null)); }
  static Doc doc(Bind main, Bind... extra) {
    List<Bind> all = new ArrayList<>(List.of(main)); all.addAll(List.of(extra));
    return new Doc("u", "M", List.of(), List.of(new BindGroup(false, all)), ctors(), Map.of(), Map.of(), null); }
  static Closure cl(Doc d, int i) { return (Closure) ((BindGroup) d.bindings().get(i)).binds().get(i == 0 ? 0 : i).rhs(); }
  static Closure mainCl(Doc d) { return cl(d, 0); }
  static Expr scrut(Doc d) { return ((CaseE) mainCl(d).body()).scrut(); }
  static Expr caseOf(Expr s) { return new CaseE(s, bd(loc("s"), Rep.LIFTED),
      new AltType("alg", 1, T, Rep.LIFTED),
      List.of(new Alt("data", C, null, List.of(bd(loc("x"), Rep.LIFTED)), new App(loc("x"), List.of())))); }
  static Bind thunkBind(String n, Expr body) {
    return new Bind(bd(top(n), Rep.LIFTED), new Closure("reentrant", "", List.of(), List.of(), body, List.of(), false)); }
  static Bind avBind() { return new Bind(bd(AV, Rep.LIFTED), new ConRhs("", C, List.of(), List.of())); }
  static LetE letWrap(Expr body) { return new LetE(false, false,
      List.of(new Bind(bd(loc("y"), Rep.LIFTED), new ConRhs("", C, List.of(va(AV)), List.of()))), body); }
  static Doc grinDoc(Expr body, Bind... extra) {
    var main = new Bind(bd(top("main"), Rep.LIFTED),
        new Closure("reentrant", "", List.of(), List.of(), body, List.of(), false));
    return doc(main, extra); }
  static boolean freeHas(Doc d, String k) { return mainCl(d).free().stream().anyMatch(f -> f.key().equals(k)); }
  static Closure vCl(Doc d) {
    return (Closure) ((LetE) mainCl(d).body()).binds().get(0).rhs(); }
  static List<Bind> letBinds(Doc d) { return vCl(d).body() instanceof LetE l ? l.binds() : List.of(); }
  static boolean vFreeHas(Doc d, String k) { return vCl(d).free().stream().anyMatch(f -> f.key().equals(k)); }
  static void verifyOk(Doc d, String n) { try { JstgVerify.verify(d); } catch (RuntimeException e) { ck(false, n + ":" + e.getMessage()); } }
  static Doc slimDoc(boolean rec, boolean useW) {
    Ident w = loc("w"), a = loc("a"), v = loc("v");
    var wc = new Closure("reentrant", "", List.of(a), List.of(), new App(a, List.of()), List.of(), false);
    Expr body = useW ? new App(w, List.of()) : new ConE(C, List.of(lit()), List.of());
    var vc = new Closure("reentrant", "", List.of(a), List.of(),
        new LetE(false, rec, List.of(new Bind(bd(w, Rep.LIFTED), wc)), body), List.of(), false);
    var outer = new Closure("reentrant", "", List.of(), List.of(bd(a, Rep.LIFTED)),
        new LetE(false, false, List.of(new Bind(bd(v, Rep.LIFTED), vc)), new App(v, List.of())),
        List.of(), false);
    return doc(new Bind(bd(top("main"), Rep.LIFTED), outer)); }
  public static void main(String[] q) {
    var grin = new GrinPointsToEvalDevirtPass(); OptCtx ctx = new OptCtx();
    // Regression (+): let-wrapped 0-arg thunk body devirtualizes the case.
    Doc g1 = grin.apply(ctx, grinDoc(caseOf(new App(top("t"), List.of())),
        avBind(), thunkBind("t", letWrap(new ConE(C, List.of(va(AV)), List.of())))));
    ck(scrut(g1) instanceof ConE, "letwrap-nullary-devirt");
    // Regression (+): let-wrapped saturated callee body devirtualizes.
    var mk = new Bind(bd(top("mk"), Rep.LIFTED), new Closure("reentrant", "", List.of(),
        List.of(bd(loc("p"), Rep.LIFTED)), letWrap(new ConE(C, List.of(va(loc("p"))), List.of())), List.of(), false));
    Doc g2 = grin.apply(ctx, grinDoc(caseOf(new App(top("mk"), List.of(va(AV)))), avBind(), mk));
    ck(scrut(g2) instanceof ConE ce && ce.con().key().equals(C.key())
        && ce.args().size() == 1 && ce.args().get(0) instanceof VarArg v && v.id().key().equals(AV.key()),
        "letwrap-saturated-devirt");
    // Negative: cyclic thunk stays a call (terminates, no devirt).
    Doc g3 = grin.apply(ctx, grinDoc(caseOf(new App(top("cyc"), List.of())), avBind(),
        thunkBind("cyc", new App(top("cyc"), List.of()))));
    ck(scrut(g3) instanceof App, "neg-cyclic-thunk-kept");
    // Negative: let-local constructor arg unbound at use site stays a call.
    var badBind = thunkBind("bad", new LetE(false, false,
        List.of(new Bind(bd(loc("z"), Rep.LIFTED), new ConRhs("", C, List.of(), List.of()))),
        new ConE(C, List.of(va(loc("z"))), List.of())));
    Doc g4 = grin.apply(ctx, grinDoc(caseOf(new App(top("bad"), List.of())), avBind(), badBind));
    ck(scrut(g4) instanceof App, "neg-letlocal-arg-kept");
    verifyOk(g1, "verify-g1"); verifyOk(g2, "verify-g2");
    // Regression (+): dead Closure bind in non-rec let drops, captures sink.
    var slim = new ClosureEnvSlimPass();
    Doc s1 = slim.apply(ctx, slimDoc(false, false));
    ck(letBinds(s1).isEmpty() && !vFreeHas(s1, "a"), "dead-closure-bind-dropped");
    verifyOk(s1, "verify-s1");
    // Negative: live closure bind (and its capture) stays.
    Doc s2 = slim.apply(ctx, slimDoc(false, true));
    ck(letBinds(s2).size() == 1 && vFreeHas(s2, "a"), "neg-live-closure-kept");
    // Negative: dead closure bind in a rec group stays (conservative).
    Doc s3 = slim.apply(ctx, slimDoc(true, false));
    ck(letBinds(s3).size() == 1 && vFreeHas(s3, "a"), "neg-rec-closure-kept");
    verifyOk(s2, "verify-s2"); verifyOk(s3, "verify-s3");
    System.out.println(bad == 0 ? "ALL OK" : bad + " FAILURES"); if (bad != 0) System.exit(1); } }
"""
def _ensure() -> None:
    for src in (GRIN, SLIM):
        cls = COMP / "ghcjvm/compiler/opt" / src.name.replace(".java", ".class")
        if not cls.is_file() or cls.stat().st_mtime < src.stat().st_mtime:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True,
                               text=True, timeout=900, env={**os.environ, "CABAL_JOBS": "2"})
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
            break
class W287Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure(); cls.tmp = tempfile.TemporaryDirectory(prefix="w287-e09-"); cls.addClassCleanup(cls.tmp.cleanup)
        c = Path(cls.tmp.name) / "W287Check.java"; c.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([c], classpath=[COMP, RTS])
    def test_regression_shape(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertIn("peelKnownBody", GRIN.read_text()); self.assertIn("Dead-closure elimination", SLIM.read_text())
    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{COMP}{os.pathsep}{RTS}",
                            "ghcjvm.compiler.opt.W287Check"], capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr); self.assertIn("ALL OK", p.stdout)
if __name__ == "__main__":
    unittest.main()
