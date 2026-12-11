#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w285-s3a: scalar capture sink in JstgOpt.

Pre-fix: LambdaLiftPass vetoed any worker with free.size() > 4 (heap
captures), so a worker capturing six read-only Int#s stayed heap-captured;
ClosureEnvSlimPass never pruned dead scalar thunks in rec groups, so their
captures inflated enclosing envs. (+): 6xINT captures and 4xLIFTED+3xINT
lift register-only; dead scalar rec binds (incl. dead cycles) drop with
their captures. (-): 5xLIFTED refs, unknown reps, and >256-lane overflow
still refuse; live/non-scalar rec binds stay."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
LIFT = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/LambdaLiftPass.java"
SLIM = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/ClosureEnvSlimPass.java"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.compiler.opt;
import ghcjvm.compiler.Jstg.*; import java.util.*;
public final class W285Check {
  static int bad;
  static void ck(boolean c, String n) { if (!c) { bad++; System.out.println("FAIL " + n); } }
  static Ident loc(String n) { return new Ident(n, "binding", null, null, "v", n, null, 0); }
  static Ident top(String n) { return new Ident("M." + n, "binding", "u", "M", "v", n, null, 0); }
  static Binder bd(Ident i, Rep... r) { return new Binder(i, List.of(r), false); }
  static VarArg va(Ident i) { return new VarArg(i); }
  static LitArg lit() { return new LitArg(new Lit("number", "Int#", "1", null, null, null, null, null)); }
  static Doc doc(Bind b) { return new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(b))), Map.of(), Map.of(), Map.of(), null); }
  static Closure cl(Doc d, int i) { return (Closure) ((BindGroup) d.bindings().get(i)).binds().get(0).rhs(); }
  static List<Binder> caps(String p, int n, Rep r) { List<Binder> l = new ArrayList<>(); for (int i = 0; i < n; i++) l.add(bd(loc(p + i), r)); return l; }
  static Doc liftDoc(List<Binder> caps, int wargs) {
    Ident w = loc("w"); List<Binder> wa = new ArrayList<>();
    for (int i = 0; i < wargs; i++) wa.add(bd(loc("a" + i), Rep.INT));
    List<Ident> free = new ArrayList<>(); List<Arg> use = new ArrayList<>();
    for (Binder c : caps) { free.add(c.id()); use.add(va(c.id())); }
    use.add(va(wa.get(0).id()));
    var worker = new Closure("reentrant", "", free, wa,
      new OpE(new Op("primop", "+#", null, null, null, null, null), use, List.of(Rep.INT), null), List.of(), false);
    List<Binder> oa = new ArrayList<>(caps); oa.add(bd(loc("n"), Rep.INT));
    List<Arg> ea = new ArrayList<>(); for (int i = 0; i < wargs; i++) ea.add(lit());
    var outer = new Closure("reentrant", "", List.of(), oa,
      new LetE(false, true, List.of(new Bind(bd(w, Rep.LIFTED), worker)), new App(w, ea)), List.of(), false);
    return doc(new Bind(bd(top("main"), Rep.LIFTED), outer)); }
  static Doc slimDoc(boolean rec, boolean useX, boolean cycle) {
    Ident a = loc("a"), x = loc("x"), y = loc("y"), z = loc("z"), con = loc("C");
    Bind xb = new Bind(bd(x, Rep.INT), new ConRhs("", con, cycle ? List.<Arg>of(va(z)) : List.of(va(a), va(x)), List.of()));
    Bind zb = new Bind(bd(z, Rep.INT), new ConRhs("", con, List.of(va(x)), List.of()));
    Bind yb = new Bind(bd(y, Rep.LIFTED), new ConRhs("", con, List.of(va(y)), List.of()));
    Expr body = useX ? new ConE(con, List.of(va(x)), null) : new ConE(con, List.of(lit()), null);
    List<Bind> binds = cycle ? List.of(xb, zb, yb) : List.of(xb, yb);
    var outer = new Closure("reentrant", "", List.of(a), List.of(), new LetE(false, rec, binds, body), List.of(), false);
    return doc(new Bind(bd(top("main"), Rep.LIFTED), outer)); }
  static List<Bind> letBinds(Doc d) { return cl(d, 0).body() instanceof LetE l ? l.binds() : List.of(); }
  static boolean freeHas(Doc d, String k) { return cl(d, 0).free().stream().anyMatch(f -> f.key().equals(k)); }
  public static void main(String[] q) {
    ck(LambdaLiftPass.isScalarReps(List.of(Rep.INT)) && !LambdaLiftPass.isScalarReps(List.of(Rep.LIFTED))
      && !LambdaLiftPass.isScalarReps(List.of(Rep.VOID)) && !LambdaLiftPass.isScalarReps(List.of(Rep.ADDR))
      && !LambdaLiftPass.isScalarReps(List.of(Rep.INT, Rep.INT)) && !LambdaLiftPass.isScalarReps(null), "scalarReps");
    OptCtx ctx = new OptCtx();
    Doc o6 = new LambdaLiftPass().apply(ctx, liftDoc(caps("c", 6, Rep.INT), 1));
    ck(o6.bindings().size() == 2, "lift-6scalar-floated");
    if (o6.bindings().size() == 2) {
      Closure f = cl(o6, 0);
      ck(f.free().isEmpty() && f.args().size() == 7
        && f.args().stream().allMatch(b -> List.of(Rep.INT).equals(b.reps())), "lift-7int-register-only");
      ck(cl(o6, 1).body() instanceof App ap && ap.args().size() == 7, "entry-7args"); }
    List<Binder> mixed = new ArrayList<>(caps("r", 4, Rep.LIFTED)); mixed.addAll(caps("s", 3, Rep.INT));
    ck(new LambdaLiftPass().apply(ctx, liftDoc(mixed, 1)).bindings().size() == 2, "lift-mixed-4ref3scalar");
    ck(new LambdaLiftPass().apply(ctx, liftDoc(caps("r", 5, Rep.LIFTED), 1)).bindings().size() == 1, "neg-5ref-veto");
    List<Binder> unk = new ArrayList<>(); for (int i = 0; i < 5; i++) unk.add(new Binder(loc("u" + i), null, false));
    ck(new LambdaLiftPass().apply(ctx, liftDoc(unk, 1)).bindings().size() == 1, "neg-unknown-reps-veto");
    ck(new LambdaLiftPass().apply(ctx, liftDoc(caps("c", 6, Rep.INT), 251)).bindings().size() == 1, "neg-lane-overflow");
    var slim = new ClosureEnvSlimPass();
    Doc s1 = slim.apply(ctx, slimDoc(true, false, false));
    ck(letBinds(s1).size() == 1 && letBinds(s1).get(0).binder().id().key().equals("y"), "rec-dead-scalar-dropped");
    ck(!freeHas(s1, "a"), "rec-capture-sunk");
    Doc s2 = slim.apply(ctx, slimDoc(true, true, false));
    ck(letBinds(s2).size() == 2 && freeHas(s2, "a"), "neg-live-scalar-kept");
    Doc s3 = slim.apply(ctx, slimDoc(true, false, true));
    ck(letBinds(s3).size() == 1 && !freeHas(s3, "a"), "rec-dead-cycle-dropped");
    Doc s4 = slim.apply(ctx, slimDoc(false, false, false));
    ck(letBinds(s4).isEmpty() && !freeHas(s4, "a"), "nonrec-dead-still-dropped");
    System.out.println(bad == 0 ? "ALL OK" : bad + " FAILURES"); if (bad != 0) System.exit(1); } }
"""
def _ensure() -> None:
    for src in (LIFT, SLIM):
        cls = COMP / "ghcjvm/compiler/opt" / src.name.replace(".java", ".class")
        if not cls.is_file() or cls.stat().st_mtime < src.stat().st_mtime:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True,
                               text=True, timeout=900, env={**os.environ, "CABAL_JOBS": "2"})
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
            break
class W285Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure(); cls.tmp = tempfile.TemporaryDirectory(prefix="w285-s3a-"); cls.addClassCleanup(cls.tmp.cleanup)
        c = Path(cls.tmp.name) / "W285Check.java"; c.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([c], classpath=[COMP, RTS])
    def test_regression_shape(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 145)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertIn("isScalarReps", LIFT.read_text()); self.assertIn("Scalar sink in rec groups", SLIM.read_text())
    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{COMP}{os.pathsep}{RTS}",
                            "ghcjvm.compiler.opt.W285Check"], capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr); self.assertIn("ALL OK", p.stdout)
if __name__ == "__main__":
    unittest.main()
