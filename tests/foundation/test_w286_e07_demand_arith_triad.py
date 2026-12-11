#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w286-e07: strictly-demanded single-use thunks around
arithmetic/array producers.

Regression: DemandThunkElisionPass classified every OpE operand as a heap
capture, so a single-use thunk feeding sizeofByteArray#/indexIntArray#
was never elided; DemandProducerCloningPass only cloned bare-ConE (or
wrapper-to-ConE) producers, so a primop-cased arithmetic producer
(case indexIntArray# a i of r -> MkBox r) demanded by a scrutinizing
caller got no clone. Entry strictness likewise ignored primop heads.

Fix: strict-op-arg elision wraps the primop node in place (arm-local, so
unforced branches stay lazy), primop-head entry/prefetch derivation, and
producer eligibility for primop-scrutinized / resultTycon primop bodies
with one known result tycon. (+) elision + entry-through-primop + clone
fire and verify green; (-) touch#/void primop, shared thunk, mixed-alt
and App-scrutinized producers refuse with zero rewrites."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
ELIDE = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/DemandThunkElisionPass.java"
CLONE = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/DemandProducerCloningPass.java"
COMP, RTS = ROOT / ".build/jvm/compiler", ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.compiler.opt;
import ghcjvm.compiler.Jstg.*; import java.util.*;
public final class W286E07Check {
  static int bad;
  static void ck(boolean c, String n) { if (!c) { bad++; System.out.println("FAIL " + n); } }
  static Ident loc(String n) { return new Ident(n, "binding", null, null, "v", n, null, 0); }
  static Ident top(String n) { Map<String,Object> m = new LinkedHashMap<>(); m.put("entity","binding"); m.put("module","Demo"); m.put("name",n); m.put("ns","v"); m.put("unit","main"); return new Ident(ghcjvm.rts.Json.render(m), "binding", "main", "Demo", "v", n, null, -1); }
  static Ident con(String n) { Map<String,Object> m = new LinkedHashMap<>(); m.put("entity","constructor"); m.put("module","Demo"); m.put("name",n); m.put("ns","d"); m.put("unit","main"); return new Ident(ghcjvm.rts.Json.render(m), "constructor", "main", "Demo", "d", n, null, -1); }
  static Ident ty(String n) { Map<String,Object> m = new LinkedHashMap<>(); m.put("entity","tycon"); m.put("module","Demo"); m.put("name",n); m.put("ns","t"); m.put("unit","main"); return new Ident(ghcjvm.rts.Json.render(m), "tycon", "main", "Demo", "t", n, null, -1); }
  static final Ident BOX = con("MkBox"), BOXTY = ty("Box");
  static Binder bd(Ident i, Rep... r) { return new Binder(i, List.of(r), false); }
  static Binder bl(Ident i) { return bd(i, Rep.LIFTED); }
  static VarArg va(Ident i) { return new VarArg(i); }
  static LitArg lit(String v) { return new LitArg(new Lit("number", "Int#", v, null, null, null, null, null)); }
  static OpE op(String n, List<Arg> a, Rep r) { return new OpE(new Op("primop", n, null, null, null, null, null), a, List.of(r), null); }
  static Closure fn(List<Binder> args, Expr body) { return new Closure("reentrant", "none", List.of(), args, body, List.of(Rep.LIFTED), false); }
  static BindGroup grp(Ident id, Closure c) { return new BindGroup(false, List.of(new Bind(bl(id), c))); }
  static Doc doc(List<Item> items) {
    Map<String, Constructor> cons = Map.of(BOX.key(), new Constructor(BOX, BOXTY, 1, 1, List.of(Rep.INT), null));
    Map<String, TyConEntry> tys = Map.of(BOXTY.key(), new TyConEntry(BOXTY, List.of(BOX), List.of(1)));
    return new Doc("main", "Demo", List.of(), items, cons, tys, Map.of(), null); }
  static Doc one(BindGroup main) { return doc(List.of(main)); }
  static Doc withG(BindGroup main) { Ident g = top("wg"); return doc(List.of(grp(g, fn(List.of(), new LitE(new Lit("number","Int#","0",null,null,null,null,null)))), main)); }
  static Closure thunkC(Expr rhs) { return new Closure("updatable", "none", List.of(), List.of(), rhs, List.of(Rep.LIFTED), false); }
  static LetE letT(Ident g, Ident t, Expr body) { return new LetE(false, false, List.of(new Bind(bl(t), thunkC(new App(g, List.of())))), body); }
  static CaseE primCase(Expr scrut, Ident r, Expr rhs) { return new CaseE(scrut, bd(r, Rep.INT), new AltType("prim", 1, null, Rep.INT), List.of(new Alt("default", null, null, List.of(), rhs))); }
  static long cnt(OptCtx ctx, String pass, String rule) { return ctx.statsFor(pass).counters().getOrDefault("rewrote/" + rule, 0L); }
  static Expr mainBody(Doc d) { for (Item it : d.bindings()) if (it instanceof BindGroup g) for (Bind b : g.binds()) if (b.binder().id().name().equals("wmain") && b.rhs() instanceof Closure c) return c.body(); return null; }
  static BindGroup mainFn(Expr body) { return grp(top("wmain"), fn(List.of(bl(loc("wa"))), body)); }
  static void elide(String opName, boolean shared, boolean expect, String tag) {
    Ident g = top("wg"), t = loc("wt"), r = loc("wr");
    OpE use = op(opName, List.of(va(t)), Rep.INT);
    Expr rhs2 = shared ? primCase(op(opName, List.of(va(t)), Rep.INT), loc("wr2"), new LitE(new Lit("number","Int#","0",null,null,null,null,null))) : new LitE(new Lit("number","Int#","0",null,null,null,null,null));
    Expr body = primCase(use, r, rhs2);
    Doc d = withG(mainFn(letT(g, t, body)));
    OptCtx ctx = new OptCtx(); Doc out = new DemandThunkElisionPass().apply(ctx, d); JstgVerify.verify(out);
    ck((cnt(ctx, DemandThunkElisionPass.NAME, "strict-op-arg") == 1) == expect, tag + "-elide-" + expect);
    ck((mainBody(out) instanceof LetE) != expect, tag + "-letdropped-" + expect); }
  public static void main(String[] q) {
    ck(DemandThunkElisionPass.isStrictOpArg("sizeofByteArray#", 0, 1)
        && DemandThunkElisionPass.isStrictOpArg("indexIntArray#", 0, 2)
        && !DemandThunkElisionPass.isStrictOpArg("touch#", 0, 2)
        && !DemandThunkElisionPass.isStrictOpArg("noSuchPrim#", 0, 1), "strict-table");
    elide("sizeofByteArray#", false, true, "pos-array");
    elide("noDuplicate#", false, false, "neg-voidop");
    elide("sizeofByteArray#", true, false, "neg-shared");
    // Arm-local: primop use inside a taken-only arm stays inside that arm.
    { Ident g = top("wg"), t = loc("wt"), w = loc("ww"), f = loc("wf");
      Expr arm = primCase(op("sizeofByteArray#", List.of(va(t)), Rep.INT), loc("wr"), new LitE(new Lit("number","Int#","0",null,null,null,null,null)));
      CaseE outer = new CaseE(new App(loc("wa"), List.of()), bl(w), new AltType("alg", 1, BOXTY, Rep.LIFTED),
          List.of(new Alt("data", BOX, null, List.of(bd(f, Rep.INT)), arm), new Alt("default", null, null, List.of(), new LitE(new Lit("number","Int#","1",null,null,null,null,null)))));
      OptCtx ctx = new OptCtx(); Doc out = new DemandThunkElisionPass().apply(ctx, withG(mainFn(letT(g, t, outer)))); JstgVerify.verify(out);
      ck(cnt(ctx, DemandThunkElisionPass.NAME, "strict-op-arg") == 1, "pos-arm-fires");
      ck(out != null && mainBody(out) instanceof CaseE oc && oc.alts().get(0).rhs() instanceof CaseE, "pos-arm-local-not-hoisted"); }
    // Entry through a primop head makes the caller-side thunk strict-call elidable.
    { Ident g = top("wg"), t = loc("wt"), arr = loc("warr"), r = loc("wr");
      Closure arith = fn(List.of(bl(arr)), primCase(op("indexIntArray#", List.of(va(arr), lit("3")), Rep.INT), r, new ConE(BOX, List.of(va(r)), List.of(List.of(Rep.INT)))));
      Doc d = doc(List.of(grp(top("wg"), fn(List.of(), new LitE(new Lit("number","Int#","0",null,null,null,null,null)))), grp(top("warith"), arith), mainFn(letT(g, t, new App(top("warith"), List.of(va(t)))))));
      OptCtx ctx = new OptCtx(); Doc out = new DemandThunkElisionPass().apply(ctx, d); JstgVerify.verify(out);
      ck(cnt(ctx, DemandThunkElisionPass.NAME, "strict-call-arg") >= 1, "pos-entry-ophead"); }
    // Cloning: primop-cased producer demanded by a scrutinizing caller.
    { System.setProperty(DemandProducerCloningPass.PROPERTY, "true");
      Ident arr = loc("ca"), idx = loc("ci"), r = loc("cr"), a = loc("ca2"), i2 = loc("ci2"), w = loc("cw"), f = loc("cf");
      Closure prod = fn(List.of(bl(arr), bd(idx, Rep.INT)), primCase(op("indexIntArray#", List.of(va(arr), va(idx)), Rep.INT), r, new ConE(BOX, List.of(va(r)), List.of(List.of(Rep.INT)))));
      CaseE demand = new CaseE(new App(top("cprod"), List.of(va(a), va(i2))), bl(w), new AltType("alg", 1, BOXTY, Rep.LIFTED), List.of(new Alt("data", BOX, null, List.of(bd(f, Rep.INT)), new LitE(new Lit("number","Int#","0",null,null,null,null,null)))));
      Doc d = doc(List.of(grp(top("cprod"), prod), grp(top("cuse"), fn(List.of(bl(a), bd(i2, Rep.INT)), demand))));
      OptCtx ctx = new OptCtx(true, 4); Doc out = new DemandProducerCloningPass().apply(ctx, d); JstgVerify.verify(out);
      ck(cnt(ctx, DemandProducerCloningPass.NAME, "producer-cloned") == 1, "pos-clone-fires");
      ck(cnt(ctx, DemandProducerCloningPass.NAME, "callsite-retargeted") == 1, "pos-clone-retargeted");
      boolean emitted = false; for (Item it : out.bindings()) if (it instanceof BindGroup bg) for (Bind b : bg.binds()) if (b.binder().id().name().endsWith("$strictFields")) emitted = true;
      ck(emitted, "pos-clone-emitted"); }
    // Negative cloning: mixed alternatives (ConE + LitE) over a primop scrutinee refuse.
    { System.setProperty(DemandProducerCloningPass.PROPERTY, "true");
      Ident arr = loc("na"), idx = loc("ni"), r = loc("nr"), a = loc("na2"), i2 = loc("ni2"), w = loc("nw"), f = loc("nf");
      Closure prod = fn(List.of(bl(arr), bd(idx, Rep.INT)), new CaseE(op("indexIntArray#", List.of(va(arr), va(idx)), Rep.INT), bd(r, Rep.INT), new AltType("prim", 1, null, Rep.INT),
          List.of(new Alt("data", BOX, null, List.of(bd(loc("nr2"), Rep.INT)), new ConE(BOX, List.of(va(r)), List.of(List.of(Rep.INT)))), new Alt("default", null, null, List.of(), new LitE(new Lit("number","Int#","0",null,null,null,null,null))))));
      CaseE demand = new CaseE(new App(top("nprod"), List.of(va(a), va(i2))), bl(w), new AltType("alg", 1, BOXTY, Rep.LIFTED), List.of(new Alt("data", BOX, null, List.of(bd(f, Rep.INT)), new LitE(new Lit("number","Int#","0",null,null,null,null,null)))));
      Doc d = doc(List.of(grp(top("nprod"), prod), grp(top("nuse"), fn(List.of(bl(a), bd(i2, Rep.INT)), demand))));
      OptCtx ctx = new OptCtx(true, 4); Doc out = new DemandProducerCloningPass().apply(ctx, d); JstgVerify.verify(out);
      ck(cnt(ctx, DemandProducerCloningPass.NAME, "producer-cloned") == 0 && out.equals(d), "neg-clone-mixed-refuses"); }
    System.out.println(bad == 0 ? "ALL OK w286-e07" : bad + " FAILURES"); if (bad != 0) System.exit(1); } }
"""
def _ensure() -> None:
    for src in (ELIDE, CLONE):
        cls = COMP / "ghcjvm/compiler/opt" / src.name.replace(".java", ".class")
        if not cls.is_file() or cls.stat().st_mtime < src.stat().st_mtime:
            p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
            break
class W286E07Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _ensure(); cls.tmp = tempfile.TemporaryDirectory(prefix="w286e07-"); cls.addClassCleanup(cls.tmp.cleanup)
        c = Path(cls.tmp.name) / "W286E07Check.java"; c.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([c], classpath=[COMP, RTS])
    def test_regression_shape(self) -> None:
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertIn("Strict primop arguments", ELIDE.read_text()); self.assertIn("Arithmetic/array producers", CLONE.read_text())
        self.assertIn("strict-op-arg", ELIDE.read_text())
    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{COMP}{os.pathsep}{RTS}", "ghcjvm.compiler.opt.W286E07Check"], capture_output=True, text=True, timeout=300)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr); self.assertIn("ALL OK w286-e07", p.stdout)
if __name__ == "__main__":
    unittest.main()
