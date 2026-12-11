#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w290-e12): evaluated-binding devirt + dead env-slot sink.
Regression: points-to materialized a dead-end 0-arg thunk's constructor, stopped at let-wrapped scrutinees and field-unpacked alias callees; ClosureEnvSlim kept dead lifted ConRhs thunks in rec groups pinning captures; SmallWrapperInline refused evaluated constructor thunks. (+): those shapes devirtualize/sink/bypass, scalar sink + plain devirt unchanged. (-): let-shadowed callees, live lifted thunks, void-rep binds, updatable/string constructor thunks stay put."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]; BUILD = ROOT / ".build" / "jvm"
OPT = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt"
NAMES = ("GrinPointsToEvalDevirtPass.java", "ClosureEnvSlimPass.java", "SmallWrapperInlinePass.java")
PROBE = r'''
package ghcjvm.compiler.opt;
import ghcjvm.compiler.Jstg.*; import java.util.*;
public final class W290Check {
  static int bad;
  static void ck(boolean c, String n) { System.out.println((c ? "ok " : "FAIL ") + n); if (!c) bad++; }
  static Ident loc(String n) { return new Ident(n, "binding", null, null, "v", n, null, 0); }
  static Ident top(String n) { return new Ident("M." + n, "binding", "u", "M", "v", n, null, 0); }
  static Binder bd(Ident i) { return new Binder(i, List.of(Rep.LIFTED), false); }
  static VarArg va(Ident i) { return new VarArg(i); }
  static LitArg lit() { return new LitArg(new Lit("number", "Int#", "1", null, null, null, null, null)); }
  static LitArg slit() { return new LitArg(new Lit("string", "Addr#", "x", null, null, null, null, null)); }
  static final Ident C = loc("C"), T = loc("T"), AV = top("av"), EXT = top("ext");
  static Map<String, Constructor> ctors() { return Map.of(C.key(), new Constructor(C, T, 1, 1, List.of(Rep.LIFTED), null)); }
  static Doc doc(Bind main, Bind... extra) { List<Bind> all = new ArrayList<>(List.of(main)); all.addAll(List.of(extra)); return new Doc("u", "M", List.of(), List.of(new BindGroup(false, all)), ctors(), Map.of(), Map.of(), null); }
  static Closure cl0(Expr b) { return new Closure("reentrant", "none", List.of(), List.of(), b, List.of(), false); }
  static Bind bindTop(String n, Rhs r) { return new Bind(bd(top(n)), r); }
  static Bind avBind() { return new Bind(bd(AV), new ConRhs("none", C, List.of(), List.of())); }
  static Expr caseOf(Expr s) { return new CaseE(s, bd(loc("s")), new AltType("alg", 1, T, Rep.LIFTED), List.of(new Alt("data", C, null, List.of(bd(loc("x"))), new App(loc("x"), List.of())))); }
  static Doc grinDoc(Expr scrut, Bind... extra) { return doc(bindTop("main", cl0(caseOf(scrut))), extra); }
  static Expr scrut(Doc d) { return ((CaseE) ((Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs()).body()).scrut(); }
  static Expr nestedScrut(Doc d) { return ((CaseE) (((CaseE) ((Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs()).body()).alts().get(0)).rhs()).scrut(); }
  static boolean isConAV(Expr e) { return e instanceof ConE c && c.con().key().equals(C.key()) && c.args().size() == 1 && c.args().get(0) instanceof VarArg v && v.id().key().equals(AV.key()); }
  static Bind mkBind(String n, Ident p, Expr body) { return bindTop(n, new Closure("reentrant", "none", List.of(), List.of(bd(p)), body, List.of(), false)); }
  static Expr bodyTop(Doc d, String n) { for (Item it : d.bindings()) for (Bind b : ((BindGroup) it).binds()) if (b.binder().id().name().equals(n)) return ((Closure) b.rhs()).body(); throw new IllegalStateException(n); }
  static Closure vClOf(Doc d) { Expr b = ((Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs()).body(); return (Closure) ((LetE) b).binds().get(0).rhs(); }
  static List<Bind> letBinds(Closure v) { return v.body() instanceof LetE l ? l.binds() : List.of(); }
  static boolean freeHas(Closure c, Ident i) { return c.free().stream().anyMatch(f -> f.key().equals(i.key())); }
  static void verifyOk(Doc d, String n) { try { JstgVerify.verify(d); } catch (RuntimeException e) { ck(false, n + ":" + e.getMessage()); } }
  static Doc slimRecDoc(boolean useX, Rep xr, int mode) {
    Ident a = loc("a"), x = loc("x"), y = loc("y"), v = loc("v");
    var xb = new Bind(new Binder(x, List.of(xr), false), new ConRhs("none", C, List.of(va(mode == 1 ? y : mode == 2 ? x : a)), List.of()));
    var yb = new Bind(bd(y), new ConRhs("none", C, mode == 1 ? List.of(va(a)) : List.of(lit()), List.of()));
    Expr body = useX ? new App(x, List.of()) : mode != 0 ? new ConE(C, List.of(lit()), List.of()) : new App(y, List.of());
    var vc = new Closure("reentrant", "", List.of(a), List.of(), new LetE(false, true, List.of(xb, yb), body), List.of(), false);
    var outer = new Closure("reentrant", "", List.of(), List.of(bd(a)), new LetE(false, false, List.of(new Bind(bd(v), vc)), new App(v, List.of())), List.of(), false);
    return doc(new Bind(bd(top("main")), outer)); }
  static Doc wrapDocC(String wn, Closure wcl) { var main = bindTop("mainw", cl0(new App(top(wn), List.of()))); return doc(main, bindTop(wn, wcl), avBind(), bindTop("ext", new ConRhs("none", C, List.of(), List.of()))); }
  public static void main(String[] q) {
    var grin = new GrinPointsToEvalDevirtPass(); OptCtx ctx = new OptCtx(); Ident p = loc("p");
    var mk = mkBind("mk", p, new ConE(C, List.of(va(p)), List.of()));
    Doc g0 = grin.apply(ctx, grinDoc(new App(top("mk"), List.of(va(AV))), avBind(), mk));
    ck(isConAV(scrut(g0)), "pos-grin-saturated-devirt"); verifyOk(g0, "verify-g0");
    var tDead = bindTop("td", new Closure("reentrant", "none", List.of(), List.of(), new ConE(C, List.of(va(AV)), List.of()), List.of(), true));
    Doc gD = grin.apply(ctx, grinDoc(new App(top("td"), List.of()), avBind(), tDead));
    ck(scrut(gD) instanceof App, "reg-grin-deadend-thunk-kept"); verifyOk(gD, "verify-gD");
    var tEval = bindTop("t", new ConRhs("none", C, List.of(va(AV)), List.of()));
    var letS = new LetE(false, false, List.of(new Bind(bd(loc("y")), new ConRhs("none", C, List.of(), List.of()))), new App(top("t"), List.of()));
    Doc gL = grin.apply(ctx, grinDoc(letS, avBind(), tEval));
    ck(isConAV(scrut(gL)), "reg-grin-let-scrut-devirt"); verifyOk(gL, "verify-gL");
    var innerCase = caseOf(new App(loc("f"), List.of(va(AV))));
    var outerCase = new CaseE(new ConE(C, List.of(va(top("mk"))), List.of()), bd(loc("s")), new AltType("alg", 1, T, Rep.LIFTED), List.of(new Alt("data", C, null, List.of(bd(loc("f"))), innerCase)));
    Doc gA = grin.apply(ctx, doc(bindTop("main", cl0(outerCase)), avBind(), mk));
    ck(isConAV(nestedScrut(gA)), "reg-grin-field-alias-callee-devirt"); verifyOk(gA, "verify-gA");
    Ident mkSh = new Ident(top("mk").key(), "binding", null, null, "v", "mk", null, 0);
    var letSh = new LetE(false, false, List.of(new Bind(new Binder(mkSh, List.of(Rep.LIFTED), false), new ConRhs("none", C, List.of(), List.of()))), new App(top("mk"), List.of(va(AV))));
    Doc gN = grin.apply(ctx, grinDoc(letSh, avBind(), mk));
    ck(scrut(gN) instanceof LetE, "neg-grin-let-shadow-callee-kept");
    var slim = new ClosureEnvSlimPass();
    Doc s1 = slim.apply(ctx, slimRecDoc(false, Rep.LIFTED, 0));
    ck(letBinds(vClOf(s1)).size() == 1 && letBinds(vClOf(s1)).get(0).binder().id().key().equals("y") && !freeHas(vClOf(s1), loc("a")), "reg-slim-rec-lifted-sink"); verifyOk(s1, "verify-s1");
    Doc s2 = slim.apply(ctx, slimRecDoc(false, Rep.INT, 0));
    ck(letBinds(vClOf(s2)).size() == 1 && !freeHas(vClOf(s2), loc("a")), "pos-slim-rec-scalar-sink");
    Doc s3 = slim.apply(ctx, slimRecDoc(false, Rep.LIFTED, 1));
    ck(letBinds(vClOf(s3)).isEmpty() && !freeHas(vClOf(s3), loc("a")), "reg-slim-rec-lifted-chain-sink"); verifyOk(s3, "verify-s3");
    Doc s4 = slim.apply(ctx, slimRecDoc(true, Rep.LIFTED, 0));
    ck(letBinds(vClOf(s4)).size() == 1 && letBinds(vClOf(s4)).get(0).binder().id().key().equals("x") && freeHas(vClOf(s4), loc("a")), "neg-slim-live-lifted-kept"); verifyOk(s4, "verify-s4");
    Doc s5 = slim.apply(ctx, slimRecDoc(false, Rep.VOID, 0));
    ck(letBinds(vClOf(s5)).size() == 2, "neg-slim-void-rec-kept");
    Doc s6 = slim.apply(ctx, slimRecDoc(false, Rep.LIFTED, 2));
    ck(letBinds(vClOf(s6)).size() == 1 && letBinds(vClOf(s6)).get(0).binder().id().key().equals("x") && !freeHas(vClOf(s6), loc("a")), "neg-slim-lifted-selfloop-kept"); verifyOk(s6, "verify-s6");
    var swi = new SmallWrapperInlinePass();
    Doc w1 = swi.apply(ctx, wrapDocC("wc", cl0(new ConE(C, List.of(va(AV)), List.of()))));
    ck(isConAV(bodyTop(w1, "mainw")), "reg-swi-con-thunk-bypass"); verifyOk(w1, "verify-w1");
    Doc w2 = swi.apply(ctx, wrapDocC("wt", cl0(new TickE("tk", new ConE(C, List.of(va(AV)), List.of())))));
    ck(bodyTop(w2, "mainw") instanceof TickE tk && tk.body() instanceof ConE, "pos-swi-tick-con-thunk"); verifyOk(w2, "verify-w2");
    Doc w3 = swi.apply(ctx, wrapDocC("wu", new Closure("non-updatable", "none", List.of(), List.of(), new ConE(C, List.of(va(AV)), List.of()), List.of(), false)));
    ck(bodyTop(w3, "mainw") instanceof App a && a.fun().key().equals(top("wu").key()), "neg-swi-updatable-con-thunk-kept");
    Doc w4 = swi.apply(ctx, wrapDocC("ws", cl0(new ConE(C, List.of(slit()), List.of()))));
    ck(bodyTop(w4, "mainw") instanceof App a && a.fun().key().equals(top("ws").key()), "neg-swi-string-con-thunk-kept");
    System.out.println(bad == 0 ? "ALL OK" : bad + " FAILURES"); if (bad != 0) System.exit(1); } }
'''
def _run() -> str:
    if not (BUILD / "compiler").is_dir() or not (BUILD / "rts").is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    with tempfile.TemporaryDirectory(prefix="w290-", dir="/tmp") as td:
        src = Path(td) / "W290Check.java"; src.write_text(PROBE, encoding="utf-8")
        cp = [str(BUILD / "compiler"), str(BUILD / "rts")]
        classes = cached_javac([src] + [OPT / n for n in NAMES], classpath=cp)
        env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
        p = subprocess.run([shutil.which("java") or "java", "-cp", os.pathsep.join([str(classes)] + cp), "ghcjvm.compiler.opt.W290Check"], capture_output=True, text=True, timeout=180, cwd=str(ROOT), env=env)
    if p.returncode != 0: raise AssertionError(p.stdout + p.stderr)
    return p.stdout
class GrinEnvSmallwrapTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None: cls.out = _run()
    def test_regression_positive(self) -> None:
        for leg in ("reg-grin-deadend-thunk-kept", "reg-grin-let-scrut-devirt", "reg-grin-field-alias-callee-devirt", "pos-grin-saturated-devirt", "reg-slim-rec-lifted-sink", "pos-slim-rec-scalar-sink", "reg-slim-rec-lifted-chain-sink", "reg-swi-con-thunk-bypass", "pos-swi-tick-con-thunk"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_negative(self) -> None:
        for leg in ("neg-grin-let-shadow-callee-kept", "neg-slim-live-lifted-kept", "neg-slim-void-rec-kept", "neg-slim-lifted-selfloop-kept", "neg-swi-updatable-con-thunk-kept", "neg-swi-string-con-thunk-kept"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_loc_and_guards(self) -> None:
        p = Path(__file__); self.assertLessEqual(len(p.read_text().splitlines()), 140); self.assertEqual(find_banned_git_log_s([p]), [])
        for fname, marks in (("GrinPointsToEvalDevirtPass.java", ("Evaluated-binding devirtualization", "unwrapAliasIdent")), ("ClosureEnvSlimPass.java", ("Evaluated-thunk sink in rec groups", "isEvaluatedSinkReps")), ("SmallWrapperInlinePass.java", ("Evaluated constructor-thunk bypass", "thunkArgsOk"))):
            t = (OPT / fname).read_text(encoding="utf-8")
            for m in marks: self.assertIn(m, t)
if __name__ == "__main__": unittest.main()
