#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w289-e12): saturated-thunk devirt + rec-let env sink + tick-wrapped thunk bypass.
Regression: points-to stopped at a 0-arg thunk whose body is a saturated app (and at a saturated callee returning a nullary ConRhs thunk); rec-let group keys leaked into outer used sets, pinning shadowed captures; tick-wrapped thunk bodies were refused. (+): those shapes devirtualize/sink/bypass. (-): saturated thunk cycles, unbound substituted args, live outer captures, string/self tick-thunks stay put."""
from __future__ import annotations
import os, shutil, subprocess, sys, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / ".build" / "jvm"
OPT = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt"
NAMES = ("GrinPointsToEvalDevirtPass.java", "ClosureEnvSlimPass.java", "SmallWrapperInlinePass.java")
PROBE = r'''
package ghcjvm.compiler.opt;
import ghcjvm.compiler.Jstg.*; import java.util.*;
public final class W289Check {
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
  static boolean isConAV(Expr e) { return e instanceof ConE c && c.con().key().equals(C.key()) && c.args().size() == 1
      && c.args().get(0) instanceof VarArg v && v.id().key().equals(AV.key()); }
  static Bind mkBind(String n, Ident p, Expr body) { return bindTop(n, new Closure("reentrant", "none", List.of(), List.of(bd(p)), body, List.of(), false)); }
  static Expr bodyTop(Doc d, String n) { for (Item it : d.bindings()) for (Bind b : ((BindGroup) it).binds())
      if (b.binder().id().name().equals(n)) return ((Closure) b.rhs()).body(); throw new IllegalStateException(n); }
  static Closure vClOf(Doc d) { Expr b = ((Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs()).body();
    return (Closure) ((LetE) b).binds().get(0).rhs(); }
  static List<Bind> letBinds(Closure v) { return v.body() instanceof LetE l ? l.binds() : List.of(); }
  static boolean freeHas(Closure c, Ident i) { return c.free().stream().anyMatch(f -> f.key().equals(i.key())); }
  static Closure wcOf(Closure v) { return (Closure) letBinds(v).get(0).rhs(); }
  static void verifyOk(Doc d, String n) { try { JstgVerify.verify(d); } catch (RuntimeException e) { ck(false, n + ":" + e.getMessage()); } }
  static Doc slimDoc(boolean recShadow) {
    Ident a = loc("a"), b = loc("b"), v = loc("v");
    Closure wc = recShadow ? new Closure("reentrant", "", List.of(a), List.of(), new App(a, List.of()), List.of(), false)
        : new Closure("reentrant", "", List.of(b), List.of(), new App(b, List.of()), List.of(), false);
    Closure vc = new Closure("reentrant", "", List.of(recShadow ? a : b), List.of(),
        new LetE(false, true, List.of(new Bind(bd(a), wc)), new App(a, List.of())), List.of(), false);
    Closure outer = new Closure("reentrant", "", List.of(), List.of(bd(a), bd(b)),
        new LetE(false, false, List.of(new Bind(bd(v), vc)), new App(v, List.of())), List.of(), false);
    return doc(new Bind(bd(top("main")), outer)); }
  static Doc slimDeadDoc() {
    Ident a = loc("a"), w = loc("w"), v = loc("v");
    var wc = new Closure("reentrant", "", List.of(a), List.of(), new App(a, List.of()), List.of(), false);
    var vc = new Closure("reentrant", "", List.of(a), List.of(),
        new LetE(false, false, List.of(new Bind(bd(w), wc)), new ConE(C, List.of(lit()), List.of())), List.of(), false);
    var outer = new Closure("reentrant", "", List.of(), List.of(bd(a)),
        new LetE(false, false, List.of(new Bind(bd(v), vc)), new App(v, List.of())), List.of(), false);
    return doc(new Bind(bd(top("main")), outer)); }
  static Doc wrapDoc(String wn, Expr wbody) {
    var main = bindTop("mainw", cl0(new App(top(wn), List.of())));
    return doc(main, bindTop(wn, cl0(wbody)), avBind(), bindTop("ext", new ConRhs("none", C, List.of(), List.of()))); }
  public static void main(String[] q) {
    var grin = new GrinPointsToEvalDevirtPass(); OptCtx ctx = new OptCtx();
    Ident p = loc("p");
    var mk = mkBind("mk", p, new ConE(C, List.of(va(p)), List.of()));
    var tSat = bindTop("t", cl0(new App(top("mk"), List.of(va(AV)))));
    Doc g1 = grin.apply(ctx, grinDoc(new App(top("t"), List.of()), avBind(), mk, tSat));
    ck(isConAV(scrut(g1)), "reg-grin-saturated-thunk-devirt"); verifyOk(g1, "verify-g1");
    var tCon = bindTop("tc", new ConRhs("none", C, List.of(va(AV)), List.of()));
    var mk2 = mkBind("mk2", p, new App(top("tc"), List.of()));
    Doc g2 = grin.apply(ctx, grinDoc(new App(top("mk2"), List.of(va(AV))), avBind(), tCon, mk2));
    ck(isConAV(scrut(g2)), "reg-grin-empty-inner-thunk-devirt"); verifyOk(g2, "verify-g2");
    Doc g0 = grin.apply(ctx, grinDoc(new App(top("mk"), List.of(va(AV))), avBind(), mk));
    ck(isConAV(scrut(g0)), "pos-grin-saturated-devirt");
    var tCyc = bindTop("cyc", cl0(new App(top("mkc"), List.of(va(AV)))));
    var mkC = mkBind("mkc", p, new App(top("cyc"), List.of()));
    Doc g3 = grin.apply(ctx, grinDoc(new App(top("cyc"), List.of()), avBind(), mkC, tCyc));
    ck(scrut(g3) instanceof App, "neg-grin-saturated-cycle-kept");
    var tBad = bindTop("tb", cl0(new App(top("mk"), List.of(va(loc("zz"))))));
    Doc g4 = grin.apply(ctx, grinDoc(new App(top("tb"), List.of()), avBind(), mk, tBad));
    ck(scrut(g4) instanceof App, "neg-grin-unbound-arg-kept");
    var slim = new ClosureEnvSlimPass();
    Doc s1 = slim.apply(ctx, slimDoc(true));
    ck(letBinds(vClOf(s1)).size() == 1 && freeHas(wcOf(vClOf(s1)), loc("a")) && !freeHas(vClOf(s1), loc("a")),
        "reg-slim-rec-shadow-sink"); verifyOk(s1, "verify-s1");
    Doc s0 = slim.apply(ctx, slimDeadDoc());
    ck(letBinds(vClOf(s0)).isEmpty() && !freeHas(vClOf(s0), loc("a")), "pos-slim-dead-closure-sink"); verifyOk(s0, "verify-s0");
    Doc s2 = slim.apply(ctx, slimDoc(false));
    ck(letBinds(vClOf(s2)).size() == 1 && freeHas(vClOf(s2), loc("b")), "neg-slim-live-capture-kept"); verifyOk(s2, "verify-s2");
    var swi = new SmallWrapperInlinePass();
    Doc w1 = swi.apply(ctx, wrapDoc("wt", new TickE("tk", new App(EXT, List.of(va(AV))))));
    ck(bodyTop(w1, "mainw") instanceof TickE tk && tk.body() instanceof App a && a.fun().key().equals(EXT.key()),
        "reg-swi-tick-thunk-bypass"); verifyOk(w1, "verify-w1");
    Doc w0 = swi.apply(ctx, wrapDoc("wp", new App(EXT, List.of(va(AV)))));
    ck(bodyTop(w0, "mainw") instanceof App a && a.fun().key().equals(EXT.key()), "pos-swi-plain-thunk-bypass");
    Doc w2 = swi.apply(ctx, wrapDoc("ws", new TickE("tk", new App(EXT, List.of(slit())))));
    ck(bodyTop(w2, "mainw") instanceof App a && a.fun().key().equals(top("ws").key()), "neg-swi-tick-thunk-string-kept");
    Doc w3 = swi.apply(ctx, wrapDoc("wself", new TickE("tk", new App(top("wself"), List.of()))));
    ck(bodyTop(w3, "mainw") instanceof App a && a.fun().key().equals(top("wself").key()), "neg-swi-tick-thunk-self-kept");
    System.out.println(bad == 0 ? "ALL OK" : bad + " FAILURES"); if (bad != 0) System.exit(1); } }
'''
def _run() -> str:
    if not (BUILD / "compiler").is_dir() or not (BUILD / "rts").is_dir():
        raise unittest.SkipTest("missing .build classes; run make compiler-build-fast")
    src = ROOT / ".build" / "test-javac-cache" / "w289-e12-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W289Check.java"; f.write_text(PROBE, encoding="utf-8")
    cp = [str(BUILD / "compiler"), str(BUILD / "rts"), str(BUILD / "validator")]
    classes = cached_javac([f] + [OPT / n for n in NAMES], classpath=cp)
    env = {k: v for k, v in os.environ.items() if not any(s in k.upper() for s in ("TOKEN", "SECRET", "PASSWORD"))}
    p = subprocess.run([shutil.which("java") or "java", "-cp", os.pathsep.join([str(classes)] + cp),
                        "ghcjvm.compiler.opt.W289Check"], capture_output=True, text=True, timeout=180,
                       cwd=str(ROOT), env=env)
    if p.returncode != 0:
        raise AssertionError(p.stdout + p.stderr)
    return p.stdout
class DevirtSlimWrapperTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None: cls.out = _run()
    def test_regression_positive(self) -> None:
        for leg in ("reg-grin-saturated-thunk-devirt", "reg-grin-empty-inner-thunk-devirt",
                    "pos-grin-saturated-devirt", "reg-slim-rec-shadow-sink", "pos-slim-dead-closure-sink",
                    "reg-swi-tick-thunk-bypass", "pos-swi-plain-thunk-bypass"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_negative(self) -> None:
        for leg in ("neg-grin-saturated-cycle-kept", "neg-grin-unbound-arg-kept",
                    "neg-slim-live-capture-kept", "neg-swi-tick-thunk-string-kept", "neg-swi-tick-thunk-self-kept"):
            self.assertIn("ok " + leg, self.out, leg)
    def test_loc_and_guards(self) -> None:
        p = Path(__file__)
        self.assertLessEqual(len(p.read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([p]), [])
        txt = "".join((OPT / n).read_text() for n in NAMES)
        for m in ("Note [Saturated thunk-body points-to]", "Note [Rec-group inward used sets]",
                  "Note [Tick-wrapped trivial thunk bypass]"):
            self.assertIn(m, txt)
if __name__ == "__main__": unittest.main()
