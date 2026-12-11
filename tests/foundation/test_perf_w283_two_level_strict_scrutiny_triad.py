# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (+/-/regression): 2-level strict scrutiny widening.

Regression: both passes only recognized 1-level scrutiny. DemandThunkElision
missed ENTRY demand when the body head scrutinizes a call to an inner
ENTRY-strict callee at the formal's position; DemandProducerCloning missed
Either (multi-constructor) producers whose every arm immediately scrutinizes
its field (case (mkE a) of Left l -> case l...; Right r -> case r...).
Positive (+): embedded probe pins $strictFields clone+retarget for the Either
shape and ENTRY + strict-call-arg for the through-call shape, verify-green.
Negative (-): Either arm that does not scrutinize its field, lone-alt demand
on a multi-constructor producer, and formal passed at the inner callee's lazy
position all fail closed with zero rewrites / no ENTRY at that position.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
from _jvm_test_cache import cached_javac  # noqa: E402
TE = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/DemandThunkElisionPass.java"
PC = ROOT / "jvm/compiler/src/ghcjvm/compiler/opt/DemandProducerCloningPass.java"
CP = [ROOT / ".build/jvm" / m for m in ("rts", "compiler", "validator")]
PROBE = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.compiler.opt.*;
import java.util.*;
public final class W283Probe {
  static int bad;
  static void ck(boolean c, String n) { System.out.println((c ? "ok w283:+" : "FAIL w283:+") + n); if (!c) bad++; }
  static Ident id(String n, String e, String mod, int ord) {
    Map<String, Object> m = new LinkedHashMap<>();
    m.put("entity", e); if (mod != null) m.put("module", mod); m.put("name", n);
    m.put("ns", e.equals("constructor") ? "d" : e.equals("tycon") ? "t" : "v");
    if (mod != null) m.put("unit", "main"); if (ord >= 0) m.put("ord", ord);
    return new Ident(ghcjvm.rts.Json.render(m), e, mod == null ? null : "main", mod,
        e.equals("constructor") ? "d" : e.equals("tycon") ? "t" : "v", n, null, ord);
  }
  static Ident top(String n) { return id(n, "binding", "Demo", -1); }
  static Ident loc(String n, int o) { return id(n, "binding", null, o); }
  static final Ident BOX = id("MkBox", "constructor", "Demo", -1);
  static final Ident BTY = id("Box", "tycon", "Demo", -1);
  static final Ident LF = id("Left", "constructor", "Demo", -1);
  static final Ident RT = id("Right", "constructor", "Demo", -1);
  static final Ident ETY = id("Either", "tycon", "Demo", -1);
  static Binder B(Ident i) { return new Binder(i, List.of(Rep.LIFTED), false); }
  static Closure F(List<Binder> a, Expr b) { return new Closure("reentrant", "none", List.of(), a, b, List.of(Rep.LIFTED), false); }
  static App A(Ident f, Ident... xs) { List<Arg> l = new ArrayList<>(); for (Ident x : xs) l.add(new VarArg(x)); return new App(f, l); }
  static BindGroup G(Ident i, Closure c) { return new BindGroup(false, List.of(new Bind(B(i), c))); }
  static CaseE box(Expr s, Ident w, Ident f) { return new CaseE(s, B(w), new AltType("alg", 1, BTY, Rep.LIFTED), List.of(new Alt("data", BOX, null, List.of(B(f)), A(f)))); }
  static Doc doc(List<Item> items) {
    Map<String, Constructor> cs = Map.of(BOX.key(), new Constructor(BOX, BTY, 1, 1, List.of(Rep.LIFTED), null),
        LF.key(), new Constructor(LF, ETY, 1, 1, List.of(Rep.LIFTED), null),
        RT.key(), new Constructor(RT, ETY, 2, 1, List.of(Rep.LIFTED), null));
    Map<String, TyConEntry> ts = Map.of(BTY.key(), new TyConEntry(BTY, List.of(BOX), List.of(1)),
        ETY.key(), new TyConEntry(ETY, List.of(LF, RT), List.of(1, 2)));
    return new Doc("main", "Demo", List.of(), items, cs, ts, Map.of(), new Interface("bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", Map.of()));
  }
  static CaseE either(Expr s, Ident w, Ident l, Ident r, Expr rl, Expr rr) {
    return new CaseE(s, B(w), new AltType("alg", 2, ETY, Rep.LIFTED),
        List.of(new Alt("data", LF, null, List.of(B(l)), rl), new Alt("data", RT, null, List.of(B(r)), rr)));
  }
  static void prodPositive() {
    System.setProperty(DemandProducerCloningPass.PROPERTY, "true");
    Ident mk = top("mkE"), use = top("useE"), v = loc("v", 1), a = loc("a", 2);
    Closure mkF = F(List.of(B(v)), new ConE(RT, List.of(new VarArg(v)), List.of(List.of(Rep.LIFTED))));
    Expr body = either(A(mk, a), loc("w", 3), loc("l", 4), loc("r", 5),
        box(A(loc("l", 4)), loc("w2", 6), loc("g", 7)), box(A(loc("r", 5)), loc("w3", 8), loc("g2", 9)));
    Doc d = doc(List.of(G(mk, mkF), G(use, F(List.of(B(a)), body))));
    OptCtx ctx = new OptCtx(true, 4);
    Doc out = JstgOpt.runPasses(d, List.of(new DemandProducerCloningPass()), ctx);
    JstgVerify.verify(out);
    var c = ctx.statsFor(DemandProducerCloningPass.NAME).counters();
    ck(c.getOrDefault("rewrote/producer-cloned", 0L) == 1, "either-clone");
    ck(c.getOrDefault("rewrote/callsite-retargeted", 0L) == 1, "either-retarget");
  }
  static long prodNeg(boolean innerRight, boolean lone) {
    Ident mk = top("mkE"), use = top("useE"), v = loc("v", 1), a = loc("a", 2), r = loc("r", 5);
    Closure mkF = F(List.of(B(v)), new ConE(RT, List.of(new VarArg(v)), List.of(List.of(Rep.LIFTED))));
    Expr rr = innerRight ? box(A(r), loc("w3", 8), loc("g2", 9)) : A(r);
    Expr body = lone ? new CaseE(A(mk, a), B(loc("w", 3)), new AltType("alg", 2, ETY, Rep.LIFTED),
        List.of(new Alt("data", RT, null, List.of(B(r)), rr)))
        : either(A(mk, a), loc("w", 3), loc("l", 4), r, box(A(loc("l", 4)), loc("w2", 6), loc("g", 7)), rr);
    OptCtx ctx = new OptCtx(true, 4);
    Doc out = JstgOpt.runPasses(doc(List.of(G(mk, mkF), G(use, F(List.of(B(a)), body)))), List.of(new DemandProducerCloningPass()), ctx);
    JstgVerify.verify(out);
    return ctx.statsFor(DemandProducerCloningPass.NAME).rewrittenSites();
  }
  static void thunkPositive() {
    Ident h = top("th"), tf = top("tf"), tu = top("tu"), z = loc("z", 11), x = loc("x", 14);
    Closure hF = F(List.of(B(z)), box(A(z), loc("w", 12), loc("f", 13)));
    Closure fF = F(List.of(B(x)), box(A(h, x), loc("w2", 15), loc("g", 16)));
    Ident a = loc("a", 17), u = loc("u", 18), t = loc("t", 19);
    Closure th = new Closure("updatable", "none", List.of(u), List.of(), A(u), List.of(Rep.LIFTED), false);
    Expr body = new LetE(false, false, List.of(new Bind(B(t), th)), box(A(tf, t), loc("w3", 20), loc("g2", 21)));
    Doc d = doc(List.of(G(h, hF), G(tf, fF), G(tu, F(List.of(B(a), B(u)), body))));
    var sig = DemandThunkElisionPass.strictnessEnvOf(List.of(d)).get(tf.key());
    ck(sig != null && sig.strictArgs().get(0) == DemandThunkElisionPass.Kind.ENTRY, "entry2level");
    OptCtx ctx = new OptCtx(true, 4);
    Doc out = JstgOpt.runPasses(d, List.of(new DemandThunkElisionPass()), ctx);
    JstgVerify.verify(out);
    ck(ctx.statsFor(DemandThunkElisionPass.NAME).counters().getOrDefault("rewrote/strict-call-arg", 0L) == 1, "strictcall");
  }
  static void thunkNegative() {
    Ident h2 = top("th2"), tf = top("tf3"), z = loc("z", 31), q = loc("q", 32), x = loc("x", 35), y = loc("y", 36);
    Closure hF = F(List.of(B(z), B(q)), box(A(q), loc("w", 33), loc("f", 34)));
    Closure fF = F(List.of(B(x), B(y)), box(A(h2, x, y), loc("w2", 37), loc("g", 38)));
    Doc d = doc(List.of(G(h2, hF), G(tf, fF)));
    var sig = DemandThunkElisionPass.strictnessEnvOf(List.of(d)).get(tf.key());
    ck(sig == null || sig.strictArgs().get(0) != DemandThunkElisionPass.Kind.ENTRY, "mispositioned");
  }
  public static void main(String[] args) {
    prodPositive(); thunkPositive(); thunkNegative();
    ck(prodNeg(false, false) == 0, "either-lazy-arm-refuses");
    ck(prodNeg(true, true) == 0, "either-lonealt-refuses");
    System.out.println(bad == 0 ? "w283-probe ok" : "FAIL w283:failures=" + bad);
    if (bad > 0) System.exit(1);
  }
}
'''
class Triad(unittest.TestCase):
    def test_regression_markers(self):
        for p, toks in ((TE, ("Note [Two-level strict scrutiny through a strict call]", "demandsThroughCall")),
                        (PC, ("Note [Two-level strict field scrutiny]", "strictTwoLevelAlts", "isSingleCtorProducer"))):
            t = p.read_text()
            for tok in toks: self.assertIn(tok, t, tok)
    def test_probe(self):
        if not shutil.which("java") or not (CP[1] / "ghcjvm/compiler/opt/DemandThunkElisionPass.class").is_file():
            self.skipTest("built compiler classes absent (run compiler-build-fast first)")
        with tempfile.TemporaryDirectory() as td:
            src = Path(td) / "W283Probe.java"; src.write_text(PROBE)
            classes = cached_javac([src], CP, extra_flags=("--release", "25", "-Xlint:all", "-Werror"))
            cp = ":".join([str(classes)] + [str(c) for c in CP])
            p = subprocess.run(["java", "-ea", "-cp", cp, "ghcjvm.compiler.W283Probe"], capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout[-2000:] + p.stderr[-2000:])
        for m in ("ok w283:+either-clone", "ok w283:+either-retarget", "ok w283:+entry2level",
                  "ok w283:+strictcall", "ok w283:+mispositioned", "ok w283:+either-lazy-arm-refuses",
                  "ok w283:+either-lonealt-refuses", "w283-probe ok"):
            self.assertIn(m, p.stdout)
