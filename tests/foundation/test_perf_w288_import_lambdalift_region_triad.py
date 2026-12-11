#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w288-e11): import bypass + frame flattening.
Regression: span/break/partition, insertLookupWithKey, disjoint/fromAscList
sites, relay wrappers (wrap y = worker cap y), Tuple3 double tail-escape,
and local-capturing forwarders had no direct/flatten path. (+): saturating
sites, relay derivation, Tuple3/Tuple2 sinks, forwarder flatten. (-):
partial/over/lane-drift, lazy/permuted relays, triple/1/4-field/constant/
call-arg escapes, permuted/arity/data/self forwarders, nulls."""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT))
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMPILER = ROOT / ".build" / "jvm" / "compiler"; RTS = ROOT / ".build" / "jvm" / "rts"
JAVA = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import ghcjvm.compiler.opt.LambdaLiftPass;
import ghcjvm.compiler.opt.OptCtx;
import java.lang.constant.*;
import java.util.*;
public final class W288E11Check {
  static Ident gid(String u, String m, String n) { return new Ident(u + "/" + m + "/" + n, "binding", u, m, "v", n, null, -1); }
  static Ident lid(String n) { return new Ident(n, "binder", null, null, "v", n, null, 0); }
  static Ident con(String n) { return new Ident("ghc-internal/GHC.Tuple/" + n, "data", "ghc-internal", "GHC.Tuple", "d", n, null, -1); }
  static MethodTypeDesc ty(ClassDesc... rest) {
    List<ClassDesc> ps = new ArrayList<>(); ps.add(ClassDesc.of("ghcjvm.rts.Fiber")); ps.addAll(List.of(rest));
    return MethodTypeDesc.of(ConstantDescs.CD_Object, ps); }
  static final ClassDesc O = ConstantDescs.CD_Object, J = ConstantDescs.CD_long;
  static boolean site(Ident c, int n, MethodTypeDesc t) {
    try { return ImportDirectLowering.importSite(null, c, n, t) != null; } catch (Throwable e) { return false; } }
  static Binder b(String k, Rep r) { return new Binder(lid(k), List.of(r), false); }
  static Lit lit(String x) { return new Lit("number", "int", x, null, null, null, null, null); }
  static Constructor kc(Ident c, Rep... rs) { return new Constructor(c, lid("T"), 0, rs.length, List.of(rs), null); }
  static final Rep L = Rep.LIFTED;
  static List<String> bad = new ArrayList<>();
  static void check(String leg, boolean ok) { if (ok) { System.out.println("ok w288e11: " + leg); } else { bad.add(leg); } }
  static Expr arms(Ident x, int escapes) {
    List<Alt> alts = new ArrayList<>();
    for (int i = 0; i < escapes; i++) alts.add(new Alt("lit", null, lit("" + i), List.of(), new App(x, List.of())));
    alts.add(new Alt("default", null, null, List.of(), new App(lid("f"), List.of())));
    return new CaseE(new App(lid("c"), List.of()), b("cb", Rep.INT), new AltType("prim", 0, null, Rep.INT), alts); }
  static RegionEscapeLowering.Decision cls(Ident c, List<Arg> args, Expr body, Map<String, Constructor> m) {
    return RegionEscapeLowering.classifyLetCon(new Bind(b("x", L), new ConRhs("none", c, args, List.of())), List.of(), body, m); }
  static Closure fn(List<Ident> free, List<Binder> args, Expr body) { return new Closure("reentrant", "none", free, args, body, null, false); }
  static Doc doc(Bind... bs) { return new Doc("u", "M", List.of(), List.of(new BindGroup(false, List.of(bs))), Map.of(), Map.of(), Map.of(), null); }
  static Doc lift(Doc d) { return new LambdaLiftPass().apply(new OptCtx(false, 4), d); }
  static Closure mainCl(Doc d) { return (Closure) ((BindGroup) d.bindings().get(0)).binds().get(0).rhs(); }
  static boolean flatBody(Doc d, String funKey) {
    return mainCl(d).body() instanceof LetE le && le.binds().size() == 1
        && le.body() instanceof App a && a.fun().key().equals(funKey) && a.args().size() == 1; }
  static boolean keepsLet(Doc d) { return mainCl(d).body() instanceof LetE le && le.body() instanceof LetE; }
  static Bind wrapBind(Ident w, Ident worker, List<Arg> call) {
    return new Bind(new Binder(w, List.of(L), false),
        fn(List.of(lid("cap")), List.of(new Binder(lid("y"), List.of(L), false)), new App(worker, call))); }
  public static void main(String[] a) {
    ImportDirectLowering.clearKnownForTests();
    check("p-span", site(gid("base", "GHC.List", "span"), 2, ty(O, O))); check("p-break", site(gid("base", "GHC.Internal.List", "break"), 2, ty(O, O)));
    check("p-partition", site(gid("base", "Data.List", "partition"), 2, ty(O, O))); check("p-map-insertLookupWithKey", site(gid("containers", "Data.Map.Strict", "insertLookupWithKey"), 5, ty(O, O, O, O, O)));
    check("p-intmap-insertLookupWithKey", site(gid("containers-0.8", "Data.IntMap.Strict", "insertLookupWithKey"), 4, ty(O, J, O, O)));
    check("p-set-disjoint", site(gid("containers", "Data.Set", "disjoint"), 3, ty(O, O, O))); check("p-set-fromAscList", site(gid("containers", "Data.Set", "fromAscList"), 2, ty(O, O)));
    check("r-span-partial", !site(gid("base", "GHC.List", "span"), 1, ty(O, O)) && !site(gid("base", "GHC.List", "span"), 3, ty(O, O, O)));
    check("r-helper-lane-drift", !site(gid("containers", "Data.IntMap.Strict", "insertLookupWithKey"), 4, ty(O, O, O, O))); check("r-lazy-map-helper", !site(gid("containers", "Data.Map", "insertLookupWithKey"), 5, ty(O, O, O, O, O))); check("r-user-unit-helper", !site(gid("userlib", "GHC.List", "span"), 2, ty(O, O)));
    var wk = gid("base", "GHC.Num", "wk"); var wrap = gid("base", "GHC.Num", "wrap");
    ImportDirectLowering.registerKnownCallee(wk, 2, List.of(Rep.WORD64, L), List.of("S", "S"));
    ImportDirectLowering.registerDoc(doc(wrapBind(wrap, wk, List.of(new VarArg(lid("cap")), new VarArg(lid("y"))))), "2.3-draft", Map.of()); var kc = ImportDirectLowering.knownCallee(wrap);
    check("p-relay-derived", kc != null && kc.arity() == 1 && List.of("S").equals(kc.strictness()) && kc.reps().equals(List.of(L)));
    check("p-relay-site", site(wrap, 1, ty(O))); check("r-relay-over", !site(wrap, 2, ty(O, O)) && !site(wrap, 0, ty()));
    var lz = gid("base", "GHC.Num", "lz"); var wrapL = gid("base", "GHC.Num", "wrapL");
    ImportDirectLowering.registerKnownCallee(lz, 2, List.of(Rep.WORD64, L), List.of("S", "L"));
    ImportDirectLowering.registerDoc(doc(wrapBind(wrapL, lz, List.of(new VarArg(lid("cap")), new VarArg(lid("y"))))), "2.3-draft", Map.of());
    check("r-relay-lazy-worker", ImportDirectLowering.knownCallee(wrapL) == null && !site(wrapL, 1, ty(O)));
    var wrapP = gid("base", "GHC.Num", "wrapP");
    ImportDirectLowering.registerDoc(doc(wrapBind(wrapP, wk, List.of(new VarArg(lid("y")), new VarArg(lid("cap"))))), "2.3-draft", Map.of());
    var kp = ImportDirectLowering.knownCallee(wrapP);
    check("r-relay-permuted", kp == null || kp.strictness() == null); check("r-nulls", ImportDirectLowering.strictHelper(null) == null && !site(null, 1, ty(O)) && !site(lid("l"), 1, ty(O)));
    check("regression-canonical-insert", site(gid("containers-0.8", "Data.Map.Strict", "insert"), 4, ty(O, O, O, O))); check("regression-unknown-handbuilt", !site(gid("userlib", "User.Mod", "go"), 1, ty(O)));
    var t3 = con("Tuple3"); var t2 = con("Tuple2"); var t4 = con("Tuple4"); var x = lid("x");
    Map<String, Constructor> m3 = Map.of(t3.key(), kc(t3, L, L, L));
    List<Arg> live3 = List.of(new VarArg(lid("a")), new VarArg(lid("b")), new VarArg(lid("c")));
    var d3 = cls(t3, live3, arms(x, 2), m3);
    check("p-tuple3-double-sinks", d3.outcome() == RegionEscapeLowering.Outcome.SINKABLE && d3.reason().equals("short-lived-region-sink"));
    var rw3 = RegionEscapeLowering.rewriteLet(new LetE(false, false, List.of(new Bind(b("x", L), new ConRhs("none", t3, live3, List.of()))), arms(x, 2)), m3, Set.of());
    check("p-tuple3-rewrite", rw3.binds().isEmpty() && rw3.body() instanceof CaseE ce && ce.alts().stream().filter(al -> al.rhs() instanceof ConE).count() == 2);
    var d2 = cls(t2, List.of(new VarArg(lid("a")), new VarArg(lid("b"))), arms(x, 2), Map.of(t2.key(), kc(t2, L, L)));
    check("regression-pair-sink", d2.outcome() == RegionEscapeLowering.Outcome.SINKABLE && d2.reason().equals("short-lived-pair-sink")); check("r-tuple3-triple", cls(t3, live3, arms(x, 3), m3).outcome() == RegionEscapeLowering.Outcome.ESCAPING); check("r-tuple3-call-arg", cls(t3, live3, new App(lid("f"), List.of(new VarArg(x))), m3).outcome() == RegionEscapeLowering.Outcome.ESCAPING);
    List<Arg> lits3 = List.of(new LitArg(lit("1")), new LitArg(lit("2")), new LitArg(lit("3")));
    check("r-tuple3-constant-double", cls(t3, lits3, arms(x, 2), m3).outcome() == RegionEscapeLowering.Outcome.ESCAPING);
    check("r-tuple4-double", cls(t4, List.of(new VarArg(lid("a")), new VarArg(lid("b")), new VarArg(lid("c")), new VarArg(lid("d"))), arms(x, 2), Map.of(t4.key(), kc(t4, L, L, L, L))).outcome() == RegionEscapeLowering.Outcome.ESCAPING);
    var just = new Ident("ghc-internal/GHC.Maybe/Just", "data", "ghc-internal", "GHC.Maybe", "d", "Just", null, -1);
    check("regression-just-double", cls(just, List.of(new VarArg(lid("a"))), arms(x, 2), Map.of(just.key(), kc(just, L))).outcome() == RegionEscapeLowering.Outcome.ESCAPING);
    var hB = new Bind(b("h", L), fn(List.of(), List.of(b("hy", L)), new App(lid("hy"), List.of())));
    var gBind = new Bind(b("g", L), fn(List.of(lid("h")), List.of(b("gx", L)), new App(lid("h"), List.of(new VarArg(lid("gx"))))));
    var inner = new LetE(false, false, List.of(gBind), new App(lid("g"), List.of(new VarArg(lid("av")))));
    var mainBind = new Bind(b("main", L), fn(List.of(), List.of(), new LetE(false, false, List.of(hB), inner)));
    check("p-forwarder-flattens", flatBody(lift(doc(mainBind)), lid("h").key()));
    var gSwap = new Bind(b("g", L), fn(List.of(lid("h")), List.of(b("gx", L), b("gy", L)), new App(lid("h"), List.of(new VarArg(lid("gy")), new VarArg(lid("gx"))))));
    var swapMain = new Bind(b("main", L), fn(List.of(), List.of(), new LetE(false, false, List.of(hB), new LetE(false, false, List.of(gSwap), new App(lid("g"), List.of(new VarArg(lid("av")), new VarArg(lid("bv"))))))));
    check("r-forwarder-permuted", keepsLet(lift(doc(swapMain)))); var gArity = new Bind(b("g", L), fn(List.of(lid("h")), List.of(b("gx", L)), new App(lid("h"), List.of(new VarArg(lid("gx")), new VarArg(lid("gx"))))));
    var arityMain = new Bind(b("main", L), fn(List.of(), List.of(), new LetE(false, false, List.of(hB), new LetE(false, false, List.of(gArity), new App(lid("g"), List.of(new VarArg(lid("av"))))))));
    check("r-forwarder-arity", keepsLet(lift(doc(arityMain)))); var dataMain = new Bind(b("main", L), fn(List.of(), List.of(), new LetE(false, false, List.of(hB), new LetE(false, false, List.of(gBind), new App(lid("use"), List.of(new VarArg(lid("g"))))))));
    check("r-forwarder-data-use", keepsLet(lift(doc(dataMain)))); var gSelf = new Bind(b("g", L), fn(List.of(), List.of(b("gx", L)), new App(lid("g"), List.of(new VarArg(lid("gx"))))));
    var selfMain = new Bind(b("main", L), fn(List.of(), List.of(), new LetE(false, false, List.of(gSelf), new App(lid("g"), List.of(new VarArg(lid("av")))))));
    check("r-forwarder-self", mainCl(lift(doc(selfMain))).body() instanceof LetE le && le.binds().size() == 1);
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''
def _run() -> str:
    if not (COMPILER / "ghcjvm/compiler/ImportDirectLowering.class").is_file():
        p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
    src = ROOT / ".build" / "test-javac-cache" / "w288e11-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W288E11Check.java"; f.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([f], classpath=[COMPILER, RTS])
    p = subprocess.run([shutil.which("java") or "java", "-cp", ":".join(str(q) for q in (classes, COMPILER, RTS)), "ghcjvm.compiler.W288E11Check"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    assert p.returncode == 0, p.stdout + p.stderr
    return p.stdout
class ImportLiftRegionTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_positive(self) -> None:
        for leg in ("p-span", "p-break", "p-partition", "p-map-insertLookupWithKey", "p-intmap-insertLookupWithKey", "p-set-disjoint", "p-set-fromAscList", "p-relay-derived", "p-relay-site", "p-tuple3-double-sinks", "p-tuple3-rewrite", "p-forwarder-flattens"):
            self.assertIn("ok w288e11: " + leg, self.out, leg)
    def test_negative(self) -> None:
        for leg in ("r-span-partial", "r-helper-lane-drift", "r-lazy-map-helper", "r-user-unit-helper", "r-relay-over", "r-relay-lazy-worker", "r-relay-permuted", "r-nulls", "r-tuple3-triple", "r-tuple3-call-arg", "r-tuple3-constant-double", "r-tuple4-double", "r-forwarder-permuted", "r-forwarder-arity", "r-forwarder-data-use", "r-forwarder-self"):
            self.assertIn("ok w288e11: " + leg, self.out, leg)
    def test_regression_and_loc(self) -> None:
        for leg in ("regression-canonical-insert", "regression-unknown-handbuilt", "regression-pair-sink", "regression-just-double"):
            self.assertIn("ok w288e11: " + leg, self.out, leg)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        base = ROOT / "jvm/compiler/src/ghcjvm/compiler"
        self.assertIn("short-lived-region-sink", (base / "RegionEscapeLowering.java").read_text())
        self.assertIn("tryFlattenForwarder", (base / "opt/LambdaLiftPass.java").read_text())
        self.assertIn("fileRelayWrapperCallees", (base / "ImportDirectLowering.java").read_text())
if __name__ == "__main__":
    unittest.main()
