#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w284-s4b): strict-helper $direct + short-lived pairs.

Regression: hand-built callers to strict boot/container helpers outside the
canonical combinator table (Map.Strict insertWith/singleton/keys, IntMap
insertWith/empty, Set subsetOf, GHC.List takeWhile) minted no $direct site,
and a live-field pair escaping twice as a whole value classified ESCAPING
(multi-escape) although tail occurrences are mutually exclusive per path.
Positive: saturated lane-exact strict-helper sites link direct; pair
double-tail-escape sinks (SINKABLE, bind dropped, ConE per arm).
Negative: partial/oversaturated/lane-mismatched sites, lazy Data.Map,
same-named user-unit helpers, unknown names, null/local callees, triple
escapes, call-arg escapes, constant pairs, unfoldable scrutinees and
non-pair multi-escapes all fail closed. Regression: canonical insert and
Just double-escape/single-escape verdicts unchanged."""
from __future__ import annotations
import shutil, subprocess, sys, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT))
from tests.foundation._jvm_test_cache import cached_javac, find_banned_git_log_s  # noqa: E402
COMPILER = ROOT / ".build" / "jvm" / "compiler"; RTS = ROOT / ".build" / "jvm" / "rts"
JAVA = r'''
package ghcjvm.compiler;
import ghcjvm.compiler.Jstg.*;
import java.lang.constant.*;
import java.util.*;
public final class W284S4bCheck {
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
  static RegionEscapeLowering.Decision cls(Ident c, List<Arg> args, Expr body, Map<String, Constructor> m) {
    return RegionEscapeLowering.classifyLetCon(new Bind(b("x", Rep.LIFTED), new ConRhs("none", c, args, List.of())), List.of(), body, m); }
  static Expr arms(Ident x, int escapes) {
    List<Alt> alts = new ArrayList<>();
    for (int i = 0; i < escapes; i++) alts.add(new Alt("lit", null, lit("" + i), List.of(), new App(x, List.of())));
    alts.add(new Alt("default", null, null, List.of(), new App(lid("f"), List.of())));
    return new CaseE(new App(lid("c"), List.of()), b("cb", Rep.INT), new AltType("prim", 0, null, Rep.INT), alts); }
  static final Rep L = Rep.LIFTED;
  static void check(List<String> bad, String leg, boolean ok) { if (ok) { System.out.println("ok w284s4b: " + leg); } else { bad.add(leg); } }
  public static void main(String[] a) {
    List<String> bad = new ArrayList<>();
    ImportDirectLowering.clearKnownForTests();
    Ident mIW = gid("containers-0.8", "Data.Map.Strict", "insertWith");
    check(bad, "p-map-insertWith", site(mIW, 5, ty(O, O, O, O, O)));
    check(bad, "p-map-singleton", site(gid("containers", "Data.Map.Strict", "singleton"), 3, ty(O, O, O)));
    check(bad, "p-map-keys", site(gid("containers-0.8", "Data.Map.Strict", "keys"), 1, ty(O)));
    check(bad, "p-intmap-insertWith", site(gid("containers", "Data.IntMap.Strict", "insertWith"), 4, ty(O, J, O, O)));
    check(bad, "p-intmap-empty", site(gid("containers-0.8", "Data.IntMap.Strict", "empty"), 0, ty()));
    check(bad, "p-set-subsetOf", site(gid("containers", "Data.Set", "subsetOf"), 3, ty(O, O, O)));
    check(bad, "p-list-takeWhile", site(gid("base", "GHC.Internal.List", "takeWhile"), 2, ty(O, O)));
    check(bad, "r-map-insertWith-partial", !site(mIW, 4, ty(O, O, O, O, O)) && !site(mIW, 6, ty(O, O, O, O, O)));
    check(bad, "r-intmap-lane-mismatch", !site(gid("containers", "Data.IntMap.Strict", "insertWith"), 4, ty(O, O, O, O)));
    check(bad, "r-lazy-map-excluded", !site(gid("containers", "Data.Map", "insertWith"), 5, ty(O, O, O, O, O)));
    check(bad, "r-user-unit-same-name", !site(gid("userlib", "Data.Map.Strict", "insertWith"), 5, ty(O, O, O, O, O)));
    check(bad, "r-unknown-strict-name", !site(gid("containers", "Data.Map.Strict", "frobnicate"), 1, ty(O)));
    check(bad, "r-empty-arity", !site(gid("containers", "Data.Set", "empty"), 1, ty(O)));
    boolean nulls = ImportDirectLowering.strictHelper(null) == null && !site(null, 1, ty(O))
        && !site(lid("local"), 1, ty(O)) && ImportDirectLowering.strictHelper(lid("x")) == null;
    check(bad, "r-nulls", nulls);
    check(bad, "regression-canonical-insert", site(gid("containers-0.8", "Data.Map.Strict", "insert"), 4, ty(O, O, O, O)));
    check(bad, "regression-unknown-handbuilt", !site(gid("userlib", "User.Mod", "go"), 1, ty(O)));
    Ident pair = con("Tuple2"), x = lid("x");
    Map<String, Constructor> pm = Map.of(pair.key(), kc(pair, L, L));
    List<Arg> live = List.of(new VarArg(lid("a")), new VarArg(lid("b")));
    var dPair = cls(pair, live, arms(x, 2), pm);
    check(bad, "p-pair-double-escape-sinks", dPair.outcome() == RegionEscapeLowering.Outcome.SINKABLE && dPair.reason().equals("short-lived-pair-sink"));
    check(bad, "regression-pair-single-sinks", cls(pair, live, arms(x, 1), pm).outcome() == RegionEscapeLowering.Outcome.SINKABLE);
    Bind pb = new Bind(b("x", L), new ConRhs("none", pair, live, List.of()));
    LetE let = new LetE(false, false, List.of(pb), arms(x, 2));
    LetE rw = RegionEscapeLowering.rewriteLet(let, pm, Set.of());
    check(bad, "p-pair-rewrite-drops-bind", rw.binds().isEmpty() && rw.body() instanceof CaseE ce
        && ce.alts().stream().filter(al -> al.rhs() instanceof ConE).count() == 2);
    check(bad, "r-pair-triple-escape", cls(pair, live, arms(x, 3), pm).outcome() == RegionEscapeLowering.Outcome.ESCAPING);
    check(bad, "r-pair-call-arg", cls(pair, live, new App(lid("f"), List.of(new VarArg(x))), pm).outcome() == RegionEscapeLowering.Outcome.ESCAPING);
    List<Arg> lits = List.of(new LitArg(lit("1")), new LitArg(lit("2")));
    check(bad, "r-pair-constant-double", cls(pair, lits, arms(x, 2), pm).outcome() == RegionEscapeLowering.Outcome.ESCAPING);
    Ident just = new Ident("ghc-internal/GHC.Maybe/Just", "data", "ghc-internal", "GHC.Maybe", "d", "Just", null, -1);
    Map<String, Constructor> jm = Map.of(just.key(), kc(just, L));
    check(bad, "r-nonpair-double-escape", cls(just, List.of(new VarArg(lid("a"))), arms(x, 2), jm).outcome() == RegionEscapeLowering.Outcome.ESCAPING);
    Ident other = con("Other");
    Expr unfold = new CaseE(new App(x, List.of()), b("ds", L), new AltType("alg", 0, null, L),
        List.of(new Alt("data", other, null, List.of(b("q", L)), arms(x, 2))));
    check(bad, "r-pair-unfoldable-scrut", cls(pair, live, unfold, pm).outcome() == RegionEscapeLowering.Outcome.ESCAPING);
    if (!bad.isEmpty()) { System.out.println("failed: " + bad); System.exit(1); }
  }
}
'''
def _run() -> str:
    if not (COMPILER / "ghcjvm/compiler/ImportDirectLowering.class").is_file():
        p = subprocess.run(["make", "compiler-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
        assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
    src = ROOT / ".build" / "test-javac-cache" / "w284s4b-src"; src.mkdir(parents=True, exist_ok=True)
    f = src / "W284S4bCheck.java"; f.write_text(JAVA, encoding="utf-8")
    classes = cached_javac([f], classpath=[COMPILER, RTS])
    p = subprocess.run([shutil.which("java") or "java", "-cp", ":".join(str(q) for q in (classes, COMPILER, RTS)), "ghcjvm.compiler.W284S4bCheck"], capture_output=True, text=True, timeout=120, cwd=str(ROOT))
    assert p.returncode == 0, p.stdout + p.stderr
    return p.stdout
class StrictPairTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.out = _run()
    def test_positive(self) -> None:
        for leg in ("p-map-insertWith", "p-map-singleton", "p-map-keys", "p-intmap-insertWith", "p-intmap-empty", "p-set-subsetOf", "p-list-takeWhile", "p-pair-double-escape-sinks", "p-pair-rewrite-drops-bind"):
            self.assertIn("ok w284s4b: " + leg, self.out, leg)
    def test_negative(self) -> None:
        for leg in ("r-map-insertWith-partial", "r-intmap-lane-mismatch", "r-lazy-map-excluded", "r-user-unit-same-name", "r-unknown-strict-name", "r-empty-arity", "r-nulls", "r-pair-triple-escape", "r-pair-call-arg", "r-pair-constant-double", "r-nonpair-double-escape", "r-pair-unfoldable-scrut"):
            self.assertIn("ok w284s4b: " + leg, self.out, leg)
    def test_regression_and_loc(self) -> None:
        for leg in ("regression-canonical-insert", "regression-unknown-handbuilt", "regression-pair-single-sinks"):
            self.assertIn("ok w284s4b: " + leg, self.out, leg)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        base = ROOT / "jvm/compiler/src/ghcjvm/compiler"
        self.assertIn("strictHelper", (base / "ImportDirectLowering.java").read_text())
        self.assertIn("short-lived-pair-sink", (base / "RegionEscapeLowering.java").read_text())
if __name__ == "__main__":
    unittest.main()
