#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w285-s5a: flattened apply/WHNF hot paths.
Pre-fix: final 84B unwrapWhnfOrNull carried both scalar-marker arms;
applyWord/Ref duplicated Thunk+asPap tail (55-61B), apply1W/1R again;
nine PIC guards + four exact guards duplicated tails (39-42B). Fix:
[W285 Flattened WHNF Peek] base <35B + ThunkW1/PrimResult virtual
overrides (one slotAcquire pairing release store, INV-RTS-004);
[W285 Flattened Monomorphic Apply Entries] Pap-first + cold twin;
[W285 Flattened PIC Guards] one testShape/testExactPap tail + cold
guardInfoPap. Regression: pre-fix shapes fail structural + <35B legs.
Positive: Pap word/ref apply, delegate, cold-twin fuel debit, settled
base/W1/Prim WHNF peeks, PIC+exact guards, thunk peek no-debit.
Negative: unevaluated/blackhole refusal fuel intact, wrong class/
arity/null exact guards, non-function apply FAULT, checking refuse.
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
RTS_CP, BC = ROOT / ".build/jvm/rts", ROOT / ".build/deps/bcprov-jdk18on-1.83.jar"
SRC = {n: ROOT / f"jvm/rts/src/ghcjvm/rts/{n}.java" for n in ("Thunk", "Apply", "ApplyBootstrap")}
JAVA = r"""package ghcjvm.rts;
public final class W285Check {
  private static final class DoneCode extends Code {
    private final Info self;
    DoneCode(String n) { self = Info.block(this, 0, Abi.FUNCTION, n, 0, 0, 0, 0); }
    @Override public int run(int l, Fiber f) { return Abi.DONE; }
    @Override public Info info(int l) { return self; }
  }
  private static Thunk claimed(Fiber f, String n) {
    Thunk t = Thunk.of0(Info.thunk(new DoneCode(n), 0, n));
    if (!t.tryClaimUnevaluated(f)) throw new AssertionError("claim"); return t; }
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n); if (!b) throw new AssertionError(n); }
  public static void main(String[] a) {
    Info fun8 = Info.blockWithFormal(new DoneCode("f8"), 0, Abi.FUNCTION, "f8", 0, 0, 8, 0, 0);
    Info funR = Info.blockWithFormal(new DoneCode("fr"), 0, Abi.FUNCTION, "fr", 0, 1, 2, 0, 0);
    Info box = Info.constructor("Int", 0, new byte[] {Abi.REP_INT});
    Pap pap = new Pap.W1(fun8, 7L, 4); Fiber f = new Fiber(100000L, 100000, false);
    ok("w285.applyWordPap", Apply.applyWord(f, pap, 9L) == Abi.RETURN && f.r[0] instanceof Pap g
        && Apply.wordAt(g, 0) == 7L && Apply.wordAt(g, 1) == 9L && g.arityLeft == 3);
    ok("w285.apply1W", Apply.apply1W(f, new Pap.W1(fun8, 1L, 4), 2L) == Abi.RETURN
        && f.r[0] instanceof Pap g2 && Apply.wordAt(g2, 1) == 2L && g2.arityLeft == 3);
    ok("w285.applyRefPap", Apply.applyRef(f, new Pap.C0(funR, 1), "arg") == Abi.CONTINUE
        && f.next == funR && "arg".equals(f.r[0]));
    Thunk tp = claimed(f, "tp"); tp.publish(pap); long fu = f.fuel;
    ok("w285.applyWordThunk", Apply.applyWord(f, tp, 5L) == Abi.RETURN && f.fuel == fu - 1
        && f.r[0] instanceof Pap g3 && Apply.wordAt(g3, 1) == 5L);
    ok("w285.whngBase", tp.unwrapWhnfOrNull() == pap && Thunk.unwrapWhnf(tp) == pap
        && Thunk.unwrapWhnf(pap) == pap && tp.payloadIfIndirect() == pap);
    Thunk.ThunkW1 w1 = Thunk.ThunkW1.ofW1(Info.thunk(new DoneCode("w1t"), 0, "w1t"), box);
    if (!w1.tryClaimUnevaluated(f)) throw new AssertionError("w1claim");
    w1.updateW1(42L); Thunk w1t = w1;
    ok("w285.whnfW1", w1t.unwrapWhnfOrNull() instanceof Con.W1 cw && cw.w0 == 42L
        && Thunk.unwrapWhnf(w1t) instanceof Con.W1);
    Info pi = Info.thunk(new DoneCode("prt"), 0, "prt").withPrimResult(box, Info.BOX_CON_W1);
    Thunk.PrimResult pr = Thunk.PrimResult.of(pi);
    if (!pr.tryClaimUnevaluated(f)) throw new AssertionError("prclaim");
    pr.updatePrim(7L); Thunk prt = pr;
    ok("w285.whnfPrim", prt.unwrapWhnfOrNull() instanceof Con.W1 cp && cp.w0 == 7L);
    ok("w285.guards", ApplyBootstrap.testWord(f, pap, 9L, fun8, 1, 0)
        && ApplyBootstrap.testRef(f, new Pap.R1(funR, "c", 3), "x", funR, 0, 1)
        && ApplyBootstrap.testExactWord(f, pap, 9L, Pap.W1.class, fun8, 4)
        && ApplyBootstrap.testExactVoid(f, pap, Pap.W1.class, fun8, 4));
    long fu2 = f.fuel;
    ok("w285.peekNoDebit", ApplyBootstrap.testWord(f, tp, 9L, fun8, 1, 0) && f.fuel == fu2);
    Thunk tu = Thunk.of0(Info.thunk(new DoneCode("tu"), 0, "tu")), tbh = claimed(f, "tbh");
    Thunk w1u = Thunk.ThunkW1.ofW1(Info.thunk(new DoneCode("w1u"), 0, "w1u"), box);
    long fu3 = f.fuel;
    ok("w285.negPeeks", tu.unwrapWhnfOrNull() == null && tbh.unwrapWhnfOrNull() == null
        && w1u.unwrapWhnfOrNull() == null && f.fuel == fu3);
    ok("w285.negGuards", !ApplyBootstrap.testWord(f, tu, 9L, fun8, 1, 0)
        && !ApplyBootstrap.testExactWord(f, pap, 9L, Pap.W2.class, fun8, 4)
        && !ApplyBootstrap.testExactWord(f, pap, 9L, Pap.W1.class, fun8, 9)
        && !ApplyBootstrap.testExactVoid(f, null, Pap.W1.class, fun8, 4) && f.fuel == fu3);
    ok("w285.negFault", Apply.applyWord(f, new Con.W1(box, 42L), 1L) == Abi.FAULT
        && Apply.peekIndirectionPap(f, tu, 1, 2) == null && f.fuel == fu3);
    Fiber fc = new Fiber(100000L, 100000, true);
    ok("w285.negChecking", Apply.peekIndirectionPap(fc, tp, 1, 2) == null
        && Apply.resolveIndirectionPap(fc, tp, 1, 2) == null);
    System.out.println("w285 all cases passed");
  }
}
"""
def _sizes(cls: str) -> dict[str, int]:
    out = subprocess.run(["javap", "-c", "-p", "-cp", str(RTS_CP), cls],
                         capture_output=True, text=True, timeout=120).stdout
    sizes: dict[str, int] = {}; cur = None
    for line in out.splitlines():
        s = line.strip()
        if not line[:1].isspace(): cur = None
        elif s and s[0].isdigit() and ":" in s and cur: sizes[cur] = max(sizes[cur], int(s.split(":", 1)[0]))
        elif s.endswith(";") and "(" in s and not s[0].isdigit():
            cur = s.split("(", 1)[0].split()[-1]; sizes.setdefault(cur, 0)
    return sizes
class W285Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS_CP / "ghcjvm/rts/Apply.class").is_file():
            raise unittest.SkipTest("RTS classes absent; run javac RTS build first")
        cls.tmp = tempfile.TemporaryDirectory(prefix="w285-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W285Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP, BC])
    def test_regression_shape(self) -> None:
        t, a, b = (SRC[n].read_text(encoding="utf-8") for n in ("Thunk", "Apply", "ApplyBootstrap"))
        self.assertIn("Note [W285 Flattened WHNF Peek]", t)
        self.assertNotIn("public final Object unwrapWhnfOrNull()", t)
        self.assertEqual(t.count("public Object unwrapWhnfOrNull()"), 3)
        self.assertIn("Note [W285 Flattened Monomorphic Apply Entries]", a)
        self.assertEqual(a.count("private static int applyWordCold"), 1)
        self.assertEqual(a.count("private static int applyRefCold"), 1)
        self.assertIn("Note [W285 Flattened PIC Guards]", b)
        self.assertEqual(b.count("private static boolean testShape("), 1)
        self.assertEqual(b.count("private static Pap guardInfoPap"), 1)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_regression_bytecode(self) -> None:
        hot = {"ghcjvm.rts.Thunk": ("unwrapWhnfOrNull", "unwrapWhnf"),
               "ghcjvm.rts.Apply": ("applyWord", "applyRef", "apply1W", "apply1R"),
               "ghcjvm.rts.ApplyBootstrap": ("testVoid", "testRef", "testWord", "testRR", "testRW",
                   "testWR", "testWW", "testRV", "testWV", "testExactVoid", "testExactRef", "testExactWord")}
        for cls, names in hot.items():
            sizes = _sizes(cls)
            for n in names:
                self.assertIn(n, sizes, cls); self.assertLessEqual(sizes[n], 35, f"{cls}.{n}={sizes[n]}")
    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-Xverify:all", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}{os.pathsep}{BC}",
                            "ghcjvm.rts.W285Check"], capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok w285.applyWordPap", "ok w285.apply1W", "ok w285.applyRefPap", "ok w285.applyWordThunk",
                  "ok w285.whngBase", "ok w285.whnfW1", "ok w285.whnfPrim", "ok w285.guards",
                  "ok w285.peekNoDebit", "ok w285.negPeeks", "ok w285.negGuards", "ok w285.negFault",
                  "ok w285.negChecking", "w285 all cases passed"):
            self.assertIn(m, p.stdout)
if __name__ == "__main__":
    unittest.main()
