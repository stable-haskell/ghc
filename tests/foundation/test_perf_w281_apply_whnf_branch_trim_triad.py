#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w281-s4b: Apply ap*/Thunk WHNF branch trim.

Pre-fix: resolve/peekIndirectionPap looped indirectPayloadOf (poll +
acquire + sentinel/Fiber/blackhole decode per hop); applyRefVoid/
applyWordVoid duplicated saturation guards inline (223B/239B). Fix:
Note [W281 Poll-Hoisted Pap Chase] polls once per chase (plain fast
lane, one getAcquire per hop otherwise, W44 discipline) with a
monomorphic Pap/Thunk first test; Apply delegates both peeks (fuel
debit only on Pap hit, peek never debits) and outlines the void-shape
guards. Slot stays the single multiplexed word pairing the release
store (INV-RTS-004); stack stays explicit (INV-STACK-001/002/003).
Regression: pre-fix shapes fail structural + <=210B legs. Positive (+):
1/2-hop resolve, peek no-debit, applyWord, saturated void Pap+Info.
Negative (-): unevaluated/black-holed/settled-Con/checking refusals
keep fuel; arity-3 void drains-in-place (RETURN, arityLeft 1).
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
APPLY = ROOT / "jvm/rts/src/ghcjvm/rts/Apply.java"; THUNK = ROOT / "jvm/rts/src/ghcjvm/rts/Thunk.java"
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
public final class W281Check {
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
    Info funW = Info.blockWithFormal(new DoneCode("fw"), 0, Abi.FUNCTION, "fw", 1, 0, 2, 0, 0);
    Con con = new Con.W1(Info.constructor("C", 0, new byte[] {Abi.REP_INT}), 42L);
    Pap pap = new Pap.W1(fun8, 7L, 4);
    Fiber f = new Fiber(100000L, 100000, false);
    Thunk tp = claimed(f, "tp"); tp.publish(pap);
    ok("w281.slot-pairing", tp.payload() == pap && tp.stateAcquire() == Thunk.INDIRECTION);
    long fu = f.fuel;
    ok("w281.resolve1", Apply.resolveIndirectionPap(f, tp, 1, 2) == pap && f.fuel == fu - 1);
    ok("w281.peek-nodebit", Apply.peekIndirectionPap(f, tp, 1, 2) == pap && f.fuel == fu - 1);
    ok("w281.applyWord", Apply.applyWord(f, tp, 9L) == Abi.RETURN && f.r[0] instanceof Pap grown
        && Apply.wordAt(grown, 0) == 7L && Apply.wordAt(grown, 1) == 9L && grown.arityLeft == 3);
    Thunk tIn = Thunk.of0(Info.thunk(new DoneCode("tin"), 0, "tin"));
    Thunk tOut = claimed(f, "tout"); tOut.publish(tIn);
    if (!tIn.tryClaimUnevaluated(f)) throw new AssertionError("claim-in");
    tIn.publish(pap);
    long fu2 = f.fuel;
    ok("w281.resolve2hop", Apply.resolveIndirectionPap(f, tOut, 1, 2) == pap && f.fuel == fu2 - 2);
    ok("w281.refVoidPap", Apply.applyRefVoid(f, new Pap.C0(funR, 2), "arg") == Abi.CONTINUE
        && f.next == funR && "arg".equals(f.r[0]) && f.directDepth == 0);
    ok("w281.refVoidInfo", Apply.applyRefVoid(f, funR, "arg") == Abi.CONTINUE && f.next == funR
        && "arg".equals(f.r[0]) && f.directDepth == 0);
    ok("w281.wordVoidPap", Apply.applyWordVoid(f, new Pap.C0(funW, 2), 9L) == Abi.CONTINUE
        && f.next == funW && f.w[0] == 9L && f.directDepth == 0);
    Thunk tu = Thunk.of0(Info.thunk(new DoneCode("tu"), 0, "tu"));
    Thunk tbh = claimed(f, "tbh");
    Thunk tcon = claimed(f, "tcon"); tcon.publish(con);
    long fu3 = f.fuel;
    ok("w281.neg-refusals", Apply.resolveIndirectionPap(f, tu, 1, 2) == null
        && Apply.resolveIndirectionPap(f, tbh, 1, 2) == null
        && Apply.resolveIndirectionPap(f, tcon, 1, 2) == null && f.fuel == fu3
        && Apply.peekIndirectionPap(f, tu, 1, 2) == null && f.fuel == fu3);
    Fiber fc = new Fiber(100000L, 100000, true);
    ok("w281.neg-checking", Apply.resolveIndirectionPap(fc, tp, 1, 2) == null
        && Apply.peekIndirectionPap(fc, tp, 1, 2) == null);
    Fiber fn = new Fiber(100000L, 100000, false);
    ok("w281.neg-arity3", Apply.applyRefVoid(fn, new Pap.C0(funR, 3), "x") == Abi.RETURN
        && fn.stackDepthRefs() == 0 && fn.r[0] instanceof Pap g && Apply.refAt(g, 0) == "x"
        && g.arityLeft == 1 && fn.directDepth == 0);
    System.out.println("w281 all cases passed");
  }
}
"""

def _sizes() -> dict[str, int]:
    out = subprocess.run(["javap", "-c", "-p", "-cp", str(RTS_CP), "ghcjvm.rts.Apply",
                          "ghcjvm.rts.Thunk", "ghcjvm.rts.Fiber", "ghcjvm.rts.Stack"],
                         capture_output=True, text=True, timeout=120).stdout
    sizes: dict[str, int] = {}
    cur = None
    for line in out.splitlines():
        s = line.strip()
        if not line[:1].isspace():
            cur = None
        elif s and s[0].isdigit() and ":" in s and cur:
            sizes[cur] = max(sizes[cur], int(s.split(":", 1)[0]))
        elif s.endswith(";") and "(" in s and not s[0].isdigit():
            cur = s.split("(", 1)[0].split()[-1]
            sizes.setdefault(cur, 0)
    return sizes

HOT = ("applyWord", "applyRef", "apply1W", "apply1R", "applyRR", "applyWW",
       "resolveIndirectionPap", "peekIndirectionPap", "unwrapWhnfOrNull", "unwrapIfCon")

class W281Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS_CP / "ghcjvm/rts/Apply.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w281-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W281Check.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])

    def test_regression_shape(self) -> None:
        a, t = APPLY.read_text(encoding="utf-8"), THUNK.read_text(encoding="utf-8")
        self.assertTrue("Note [W281 Poll-Hoisted Pap Chase]" in t, "w281 note")
        self.assertEqual(t.count("chasePapPayload(Thunk thunk"), 1)
        self.assertTrue("Thunk.chasePapPayload(thunk, f, true" in a, "resolve delegates")
        self.assertTrue("Thunk.chasePapPayload(thunk, f, false" in a, "peek delegates")
        self.assertNotIn("indirectPayloadOf(cur)", a)
        self.assertEqual(a.count("fitsRefVoidShape(f,"), 2)
        self.assertEqual(a.count("fitsWordVoidShape(f,"), 2)
        self.assertEqual(a.count("private static boolean fitsRefVoidShape"), 1); self.assertEqual(a.count("private static boolean fitsWordVoidShape"), 1)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_regression_bytecode(self) -> None:
        sizes = _sizes()
        for n in HOT:
            self.assertIn(n, sizes); self.assertLessEqual(sizes[n], 260, n)
        self.assertLessEqual(sizes["applyRefVoid"], 210)
        self.assertLessEqual(sizes["applyWordVoid"], 210)
        self.assertLessEqual(sizes["chasePapPayload"], 260)

    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-Xverify:all", "-Dghcjvm.fastRuntime=true", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}",
                            "ghcjvm.rts.W281Check"], capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok w281.slot-pairing", "ok w281.resolve1", "ok w281.peek-nodebit", "ok w281.applyWord",
                  "ok w281.resolve2hop", "ok w281.refVoidPap", "ok w281.refVoidInfo", "ok w281.wordVoidPap",
                  "ok w281.neg-refusals", "ok w281.neg-checking", "ok w281.neg-arity3", "w281 all cases passed"):
            self.assertIn(m, p.stdout)

if __name__ == "__main__": unittest.main()
