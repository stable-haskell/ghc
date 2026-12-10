#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w278-s4a: fused Apply/Thunk/Fiber WHNF fast path.

The evaluated-thunk chase paid 2 polls + 2 acquire fences per hop
(``stateAcquire()`` + ``payload()``) and 3 headroom probes per entry. It
now reads the multiplexed slot once per hop (``Thunk.indirectPayloadOf``,
Note [W278 Single-Read Indirection Hop]) behind one fused probe
(``Fiber.indirectionHeadroom``, Note [W278 Fused Indirection Headroom
Probe]); ``payload()`` delegates to the same decode. Verdicts identical:
single acquire pairs with the release store (INV-RTS-004), torn/boxed
null refuses as before, fuel debit stays resolve-only, no safe point or
lock inside the chase (INV-STACK-001/002/003 preserved).
Regression: pre-fix paired-read/triple-probe shape fails structural +
FreqInlineSize<=325B legs. Positive (+): 1-hop and 2-hop chains resolve
to the exact Pap; peek debits no fuel. Negative (-): unevaluated,
black-holed, non-Pap payloads, checking fibers, starved headroom refuse.
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
APPLY, THUNK, FIBER = (ROOT / f"jvm/rts/src/ghcjvm/rts/{n}.java" for n in ("Apply", "Thunk", "Fiber"))
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
public final class W278FastPathCheck {
  private static final class DoneCode extends Code {
    private final Info self;
    DoneCode(String n) { self = Info.block(this, 0, Abi.FUNCTION, n, 0, 0, 0, 0); }
    @Override public int run(int l, Fiber f) { return Abi.DONE; }
    @Override public Info info(int l) { return self; }
  }
  private static Thunk claimed(Fiber f, String n) {
    Thunk t = Thunk.of0(Info.thunk(new DoneCode(n), 0, n));
    if (!t.tryClaimUnevaluated(f)) throw new AssertionError("claim");
    return t;
  }
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n);
    if (!b) throw new AssertionError(n);
  }
  public static void main(String[] a) {
    Info fun = Info.blockWithFormal(new DoneCode("f"), 0, Abi.FUNCTION, "f", 1, 0, 1, 0, 0);
    Pap pap = new Pap.W1(fun, 7L, 1);
    Fiber f = new Fiber(100000L, 100000, false);
    Thunk t1 = claimed(f, "t1"); t1.publish(pap);
    ok("w278.payload", t1.payload() == pap && t1.stateAcquire() == Thunk.INDIRECTION);
    long fu = f.fuel;
    ok("w278.peek", Apply.peekIndirectionPap(f, t1, 1, 2) == pap && f.fuel == fu);
    ok("w278.resolve", Apply.resolveIndirectionPap(f, t1, 1, 2) == pap && f.fuel == fu - 1);
    Fiber f2 = new Fiber(100000L, 100000, false);
    Thunk inner = claimed(f2, "in"), outer = claimed(f2, "out");
    outer.publish(inner); inner.publish(pap);
    long fu2 = f2.fuel;
    ok("w278.chain", Apply.peekIndirectionPap(f2, outer, 1, 2) == pap
        && Apply.resolveIndirectionPap(f2, outer, 1, 2) == pap && f2.fuel == fu2 - 2);
    Fiber f3 = new Fiber(100000L, 100000, false);
    Thunk uneval = Thunk.of0(Info.thunk(new DoneCode("u"), 0, "u"));
    Thunk bh = claimed(f3, "bh");
    Thunk str = claimed(f3, "s"); str.publish("payload");
    ok("w278.neg-uneval", Apply.resolveIndirectionPap(f3, uneval, 1, 2) == null
        && Apply.peekIndirectionPap(f3, uneval, 1, 2) == null && uneval.payload() == null);
    ok("w278.neg-blackhole", Apply.resolveIndirectionPap(f3, bh, 1, 2) == null && bh.payload() == null);
    ok("w278.neg-nonpap", Apply.resolveIndirectionPap(f3, str, 1, 2) == null
        && Apply.peekIndirectionPap(f3, str, 1, 2) == null);
    Fiber fc = new Fiber(100000L, 100000, true), fs = new Fiber(100000L, 64, false);
    ok("w278.neg-checking", Apply.resolveIndirectionPap(fc, t1, 1, 2) == null);
    ok("w278.neg-headroom", Apply.resolveIndirectionPap(fs, t1, 100000, 2) == null
        && Apply.peekIndirectionPap(fs, t1, 1, 100000) == null
        && fc.fuel == 100000L && fs.fuel == 100000L);
    System.out.println("w278 all cases passed");
  }
}
"""

def _sizes() -> dict[str, int]:
    out = subprocess.run(["javap", "-c", "-p", "-cp", str(RTS_CP), "ghcjvm.rts.Apply",
                          "ghcjvm.rts.Thunk", "ghcjvm.rts.Fiber"],
                         capture_output=True, text=True, timeout=120).stdout
    sizes: dict[str, int] = {}
    cur = None
    for line in out.splitlines():
        s = line.strip()
        if not line[:1].isspace():  # class header resets the current method
            cur = None
        elif s and s[0].isdigit() and ":" in s and cur:
            sizes[cur] = max(sizes[cur], int(s.split(":", 1)[0]))
        elif s.endswith(";") and "(" in s and not s[0].isdigit():
            cur = s.split("(", 1)[0].split()[-1]
            sizes.setdefault(cur, 0)
    return sizes

class W278Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS_CP / "ghcjvm/rts/Apply.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w278-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W278FastPathCheck.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])

    def test_regression_shape(self) -> None:
        a, t, fb = (p.read_text(encoding="utf-8") for p in (APPLY, THUNK, FIBER))
        self.assertIn("static Object indirectPayloadOf(Thunk t)", t)
        self.assertIn("Note [W278 Single-Read Indirection Hop]", t)
        self.assertIn("boolean indirectionHeadroom(int wNeed, int rNeed)", fb)
        self.assertIn("Note [W278 Fused Indirection Headroom Probe]", fb)
        self.assertEqual(a.count("Thunk.indirectPayloadOf("), 2)
        self.assertEqual(a.count("f.indirectionHeadroom("), 2)
        self.assertNotIn("t.stateAcquire() != Thunk.INDIRECTION", a)
        self.assertNotIn("currentSegmentHasRoom(wNeed, rNeed)", a)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_regression_bytecode(self) -> None:
        sizes = _sizes()
        for n in ("resolveIndirectionPap", "peekIndirectionPap", "indirectPayloadOf", "indirectionHeadroom", "payload"):
            self.assertIn(n, sizes); self.assertLessEqual(sizes[n], 325, n)

    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}", "ghcjvm.rts.W278FastPathCheck"],
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok w278.payload", "ok w278.resolve", "ok w278.chain", "ok w278.neg-uneval",
                  "ok w278.neg-blackhole", "ok w278.neg-nonpap", "ok w278.neg-checking",
                  "ok w278.neg-headroom", "w278 all cases passed"):
            self.assertIn(m, p.stdout)

if __name__ == "__main__":
    unittest.main()
