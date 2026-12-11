#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w279-s4a: fused Stack push/pop frame fast-paths.

Apply's thunk paths paid two calls per frame (pushR/pushW + pushContinuation,
each reloading rsp/rhw) and two popR calls (each nulling + causal-truncate
guard) per drained frame. Fiber now offers fused pushWordFrame /
pushRefFrame / popWordFrame / popRefFrame (Stack defaults, Fiber overrides):
one rsp/rhw update, one framesPushed increment, one truncate, checking-mode
special-frame refusal before any mutation. Semantics identical to the paired
sequence (INV-STACK-001/002/003); no VarHandle touched (INV-RTS-004 intact,
hence no JCStress surface change). Regression: pre-fix shape lacks the fused
methods. Positive (+): fused round-trips and applyRR thunk-frame drain.
Negative (-): checking fiber refuses special frames with zero mutation.
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
STACK, FIBER, APPLY = (ROOT / f"jvm/rts/src/ghcjvm/rts/{n}.java" for n in ("Stack", "Fiber", "Apply"))
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
public final class W279StackCheck {
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n);
    if (!b) throw new AssertionError(n);
  }
  public static void main(String[] a) {
    Fiber f = new Fiber(100000L, 100000, false);
    ok("w279.reserve", f.reserve(1, 2));
    f.pushRefFrame("arg", ApplyFrame.ref());
    ok("w279.push-ref", f.depthRefs() == 2 && f.depthWords() == 0 && f.topInfo() == ApplyFrame.ref());
    f.pushWordFrame(42L, ApplyFrame.word());
    ok("w279.push-word", f.depthRefs() == 3 && f.depthWords() == 1 && f.popWordFrame() == 42L
        && f.depthRefs() == 2 && f.depthWords() == 0);
    ok("w279.pop-ref", "arg".equals(f.popRefFrame()) && f.depthRefs() == 0);
    // Apply thunk path: applyRR on an unevaluated thunk pushes both frames fused.
    DoneCode dc = new DoneCode();
    Thunk t = Thunk.of0(Info.thunk(dc, 0, "t"));
    ok("w279.applyrr-reserve", f.reserve(0, 4));
    int st = Apply.applyRR(f, t, "a0", "a1");
    ok("w279.applyrr-enter", st == Abi.ENTER && f.r[0] == t && f.depthRefs() == 4);
    ok("w279.applyrr-drain", "a0".equals(f.popRefFrame()) && "a1".equals(f.popRefFrame())
        && f.depthRefs() == 0);
    // Negative: checking fiber refuses a special frame fused, mutating nothing.
    Fiber fc = new Fiber(100000L, 100000, true);
    fc.reserve(1, 2);
    boolean threw = false;
    try { fc.pushRefFrame("x", ThunkUpdate.frame()); } catch (IllegalStateException e) { threw = true; }
    ok("w279.neg-ref-special", threw && fc.depthRefs() == 0 && fc.depthWords() == 0);
    threw = false;
    try { fc.pushWordFrame(1L, ThunkUpdate.frame()); } catch (IllegalStateException e) { threw = true; }
    ok("w279.neg-word-special", threw && fc.depthRefs() == 0 && fc.depthWords() == 0);
    System.out.println("w279 all cases passed");
  }
  private static final class DoneCode extends Code {
    private final Info self;
    DoneCode() { self = Info.block(this, 0, Abi.FUNCTION, "t", 0, 0, 0, 0); }
    @Override public int run(int l, Fiber f) { return Abi.DONE; }
    @Override public Info info(int l) { return self; }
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
        if not line[:1].isspace():
            cur = None
        elif s and s[0].isdigit() and ":" in s and cur:
            sizes[cur] = max(sizes[cur], int(s.split(":", 1)[0]))
        elif s.endswith(";") and "(" in s and not s[0].isdigit():
            cur = s.split("(", 1)[0].split()[-1]; sizes.setdefault(cur, 0)
    return sizes
class W279Test(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if not (RTS_CP / "ghcjvm/rts/Apply.class").is_file():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT), capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w279-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W279StackCheck.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])
    def test_regression_shape(self) -> None:
        st, fb, ap = (p.read_text(encoding="utf-8") for p in (STACK, FIBER, APPLY))
        for n in ("pushWordFrame", "pushRefFrame", "popWordFrame", "popRefFrame"):
            self.assertIn(n, st); self.assertIn(n, fb)
        self.assertEqual(ap.count("f.pushRefFrame("), 9)
        self.assertEqual(ap.count("f.pushWordFrame("), 9)
        self.assertEqual(ap.count("f.popRefFrame("), 1)
        self.assertEqual(ap.count("f.popWordFrame("), 1)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_regression_bytecode(self) -> None:
        sizes = _sizes()
        for n in ("pushWordFrame", "pushRefFrame", "popWordFrame", "popRefFrame",
                  "pushInfo", "pushContinuation", "popR", "popW", "applyRR", "applyWW",
                  "apply2RR", "enterThenApplyWord", "enterThenApplyRef",
                  "forceDirect", "forceForApplyDirect"):
            self.assertIn(n, sizes); self.assertLessEqual(sizes[n], 325, n)
    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}", "ghcjvm.rts.W279StackCheck"],
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for m in ("ok w279.push-ref", "ok w279.push-word", "ok w279.pop-ref", "ok w279.applyrr-enter",
                  "ok w279.applyrr-drain", "ok w279.neg-ref-special", "ok w279.neg-word-special",
                  "w279 all cases passed"):
            self.assertIn(m, p.stdout)
if __name__ == "__main__":
    unittest.main()
