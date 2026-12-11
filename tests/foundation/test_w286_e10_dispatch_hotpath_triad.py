#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w286-e10: Dispatcher/Fiber bounce-loop tightening.
Regression: cap-direct inboxPending probe missing pre-fix (compile-fail);
inline tiny clears + raw-mask unwind leave identical stack/mask state.
Positive: 2000 bounces to DONE, mask unwind to FAULT, popFrame 0/1/2/3/6,
snapAndPop round-trip. Negative: underflow/null zero-mutation, null-next
FAULT with nursery exited, empty inbox legs false.
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
public final class E10Check {
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n);
    if (!b) throw new AssertionError(n);
  }
  private static Code counting(int limit, int[] calls) {
    return new Code() {
      @Override public int run(int label, Fiber f) {
        return ++calls[0] <= limit ? Abi.CONTINUE : Abi.DONE;
      }
      @Override public Info info(int label) { return null; }
    };
  }
  public static void main(String[] a) {
    Code plain = counting(0, new int[1]);
    Info[] frames = new Info[8];
    for (int r = 0; r < frames.length; r++) {
      frames[r] = Info.block(plain, r, Abi.RETURN_POINT, "e10f" + r, 0, 0, 0, r);
    }
    // Regression+positive: popFrame inline tiny clears (0..3) and fill (>3).
    Fiber f = new Fiber(1000000L, 100000, false);
    Object[] payload = {new Object(), new Object(), new Object(), new Object(), new Object(), new Object()};
    for (int r : new int[] {0, 1, 2, 3, 6}) {
      for (int i = 0; i < 500; i++) {
        for (int k = 0; k < r; k++) f.pushR(payload[k]);
        f.pushInfo(frames[r]);
        f.popFrame(frames[r]);
        if (f.rsp != 0 || f.rs[0] != null || f.rs[r] != null) throw new AssertionError("popFrame r=" + r);
      }
    }
    ok("e10.pos-popframe-sizes", f.stackDepthRefs() == 0 && f.stackDepthWords() == 0);
    f.pushR(payload[0]); f.pushR(payload[1]); f.pushInfo(frames[2]);
    ApStack.FrameSnap snap = f.snapAndPop(frames[2]);
    ok("e10.pos-snap-pop", snap != null && f.rsp == 0 && f.rs[0] == null && f.rs[2] == null);
    // Regression: RAISE unwind pops a default frame (inline clear) then the
    // mask frame via the raw-slot identity leg; mask restored, then FAULT.
    Fiber g = new Fiber(1000000L, 100000, false);
    g.pushW(Abi.MASKED_INTERRUPTIBLE);
    g.pushMaskInfo();
    g.pushR(payload[0]);
    g.pushInfo(frames[1]);
    Code raiser = new Code() {
      @Override public int run(int label, Fiber fb) { return Abi.RAISE; }
      @Override public Info info(int label) { return null; }
    };
    g.next = Info.block(raiser, 0, Abi.FUNCTION, "e10raise", 0, 0, 0, 0);
    int st = Dispatcher.run(g);
    ok("e10.reg-unwind-mask", st == Abi.FAULT && g.mask == Abi.MASKED_INTERRUPTIBLE
        && g.stackDepthRefs() == 0 && g.stackDepthWords() == 0 && g.rs[0] == null && g.rs[1] == null);
    // Positive: 2000 fast-loop bounces (guarded nursery re-arm, cap-null
    // inbox leg, throttle drains) reach DONE with buffering deactivated.
    Fiber h = new Fiber(1000000L, 100000, false);
    int[] calls = {0};
    h.next = Info.block(counting(2000, calls), 0, Abi.FUNCTION, "e10count", 0, 0, 0, 0);
    ok("e10.pos-bounces", Dispatcher.run(h) == Abi.DONE && calls[0] == 2001
        && !h.nurseryBufferingActive && h.pollFlags == 0);
    // Positive: cap-direct inbox leg tracks the capability bit exactly.
    Capability cap = new Capability(0);
    ok("e10.pos-inbox-cap", !Dispatcher.inboxPending(h, cap));
    cap.inboxPending = true;
    ok("e10.pos-inbox-cap-set", Dispatcher.inboxPending(h, cap));
    cap.inboxPending = false;
    ok("e10.pos-inbox-standalone", !Dispatcher.inboxPending(h, null));
    // Negative: popFrame underflow and null refuse with zero mutation.
    Fiber n = new Fiber(1000000L, 100000, false);
    n.pushInfo(frames[0]);
    boolean ise = false;
    try { n.popFrame(frames[5]); } catch (IllegalStateException e) { ise = true; }
    ok("e10.neg-underflow", ise && n.rsp == 1 && n.rs[0] == frames[0]);
    boolean npe = false;
    try { n.popFrame(null); } catch (NullPointerException e) { npe = true; }
    ok("e10.neg-null-info", npe && n.rsp == 1 && n.rs[0] == frames[0]);
    // Negative: block nulls f.next and continues -> FAULT, nursery exited.
    Fiber m = new Fiber(1000000L, 100000, false);
    Code nuller = new Code() {
      @Override public int run(int label, Fiber fb) { fb.next = null; return Abi.CONTINUE; }
      @Override public Info info(int label) { return null; }
    };
    m.next = Info.block(nuller, 0, Abi.FUNCTION, "e10null", 0, 0, 0, 0);
    ok("e10.neg-null-next", Dispatcher.run(m) == Abi.FAULT && !m.nurseryBufferingActive);
    System.out.println("e10 all cases passed");
  }
}
"""
class E10TriadTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = tempfile.TemporaryDirectory(prefix="w286e10-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "E10Check.java"; src.write_text(JAVA, encoding="utf-8")
        owned = [RTS / n for n in ("Dispatcher.java", "Fiber.java")]
        cls.cp = cached_javac([src, *owned], classpath=[RTS_CP], extra_flags=())
    def test_regression_shape(self) -> None:
        d = (RTS / "Dispatcher.java").read_text(encoding="utf-8")
        fb = (RTS / "Fiber.java").read_text(encoding="utf-8")
        for needle in ("inboxPending(f, cap)", "!f.nurseryBufferingActive", "committedR + f.rsp", "Object topObj"):
            self.assertIn(needle, d)
        self.assertIn("default -> clearRefs(rs, from, rsp + 1)", fb)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 140)
    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-Dghcjvm.fastRuntime=true", "-cp", f"{self.cp}{os.pathsep}{RTS_CP}", "ghcjvm.rts.E10Check"],
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode, 0, p.stdout[-2000:] + p.stderr[-2000:])
        self.assertIn("e10 all cases passed", p.stdout)
if __name__ == "__main__":
    unittest.main()
