#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w283-s5b: scheduler-check + unsafe-FFI trims (bailout,
bounded-tail cap leg, single-raise inbox, pinned switch, leaf memo); negatives
fail closed with zero budget/fuel/handle mutation."""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac, find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / "jvm/rts/src/ghcjvm/rts"
RTS_CP = ROOT / ".build/jvm/rts"
JAVA = r"""package ghcjvm.rts;
import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodType;
public final class W283SchedFfiCheck {
  private static void ok(String n, boolean b) {
    System.out.println((b ? "ok " : "FAIL ") + n);
    if (!b) throw new AssertionError(n);
  }
  public static void main(String[] a) throws Exception {
    // Regression: inbox bit visible -> markInboxPending bailout (no recompute).
    Fiber f = new Fiber(100000L, 10000, false);
    f.pollFlags = Fiber.POLL_INBOX_BIT; f.debugStepping = true;
    f.markInboxPending();
    ok("w283s5b.regr-bailout", f.pollFlags == Fiber.POLL_INBOX_BIT);
    // Positive: bit clear -> recompute publishes; refresh folds debug leg.
    f.pollFlags = 0; f.markInboxPending();
    ok("w283s5b.pos-publish", (f.pollFlags & Fiber.POLL_INBOX_BIT) != 0);
    int p = f.refreshPollFlags();
    ok("w283s5b.pos-refresh-debug", (p & Fiber.POLL_DEBUG_BIT) != 0 && f.pollFlags == p);
    f.debugStepping = false; f.refreshPollFlags();
    ok("w283s5b.pos-refresh-clear", f.pollFlags == 0);
    // Bounded tail: resolved-cap inbox leg grants/declines exactly.
    Capability cap = new Capability(0);
    Fiber t = new Fiber(1000L, 10000, false);
    t.mountedCap = cap; cap.tailBudget = Capability.TAIL_BUDGET;
    long fuel0 = t.fuel;
    ok("w283s5b.pos-tail-grant", t.tryEnterBoundedTail()
        && cap.tailBudget == Capability.TAIL_BUDGET - 1 && t.fuel == fuel0 - 1);
    t.leaveBoundedTail();
    ok("w283s5b.pos-tail-leave", cap.tailBudget == Capability.TAIL_BUDGET && t.fuel == fuel0 - 1);
    cap.inboxPending = true;
    ok("w283s5b.neg-tail-inbox", !t.tryEnterBoundedTail()
        && cap.tailBudget == Capability.TAIL_BUDGET && t.fuel == fuel0 - 1);
    cap.inboxPending = false; t.mountedCap = null; t.capId = -1;
    ok("w283s5b.neg-tail-nocap", !t.tryEnterBoundedTail() && t.fuel == fuel0 - 1);
    t.leaveBoundedTail();
    ok("w283s5b.neg-tail-leave-nocap", cap.tailBudget == Capability.TAIL_BUDGET);
    // Capability inbox: single-raise posts, guarded store re-raises.
    Capability c2 = new Capability(1);
    Fiber m = new Fiber(1000L, 10000, false);
    c2.mountedFiber = m; Object tok = new Object();
    ok("w283s5b.pos-inbox-add", c2.inbox.add(new MessageWakeup(m, tok))
        && c2.inbox.size() == 1 && c2.inboxPending
        && (m.pollFlags & Fiber.POLL_INBOX_BIT) != 0);
    c2.inboxPending = false; m.pollFlags = 0;
    ok("w283s5b.pos-inbox-offer", c2.inbox.offer(new MessageWakeup(m, tok))
        && c2.inbox.size() == 2 && c2.inboxPending
        && (m.pollFlags & Fiber.POLL_INBOX_BIT) != 0);
    c2.inbox.push(new MessageWakeup(m, tok));
    ok("w283s5b.pos-inbox-push", c2.inbox.size() == 3 && c2.inboxPending
        && c2.inbox.peekFirst().target() == m);
    // FFI positives: pinned rows keep exact values and handle identity.
    ok("w283s5b.pos-ffi-values", UnsafeFfiFastPath.absFast(-7) == 7
        && UnsafeFfiFastPath.labsFast(-9L) == 9L && UnsafeFfiFastPath.llabsFast(-11L) == 11L
        && UnsafeFfiFastPath.fabsFast(-1.5) == 1.5);
    MethodHandle absH = UnsafeFfiFastPath.preboundHandle("abs");
    MethodType ii = MethodType.methodType(int.class, int.class);
    ok("w283s5b.pos-pin-identity", absH != null
        && UnsafeFfiFastPath.pinnedHandle("abs", "int32->int32", ii) == absH
        && UnsafeFfiFastPath.pinnedHandle("abs", "int32->int32", absH.type()) == absH
        && UnsafeFfiFastPath.preboundHandle("fabs") != null
        && UnsafeFfiFastPath.isUnsafeFastEligible("fabs", "double->double", "unsafe", false, false));
    // FFI negatives: null/wrong rows refuse, verified-leaf null handle REFUSED.
    ok("w283s5b.neg-pin", UnsafeFfiFastPath.preboundHandle(null) == null
        && UnsafeFfiFastPath.preboundHandle("nope") == null && !UnsafeFfiFastPath.isPinned(null)
        && UnsafeFfiFastPath.pinnedHandle("abs", "int64->int64", ii) == null
        && UnsafeFfiFastPath.pinnedHandle("abs", "int32->int32",
             MethodType.methodType(long.class, long.class)) == null
        && !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "safe", false, false)
        && !UnsafeFfiFastPath.isUnsafeFastEligible("abs", "int32->int32", "unsafe", true, false));
    boolean refused = false;
    try { UnsafeFfiFastPath.invokeVerifiedLeaf0L(null, "nope", "->int32"); }
    catch (IllegalStateException e) { refused = e.getMessage().startsWith("REFUSED"); }
    ok("w283s5b.neg-verified-null", refused
        && UnsafeFfiFastPath.resolveVerifiedLeaf(null, "->int32") == null
        && UnsafeFfiFastPath.resolveVerifiedLeaf("", "->int32") == null
        && UnsafeFfiFastPath.resolveVerifiedLeaf("nope_w283", "int32->int32") == null
        && UnsafeFfiFastPath.resolveVerifiedLeaf("nope_w283", "int32->int32") == null
        && !UnsafeFfiFastPath.isVerifiedLeafFast("nope_w283", "int32->int32", "safe", false, false));
    UnsafeFfiFastPath.clearVerifiedLeafCache();
    ok("w283s5b.neg-cache-cleared", UnsafeFfiFastPath.verifiedLeafCacheSizeForTest() == 0
        && UnsafeFfiFastPath.resolveVerifiedLeaf("nope_w283", "int32->int32") == null);
    System.out.println("w283s5b all cases passed");
  }
}
"""
def _stale() -> bool:
    cls = RTS_CP / "ghcjvm/rts/UnsafeFfiFastPath.class"
    if not cls.is_file():
        return True
    mt = cls.stat().st_mtime
    return any((RTS / n).stat().st_mtime > mt for n in
               ("Capability.java", "Fiber.java", "UnsafeFfiFastPath.java"))
class W283S5bTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _stale():
            p = subprocess.run(["make", "rts-build-fast"], cwd=str(ROOT),
                               capture_output=True, text=True, timeout=900)
            assert p.returncode == 0, (p.stdout + p.stderr)[-2000:]
        cls.tmp = tempfile.TemporaryDirectory(prefix="w283s5b-"); cls.addClassCleanup(cls.tmp.cleanup)
        src = Path(cls.tmp.name) / "W283SchedFfiCheck.java"; src.write_text(JAVA, encoding="utf-8")
        cls.cp = cached_javac([src], classpath=[RTS_CP])
    def test_regression_shape(self) -> None:
        fib = (RTS / "Fiber.java").read_text(encoding="utf-8")
        cap = (RTS / "Capability.java").read_text(encoding="utf-8")
        uff = (RTS / "UnsafeFfiFastPath.java").read_text(encoding="utf-8")
        self.assertIn("resolveCap()", fib); self.assertIn("c.inboxPending", fib)
        self.assertIn("(pollFlags & POLL_INBOX_BIT) != 0", fib)
        self.assertNotIn("super.add(m)", cap); self.assertNotIn("super.push(m)", cap)
        self.assertIn("if (!inboxPending)", cap)
        self.assertIn("lastVerifiedLeaf", uff); self.assertIn("switch (symbol)", uff)
        self.assertLess(Path(__file__).stat().st_size, 20000)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_negative(self) -> None:
        p = subprocess.run(["java", "-Dghcjvm.fastRuntime=true",
                            "-cp", f"{self.cp}{os.pathsep}{RTS_CP}", "ghcjvm.rts.W283SchedFfiCheck"],
                           capture_output=True, text=True, timeout=120)
        self.assertEqual(p.returncode == 0, True, p.stdout[-2000:] + p.stderr[-2000:])
        for m in ("ok w283s5b.regr-bailout", "ok w283s5b.pos-tail-grant",
                  "ok w283s5b.neg-tail-inbox", "ok w283s5b.pos-inbox-push",
                  "ok w283s5b.pos-pin-identity", "ok w283s5b.neg-verified-null",
                  "ok w283s5b.neg-cache-cleared", "w283s5b all cases passed"):
            self.assertIn(m, p.stdout)
if __name__ == "__main__":
    unittest.main()
