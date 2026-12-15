#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w299-p09 pixel RTS cluster (conc019 et al.).

Defect: at a YIELD boundary (the production performGC route) the step loop
requeues the yielding fiber before serviceYieldBoundaryPass, so the excluded
fiber itself was the run queue's sole entry and wakeDeadlockedFibers refused
the BlockedIndefinitely raise for self-reachable MVar waiters (conc019).
Fix (See Note [Yield-boundary self-requeue is not runnable work] in
Scheduler.java): the run-queue veto ignores `exclude`; the fresh census retained bitmap proves the waiter unreachable from runnable roots, exclude included. Regression fails pre-fix. (+): idle leg + pinned text. (-): other
runnable fiber vetoes; throwTo sender never MVar-raised (INV-RTS-002).
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r'''
package ghcjvm.rts;
import java.util.Map;
public final class W299Probe {
  static int failures;
  static void check(String n, boolean ok, Object d) {
    System.out.println((ok ? "ok " : "FAIL ") + n + " :: " + d);
    if (!ok) failures++;
  }
  static Scheduler sched() throws Exception {
    System.setProperty("ghcjvm.allowUserFfi", "true");
    Weak.resetForTest();
    Scheduler s = new Scheduler(1);
    s.attachProgram(new Linker(Map.of()));
    s.bindCarrier(0);
    return s;
  }
  static void finish(Scheduler s) {
    try { s.unbindCarrier(0); } catch (RuntimeException ignored) {}
    Weak.resetForTest(); System.clearProperty("ghcjvm.allowUserFfi");
  }
  static Fiber blockedChild(Scheduler s) {
    Fiber child = s.newFiber(0);
    child.next = ContinueResume.frame();
    if (new MVar(s.trace).take(child) != Abi.BLOCK) {
      throw new IllegalStateException("park failed");
    }
    return child;
  }
  static Fiber runnable(Scheduler s) {
    Fiber m = s.newFiber(0);
    m.next = ContinueResume.frame();
    return m;
  }
  public static void main(String[] a) throws Exception {
    { // regression: performGC yield boundary raises a self-blocked child
      Scheduler s = sched();
      try {
        Fiber child = blockedChild(s);
        Fiber main = runnable(s);
        Weak.requestPass();
        s.serviceYieldBoundaryPass(s.caps.get(0), main);
        String text = child.raised == null ? "<null>" : TopHandler.report("prog", child.raised.payload());
        check("reg-yield-boundary-raise", child.raised != null
            && child.state == FiberState.READY
            && text.contains("thread blocked indefinitely in an MVar operation"), text);
      } finally { finish(s); }
    }
    { // positive: idle leg still raises a self-blocked root (pinned text)
      Scheduler s = sched();
      try {
        Fiber root = blockedChild(s);
        Weak.requestPass();
        boolean progressed = s.serviceIdleAllowUserFfi(root);
        String text = root.raised == null ? "<null>" : TopHandler.report("prog", root.raised.payload());
        check("pos-idle-raise", progressed && root.raised != null
            && text.contains("BlockedIndefinitelyOnMVar"), "p=" + progressed + " " + text);
      } finally { finish(s); }
    }
    { // negative: a different runnable fiber still vetoes the boundary raise
      Scheduler s = sched();
      try {
        Fiber child = blockedChild(s);
        Fiber main = runnable(s);
        runnable(s);
        Weak.requestPass();
        s.serviceYieldBoundaryPass(s.caps.get(0), main);
        check("neg-other-runnable-veto", child.raised == null
            && child.state == FiberState.BLOCKED, "raised=" + child.raised);
      } finally { finish(s); }
    }
    { // negative: parked throwTo sender is not an MVar waiter (INV-RTS-002)
      Scheduler s = sched();
      try {
        Fiber root = blockedChild(s);
        Fiber sender = s.newFiber(0);
        HsException ex = new HsException(HsException.USER, "kill");
        ThrowToBlocker blocker = new ThrowToBlocker(s, new MessageThrowTo(root, sender, ex, true),
            new AsyncReq(0L, ex, "test", sender), false);
        ThrowToBlocker.arrangePark(sender, blocker);
        s.block(sender);
        Weak.requestPass();
        s.serviceIdleAllowUserFfi(root);
        check("neg-throwto-sender-not-raised", root.raised != null
            && sender.raised == null && sender.state == FiberState.BLOCKED
            && sender.blockedOn == blocker, "sender=" + sender.raised);
      } finally { finish(s); }
    }
    if (failures != 0) { System.out.println("w299-probe FAIL " + failures); System.exit(1); }
    System.out.println("w299-probe PASS");
  }
}
'''
def _run(test: unittest.TestCase) -> str:
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "Scheduler.class").is_file():
        test.skipTest("built RTS classes unavailable; run make rts-build-fast first")
    with tempfile.TemporaryDirectory(prefix="w299-") as td:
        pkg = Path(td) / "ghcjvm" / "rts"; pkg.mkdir(parents=True)
        src = pkg / "W299Probe.java"; src.write_text(PROBE, encoding="utf-8")
        classes = cached_javac([src], classpath=[RTS_CLASSES], cache_root=Path(td) / "cache")
        env = dict(os.environ); env.pop("JAVA_TOOL_OPTIONS", None)
        proc = subprocess.run([shutil.which("java") or "java", "--enable-native-access=ALL-UNNAMED",
            "-Xmx512m", "-cp", f"{classes}{os.pathsep}{RTS_CLASSES}", "ghcjvm.rts.W299Probe"],
            capture_output=True, text=True, timeout=180, cwd=str(ROOT), env=env)
        test.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        return proc.stdout
class TriadTests(unittest.TestCase):
    def test_regression(self) -> None:
        self.assertIn("ok reg-yield-boundary-raise", _run(self))
        src = (RTS_SRC / "Scheduler.java").read_text(encoding="utf-8")
        self.assertIn("Yield-boundary self-requeue is not runnable work", src)
    def test_positive(self) -> None:
        out = _run(self)
        self.assertIn("ok pos-idle-raise", out)
        self.assertIn("w299-probe PASS", out)
    def test_negative_and_hygiene(self) -> None:
        out = _run(self)
        for leg in ("neg-other-runnable-veto", "neg-throwto-sender-not-raised"):
            self.assertIn("ok " + leg, out)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)
if __name__ == "__main__": unittest.main()
