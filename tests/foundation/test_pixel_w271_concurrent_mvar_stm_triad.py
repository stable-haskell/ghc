# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w271-s3a concurrent/should_run RTS failures.
Root cause: w263b-02 folded Scheduler.isFastRuntime() to true but left
MVar/AtomicallyFrame/CatchRetryFrame/KillThreadOps FAST_RUNTIME and
Main.isFastRuntime() gated on the retired ghcjvm.fastRuntime property.
JarMain arms it; the testsuite -cp ghcjvm.rts.Main lane never does, so sync-fast
MVar/STM legs always missed and Main capped roots at the 100k-step slow lane.
Fix: commit those five gates on as Scheduler did (CatchFrame's live-toggle gate preserved).
Regression: pre-fix MVar overlay fails sync-fast legs. Positive (+):
sync-fast hit + Main 20M cap with no property armed. Negative (-):
empty/full/checking fibers miss deterministically.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

from tests.foundation._jvm_test_cache import cached_javac

ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
FOLD_FILES = ("MVar.java", "AtomicallyFrame.java", "CatchRetryFrame.java",
              "KillThreadOps.java", "Main.java")

PROBE = r"""
package ghcjvm.rts;
public final class W271Probe {
  private W271Probe() {}
  private static int failures;
  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg);
    if (!ok) { failures++; }
  }
  private static Fiber mounted(Scheduler s, Capability c) {
    return mounted(s, c, false);
  }
  private static Fiber mounted(Scheduler s, Capability c, boolean checking) {
    Fiber f = new Fiber(50_000, 1 << 16, checking);
    f.scheduler = s; f.capId = 0; f.mountedCap = c;
    return f;
  }
  public static void main(String[] args) throws Exception {
    Scheduler s = new Scheduler(1);
    Fiber f = mounted(s, s.caps.get(0));
    MVar mv = new MVar();
    check("syncfast-put-hit", mv.tryPutSyncFast(f, "hello") && mv.isFull());
    check("syncfast-read-hit", "hello".equals(mv.tryReadSyncFast(f)));
    check("syncfast-take-hit", "hello".equals(mv.tryTakeSyncFast(f)) && mv.isEmpty());
    check("neg-take-empty-miss", mv.tryTakeSyncFast(f) == MVar.FAST_MISS);
    check("neg-put-on-full-miss", mv.tryPutSyncFast(f, "x") && !mv.tryPutSyncFast(f, "y"));
    check("neg-val-preserved", "x".equals(mv.tryTakeSyncFast(f)));
    check("null-roundtrip", mv.tryPutSyncFast(f, null) && mv.tryTakeSyncFast(f) == null
        && mv.isEmpty());
    Fiber checking = mounted(s, s.caps.get(0), true);
    check("neg-checking-put-miss", !mv.tryPutSyncFast(checking, "z") && mv.isEmpty());
    check("neg-checking-take-miss", mv.tryPutSyncFast(f, "z")
        && mv.tryTakeSyncFast(checking) == MVar.FAST_MISS && mv.isFull());
    mv.tryTakeSyncFast(f);
    java.lang.reflect.Method cap = Main.class.getDeclaredMethod("stepCap");
    cap.setAccessible(true);
    check("main-stepcap-fast", (Integer) cap.invoke(null) == 20_000_000);
    java.lang.reflect.Method fast = Main.class.getDeclaredMethod("isFastRuntime");
    fast.setAccessible(true);
    check("main-fastruntime-committed", (Boolean) fast.invoke(null));
    check("killthread-inline-gate", KillThreadOps.canResumeInline(f));
    s.shutdown();
    if (failures != 0) { System.out.println("w271-probe FAIL " + failures); System.exit(1); }
    System.out.println("w271-probe PASS");
  }
}
"""


def _compile_probe(workdir: Path) -> Path:
    src = workdir / "W271Probe.java"
    src.write_text(PROBE, encoding="utf-8")
    return cached_javac([src], classpath=[RTS_CLASSES], cache_root=workdir / "cache")


def _run_probe(classpath: str) -> subprocess.CompletedProcess:
    java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
    env = {k: v for k, v in os.environ.items() if "fastRuntime" not in k}
    env.pop("JAVA_TOOL_OPTIONS", None)
    return subprocess.run([java, "-Xmx512m", "-cp", classpath, "ghcjvm.rts.W271Probe"],
                          cwd=str(ROOT), capture_output=True, text=True, timeout=120, env=env)


class W271ConcurrentMvarStmTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS_CLASSES / "ghcjvm" / "rts" / "MVar.class").is_file():
            raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
        cls._tmp = tempfile.TemporaryDirectory()
        cls.probe_dir = _compile_probe(Path(cls._tmp.name))

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def test_positive_syncfast_and_main_cap(self):
        proc = _run_probe(f"{self.probe_dir}{os.pathsep}{RTS_CLASSES}")
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertIn("w271-probe PASS", proc.stdout)

    def test_negative_misses_are_in_probe_output(self):
        proc = _run_probe(f"{self.probe_dir}{os.pathsep}{RTS_CLASSES}")
        for leg in ("neg-take-empty-miss", "neg-put-on-full-miss",
                    "neg-checking-put-miss", "neg-checking-take-miss"):
            self.assertIn(f"ok {leg}", proc.stdout)

    def test_regression_prefix_overlay_fails_syncfast(self):
        src = (RTS_SRC / "MVar.java").read_text(encoding="utf-8")
        pre = src.replace("private static final boolean FAST_RUNTIME = true;",
                          'private static final boolean FAST_RUNTIME =\n'
                          '      Boolean.getBoolean("ghcjvm.allowUserFfi")'
                          ' || Boolean.getBoolean("ghcjvm.fastRuntime");', 1)
        self.assertNotEqual(pre, src)
        work = Path(self._tmp.name) / "overlay"
        (work / "src").mkdir(parents=True)
        overlay_src = work / "src" / "MVar.java"
        overlay_src.write_text(pre, encoding="utf-8")
        overlay_dir = cached_javac([overlay_src], classpath=[RTS_CLASSES],
                                   cache_root=work / "cache")
        proc = _run_probe(f"{self.probe_dir}{os.pathsep}{overlay_dir}{os.pathsep}{RTS_CLASSES}")
        self.assertNotEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertIn("FAIL syncfast-put-hit", proc.stdout)

    def test_all_five_gates_committed(self):
        for name in FOLD_FILES:
            text = (RTS_SRC / name).read_text(encoding="utf-8")
            self.assertNotIn('Boolean.getBoolean("ghcjvm.fastRuntime")', text, name)
        for name in FOLD_FILES[:-1]:
            self.assertIn("boolean FAST_RUNTIME = true;", (RTS_SRC / name).read_text(encoding="utf-8"), name)
        main = (RTS_SRC / "Main.java").read_text(encoding="utf-8")
        self.assertIn("static boolean isFastRuntime() {\n    return true;", main)


if __name__ == "__main__":
    unittest.main()
