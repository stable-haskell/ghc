#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad w272-s3a: Fiber.mask volatile publication (Note [Mask Publication / JMM Ordering]); TVar ABA snapshot version-stability (Note [Snapshot Version Stability / ABA]); MVar payload-before-FULL. Regression: plain-mask overlay fails mask-is-volatile. +: mask verdicts, ABA parity, STM commit, MVar try. -: masked refusals, empty miss, quiescent pair."""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
PROBE = r"""
package ghcjvm.rts;
import java.util.*;
import java.util.concurrent.*;
public final class W272Probe {
  private static int failures;
  private W272Probe() {}
  private static void check(String leg, boolean ok) {
    System.out.println((ok ? "ok " : "FAIL ") + leg);
    if (!ok) { failures++; }
  }
  public static void main(String[] args) throws Exception {
    check("mask-is-volatile", java.lang.reflect.Modifier.isVolatile(
        Fiber.class.getField("mask").getModifiers()));
    Fiber mf = new Fiber(10_000, 1 << 16, false);
    mf.mask = Abi.UNMASKED;
    check("pos-unmasked-allows", AsyncHarness.maskAllows(mf));
    CountDownLatch latched = new CountDownLatch(1);
    Thread setter = new Thread(() -> { mf.mask = Abi.MASKED_UNINTERRUPTIBLE; latched.countDown(); });
    setter.start(); latched.await(); setter.join();
    check("neg-masked-uninterruptible-refuses", !AsyncHarness.maskAllows(mf));
    mf.mask = Abi.MASKED_INTERRUPTIBLE;
    check("neg-masked-interruptible-nowait-refuses", !AsyncHarness.maskAllows(mf));
    mf.mask = Abi.UNMASKED;
    check("pos-unmask-restores", AsyncHarness.maskAllows(mf));
    Object a = new Object(), b = new Object();
    TVar tv = new TVar(a, StmTxn.NO_TRACE);
    TVar.Snapshot q = tv.snapshot();
    check("neg-quiescent-snapshot-exact", q.value == a && q.version == 1L);
    java.util.concurrent.atomic.AtomicBoolean stop = new java.util.concurrent.atomic.AtomicBoolean();
    Thread writer = new Thread(() -> {
      List<TVar.Watch> def = new ArrayList<>();
      while (!stop.get()) {
        tv.commitLock.lock();
        try { tv.applyWriteLocked(tv.version(), tv.readRaw() == a ? b : a, def); }
        finally { tv.commitLock.unlock(); }
      }
    });
    writer.start();
    int torn = 0;
    for (int i = 0; i < 80_000; i++) {
      TVar.Snapshot s = tv.snapshot();
      if ((s.value == a) != (s.version % 2L == 1L)) { torn++; }
    }
    stop.set(true); writer.join();
    check("pos-snapshot-aba-parity-coherent", torn == 0);
    Scheduler sched = new Scheduler(1);
    Fiber f = new Fiber(50_000, 1 << 16, false);
    f.scheduler = sched; f.capId = 0; f.mountedCap = sched.caps.get(0);
    Object c = new Object();
    StmTxn txn = new StmTxn(StmTxn.NO_TRACE);
    txn.read(tv); txn.write(tv, c);
    check("pos-stm-commit", txn.finish(f, false) == StmTxn.Outcome.COMMITTED
        && tv.snapshot().value == c);
    MVar mv = new MVar();
    f.r[1] = "y"; mv.tryPut(f);
    check("pos-mvar-tryput", f.w[0] == 1 && mv.isFull());
    mv.tryRead(f);
    check("pos-mvar-tryread-peeks", f.w[0] == 1 && "y".equals(f.r[0]) && mv.isFull());
    mv.tryTake(f);
    check("pos-mvar-trytake", f.w[0] == 1 && "y".equals(f.r[0]) && mv.isEmpty());
    mv.tryTake(f);
    check("neg-mvar-trytake-empty-miss", f.w[0] == 0 && mv.isEmpty());
    sched.shutdown();
    if (failures != 0) { System.out.println("w272-probe FAIL " + failures); System.exit(1); }
    System.out.println("w272-probe PASS");
  }
}
"""


def _compile(workdir: Path, src_name="W272Probe.java", text=None):
    src = workdir / src_name
    src.write_text(PROBE if text is None else text, encoding="utf-8")
    return cached_javac([src], classpath=[RTS_CLASSES], cache_root=workdir / "cache")


def _run(classpath: str) -> subprocess.CompletedProcess:
    java = shutil.which("java") or "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"
    return subprocess.run([java, "-Xmx512m", "-cp", classpath, "ghcjvm.rts.W272Probe"],
                          cwd=str(ROOT), capture_output=True, text=True, timeout=180)


class W272ConcurrentJmmTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS_CLASSES / "ghcjvm" / "rts" / "MVar.class").is_file():
            raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
        cls._tmp = tempfile.TemporaryDirectory()
        cls.probe_dir = _compile(Path(cls._tmp.name))

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def test_positive_jmm_legs(self):
        proc = _run(f"{self.probe_dir}{os.pathsep}{RTS_CLASSES}")
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertIn("w272-probe PASS", proc.stdout)

    def test_negative_legs(self):
        proc = _run(f"{self.probe_dir}{os.pathsep}{RTS_CLASSES}")
        for leg in ("neg-masked-uninterruptible-refuses", "neg-masked-interruptible-nowait-refuses",
                    "neg-quiescent-snapshot-exact", "neg-mvar-trytake-empty-miss"):
            self.assertIn(f"ok {leg}", proc.stdout)

    def test_regression_plain_mask_overlay_fails(self):
        src = (RTS_SRC / "Fiber.java").read_text(encoding="utf-8")
        pre = src.replace("public volatile int mask;", "public int mask;", 1)
        self.assertNotEqual(pre, src)
        work = Path(self._tmp.name) / "overlay"
        (work / "src").mkdir(parents=True)
        overlay_dir = _compile(work / "src", "Fiber.java", pre)
        proc = _run(f"{self.probe_dir}{os.pathsep}{overlay_dir}{os.pathsep}{RTS_CLASSES}")
        self.assertNotEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        self.assertIn("FAIL mask-is-volatile", proc.stdout)

    def test_regression_sources_pinned(self):
        tvar = (RTS_SRC / "TVar.java").read_text(encoding="utf-8")
        self.assertEqual(tvar.count("ver == ver2"), 3)
        self.assertIn("Note [Snapshot Version Stability / ABA]", tvar)
        fiber = (RTS_SRC / "Fiber.java").read_text(encoding="utf-8")
        self.assertIn("public volatile int mask;", fiber)
        self.assertIn("Note [Mask Publication / JMM Ordering]", fiber)
        mvar = (RTS_SRC / "MVar.java").read_text(encoding="utf-8")
        arm = mvar[mvar.index("ensureContendedCold"):]
        self.assertLess(arm.index("c.val = s;"), arm.index("c.full = true;"))


if __name__ == "__main__":
    unittest.main()
