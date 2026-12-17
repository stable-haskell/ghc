#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w304-s04): RTS thread/mask/kill/raise audit.

Regression: threadStatus# detached-wake fallback threw on OFD/open/
bound-task lanes, StmRetryGroup and the legacy throwTo Fiber pin;
cross-scheduler killThread# of a DONE target threw instead of the
pinned THROWTO_SUCCESS no-op without the FFI grant; ThreadId Eq fast
path compared numeric ids (equal across schedulers) instead of fiber
identity; finishNestedInline installed a corrupt saved-mask byte.
Positive (+): valid nested restore, running status, self Eq, same-
scheduler dead kill. Negative (-): unknown detached resource and
live cross-scheduler kill refuse; null raise fiber/payload refuse.
Probe: jvm/rts/test/ghcjvm/rts/ThreadMaskW304Check.java ( conc007 /
conc034 / conc031 / mask001 / async001 audit surface ) and
ThreadIdLifetimeCheck.java (ThreadId holder equality after c0266bd15,
posted-generation and concurrent-recycle legs).
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import cached_javac  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
RTS = ROOT / ".build" / "jvm" / "rts"
SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
PROBE_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "ThreadMaskW304Check.java"
LIFETIME_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "ThreadIdLifetimeCheck.java"
LIFETIME_LEGS = ("threadid-lifetime-regression", "threadid-lifetime-positive",
                 "threadid-lifetime-negative", "threadid-posted-generation",
                 "threadid-lifetime-concurrent")
REG = ("reg-detached-ofd-lane", "reg-detached-open-lane", "reg-detached-stm-group",
       "reg-detached-legacy-throwto", "reg-detached-boundtask-lane",
       "reg-kill-cross-dead-noop", "reg-eq-setup-same-id",
       "reg-threadeq-cross-scheduler", "reg-threadne-cross-scheduler",
       "reg-nested-corrupt-mask-declines")
POS = ("pos-nested-valid-mask", "pos-status-running", "pos-threadeq-self",
       "pos-kill-dead-same-sched", "pos-mask-run-unwind-restore")
NEG = ("neg-detached-unknown-refuses", "neg-kill-cross-live-refused",
       "neg-raise-null-fiber", "neg-raise-null-payload-faults")

class W304RtsThreadMaskTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS / "ghcjvm" / "rts" / "ThreadOps.class").is_file():
            raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
        cls._tmp = tempfile.TemporaryDirectory()
        cls.probe_dir = cached_javac([PROBE_SRC, LIFETIME_SRC], classpath=[RTS],
                                     cache_root=Path(cls._tmp.name) / "cache")
        env = {k: v for k, v in os.environ.items()
               if "allowUserFfi" not in k and "fastRuntime" not in k}
        env.pop("JAVA_TOOL_OPTIONS", None); env.pop("GHCRTS", None)
        def run(main):
            return subprocess.run(
                [shutil.which("java"), "-cp", f"{cls.probe_dir}{os.pathsep}{RTS}", main],
                cwd=str(ROOT), capture_output=True, text=True, timeout=180, env=env)
        cls.out = run("ghcjvm.rts.ThreadMaskW304Check")
        cls.lifetime_out = run("ghcjvm.rts.ThreadIdLifetimeCheck")

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def test_regression(self):
        self.assertEqual(self.out.returncode, 0, self.out.stdout + self.out.stderr)
        self.assertIn("w304-probe PASS", self.out.stdout)
        for leg in REG:
            self.assertIn(f"ok {leg}", self.out.stdout)

    def test_positive(self):
        for leg in POS:
            self.assertIn(f"ok {leg}", self.out.stdout)

    def test_negative(self):
        for leg in NEG:
            self.assertIn(f"ok {leg}", self.out.stdout)

    def test_threadid_lifetime(self):
        self.assertEqual(self.lifetime_out.returncode, 0,
                         self.lifetime_out.stdout + self.lifetime_out.stderr)
        self.assertIn("ThreadIdLifetimeCheck PASS", self.lifetime_out.stdout)
        for leg in LIFETIME_LEGS:
            self.assertIn(f"ok {leg}", self.lifetime_out.stdout)

    def test_regression_sources(self):
        ops = (SRC / "ThreadOps.java").read_text(encoding="utf-8")
        for sig in ("OfdWaitOps.OfdLane", "OpenRequestOps.OpenLane",
                    "SafeIoOps.SafeIoLane", "BoundTask.BoundTaskLane",
                    "StmRetryGroup", "b instanceof Fiber"):
            self.assertIn(sig, ops)
        kill = (SRC / "KillThreadOps.java").read_text(encoding="utf-8")
        self.assertIn("target.state == FiberState.DONE", kill)
        obs = (SRC / "ThreadObserveOps.java").read_text(encoding="utf-8")
        self.assertIn("f.r[0] = ta.equals(tb) ? trueCon : falseCon;", obs)
        self.assertIn("f.r[0] = !ta.equals(tb) ? trueCon : falseCon;", obs)
        mask = (SRC / "MaskFrame.java").read_text(encoding="utf-8")
        self.assertIn("restored != Abi.UNMASKED", mask)

if __name__ == "__main__":
    unittest.main()
