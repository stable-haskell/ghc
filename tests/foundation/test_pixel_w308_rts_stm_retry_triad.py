#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for w308 slot 07: STM retry wait-edge cleanup.

Regression: the watch-less timeout park (empty read set, blockedOn is the
StmRetryGroup, no TVar watches) never settled its canonical WaitEdge on
async cancel — clearWatchesOnWake returns early on an empty watch list and
nothing else cancelled the group, leaving a zombie BLOCKED edge. Stm.cancel
also NPEd on a null fiber past its half-written guard. Positives: a watched
multi-TVar park still deregisters every edge exactly once, and a
wake-claimed group keeps its AWAKE canonical edge across a late cancel.
Negative: null waiter/kind edges and null-parent/null-raised catchSTM
entries fail closed deterministically.

W308 follow-up: AsyncHarness.currentWaitInterruptible omitted the
watch-less StmRetryGroup shape (blockedOn is the group, no watch tokens
by construction), stranding masked-interruptible delivery while
Fiber.clearBlockForAsync/StmTxn.cancelWatches already settle that shape
REMOVED. Regression drives actual MI delivery+cleanup; positives cover
unmasked watch-less and watched MI delivery with no lost watches;
negative proves MASKED_UNINTERRUPTIBLE leaves the park pending/untouched.
"""
from __future__ import annotations
import os, shutil, subprocess, tempfile, unittest
from pathlib import Path
from tests.foundation._jvm_test_cache import cached_javac
ROOT = Path(__file__).resolve().parents[2]
RTS_SRC = ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "StmRetryW308Check.java"


def _run(test: unittest.TestCase) -> str:
    if not (RTS_CLASSES / "ghcjvm" / "rts" / "Scheduler.class").is_file():
        test.skipTest("built RTS classes unavailable; run make rts-build-fast first")
    with tempfile.TemporaryDirectory(prefix="w308-") as td:
        classes = cached_javac([CHECK_SRC], classpath=[RTS_CLASSES], cache_root=Path(td) / "cache")
        env = dict(os.environ)
        env.pop("JAVA_TOOL_OPTIONS", None)
        env.pop("GHCRTS", None)
        proc = subprocess.run(
            [shutil.which("java") or "java", "--enable-native-access=ALL-UNNAMED",
             "-Xmx512m", "-cp", f"{classes}{os.pathsep}{RTS_CLASSES}",
             "ghcjvm.rts.StmRetryW308Check"],
            capture_output=True, text=True, timeout=180, cwd=str(ROOT), env=env)
        test.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        return proc.stdout


class TriadTests(unittest.TestCase):
    def test_regression(self) -> None:
        out = _run(self)
        self.assertIn("ok reg-watchless-group-settles", out)
        self.assertIn("ok reg-cancel-null-noop", out)
        self.assertIn("ok reg-watchless-double-cancel", out)
        for leg in ("reg-mi-watchless-interruptible", "reg-mi-watchless-deliverable",
                    "reg-mi-watchless-delivers", "reg-mi-watchless-cleanup"):
            self.assertIn("ok " + leg, out)
        src = (RTS_SRC / "Stm.java").read_text(encoding="utf-8")
        self.assertIn("watch-less", src)
        harness = (RTS_SRC / "AsyncHarness.java").read_text(encoding="utf-8")
        self.assertIn("block instanceof StmRetryGroup", harness)

    def test_positive(self) -> None:
        out = _run(self)
        self.assertIn("ok pos-cancel-settles", out)
        self.assertIn("ok pos-claimed-wake-survives", out)
        for leg in ("pos-unmasked-watchless-delivers", "pos-unmasked-watchless-cleanup",
                    "pos-watched-delivers-cleanup"):
            self.assertIn("ok " + leg, out)
        self.assertIn("w308-stm-retry PASS", out)

    def test_negative_and_hygiene(self) -> None:
        out = _run(self)
        for leg in ("neg-edge-null-waiter/kind", "neg-rerun-null-parent", "neg-handler-null-raised",
                    "neg-mu-watchless-refuses", "neg-mu-watchless-untouched"):
            self.assertIn("ok " + leg, out)
        self.assertLessEqual(len(Path(__file__).read_text().splitlines()), 140)


if __name__ == "__main__":
    unittest.main()
