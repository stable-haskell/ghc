# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad (w307-06): AsyncHarness/MessageThrowTo guards.

Regression legs (failed before the fix):
- reg.deferred-mi-*: LOST-deferred request under MASKED_INTERRUPTIBLE on a
  different interruptible wait was undeliverable until unmask.
- reg.direct-pin-mi-*: legacy direct throwTo pin reported
  non-interruptible, contradicting ThrowToBlocker/clearBlock direct pin.
- reg.enqueue-{raised,released}-refused: enqueuePrepared placed claimed
  requests on pending, surfacing later as double-delivery faults.
- reg.deferred-overwrite-keeps-pending: overwrite fault consumed the
  request via claimRaised before the fault verdict.
Positive legs cover unmasked delivery, pending enqueue, token carriage.
Negative legs: same-lost-wait hold, MU/UNINTERRUPTIBLE hold, exactly-once
claims, null message components, wild Interruptibility ordinal.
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
RTS_CLASSES = ROOT / ".build" / "jvm" / "rts"
CHECK_SRC = ROOT / "jvm" / "rts" / "test" / "ghcjvm" / "rts" / "AsyncThrowToW307Check.java"

REGRESSION_LEGS = (
    "reg.deferred-mi-deliverable",
    "reg.deferred-mi-delivers",
    "reg.direct-pin-mi-deliverable",
    "reg.direct-pin-mi-delivers",
    "reg.enqueue-raised-refused",
    "reg.enqueue-released-refused",
    "reg.deferred-overwrite-faults",
    "reg.deferred-overwrite-keeps-pending",
)
POSITIVE_LEGS = (
    "pos.harness-present",
    "pos.enqueue-revoked-refused",
    "pos.enqueue-pending-accepted",
    "pos.deferred-overwrite-releasable",
    "pos.mu-holds",
    "pos.unmasked-delivers",
    "pos.interruptibility-ordinals",
    "pos.msg-blocked-token-carried",
)
NEGATIVE_LEGS = (
    "neg.deferred-same-wait-holds",
    "neg.enqueue-null-refused",
    "neg.claim-exactly-once",
    "neg.mi-uninterruptible-holds",
    "neg.asyncreq-null-ex",
    "neg.interruptibility-wild-ordinal",
    "neg.msg-throwto-null-sender",
    "neg.msg-bh-null-token",
    "neg.msg-wakeup-null-token",
    "neg.msg-shutdown-null-target",
    "neg.msg-blocked-null-ex",
    "neg.asyncresume-not-top-faults",
)


def _java() -> str:
    found = shutil.which("java")
    if found:
        return found
    return "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3/bin/java"


class W307RtsAsyncThrowToTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        if not (RTS_CLASSES / "ghcjvm" / "rts" / "AsyncHarness.class").is_file():
            raise unittest.SkipTest("RTS classes absent; run make rts-build-fast first")
        cls._tmp = tempfile.TemporaryDirectory()
        cls.check_dir = cached_javac(
            [CHECK_SRC], classpath=[RTS_CLASSES], cache_root=Path(cls._tmp.name) / "cache"
        )

    @classmethod
    def tearDownClass(cls):
        cls._tmp.cleanup()

    def _run_check(self) -> subprocess.CompletedProcess:
        env = {k: v for k, v in os.environ.items() if k != "GHCRTS"}
        env.pop("JAVA_TOOL_OPTIONS", None)
        cp = f"{self.check_dir}{os.pathsep}{RTS_CLASSES}"
        return subprocess.run(
            [_java(), "--enable-native-access=ALL-UNNAMED", "-Xmx512m", "-cp", cp,
             "ghcjvm.rts.AsyncThrowToW307Check"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=180, env=env,
        )

    def test_regression_deferred_masked_and_claimed_enqueue(self):
        p = self._run_check()
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        self.assertIn("w307-check PASS", p.stdout)
        for leg in REGRESSION_LEGS:
            self.assertIn(f"ok {leg}", p.stdout)

    def test_positive_delivery_shapes(self):
        p = self._run_check()
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for leg in POSITIVE_LEGS:
            self.assertIn(f"ok {leg}", p.stdout)

    def test_negative_fail_closed(self):
        p = self._run_check()
        self.assertEqual(p.returncode, 0, p.stdout + p.stderr)
        for leg in NEGATIVE_LEGS:
            self.assertIn(f"ok {leg}", p.stdout)


if __name__ == "__main__":
    unittest.main()
