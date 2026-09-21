# SPDX-License-Identifier: Apache-2.0
"""W1.1-r3: A′ harness module smoke (no expectDefect; SUT = real RTS)."""
from __future__ import annotations

import os
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BUILD_ROOT = Path(os.environ.get("BUILD_ROOT", ROOT / ".build")).resolve()
CP = f"{BUILD_ROOT / 'jvm' / 'rts'}:{BUILD_ROOT / 'jvm' / 'rts-test'}"
JAVA = os.environ.get("JAVA", "java")


def _java(*main_and_args: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [JAVA, "-cp", CP, *main_and_args],
        cwd=str(ROOT),
        text=True,
        capture_output=True,
        check=False,
        timeout=180,
    )


def _require_classpath() -> None:
    rts = BUILD_ROOT / "jvm" / "rts" / "ghcjvm" / "rts" / "Fiber.class"
    harness = (
        BUILD_ROOT / "jvm" / "rts-test" / "ghcjvm" / "rts" / "HarnessSeamDriver.class"
    )
    if not rts.is_file() or not harness.is_file():
        raise AssertionError(
            f"RTS/harness classes missing under {BUILD_ROOT}/jvm; "
            "run make rts-test-build-fast first (fail, not skip)"
        )


class TestAPrimeDriver(unittest.TestCase):
    def test_smoke_exit_zero(self) -> None:
        _require_classpath()
        proc = _java("ghcjvm.rts.HarnessSeamDriver")
        self.assertEqual(proc.returncode, 0, msg=proc.stdout + proc.stderr)
        self.assertIn("harness-seam-ok", proc.stdout)
        self.assertNotIn("expectDefect", proc.stdout)

    def test_gate_holds_invariants(self) -> None:
        _require_classpath()
        proc = _java("ghcjvm.rts.HarnessSeamDriver", "--gate")
        out = proc.stdout + proc.stderr
        self.assertEqual(proc.returncode, 0, msg=out)
        self.assertIn("ok HarnessSeamDriver gate layer2", out)
        self.assertNotIn("expectDefect", out)
        # Never print ok for an observed defect.
        self.assertNotIn("ok defect", out.lower())

    def test_list_declared_count(self) -> None:
        _require_classpath()
        proc = _java("ghcjvm.rts.HarnessSeamDriver", "--list")
        lines = [ln for ln in proc.stdout.splitlines() if ln.strip()]
        self.assertGreaterEqual(len(lines), 9)

    def test_applies_when_vocabulary(self) -> None:
        _require_classpath()
        proc = _java("ghcjvm.rts.HarnessSeamDriver", "--gate")
        self.assertIn("appliesWhen skipped=", proc.stdout)

    def test_oracle_skipped_declared(self) -> None:
        _require_classpath()
        proc = _java("ghcjvm.rts.HarnessSeamDriver", "--gate")
        self.assertIn("SKIPPED-ORACLE-PENDING", proc.stdout)

    def test_lock_order_residual_named(self) -> None:
        _require_classpath()
        proc = _java("ghcjvm.rts.HarnessSeamDriver", "--gate")
        self.assertIn("W1.1-lock-order-checker", proc.stdout)

    def test_ou8_observation(self) -> None:
        _require_classpath()
        proc = _java("ghcjvm.rts.HarnessSeamDriver", "--ou8")
        self.assertEqual(proc.returncode, 0, msg=proc.stdout + proc.stderr)
        self.assertIn("OU-8", proc.stdout)

    def test_rc4_gate_sample(self) -> None:
        _require_classpath()
        proc = _java("ghcjvm.rts.Rc4RealThreadLitmus", "all", "400")
        out = proc.stdout + proc.stderr
        self.assertEqual(proc.returncode, 0, msg=out)
        self.assertIn("ok rc4 correct path", out)
        self.assertIn("ok rc4 plant", out)
        self.assertIn("ok rc4 plain", out)
        self.assertIn("ok rc4 global-lock control", out)
        self.assertIn("threads=2", out)

    def test_no_expect_defect_in_makefile_gate(self) -> None:
        mk = (ROOT / "Makefile").read_text(encoding="utf-8")
        # Narrow: rts-wait-litmus / check-rts-conc recipes must not mention expectDefect.
        start = mk.find("rts-wait-litmus:")
        self.assertGreater(start, 0)
        chunk = mk[start : start + 800]
        self.assertNotIn("expectDefect", chunk)


if __name__ == "__main__":
    unittest.main()
