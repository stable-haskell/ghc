#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the DeadEnd/FMA 65-word capacity refusal repair.

Defect (job-0004 senior RCA): widening ``Abi.REGISTER_CAPACITY`` 64 -> 256
silently widened every symbolic compiler lane gate with it, so

* ``DeadEndTailCallCheck`` admitted 65-word / 65-ref result and argument
  banks (``AssertionError: 65 word results refuse on capacity ...``), and
* ``FmaRegMaterializeCheck`` linked the 65-result program instead of
  refusing it (``FAIL results65 still refused: linked, want refusal``) and
  routed 65-combined continuations through JOIN instead of the explicit
  RETURN prologue, so the 16-slot fiber completed with
  ``status=8 fault=null`` instead of faulting
  (``FAIL small-stack overcombined faults bounded`` -- 6 failed of 63).

Repair: ``Abi.ADMITTED_LANE_CAPACITY = 64`` (see Note [Frozen
admitted-lane capacity] in Abi) freezes the admitted JSTG lane ABI at
64/lane for the Admission top-level argument/result gates and the
Codegen continuation capacity + materialize combined gates, with
byte-identical refusal text; the physical 256 register file is untouched.

* regression: the exact previously-failing checks now pass end to end
  (Admission -> Codegen -> Linker -> Dispatcher execution).
* positive (+): 64-wide boundary shapes link, admit, route, complete and
  keep lane order with a balanced explicit stack.
* negative (-): 65-wide shapes refuse deterministically with the frozen
  capacity bytes, and the overcombined program faults with the exact
  ``stack limit exceeded`` message (never DONE, never silent).
"""

from __future__ import annotations

import os
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / ".build" / "jvm"
CP_DIRS = (BUILD / "rts", BUILD / "compiler", BUILD / "compiler-test")


def java_exe() -> str:
    home = os.environ.get("JAVA_HOME")
    if home:
        cand = Path(home) / "bin" / "java"
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    found = shutil.which("java")
    if found is None:
        raise unittest.SkipTest("no java runtime available")
    return found


def run_check(main: str) -> subprocess.CompletedProcess[str]:
    missing = [str(d) for d in CP_DIRS if not d.is_dir()]
    if missing:
        raise unittest.SkipTest(f"missing build outputs: {missing}")
    return subprocess.run(
        [java_exe(), "-Xmx1g", "-cp", os.pathsep.join(str(d) for d in CP_DIRS), main],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=600,
    )


class CapacityRegression(unittest.TestCase):
    """The exact job-0004 failures, now passing."""

    def test_deadend_tail_call_check_passes(self) -> None:
        r = run_check("ghcjvm.compiler.DeadEndTailCallCheck")
        self.assertEqual(r.returncode, 0, r.stderr[-3000:] + r.stdout[-3000:])
        self.assertIn("DeadEndTailCallCheck: 16 checks passed", r.stdout)

    def test_fma_reg_materialize_check_passes(self) -> None:
        r = run_check("ghcjvm.compiler.FmaRegMaterializeCheck")
        self.assertEqual(r.returncode, 0, r.stderr[-3000:] + r.stdout[-3000:])
        self.assertIn("0 failed", r.stdout)
        self.assertNotIn("FAIL", r.stdout)


class CapacityPositive(unittest.TestCase):
    """<= 64 links, admits, routes and completes end to end."""

    @classmethod
    def setUpClass(cls) -> None:
        r = run_check("ghcjvm.compiler.DeadEndTailCallCheck")
        assert r.returncode == 0, r.stderr[-3000:] + r.stdout[-3000:]
        cls.deadend = r.stdout
        f = run_check("ghcjvm.compiler.FmaRegMaterializeCheck")
        assert f.returncode == 0, f.stderr[-3000:] + f.stdout[-3000:]
        cls.fma = f.stdout

    def test_deadend_64plus64_result_lanes_admit(self) -> None:
        self.assertIn(
            "PASS 64+64 result lanes with a dead_end tail mismatch admit",
            self.deadend,
        )

    def test_deadend_64plus64_argument_lanes_admit(self) -> None:
        self.assertIn(
            "PASS 64+64 argument lanes with a dead_end tail mismatch admit",
            self.deadend,
        )

    def test_fma_64_combined_stays_on_join_fast_path(self) -> None:
        self.assertIn("ok w-fast64 stays on the JOIN fast path", self.fma)
        self.assertIn("ok r-fast64 stays on the JOIN fast path", self.fma)

    def test_fma_overcombined_takes_return_and_keeps_lanes(self) -> None:
        self.assertIn("ok w-tail takes the RETURN fallback", self.fma)
        self.assertIn("ok r-tail takes the RETURN fallback", self.fma)
        self.assertIn("ok w-tail f0=0 lanes forward", self.fma)
        self.assertIn("ok r-tail sel=1 lanes reversed", self.fma)
        self.assertIn("ok w-tail f0=0 empties the explicit stack", self.fma)

    def test_fma_join64_completes_on_small_stack(self) -> None:
        self.assertIn("ok small-stack join-64 completes", self.fma)


class CapacityNegative(unittest.TestCase):
    """65 refuses deterministically; the small-stack fault message survives."""

    @classmethod
    def setUpClass(cls) -> None:
        r = run_check("ghcjvm.compiler.DeadEndTailCallCheck")
        assert r.returncode == 0, r.stderr[-3000:] + r.stdout[-3000:]
        cls.deadend = r.stdout
        f = run_check("ghcjvm.compiler.FmaRegMaterializeCheck")
        assert f.returncode == 0, f.stderr[-3000:] + f.stdout[-3000:]
        cls.fma = f.stdout

    def test_deadend_65_results_refuse_on_capacity(self) -> None:
        self.assertIn(
            "PASS 65 word results refuse on capacity despite the dead_end tail call",
            self.deadend,
        )
        self.assertIn(
            "PASS 65 ref results refuse on capacity despite the dead_end tail call",
            self.deadend,
        )

    def test_deadend_65_arguments_refuse_on_capacity(self) -> None:
        self.assertIn(
            "PASS 65 word arguments refuse on capacity despite the dead_end tail call",
            self.deadend,
        )
        self.assertIn(
            "PASS 65 ref arguments refuse on capacity despite the dead_end tail call",
            self.deadend,
        )

    def test_fma_results65_still_refused(self) -> None:
        self.assertIn("ok results65 still refused", self.fma)
        self.assertIn("ok results65 manifest records the needle", self.fma)
        self.assertNotIn("linked, want refusal", self.fma)

    def test_fma_small_stack_overcombined_faults_bounded(self) -> None:
        # The Java oracle itself requires status != DONE and
        # faultMessage containing "stack limit exceeded"; this leg pins
        # that verdict so the exact fault text can never regress to
        # status=8 fault=null silently.
        self.assertIn("ok small-stack overcombined faults bounded", self.fma)


if __name__ == "__main__":
    unittest.main()
