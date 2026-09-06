#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Comparer: variable fields pass; verdict/assertion changes fail."""
from __future__ import annotations

import importlib.util
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
_SPEC = importlib.util.spec_from_file_location(
    "compare_spike_artifacts", ROOT / "scripts/compare_spike_artifacts.py"
)
_MOD = importlib.util.module_from_spec(_SPEC)
assert _SPEC.loader is not None
_SPEC.loader.exec_module(_MOD)
compare_file = _MOD.compare_file
stack_stable = _MOD.stack_stable


STACK = """Goal 0001 / explicit stack spike (STACK-001..012)
jdk: 25.0.3+9-LTS
STACK-001  PASS
    PASS  no host StackOverflowError for deep self recursion
HOST-ENV measured thread=stack-spike-grading requested-stack=1m/1048576 bytes deepest-uncaught-accel-source-depth=800 sustained=yes nested-java-frames=801
HOST-ENV declared-flags xss=1m/1048576 bytes (-Xss1m) jit=on vm=OpenJDK 64-Bit Server VM 25.0.3+9-LTS info=mixed mode
HOST-ENV declared xss=1m/1048576 bytes (-Xss1m) jit=on (not -Xint)
HOST-ENV support=inside
JOINT stack: PASS-WITH-BOUND
"""

DEAD = """DEAD-001 status=PASS spec=determined obs=x
joint=PASS
"""


class CompareSpikeArtifactsTests(unittest.TestCase):
    def test_stack_nested_frames_is_variable(self) -> None:
        varied = STACK.replace("nested-java-frames=801", "nested-java-frames=802")
        self.assertEqual([], compare_file("stack", "results/stack-cases.txt", STACK, varied))

    def test_stack_joint_change_fails(self) -> None:
        varied = STACK.replace("JOINT stack: PASS-WITH-BOUND", "JOINT stack: FAIL-IMPLEMENTATION")
        self.assertTrue(compare_file("stack", "results/stack-cases.txt", STACK, varied))

    def test_stack_assertion_change_fails(self) -> None:
        varied = STACK.replace("STACK-001  PASS", "STACK-001  FAIL")
        self.assertTrue(compare_file("stack", "results/stack-cases.txt", STACK, varied))

    def test_stack_support_is_not_variable(self) -> None:
        # support= is the environment declaration the joint depends on.
        varied = STACK.replace("HOST-ENV support=inside", "HOST-ENV support=outside")
        self.assertTrue(compare_file("stack", "results/stack-cases.txt", STACK, varied))

    def test_stack_stable_keeps_host_env_keys(self) -> None:
        s = stack_stable(STACK)
        self.assertIn("HOST-ENV support=inside", s)
        self.assertIn("HOST-ENV declared xss=", s)
        self.assertIn("nested-java-frames=N", s)
        self.assertNotIn("nested-java-frames=801", s)

    def test_deadlock_joint_change_fails(self) -> None:
        varied = DEAD.replace("joint=PASS", "joint=FAIL-IMPLEMENTATION")
        self.assertTrue(compare_file("deadlock", "out/dead-outcomes.txt", DEAD, varied))

    def test_deadlock_identical_passes(self) -> None:
        self.assertEqual([], compare_file("deadlock", "out/dead-outcomes.txt", DEAD, DEAD))

    def test_storage_timing_is_variable(self) -> None:
        a = "joint=PASS-WITH-BOUND\nhost/alloc-chain          N=500   min=    5.181  med=   10.715\n"
        b = "joint=PASS-WITH-BOUND\nhost/alloc-chain          N=500   min=    9.000  med=   11.000\n"
        self.assertEqual([], compare_file("storage", "results/storage-measurements.txt", a, b))

    def test_storage_joint_change_fails(self) -> None:
        a = "joint=PASS-WITH-BOUND\nSELFTEST\tchecksum-guard\tPASS\tthrew: x\n"
        b = "joint=UNRESOLVED\nSELFTEST\tchecksum-guard\tPASS\tthrew: x\n"
        self.assertTrue(compare_file("storage", "results/guard-selftest.txt", a, b))

    def test_ffi_nix_store_hash_is_variable_under_lock(self) -> None:
        a = "cc_resolved_path      = /nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-clang-wrapper-21.1.8/bin/clang\njoint_ffi = PASS-WITH-BOUND\n"
        b = "cc_resolved_path      = /nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-clang-wrapper-21.1.8/bin/clang\njoint_ffi = PASS-WITH-BOUND\n"
        self.assertEqual([], compare_file("ffi", "results/toolchain.txt", a, b))

    def test_ffi_samples_field_is_graded(self) -> None:
        """samples= is no longer erased.

        Measured 2026-09-06 against spikes/ffi (src untouched): primary
        N=30 all samples=nonzero, release N=30 all samples=nonzero,
        full-suite b_first N=15 all samples=zero. N runs bound a flip at
        about 3/N and never establish zero; no flips were observed.
        e16190ae claims the zero on bCompletesBeforeAEntersCall and the
        nonzero on the primary are forced by construction. The comparer
        therefore treats a samples= change as a semantic mismatch.
        """
        a = (
            "FFI-006 b_first_start_order=r=1,samples=zero,"
            "holderAlwaysA=unobserved\njoint_ffi = PASS-WITH-BOUND\n"
        )
        b = (
            "FFI-006 b_first_start_order=r=1,samples=nonzero,"
            "holderAlwaysA=unobserved\njoint_ffi = PASS-WITH-BOUND\n"
        )
        self.assertTrue(compare_file("ffi", "results/ffi-cases.txt", a, b))
        self.assertEqual(
            [], compare_file("ffi", "results/ffi-cases.txt", a, a)
        )

    def test_ffi_joint_change_fails(self) -> None:
        a = "joint_ffi = PASS-WITH-BOUND\nFFI-001 disagreeing_keys=ok\n"
        b = "joint_ffi = FAIL-IMPLEMENTATION\nFFI-001 disagreeing_keys=ok\n"
        self.assertTrue(compare_file("ffi", "results/ffi-cases.txt", a, b))

    def test_unsupported_pid_is_variable(self) -> None:
        a = "--- mode=stale-stub\nUAF stale-stub before-close=42\n#  SIGSEGV (0xb) at pc=0x1, pid=1, tid=1\nexit=0\n"
        b = "--- mode=stale-stub\nUAF stale-stub before-close=42\n#  SIGSEGV (0xb) at pc=0x2, pid=9, tid=9\nexit=0\n"
        self.assertEqual([], compare_file("ffi", "results/unsupported-paths.txt", a, b))

    def test_ffi_measurement_values_are_variable(self) -> None:
        a = "FFI-006 gc_baseline_ms=6\nFFI-009 stale-stub_child_out=#  SIGSEGV pid=1\n"
        b = "FFI-006 gc_baseline_ms=99\nFFI-009 stale-stub_child_out=#  SIGSEGV pid=9\n"
        self.assertEqual([], compare_file("ffi", "results/ffi-measurements.txt", a, b))

    def test_ffi_measurement_key_change_fails(self) -> None:
        a = "FFI-006 gc_baseline_ms=6\n"
        b = "FFI-006 gc_was_skipped=1\n"
        self.assertTrue(compare_file("ffi", "results/ffi-measurements.txt", a, b))

    def test_unsupported_uaf_change_fails(self) -> None:
        a = "--- mode=stale-stub\nUAF stale-stub before-close=42\nexit=0\n"
        b = "--- mode=stale-stub\nUAF stale-stub before-close=99\nexit=0\n"
        self.assertTrue(compare_file("ffi", "results/unsupported-paths.txt", a, b))


if __name__ == "__main__":
    unittest.main()
