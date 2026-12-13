#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 oldclient88 triad: retired Java-compiler-exclusive CHECK leaves.

Behavioural checks go through the public `make -n` interface only (dry run:
no recipe executes, BUILD_ROOT is a temp dir). The retired targets were
single-leg, wholly Java-only recipes invoking `ghcjvm.compiler.*` mains
under jvm/compiler (deleted for Goal 0037): no native/GHC oracle, no
rts-* leg, and no caller-supplied native-produced envelope. Their shared
.PHONY/.NOTPARALLEL lines keep the surviving rts-* siblings.

Regression: each retired name resolved under `make -n` and printed a java
recipe against compiler classes that no longer exist (several also named
the already-retired compiler-build-fast / compiler-test-build
prerequisites, so they were dangling before this slice).
(+): the independent runtime, native classfile and unified compiler tests remain runnable.
(-): removed recipes must not resolve as empty targets, including old plan and frame clients.
"""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RETIRED = (
    "compiler-assemble-loader-check",
    "compiler-module-code-writer-check",
    "compiler-module-stm-seq-check",
    "compiler-mvar-put-lifetime-check",
    "compiler-thunk-result-admission-check",
    "compiler-literal-range-admission-check",
    "compiler-constructor-layout-check",
    "compiler-string-hex-refusal-check",
    "compiler-case-alternative-admission-check",
    "compiler-ffi-check",
    "frame-evidence-checks",
    "queue2-void-checks",
    "compiler-envelope-long-check",
    "compiler-boxed-word-call-envelope-check",
    "compiler-wave26b-check",
    "compiler-plan-bridge-word-quot-rem-check",
    "compiler-program-jar-duplicate-check",
)


def make_dry_run(target: str) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory(prefix="oldclient88-") as td:
        env = {**os.environ, "BUILD_ROOT": td}
        return subprocess.run(
            ["make", "--no-print-directory", "-n", target],
            cwd=str(ROOT), capture_output=True, text=True, env=env, timeout=60,
        )


class TestOldclient88Triad(unittest.TestCase):
    def test_regression_retired_targets_have_no_rule(self) -> None:
        for target in RETIRED:
            r = make_dry_run(target)
            self.assertNotEqual(r.returncode, 0, target)
            self.assertIn(
                f"No rule to make target '{target}'.", r.stdout + r.stderr, target
            )

    def test_positive_surviving_siblings_still_resolve(self) -> None:
        expect = {
            "rts-mvar-put-lifetime-check": "ghcjvm.rts.MVarPutRegisterCheck",
            "rts-throwto-revoke-arbitration-check":
                "ghcjvm.rts.ThrowToRevokeArbitrationCheck",
            "rts-throwto-atomic-arbitration-check":
                "ghcjvm.rts.ThrowToAtomicArbitrationCheck",
            "rts-catch-mask-restore-check": "ghcjvm.rts.CatchMaskRestoreCheck",
        }
        for target, needle in expect.items():
            r = make_dry_run(target)
            self.assertEqual(r.returncode, 0, f"{target}: {r.stdout}{r.stderr}")
            self.assertIn(needle, r.stdout, target)

    def test_positive_unified_and_native_verifiers(self) -> None:
        for target, entry in (("compiler-test", "stage1-multilib-check"),
                              ("native-classfile-writer-check", "NativeClassFileWriterJvmCheck")):
            r = make_dry_run(target)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertIn(entry, r.stdout)
            self.assertNotIn("jvm/compiler-test", r.stdout)


if __name__ == "__main__":
    unittest.main()
