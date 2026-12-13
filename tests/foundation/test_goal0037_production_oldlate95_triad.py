#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 oldlate95 triad: retired Java-compiler wave targets (Makefile
5630-6110 slice). Behaviour is exercised only through the public
``make -n`` interface (dry run: no recipe executes, BUILD_ROOT is a
temp dir), following the oldclient88 pattern.

Regression: each retired ``compiler-wave*``/compiler-only name previously
resolved under ``make -n`` and printed ``ghcjvm.compiler.*`` recipes
against ``jvm/compiler`` classes deleted for Goal 0037, with dangling
``compiler-build-fast``/``compiler-test-build-fast`` prerequisites.
(+): the genuine RTS legs of the mixed wave18/24/27 targets survive on
independent ``rts-wave*-check`` targets depending only on
``rts-build-fast rts-test-build-fast`` with the rts:rts-test classpath
(wave18 Truffle + Python parity leg, wave24 Async/Weak/AnnotateStack,
wave27 SelfCheck), and the RTS sibling ``rts-jar-duplicate-check``
still resolves without the retired compiler sibling.
(-): every retired name fails closed with "No rule to make target".
"""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
RTS_CP = "{root}/jvm/rts:{root}/jvm/rts-test"

RETIRED = (
    "compiler-s0-managed-span-check",
    "compiler-wave-perf-check",
    "wave20-addr-hoist-check",
    "compiler-wave15-check",
    "compiler-wave16-check",
    "compiler-pruned-index-check",
    "compiler-wave17-check",
    "compiler-wave18-check",
    "compiler-wave26a-check",
    "compiler-wave20-check",
    "compiler-wave24-check",
    "compiler-nofib-e-check",
    "compiler-wave22a-check",
    "compiler-wave25-check",
    "compiler-wave27-check",
    "compiler-wave22b-crossmodule-condy-check",
    "compiler-closedworld-crossmodule-check",
    "compiler-wave11-codegen-perf-check",
    "compiler-weak-qual-source-check",
    "compiler-boot-closure-services-check",
    "compiler-bco-reflection-qual-check",
    "compiler-multi-unit-package-qual-check",
    "compiler-program-jar-duplicate-check",
    "compiler-plan-bridge-word-quot-rem-check",
)

# target -> substrings that must appear in its dry-run output
POSITIVE = {
    "rts-wave18-check": (
        "ghcjvm.rts.Wave18TrufflePeAndValhallaMultiReturnCheck",
        "test_wave18_native_hs_parity_and_warm_daemon",
    ),
    "rts-wave24-check": (
        "ghcjvm.rts.AsyncCheck",
        "ghcjvm.rts.WeakCheck",
        "ghcjvm.rts.AnnotateStackCheck",
    ),
    "rts-wave27-check": ("ghcjvm.rts.SelfCheck",),
    "rts-jar-duplicate-check": ("ghcjvm.rts.JarDuplicateCheck",),
}

FORBIDDEN = (
    "ghcjvm.compiler.",
    "$(BUILD_ROOT)/jvm/compiler:",
    "$(BUILD_ROOT)/jvm/compiler-test",
    "compiler-test-build-fast",
    "compiler-build-fast",
)


def make_dry_run(target: str) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory(prefix="oldlate95-") as td:
        env = {**os.environ, "BUILD_ROOT": td}
        return subprocess.run(
            ["make", "--no-print-directory", "-n", f"BUILD_ROOT={td}", target],
            cwd=str(ROOT), capture_output=True, text=True, env=env, timeout=60,
        )


class TestOldlate95Triad(unittest.TestCase):
    def test_regression_retired_targets_have_no_rule(self) -> None:
        for target in RETIRED:
            r = make_dry_run(target)
            self.assertNotEqual(r.returncode, 0, target)
            self.assertIn(f"No rule to make target '{target}'.", r.stdout + r.stderr)

    def test_positive_rts_legs_survive_on_independent_targets(self) -> None:
        for target, needles in POSITIVE.items():
            r = make_dry_run(target)
            self.assertEqual(r.returncode, 0, f"{target}: {r.stdout} {r.stderr}")
            for needle in needles:
                self.assertIn(needle, r.stdout, f"{target} missing {needle}")
            # RTS legs run on the rts:rts-test classpath only.
            self.assertIn(RTS_CP.format(root=r.args[-2].split("=", 1)[1]), r.stdout, target)

    def test_negative_no_compiler_refs_in_surviving_wave_dry_runs(self) -> None:
        for target in POSITIVE:
            out = make_dry_run(target).stdout
            for bad in FORBIDDEN:
                self.assertNotIn(bad, out, f"{target} still references {bad}")

    def test_negative_unknown_target_fails_closed_like_retired(self) -> None:
        # Harness discrimination: a never-existent name fails the same way,
        # so the regression assertion above cannot pass vacuously.
        r = make_dry_run("oldlate95-never-existed-check")
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("No rule to make target 'oldlate95-never-existed-check'.",
                      r.stdout + r.stderr)


if __name__ == "__main__":
    unittest.main()
