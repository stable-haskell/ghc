#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 oldmod87 triad: retired Java compiler Makefile module targets.

Behavioural checks go through the public `make -n` interface only (dry run:
no recipe executes, BUILD_ROOT is a temp dir). The `compiler` and
`compiler-test` attributes were removed from
scripts/jvm_module_build_fast.py, scripts/jvm_module_install_nix.py,
nix/jvm-modules.nix and flake.nix, so their Makefile recipes must be gone
(not replaced by dummies), while the real rts / rts-test / validator legs
and the jvm-fast / jvm aggregates over them stay.

Regression: `make -n compiler-build-fast` (and siblings) resolved and
printed a build recipe for a module the builders now refuse.
(+): rts, rts-test and validator fast/Nix legs still resolve to their
real builder commands; aggregates contain only those legs.
(-): every retired target name fails closed with "No rule to make target".
"""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RETIRED = (
    "compiler-build-fast",
    "compiler-test-build-fast",
    "compiler-build",
    "compiler-test-build",
    "jvm-build-fast",
    "jvm-test-build-fast",
)


def make_dry_run(target: str) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory(prefix="oldmod87-") as td:
        env = {**os.environ, "BUILD_ROOT": td}
        return subprocess.run(
            ["make", "--no-print-directory", "-n", target],
            cwd=str(ROOT), capture_output=True, text=True, env=env, timeout=60,
        )


class TestOldmod87Triad(unittest.TestCase):
    def test_regression_retired_targets_have_no_rule(self) -> None:
        for target in RETIRED:
            r = make_dry_run(target)
            self.assertNotEqual(r.returncode, 0, target)
            self.assertIn("No rule to make target", r.stdout + r.stderr, target)

    def test_positive_rts_and_validator_legs_still_resolve(self) -> None:
        expect = {
            "rts-build-fast": "jvm_module_build_fast.py rts",
            "rts-test-build-fast": "jvm_module_build_fast.py rts-test",
            "validator-build-fast": "jvm_module_build_fast.py validator",
            "rts-build": "jvm_module_install_nix.py rts",
            "rts-test-build": "jvm_module_install_nix.py rts-test",
        }
        for target, needle in expect.items():
            r = make_dry_run(target)
            self.assertEqual(r.returncode, 0, f"{target}: {r.stdout}{r.stderr}")
            self.assertIn(needle, r.stdout, target)

    def test_positive_aggregates_drop_only_the_compiler_leg(self) -> None:
        fast = make_dry_run("jvm-fast")
        self.assertEqual(fast.returncode, 0, fast.stderr)
        self.assertIn("jvm_module_build_fast.py rts", fast.stdout)
        self.assertIn("jvm_module_build_fast.py rts-test", fast.stdout)
        self.assertNotIn("jvm_module_build_fast.py compiler", fast.stdout)
        self.assertNotIn("ghc-jvm-compiler.jar", fast.stdout)
        nix = make_dry_run("jvm")
        self.assertEqual(nix.returncode, 0, nix.stderr)
        self.assertIn("jvm_module_install_nix.py rts", nix.stdout)
        self.assertIn("jvm_module_install_nix.py rts-test", nix.stdout)
        self.assertNotIn("jvm_module_install_nix.py compiler", nix.stdout)
        self.assertNotIn("ghc-jvm-compiler.jar", nix.stdout)

    def test_negative_retired_names_are_not_dummy_targets(self) -> None:
        # A dummy/alias would resolve under -n; retired names must not,
        # and the aggregates must not resurrect them transitively.
        for target in RETIRED:
            r = make_dry_run(target)
            self.assertNotEqual(r.returncode, 0, target)
            self.assertNotIn("jvm_module_build_fast.py compiler", r.stdout)
            self.assertNotIn("jvm_module_install_nix.py compiler", r.stdout)


if __name__ == "__main__":
    unittest.main()
