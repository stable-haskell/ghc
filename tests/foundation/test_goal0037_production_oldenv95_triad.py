#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 oldenv95 triad: retired Java-compiler blocks in Makefile
lines 709-730 and 1199-1799 (owned region).

Behavioural checks go through the public ``make -n`` interface only
(dry run: no recipe executes, BUILD_ROOT is a temp dir).

Regression: each retired name previously resolved under ``make -n`` and
printed a java recipe against ``ghcjvm.compiler.*`` classes under the
deleted jvm/compiler tree, usually depending on the already-retired
compiler-build-fast / compiler-test-build-fast prerequisites.
(+): surviving runnable legs still resolve -- the pure-Haskell CAS
Slice 1 leg (check-cas-slice1 via check-cas-slice1-build, now without
the Java cross-check), CAS Slice 3 / RTS legs, the native-* siblings of
the retired compiler-native-* consumers, and neighbours of the deleted
709-730 blocks (rts-build-fast, validator-build-fast).
(-): every retired name fails closed with
"No rule to make target '<name>'." and check-cas-slice1's dry run
contains no retired prerequisite, classpath, or --java-cp argument.

Risks: compiler-plan-collection-check keeps a .PHONY declaration at
Makefile line ~1154 outside the owned region (harmless, coordinator to
trim); test_goal0037_production_oldclient88_triad still lists three of
these names as kept-rule exclusions and needs coordinator update.
"""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RETIRED = (
    "compiler-envelope-long-check",
    "compiler-native-local-function-envelope-check",
    "compiler-boxed-word-call-envelope-check",
    "compiler-boxed-word-call-public-info-check",
    "compiler-plan-collection-check",
    "check-cas-slice2",
    "compiler-wave26b-check",
    "compiler-hot-outliner-budget-check",
    "compiler-wave28eg-check",
    "compiler-module-scheduling-envelope-check",
    "compiler-native-list-constructor-check",
    "compiler-native-lazy-list-take-check",
    "compiler-native-lexical-thunk-check",
    "compiler-native-fma-worker-check",
)


def make_dry_run(target: str) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory(prefix="oldenv95-") as td:
        env = {**os.environ, "BUILD_ROOT": td}
        return subprocess.run(
            ["make", "--no-print-directory", "-n", target],
            cwd=str(ROOT), capture_output=True, text=True, env=env,
            timeout=60,
        )


class TestOldenv95Triad(unittest.TestCase):
    def test_regression_retired_targets_have_no_rule(self) -> None:
        for target in RETIRED:
            r = make_dry_run(target)
            self.assertNotEqual(r.returncode, 0, target)
            self.assertIn(
                f"No rule to make target '{target}'.",
                r.stdout + r.stderr, target,
            )

    def test_positive_surviving_legs_still_resolve(self) -> None:
        expect = {
            "rts-build-fast": "jvm_module_build_fast.py rts",
            "validator-build-fast": "jvm_module_build_fast.py validator",
            "check-cas-slice3": "ghcjvm.rts.WaveCasSlice3CausalJfrCheck",
            "native-list-constructor-envelope-check":
                "ghc-jvm-module-envelope",
            "native-lazy-list-take-check": "ModuleLazyListTakePlanCheck",
            "native-lexical-thunk-check": "ModuleLexicalThunkRouteCheck",
            "native-fma-worker-check": "fma-worker-check",
        }
        for target, needle in expect.items():
            r = make_dry_run(target)
            self.assertEqual(r.returncode, 0, f"{target}: {r.stdout}{r.stderr}")
            self.assertIn(needle, r.stdout, target)

    def test_positive_cas_slice1_pure_haskell_leg_survives(self) -> None:
        r = make_dry_run("check-cas-slice1")
        self.assertEqual(r.returncode, 0, f"{r.stdout}{r.stderr}")
        self.assertIn("mstg-cas-hasher-check", r.stdout)
        self.assertIn("MstgCasHasherCheck.hs", r.stdout)

    def test_negative_cas_slice1_no_retired_refs(self) -> None:
        r = make_dry_run("check-cas-slice1")
        out = r.stdout + r.stderr
        for bad in ("compiler-build-fast", "compiler-test-build-fast",
                    "jvm/compiler", "ghcjvm.compiler", "--java-cp"):
            self.assertNotIn(bad, out)


if __name__ == "__main__":
    unittest.main()
