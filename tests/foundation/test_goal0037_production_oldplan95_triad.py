#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 oldplan95 triad: retired Java-compiler Makefile leaves >=6194.

Behaviour is exercised through the public ``make -n`` interface only
(dry run: no recipe executes, BUILD_ROOT is a temp dir). The retired
targets were each a single-leg, wholly Java-only recipe invoking a
``ghcjvm.compiler.*`` main from jvm/compiler (deleted for Goal 0037)
via the also-retired compiler-test-build[,-fast] drivers: no Haskell
leg, no RTS leg, no native/GHC oracle, and no remaining classfiles to
run against. They are removed outright (no dummy-exit stubs).

Regression: before this slice each name resolved under ``make -n`` and
printed a java recipe against compiler classes that no longer exist.
(+): the independent neighbours stay -- ``compiler-test`` (stage12
unified-compiler route), ``jstg-build``, and both Word quot/rem
siblings ``native-word-quot-rem-pipeline-check`` (real
Haskell/native/copied-JAR pipeline) and
``native-word-quot-rem-evidence-check`` (pure Python fixture/oracle
controls), which keep the quot/rem coverage without the Java compiler.
(-): every retired name fails closed with
"No rule to make target '<name>'." rather than a silent dummy success.

Note for integration: the older oldclient88 triad listed
queue2-void-checks / frame-evidence-checks as kept rules; this slice
supersedes that expectation and that test's kept-list needs updating
at merge (outside this slice's ownership).
"""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RETIRED = (
    "queue2-void-checks",
    "compiler-plan-target-record-check",
    "plan",
    "frame-evidence-checks",
    "native-word-quot-rem-compiler-check",
)

# Independent neighbours that must keep their real recipes.
SURVIVORS = {
    "compiler-test": "stage1-multilib-check",
    "jstg-build": "true",
    "native-word-quot-rem-pipeline-check": "NativeWordQuotRemPipeline.test_WordQuot",
    "native-word-quot-rem-evidence-check": "WordQuotRemEvidenceChecks",
}


def make_dry_run(target: str) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory(prefix="oldplan95-") as td:
        env = {**os.environ, "BUILD_ROOT": td}
        return subprocess.run(
            ["make", "--no-print-directory", "-n", target],
            cwd=str(ROOT), capture_output=True, text=True, env=env, timeout=60,
        )


class TestOldplan95Triad(unittest.TestCase):
    def test_regression_retired_targets_have_no_rule(self) -> None:
        for target in RETIRED:
            r = make_dry_run(target)
            out = r.stdout + r.stderr
            self.assertNotEqual(r.returncode, 0, target)
            self.assertIn(f"No rule to make target '{target}'.", out, target)
            self.assertNotIn("jvm/compiler", out, target)

    def test_positive_independent_neighbours_still_resolve(self) -> None:
        for target, needle in SURVIVORS.items():
            r = make_dry_run(target)
            self.assertEqual(r.returncode, 0, f"{target}: {r.stdout}{r.stderr}")
            self.assertIn(needle, r.stdout, target)

    def test_negative_survivors_carry_no_retired_compiler_recipe(self) -> None:
        for target in SURVIVORS:
            r = make_dry_run(target)
            self.assertNotIn("ghcjvm.compiler.", r.stdout, target)
            self.assertNotIn("/jvm/compiler:", r.stdout, target)


if __name__ == "__main__":
    unittest.main()
