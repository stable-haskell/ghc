#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 gate90 triad: compiler gate is the genuine exe:ghc path.

Behavioural checks go through the public `make` interface only, with
BUILD_ROOT in a temp dir. Positive legs are dry runs (`make -n`):
nothing builds. Negative legs run for real but fail on the first
recipe line (missing pinned env) before any delegation executes.

Regression (fail-first): `compiler-test` invoked the retired Java
check client ghcjvm.compiler.CompilerAbiCheck from jvm/compiler, and
`unified-compiler-build` / `unified-compiler-build-fast` had no rule at all, so
`check-compiler` dangled on a missing prerequisite.
(+): unified-compiler-build-fast/build/test and check-compiler resolve to the
stage12 exe:ghc production legs (stage1 build, stage2-config-check,
stage1-multilib-check) with no ghcjvm.compiler client anywhere.
(-): a missing or empty PINNED_GHC fails closed (exit != 0, refusal
message) and never reaches the stage12 delegation; a bare PATH ghc
is not substituted for the pinned compiler.
"""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
STAGE12 = "mk/goal0037-stage12.mk"
JAVA_CLIENT = "ghcjvm.compiler."


def run_make(target: str, extra: list[str], dry: bool) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory(prefix="gate90-") as td:
        env = {**os.environ, "BUILD_ROOT": td}
        args = ["make", "--no-print-directory"]
        if dry:
            args.append("-n")
        args += [target, *extra]
        return subprocess.run(
            args, cwd=str(ROOT), capture_output=True, text=True, env=env, timeout=60,
        )


class TestGate90Triad(unittest.TestCase):
    def test_regression_no_java_client_and_build_rules_exist(self) -> None:
        for target in ("unified-compiler-build", "unified-compiler-build-fast", "compiler-test"):
            r = run_make(target, [], dry=True)
            out = r.stdout + r.stderr
            self.assertEqual(r.returncode, 0, f"{target}: {out}")
            self.assertNotIn(JAVA_CLIENT, out, target)
            self.assertNotIn("jvm/compiler", out.replace("\\", "/"), target)
            self.assertIn(STAGE12, out, target)

    def test_positive_stage12_production_legs_resolve(self) -> None:
        expect = {
            "unified-compiler-build-fast": f"{STAGE12} stage1 ",
            "unified-compiler-build": "stage2-config-check",
            "compiler-test": "stage1-multilib-check",
            "check-compiler": "stage1-multilib-check",
        }
        for target, needle in expect.items():
            r = run_make(target, [], dry=True)
            out = r.stdout + r.stderr
            self.assertEqual(r.returncode, 0, f"{target}: {out}")
            self.assertIn(needle, out, target)
            self.assertNotIn(JAVA_CLIENT, out, target)

    def test_negative_missing_pinned_ghc_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory(prefix="gate90-") as td:
            absent = str(Path(td) / "no-such-pinned-ghc")
            for target in ("unified-compiler-build-fast", "unified-compiler-build", "compiler-test"):
                r = run_make(target, [f"PINNED_GHC={absent}"], dry=False)
                out = r.stdout + r.stderr
                self.assertNotEqual(r.returncode, 0, target)
                self.assertIn("refusing to substitute", out, target)
                # Guard fired first: no stage12 delegation was executed.
                self.assertNotIn(f"{STAGE12} stage1", out, target)
                self.assertNotIn("stage1-multilib-check PINNED_GHC", out, target)

    def test_negative_empty_pinned_ghc_fails_closed(self) -> None:
        for target in ("unified-compiler-build-fast", "compiler-test"):
            r = run_make(target, ["PINNED_GHC="], dry=False)
            out = r.stdout + r.stderr
            self.assertNotEqual(r.returncode, 0, target)
            self.assertIn("refusing to substitute", out, target)


if __name__ == "__main__":
    unittest.main()
