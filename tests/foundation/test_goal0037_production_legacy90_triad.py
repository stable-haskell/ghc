#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 legacy90 triad: legacy Java-jar installs retired to unified.

Behavioural checks go through the public `make` interface only: real
guard runs that must refuse before any install work, and dry runs
(`make -n`) of the preserved unified/native paths. All writes stay
in temporary dirs; no builds or program runs beyond make itself.

Regression: `install-demo-resources` copied ghc-jvm-compiler.jar and
ghc-jvm-validator.jar (from the retired jvm/compiler toolchain) into
PREFIX/libexec/ghc-jvm/jvm/; `install-native-cli` installed a native
CLI whose installed layout requires those same jars; and
`install-demo-native` layered that CLI install on install-demo. With
jvm/compiler deleted, none can produce its historic layout, so each
must fail closed with an actionable diagnostic instead of silently
succeeding or installing a different product under the same name.
(+): install-demo still delegates to install-unified with the same
PREFIX, install-unified still dry-runs clean, and the independent C
supervisor build (supervisor-build) is retained untouched.
(-): missing PREFIX, supplied CLI/supervisor binaries, and a
pre-existing PREFIX with sentinel content all refuse with originals
retained and nothing installed.
"""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

RETIRED = ("install-demo-resources", "install-native-cli", "install-demo-native")


def run_make(args: list[str], prefix: str | None,
             extra: dict[str, str] | None = None,
             makefile: str | None = None) -> subprocess.CompletedProcess[str]:
    argv = ["make", "--no-print-directory"]
    if makefile is not None:
        argv += ["-f", makefile]
    argv += args
    if prefix is not None:
        argv.append(f"PREFIX={prefix}")
    with tempfile.TemporaryDirectory(prefix="legacy90-build-") as td:
        env = {**os.environ, "BUILD_ROOT": td}
        env.pop("PREFIX", None)
        if extra:
            env.update(extra)
        return subprocess.run(
            argv, cwd=str(ROOT), capture_output=True, text=True,
            env=env, timeout=120,
        )


class TestLegacy90Triad(unittest.TestCase):
    def test_regression_retired_targets_refuse_and_install_nothing(self) -> None:
        for target in RETIRED:
            with self.subTest(target=target), \
                    tempfile.TemporaryDirectory(prefix="legacy90-") as td:
                prefix = Path(td) / "prefix"
                r = run_make([target], str(prefix))
                out = r.stdout + r.stderr
                self.assertNotEqual(r.returncode, 0, f"{target}: {out}")
                self.assertIn("retired:", out)
                self.assertIn("ghc-jvm-compiler.jar", out)
                self.assertIn("make install-demo PREFIX=<abs dir>", out)
                self.assertNotIn("installed to", out)
                self.assertFalse(prefix.exists(), f"{target} created {prefix}")

    def test_positive_install_demo_still_delegates_to_unified(self) -> None:
        with tempfile.TemporaryDirectory(prefix="legacy90-") as td:
            prefix = str(Path(td) / "prefix")
            r = run_make(["-n", "install-demo"], prefix)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertEqual(r.stdout.count("install-unified"), 1)
            self.assertIn("-f mk/goal0037-install.mk install-unified", r.stdout)
            self.assertIn(f'PREFIX="{prefix}"', r.stdout)

    def test_positive_install_unified_dry_run_preserved(self) -> None:
        with tempfile.TemporaryDirectory(prefix="legacy90-") as td:
            prefix = str(Path(td) / "prefix")
            r = run_make(["-n", "install-unified"], prefix,
                         makefile="mk/goal0037-install.mk")
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertIn("install_unified.sh", r.stdout)

    def test_positive_independent_supervisor_build_retained(self) -> None:
        r = run_make(["-n", "supervisor-build"], None)
        self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
        self.assertIn("supervisor.c", r.stdout)

    def test_negative_missing_prefix_still_refuses(self) -> None:
        for target in RETIRED:
            with self.subTest(target=target):
                r = run_make([target], None)
                self.assertNotEqual(r.returncode, 0)
                self.assertIn("retired:", r.stdout + r.stderr)

    def test_negative_supplied_binaries_do_not_bypass_retirement(self) -> None:
        with tempfile.TemporaryDirectory(prefix="legacy90-") as td:
            prefix = Path(td) / "prefix"
            r = run_make(
                ["install-native-cli"], str(prefix),
                extra={"NATIVE_JAR_BIN": "/bin/true",
                       "SUPERVISOR_BIN": "/bin/true"},
            )
            self.assertNotEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertIn("retired:", r.stdout + r.stderr)
            self.assertFalse(prefix.exists())

    def test_negative_existing_prefix_sentinel_retained(self) -> None:
        with tempfile.TemporaryDirectory(prefix="legacy90-") as td:
            prefix = Path(td) / "prefix"
            prefix.mkdir(parents=True)
            sentinel = prefix / "sentinel.txt"
            sentinel.write_text("original\n", encoding="utf-8")
            r = run_make(["install-demo-native"], str(prefix),
                         extra={"NATIVE_JAR_BIN": "/bin/true"})
            out = r.stdout + r.stderr
            self.assertNotEqual(r.returncode, 0, out)
            self.assertIn("retired:", out)
            self.assertEqual(sentinel.read_text(encoding="utf-8"), "original\n")
            # No unified install may be layered in before the refusal.
            self.assertFalse((prefix / "bin" / "ghc").exists())


if __name__ == "__main__":
    unittest.main()
