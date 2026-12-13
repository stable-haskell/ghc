#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 withdraw88 triad: legacy demo install retired to unified.

Behavioural checks go through the public `make` interface only: dry
runs (`make -n`, which still expands the sub-make into
mk/goal0037-install.mk without executing it) and guard-only real runs
that refuse before any install work. All writes stay in temp dirs.

Regression: `make -n install-demo` installed the Python legacy wrapper
(jvm_unknown_java25_ghc.py, *-legacy-py, libexec Python modules) and
the Java launcher (scripts/jvm_java_toolchain.sh with
ghc-jvm-compiler.jar on its classpath); `install-demo-java` required
that compiler jar in the prefix.
(+): install-demo delegates once to `mk/goal0037-install.mk
install-unified` with the same PREFIX (stage1 exe + validated assets
selected by that target/script), then links the historic command name
to bin/ghc with a same-directory filesystem symlink (no shell facade);
install-demo-java resolves through install-demo and adds only its own
alias link into the same prefix.
(-): missing PREFIX, a pre-existing alias target, and a relative
PREFIX all fail closed before any install, originals retained.
"""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

FORBIDDEN = (
    "jvm_unknown_java25_ghc.py",
    "jvm-unknown-java25-ghc-legacy-py",
    "jvm_java_toolchain.sh",
    "ghc-jvm-compiler.jar",
    "install-demo-resources",
    "jvm_module_build_fast.py validator",
    "ghc_jvm.py",
)


def run_make(args: list[str], prefix: str | None) -> subprocess.CompletedProcess[str]:
    argv = ["make", "--no-print-directory", *args]
    if prefix is not None:
        argv.append(f"PREFIX={prefix}")
    with tempfile.TemporaryDirectory(prefix="withdraw88-build-") as td:
        env = {**os.environ, "BUILD_ROOT": td}
        env.pop("PREFIX", None)
        return subprocess.run(
            argv, cwd=str(ROOT), capture_output=True, text=True,
            env=env, timeout=120,
        )


class TestWithdraw88Triad(unittest.TestCase):
    def test_regression_no_java_launcher_or_python_packaging(self) -> None:
        with tempfile.TemporaryDirectory(prefix="withdraw88-") as td:
            prefix = str(Path(td) / "prefix")
            for target in ("install-demo", "install-demo-java"):
                r = run_make(["-n", target], prefix)
                self.assertEqual(r.returncode, 0, f"{target}: {r.stdout}{r.stderr}")
                for needle in FORBIDDEN:
                    self.assertNotIn(needle, r.stdout, f"{target} still emits {needle}")

    def test_positive_delegates_to_unified_same_prefix(self) -> None:
        with tempfile.TemporaryDirectory(prefix="withdraw88-") as td:
            prefix = str(Path(td) / "prefix")
            r = run_make(["-n", "install-demo"], prefix)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertIn("-f mk/goal0037-install.mk install-unified", r.stdout)
            self.assertIn(f'PREFIX="{prefix}"', r.stdout)
            self.assertIn("ln -s ghc", r.stdout)
            self.assertIn("bin/jvm-unknown-java25-ghc", r.stdout)
            # Exactly one unified delegation; bin/ghc comes from it, so
            # no facade copy/install of any wrapper may appear.
            self.assertEqual(r.stdout.count("install-unified"), 1)
            self.assertNotIn("install -m 755 scripts/", r.stdout)

    def test_positive_java_target_aliases_into_same_prefix(self) -> None:
        with tempfile.TemporaryDirectory(prefix="withdraw88-") as td:
            prefix = str(Path(td) / "prefix")
            r = run_make(["-n", "install-demo-java"], prefix)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertEqual(r.stdout.count("install-unified"), 1)
            self.assertIn('PREFIX="' + prefix + '"', r.stdout)
            self.assertIn("ln -s ghc", r.stdout)
            self.assertIn("bin/jvm-unknown-java25-ghc-java", r.stdout)

    def test_negative_missing_prefix_refuses(self) -> None:
        r = run_make(["install-demo"], None)
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("PREFIX=<dir> is required", r.stdout + r.stderr)

    def test_negative_existing_alias_refused_and_retained(self) -> None:
        with tempfile.TemporaryDirectory(prefix="withdraw88-") as td:
            prefix = Path(td) / "prefix"
            bindir = prefix / "bin"
            bindir.mkdir(parents=True)
            alias = bindir / "jvm-unknown-java25-ghc"
            alias.write_text("original\n", encoding="utf-8")
            r = run_make(["install-demo"], str(prefix))
            self.assertNotEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertIn("refusing to overwrite", r.stdout + r.stderr)
            self.assertEqual(alias.read_text(encoding="utf-8"), "original\n")
            self.assertFalse((bindir / "ghc").exists())

    def test_negative_relative_prefix_refused_by_unified(self) -> None:
        r = run_make(["install-demo"], "relative/prefix")
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("not an absolute path", r.stdout + r.stderr)


if __name__ == "__main__":
    unittest.main()
