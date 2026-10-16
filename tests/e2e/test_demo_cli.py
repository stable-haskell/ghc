# SPDX-License-Identifier: Apache-2.0
"""Wrapper-level CLI tests for jvm-unknown-java25-ghc (Goal 0028 demo lane D).

Pure wrapper behavior only: --help/--version text, usage gates, and the
missing-resource gate. No installed toolchain, no JVM run, no network.
The --help/--version cases run an isolated copy of the wrapper outside
the checkout, proving they need no git, no install tree, and no JDK.
"""
from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
try:
    from agent_env import sanitize_env
except ImportError:  # installed contexts without the helper keep a plain copy
    def sanitize_env(env=None):  # type: ignore[no-redef]
        return dict(env if env is not None else os.environ)
try:
    import procgroup
except ImportError:
    procgroup = None  # type: ignore[assignment]

WRAPPER = ROOT / "scripts" / "jvm_unknown_java25_ghc.py"
TIMEOUT = 60
MAIN_SOURCE = "module Main where\nmain :: IO ()\nmain = return ()\n"


class DemoCli(unittest.TestCase):
    def setUp(self) -> None:
        self.work = tempfile.TemporaryDirectory(prefix="demo-cli-")
        self.addCleanup(self.work.cleanup)
        self.base = Path(self.work.name)

    def invoke(self, *args: str, wrapper: Path = WRAPPER,
               extra_env: dict[str, str] | None = None,
               cwd: Path | None = None) -> subprocess.CompletedProcess:
        env = sanitize_env()
        env.pop("GHC_JVM_HOME", None)
        if extra_env:
            env.update(extra_env)
        argv = [sys.executable, str(wrapper), *args]
        home = str(cwd or self.base)
        if procgroup is not None:
            return procgroup.run(argv, cwd=home, env=env, timeout=TIMEOUT)
        return subprocess.run(argv, cwd=home, env=env, capture_output=True,
                              text=True, timeout=TIMEOUT)

    def isolated_copy(self) -> tuple[Path, Path]:
        """The wrapper alone in an empty directory: no checkout beside it."""
        box = self.base / "box"
        box.mkdir()
        copy = box / "jvm-unknown-java25-ghc"
        shutil.copy(WRAPPER, copy)
        return copy, box

    def test_help_names_prog_output_and_target(self) -> None:
        copy, box = self.isolated_copy()
        result = self.invoke("--help", wrapper=copy, cwd=box)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("jvm-unknown-java25-ghc", result.stdout)
        self.assertIn("-o", result.stdout)
        self.assertIn("jvm-unknown-java25", result.stdout)

    def test_version_is_truthful(self) -> None:
        copy, box = self.isolated_copy()
        result = self.invoke("--version", wrapper=copy, cwd=box)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("jvm-unknown-java25-ghc", result.stdout)
        self.assertIn("jvm-unknown-java25", result.stdout)
        self.assertNotIn("java21", result.stdout.lower())
        self.assertNotIn("java21", result.stderr.lower())

    def test_missing_source_is_a_usage_error(self) -> None:
        result = self.invoke()
        self.assertEqual(result.returncode, 2, result.stdout)
        self.assertIn("usage", result.stderr.lower())

    def test_non_haskell_source_is_a_usage_error(self) -> None:
        notes = self.base / "notes.txt"
        notes.write_text("not haskell\n", encoding="utf-8")
        result = self.invoke(str(notes))
        self.assertEqual(result.returncode, 2, result.stdout)
        self.assertIn(".hs", result.stderr)

    def test_unknown_option_is_a_usage_error(self) -> None:
        result = self.invoke("--bogus-option")
        self.assertEqual(result.returncode, 2, result.stdout)
        self.assertIn("unrecognized", result.stderr.lower())

    def test_bad_install_tree_reports_a_missing_resource(self) -> None:
        src = self.base / "Main.hs"
        src.write_text(MAIN_SOURCE, encoding="utf-8")
        empty = self.base / "empty-home"
        empty.mkdir()
        result = self.invoke(str(src), extra_env={"GHC_JVM_HOME": str(empty)})
        self.assertEqual(result.returncode, 2, result.stdout)
        self.assertIn("missing", result.stderr.lower())
        self.assertNotIn("Traceback", result.stderr)


if __name__ == "__main__":
    unittest.main()
