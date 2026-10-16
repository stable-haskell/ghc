# SPDX-License-Identifier: Apache-2.0
"""Focused tests for the shared executable op's JDK gate (delta-2 #4).

check_java25 must require probe rc 0 AND an exact major-25 parse
(`version "25..."`); substring matching would accept JDK 250 or stray
25.-containing diagnostics. resolve_java must work with no inherited
JAVA_HOME via the install's recorded JDK. Stub interpreters only; no
real JDK needed, no network.
"""
from __future__ import annotations

import os
import stat
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_jvm  # noqa: E402


def stub_java(directory: Path, name: str, output: str, rc: int) -> str:
    """An executable stub answering `-version` with fixed text + rc."""
    path = directory / name
    path.write_text("#!/bin/sh\n"
                    f"printf '%s' {output!r} >&2\n"
                    f"exit {rc}\n", encoding="utf-8")
    path.chmod(path.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return str(path)


class Java25Gate(unittest.TestCase):
    def setUp(self) -> None:
        self.work = tempfile.TemporaryDirectory(prefix="demo-java25-")
        self.addCleanup(self.work.cleanup)
        self.base = Path(self.work.name)

    def test_exact_25_accepted(self) -> None:
        exe = stub_java(self.base, "java25",
                        'openjdk version "25.0.3" 2026-04-21 LTS\n', 0)
        self.assertIsNone(ghc_jvm.check_java25(exe))

    def test_jdk_250_refused(self) -> None:
        exe = stub_java(self.base, "java250",
                        'openjdk version "250.0-internal"\n', 0)
        err = ghc_jvm.check_java25(exe)
        self.assertIsNotNone(err)
        assert err is not None
        self.assertIn("25", err)

    def test_wrong_major_refused(self) -> None:
        exe = stub_java(self.base, "java21",
                        'openjdk version "21.0.5" 2024-10-15\n', 0)
        self.assertIsNotNone(ghc_jvm.check_java25(exe))

    def test_nonzero_probe_refused(self) -> None:
        exe = stub_java(self.base, "javabroken",
                        'openjdk version "25.0.3"\n', 1)
        err = ghc_jvm.check_java25(exe)
        self.assertIsNotNone(err)
        assert err is not None
        self.assertIn("rc=1", err)

    def test_stray_25_diagnostic_refused(self) -> None:
        exe = stub_java(self.base, "javastray",
                        "Error: launcher build 25.0-something failed\n", 0)
        self.assertIsNotNone(ghc_jvm.check_java25(exe))

    def test_unrunnable_refused_without_traceback(self) -> None:
        err = ghc_jvm.check_java25(str(self.base / "no-such-java"))
        self.assertIsNotNone(err)
        assert err is not None
        self.assertIn("not runnable", err)

    def test_resolve_java_env_wins(self) -> None:
        home = os.environ.get("JAVA_HOME")
        self.assertIsNotNone(home, "test needs ambient JAVA_HOME")
        assert home is not None
        self.assertEqual(ghc_jvm.resolve_java(Path("/nonexistent")),
                         str(Path(home) / "bin" / "java"))

    def test_resolve_java_recorded_without_env(self) -> None:
        prefix = self.base / "prefix"
        (prefix / "libexec" / "ghc-jvm").mkdir(parents=True)
        (prefix / "libexec" / "ghc-jvm" / "jdk-home.txt").write_text(
            "/nix/store/fake-jdk\n", encoding="utf-8")
        saved = os.environ.pop("JAVA_HOME", None)
        try:
            self.assertEqual(ghc_jvm.resolve_java(prefix),
                             "/nix/store/fake-jdk/bin/java")
        finally:
            if saved is not None:
                os.environ["JAVA_HOME"] = saved

    def test_resolve_java_path_fallback(self) -> None:
        saved = os.environ.pop("JAVA_HOME", None)
        try:
            self.assertEqual(ghc_jvm.resolve_java(self.base / "empty"), "java")
        finally:
            if saved is not None:
                os.environ["JAVA_HOME"] = saved


if __name__ == "__main__":
    unittest.main()
