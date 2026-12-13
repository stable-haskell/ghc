# SPDX-License-Identifier: Apache-2.0
"""The split native oracle stores ghc-pkg separately from its global DB."""
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]


class OracleDb(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.top = Path(tmp.name)
        self.g = self.top / "bin/ghc"
        self.lib = self.top / "lib"
        self.db = self.lib / "package.conf.d"
        self.db.mkdir(parents=True)
        (self.lib / "settings").touch()
        self.pkg = self.top / "e4-host-ghc/bin/ghc-pkg"
        self.script(self.g, f'[ "$1" = --print-libdir ] && echo "{self.lib}" || echo 9.14')
        self.script(self.pkg, f'''case "$1" in
          --version) echo "GHC package manager version 9.14" ;;
          "--global-package-db={self.db}") test "$2" = --global && test "$3" = field && echo "$4-9.14" ;;
          *) exit 1 ;;
        esac''')
        self.script(self.top / "bin/ghc-pkg-9.14", "exit 42")

    @staticmethod
    def script(path, body):
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("#!/bin/sh\n" + body + "\n")
        path.chmod(0o700)

    def make(self, *args):
        env = dict(HOME=str(self.top), PATH=f"{self.top}/bin:{os.environ['PATH']}")
        return subprocess.run(["make", "-f", "mk/goal0037-stage12.mk",
            f"PINNED_GHC={self.g}", "UNAME_S=Darwin", *args], cwd=ROOT,
            text=True, capture_output=True, timeout=30, env=env)

    def test_regression_ambient_tool_never_replaces_oracle(self):
        result = self.make("check-tools")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn(f"GHC_PKG={self.pkg} ", result.stdout)

    def test_positive_both_stages_and_rebuild_use_same_database(self):
        for target in ("stage1", "stage2", "stage2-deterministic-rebuild"):
            result = self.make("-n", target)
            self.assertEqual(result.returncode, 0, result.stderr)
            lines = [line for line in result.stdout.splitlines() if "--with-hc-pkg" in line]
            self.assertTrue(lines)
            for line in lines:
                self.assertIn(f"--with-hc-pkg={self.pkg}", line)
                self.assertIn(f"--package-db={self.db}", line)

    def test_negative_explicit_wrong_version_or_empty_database(self):
        bad = self.top / "bad"
        self.script(bad, 'echo "GHC package manager version 9.14.1"')
        self.assertNotEqual(self.make(f"GHC_PKG_914={bad}", "check-tools").returncode, 0)
        self.script(self.pkg, 'test "$1" = --version && echo "GHC package manager version 9.14"')
        result = self.make("check-tools")
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("package database", result.stderr)
