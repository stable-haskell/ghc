# SPDX-License-Identifier: Apache-2.0
"""Exercise compiler-only publication with a recording Cabal fixture."""
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]


class Stage1Compiler(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.build = Path(tmp.name).resolve()
        self.compiler = self.build / "stage1-compiler/ghc"
        self.compiler.parent.mkdir()
        self.compiler.write_bytes(b"previous")
        (self.build / "stage1").mkdir()
        for name in ("ghc", "ghcd"):
            (self.build / "stage1" / name).write_text(name)
        self.script("cabal", '''
echo "$@" >> "$WORK/log"
case "$1" in
  build) ;;
  list-bin) echo "$WORK/candidate" ;;
  *) exit 2 ;;
esac
''')
        self.script("candidate", '''
echo "$1" >> "$WORK/log"
case "$1" in
  --self-check|--info) test "$1" != "$FAIL" ;;
  --target=bogus) test "$1" = "$FAIL" ;;
  *) exit 2 ;;
esac
''')

    def script(self, name, body):
        path = self.build / name
        path.write_text("#!/bin/sh\nset -eu\n" + body)
        path.chmod(0o700)

    def invoke(self, fail=""):
        return subprocess.run(
            ["make", "-f", "mk/goal0037-stage12.mk", "-o", "prepare-src",
             "-o", "check-tools", "GHC=/usr/bin/false", f"BUILD={self.build}",
             f"CABAL={self.build}/cabal", "stage1-compiler"],
            cwd=ROOT, capture_output=True, timeout=20,
            env={"PATH": os.environ["PATH"], "WORK": str(self.build), "FAIL": fail},
        )

    def test_regression_build_only_one_driver(self):
        result = self.invoke()
        self.assertEqual(result.returncode, 0, result.stderr)
        build, query, *checks = (self.build / "log").read_text().splitlines()
        for cmd in (build, query):
            self.assertEqual([s for s in cmd.split() if s.startswith(("exe:", "lib:"))],
                             ["exe:ghc"])
            self.assertIn(f"--builddir={self.build}/dist-stage1", cmd)
        self.assertEqual(checks, ["--self-check", "--info", "--target=bogus"])

    def test_publish_separately(self):
        result = self.invoke()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(self.compiler.read_bytes(), (self.build / "candidate").read_bytes())
        for name in ("ghc", "ghcd"):
            self.assertEqual((self.build / "stage1" / name).read_text(), name)

    def test_failed_checks_preserve_previous_compiler(self):
        for flag in ("--self-check", "--info", "--target=bogus"):
            with self.subTest(flag=flag):
                self.assertNotEqual(self.invoke(flag).returncode, 0)
                self.assertEqual(self.compiler.read_bytes(), b"previous")


if __name__ == "__main__":
    unittest.main()
