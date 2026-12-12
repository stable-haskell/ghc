# SPDX-License-Identifier: Apache-2.0
"""Exercise the same Cabal resolver that publishes stage1 and stage2."""
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]


class CabalListBin(unittest.TestCase):
    def resolve(self, prefix="", status=0, path=None, executable=True):
        with tempfile.TemporaryDirectory() as td:
            base = Path(td)
            tool = base / "cabal"
            source = base / "store with spaces/ghc"
            source.parent.mkdir()
            source.write_text("compiler fixture")
            source.chmod(0o700 if executable else 0o600)
            tool.write_text('#!/bin/sh\nset -eu\ntest "$1" = list-bin && test "$2" = exe:ghc || exit 12\n'
                            'printf "%s%s\\n" "$MSG" "$BINPATH"\nexit "$RC"\n')
            tool.chmod(0o700)
            out = base / "published"
            env = dict(os.environ, MSG=prefix, BINPATH=str(source) if path is None else path,
                       RC=str(status), OUT=str(out))
            run = subprocess.run(["make", "-f", "mk/goal0037-stage12.mk", "-f", "-",
                                  "resolve-test", f"CABAL={tool}"], cwd=ROOT, env=env,
                                 input="resolve-test:\n\t@set -eu; $(call copy-stage-exe,,ghc,$(OUT))\n",
                                 timeout=30, capture_output=True, text=True)
            self.assertEqual(run.returncode == 0, out.exists(), run.stderr)
            if out.exists():
                self.assertEqual(out.read_bytes(), source.read_bytes())
            return run.returncode

    def test_linux9_status_line(self):
        self.assertEqual(self.resolve("Package ghcd-0.1.0.0 is up to date with build result: "
                                      "BuildResult {buildResultDocs = DocsNotTried, "
                                      "buildResultTests = TestsNotTried, buildResultLogFile = Nothing}\n"), 0)

    def test_plain_absolute_path_with_spaces(self):
        self.assertEqual(self.resolve(), 0)

    def test_bad_status_or_unusable_path(self):
        self.assertNotEqual(self.resolve(status=4), 0)
        self.assertNotEqual(self.resolve(executable=False), 0)
        for path in ("", "relative/ghc", "/nonexistent/goals/ghc"):
            self.assertNotEqual(self.resolve(path=path), 0)
