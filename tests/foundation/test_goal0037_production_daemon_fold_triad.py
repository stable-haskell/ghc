# SPDX-License-Identifier: Apache-2.0
"""Compile the real daemon and a shadowing mutation under the Make warning policy."""
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[2]
DAEMON = ROOT / "native-hs/codegen/PureCompilerDaemon.hs"


class DaemonFold(unittest.TestCase):
    def test_identity_fold_builds_without_shadowing(self):
        ghc = os.environ.get("GHC_JVM_STANDALONE_GHC") or shutil.which("ghc")
        if not ghc:
            self.skipTest("requires standalone GHC")
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / DAEMON.name
            command = [ghc, "--make", "-fno-code", "-fwrite-interface", "-Wall",
                       "-Werror", "-outputdir", tmp, "-v0"]
            for root in ("codegen", "driver", "mstg", "plan", "jstg"):
                command.append("-i" + str(ROOT / "native-hs" / root))

            def check(source):
                return subprocess.run([*command, str(source)], cwd=tmp, text=True,
                                      timeout=600, capture_output=True)

            # Regression and positive. Compile the real call graph with strict
            # warnings. The original 'lines' binder failed with GHC-63397.
            clean = check(DAEMON)
            self.assertEqual(clean.returncode, 0, clean.stderr[-2000:])
            original = DAEMON.read_text(encoding="utf-8")
            prefix, sep, body = original.partition("foldShaIdentity rows = do")
            self.assertTrue(sep)
            body = body.replace("frames <-", "lines <-", 1).replace(
                "BS.concat frames", "BS.concat lines", 1)
            # Negative. Restore exactly the original binder without changing the
            # digest expression. It must still fail for shadowing, not a typo.
            path.write_text(prefix + sep + body, encoding="utf-8")
            refused = check(path)
            self.assertNotEqual(refused.returncode, 0)
            self.assertIn("-Wname-shadowing", refused.stderr)
            self.assertIn("lines", refused.stderr)
