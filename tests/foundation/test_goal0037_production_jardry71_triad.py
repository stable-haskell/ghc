# SPDX-License-Identifier: Apache-2.0
"""GNU make must never execute the recursive compiler build on a dry run."""
import os
from pathlib import Path
import subprocess
import tempfile
import unittest


class JarHelloDryRun(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        self.jar = self.root / "output file.jar"
        self.build = self.root / "new build"
        self.exe = self.root / "missing-ghc"
        self.jdk = self.root / "jdk"
        (self.jdk / "bin").mkdir(parents=True)
        (self.jdk / "bin/java").symlink_to("/usr/bin/false")

    def invoke(self, *args):
        return subprocess.run(
            ["make", *args, "jar-hello", f"JAR_OUT={self.jar}", f"BUILD_ROOT={self.build}"],
            cwd=Path(__file__).resolve().parents[2], timeout=25,
            env=dict(PATH=os.environ["PATH"], HOME=str(self.root),
                     JAVA_HOME=str(self.jdk), GHC_JVM_EXE_GHC=str(self.exe)),
            capture_output=True, text=True)

    def test_regression_dry_run_keeps_existing_output(self):
        self.jar.write_bytes(b"last known good")
        result = self.invoke("-n")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(self.jar.read_bytes(), b"last known good")
        self.assertFalse(self.build.exists())

    def test_positive_dry_run_plans_valid_alternate_entry(self):
        result = self.invoke("-n", "FIXTURE=othermain", "MAIN_IS=Other.start")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("scripts/production_jar_hello.sh", result.stdout)
        self.assertFalse(self.jar.exists())
        self.assertFalse(self.build.exists())

    def test_negative_real_build_refuses_missing_explicit_exe(self):
        self.jar.write_bytes(b"last known good")
        result = self.invoke()
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("explicit exe:ghc", result.stderr)
        self.assertEqual(self.jar.read_bytes(), b"last known good")
        self.assertFalse(self.build.exists())
