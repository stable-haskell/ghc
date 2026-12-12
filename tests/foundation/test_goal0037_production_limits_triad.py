# SPDX-License-Identifier: Apache-2.0
"""Exercise the actual RTS arguments used by production_boot_jar.sh."""
import os
from pathlib import Path
import subprocess
import unittest

ROOT = Path(__file__).resolve().parents[2]
EXE = Path(os.environ.get("GHC_JVM_EXE_GHC", ROOT / ".build/goal0037/stage1/ghc"))


class BootHeapLimitTest(unittest.TestCase):
    def invoke(self, *flags):
        if not EXE.is_file() and "GHC_JVM_EXE_GHC" not in os.environ:
            self.skipTest("build stage1 or set GHC_JVM_EXE_GHC")
        return subprocess.run(
            [str(EXE), "+RTS", *flags, "-RTS", "--numeric-version"],
            capture_output=True, timeout=10,
            env={k: v for k, v in os.environ.items() if k != "GHCRTS"})

    def test_regression_production_boot_args(self):
        run = self.invoke("-M9600m", "-s")
        self.assertEqual(run.returncode, 0, run.stderr[:500])
        self.assertEqual(run.stdout.strip(), b"9.14.1")
        self.assertIn(b"bytes allocated in the heap", run.stderr)

    def test_positive_tighter_heap(self):
        run = self.invoke("-M64m")
        self.assertEqual(run.returncode, 0, run.stderr[:500])
        self.assertEqual(run.stdout.strip(), b"9.14.1")

    def test_negative_invalid_limit_before_dispatch(self):
        run = self.invoke("-Mnonsense")
        self.assertNotEqual(run.returncode, 0)
        self.assertEqual(run.stdout, b"")
        self.assertIn(b"error in RTS option -Mnonsense", run.stderr)
