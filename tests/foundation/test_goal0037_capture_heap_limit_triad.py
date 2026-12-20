# SPDX-License-Identifier: Apache-2.0
"""The unified compiler reports an exhausted compiler heap exactly once."""
import hashlib
import os
import subprocess
import sys
from pathlib import Path
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts"))
from ghc_testsuite_compiler_adapter import bmstg_cache_env
from tests.foundation.test_goal0037_production_installedcold78_triad import (
    InstalledCompilerFixture,
)


class CaptureHeapLimit(InstalledCompilerFixture):
    def _compile(self, name, source, limit, ok):
        land = self.workdir(name)
        (land / (name + ".hs")).write_bytes(source)
        boot = self.libexec / "boot.jar"
        args = ["--target=jvm", "--rts-abi=production", "--boot-jar", str(boot),
                "-c", "-v0", name + ".hs", "+RTS", limit, "-RTS"]
        # Use the same private namespace as the adapter. An explicit
        # output path would load the entire boot index before capture.
        cache = bmstg_cache_env(
            hashlib.sha256(self.ghc.read_bytes()).hexdigest(),
            hashlib.sha256(boot.read_bytes()).hexdigest(),
            self.libexec / "rts-classes", args, root=self.cwd / "bmstg")
        self.assertTrue(cache)
        res = subprocess.run([str(self.ghc), *args], cwd=land, timeout=180,
                             capture_output=True, env={**self.child, **cache})
        self.assertFalse(self.hits.exists())
        self.assertEqual(bool(list(land.rglob("*.jar"))), ok, res.stderr[-1000:])
        self.assertEqual(res.returncode == 0, ok, res.stderr[-1000:])
        return res

    def test_regression_compiler_heap_limit(self):
        root = os.environ.get("GHC_SRC") or os.environ.get("GHC_PINNED_SRC")
        if not root:
            self.skipTest("pinned GHC testsuite required")
        corpus = Path(root) / "testsuite/tests/rts/T25198"
        res = self._compile("T25198", (corpus / "T25198.hs").read_bytes(),
                            "-M8M", False)
        self.assertEqual(res.returncode, 1)
        self.assertEqual(res.stdout, b"")
        self.assertEqual(res.stderr, (corpus / "T25198.stderr").read_bytes())

    def test_positive_sufficient_heap(self):
        res = self._compile("Small", b"module Small where\nx :: Int\nx = 42\n",
                            "-M2G", True)
        self.assertEqual((res.stdout, res.stderr), (b"", b""))

    def test_negative_ordinary_source_error(self):
        res = self._compile("Bad", b'module Bad where\nx :: Int\nx = "heap overflow"\n',
                            "-M2G", False)
        self.assertEqual(res.returncode, 1)
        self.assertIn(b"Bad.hs:3:", res.stderr)
        self.assertIn(b"error:", res.stderr)
        self.assertNotIn(b"use +RTS -M", res.stderr)


if __name__ == "__main__":
    unittest.main()
