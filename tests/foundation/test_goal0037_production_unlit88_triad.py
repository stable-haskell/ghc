# SPDX-License-Identifier: Apache-2.0
"""The pinned frontend owns unlit. User -pgmL stays outside the adapter."""
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import ghc_testsuite_compiler_adapter as adapter
import run_upstream_runtests as runner


class UnlitRoute(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name)
        self.libdir = str(root / "lib")
        self.unlit = str(root / "e4-host-ghc" / "bin" / "unlit")
        Path(self.libdir).mkdir()
        Path(self.unlit).parent.mkdir(parents=True)
        Path(self.unlit).touch(mode=0o755)
        self.flags = runner.DEFAULT_COMPILER_ALWAYS_FLAGS.split()

    def test_regression_arith001_split_oracle(self):
        # Both the driver and recipe inherit this once via always_flags.
        override = runner.unlit_pgm_flag(self.libdir, self.unlit, exe_ghc="/stage1/ghc")
        args = self.flags + override.split() + ["-O0", "-o", "arith001", "arith001.hs"]
        self.assertEqual(adapter.compile_arguments(args.copy()), args)
        self.assertEqual(override, "")

    def test_positive_native_literate_override(self):
        self.assertEqual(runner.unlit_pgm_flag(self.libdir, self.unlit), "-pgmL" + self.unlit)
        baked = Path(self.libdir).parent / "bin" / "unlit"
        baked.parent.mkdir()
        baked.touch(mode=0o755)
        self.assertEqual(runner.unlit_pgm_flag(self.libdir, self.unlit), "")

    def test_negative_user_tool_override(self):
        for flag in ("-pgmL" + self.unlit, "-pgmL/other/tool", "-pgmL"):
            with self.subTest(flag=flag), self.assertRaises(adapter.AdapterError):
                adapter.compile_arguments(self.flags + [flag, "-o", "arith001", "arith001.hs"])
