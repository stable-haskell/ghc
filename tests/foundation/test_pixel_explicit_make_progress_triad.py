# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Exercise the two translations that otherwise erase explicit --make."""
import os
from pathlib import Path
import sys
import tempfile
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts"))
import ghc_testsuite_compiler_adapter as adapter
import unified_testsuite_argv as unified


class ExplicitMakeProgress(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.addCleanup(os.chdir, os.getcwd())
        os.chdir(tmp.name)
        self.boot = Path(tmp.name) / "boot.jar"
        self.boot.write_bytes(b"boot")
        for mod in ("SI34", "T8101b", "T6018fail", "Lib"):
            Path(mod + ".hs").write_text(f"module {mod} where\nx = 1\n")

    def translate(self, *args):
        forwarded = adapter.compile_arguments(list(args), production_lane=True)
        restored = adapter.restore_no_link_make(list(args), forwarded)
        return unified.production_argv(adapter._production_strip_inert(restored), self.boot)

    def test_regression_multimod(self):
        for args in [("SI34", "-fno-code"), ("T8101b", "-Wall", "-fno-code"),
                     ("T6018fail", "-no-hs-main", "-c")]:
            with self.subTest(args=args):
                out = self.translate("--make", *args)
                self.assertEqual(out.count("-v1"), 1)
                self.assertTrue(adapter._keep_make_progress(out))
                self.assertIn("-c", out)
                self.assertNotIn("--entry", out)

    def test_positive_response_file_and_user_verbosity(self):
        Path("args").write_text("--make -c Lib.hs -O1\n")
        out = self.translate("@args")
        self.assertEqual(out.count("-v1"), 1)
        self.assertIn("-O1", out)
        out = self.translate("--make", "-v0", "Lib", "-fno-code", "-v1")
        self.assertEqual([x for x in out if x.startswith("-v")], ["-v0", "-v1"])
        self.assertTrue(adapter._keep_make_progress(out))

    def test_negative_implicit_make_and_quiet(self):
        for args in [("-c", "Lib.hs"), ("-c", "Lib.hs", "-fno-code"),
                     ("--make", "-v0", "-fno-code", "Lib"),
                     ("--make", "-v0", "-c", "Lib.hs")]:
            with self.subTest(args=args):
                out = self.translate(*args)
                self.assertNotIn("-v1", out)
                self.assertFalse(adapter._keep_make_progress(out))
        with self.assertRaises(adapter.AdapterError):
            self.translate("--make", "--make", "-fno-code", "Lib")
