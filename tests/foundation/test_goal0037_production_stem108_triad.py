#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 stem108 triad: lowercase extensionless source roots.

Regression: ``production_argv`` refused literal stems ``rn017``,
``rn052`` and ``mod132`` (files ``rn017.hs`` etc. whose module is
not the file stem) with "roots must be .hs/.lhs sources or module
names", before any cwd/-i lookup.
Positive (+): such stems resolve to existing ``.hs``/``.lhs`` under
``-i`` dirs then cwd (``.hs`` before ``.lhs``), including a ``-i``
following the root; valid dotted module names still resolve.
Negative (-): missing stems and unsafe stems (path separators,
dot/leading-dot, flag-like, trailing dot, bad characters) refuse.
Behavioural via public ``production_argv`` only."""
from __future__ import annotations
import os, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; sys.path.insert(0, str(ROOT / "scripts"))
import unified_testsuite_argv as argv_mod  # noqa: E402
PREFIX = ["--make", "--target=jvm", "--rts-abi=production", "--boot-jar"]

class ProductionStem108Test(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory(prefix="stem108-")
        self.addCleanup(tmp.cleanup)
        self.dir = Path(tmp.name)
        self.boot = self.dir / "boot-archive.jar"; self.boot.write_bytes(b"jar")
        self.old_cwd = Path.cwd(); self.addCleanup(os.chdir, self.old_cwd)
        os.chdir(self.dir)
    def write(self, rel):
        p = self.dir / rel; p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text("module X where\n"); return p
    def translate(self, args):
        return argv_mod.production_argv(list(args), self.boot)

    def test_regression_rn017_rn052_mod132_exact(self):
        self.write("rn017.hs"); self.write("src/rn052.lhs")
        self.write("src/mod132.hs")
        got = self.translate(["-c", "rn017"])
        self.assertEqual(got[:4], PREFIX[1:] + [str(self.boot)])
        self.assertEqual(got[4:], ["-c", "rn017.hs"])
        got = self.translate(["-i", "src", "-c", "rn052", "mod132"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-i", "src", "-c", "src/rn052.lhs",
                                   "src/mod132.hs"])
        # A following -i still resolves an earlier stem root.
        got = self.translate(["-c", "mod132", "-isrc"])
        self.assertEqual(got[:4], PREFIX[1:] + [str(self.boot)])
        self.assertEqual(got[4:], ["-c", "src/mod132.hs", "-isrc"])
    def test_positive_stem_ordering_and_module_names_kept(self):
        self.write("src/my-stem.hs"); self.write("src/my-stem.lhs")
        self.write("my-stem.hs"); self.write("src/only_lhs.lhs")
        self.write("src/Pkg/Bar.lhs"); self.write("Top.hs")
        got = self.translate(["-i", "src", "-c", "my-stem", "only_lhs",
                              "Pkg.Bar", "Top"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
        self.assertEqual(got[5:], ["-i", "src", "-c", "src/my-stem.hs",
                                   "src/only_lhs.lhs", "src/Pkg/Bar.lhs",
                                   "Top.hs"])
        self.assertEqual(got[:5], [*PREFIX, str(self.boot)])
    def test_negative_missing_stems_refuse(self):
        self.write("rn017.hs")
        for args in (["-c", "lower99"], ["-i", "src", "-c", "rn052"],
                     ["-c", "rn017x"]):
            with self.subTest(args=args), self.assertRaises(ValueError):
                self.translate(args)
    def test_negative_unsafe_stems_refuse(self):
        # Even with a like-named file present, unsafe spellings refuse.
        self.write("rn017.hs"); self.write("src/rn017.hs")
        for bad in ("../rn017", "sub/rn017", "..\\rn017", ".rn017",
                    "rn017.", "rn017$", "-rn017", "..", "."):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                self.translate(["-c", bad])

if __name__ == "__main__":
    unittest.main()
