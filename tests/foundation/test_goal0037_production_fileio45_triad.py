#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 fileio45: file-io-0.1.5 closure package support.

Regression: directory's Common runtime-imports
``System.File.OsPath.Internal.openFileWithCloseOnExec1`` (missing45),
but no file-io spec/tarball existed, so the batch refused it as
"not in the program".
Positive (+): all five POSIX cabal modules (4 exposed + other-module
Platform) resolve from the pinned offline tarball across the split
root + posix/ layout, with `-cpp` + cabal_macros MIN_VERSION CPP.
Negative (-): unknown modules/units resolve to nothing, the windows
Platform sibling gets no spec, and stale docs trip the canary.
Public APIs only; no builds (source resolution + tarball extraction).
"""
from __future__ import annotations
import sys
import tempfile
import unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as btc  # noqa: E402
UNIT = "file-io-0.1.5"
MODULES = ["System.File.OsPath", "System.File.OsPath.Internal",
           "System.File.PlatformPath", "System.File.PlatformPath.Internal",
           "System.File.Platform"]
TARBALL = Path("/nix/store/68i012dd53n7gl9i90fcwvx9hhj7pd3c-"
               "ghc-hackage-offline-tarballs/file-io-0.1.5.tar.gz")


class FileIo45Test(unittest.TestCase):
    def specs(self):
        return [s for s in btc.CLOSURE_SPECS if s[1] == UNIT]

    def test_regression_missing45_specs_now_present(self):
        got = {(s[0], s[3]) for s in self.specs()}
        want = {(f"{UNIT}_{m}.jstg.json", m) for m in MODULES}
        self.assertEqual(got, want)
        self.assertTrue(all(s[2] == "libraries/file-io" for s in self.specs()))

    def test_positive_tarball_flags_and_macros_wiring(self):
        self.assertEqual(btc.OOT_TARBALLS[UNIT], "file-io-0.1.5.tar.gz")
        self.assertTrue(btc._is_batch_unit(UNIT))
        self.assertEqual(btc.OOT_EXTRA_FLAGS.get(UNIT), ["-cpp"])
        self.assertIn(UNIT, btc.OOT_CABAL_MACROS_UNITS)
        self.assertEqual(btc.OOT_EXTRA_SRC_SUBDIRS.get(UNIT), ["posix"])
        self.assertNotIn(UNIT, btc.PACKAGE_UNIT_IDS)  # transitive dep only

    def test_positive_tarball_sources_split_layout(self):
        if not TARBALL.is_file():
            self.skipTest("pinned file-io tarball absent on this host")
        with tempfile.TemporaryDirectory(prefix="fileio45-") as td:
            root = btc._oot_tarball_root(UNIT, Path(td))
            self.assertIsNotNone(root)
            for mod in MODULES:
                src = btc._oot_module_source(root, UNIT, mod)
                self.assertIsNotNone(src, mod)
                self.assertTrue(src.is_file(), mod)
                self.assertEqual(src.suffix, ".hs", mod)
                want_dir = root / "posix" if mod == "System.File.Platform" else root
                self.assertTrue(str(src).startswith(str(want_dir) + "/"), mod)
                self.assertEqual(btc._oot_module_dir(root, UNIT, mod), want_dir)

    def test_negative_unknown_module_and_windows_sibling(self):
        with tempfile.TemporaryDirectory(prefix="fileio45-") as td:
            root = Path(td)
            (root / "posix/System/File").mkdir(parents=True)
            (root / "posix/System/File/Platform.hs").write_text("module X where\n")
            self.assertIsNone(btc._oot_module_source(root, UNIT, "System.File.Bogus"))
            self.assertIsNone(btc._oot_module_source(root, "bogus-9.9", "System.File.Platform"))
            # windows/ sibling never resolves to the posix source
            src = btc._oot_module_source(root, UNIT, "System.File.Platform")
            self.assertEqual(src, root / "posix/System/File/Platform.hs")
        mods = {s[3] for s in self.specs()}
        self.assertNotIn("System.File.Platform.Windows", mods)
        self.assertEqual(len(self.specs()), 5)

    def test_regression_and_negative_stale_canary(self):
        with tempfile.TemporaryDirectory(prefix="fileio45-") as td:
            self.assertIn(UNIT, btc._stale_batch_units(Path(td)))
            doc = Path(td) / "file-io-0.1.5_System.File.OsPath.Internal.jstg.json"
            doc.write_text('{"name":"openFileWithCloseOnExec"}', encoding="utf-8")
            self.assertIn(UNIT, btc._stale_batch_units(Path(td)))  # 2nd marker missing
            doc.write_text('{"name":"openFileWithCloseOnExec"}'
                           '{"name":"openBinaryFile"}', encoding="utf-8")
            self.assertNotIn(UNIT, btc._stale_batch_units(Path(td)))

    def test_positive_no_duplicate_spec_rows(self):
        names = [s[0] for s in self.specs()]
        self.assertEqual(len(names), len(set(names)))
        self.assertEqual({s[1] for s in self.specs()}, {UNIT})


if __name__ == "__main__":
    unittest.main()
