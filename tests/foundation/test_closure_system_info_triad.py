#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""SystemInfoTest requires the actual base definition of fullCompilerVersion."""
from __future__ import annotations

import re
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))
import build_testsuite_closure as closure  # noqa: E402

BASE_UNIT = "base-4.22.0.0"
INFO_SPEC = ("System.Info.jstg.json", BASE_UNIT,
             "libraries/base/src", "System.Info")
INFO_MARKER = ("System.Info.jstg.json", '"name":"fullCompilerVersion"')


def defines_top_level(source: Path, binder: str) -> bool:
    text = source.read_text(encoding="utf-8")
    return re.search(rf"^{re.escape(binder)}(?![A-Za-z0-9_'])",
                     text, re.M) is not None


def fresh_unit_dir(root: Path, unit: str) -> Path:
    by_file: dict[str, list[str]] = {}
    for filename, substring in closure.OOT_REQUIRED_CONTENT[unit]:
        by_file.setdefault(filename, []).append(substring)
    for filename, substrings in by_file.items():
        (root / filename).write_text(
            " ".join(substrings) + "\n", encoding="utf-8")
    return root


class SystemInfoTriadTest(unittest.TestCase):
    def test_regression_system_info_is_in_the_base_closure(self):
        self.assertEqual(closure.CLOSURE_SPECS.count(INFO_SPEC), 1)

    def test_positive_system_info_source_defines_refused_binder(self):
        src = closure.PINNED_SOURCE / "libraries/base/src/System/Info.hs"
        self.assertTrue(src.is_file(), src)
        text = src.read_text(encoding="utf-8")
        self.assertIn("module System.Info", text)
        self.assertIn("fullCompilerVersion", text)
        self.assertTrue(defines_top_level(src, "fullCompilerVersion"))
        self.assertTrue(defines_top_level(src, "compilerVersion"))
        # The defining ghc-internal Version type it constructs.
        self.assertIn("GHC.Internal.Data.Version", text)

    def test_positive_canaries_exact_binders(self):
        self.assertIn(INFO_MARKER,
                      closure.OOT_REQUIRED_CONTENT[BASE_UNIT])

    def test_negative_stale_system_info_trips_base_rebuild(self):
        with tempfile.TemporaryDirectory(prefix="api56-info-") as td:
            fresh_unit_dir(Path(td), BASE_UNIT)
            self.assertNotIn(BASE_UNIT,
                             closure._stale_batch_units(Path(td)))
            (Path(td) / INFO_SPEC[0]).write_text(
                '{"name":"$wfullCompilerVersion"}\n', encoding="utf-8")
            self.assertIn(BASE_UNIT,
                          closure._stale_batch_units(Path(td)))

    def test_negative_missing_system_info_trips_base_rebuild(self):
        with tempfile.TemporaryDirectory(prefix="api56-info-") as td:
            fresh_unit_dir(Path(td), BASE_UNIT)
            (Path(td) / INFO_SPEC[0]).unlink()
            self.assertIn(BASE_UNIT,
                          closure._stale_batch_units(Path(td)))

    def test_negative_no_duplicate_filenames_or_identities(self):
        files = [s[0] for s in closure.CLOSURE_SPECS]
        pairs = [(s[1], s[3]) for s in closure.CLOSURE_SPECS]
        self.assertEqual(len(files), len(set(files)))
        self.assertEqual(len(pairs), len(set(pairs)))


if __name__ == "__main__":
    unittest.main()
