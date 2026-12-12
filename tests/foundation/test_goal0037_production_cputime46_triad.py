# SPDX-License-Identifier: Apache-2.0
"""Resolve the CPU clock that file-io's System.File.Platform imports."""
from pathlib import Path
import sys
import unittest

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts"))
import build_testsuite_closure as closure

BASE = "base-4.22.0.0"


class ClockInputs(unittest.TestCase):
    def test_regression_file_platform_imports(self):
        names = [m for _, unit, _, m in closure.CLOSURE_SPECS if unit == BASE]
        for mod in ("System.CPUTime", "System.CPUTime.Posix.RUsage",
                    "System.CPUTime.Posix.ClockGetTime", "System.CPUTime.Utils"):
            self.assertEqual(names.count(mod), 1, mod)

    def test_pinned_base_headers_and_sources(self):
        if not closure.PINNED_GHC.is_file():
            self.skipTest("pinned native oracle unavailable")
        self.assertIn(BASE, closure.OOT_HSC_UNITS)
        dirs = [Path(p) for p in closure._oot_generated_includes(BASE)]
        for header in ("HsBaseConfig.h", "HsFFI.h"):
            self.assertTrue(any((d / header).is_file() for d in dirs), header)
        for _, unit, rel, mod in closure.CLOSURE_SPECS:
            if unit == BASE and mod.startswith("System.CPUTime"):
                root = closure.PINNED_SOURCE / rel
                self.assertIsNotNone(closure._oot_module_source(root, unit, mod), mod)

    def test_unrelated_unit_cannot_borrow_the_clock_headers(self):
        self.assertEqual(closure._oot_generated_includes(BASE + "-foreign"), [])
        root = closure.PINNED_SOURCE / "libraries/base/src"
        self.assertIsNone(closure._oot_module_source(root, BASE, "System.CPUTime.NoSuchClock"))
