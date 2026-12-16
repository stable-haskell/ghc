#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: w266 adapter ``-package`` parity with JarMain.

Live 3-Mac temurin-jar/normal shards (16400df9c) still hit
``unsupported -package value 'directory'`` (likewise ``exceptions``,
``parsec``, ``transformers``): those units sat only in the adapter's
evidence-gated discoverable universe, so unevidenced space/``=``
spellings refused -- even though the refusal message listed them as
riding, and ``JarMain.hs`` ``bootPackages`` already exact-matches all
26 GHC 9.14 boot units. Fix: ``_W266_BOOT_PACKAGES`` (the exact 26)
rides unevidenced in both spellings; versioned forms (``ghc-9.14``)
are not bare units and refuse, exactly like ``JarMain``.

* regression: the four live units ride unevidenced, both spellings;
* positive (+): all 26 boot units ride, both spellings, with and
  without package-db evidence;
* negative (-): ``foobar-1.0`` / ``boguspkg`` / ``ghc-9.14`` /
  ``containers-0.8`` refuse (even with forged evidence), empty and
  missing ``-package`` values refuse, and ``-package-id`` /
  ``-package-db`` stays refused fail-closed (``-hide-package``
  rides its own bare boot lane).
"""

from __future__ import annotations

import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_compiler_adapter as adapter

BOOT_PACKAGES = frozenset({
    "jvm-boot", "template-haskell", "bytestring", "ghc-prim", "ghc",
    "ghc-bignum", "stm",
    "containers", "array", "binary", "deepseq", "directory",
    "exceptions", "filepath", "ghc-boot", "ghc-boot-th", "ghc-heap",
    "ghc-internal", "mtl", "parsec", "pretty", "process", "text",
    "time", "transformers", "unix", "base",
})
LIVE_REFUSALS = ("directory", "exceptions", "parsec", "transformers")


def _argv(unit: str) -> tuple[list[str], list[str]]:
    return (["-package", unit], ["-package=" + unit])


class RegressionTest(unittest.TestCase):
    """The exact live shard refusals, failing before this slice."""

    def test_regression_live_units_ride_unevidenced(self):
        for unit in LIVE_REFUSALS:
            for flags in _argv(unit):
                with self.subTest(flags=flags):
                    self.assertEqual(
                        adapter.compile_arguments(["-c", "M.hs", *flags]),
                        ["-O0", "-c", "M.hs", *flags])


class PositiveTest(unittest.TestCase):
    """All 26 JarMain boot units ride in both spellings."""

    def test_positive_all_boot_units_ride_unevidenced(self):
        for unit in sorted(BOOT_PACKAGES):
            for flags in _argv(unit):
                with self.subTest(flags=flags):
                    self.assertEqual(
                        adapter.compile_arguments(["-c", "M.hs", *flags]),
                        ["-O0", "-c", "M.hs", *flags])

    def test_positive_all_boot_units_ride_with_evidence(self):
        for unit in sorted(BOOT_PACKAGES):
            for flags in _argv(unit):
                with self.subTest(flags=flags):
                    self.assertEqual(
                        adapter.compile_arguments(
                            ["-c", "M.hs", *flags], installed={unit}),
                        ["-O0", "-c", "M.hs", *flags])

    def test_positive_ghc_boot_bare_unit_rides(self):
        for flags in _argv("ghc-boot"):
            with self.subTest(flags=flags):
                self.assertEqual(
                    adapter.compile_arguments(["-c", "M.hs", *flags]),
                    ["-O0", "-c", "M.hs", *flags])


class NegativeTest(unittest.TestCase):
    """Unlisted, versioned, empty and forbidden shapes fail closed."""

    def test_negative_unlisted_and_versioned_refuse(self):
        for unit in ("foobar-1.0", "boguspkg", "ghc-9.14",
                     "containers-0.8", ""):
            for flags in _argv(unit):
                with self.subTest(flags=flags):
                    with self.assertRaises(adapter.AdapterError):
                        adapter.compile_arguments(["-c", "M.hs", *flags])
                    with self.assertRaises(adapter.AdapterError):
                        adapter.compile_arguments(
                            ["-c", "M.hs", *flags],
                            installed={"foobar-1.0", "boguspkg",
                                       "ghc-9.14", "containers-0.8"})

    def test_negative_missing_value_refuses(self):
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(["-c", "M.hs", "-package"])

    def test_negative_forbidden_package_flags_refuse(self):
        for flags in (["-package-id", "base"], ["-package-id=base"],
                      ["-package-db", "/x"]):
            with self.subTest(flags=flags):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(["-c", "M.hs", *flags])


if __name__ == "__main__":
    unittest.main()
