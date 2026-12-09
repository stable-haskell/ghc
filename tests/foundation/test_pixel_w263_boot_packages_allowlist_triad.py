#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad: w263 boot-package allowlist.

Live Pixel evidence: ``GMapAssoc(normal)``, ``stm050(normal)`` and
``FullGHCVersion(normal)`` died with
``unsupported -package value "stm"; only -package template-haskell,
-package bytestring, -package ghc-prim, -package ghc, -package
ghc-bignum ride``. Both ``native-hs/native-cli/JarMain.hs``
(``bootPackages``, five units) and
``scripts/ghc_testsuite_compiler_adapter.py`` (stale five-unit
refusal message at the ``-package`` branch) rejected / misreported
real GHC 9.14 boot libraries.

Fix: the exact-match boot allowlist in ``JarMain.hs`` grows to the
full GHC 9.14 boot set (26 units), and the adapter's discoverable
boot universe grows by the four units it lacked (``filepath``,
``ghc-heap``, ``time``, ``unix``) with its refusal message now
listing the adapter's full discoverable set instead of only the
five blessed units. (``base`` / ``process`` ride on the CLI list;
on the adapter seam they keep their w261/w262 pinned refusal.)
Adapter profile units ride unevidenced (as before);
discoverable units ride with package-db / snapshot evidence (the
w261/w262 evidence-gated architecture, preserved). ``JarMain``
exact matching still refuses renaming/backpack-shaped values and
every non-boot unit; the adapter still refuses non-boot units and
malformed renaming suffixes fail-closed.

Triad map (INV-QUAL-007):
* regression: pre-fix ``JarMain`` source lists only five units and
  the adapter refusal message lists only those five (``stm``
  absent), and ``filepath`` / ``ghc-heap`` / ``time`` / ``unix``
  refuse on the adapter even with evidence; post-fix the CLI lists
  all 26 and the adapter lists/rides its 24-unit universe;
* positive (``+``): all 26 units appear in ``JarMain``'s
  ``bootPackages`` list, and the adapter's 24 discoverable units
  ride in both spellings (with evidence for discoverable units,
  unevidenced for profile units);
* negative (``-``): ``bogus-pkg-xyz`` and other non-boot units
  refuse on the adapter with or without forged evidence, the
  renaming value ``containers (Data.Map as Map)`` is not a
  ``JarMain`` boot unit (exact-match refusal), and malformed
  renaming suffixes / smuggled whitespace refuse on the adapter.
"""

from __future__ import annotations

import re
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_compiler_adapter as adapter

JAR_MAIN = REPO / "native-hs" / "native-cli" / "JarMain.hs"

EXPECTED_BOOT_PACKAGES = frozenset({
    "template-haskell", "bytestring", "ghc-prim", "ghc", "ghc-bignum",
    "stm", "containers", "array", "binary", "deepseq", "directory",
    "exceptions", "filepath", "ghc-boot", "ghc-boot-th", "ghc-heap",
    "ghc-internal", "mtl", "parsec", "pretty", "process", "text",
    "time", "transformers", "unix", "base",
})

# Units that were missing from every adapter universe pre-fix: they
# refused even when package-db evidence named them.
NEWLY_DISCOVERABLE = ("filepath", "ghc-heap", "time", "unix")

ADAPTER_BOOT_PACKAGES = EXPECTED_BOOT_PACKAGES - {"base", "process"}


def _jar_main_boot_packages() -> frozenset:
    src = JAR_MAIN.read_text(encoding="utf-8")
    match = re.search(r"bootPackages\s*=\s*\[(.*?)\]", src, re.DOTALL)
    assert match is not None, "bootPackages definition not found in JarMain.hs"
    body = match.group(1)
    units = set(re.findall(r'"([^"]+)"', body))
    if "blessedPackage" in body:
        blessed = re.search(r'blessedPackage\s*=\s*"([^"]+)"', src)
        assert blessed is not None
        units.add(blessed.group(1))
    return frozenset(units)


class RegressionTest(unittest.TestCase):
    """The live Pixel refusal shape, failing before this slice."""

    def test_regression_jar_main_lists_full_boot_set(self):
        self.assertEqual(_jar_main_boot_packages(), EXPECTED_BOOT_PACKAGES)

    def test_regression_adapter_message_lists_full_boot_set(self):
        with self.assertRaises(adapter.AdapterError) as ctx:
            adapter.compile_arguments(["-c", "M.hs", "-package", "bogus-pkg-xyz"])
        message = str(ctx.exception)
        for unit in sorted(ADAPTER_BOOT_PACKAGES):
            with self.subTest(unit=unit):
                self.assertIn("-package " + unit, message)

    def test_regression_newly_discoverable_units_ride_with_evidence(self):
        for unit in NEWLY_DISCOVERABLE:
            for argv in (["-package", unit], ["-package=" + unit]):
                with self.subTest(argv=argv):
                    self.assertEqual(
                        adapter.compile_arguments(
                            ["-c", "M.hs", *argv], installed={unit}),
                        ["-O0", "-c", "M.hs", *argv])

    def test_regression_stm_and_containers_ride(self):
        for unit in ("stm", "containers"):
            for argv in (["-package", unit], ["-package=" + unit]):
                with self.subTest(argv=argv):
                    self.assertEqual(
                        adapter.compile_arguments(["-c", "M.hs", *argv]),
                        ["-O0", "-c", "M.hs", *argv])


class PositiveTest(unittest.TestCase):
    """Every GHC 9.14 boot unit rides end to end on both seams."""

    def test_positive_all_boot_units_in_jar_main_source(self):
        units = _jar_main_boot_packages()
        for unit in sorted(EXPECTED_BOOT_PACKAGES):
            with self.subTest(unit=unit):
                self.assertIn(unit, units)

    def test_positive_all_boot_units_ride_adapter_with_evidence(self):
        for unit in sorted(ADAPTER_BOOT_PACKAGES):
            for argv in (["-package", unit], ["-package=" + unit]):
                with self.subTest(argv=argv):
                    self.assertEqual(
                        adapter.compile_arguments(
                            ["-c", "M.hs", *argv], installed={unit}),
                        ["-O0", "-c", "M.hs", *argv])

    def test_positive_profile_units_ride_adapter_unevidenced(self):
        for unit in sorted(adapter._PROFILE_BOOT_PACKAGES):
            with self.subTest(unit=unit):
                self.assertEqual(
                    adapter.compile_arguments(["-c", "M.hs", "-package", unit]),
                    ["-O0", "-c", "M.hs", "-package", unit])

    def test_positive_adapter_discoverable_universe_is_full_set(self):
        self.assertEqual(adapter._DISCOVERABLE_BOOT_PACKAGES,
                         ADAPTER_BOOT_PACKAGES)


class NegativeTest(unittest.TestCase):
    """Non-boot and renaming-shaped values fail closed."""

    def test_negative_bogus_package_refuses_with_and_without_evidence(self):
        forged = {"bogus-pkg-xyz", "doesnotexist"}
        for unit in ("bogus-pkg-xyz", "doesnotexist", "containers-0.8", ""):
            for argv in (["-package", unit], ["-package=" + unit]):
                with self.subTest(argv=argv):
                    with self.assertRaises(adapter.AdapterError):
                        adapter.compile_arguments(["-c", "M.hs", *argv])
                    with self.assertRaises(adapter.AdapterError):
                        adapter.compile_arguments(
                            ["-c", "M.hs", *argv], installed=forged)

    def test_negative_renaming_value_is_not_a_jar_main_boot_unit(self):
        # JarMain admits exact bare units only: a Backpack/renaming
        # package expression can never match bootPackages.
        self.assertNotIn("containers (Data.Map as Map)",
                         _jar_main_boot_packages())
        self.assertNotIn("bogus-pkg-xyz", _jar_main_boot_packages())

    def test_negative_malformed_renaming_refuses_on_adapter(self):
        for value in ("containers (lowercase)",
                      "containers (Data.Map as)",
                      "containers (Data.Map,)",
                      "containers (Data.Map as Map",
                      "bogus-pkg-xyz (Data.Map as Map)",
                      "ghc\t(Data.Map)",
                      "ghc\nx"):
            with self.subTest(value=value):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(
                        ["-c", "M.hs", "-package", value],
                        installed={"containers", "ghc"})


if __name__ == "__main__":
    unittest.main()
