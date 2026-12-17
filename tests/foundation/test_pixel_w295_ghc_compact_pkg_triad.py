#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: T14900 ``-package ghc-compact`` admission.

Live probe (live246/probes.json): upstream ``rts/T14900``
(``compile_and_run`` with ``-package ghc-compact`` in the pinned
``testsuite/tests/rts/all.T``) died in the adapter with
``unsupported -package value 'ghc-compact'``. Both exposed modules
(``GHC.Compact``, ``GHC.Compact.Serialized``) are already
closure-provisioned by ``scripts/build_testsuite_closure.py``; the
only gap was the bare unit missing from the adapter's exact-match
``-package`` universe (``_W266_BOOT_PACKAGES``) and its documented
mirror ``trustBootPackages`` in ``GhcdMain.hs``. Fix: the exact
bare name ``ghc-compact`` joins both lists -- no renaming-head,
versioned, or other-package relaxation.

* regression: ``-package ghc-compact`` (space and ``=`` spellings)
  refused before this slice, rides unevidenced after it;
* positive (+): rides with evidence too, on the trust/hide lanes
  and as a renaming head, and both source lists name the exact
  bare unit;
* negative (-): versioned (``ghc-compact-0.1.0.0``), module-shaped
  (``GHC.Compact``), near-miss and empty values refuse even with
  forged evidence; ``-package-id ghc-compact`` stays refused.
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

GHCD_MAIN = REPO / "native-hs" / "ghcd" / "GhcdMain.hs"


def _ghcdmain_trust_boot_packages() -> frozenset:
    src = GHCD_MAIN.read_text(encoding="utf-8")
    match = re.search(r"trustBootPackages\s*=\s*\[(.*?)\]", src, re.DOTALL)
    assert match is not None, "trustBootPackages definition not found"
    return frozenset(re.findall(r'"([^"]+)"', match.group(1)))


class RegressionTest(unittest.TestCase):
    """The exact live T14900 refusal, failing before this slice."""

    def test_regression_ghc_compact_rides_unevidenced(self):
        for flags in (["-package", "ghc-compact"],
                      ["-package=ghc-compact"]):
            with self.subTest(flags=flags):
                self.assertEqual(
                    adapter.compile_arguments(["-c", "M.hs", *flags]),
                    ["-O0", "-c", "M.hs", *flags])


class PositiveTest(unittest.TestCase):
    """The exact bare unit rides on every lane sharing the universe."""

    def test_positive_rides_with_evidence(self):
        for flags in (["-package", "ghc-compact"],
                      ["-package=ghc-compact"]):
            with self.subTest(flags=flags):
                self.assertEqual(
                    adapter.compile_arguments(
                        ["-c", "M.hs", *flags], installed={"ghc-compact"}),
                    ["-O0", "-c", "M.hs", *flags])

    def test_positive_trust_hide_and_renaming_lanes(self):
        self.assertTrue(adapter.is_riding_trust_value("ghc-compact"))
        self.assertTrue(adapter.is_riding_hide_value("ghc-compact"))
        self.assertTrue(adapter._is_riding_package_value(
            "ghc-compact (GHC.Compact)"))

    def test_positive_both_source_lists_name_exact_unit(self):
        self.assertIn("ghc-compact", adapter._W266_BOOT_PACKAGES)
        self.assertIn("ghc-compact", _ghcdmain_trust_boot_packages())
        # Mirrored lists stay identical on this lane.
        self.assertEqual(frozenset(adapter._W266_BOOT_PACKAGES),
                         _ghcdmain_trust_boot_packages())


class NegativeTest(unittest.TestCase):
    """Versioned, module-shaped and near-miss values fail closed."""

    def test_negative_non_bare_values_refuse(self):
        forged = {"ghc-compact-0.1.0.0", "GHC.Compact", "ghc-compactx"}
        for unit in ("ghc-compact-0.1.0.0", "ghc-compact-0.1",
                     "GHC.Compact", "ghc-compactx", ""):
            for flags in (["-package", unit], ["-package=" + unit]):
                with self.subTest(flags=flags):
                    with self.assertRaises(adapter.AdapterError):
                        adapter.compile_arguments(["-c", "M.hs", *flags])
                    with self.assertRaises(adapter.AdapterError):
                        adapter.compile_arguments(
                            ["-c", "M.hs", *flags], installed=forged)

    def test_negative_lanes_refuse_non_bare_values(self):
        self.assertFalse(adapter.is_riding_trust_value("ghc-compact-0.1.0.0"))
        self.assertFalse(adapter.is_riding_hide_value("ghc-compact-0.1.0.0"))
        self.assertFalse(adapter._is_riding_package_value(
            "ghc-compact-0.1.0.0 (GHC.Compact)"))
        ghcd = _ghcdmain_trust_boot_packages()
        self.assertNotIn("ghc-compact-0.1.0.0", ghcd)
        self.assertNotIn("GHC.Compact", ghcd)

    def test_negative_missing_and_package_id_refuse(self):
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(["-c", "M.hs", "-package"])
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(
                ["-c", "M.hs", "-package-id", "ghc-compact"])


if __name__ == "__main__":
    unittest.main()
