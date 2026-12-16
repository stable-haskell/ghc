#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 named-driver108 triad: -this-unit-id on production links.

Regression: a real single-unit Haskell production executable link
(direct --boot-jar app door and --make bootAppMode) refused
-this-unit-id at the GhcdMain guards even though capture already
stamps that one home unit, so the link never reached packaging.
Positive (+): both guards admit compile-only mode (unchanged) or
bootAppMode, and both packaging call sites forward
``fromMaybe "main" (ccThisUnitId cfg)`` to
packageProductionExecutableSnapshotForUnit (default main retained).
Negative (-): every other door still fails closed -- non-main
--entry, duplicate or serialized/non-Haskell inputs, checked-C on
the make link lane, home-identity frontend flags, and the synthetic
implicit/auto lanes keep their refusals; the serial/boot and
prim-bounds lanes stay on their pinned packaging calls.
Downstream unit-equality checks (selected == captured == declaring
document == entry.json == manifest) live in the ForUnit packager
lane and are not duplicated here.
"""
from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
GHCD = (ROOT / "native-hs/ghcd/GhcdMain.hs").read_text()
FORWARD = 'packageProductionExecutableSnapshotForUnit (fromMaybe "main" (ccThisUnitId cfg))'
OLD_CALL = "packageProductionExecutableSnapshotWithRtsOptions\n"


def guard_line(anchor: str) -> str:
    """The refuse condition line carrying ``anchor`` (next line)."""
    lines = GHCD.splitlines()
    for i, line in enumerate(lines):
        if anchor in line and "when (ccThisUnitId" in line:
            return line
    raise AssertionError(f"guard not found: {anchor}")


class NamedDriverProductionLink(unittest.TestCase):
    def test_regression_link_guards_admit_boot_app(self):
        # Direct door: boot-archive library OR bootAppMode link.
        direct = guard_line("ccBootArchive")
        self.assertIn("not (bootAppMode ||", direct)
        self.assertIn("ccBootArchive cfg && not (ccEntrySet cfg)", direct)
        self.assertIn("targets == [TargetJvmJar]", direct)
        # --make door: compile-only without entry OR bootAppMode.
        make = guard_line("mkCompileOnly")
        self.assertIn("not ((mkCompileOnly mcfg && not (mkEntrySet mcfg))", make)
        self.assertIn("bootAppMode && null cInputs", make)
        # The old blanket link/entry refusal is gone from both guards.
        self.assertNotIn('link/entry doors take no -this-unit-id"',
                         direct + make)
        self.assertEqual(GHCD.count(FORWARD), 2)
        self.assertNotIn(OLD_CALL, GHCD)

    def test_positive_forwarding_defaults_and_retained_compile_only(self):
        self.assertIn("packageProductionExecutableSnapshotForUnit,",
                      GHCD)
        self.assertIn("fromMaybe", GHCD)
        # Compile-only admissions unchanged in shape.
        self.assertIn("ccBootArchive cfg && not (ccEntrySet cfg)", GHCD)
        self.assertIn("mkCompileOnly mcfg && not (mkEntrySet mcfg)", GHCD)
        # Capture still stamps the explicit unit (no rewriting to main).
        self.assertIn('Just v -> ["-this-unit-id", v]', GHCD)

    def test_positive_other_lanes_pinned(self):
        # Prim-bounds and serial/boot lanes keep their pinned calls.
        self.assertEqual(
            GHCD.count("packageProductionExecutableSnapshotWithPrimBounds\n"), 1)
        self.assertEqual(
            GHCD.count("packageProductionExecutableSnapshot snap"), 1)
        self.assertEqual(GHCD.count("packageProductionExecutableSnapshotForUnit"), 3)

    def test_negative_exact_entry_and_input_refusals_retained(self):
        # Non-main --entry on the production app door (both doors).
        self.assertGreaterEqual(
            GHCD.count('ccEntry cfg /= "main")'), 2)
        # Duplicate unit and serialized/non-Haskell inputs fail closed.
        self.assertIn('"duplicate -this-unit-id"', GHCD)
        self.assertIn(
            '"-this-unit-id needs Haskell sources '
            '(serialized inputs carry their own home unit)"', GHCD)
        # Home-unit identity frontend flags stay compile-only only.
        self.assertIn(
            'hasHomeUnitIdentityFlag (ccFrontendFlags cfg) '
            '&& (not (mkCompileOnly mcfg) || mkEntrySet mcfg)', GHCD)
        self.assertIn(
            'hasHiddenModuleFlag (ccFrontendFlags cfg) '
            '&& (not (mkCompileOnly mcfg) || mkEntrySet mcfg)', GHCD)

    def test_negative_synthetic_lanes_and_make_graph_guards(self):
        # Implicit/auto parse-finish gates still refuse -this-unit-id,
        # and the make production-link graph checks are untouched.
        self.assertGreaterEqual(
            GHCD.count("ccThisUnitId (mkCfg cfg) /= Nothing"), 2)
        self.assertIn("checkProductionRootDuplicates discRoots", GHCD)
        self.assertIn("productionLink = bootAppMode && not (mkCompileOnly mcfg)",
                      GHCD)
        self.assertNotIn("packageProductionExecutableSnapshotForUnit (fromMaybe \"main\" (ccThisUnitId cfg))\n                                          (primBoundsVerdict (ccFrontendFlags cfg))\n                                          (bakedRtsOptions cfg) snap optModules",
                         GHCD)

    def test_no_wire_or_second_call_shape(self):
        # Exactly the two WithRtsOptions-era call sites (direct + make)
        # now call ForUnit; indentation differs, name/args do not.
        calls = re.findall(r"eitherOrRefuse \((packageProduction\w+)", GHCD)
        self.assertEqual(calls.count(
            "packageProductionExecutableSnapshotForUnit"), 2)
        self.assertEqual(calls.count(
            "packageProductionExecutableSnapshotWithRtsOptions"), 0)


if __name__ == "__main__":
    unittest.main()
