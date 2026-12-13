#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 hsfix239 triad: ghc-jvm-link schema v2 -> v3 (Checks/fixtures).

Regression: owned *Check.hs valid link builders and the
fixtures-metadata*/ JSON inputs carried "version":2, so under the
v3 production gate every valid case was refused as stale (and the
former v3 negatives were silently accepted as valid).
Positive (+): every valid builder/fixture now carries version 3,
stale v2 survives only as explicit negatives, and cases.json
sha256 pins match the migrated fixture bytes exactly.
Negative (-): link-version-required.json stays a refused stale-v2
case naming "expected ghc-jvm-link version 3"; no other owned
fixture or valid builder still presents v2 as current.
Source-level only: no build/compiler/guest execution is needed to
discriminate the schema literals (coordinator holds the heavy lease).
"""
from __future__ import annotations
import hashlib
import json
import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"
REACH = DRIVER / "fixtures-metadata-reachability"
TRANSPORT = DRIVER / "fixtures-metadata-prune-transport"

CHECKS = [
    "LinkMetadataCheck.hs",
    "MetadataPruneCompactCheck.hs",
    "MetadataPruneTransportCheck.hs",
    "PerfMstgDriverB3Check.hs",
    "PerfNativeDriverPruneB3Check.hs",
]
MSTG_CHECKS = [
    ROOT / "native-hs/mstg/JvmProductionCafmeta51Check.hs",
    ROOT / "native-hs/mstg/JvmProductionWire122Check.hs",
]


def read(path: Path) -> str:
    return path.read_text(encoding="utf-8")


class Hsfix239Triad(unittest.TestCase):
    def test_regression_valid_builders_carry_v3(self) -> None:
        # Exact failing-first shape: mkDoc/manifestRow builders held
        # version 2; each owned builder must now emit version 3.
        for name in CHECKS:
            src = read(DRIVER / name)
            self.assertIn('ghc-jvm-link', src, name)
            self.assertNotRegex(
                src, r'\("version", JNum 2\)',
                f"{name}: valid link builder still emits JNum 2")
            self.assertNotRegex(
                src, r'\\"version\\":2\}',
                f"{name}: valid link document still carries version 2")
        for path in MSTG_CHECKS:
            self.assertNotRegex(read(path), r'\\"version\\":2\}',
                                  f"{path.name}: document still carries version 2")
        link_check = read(DRIVER / "LinkMetadataCheck.hs")
        self.assertIn(r'\"version\":3}', link_check)
        self.assertIn('("version", JNum 3)', read(DRIVER / "MetadataPruneCompactCheck.hs"))

    def test_positive_fixtures_are_v3_and_cases_pins_match(self) -> None:
        cases = json.loads(read(REACH / "cases.json"))["cases"]
        self.assertEqual(len(cases), 59)
        for case in cases:
            raw = (REACH / case["file"]).read_bytes()
            self.assertEqual(hashlib.sha256(raw).hexdigest(), case["sha256"],
                             case["file"])
            if case["file"] != "link-version-required.json":
                self.assertNotIn(b'"version":2}', raw, case["file"])
        for name in ("main.link.json", "util.link.json"):
            raw = (TRANSPORT / name).read_bytes()
            self.assertIn(b'"version":3}', raw, name)
            self.assertNotIn(b'"version":2}', raw, name)
        transport = read(DRIVER / "MetadataPruneTransportCheck.hs")
        self.assertIn("expected ghc-jvm-link version 3", transport)

    def test_negative_stale_v2_refused_explicitly(self) -> None:
        stale = json.loads(read(REACH / "link-version-required.json"))
        self.assertEqual(stale["links"][0]["version"], 2)
        self.assertEqual(stale["links"][0]["format"], "ghc-jvm-link")
        cases = {c["file"]: c for c in json.loads(read(REACH / "cases.json"))["cases"]}
        refused = cases["link-version-required.json"]
        self.assertEqual(refused["status"], "refused")
        self.assertEqual(refused["error_contains"],
                         "expected ghc-jvm-link version 3")
        fmt = cases["link-format-required.json"]
        self.assertEqual(fmt["error_contains"],
                         "expected ghc-jvm-link version 3")
        # Stale v2 also survives as an explicit model negative, and the
        # former v3 negative is gone (v3 is the valid schema now).
        link_check = read(DRIVER / "LinkMetadataCheck.hs")
        self.assertIn('("version-2-stale", mkDocV "ghc-jvm-link" "2"', link_check)
        self.assertNotIn('("version-3"', link_check)
        self.assertRegex(link_check, r'\("bad-format", mkDocV "other" "3"')
        self.assertRegex(link_check, r'\("bad-abi", mkDocV "ghc-jvm-link" "3"')
        transport = read(DRIVER / "MetadataPruneTransportCheck.hs")
        self.assertIn('if key == "version" then JNum 2 else value', transport)


if __name__ == "__main__":
    unittest.main()
