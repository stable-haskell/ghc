# SPDX-License-Identifier: Apache-2.0
"""The ungated provenance set may shrink by triage, never grow unnoticed.

118 of 215 modules under `tests/provenance/` are named by no Makefile target,
so nothing runs them. The supervisor goal file records this as a deliberate
triage slice -- "wire, re-anchor, or archive-with-reason, per module. Do NOT
bulk-wire" -- and the count has moved 124 -> 118 as that triage proceeds.

What was missing is a ratchet. Nothing stopped a NEW module from landing
ungated, and a test nothing runs cannot fail. This pins the set: triage may
remove entries, and adding one is a conscious line in a diff.

It deliberately does NOT wire anything into the gate. Bulk-wiring 118 modules
at once is what the goal file forbids, and several of them carry assertions
that need a per-module decision first.
"""
from __future__ import annotations

import json
import pathlib
import re
import subprocess
import unittest

ROOT = pathlib.Path(__file__).resolve().parents[2]
PIN = ROOT / "tests" / "foundation" / "UNGATED-PROVENANCE.json"


def _gated_module_names() -> set[str]:
    mk = (ROOT / "Makefile").read_text(encoding="utf-8")
    return set(re.findall(r"tests\.provenance\.(\w+)", mk))


def _all_provenance_modules() -> set[str]:
    out = subprocess.run(
        ["git", "ls-files", "tests/provenance"],
        cwd=ROOT, capture_output=True, text=True, check=True).stdout.split()
    return {pathlib.Path(f).stem for f in out
            if pathlib.Path(f).name.startswith("test_")}


class UngatedProvenanceRatchetTests(unittest.TestCase):
    def setUp(self) -> None:
        self.pin = json.loads(PIN.read_text(encoding="utf-8"))
        self.pinned = set(self.pin["modules"])
        self.actual = _all_provenance_modules() - _gated_module_names()

    def test_the_pin_is_not_vacuous(self) -> None:
        """Control. An empty pin would make every assertion below trivially true."""
        self.assertGreater(len(self.pinned), 50, "the pin is implausibly small")
        self.assertEqual(len(self.pinned), self.pin["count"],
                         "the pin's own count disagrees with its module list")

    def test_the_scan_actually_finds_gated_modules(self) -> None:
        """Control. If the Makefile regex broke, everything would look ungated."""
        gated = _gated_module_names() & _all_provenance_modules()
        self.assertGreater(len(gated), 50,
                           "the Makefile scan found implausibly few gated "
                           "modules; the regex is probably broken, which would "
                           "make the ratchet below fire on everything")

    def test_no_NEW_module_lands_ungated(self) -> None:
        """The ratchet. Triage may shrink the set; nothing may grow it."""
        grew = sorted(self.actual - self.pinned)
        self.assertEqual(
            grew, [],
            "these provenance modules are run by no Makefile target and are "
            "not in the pin: " + ", ".join(grew) + ". A test nothing runs "
            "cannot fail. Either wire it into a check, or add it to "
            "tests/foundation/UNGATED-PROVENANCE.json with a reason.")

    def test_the_pin_does_not_go_stale_when_triage_wires_a_module(self) -> None:
        """The other direction: a wired module must leave the pin."""
        wired = sorted(self.pinned - self.actual)
        self.assertEqual(
            wired, [],
            "these modules are pinned as ungated but a Makefile target now "
            "runs them: " + ", ".join(wired) + ". Remove them from "
            "tests/foundation/UNGATED-PROVENANCE.json; a stale pin hides the "
            "next module that lands ungated.")


if __name__ == "__main__":
    unittest.main()
