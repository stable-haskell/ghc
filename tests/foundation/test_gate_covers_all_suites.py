#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Every unit-test suite in the repository must be reachable from `make check`.

2026-09-06 periodic review, finding H2. `make check` did not mention
`patches/ghc` anywhere, so 192 tests -- essentially all the executable evidence
behind Goal 0002's completion and Goal 0003's acceptance -- were run by no
gate, while completion records cited "make ready green". Every other finding in
that review was a defect a gate could have caught; this was the reason there
was no gate.

Wiring the four existing suites in is the instance. This test is the class: a
suite added tomorrow under patches/ghc/ is a failure here until someone adds it
to the runner.
"""
from __future__ import annotations

import re
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MAKEFILE = ROOT / "Makefile"


def _adapter_dirs() -> set[str]:
    """Directories under patches/ghc/ that hold a test_*.py."""
    return {p.parent.name for p in (ROOT / "patches" / "ghc").glob("*/test_*.py")}


def _gated_dirs() -> set[str]:
    """Directories the Makefile's adapter-tests target iterates."""
    text = MAKEFILE.read_text(encoding="utf-8")
    m = re.search(r"^adapter-tests:.*?(?=^\w|\Z)", text, re.M | re.S)
    if m is None:
        raise AssertionError("Makefile has no adapter-tests target")
    body = m.group(0)
    listed = re.search(r"for d in ([a-z0-9_ ]+);", body)
    if listed is None:
        raise AssertionError("adapter-tests does not iterate a directory list")
    return set(listed.group(1).split())


class GateCoversAllSuites(unittest.TestCase):
    def test_adapter_tests_is_a_prerequisite_of_check(self) -> None:
        text = MAKEFILE.read_text(encoding="utf-8")
        m = re.search(r"^check:([^\n#]*)", text, re.M)
        self.assertIsNotNone(m, "no check target")
        self.assertIn("adapter-tests", m.group(1).split(),
                      "check does not depend on adapter-tests")

    def test_every_patches_suite_directory_is_gated(self) -> None:
        found, gated = _adapter_dirs(), _gated_dirs()
        self.assertTrue(found, "no test_*.py under patches/ghc/*/ -- "
                               "this test would pass having measured nothing")
        missing = sorted(found - gated)
        self.assertEqual(
            missing, [],
            f"suites outside `make check`: {missing}. Add them to "
            f"adapter-tests in the Makefile.")

    def test_the_gate_list_names_no_directory_that_lost_its_tests(self) -> None:
        """The other direction: a listed directory with no tests would make the
        target pass while running nothing."""
        stale = sorted(_gated_dirs() - _adapter_dirs())
        self.assertEqual(stale, [],
                         f"adapter-tests names directories with no test_*.py: "
                         f"{stale}")


if __name__ == "__main__":
    unittest.main()
