# SPDX-License-Identifier: Apache-2.0
"""No live AUTHORIZED launch gate may remain under oracle/0001/evidence/.

An `AUTHORIZED` marker is a live launch gate: supervisors refuse to start
without one and consume exactly one attempt. Leaving spent markers in place
leaves standing authorizations lying around, which is why 52 of them were
swept to `.consumed` on 2026-09-02.

`test_goal_blocked_pin` only checks a handful of *named* wire packages, so it
did not catch a freshly-created marker in a new package -- one was staged for
commit and caught only by adversarial review. This test is the generalised
guard: it fails on ANY file named exactly `AUTHORIZED`, wherever it appears.

Convention: rename to `AUTHORIZED.consumed` once the attempt is spent. That
preserves the record (content unchanged) while removing the live gate.
"""
from __future__ import annotations

import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EVIDENCE = ROOT / "oracle" / "0001" / "evidence"


class NoLiveAuthorizedMarkerTests(unittest.TestCase):
    def test_evidence_tree_exists(self) -> None:
        self.assertTrue(EVIDENCE.is_dir(), f"missing {EVIDENCE}")

    def test_no_file_named_exactly_AUTHORIZED(self) -> None:
        live = sorted(
            p.relative_to(ROOT).as_posix()
            for p in EVIDENCE.rglob("AUTHORIZED")
            if p.is_file()
        )
        self.assertEqual(
            live,
            [],
            "Live AUTHORIZED launch gate(s) found. Each is a standing "
            "authorization a supervisor will consume. Rename to "
            "'AUTHORIZED.consumed' (content unchanged) once spent:\n  "
            + "\n  ".join(live),
        )

    def test_consumed_markers_are_the_convention(self) -> None:
        consumed = list(EVIDENCE.rglob("AUTHORIZED.consumed"))
        self.assertGreater(
            len(consumed), 0, "expected spent markers recorded as .consumed"
        )


if __name__ == "__main__":
    unittest.main()
