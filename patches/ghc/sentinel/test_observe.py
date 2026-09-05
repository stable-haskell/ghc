#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Drive the shipped observe.compare over degenerate POST dumps.

2026-09-06 AC10 review, F6. `bdb4e538` added a WITNESS requirement after an
EMPTY post-unarise dump was found to pass. The requirement is a substring test,
so the bar moved from "empty" to "contains the witness name somewhere" -- about
31 bytes. A dump that is not this module's post-unarise STG can still satisfy
it, and `compare` never prints the witness, so the recorded artifact is
byte-identical to a pre-fix run and cannot show the check ran.
"""
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import observe  # noqa: E402

OBSERVED = HERE / "observed"
WITNESS = "Sentinel.swapTup"


class WitnessStrengthTests(unittest.TestCase):
    def _compare(self, post_text: str) -> tuple[int, str]:
        with tempfile.TemporaryDirectory() as td:
            post = Path(td) / "post.txt"
            post.write_text(post_text, encoding="utf-8")
            return observe.compare(
                OBSERVED / "pre.txt", post,
                observe.PRE_HEADER, observe.POST_UNARISED_HEADER, WITNESS)

    def test_real_post_still_passes(self) -> None:
        rc, _ = self._compare((OBSERVED / "post.txt").read_text())
        self.assertEqual(rc, 0)

    def test_two_line_post_is_rejected(self) -> None:
        """Header plus the witness name, and nothing else."""
        rc, msg = self._compare(
            f"==================== {observe.POST_UNARISED_HEADER} ====================\n"
            f"{WITNESS}\n")
        self.assertNotEqual(rc, 0, f"degenerate 2-line POST accepted: {msg}")

    def test_witness_only_as_bare_mention_is_rejected(self) -> None:
        """The witness present as prose, not as a binding."""
        rc, msg = self._compare(
            f"==================== {observe.POST_UNARISED_HEADER} ====================\n"
            f"-- this dump mentions {WITNESS} but defines nothing\n")
        self.assertNotEqual(rc, 0, f"prose mention accepted as witness: {msg}")


if __name__ == "__main__":
    unittest.main()
