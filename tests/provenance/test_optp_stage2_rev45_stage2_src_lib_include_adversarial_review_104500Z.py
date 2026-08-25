#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Characterization of 104500Z Rev45 stage2/src lib/include adversarial review."""
from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T104500Z-0020-rev45-stage2-src-lib-include-materialize-adversarial-review"
)
REV45_SHA = (
    "74777d73626516bf86945754e534a147c57b997cca29b25baf20a772a6c25d6d"
)


class Rev45Stage2SrcLibIncludeAdversarialReview104500ZTests(unittest.TestCase):
    def test_verdict_gates(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        v = r["verdict"]
        self.assertTrue(r["fix_accepted"])
        self.assertFalse(r["first_realization_permitted"])
        self.assertFalse(r["retry_permitted"])
        self.assertFalse(r["check_rebuild_permitted"])
        self.assertFalse(r["wire20_permitted"])
        self.assertFalse(r["ac6"])
        self.assertTrue(v["operator_may_authorize_one_rev45_first_realization"])

    def test_helper_and_closures(self) -> None:
        r = json.loads((EV / "review.json").read_text(encoding="utf-8"))
        self.assertEqual(r["helper_sha256"], REV45_SHA)
        self.assertEqual(r["p0_count"], 0)
        self.assertEqual(r["p1_count"], 3)
        ids = {c["id"] for c in r["closures"]}
        self.assertIn("REV44-FAIL-ADV-P1-01", ids)


if __name__ == "__main__":
    unittest.main()
