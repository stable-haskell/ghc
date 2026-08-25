#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""154500Z contract: Rev47 adversarial review gates."""

from __future__ import annotations

import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EVIDENCE = (
    ROOT
    / "oracle/0001/evidence"
    / "2026-08-26T154500Z-0020-rev47-package-dist-build-hs-incl-adversarial-review"
)
REV47_SHA = (
    "799e680d719969ffcfbc979e075cfb0ffe11d5a5e554bc4e8237b2cf209d97d6"
)


class Rev47AdversarialReview154500ZTests(unittest.TestCase):
    def test_154500Z_review_fix_accepted_not_self_authorized(self) -> None:
        findings = json.loads((EVIDENCE / "findings.json").read_text())
        conclusion = json.loads((EVIDENCE / "conclusion.json").read_text())
        self.assertTrue(findings["fix_accepted"])
        self.assertFalse(findings["first_realization_permitted"])
        self.assertTrue(findings["first_realization_eligible_for_operator_auth"])
        self.assertFalse(findings["retry_permitted"])
        self.assertFalse(findings["wire20_permitted"])
        self.assertEqual(findings["helper_sha256"], REV47_SHA)
        self.assertTrue(conclusion["fix_accepted"])
        self.assertFalse(conclusion["first_realization_permitted"])
        self.assertEqual(
            conclusion["next_permitted_action"],
            "operator_authorized_supervised_first_realization_only",
        )


if __name__ == "__main__":
    unittest.main()
