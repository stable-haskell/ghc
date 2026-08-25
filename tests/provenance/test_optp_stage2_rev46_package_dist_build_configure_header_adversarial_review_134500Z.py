# SPDX-License-Identifier: Apache-2.0
"""134500Z contract: Rev46 adversarial review gates."""

from __future__ import annotations

import json
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
EVIDENCE = (
    REPO
    / "oracle/0001/evidence"
    / "2026-08-26T134500Z-0020-rev46-package-dist-build-configure-header-adversarial-review"
)
REV46_SHA = (
    "645e0eefe03a22df75d8ef6583b1a8ef55dd98fefcae49edb7ff1daff15d2da1"
)


class Rev46AdversarialReview134500ZTests(unittest.TestCase):
    def test_134500Z_review_fix_accepted_not_self_authorized(self) -> None:
        findings = json.loads((EVIDENCE / "findings.json").read_text())
        conclusion = json.loads((EVIDENCE / "conclusion.json").read_text())
        self.assertTrue(findings["fix_accepted"])
        self.assertFalse(findings["first_realization_permitted"])
        self.assertTrue(findings["first_realization_eligible_for_operator_auth"])
        self.assertFalse(findings["retry_permitted"])
        self.assertFalse(findings["wire20_permitted"])
        self.assertEqual(findings["helper_sha256"], REV46_SHA)
        self.assertTrue(conclusion["fix_accepted"])
        self.assertFalse(conclusion["first_realization_permitted"])
        self.assertEqual(
            conclusion["next_permitted_action"],
            "operator_authorized_supervised_first_realization_only",
        )


if __name__ == "__main__":
    unittest.main()
