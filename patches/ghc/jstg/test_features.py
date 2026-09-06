#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0003 AC8: unknown optional fields per policy; unknown REQUIRED
features fail closed.

Frozen interpretation (docs/testing/GOAL-0003-FREEZE.md):

    the default for an unrecognised required feature is rejection, and the
    test proving it must be observed failing before the check exists.
"""
from __future__ import annotations

import sys
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
ROOT = HERE.parents[2]
BUNDLE = ROOT / "patches/ghc/corpus/observed/bundle.txt"

import canonical  # noqa: E402
import features  # noqa: E402


class FeaturePolicyTests(unittest.TestCase):
    def setUp(self) -> None:
        self.model = canonical.parse(BUNDLE.read_text(encoding="utf-8"))

    def test_frozen_bundle_is_accepted(self) -> None:
        verdict = features.check(self.model)
        self.assertEqual(verdict.status, "ACCEPT", verdict.reason)

    def test_unknown_REQUIRED_feature_is_rejected(self) -> None:
        m = features.with_header(self.model, "requires", "teleportation")
        v = features.check(m)
        self.assertEqual(v.status, "REJECT")
        self.assertIn("teleportation", v.reason)
        self.assertIn("required", v.reason.lower())

    def test_a_requires_header_naming_NO_feature_is_refused(self) -> None:
        """AC10 round 10, M1 -- the un-swept sibling of rounds 8 and 9.

        `requires=teleportation` is refused, but `requires=`, `requires=,,,`
        and `requires= ` all validated at rc 0. The value splits into a
        generator that yields nothing, so the loop body never runs, and the
        `continue` after it then skips the KNOWN_HEADERS and `x-` checks that
        would otherwise have refused the key.

        R2.6 says ANY `requires` value MUST be refused. A value naming no
        feature is still a value, and accepting it is the fail-open direction
        on the one header whose entire purpose is to fail closed.
        """
        for value in ("", ",", ",,,", " ", " , "):
            with self.subTest(value=value):
                m = features.with_header(self.model, "requires", value)
                v = features.check(m)
                self.assertEqual(v.status, "REJECT",
                                 f"requires={value!r} was accepted")
                self.assertIn("requires", v.reason)

    def test_unknown_OPTIONAL_field_is_accepted_and_named(self) -> None:
        m = features.with_header(self.model, "x-diagnostic-hint", "anything")
        v = features.check(m)
        self.assertEqual(v.status, "ACCEPT", v.reason)
        self.assertIn("x-diagnostic-hint", v.unknown_optional)

    def test_unknown_NON_prefixed_header_is_rejected(self) -> None:
        """The policy must be a rule, not a denylist of names it knows.

        An unrecognised header that is not marked optional cannot be assumed
        harmless: that assumption is how an unsupported form gets accepted.
        """
        m = features.with_header(self.model, "mystery", "value")
        v = features.check(m)
        self.assertEqual(v.status, "REJECT", v.reason)

    def test_missing_magic_is_rejected(self) -> None:
        m = canonical.Bundle(magic="NOT-A-BUNDLE", headers=self.model.headers,
                             records=self.model.records)
        self.assertEqual(features.check(m).status, "REJECT")

    def test_a_rejection_names_what_and_why(self) -> None:
        """AC6's shape: diagnostics carry context. And no absolute path."""
        v = features.check(features.with_header(self.model, "requires", "zzz"))
        self.assertNotIn("/", v.reason)
        self.assertTrue(len(v.reason) > 20, v.reason)


if __name__ == "__main__":
    unittest.main()
