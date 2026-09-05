#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0003 AC1: every normative rule must cite an exercising artifact, and
every form the corpus applies must be specified.

This is the guard against the failure ADR 0009 exists to prevent: a normative
rule that no artifact can falsify. It is checked mechanically rather than by
reading, because eight rounds of Goal 0002 review showed prose claims drift
from the tree.
"""
from __future__ import annotations

import re
import sys
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
ROOT = HERE.parents[2]
SPEC = ROOT / "docs/spec/JSTG-V1.md"
for _p in ("patches/ghc/adapter", "patches/ghc/identity", "patches/ghc/sentinel"):
    sys.path.insert(0, str(ROOT / _p))

RULE = re.compile(r"^\*\*(R\d+\.\d+)\*\*", re.M)


class SpecCoverageTests(unittest.TestCase):
    def setUp(self) -> None:
        self.text = SPEC.read_text(encoding="utf-8")

    def test_every_rule_cites_an_artifact(self) -> None:
        """A rule with no citation is a rule nothing exercises."""
        # The span of a rule is up to the NEXT rule or section heading, not a
        # fixed window: a table legitimately separates a rule from its
        # citation, and a fixed window called R4.1 uncited when it is not.
        body = self.text.split("\n")
        starts = [i for i, l in enumerate(body) if RULE.match(l)]
        uncited = []
        for n, i in enumerate(starts):
            end = starts[n + 1] if n + 1 < len(starts) else len(body)
            span = "\n".join(body[i:end])
            if "*(" not in span:
                uncited.append(RULE.match(body[i]).group(1))
                continue
            # The citation must RESOLVE: every backticked path in it has to
            # exist. Previously only the presence of "*(" was checked, so a
            # citation naming a file that does not exist would pass.
            for ref in re.findall(r"`([A-Za-z0-9_./-]+\.(?:py|txt|md|hs))`", span):
                cand = [ROOT / ref,
                        ROOT / "patches/ghc/jstg" / ref,
                        ROOT / "patches/ghc/adapter" / ref,
                        ROOT / "patches/ghc/corpus/observed" / ref,
                        ROOT / "docs/spec" / ref]
                if not any(c.exists() for c in cand):
                    uncited.append(f"{RULE.match(body[i]).group(1)}"
                                   f" (cites missing {ref})")
        self.assertEqual(uncited, [], f"rules with no exercising artifact: {uncited}")

    def test_every_applied_corpus_form_is_specified(self) -> None:
        """R4.1 must list exactly what the corpus applies -- no more, no less.

        More would be a rule no artifact exercises; less would leave an
        applied form unspecified while claiming corpus coverage.
        """
        import observe
        import refuse
        dumps = ROOT / "patches/ghc/corpus/observed"
        applied = set()
        for mod in refuse.ACCEPT_MODULES + ("C7Reject",):
            applied |= set(refuse.forms_in_dump(
                observe.load_text(refuse.dump_path(dumps, mod))))
        # Scoped to R4.1's table, not the whole document. Checking the whole
        # text passed when word2Int# was deleted from the normative list,
        # because R4.3 mentions it in prose -- a test green for the wrong
        # reason, the third of this session.
        start = self.text.index("**R4.1**")
        end = self.text.index("**R4.2**")
        table = self.text[start:end]
        import re as _re
        listed = set(_re.findall(r"^\| `([^`]+)` \|", table, _re.M))
        self.assertEqual(
            listed, applied,
            "R4.1 must equal the measured corpus BOTH ways; the docstring "
            "said 'no more, no less' while only one direction was looped — "
            "a spurious table entry would have passed (AC10 review, "
            "finding 9)")

    def test_reserved_features_match_the_policy(self) -> None:
        """A reserved feature name must be refused, not silently accepted."""
        import features
        reserved = re.findall(r"^\| `([a-z-]+)` \|", self.text, re.M)
        # AC10 round 4 L3. `>= 6` over 7 rows meant deleting a row SURVIVED --
        # a reserved feature could quietly stop being reserved. The set is
        # pinned; adding one is a deliberate edit here, which is the point.
        self.assertEqual(
            set(reserved),
            {"safepoints", "casts", "ffi", "concurrency", "unboxed-shapes",
             "sized-numerics", "hierarchical-modules"},
            reserved)
        for feat in reserved:
            self.assertNotIn(feat, features.SUPPORTED_FEATURES,
                             f"{feat} is reserved-unspecified but supported")

    def test_allowlist_matches_R4_1_in_both_directions(self) -> None:
        """AC10 round 4, HIGH 4 — the direction nothing checked.

        test_every_applied_corpus_form_is_specified compares R4.1's table to
        the forms the CORPUS applies. It never reads refuse.ALLOW_FORMS, so
        eight allowlist entries with no R4.1 row were invisible to it and the
        classifier ACCEPTed forms R4.1 says MUST be refused. Comparing the two
        sets directly is the missing check; a table-versus-corpus test cannot
        substitute for it, because the corpus is a third thing.
        """
        import refuse
        table = self.text[self.text.index("**R4.1**"):
                          self.text.index("**R4.2**")]
        listed = set(re.findall(r"^\| `([^`]+)` \|", table, re.M))
        # Control: a regex that matched nothing would make both set
        # differences empty and the test green having compared two empty sets.
        self.assertGreaterEqual(len(listed), 8, listed)
        allow, deny = set(refuse.ALLOW_FORMS), set(refuse.DENY_FORMS)
        self.assertTrue(allow, "ALLOW_FORMS is empty")
        self.assertEqual(
            sorted(allow - listed), [],
            "the classifier ADMITS forms R4.1 does not list; R4.1 says a "
            "document applying any other form MUST be refused")
        self.assertEqual(
            sorted(listed - allow - deny), [],
            "R4.1 lists forms the classifier neither allows nor denies")

    def test_no_rule_promises_a_path(self) -> None:
        """R3.5 forbids paths in records; the spec must not itself show one
        as permitted."""
        self.assertIn("A path — absolute OR relative", self.text)


if __name__ == "__main__":
    unittest.main()
