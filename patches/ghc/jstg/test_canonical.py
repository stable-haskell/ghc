#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0003 AC2: canonical parse->write must be byte-stable and idempotent.

The frozen interpretation (docs/testing/GOAL-0003-FREEZE.md):

    write(parse(x)) == x byte for byte, for EVERY committed corpus artifact,
    and parse(write(parse(x))) equals parse(x). Idempotence at N>=2 rounds.
    A pass on one artifact is not a pass.

The artifact under test is Goal 0002's golden bundle, frozen at hash 9917dd52.
It is a FIXTURE: this test may not edit it to pass.
"""
from __future__ import annotations

import hashlib
import sys
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
ROOT = HERE.parents[2]
BUNDLE = ROOT / "patches/ghc/corpus/observed/bundle.txt"

import canonical  # noqa: E402


class CanonicalRoundTripTests(unittest.TestCase):
    def test_unrecognised_RECORD_KIND_is_preserved_not_dropped(self) -> None:
        """AC10 round 5, M1. R1.5 requires a reader to preserve records it does
        not recognise. Guarding the parser to keep only stg|export|ref|status
        SURVIVED every test: the existing fixture uses a bare line with no
        separator, exercising only the else-branch. Its own docstring says it
        exists because mutation showed that branch unexercised -- and the
        identical reasoning was never applied to the tab-separated branch
        beside it.
        """
        text = BUNDLE.read_text(encoding="utf-8")
        extra = "weird-kind\tfield-a\tfield-b\n"
        padded = text + extra
        model = canonical.parse(padded)
        kinds = [k for k, _ in model.records]
        self.assertIn("weird-kind", kinds, "unrecognised record kind dropped")
        self.assertEqual(canonical.write(model), padded,
                         "unrecognised record not round-tripped verbatim")

    def test_R1_4_bounded_claim_holds_and_the_unrestricted_one_does_not(self) -> None:
        """The documented limit, asserted so it cannot regress silently.

        R1.4 used to say write(parse(x)) == x for every x. It is false: R1.3
        makes a blank line no line, so padding round-trips to the unpadded
        form. The spec was narrowed to the claim the code makes; this pins
        BOTH halves, so neither the rule nor the parser can drift without a
        test noticing.
        """
        text = BUNDLE.read_text(encoding="utf-8")
        # the bounded claim: idempotent over its own output, exact on artifacts
        self.assertEqual(canonical.write(canonical.parse(text)), text)
        once = canonical.write(canonical.parse(text))
        self.assertEqual(canonical.write(canonical.parse(once)), once)
        # and the unrestricted claim is FALSE, by design
        padded = text + "\n\n"
        self.assertNotEqual(canonical.write(canonical.parse(padded)), padded,
                            "blank-line padding now round-trips; R1.4's "
                            "narrowed wording is stale")

    def setUp(self) -> None:
        if not BUNDLE.is_file():
            self.fail(f"frozen golden bundle missing: {BUNDLE}")
        self.text = BUNDLE.read_text(encoding="utf-8")

    def test_write_parse_is_byte_identical(self) -> None:
        self.assertEqual(canonical.write(canonical.parse(self.text)), self.text)

    def test_idempotent_over_three_rounds(self) -> None:
        """N>=2 by the freeze; three, because two can hide an alternation."""
        m0 = canonical.parse(self.text)
        t1 = canonical.write(m0)
        m1 = canonical.parse(t1)
        t2 = canonical.write(m1)
        m2 = canonical.parse(t2)
        self.assertEqual(t1, t2)
        self.assertEqual(canonical.write(m2), t2)
        self.assertEqual(m0, m1)

    def test_parse_is_lossless_for_every_line(self) -> None:
        """No line may be silently dropped: the model must account for all."""
        model = canonical.parse(self.text)
        self.assertEqual(
            canonical.line_count(model),
            len([l for l in self.text.splitlines() if l.strip()]))

    def test_hash_matches_the_frozen_value(self) -> None:
        h = hashlib.sha256(self.text.encode("utf-8")).hexdigest()
        self.assertTrue(
            h.startswith("9917dd52"),
            f"golden bundle is not the frozen artifact: {h[:16]}")

    def test_unrecognised_line_is_preserved_not_dropped(self) -> None:
        """Losslessness, on a line the frozen bundle does not contain.

        Found by mutation testing this suite: making `parse` drop lines it
        does not recognise produced ZERO failures, because every line of the
        golden bundle is either `key=value` or tab-separated. The `else`
        branch was unexercised, so the property it exists for was unverified
        — the same shape as an allowlist entry no artifact exercises.

        A future adapter emitting a bare line must round-trip, not vanish.
        """
        probe = self.text + "a-bare-line-with-no-separator\n"
        self.assertEqual(canonical.write(canonical.parse(probe)), probe)
        self.assertEqual(
            canonical.line_count(canonical.parse(probe)),
            canonical.line_count(canonical.parse(self.text)) + 1)

    def test_a_changed_model_changes_the_bytes(self) -> None:
        """The control. A round-trip that ignores content would pass the
        tests above while encoding nothing."""
        model = canonical.parse(self.text)
        mutated = canonical.with_extra_export(model, "ZZZProbe.sentinel")
        self.assertNotEqual(canonical.write(mutated), self.text)


class EveryCommittedArtifactRoundtripsTests(unittest.TestCase):
    """AC1-AC9 adversarial review, AC2.

    The freeze states R1.4 as a universal -- "for every artifact committed
    under this specification" -- and the tests instantiated it on ONE file.
    Four committed artifacts carry the v1 magic; three were unpinned. All four
    roundtrip today (measured), so this pins a property that already holds
    rather than fixing a break, which is the point: an unpinned universal is
    one edit away from being false and nothing would say so.
    """

    def _magic_headed(self):
        import canonical as _c
        out = []
        for p in sorted((ROOT / "patches/ghc/corpus/observed").glob("*.txt")):
            head = p.read_text(encoding="utf-8", errors="replace").split("\n", 1)[0]
            if head == _c.MAGIC if hasattr(_c, "MAGIC") else head.startswith("GHC-JVM-ADAPTER-BUNDLE-"):
                out.append(p)
        return out

    def test_every_committed_v1_artifact_roundtrips(self) -> None:
        files = self._magic_headed()
        # Control: a glob matching nothing would assert over an empty list.
        self.assertGreaterEqual(
            len(files), 4,
            f"expected at least four magic-headed artifacts, found {len(files)}")
        for p in files:
            with self.subTest(artifact=p.name):
                text = p.read_text(encoding="utf-8")
                self.assertEqual(
                    canonical.write(canonical.parse(text)), text,
                    f"{p.name} does not roundtrip; R1.4 is a universal over "
                    "committed artifacts, not a claim about bundle.txt")


if __name__ == "__main__":
    unittest.main()
