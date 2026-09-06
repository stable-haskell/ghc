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
    def test_needles_are_pinned_to_the_shapes_R4_2_names(self) -> None:
        """AC10 round 6, H7. observe.NEEDLES could be emptied ENTIRELY and the
        whole suite stayed green, while the tool still printed "PASS: every
        unarise-sensitive needle is present in PRE and absent in POST" at rc 0
        -- a universally quantified PASS over an empty set, which is this
        project's signature failure. These three are R4.2's only executable
        evidence for the unboxed-sum claim.
        """
        names = [n for n, _ in observe.NEEDLES]
        self.assertEqual(names, ["SUM_CON_LEFT", "SUM_CON_RIGHT", "TUPLE_PAT"])
        self.assertEqual(
            [needle for _, needle in observe.NEEDLES],
            ["(# _| #)", "(# |_ #)", "(#,#) a"])

    def test_needle_counts_over_no_needles_is_not_a_pass(self) -> None:
        """The control: counting over an empty needle set must not look like
        a satisfied universal."""
        self.assertTrue(observe.NEEDLES, "NEEDLES is empty")
        counts = observe.count_needles("(# _| #) and (#,#) a")
        self.assertTrue(counts, "needle_counts returned nothing to check")
        self.assertGreater(sum(counts.values()), 0)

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


class DisabledEvidenceTests(unittest.TestCase):
    """2026-09-06 second AC10 review, H2."""

    BUILD = HERE / "build"

    def test_no_evidence_fails_closed(self) -> None:
        self.assertEqual(observe.check_disabled(OBSERVED / "disabled.txt"), 2)

    def test_unrelated_text_without_evidence_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            junk = Path(td) / "j.txt"
            junk.write_text("hello world, nothing to do with ghc\n")
            self.assertEqual(observe.check_disabled(junk), 2)

    def test_missing_build_product_fails_closed(self) -> None:
        self.assertEqual(
            observe.check_disabled(
                OBSERVED / "disabled.txt", OBSERVED / "disabled.exit",
                [self.BUILD / "NoSuch.o"]), 2)

    def test_stale_product_fails_closed(self) -> None:
        """R4: a product older than the recorded run is not evidence."""
        with tempfile.TemporaryDirectory() as td:
            d = Path(td)
            prod = d / "Sentinel.o"
            prod.write_bytes(b"stale")
            import os
            os.utime(prod, (0, 0))
            exitf = d / "disabled.exit"
            exitf.write_text("0\n")
            self.assertEqual(
                observe.check_disabled(
                    OBSERVED / "disabled.txt", exitf, [prod],
                    HERE / "Sentinel.hs"), 2)

    def test_dump_header_still_rejected_with_good_evidence(self) -> None:
        """AC7's PRIMARY assertion, which no arm perturbed (R4, second half)."""
        with tempfile.TemporaryDirectory() as td:
            bad = Path(td) / "d.txt"
            bad.write_text(
                "==================== Initial STG: ====================\n")
            self.assertEqual(
                observe.check_disabled(
                    bad, OBSERVED / "disabled.exit",
                    [self.BUILD / "Sentinel.o", self.BUILD / "Sentinel.hi"]), 2)

    def test_adapter_dump_is_a_leak(self) -> None:
        """Finding 3: the hook becoming default-on must fail AC7.

        DUMP_HEADERS omitted GHC-JVM-ADAPTER-STG:, so 1225 bytes of real
        post-stg2stg STG passed the non-invasiveness check with
        dump_headers=[]. The fixture is genuine output of the built overlay
        compiler, so this cannot drift from what GHC actually prints.
        """
        leak = HERE / "fixtures/adapter-stg-real.txt"
        self.assertEqual(
            observe.check_disabled(
                leak, OBSERVED / "disabled.exit",
                [self.BUILD / "Sentinel.o"], HERE / "Sentinel.hs"), 2)

    def test_real_evidence_passes(self) -> None:
        self.assertEqual(
            observe.check_disabled(
                OBSERVED / "disabled.txt", OBSERVED / "disabled.exit",
                [self.BUILD / "Sentinel.o", self.BUILD / "Sentinel.hi"]), 0)


if __name__ == "__main__":
    unittest.main()
