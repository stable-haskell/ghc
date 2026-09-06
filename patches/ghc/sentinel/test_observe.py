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


class StgBodyFailClosedTests(unittest.TestCase):
    """AC10 round 6, M5. The missing-banner arm of stg_body had no fixture.

    The prefix-slicing sibling is fixtured (identity PreBannerContentTests).
    Replacing `raise` with `return text` on a dump that has no banner line
    survived. R3.1's digest rests on this function.
    """

    def test_missing_banner_fails_closed(self) -> None:
        text = "C1Prim.addPrim = \\r [x] x;\n"
        self.assertNotIn(observe.ADAPTER_HEADER, text)
        with self.assertRaises(ValueError) as ctx:
            observe.stg_body(text, observe.ADAPTER_HEADER)
        self.assertIn("no banner line", str(ctx.exception))
        self.assertNotIn("before the", str(ctx.exception))

    def test_whitespace_only_prefix_is_kept(self) -> None:
        """The committed dumps have a blank line ahead of the banner."""
        banner = f"==================== {observe.ADAPTER_HEADER} ====================\nbody\n"
        out = observe.stg_body("\n" + banner, observe.ADAPTER_HEADER)
        self.assertTrue(out.startswith("="))
        self.assertIn("body", out)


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
    def test_tracked_disabled_evidence_is_what_a_fresh_run_produces(self) -> None:
        """The committed artifact is genuine, checkable on a clean checkout.

        H8's other half. test_real_evidence_passes guards the TRACKED evidence
        but needs gitignored products to do it, so it cannot run on a fresh
        clone. This compares the tracked dump and exit code against a live
        disabled run into scratch directories: if the committed evidence were
        fabricated, stale, or captured from a different compiler, it would
        differ. Measured equal today (both sha256 e3b0c442.../9a271f2a...).
        """
        import re as _re
        import subprocess
        import tempfile
        mk = (HERE / "Makefile").read_text(encoding="utf-8")
        oracle = Path(_re.search(r"^ORACLE_GHC \?= (.+)$", mk, _re.M).group(1).strip())
        self.assertTrue(oracle.is_file(),
                        f"pinned oracle GHC absent: {oracle}; not skipping")
        with tempfile.TemporaryDirectory() as td:
            d = Path(td)
            r = subprocess.run(
                ["make", "disabled", f"OUT={d}/out", f"BUILD={d}/build"],
                cwd=str(HERE), capture_output=True, text=True)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            for name in ("disabled.txt", "disabled.exit"):
                with self.subTest(artifact=name):
                    self.assertEqual(
                        (HERE / "observed" / name).read_bytes(),
                        (d / "out" / name).read_bytes(),
                        f"tracked {name} differs from what a live disabled "
                        "run produces")

    def test_a_fresh_disabled_run_passes_on_a_clean_checkout(self) -> None:
        """AC10 round 6, H8 -- the property, verified WITHOUT machine-local state.

        test_real_evidence_passes needs `build/Sentinel.o` and `.hi`, which are
        gitignored, so the sentinel suite fails on any `git archive` of HEAD and
        `make check` is red on a fresh clone. Rebuilding those products in place
        does NOT fix it: check_disabled requires a product to lie between its
        source and the recorded exit in time, and git stamps everything at
        checkout, so a product built afterwards postdates the recorded exit and
        is correctly refused. Tracking the products is barred by
        no-tracked-build-artifacts-check.

        This runs the disabled target into SCRATCH directories, so the dump, the
        exit code and the products are generated together and their mtimes are
        consistent by construction, and the tracked evidence is not written --
        verified byte-identical after the run. It checks the same property the
        frozen fixture does, from a live compile rather than a stale capture.

        It FAILS rather than skips when the pinned oracle is unavailable: a
        check that quietly does nothing is the defect this file exists to
        prevent.
        """
        import re as _re
        import subprocess
        import tempfile
        mk = (HERE / "Makefile").read_text(encoding="utf-8")
        m = _re.search(r"^ORACLE_GHC \?= (.+)$", mk, _re.M)
        self.assertIsNotNone(m, "Makefile no longer names ORACLE_GHC")
        oracle = Path(m.group(1).strip())
        self.assertTrue(
            oracle.is_file(),
            f"pinned oracle GHC absent: {oracle}. This check cannot be "
            "performed; it is not being skipped.")
        before = [(HERE / "observed" / n).read_bytes()
                  for n in ("disabled.txt", "disabled.exit")]
        with tempfile.TemporaryDirectory() as td:
            d = Path(td)
            r = subprocess.run(
                ["make", "disabled", f"OUT={d}/out", f"BUILD={d}/build"],
                cwd=str(HERE), capture_output=True, text=True)
            self.assertEqual(r.returncode, 0, r.stdout + r.stderr)
            self.assertEqual(
                observe.check_disabled(
                    d / "out/disabled.txt", d / "out/disabled.exit",
                    [d / "build/Sentinel.o", d / "build/Sentinel.hi"]),
                0)
        after = [(HERE / "observed" / n).read_bytes()
                 for n in ("disabled.txt", "disabled.exit")]
        self.assertEqual(before, after,
                         "the fresh run rewrote tracked evidence, which "
                         "run_spike_gates.py exists to prevent")

    """2026-09-06 second AC10 review, H2."""

    #: AC10 round 7, H1. These assertions used HERE/"build", which is
    #: gitignored, so on a clean checkout check_disabled returned 2 at the
    #: MISSING-PRODUCT arm before ever reaching the check each test names --
    #: two guards passing while measuring nothing, the un-swept siblings of
    #: round 6's H8. Real products are built once into scratch so the verdict
    #: has to come from the arm under test. Verified: with observe.py's
    #: `hits` computation disabled, both tests FAIL here and passed before.
    #: Machine-local products, for the frozen-evidence test only.
    BUILD = HERE / "build"
    _SCRATCH = None

    @classmethod
    def setUpClass(cls) -> None:
        import re as _re
        import subprocess
        import tempfile
        mk = (HERE / "Makefile").read_text(encoding="utf-8")
        oracle = Path(_re.search(r"^ORACLE_GHC \?= (.+)$", mk, _re.M).group(1).strip())
        if not oracle.is_file():
            raise AssertionError(
                f"pinned oracle GHC absent: {oracle}; these guards cannot be "
                "performed and are not being skipped")
        cls._SCRATCH = tempfile.TemporaryDirectory()
        d = Path(cls._SCRATCH.name)
        r = subprocess.run(
            ["make", "disabled", f"OUT={d}/out", f"BUILD={d}/build"],
            cwd=str(HERE), capture_output=True, text=True)
        if r.returncode != 0:
            raise AssertionError(r.stdout + r.stderr)
        cls.SBUILD = d / "build"
        cls.SEXIT = d / "out/disabled.exit"

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._SCRATCH is not None:
            cls._SCRATCH.cleanup()

    def test_no_evidence_fails_closed(self) -> None:
        self.assertEqual(observe.check_disabled(OBSERVED / "disabled.txt"), 2)

    def test_arbitrary_content_still_needs_the_evidence_arguments(self) -> None:
        """AC10 round 8, L4. This was named
        test_unrelated_text_without_evidence_fails_closed, which promised the
        TEXT was what failed it. It is not: with no exit file and no products
        the call returns 2 at the missing-arguments arm, exactly as
        test_no_evidence_fails_closed does, and the content is never reached.

        Renamed to what it measures, and given the counterpart it lacked:
        unrelated text WITH complete evidence is ACCEPTED, because R-nothing
        forbids it -- a disabled compile that emitted no STG dump header is
        precisely what the check is looking for. The text path proper is
        covered by test_dump_header_still_rejected_with_good_evidence.
        """
        with tempfile.TemporaryDirectory() as td:
            d = Path(td)
            junk = d / "j.txt"
            junk.write_text("hello world, nothing to do with ghc\n")
            self.assertEqual(observe.check_disabled(junk), 2)
            # the same text WITH evidence: accepted, so the 2 above is about
            # the missing arguments and nothing else.
            exitf = d / "disabled.exit"
            exitf.write_text("0\n")
            prod = d / "Sentinel.o"
            prod.write_bytes(b"built")
            import os
            os.utime(prod, (exitf.stat().st_mtime - 1,) * 2)
            self.assertEqual(
                observe.check_disabled(junk, exitf, [prod],
                                       HERE / "Sentinel.hs"), 0)

    def test_missing_build_product_fails_closed(self) -> None:
        self.assertEqual(
            observe.check_disabled(
                OBSERVED / "disabled.txt", OBSERVED / "disabled.exit",
                [self.BUILD / "NoSuch.o"]), 2)

    def test_a_failed_compile_is_not_evidence_of_a_successful_one(self) -> None:
        """AC10 round 8, HIGH 1. check_disabled has four fail-closed arms and
        two were fixtured. Deleting THIS one survived all 250 tests, and it is
        a live fail-open: with it gone, a recorded compiler exit of 1 -- a
        compile that FAILED -- is accepted as evidence that the disabled path
        compiled cleanly, and the tool prints the value it is ignoring.

        This is the function AC7's non-invasiveness claim rests on, built
        arm-by-arm across three review rounds, so an unfixtured arm here is
        exactly where a regression would go unnoticed.
        """
        with tempfile.TemporaryDirectory() as td:
            d = Path(td)
            prod = d / "Sentinel.o"
            prod.write_bytes(b"built")
            exitf = d / "disabled.exit"
            exitf.write_text("1\n")          # the compile FAILED
            self.assertEqual(
                observe.check_disabled(
                    OBSERVED / "disabled.txt", exitf, [prod],
                    HERE / "Sentinel.hs"), 2)
            # control: the identical inputs with a SUCCESSFUL exit are accepted,
            # so this test cannot pass by refusing everything.
            exitf.write_text("0\n")
            import os
            os.utime(prod, (exitf.stat().st_mtime - 1,) * 2)
            self.assertEqual(
                observe.check_disabled(
                    OBSERVED / "disabled.txt", exitf, [prod],
                    HERE / "Sentinel.hs"), 0)

    def test_a_product_postdating_the_recorded_exit_fails_closed(self) -> None:
        """The fourth arm, also unfixtured. A product written AFTER the run
        finished did not come from that run -- which is precisely why a
        product rebuilt after `git archive` is refused, and therefore why H8's
        Option A is unavailable. That option analysis turned on behaviour the
        suite did not constrain."""
        with tempfile.TemporaryDirectory() as td:
            d = Path(td)
            exitf = d / "disabled.exit"
            exitf.write_text("0\n")
            prod = d / "Sentinel.o"
            prod.write_bytes(b"built later")
            import os
            os.utime(prod, (exitf.stat().st_mtime + 60,) * 2)
            self.assertEqual(
                observe.check_disabled(
                    OBSERVED / "disabled.txt", exitf, [prod],
                    HERE / "Sentinel.hs"), 2)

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
                    bad, self.SEXIT,
                    [self.SBUILD / "Sentinel.o", self.SBUILD / "Sentinel.hi"]), 2)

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
                leak, self.SEXIT,
                [self.SBUILD / "Sentinel.o"], HERE / "Sentinel.hs"), 2)

    def test_real_evidence_passes(self) -> None:
        self.assertEqual(
            observe.check_disabled(
                OBSERVED / "disabled.txt", OBSERVED / "disabled.exit",
                [self.BUILD / "Sentinel.o", self.BUILD / "Sentinel.hi"]), 0)


if __name__ == "__main__":
    unittest.main()
