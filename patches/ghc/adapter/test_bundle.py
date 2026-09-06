#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Drive shipped bundle.build_text / assert_membership / assert_no_leak."""
from __future__ import annotations

import io
import sys
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import bundle  # noqa: E402
import refuse  # noqa: E402
import identity  # noqa: E402

ROOT = HERE.parents[2]
DUMPS = ROOT / "patches/ghc/corpus/observed"
BUNDLE_TEXT = (ROOT / "patches/ghc/corpus/observed/bundle.txt").read_text(
    encoding="utf-8")
CORPUS = ROOT / "oracle/0002/corpus"


class BundleTests(unittest.TestCase):
    def test_membership_rejects_empty(self) -> None:
        self.assertIn("EMPTY_BUNDLE", bundle.assert_membership(""))
        self.assertIn("EMPTY_BUNDLE", bundle.assert_membership("   \n"))

    def test_membership_rejects_missing_module(self) -> None:
        text = (
            "GHC-JVM-ADAPTER-BUNDLE-v0\n"
            "modules=C1Prim,C2Data,C3Clos,C4Rec,C5Unar,C6Xmod,C7Reject\n"
            "export\tC1Prim.addPrim\n"
            "status\tC1Prim\tACCEPT\n"
        )
        reasons = bundle.assert_membership(text)
        self.assertTrue(any("C7Reject" in r for r in reasons))

    def test_every_membership_predicate_is_individually_asserted(self) -> None:
        """AC10 round 6, H4. assert_membership is the fail-closed gate AC4
        rests on and five of its six predicates could be deleted with the
        suite green. The one fixture above hands in a text that trips at least
        three of them and asserts only `any("C7Reject" in r)` -- and BOTH
        "missing status for C7Reject" and "C7Reject not REFUSE" contain that
        substring, so it cannot show which check fired.

        Each case below starts from the frozen bundle, which yields NO reasons,
        and breaks exactly one thing. The expected reason list is asserted
        exactly, so deleting any single predicate fails here.
        """
        base = BUNDLE_TEXT
        self.assertEqual(bundle.assert_membership(base), [],
                         "the frozen bundle must satisfy every predicate, or "
                         "these one-defect variants prove nothing")
        drop = lambda pred: "\n".join(
            l for l in base.splitlines() if not pred(l)) + "\n"
        cases = [
            ("", ["EMPTY_BUNDLE"]),
            (base.split("\n", 1)[1], ["missing magic"]),
            (base.replace("modules=C1Prim", "modules=CZZZ", 1),
             ["modules line missing expected seven-module set"]),
            (drop(lambda l: l.startswith("status\tC3Clos")),
             ["missing status for C3Clos", "C3Clos not ACCEPT"]),
            (base.replace("status\tC1Prim\tACCEPT", "status\tC1Prim\tREFUSE", 1),
             ["C1Prim not ACCEPT"]),
            (base.replace("status\tC7Reject\tREFUSE", "status\tC7Reject\tACCEPT", 1),
             ["C7Reject not REFUSE"]),
            (drop(lambda l: l.startswith("export\t")), ["no export lines"]),
        ]
        for text, want in cases:
            with self.subTest(want=want[0]):
                self.assertEqual(bundle.assert_membership(text), want)

    def test_a_failing_predicate_stops_the_build_before_MEMBERSHIP_OK(self) -> None:
        """The other half of H4: ignoring assert_membership's result -- so
        MEMBERSHIP_OK printed unconditionally -- also survived.

        Driven by making the predicate REPORT, not by feeding a bad dump: a
        malformed dump makes build_text raise and cmd_build returns 2 before
        the membership gate is reached, so such a fixture asserts rc 2 and no
        MEMBERSHIP_OK while never exercising this branch at all. My first
        version did exactly that and the mutation survived it.
        """
        import io
        from unittest import mock
        from contextlib import redirect_stdout, redirect_stderr
        out, err = io.StringIO(), io.StringIO()
        with mock.patch.object(bundle, "assert_membership",
                               lambda _t: ["planted reason"]):
            with redirect_stdout(out), redirect_stderr(err):
                rc = bundle.main(["build", "--corpus", str(CORPUS),
                                  "--dumps", str(DUMPS)])
        text = out.getvalue() + err.getvalue()
        self.assertEqual(rc, 2, text)
        self.assertNotIn("MEMBERSHIP_OK", out.getvalue())
        self.assertIn("planted reason", text)

        # Control: with no reasons the build proceeds past the gate.
        out2, err2 = io.StringIO(), io.StringIO()
        with mock.patch.object(bundle, "assert_membership", lambda _t: []):
            with redirect_stdout(out2), redirect_stderr(err2):
                bundle.main(["build", "--corpus", str(CORPUS),
                             "--dumps", str(DUMPS)])
        self.assertIn("MEMBERSHIP_OK", out2.getvalue())

    def test_leak_detects_every_arm_it_claims_to(self) -> None:
        """AC10 round 6, H6. The round-5 M4 repair widened validate.LEAKY AND
        bundle.LEAK together, but every fixture landed on the jstg side:
        dropping the backslash arm from bundle.LEAK broke nothing, and so did
        dropping its pid/hostname/timestamp arms. The only adapter-side test
        used a slash path, exercising one arm of five.
        """
        # AC10 round 7, H4: the `\bpid\s+\d` arm was NOT in this list, so it
        # could be deleted from BOTH patterns in silence while this test's
        # name asserted every arm was covered. The arm count is pinned below
        # so a seventh arm cannot arrive unfixtured either.
        for token in (r"build\artifacts\main", r"C:\Users\bob",
                      r"..\..\etc", "pid=4321", "worker pid 4321",
                      "hostname=buildbox",
                      "2026-09-06T10:22:", "/abs/path/here"):
            with self.subTest(token=token):
                self.assertTrue(bundle.LEAK.search(token),
                                f"bundle.LEAK does not see {token!r}")

    def test_the_leak_pattern_has_exactly_the_arms_that_are_fixtured(self) -> None:
        """H4's other half. Six alternatives, six covered. Adding a seventh
        without a fixture fails here rather than passing silently."""
        arms = bundle.LEAK.pattern.split("|")
        self.assertEqual(
            len(arms), 6,
            f"LEAK now has {len(arms)} alternatives: {arms}. Add a token for "
            "the new arm to test_leak_detects_every_arm_it_claims_to and "
            "update this count.")

    @staticmethod
    def _top_level_alternations(pattern: str) -> int:
        """Count `|` at nesting depth zero, outside character classes.

        Periodic review 871, L5. The sibling test above counts arms with
        `pattern.split("|")`, which is right for today's pattern and wrong for
        a plausible tomorrow's: a `|` inside `[...]` or inside a group is not
        an alternation, and one there would make the canary miscount in either
        direction -- silently passing a seventh arm, or failing over a sixth
        that never changed.
        """
        depth = in_class = 0
        escaped = False
        arms = 1
        for ch in pattern:
            if escaped:
                escaped = False
            elif ch == "\\":
                escaped = True
            elif in_class:
                if ch == "]":
                    in_class = 0
            elif ch == "[":
                in_class = 1
            elif ch == "(":
                depth += 1
            elif ch == ")":
                depth -= 1
            elif ch == "|" and depth == 0:
                arms += 1
        return arms

    def test_the_arm_count_survives_a_pipe_inside_a_class_or_group(self) -> None:
        """L5 -- the canary is right today and fragile by construction.

        This does not replace the split-based count; it stands beside it, so
        the two must agree on the real pattern, and it demonstrates on
        synthetic patterns that the split is the one that breaks.
        """
        real = bundle.LEAK.pattern
        self.assertEqual(
            self._top_level_alternations(real), len(real.split("|")),
            "the robust count and the naive split disagree on the SHIPPED "
            "pattern; the sibling canary's number is the one to trust only "
            "while they agree")
        self.assertEqual(self._top_level_alternations(real), 6)

        # Control: the two methods must actually differ somewhere, or this
        # test is an elaborate restatement of the split. Each case below is a
        # shape a future arm could plausibly take.
        for pattern, arms in (
            (r"a|[b|c]", 2),        # pipe inside a character class
            (r"a|(b|c)", 2),        # pipe inside a group
            (r"a|b\|c", 2),         # escaped pipe, a literal '|' to match
        ):
            with self.subTest(pattern=pattern):
                self.assertEqual(self._top_level_alternations(pattern), arms)
                self.assertNotEqual(
                    len(pattern.split("|")), arms,
                    f"{pattern!r} was meant to break the naive split and did "
                    "not; pick a case that actually distinguishes them")

    def test_leak_and_leaky_are_the_same_pattern(self) -> None:
        """The property the repair's own comment says is the point, asserted.

        "Kept byte-identical with validate.LEAKY, which is the point: two
        readers disagreeing about what a leak is would let one publish what
        the other refuses." Nothing checked it -- the reviewer had to compare
        them by hand.
        """
        import sys
        sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "jstg"))
        import validate as _v
        self.assertEqual(bundle.LEAK.pattern, _v.LEAKY.pattern)

    def test_leak_detects_checkout_path(self) -> None:
        text = "GHC-JVM-ADAPTER-BUNDLE-v0\npath=/Users/angerman/Projects/x\n"
        leaks = bundle.assert_no_leak(text)
        self.assertTrue(leaks)
        self.assertTrue(any("LEAK" in x for x in leaks))

    def test_the_leak_gate_STOPS_the_build_and_writes_no_bundle(self) -> None:
        """AC10 round 10, M2 -- the gate was wired and nothing tested it.

        `if leaks:` in cmd_build survived mutation to `if False:` across all
        four suites. LEAK's arms are tested individually and the pattern is
        asserted equal to validate.LEAKY, but nothing checked that a DETECTED
        leak actually stops the build. Detecting a leak and refusing to
        publish it are two different behaviours and only the first was held.

        The leaking document is not synthetic. `bundle-run1.txt` is tracked
        and carries `source=oracle/0002/corpus/C7Reject.hs:15`, which `jstg
        validate` refuses under R3.5 while `canonicalize` re-emits at rc 0.
        It passes membership, so it reaches the leak gate instead of stopping
        at an earlier one -- asserted below, because a fixture that stopped
        earlier would make this test pass for the wrong reason.
        """
        leaking = (DUMPS / "bundle-run1.txt").read_text(encoding="utf-8")
        self.assertTrue(bundle.assert_no_leak(leaking),
                        "premise: the fixture must actually leak")
        self.assertEqual(bundle.assert_membership(leaking), [],
                         "premise: it must reach the LEAK gate, not stop at membership")

        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "bundle.txt"
            buf, err = io.StringIO(), io.StringIO()
            real_build_text = bundle.build_text
            bundle.build_text = lambda *a, **k: leaking
            try:
                with redirect_stdout(buf), redirect_stderr(err):
                    code = bundle.main([
                        "build", "--corpus", str(CORPUS),
                        "--dumps", str(DUMPS), "--out", str(out),
                    ])
            finally:
                bundle.build_text = real_build_text

        self.assertEqual(code, 2, "a leaking bundle must fail closed")
        self.assertFalse(out.exists(), "a leaking bundle must not be written")
        self.assertIn("FAIL-CLOSED", err.getvalue())
        self.assertIn("LEAK", err.getvalue())
        self.assertNotIn("NO_LEAK", buf.getvalue())

    def test_committed_bundle_matches_what_build_text_emits(self) -> None:
        """AC10 round 6, M1. The emitter and the tracked artifact were untied.

        rerun_criteria AC4 compared them with .strip(), and no unit test
        compared them at all, so either side could drift. Exact bytes:
        build_text(CORPUS, DUMPS) == patches/ghc/corpus/observed/bundle.txt.
        """
        if not (DUMPS / "C7Reject-stg.txt").is_file():
            self.fail("dumps missing")
        built = bundle.build_text(CORPUS, DUMPS)
        committed = (DUMPS / "bundle.txt").read_text(encoding="utf-8")
        self.assertEqual(built, committed)

    def test_build_from_real_dumps(self) -> None:
        if not (DUMPS / "C7Reject-stg.txt").is_file():
            self.fail("dumps missing")
        text = bundle.build_text(CORPUS, DUMPS)
        self.assertTrue(text.startswith(bundle.MAGIC))
        self.assertIn("not=jstg-v1", text)
        self.assertEqual(bundle.assert_membership(text), [])
        self.assertEqual(bundle.assert_no_leak(text), [])
        self.assertNotIn("/Users/", text)
        self.assertNotIn("/nix/store/", text)
        for mod in identity.MODULES:
            self.assertIn(f"status\t{mod}\t", text)
        self.assertIn("status\tC7Reject\tREFUSE", text)
        self.assertIn("form=unpackClosure#", text)
        for mod in refuse.ACCEPT_MODULES:
            self.assertIn(f"status\t{mod}\tACCEPT", text)

    def test_cli_membership_printed_before_hash(self) -> None:
        """Freeze AC4: membership/non-empty MUST run before hashing."""
        buf = io.StringIO()
        err = io.StringIO()
        with redirect_stdout(buf), redirect_stderr(err):
            code = bundle.main(
                ["build", "--corpus", str(CORPUS), "--dumps", str(DUMPS)]
            )
        self.assertEqual(code, 0)
        out = buf.getvalue()
        self.assertIn("MEMBERSHIP_OK", out)
        self.assertIn("sha256=", out)
        self.assertLess(out.index("MEMBERSHIP_OK"), out.index("sha256="))
        self.assertEqual(err.getvalue(), "")

    def test_disabled_cli_writes_nothing(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "bundle.txt"
            out.write_text("stale\n", encoding="utf-8")
            buf = io.StringIO()
            err = io.StringIO()
            with redirect_stdout(buf), redirect_stderr(err):
                code = bundle.main(
                    [
                        "build",
                        "--corpus",
                        str(CORPUS),
                        "--dumps",
                        str(DUMPS),
                        "--out",
                        str(out),
                        "--disabled",
                    ]
                )
            self.assertEqual(code, 0)
            self.assertFalse(out.exists())
            self.assertIn("DISABLED: no bundle written", buf.getvalue())
            self.assertEqual(err.getvalue(), "")


class BundleContentSensitivityTests(unittest.TestCase):
    """2026-09-06 AC10 review, F2. The bundle must depend on STG content.

    build_text emits a header, export names, cross-module refs and
    ACCEPT/REFUSE verdicts. Nothing else from the dumps reaches it, so two
    corpora whose STG differs -- but whose exports, refs and verdicts agree --
    bundle IDENTICALLY. That is how a raw-closure primop can pass AC6 while
    leaving the published AC4 hash untouched.

    A first attempt at this test replaced every dump with name-only stubs and
    PASSED, but only because the stubs dropped C6Xmod's three ref lines. Refs
    are content-derived, so that green said nothing about bodies. This version
    holds exports, refs and verdicts fixed and varies only a body.
    """

    def _copy_with_extra_binding(self, dest: Path) -> None:
        """Real dumps, plus one extra local binding in C1Prim.

        The added binding exports nothing, references no other module, and
        applies an already-allowed primop, so exports, refs and every verdict
        are unchanged. Only the STG differs.
        """
        for src in DUMPS.glob("*-stg.txt"):
            text = src.read_text()
            if src.name == "C1Prim-stg.txt":
                text += "C1Prim.extraLocal = \\r [d] +## [d d];\n"
            (dest / src.name).write_text(text)

    def _copy_with_same_line_count_edit(self, dest: Path) -> None:
        """Change body CONTENT without changing the line COUNT."""
        for src in DUMPS.glob("*-stg.txt"):
            text = src.read_text()
            if src.name == "C1Prim-stg.txt":
                assert "+## [" in text, "fixture anchor moved"
                text = text.replace("+## [", "+#  [", 1)
            (dest / src.name).write_text(text)

    def test_digest_tracks_body_CONTENT_not_merely_its_length(self) -> None:
        """AC10 round 5, HIGH 4.

        test_body_change_changes_the_bundle APPENDS a line, so it varies
        content and length together and cannot separate them: replacing the
        digest with a line COUNT survived it. That is Goal 0002's F2 at
        reduced strength -- "a raw-closure primop can pass AC6 while leaving
        the published hash untouched" -- and the control written to stop F2
        recurring could not see it. This edit keeps the line count identical.
        """
        real = bundle.build_text(CORPUS, DUMPS)
        with tempfile.TemporaryDirectory() as td:
            other = Path(td)
            self._copy_with_same_line_count_edit(other)
            a = (DUMPS / "C1Prim-stg.txt").read_text()
            b = (other / "C1Prim-stg.txt").read_text()
            self.assertEqual(len(a.splitlines()), len(b.splitlines()),
                             "the edit changed the line count; it must not")
            self.assertNotEqual(a, b, "the edit changed nothing")
            mutated = bundle.build_text(CORPUS, other)
        self.assertNotEqual(
            real, mutated,
            "the bundle digest is blind to body CONTENT: an edit that keeps "
            "the line count identical left it unchanged")

    def test_body_change_changes_the_bundle(self) -> None:
        real = bundle.build_text(CORPUS, DUMPS)
        with tempfile.TemporaryDirectory() as td:
            other = Path(td)
            self._copy_with_extra_binding(other)
            mutated = bundle.build_text(CORPUS, other)
        self.assertNotEqual(
            real, mutated,
            "bundle is blind to STG bodies: an added binding left it identical")


class PreBannerContentTests(unittest.TestCase):
    """Eighth AC10 review, finding 5. STG before the banner was invisible.

    refuse and bundle sliced at `text.index(header)` while identity read the
    whole file, so a binding PREPENDED to a dump satisfied export-presence
    while being invisible to the classifier and the digest: a `unpackClosure#`
    binding gave ACCEPT and a bundle byte-identical to the baseline.

    Both existing F2 controls APPEND, so neither could see this. This one
    prepends.
    """

    def _prepend(self, dest: Path, extra: str) -> None:
        for src in DUMPS.glob("*-stg.txt"):
            text = src.read_text()
            (dest / src.name).write_text(
                extra + text if src.name == "C1Prim-stg.txt" else text)

    def test_prepended_deny_form_is_refused_not_ignored(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            d = Path(td)
            self._prepend(d, "C1Prim.leak = {} \\r [x] unpackClosure# [x];\n")
            with self.assertRaises(ValueError) as ctx:
                bundle.build_text(CORPUS, d)
        self.assertIn("before the", str(ctx.exception))

    def test_whitespace_before_banner_is_accepted(self) -> None:
        """A blank line ahead of the banner is what GHC actually writes."""
        with tempfile.TemporaryDirectory() as td:
            d = Path(td)
            self._prepend(d, "\n\n")
            self.assertTrue(bundle.build_text(CORPUS, d))


class BundlePathIndependenceTests(unittest.TestCase):
    """2026-09-06 AC10 review, F8. RED until the bundle drops paths.

    refuse.display_path truncated at the hardcoded marker 'oracle/0002/corpus/'
    and returned the remainder, so the bundle carried
    'source=oracle/0002/corpus/C7Reject.hs:15' -- a path -- while bundle.LEAK,
    which matches only absolute prefixes, printed NO_LEAK over it. The
    invariance AC4 demonstrated was invariance to the prefix the code deletes:
    a corpus outside that marker falls back to the bare filename and hashes
    differently.
    """

    def _copy_corpus(self, dest: Path) -> Path:
        out = dest / "mysrc"
        out.mkdir()
        for hs in CORPUS.glob("*.hs"):
            (out / hs.name).write_text(hs.read_text(), encoding="utf-8")
        return out

    def test_bundle_contains_no_path_token(self) -> None:
        text = bundle.build_text(CORPUS, DUMPS)
        offenders = [ln for ln in text.splitlines() if "/" in ln]
        self.assertEqual(offenders, [], f"path-bearing lines: {offenders}")

    def test_bundle_is_independent_of_corpus_location(self) -> None:
        here = bundle.build_text(CORPUS, DUMPS)
        with tempfile.TemporaryDirectory() as td:
            elsewhere = bundle.build_text(self._copy_corpus(Path(td)), DUMPS)
        self.assertEqual(
            here, elsewhere,
            "bundle depends on where the corpus lives")


class DisabledPathValidatesInputTests(unittest.TestCase):
    """2026-09-06 AC10 review, F10. RED until --disabled reads its input.

    The disabled branch returned before reading anything, so it exited 0 even
    with --corpus /no/such/dir. It showed that the branch was taken, not that
    the exporter is non-invasive -- a check that could not fail.
    """

    def test_disabled_fails_closed_on_a_bad_corpus(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            out = Path(td) / "b.bundle"
            with redirect_stdout(io.StringIO()), redirect_stderr(io.StringIO()) as err:
                rc = bundle.main([
                    "build", "--disabled",
                    "--corpus", str(Path(td) / "nope"),
                    "--dumps", str(Path(td) / "nope"),
                    "--out", str(out)])
        self.assertEqual(rc, 2, "disabled accepted a nonexistent corpus")
        self.assertIn("FAIL-CLOSED", err.getvalue())

    def test_disabled_still_writes_no_bundle_on_a_real_corpus(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            out = Path(td) / "b.bundle"
            with redirect_stdout(io.StringIO()) as buf, redirect_stderr(io.StringIO()):
                rc = bundle.main([
                    "build", "--disabled",
                    "--corpus", str(CORPUS), "--dumps", str(DUMPS),
                    "--out", str(out)])
            self.assertEqual(rc, 0)
            self.assertFalse(out.exists())
        self.assertIn("DISABLED: no bundle written", buf.getvalue())


if __name__ == "__main__":
    unittest.main()
