#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0003 AC6 and AC7.

AC6: CLI diagnostics include source/module/symbol context without absolute
nondeterministic paths.
AC7: parser/validator fuzzing is bounded and has no crash/hang on the
committed corpus.

Frozen interpretation for AC7: a stated time and case bound recorded WITH the
result. N cases without a crash bound the rate at about 3/N and NEVER
establish zero.
"""
from __future__ import annotations

import io
import re
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stdout, redirect_stderr
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
ROOT = HERE.parents[2]
BUNDLE = ROOT / "patches/ghc/corpus/observed/bundle.txt"

import cli  # noqa: E402


class CliDiagnosticTests(unittest.TestCase):
    def _run(self, argv):
        out, err = io.StringIO(), io.StringIO()
        with redirect_stdout(out), redirect_stderr(err):
            rc = cli.main(argv)
        return rc, out.getvalue() + err.getvalue()

    def test_validate_NAMES_the_optional_headers_it_carried(self) -> None:
        """AC10 round 10, M4.

        R2.5: a reader MUST accept an `x-` key, MUST NOT interpret it, and
        MUST NAME IT IN ITS VERDICT. features.check does name them --
        Verdict.unknown_optional carries the keys -- but `jstg validate`
        printed only "valid; N records, M headers" and dropped the tuple, so
        the one surface a user actually reads never named them.

        Accepting silently and accepting-and-naming are different behaviours
        and R2.5 requires the second, which is the whole point of the rule: an
        optional field that no one is told about is indistinguishable from one
        that was ignored.
        """
        with tempfile.TemporaryDirectory() as tmp:
            doc = Path(tmp) / "with-optional.txt"
            lines = BUNDLE.read_text(encoding="utf-8").split("\n")
            lines.insert(1, "x-note=hello")
            doc.write_text("\n".join(lines), encoding="utf-8")
            rc, text = self._run(["validate", str(doc)])
        self.assertEqual(rc, 0, text)
        self.assertIn("x-note", text,
                      "R2.5 requires the verdict to NAME the optional header")

    def test_a_transforming_command_WARNS_about_what_validate_refuses(self) -> None:
        """AC10 round 10, HIGH 1.

        canonicalize/hash/pretty/diff read through _read_bundle, which admits
        (R1.2/R2.4/R2.6) and never validates. A document `jstg validate`
        refuses under R3.5 was therefore re-emitted at rc 0 with ZERO bytes on
        stderr, and `hash` published a digest of it.

        Refusing is NOT the fix and would be a defect of its own: R1.4 and
        R1.5 require lossless round-trip, so a reader must be able to
        canonicalize a non-conforming document precisely in order to inspect
        it. The defect is the silence, not the acceptance. rc stays 0 and
        stdout is unchanged so piping still works; what changes is that the
        document is no longer re-emitted without a word.

        The offending document is tracked, not synthetic: bundle-run1.txt
        carries source=oracle/0002/corpus/C7Reject.hs:15, a stale artifact
        from before the emitter learned to write a bare basename.
        """
        leaking = ROOT / "patches/ghc/corpus/observed/bundle-run1.txt"
        out, err = io.StringIO(), io.StringIO()
        with redirect_stdout(out), redirect_stderr(err):
            rc = cli.main(["canonicalize", str(leaking)])
        self.assertEqual(rc, 0,
                         "round-trip must still succeed; R1.5 requires preservation")
        self.assertIn("GHC-JVM-ADAPTER-BUNDLE-v0", out.getvalue(),
                      "stdout must still carry the document verbatim")
        self.assertIn("R3.5", err.getvalue(), "the warning must name the rule")
        self.assertNotIn("R3.5", out.getvalue(),
                         "the warning must not contaminate the emitted document")

    def test_the_golden_bundle_transforms_with_a_SILENT_stderr(self) -> None:
        """The control for the test above.

        A warning that fired on every document would satisfy that test while
        making the tool useless, so this pins the other direction: a
        conforming document still transforms with nothing on stderr.
        """
        out, err = io.StringIO(), io.StringIO()
        with redirect_stdout(out), redirect_stderr(err):
            rc = cli.main(["canonicalize", str(BUNDLE)])
        self.assertEqual(rc, 0)
        self.assertEqual(err.getvalue(), "", "a valid document must warn about nothing")

    def test_the_PUBLISHING_commands_warn_about_every_rule_not_just_R3_5(self) -> None:
        """Periodic review 871, H1 — the class repaired at one instance.

        Round 10's HIGH was that canonicalize/hash/pretty/diff re-emit a
        document `validate` refuses, at rc 0 with zero bytes on stderr. The
        repair scoped the warning to R3.5, so the original sentence stayed
        literally true for R1.x, R2.x, R3.1-R3.4, R5.1 and R5.2: a document
        whose only defect is a bad stg digest still got rc 0, an empty stderr,
        and a published digest.

        The R3.5-only scoping was argued from `diff`'s needs -- warning on
        every error drowns it in R3.1-R3.3 notes about record order, which is
        what diff exists to call "not different". That argument is sound for
        diff and was never made for the two commands that PUBLISH. So the
        scoping now follows the argument: canonicalize and hash say
        everything, diff and pretty say only what gets carried out into the
        world.
        """
        src = BUNDLE.read_text(encoding="utf-8")
        digest = re.search(r"^stg\t\S+\t([0-9a-f]{64})", src, re.M).group(1)
        with tempfile.TemporaryDirectory() as tmp:
            doc = Path(tmp) / "bad-digest.txt"
            doc.write_text(src.replace(digest, "NOTAREALDIGEST"), encoding="utf-8")

            for cmd in ("canonicalize", "hash"):
                out, err = io.StringIO(), io.StringIO()
                with redirect_stdout(out), redirect_stderr(err):
                    rc = cli.main([cmd, str(doc)])
                self.assertEqual(rc, 0, f"{cmd} must still round-trip")
                self.assertIn("R3.1", err.getvalue(),
                              f"{cmd} publishes; it must not be silent about R3.1")

            # pretty stays scoped to R3.5: it renders a view, it does not
            # publish a document or a digest of one.
            out, err = io.StringIO(), io.StringIO()
            with redirect_stdout(out), redirect_stderr(err):
                rc = cli.main(["pretty", str(doc)])
            self.assertEqual(rc, 0)
            self.assertNotIn("R3.1", err.getvalue(),
                             "pretty is not a publishing command")

    def test_fuzz_refuses_a_case_count_that_bounds_nothing(self) -> None:
        """AC10 round 11, LOW 3 -- the tool printed a non-bound as a bound.

        `--cases 0` reported "with 0 crashes the rate is bounded at about 3/0
        at 95%" and exited 0; `--cases -5` reported "3/-5". Neither is a
        bound, and 0 cases is a claim over zero observations wearing a
        measurement's clothes.

        This module's own docstring says the bound is printed "because 'no
        crashes' without a bound is the claim this project has repeatedly had
        to retract". A bound of 3/0 is that same claim with arithmetic on top.
        Refused at argument parsing, where a bad request is cheapest to stop.
        """
        for n in ("0", "-5"):
            with self.subTest(cases=n):
                rc, text = self._run(["fuzz", str(BUNDLE), "--cases", n])
                self.assertEqual(rc, 2, f"--cases {n} must fail closed:\n{text}")
                self.assertNotIn("3/0", text)
                self.assertNotIn("3/-5", text)
                self.assertIn("cases", text.lower())

        # Control: a positive count still runs and still prints a real bound,
        # so the guard refuses the degenerate request and nothing else.
        rc, text = self._run(["fuzz", str(BUNDLE), "--cases", "5"])
        self.assertEqual(rc, 0, text)
        self.assertIn("3/5", text)

    def test_fuzz_counts_a_slow_case_as_a_finding(self) -> None:
        """AC1-AC9 adversarial review, AC7 -- "no crash/hang", half enforced.

        AC7 says fuzzing has no crash OR HANG on the committed corpus. `fuzz`
        had no deadline of any kind: a target sleeping 30 seconds simply did
        not return, and the review measured exactly that. A hang is not a
        crash, nothing counted it, and the criterion's second word was
        unenforced while AC7 was recorded DEMONSTRATED.

        Bound, stated rather than implied: this detects a case that RETURNS
        slowly. A target that never returns at all still hangs the process --
        stopping that needs a subprocess or a signal, and neither is portable
        enough to put in the reader. What this closes is the case the criterion
        can actually observe.
        """
        import time as _t
        slow = cli.FUZZ_CASE_SECONDS + 0.2
        r = cli.fuzz(BUNDLE.read_text(encoding="utf-8"), cases=1, seed=1,
                     _target=lambda _p: _t.sleep(slow))
        self.assertEqual(r.crashes, 1, "a case over the deadline must count")
        self.assertIn("HANG", r.first_crash)

        # Control: a fast target is not a finding, so the deadline flags
        # slowness rather than flagging everything.
        ok = cli.fuzz(BUNDLE.read_text(encoding="utf-8"), cases=2, seed=1,
                      _target=lambda _p: None)
        self.assertEqual(ok.crashes, 0, ok.first_crash)

    def test_golden_bundle_validates_exit_zero(self) -> None:
        rc, text = self._run(["validate", str(BUNDLE)])
        self.assertEqual(rc, 0, text)

    def test_diagnostic_names_module_and_symbol(self) -> None:
        with tempbundle(BUNDLE, add=("export", ("ZZZGhost.mySym",))) as p:
            rc, text = self._run(["validate", str(p)])
        self.assertEqual(rc, 2)
        self.assertIn("ZZZGhost", text)
        self.assertIn("mySym", text)
        self.assertIn("R2.2", text)

    def test_no_absolute_path_in_a_diagnostic(self) -> None:
        """AC6. The input path itself is reported as a BASENAME."""
        with tempbundle(BUNDLE, add=("export", ("ZZZGhost.f",))) as p:
            rc, text = self._run(["validate", str(p)])
        self.assertEqual(rc, 2)
        self.assertNotIn(str(p.parent), text)
        self.assertNotIn("/private", text)
        self.assertIn(p.name, text)

    def test_missing_file_fails_closed_without_a_path(self) -> None:
        rc, text = self._run(["validate", "/nonexistent/deep/path/x.txt"])
        self.assertEqual(rc, 2)
        self.assertNotIn("/nonexistent/deep", text)

    def _nonutf8(self):
        """A file that is INVALID ONLY because it cannot be decoded.

        AC10 round 6, H2. The first version began `JSTG/1`, so the magic check
        produced rc=2 whether or not the decode failed. The second began with
        the valid magic but carried no `modules` header -- and when 52c80e59
        made that a refusal, R2.1 produced rc=2 instead, disarming the fixture
        a second time. Both passed for the wrong reason.

        This is the frozen bundle, which validates, with undecodable bytes
        injected into an `x-` header value. Under latin-1 it decodes and
        VALIDATES (rc=0); under utf-8 it cannot be read at all. So a handler
        that stops catching UnicodeDecodeError is the only way rc can be 2.
        test_the_nonutf8_fixture_is_valid_except_for_its_encoding pins that
        premise, so a future validator rule cannot silently disarm it again.
        """
        import tempfile
        d = tempfile.TemporaryDirectory()
        q = Path(d.name) / "not-utf8.txt"
        raw = BUNDLE.read_bytes()
        head, sep, tail = raw.partition(b"\n")
        q.write_bytes(head + sep + b"x-probe=\xff\xfe\x00\n" + tail)
        return d, q

    def test_R1_1_a_CRLF_document_is_refused(self) -> None:
        """AC10 round 8, L1. R1.1 says a document is LF-terminated with a
        trailing newline, and only the WRITER half was enforced: Path.read_text
        applies universal-newline translation, so a CRLF bundle validated at
        rc 0 and `canonicalize` repaired it without comment. The reader never
        saw the CR. Reading bytes is the only way to see what the file holds.
        """
        raw = BUNDLE.read_bytes()
        with tempfile.TemporaryDirectory() as td:
            q = Path(td) / "crlf.txt"
            q.write_bytes(raw.replace(b"\n", b"\r\n"))
            rc, text = self._run(["validate", str(q)])
        self.assertEqual(rc, 2, text)
        self.assertIn("R1.1", text)

    def test_R1_1_a_document_without_a_trailing_newline_is_refused(self) -> None:
        """The sibling clause of the same rule, which also validated at rc 0
        while canonicalize emitted one more byte than it read."""
        raw = BUNDLE.read_bytes()
        with tempfile.TemporaryDirectory() as td:
            q = Path(td) / "notrail.txt"
            q.write_bytes(raw.rstrip(b"\n"))
            rc, text = self._run(["validate", str(q)])
        self.assertEqual(rc, 2, text)
        self.assertIn("R1.1", text)

    def test_R1_1_the_frozen_bundle_still_passes_both_clauses(self) -> None:
        """The control: a reader that refused every document would satisfy the
        two tests above."""
        rc, text = self._run(["validate", str(BUNDLE)])
        self.assertEqual(rc, 0, text)

    def test_the_nonutf8_fixture_is_valid_except_for_its_encoding(self) -> None:
        """The premise every non-UTF-8 test rests on, asserted.

        AC10 round 7, H2. Commit d054d507 claimed this test existed. It did
        not -- only the docstring above referenced it, because the script that
        added it errored before reaching it and the grep-it-back-out check
        looked for the helper rather than the guard. Sixth false claim in this
        project's history.

        Without it the fixture is disarmable: a plausible future rule -- refuse
        a NUL in a header value, which is exactly what \xff\xfe\x00 decodes
        to under latin-1 -- would make rc 2 arrive for a reason that is not the
        decode, and all three decode fixtures would pass while measuring
        nothing. That has now happened twice, via the magic check and via R2.1.
        """
        d, q = self._nonutf8()
        try:
            raw = q.read_bytes()
            with self.assertRaises(UnicodeDecodeError):
                raw.decode("utf-8")
            decoded = raw.decode("latin-1")
            import canonical as _c
            import features as _f
            import validate as _v
            model = _c.parse(decoded)
            self.assertEqual(_f.check(model).status, "ACCEPT",
                             "fixture is refused by features.check for a "
                             "reason other than its encoding")
            self.assertEqual(_v.validate(model).errors, [],
                             "fixture is refused by validate for a reason "
                             "other than its encoding; the decode tests are "
                             "no longer measuring the decode")
        finally:
            d.cleanup()

    def test_non_utf8_fails_closed_at_the_validate_site(self) -> None:
        """Round 1's HIGH 2 was a traceback on undecodable input. The fix
        landed in cli.py with NO fixture: narrowing the handler back to
        `except (OSError,)` produced zero failures. Round 2 already recorded
        one round-1 fix being reintroduced as a defect; this is that shape."""
        d, q = self._nonutf8()
        try:
            rc, text = self._run(["validate", str(q)])
        finally:
            d.cleanup()
        self.assertEqual(rc, 2, text)
        self.assertIn("not-utf8.txt", text)
        self.assertNotIn("Traceback", text)

    def test_non_utf8_fails_closed_at_the_fuzz_site(self) -> None:
        """The SECOND call site. cli.py reads the file in two places, and a
        fixture for one says nothing about the other."""
        d, q = self._nonutf8()
        try:
            rc, text = self._run(["fuzz", str(q), "--cases", "5"])
        finally:
            d.cleanup()
        self.assertEqual(rc, 2, text)
        self.assertIn("not-utf8.txt", text)
        self.assertNotIn("Traceback", text)


class FuzzTests(unittest.TestCase):
    def test_fuzz_is_bounded_and_survives(self) -> None:
        """AC7. Bounds are stated in the result, not implied."""
        r = cli.fuzz(BUNDLE.read_text(encoding="utf-8"), cases=400, seed=20260906)
        self.assertEqual(r.crashes, 0, r.first_crash)
        self.assertEqual(r.cases, 400)
        self.assertIn("3/400", r.bound)

    def test_fuzz_bound_never_claims_zero(self) -> None:
        r = cli.fuzz("x", cases=10, seed=1)
        self.assertNotIn("no crashes possible", r.bound.lower())
        self.assertIn("does not establish zero", r.bound.lower())

    def test_fuzz_detects_the_classes_it_used_to_swallow(self) -> None:
        """Periodic review H1. `except (ValueError, KeyError, IndexError)`
        treated all three as refusals, but only the parser raises a refusal:
        KeyError and IndexError are exactly what an index- and dict-driven
        validator raises when it HAS a bug. A planted IndexError fired 7 times
        in 400 cases while the tool printed 0 crash(es). One control per
        swallowed class, because the existing control planted a RuntimeError
        -- the one class outside the blind spot."""
        for exc in (IndexError("tuple index out of range"), KeyError("missing")):
            with self.subTest(cls=type(exc).__name__):
                def target(_t, _e=exc):
                    raise _e
                r = cli.fuzz(BUNDLE.read_text(encoding="utf-8"), cases=25,
                             seed=7, _target=target)
                self.assertGreater(r.crashes, 0,
                                   f"{type(exc).__name__} still swallowed")

    def test_fuzz_still_treats_a_parser_refusal_as_correct(self) -> None:
        """The other direction: a genuine refusal must NOT count as a crash,
        or narrowing the handler would turn every malformed draw into noise."""
        import canonical as _c

        def refuse(_t):
            raise _c.Refusal("FAIL-CLOSED: nope")

        r = cli.fuzz(BUNDLE.read_text(encoding="utf-8"), cases=25, seed=7,
                     _target=refuse)
        self.assertEqual(r.crashes, 0, r.first_crash)

    def test_the_fuzzer_actually_mutates_its_input(self) -> None:
        """AC10 round 6, H5. Setting the mutation count to range(0) -- so the
        fuzzer varies NOTHING and runs the target on N identical copies of the
        seed -- SURVIVED, printing a bound byte-identical to a real run. Every
        crash-detection test plants a target that raises unconditionally, so a
        fuzzer that never varies its input satisfies all of them. Nothing
        asserted the mutation engine is a mutation engine.
        """
        seen: set[str] = set()

        def record(probe: str) -> None:
            seen.add(probe)

        text = BUNDLE.read_text(encoding="utf-8")
        cli.fuzz(text, cases=40, seed=20260906, _target=record)
        self.assertGreater(
            len(seen), 1,
            "the fuzzer produced one distinct probe over 40 cases; it is not "
            "mutating")
        self.assertNotIn(text, seen - {text},
                         "sanity: probes should differ from the seed")

    def test_fuzz_command_exits_nonzero_when_the_target_crashes(self) -> None:
        """H5's other half: returning rc 0 on a crash survived, because no test
        drove cli.main(["fuzz", ...]) against a crashing target. A gate wired
        to `jstg fuzz` would have stayed green on a real crash."""
        from unittest import mock

        # NOTE: patching cli._roundtrip does NOT work -- fuzz's signature is
        # `_target=_roundtrip`, so the default is bound at def time and the
        # module attribute is never read again. That unpatchable seam is part
        # of why this branch had no test. Drive the branch through fuzz's
        # RESULT instead, which is what main actually reads.
        crashed = cli.FuzzResult(cases=5, crashes=3, first_crash="RuntimeError: planted",
                                 bound="5 cases, 3 crash(es)")
        out, err = io.StringIO(), io.StringIO()
        with mock.patch.object(cli, "fuzz", lambda *a, **k: crashed):
            with redirect_stdout(out), redirect_stderr(err):
                rc = cli.main(["fuzz", str(BUNDLE), "--cases", "5"])
        text = out.getvalue() + err.getvalue()
        self.assertEqual(rc, 2, text)
        self.assertIn("first crash", text)

    def test_fuzz_detects_a_planted_crash(self) -> None:
        """The control: a fuzzer that never calls the target would pass."""
        r = cli.fuzz(BUNDLE.read_text(encoding="utf-8"), cases=50, seed=7,
                     _target=_always_raises)
        self.assertGreater(r.crashes, 0)


def _always_raises(_text: str) -> None:
    raise RuntimeError("planted")


class CanonicalizeHashInventoryTests(unittest.TestCase):
    """CLI canonicalize / hash / feature-inventory. Controls that fire."""

    def _run(self, argv):
        out, err = io.StringIO(), io.StringIO()
        with redirect_stdout(out), redirect_stderr(err):
            rc = cli.main(argv)
        return rc, out.getvalue(), err.getvalue()

    def test_new_commands_use_shared_read_bundle(self) -> None:
        """A fourth path.read_text is the unguarded-UTF-8 defect, again.

        AC10 round 5, L1: the loop body used to be `assertIn("_read_bundle",
        src)` executed once per command against the WHOLE FILE, which the
        `def _read_bundle` line satisfies on its own. It never related a
        command to the shared reader. Parse the function bodies instead.
        """
        import ast
        src = (HERE / "cli.py").read_text(encoding="utf-8")
        tree = ast.parse(src)
        # AC10 round 8, L1. There is now ONE read site, not three: every
        # command routes through _read_document, which reads BYTES so it can
        # see CRLF and a missing trailing newline that Path.read_text silently
        # normalises away. One place decides UTF-8 and line discipline.
        #
        # Counted over the AST, not the source text -- a substring count also
        # matched the helper's own DOCSTRING, which names read_text to explain
        # why it was replaced. That is the claim-versus-thing-claimed trap this
        # file has hit twice before.
        reads = [n for n in ast.walk(tree)
                 if isinstance(n, ast.Call) and isinstance(n.func, ast.Attribute)
                 and n.func.attr in ("read_bytes", "read_text")]
        self.assertEqual(
            len(reads), 1,
            f"cli.py has {len(reads)} file-read sites; every one must go "
            "through _read_document or the R1.1 and UTF-8 checks are bypassed")
        bodies = {n.name: n for n in ast.walk(tree)
                  if isinstance(n, ast.FunctionDef)}
        for cmd in ("cmd_canonicalize", "cmd_hash", "cmd_feature_inventory",
                    "cmd_pretty", "cmd_diff"):
            self.assertIn(cmd, bodies, f"{cmd} is gone")
            called = {c.func.id for c in ast.walk(bodies[cmd])
                      if isinstance(c, ast.Call) and isinstance(c.func, ast.Name)}
            self.assertIn("_read_bundle", called,
                          f"{cmd} does not read through the shared reader")

    def test_fuzz_refuses_a_seed_document_it_does_not_admit(self) -> None:
        """AC10 round 5, M2. Six commands admitted; fuzz did not, so
        `jstg fuzz badmagic.txt` printed a bound at rc=0 over a document R1.2
        says must be refused without further interpretation."""
        text = BUNDLE.read_text(encoding="utf-8")
        bad = "NOT-A-JSTG-DOCUMENT\n" + text.split("\n", 1)[1]
        with tempfile.TemporaryDirectory() as td:
            q = Path(td) / "badmagic.txt"
            q.write_text(bad, encoding="utf-8")
            rc, out, err = self._run(["fuzz", str(q), "--cases", "5"])
        self.assertEqual(rc, 2, out + err)
        self.assertNotIn("3/", out)

    def test_the_fuzz_target_actually_parses_validates_and_writes(self) -> None:
        """M2's other half: each of the three stages could be deleted from
        _roundtrip with the suite green, because the only assertion was
        crashes == 0, which a shrunken target satisfies trivially. AC7's bound
        would keep printing about a validator the fuzzer no longer ran."""
        from unittest import mock
        import canonical as _c
        import features as _f
        import validate as _v
        seen = set()

        def mark(name, real):
            def f(*a, **k):
                seen.add(name)
                return real(*a, **k)
            return f

        with mock.patch.object(_c, "parse", mark("parse", _c.parse)), \
             mock.patch.object(_f, "check", mark("check", _f.check)), \
             mock.patch.object(_v, "validate", mark("validate", _v.validate)), \
             mock.patch.object(_c, "write", mark("write", _c.write)):
            cli._roundtrip(BUNDLE.read_text(encoding="utf-8"))
        self.assertEqual(seen, {"parse", "check", "validate", "write"},
                         f"fuzz target skipped stages: {seen}")

    def test_canonicalize_is_byte_stable_on_the_frozen_bundle(self) -> None:
        frozen = BUNDLE.read_text(encoding="utf-8")
        rc, out, err = self._run(["canonicalize", str(BUNDLE)])
        self.assertEqual(rc, 0, err)
        self.assertEqual(out, frozen)

    def test_canonicalize_is_idempotent(self) -> None:
        rc1, once, err1 = self._run(["canonicalize", str(BUNDLE)])
        self.assertEqual(rc1, 0, err1)
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "once.txt"
            p.write_text(once, encoding="utf-8")
            rc2, twice, err2 = self._run(["canonicalize", str(p)])
        self.assertEqual(rc2, 0, err2)
        self.assertEqual(once, twice)

    def test_hash_changes_when_semantics_change(self) -> None:
        """Control: a hash that always returns a constant fails this."""
        rc0, h0, err0 = self._run(["hash", str(BUNDLE)])
        self.assertEqual(rc0, 0, err0)
        with tempbundle(BUNDLE, add=("export", ("C1Prim.ghost",))) as p:
            rc1, h1, err1 = self._run(["hash", str(p)])
        self.assertEqual(rc1, 0, err1)
        self.assertNotEqual(h0.strip(), h1.strip())
        self.assertRegex(h0.strip(), r"^[0-9a-f]{64}$")
        self.assertRegex(h1.strip(), r"^[0-9a-f]{64}$")

    def test_hash_ignores_blank_line_padding(self) -> None:
        """Blank lines are dropped by parse then write; hash must match.

        Named for what it does. It was called ..._reordering, but it does
        NOT reorder: hash is CORRECTLY order-sensitive, because R3.1-R3.3
        make record order normative. A name promising reordering coverage
        would have left a real gap looking covered.

        A hash of the raw file bytes would fail this. A constant hash
        would fail test_hash_changes_when_semantics_change instead.
        """
        rc0, h0, err0 = self._run(["hash", str(BUNDLE)])
        self.assertEqual(rc0, 0, err0)
        padded = "\n\n".join(BUNDLE.read_text(encoding="utf-8").splitlines()) + "\n\n"
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "padded.txt"
            p.write_text(padded, encoding="utf-8")
            rc1, h1, err1 = self._run(["hash", str(p)])
        self.assertEqual(rc1, 0, err1)
        self.assertEqual(h0.strip(), h1.strip())
        self.assertNotIn("/Users/", h1)
        self.assertNotIn("/private/", h1)

    def test_hash_and_canonicalize_do_not_leak_paths(self) -> None:
        rc, out, err = self._run(["hash", str(BUNDLE)])
        self.assertEqual(rc, 0, err)
        self.assertNotIn(str(BUNDLE.parent), out + err)
        self.assertNotIn("/Users/", out + err)
        rc2, out2, err2 = self._run(["canonicalize", str(BUNDLE)])
        self.assertEqual(rc2, 0, err2)
        self.assertNotIn(str(BUNDLE.parent), err2)
        self.assertNotIn("/Users/", err2)

    def test_every_interpreting_command_refuses_a_non_v1_magic(self) -> None:
        """AC10 round 4 CRITICAL. R1.2: a document this reader does not admit
        MUST be refused "without further interpretation". pretty rendered all
        seven modules of a NOT-A-JSTG-DOCUMENT at rc=0, and diff called it
        "order-only; not different" from a real bundle. Every command that
        interprets a document is checked, not just the one that was reported.
        """
        text = BUNDLE.read_text(encoding="utf-8")
        bad = "NOT-A-JSTG-DOCUMENT\n" + text.split("\n", 1)[1]
        with tempfile.TemporaryDirectory() as td:
            q = Path(td) / "badmagic.txt"
            q.write_text(bad, encoding="utf-8")
            for argv in (["pretty", str(q)],
                         ["canonicalize", str(q)],
                         ["hash", str(q)],
                         ["validate", str(q)],
                         ["feature-inventory", str(q)],
                         ["diff", str(BUNDLE), str(q)],
                         ["diff", str(q), str(BUNDLE)]):
                with self.subTest(cmd=argv[0], side=argv[-1] == str(q)):
                    rc, out, err = self._run(argv)
                    self.assertEqual(rc, 2, f"{argv[0]} accepted it: {out}")
                    self.assertNotIn("not different", out + err)

    def test_every_interpreting_command_refuses_a_reserved_feature(self) -> None:
        """R2.6: `requires=safepoints` is reserved-unspecified and MUST be
        refused. canonicalize/hash/pretty all returned rc=0."""
        import canonical as _c
        import features as _f
        m = _f.with_header(
            _c.parse(BUNDLE.read_text(encoding="utf-8")),
            "requires", "safepoints")
        with tempfile.TemporaryDirectory() as td:
            q = Path(td) / "reserved.txt"
            q.write_text(_c.write(m), encoding="utf-8")
            for cmd in ("pretty", "canonicalize", "hash", "validate"):
                with self.subTest(cmd=cmd):
                    rc, out, err = self._run([cmd, str(q)])
                    self.assertEqual(rc, 2, f"{cmd} accepted it: {out}")
                    self.assertIn("safepoints", out + err)

    def test_feature_inventory_lists_known_headers(self) -> None:
        rc, out, err = self._run(["feature-inventory", str(BUNDLE)])
        self.assertEqual(rc, 0, err)
        self.assertIn("bundle.txt", out)
        self.assertIn("known-headers", out)
        self.assertIn("kind=goal0002-adapter-output", out)
        self.assertIn("requires 0", out)
        self.assertIn("(none)", out)
        self.assertNotIn(str(BUNDLE.parent), out + err)

    def test_feature_inventory_names_unknown_optional(self) -> None:
        import canonical
        import features as feat
        m = feat.with_header(
            canonical.parse(BUNDLE.read_text(encoding="utf-8")),
            "x-diagnostic-hint", "anything",
        )
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "opt.txt"
            p.write_text(canonical.write(m), encoding="utf-8")
            rc, out, err = self._run(["feature-inventory", str(p)])
        self.assertEqual(rc, 0, err)
        self.assertIn("x-diagnostic-hint=anything", out)
        self.assertIn("unknown-optional 1", out)

    def test_feature_inventory_refuses_unknown_required_feature(self) -> None:
        """Fail-closed: unknown requires= is exit 2, named."""
        import canonical
        import features as feat
        m = feat.with_header(
            canonical.parse(BUNDLE.read_text(encoding="utf-8")),
            "requires", "teleportation",
        )
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "req.txt"
            p.write_text(canonical.write(m), encoding="utf-8")
            rc, out, err = self._run(["feature-inventory", str(p)])
        self.assertEqual(rc, 2, out + err)
        self.assertIn("teleportation", err)
        self.assertIn("required", err.lower())
        self.assertNotIn(str(p.parent), out + err)


class tempbundle:
    def __init__(self, src: Path, add):
        self.src, self.add = src, add

    def __enter__(self) -> Path:
        import tempfile
        sys.path.insert(0, str(HERE))
        import canonical
        m = canonical.parse(self.src.read_text(encoding="utf-8"))
        m2 = canonical.Bundle(m.magic, m.headers, m.records + (self.add,))
        self.d = tempfile.TemporaryDirectory()
        p = Path(self.d.name) / "probe-bundle.txt"
        p.write_text(canonical.write(m2), encoding="utf-8")
        return p

    def __exit__(self, *a) -> None:
        self.d.cleanup()



class DiagnosticsDoNotLeakPathsTests(unittest.TestCase):
    """Operator decision §2, closed by ADDITION rather than by amendment.

    `test_hash_and_canonicalize_do_not_leak_paths` runs both commands on a
    VALID bundle at rc 0. No diagnostic is emitted, so nothing could have
    leaked: it asserts absence from output that never had the opportunity to
    contain a path. Making it meaningful means repointing its fixture, and
    that is an amendment to an existing test.

    So this ADDS the observation it cannot make, and leaves it alone. R3.5
    forbids a path anywhere in a document; AC6 requires diagnostics to carry
    context without nondeterministic paths. The case that exercises both is a
    document that FAILS, because only then does a diagnostic exist.

    Measured before writing: the diagnostic reads
    `leaktest.txt: WARNING: R3.2: export records are not sorted` -- the
    BASENAME. `_diag_name` is correct, so this pins behaviour that already
    holds rather than reporting a defect.
    """

    def _run_on_a_failing_document(self, cmd: str):
        import os
        import io as _io
        from contextlib import redirect_stdout as _ro, redirect_stderr as _re
        text = BUNDLE.read_text(encoding="utf-8").split("\n")
        ex = [i for i, l in enumerate(text) if l.startswith("export\t")]
        self.assertGreaterEqual(len(ex), 2, "fixture has too few exports")
        text[ex[0]], text[ex[1]] = text[ex[1]], text[ex[0]]
        with tempfile.TemporaryDirectory() as td:
            deep = os.path.join(td, "unmistakable-path-segment")
            os.makedirs(deep)
            q = os.path.join(deep, "leaktest.txt")
            with open(q, "w", encoding="utf-8") as fh:
                fh.write("\n".join(text))
            out, err = _io.StringIO(), _io.StringIO()
            with _ro(out), _re(err):
                rc = cli.main([cmd, q])
            return rc, out.getvalue() + err.getvalue(), deep

    def test_a_DIAGNOSTIC_never_carries_the_absolute_path(self) -> None:
        for cmd in ("hash", "canonicalize", "validate", "pretty"):
            with self.subTest(command=cmd):
                _rc, blob, deep = self._run_on_a_failing_document(cmd)
                self.assertNotIn(
                    deep, blob,
                    f"`jstg {cmd}` echoed the absolute directory into its "
                    f"output; R3.5 forbids a path anywhere and AC6 requires "
                    f"diagnostics free of them:\n{blob[:300]}")
                self.assertNotIn("unmistakable-path-segment", blob, blob[:300])

    def test_the_failing_document_really_DOES_produce_a_diagnostic(self) -> None:
        """The control. Without it the assertions above hold vacuously again,
        which is the exact defect §2 records in the test this one supplements."""
        _rc, blob, _deep = self._run_on_a_failing_document("hash")
        self.assertTrue(
            blob.strip(),
            "the fixture produced no output at all, so the leak assertions "
            "above are once more a claim over zero observations")
        self.assertIn(
            "R3.2", blob,
            "the fixture no longer trips R3.2, so no diagnostic names a rule "
            "and the leak surface is not being exercised")


if __name__ == "__main__":
    unittest.main()
