#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Pretty and semantic-diff views: controls that fire.

Identical documents must diff empty. A one-record change must be reported.
A diff that always said "no change" would pass the first and fail the second.
Order within a sorted group is not a difference.
"""
from __future__ import annotations

import io
import sys
import tempfile
import unittest
from contextlib import redirect_stdout, redirect_stderr
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
ROOT = HERE.parents[2]
BUNDLE = ROOT / "patches/ghc/corpus/observed/bundle.txt"

import canonical  # noqa: E402
import cli  # noqa: E402
import view  # noqa: E402


def _cli(argv: list[str]) -> tuple[int, str]:
    out, err = io.StringIO(), io.StringIO()
    with redirect_stdout(out), redirect_stderr(err):
        rc = cli.main(argv)
    return rc, out.getvalue() + err.getvalue()


class PrettyTests(unittest.TestCase):
    def setUp(self) -> None:
        self.model = canonical.parse(BUNDLE.read_text(encoding="utf-8"))

    def test_pretty_is_a_view_of_the_shipped_bundle(self) -> None:
        text = view.pretty(self.model, "bundle.txt")
        self.assertIn("bundle bundle.txt", text)
        self.assertIn("C1Prim ACCEPT", text)
        self.assertIn("C7Reject REFUSE", text)
        self.assertIn("form=unpackClosure#", text)
        self.assertIn("  C2Data\n    C2Data.Cons", text)
        self.assertIn("C6Xmod -> C1Prim.addPrim", text)
        self.assertIn("stg=5da0af85d487", text)
        full = "5da0af85d487a43c08672125177f69137162916d012afbf6f734cc2937bd4f44"
        self.assertNotIn(full, text)

    def test_pretty_reports_no_verdict_for_a_module_that_states_none(self) -> None:
        """AC10 round 4 L5. pretty prints "?" for a module with no status, and
        changing that to "ACCEPT" -- reporting a verdict the document never
        stated -- survived every test. Honest output needs a fixture too."""
        recs = tuple((k, f) for k, f in self.model.records
                     if not (k == "status" and f and f[0] == "C3Clos"))
        text = view.pretty(
            canonical.Bundle(self.model.magic, self.model.headers, recs),
            "bundle.txt")
        line = [l for l in text.splitlines() if l.startswith("C3Clos ")]
        self.assertEqual(len(line), 1, text)
        self.assertIn("?", line[0])
        self.assertNotIn("ACCEPT", line[0])

    def test_pretty_is_deterministic(self) -> None:
        a = view.pretty(self.model, "bundle.txt")
        b = view.pretty(self.model, "bundle.txt")
        self.assertEqual(a, b)

    def test_pretty_names_input_by_basename_only(self) -> None:
        """AC6. A Path with directories must not appear."""
        rc, text = _cli(["pretty", str(BUNDLE)])
        self.assertEqual(rc, 0, text)
        self.assertIn("bundle.txt", text)
        self.assertNotIn(str(BUNDLE.parent), text)
        self.assertNotIn("/Users/", text)
        self.assertNotIn("/private/", text)
        for tok in text.split():
            self.assertFalse(
                tok.startswith("/") and "/" in tok[1:],
                f"path token in pretty output: {tok!r}")

    def test_cli_pretty_twice_is_byte_identical(self) -> None:
        rc1, t1 = _cli(["pretty", str(BUNDLE)])
        rc2, t2 = _cli(["pretty", str(BUNDLE)])
        self.assertEqual(rc1, 0)
        self.assertEqual(rc2, 0)
        self.assertEqual(t1, t2)


class DiffTests(unittest.TestCase):
    def setUp(self) -> None:
        self.text = BUNDLE.read_text(encoding="utf-8")
        self.model = canonical.parse(self.text)

    def test_identical_documents_diff_empty(self) -> None:
        """Control: a diff that always reports a change fails this."""
        out = view.diff(self.model, self.model, "bundle.txt", "bundle.txt")
        self.assertEqual(out, "no change\n")

    def test_one_record_change_is_reported(self) -> None:
        """Control: a diff that always says no change fails this."""
        changed = canonical.with_extra_export(self.model, "C1Prim.ghost")
        out = view.diff(self.model, changed, "a.txt", "b.txt")
        self.assertNotEqual(out, "no change\n")
        self.assertIn("added export C1Prim.ghost", out)

    def test_order_only_is_not_different(self) -> None:
        reversed_records = canonical.Bundle(
            self.model.magic,
            self.model.headers,
            tuple(reversed(self.model.records)),
        )
        out = view.diff(self.model, reversed_records, "a.txt", "b.txt")
        self.assertEqual(out, "order-only; not different\n")

    def test_header_change_is_not_reported_as_order_only(self) -> None:
        """A non-`modules` header carries meaning: `scheme` IS the identity
        encoding and `requires` gates feature acceptance. _semantic projected
        only modules/exports/refs/statuses/digests, so changing `scheme`
        yielded the POSITIVE claim "order-only; not different" about two
        documents that genuinely differ. A wrong answer stated confidently is
        worse than no answer.
        """
        for key in ("kind", "scheme", "unit"):
            with self.subTest(header=key):
                hs = tuple((k, ("mutated" if k == key else v))
                           for k, v in self.model.headers)
                other = canonical.Bundle(self.model.magic, hs,
                                         self.model.records)
                text = view.diff(self.model, other, "a.txt", "b.txt")
                self.assertNotIn("not different", text)
                self.assertIn(key, text)

    def test_header_reorder_alone_is_still_order_only(self) -> None:
        """The control for the fix above: reordering headers without changing
        any value must stay order-only, or the repair would have turned every
        reordering into a false difference."""
        other = canonical.Bundle(self.model.magic,
                                 tuple(reversed(self.model.headers)),
                                 self.model.records)
        self.assertEqual(view.diff(self.model, other),
                         "order-only; not different\n")

    def test_a_changed_magic_is_not_order_only(self) -> None:
        """AC10 round 4 CRITICAL/HIGH. _semantic omitted the magic entirely,
        so a v1 document and a non-v1 document compared EQUAL and diff
        answered "order-only; not different"."""
        other = canonical.Bundle("DIFFERENT-MAGIC", self.model.headers,
                                 self.model.records)
        text = view.diff(self.model, other, "a.txt", "b.txt")
        self.assertNotIn("not different", text)
        self.assertIn("changed magic", text)

    def test_one_reported_difference_does_not_hide_another(self) -> None:
        """AC10 round 7, H3. The multiset sweep was gated on the body being
        otherwise EMPTY, so a document differing in a header value AND a
        duplicated record reported only the header. An operator reads that
        list as complete; round 5's own words about the empty-body case apply
        unchanged to the incomplete one."""
        i = next(k for k, (kk, _) in enumerate(self.model.records)
                 if kk == "export")
        other = canonical.Bundle(
            self.model.magic,
            tuple((k, "other" if k == "unit" else v)
                  for k, v in self.model.headers),
            self.model.records + (self.model.records[i],))
        text = view.diff(self.model, other, "a.txt", "b.txt")
        self.assertIn("unit", text, "the header change went unreported")
        self.assertIn("record", text,
                      "the duplicated record went unreported while the "
                      "header change was reported")

    def test_a_duplicated_HEADER_is_a_difference_with_a_body(self) -> None:
        """AC10 round 6, H1 -- round 5's fix at the sibling it did not sweep.

        _semantic compares sorted headers, so a duplicate IS a difference; the
        report does dict(a.headers), which collapses it; and the round-5
        fallback covered records only. Result: a difference announced with an
        EMPTY body, and with no names the whole return value was "\n".
        features.check admits a duplicate header, so the CLI reaches this.
        """
        for i in range(len(self.model.headers)):
            with self.subTest(header=self.model.headers[i][0]):
                other = canonical.Bundle(
                    self.model.magic,
                    self.model.headers + (self.model.headers[i],),
                    self.model.records)
                text = view.diff(self.model, other, "a.txt", "b.txt")
                body = [l for l in text.splitlines()
                        if not l.startswith("diff ")]
                self.assertTrue(body, f"empty body: {text!r}")
                self.assertIn("header", body[0])
        # and unnamed, the degenerate case that returned a bare newline
        other = canonical.Bundle(self.model.magic,
                                 self.model.headers + self.model.headers[:1],
                                 self.model.records)
        self.assertNotEqual(view.diff(self.model, other), "\n")

    def test_a_duplicated_record_is_a_difference(self) -> None:
        """Records were projected through frozenset/dict, so multiplicity was
        invisible: duplicating a record compared equal."""
        other = canonical.Bundle(self.model.magic, self.model.headers,
                                 self.model.records + self.model.records[:1])
        text = view.diff(self.model, other, "a.txt", "b.txt")
        self.assertNotIn("not different", text)
        # Round 5 HIGH 1: assertNotIn alone is satisfied by an EMPTY report,
        # and that is exactly what diff produced -- a difference announced
        # with nothing listed. Assert the report SAYS something, as
        # test_a_changed_magic_is_not_order_only already did.
        body = [l for l in text.splitlines() if not l.startswith("diff ")]
        self.assertTrue(body, f"difference reported with an empty body: {text!r}")
        self.assertIn("record", body[0])

    def test_an_added_unrecognised_record_is_a_difference(self) -> None:
        """R1.5 makes a reader PRESERVE unrecognised records. Reporting a
        document with one added as "not different" contradicts the rule the
        parser implements."""
        other = canonical.Bundle(
            self.model.magic, self.model.headers,
            self.model.records + (("weird", ("a", "b")),))
        text = view.diff(self.model, other, "a.txt", "b.txt")
        self.assertNotIn("not different", text)
        body = [l for l in text.splitlines() if not l.startswith("diff ")]
        self.assertTrue(body, f"difference reported with an empty body: {text!r}")
        self.assertIn("weird", text)

    def test_digest_change_is_reported(self) -> None:
        recs = []
        for kind, fields in self.model.records:
            if kind == "stg" and fields and fields[0] == "C1Prim":
                recs.append((kind, (fields[0], "0" * 64)))
            else:
                recs.append((kind, fields))
        other = canonical.Bundle(
            self.model.magic, self.model.headers, tuple(recs)
        )
        out = view.diff(self.model, other)
        self.assertIn("changed digest C1Prim", out)

    def test_status_change_is_reported(self) -> None:
        recs = []
        for kind, fields in self.model.records:
            if kind == "status" and fields and fields[0] == "C1Prim":
                recs.append((kind, (fields[0], "REFUSE", "form=x")))
            else:
                recs.append((kind, fields))
        other = canonical.Bundle(
            self.model.magic, self.model.headers, tuple(recs)
        )
        out = view.diff(self.model, other)
        self.assertIn("changed status C1Prim", out)

    def test_cli_identical_is_no_change(self) -> None:
        rc, text = _cli(["diff", str(BUNDLE), str(BUNDLE)])
        self.assertEqual(rc, 0, text)
        self.assertEqual(text, "no change\n")

    def test_cli_one_record_change_is_reported(self) -> None:
        changed = canonical.with_extra_export(self.model, "C1Prim.ghost")
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "mut.txt"
            p.write_text(canonical.write(changed), encoding="utf-8")
            rc, text = _cli(["diff", str(BUNDLE), str(p)])
        self.assertEqual(rc, 0, text)
        self.assertIn("added export C1Prim.ghost", text)
        self.assertNotIn(str(BUNDLE.parent), text)
        self.assertNotIn("/Users/", text)

    def test_cli_order_only(self) -> None:
        reversed_records = canonical.Bundle(
            self.model.magic,
            self.model.headers,
            tuple(reversed(self.model.records)),
        )
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "ord.txt"
            p.write_text(canonical.write(reversed_records), encoding="utf-8")
            rc, text = _cli(["diff", str(BUNDLE), str(p)])
        self.assertEqual(rc, 0, text)
        self.assertEqual(text, "order-only; not different\n")

    def test_cli_diff_twice_is_byte_identical(self) -> None:
        rc1, t1 = _cli(["diff", str(BUNDLE), str(BUNDLE)])
        rc2, t2 = _cli(["diff", str(BUNDLE), str(BUNDLE)])
        self.assertEqual((rc1, t1), (rc2, t2))


class ReadFailureTests(unittest.TestCase):
    """cli._read_bundle is a THIRD read site, added with pretty/diff.

    Round 1 fixed an undecodable-input traceback in cli.py; round 2 recorded
    that fix being reintroduced because nothing guarded it; the AC10
    confirmation round found BOTH then-existing sites unguarded. A new site
    arrived with the same handler and, again, no fixture -- mutation showed
    narrowing it to `except (OSError,)` broke no test. The class is what needs
    the fixture, not the instance, so both entry points are covered here and
    the diff case exercises the SECOND of its two reads.
    """

    def _nonutf8(self, d: Path) -> Path:
        """Invalid ONLY because it cannot be decoded. See test_cli.py's copy.

        AC10 round 6, H2: the previous version carried no `modules` header, so
        once 52c80e59 made that a refusal, R2.1 produced rc=2 and the fixture
        stopped measuring the decode. This is the frozen bundle -- which
        validates -- with undecodable bytes in an `x-` header value.
        """
        q = d / "not-utf8.txt"
        raw = BUNDLE.read_bytes()
        head, sep, tail = raw.partition(b"\n")
        q.write_bytes(head + sep + b"x-probe=\xff\xfe\x00\n" + tail)
        return q

    def test_the_nonutf8_fixture_here_is_valid_except_for_its_encoding(self) -> None:
        """AC10 round 8, M3 -- round 7's H2 at the copy it did not sweep.

        This module duplicates test_cli.py's `_nonutf8`, and its docstring says
        so, but only test_cli.py got the premise guard. Measured: making THIS
        fixture decodable survived all 250 tests, so the two tests below would
        have gone on measuring the magic check instead of the decode handler.
        """
        with tempfile.TemporaryDirectory() as td:
            q = self._nonutf8(Path(td))
            raw = q.read_bytes()
            with self.assertRaises(UnicodeDecodeError):
                raw.decode("utf-8")
            import features as _f
            import validate as _v
            model = canonical.parse(raw.decode("latin-1"))
            self.assertEqual(_f.check(model).status, "ACCEPT")
            self.assertEqual(_v.validate(model).errors, [],
                             "the fixture is refused for a reason other than "
                             "its encoding; these tests no longer measure the "
                             "decode")

    def test_pretty_on_non_utf8_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            q = self._nonutf8(Path(td))
            rc, text = _cli(["pretty", str(q)])
        self.assertEqual(rc, 2, text)
        self.assertIn("not-utf8.txt", text)
        self.assertNotIn("Traceback", text)

    def test_diff_on_non_utf8_second_file_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            q = self._nonutf8(Path(td))
            rc, text = _cli(["diff", str(BUNDLE), str(q)])
        self.assertEqual(rc, 2, text)
        self.assertIn("not-utf8.txt", text)
        self.assertNotIn("Traceback", text)


if __name__ == "__main__":
    unittest.main()
