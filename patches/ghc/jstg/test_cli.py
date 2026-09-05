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
import subprocess
import sys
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
        import tempfile
        d = tempfile.TemporaryDirectory()
        q = Path(d.name) / "not-utf8.txt"
        q.write_bytes(b"JSTG/1\n\xff\xfe\x00binary\n")
        return d, q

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

    def test_fuzz_detects_a_planted_crash(self) -> None:
        """The control: a fuzzer that never calls the target would pass."""
        r = cli.fuzz(BUNDLE.read_text(encoding="utf-8"), cases=50, seed=7,
                     _target=_always_raises)
        self.assertGreater(r.crashes, 0)


def _always_raises(_text: str) -> None:
    raise RuntimeError("planted")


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


if __name__ == "__main__":
    unittest.main()
