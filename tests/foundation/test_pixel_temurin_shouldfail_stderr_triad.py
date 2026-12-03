# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pixel temurin-jar should-fail stderr unwrapping.

Live ``job-1127`` (``d4-p0-pixel-temurin-jar-9b96-full``): 2,888 of 4,713
``temurin-jar`` failures failed ONLY on ``stderr mismatch`` like ``ado002``.
Every one ran ``ghc-jvm-frontend`` via ``jvm-unknown-java25-ghc``, got the
exact GHC diagnostic, and then the installed CLI wrapped it in the
three-part frontend-failure envelope::

    [source-to-jar refused: ]frontend failed: ProcExit <N>
    --- stderr ---
    <exact GHC diagnostic>supervisor: tool-terminal si_code si_status 1 <N>

    --- stdout ---
    <stdout>

The old seam stripped only the header, so the golden compare saw the
supervisor marker plus the whole stdout section. This triad pins the
full unwrap in ``scripts/ghc_testsuite_compiler_adapter.py`` ONLY
(``SourceToJar.hs`` and its pinned envelope checks stay untouched):

* regression: the exact failing-first ``ado002`` byte shape (prefixed
  and bare-header spellings) unwraps to the raw diagnostic;
* positive (``+``): unwrapping across exit codes, empty diagnostics,
  multi-line frontend stdout, and exact linebreak preservation
  (leading/trailing ``\\n`` intact), with exit code and stdout passing
  through ``run_compiler_and_forward``;
* negative (``-``): real internal/linker/usage/refusal errors
  (``source-to-jar refused: <anything-else>``, ``ghc-jvm-compiler:``,
  ``usage:``) and near-miss envelopes are NEVER stripped or swallowed.
"""

import importlib.util
import io
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


adapter = _load("ghc_testsuite_compiler_adapter")

# Exact failing-first reproducer shape (job-1127 ``ado002``): the GHC
# diagnostic carries a leading blank line, the supervised capture
# appends its terminal marker to the frontend stderr, and renderOutcome
# appends the stdout section. Upstream golden want exactly the middle.
ADO002_DIAGNOSTIC = (
    b"\nado002.hs:8:8: [GHC-83865]\n"
    b"      Couldn't match expected type: Char -> IO b0\n"
)

ADO002_ENVELOPE = (
    b"source-to-jar refused: frontend failed: ProcExit 1\n"
    b"--- stderr ---\n"
    + ADO002_DIAGNOSTIC
    + b"supervisor: tool-terminal si_code si_status 1 1\n"
    b"\n--- stdout ---\n"
    b"compiling\n"
)

ADO002_BARE_ENVELOPE = (
    b"frontend failed: ProcExit 1\n"
    b"--- stderr ---\n"
    + ADO002_DIAGNOSTIC
    + b"supervisor: tool-terminal si_code si_status 1 1\n"
    b"\n--- stdout ---\n"
    b"compiling\n"
)


def _exe(path, body):
    path.write_text(body, encoding="utf-8")
    path.chmod(0o755)
    return str(path)


class ShouldFailStderrRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first live shapes unwrap cleanly."""

    def test_ado002_prefixed_envelope_unwraps_to_ghc_diagnostic(self):
        self.assertEqual(
            adapter.normalize_cli_stderr(ADO002_ENVELOPE), ADO002_DIAGNOSTIC)

    def test_ado002_bare_envelope_unwraps_to_ghc_diagnostic(self):
        # The bare renderOutcome spelling (no ``source-to-jar refused: ``
        # prefix) unwraps identically.
        self.assertEqual(
            adapter.normalize_cli_stderr(ADO002_BARE_ENVELOPE),
            ADO002_DIAGNOSTIC)

    def test_unwrap_preserves_leading_newline_byte(self):
        # The leading ``\\n`` GHC emitted is part of the golden: the
        # unwrapped bytes must start with it, not with the location line.
        unwrapped = adapter.normalize_cli_stderr(ADO002_ENVELOPE)
        self.assertTrue(unwrapped.startswith(b"\nado002.hs"))


class ShouldFailStderrPositiveTest(unittest.TestCase):
    """Positive (``+``): valid envelopes unwrap across shapes."""

    def test_multidigit_procexit_with_trailer_and_stdout(self):
        raw = (b"source-to-jar refused: frontend failed: ProcExit 137\n"
               b"--- stderr ---\n"
               b"T.hs:1:1: error: out of memory\n"
               b"supervisor: tool-terminal si_code si_status 1 137\n"
               b"\n--- stdout ---\n"
               b"compiling T\nlinking\n")
        self.assertEqual(adapter.normalize_cli_stderr(raw),
                         b"T.hs:1:1: error: out of memory\n")

    def test_empty_diagnostic_with_trailer_unwraps_to_empty(self):
        raw = (b"frontend failed: ProcExit 1\n"
               b"--- stderr ---\n"
               b"supervisor: tool-terminal si_code si_status 1 1\n"
               b"\n--- stdout ---\n"
               b"\n")
        self.assertEqual(adapter.normalize_cli_stderr(raw), b"")

    def test_no_stdout_section_shape_still_unwraps(self):
        # The pinned no-stdout shape keeps working: every byte after the
        # header is the diagnostic.
        raw = (b"source-to-jar refused: frontend failed: ProcExit 1\n"
               b"--- stderr ---\n"
               b"Main.hs: parse error\n")
        self.assertEqual(adapter.normalize_cli_stderr(raw),
                         b"Main.hs: parse error\n")

    def test_no_supervisor_trailer_shape_still_unwraps(self):
        raw = (b"source-to-jar refused: frontend failed: ProcExit 1\n"
               b"--- stderr ---\n"
               b"Main.hs: parse error\n"
               b"\n--- stdout ---\n"
               b"compiling\n")
        self.assertEqual(adapter.normalize_cli_stderr(raw),
                         b"Main.hs: parse error\n")

    def test_trailing_newlines_of_diagnostic_preserved(self):
        raw = (b"frontend failed: ProcExit 2\n"
               b"--- stderr ---\n"
               b"\nX.hs:3:3: warning: unused\n\n"
               b"supervisor: tool-terminal si_code si_status 1 2\n"
               b"\n--- stdout ---\n")
        self.assertEqual(adapter.normalize_cli_stderr(raw),
                         b"\nX.hs:3:3: warning: unused\n\n")

    def test_run_forward_preserves_exit_stdout_and_unwraps(self):
        # End to end through the real forward path: stdout verbatim,
        # stderr unwrapped, exit code exact.
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            for code in (1, 3):
                fake = root / ("hc%d" % code)
                _exe(fake,
                     "#!/bin/sh\nprintf 'Compiling Ado002.hs\\n'\n"
                     "printf 'source-to-jar refused: frontend failed: "
                     "ProcExit 1\\n--- stderr ---\\n"
                     "\\nado002.hs:8:8: boom\\n"
                     "supervisor: tool-terminal si_code si_status 1 1\\n"
                     "\\n--- stdout ---\\ncompiling\\n' >&2\n"
                     "exit %d\n" % code)
                out, err = io.BytesIO(), io.BytesIO()
                with mock.patch.object(sys, "stdout",
                                       SimpleNamespace(buffer=out)):
                    with mock.patch.object(sys, "stderr",
                                           SimpleNamespace(buffer=err)):
                        rc = adapter.run_compiler_and_forward(
                            [str(fake)], {})
                self.assertEqual(rc, code)
                self.assertEqual(out.getvalue(), b"Compiling Ado002.hs\n")
                self.assertEqual(err.getvalue(),
                                 b"\nado002.hs:8:8: boom\n")


class ShouldFailStderrNegativeTest(unittest.TestCase):
    """Negative (``-``): internal errors and near-misses stay loud."""

    def test_internal_refusals_pass_through_untouched(self):
        internal = [
            b"source-to-jar refused: prune usage: need --prune-tools\n",
            b"source-to-jar refused: boot profile does not match\n",
            b"source-to-jar refused: usage: need one .hs source\n",
            b"ghc-jvm-compiler: internal error: missing JSTG document\n",
            b"usage: jvm-unknown-java25-ghc [OPTION] Main.hs -o Main.jar\n",
            b"ghc-jvm-hc: frontend failed: crashed without envelope\n",
        ]
        for raw in internal:
            with self.subTest(raw=raw):
                self.assertEqual(adapter.normalize_cli_stderr(raw), raw)

    def test_near_miss_envelopes_pass_through_untouched(self):
        # Missing separator: not the fixed chrome, keep every byte.
        missing_sep = (b"source-to-jar refused: frontend failed: "
                       b"ProcExit 1\nMain.hs: parse error\n")
        self.assertEqual(adapter.normalize_cli_stderr(missing_sep),
                         missing_sep)
        # Non-numeric code: keep.
        nonnum = (b"source-to-jar refused: frontend failed: ProcExit X\n"
                  b"--- stderr ---\nX\n")
        self.assertEqual(adapter.normalize_cli_stderr(nonnum), nonnum)
        # Mid-stream mention inside a genuine diagnostic: keep all.
        mid = (b"Main.hs:1:1: error: saw "
               b"source-to-jar refused: frontend failed: ProcExit 1\n"
               b"--- stderr ---\\n in a string\n")
        self.assertEqual(adapter.normalize_cli_stderr(mid), mid)
        # Bare stdout marker with no header: genuine program output,
        # never chrome.
        marker_only = b"hello\n--- stdout ---\nworld\n"
        self.assertEqual(adapter.normalize_cli_stderr(marker_only),
                         marker_only)

    def test_non_numeric_supervisor_tail_is_kept(self):
        # A foreign supervisor-looking tail is NOT dropped: it fails
        # closed in the golden compare instead of silently vanishing.
        raw = (b"frontend failed: ProcExit 1\n"
               b"--- stderr ---\n"
               b"Main.hs: parse error\n"
               b"supervisor: tool-terminal si_code si_status 1 zero\n"
               b"\n--- stdout ---\n"
               b"compiling\n")
        self.assertEqual(
            adapter.normalize_cli_stderr(raw),
            b"Main.hs: parse error\n"
            b"supervisor: tool-terminal si_code si_status 1 zero\n")

    def test_mid_stream_supervisor_line_is_kept(self):
        # Only a TRAILING numeric terminal line unwraps; the same text
        # followed by more diagnostic stays byte-identical.
        raw = (b"frontend failed: ProcExit 1\n"
               b"--- stderr ---\n"
               b"note: supervisor: tool-terminal si_code si_status 1 1\n"
               b"Main.hs: more errors\n")
        self.assertEqual(adapter.normalize_cli_stderr(raw),
                         b"note: supervisor: tool-terminal si_code si_status 1 1\n"
                         b"Main.hs: more errors\n")

    def test_run_forward_keeps_internal_errors_loud(self):
        # An internal refusal through the real forward path reaches the
        # driver byte-identical with its exit code intact.
        raw = b"source-to-jar refused: usage: need one .hs source\n"
        with tempfile.TemporaryDirectory() as td:
            fake = Path(td) / "hc2"
            _exe(fake,
                 "#!/bin/sh\nprintf 'source-to-jar refused: usage: "
                 "need one .hs source\\n' >&2\nexit 2\n")
            out, err = io.BytesIO(), io.BytesIO()
            with mock.patch.object(sys, "stdout",
                                   SimpleNamespace(buffer=out)):
                with mock.patch.object(sys, "stderr",
                                       SimpleNamespace(buffer=err)):
                    rc = adapter.run_compiler_and_forward([str(fake)], {})
            self.assertEqual(rc, 2)
            self.assertEqual(out.getvalue(), b"")
            self.assertEqual(err.getvalue(), raw)


if __name__ == "__main__":
    unittest.main()
