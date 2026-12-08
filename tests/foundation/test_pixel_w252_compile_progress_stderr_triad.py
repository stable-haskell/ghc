# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for w252-07.

Live Pixel (``job-1676`` / ``job-1678``): single-test compile rows
(``pkg02``, ``T3286``, ...) fail ``stderr mismatch`` because the
compiler prints GHC's own ``--make`` progress lines on success::

    [1 of 2] Compiling T3286b ( T3286b.hs, .../T3286.jar.stage/c0/ghc/T3286b.o )
    [2 of 2] Compiling T3286 ( T3286.hs, .../T3286.jar.stage/c0/ghc/T3286.o )

Upstream expects zero stderr from a clean ``ghc -c``-style compile,
and ``testlib`` merges compiler stdout into ``.comp.stderr`` for the
golden compare -- so progress on either stream fails the golden.
Defect: :func:`run_compiler_and_forward` forwarded both streams with
only the failure-envelope strip, leaking quiet-mode progress.
Fix (``scripts/ghc_testsuite_compiler_adapter.py`` only): the
forwarding seam drops exactly the anchored ``[N of M]
Compiling/Linking`` lines from BOTH streams when no explicit
verbosity requested it, preserving every other byte (warnings,
errors, dumps) per INV-TEST-003; explicit ``-v1`` (last-wins like
GHC) keeps progress for the verbose goldens (``driver/T20030``).
The forwarded argv shape is unchanged (no ``-v0`` injection), so the
entry-less/``-v0``/``-v1`` pins hold. No upstream normalizer touched.

* regression: the exact ``T3286`` two-line progress shape strips to
  empty on both streams when quiet, while the co-emitted diagnostic
  survives byte-identical;
* positive (``+``): single/multi-module, ``Linking``, CRLF,
  no-trailing-newline, mixed progress+diagnostic, ``-v0`` quiet,
  ``-v1`` keep, last-wins, exit-code/signal preservation;
* negative (``-``): near-miss lines (mid-line mention, missing
  brackets, lowercase, non-numeric, bare ``Compiling`` announcer
  shape) pass through untouched; envelope+progress composes;
  ``normalize_cli_stderr`` contract unchanged.
"""

from __future__ import annotations

import importlib.util as _ilu
import io
import sys
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
ADAPTER_PATH = ROOT / "scripts" / "ghc_testsuite_compiler_adapter.py"


def _safe_isfile(path: Path) -> bool:
    """Fail-closed ``is_file``: ``OSError`` (stale mounts) is False."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_glob(base: Path, pattern: str) -> list[Path]:
    """Fail-closed ``rglob``: ``OSError`` (stale mounts) is empty."""
    try:
        return list(base.rglob(pattern))
    except OSError:
        return []


def _load():
    assert _safe_isfile(ADAPTER_PATH), f"adapter missing: {ADAPTER_PATH}"
    # Sanity: the foundation triad layout is intact.
    assert _safe_glob(ROOT / "tests" / "foundation",
                      "test_testsuite_adapter_norm_triad.py"), \
        "foundation triad layout missing"
    spec = _ilu.spec_from_file_location("w252_progress_adapter",
                                        str(ADAPTER_PATH))
    mod = _ilu.module_from_spec(spec)
    sys.modules["w252_progress_adapter"] = mod
    spec.loader.exec_module(mod)
    return mod


# Exact live-failure bytes (job-1676/job-1678): two-module --make
# no-link compile progress with the staged object paths, as rendered
# by the pinned frontend on both streams.
T3286_PROGRESS = (
    b"[1 of 2] Compiling T3286b ( T3286b.hs, "
    b"/tmp/T3286.jar.stage/c0/ghc/T3286b.o )\n"
    b"[2 of 2] Compiling T3286 ( T3286.hs, "
    b"/tmp/T3286.jar.stage/c0/ghc/T3286.o )\n"
)


class RegressionTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.adapter = _load()

    def test_t3286_progress_strips_to_empty_when_quiet(self):
        # Failing-first reproducer: before the fix these bytes rode
        # verbatim onto .comp.stderr (via stdout merge or stderr).
        self.assertEqual(self.adapter.strip_make_progress(T3286_PROGRESS),
                         b"")
        self.assertEqual(
            self.adapter.strip_make_progress(
                b"[1 of 1] Compiling pkg02 ( pkg02.hs, pkg02.o )\n"), b"")

    def test_progress_with_diagnostic_keeps_diagnostic(self):
        mixed = (T3286_PROGRESS
                 + b"T3286.hs:3:7: error: variable not in scope\n")
        self.assertEqual(
            self.adapter.strip_make_progress(mixed),
            b"T3286.hs:3:7: error: variable not in scope\n")

    def test_forward_drops_progress_on_both_streams(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            fake = Path(tmp) / "hc"
            fake.write_text(
                "#!/bin/sh\n"
                "printf '%s' "
                "'[1 of 2] Compiling T3286b ( T3286b.hs, T3286b.o )\\n"
                "[2 of 2] Compiling T3286 ( T3286.hs, T3286.o )\\n'\n"
                "printf '%s' "
                "'[1 of 2] Compiling T3286b ( T3286b.hs, T3286b.o )\\n"
                "[2 of 2] Compiling T3286 ( T3286.hs, T3286.o )\\n' >&2\n"
                "exit 0\n", encoding="utf-8")
            fake.chmod(0o755)
            out, err = io.BytesIO(), io.BytesIO()
            with mock.patch.object(sys, "stdout",
                                   SimpleNamespace(buffer=out)):
                with mock.patch.object(sys, "stderr",
                                       SimpleNamespace(buffer=err)):
                    rc = self.adapter.run_compiler_and_forward(
                        [str(fake)], {})
            self.assertEqual(rc, 0)
            self.assertEqual(out.getvalue(), b"")
            self.assertEqual(err.getvalue(), b"")


class PositiveTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.adapter = _load()

    def test_linking_lines_strip_when_quiet(self):
        self.assertEqual(
            self.adapter.strip_make_progress(
                b"[1 of 1] Linking A ( A.hs, A.o )\n"), b"")

    def test_single_module_progress_strips(self):
        self.assertEqual(
            self.adapter.strip_make_progress(
                b"[1 of 1] Compiling Main ( Main.hs, Main.o )\n"), b"")

    def test_crlf_and_missing_trailing_newline(self):
        self.assertEqual(
            self.adapter.strip_make_progress(
                b"[1 of 2] Compiling A ( A.hs, A.o )\r\n"
                b"[2 of 2] Compiling B ( B.hs, B.o )\r\n"), b"")
        self.assertEqual(
            self.adapter.strip_make_progress(
                b"[1 of 1] Compiling A ( A.hs, A.o )"), b"")

    def test_warnings_errors_dumps_preserved(self):
        diag = (b"T3286.hs:3:7: error: variable not in scope\n"
                b"T3286.hs:5:1: warning: unused import\n"
                b"==================== Tidy Core ====================\n")
        self.assertEqual(self.adapter.strip_make_progress(diag), diag)
        mixed = (b"[1 of 2] Compiling A ( A.hs, A.o )\n" + diag
                 + b"[2 of 2] Compiling B ( B.hs, B.o )\n")
        self.assertEqual(self.adapter.strip_make_progress(mixed), diag)

    def test_verbose_keeps_progress(self):
        self.assertTrue(self.adapter._keep_make_progress(["hc", "-v1"]))
        self.assertTrue(self.adapter._keep_make_progress(["hc", "-v"]))
        self.assertTrue(self.adapter._keep_make_progress(
            ["hc", "-v0", "-v1"]))
        self.assertFalse(self.adapter._keep_make_progress(["hc"]))
        self.assertFalse(self.adapter._keep_make_progress(["hc", "-v0"]))
        self.assertFalse(self.adapter._keep_make_progress(
            ["hc", "-v1", "-v0"]))

    def test_forward_keeps_progress_when_verbose(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            fake = Path(tmp) / "hc"
            fake.write_text(
                "#!/bin/sh\n"
                "printf 'Compiling Main.hs\\n'\n"
                "printf '[1 of 1] Compiling Main ( Main.hs, Main.o )\\n' >&2\n"
                "exit 0\n", encoding="utf-8")
            fake.chmod(0o755)
            out, err = io.BytesIO(), io.BytesIO()
            with mock.patch.object(sys, "stdout",
                                   SimpleNamespace(buffer=out)):
                with mock.patch.object(sys, "stderr",
                                       SimpleNamespace(buffer=err)):
                    rc = self.adapter.run_compiler_and_forward(
                        [str(fake), "-v1"], {})
            self.assertEqual(rc, 0)
            self.assertEqual(out.getvalue(), b"Compiling Main.hs\n")
            self.assertEqual(
                err.getvalue(),
                b"[1 of 1] Compiling Main ( Main.hs, Main.o )\n")

    def test_forward_preserves_exit_and_real_errors(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            fake = Path(tmp) / "hc"
            fake.write_text(
                "#!/bin/sh\n"
                "printf '[1 of 1] Compiling A ( A.hs, A.o )\\n'\n"
                "printf 'A.hs:1:1: error: parse error\\n' >&2\n"
                "exit 1\n", encoding="utf-8")
            fake.chmod(0o755)
            out, err = io.BytesIO(), io.BytesIO()
            with mock.patch.object(sys, "stdout",
                                   SimpleNamespace(buffer=out)):
                with mock.patch.object(sys, "stderr",
                                       SimpleNamespace(buffer=err)):
                    rc = self.adapter.run_compiler_and_forward(
                        [str(fake)], {})
            self.assertEqual(rc, 1)
            self.assertEqual(out.getvalue(), b"")
            self.assertEqual(err.getvalue(),
                             b"A.hs:1:1: error: parse error\n")


class NegativeTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.adapter = _load()

    def test_near_miss_lines_untouched(self):
        # Bare announcer shape (no [N of M]) is not make progress.
        bare = b"Compiling Main.hs\n"
        self.assertEqual(self.adapter.strip_make_progress(bare), bare)
        # Mid-line mention inside a diagnostic stays.
        mid = (b"A.hs:1:1: error: saw [1 of 2] Compiling in a string\n")
        self.assertEqual(self.adapter.strip_make_progress(mid), mid)
        # Lowercase verb stays.
        lower = b"[1 of 2] compiling A ( A.hs, A.o )\n"
        self.assertEqual(self.adapter.strip_make_progress(lower), lower)
        # Missing brackets stay.
        nobracket = b"1 of 2 Compiling A ( A.hs, A.o )\n"
        self.assertEqual(self.adapter.strip_make_progress(nobracket),
                         nobracket)
        # Non-numeric counts stay.
        nonnum = b"[one of two] Compiling A ( A.hs, A.o )\n"
        self.assertEqual(self.adapter.strip_make_progress(nonnum), nonnum)
        # Empty and progress-free inputs are identical.
        self.assertEqual(self.adapter.strip_make_progress(b""), b"")
        genuine = b"Main.hs:3:7: error: variable not in scope\n"
        self.assertEqual(self.adapter.strip_make_progress(genuine), genuine)

    def test_envelope_then_progress_composes(self):
        raw = (b"source-to-jar refused: frontend failed: ProcExit 1\n"
               b"--- stderr ---\n"
               + T3286_PROGRESS
               + b"T3286.hs:1:1: error: parse error\n")
        body = self.adapter.normalize_cli_stderr(raw)
        self.assertEqual(
            self.adapter.strip_make_progress(body),
            b"T3286.hs:1:1: error: parse error\n")

    def test_normalize_contract_unchanged(self):
        # No envelope: identity (progress stripping lives in the
        # forwarding seam, never in the normalizer).
        self.assertEqual(self.adapter.normalize_cli_stderr(T3286_PROGRESS),
                         T3286_PROGRESS)
        self.assertEqual(self.adapter.normalize_cli_stderr(b""), b"")
        missing = (b"source-to-jar refused: frontend failed: ProcExit 1\n"
                   b"T3286.hs: parse error\n")
        self.assertEqual(self.adapter.normalize_cli_stderr(missing), missing)


if __name__ == "__main__":
    unittest.main()
