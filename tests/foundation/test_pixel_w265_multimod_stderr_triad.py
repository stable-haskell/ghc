# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for w265-02: multimod failure progress + flag banner.

Upstream ``testlib`` (pinned GHC 9.14): ``multimod_compile_fail`` ->
``simple_build`` runs ``--make <top>`` with stdout merged into
``comp.stderr``, compared via ``normalise_errmsg``/whitespace only --
neither strips ``[N of M]`` lines, so ``BadFamInstDecl``/``Check06``/
``SafeLang12`` goldens pin ``[1 of 2] Compiling ...`` literally.
Stock ``ghc -c`` and ``--make -v0`` (``T3286``/``pkg02`` pass ``-v0``)
emit none. Defect: adapter stripped progress whenever quiet. Fix:
keep iff ``-v>0`` or (``--make`` and last verbosity != 0) -- stock
emission exactly, INV-TEST-003 intact.

``T11789a`` (``-fppr-cols=1000``) pins GHC's ``unrecognised flag`` +
``did you mean one of: -dppr-cols`` + ``Usage:`` banner, exit 1.
Defect: exit-2 ``unsupported compiler flag`` instead. Fix: for
``-f``/``-fno-`` unknowns only, mirror GHC ``flagSuggestions``/
``fuzzyLookup`` over adapter-known spellings; suggestion-bearing
unknowns render the banner via :class:`GhcCliError`. Known-real
refusals (``-fasm``, ``-fexternal-interpreter``,
``-fprint-error-index-links=yes``) and non-``-f`` unknowns keep
their byte-identical exit-2 pins.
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
_spec = _ilu.spec_from_file_location(
    "w265_adapter", str(ROOT / "scripts/ghc_testsuite_compiler_adapter.py"))
adapter = _ilu.module_from_spec(_spec)
sys.modules["w265_adapter"] = adapter
_spec.loader.exec_module(adapter)

PROGRESS = (b"[1 of 2] Compiling BadFamInstDecl_aux "
            b"( BadFamInstDecl_aux.hs, BadFamInstDecl_aux.o )\n"
            b"[2 of 2] Compiling BadFamInstDecl   "
            b"( BadFamInstDecl.hs, BadFamInstDecl.o )\n")
BADFAM_DIAG = (b"BadFamInstDecl.hs:4:1: error: [GHC-06206]\n"
               b"    Illegal family instance for 'T'\n")


def _fake_hc(tmp, *, rc):
    fake = Path(tmp) / "hc"
    q = lambda b: b.decode().replace("'", "'\\''")  # noqa: E731
    fake.write_text("#!/bin/sh\nprintf '%s' '" + q(PROGRESS) + "'\n"
                    "printf '%s' '" + q(BADFAM_DIAG) + "' >&2\nexit "
                    + str(rc) + "\n", encoding="utf-8")
    fake.chmod(0o755)
    return str(fake)


def _forward(fake, argv):
    out, err = io.BytesIO(), io.BytesIO()
    with mock.patch.object(sys, "stdout", SimpleNamespace(buffer=out)):
        with mock.patch.object(sys, "stderr", SimpleNamespace(buffer=err)):
            rc = adapter.run_compiler_and_forward([fake, *argv], {})
    return rc, out.getvalue(), err.getvalue()

class RegressionTest(unittest.TestCase):
    def test_multimod_fail_preserves_progress_and_diagnostic(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            rc, out, err = _forward(_fake_hc(tmp, rc=1),
                                    ["--make", "BadFamInstDecl"])
        self.assertEqual(rc, 1)
        self.assertEqual(out, PROGRESS)
        self.assertEqual(err, BADFAM_DIAG)

    def test_keep_progress_predicate_matches_stock_emission(self):
        keep = adapter._keep_make_progress
        self.assertTrue(keep(["hc", "--make", "Check06"]))
        self.assertTrue(keep(["hc", "--make", "-v1", "Check06"]))
        self.assertFalse(keep(["hc", "--make", "-v0", "Check06"]))
        self.assertFalse(keep(["hc", "--make", "-v1", "-v0", "Check06"]))
        self.assertFalse(keep(["hc", "-c", "SafeLang12.hs"]))
        self.assertFalse(keep(["hc", "Main.hs"]))

    def test_t11789a_renders_ghc_unrecognised_flag_banner(self):
        with self.assertRaises(adapter.GhcCliError) as ctx:
            adapter.compile_arguments(
                ["-c", "T11789a.hs", "-O0", "-fppr-cols=1000"])
        self.assertEqual(
            str(ctx.exception),
            "ghc: unrecognised flag: -fppr-cols=1000\n"
            "did you mean one of:\n  -dppr-cols\n"
            "Usage: For basic information, try the `--help' option.")
        code, text = adapter.render_cli_error(ctx.exception)
        self.assertEqual(code, 1)
        golden = ("ghc: unrecognised flag: -fppr-cols=1000\n"
                  "did you mean one of:\n  -dppr-cols\n\n"
                  "Usage: For basic information, try the `--help' option.\n")
        self.assertEqual(" ".join(text.split()), " ".join(golden.split()))


class PositiveTest(unittest.TestCase):
    def test_valid_compile_modes_still_silence_progress(self):
        import tempfile
        with tempfile.TemporaryDirectory() as tmp:
            fake = _fake_hc(tmp, rc=0)
            for argv in (["-c", "M.hs"], ["--make", "-v0", "M.hs"],
                         ["Main.hs", "-o", "prog"]):
                with self.subTest(argv=argv):
                    rc, out, err = _forward(fake, argv)
                    self.assertEqual((rc, out), (0, b""))
                    self.assertEqual(err, BADFAM_DIAG)

    def test_t7130_shape_suggests_both_full_laziness_spellings(self):
        with self.assertRaises(adapter.GhcCliError) as ctx:
            adapter.compile_arguments(
                ["-c", "T7130.hs", "-O0", "-fflul-laziness"])
        self.assertIn("did you mean one of:\n"
                      "  -ffull-laziness\n  -fno-full-laziness", str(ctx.exception))

class NegativeTest(unittest.TestCase):
    def test_real_but_refused_flags_never_bannerize(self):
        for flag in ("-fexternal-interpreter", "-fasm",
                     "-fprint-error-index-links=yes"):
            with self.subTest(flag=flag):
                with self.assertRaises(adapter.AdapterError) as ctx:
                    adapter.compile_arguments(["-c", "M.hs", "-O0", flag])
                self.assertNotIsInstance(ctx.exception, adapter.GhcCliError)
                self.assertIn("unsupported compiler flag", str(ctx.exception))

    def test_non_f_unknowns_and_fhpc_lane_unchanged(self):
        for flag in ("-bogus-new-flag", "-Wfoo", "-O3"):
            with self.subTest(flag=flag):
                with self.assertRaises(adapter.AdapterError) as ctx:
                    adapter.compile_arguments(["-c", "M.hs", "-O0", flag])
                self.assertNotIsInstance(ctx.exception, adapter.GhcCliError)
        self.assertIn("-fhpc", adapter.compile_arguments(
            ["-c", "M.hs", "-O0", "-fhpc"]))  # w147 lane: rides, never bannerized

    def test_stderr_mismatch_protection_unweakened(self):
        diag = b"Check06.hs:1:1: error: [GHC-08674] trusted package required\n"
        self.assertEqual(adapter.forward_compiler_stderr(diag), diag)
        self.assertEqual(adapter.strip_make_progress(diag), diag)
        self.assertEqual(adapter.normalize_cli_stderr(PROGRESS), PROGRESS)

if __name__ == "__main__":
    unittest.main()
