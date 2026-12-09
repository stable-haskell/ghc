#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad: wire stderr passthrough into the adapter.

Top Pixel ``should_fail`` stderr mismatches cluster on real-GHC
diagnostic shapes (``File.hs:L:C:`` location lines, module-resolution
errors, the ``[-Wmissing-home-modules]`` tag, GHC CLI banners) whose
bytes must reach the golden compare byte-identical with GHC's own exit
status (``1``) -- never the wrapper's exit ``2`` or seam chrome.
``w255-04`` added the pure classifiers plus the byte-identical
identity (``is_real_ghc_diagnostic`` / ``passthrough_stderr``) in
``scripts/pixel_pkg_and_banner_compat.py``; this slice wires them into
``scripts/ghc_testsuite_compiler_adapter.py`` via
``forward_compiler_stderr`` (envelope unwrap + quiet-mode progress
strip, then the identity for genuine GHC bytes), used by both
``run_compiler_and_forward`` and ``forward_worker_result``.

Triad map (INV-QUAL-007):

* regression: the pre-wire adapter (loaded at the pre-wire commit by
  ``git show``) has no ``forward_compiler_stderr`` seam and never
  references the w255 classifiers, while representative real
  diagnostics are non-empty bytes distinct from seam chrome;
* positive (``+``): location diagnostics (incl. ``[GHC-NNNNN]``
  code-only lines), the ``[-Wmissing-home-modules]`` tag, all three
  module-resolution sentences, and both GHC CLI banner shapes forward
  byte-identical (quiet and verbose, raw and envelope-wrapped), end to
  end through ``run_compiler_and_forward`` / ``forward_worker_result``
  with exit ``1`` preserved, and ``GhcCliError`` banners classify real
  with exit ``1``;
* negative (``-``): seam chrome (progress lines, empty envelopes,
  supervisor markers, ``UNSUPPORTED``/``unsupported`` refusals, empty
  output, American ``unrecognized`` spelling, lowercase seam
  ``usage:``, location-less fragments) classifies non-real, strips
  exactly as before (progress/envelope only), adapter refusals keep
  exit ``2``, and non-bytes input fails closed.

Stdlib only, no toolchain: the adapter and compat modules are
exercised in-process with synthetic argv/env plus fake ``/bin/sh``
compilers. No oracle, golden, threshold, or adapter pin is touched
(INV-TEST-001/003): diagnostic bytes and exit codes are asserted
intact, and only the fixed wrapper chrome is ever removed.
"""

from __future__ import annotations

import importlib.util as _ilu
import io
import subprocess
import sys
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_compiler_adapter as adapter
import pixel_pkg_and_banner_compat as compat

#: The pre-wire commit: the adapter below it never references the w255
#: stderr classifiers (failing-first proof loads it by content, never
#: by hash slicing of the working tree).
_PRE_WIRE_COMMIT = "144b146d2c2aa0fb0d41945dd875f9bb23b32561"

TRAILER = "Usage: For basic information, try the `--help' option."

MISSING_HOME_WARNING = (
    b"Main.hs:3:1: warning: [GHC-90174] [-Wmissing-home-modules]\n"
    b"    These modules are not listed in exposed-modules.\n"
)
MODULE_NOT_FOUND = (
    b"T.hs:5:1: error: [GHC-00123]\n"
    b"    Could not find module \xe2\x80\x98Data.Map\xe2\x80\x99.\n"
)
MODULE_NOT_LOADED = b"Foo.hs:1:1: error:\n    Could not load module `Bar'.\n"
INTERFACE_FAILED = (
    b"Foo.hs:1:1: error:\n    Failed to load interface for `Baz'.\n"
)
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


def _adapter_at(commit: str):
    src = subprocess.run(
        ["git", "show", "%s:scripts/ghc_testsuite_compiler_adapter.py" % commit],
        capture_output=True, check=True,
        cwd=str(REPO)).stdout.decode("utf-8")
    name = "w256_pre_wire_adapter"
    spec = _ilu.spec_from_loader(name, loader=None)
    mod = _ilu.module_from_spec(spec)
    sys.modules[name] = mod
    mod.__dict__["__file__"] = "scripts/ghc_testsuite_compiler_adapter.py"
    exec(compile(src, "scripts/ghc_testsuite_compiler_adapter.py", "exec"),
         mod.__dict__)
    return mod


def _exe(path: Path, body: str) -> str:
    path.write_text(body, encoding="utf-8")
    path.chmod(0o755)
    return str(path)


def _forward(argv, fake: str):
    """Run one fake compiler through the real forward path; return (rc, out, err)."""
    out, err = io.BytesIO(), io.BytesIO()
    with mock.patch.object(sys, "stdout", SimpleNamespace(buffer=out)):
        with mock.patch.object(sys, "stderr", SimpleNamespace(buffer=err)):
            rc = adapter.run_compiler_and_forward([fake, *argv], {})
    return rc, out.getvalue(), err.getvalue()


class WireRegressionTest(unittest.TestCase):
    """Pre-wire contract witness plus chrome-distinctness proof."""

    def test_regression_no_passthrough_wiring_at_head(self):
        try:
            old = _adapter_at(_PRE_WIRE_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        self.assertFalse(
            hasattr(old, "forward_compiler_stderr"),
            "w256 helper forward_compiler_stderr must be new in this slice")
        source = subprocess.run(
            ["git", "show",
             "%s:scripts/ghc_testsuite_compiler_adapter.py" % _PRE_WIRE_COMMIT],
            capture_output=True, check=True, cwd=str(REPO)).stdout.decode("utf-8")
        for name in ("is_real_ghc_diagnostic", "passthrough_stderr",
                     "forward_compiler_stderr"):
            self.assertNotIn(
                name, source,
                "w256 wiring %s must be new in this slice" % name)

    def test_regression_real_diagnostics_distinct_from_chrome(self):
        chrome = (b"source-to-jar refused: frontend failed: ProcExit 1\n"
                  b"--- stderr ---\n")
        for real in (MISSING_HOME_WARNING, MODULE_NOT_FOUND,
                     MODULE_NOT_LOADED, INTERFACE_FAILED, ADO002_DIAGNOSTIC):
            with self.subTest(real=real[:24]):
                self.assertTrue(real)
                self.assertNotEqual(real, chrome)
                self.assertNotIn(b"ProcExit", real)


class WirePositiveTest(unittest.TestCase):
    """Positive (``+``): real GHC diagnostics forward GHC-faithfully."""

    def test_positive_location_diagnostics_forward_identical(self):
        raws = [MISSING_HOME_WARNING, MODULE_NOT_FOUND,
                MODULE_NOT_LOADED, INTERFACE_FAILED, ADO002_DIAGNOSTIC,
                b"Main.hs:1:1: error: parse error on input `x'\n",
                b"Lib.lhs:10:2: warning: unused import\n"]
        for raw in raws:
            with self.subTest(raw=raw[:28]):
                self.assertTrue(compat.is_real_ghc_diagnostic(raw))
                self.assertEqual(adapter.forward_compiler_stderr(raw), raw)
                self.assertEqual(
                    adapter.forward_compiler_stderr(raw, keep_progress=True),
                    raw)

    def test_positive_missing_home_modules_tag_forwards(self):
        self.assertTrue(
            compat.is_missing_home_modules_warning(MISSING_HOME_WARNING))
        self.assertEqual(adapter.forward_compiler_stderr(MISSING_HOME_WARNING),
                         MISSING_HOME_WARNING)

    def test_positive_module_resolution_sentences_forward(self):
        for raw in (MODULE_NOT_FOUND, MODULE_NOT_LOADED, INTERFACE_FAILED):
            with self.subTest(raw=raw[:28]):
                self.assertTrue(compat.is_module_resolution_error(raw))
                self.assertEqual(adapter.forward_compiler_stderr(raw), raw)

    def test_positive_cli_banners_forward_and_exit_1(self):
        for text in (compat.unknown_flag_banner("--frobnicate"),
                     compat.missing_arg_banner("-I")):
            with self.subTest(text=text[:40]):
                raw = text.encode("utf-8")
                self.assertTrue(compat.is_ghc_cli_banner_text(raw))
                self.assertTrue(compat.is_real_ghc_diagnostic(raw))
                self.assertEqual(adapter.forward_compiler_stderr(raw), raw)
        for flag in ("--frobnicate",):
            with self.subTest(flag=flag):
                try:
                    adapter.compile_arguments(["--make", "M.hs", flag])
                except adapter.GhcCliError as exc:
                    code, rendered = adapter.render_cli_error(exc)
                    self.assertEqual(code, 1)
                    self.assertTrue(
                        compat.is_real_ghc_diagnostic(rendered.encode("utf-8")))
                    self.assertNotIn("ghc-testsuite compiler adapter",
                                     rendered)
                else:
                    self.fail("unknown --long flag must raise GhcCliError")
        try:
            adapter.compile_arguments(["--make", "M.hs", "-I"])
        except adapter.GhcCliError as exc:
            code, rendered = adapter.render_cli_error(exc)
            self.assertEqual(code, 1)
            self.assertIn("missing argument for flag: -I", rendered)
            self.assertTrue(rendered.endswith(TRAILER + "\n"))
        else:
            self.fail("trailing -I must raise GhcCliError")

    def test_positive_envelope_wrapped_diagnostic_unwraps_real(self):
        out = adapter.forward_compiler_stderr(ADO002_ENVELOPE)
        self.assertEqual(out, ADO002_DIAGNOSTIC)
        self.assertTrue(compat.is_real_ghc_diagnostic(out))

    def test_positive_run_forward_preserves_exit_1_and_bytes(self):
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            fake = Path(td) / "hc1"
            _exe(fake,
                 "#!/bin/sh\nprintf '"
                 "source-to-jar refused: frontend failed: ProcExit 1\\n"
                 "--- stderr ---\\n"
                 "\\nado002.hs:8:8: [GHC-83865]\\n"
                 "      boom\\n"
                 "supervisor: tool-terminal si_code si_status 1 1\\n"
                 "\\n--- stdout ---\\ncompiling\\n' >&2\nexit 1\n")
            rc, _out, err = _forward([], str(fake))
            self.assertEqual(rc, 1)
            self.assertEqual(err, b"\nado002.hs:8:8: [GHC-83865]\n      boom\n")
            self.assertTrue(compat.is_real_ghc_diagnostic(err))

    def test_positive_run_forward_raw_warning_exit_1(self):
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            fake = Path(td) / "hc2"
            _exe(fake,
                 "#!/bin/sh\nprintf '"
                 "Main.hs:3:1: warning: [GHC-90174] [-Wmissing-home-modules]\\n"
                 "    These modules are not listed in exposed-modules.\\n' >&2\n"
                 "exit 1\n")
            rc, _out, err = _forward([], str(fake))
            self.assertEqual(rc, 1)
            self.assertEqual(err, MISSING_HOME_WARNING)

    def test_positive_worker_result_preserves_exit_and_bytes(self):
        out, err = io.BytesIO(), io.BytesIO()
        with mock.patch.object(sys, "stdout", SimpleNamespace(buffer=out)):
            with mock.patch.object(sys, "stderr", SimpleNamespace(buffer=err)):
                rc = adapter.forward_worker_result(
                    (1, "", MODULE_NOT_FOUND.decode("utf-8")), ["M.hs"])
        self.assertEqual(rc, 1)
        self.assertEqual(err.getvalue(), MODULE_NOT_FOUND)
        self.assertEqual(out.getvalue(), b"")


class WireNegativeTest(unittest.TestCase):
    """Negative (``-``): chrome strips as before; refusals stay loud."""

    def test_negative_progress_only_strips_to_empty(self):
        progress = (b"[1 of 2] Compiling T3286b ( T3286b.hs, T3286b.o )\n"
                    b"[2 of 2] Compiling T3286 ( T3286.hs, T3286.o )\n")
        self.assertFalse(compat.is_real_ghc_diagnostic(progress))
        self.assertEqual(adapter.forward_compiler_stderr(progress), b"")
        linking = b"[1 of 1] Linking T\n"
        self.assertFalse(compat.is_real_ghc_diagnostic(linking))
        self.assertEqual(adapter.forward_compiler_stderr(linking), b"")

    def test_negative_progress_plus_diagnostic_keeps_diagnostic(self):
        mixed = (b"[1 of 1] Compiling M ( M.hs, M.o )\n"
                 b"M.hs:3:7: error: variable not in scope\n")
        self.assertEqual(
            adapter.forward_compiler_stderr(mixed),
            b"M.hs:3:7: error: variable not in scope\n")

    def test_negative_empty_envelope_unwraps_to_empty(self):
        raw = (b"frontend failed: ProcExit 1\n"
               b"--- stderr ---\n"
               b"supervisor: tool-terminal si_code si_status 1 1\n"
               b"\n--- stdout ---\n"
               b"\n")
        self.assertFalse(compat.is_real_ghc_diagnostic(raw))
        self.assertEqual(adapter.forward_compiler_stderr(raw), b"")

    def test_negative_seam_refusals_pass_through_untouched(self):
        chromes = [
            b"",
            b"ghc-testsuite compiler adapter: "
            b"unsupported compiler flag '-Wfoo'\n",
            b"ghc-testsuite-target-wrapper: UNSUPPORTED: "
            b"usage: ghc_testsuite_target_wrapper.py TARGET [PROGRAM_ARG ...]\n",
            b"ghc-jvm-compiler: internal error: missing JSTG document\n",
            b"supervisor: tool-terminal si_code si_status 1 1\n",
            b"hello\n--- stdout ---\nworld\n",
        ]
        for raw in chromes:
            with self.subTest(raw=raw[:32]):
                self.assertFalse(compat.is_real_ghc_diagnostic(raw))
                self.assertFalse(compat.is_ghc_location_diagnostic(raw))
                self.assertEqual(adapter.forward_compiler_stderr(raw), raw)

    def test_negative_near_miss_progress_lines_kept(self):
        # Not the anchored quiet-mode shape: the helper must not widen
        # stripping (w252 pins hold through the new seam).
        near = [
            b"[1 of 2] compiling M ( M.hs, M.o )\n",
            b"see [1 of 2] Compiling M in the log\n",
            b"[x of 2] Compiling M ( M.hs )\n",
            b"Compiling M.hs\n",
        ]
        for raw in near:
            with self.subTest(raw=raw[:32]):
                self.assertEqual(adapter.forward_compiler_stderr(raw), raw)

    def test_negative_spelling_and_shape_traps(self):
        self.assertFalse(compat.is_ghc_cli_banner_text(
            "ghc: unrecognized flag: --frobnicate"))
        self.assertFalse(compat.is_ghc_cli_banner_text(
            "usage: ghc_testsuite_target_wrapper.py TARGET [ARGS ...]"))
        self.assertFalse(compat.is_ghc_location_diagnostic(
            b"Main.hs: parse error\n"))
        self.assertFalse(compat.is_missing_home_modules_warning(
            b"Main.hs:1:1: warning: [-Wmissing-methods]\n"))
        self.assertFalse(compat.is_module_resolution_error(
            b"Main.hs:1:1: error: Can't find interface-file\n"))
        for raw in (b"ghc: unrecognized flag: --frobnicate\n",
                    b"Main.hs: parse error\n",
                    b""):
            with self.subTest(raw=raw[:32]):
                self.assertFalse(compat.is_real_ghc_diagnostic(raw))
                self.assertEqual(adapter.forward_compiler_stderr(raw), raw)

    def test_negative_adapter_refusals_keep_exit_2(self):
        for argv in (["--make", "-o", "T", "--backpack"],
                     ["--make", "M.hs", "-bogus-new-flag"],
                     ["--make", "M.hs", "-Wfoo"]):
            with self.subTest(argv=argv):
                try:
                    adapter.compile_arguments(argv)
                except adapter.GhcCliError:
                    self.fail("lane refusal %r must not be a GHC banner" % (argv,))
                except adapter.AdapterError as exc:
                    code, rendered = adapter.render_cli_error(exc)
                    self.assertEqual(code, 2)
                    self.assertTrue(rendered.startswith(
                        "ghc-testsuite compiler adapter: "))
                    self.assertFalse(compat.is_real_ghc_diagnostic(
                        rendered.encode("utf-8")))
                else:
                    self.fail("refusal %r must raise" % (argv,))

    def test_negative_non_bytes_fails_closed(self):
        with self.assertRaises(TypeError):
            compat.passthrough_stderr("Main.hs:1:1: error: x\n")  # type: ignore[arg-type]
        for bad in ("Main.hs:1:1: error: x\n", None, 123):
            with self.subTest(bad=repr(bad)[:24]):
                with self.assertRaises(TypeError):
                    adapter.forward_compiler_stderr(bad)  # type: ignore[arg-type]


if __name__ == "__main__":
    unittest.main()
