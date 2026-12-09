#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad: w257 adapter missing-flag drain.

Next top testsuite compiler-adapter refusals: the real GHC 9.14
``flagSpec`` spelling ``-fprint-unicode-syntax`` (``typecheck`` /
``polykinds`` unicode goldens) refused with ``unsupported`` while the
pinned frontend validates it loudly, exactly like the riding
``-fprint-explicit-*`` / ``-fprint-equality-relations`` family. The
sibling spellings in this slice's scope already rode and keep riding
byte-identical: ``-fdefer-type-errors`` / ``-fdefer-typed-holes`` /
``-fdiagnostics-show-caret`` (diagnostic-behavior toggles),
``-fno-diagnostics-show-caret`` (rendering polarity),
``-fwarn-`` / ``-fno-warn-`` warning controls (open grammar, pinned
frontend validates each name loudly) and ``-Wno-<pinned>`` /
``-Wno-x-<cat>`` disables for the pinned warning vocabulary.

Triad map (INV-QUAL-007):

* regression: the pre-w257 adapter (loaded at the pre-change commit by
  ``git show``, never by hash slicing of the working tree) refuses
  ``-fprint-unicode-syntax`` with ``unsupported`` while the fixed
  adapter rides it; every already-riding sibling forwards
  byte-identical old-vs-new, and every preserved refusal
  (``-Wfoo`` / ``-Wbar`` / ``-Wfoobar``, ``-Werror=`` / ``-Wno-error=``
  unpinned payloads, the unevidenced ``-fno-print-unicode-syntax``
  polarity and every ``=``-payload shape) refuses byte-identical
  old-vs-new with the exit-2 ``AdapterError`` wording (never a GHC
  banner);
* positive (``+``): ``-fprint-unicode-syntax`` rides verbatim in
  ``-c``, ``--make``, explicit-``-O``, and combined lanes (order and
  repeats kept, default ``-O0`` still yielded exactly when no opt
  level is present); the defer/hole/caret/warning siblings ride alone
  and combined under the upstream default flags line;
* negative (``-``): malformed/bogus shapes fail closed with the exact
  ``unsupported`` refusal -- never a banner, never silent staging:
  unknown ``-W`` probes, unpinned ``=``-payloads, the unevidenced
  ``-fno-print-unicode-syntax`` polarity, every ``=``-payload shape on
  the newly-riding spellings, and near-miss misspellings.

Stdlib only, no toolchain: the adapter module is exercised
in-process with synthetic argv.
"""

from __future__ import annotations

import importlib.util as _ilu
import subprocess
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_compiler_adapter as adapter

#: The pre-w257 commit: the adapter below it knows neither
#: ``-fprint-unicode-syntax`` (failing-first proof loads it by content).
_PRE_W257_COMMIT = "b4425222aff15996d2880f463ec06efc87e8297d"

#: Already-riding siblings in this slice's scope (must not move).
_RIDING_SIBLINGS = (
    "-fdefer-type-errors",
    "-fdefer-typed-holes",
    "-fdiagnostics-show-caret",
    "-fno-diagnostics-show-caret",
    "-fno-warn-missed-specialisations",
    "-fwarn-unused-imports",
    "-fno-warn-unused-imports",
    "-Wno-unused-imports",
    "-Wno-missing-methods",
    "-Wno-duplicate-exports",
    "-Wno-x-custom",
)

#: The upstream default compile line every driver compile carries
#: (``DEFAULT_COMPILER_ALWAYS_FLAGS`` in the runner).
_ALWAYS = ("-dcore-lint -dstg-lint -dcmm-lint -fno-dump-with-ways "
           "-no-user-package-db -rtsopts -fno-warn-missed-specialisations "
           "-fshow-warning-groups -fdiagnostics-color=never "
           "-fno-diagnostics-show-caret -fprint-error-index-links=never "
           "-Werror=compat -dno-debug-output").split()


def _adapter_at(commit: str):
    src = subprocess.run(
        ["git", "show", "%s:scripts/ghc_testsuite_compiler_adapter.py" % commit],
        capture_output=True, check=True,
        cwd=str(REPO)).stdout.decode("utf-8")
    name = "w257_pre_adapter"
    spec = _ilu.spec_from_loader(name, loader=None)
    mod = _ilu.module_from_spec(spec)
    sys.modules[name] = mod
    mod.__dict__["__file__"] = "scripts/ghc_testsuite_compiler_adapter.py"
    exec(compile(src, "scripts/ghc_testsuite_compiler_adapter.py", "exec"),
         mod.__dict__)
    return mod


class W257RegressionTest(unittest.TestCase):
    """Pre-change contract witness plus byte-identical fallback proof."""

    def test_regression_new_shape_refused_before_fix(self):
        try:
            old = _adapter_at(_PRE_W257_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        argv = ["-c", "M.hs", "-fprint-unicode-syntax"]
        with self.assertRaisesRegex(old.AdapterError, "unsupported"):
            old.compile_arguments(list(argv))
        # ... and it rides after the fix.
        self.assertEqual(
            adapter.compile_arguments(list(argv)),
            ["-O0", "-c", "M.hs", "-fprint-unicode-syntax"])

    def test_regression_riding_siblings_byte_identical(self):
        try:
            old = _adapter_at(_PRE_W257_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        for flag in _RIDING_SIBLINGS:
            with self.subTest(flag=flag):
                argv = ["-c", "M.hs", flag]
                self.assertEqual(old.compile_arguments(list(argv)),
                                 adapter.compile_arguments(list(argv)))

    def test_regression_unchanged_refusals_byte_identical(self):
        # Lanes this slice deliberately does NOT move: unknown -W
        # probes, unpinned =-payloads, the unevidenced reverse polarity
        # and =-payload shapes on the newly-riding spelling, and
        # near-miss misspellings refuse exactly as before (exit-2
        # AdapterError wording, never a GHC banner).
        try:
            old = _adapter_at(_PRE_W257_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        cases = (
            ["-c", "M.hs", "-Wfoo"],
            ["-c", "M.hs", "-Wbar"],
            ["-c", "M.hs", "-Wfoobar"],
            ["-c", "M.hs", "-Werror=foo"],
            ["-c", "M.hs", "-Werror=extra"],
            ["-c", "M.hs", "-Wwarn=x-mostly-harmless"],
            ["-c", "M.hs", "-Wno-error=bogus"],
            ["-c", "M.hs", "-Wno-error=extra"],
            ["-c", "M.hs", "-Wfoo=bar"],
            ["-c", "M.hs", "-fno-print-unicode-syntax"],
            ["-c", "M.hs", "-fprint-unicode-syntax=yes"],
            ["-c", "M.hs", "-fprint-unicode-syntax=1"],
            ["-c", "M.hs", "-fprint-unicod-syntax"],
            ["-c", "M.hs", "-fprint_unicode_syntax"],
        )
        for argv in cases:
            with self.subTest(argv=argv):
                with self.assertRaises(old.AdapterError) as old_ctx:
                    old.compile_arguments(list(argv))
                with self.assertRaises(adapter.AdapterError) as new_ctx:
                    adapter.compile_arguments(list(argv))
                self.assertIsNot(type(new_ctx.exception), adapter.GhcCliError)
                self.assertEqual(str(new_ctx.exception),
                                 str(old_ctx.exception))


class W257PositiveTest(unittest.TestCase):
    """Newly-riding spelling forwards verbatim; siblings keep riding."""

    def test_positive_unicode_syntax_rides(self):
        self.assertEqual(
            adapter.compile_arguments(["-c", "M.hs", "-fprint-unicode-syntax"]),
            ["-O0", "-c", "M.hs", "-fprint-unicode-syntax"])

    def test_positive_unicode_syntax_no_default_under_explicit_opt(self):
        self.assertEqual(
            adapter.compile_arguments(
                ["-c", "M.hs", "-O2", "-fprint-unicode-syntax"]),
            ["-c", "M.hs", "-O2", "-fprint-unicode-syntax"])

    def test_positive_unicode_syntax_make_lane(self):
        self.assertEqual(
            adapter.compile_arguments(
                ["--make", "M", "-fprint-unicode-syntax"]),
            ["-O0", "M", "-fprint-unicode-syntax"])

    def test_positive_unicode_syntax_order_and_repeats_kept(self):
        argv = ["-c", "M.hs", "-fprint-unicode-syntax",
                "-fprint-explicit-foralls", "-fprint-unicode-syntax"]
        self.assertEqual(
            adapter.compile_arguments(list(argv)),
            ["-O0", "-c", "M.hs", "-fprint-unicode-syntax",
             "-fprint-explicit-foralls", "-fprint-unicode-syntax"])

    def test_positive_defer_hole_caret_siblings_ride(self):
        for flag in ("-fdefer-type-errors", "-fdefer-typed-holes",
                     "-fdiagnostics-show-caret", "-fno-diagnostics-show-caret"):
            with self.subTest(flag=flag):
                self.assertEqual(
                    adapter.compile_arguments(["-c", "M.hs", flag]),
                    ["-O0", "-c", "M.hs", flag])

    def test_positive_warning_control_variants_ride(self):
        for flag in ("-fno-warn-missed-specialisations",
                     "-fwarn-unused-imports", "-fno-warn-unused-imports",
                     "-Wno-unused-imports", "-Wno-missing-methods",
                     "-Wno-duplicate-exports", "-Wno-x-custom"):
            with self.subTest(flag=flag):
                self.assertEqual(
                    adapter.compile_arguments(["-c", "M.hs", flag]),
                    ["-O0", "-c", "M.hs", flag])

    def test_positive_combined_lane_under_default_flags(self):
        argv = (["--make", "M", "-fprint-unicode-syntax",
                 "-fdefer-type-errors", "-fdefer-typed-holes",
                 "-fdiagnostics-show-caret", "-fno-warn-unused-imports",
                 "-Wno-unused-imports"] + _ALWAYS)
        forwarded = adapter.compile_arguments(list(argv))
        self.assertEqual(
            forwarded,
            ["-O0", "M", "-fprint-unicode-syntax",
             "-fdefer-type-errors", "-fdefer-typed-holes",
             "-fdiagnostics-show-caret", "-fno-warn-unused-imports",
             "-Wno-unused-imports"] + _ALWAYS)


class W257NegativeTest(unittest.TestCase):
    """Malformed and out-of-contract shapes fail closed with exit 2."""

    def test_negative_unknown_warnings_still_refuse(self):
        # Deliberate invalid-warning probes (driver T11429/T12056/
        # T21682): no warning-emission lane exists here, so even a
        # combination with a riding disable keeps refusing on its
        # unknown member -- fail closed before exec, never a forged pass.
        for argv in (
                ["-c", "M.hs", "-Wfoo"],
                ["-c", "M.hs", "-Wbar"],
                ["-c", "M.hs", "-Wfoobar"],
                ["-c", "M.hs", "-Werror=foo"],
                ["-c", "M.hs", "-Werror=extra"],
                ["-c", "M.hs", "-Wwarn=x-mostly-harmless"],
                ["-c", "M.hs", "-Wno-error=bogus"],
                ["-c", "M.hs", "-Wno-error=extra"],
                ["-c", "M.hs", "-Wfoo=bar"],
                ["-c", "M.hs", "-Wno-unused-imports", "-Wfoobar"],
        ):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        adapter.AdapterError, "unsupported"):
                    adapter.compile_arguments(list(argv))
                try:
                    adapter.compile_arguments(list(argv))
                except adapter.GhcCliError as exc:
                    self.fail("warning probe bannerized: %r" % (exc,))
                except adapter.AdapterError:
                    pass

    def test_negative_unicode_syntax_shapes_refuse(self):
        for argv in (
                ["-c", "M.hs", "-fno-print-unicode-syntax"],
                ["-c", "M.hs", "-fprint-unicode-syntax=yes"],
                ["-c", "M.hs", "-fprint-unicode-syntax=1"],
                ["-c", "M.hs", "-fprint-unicode-syntax="],
                ["-c", "M.hs", "-fprint-unicod-syntax"],
                ["-c", "M.hs", "-fprint_unicode_syntax"],
                ["-c", "M.hs", "-fPrint-Unicode-Syntax"],
                ["-c", "M.hs", "-fdefer-type-errors=yes"],
                ["-c", "M.hs", "-fdefer-typed-holes=1"],
                ["-c", "M.hs", "-fdiagnostics-show-caret=yes"],
        ):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        adapter.AdapterError, "unsupported"):
                    adapter.compile_arguments(list(argv))
                try:
                    adapter.compile_arguments(list(argv))
                except adapter.GhcCliError as exc:
                    self.fail("unicode-syntax shape bannerized: %r" % (exc,))
                except adapter.AdapterError:
                    pass


if __name__ == "__main__":
    unittest.main()
