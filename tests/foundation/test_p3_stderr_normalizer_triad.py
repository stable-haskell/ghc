# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the Slot 9 stderr-normalizer alignment (P1/P3).

``scripts/run_full_testsuite_matrix.py`` compares compile/run stderr
goldens with ``stderr_match`` = ``normalise_whitespace`` over
``normalise_errmsg_lite``, the portable port of upstream
``testsuite/driver/testlib.py`` (``normalise_errmsg`` +
``normalise_whitespace``). The port was missing upstream noise shapes,
so ``/tmp/testsuite-pixel-temurin-normal-b56.json`` reports 227
``FAIL:STDERR_MISMATCH`` rows, including false positives where only
blank lines, bullets, or library ``HasCallStack`` line/columns differ:

* ``parser/should_fail:NumericUnderscoresFail0`` -- golden starts with
  a blank line the JVM lane never emits;
* ``safeHaskell/warnings:T22728`` -- golden ends with trailing blank
  lines;
* ``safeHaskell/safeLanguage:SafeLang15`` -- the
  ``libraries/ghc-internal/.../Exception.hs:169:13 vs 170:37``
  ``, called at ... in <package-id>:`` backtrace frame drifts with the
  pinned GHC version (upstream #10834, normalized by
  ``normalise_callstacks``).

The fix ports the missing platform-independent upstream rewrites
(``normalise_callstacks``, ``normalise_type_reps``, the backslash
char-literal lookbehind, ``hpc-ghc``/versioned/cross tool names,
``...plus N others`` x2, and the unconditional linker/LLVM/strip/
clang/Emscripten noise lines) in upstream order, without touching
user-code ``file:line:col`` spans, ``[GHC-*]`` codes, warning flags,
or message text (INV-TEST-003).

Regression: the ``SafeLang15`` library-backtrace line/col diff failed
before the fix (the port lacked ``normalise_callstacks``) and passes
after; the ``NumericUnderscoresFail0`` leading-blank-line and
``T22728`` trailing-blank-line cores pin the JSON whitespace classes.
(The full JSON rows keep failing on their genuine remainders -- the
missing ``[N of M] Compiling`` progress line and message tail -- which
the strictness legs below pin as still-``FAIL``.)

Positive (+): every other upstream noise equivalence still matches
(``plus N`` counts, TyCon fingerprints, ``ImplicitParams`` migration,
``-prof`` callstack stripping, versioned/staged/cross tool names,
``.exe``/``.wasm``/``.jsexe`` suffixes, ``error:``/``Warning:``
spellings, bullets, backslash separators, build-noise lines).

Negative (-): genuine diagnostics still mismatch -- moved user-code
spans, changed error codes/flags/messages, missing ``[N of M]
Compiling`` progress lines (a real lane gap, never normalized away),
char-literal backslashes, and JVM-driver refusal text stay ``FAIL``.
Where the pinned upstream source is available (``GHC_PINNED_SRC``),
the port is additionally checked for exact agreement with
``testlib.normalise_errmsg`` on every regression/positive pair.
"""

from __future__ import annotations

import importlib.util
import os
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))


def _load_matrix():
    spec = importlib.util.spec_from_file_location(
        "stderr_norm_matrix",
        REPO / "scripts" / "run_full_testsuite_matrix.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


MATRIX = _load_matrix()


def _load_upstream():
    import sys
    import types
    driver = PINNED / "testsuite" / "driver"
    if not (driver / "testlib.py").is_file():
        return None
    sys.path.insert(0, str(driver))
    try:
        import testlib
    finally:
        try:
            sys.path.remove(str(driver))
        except ValueError:
            pass
    testlib.config = types.SimpleNamespace(
        os="linux", compiler="ghc", msys=False)
    testlib.setLocalTestOpts(
        types.SimpleNamespace(keep_prof_callstacks=False))
    return testlib


UPSTREAM = _load_upstream()

# Regression cores reconstructed from
# /tmp/testsuite-pixel-temurin-normal-b56.json (b56, temurin, normal).
NUMERIC_WANT = (
    "\nNumericUnderscoresFail0.hs:9:5: error: [GHC-39999]\n"
    "    \u2022 Ambiguous type variable \u2018a0\u2019 arising from a use of \u2018print\u2019\n"
    "      prevents the constraint \u2018(Show a0)\u2019 from being solved.\n")
NUMERIC_GOT = (
    "NumericUnderscoresFail0.hs:9:5: error: [GHC-39999]\n"
    "    \u2022 Ambiguous type variable \u2018a0\u2019 arising from a use of \u2018print\u2019\n"
    "      prevents the constraint \u2018(Show a0)\u2019 from being solved.\n")

T22728_BODY = (
    "T22728.hs:6:1: warning: [GHC-82658] [-Winferred-safe-imports]\n"
    "    Importing Safe-Inferred module T22728_B from explicitly Safe module\n")
T22728_WANT = T22728_BODY + "\n"
T22728_GOT = "\n" + T22728_BODY + "\n\n"

SAFELANG_HEAD = (
    "SafeLang15: Uncaught exception "
    "ghc-internal:GHC.Internal.Control.Exception.Base.PatternMatchFail:\n"
    "\nSafeLang15.hs:22:9-37: Non-exhaustive patterns in Just p'\n"
    "\n\nHasCallStack backtrace:\n")
SAFELANG_WANT = (
    SAFELANG_HEAD
    + "  collectExceptionAnnotation, called at "
    "libraries/ghc-internal/src/GHC/Internal/Exception.hs:169:13 "
    "in ghc-internal:GHC.Internal.Exception:\n")
SAFELANG_GOT = (
    SAFELANG_HEAD
    + "  collectExceptionAnnotation, called at "
    "libraries/ghc-internal/src/GHC/Internal/Exception.hs:170:37 "
    "in ghc-internal:GHC.Internal.Exception:\n")


class RegressionTest(unittest.TestCase):
    """Previously-failing JSON classes now match."""

    def test_numeric_underscores_leading_blank_line(self):
        self.assertTrue(MATRIX.stderr_match(NUMERIC_GOT, NUMERIC_WANT))

    def test_t22728_trailing_blank_lines(self):
        self.assertTrue(MATRIX.stderr_match(T22728_GOT, T22728_WANT))

    def test_safelang15_library_backtrace_line_col(self):
        self.assertTrue(MATRIX.stderr_match(SAFELANG_GOT, SAFELANG_WANT))

    def test_upstream_agrees_on_regression_pairs(self):
        if UPSTREAM is None:
            self.skipTest("pinned upstream testlib.py unavailable")
        for got, want in ((NUMERIC_GOT, NUMERIC_WANT),
                          (T22728_GOT, T22728_WANT),
                          (SAFELANG_GOT, SAFELANG_WANT)):
            up = (UPSTREAM.normalise_whitespace(UPSTREAM.normalise_errmsg(got))
                  == UPSTREAM.normalise_whitespace(UPSTREAM.normalise_errmsg(want)))
            self.assertEqual(MATRIX.stderr_match(got, want), up)


class PositiveNoiseTest(unittest.TestCase):
    """Upstream noise equivalences keep matching."""

    def test_plus_n_others_counts(self):
        self.assertTrue(MATRIX.stderr_match(
            "Foo.hs:1:1: warning: x\n...plus seven others\n",
            "Foo.hs:1:1: warning: x\n...plus 3 others\n"))

    def test_plus_n_out_of_scope_instances(self):
        self.assertTrue(MATRIX.stderr_match(
            "Foo.hs:1:1: warning: x\n...plus two instances involving out-of-scope types\n",
            "Foo.hs:1:1: warning: x\n...plus 5 instances involving out-of-scope types\n"))

    def test_tycon_fingerprints(self):
        self.assertTrue(MATRIX.stderr_match(
            "TyCon 123##45 67##89 boom\n",
            "TyCon FINGERPRINT FINGERPRINT boom\n"))

    def test_implicit_params_migration(self):
        self.assertTrue(MATRIX.stderr_match(
            "x from ImplicitParams y\n",
            "x from HasCallStack y\n"))

    def test_prof_callstack_stripped(self):
        self.assertTrue(MATRIX.stderr_match(
            "CallStack (from -prof):\n  foo\n  bar\ntail\n",
            "tail\n"))

    def test_versioned_staged_cross_tool_names(self):
        self.assertTrue(MATRIX.stderr_match(
            "ghc-stage2: a\nrunghc-9.4.1: b\nhpc-9.6.1: c\nhpc-ghc: d\n"
            "ghc-9.8.2: e\naarch64-linux-gnu-ghc: f\nx-unknown-linux-unlit: g\n",
            "ghc: a\nrunghc: b\nhpc: c\nhpc: d\nghc: e\nghc: f\nunlit: g\n"))

    def test_exe_wasm_jsexe_suffixes(self):
        self.assertTrue(MATRIX.stderr_match(
            "prog.exe prog.wasm prog.jsexe\n",
            "prog prog prog\n"))

    def test_error_warning_spellings_bullets_separators(self):
        self.assertTrue(MATRIX.stderr_match(
            "Foo.hs:1:1: error: a\n    \u2022 b\nC:\\path\\to\\x\n",
            "Foo.hs:1:1: a\n    b\nC:/path/to/x\n"))

    def test_build_noise_lines(self):
        noise = (
            "You are using an unsupported version of LLVM! 19\n"
            "Currently only 18 is supported. System LLVM version: 19\n"
            "We will try though... anyway\n"
            "cache:INFO: downloading\n"
            "ld: warning: libfoo, ignoring unexpected dylib file\n"
            "clang: warning: argument unused during compilation: '-x'\n")
        self.assertTrue(MATRIX.stderr_match("real error\n", noise + "real error\n"))

    def test_upstream_agrees_on_noise_pairs(self):
        if UPSTREAM is None:
            self.skipTest("pinned upstream testlib.py unavailable")
        pairs = [
            ("...plus seven others\n", "...plus 3 others\n"),
            ("TyCon 1##2 3##4\n", "TyCon FINGERPRINT FINGERPRINT \n"),
            ("x from ImplicitParams\n", "x from HasCallStack\n"),
            ("ghc-stage1: a\n", "ghc: a\n"),
            ("prog.exe\n", "prog\n"),
        ]
        for got, want in pairs:
            up = (UPSTREAM.normalise_whitespace(UPSTREAM.normalise_errmsg(got))
                  == UPSTREAM.normalise_whitespace(UPSTREAM.normalise_errmsg(want)))
            self.assertTrue(up, got)
            self.assertEqual(MATRIX.stderr_match(got, want), up)


class NegativeStrictTest(unittest.TestCase):
    """Genuine diagnostics never collapse (INV-TEST-003)."""

    def test_user_span_line_col_strict(self):
        self.assertFalse(MATRIX.stderr_match(
            "T22728.hs:6:2: warning: [GHC-82658] m\n",
            "T22728.hs:6:1: warning: [GHC-82658] m\n"))

    def test_user_span_range_strict(self):
        self.assertFalse(MATRIX.stderr_match(
            "SafeLang15.hs:22:9-38: Non-exhaustive patterns\n",
            "SafeLang15.hs:22:9-37: Non-exhaustive patterns\n"))

    def test_error_code_strict(self):
        self.assertFalse(MATRIX.stderr_match(
            "Foo.hs:1:1: warning: [GHC-99999] m\n",
            "Foo.hs:1:1: warning: [GHC-82658] m\n"))

    def test_message_text_strict(self):
        self.assertFalse(MATRIX.stderr_match(
            "Foo.hs:1:1: warning: [GHC-82658] other message\n",
            "Foo.hs:1:1: warning: [GHC-82658] some message\n"))

    def test_compiling_progress_lines_strict(self):
        # The JVM lane does not emit GHC "[N of M] Compiling" progress;
        # the normalizer must not hide that real lane gap.
        self.assertFalse(MATRIX.stderr_match(
            T22728_BODY,
            "[2 of 2] Compiling T22728           ( T22728.hs, T22728.o )\n"
            + T22728_BODY))

    def test_char_literal_backslash_strict(self):
        self.assertFalse(MATRIX.stderr_match(
            "c = '/'\n",
            "c = '\\\\'\n"))

    def test_driver_refusal_strict(self):
        self.assertFalse(MATRIX.stderr_match(
            "jvm-unknown-java25-ghc-java: need one existing .hs file, got: T13414.lhs\n",
            "T13414.lhs:3:10: error: [GHC-88464]\n    Variable not in scope: invalid_ident_\n"))

    def test_empty_actual_strict(self):
        self.assertFalse(MATRIX.stderr_match(
            "",
            "T7336.hs:3:10: Warning:\n    Defined but not used: data constructor \u2018MkU\u2019\n"))

    def test_error_vs_warning_kind_strict(self):
        self.assertFalse(MATRIX.stderr_match(
            "Foo.hs:1:1: warning: m\n",
            "Foo.hs:1:1: error: m\n"))


if __name__ == "__main__":
    unittest.main()
