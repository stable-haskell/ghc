# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the RTS-bracket CLI legs.

Defect: the upstream heap-cap row passes ``+RTS -M8M -RTS`` as extra
compiler words, split into three argv words by the driver. The
receiving end (``SourceToJar``) already forwards such brackets, but
the two upstream seams had no ``+RTS`` lane and refused the first
word before the real compiler ever ran::

    unsupported source/input '+RTS'

(each seam refused in its own wording: the adapter with
``unsupported source/input '+RTS'`` and the native CLI with
``unsupported source/input "+RTS"; need a .hs file or module name``).

Fix (general, zero test-name special-casing, zero new flags): both
seams now accept the ``+RTS ... -RTS`` word bracket and forward every
token verbatim in CLI order, mirroring the receiving-end classifier
-- a balanced bracket, a ``+RTS`` opener trailing to ``-RTS`` or EOF,
an empty bracket, a stray ``-RTS`` (silently ignored by the oracle
RTS), and repeats/nesting inside the enclosing region. The single
shape refused at either seam is the transport hazard the supervised
invocation cannot carry: NUL/CR/LF smuggling inside a bracket word.

Regression legs: the exact heap-cap argv shape (``+RTS -M8M -RTS``
beside a ``.hs`` source and ``-o`` output) forwards through BOTH the
adapter (in-process) and the native CLI parser (via the strict
``-Wall -Werror`` check binary); the pre-fix refusal text is gone
from both seams.

Positive (+) legs: balanced/empty/trailing/stray/repeated/nested
brackets ride verbatim through both seams, ``-with-rtsopts`` keeps
exact parity, and the real ``make native-cli-opt-level-check-build``
plus ``make native-jar-check-build`` targets compile cleanly under
``-Wall -Werror`` (skipped when the pinned toolchain is absent).

Negative (-) legs: NUL/CR/LF smuggling refuses fail-closed at BOTH
seams (never silently dropped); unrelated unknown positionals (such
as ``foo.bar``) and genuinely unknown flags still refuse loudly; and
no implementation lane names the test (INV-QUAL-006 guard over the
executable code of every touched/adjacent lane file).
"""

from __future__ import annotations

import os
import re
import subprocess
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_compiler_adapter as adapter

CLI_CHECK_BIN = REPO / ".build" / "native-cli" / "bin" / "native-cli-opt-level-check"
PINNED_GHC = Path(os.environ.get(
    "PINNED_GHC",
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"))

# Focused CLI check-binary legs this slice pins (Haskell leg names).
RTS_CLI_LEG_NAMES = (
    "rts-balanced-bracket-rides-verbatim",
    "rts-unclosed-bracket-rides-to-eof",
    "rts-empty-bracket-rides",
    "rts-stray-closer-rides",
    "rts-repeated-brackets-ride-in-order",
    "rts-nested-opener-stays-inside-region",
    "rts-bracket-position-independent",
    "rts-with-rtsopts-parity",
    "rts-usage-names-bracket",
    "rts-smuggling-refused-1",
    "rts-smuggling-refused-2",
    "rts-smuggling-refused-3",
    "rts-smuggling-refused-4",
    "rts-unrelated-positional-still-refused",
    "rts-unknown-flag-still-refused",
)

# The exact heap-cap argv shape the driver hands the compiler seam:
# the source, the output, and the three split bracket words.
HEAP_CAP_ARGV = ["-O0", "HeapCap.hs", "-o", "t", "+RTS", "-M8M", "-RTS"]


def _cli_check_available() -> bool:
    exe = CLI_CHECK_BIN
    return exe.is_file() and os.access(exe, os.X_OK)


def _pinned_ghc_available() -> bool:
    return PINNED_GHC.is_file() and os.access(PINNED_GHC, os.X_OK)


_ensured_cli_check: bool | None = None


def _ensure_cli_check() -> bool:
    """Build the CLI check binary once; True when it is runnable."""
    global _ensured_cli_check
    if _ensured_cli_check is not None:
        return _ensured_cli_check
    if _cli_check_available():
        _ensured_cli_check = True
        return True
    if not _pinned_ghc_available():
        _ensured_cli_check = False
        return False
    proc = subprocess.run(
        ["make", "--no-print-directory", "native-cli-opt-level-check-build"],
        cwd=str(REPO), capture_output=True, text=True, timeout=1500)
    _ensured_cli_check = proc.returncode == 0 and _cli_check_available()
    return _ensured_cli_check


def _run_cli_check() -> subprocess.CompletedProcess[str]:
    return subprocess.run([str(CLI_CHECK_BIN)], capture_output=True,
                          text=True, timeout=600)


def _refused_compile(argv: list[str]) -> str:
    with unittest.TestCase().assertRaises(adapter.AdapterError) as ctx:
        adapter.compile_arguments(list(argv))
    return str(ctx.exception)


class RtsBracketCliRegressionTest(unittest.TestCase):
    """Regression: the exact heap-cap ``+RTS -M8M -RTS`` shape rides."""

    def test_regression_heap_cap_rides_adapter(self):
        # Failing-first shape: before this slice the adapter refused
        # with "unsupported source/input '+RTS'"; after, every token
        # rides verbatim in order and the refusal text is gone.
        forwarded = adapter.compile_arguments(list(HEAP_CAP_ARGV))
        self.assertEqual(forwarded[-3:], ["+RTS", "-M8M", "-RTS"])
        self.assertIn("HeapCap.hs", forwarded)

    def test_regression_heap_cap_rides_make_lane(self):
        # The whole-module lane carries the same words (the adapter
        # strips --make; the multimod no-link profile still forwards).
        forwarded = adapter.compile_arguments(
            ["--make", "HeapCap", "+RTS", "-M8M", "-RTS"])
        self.assertEqual(
            forwarded[-3:], ["+RTS", "-M8M", "-RTS"])

    def test_regression_heap_cap_rides_cli_check(self):
        if not _ensure_cli_check():
            self.skipTest("native CLI check binary not built "
                          "(no pinned toolchain)")
        proc = _run_cli_check()
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for leg in ("rts-balanced-bracket-rides-verbatim",
                    "rts-bracket-position-independent",
                    "rts-with-rtsopts-parity"):
            with self.subTest(leg=leg):
                self.assertIn("PASS: " + leg, proc.stdout)


class RtsBracketCliPositiveTest(unittest.TestCase):
    """Positive (+): every oracle-lenient shape rides verbatim."""

    def test_positive_oracle_lenient_shapes_ride_adapter(self):
        cases = (
            (["-O0", "HeapCap.hs", "-o", "t", "+RTS", "-M8M", "-RTS"],
             ["+RTS", "-M8M", "-RTS"]),
            (["-O0", "HeapCap.hs", "-o", "t", "+RTS", "-RTS"],
             ["+RTS", "-RTS"]),
            (["-O0", "HeapCap.hs", "-o", "t", "+RTS", "-M8M"],
             ["+RTS", "-M8M"]),
            (["-O0", "HeapCap.hs", "-o", "t", "-RTS"],
             ["-RTS"]),
            (["-O0", "HeapCap.hs", "-o", "t",
              "+RTS", "-M8M", "-RTS", "+RTS", "-A32M", "-RTS"],
             ["+RTS", "-M8M", "-RTS", "+RTS", "-A32M", "-RTS"]),
            (["-O0", "HeapCap.hs", "-o", "t",
              "+RTS", "+RTS", "-M8M", "-RTS"],
             ["+RTS", "+RTS", "-M8M", "-RTS"]),
        )
        for argv, tail in cases:
            with self.subTest(argv=argv):
                forwarded = adapter.compile_arguments(list(argv))
                self.assertEqual(forwarded[-len(tail):], tail)

    def test_positive_with_rtsopts_parity_adapter(self):
        # The already-working value lane is untouched: both spellings
        # forward to the real frontend, which validates loudly -- the
        # space form as a two-token pair, the ``=``-joined form as one
        # token.
        cases = ((["-O0", "HeapCap.hs", "-o", "t",
                   "-with-rtsopts", "-M8M"],
                  ["-with-rtsopts", "-M8M"]),
                 (["-O0", "HeapCap.hs", "-o", "t",
                   "-with-rtsopts=-M8M"],
                  ["-with-rtsopts=-M8M"]))
        for argv, words in cases:
            with self.subTest(argv=argv):
                forwarded = adapter.compile_arguments(list(argv))
                for word in words:
                    self.assertIn(word, forwarded)

    def test_positive_all_cli_rts_legs_pass(self):
        if not _ensure_cli_check():
            self.skipTest("native CLI check binary not built "
                          "(no pinned toolchain)")
        proc = _run_cli_check()
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for leg in RTS_CLI_LEG_NAMES:
            with self.subTest(leg=leg):
                self.assertIn("PASS: " + leg, proc.stdout)

    def test_positive_native_builds_clean(self):
        # Real strict builds: the CLI check (this slice's legs) and
        # the source-to-JAR check both compile cleanly under
        # -Wall -Werror. One heavy job at a time, sequential here.
        if not _pinned_ghc_available():
            self.skipTest("pinned GHC not available")
        for target in ("native-cli-opt-level-check-build",
                       "native-jar-check-build"):
            with self.subTest(target=target):
                proc = subprocess.run(
                    ["make", "--no-print-directory", target],
                    cwd=str(REPO), capture_output=True, text=True,
                    timeout=1500)
                self.assertEqual(proc.returncode, 0,
                                 proc.stdout[-4000:] + proc.stderr[-4000:])


class RtsBracketCliNegativeTest(unittest.TestCase):
    """Negative (-): smuggling and bogus inputs fail closed loudly."""

    def test_negative_smuggled_bracket_words_refuse_adapter(self):
        for bad in ("-M8M\0", "-M8M\r", "-M8M\n", "-A32M\0"):
            with self.subTest(bad=repr(bad)):
                detail = _refused_compile(
                    ["-O0", "HeapCap.hs", "-o", "t", "+RTS", bad, "-RTS"])
                self.assertIn("NUL/CR/LF", detail)
        # Smuggling inside a trailing (unclosed) bracket refuses too.
        detail = _refused_compile(
            ["-O0", "HeapCap.hs", "-o", "t", "+RTS", "-M8M", "-A32M\r"])
        self.assertIn("NUL/CR/LF", detail)

    def test_negative_smuggled_bracket_words_refuse_cli(self):
        if not _ensure_cli_check():
            self.skipTest("native CLI check binary not built "
                          "(no pinned toolchain)")
        proc = _run_cli_check()
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for leg in ("rts-smuggling-refused-1",
                    "rts-smuggling-refused-2",
                    "rts-smuggling-refused-3",
                    "rts-smuggling-refused-4"):
            with self.subTest(leg=leg):
                self.assertIn("PASS: " + leg, proc.stdout)

    def test_negative_unrelated_inputs_still_refused(self):
        # Unrelated lanes keep their exact fail-closed refusals: a
        # bogus non-.hs positional is not a source, a bare RTS tuning
        # word outside a bracket is not a compiler flag, and unknown
        # flags are not forwarded or translated.
        detail = _refused_compile(["-O2", "foo.bar", "-o", "t"])
        self.assertIn("foo.bar", detail)
        self.assertIn("unsupported source/input", detail)
        detail = _refused_compile(
            ["-O0", "HeapCap.hs", "-o", "t", "-M8M"])
        self.assertIn("-M8M", detail)
        detail = _refused_compile(
            ["-O0", "HeapCap.hs", "-o", "t", "-bogus-flag-xyz"])
        self.assertIn("-bogus-flag-xyz", detail)


def _code_without_prose(source: str) -> str:
    """Blank docstrings and full-line comments before matching."""
    lines = []
    for line in source.splitlines(keepends=True):
        if line.lstrip().startswith(("--", "#")):
            lines.append("\n" if line.endswith("\n") else "")
            continue
        lines.append(line)
    return re.sub(r'"""[\s\S]*?"""', '""', "".join(lines))


class NoTestNameSpecialCasingTest(unittest.TestCase):
    """Negative (-): INV-QUAL-006 -- the RTS lanes are unconditional."""

    def test_negative_no_test_stems_in_executable_code(self):
        lanes = ("native-hs/native-cli/JarMain.hs",
                 "native-hs/native-cli/NativeCliOptLevelCheck.hs",
                 "scripts/ghc_testsuite_compiler_adapter.py")
        for lane in lanes:
            code = _code_without_prose(
                (REPO / lane).read_text(encoding="utf-8"))
            for stem in ("T25198", "T11303"):
                with self.subTest(lane=lane, stem=stem):
                    self.assertIsNone(
                        re.search(r"\b%s\b" % re.escape(stem), code),
                        "%s names test %s outside prose" % (lane, stem))


if __name__ == "__main__":
    unittest.main()
