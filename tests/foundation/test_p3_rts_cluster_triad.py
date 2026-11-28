# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P3 rts COMPILE_TIMEOUT + FAIL cluster (Slot 10).

``docs/reports/remediation-backlog.json``
(``ts-cluster-normal-rts-fail-compile-timeout``, 74 tests on
``jvm-temurin/normal``, run ``matrix:18550f0b55`` vs stock
``runtests:stock-ghc-9.14.1``) carries every ``rts``-subdir
stock-PASS row that is ``FAIL:COMPILE_TIMEOUT`` on the lane, with
samples ``rts/T13287``, ``rts/continuations:T23513``,
``cont_exn_masking``, ``cont_missing_prompt_err``,
``cont_nondet_handler`` (plus the sibling fast ``FAIL``/``FAIL:COMPILE``
rows ``rts/T25198``, ``rts/continuations:cont_stack_overflow``,
``rts:T11829``, ``rts:T13832``, ``rts:T22795a/b/c``, ``rts:T24142``).
Inspected live against the pinned GHC 9.14.1 source:

* Link-lane cost is structural: a full link at HEAD measures
  frontend 3.4s + validator[full] 122.7s (receipt-less fallback over
  the ~207-document boot closure) + compiler 31.9s + assembly 6.2s
  against the 30s per-test deadline, so all 74 plain link lanes
  (``compile_and_run`` x58, ``multimod_compile_and_run`` x16, 42 of
  them flagless) are honest residual, consistent with the Slot 4A
  C-input triage and the BOOT_MEMO link-lane work. The continuation
  Loader refusal behind ``cont_stack_overflow`` already landed
  (``c71789529`` admits the prompt/continuation data-path owners);
  the remaining launch refusals (``rts_isThreaded``,
  ``setNumCapabilities``) are compiler-Admission verdicts, out of
  scope for this slice.
* One named cluster row IS a lane defect with a general root cause:
  ``rts/T25198`` (``compile_fail``, ``+RTS -M8M -RTS``, 1M TH decls)
  is FAIL (unexpected compile success) where stock passes, because
  the tree's ``ghc-jvm-frontend`` binary drops every ``+RTS ... -RTS``
  bracket at startup (``Most RTS options are disabled``, exit 1) or
  -- where an older binary predates the refusal -- ignores the cap
  and compiles. Stock ``ghc`` honors the cap (heap overflow, exit 1):
  the JVM drivers forward ``+RTS ... -RTS`` verbatim to the frontend
  (``executable_frontend_argv``), so the binary must honor them too.
  The canonical build (``nix/ghc-jvm-frontend.nix``, ``c42f0d1ff``)
  links ``-O1 -Wall -rtsopts``, but the ``demo-highlights-build``
  Makefile recipe rebuilt the same ``$(BUILD_ROOT)/frontend/bin``
  binary without ``-rtsopts`` (and without ``-Wall``) -- the tree
  binary (built 2026-11-28, after the nix fix) still refuses ``+RTS``.
  Any lane reusing such a binary silently inverts every heap-cap
  ``compile_fail`` verdict and drifts from the install-tree binary
  the validation receipt pins.

The fix (``Makefile``): the ``demo-highlights-build`` frontend GHC
invocation carries ``-O1 -Wall -rtsopts`` in lockstep with
``nix/ghc-jvm-frontend.nix`` (see Note [Frontend rebuild keeps the
-rtsopts linkage]), so routine dev rebuilds can no longer regress
the ``+RTS`` contract.

Regression leg: the recipe/nix flag lockstep (``-O1 -Wall -rtsopts``
in both, on the frontend link line specifically), the surviving
Note, and the driver-side forwarding the contract relies on.

Positive (+) legs: the fixed binary honors ``+RTS`` caps (a tiny
program under ``+RTS -M8M -RTS`` dies with heap exhaustion and no
``Most RTS options are disabled`` refusal, exactly like stock
``ghc``), plain compiles are byte-unchanged (exit 0 + JSTG emitted),
and an empty ``+RTS -RTS`` bracket is a silent no-op.

Negative (-) legs: an unterminated ``+RTS`` bracket and an unknown
RTS flag both fail closed loudly (GHC's own errors, never a silent
compile), matching stock ``ghc`` refusal behavior on the same
inputs.
"""

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
MAKEFILE = REPO / "Makefile"
NIX_FRONTEND = REPO / "nix" / "ghc-jvm-frontend.nix"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
PINNED_GHC = shutil.which("ghc")

CANON_FLAGS = ("-O1", "-Wall", "-rtsopts")

TINY_HS = "main = print (1 + 1)\n"

STALE_REFUSAL = "Most RTS options are disabled"


def _have_toolchain():
    return (FRONTEND.is_file() and os.access(FRONTEND, os.X_OK)
            and PINNED_GHC is not None)


def _frontend_libdir():
    try:
        proc = subprocess.run(
            [PINNED_GHC, "--print-libdir"], capture_output=True,
            text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return None
    libdir = proc.stdout.strip()
    return libdir or None


def _run_frontend(args, cwd, timeout_s=120):
    libdir = _frontend_libdir()
    if libdir is None:
        raise unittest.SkipTest("pinned ghc --print-libdir unavailable")
    return subprocess.run(
        [str(FRONTEND), "--ghc-libdir", libdir, *args],
        cwd=str(cwd), capture_output=True, text=True, timeout=timeout_s)


def _recipe_frontend_lines():
    # The contiguous demo-highlights-build recipe block that rebuilds
    # the frontend binary: from the FEOUTDIR assignment through the
    # -o .../ghc-jvm-frontend link line.
    text = MAKEFILE.read_text(encoding="utf-8")
    lines = text.splitlines()
    start = next(i for i, ln in enumerate(lines)
                 if 'FEOUTDIR="$(BUILD_ROOT)/frontend-obj"' in ln)
    end = next(i for i, ln in enumerate(lines[start:], start)
               if "frontend/bin/ghc-jvm-frontend" in ln)
    return lines[start:end + 1]


class FrontendRecipeParityTest(unittest.TestCase):
    """Regression legs: the recipe/nix -rtsopts lockstep."""

    def test_regression_recipe_carries_canon_flags(self):
        # Regression: the Makefile frontend link line carries the full
        # canonical triple. This is the failing-first leg: on the
        # parent commit the recipe has -O1 only, so -Wall/-rtsopts
        # are missing and the rebuilt binary drops +RTS.
        block = "\n".join(_recipe_frontend_lines())
        for flag in CANON_FLAGS:
            with self.subTest(flag=flag):
                self.assertIn(flag, block.split())

    def test_regression_nix_derivation_carries_canon_flags(self):
        # Regression: the canonical derivation the recipe mirrors
        # still carries the triple (c42f0d1ff contract); the parity
        # test above is meaningless if the reference drifts.
        text = NIX_FRONTEND.read_text(encoding="utf-8")
        for flag in CANON_FLAGS:
            with self.subTest(flag=flag):
                self.assertIn(flag, text)

    def test_regression_note_present(self):
        # Regression: the mechanical Note discipline marker naming
        # the lockstep contract survives with the recipe.
        text = MAKEFILE.read_text(encoding="utf-8")
        self.assertIn(
            "Note [Frontend rebuild keeps the -rtsopts linkage]", text)
        self.assertIn("nix/ghc-jvm-frontend.nix", text)

    def test_regression_driver_forwards_rts_brackets(self):
        # Regression: the mechanism the fix relies on -- both JVM
        # drivers forward +RTS ... -RTS verbatim to the frontend, so
        # only the binary linkage (never the driver) decides whether
        # caps are honored.
        driver = (REPO / "scripts" / "ghc_jvm.py").read_text(
            encoding="utf-8")
        self.assertIn('``+RTS ... -RTS`` brackets', driver)
        self.assertIn("extra_frontend_args", driver)


@unittest.skipUnless(_have_toolchain(),
                     "frontend +RTS legs need the built frontend and ghc")
class FrontendRtsHonoringLiveTest(unittest.TestCase):
    """Positive (+) legs: the fixed binary honors +RTS caps."""

    def test_positive_heap_cap_honored(self):
        # Positive (+): a tiny program under +RTS -M8M -RTS dies with
        # heap exhaustion -- the cap is honored, never dropped. The
        # stale binary fails this leg: it exits 1 printing
        # "Most RTS options are disabled" with no heap verdict.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "Tiny.hs").write_text(TINY_HS, encoding="utf-8")
            proc = _run_frontend(
                ["--jstg-out", "jstg", "Tiny.hs",
                 "+RTS", "-M8M", "-RTS"], root)
            combined = proc.stdout + proc.stderr
            self.assertNotEqual(proc.returncode, 0)
            self.assertNotIn(STALE_REFUSAL, combined)
            self.assertRegex(combined, r"(?i)heap (exhaust|overflow)")

    def test_positive_plain_compile_unchanged(self):
        # Positive (+): without +RTS the same program exports exactly
        # as before -- the linkage change alters no ordinary compile.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "Tiny.hs").write_text(TINY_HS, encoding="utf-8")
            proc = _run_frontend(["--jstg-out", "jstg", "Tiny.hs"], root)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            docs = sorted((root / "jstg").glob("*.jstg.json"))
            self.assertTrue(docs, "fixed frontend exported no JSTG")

    def test_positive_empty_rts_bracket_is_noop(self):
        # Positive (+) boundary: an empty +RTS -RTS bracket is a
        # silent no-op -- honoring the (empty) cap still compiles.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "Tiny.hs").write_text(TINY_HS, encoding="utf-8")
            proc = _run_frontend(
                ["--jstg-out", "jstg", "Tiny.hs", "+RTS", "-RTS"], root)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertTrue(
                sorted((root / "jstg").glob("*.jstg.json")))


@unittest.skipUnless(_have_toolchain(),
                     "frontend refusal legs need the built frontend and ghc")
class FrontendRtsRefusalLiveTest(unittest.TestCase):
    """Negative (-) legs: malformed RTS shapes fail closed loudly."""

    def test_negative_unterminated_bracket_fails_closed(self):
        # Negative (-): +RTS without -RTS consumes to end of argv
        # and GHC reports its own error -- never a silent compile.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "Tiny.hs").write_text(TINY_HS, encoding="utf-8")
            proc = _run_frontend(
                ["--jstg-out", "jstg", "Tiny.hs", "+RTS", "-M8M"], root)
            self.assertNotEqual(proc.returncode, 0)
            self.assertFalse(
                (root / "jstg").exists()
                and list((root / "jstg").glob("*.jstg.json")),
                "unterminated +RTS must not export JSTG")

    def test_negative_unknown_rts_flag_refused(self):
        # Negative (-): an unknown RTS flag is refused loudly by the
        # RTS (never silently compiled past), in parity with stock
        # ghc on the same shape.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "Tiny.hs").write_text(TINY_HS, encoding="utf-8")
            proc = _run_frontend(
                ["--jstg-out", "jstg", "Tiny.hs",
                 "+RTS", "-Q9", "-RTS"], root)
            self.assertNotEqual(proc.returncode, 0)
            self.assertRegex(
                proc.stdout + proc.stderr, r"(?i)unknown RTS option")
            stock = subprocess.run(
                [PINNED_GHC, "+RTS", "-Q9", "-RTS", "-c", "Tiny.hs"],
                cwd=str(root), capture_output=True, text=True,
                timeout=120)
            self.assertNotEqual(stock.returncode, 0)
            self.assertRegex(
                stock.stdout + stock.stderr, r"(?i)unknown RTS option")


if __name__ == "__main__":
    unittest.main()
