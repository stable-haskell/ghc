#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: interpreter-debug capability probe for T23142-class tests.

Defect: ``T23142`` (``testsuite/tests/rts/T23142.run``) failed the
graded ``stock`` runs with ``[bad exit code (2)] (normal)`` (and the
same signature under ``optasm``) while passing locally.  Root cause is
*not* staging, tools, ``PATH``, or sandboxing: the recipe runs
``"<TEST_HC>" ... --run ... +RTS -Di -RTS``, and ``-D`` RTS flags are
``DEBUG_BUILD_ONLY`` (see ``rts/RtsFlags.c``), so a TEST_HC binary
that embeds a non-debug RTS refuses them with ``the flag -Di requires
the program to be built with -debug`` (recipe rc 1, make Error 1,
driver exit 2).  In-tree builds link a DEBUG RTS into the ``ghc``
binary; release bindists (stock 9.14.1) do not -- while the harness's
``config.debug_rts`` (probed from ``<hc> --info`` ``RTS ways``) only
proves the debug RTS *libraries* exist, never that the compiler
binary itself accepts ``-D`` flags.  The fix adds
:func:`compiler_binary_has_debug_rts` (see Note [Interpreter-debug
capability probe] in ``scripts/run_upstream_runtests.py``): one
bounded, fail-open ``--run`` probe up front plus a loud actionable
warning naming the binary, instead of an opaque per-test exit-2.

* regression: a non-debug TEST_HC is detected (the exact job-0916
  refusal shape), failing-first before the fix (no such probe
  existed);
* positive (``+``): valid boundary corpus -- debug-capable binaries
  (fake and real) are accepted, the full T23142 recipe passes with a
  debug TEST_HC, multi-token commands stay scoped out, probe bounds
  hold, and tree ``.git`` compares are skipped when ``.git`` is
  absent;
* negative (``-``): missing, non-executable, crashing, or hanging
  compilers fail open deterministically (``False``, never raise,
  bounded wall time, no stray output).

Nothing here touches upstream ``.T``/goldens/normalizers
(INV-TEST-001..003) or benchmark kernels (INV-TEST-004): the oracles
are fake-compiler scripts plus the two real store binaries when
present, never the real driver or a real test name branch.
"""

from __future__ import annotations

import importlib.util
import os
import shutil
import stat
import subprocess
import sys
import tempfile
import time
import unittest
from contextlib import redirect_stderr
from io import StringIO
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


runner = _load("run_upstream_runtests")

# Store binaries corroborating the probe against reality (both pinned
# by artifacts/native-ghc/manifest.json and the local nixpkgs
# bindist); every use is guarded by skipUnless, so the triad stays
# green where the store paths are absent.
REAL_DEBUG_HC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)
REAL_NODEBUG_HC = (
    "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
)
REAL_TREE = "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"


def _has_real_debug_hc():
    return os.path.isfile(REAL_DEBUG_HC) and os.access(REAL_DEBUG_HC, os.X_OK)


def _has_real_nodebug_hc():
    return os.path.isfile(REAL_NODEBUG_HC) and os.access(REAL_NODEBUG_HC, os.X_OK)


def _has_real_t23142():
    return os.path.isfile(os.path.join(REAL_TREE, "testsuite", "tests",
                                       "rts", "T23142.hs"))


# Fake TEST_HC scripts: a debug-capable binary answers the -Ds probe
# with the marker on stdout (rc 0); a non-debug binary mirrors the
# real refusal shape (marker on stderr, rc 1).
FAKE_DEBUG_GHC = """\
#!/bin/sh
for a in "$@"; do
  if [ "$a" = "-Ds" ]; then
    echo "jvm-ghc-interp-debug-probe-ok"
    exit 0
  fi
done
exit 0
"""

FAKE_NODEBUG_GHC = """\
#!/bin/sh
echo "fake-ghc: the flag -Ds requires the program to be built with -debug" >&2
exit 1
"""

FAKE_CRASH_GHC = """\
#!/bin/sh
exit 3
"""

FAKE_HANG_GHC = """\
#!/bin/sh
exec sleep 30
"""


def _write_exe(path: Path, body: str) -> None:
    path.write_text(body, encoding="utf-8")
    path.chmod(0o755)


class ProbeRegressionTest(unittest.TestCase):
    """Regression: the non-debug refusal is detected, not opaque."""

    def test_probe_exists(self):
        # Failing-first shape: before the fix no such probe existed
        # (AttributeError); after the fix it classifies binaries.
        self.assertTrue(callable(runner.compiler_binary_has_debug_rts))

    def test_nondebug_refusal_detected(self):
        # The exact job-0916/0908 shape at probe level: a binary that
        # refuses -D sessions reports False (the caller warns loudly
        # instead of leaving an opaque [bad exit code (2)]).
        with tempfile.TemporaryDirectory() as tmp:
            fake = Path(tmp) / "ghc-nodebug"
            _write_exe(fake, FAKE_NODEBUG_GHC)
            err = StringIO()
            with redirect_stderr(err):
                self.assertFalse(runner.compiler_binary_has_debug_rts(str(fake)))
            self.assertEqual(err.getvalue(), "")

    @unittest.skipUnless(_has_real_nodebug_hc(),
                         "needs the stock 9.14.1 bindist compiler")
    def test_real_nondebug_bindist_refuses(self):
        # Authentic failure: stock 9.14.1's ghc binary embeds a
        # non-debug RTS, so the probe refuses it (this is why T23142
        # failed [bad exit code (2)] in the graded stock runs).
        self.assertFalse(runner.compiler_binary_has_debug_rts(REAL_NODEBUG_HC))

    @unittest.skipUnless(_has_real_nodebug_hc() and _has_real_t23142(),
                         "needs the stock 9.14.1 compiler and tree")
    def test_real_t23142_recipe_fails_with_nondebug_hc(self):
        # End-to-end reproducer of the graded failure: the verbatim
        # T23142 recipe line fails (rc 1) with the -debug refusal, so
        # the recipe's greps find nothing and make exits 2.
        with tempfile.TemporaryDirectory() as tmp:
            shutil.copy(os.path.join(REAL_TREE, "testsuite", "tests",
                                     "rts", "T23142.hs"), tmp)
            log = os.path.join(tmp, "T23142.log")
            with open(log, "w", encoding="utf-8") as handle:
                proc = subprocess.run(
                    [REAL_NODEBUG_HC, "--run", "-ignore-dot-ghci",
                     "T23142.hs", "+RTS", "-Di", "-RTS"],
                    cwd=tmp, stdout=subprocess.DEVNULL, stderr=handle,
                    timeout=300, check=False)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("requires the program to be built with -debug",
                          Path(log).read_text(encoding="utf-8"))

    def test_note_anchor(self):
        # The fix is documented under the Note exactly once, with a
        # See-reference at the call site (INV-QUAL-004).
        body = (SCRIPTS / "run_upstream_runtests.py").read_text(encoding="utf-8")
        title = "Interpreter-debug capability probe"
        self.assertEqual(body.count("Note [%s]" % title), 2)
        self.assertIn("See Note [%s]" % title, body)


class ProbePositiveTest(unittest.TestCase):
    """Positive (+): valid boundary corpus the probe accepts or scopes."""

    def test_debug_binary_accepted(self):
        # A debug-linked TEST_HC (what in-tree builds produce) passes
        # the probe silently.
        with tempfile.TemporaryDirectory() as tmp:
            fake = Path(tmp) / "ghc-debug"
            _write_exe(fake, FAKE_DEBUG_GHC)
            err = StringIO()
            with redirect_stderr(err):
                self.assertTrue(runner.compiler_binary_has_debug_rts(str(fake)))
            self.assertEqual(err.getvalue(), "")

    @unittest.skipUnless(_has_real_debug_hc(),
                         "needs the debug-linked oracle compiler")
    def test_real_debug_compiler_accepted(self):
        # Real-corpus boundary: the oracle ghc binary (in-tree-style
        # DEBUG RTS linkage) is accepted.
        self.assertTrue(runner.compiler_binary_has_debug_rts(REAL_DEBUG_HC))

    @unittest.skipUnless(_has_real_debug_hc() and _has_real_t23142(),
                         "needs the debug-linked compiler and tree")
    def test_real_t23142_recipe_passes_with_debug_hc(self):
        # Real-corpus positive: the verbatim T23142 recipe (ghc --run
        # with -Di plus the five Makefile greps) passes end to end
        # with a debug-capable TEST_HC -- the "T23142 PASSES" receipt.
        with tempfile.TemporaryDirectory() as tmp:
            shutil.copy(os.path.join(REAL_TREE, "testsuite", "tests",
                                     "rts", "T23142.hs"), tmp)
            log = os.path.join(tmp, "T23142.log")
            with open(log, "w", encoding="utf-8") as handle:
                proc = subprocess.run(
                    [REAL_DEBUG_HC, "--run", "-ignore-dot-ghci",
                     "T23142.hs", "+RTS", "-Di", "-RTS"],
                    cwd=tmp, stdout=subprocess.DEVNULL, stderr=handle,
                    timeout=300, check=False)
            self.assertEqual(proc.returncode, 0)
            for frame in ("ATOMICALLY_FRAME", "CATCH_RETRY_FRAME",
                          "CATCH_STM_FRAME", "MUT_ARR_PTRS_FROZEN_DIRTY",
                          "SMALL_MUT_ARR_PTRS_FROZEN_DIRTY"):
                out = subprocess.run(
                    ["grep", "-m1", "-c", frame, log],
                    cwd=tmp, capture_output=True, text=True,
                    timeout=120, check=False)
                self.assertEqual(out.returncode, 0)
                self.assertEqual(out.stdout.strip(), "1")

    def test_multitoken_command_scoped_out_silently(self):
        # Boundary: jar-adapter style commands (and spaced paths) are
        # out of scope -- silent False, nothing executed.
        err = StringIO()
        with redirect_stderr(err):
            self.assertFalse(runner.compiler_binary_has_debug_rts(
                "python -B /path/to/adapter.py"))
        self.assertEqual(err.getvalue(), "")

    def test_timeout_bound_is_sane(self):
        self.assertIsInstance(runner.INTERP_DEBUG_PROBE_TIMEOUT, int)
        self.assertGreater(runner.INTERP_DEBUG_PROBE_TIMEOUT, 0)
        self.assertLessEqual(runner.INTERP_DEBUG_PROBE_TIMEOUT, 600)

    def test_git_compare_skipped_without_git(self):
        # .git compares are skipped when .git is absent: a bare
        # checkout reports no commit instead of inventing one.
        with tempfile.TemporaryDirectory() as tmp:
            self.assertEqual(runner.tree_head_commit(tmp), "")

    def test_git_compare_when_git_present(self):
        # When a real .git directory is present the recorded commit
        # matches git itself; otherwise this compare is skipped.
        gitdir = REPO / ".git"
        if not gitdir.is_dir():
            self.skipTest("no .git directory present")
        head = (gitdir / "HEAD").read_text(encoding="utf-8").strip()
        if head.startswith("ref:"):
            ref = (gitdir / head[4:].strip()).read_text(
                encoding="utf-8").strip()
            want = ref.split()[0]
        else:
            want = head.split()[0]
        self.assertEqual(runner.tree_head_commit(str(REPO)), want)


class ProbeNegativeTest(unittest.TestCase):
    """Negative (-): broken compilers fail open, never raise, bounded."""

    def test_missing_and_non_executable_compilers_refuse(self):
        with tempfile.TemporaryDirectory() as tmp:
            dumb = Path(tmp) / "not-executable"
            dumb.write_text("x", encoding="utf-8")
            for bad in (os.path.join(tmp, "no-such-file"), str(dumb),
                        "", None):
                with self.subTest(bad=bad):
                    err = StringIO()
                    with redirect_stderr(err):
                        self.assertFalse(
                            runner.compiler_binary_has_debug_rts(bad))
                    self.assertEqual(err.getvalue(), "")

    def test_crashing_compiler_fails_open(self):
        # A deterministically broken toolchain reports False (the
        # caller warns) -- never raises, so its tests still fail
        # loudly as before.
        with tempfile.TemporaryDirectory() as tmp:
            fake = Path(tmp) / "ghc-crash"
            _write_exe(fake, FAKE_CRASH_GHC)
            err = StringIO()
            with redirect_stderr(err):
                self.assertFalse(runner.compiler_binary_has_debug_rts(str(fake)))
            self.assertEqual(err.getvalue(), "")

    def test_hanging_compiler_is_bounded(self):
        # An adversarial hang cannot stall the harness: the probe
        # honors its timeout and reports False promptly.
        with tempfile.TemporaryDirectory() as tmp:
            fake = Path(tmp) / "ghc-hang"
            _write_exe(fake, FAKE_HANG_GHC)
            start = time.monotonic()
            err = StringIO()
            with redirect_stderr(err):
                self.assertFalse(runner.compiler_binary_has_debug_rts(
                    str(fake), timeout=2))
            elapsed = time.monotonic() - start
            self.assertEqual(err.getvalue(), "")
            self.assertLess(elapsed, 30)


if __name__ == "__main__":
    unittest.main()
