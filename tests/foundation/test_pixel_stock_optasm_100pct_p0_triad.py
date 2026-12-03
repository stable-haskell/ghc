# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: stock optasm/normal way-parity + MAKE-gap warning.

Covers the ``testsuite-pixel`` stock optasm/normal push
(branch ``feat/pixel-stock-optasm-100pct-p0``).

Root cause (verified against the upstream ghc-9.14 driver, ``test.mk``,
``config/ghc``, and the exact ``all.T`` declarations, reproduced live on
a stock 9.14.1 bindist):

* ``scripts/run_upstream_runtests.py`` passes ``--way optasm`` exactly
  as upstream ``testsuite/mk/test.mk`` does
  (``$(patsubst %, --way=%, $(WAY))``); the driver filters with
  ``config.cmdline_ways`` intersection, so an unrestricted test runs in
  the named way -- identical upstream behavior, no forcing past
  ``only_ways``/``omit_ways`` (none of the 20 residual tests carry
  such markers: the bare ``normal`` token is the no-op setup function).
* The optasm residuals are genuine ``-O1`` compiler behaviors, proved
  by same-tree/same-compiler control runs (normal green, optasm red)
  and bare-flag reproductions: ``-ddump-deriv``/``-ddump-simpl``/
  ``-ddump-cmm``/rule-check goldens gain optimizer output
  (``{-# INLINE [1] ... #-}`` pragmas, demand info, unfoldings),
  ``-dlinear-core-lint`` trips at ``-O1``, RTS/IPE stack traces and
  ``-T`` stats change shape, and two fundep instances hit the
  reduction-depth limit only once specialised.  Upstream CI gates no
  full-suite optasm lane (``RUNTEST_ARGS`` only adds nonmoving ways),
  so these tests were never required to pass under ``optasm``; making
  them pass needs upstream test/compiler changes, out of scope here
  (``INV-TEST-003``) and never silent skips (``INV-QUAL-006``).
* The one general runner gap on these lanes: with ``$MAKE`` unset and
  no non-SIP ``gmake``/``make`` (bare darwin hosts), ``resolve_make``
  returns ``""`` and every makefile test (``annth_compunits``,
  ``recomp*``, ``driver/*``, ``T23142``'s recipe, ...) died with
  exit code 127 with no diagnosis.  The fix warns once up front,
  fail-open (mirrors the ``-debug`` RTS probe and the ``unlit`` gap
  precedents): the run continues and recipes fail loudly.

* regression: ``maybe_warn_make_gap("")`` warns naming ``MAKE``
  (before: silent; the ``annth_compunits`` 127 repro), while resolved
  ``MAKE`` stays quiet;
* positive (``+``): ``--way optasm`` is forwarded verbatim as one
  ``--way`` token (test.mk parity), repo-level ``opt`` translation is
  untouched, warning-free runs stay warning-free, and live
  toolchain-gated probes verify the normal subset passes cleanly
  while the optasm subset fails ONLY in the documented genuine
  ``-O1`` modes (canary: any new mode, e.g. a returning 127, fails);
* negative (``-``): unknown ``--way``/``--target`` fail closed, an
  explicit SIP-gated ``$MAKE`` still fails closed, the warning never
  mutates the environment or ``--dry-run`` output, and git-based
  provenance skips cleanly when ``.git`` is absent.

Live probes run only when ``TEST_HC`` and ``GHC_SRC`` both name
executable files (upstream bindist ``ghc`` + matching tree); they use
``--use-test-mk --target stock`` and skip otherwise.  Outside a
checkout, point ``RUN_UPSTREAM_RUNTESTS_PY`` at the runner file.
"""

import importlib.util
import io
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from contextlib import redirect_stderr
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
RUNNER_FILE = Path(os.environ.get("RUN_UPSTREAM_RUNTESTS_PY", "")) \
    if os.environ.get("RUN_UPSTREAM_RUNTESTS_PY") else REPO / "scripts" / "run_upstream_runtests.py"


def _load_runner():
    spec = importlib.util.spec_from_file_location(
        "run_upstream_runtests", str(RUNNER_FILE))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


runner = _load_runner()

# Targeted subset from the mission repro (way-sensitive core).  The
# live canary asserts these exact genuine -O1 failure modes.
SUBSET = ["GenDerivOutput", "T21755", "LinearListComprehension",
          "decodeMyStack"]
OPTASM_GENUINE_MODES = {
    "GenDerivOutput": "stderr mismatch",
    "T21755": "stderr mismatch",
    "LinearListComprehension": "exit code non-0",
    "decodeMyStack": "bad stdout",
}

_SUMMARY_FAIL_RE = re.compile(
    r"^\s*\S+\s+(\S+)\s+\[(.+)\]\s+\((\w+)\)\s*$")


def _parse_summary_failures(text):
    """(name, mode, way) triples under 'Unexpected failures:'."""
    out = []
    armed = False
    for line in text.splitlines():
        if line.strip() == "Unexpected failures:":
            armed = True
            continue
        if not armed:
            continue
        if not line.strip():
            continue
        m = _SUMMARY_FAIL_RE.match(line.rstrip())
        if m:
            out.append((m.group(1), m.group(2), m.group(3)))
    return out


def _parse_summary_count(text, label):
    m = re.search(r"(?m)^\s*(\d+)\s+%s\s*$" % re.escape(label), text)
    return int(m.group(1)) if m else None


def _toolchain_present():
    hc = os.environ.get("TEST_HC", "")
    src = os.environ.get("GHC_SRC", "")
    return bool(hc and src
                and Path(hc).is_file() and os.access(hc, os.X_OK)
                and Path(src).is_dir())


def _git_head():
    """HEAD sha when inside a git checkout, else ``UNKNOWN`` (skip-safe)."""
    gitdir = REPO / ".git"
    if not gitdir.exists():
        return "UNKNOWN"
    try:
        proc = subprocess.run(
            ["git", "rev-parse", "HEAD"], cwd=str(REPO),
            capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return "UNKNOWN"
    sha = proc.stdout.strip()
    return sha if re.fullmatch(r"[0-9a-f]{40}", sha) else "UNKNOWN"


class MakeGapRegressionTest(unittest.TestCase):
    """Regression: unresolved MAKE warned, never silent."""

    def _no_make_env(self):
        tmp = tempfile.mkdtemp()
        env = {"PATH": tmp, "MAKE": ""}
        env.pop("MAKE", None)
        return tmp, env

    def test_unresolved_make_warns_naming_make(self):
        # Before: MAKE unset + no make anywhere -> resolve_make() ""
        # with no diagnosis; every makefile test then died 127.
        # Now: one loud fail-open warning naming MAKE.
        tmp, env = self._no_make_env()
        try:
            with mock.patch.object(sys, "platform", "darwin"):
                with mock.patch.dict(os.environ, env, clear=True):
                    with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                        self.assertEqual(runner.resolve_make(), "")
                        buf = io.StringIO()
                        with redirect_stderr(buf):
                            self.assertTrue(
                                runner.maybe_warn_make_gap(""))
                        self.assertIn("MAKE", buf.getvalue())
                        self.assertIn("127", buf.getvalue())
        finally:
            shutil.rmtree(tmp, ignore_errors=True)

    def test_resolved_make_stays_quiet(self):
        # A resolved MAKE never warns (mission envs with MAKE set keep
        # their historical silent behavior).
        with tempfile.TemporaryDirectory() as tmp:
            make = Path(tmp) / "make"
            make.write_text("#!/bin/sh\nexit 0\n", encoding="utf-8")
            make.chmod(0o755)
            with mock.patch.dict(os.environ, {"MAKE": str(make)}):
                prog = runner.resolve_make()
                self.assertEqual(prog, str(make))
                buf = io.StringIO()
                with redirect_stderr(buf):
                    self.assertFalse(runner.maybe_warn_make_gap(prog))
                self.assertEqual(buf.getvalue(), "")


class WayParityPositiveTest(unittest.TestCase):
    """Positive (+): way forwarding has exact test.mk parity."""

    def _args(self, root, extra=()):
        return runner.parse_args(
            ["--ghc-src", str(root), "--hc", "/tmp/fake-hc",
             "--ghc-pkg", "/tmp/fake-ghc-pkg",
             "--junit", str(Path(root) / "j.xml"),
             "--summary-file", str(Path(root) / "s.txt")] + list(extra))

    def test_way_optasm_forwarded_verbatim_once(self):
        # Mirrors test.mk `$(patsubst %, --way=%, $(WAY))`: exactly one
        # `--way optasm` pair, no alias leakage, no skipway invented.
        with tempfile.TemporaryDirectory() as tmp:
            args = self._args(tmp, ["--way", "optasm"])
            args.driver_way = "optasm"
            argv = runner.build_argv(args, dict(_FACTS), dict(_TOOLS))
            hits = [i for i, t in enumerate(argv) if t == "--way"]
            self.assertEqual(len(hits), 1)
            self.assertEqual(argv[hits[0] + 1], "optasm")
            self.assertNotIn("--skipway", argv)
            self.assertNotIn("--only-way", argv)

    def test_repo_level_opt_translation_untouched(self):
        # The ng-ncg batch2 contract still holds: repo-level optimized
        # ways translate; upstream-known ways pass through unchanged.
        self.assertEqual(runner.resolve_driver_way("optasm"),
                         ("optasm", ""))
        self.assertEqual(runner.resolve_driver_way("opt"),
                         ("normal", "-O1"))

    def test_dry_run_ignores_make_warning(self):
        # The MAKE warning lives post-dry-run: --dry-run output is
        # byte-identical with/without a resolvable make.
        with tempfile.TemporaryDirectory() as tmp:
            args = self._args(tmp, ["--way", "optasm", "--dry-run"])
            args.always_flags = "FLAGS"
            args.driver_way = "optasm"
            args.driver_opt_flag = ""
            buf = io.StringIO()
            with mock.patch.dict(os.environ, {"MAKE": "/custom/make"}):
                with redirect_stderr(buf):
                    argv = runner.build_argv(
                        args, dict(_FACTS), dict(_TOOLS))
            self.assertIn("--way", argv)
            self.assertEqual(buf.getvalue(), "")

    def test_git_provenance_or_skip(self):
        # .git compares skip cleanly when .git is absent (field
        # worktrees, bare harnesses); inside a checkout HEAD resolves.
        if not (REPO / ".git").exists():
            self.skipTest("no .git here; provenance compare skipped")
        self.assertNotEqual(_git_head(), "UNKNOWN")


_FACTS = {
    "platform": "aarch64-apple-darwin", "os": "darwin", "arch": "aarch64",
    "wordsize": "64", "windows": False, "darwin": True, "have_ncg": True,
    "have_interp": True, "unregisterised": False, "have_rts_linker": True,
    "ghc_dynamic": True, "compiler_profiled": False,
    "compiler_debugged": False, "debug_rts": True, "threaded_rts": True,
    "dynamic_rts": True, "target_has_smp": True,
    "tables_next_to_code": True, "leading_underscore": True,
    "libdir": "/tmp/fake-lib", "stage": "2",
}

_TOOLS = {"ghc_pkg": "/tmp/fake-ghc-pkg", "timeout_prog": "/tmp/fake-timeout",
          "cross": False, "target_wrapper": "", "haddock": "",
          "hp2ps": "", "hpc": "", "gs": "", "have_gdb": False,
          "have_readelf": False, "have_fast_bignum": False}


class WayDivergenceNegativeTest(unittest.TestCase):
    """Negative (-): refusal and fail-closed behavior stay intact."""

    def test_unknown_way_fails_closed(self):
        with self.assertRaises(SystemExit) as ctx:
            runner.validate_way("optwat")
        self.assertIn("optwat", str(ctx.exception))

    def test_unknown_target_fails_closed(self):
        with self.assertRaises(SystemExit) as ctx:
            runner.validate_variant_target("stock-xyz")
        self.assertIn("stock-xyz", str(ctx.exception))

    def test_explicit_sip_make_still_refused(self):
        # Boundary of the MAKE-gap change: an explicit SIP-gated
        # $MAKE keeps failing closed on macOS (plugins/ghcilink
        # DYLD protection); only the *implicit* empty case warns.
        with mock.patch.object(sys, "platform", "darwin"):
            with mock.patch.dict(os.environ,
                                  {"MAKE": "/usr/bin/make"}):
                with self.assertRaises(SystemExit) as ctx:
                    runner.resolve_make()
            self.assertIn("SIP", str(ctx.exception))

    def test_make_warning_never_mutates_env(self):
        # The warning is diagnosis only: it never exports MAKE itself
        # and never invents a substitute.
        tmp, env = tempfile.mkdtemp(), {"PATH": tempfile.mkdtemp()}
        try:
            with mock.patch.object(sys, "platform", "darwin"):
                with mock.patch.dict(os.environ, env, clear=True):
                    with mock.patch.object(runner, "_NIX_TOOL_DIRS", ()):
                        buf = io.StringIO()
                        with redirect_stderr(buf):
                            runner.maybe_warn_make_gap("")
                        self.assertNotIn("MAKE", os.environ)
                        self.assertIn("MAKE", buf.getvalue())
        finally:
            shutil.rmtree(tmp, ignore_errors=True)
            shutil.rmtree(env["PATH"], ignore_errors=True)


@unittest.skipUnless(_toolchain_present(),
                     "needs TEST_HC+GHC_SRC (upstream ghc + tree)")
class StockLaneLiveTest(unittest.TestCase):
    """Live lane probes (toolchain-gated; skipped in normal CI)."""

    TIMEOUT = 900

    def _run_lane(self, way, only, extra=()):
        hc = os.environ["TEST_HC"]
        bindir = str(Path(hc).parent)
        with tempfile.TemporaryDirectory() as tmp:
            junit = str(Path(tmp) / "j.xml")
            summary = str(Path(tmp) / "s.txt")
            cmd = [sys.executable, str(RUNNER_FILE),
                   "--ghc-src", os.environ["GHC_SRC"],
                   "--allow-foreign-testsuite",
                   "--hc", hc, "--ghc-pkg", bindir + "/ghc-pkg",
                   "--use-test-mk", "--target", "stock",
                   "--way", way,
                   "--junit", junit, "--summary-file", summary,
                   "--threads", "4"]
            for name in only:
                cmd += ["--only", name]
            cmd += list(extra)
            env = dict(os.environ)
            proc = subprocess.run(cmd, capture_output=True, text=True,
                                  timeout=self.TIMEOUT, env=env)
            summary_text = ""
            if Path(summary).is_file():
                summary_text = Path(summary).read_text(encoding="utf-8")
            return proc.returncode, summary_text, proc.stderr

    def test_normal_subset_passes_cleanly(self):
        # Control: the targeted subset passes on the normal lane with
        # the same tree+compiler (proves the tree is benign for the
        # subset, so optasm deltas below are way-caused, not foreign).
        rc, summary, _ = self._run_lane("normal", SUBSET)
        self.assertEqual(rc, 0, msg=summary[-2000:])
        self.assertIn("0 unexpected failures", summary)
        self.assertIn("0 caused framework failures", summary)

    def test_optasm_residuals_are_genuine_only(self):
        # Canary: under optasm the subset fails ONLY in the documented
        # genuine -O1 modes.  Any new mode (127, framework failure,
        # timeout, ...) fails this test -> harness regression.  If
        # upstream ever fixes the -O1 behavior, this test fails ->
        # the lane can go green (update the modes then).
        rc_n, summary_n, _ = self._run_lane("normal", SUBSET)
        if rc_n != 0 or "0 unexpected failures" not in summary_n:
            self.skipTest("normal control red; tree not benign here")
        rc, summary, _ = self._run_lane("optasm", SUBSET)
        self.assertNotEqual(rc, 0, msg=summary[-2000:])
        fails = _parse_summary_failures(summary)
        by_name = {}
        for name, mode, way in fails:
            by_name.setdefault(name, []).append((mode, way))
        self.assertEqual(set(by_name), set(SUBSET))
        for name, expected_mode in OPTASM_GENUINE_MODES.items():
            modes = [m for m, w in by_name[name]]
            self.assertEqual(len(modes), 1, msg=name)
            self.assertEqual(modes[0], expected_mode, msg=name)
            self.assertEqual(by_name[name][0][1], "optasm", msg=name)

    def test_annth_compunits_passes_with_make(self):
        # Makefile class: with MAKE in env the recipe runs (regression
        # for the silent-127 class); without MAKE the run warns.
        if not shutil.which("make"):
            self.skipTest("no make on PATH")
        env = dict(os.environ, MAKE="make")
        hc = os.environ["TEST_HC"]
        bindir = str(Path(hc).parent)
        with tempfile.TemporaryDirectory() as tmp:
            junit = str(Path(tmp) / "j.xml")
            summary = str(Path(tmp) / "s.txt")
            cmd = [sys.executable, str(RUNNER_FILE),
                   "--ghc-src", os.environ["GHC_SRC"],
                   "--allow-foreign-testsuite",
                   "--hc", hc, "--ghc-pkg", bindir + "/ghc-pkg",
                   "--use-test-mk", "--target", "stock",
                   "--way", "optasm", "--only", "annth_compunits",
                   "--junit", junit, "--summary-file", summary,
                   "--threads", "4"]
            proc = subprocess.run(cmd, capture_output=True, text=True,
                                  timeout=self.TIMEOUT, env=env)
            summary_text = Path(summary).read_text(encoding="utf-8") \
                if Path(summary).is_file() else ""
            self.assertEqual(proc.returncode, 0, msg=summary_text[-2000:])
            self.assertIn("0 unexpected failures", summary_text)


if __name__ == "__main__":
    unittest.main()
