#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: stock ``annth_compunits`` ``AnnHelper.dyn_o`` failure.

``job-1278`` (stock 9.14.1 ``normal``) and ``job-1279`` (stock 9.14.1
``optasm``) fail ``annth_compunits`` (and ``annth_make``) with::

    cannot find object file 'build_compunits/AnnHelper.dyn_o'
      while linking an interpreted expression

while solo runs pass.  Root cause, proven end to end:

* upstream ``testsuite/tests/annotations/should_compile/th/Makefile``
  compiles every recipe line with ``$(ghcThWayFlags)``, which
  ``testsuite/mk/boilerplate.mk`` derives from the make variables
  ``$(GhcDynamic)``/``$(GhcProfiled)`` (``GhcDynamic=YES`` selects
  ``-dynamic``, anything else selects ``-static``);
* ``GhcDynamic`` comes only from the generated
  ``$(TOP)/mk/ghcconfig*.mk`` (probed from ``TEST_HC --info``).
  ``scripts/run_upstream_runtests.py`` never exported it into the
  driver child env, and its serial pre-warm wrote only the
  hash-prefixed name (``<sha>_ghcconfig<sani>.mk``) while the pinned
  9.14.1 ``boilerplate.mk`` formula has no ``test_hc_hash`` component
  and ``-include``s the plain ``ghcconfig<sani>.mk`` instead;
* a make that starts with the ``mk`` missing or torn therefore runs
  the whole recipe ``-static`` (static ``.o`` + normal ``.hi``), and
  the stock bindist GHC -- itself host-dynamic (``GHC Dynamic: YES``)
  -- demands the host-way object for the normal-way TH final-link
  (``compiler/GHC/Linker/Deps.hs`` ``checkNonStdWay``), which was
  never built: the exact fatal above.  Solo runs pass because a lone
  make generates a correct ``mk`` and re-execs before the recipe.

Fix (in ``scripts/run_upstream_runtests.py``, no new flags, no
upstream ``.T``/golden/normalizer touched, no test skipped):

* :func:`th_way_make_env` exports ``GhcDynamic``/``GhcProfiled``
  (``YES``/``NO``) from the same ``TEST_HC --info`` probe facts that
  feed ``config.ghc_dynamic``; ``?=` `` never overrides an imported
  environment binding and a healthy ``mk`` agrees anyway;
* :func:`prewarm_ghc_config` additionally warms the legacy
  hash-free name (:func:`ghc_config_mk_legacy_name`) with identical
  bytes, so in-run makes find the file make actually reads up to
  date and never rebuild it racy on demand.  ``DYNAMIC_GHC_PROGRAMS``
  is not part of this contract (absent from ``testsuite/mk/`` and the
  recipe); ``TEST_HC_OPTS`` keeps traveling via the
  ``ghc_compiler_always_flags`` driver channel.

Triad map (INV-QUAL-007):

* regression: the fully-static recipe reproduces the exact job
  ``'build_compunits/AnnHelper.dyn_o'`` bytes; the pre-warm writes
  both ``mk`` names; ``th_way_make_env`` exists;
* positive (``+``): the fully-dynamic recipe passes; the env mapping
  covers dynamic/static/profiled facts; real ``make`` selects
  ``-dynamic`` from the exported env and ``-static`` without it;
* negative (``-``): missing facts fail closed (``KeyError``, never a
  silent ``-static`` default); the audit reports no finding naming
  this change; related foundation triads stay green.

Nothing here touches upstream ``.T``/goldens/normalizers
(INV-TEST-001..003): the oracles are the local ``ghc`` binary's own
diagnostics, the local ``make`` binary's own expansion, and fake-tree
pre-warm probes.
"""

from __future__ import annotations

import importlib.util
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


runner = _load("run_upstream_runtests")

# Minimal two-module variant of the upstream recipe shape: the TH
# final-link walks the identical ``checkNonStdWay`` path as the
# four-module upstream recipe, so the ``AnnHelper.dyn_o`` bytes are
# identical while the fixture stays small.
ANNTH_HELPER = """\
module AnnHelper where

valueOfHelper :: Int
valueOfHelper = 41
"""

ANNTH_MAIN = """\
{-# LANGUAGE TemplateHaskell #-}
module Main where

import AnnHelper
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (lift)

main :: IO ()
main = print ($(lift (valueOfHelper + 1)))
"""

# Job-1278/1279 failure bytes (GHC renders the quotes as U+2018/U+2019
# on UTF-8 terminals and ASCII ``'...'`` elsewhere; the object path
# and the context line are byte-stable either way).
DYN_O_PATH = "build_compunits/AnnHelper.dyn_o"
DYN_O_ERROR = "cannot find object file"
LINKING_CONTEXT = "while linking an interpreted expression"

MAKE = shutil.which("make") or shutil.which("gmake")


def _resolve_ghc():
    """Stock-capable ``ghc`` for the compiler-shape legs, else skip."""
    env_hc = os.environ.get("TEST_HC", "")
    if env_hc and Path(env_hc).is_file() and os.access(env_hc, os.X_OK):
        return env_hc
    found = shutil.which("ghc")
    if found is not None:
        return found
    if sys.platform == "darwin":
        for cand in sorted(Path("/nix/store").glob("*-ghc-9.14*/bin/ghc")):
            if os.access(str(cand), os.X_OK):
                return str(cand)
    raise unittest.SkipTest("no GHC available (set $TEST_HC)")


def _run_recipe(ghc, case, dynamic):
    """Run the upstream recipe shape; return the final-link process.

    Paths stay relative (``build_compunits``) exactly like the
    upstream recipe lines, so the loader diagnostic names the same
    relative object path the jobs reported.
    """
    build = case / "build_compunits"
    if build.is_dir():
        shutil.rmtree(str(build))
    build.mkdir(parents=True)
    (case / "AnnHelper.hs").write_text(ANNTH_HELPER, encoding="utf-8")
    (case / "Main.hs").write_text(ANNTH_MAIN, encoding="utf-8")
    dyn = ["-dynamic"] if dynamic else []
    for mod in ("AnnHelper",):
        proc = subprocess.run(
            [ghc] + dyn + ["-v0",
                           "-odir", "build_compunits",
                           "-hidir", "build_compunits",
                           "-c", mod + ".hs"],
            cwd=str(case), capture_output=True, text=True,
            timeout=300,
        )
        if proc.returncode != 0:
            return proc
    return subprocess.run(
        [ghc] + dyn + ["-v0", "-ibuild_compunits",
                       "-odir", "build_compunits",
                       "-hidir", "build_compunits",
                       "-c", "Main.hs"],
        cwd=str(case), capture_output=True, text=True,
        timeout=300,
    )


class AnnthDynORegressionTest(unittest.TestCase):
    """Regression: the job-1278/1279 failure shape, pinned byte-exact."""

    def test_regression_static_recipe_reports_exact_dyn_o_error(self):
        """A ``GhcDynamic``-less (all-static) recipe dies the job way.

        Failing-first shape: before the fix the runner left make-side
        ``GhcDynamic`` to a missing/torn on-demand ``mk``, so parallel
        runs executed exactly this recipe; the test pins the resulting
        bytes (``'build_compunits/AnnHelper.dyn_o'`` + the linking
        context) so any recurrence is recognized, not re-diagnosed.
        """
        ghc = _resolve_ghc()
        with tempfile.TemporaryDirectory(
                prefix="pixel-annth-compunits-") as tmp:
            proc = _run_recipe(ghc, Path(tmp), dynamic=False)
            combined = proc.stdout + proc.stderr
            self.assertNotEqual(proc.returncode, 0, combined)
            self.assertLess(proc.returncode, 128, combined)
            self.assertIn(DYN_O_ERROR, combined)
            self.assertIn(DYN_O_PATH, combined)
            self.assertIn(LINKING_CONTEXT, combined)

    def test_regression_th_way_make_env_exists(self):
        """The env fix exists and mirrors the probed dynamic fact."""
        self.assertEqual(
            runner.th_way_make_env(
                {"ghc_dynamic": True, "compiler_profiled": False}),
            {"GhcDynamic": "YES", "GhcProfiled": "NO"})

    def test_regression_prewarm_writes_both_mk_names(self):
        """The pre-warm covers the name make actually reads.

        Failing-first shape: before the fix only the hash-prefixed
        name was written, so the plain ``ghcconfig<sani>.mk`` the
        pinned tree ``-include``s stayed missing on every fresh
        staged top.
        """
        with tempfile.TemporaryDirectory(
                prefix="pixel-annth-prewarm-") as tmp:
            top = Path(tmp)
            (top / "ghc-config").mkdir()
            (top / "mk").mkdir()
            (top / "ghc-config" / "ghc-config.hs").write_text(
                "-- fake ghc-config source\n", encoding="utf-8")
            fake = top / "ghc"
            fake.write_text(
                "#!/bin/sh\n"
                "prev=\"\"\n"
                "for a in \"$@\"; do\n"
                "  if [ \"$prev\" = \"-o\" ]; then\n"
                "    printf '#!/bin/sh\\necho \"GhcDynamic=YES\"\\n' > \"$a\"\n"
                "    chmod +x \"$a\"\n"
                "  fi\n"
                "  prev=\"$a\"\n"
                "done\n"
                "exit 0\n", encoding="utf-8")
            fake.chmod(0o755)
            env = dict(os.environ, TEST_HC=str(fake),
                       EXTRA_HC_OPTS="",
                       PATH=os.environ.get("PATH", ""))
            self.assertTrue(runner.prewarm_ghc_config(top, str(fake), env))
            hashed = top / "mk" / runner.ghc_config_mk_name(
                str(fake), env["PATH"])
            legacy = top / "mk" / runner.ghc_config_mk_legacy_name(str(fake))
            self.assertNotEqual(hashed.name, legacy.name)
            self.assertTrue(hashed.is_file())
            self.assertTrue(legacy.is_file())
            self.assertEqual(hashed.read_bytes(), legacy.read_bytes())


class AnnthDynOPositiveTest(unittest.TestCase):
    """Positive: complete dynamic inputs behave the oracle way."""

    def test_positive_dynamic_recipe_passes(self):
        """With ``-dynamic`` everywhere the TH link succeeds (exit 0)."""
        ghc = _resolve_ghc()
        with tempfile.TemporaryDirectory(
                prefix="pixel-annth-compunits-") as tmp:
            proc = _run_recipe(ghc, Path(tmp), dynamic=True)
            combined = proc.stdout + proc.stderr
            self.assertEqual(proc.returncode, 0, combined)

    def test_positive_th_way_env_covers_fact_shapes(self):
        """Static and profiled facts map to the exact mk spellings."""
        self.assertEqual(
            runner.th_way_make_env(
                {"ghc_dynamic": False, "compiler_profiled": False}),
            {"GhcDynamic": "NO", "GhcProfiled": "NO"})
        self.assertEqual(
            runner.th_way_make_env(
                {"ghc_dynamic": True, "compiler_profiled": True}),
            {"GhcDynamic": "YES", "GhcProfiled": "YES"})

    @unittest.skipUnless(MAKE, "needs make for the expansion oracle")
    def test_positive_make_selects_th_way_from_env(self):
        """Real ``make`` honors the exported env; unset means static.

        Replicates the upstream ``boilerplate.mk`` branch shape
        (``?=` `` + ``GhcDynamic`` gate): with the runner's export the
        recipe selects ``-dynamic`` even when no ``mk`` was included;
        without it the recipe silently falls to ``-static`` -- the
        exact pre-fix behavior.
        """
        mini = ("ghcThWayFlags ?= -static\n"
                "ifeq \"$(GhcDynamic)\" \"YES\"\n"
                "ghcThWayFlags = -dynamic\n"
                "endif\n"
                ".PHONY: print-flags\n"
                "print-flags:\n"
                "\t@echo '$(ghcThWayFlags)'\n")
        with tempfile.TemporaryDirectory(prefix="pixel-annth-make-") as tmp:
            mk = Path(tmp) / "mini.mk"
            mk.write_text(mini, encoding="utf-8")
            fixed = dict(os.environ, GhcDynamic="YES", GhcProfiled="NO")
            proc = subprocess.run(
                [MAKE, "-s", "-f", str(mk), "print-flags"],
                cwd=tmp, env=fixed, capture_output=True, text=True,
                timeout=120, check=False)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout.strip(), "-dynamic")
            bare = dict(os.environ)
            bare.pop("GhcDynamic", None)
            bare.pop("GhcProfiled", None)
            proc = subprocess.run(
                [MAKE, "-s", "-f", str(mk), "print-flags"],
                cwd=tmp, env=bare, capture_output=True, text=True,
                timeout=120, check=False)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout.strip(), "-static")


class AnnthDynONegativeTest(unittest.TestCase):
    """Negative: hostile inputs fail closed, never silently static."""

    def test_negative_missing_facts_fail_closed(self):
        """Absent probe facts refuse loudly (no silent ``-static``)."""
        with self.assertRaises(KeyError):
            runner.th_way_make_env({})
        with self.assertRaises(KeyError):
            runner.th_way_make_env({"ghc_dynamic": True})

    def test_negative_static_failure_is_loud_and_bounded(self):
        """The static-shape failure is a clean exit-1, never a hang."""
        ghc = _resolve_ghc()
        with tempfile.TemporaryDirectory(
                prefix="pixel-annth-compunits-") as tmp:
            proc = _run_recipe(ghc, Path(tmp), dynamic=False)
            self.assertEqual(proc.returncode, 1,
                             proc.stdout + proc.stderr)

    def test_negative_audit_names_nothing_from_this_change(self):
        """``audit_flag_sprawl --check`` reports no finding for this fix.

        The global audit is red for pre-existing registry drift (stale
        entries owned elsewhere); this leg only requires that none of
        its findings name this change, pinning the zero-new-flags
        contract without re-litigating unrelated drift.
        """
        proc = subprocess.run(
            [sys.executable, str(SCRIPTS / "audit_flag_sprawl.py"),
             "--check"],
            cwd=str(REPO), capture_output=True, text=True,
            timeout=300, check=False)
        combined = proc.stdout + proc.stderr
        for token in ("GhcDynamic", "GhcProfiled", "th_way_make_env",
                      "annth_compunits", "ghc_config_mk_legacy_name"):
            self.assertNotIn(token, combined)

    def test_negative_no_new_runner_flags(self):
        """The fix adds no CLI surface: no ``GhcDynamic`` flag exists."""
        import argparse
        seen = set()
        real_add = argparse.ArgumentParser.add_argument

        def spy(self, *args, **kwargs):
            for arg in args:
                if isinstance(arg, str) and arg.startswith("-"):
                    seen.add(arg)
            return real_add(self, *args, **kwargs)

        argparse.ArgumentParser.add_argument = spy
        try:
            runner.parse_args([])
        except SystemExit:
            pass
        finally:
            argparse.ArgumentParser.add_argument = real_add
        for token in ("--ghc-dynamic", "--ghcprofiled", "--ghc-profiled",
                      "--dynamic-ghc-programs", "--th-way"):
            self.assertNotIn(token, seen)


def _run_related_triad(filename):
    """Run a sibling foundation triad file; return its returncode."""
    proc = subprocess.run(
        [sys.executable, str(REPO / "tests" / "foundation" / filename)],
        cwd=str(REPO), capture_output=True, text=True,
        timeout=1200, check=False)
    return proc


class AnnthRelatedTriadsTest(unittest.TestCase):
    """The neighboring triads that own adjacent shapes stay green."""

    def test_related_stock_3_prewarm_triad_stays_green(self):
        """Serial-pre-warm triad (hashed-name oracle) still passes."""
        proc = _run_related_triad(
            "test_pixel_stock_3_residuals_p0_triad.py")
        self.assertEqual(
            proc.returncode, 0,
            (proc.stdout + proc.stderr)[-2000:])

    def test_related_t23142_annth_shape_triad_stays_green(self):
        """SIGHUP + missing-object + debug-RTS triad still passes."""
        proc = _run_related_triad(
            "test_pixel_t23142_process009_triad.py")
        self.assertEqual(
            proc.returncode, 0,
            (proc.stdout + proc.stderr)[-2000:])


if __name__ == "__main__":
    unittest.main()
