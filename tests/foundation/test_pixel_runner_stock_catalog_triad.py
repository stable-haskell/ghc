# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: stock clock-skew, libraries discovery, stable-ghc paths.

Covers the P0 slice in ``scripts/run_upstream_runtests.py``,
``scripts/testsuite_pixel_matrix.py`` and
``docs/testing/testsuite-catalog.json``:

* regression: a future-dated staged copy forces spurious ``make``
  rebuilds (the GNU make ``Clock skew detected`` class behind
  ``fat005``/``fat006``/``fat006a``) until
  :func:`clamp_staged_mtimes` restores a consistent past; the old
  ``--rootdir`` default (``testsuite/tests`` only) silently dropped
  every ``libraries/*/tests`` suite; a ``stock-stable-ghc``
  ``HasCallStack`` golden carrying the Hadrian
  ``libraries/ghc-internal/src/GHC/Internal/`` prefix mismatches the
  Cabal-built compiler's ``src/GHC/Internal/`` output until
  :func:`normalize_stock_stable_ghc_expectations` rewrites it; a
  hostile ``GHC_PACKAGE_PATH``/``GHC_ENVIRONMENT`` leaks a foreign
  package db into makefile recipes (the ``annth_compunits``-class
  exit-2 family) until :func:`scrub_hostile_package_env` removes it,
  and the on-demand ``ghc-config`` build races parallel makefile
  tests until :func:`prewarm_ghc_config` warms it serially.
  (``T23142`` proper -- a non-debug stock bindist refusing ``-Di``
  sessions -- stays covered by
  ``test_pixel_stock_t23142_optasm_p0_triad`` and is referenced, not
  duplicated, here.)
* positive (``+``): the default discovery includes ``testsuite/tests``
  plus every sorted present ``libraries/*/tests`` dir; staged mirrors
  are writable, mtime-clamped and symlink-preserving; the normalizer
  rewrites exactly the path prefix (symbols, lines and modules
  intact); the committed catalog already covers the whole pinned
  population (10820 tests incl. all 310 ``libraries/...`` tests, after
  the additive libraries/array+stm revision) and
  ``reconcile-catalog`` re-stamps purely additive revisions
  verdict-verbatim.
* negative (``-``): other targets never rewrite; non-prefix stderr
  diffs still fail; out-of-tree/missing ``--rootdir`` entries pass
  through or fail closed in the driver (never invented); non-additive
  catalog revisions (removals, oracle-key changes, wrong baseline
  sha) are refused deterministically.
"""

import importlib.util
import json
import os
import shutil
import stat
import subprocess
import sys
import tempfile
import time
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


runner = _load("run_upstream_runtests")
tpm = _load("testsuite_pixel_matrix")
tparser = _load("testsuite_t_parser")

CATALOG = json.loads(
    (REPO / "docs" / "testing" / "testsuite-catalog.json").read_text(
        encoding="utf-8"))
BY_ID = {t["id"]: t for t in CATALOG["tests"]}

HAVE_MAKE = shutil.which("make") is not None


def _make_fake_ghc_src(tmp, libraries=(), with_testsuite=True):
    """Build a minimal fake ``--ghc-src`` tree under *tmp*."""
    src = Path(tmp) / "ghc-src"
    if with_testsuite:
        tests = src / "testsuite" / "tests"
        tests.mkdir(parents=True)
        (tests / "all.T").write_text("test('arith001', normal, compile, [''])\n",
                                     encoding="utf-8")
        (src / "testsuite" / "driver").mkdir(parents=True)
        (src / "testsuite" / "driver" / "runtests.py").write_text(
            "# fake driver\n", encoding="utf-8")
        (src / "testsuite" / "config").mkdir(parents=True)
        (src / "testsuite" / "config" / "ghc").write_text(
            "# fake config\n", encoding="utf-8")
    for lib in libraries:
        d = src / "libraries" / lib / "tests"
        d.mkdir(parents=True)
        (d / "all.T").write_text("test('LibTest001', normal, compile, [''])\n",
                                 encoding="utf-8")
    return src


def _make_readonly_tree(base):
    """Make *base* read-only like a ``/nix/store`` checkout (owner)."""
    for dirpath, dirnames, filenames in os.walk(base):
        for name in dirnames + filenames:
            p = os.path.join(dirpath, name)
            if not os.path.islink(p):
                os.chmod(p, os.stat(p).st_mode & ~(
                    stat.S_IWUSR | stat.S_IWGRP | stat.S_IWOTH))
    os.chmod(base, os.stat(base).st_mode & ~(
        stat.S_IWUSR | stat.S_IWGRP | stat.S_IWOTH))


class ClockSkewRegressionTest(unittest.TestCase):
    """Future-dated staged copies break make; clamping restores health."""

    def _skewed_workdir(self, tmp):
        work = Path(tmp) / "work"
        work.mkdir()
        (work / "Makefile").write_text("out: in.txt\n\tcp in.txt out\n",
                                       encoding="utf-8")
        (work / "in.txt").write_text("hi\n", encoding="utf-8")
        future = time.time() + 7200
        os.utime(work / "in.txt", (future, future))
        return work

    @unittest.skipUnless(HAVE_MAKE, "needs make")
    def test_future_mtime_forces_spurious_rebuild(self):
        """Regression: future mtimes rebuild forever (the skew class)."""
        with tempfile.TemporaryDirectory() as tmp:
            work = self._skewed_workdir(tmp)
            self.assertGreater(os.stat(work / "in.txt").st_mtime, time.time())
            first = subprocess.run(["make"], cwd=str(work),
                                   capture_output=True, text=True)
            self.assertEqual(first.returncode, 0)
            second = subprocess.run(["make"], cwd=str(work),
                                    capture_output=True, text=True)
            # A healthy tree is a no-op the second time; a skewed tree
            # rebuilds spuriously (GNU make >= 4 additionally warns
            # "Clock skew detected" here).
            self.assertNotIn("up to date", second.stdout,
                             "future mtime must force a spurious rebuild")

    def test_clamp_restores_consistent_past(self):
        """Positive: clamp pulls every future mtime back to now."""
        with tempfile.TemporaryDirectory() as tmp:
            work = self._skewed_workdir(tmp)
            (work / "sub").mkdir()
            (work / "sub" / "old.txt").write_text("old\n", encoding="utf-8")
            past = time.time() - 100
            os.utime(work / "sub" / "old.txt", (past, past))
            before_old = os.stat(work / "sub" / "old.txt").st_mtime
            clamped, errors = runner.clamp_staged_mtimes(str(work))
            self.assertEqual(errors, 0)
            self.assertGreaterEqual(clamped, 1)
            now = time.time()
            for dirpath, dirnames, filenames in os.walk(work):
                for name in dirnames + filenames:
                    p = os.path.join(dirpath, name)
                    if not os.path.islink(p):
                        self.assertLessEqual(os.stat(p).st_mtime, now)
            # Past files keep their relative order (ghc-config freshness).
            self.assertEqual(os.stat(work / "sub" / "old.txt").st_mtime,
                             before_old)

    @unittest.skipUnless(HAVE_MAKE, "needs make")
    def test_clamped_tree_is_up_to_date(self):
        """Positive: after clamping, the second make is a no-op."""
        with tempfile.TemporaryDirectory() as tmp:
            work = self._skewed_workdir(tmp)
            runner.clamp_staged_mtimes(str(work))
            build = subprocess.run(["make"], cwd=str(work),
                                   capture_output=True, text=True)
            self.assertEqual(build.returncode, 0)
            again = subprocess.run(["make"], cwd=str(work),
                                   capture_output=True, text=True)
            self.assertIn("up to date", again.stdout)

    def test_clamp_never_follows_symlinks(self):
        """Negative: symlinks are skipped, never retargeted."""
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp) / "work"
            work.mkdir()
            outside = Path(tmp) / "outside.txt"
            outside.write_text("x\n", encoding="utf-8")
            future = time.time() + 7200
            os.utime(outside, (future, future))
            os.symlink(str(outside), work / "link.txt")
            real = work / "real.txt"
            real.write_text("y\n", encoding="utf-8")
            os.utime(real, (future, future))
            clamped, errors = runner.clamp_staged_mtimes(str(work))
            self.assertEqual(errors, 0)
            self.assertTrue(os.path.islink(work / "link.txt"))
            # The link target outside the staged tree keeps its mtime.
            self.assertGreater(os.stat(outside).st_mtime, time.time())
            self.assertLessEqual(os.stat(real).st_mtime, time.time())

    def test_clamp_reports_unclampable_fail_open(self):
        """Negative: sticky timestamps warn and continue, never raise."""
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp) / "work"
            work.mkdir()
            (work / "a.txt").write_text("a\n", encoding="utf-8")
            with mock.patch.object(runner.os, "utime",
                                   side_effect=OSError("read-only store")):
                with mock.patch.object(runner.os, "stat",
                                       return_value=mock.Mock(
                                           st_mtime=time.time() + 9999)):
                    clamped, errors = runner.clamp_staged_mtimes(str(work))
            self.assertEqual(clamped, 0)
            self.assertGreater(errors, 0)

    def test_stage_writable_top_clamps_future_store(self):
        """Positive: staging a future-dated read-only top clamps it."""
        with tempfile.TemporaryDirectory() as tmp:
            src = _make_fake_ghc_src(tmp)
            future = time.time() + 7200
            for dirpath, _d, filenames in os.walk(src / "testsuite"):
                for name in filenames:
                    p = os.path.join(dirpath, name)
                    os.utime(p, (future, future))
            _make_readonly_tree(str(src / "testsuite"))
            staged = runner.stage_writable_top(str(src), None)
            self.assertIsNotNone(staged)
            now = time.time()
            worst = max(
                os.stat(os.path.join(dirpath, name)).st_mtime
                for dirpath, _d, filenames in os.walk(staged)
                for name in filenames
                if not os.path.islink(os.path.join(dirpath, name)))
            self.assertLessEqual(worst, now)


class LibrariesDiscoveryRegressionTest(unittest.TestCase):
    """The default ``--rootdir`` selection covers library suites."""

    def test_old_default_missed_libraries(self):
        """Regression: testsuite/tests-only misses libraries/*/tests."""
        with tempfile.TemporaryDirectory() as tmp:
            src = _make_fake_ghc_src(tmp, libraries=("base", "ghc-heap"))
            old_default = [str(src / "testsuite" / "tests")]
            self.assertNotIn(str(src / "libraries" / "base" / "tests"),
                             old_default)
            self.assertTrue(
                (src / "libraries" / "base" / "tests" / "all.T").is_file())

    def test_discover_default_rootdirs_includes_libraries(self):
        """Positive: testsuite/tests + sorted present libraries suites."""
        with tempfile.TemporaryDirectory() as tmp:
            src = _make_fake_ghc_src(
                tmp, libraries=("ghc-heap", "base", "template-haskell"))
            (src / "libraries" / "doc").mkdir(parents=True)
            got = runner.discover_default_rootdirs(str(src))
            self.assertEqual(got, [
                str(src / "testsuite" / "tests"),
                str(src / "libraries" / "base" / "tests"),
                str(src / "libraries" / "ghc-heap" / "tests"),
                str(src / "libraries" / "template-haskell" / "tests"),
            ])

    def test_discover_without_libraries_dir(self):
        """Positive: a testsuite-only checkout keeps the single default."""
        with tempfile.TemporaryDirectory() as tmp:
            src = _make_fake_ghc_src(tmp)
            self.assertEqual(runner.discover_default_rootdirs(str(src)),
                             [str(src / "testsuite" / "tests")])

    def test_redirect_maps_libraries_under_staged_root(self):
        """Positive: in-tree libraries entries redirect beside the copy."""
        with tempfile.TemporaryDirectory() as tmp:
            src = _make_fake_ghc_src(tmp, libraries=("base",))
            top = src / "testsuite"
            staged = str(Path(tmp) / "staged" / "testsuite")
            got = runner._redirect_rootdirs_into_staged(
                None, str(src), str(top), staged)
            self.assertEqual(got[0], os.path.join(staged, "tests"))
            self.assertEqual(
                got[1:],
                [os.path.normpath(os.path.join(
                    str(Path(tmp) / "staged"),
                    os.path.join("libraries", "base", "tests")))])

    def test_redirect_keeps_explicit_and_out_of_tree(self):
        """Positive/negative: explicit in-tree remaps, foreign passes."""
        with tempfile.TemporaryDirectory() as tmp:
            src = _make_fake_ghc_src(tmp, libraries=("base",))
            top = src / "testsuite"
            staged = str(Path(tmp) / "staged" / "testsuite")
            foreign = os.path.join(tmp, "elsewhere")
            os.makedirs(foreign)
            got = runner._redirect_rootdirs_into_staged(
                [str(src / "testsuite" / "tests"), foreign],
                str(src), str(top), staged)
            self.assertEqual(got[0], os.path.join(staged, "tests"))
            self.assertEqual(got[1], foreign)

    def test_missing_rootdir_fails_closed_downstream(self):
        """Negative: a missing explicit rootdir is never invented."""
        with tempfile.TemporaryDirectory() as tmp:
            src = _make_fake_ghc_src(tmp)
            top = src / "testsuite"
            staged = str(Path(tmp) / "staged" / "testsuite")
            missing = str(src / "libraries" / "nope" / "tests")
            mirrored = runner.mirror_library_tests_into_staged(
                str(src), staged, [missing])
            self.assertEqual(mirrored, [])
            got = runner._redirect_rootdirs_into_staged(
                [missing], str(src), str(top), staged)
            # Redirected lexically under the staged root (never
            # fabricated): the upstream driver fails closed on the
            # missing directory itself.
            self.assertEqual(got, [os.path.normpath(os.path.join(
                str(Path(tmp) / "staged"),
                os.path.join("libraries", "nope", "tests")))])
            self.assertFalse(os.path.exists(got[0]))

    def test_mirror_creates_writable_clamped_copies(self):
        """Positive: mirrors are writable, clamped, symlink-preserving."""
        with tempfile.TemporaryDirectory() as tmp:
            src = _make_fake_ghc_src(tmp, libraries=("base",))
            lib_tests = src / "libraries" / "base" / "tests"
            (lib_tests / "run.sh").write_text("#!/bin/sh\n",
                                              encoding="utf-8")
            os.chmod(lib_tests / "run.sh", 0o555)
            future = time.time() + 7200
            os.utime(lib_tests / "all.T", (future, future))
            os.symlink(str(lib_tests / "all.T"), lib_tests / "link.T")
            _make_readonly_tree(str(src / "libraries"))
            staged = str(Path(tmp) / "staged" / "testsuite")
            os.makedirs(staged)
            mirrored = runner.mirror_library_tests_into_staged(
                str(src), staged, [str(lib_tests)])
            self.assertEqual(len(mirrored), 1)
            dest = Path(mirrored[0])
            self.assertTrue((dest / "all.T").is_file())
            self.assertTrue(os.access(dest / "all.T", os.W_OK))
            self.assertLessEqual(
                os.stat(dest / "all.T").st_mtime, time.time())
            self.assertTrue(os.path.islink(dest / "link.T"))
            # Per-test ``*.run`` directories land in writable children
            # of the mirror (the mirror root itself keeps the store's
            # read-only mode, exactly like the staged testsuite top).
            self.assertTrue(os.access(dest / "all.T", os.W_OK))

    def test_mirror_skips_non_libraries_entries(self):
        """Negative: testsuite/outside-tree entries are never mirrored."""
        with tempfile.TemporaryDirectory() as tmp:
            src = _make_fake_ghc_src(tmp, libraries=("base",))
            staged = str(Path(tmp) / "staged" / "testsuite")
            os.makedirs(staged)
            got = runner.mirror_library_tests_into_staged(
                str(src), staged,
                [str(src / "testsuite" / "tests"),
                 os.path.join(tmp, "elsewhere")])
            self.assertEqual(got, [])


class StableGhcNormalizerRegressionTest(unittest.TestCase):
    """Cabal (``src/...``) vs Hadrian (``libraries/...``) goldens."""

    HADRIAN_LINE = ("  collectExceptionAnnotation, called at "
                    "libraries/ghc-internal/src/GHC/Internal/Exception.hs"
                    ":170:37 in ghc-internal:GHC.Internal.Exception\n")
    CABAL_LINE = ("  collectExceptionAnnotation, called at "
                  "src/GHC/Internal/Exception.hs"
                  ":170:37 in ghc-internal:GHC.Internal.Exception\n")

    def _staged_with_golden(self, tmp, body, name="DsDoExprFailMsg.stderr"):
        staged = Path(tmp) / "staged" / "testsuite"
        (staged / "deSugar" / "should_run").mkdir(parents=True,
                                                 exist_ok=True)
        golden = staged / "deSugar" / "should_run" / name
        golden.write_bytes(body)
        return str(staged), str(golden)

    def test_hadrian_golden_mismatches_cabal_output(self):
        """Regression: without normalization the diff fails the test."""
        with tempfile.TemporaryDirectory() as tmp:
            _staged, golden = self._staged_with_golden(
                tmp, self.HADRIAN_LINE.encode())
            actual = self.CABAL_LINE.encode()
            self.assertNotEqual(open(golden, "rb").read(), actual)

    def test_normalizer_rewrites_prefix_for_stable_target(self):
        """Positive: exact prefix swap, symbols/lines/modules intact."""
        with tempfile.TemporaryDirectory() as tmp:
            staged, golden = self._staged_with_golden(
                tmp, self.HADRIAN_LINE.encode())
            files, replacements = \
                runner.normalize_stock_stable_ghc_expectations(
                    staged, "stock-stable-ghc")
            self.assertEqual((files, replacements), (1, 1))
            self.assertEqual(open(golden, "rb").read(),
                             self.CABAL_LINE.encode())

    def test_normalizer_covers_stdout_and_skips_clean_files(self):
        """Positive: .stdout rewritten; files without prefix untouched."""
        with tempfile.TemporaryDirectory() as tmp:
            staged, _golden = self._staged_with_golden(
                tmp, self.HADRIAN_LINE.encode(),
                name="T1234.stdout")
            clean = (Path(staged) / "deSugar" / "should_run" / "Other.stderr")
            clean.write_bytes(b"all good\n")
            other = (Path(staged) / "deSugar" / "should_run" / "note.txt")
            other.write_bytes(runner.STABLE_GHC_HADRIAN_PREFIX + b"\n")
            files, replacements = \
                runner.normalize_stock_stable_ghc_expectations(
                    staged, "stock-stable-ghc")
            self.assertEqual((files, replacements), (1, 1))
            self.assertEqual(other.read_bytes(),
                             runner.STABLE_GHC_HADRIAN_PREFIX + b"\n")
            self.assertEqual(clean.read_bytes(), b"all good\n")

    def test_normalizer_ignores_other_targets(self):
        """Negative: stock/temurin/ghc-ng trees are never rewritten."""
        with tempfile.TemporaryDirectory() as tmp:
            staged, golden = self._staged_with_golden(
                tmp, self.HADRIAN_LINE.encode())
            for target in ("stock", "stock-ghc-oracle", "temurin-jar",
                           "graal-jar", "ghc-ng-ncg", "ghc-ng-llvm"):
                files, replacements = \
                    runner.normalize_stock_stable_ghc_expectations(
                        staged, target)
                self.assertEqual((files, replacements), (0, 0))
            self.assertEqual(open(golden, "rb").read(),
                             self.HADRIAN_LINE.encode())

    def test_normalizer_never_touches_symlinks(self):
        """Negative: symlinked goldens are skipped, never followed."""
        with tempfile.TemporaryDirectory() as tmp:
            staged, golden = self._staged_with_golden(
                tmp, self.HADRIAN_LINE.encode())
            target = Path(staged) / "link.stderr"
            os.symlink(golden, target)
            os.remove(golden)
            files, _replacements = \
                runner.normalize_stock_stable_ghc_expectations(
                    staged, "stock-stable-ghc")
            self.assertEqual(files, 0)
            self.assertTrue(os.path.islink(str(target)))

    def test_unrelated_path_mismatch_still_fails(self):
        """Negative: wrong module/line diffs are not masked."""
        with tempfile.TemporaryDirectory() as tmp:
            wrong_line = self.HADRIAN_LINE.replace(":170:37", ":171:37")
            staged, golden = self._staged_with_golden(
                tmp, wrong_line.encode())
            runner.normalize_stock_stable_ghc_expectations(
                staged, "stock-stable-ghc")
            # Prefix normalized, but the line-number diff survives: a
            # real failure still fails.
            self.assertNotEqual(open(golden, "rb").read(),
                                self.CABAL_LINE.encode())
            wrong_module = self.HADRIAN_LINE.replace(
                "GHC.Internal.Exception", "GHC.Internal.Other")
            _staged2, golden2 = self._staged_with_golden(
                tmp, wrong_module.encode(), name="Other.stderr")
            runner.normalize_stock_stable_ghc_expectations(
                staged, "stock-stable-ghc")
            self.assertIn(b"GHC.Internal.Other",
                          open(golden2, "rb").read())

    def test_already_cabal_golden_untouched(self):
        """Negative: Cabal-layout goldens are already a fixed point."""
        with tempfile.TemporaryDirectory() as tmp:
            staged, golden = self._staged_with_golden(
                tmp, self.CABAL_LINE.encode())
            files, replacements = \
                runner.normalize_stock_stable_ghc_expectations(
                    staged, "stock-stable-ghc")
            self.assertEqual((files, replacements), (0, 0))
            self.assertEqual(open(golden, "rb").read(),
                             self.CABAL_LINE.encode())


class MakefileEnvWiringRegressionTest(unittest.TestCase):
    """Hostile env scrub + serial ghc-config warm (exit-2 family)."""

    def test_hostile_package_env_scrubbed(self):
        """Regression: foreign GHC_PACKAGE_PATH no longer leaks in."""
        env = {"PATH": "/usr/bin:/bin",
               "GHC_PACKAGE_PATH": "/foreign/ghc-9.9/db",
               "GHC_ENVIRONMENT": "/foreign/env"}
        self.assertTrue(runner.scrub_hostile_package_env(env))
        self.assertNotIn("GHC_PACKAGE_PATH", env)
        self.assertNotIn("GHC_ENVIRONMENT", env)

    def test_clean_env_untouched(self):
        """Positive: clean environments pass through unchanged."""
        env = {"PATH": "/usr/bin:/bin"}
        self.assertFalse(runner.scrub_hostile_package_env(env))
        self.assertEqual(env, {"PATH": "/usr/bin:/bin"})

    def _fake_hc(self, path):
        path.write_text(
            "#!/bin/sh\n"
            "OUT=\"\"\nprev=\"\"\n"
            "for a in \"$@\"; do "
            "if [ \"$prev\" = \"-o\" ]; then OUT=\"$a\"; fi; "
            "prev=\"$a\"; done\n"
            "if [ -n \"$OUT\" ]; then "
            "printf '#!/bin/sh\\necho \"# fake mk\"\\n' > \"$OUT\"; "
            "chmod +x \"$OUT\"; exit 0; fi\n"
            "echo \"# fake mk for $@\"\nexit 0\n",
            encoding="utf-8")
        os.chmod(path, 0o755)
        return str(path)

    def test_prewarm_builds_ghc_config_serially(self):
        """Positive: the serial warm fixes the parallel-make race."""
        with tempfile.TemporaryDirectory() as tmp:
            top = Path(tmp) / "testsuite"
            (top / "ghc-config").mkdir(parents=True)
            (top / "mk").mkdir(parents=True)
            (top / "ghc-config" / "ghc-config.hs").write_text(
                "main = putStrLn \"cfg\"\n", encoding="utf-8")
            hc = self._fake_hc(Path(tmp) / "ghc")
            self.assertTrue(
                runner.prewarm_ghc_config(str(top), hc, {}))
            self.assertTrue((top / "ghc-config" / "ghc-config").is_file())
            self.assertEqual(len(list((top / "mk").glob("*_ghcconfig*.mk"))),
                             1)
            # Second warm is a no-op (steady state, like upstream CI).
            self.assertTrue(
                runner.prewarm_ghc_config(str(top), hc, {}))


PINNED_TREE = Path(
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")
HAVE_PINNED = (PINNED_TREE / "testsuite" / "driver" / "runtests.py").is_file()

# Pinned-tree IDs the historical catalog deliberately records under a
# parent suite (``codeGen/should_compile`` ``cg009``/``cg010``,
# ``codeGen/should_run`` ``T23146`` et al., ``dmdanal/should_run``
# ``T8425``, ``simplCore`` ``T18346``/``T16893``) plus the bare
# ``gadt:records`` shadowed by its ``#compile``/``#compile_and_run``
# split: present in the catalog under another suite, never missing.
PINNED_STRIP_QUIRKS = frozenset({
    "codeGen/should_run/T23146:T23146",
    "codeGen/should_run/T23146:T23146_lifted",
    "codeGen/should_run/T23146:T23146_lifted_unlifted",
    "codeGen/should_run/T23146:T23146_liftedeq",
    "codeGen/should_compile/cg009:cg009",
    "codeGen/should_compile/cg010:cg010",
    "codeGen/should_run/T20137:T20137",
    "codeGen/should_run/T20735:T20735",
    "codeGen/should_run/T25374:T25374",
    "dmdanal/should_run/T8425:T8425",
    "simplCore/should_compile/T18346:T18346",
    "simplCore/should_run/T16893:T16893",
    "gadt:records",
})


class CatalogGrowthPositiveTest(unittest.TestCase):
    """Catalog covers the pinned tree's testsuite+library population."""

    def test_catalog_total_and_library_suites(self):
        """Positive: 10820 tests incl. all 310 pinned libraries tests."""
        self.assertEqual(len(CATALOG["tests"]), 10820)
        for tid in ("libraries/base/tests:AtomicModifyIORef",
                    "libraries/ghc-heap/tests:T21622",
                    "libraries/ghc-internal/tests/backtraces:T14532a",
                    "libraries/template-haskell/tests:dataToExpQUnit"):
            self.assertIn(tid, BY_ID)
        libs = [t for t in CATALOG["tests"]
                if t["id"].startswith("libraries/")]
        self.assertEqual(len(libs), 310)

    @unittest.skipUnless(HAVE_PINNED, "pinned GHC tree absent")
    def test_catalog_complete_against_pinned_tree(self):
        """Positive: no pinned-tree test is missing from the catalog."""
        import glob
        roots = [str(PINNED_TREE / "testsuite" / "tests")] + sorted(
            str(p) for p in (PINNED_TREE / "libraries").glob("*/tests")
            if p.is_dir())
        missing = []
        for root in roots:
            for path in sorted(glob.glob(root + "/**/*.T",
                                         recursive=True)):
                rel = os.path.relpath(path, str(PINNED_TREE))
                if rel.startswith("testsuite/tests/"):
                    suite = os.path.dirname(
                        rel[len("testsuite/tests/"):]) or "."
                else:
                    suite = os.path.dirname(rel)
                src = open(path, encoding="utf-8",
                           errors="replace").read()
                parsed = tparser.parse_t_source(
                    src, t_relpath=rel, suite_relpath=suite)
                seen = set()
                for rec in parsed.records:
                    if rec["disabled_template"] or not rec["name"]:
                        continue
                    cid = "%s:%s" % (suite, rec["name"])
                    if cid in seen:
                        cid = "%s:%s#%s" % (suite, rec["name"],
                                            rec["runner"])
                    seen.add(cid)
                    if cid not in BY_ID and cid not in PINNED_STRIP_QUIRKS:
                        missing.append(cid)
        self.assertEqual(missing, [])

    def test_existing_columns_and_ids_stable(self):
        """Positive: all 10820 existing records byte-identical, appended."""
        cols = [t["col"] for t in CATALOG["tests"]]
        self.assertEqual(cols, list(range(len(CATALOG["tests"]))))
        ids = [t["id"] for t in CATALOG["tests"]]
        self.assertEqual(len(set(ids)), len(ids))
        # Spot-check long-standing IDs on both ends of the old range.
        self.assertEqual(CATALOG["tests"][0]["col"], 0)
        for tid in ("driver:driver011", "rts:T23142",
                    "testsuite-pixel-never-an-id"):
            if tid == "testsuite-pixel-never-an-id":
                self.assertNotIn(tid, BY_ID)
            else:
                self.assertIn(tid, BY_ID)

    def test_libraries_normalize_through_ingest(self):
        """Positive: libraries IDs resolve through the live catalog."""
        by_name = {}
        for tid, test in BY_ID.items():
            by_name.setdefault(test.get("n", ""), []).append(tid)
        self.assertEqual(
            tpm.normalize_runtests_test_id(
                "libraries/base/tests", "AtomicModifyIORef",
                BY_ID, by_name),
            "libraries/base/tests:AtomicModifyIORef")
        self.assertEqual(
            tpm.normalize_runtests_test_id(
                "libraries/ghc-heap/tests", "T21622",
                BY_ID, by_name),
            "libraries/ghc-heap/tests:T21622")

    def test_discover_tree_t_files_rule(self):
        """Positive: discovery yields catalog-form suite pairs."""
        with tempfile.TemporaryDirectory() as tmp:
            src = _make_fake_ghc_src(tmp, libraries=("base",))
            arith = src / "testsuite" / "tests" / "arith"
            arith.mkdir(parents=True)
            (arith / "all.T").write_text(
                "test('arith001', normal, compile, [''])\n",
                encoding="utf-8")
            got = dict(tpm.discover_tree_t_files(str(src)))
            self.assertEqual(got["testsuite/tests/arith/all.T"], "arith")
            self.assertEqual(
                got["libraries/base/tests/all.T"], "libraries/base/tests")
            # Sorted and deterministic across repeated scans.
            again = tpm.discover_tree_t_files(str(src))
            self.assertEqual(again, sorted(again))

    def test_reconcile_accepts_purely_additive_revision(self):
        """Positive: added tests re-stamp verdict-verbatim (no orphans)."""
        base = {"schema": 1, "tests": [
            {"id": "libraries/ghc-heap/tests:T21622", "b": 16,
             "s": "libraries/ghc-heap/tests",
             "f": "libraries/ghc-heap/tests/all.T", "l": 1,
             "n": "T21622", "r": "compile", "col": 0}]}
        grown_tests = base["tests"] + [
            {"id": "libraries/ghc-heap/tests:T27465", "b": 16,
             "s": "libraries/ghc-heap/tests",
             "f": "libraries/ghc-heap/tests/all.T", "l": 2,
             "n": "T27465", "r": "compile", "col": 1}]
        new_cat = {"schema": 1, "tests": grown_tests}
        old_sha, new_sha = "oldsha", "newsha"
        run = {"run_id": "runtests:stock:normal", "target": "stock",
               "way": "normal", "timestamp": "2026-01-01T00:00:00Z",
               "commit": "x",
               "outcomes": {
                   "libraries/ghc-heap/tests:T21622": "PASS",
                   "libraries/ghc-heap/tests:T27465": "NOT_RUN"}}
        store = {"schema": 1, "catalog_sha256": old_sha, "runs": [run]}
        # Old revision lacks the new ID: referencing it fails closed...
        with self.assertRaises(ValueError):
            tpm.reconcile_catalog_store(store, base, new_cat,
                                        old_sha, new_sha)
        # ...while an old-revision store without the new ID re-stamps
        # clean with every verdict preserved verbatim.
        old_run = {"run_id": "runtests:stock:normal", "target": "stock",
                   "way": "normal", "timestamp": "2026-01-01T00:00:00Z",
                   "commit": "x",
                   "outcomes": {
                       "libraries/ghc-heap/tests:T21622": "PASS"}}
        store_old = {"schema": 1, "catalog_sha256": old_sha,
                     "runs": [old_run]}
        result = tpm.reconcile_catalog_store(store_old, base, new_cat,
                                             old_sha, new_sha)
        self.assertEqual(result["store"]["runs"][0]["outcomes"],
                         old_run["outcomes"])
        self.assertEqual(result["report"]["added"],
                         ["libraries/ghc-heap/tests:T27465"])
        self.assertEqual(result["store"]["catalog_sha256"], new_sha)


class FailClosedNegativeTest(unittest.TestCase):
    """Non-additive revisions and foreign selections never pass."""

    def _two_rev(self):
        old = {"schema": 1, "tests": [
            {"id": "rts:T1", "b": 12, "s": "rts",
             "f": "testsuite/tests/rts/all.T", "l": 1, "n": "T1",
             "r": "compile", "col": 0,
             "g": ["expect_broken"]},
            {"id": "driver:d1", "b": 16, "s": "driver",
             "f": "testsuite/tests/driver/all.T", "l": 1, "n": "d1",
             "r": "compile", "col": 1}]}
        return old

    def _store(self, sha, outcomes):
        return {"schema": 1, "catalog_sha256": sha,
                "runs": [{"run_id": "r", "target": "stock", "way": "normal",
                          "timestamp": "2026-01-01T00:00:00Z", "commit": "x",
                          "outcomes": outcomes}]}

    def test_reconcile_refuses_removed_reference(self):
        """Negative: dropping a referenced ID is refused."""
        old = self._two_rev()
        new = {"schema": 1, "tests": [old["tests"][0]]}
        store = self._store("o", {"rts:T1": "PASS", "driver:d1": "FAIL"})
        with self.assertRaises(ValueError):
            tpm.reconcile_catalog_store(store, old, new, "o", "n")

    def test_reconcile_refuses_oracle_key_change(self):
        """Negative: changing verdict-oracle gates is refused."""
        old = self._two_rev()
        changed = [dict(t) for t in old["tests"]]
        changed[0] = dict(changed[0], g=["fragile"])
        new = {"schema": 1, "tests": changed}
        store = self._store("o", {"rts:T1": "FAIL"})
        with self.assertRaises(ValueError):
            tpm.reconcile_catalog_store(store, old, new, "o", "n")

    def test_reconcile_refuses_wrong_baseline_sha(self):
        """Negative: re-stamping across an unproven baseline is refused."""
        old = self._two_rev()
        store = self._store("elsewhere", {"rts:T1": "PASS"})
        with self.assertRaises(ValueError):
            tpm.reconcile_catalog_store(store, old, old,
                                        "o", "n")

    def test_reconcile_refuses_unknown_referenced_id(self):
        """Negative: store IDs absent from the old catalog are refused."""
        old = self._two_rev()
        store = self._store("o", {"rts:NoSuchTest": "PASS"})
        with self.assertRaises(ValueError):
            tpm.reconcile_catalog_store(store, old, old, "o", "n")

    def test_unknown_runtests_dir_fails_closed(self):
        """Negative: genuinely unknown evidence resolves to None."""
        by_name = {}
        for tid, test in BY_ID.items():
            by_name.setdefault(test.get("n", ""), []).append(tid)
        self.assertIsNone(tpm.normalize_runtests_test_id(
            "no/such/suite", "NoSuchTestXYZ", BY_ID, by_name))

    def test_build_argv_allows_libraries_cabal_tests_rootdir_and_refuses_tool_leaks(self):
        """+/Regression/Negative: --rootdir .../libraries/Cabal/tests passes; cabal tool tokens refuse."""
        with tempfile.TemporaryDirectory() as tmp:
            src = _make_fake_ghc_src(tmp, libraries=("Cabal", "base"))
            out = Path(tmp) / "out"
            out.mkdir()
            args = runner.parse_args([
                "--ghc-src", str(src), "--hc", "/usr/bin/true",
                "--target", "temurin-jar", "--way", "normal",
                "--junit", str(out / "j.xml"), "--summary-file", str(out / "s.txt"),
            ])
            args.rootdir = runner.discover_default_rootdirs(str(src))
            facts = {k: False for k in (
                "windows", "darwin", "compiler_debugged", "debug_rts",
                "have_ncg", "compiler_profiled", "have_rts_linker",
                "have_interp", "unregisterised", "tables_next_to_code",
                "dynamic_rts", "threaded_rts", "target_has_smp",
                "ghc_dynamic", "leading_underscore",
            )}
            facts.update({"wordsize": "64", "os": "darwin", "arch": "aarch64",
                          "platform": "aarch64-apple-darwin", "stage": "2",
                          "libdir": "/tmp/lib"})
            tools = {"ghc_pkg": "ghc-pkg", "haddock": "", "hp2ps": "",
                     "hpc": "", "gs": "", "timeout_prog": "",
                     "have_fast_bignum": True, "have_gdb": False,
                     "have_readelf": False}
            argv = runner.build_argv(args, facts, tools)
            self.assertIn(str(src / "libraries" / "Cabal" / "tests"), argv)
            # Negative: tool-named --rootdir or non-rootdir libraries/Cabal leak still fails closed
            args_bad = runner.parse_args([
                "--ghc-src", str(src), "--hc", "/usr/bin/true",
                "--target", "temurin-jar", "--way", "normal",
                "--junit", str(out / "j.xml"), "--summary-file", str(out / "s.txt"),
            ])
            args_bad.rootdir = ["/opt/cabal/bin/libraries/Cabal/tests"]
            with self.assertRaises(ValueError):
                runner.build_argv(args_bad, facts, tools)
            args_hadrian = runner.parse_args([
                "--ghc-src", str(src), "--hc", "/usr/bin/true",
                "--target", "temurin-jar", "--way", "normal",
                "--junit", str(out / "j.xml"), "--summary-file", str(out / "s.txt"),
            ])
            args_hadrian.rootdir = [str(src / "libraries" / "Cabal" / "tests")]
            args_hadrian.always_flags = ["--cabal-tool"]
            with self.assertRaises(ValueError):
                runner.build_argv(args_hadrian, facts, tools)


if __name__ == "__main__":
    unittest.main()
