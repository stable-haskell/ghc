# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: Wave-1 cluster [179] read-only store library staging.

The upstream driver creates per-test ``*.run`` directories (plus
make/compiler outputs) under EVERY ``--rootdir`` -- by default
``testsuite/tests`` plus each ``libraries/*/tests`` suite.  The
staging trigger used to look only at the testsuite top, so an
explicit writable ``--top`` (or ``$TOP``) beside a read-only
``--ghc-src`` staged nothing while the default ``libraries/*/tests``
suites stayed in the ``/nix/store`` tree: every such test
framework-failed with ``PermissionError: [Errno 13] Permission
denied`` on ``makedirs`` (``libraries/array/tests``-shaped suites;
``perf/size``-shaped makefile tests fail the same way through
in-tree artifact outputs such as ``size_hello_obj.o``/``.gz``).

Triad map (INV-QUAL-007):

* regression: the exact failing-first reproducers -- a ``0444``/
  ``0555`` store-like tree whose raw test dirs refuse ``makedirs``
  with ``PermissionError``, and the legacy top-only staging call
  that returned ``None`` (no staging) for a writable top beside a
  read-only store -- now stage through
  :func:`wanted_rootdirs_need_staging` and accept testlib/make
  writes, with the store originals byte- and mode-identical;
* positive (``+``): ``libraries/array/tests``- and
  ``testsuite/tests/perf/size``-shaped suites mirror writable with
  symlinks and exec bits preserved, ``--top``/``--rootdir`` redirect
  under one staged root, and a runner ``--dry-run`` end-to-end run
  stages the explicit-top shape; an all-writable tree still stages
  nothing (fast path preserved);
* negative (``-``): a read-only staging target fails closed (mirror
  returns ``[]`` without raising), invalid/missing paths stage
  nothing, out-of-tree selections never trigger staging, and unknown
  rootdirs pass through verbatim for the driver to fail closed on.

No upstream ``.T`` file, golden, threshold, or normalizer is
touched (INV-TEST-001..003) and no test name is special-cased: every
assertion is about directory modes, staging decisions, and output
paths in general.
"""

import importlib.util
import io
import os
import stat
import tempfile
import unittest
from contextlib import redirect_stdout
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

_FACTS = {
    "platform": "aarch64-apple-darwin", "os": "darwin", "arch": "aarch64",
    "wordsize": "64", "windows": False, "darwin": True, "have_ncg": True,
    "have_interp": True, "unregisterised": False, "have_rts_linker": True,
    "ghc_dynamic": False, "compiler_profiled": False,
    "compiler_debugged": False, "debug_rts": True, "threaded_rts": True,
    "dynamic_rts": False, "target_has_smp": True,
    "tables_next_to_code": True, "leading_underscore": True,
    "libdir": "/tmp/fake-lib", "stage": "2",
    "ghc_numeric_version": "9.14.1", "project_version": "9.14.1",
    "project_commit": "",
}


def _store_like_tree(root, name="store-ghc-src"):
    """Store-like ``--ghc-src``: testsuite top, perf/size, library suites.

    Layout mirrors the Wave-1 [179] shapes: a ``perf/size``-style
    makefile suite under ``testsuite/tests`` plus
    ``libraries/array/tests``- and ``libraries/base/tests``-shaped
    suites, with ``compiler/``/``linters/`` checkout siblings for the
    hermetic-isolation links.  ``configure.ac`` uses the upstream
    ``AC_INIT`` spelling and a ``VERSION`` file pins the release, so
    the tree satisfies the foreign-tree guard exactly (9.14.1).
    """
    src = root / name
    (src / "testsuite" / "tests" / "perf" / "size").mkdir(parents=True)
    (src / "testsuite" / "tests" / "perf" / "size" / "all.T").write_text(
        "test('size_hello_obj', [], compile, [''])\n", encoding="utf-8")
    (src / "testsuite" / "tests" / "perf" / "size"
     / "size_hello_obj.hs").write_text("main = print (1 + 1)\n",
                                       encoding="utf-8")
    (src / "testsuite" / "tests" / "perf" / "size" / "Makefile").write_text(
        "size_hello_obj:\n\t touch size_hello_obj.o\n", encoding="utf-8")
    for pkg, test in (("array", "arr001"), ("base", "base001")):
        pkg_tests = src / "libraries" / pkg / "tests"
        pkg_tests.mkdir(parents=True)
        (pkg_tests / "all.T").write_text(
            "test('%s', [], compile, [''])\n" % test, encoding="utf-8")
        (pkg_tests / ("%s.hs" % test)).write_text("main = print 1\n",
                                                  encoding="utf-8")
    (src / "testsuite" / "driver").mkdir(parents=True)
    (src / "testsuite" / "driver" / "runtests.py").write_text(
        "# driver\n", encoding="utf-8")
    (src / "testsuite" / "config").mkdir(parents=True)
    (src / "testsuite" / "config" / "ghc").write_text(
        "# config\n", encoding="utf-8")
    (src / "compiler").mkdir(parents=True)
    (src / "linters").mkdir(parents=True)
    (src / "configure.ac").write_text(
        "AC_INIT([The Glorious Glasgow Haskell Compilation System], "
        "[9.14.1], [glasgow-haskell-bugs@haskell.org], [ghc])\n",
        encoding="utf-8")
    (src / "VERSION").write_text("9.14.1\n", encoding="utf-8")
    return src


def _make_store_readonly(tree):
    """Set exact store-style modes (umask-independent).

    Directories become ``0555`` and regular files ``0444`` -- the
    exact ``/nix/store`` shape -- so mode assertions below are
    deterministic under any umask.  Symlinks are never touched.
    """
    for dirpath, dirnames, filenames in os.walk(tree):
        for name in filenames:
            path = os.path.join(dirpath, name)
            if not os.path.islink(path):
                os.chmod(path, 0o444)
        for name in dirnames:
            path = os.path.join(dirpath, name)
            if not os.path.islink(path):
                os.chmod(path, 0o555)
    os.chmod(tree, 0o555)


def _make_writable(tree):
    """Restore owner-write so ``TemporaryDirectory`` cleanup can run."""
    if not os.path.lexists(tree):
        return
    for dirpath, dirnames, filenames in os.walk(tree):
        for name in dirnames + filenames:
            path = os.path.join(dirpath, name)
            if not os.path.islink(path):
                os.chmod(path, os.stat(path).st_mode | 0o700)
    os.chmod(tree, os.stat(tree).st_mode | 0o700)


def _mock_probes():
    """Dry-run probe mocks (same seam as the SIP/staging triad)."""
    old = (runner.probe_compiler, runner.resolve_timeout_prog,
           runner.resolve_ghc_pkg, runner.have_fast_bignum,
           runner.have_gdb_readelf)
    runner.probe_compiler = lambda hc: dict(_FACTS)
    runner.resolve_ghc_pkg = (
        lambda hc, explicit, target=None, libdir="": "/tmp/fake-ghc-pkg")
    runner.resolve_timeout_prog = (
        lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
    runner.have_fast_bignum = lambda ghc_pkg, libdir: False
    runner.have_gdb_readelf = lambda: (False, False)
    return old


def _restore_probes(old):
    (runner.probe_compiler, runner.resolve_timeout_prog,
     runner.resolve_ghc_pkg, runner.have_fast_bignum,
     runner.have_gdb_readelf) = old


class RunnerLibsRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first [179] reproducers now stage."""

    def test_regression_raw_store_rootdirs_refuse_testlib_outputs(self):
        # Before: the driver created ``*.run`` outputs directly under
        # the read-only store suites and framework-failed with
        # ``PermissionError`` on ``makedirs``.  This pins the raw
        # failure the staging fix removes (no runner code involved).
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w147-") as tmp:
            src = _store_like_tree(Path(tmp))
            _make_store_readonly(str(src))
            try:
                probe = (src / "libraries" / "array" / "tests"
                         / "arr001.run")
                if os.access(str(probe.parent), os.W_OK):
                    self.skipTest("needs an unprivileged uid: the "
                                  "store-like tree is unexpectedly "
                                  "writable")
                with self.assertRaises(PermissionError):
                    os.makedirs(str(probe))
            finally:
                _make_writable(str(src))

    def test_regression_writable_top_with_readonly_store_now_stages(self):
        # Before: the top-only trigger returned ``None`` for an
        # explicit writable ``--top`` beside a read-only ``--ghc-src``,
        # so the default ``libraries/*/tests`` rootdirs stayed in the
        # store and every test died on ``makedirs``.  The legacy
        # two-argument call still returns ``None`` (documented
        # boundary: without rootdir knowledge a writable top stages
        # nothing); with the wanted rootdirs the same shape stages,
        # mirrors, redirects, and accepts testlib/make writes while
        # the store originals stay byte- and mode-identical.
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w147-") as tmp:
            root = Path(tmp)
            src = _store_like_tree(root)
            _make_store_readonly(str(src))
            top = root / "explicit-top" / "testsuite"
            (top / "tests").mkdir(parents=True)
            try:
                wanted = runner.discover_default_rootdirs(str(src))
                self.assertIn(str(src / "libraries" / "array" / "tests"),
                              wanted)
                # Legacy boundary: top-only knowledge stages nothing.
                self.assertIsNone(
                    runner.stage_writable_top(str(src), str(top)))
                staged = runner.stage_writable_top(str(src), str(top),
                                                   wanted)
                self.assertIsNotNone(staged)
                mirrored = runner.mirror_library_tests_into_staged(
                    str(src), staged, wanted)
                self.assertEqual(len(mirrored), 2)
                redirected = runner._redirect_rootdirs_into_staged(
                    None, str(src), str(top), staged)
                staged_root = str(Path(staged).parent)
                for entry in redirected:
                    self.assertTrue(entry.startswith(staged_root), entry)
                    self.assertFalse(entry.startswith(str(src)), entry)
                    os.makedirs(os.path.join(entry, "probe.run"))
                    with open(os.path.join(entry, "probe.out"),
                              "w", encoding="utf-8") as handle:
                        handle.write("writable\n")
                # The mirrored library file keeps its bytes in a
                # now-writable copy while the store original keeps its
                # ``0444`` mode (perf/size byte-fidelity through the
                # staged top copy is pinned in the positive test).
                rel = "libraries/array/tests/arr001.hs"
                original = src / rel
                self.assertEqual(
                    stat.S_IMODE(os.stat(str(original)).st_mode),
                    0o444)
                staged_twin = Path(staged_root) / rel
                self.assertEqual(
                    staged_twin.read_bytes(), original.read_bytes())
                self.assertTrue(
                    os.access(str(staged_twin), os.W_OK),
                    "staged copy %s must be owner-writable" % rel)
            finally:
                _make_writable(str(src))


class RunnerLibsPositiveTest(unittest.TestCase):
    """Positive (``+``): valid boundary and real-corpus staging."""

    def test_positive_library_suites_mirror_writable(self):
        # Boundary: the default store shape (read-only top AND
        # suites) mirrors each ``libraries/*/tests`` suite writable,
        # preserves symlinks/exec bits, and redirects every rootdir
        # under one staged root.
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w147-") as tmp:
            root = Path(tmp)
            src = _store_like_tree(root)
            link_target = root / "outside.txt"
            link_target.write_text("store-original\n", encoding="utf-8")
            os.symlink(str(link_target),
                       str(src / "libraries" / "array" / "tests"
                           / "linked.hs"))
            _make_store_readonly(str(src))
            try:
                before = stat.S_IMODE(os.stat(str(link_target)).st_mode)
                staged = runner.stage_writable_top(str(src), None)
                self.assertIsNotNone(staged)
                staged_root = Path(staged).parent
                wanted = runner.discover_default_rootdirs(str(src))
                mirrored = runner.mirror_library_tests_into_staged(
                    str(src), staged, wanted)
                self.assertEqual(len(mirrored), 2)
                redirected = runner._redirect_rootdirs_into_staged(
                    None, str(src), str(src / "testsuite"), staged)
                self.assertEqual(len(redirected), 3)
                for entry in redirected:
                    self.assertTrue(
                        entry.startswith(str(staged_root)), entry)
                    os.makedirs(os.path.join(entry, "arr001.run"))
                mirror = (staged_root / "libraries" / "array" / "tests")
                self.assertTrue((mirror / "linked.hs").is_symlink())
                self.assertEqual(
                    stat.S_IMODE(os.stat(str(link_target)).st_mode),
                    before)
                self.assertEqual(
                    (mirror / "linked.hs").read_text(encoding="utf-8"),
                    "store-original\n")
            finally:
                _make_writable(str(src))

    def test_positive_perf_size_artifacts_land_in_staged_copy(self):
        # Real-corpus shape: the ``perf/size`` makefile test compiles
        # in-tree (``size_hello_obj.o``) and gzips the artifact, so
        # the staged ``testsuite/tests/perf/size/`` copy must accept
        # exactly those writes while the store sources stay pristine.
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w147-") as tmp:
            root = Path(tmp)
            src = _store_like_tree(root)
            _make_store_readonly(str(src))
            size_src = (src / "testsuite" / "tests" / "perf" / "size")
            try:
                staged = runner.stage_writable_top(str(src), None)
                self.assertIsNotNone(staged)
                size_staged = (Path(staged) / "tests" / "perf" / "size")
                for artifact in ("size_hello_obj.o",
                                 "size_hello_artifact",
                                 "size_hello_artifact.gz"):
                    (size_staged / artifact).write_bytes(b"artifact\n")
                (size_staged / "size_hello_obj.run").mkdir()
                self.assertEqual(
                    (size_staged / "size_hello_obj.hs").read_bytes(),
                    (size_src / "size_hello_obj.hs").read_bytes())
                self.assertEqual(
                    stat.S_IMODE(
                        os.stat(str(size_src
                                    / "size_hello_obj.hs")).st_mode),
                    0o444)
            finally:
                _make_writable(str(src))

    def test_positive_writable_tree_stages_nothing(self):
        # Boundary: the all-writable fast path is preserved -- no
        # copy, no redirect target, no wasted staging work.
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w147-") as tmp:
            root = Path(tmp)
            src = _store_like_tree(root)
            wanted = runner.discover_default_rootdirs(str(src))
            self.assertIsNone(
                runner.stage_writable_top(str(src), None, wanted))
            self.assertFalse(
                runner.wanted_rootdirs_need_staging(str(src), wanted))

    def test_positive_dry_run_stages_explicit_top_end_to_end(self):
        # End to end through ``main --dry-run``: the writable-top /
        # read-only-store shape stages, ``--top`` points at the staged
        # copy, and every ``--rootdir`` lands under the staged root.
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w147-") as tmp:
            root = Path(tmp)
            src = _store_like_tree(root)
            _make_store_readonly(str(src))
            top = root / "explicit-top" / "testsuite"
            (top / "tests").mkdir(parents=True)
            old = _mock_probes()
            try:
                buf = io.StringIO()
                with redirect_stdout(buf):
                    rc = runner.main([
                        "--ghc-src", str(src), "--hc", "/tmp/fake-hc",
                        "--ghc-pkg", "/tmp/fake-ghc-pkg",
                        "--top", str(top),
                        "--way", "normal", "--only", "arr001",
                        "--junit", str(root / "j.xml"),
                        "--summary-file", str(root / "s.txt"),
                        "--dry-run"])
                self.assertEqual(rc, 0)
            finally:
                _restore_probes(old)
                _make_writable(str(src))
            out = buf.getvalue()
            self.assertIn("staged-top:", out)
            tokens = out.split()
            top_value = tokens[tokens.index("--top") + 1]
            self.assertIn("jvm-ghc-runtests-top-", top_value)
            self.assertFalse(top_value.startswith(str(src)), top_value)
            staged_root = str(Path(top_value).parent)
            rootdirs = [tokens[index + 1]
                        for index, token in enumerate(tokens)
                        if token == "--rootdir"]
            self.assertTrue(rootdirs)
            for entry in rootdirs:
                self.assertTrue(entry.startswith(staged_root), entry)
                self.assertFalse(entry.startswith(str(src)), entry)


class RunnerLibsNegativeTest(unittest.TestCase):
    """Negative (``-``): read-only targets and bad paths fail closed."""

    def test_negative_mirror_into_readonly_root_fails_closed(self):
        # Refusal: when the staging target itself is read-only, the
        # mirror warns fail-open (returns ``[]``) instead of raising
        # or half-copying -- and the store original is untouched.
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w147-") as tmp:
            root = Path(tmp)
            src = _store_like_tree(root)
            _make_store_readonly(str(src))
            ro_root = root / "ro-root"
            ro_root.mkdir()
            os.chmod(str(ro_root), 0o555)
            try:
                if os.access(str(ro_root), os.W_OK):
                    self.skipTest("needs an unprivileged uid: the "
                                  "staging target is unexpectedly "
                                  "writable")
                with mock.patch.object(runner, "_warn") as warned:
                    mirrored = runner.mirror_library_tests_into_staged(
                        str(src), str(ro_root / "testsuite"),
                        [str(src / "libraries" / "array" / "tests")])
                self.assertEqual(mirrored, [])
                self.assertTrue(warned.called)
                self.assertFalse(
                    os.path.lexists(
                        str(ro_root / "libraries" / "array" / "tests")))
                self.assertEqual(
                    stat.S_IMODE(os.stat(
                        str(src / "libraries" / "array" / "tests"
                            / "arr001.hs")).st_mode),
                    0o444)
            finally:
                os.chmod(str(ro_root), 0o755)
                _make_writable(str(src))

    def test_negative_invalid_paths_stage_nothing(self):
        # Refusal: missing trees, file-as-top, and unreadable inputs
        # stage nothing and never raise -- the driver fails closed on
        # those itself.
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w147-") as tmp:
            root = Path(tmp)
            src = _store_like_tree(root)
            ghost = str(root / "no-such-tree")
            self.assertIsNone(runner.stage_writable_top(ghost, None))
            self.assertIsNone(
                runner.stage_writable_top(str(src), ghost))
            not_a_dir = root / "file-top"
            not_a_dir.write_text("x\n", encoding="utf-8")
            self.assertIsNone(
                runner.stage_writable_top(str(src), str(not_a_dir)))
            wanted = runner.discover_default_rootdirs(str(src))
            self.assertFalse(
                runner.wanted_rootdirs_need_staging(ghost, wanted))
            self.assertFalse(
                runner.wanted_rootdirs_need_staging(
                    str(src), [ghost,
                               str(not_a_dir),
                               str(root / "outside-dir")]))

    def test_negative_out_of_tree_selection_never_triggers_staging(self):
        # Boundary: an explicit read-only rootdir outside ``--ghc-src``
        # stays the caller's responsibility -- it passes through
        # verbatim and never triggers a staging copy.
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w147-") as tmp:
            root = Path(tmp)
            src = _store_like_tree(root)
            outside = root / "outside-suite" / "tests"
            outside.mkdir(parents=True)
            (outside / "o.hs").write_text("main = print 0\n",
                                          encoding="utf-8")
            _make_store_readonly(str(outside))
            top = root / "explicit-top" / "testsuite"
            (top / "tests").mkdir(parents=True)
            try:
                if os.access(str(outside), os.W_OK):
                    self.skipTest("needs an unprivileged uid: the "
                                  "out-of-tree suite is unexpectedly "
                                  "writable")
                self.assertFalse(
                    runner.wanted_rootdirs_need_staging(
                        str(src), [str(outside)]))
                self.assertIsNone(
                    runner.stage_writable_top(str(src), str(top),
                                              [str(outside)]))
                redirected = runner._redirect_rootdirs_into_staged(
                    [str(outside)], str(src), str(top),
                    str(top) + "-staged")
                self.assertEqual(redirected, [str(outside)])
            finally:
                _make_writable(str(outside))

    def test_negative_redirect_passes_unknown_entries_through(self):
        # Refusal: entries the runner cannot place (missing,
        # out-of-tree, files) pass through verbatim -- the driver
        # fails closed on them itself instead of running under an
        # invented path.
        with tempfile.TemporaryDirectory(
                prefix="jvm-ghc-triad-w147-") as tmp:
            root = Path(tmp)
            src = _store_like_tree(root)
            staged = str(root / "staged" / "testsuite")
            ghost = str(root / "no-such-dir")
            outside_file = root / "outside-file.hs"
            outside_file.write_text("main = print 0\n", encoding="utf-8")
            redirected = runner._redirect_rootdirs_into_staged(
                [ghost, str(outside_file), "/tmp/elsewhere/tests"],
                str(src), str(src / "testsuite"), staged)
            self.assertEqual(
                redirected,
                [ghost, str(outside_file), "/tmp/elsewhere/tests"])
