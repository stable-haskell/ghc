# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: Lane 113 foreign-testsuite tree guard.

Covers ``verify_testsuite_tree_matches_compiler`` in
``scripts/run_upstream_runtests.py`` (the Lane 113 incident:
unmodified ``stock`` GHC 9.14.1 run against the ``stable-ghc-9.14``
``testsuite/`` tree with ~25 post-9.14.1 regression tests,
producing ~25 false version-skew failures):

* regression: stock 9.14.1 paired with a post-9.14.1 tree (sentinel
  tests, or a mismatched ``Project Git commit id``) is refused
  fail-closed with a diagnostic naming ``--ghc-src`` and
  ``--allow-foreign-testsuite``;
* positive (``+``): matching 9.14.1/9.14.1 passes;
  ``stock-stable-ghc`` + newer 9.14 tree passes (major.minor only);
  the JVM wrapper route (pinned 9.14 frontend + pinned tree) passes;
  explicit ``--allow-foreign-testsuite`` warns and records
  ``foreign_testsuite_override=True``;
* negative (``-``): 9.14 vs 9.8 major.minor skew, missing/unreadable
  tree identity, and a missing ``testsuite/`` are refused
  fail-closed; a foreign pair stays refused through ``main``.

Nothing here touches upstream ``.T``/goldens/normalizers
(INV-TEST-001..003): guard-level tests inject facts, ``main``-level
tests are ``--dry-run`` with a fake compiler, so nothing executes
the real driver.
"""

import importlib.util
import io
import os
import sys
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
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

_CONFIGURE_AC = (
    "AC_INIT([The Glorious Haskell Compilation System], [%s],\n"
    "        [glasgow-haskell-bugs@haskell.org], [ghc])\n")

# Tool-affecting env keys blanked so the suite is hermetic (same
# convention as the neighbouring runner triads).
_HERMETIC_ENV = {
    "GHC_SRC": "", "TEST_HC": "", "GHC_PKG": "", "TOP": "",
    "PYTHON": "", "CC": "", "HSC2HS": "", "RUNGHC": "", "TIMEOUT_PROG": "",
    "MAKE": "", "SHELL": "", "EXTRA_HC_OPTS": "", "SKIP_PERF_TESTS": "",
}

_INFO_TEMPLATE = """\
("Target platform","aarch64-apple-darwin")
,("target os string","darwin")
,("target arch string","aarch64")
,("target word size","8")
,("target word size in bits","64")
,("RTS ways","v thr debug thr_debug")
,("Have native code generator","YES")
,("Have interpreter","YES")
,("Unregisterised","NO")
,("target has RTS linker","YES")
,("GHC Dynamic","NO")
,("GHC Profiled","NO")
,("Debug on","NO")
,("Support SMP","YES")
,("Tables next to code","YES")
,("Leading underscore","YES")
,("LibDir","/tmp/fake-lib")
,("Stage","2")
,("Project version","%s")
,("Project Git commit id","%s")
"""


def _facts(version="9.14.1", commit=""):
    """Minimal probed facts carrying compiler version identity."""
    return {"ghc_numeric_version": version,
            "project_version": version,
            "project_commit": commit}


def _make_tree(root, name="ghc-src", version="9.14.1", with_driver=True,
               with_config=True, sentinels=(), commit=None,
               version_file=False, no_version=False):
    """Fake ``--ghc-src`` tree with a readable release identity."""
    src = root / name
    if not no_version:
        if version_file:
            (src / "VERSION").parent.mkdir(parents=True, exist_ok=True)
            (src / "VERSION").write_text(version + "\n", encoding="utf-8")
        else:
            (src / "configure.ac").parent.mkdir(parents=True, exist_ok=True)
            (src / "configure.ac").write_text(
                _CONFIGURE_AC % version, encoding="utf-8")
    if with_driver:
        (src / "testsuite" / "driver").mkdir(parents=True, exist_ok=True)
        (src / "testsuite" / "driver" / "runtests.py").write_text(
            "# driver\n", encoding="utf-8")
    if with_config:
        (src / "testsuite" / "config").mkdir(parents=True, exist_ok=True)
        (src / "testsuite" / "config" / "ghc").write_text(
            "# config\n", encoding="utf-8")
    (src / "testsuite" / "tests").mkdir(parents=True, exist_ok=True)
    for rel in sentinels:
        node = src / rel
        if rel.endswith("/"):
            node.mkdir(parents=True, exist_ok=True)
        else:
            node.parent.mkdir(parents=True, exist_ok=True)
            node.write_text("-- sentinel\n", encoding="utf-8")
    if commit is not None:
        ref = src / ".git" / "refs" / "heads" / "stable"
        ref.parent.mkdir(parents=True, exist_ok=True)
        ref.write_text(commit + "\n", encoding="utf-8")
        (src / ".git" / "HEAD").write_text(
            "ref: refs/heads/stable\n", encoding="utf-8")
    return src


def _write_fake_hc(root, version="9.14.1", commit=""):
    """Executable fake ``ghc`` answering ``--info``/``--numeric-version``."""
    info = root / "info.txt"
    info.write_text(_INFO_TEMPLATE % (version, commit), encoding="utf-8")
    hc = root / "hc"
    hc.write_text(
        "#!/bin/sh\nif [ \"x$1\" = \"x--info\" ]; then "
        "cat \"$HC_INFO\"; exit 0; fi\n"
        "if [ \"x$1\" = \"x--numeric-version\" ]; then "
        "echo \"%s\"; exit 0; fi\necho /fake-lib\n" % version,
        encoding="utf-8")
    hc.chmod(0o755)
    return str(hc), {"HC_INFO": str(info)}


def _guard(hc, src, target, **kwargs):
    return runner.verify_testsuite_tree_matches_compiler(
        hc, str(src), target, **kwargs)


class ForeignGuardRegressionTest(unittest.TestCase):
    """Regression: the Lane 113 incident shape is refused fail-closed."""

    def test_stock_9141_vs_sentinel_tree_refused(self):
        # The exact incident: unmodified stock 9.14.1 against a
        # post-9.14.1 tree (same configure.ac release, but carrying
        # tests that do not exist in stock 9.14.1).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _make_tree(
                root, sentinels=(
                    "testsuite/tests/patsyn/should_compile/T26465b.hs",
                    "testsuite/tests/ghci/prog-mhu005/",
                    "testsuite/tests/rename/should_compile/T26537.hs"))
            with self.assertRaises(SystemExit) as ctx:
                _guard("/tmp/fake-hc", src, "stock",
                       facts=_facts("9.14.1"))
            message = str(ctx.exception)
            self.assertIn("foreign testsuite tree", message)
            self.assertIn("--ghc-src", message)
            self.assertIn("--allow-foreign-testsuite", message)
            self.assertIn("T26465", message)

    def test_stock_oracle_target_enforces_exact_release(self):
        # The default matrix target is a stock-oracle run: sentinel
        # trees are foreign there too.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _make_tree(
                root, sentinels=(
                    "testsuite/tests/patsyn/should_compile/T26465b.hs",))
            with self.assertRaises(SystemExit) as ctx:
                _guard("/tmp/fake-hc", src, "stock-ghc-oracle",
                       facts=_facts("9.14.1"))
            self.assertIn("foreign testsuite tree", str(ctx.exception))

    def test_stock_commit_mismatch_refused(self):
        # Same release on both sides, but the compiler and the tree
        # expose different git commits: still a foreign pairing.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _make_tree(root, commit="b" * 40)
            with self.assertRaises(SystemExit) as ctx:
                _guard("/tmp/fake-hc", src, "stock",
                       facts=_facts("9.14.1", commit="a" * 40))
            message = str(ctx.exception)
            self.assertIn("commit mismatch", message)
            self.assertIn("--allow-foreign-testsuite", message)

    def test_stock_patch_mismatch_refused(self):
        # Stock 9.14.1 against a bumped 9.14.2 tree: exact-release
        # enforcement catches the version skew even with no sentinels.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _make_tree(root, version="9.14.2")
            with self.assertRaises(SystemExit) as ctx:
                _guard("/tmp/fake-hc", src, "stock",
                       facts=_facts("9.14.1"))
            self.assertIn("patch mismatch", str(ctx.exception))


class ForeignGuardPositiveTest(unittest.TestCase):
    """Positive (``+``): matching pairs pass; override is explicit."""

    def test_matching_stock_pair_passes(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _make_tree(root)
            record = _guard("/tmp/fake-hc", src, "stock",
                            facts=_facts("9.14.1"))
            self.assertEqual(record["compiler_version"], "9.14.1")
            self.assertEqual(record["tree_version"], "9.14.1")
            self.assertEqual(record["sentinels"], [])
            self.assertFalse(record["foreign_testsuite_override"])

    def test_stable_ghc_pair_passes_with_newer_tree(self):
        # stock-stable-ghc tracks the stable branch: a newer 9.14
        # tree (with backported tests) is its own tree, so only
        # major.minor must match.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _make_tree(
                root, version="9.14.2", sentinels=(
                    "testsuite/tests/patsyn/should_compile/T26465b.hs",))
            record = _guard("/tmp/fake-hc", src, "stock-stable-ghc",
                            facts=_facts("9.14.1"))
            self.assertFalse(record["foreign_testsuite_override"])

    def test_jvm_wrapper_pinned_pair_passes(self):
        # The JVM wrapper reports its pinned 9.14 frontend and runs
        # against the pinned stable-ghc-9.14 tree: major.minor match,
        # no patch/commit/sentinel enforcement, zero friction.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _make_tree(
                root, version="9.14.2", sentinels=(
                    "testsuite/tests/ghci/prog-mhu005/",))
            for target in ("temurin-jar", "graal-jar", "jvm"):
                with self.subTest(target=target):
                    record = _guard("bin/jvm-unknown-java25-ghc", src,
                                    target, facts=_facts("9.14.1"))
                    self.assertFalse(record["foreign_testsuite_override"])

    def test_version_file_identity_accepted(self):
        # Trees carrying VERSION instead of configure.ac identify
        # the same way.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _make_tree(root, version_file=True)
            record = _guard("/tmp/fake-hc", src, "stock",
                            facts=_facts("9.14.1"))
            self.assertEqual(record["tree_source"], "VERSION")
            self.assertFalse(record["foreign_testsuite_override"])

    def test_allow_foreign_override_warns_and_records(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _make_tree(
                root, sentinels=(
                    "testsuite/tests/patsyn/should_compile/T26465b.hs",))
            err = io.StringIO()
            with redirect_stderr(err):
                record = _guard("/tmp/fake-hc", src, "stock",
                                facts=_facts("9.14.1"),
                                allow_foreign=True)
            self.assertTrue(record["foreign_testsuite_override"])
            self.assertIn("foreign_testsuite_override=True", err.getvalue())
            self.assertIn("foreign testsuite tree", err.getvalue())

    def test_main_dry_run_matching_pair_end_to_end(self):
        # End to end through main --dry-run with a real probe of a
        # fake compiler: matching pair runs clean, no override flag.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _make_tree(root)
            hc, hc_env = _write_fake_hc(root)
            old = (runner.resolve_ghc_pkg, runner.resolve_timeout_prog,
                   runner.have_fast_bignum, runner.have_gdb_readelf)
            runner.resolve_ghc_pkg = (
                lambda hc, explicit, target=None,
                libdir="": "/tmp/fake-ghc-pkg")
            runner.resolve_timeout_prog = (
                lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
            runner.have_fast_bignum = lambda ghc_pkg, libdir: False
            runner.have_gdb_readelf = lambda: (False, False)
            env = dict(_HERMETIC_ENV)
            env.update(hc_env)
            try:
                with mock.patch.dict(os.environ, env):
                    os.environ.pop("CONFIG", None)
                    out = io.StringIO()
                    with redirect_stdout(out):
                        rc = runner.main([
                            "--ghc-src", str(src), "--hc", hc,
                            "--ghc-pkg", "/tmp/fake-ghc-pkg",
                            "--way", "normal",
                            "--junit", str(root / "j.xml"),
                            "--summary-file", str(root / "s.txt"),
                            "--dry-run"])
            finally:
                (runner.resolve_ghc_pkg, runner.resolve_timeout_prog,
                 runner.have_fast_bignum,
                 runner.have_gdb_readelf) = old
            self.assertEqual(rc, 0)
            self.assertIn("compiler=%s" % hc, out.getvalue())


class ForeignGuardNegativeTest(unittest.TestCase):
    """Negative (``-``): skew and unidentifiable trees fail closed."""

    def test_major_minor_skew_refused(self):
        # GHC 9.14 compiler against a GHC 9.8 tree: major.minor
        # mismatch refuses on every target class.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _make_tree(root, version="9.8.5")
            for target in ("stock", "stock-stable-ghc", "temurin-jar"):
                with self.subTest(target=target):
                    with self.assertRaises(SystemExit) as ctx:
                        _guard("/tmp/fake-hc", src, target,
                               facts=_facts("9.14.1"))
                    message = str(ctx.exception)
                    self.assertIn("major.minor mismatch", message)
                    self.assertIn("--allow-foreign-testsuite", message)

    def test_missing_tree_version_refused(self):
        # No configure.ac and no VERSION: the tree cannot be proven
        # version-matched, so it is refused (override stays explicit).
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _make_tree(root, no_version=True)
            with self.assertRaises(SystemExit) as ctx:
                _guard("/tmp/fake-hc", src, "stock",
                       facts=_facts("9.14.1"))
            self.assertIn("cannot determine testsuite tree version",
                          str(ctx.exception))
            with self.assertRaises(SystemExit):
                _guard("/tmp/fake-hc", src, "temurin-jar",
                       facts=_facts("9.14.1"), allow_foreign=False)

    def test_unreadable_tree_version_refused(self):
        # A configure.ac that cannot be parsed as a release (here a
        # directory) refuses the same way.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / "ghc-src"
            (src / "configure.ac").mkdir(parents=True)
            (src / "testsuite" / "driver").mkdir(parents=True)
            (src / "testsuite" / "driver" / "runtests.py").write_text(
                "# driver\n", encoding="utf-8")
            (src / "testsuite" / "config").mkdir(parents=True)
            (src / "testsuite" / "config" / "ghc").write_text(
                "# config\n", encoding="utf-8")
            (src / "testsuite" / "tests").mkdir(parents=True)
            with self.assertRaises(SystemExit) as ctx:
                _guard("/tmp/fake-hc", src, "stock",
                       facts=_facts("9.14.1"))
            self.assertIn("cannot determine testsuite tree version",
                          str(ctx.exception))

    def test_missing_testsuite_refused(self):
        # A directory that is not a testsuite checkout at all.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / "ghc-src"
            src.mkdir()
            (src / "configure.ac").write_text(
                _CONFIGURE_AC % "9.14.1", encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                _guard("/tmp/fake-hc", src, "stock",
                       facts=_facts("9.14.1"))
            self.assertIn("no testsuite tree", str(ctx.exception))

    def test_unknown_compiler_version_refused(self):
        # Hand-made facts without a compiler version cannot be
        # verified: fail closed, never assume a match.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _make_tree(root)
            with self.assertRaises(SystemExit) as ctx:
                _guard("/tmp/fake-hc", src, "stock", facts={})
            self.assertIn("cannot determine compiler version identity",
                          str(ctx.exception))

    def test_main_dry_run_foreign_pair_refused(self):
        # End to end: the sentinel tree is refused through main, and
        # the explicit flag restores the run with a loud warning.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = _make_tree(
                root, sentinels=(
                    "testsuite/tests/patsyn/should_compile/T26465b.hs",))
            hc, hc_env = _write_fake_hc(root)
            old = (runner.resolve_ghc_pkg, runner.resolve_timeout_prog,
                   runner.have_fast_bignum, runner.have_gdb_readelf)
            runner.resolve_ghc_pkg = (
                lambda hc, explicit, target=None,
                libdir="": "/tmp/fake-ghc-pkg")
            runner.resolve_timeout_prog = (
                lambda explicit, ghc_src, top, python: "/tmp/fake-timeout")
            runner.have_fast_bignum = lambda ghc_pkg, libdir: False
            runner.have_gdb_readelf = lambda: (False, False)
            env = dict(_HERMETIC_ENV)
            env.update(hc_env)
            base = ["--ghc-src", str(src), "--hc", hc,
                    "--ghc-pkg", "/tmp/fake-ghc-pkg",
                    "--way", "normal",
                    "--junit", str(root / "j.xml"),
                    "--summary-file", str(root / "s.txt"),
                    "--dry-run"]
            try:
                with mock.patch.dict(os.environ, env):
                    os.environ.pop("CONFIG", None)
                    with redirect_stdout(io.StringIO()):
                        with self.assertRaises(SystemExit) as ctx:
                            runner.main(base)
                    self.assertIn("foreign testsuite tree",
                                  str(ctx.exception))
                    err = io.StringIO()
                    with redirect_stderr(err):
                        with redirect_stdout(io.StringIO()):
                            rc = runner.main(
                                base + ["--allow-foreign-testsuite"])
                    self.assertEqual(rc, 0)
                    self.assertIn("foreign_testsuite_override=True",
                                  err.getvalue())
            finally:
                (runner.resolve_ghc_pkg, runner.resolve_timeout_prog,
                 runner.have_fast_bignum,
                 runner.have_gdb_readelf) = old


if __name__ == "__main__":
    unittest.main()
