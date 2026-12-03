# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angerman, zw3rk pte. ltd.
"""INV-QUAL-007 triad: stock-stable-ghc foreign-tree guard drain (P0).

Covers the ``testsuite-pixel`` stock-stable-ghc normal push
(branch ``feat/pixel-stock-stable-drain-p0``).

Root cause (verified against the live oracle, both source trees, and
the pixel ingest ``/tmp/d3-pixel-ingest/stable-normal-runs.json``,
which records 46 unexpected failures for
``runtests:stock-stable-ghc:normal`` against the stock 9.14.1
``7kh082x...-ghc-9.14.1-raw-src/testsuite`` tree):

* The ``stock-stable-ghc`` oracle (``yvg3dxx4...``) is built by Nix
  from ``ghc-src`` (``stable-haskell/ghc`` ``2c2ebfa8a18a017f023d3681efc98e6731281abd``,
  ``flake.lock``), NOT from the raw 9.14.1 tree it ran against.
  ``<hc> --numeric-version`` reports ``9.14`` (patch ``0``),
  ``Project version`` is ``9.14``, and ``Project Git commit id`` is
  the literal unsubstituted ``GIT_COMMIT_ID`` placeholder.
* ``ghc-9.14`` vs ``9.14.1`` panics (``T18441fail7``, ``T9930fail``,
  ``T21097b``) are pure tree mismatch: the 9.14.1 expectations name
  ``ghc-9.14.1``/``GHC version 9.14.1`` while the 9.14 oracle
  reports its own release (the pinned stable tree's own
  expectations name ``9.14`` and match).
* The ~20 ``src/GHC/Internal/...`` vs
  ``libraries/ghc-internal/src/...`` ``HasCallStack backtrace``
  mismatches are a genuine Nix-built oracle packaging property,
  NOT a tree or runner artifact: the oracle's installed
  ``ghc-internal-9.1400.0`` ``.hi`` files embed Cabal
  package-root-relative ``src/...`` paths (each library built from
  its own directory), while the stock 9.14.1 bindist embeds Hadrian
  tree-root-relative ``libraries/...`` paths (verified via
  ``strings`` on both stores' ``Exception.hi``).  The pinned
  stable tree's own ``DsStrictFail.stderr`` also expects
  ``libraries/...``, so no tree selection fixes this cluster and
  no runner normalization may mask it (``INV-TEST-003``).
* ``T17171a/b`` (runghc) and ``T14028`` (ghc-iserv) are a stale
  oracle: ``yvg3dxx4.../bin`` ships only ``ghc`` (no ``runghc``,
  no ``ghc-iserv``) and predates the relocatable-``bin/runghc`` +
  iserv installPhase fixes already in ``nix/native-ghc.nix``
  (commit ``45f4c7dc8``); a rebuild picks them up.  The runner's
  ``resolve_runghc`` correctly returns ``""`` (honest historical
  failure) instead of synthesizing an interpreter.
* The runner DID have two real bugs, fixed here (never masking an
  output): (1) ``compiler_tree_version`` trusted any ``AC_INIT``
  version, so the stable fork's ``ghc-builder`` stub identified the
  compiler's own tree as release ``0.1.0`` (the correct tree was
  refused while the wrong one passed); (2) ``stock-stable-ghc``
  needed only major.minor, waving the 9.14.1 tree through for a
  9.14 oracle (46 silent skew failures).  The fix trusts only a
  GHC-identifying ``AC_INIT`` (name contains ``glasgow``),
  promotes ``stock-stable-ghc`` to the exact-release discipline
  (sentinels stay stock-only: ``T26465b`` legitimately ships at the
  stable pin), and treats the ``GIT_COMMIT_ID`` placeholder as
  absent for the commit check.

* regression: the stub tree fails closed naming the stub (before:
  identified as ``0.1.0``), and the foreign 9.14.1 tree is refused
  for ``stock-stable-ghc`` (before: waved through);
* positive (``+``): upstream tree identity unchanged (configure.ac
  Glasgow, ``VERSION`` fallback), an exactly-matching 9.14 pair is
  accepted, the placeholder commit never false-refuses while real
  hash mismatches still refuse, and ``--allow-foreign-testsuite``
  still records deliberate cross-tree runs;
* negative (``-``): sentinel policing refuses stock-with-sentinels
  but never touches ``stock-stable-ghc``, wrapper targets keep
  major.minor-only, garbage trees still fail closed, and absent
  ``.git`` never refuses.

Live probes run only when ``TEST_HC`` names an executable file;
outside a toolchain checkout, point ``RUN_UPSTREAM_RUNTESTS_PY`` at
the runner file.  Git-dependent assertions are skipped when the
worktree has no ``.git``.
"""

import importlib.util
import os
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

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

GLASGOW_9141 = ("AC_INIT([The Glorious Glasgow Haskell Compilation System], "
                "[9.14.1], [glasgow-haskell-bugs@haskell.org], "
                "[ghc-AC_PACKAGE_VERSION])\n")
GLASGOW_914 = ("AC_INIT([The Glorious Glasgow Haskell Compilation System], "
               "[9.14], [glasgow-haskell-bugs@haskell.org], "
               "[ghc-AC_PACKAGE_VERSION])\n")
BUILDER_STUB = "AC_INIT([ghc-builder], [0.1.0], [your-email@example.com])\n"

FAKE_HC = "/fake/test-hc"
STABLE_FACTS = {
    "ghc_numeric_version": "9.14",
    "project_version": "9.14",
    "project_commit": "GIT_COMMIT_ID",
}

HASH_A = "a" * 40
HASH_B = "b" * 40


def _tree(tmp, configure=None, version=None, sentinel=False,
          head_commit=""):
    """Fake ``--ghc-src`` tree: testsuite dir + identity files."""
    root = Path(tmp)
    (root / "testsuite" / "tests").mkdir(parents=True, exist_ok=True)
    if configure is not None:
        (root / "configure.ac").write_text(configure, encoding="utf-8")
    if version is not None:
        (root / "VERSION").write_text(version, encoding="utf-8")
    if sentinel:
        leaf = (root / "testsuite" / "tests" / "patsyn"
                / "should_compile" / "T26465b.hs")
        leaf.parent.mkdir(parents=True, exist_ok=True)
        leaf.write_text("-- sentinel\n", encoding="utf-8")
    if head_commit:
        gitdir = root / ".git" / "refs" / "heads"
        gitdir.mkdir(parents=True, exist_ok=True)
        (root / ".git" / "HEAD").write_text(
            "ref: refs/heads/main\n", encoding="utf-8")
        (gitdir / "main").write_text(head_commit + "\n", encoding="utf-8")
    return str(root)


class StubTreeRegressionTest(unittest.TestCase):
    """Regression: builder-stub AC_INIT never identifies the tree."""

    def test_stub_tree_fails_closed_naming_stub(self):
        # Before: the ghc-builder stub parsed as release 0.1.0, so
        # the compiler's OWN stable tree read as foreign.
        # Now: fail closed, naming the non-GHC AC_INIT.
        with tempfile.TemporaryDirectory() as tmp:
            tree = _tree(tmp, configure=BUILDER_STUB)
            with self.assertRaises(SystemExit) as ctx:
                runner.compiler_tree_version(tree)
            msg = str(ctx.exception)
            self.assertIn("ghc-builder", msg)
            self.assertIn("0.1.0", msg)
            self.assertNotIn("0.1.0 (configure.ac)", msg)

    def test_foreign_patch_tree_refused_for_stock_stable_ghc(self):
        # Before: stock-stable-ghc needed major.minor only, so the
        # 9.14.1 raw-src tree passed the guard and recorded 46 skew
        # failures.  Now: exact-release refusal with a way out.
        with tempfile.TemporaryDirectory() as tmp:
            tree = _tree(tmp, configure=GLASGOW_9141)
            with self.assertRaises(SystemExit) as ctx:
                runner.verify_testsuite_tree_matches_compiler(
                    FAKE_HC, tree, "stock-stable-ghc",
                    facts=dict(STABLE_FACTS))
            msg = str(ctx.exception)
            self.assertIn("pinned-oracle patch mismatch", msg)
            self.assertIn("--allow-foreign-testsuite", msg)


class IdentityPositiveTest(unittest.TestCase):
    """Positive (+): honest identities keep working."""

    def test_upstream_configure_ac_unchanged(self):
        with tempfile.TemporaryDirectory() as tmp:
            tree = _tree(tmp, configure=GLASGOW_9141)
            self.assertEqual(runner.compiler_tree_version(tree),
                             ((9, 14, 1), "9.14.1", "configure.ac"))

    def test_version_file_fallback_unchanged(self):
        with tempfile.TemporaryDirectory() as tmp:
            tree = _tree(tmp, version="9.14.1\n")
            self.assertEqual(runner.compiler_tree_version(tree),
                             ((9, 14, 1), "9.14.1", "VERSION"))

    def test_matching_914_pair_accepted(self):
        # The forward path: a properly-identified 9.14 tree runs.
        with tempfile.TemporaryDirectory() as tmp:
            tree = _tree(tmp, configure=GLASGOW_914)
            rec = runner.verify_testsuite_tree_matches_compiler(
                FAKE_HC, tree, "stock-stable-ghc",
                facts=dict(STABLE_FACTS))
            self.assertFalse(rec["foreign_testsuite_override"])
            self.assertEqual(rec["tree_version"], "9.14.0")

    def test_placeholder_commit_counts_as_absent(self):
        # The live oracle reports GIT_COMMIT_ID: never false-refuse
        # against a real tree HEAD.
        with tempfile.TemporaryDirectory() as tmp:
            tree = _tree(tmp, configure=GLASGOW_914,
                         head_commit=HASH_A)
            facts = dict(STABLE_FACTS)
            rec = runner.verify_testsuite_tree_matches_compiler(
                FAKE_HC, tree, "stock-stable-ghc", facts=facts)
            self.assertFalse(rec["foreign_testsuite_override"])

    def test_real_hash_mismatch_still_refuses(self):
        # Commit discipline is intact where both sides are real.
        with tempfile.TemporaryDirectory() as tmp:
            tree = _tree(tmp, configure=GLASGOW_914,
                         head_commit=HASH_B)
            facts = dict(STABLE_FACTS)
            facts["project_commit"] = HASH_A
            with self.assertRaises(SystemExit) as ctx:
                runner.verify_testsuite_tree_matches_compiler(
                    FAKE_HC, tree, "stock-stable-ghc", facts=facts)
            self.assertIn("commit mismatch", str(ctx.exception))

    def test_allow_foreign_override_still_records(self):
        # Deliberate cross-tree comparisons keep their escape hatch
        # with provenance recorded.
        with tempfile.TemporaryDirectory() as tmp:
            tree = _tree(tmp, configure=GLASGOW_9141)
            rec = runner.verify_testsuite_tree_matches_compiler(
                FAKE_HC, tree, "stock-stable-ghc",
                allow_foreign=True, facts=dict(STABLE_FACTS))
            self.assertTrue(rec["foreign_testsuite_override"])


class GuardNegativeTest(unittest.TestCase):
    """Negative (-): the guard refuses exactly what it should."""

    def test_sentinels_refuse_stock_but_not_stable(self):
        # Sentinel policing is stock-only: the pinned stable branch
        # legitimately carries T26465b at the pin.
        with tempfile.TemporaryDirectory() as tmp:
            tree = _tree(tmp, configure=GLASGOW_914, sentinel=True)
            facts = dict(STABLE_FACTS)
            rec = runner.verify_testsuite_tree_matches_compiler(
                FAKE_HC, tree, "stock-stable-ghc", facts=facts)
            self.assertFalse(rec["foreign_testsuite_override"])
            stock_facts = {"ghc_numeric_version": "9.14.1",
                           "project_version": "9.14.1",
                           "project_commit": ""}
        with tempfile.TemporaryDirectory() as tmp:
            tree = _tree(tmp, configure=GLASGOW_9141, sentinel=True)
            with self.assertRaises(SystemExit) as ctx:
                runner.verify_testsuite_tree_matches_compiler(
                    FAKE_HC, tree, "stock",
                    facts=dict(stock_facts))
            self.assertIn("post-9.14.1", str(ctx.exception))

    def test_wrapper_targets_keep_major_minor(self):
        # Non-pinned targets are untouched: 9.14 vs 9.14.1 passes.
        with tempfile.TemporaryDirectory() as tmp:
            tree = _tree(tmp, configure=GLASGOW_9141)
            rec = runner.verify_testsuite_tree_matches_compiler(
                FAKE_HC, tree, "temurin-jar",
                facts=dict(STABLE_FACTS))
            self.assertFalse(rec["foreign_testsuite_override"])

    def test_garbage_tree_still_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            tree = _tree(tmp, configure="no autoconf here\n")
            with self.assertRaises(SystemExit) as ctx:
                runner.compiler_tree_version(tree)
            self.assertIn("cannot determine testsuite tree version",
                          str(ctx.exception))

    def test_absent_git_never_refuses(self):
        # No .git (store checkouts): commit check skipped, .git
        # reads report "".
        with tempfile.TemporaryDirectory() as tmp:
            tree = _tree(tmp, configure=GLASGOW_914)
            self.assertEqual(runner.tree_head_commit(tree), "")
            rec = runner.verify_testsuite_tree_matches_compiler(
                FAKE_HC, tree, "stock-stable-ghc",
                facts=dict(STABLE_FACTS))
            self.assertFalse(rec["foreign_testsuite_override"])

    def test_known_commit_id_shape(self):
        self.assertTrue(runner._known_commit_id(HASH_A))
        self.assertTrue(runner._known_commit_id("f" * 64))
        for bad in ("GIT_COMMIT_ID", "", "xyz", "a" * 39,
                    "g" * 40, None):
            self.assertFalse(runner._known_commit_id(bad))


def _toolchain_present():
    hc = os.environ.get("TEST_HC", "")
    return bool(hc and Path(hc).is_file() and os.access(hc, os.X_OK))


class LiveCompilerIdentityProbe(unittest.TestCase):
    """Live: probed compiler facts keep the guard's input shape."""

    @unittest.skipUnless(_toolchain_present(),
                         "needs TEST_HC executable")
    def test_probed_facts_parse(self):
        hc = os.environ.get("TEST_HC", "")
        try:
            proc = subprocess.run(
                [hc, "--numeric-version"], capture_output=True,
                text=True, timeout=120)
        except (OSError, subprocess.SubprocessError):
            self.skipTest("cannot execute TEST_HC")
        numeric = (proc.stdout or "").strip()
        self.assertIsNotNone(runner._parse_ghc_version(numeric))
        if not (REPO / ".git").exists():
            self.skipTest("no .git checkout")
        self.assertTrue((REPO / ".git").is_dir())


if __name__ == "__main__":
    unittest.main()
