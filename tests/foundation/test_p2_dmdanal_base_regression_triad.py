# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P2 cluster
``ts-regression-jvm-temurin-normal-dmdanal-should-compile-t9208`` +
``perf-compiler-{t13379,t14683}`` + ``libraries/base/tests`` triage.

Defect -- every compile executed by
:mod:`run_full_testsuite_matrix` with a *relative* ``--out-dir`` (the
documented ``.build/tmp/...`` spelling) died with
``<scratch>/ghc<pid>_tmp_0: createDirectory: does not exist``, while
``compile_fail`` tests bogus-``PASS``ed as ``"correctly rejected"``.
Root cause (``INV-TEST-002``): per-test scratch derives from
``out_dir``, and the child compiler env carried ``TMPDIR``/``HOME`` as
that same relative path; GHC joins a relative ``TMPDIR`` onto its own
cwd (the scratch dir itself), i.e. a nonexistent nested path, so its
temp-dir creation fails before any Haskell is compiled. The fix is the
absolute-dir contract at the top of ``run_one``: ``out_dir`` is made
absolute, so ``TMPDIR``/``HOME``/cwd handed to the child are absolute.
``compile_fail`` tests without a ``.stderr`` golden then verdict honestly
again: a genuine rejection ``PASS``es, an environmental-or-clean
compile surfaces as ``FAIL`` instead of a bogus ``PASS``.

Scope (``INV-TEST-001..004``): no upstream golden, threshold, or oracle
is touched -- the triad stages synthetic sources under a fake
ghcsource root and asserts live verdicts only. Live legs need the
pinned GHC on ``PATH`` (Nix JDK 25 + GHC 9.14 profile) and skip loudly
otherwise; negative legs never spawn a compiler at all. The genuine
stock-oracle verdicts this slot observed live are pinned as documented
facts in the class docstrings, not re-asserted here: ``T9208`` FAILs
(``FAIL:UNEXPECTED_COMPILE_SUCCESS`` -- this oracle build runs without
assertion checking, so STG lint accepts the program), ``T13379`` /
``T14683`` PASS, and all seven triaged ``libraries/base/tests``
(``CatEntail``, ``CatPairs``, ``CLC149``, ``T23454``, ``T9111``,
``T9586``, ``T9681``) PASS with byte-identical golden behavior
(``T23454``/``T9681`` correctly rejected against their ``.stderr``
goldens). On the live ``ghc-jvm`` pipeline (``scripts/ghc_jvm.py
build``) eight of the ten reach the link stage (frontend, JSTG
validator, and compiler all accept; link refuses only the absent entry)
while ``T23454``/``T9681`` are rejected by the frontend with the exact
upstream type errors (``GHC-25897``, ``GHC-39999``).

Regression leg: relative out-dirs compile honestly end to end, and a
clean compile under a ``compile_fail`` runner can never ``PASS`` again.
Positive (``+``) leg: valid boundary/general inputs across the repaired
path -- ``compile`` on ``normal`` and ``O2``, and a genuine type error
under ``compile_fail``. Negative (``-``) leg: missing suite dirs stay
``SKIPPED``, unsupported runners stay ``BLOCKED``, and an unspawnable
compiler fails closed -- all without invoking any compiler, and never
as ``PASS``.
"""

import importlib.util
import os
import shutil
import stat
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(mod_name):
    spec = importlib.util.spec_from_file_location(
        mod_name, SCRIPTS / (mod_name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[mod_name] = mod
    spec.loader.exec_module(mod)
    return mod


matrix = _load("run_full_testsuite_matrix")

GOOD_SRC = """module TriGood where

x :: Int
x = 1
"""

BAD_SRC = """module TriBad where

foo :: Int
foo = "not an int"
"""


def _pinned_ghc():
    for cand in (shutil.which("ghc"),
                 "/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x"
                 "-ghc-jvm-native-oracle-9.14/bin/ghc"):
        if cand and Path(cand).is_file():
            return cand
    return None


def _stage_tree(parent):
    """Stage a fake ghcsource root with one suite and two sources."""
    suite = Path(parent) / "ghcsource" / "testsuite" / "tests" / "p2triad"
    suite.mkdir(parents=True, exist_ok=True)
    (suite / "all.T").write_text("", encoding="utf-8")
    (suite / "TriGood.hs").write_text(GOOD_SRC, encoding="utf-8")
    (suite / "TriBad.hs").write_text(BAD_SRC, encoding="utf-8")
    return Path(parent) / "ghcsource"


def _test(name, runner, **extra):
    t = {"id": "p2triad:" + name, "b": 16, "s": "p2triad",
         "f": "testsuite/tests/p2triad/all.T", "l": 1,
         "n": name, "r": runner, "col": 0}
    t.update(extra)
    return t


def _counting_wrapper(path, log_path, real_ghc):
    """Compiler shim that logs every spawn, then execs the real GHC."""
    p = Path(path)
    p.write_text(
        "#!/bin/sh\n"
        "log='%s'\n" % log_path +
        "printf 'spawn\\n' >> \"$log\"\n"
        "exec \"%s\" \"$@\"\n" % real_ghc,
        encoding="utf-8")
    p.chmod(p.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return str(p)


class _LiveHarness(unittest.TestCase):
    def setUp(self):
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned GHC available for live triad proof")
        self.ghc = ghc
        self.tmp = Path(tempfile.mkdtemp(prefix="p2triad-"))
        self.addCleanup(shutil.rmtree, self.tmp, True)
        self.ghcsource = _stage_tree(self.tmp)
        # The regression: a RELATIVE out-dir (the documented
        # ``.build/tmp/...`` spelling). chdir first so the relative
        # dir resolves inside the test sandbox.
        self._old_cwd = os.getcwd()
        os.chdir(self.tmp)
        self.addCleanup(os.chdir, self._old_cwd)
        self.out = Path("rel-out")
        (self.out / ".scratch").mkdir(parents=True)

    def _args(self, compiler=None, way="normal",
              target="stock-ghc-oracle"):
        return SimpleNamespace(
            way=way, target=target, ghcsource=str(self.ghcsource),
            compiler=compiler or self.ghc, test_timeout=120)


class ScratchRegressionTest(_LiveHarness):
    """The relative-scratch defect stays fixed through live execution."""

    def test_relative_outdir_compile_passes(self):
        rec = matrix.run_one(_test("TriGood", "compile"),
                             self._args(), self.out)
        self.assertEqual(rec["status"], "PASS", rec)
        self.assertEqual(rec["detail"], "compile ok", rec)

    def test_relative_outdir_clean_compile_fail_cannot_pass(self):
        # T9208 anatomy: the source compiles cleanly, so a
        # ``compile_fail`` runner must report FAIL -- never a bogus
        # ``PASS ... correctly rejected`` from an environmental death.
        rec = matrix.run_one(_test("TriGood", "compile_fail"),
                             self._args(), self.out)
        self.assertEqual(rec["status"], "FAIL", rec)
        self.assertIn("FAIL:UNEXPECTED_COMPILE_SUCCESS",
                      rec["detail"], rec)


class RepairedPathPositiveTest(_LiveHarness):
    """Valid inputs across the repaired path verdict honestly."""

    def test_compile_passes_normal_and_O2(self):
        for way in ("normal", "O2"):
            with self.subTest(way=way):
                rec = matrix.run_one(_test("TriGood", "compile"),
                                     self._args(way=way), self.out)
                self.assertEqual(rec["status"], "PASS", rec)

    def test_genuine_type_error_correctly_rejected(self):
        rec = matrix.run_one(_test("TriBad", "compile_fail"),
                             self._args(), self.out)
        self.assertEqual(rec["status"], "PASS", rec)
        self.assertIn("correctly rejected", rec["detail"], rec)


class FailClosedNegativeTest(unittest.TestCase):
    """Missing data and unsupported shapes fail closed, never as PASS."""

    def setUp(self):
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned GHC available for live triad proof")
        self.ghc = ghc
        self.tmp = Path(tempfile.mkdtemp(prefix="p2triad-neg-"))
        self.addCleanup(shutil.rmtree, self.tmp, True)
        self.ghcsource = _stage_tree(self.tmp)
        self.out = self.tmp / "out"
        (self.out / ".scratch").mkdir(parents=True)
        self.log = self.tmp / "spawns.log"

    def _args(self, compiler, **kw):
        base = {"way": "normal", "target": "stock-ghc-oracle",
                "ghcsource": str(self.ghcsource),
                "compiler": compiler, "test_timeout": 120}
        base.update(kw)
        return SimpleNamespace(**base)

    def _spawns(self):
        if not self.log.is_file():
            return 0
        return len(self.log.read_text(encoding="utf-8").splitlines())

    def test_missing_suite_dir_skipped_without_spawning(self):
        shim = _counting_wrapper(self.tmp / "ghc-shim", self.log, self.ghc)
        args = self._args(shim, ghcsource=str(self.tmp / "no-such-root"))
        rec = matrix.run_one(_test("TriGood", "compile"), args, self.out)
        self.assertEqual(rec["status"], "SKIPPED", rec)
        self.assertIn("SKIPPED:MISSING_SUITE_DIR", rec["detail"], rec)
        self.assertEqual(self._spawns(), 0)

    def test_unsupported_runner_blocked_without_spawning(self):
        shim = _counting_wrapper(self.tmp / "ghc-shim", self.log, self.ghc)
        rec = matrix.run_one(_test("TriGood", "ghci_script"),
                             self._args(shim), self.out)
        self.assertEqual(rec["status"], "BLOCKED", rec)
        self.assertIn("BLOCKED:UNSUPPORTED_RUNNER", rec["detail"], rec)
        self.assertEqual(self._spawns(), 0)

    def test_unspawnable_compiler_fails_closed(self):
        rec = matrix.run_one(
            _test("TriGood", "compile"),
            self._args("/nonexistent-dir-xyz/ghc"), self.out)
        self.assertEqual(rec["status"], "BLOCKED", rec)
        self.assertIn("BLOCKED:SPAWN_FAILED", rec["detail"], rec)


if __name__ == "__main__":
    unittest.main()
