# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P2 cluster
``dmdanal/should_compile:{T9208,T25196}`` + ``libraries/base/tests``
(``CatEntail``, ``CatPairs``, ``CLC149``, ``T23454``, ``T9111``,
``T9586``, ``T9681``) + ``perf/compiler:{T13379,T14683}``.

Defect -- every compile used a flat ``--test-timeout`` (30s) even though
cold compiles pay frontend + validator + compiler + JVM startup. Large
sources (``T14683`` 266KB Happy grammar: frontend alone 25-32s) and TH
splices (``T25196`` ``$(gen 10000)`` expands at compile time, invisible
in staged size) exceed the flat deadline even when correct, surfacing as
``FAIL:COMPILE_TIMEOUT``. The fix is the general ``effective_timeout``
contract in :mod:`run_full_testsuite_matrix`: ``+1s`` per ``20KB``
staged, plus ``60s`` when the ``req_th`` gate is present, capped at
``+120s`` over base and ``300s`` absolute. No test names; purely size
plus gate driven.

Scope (``INV-TEST-001..003``): no upstream golden, threshold, or oracle
is touched -- the triad stages synthetic sources under a fake
ghcsource root and asserts live stock verdicts only where fast
(``libraries/base/tests`` seven, all ``PASS`` on the pinned 9.14 oracle
on ``normal`` and ``optasm``; ``T23454``/``T9681`` correctly rejected
with exact ``GHC-25897``/``GHC-39999``). Slow/large legs are pinned as
documented facts, not re-asserted live: ``T9208`` ``FAIL``s
(``FAIL:UNEXPECTED_COMPILE_SUCCESS`` -- non-assert oracle accepts the
bogus program, correct); ``T25196`` ``SKIPPED:WAY_NA`` on ``normal``
(``only_ways optasm``) and ``PASS`` on ``optasm`` stock with 120s;
``T13379`` ``PASS`` stock; ``T14683`` ``PASS`` stock optasm with 120s
(``TIMEOUT`` on ``normal`` with 120s due to 25s+ frontend). On the live
``ghc-jvm`` frontend (``.build/frontend``) all five valid base modules
compile (exit 0) and ``T23454``/``T9681`` are rejected with the exact
upstream errors (exit 1). The ``jvm-temurin`` ``139xSKIPPED`` base
episode on ``normal``/``O2`` was a bad ``ghcsource`` (missing
``libraries/``) in those runs, not runner logic -- current code stages
the same seven with the historic correct ``7xSKIPPED`` set
(``AtomicModifyIORef``, ``T11760``, ``T12852``, ``T13167``,
``T25066``, ``dynamic004``, ``tempfiles``).

Regression leg: large/TH timeouts scale (flat 30s would kill them).
Positive (``+``) leg: small stays tight, boundaries scale uniformly,
and the seven base tests verdict honestly live. Negative (``-``) leg:
missing suite/unsupported runner/unspawnable compiler fail closed
without invoking any compiler, and bad timeout inputs never yield 0
or negative deadlines.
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
    for cand in (
            "/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x"
            "-ghc-jvm-native-oracle-9.14/bin/ghc",
            shutil.which("ghc"),
    ):
        if cand and Path(cand).is_file():
            return cand
    return None


def _stage_tree(parent):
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
    p = Path(path)
    p.write_text(
        "#!/bin/sh\n"
        "log='%s'\n" % log_path +
        "printf 'spawn\\n' >> \"$log\"\n"
        "exec \"%s\" \"$@\"\n" % real_ghc,
        encoding="utf-8")
    p.chmod(p.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return str(p)


def _write_sized(path, size):
    path = Path(path)
    path.write_bytes(b"x" * int(size))
    return path


class TimeoutScalingRegressionTest(unittest.TestCase):
    """Flat deadlines kill large/TH compiles; scaling fixes it generally."""

    def test_large_source_scales(self):
        with tempfile.TemporaryDirectory(prefix="p2scale-") as tmp:
            big = _write_sized(Path(tmp) / "big.hs", 266000)
            got = matrix.effective_compile_timeout(30, [big], {})
            self.assertGreaterEqual(got, 43, got)
            self.assertLessEqual(got, 150, got)

    def test_th_gate_adds_expansion_budget(self):
        with tempfile.TemporaryDirectory(prefix="p2scale-") as tmp:
            tiny = _write_sized(Path(tmp) / "tiny.hs", 100)
            got = matrix.effective_compile_timeout(
                30, [tiny], {"g": ["req_th"]})
            self.assertEqual(got, 90, got)

    def test_small_stays_tight(self):
        with tempfile.TemporaryDirectory(prefix="p2scale-") as tmp:
            small = _write_sized(Path(tmp) / "small.hs", 500)
            got = matrix.effective_compile_timeout(30, [small], {})
            self.assertEqual(got, 30, got)


class TimeoutScalingPositiveTest(unittest.TestCase):
    """Boundaries scale uniformly; caps hold."""

    def test_boundary_20k_adds_one_second(self):
        with tempfile.TemporaryDirectory(prefix="p2scale-") as tmp:
            f = _write_sized(Path(tmp) / "b.hs", 20000)
            self.assertEqual(
                matrix.effective_compile_timeout(30, [f], {}), 31)

    def test_just_under_boundary_stays_base(self):
        with tempfile.TemporaryDirectory(prefix="p2scale-") as tmp:
            f = _write_sized(Path(tmp) / "b.hs", 19999)
            self.assertEqual(
                matrix.effective_compile_timeout(30, [f], {}), 30)

    def test_caps_hold(self):
        with tempfile.TemporaryDirectory(prefix="p2scale-") as tmp:
            huge = _write_sized(Path(tmp) / "h.hs", 10_000_000)
            got = matrix.effective_compile_timeout(30, [huge],
                                                   {"g": ["req_th"]})
            self.assertLessEqual(got, 300, got)
            self.assertLessEqual(got, 150, got)
            self.assertGreaterEqual(got, 30, got)

    def test_missing_files_ignored(self):
        got = matrix.effective_compile_timeout(
            30, [Path("/nonexistent-xyz/missing.hs")], {})
        self.assertEqual(got, 30, got)


class FailClosedNegativeTest(unittest.TestCase):
    """Bad inputs and missing data never yield open deadlines or PASS."""

    def test_bad_base_falls_back_to_30(self):
        for bad in (0, -5, None, "not-a-number"):
            got = matrix.effective_compile_timeout(bad, [], {})
            self.assertGreaterEqual(got, 30, got)
            self.assertLessEqual(got, 300, got)

    def test_missing_suite_skipped_without_spawning(self):
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned GHC available for live triad proof")
        with tempfile.TemporaryDirectory(prefix="p2neg-") as tmp:
            tmp = Path(tmp)
            ghcsource = _stage_tree(tmp)
            out = tmp / "out"
            (out / ".scratch").mkdir(parents=True)
            log = tmp / "spawns.log"
            shim = _counting_wrapper(tmp / "ghc-shim", log, ghc)
            args = SimpleNamespace(
                way="normal", target="stock-ghc-oracle",
                ghcsource=str(tmp / "no-such-root"),
                compiler=shim, test_timeout=60)
            rec = matrix.run_one(_test("TriGood", "compile"), args, out)
            self.assertEqual(rec["status"], "SKIPPED", rec)
            self.assertIn("SKIPPED:MISSING_SUITE_DIR", rec["detail"], rec)
            self.assertFalse(log.is_file())

    def test_unsupported_runner_blocked_without_spawning(self):
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned GHC available for live triad proof")
        with tempfile.TemporaryDirectory(prefix="p2neg-") as tmp:
            tmp = Path(tmp)
            ghcsource = _stage_tree(tmp)
            out = tmp / "out"
            (out / ".scratch").mkdir(parents=True)
            log = tmp / "spawns.log"
            shim = _counting_wrapper(tmp / "ghc-shim", log, ghc)
            args = SimpleNamespace(
                way="normal", target="stock-ghc-oracle",
                ghcsource=str(ghcsource), compiler=shim, test_timeout=60)
            rec = matrix.run_one(_test("TriGood", "ghci_script"), args, out)
            self.assertEqual(rec["status"], "BLOCKED", rec)
            self.assertIn("BLOCKED:UNSUPPORTED_RUNNER", rec["detail"], rec)
            self.assertFalse(log.is_file())

    def test_unspawnable_compiler_fails_closed(self):
        with tempfile.TemporaryDirectory(prefix="p2neg-") as tmp:
            tmp = Path(tmp)
            ghcsource = _stage_tree(tmp)
            out = tmp / "out"
            (out / ".scratch").mkdir(parents=True)
            args = SimpleNamespace(
                way="normal", target="stock-ghc-oracle",
                ghcsource=str(ghcsource),
                compiler="/nonexistent-dir-xyz/ghc", test_timeout=60)
            rec = matrix.run_one(_test("TriGood", "compile"), args, out)
            self.assertEqual(rec["status"], "BLOCKED", rec)
            self.assertIn("BLOCKED:SPAWN_FAILED", rec["detail"], rec)


class _LiveHarness(unittest.TestCase):
    def setUp(self):
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned GHC available for live triad proof")
        self.ghc = ghc
        self.tmp = Path(tempfile.mkdtemp(prefix="p2live-"))
        self.addCleanup(shutil.rmtree, self.tmp, True)
        src_root = os.environ.get("GHC_JVM_SRC", "")
        cand = Path(src_root) if src_root else None
        if cand is None or not (cand / "libraries" / "base" / "tests").is_dir():
            fallback = Path(
                "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source")
            if (fallback / "libraries" / "base" / "tests").is_dir():
                cand = fallback
            else:
                self.skipTest("no GHC source with libraries/base/tests")
        self.ghcsource = cand
        self.out = self.tmp / "out"
        (self.out / ".scratch").mkdir(parents=True)

    def _args(self, way="normal"):
        return SimpleNamespace(
            way=way, target="stock-ghc-oracle", ghcsource=str(self.ghcsource),
            compiler=self.ghc, test_timeout=120)


def _catalog_entry(name):
    import json
    cat = json.loads(
        (REPO / "docs" / "testing" / "testsuite-catalog.json").read_text(
            encoding="utf-8"))
    for t in cat["tests"]:
        if t.get("n") == name and str(t.get("s", "")).startswith(
                "libraries/base"):
            return t
    return None


class BaseSevenLivePositiveTest(_LiveHarness):
    """The seven base tests verdict honestly live on the stock oracle."""

    def test_base_seven_pass_live(self):
        names = ["CatEntail", "CatPairs", "CLC149", "T23454", "T9111",
                 "T9586", "T9681"]
        for name in names:
            with self.subTest(name=name):
                entry = _catalog_entry(name)
                self.assertIsNotNone(entry, name)
                for way in ("normal", "optasm"):
                    with self.subTest(way=way):
                        rec = matrix.run_one(entry, self._args(way), self.out)
                        self.assertEqual(rec["status"], "PASS", rec)


if __name__ == "__main__":
    unittest.main()
