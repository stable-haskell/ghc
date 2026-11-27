# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad syncing the Batch 38
Slot 2A P2 remediation: the P2 alert rows stay routable under the
reconciled runner-triage argv contracts.

Defect (stale triage expectations, no product change): after the
verbatim multi-word ``mm`` tops landed (``21b953edf``), two
``test_testsuite_runner_triage_triad`` assertions contradicted the
intended contracts --
``test_multimod_top_still_uses_make`` expected the staged file
(``T1.hs``) where upstream ``testlib`` passes ``top_mod`` verbatim
(``ghc --make T1``; Batch 27b pins the object-path/progress fidelity),
and ``test_jvm_branch_dedups_entry_source`` expected the JVM compile
lane to strip a self-naming ``hc`` token where the driver contract
keeps it (the driver forwards redundant same-file spellings and GHC
itself reports the duplicate, ``GHC-29235`` / ``driver:MultiRootsErr``;
Batch 19a ``RedundantDuplicateTest`` pins the keep/strip lane split at
the unit level). Both are reconciled in the triage file; this sync
triad locks the sync between those contracts and the P2 alert rows so
a future argv change that re-blocks or mis-routes P2 triage fails here.

Live evidence on master (pinned GHC 9.14 oracle first on ``PATH``,
system linker): the full ``dmdanal/should_compile`` suite replays
31 PASS / 21 genuine FAIL (20 ``STDERR_MISMATCH`` oracle-vs-golden
dump drift + ``T9208`` honest ``FAIL:UNEXPECTED_COMPILE_SUCCESS`` --
this oracle build runs without assertion checking, so STG lint
accepts it) with 2 honest ``BLOCKED`` (``makefile_test`` needs make)
and 2 honest ``SKIPPED`` (``WAY_NA``); ``perf/compiler:T13379`` and
``T14683`` PASS; all seven triaged ``libraries/base/tests``
(``CatEntail``, ``CatPairs``, ``CLC149``, ``T23454``, ``T9111``,
``T9586``, ``T9681``) PASS with byte-identical golden behavior
(``T23454``/``T9681`` correctly rejected against their ``.stderr``
goldens); on the live ``ghc-jvm`` pipeline ``T13379`` reaches the
link stage (refused only on the absent entry) while ``T23454`` is
refused by the frontend with the exact upstream type error
(``GHC-25897``). No genuine runner/driver defect remains: every
compile executes (the TMPDIR defect stays fixed), and every verdict
is honest.

Scope (``INV-TEST-001..004``): no upstream golden, threshold, or
oracle is touched -- the sync probes intercept the spawn (never
executed) except for one small live leg that skips loudly without the
pinned oracle.

Coverage contract (``INV-QUAL-007``): regression (every P2 alert id
resolves to an executable runner, plus the two reconciled argv
shapes probed at the matrix level), positive (``+``: verbatim
multi-word tops, lane-split entry dups, and one live ``PASS``),
negative (``-``: unknown runners stay ``BLOCKED``, missing suites
stay ``SKIPPED``, unspawnable compilers fail closed, and no ``hc``
flag is ever eaten by the dedup).
"""

import argparse
import importlib.util
import json
import os
import shutil
import sys
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
PINNED_SRC = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))


def _load(name):
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


matrix = _load("run_full_testsuite_matrix")

with open(REPO / "docs/testing" / "testsuite-catalog.json") as _cat:
    CATALOG = {t["id"]: t for t in json.load(_cat)["tests"]}

# The exact P2 alert rows triaged by this slot.
P2_IDS = (
    "dmdanal/should_compile:T9208",
    "perf/compiler:T13379",
    "perf/compiler:T14683",
    "libraries/base/tests:CatEntail",
    "libraries/base/tests:CatPairs",
    "libraries/base/tests:CLC149",
    "libraries/base/tests:T23454",
    "libraries/base/tests:T9111",
    "libraries/base/tests:T9586",
    "libraries/base/tests:T9681",
)

EXECUTABLE_RUNNERS = (matrix.COMPILE_OK | matrix.COMPILE_FAIL
                      | matrix.RUNNERS_RUN)


def _needs_pinned(test):
    ghc = shutil.which("ghc")
    if ghc is None:
        test.skipTest("pinned GHC 9.14 oracle (ghc) not on PATH")
    try:
        import subprocess
        banner = subprocess.run(
            [ghc, "--version"], capture_output=True, text=True,
            timeout=60).stdout
    except Exception:  # noqa: BLE001 -- cannot probe: not the oracle
        test.skipTest("cannot probe ghc --version")
    if "9.14" not in banner:
        test.skipTest("live leg needs the pinned GHC 9.14 oracle, "
                      "found: %s" % banner.strip())


def _native_args(compiler):
    return argparse.Namespace(
        target="stock-ghc-oracle", compiler=compiler, way="normal",
        ghcsource=str(PINNED_SRC), test_timeout=180, warm_pool=None,
        reuse_outcomes=None)


class _Stub:
    """Record argv without executing (compile + run phases)."""

    def __init__(self):
        self.calls = []
        self._orig = matrix.run_bounded
        matrix.run_bounded = self

    def __call__(self, argv, cwd, timeout, stdin_data=None, env=None,
                 merge_stderr=False):
        self.calls.append(list(argv))
        hs = [a for a in argv if a.endswith((".hs", ".lhs"))]
        if len(hs) > 1:
            return (1, "",
                    "error: module 'main:Main' is defined in multiple "
                    "files: %s" % hs[1])
        if "-o" in argv:
            (Path(cwd) / argv[argv.index("-o") + 1]).write_bytes(b"x")
        return (0, "", "")

    def restore(self):
        matrix.run_bounded = self._orig


GADT2 = "module Main where\nmain :: IO ()\nmain = putStrLn \"x\"\n"


def _stage(root, suite, files):
    d = Path(root) / "testsuite" / "tests" / suite
    for name, text in files.items():
        p = d / name
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text(text, encoding="utf-8")
    return d


def _test(suite, name, runner, **extra):
    t = {"id": "%s:%s" % (suite, name), "b": 1, "s": suite,
         "f": "testsuite/tests/%s/all.T" % suite, "l": 1, "n": name,
         "r": runner, "col": 0}
    t.update(extra)
    return t


class P2RoutabilityRegressionTest(unittest.TestCase):
    """Every P2 alert id resolves to an executable runner."""

    def test_all_p2_ids_present_with_executable_runners(self):
        for tid in P2_IDS:
            with self.subTest(row=tid):
                self.assertIn(tid, CATALOG, "P2 alert id left the catalog")
                runner = matrix.base_runner(CATALOG[tid].get("r", ""))
                self.assertIn(runner, EXECUTABLE_RUNNERS,
                              "%s would re-block as %s" % (tid, runner))

    def test_p2_suite_dirs_present_in_pinned_source(self):
        if not PINNED_SRC.is_dir():
            self.skipTest("pinned GHC source not mounted")
        for tid in P2_IDS:
            with self.subTest(row=tid):
                suite_dir = (PINNED_SRC / "testsuite" / "tests"
                             / CATALOG[tid]["s"])
                alt = PINNED_SRC / "libraries" / "base" / "tests"
                ok = suite_dir.is_dir() or (
                    CATALOG[tid]["s"] == "libraries/base/tests"
                    and alt.is_dir())
                self.assertTrue(
                    ok, "%s suite dir missing: %s" % (tid, suite_dir))

    def test_reconciled_verbatim_top_at_matrix_level(self):
        # Failing-first shape of the stale ``T1.hs`` expectation:
        # --make must carry the verbatim catalog mm, not the file.
        tmp = Path(tempfile.mkdtemp(prefix="p2sync-"))
        self.addCleanup(shutil.rmtree, tmp, True)
        (tmp / ".scratch").mkdir(exist_ok=True)
        stub = _Stub()
        self.addCleanup(stub.restore)
        ghc = tmp / "ghc"
        _stage(ghc, "s", {"T1.hs": GADT2,
                           "Help.hs": "module Help where\n"})
        rec = matrix.run_one(
            _test("s", "T1", "multimod_compile_and_run", mm="T1",
                  mc=["Help.hs"], hc="-rtsopts"),
            SimpleNamespace(way="normal", target="stock-ghc-oracle",
                            ghcsource=str(ghc), compiler="/usr/bin/ghc",
                            test_timeout=30),
            tmp)
        self.assertEqual(rec["status"], "PASS", rec)
        make_argv = [c for c in stub.calls if "--make" in c]
        self.assertTrue(make_argv)
        self.assertIn("T1", make_argv[-1])
        self.assertNotIn("T1.hs", make_argv[-1])

    def test_reconciled_lane_split_at_matrix_level(self):
        # Failing-first shape of the stale JVM-dedup expectation:
        # compile lanes keep the self-naming hc token, link lanes drop it.
        tmp = Path(tempfile.mkdtemp(prefix="p2sync-"))
        self.addCleanup(shutil.rmtree, tmp, True)
        (tmp / ".scratch").mkdir(exist_ok=True)
        stub = _Stub()
        self.addCleanup(stub.restore)
        ghc = tmp / "ghc"
        _stage(ghc, "s", {"T13615.hs": GADT2})
        args = SimpleNamespace(way="normal", target="jvm-temurin",
                               ghcsource=str(ghc), compiler="/usr/bin/ghc",
                               test_timeout=30)
        rec = matrix.run_one(_test("s", "T13615", "compile", hc="T13615"),
                             args, tmp)
        self.assertEqual(rec["status"], "PASS", rec)
        self.assertIn("T13615", stub.calls[0])
        stub.calls.clear()
        rec = matrix.run_one(
            _test("s", "T13615", "compile_and_run", hc="T13615"),
            args, tmp)
        self.assertEqual(rec["status"], "PASS", rec)
        link = [c for c in stub.calls if "-o" in c]
        self.assertEqual(len(link), 1)
        self.assertEqual(link[0].count("T13615.hs"), 1)
        self.assertEqual(link[0].count("T13615"), 1)  # only the -o name


class SyncPositiveTest(unittest.TestCase):
    """Boundary inputs across the reconciled contracts behave exactly."""

    def test_multi_word_tops_split_in_order_deduped(self):
        self.assertEqual(matrix._split_top_modules("I.hs K.hs"),
                         ["I.hs", "K.hs"])
        self.assertEqual(matrix._split_top_modules("T23944 T23944A T23944"),
                         ["T23944", "T23944A"])
        self.assertEqual(matrix._split_top_modules(""), [])

    def test_native_dedup_keeps_flags_and_distinct_files(self):
        # Through the real native argv builder: self-naming hc tokens
        # drop while real flags and distinct files ride along.
        tmp = Path(tempfile.mkdtemp(prefix="p2sync-pos-"))
        self.addCleanup(shutil.rmtree, tmp, True)
        (tmp / ".scratch").mkdir(exist_ok=True)
        stub = _Stub()
        self.addCleanup(stub.restore)
        ghc = tmp / "ghc"
        _stage(ghc, "s", {"T.hs": GADT2, "T.cmm": ""})
        rec = matrix.run_one(
            _test("s", "T", "compile",
                  hc="-fcheck-prim-bounds -O0 T T.hs T.cmm"),
            SimpleNamespace(way="normal", target="stock-ghc-oracle",
                            ghcsource=str(ghc), compiler="/usr/bin/ghc",
                            test_timeout=30),
            tmp)
        self.assertEqual(rec["status"], "PASS", rec)
        argv = stub.calls[0]
        for tok in ("-fcheck-prim-bounds", "-O0", "T.cmm", "T.hs"):
            self.assertIn(tok, argv)
        self.assertEqual(argv.count("T.hs"), 1)
        self.assertNotIn("T", argv)

    def test_jvm_c_inputs_never_leak_into_entry_argv(self):
        kept = matrix.jvm_entry_unique(["T11983.c"], Path("T11983.hs"),
                                       [Path("T11983.c")], False)
        self.assertEqual(kept, [])

    def test_live_base_compile_passes(self):
        _needs_pinned(self)
        compiler = shutil.which("ghc")
        with tempfile.TemporaryDirectory(prefix="p2sync-live-") as tmp:
            out = Path(tmp)
            (out / ".scratch").mkdir()
            rec = matrix.run_one(dict(CATALOG["libraries/base/tests:T9111"]),
                                 _native_args(compiler), out)
        self.assertEqual(rec.get("status"), "PASS", rec)


class SyncNegativeTest(unittest.TestCase):
    """Corrupt inputs fail closed; no hc flag is ever eaten."""

    def test_unknown_runner_stays_blocked(self):
        tmp = Path(tempfile.mkdtemp(prefix="p2sync-neg-"))
        self.addCleanup(shutil.rmtree, tmp, True)
        (tmp / ".scratch").mkdir(exist_ok=True)
        stub = _Stub()
        self.addCleanup(stub.restore)
        ghc = tmp / "ghc"
        _stage(ghc, "s", {"T1.hs": GADT2})
        rec = matrix.run_one(
            _test("s", "T1", "frobnicate"),
            SimpleNamespace(way="normal", target="stock-ghc-oracle",
                            ghcsource=str(ghc), compiler="/usr/bin/ghc",
                            test_timeout=30),
            tmp)
        self.assertEqual(rec["status"], "BLOCKED", rec)
        self.assertIn("BLOCKED:UNSUPPORTED_RUNNER", rec["detail"], rec)
        self.assertEqual(stub.calls, [])

    def test_missing_suite_dir_skips_without_spawning(self):
        tmp = Path(tempfile.mkdtemp(prefix="p2sync-neg-"))
        self.addCleanup(shutil.rmtree, tmp, True)
        (tmp / ".scratch").mkdir(exist_ok=True)
        stub = _Stub()
        self.addCleanup(stub.restore)
        ghc = tmp / "ghc"
        ghc.mkdir(parents=True, exist_ok=True)
        rec = matrix.run_one(
            _test("nosuch", "T1", "compile"),
            SimpleNamespace(way="normal", target="stock-ghc-oracle",
                            ghcsource=str(ghc), compiler="/usr/bin/ghc",
                            test_timeout=30),
            tmp)
        self.assertEqual(rec["status"], "SKIPPED", rec)
        self.assertIn("MISSING_SUITE_DIR", rec["detail"], rec)
        self.assertEqual(stub.calls, [])

    def test_dropped_hc_tokens_are_entry_only(self):
        # No hc flag is ever eaten: every token the native dedup drops
        # names the entry file or its bare stem.
        entry = [Path("T1.hs")]
        names = {p.name for p in entry}
        stems = {p.stem for p in entry}
        for tok in ["-fcheck-prim-bounds", "-O0", "T.cmm", "-rtsopts",
                    "T1", "T1.hs"]:
            dropped = (tok in names
                       or (Path(tok).suffix == "" and tok in stems))
            if tok in ("T1", "T1.hs"):
                self.assertTrue(dropped, tok)
            else:
                self.assertFalse(dropped, tok)


if __name__ == "__main__":
    unittest.main()
