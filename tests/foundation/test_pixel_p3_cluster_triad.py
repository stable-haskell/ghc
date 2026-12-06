# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Batch-72 P3
``backpack`` / ``typecheck`` remaining cluster
(``testsuite-pixel`` P1 Wave-1, Slot 3).

Cluster (``docs/reports/testsuite-pixel-normal.json``,
``runtests:stock-stable-ghc:normal:9dfeef2bf`` vs
``runtests:temurin-jar:normal:9b964fb1c``; See Note [Canonical variant
keys]): 135 stock-PASS ``backpack`` rows ``FAIL`` (the canonical
coarse taxonomy subsumes the retired 79 ``BLOCKED`` + 56
``FAIL:COMPILE`` split; all honestly classified by
``test_pixel_backpack_cluster_triad`` -- the product has no Backpack
elaboration, so the lanes refuse with exit 2 naming ``--backpack``),
plus 10 stock-PASS rows ``FAIL`` whose helpers never
reached the sandbox: ``typecheck/should_run:T1735``,
``generics:T5462Yes1``/``T5462Yes2``/``T5462No1``, and
``qualifieddo/should_run:qdorun00[1-3,5-7]``. The canonical runner
evaluates the whole ``typecheck`` suite, so 971 stock-PASS typecheck
rows read ``FAIL`` on the canonical JVM row (backlog cluster
``ts-cluster-normal-typecheck-fail`` counts 966 against its own stock
oracle; both counts are pinned exactly below).  The rows this triad
owns stay exact: ``T1735`` (here) and ``T19667`` (``-fhpc``
coverage-lane product work) still ``FAIL``, while the former
``T13984`` (TH ``runQ``/quotation) and ``T22141g`` (``type
data``/``TypeData``) rows now ``PASS``. Staging was the only
sandbox-caused member, and the triad documents the other rows as
still-red for product reasons, not harness reasons.

Note [Canonical variant keys]
The pixel store retired the pre-canonical ``matrix:<sha>:<target>:<way>``
run IDs and the ``jvm-temurin`` / ``jvm-graal`` target labels (see
docs/architecture/COMPILER-VARIANTS.md and scripts/compiler_variants.py):
JVM evidence now arrives as ``runtests:<target>:<way>:<sha>`` rows under
the canonical ``temurin-jar`` / ``graal-jar`` / ``stock-stable-ghc``
keys with the coarse upstream verdict vocabulary (``FAIL`` / ``PASS`` /
``EXPECTED_BROKEN`` / ``UNEXPECTED_PASS``).  Pins below name those
canonical rows exactly.

Defect: ``run_full_testsuite_matrix.stage_sources`` copied only
declared files -- test-name prefix matches, ``mm``/``mc`` tops,
``ef``/``csrc``/``cs``/``c`` entries, ``hc``-named files -- and its
copy loop dropped every directory (``is_file`` gate). Upstream runs
each test with ``cwd=testdir``, so helper subdirectories
(``T1735_Help/``, ``Monad/``, ``GEnum/``/``GEq/``/``GFunctor/``) and
same-dir helpers sharing no filename prefix with the test
(``Vector.hs`` beside ``qdorun001.hs``) resolve through GHC's module
finder with no declaration. The sandbox therefore compiled without
them and died ``FAIL:COMPILE`` on a missing import -- reproduced
live: the pinned oracle GHC 9.14.1 reports ``GHC-87110`` (``Could not
find module T1735_Help.Basics``) on the helper-less layout and exits
0 on the fixed layout, for the identical ``T1735.hs``. The control
is exact: ``qdorun004`` (boot-library imports only, no local helpers)
is the sole ``qdorun`` row that already ``PASS``es on the JVM lane.

Fix (general, zero per-test special-casing, zero new product CLI
flags; Note [Import-directed helper-subdir staging] in
``scripts/run_full_testsuite_matrix.py``): explicit
``ef``/``csrc``/``cs``/``c`` directory entries stage as
layout-preserving trees, and an import-directed fixpoint stages
every suite-relative module the staged sources actually reference
(the test's own joined ``-i`` flags extend the search exactly like
GHC; bare ``-i`` never consumes a token). Unresolvable imports
(boot libraries) simply miss. The same probe exposed a second
defect, fixed alongside: the copy loop joined every catalog entry
onto the suite dir without confinement, so a ``..``/absolute entry
(or an escaping symlink) staged outside files into the sandbox
(``suite/../outside.hs`` and ``/etc/hosts`` both copied pre-fix).
``_confined_suite_file`` now resolves every suite-relative read and
keeps it inside the suite dir (the explicit ghcsource fallback keeps
its own allowlisted root); hidden entries, absolute and ``..``
paths, and escaping symlinks never stage, while in-suite symlinks
still resolve. Every write stays inside scratch, deterministically.

Scope (``INV-TEST-001..004``): the pixel run store and the
remediation backlog are untouched -- the representatives keep their
stored verdicts (a restage only affects future matrix runs, and the
backpack ``_fail``-lane ``FAIL:COMPILE`` policy stays as pinned by
``test_pixel_backpack_cluster_triad``). No oracle, threshold,
normalizer, or classification is weakened: previously absent files
are now present, no verdict is rewritten.

Live reproducers (all observed in-session): stock GHC 9.14.1
``-fno-code`` on ``T22141g``/``T13984`` (exit 0, stock-PASS premise),
on helper-less ``T1735`` (exit 1, ``GHC-87110`` x2), on fixed-layout
``T1735`` (exit 0, 6 units), ``qdorun001`` (exit 0),
``T5462Yes1`` with its recorded ``-iGEq -iGEnum -iGFunctor`` (exit
0), ``T19667`` with ``-fhpc`` in a writable cwd (exit 0), and the
script driver ``--backpack mini.bkp`` refusal (exit 2 naming the
flag).
"""

from __future__ import annotations

import glob
import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
sys.path.insert(0, str(SCRIPTS))

from run_full_testsuite_matrix import (  # noqa: E402
    backpack_lane_refused,
    stage_sources,
)

CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"
PIXEL = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
BACKLOG = REPO / "docs" / "reports" / "remediation-backlog.json"
DRIVER_PY = SCRIPTS / "jvm_unknown_java25_ghc.py"

PINNED_SRC = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
PINNED_TESTS = PINNED_SRC / "testsuite" / "tests"

# Canonical pair (See Note [Canonical variant keys] at the end of
# the module docstring for the retired pre-canonical IDs).
JVM_RUN = "runtests:temurin-jar:normal:9b964fb1c"
STOCK_RUN = "runtests:stock-stable-ghc:normal:9dfeef2bf"

BLOCKED_REPS = [
    "backpack/reexport:bkpreex01",
    "backpack/reexport:bkpreex02",
    "backpack/should_compile:bkp01",
]
FAIL_COMPILE_REPS = [
    "backpack/should_fail:bkpfail01",
    "backpack/should_fail:bkpfail03",
    "backpack/should_fail:bkpfail07",
]
# Stock-PASS ``typecheck`` rows still FAIL on the canonical JVM row.
TYPECHECK_FAIL = {
    "typecheck/should_run:T1735",
    "typecheck/should_run:T19667",
}
# Former members, now PASS on the canonical JVM row (pinned exactly).
TYPECHECK_NOW_PASS = {
    "typecheck/should_compile:T13984",
    "typecheck/should_compile:T22141g",
}
# The ten stock-PASS rows whose helpers never reached the sandbox.
HELPER_ROWS = [
    "typecheck/should_run:T1735",
    "generics:T5462Yes1",
    "generics:T5462Yes2",
    "generics:T5462No1",
    "qualifieddo/should_run:qdorun001",
    "qualifieddo/should_run:qdorun002",
    "qualifieddo/should_run:qdorun003",
    "qualifieddo/should_run:qdorun005",
    "qualifieddo/should_run:qdorun006",
    "qualifieddo/should_run:qdorun007",
]
# The control: boot-library imports only, already PASS on the JVM lane.
HELPER_CONTROL = "qualifieddo/should_run:qdorun004"


def _has_pinned_src() -> bool:
    return (PINNED_TESTS.is_dir()
            and CATALOG.is_file() and PIXEL.is_file())


def _find_oracle_ghc() -> Path | None:
    cands = sorted(glob.glob(
        "/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc"))
    for cand in cands:
        if Path(cand).is_file():
            return Path(cand)
    which = shutil.which("ghc")
    return Path(which) if which else None


def _pixel_outcomes():
    store = json.loads(PIXEL.read_text(encoding="utf-8"))
    runs = {r["run_id"]: r for r in store["runs"]}
    return runs[STOCK_RUN]["outcomes"], runs[JVM_RUN]["outcomes"]


def _catalog_rows():
    catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
    return {t["id"]: t for t in catalog["tests"]}


def _stage(tid, suite_subdir):
    rows = _catalog_rows()
    test = dict(rows[tid])
    staging = Path(tempfile.mkdtemp(prefix="p3clus-"))
    staged = stage_sources(PINNED_TESTS / suite_subdir, test, staging)
    return staging, staged


class PixelClusterAnatomyTest(unittest.TestCase):
    """Regression: the work-order cluster pinned from the run store."""

    def test_backpack_counts_and_representatives(self):
        stock, jvm = _pixel_outcomes()
        # Canonical taxonomy (See Note [Canonical variant keys]): the
        # retired BLOCKED / FAIL:COMPILE split is gone; every stock-PASS
        # backpack row reads FAIL on the canonical JVM row.
        failed = [k for k, v in stock.items()
                  if "backpack" in k and v == "PASS"
                  and jvm.get(k) == "FAIL"]
        self.assertEqual(len(failed), 135)
        for rep in BLOCKED_REPS:
            self.assertEqual(stock.get(rep), "PASS")
            self.assertEqual(jvm.get(rep), "FAIL")
        for rep in FAIL_COMPILE_REPS:
            self.assertEqual(stock.get(rep), "PASS")
            self.assertEqual(jvm.get(rep), "FAIL")

    def test_typecheck_fail_cluster_and_owned_rows(self):
        stock, jvm = _pixel_outcomes()
        got = {k for k, v in stock.items()
               if k.startswith("typecheck") and v == "PASS"
               and jvm.get(k) == "FAIL"}
        # The canonical runner evaluates the whole suite: 971
        # stock-PASS typecheck rows FAIL on the canonical JVM row
        # (the backlog's ``ts-cluster-normal-typecheck-fail`` counts
        # 966 against its own stock oracle run; both pins are exact).
        self.assertEqual(len(got), 971)
        for tid in TYPECHECK_FAIL:
            self.assertIn(tid, got)
        for tid in TYPECHECK_NOW_PASS:
            self.assertNotIn(tid, got)
            self.assertEqual(stock.get(tid), "PASS")
            self.assertEqual(jvm.get(tid), "PASS")
        backlog = json.loads(BACKLOG.read_text(encoding="utf-8"))
        items = {i["id"]: i for i in backlog["items"]}
        typed = items["ts-cluster-normal-typecheck-fail"]
        self.assertEqual(typed["evidence"]["affected_count"], 966)
        self.assertEqual(typed["evidence"]["latest_run_id"], JVM_RUN)

    def test_backlog_keeps_backpack_gap_cluster(self):
        backlog = json.loads(BACKLOG.read_text(encoding="utf-8"))
        items = {i["id"]: i for i in backlog["items"]}
        fail = items["ts-cluster-normal-backpack-fail"]
        self.assertEqual(fail["evidence"]["affected_count"], 135)

    def test_backpack_lane_still_refused_live(self):
        # Unchanged policy: the product driver has no Backpack
        # elaboration, so the lane refuses honestly (exit 2 naming the
        # flag) instead of fabricating a verdict.
        with tempfile.TemporaryDirectory(prefix="bkp-p3-") as tmp:
            proc = subprocess.run(
                [sys.executable, str(DRIVER_PY),
                 "--backpack", "mini.bkp", "-o", "mini.jar"],
                cwd=tmp, capture_output=True, text=True, timeout=120)
        self.assertEqual(proc.returncode, 2)
        self.assertIn("--backpack", proc.stderr)
        self.assertTrue(backpack_lane_refused(
            proc.returncode, proc.stdout, proc.stderr))
        # Stock's genuine elaboration failures never trigger the rule.
        self.assertFalse(backpack_lane_refused(
            1, "", "error: GHC-58481: unsatisfied signature hole"))


@unittest.skipUnless(_has_pinned_src(), "needs pinned GHC testsuite tree")
class HelperStagingRegressionTest(unittest.TestCase):
    """Regression: the previously absent helpers are now staged."""

    def test_t1735_helpers_staged_with_layout(self):
        staging, staged = _stage("typecheck/should_run:T1735",
                                 "typecheck/should_run")
        try:
            rels = sorted(str(p.relative_to(staging)) for p in staged)
            for expected in ("T1735.hs", "T1735_Help/Basics.hs",
                             "T1735_Help/Xml.hs", "T1735_Help/Context.hs",
                             "T1735_Help/Instances.hs",
                             "T1735_Help/State.hs"):
                self.assertIn(expected, rels)
        finally:
            shutil.rmtree(staging, ignore_errors=True)

    def test_qdorun_helpers_staged_and_control_clean(self):
        staging, staged = _stage("qualifieddo/should_run:qdorun001",
                                 "qualifieddo/should_run")
        try:
            rels = sorted(str(p.relative_to(staging)) for p in staged)
            self.assertIn("Monad/Graded.hs", rels)
            self.assertIn("Vector.hs", rels)
        finally:
            shutil.rmtree(staging, ignore_errors=True)
        # Control: boot-library imports only, so no helper subtree.
        staging, staged = _stage(HELPER_CONTROL,
                                 "qualifieddo/should_run")
        try:
            rels = [str(p.relative_to(staging)) for p in staged]
            self.assertNotIn("Monad/Graded.hs", rels)
            self.assertFalse([r for r in rels if "/" in r])
        finally:
            shutil.rmtree(staging, ignore_errors=True)

    def test_generics_helpers_staged(self):
        staging, staged = _stage("generics:T5462Yes1", "generics")
        try:
            rels = sorted(str(p.relative_to(staging)) for p in staged)
            self.assertIn("GEnum/Enum.hs", rels)
            self.assertIn("GEq/GEq1A.hs", rels)
            self.assertIn("GFunctor/GFunctor.hs", rels)
        finally:
            shutil.rmtree(staging, ignore_errors=True)
        staging, staged = _stage("generics:T5462No1", "generics")
        try:
            rels = sorted(str(p.relative_to(staging)) for p in staged)
            self.assertIn("GFunctor/GFunctor.hs", rels)
        finally:
            shutil.rmtree(staging, ignore_errors=True)

    def test_backpack_recipe_layout_unchanged(self):
        # Backpack recipes are self-contained single files: the fix
        # stages nothing extra there.
        staging, staged = _stage("backpack/should_fail:bkpfail01",
                                 "backpack/should_fail")
        try:
            rels = sorted(str(p.relative_to(staging)) for p in staged)
            self.assertEqual(rels, ["bkpfail01.bkp", "bkpfail01.stderr"])
        finally:
            shutil.rmtree(staging, ignore_errors=True)

    def test_all_ten_helper_rows_gain_layout_helpers(self):
        rows = _catalog_rows()
        for tid in HELPER_ROWS:
            test = dict(rows[tid])
            suite = Path(str(test.get("s", "")))
            staging = Path(tempfile.mkdtemp(prefix="p3clus-"))
            try:
                staged = stage_sources(PINNED_TESTS / suite, test,
                                       staging)
                rels = [str(p.relative_to(staging)) for p in staged]
                self.assertTrue(
                    [r for r in rels if "/" in r],
                    f"no layout-preserved helper staged for {tid}: "
                    f"{sorted(rels)}")
            finally:
                shutil.rmtree(staging, ignore_errors=True)


class ValidStagingShapesTest(unittest.TestCase):
    """Positive (+): valid general/boundary inputs across the fix."""

    def _synthetic(self, root: Path, hc: str = "") -> dict:
        (root / "Main.hs").write_text(
            "module Main where\nimport Helper.Sub\nimport Sibling\n"
            "import Lib.Thing\nmain :: IO ()\nmain = putStrLn ok\n",
            encoding="utf-8")
        sub = root / "Helper"
        sub.mkdir()
        (sub / "Sub.hs").write_text(
            "module Helper.Sub where\nimport Helper.Sub.Deep\n",
            encoding="utf-8")
        deep = sub / "Sub"
        deep.mkdir()
        (deep / "Deep.hs").write_text(
            "module Helper.Sub.Deep where\n", encoding="utf-8")
        (root / "Sibling.hs").write_text(
            "module Sibling where\n", encoding="utf-8")
        lib = root / "Lib"
        lib.mkdir()
        (lib / "Thing.hs").write_text(
            "module Lib.Thing where\n", encoding="utf-8")
        extra = root / "Extra"
        extra.mkdir()
        (extra / "Data.hs").write_text(
            "module Extra.Data where\n", encoding="utf-8")
        return {"n": "Main", "mm": "Main", "mc": [], "ef": ["Extra/"],
                "csrc": [], "cs": [], "c": [], "hc": hc}

    def test_subdir_sibling_ef_and_fixpoint(self):
        with tempfile.TemporaryDirectory(prefix="p3syn-") as tmp:
            suite = Path(tmp) / "suite"
            suite.mkdir()
            test = self._synthetic(suite)
            staging = Path(tmp) / "scratch"
            staging.mkdir()
            staged = stage_sources(suite, test, staging)
            rels = sorted(str(p.relative_to(staging)) for p in staged)
            for expected in ("Main.hs", "Helper/Sub.hs",
                             "Helper/Sub/Deep.hs", "Sibling.hs",
                             "Extra/Data.hs"):
                self.assertIn(expected, rels)

    def test_include_dir_search(self):
        with tempfile.TemporaryDirectory(prefix="p3syn-") as tmp:
            suite = Path(tmp) / "suite"
            suite.mkdir()
            test = self._synthetic(suite, hc="-iLib")
            (suite / "Main.hs").write_text(
                "module Main where\nimport Thing\nmain :: IO ()\n"
                "main = putStrLn ok\n",
                encoding="utf-8")
            (suite / "Lib").mkdir(exist_ok=True)
            (suite / "Lib" / "Thing.hs").write_text(
                "module Thing where\n", encoding="utf-8")
            staging = Path(tmp) / "scratch"
            staging.mkdir()
            staged = stage_sources(suite, test, staging)
            rels = sorted(str(p.relative_to(staging)) for p in staged)
            self.assertIn("Lib/Thing.hs", rels)

    def test_determinism(self):
        with tempfile.TemporaryDirectory(prefix="p3syn-") as tmp:
            suite = Path(tmp) / "suite"
            suite.mkdir()
            test = self._synthetic(suite)
            first, second = [], []
            for tag, out in (("a", first), ("b", second)):
                staging = Path(tmp) / f"scratch-{tag}"
                staging.mkdir()
                staged = stage_sources(suite, test, staging)
                out.extend(sorted(str(p.relative_to(staging))
                                  for p in staged))
            self.assertEqual(first, second)


class StagingRefusalTest(unittest.TestCase):
    """Negative (-): adversarial/malformed inputs fail closed."""

    def _suite(self, tmp: str) -> Path:
        suite = Path(tmp) / "suite"
        suite.mkdir(exist_ok=True)
        (suite / "Main.hs").write_text(
            "module Main where\nimport Data.Array\nimport Nope.Missing\n"
            "main :: IO ()\nmain = putStrLn ok\n",
            encoding="utf-8")
        return suite

    def test_escapes_hidden_and_symlink_refused(self):
        with tempfile.TemporaryDirectory(prefix="p3neg-") as tmp:
            suite = self._suite(tmp)
            (suite / ".hidden").mkdir()
            (suite / ".hidden" / "X.hs").write_text(
                "module X where\n", encoding="utf-8")
            outside = Path(tmp) / "outside.hs"
            outside.write_text("module Outside where\n",
                               encoding="utf-8")
            (suite / "evil.hs").symlink_to(outside)
            (suite / "inner.hs").symlink_to(suite / "Main.hs")
            test = {"n": "Main", "mm": "Main", "mc": [],
                    "ef": ["evil.hs", "inner.hs"],
                    "csrc": [], "cs": ["../outside.hs", "/etc/hosts",
                                       ".hidden"],
                    "c": "prose note, not a file", "hc": ""}
            staging = Path(tmp) / "scratch"
            staging.mkdir()
            staged = stage_sources(suite, test, staging)
            rels = sorted(str(p.relative_to(staging)) for p in staged)
            # The in-suite symlink resolves inside the suite, so it
            # stages; the escaping symlink, the ``..`` entry, the
            # absolute entry, and the hidden dir never do.
            self.assertEqual(rels, ["Main.hs", "inner.hs"])
            self.assertFalse((staging / "outside.hs").exists())
            self.assertFalse((staging / "evil.hs").exists())
            self.assertFalse((staging / "hosts").exists())
            self.assertFalse((staging / ".hidden").exists())

    def test_bare_i_consumes_nothing(self):
        with tempfile.TemporaryDirectory(prefix="p3neg-") as tmp:
            suite = self._suite(tmp)
            (suite / "Helper.hs").write_text(
                "module Helper where\n", encoding="utf-8")
            # A bare ``-i`` is GHC OptPrefix (adds an empty path and
            # consumes nothing): the next token stays a flag, never a
            # staged directory.
            test = {"n": "Main", "mm": "Main", "mc": [], "ef": [],
                    "csrc": [], "cs": [], "c": [],
                    "hc": "-i Helper"}
            staging = Path(tmp) / "scratch"
            staging.mkdir()
            staged = stage_sources(suite, test, staging)
            rels = sorted(str(p.relative_to(staging)) for p in staged)
            self.assertEqual(rels, ["Main.hs"])

    def test_missing_suite_dir_stages_nothing(self):
        with tempfile.TemporaryDirectory(prefix="p3neg-") as tmp:
            staging = Path(tmp) / "scratch"
            staging.mkdir()
            staged = stage_sources(Path(tmp) / "no-such-suite",
                                   {"n": "Main"}, staging)
            self.assertEqual(staged, [])


@unittest.skipUnless(_has_pinned_src() and _find_oracle_ghc() is not None,
                     "needs pinned GHC tree and oracle ghc")
class OracleStagingAgreementTest(unittest.TestCase):
    """Positive (+): the oracle agrees the sandbox caused the signal."""

    def test_qdorun001_old_layout_fails_new_passes(self):
        ghc = _find_oracle_ghc()
        assert ghc is not None
        src = PINNED_TESTS / "qualifieddo" / "should_run" / "qdorun001.hs"
        with tempfile.TemporaryDirectory(prefix="p3old-") as old:
            shutil.copy2(src, Path(old) / "qdorun001.hs")
            proc = subprocess.run(
                [str(ghc), "-fno-code", "qdorun001.hs"],
                cwd=old, capture_output=True, text=True, timeout=180)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("GHC-87110", proc.stderr)
        staging = Path(tempfile.mkdtemp(prefix="p3new-"))
        try:
            rows = _catalog_rows()
            staged = stage_sources(
                PINNED_TESTS / "qualifieddo" / "should_run",
                dict(rows["qualifieddo/should_run:qdorun001"]), staging)
            self.assertTrue(
                (staging / "Monad" / "Graded.hs").is_file())
            proc = subprocess.run(
                [str(ghc), "-fno-code", "qdorun001.hs"],
                cwd=str(staging), capture_output=True, text=True,
                timeout=180)
            self.assertEqual(proc.returncode, 0, proc.stderr)
        finally:
            shutil.rmtree(staging, ignore_errors=True)


if __name__ == "__main__":
    unittest.main()
