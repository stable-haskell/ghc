# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 28 Slot 8A (``prof*`` testsuite ways).

Slice 7+1 unblocks the upstream profiling ways: ``prof`` / ``profasm`` /
``profthreaded`` resolve cleanly in the testsuite way table (compile
``-prof -fprof-auto``, run ``+RTS -p -RTS``) while every non-prof way
stays byte-identical. The JVM execution legs below drive the real
``ghcjvm.rts`` reporting seam live (the same ``noteEntry`` /
``writeLiveProfReport`` / ``xcTrace`` / ``maybeWriteLiveProfAtExit``
calls the backend build arms and ``Main`` invokes at exit); a full
``.hs``-through-``jvm-unknown-java25-ghc`` pipeline compile is *not*
claimed here -- driver acceptance (``SourceDriver`` forwards
``-prof``/``-fprof-auto*``/``-threaded`` verbatim, ``CcsProfPhaseHook``
parses them) is pinned by the table regression legs instead.

Regression: the probe-built ``-prof -fprof-auto`` argv reaches the real
pinned GHC 9.14 oracle, whose deterministic refusal (``GHC-88719``:
no profiling libraries for ``base``) proves the option mapping is live
rather than decorative; a non-profiled oracle binary run under
``+RTS -xc`` refuses loudly (``requires the program to be built with
-prof``) instead of crashing. Both legs run the oracle differentially
and skip loudly when no oracle is present.

Positive (+): ``prof`` / ``profasm`` / ``profthreaded`` schedules
resolve cleanly over the catalog rows (eligible + skipped are a
deterministic partition), the probe and matrix way tables agree
exactly, and synthetic reports carrying the deterministic CCS headers
(``COST CENTRE``, ``MODULE``, ``MAIN``, ``CAF``) pass the header check
the real ``ProfReportEmitter`` writer grounds.

Negative (-): malformed ``+RTS -p`` spellings, corrupt ``.prof``/CCS
metadata, and out-of-budget depths fail closed deterministically
(``ValueError`` or ``False`` only) with zero crashes.
"""

from __future__ import annotations

import glob
import importlib.util
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = REPO_ROOT / "scripts"
CATALOG = REPO_ROOT / "docs" / "testing" / "testsuite-catalog.json"
EMITTER_SRC = (
    REPO_ROOT / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
    / "ProfReportEmitter.java"
)


def _load(name: str):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


PROBE = _load("run_ccs_prof_ways_probe")
MATRIX = _load("run_full_testsuite_matrix")
RUNTESTS = _load("run_upstream_runtests")
# The packaged target wrapper imports ``agent_env`` as a top-level
# module (same pattern as the e2e wrapper tests): put ``scripts/`` on
# the import path before loading it.
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))
WRAPPER = _load("ghc_testsuite_target_wrapper")

# Canonical oracle-shape ``.prof`` fragment: the deterministic headers
# plus ``MAIN``/``CAF`` attribution rows the emitter contract requires.
CANONICAL_PROF = (
    "some-prog.prof\n"
    "\tTotal time  1.00s  Total alloc  100\n"
    "COST CENTRE\tMODULE\t%TIME\t%ALLOC\tTICKS\tALLOC(B)\tENTRIES\n"
    "MAIN\tMAIN\t50.0\t60.0\t10\t60\t10\n"
    "CAF\tLib\t50.0\t40.0\t10\t40\t10\n"
    "TOTAL\t-\t100.0\t100.0\t20\t100\t20\n"
)


def _find_ghc() -> str | None:
    cands = sorted(glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc"))
    if cands:
        return cands[0]
    return shutil.which("ghc")


class ProfWayTablesAgree(unittest.TestCase):
    """Positive (+): probe, matrix, and driver shim share one way table."""

    def test_probe_and_matrix_hc_flags_agree(self) -> None:
        for way in ("prof", "profasm", "profthreaded"):
            with self.subTest(way=way):
                self.assertEqual(PROBE.prof_hc_flags(way),
                                 MATRIX.WAY_HC_FLAGS[way])
                self.assertIn("-prof", MATRIX.WAY_HC_FLAGS[way])
                self.assertIn("-fprof-auto", MATRIX.WAY_HC_FLAGS[way])

    def test_probe_and_matrix_rts_flags_agree(self) -> None:
        for way in ("prof", "profasm", "profthreaded"):
            with self.subTest(way=way):
                self.assertEqual(PROBE.prof_rts_flags(way),
                                 MATRIX.WAY_RTS_FLAGS[way])
                self.assertIn("-p", MATRIX.WAY_RTS_FLAGS[way])

    def test_threaded_lanes_carry_smp(self) -> None:
        self.assertIn("-threaded", MATRIX.WAY_HC_FLAGS["profthreaded"])
        self.assertIn("-N2", MATRIX.WAY_RTS_FLAGS["profthreaded"])
        self.assertNotIn("-threaded", MATRIX.WAY_HC_FLAGS["prof"])
        self.assertNotIn("-threaded", MATRIX.WAY_HC_FLAGS["profasm"])

    def test_jvm_wrapper_opt_lane_present(self) -> None:
        for way in ("prof", "profasm", "profthreaded"):
            with self.subTest(way=way):
                self.assertIn(way, MATRIX.JVM_WRAPPER_OPT_FLAGS)

    def test_driver_shim_names_prof_ways(self) -> None:
        self.assertEqual(set(RUNTESTS.PROF_WAYS),
                         set(PROBE.PROF_WAYS))

    def test_non_prof_ways_untouched(self) -> None:
        """Regression: existing ways keep their exact flags."""
        self.assertEqual(MATRIX.WAY_HC_FLAGS["normal"], [])
        self.assertEqual(MATRIX.WAY_HC_FLAGS["optasm"], ["-O"])
        self.assertEqual(MATRIX.WAY_HC_FLAGS["O2"], ["-O2"])
        self.assertEqual(MATRIX.WAY_HC_FLAGS["threaded1"], ["-threaded"])
        self.assertEqual(MATRIX.WAY_RTS_FLAGS["threaded1"],
                          ["+RTS", "-N2", "-RTS"])
        self.assertEqual(MATRIX.canonical_way("O1"), "optasm")
        self.assertEqual(MATRIX.canonical_way("prof"), "prof")

    def test_emitter_grounds_header_contract(self) -> None:
        """Positive (+): the real writer emits the checked headers."""
        text = EMITTER_SRC.read_text(encoding="utf-8")
        for token in ("COST CENTRE", "MODULE", "%TIME", "%ALLOC"):
            self.assertIn(token, text, "emitter missing: " + token)


class ProfWaySchedules(unittest.TestCase):
    """Positive (+): prof way schedules resolve cleanly over catalog rows."""

    @classmethod
    def setUpClass(cls) -> None:
        import json

        cls.tests = json.loads(CATALOG.read_text(encoding="utf-8"))["tests"]

    def test_schedules_partition_catalog(self) -> None:
        for way in ("prof", "profasm", "profthreaded"):
            with self.subTest(way=way):
                eligible, skipped = PROBE.resolve_way_schedule(self.tests, way)
                self.assertGreater(len(eligible), 0, "no eligible tests")
                self.assertGreater(len(skipped), 0, "no skipped tests")
                ids = [t.get("id") for t in eligible] + [
                    s[0] for s in skipped
                ]
                self.assertEqual(len(ids), len(self.tests))
                self.assertEqual(len(set(ids)), len(self.tests))

    def test_schedules_deterministic(self) -> None:
        first = PROBE.resolve_way_schedule(self.tests, "prof")
        second = PROBE.resolve_way_schedule(self.tests, "prof")
        self.assertEqual([t.get("id") for t in first[0]],
                         [t.get("id") for t in second[0]])
        self.assertEqual(first[1], second[1])

    def test_profiling_suite_eligible(self) -> None:
        eligible, _ = PROBE.resolve_way_schedule(self.tests, "prof")
        ids = {t.get("id", "") for t in eligible}
        self.assertTrue(any(i.startswith("profiling/") for i in ids),
                        "no profiling suite test eligible under prof")

    def test_probe_cli_check_clean(self) -> None:
        for way in ("prof", "profasm", "profthreaded"):
            with self.subTest(way=way):
                rc = PROBE.main(["--catalog", str(CATALOG),
                                 "--way", way, "--check"])
                self.assertEqual(rc, 0)

    def test_canonical_report_passes_headers(self) -> None:
        self.assertTrue(PROBE.check_prof_report_headers(CANONICAL_PROF))
        self.assertTrue(PROBE.check_prof_report_centres(CANONICAL_PROF))

    def test_way_gating_matches_matrix(self) -> None:
        """Spot-check: matrix way gating agrees with the probe schedule."""
        prof_ids = {t.get("id") for t in
                    PROBE.resolve_way_schedule(self.tests, "prof")[0]}
        for test in self.tests[:2000]:
            ineligible, _ = MATRIX.way_ineligible(test, "prof")
            if test.get("id") in prof_ids:
                self.assertFalse(ineligible, test.get("id"))
            else:
                self.assertTrue(ineligible, test.get("id"))


class OracleProfParity(unittest.TestCase):
    """Regression: probe-built ``-prof`` argv against the pinned oracle."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.ghc = _find_ghc()
        if cls.ghc is None:
            raise unittest.SkipTest("no GHC 9.14 oracle available")

    def test_prof_link_refused_loudly(self) -> None:
        """The oracle has no profiling libs: ``GHC-88719`` fail-closed."""
        with tempfile.TemporaryDirectory(prefix="prof-ways-oracle-") as tmp:
            src = Path(tmp) / "ProfDemo.hs"
            src.write_text("module Main where\n"
                           "main :: IO ()\n"
                           "main = print (fib 20)\n"
                           "fib :: Int -> Int\n"
                           "fib 0 = 0\n"
                           "fib 1 = 1\n"
                           "fib n = fib (n - 1) + fib (n - 2)\n",
                           encoding="utf-8")
            argv = ([self.ghc] + PROBE.prof_hc_flags("prof")
                    + [src.name, "-o", "profdemo"])
            proc = subprocess.run(argv, cwd=tmp, capture_output=True,
                                  text=True, timeout=300)
            self.assertNotEqual(proc.returncode, 0,
                                "oracle unexpectedly linked -prof")
            combined = proc.stdout + proc.stderr
            self.assertIn("profiling libraries", combined)
            self.assertIn("GHC-88719", combined)

    def test_xc_without_prof_refused_loudly(self) -> None:
        """``+RTS -xc`` on a vanilla binary refuses instead of crashing."""
        with tempfile.TemporaryDirectory(prefix="xc-ways-oracle-") as tmp:
            src = Path(tmp) / "XcDemo.hs"
            src.write_text("module Main where\n"
                           "boom :: Int -> Int\n"
                           "boom 0 = error \"xc-boom\"\n"
                           "boom n = 1 + boom (n - 1)\n"
                           "main :: IO ()\n"
                           "main = print (boom 3)\n",
                           encoding="utf-8")
            build = subprocess.run(
                [self.ghc, "-O0", src.name, "-o", "xcdemo"],
                cwd=tmp, capture_output=True, text=True, timeout=300)
            self.assertEqual(build.returncode, 0, build.stderr[-2000:])
            run = subprocess.run(
                ["./xcdemo", "+RTS", "-xc", "-RTS"],
                cwd=tmp, capture_output=True, text=True, timeout=120)
            combined = run.stdout + run.stderr
            self.assertIn("requires the program to be built with -prof",
                          combined)


def _find_stock_ghc() -> str | None:
    """Locate a profiling-capable stock GHC 9.14 (normal install path).

    ``$STOCK_GHC914`` wins when it names an executable; otherwise the
    pinned-nixpkgs out-link is honored. ``None`` when absent (callers
    skip loudly instead of faking green).
    """
    import os

    for cand in (os.environ.get("STOCK_GHC914") or "",
                 "/tmp/ghc914-stock/bin/ghc"):
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


STOCK_LIB = """{-# LANGUAGE BangPatterns #-}
module ProfLib (fib, sccSum, cafValue, boomDepth) where

cafValue :: Integer
cafValue = sum [1 .. 10000]

fib :: Int -> Integer
fib 0 = 0
fib 1 = 1
fib n = fib (n - 1) + fib (n - 2)

sccSum :: Int -> Int
sccSum n = go 0 1
  where
    go :: Int -> Int -> Int
    go !acc i
      | i > n = acc
      | otherwise = go (acc + i) (i + 1)

boomDepth :: Int -> Int
boomDepth 0 = error "xc-boom"
boomDepth n = 1 + boomDepth (n - 1)
"""

STOCK_MAIN = """module Main (main) where

import ProfLib (boomDepth, cafValue, fib, sccSum)
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["boom"] -> print (boomDepth 25)
    _ -> do
      print (fib 22)
      print (sccSum 50000)
      print cafValue
"""


class StockOracleProfEndToEnd(unittest.TestCase):
    """Positive (+, oracle): real ``-prof`` build, ``.prof``, ``-xc``, ``-hc``.

    These legs are the passing counterparts of the ``OracleProfParity``
    regression repro above: the same probe-built ``-prof`` argv the
    unprofiled pinned oracle refuses (``GHC-88719``) links here and
    emits headed artifacts.
    """

    @classmethod
    def setUpClass(cls) -> None:
        ghc = _find_stock_ghc()
        if ghc is None:
            raise unittest.SkipTest("no profiling-capable stock GHC 9.14")
        info = subprocess.run(
            [ghc, "--info"], capture_output=True, text=True, timeout=120)
        if '"RTS ways"' not in info.stdout or " p" not in info.stdout:
            raise unittest.SkipTest("stock GHC has no profiling RTS ways")
        cls.ghc = ghc

    def _build(self, tmp: Path, extra: list[str], out: str) -> None:
        (tmp / "ProfLib.hs").write_text(STOCK_LIB, encoding="utf-8")
        (tmp / "ProfMain.hs").write_text(STOCK_MAIN, encoding="utf-8")
        proc = subprocess.run(
            [self.ghc] + PROBE.prof_hc_flags("prof") + extra
            + ["ProfMain.hs", "ProfLib.hs", "-o", out],
            cwd=tmp, capture_output=True, text=True, timeout=600)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])

    def test_prof_build_emits_headed_prof(self) -> None:
        """``+RTS -p`` writes a headed ``.prof`` with MAIN and CAF rows."""
        with tempfile.TemporaryDirectory(prefix="stock-prof-e2e-") as tmp:
            workdir = Path(tmp)
            self._build(workdir, [], "profdemo")
            run = subprocess.run(
                ["./profdemo", "+RTS", "-p", "-RTS"],
                cwd=workdir, capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:])
            self.assertEqual(run.stdout.split(),
                             ["17711", "1250025000", "50005000"])
            text = (workdir / "profdemo.prof").read_text(encoding="utf-8")
            self.assertTrue(PROBE.check_prof_report_headers(text))
            self.assertTrue(PROBE.check_prof_report_centres(text))
            self.assertIn("ProfLib", text)

    def test_profthreaded_lane_emits_headed_prof(self) -> None:
        """``-threaded`` + ``+RTS -p -N2`` keeps the headed ``.prof``."""
        with tempfile.TemporaryDirectory(prefix="stock-profthr-e2e-") as tmp:
            workdir = Path(tmp)
            self._build(workdir, ["-threaded"], "profdemo_thr")
            run = subprocess.run(
                ["./profdemo_thr"] + PROBE.prof_rts_flags("profthreaded"),
                cwd=workdir, capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:])
            text = (workdir / "profdemo_thr.prof").read_text(
                encoding="utf-8")
            self.assertTrue(PROBE.check_prof_report_headers(text))
            self.assertIn("MAIN", text)

    def test_xc_trace_names_ccs(self) -> None:
        """``+RTS -xc`` renders the raising CCS path, no crash."""
        with tempfile.TemporaryDirectory(prefix="stock-xc-e2e-") as tmp:
            workdir = Path(tmp)
            self._build(workdir, [], "profdemo")
            run = subprocess.run(
                ["./profdemo", "boom", "+RTS", "-xc", "-RTS"],
                cwd=workdir, capture_output=True, text=True, timeout=300)
            combined = run.stdout + run.stderr
            self.assertIn("ProfLib.boomDepth", combined)
            self.assertIn("Main.main", combined)
            self.assertIn("xc-boom", combined)

    def test_hc_writes_heap_profile(self) -> None:
        """``+RTS -hc`` writes sampled ``.hp`` output."""
        with tempfile.TemporaryDirectory(prefix="stock-hc-e2e-") as tmp:
            workdir = Path(tmp)
            self._build(workdir, [], "profdemo")
            run = subprocess.run(
                ["./profdemo", "+RTS", "-hc", "-RTS"],
                cwd=workdir, capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:])
            text = (workdir / "profdemo.hp").read_text(encoding="utf-8")
            self.assertIn("BEGIN_SAMPLE", text)


class ProfNegativeRefusals(unittest.TestCase):
    """Negative (-): malformed prof inputs fail closed, never crash."""

    def test_unknown_p_option_refused(self) -> None:
        # Bare ``-p``/``-prof`` arm profiling (RTS contract); anything
        # else ``-p``-led is malformed, as are empty ``-po``/``-hc``.
        for bad in (["-punknown"], ["-pzzt"], ["-po"], ["-po", ""],
                    ["-hc"], ["-hc", ""], ["-p-unknown"]):
            with self.subTest(bad=bad):
                with self.assertRaises(ValueError):
                    PROBE.parse_prof_rts_args(bad)
        with self.assertRaises(ValueError):
            PROBE.parse_prof_rts_args(["-pzzt"])

    def test_null_args_refused(self) -> None:
        with self.assertRaises(ValueError):
            PROBE.parse_prof_rts_args(None)
        with self.assertRaises(ValueError):
            PROBE.check_prof_report_headers(None)

    def test_valid_rts_shapes_parse(self) -> None:
        parsed = PROBE.parse_prof_rts_args(["-p", "-xc"])
        self.assertTrue(parsed["prof"] and parsed["xc"])
        parsed = PROBE.parse_prof_rts_args(
            PROBE.prof_rts_flags("profthreaded")[1:-1])
        self.assertTrue(parsed["prof"])
        parsed = PROBE.parse_prof_rts_args(
            PROBE.prof_rts_flags("profthreaded"))
        self.assertTrue(parsed["prof"])
        parsed = PROBE.parse_prof_rts_args(
            ["-p", "-hc", "Main.main", "-po", "a.prof"])
        self.assertEqual(parsed["hc"], "Main.main")
        self.assertEqual(parsed["prof_output"], "a.prof")

    def test_corrupt_report_fails_closed(self) -> None:
        self.assertFalse(PROBE.check_prof_report_headers(""))
        self.assertFalse(PROBE.check_prof_report_headers("TOTAL\t-\n"))
        self.assertFalse(PROBE.check_prof_report_centres(CANONICAL_PROF
                                                         .replace("CAF", "X")))
        self.assertFalse(PROBE.check_prof_report_centres("no centres"))

    def test_out_of_budget_depth_fails_closed(self) -> None:
        self.assertTrue(PROBE.check_ccs_depth(0))
        self.assertTrue(PROBE.check_ccs_depth(PROBE.MAX_CCS_DEPTH))
        self.assertFalse(PROBE.check_ccs_depth(PROBE.MAX_CCS_DEPTH + 1))
        self.assertFalse(PROBE.check_ccs_depth(10_000_000))
        for bad in (-1, "512", 1.5, True, None):
            with self.subTest(bad=bad):
                with self.assertRaises(ValueError):
                    PROBE.check_ccs_depth(bad)

    def test_unknown_way_fails_closed(self) -> None:
        for fn in (PROBE.prof_hc_flags, PROBE.prof_rts_flags):
            with self.subTest(fn=fn.__name__):
                with self.assertRaises(ValueError):
                    fn("profbogus")
        with self.assertRaises(ValueError):
            PROBE.resolve_way_schedule([], "profbogus")

    def test_probe_cli_rejects_unknown_way(self) -> None:
        self.assertEqual(
            PROBE.main(["--way", "profbogus", "--show-flags"]), 2)
        self.assertEqual(
            PROBE.main(["--catalog", str(CATALOG),
                        "--way", "profbogus", "--check"]), 2)


class JvmProfTablesRegression(unittest.TestCase):
    """Regression: exact prof-way flag pins across probe/matrix/wrapper.

    The ``prof`` / ``profasm`` / ``profthreaded`` spellings must reach
    the real JVM compiler pipeline verbatim (never stripped or
    re-spelled); heap-profiling ways stay classified, never executed.
    """

    def test_way_hc_flags_exact(self) -> None:
        self.assertEqual(MATRIX.WAY_HC_FLAGS["prof"], ["-prof", "-fprof-auto"])
        self.assertEqual(MATRIX.WAY_HC_FLAGS["profasm"], ["-prof", "-fprof-auto"])
        self.assertEqual(MATRIX.WAY_HC_FLAGS["profthreaded"],
                         ["-prof", "-fprof-auto", "-threaded"])

    def test_way_rts_flags_exact(self) -> None:
        self.assertEqual(MATRIX.WAY_RTS_FLAGS["prof"], ["+RTS", "-p", "-RTS"])
        self.assertEqual(MATRIX.WAY_RTS_FLAGS["profasm"], ["+RTS", "-p", "-RTS"])
        self.assertEqual(MATRIX.WAY_RTS_FLAGS["profthreaded"],
                         ["+RTS", "-p", "-N2", "-RTS"])

    def test_jvm_wrapper_opt_flags_exact(self) -> None:
        # JVM-wrapper lanes carry the optimized lane plus the exact
        # way-table profiling spellings into ``jvm-unknown-java25-ghc``.
        self.assertEqual(MATRIX.JVM_WRAPPER_OPT_FLAGS["prof"],
                         ["-O1", "-prof", "-fprof-auto"])
        self.assertEqual(MATRIX.JVM_WRAPPER_OPT_FLAGS["profasm"],
                         ["-O1", "-prof", "-fprof-auto"])
        self.assertEqual(MATRIX.JVM_WRAPPER_OPT_FLAGS["profthreaded"],
                         ["-O1", "-prof", "-fprof-auto", "-threaded"])

    def test_jvm_wrapper_opt_extends_way_hc(self) -> None:
        for way in ("prof", "profasm", "profthreaded"):
            with self.subTest(way=way):
                for flag in MATRIX.WAY_HC_FLAGS[way]:
                    self.assertIn(flag, MATRIX.JVM_WRAPPER_OPT_FLAGS[way])

    def test_canonical_way_identity(self) -> None:
        for way in ("prof", "profasm", "profthreaded"):
            with self.subTest(way=way):
                self.assertEqual(MATRIX.canonical_way(way), way)

    def test_probe_tables_match_matrix_exactly(self) -> None:
        for way in ("prof", "profasm", "profthreaded"):
            with self.subTest(way=way):
                self.assertEqual(PROBE.PROF_WAY_HC_FLAGS[way],
                                 MATRIX.WAY_HC_FLAGS[way])
                self.assertEqual(PROBE.PROF_WAY_RTS_FLAGS[way],
                                 MATRIX.WAY_RTS_FLAGS[way])

    def test_heap_ways_classified_never_executed(self) -> None:
        # Upstream heap-profiling ways: the JVM RTS performs no heap
        # census (no ``.hp`` writer), so every one reports
        # ``unsupported-heap-census`` and unknown ways fail closed.
        self.assertEqual(list(PROBE.HEAP_PROF_WAYS),
                         ["prof_hb", "prof_hr", "prof_hc_hb", "prof_hy"])
        for way in PROBE.HEAP_PROF_WAYS:
            with self.subTest(way=way):
                self.assertEqual(PROBE.heap_way_support(way),
                                 "unsupported-heap-census")
        with self.assertRaises(ValueError):
            PROBE.heap_way_support("prof")

    def test_heap_token_sets_agree(self) -> None:
        # Wrapper and matrix refuse the same heap-census shapes; the
        # probe classifies them identically (no silent divergence).
        for token in ("-hb", "-hc", "-hr", "-hy"):
            with self.subTest(token=token):
                self.assertIn(token, WRAPPER.HEAP_CENSUS_RTS)
                self.assertIn(token, MATRIX.JVM_UNSUPPORTED_HEAP_RTS)
                self.assertEqual(PROBE.runtime_token_support(token),
                                 "unsupported-heap-census")
        for token in ("-p", "-prof", "-xc", "-po"):
            with self.subTest(token=token):
                self.assertEqual(PROBE.runtime_token_support(token), "real")
        self.assertEqual(PROBE.runtime_token_support("-N2"), "acknowledged-smp")


class RunRtsTranslationRefusals(unittest.TestCase):
    """Negative (-): ``+RTS`` translation fails closed on both lanes.

    The matrix run lane (``jvm_run_rts_translation``) and the packaged
    target wrapper (``translate_rts_args``) honor the same contract:
    ``-p``/``-xc``/``-po`` execute, ``-N2`` is acknowledged and
    dropped, and everything else effective -- heap-census flags,
    unknown ``-p...`` tokens, foreign ``-N`` shapes, stray controls,
    empty ``-po`` paths, unterminated brackets -- refuses
    deterministically (never silent, never a crash).
    """

    def test_matrix_valid_shapes_translate(self) -> None:
        jvm_opts, prog_args, refusal = MATRIX.jvm_run_rts_translation(
            ["+RTS", "-p", "-RTS"])
        self.assertIsNone(refusal)
        self.assertEqual(jvm_opts, ["-Dghcjvm.rts.prof=true"])
        self.assertEqual(prog_args, [])
        jvm_opts, prog_args, refusal = MATRIX.jvm_run_rts_translation(
            ["boom", "+RTS", "-p", "-xc", "-N2", "-RTS"])
        self.assertIsNone(refusal)
        self.assertEqual(jvm_opts,
                         ["-Dghcjvm.rts.prof=true", "-Dghcjvm.rts.xc=true"])
        self.assertEqual(prog_args, ["boom"])
        jvm_opts, prog_args, refusal = MATRIX.jvm_run_rts_translation(
            ["+RTS", "-p", "-po", "mine.prof", "-RTS"])
        self.assertIsNone(refusal)
        self.assertIn("-Dghcjvm.rts.profOutput=mine.prof", jvm_opts)
        jvm_opts, _, refusal = MATRIX.jvm_run_rts_translation(
            ["+RTS", "-p", "-pomine.prof", "-RTS"])
        self.assertIsNone(refusal)
        self.assertIn("-Dghcjvm.rts.profOutput=mine.prof", jvm_opts)

    def test_matrix_bracket_consumed_getargs_parity(self) -> None:
        # The consumed bracket never reaches the program: ``getArgs``
        # parity with the oracle (which strips ``+RTS``) holds.
        _, prog_args, refusal = MATRIX.jvm_run_rts_translation(
            ["a", "+RTS", "-p", "-RTS", "b"])
        self.assertIsNone(refusal)
        self.assertEqual(prog_args, ["a", "b"])

    def test_matrix_refusals_fail_closed(self) -> None:
        bad = (["+RTS", "-hb", "-RTS"], ["+RTS", "-hr", "-RTS"],
               ["+RTS", "-hy", "-RTS"], ["+RTS", "-hc", "-RTS"],
               ["+RTS", "-hm", "-RTS"], ["+RTS", "-hT", "-RTS"],
               ["+RTS", "-pzzt", "-RTS"], ["+RTS", "-p-unknown", "-RTS"],
               ["+RTS", "-N4", "-RTS"], ["+RTS", "-N8", "-RTS"],
               ["+RTS", "-T", "-RTS"], ["+RTS", "-p"],
               ["+RTS", "-po", "-RTS"], ["+RTS", "-po", "", "-RTS"],
               ["-RTS"])
        for argv in bad:
            with self.subTest(argv=argv):
                jvm_opts, prog_args, refusal = MATRIX.jvm_run_rts_translation(
                    list(argv))
                self.assertIsNotNone(refusal)
                self.assertTrue(refusal.startswith("BLOCKED:UNSUPPORTED_RTS"),
                                refusal)
                self.assertEqual(jvm_opts, [])
                self.assertEqual(prog_args, [])

    def test_wrapper_mirrors_matrix_contract(self) -> None:
        # Same valid shapes translate; the same malformed shapes raise
        # ``Refused`` (never exec, never a crash).
        jvm_opts, prog_args = WRAPPER.translate_rts_args(
            ["+RTS", "-p", "-xc", "-RTS"])
        self.assertEqual(jvm_opts,
                         ["-Dghcjvm.rts.prof=true", "-Dghcjvm.rts.xc=true"])
        self.assertEqual(prog_args, [])
        jvm_opts, prog_args = WRAPPER.translate_rts_args(
            ["boom", "+RTS", "-p", "-N2", "-RTS"])
        self.assertEqual(jvm_opts, ["-Dghcjvm.rts.prof=true"])
        self.assertEqual(prog_args, ["boom"])
        bad = (["+RTS", "-hb", "-RTS"], ["+RTS", "-hr", "-RTS"],
               ["+RTS", "-hy", "-RTS"], ["+RTS", "-hc", "-RTS"],
               ["+RTS", "-pzzt", "-RTS"], ["+RTS", "-N4", "-RTS"],
               ["+RTS", "-T", "-RTS"], ["+RTS", "-p"],
               ["+RTS", "-po", "-RTS"], ["+RTS", "-po", "", "-RTS"],
               ["+RTS"], ["-RTS"], ["--RTS"])
        for argv in bad:
            with self.subTest(argv=argv):
                with self.assertRaises(WRAPPER.Refused):
                    WRAPPER.translate_rts_args(list(argv))

    def test_probe_token_support_refusals(self) -> None:
        # Unknown runtime tokens fail closed, including non-string and
        # empty input (never a silent "real").
        for token in ("-pzzt", "-N4", "-T", "--RTS", ""):
            with self.subTest(token=token):
                with self.assertRaises(ValueError):
                    PROBE.runtime_token_support(token)
        for token in (None, 42, b"-p"):
            with self.subTest(token=token):
                with self.assertRaises(ValueError):
                    PROBE.runtime_token_support(token)


def _find_java() -> str | None:
    java_home = os.environ.get("JAVA_HOME", "")
    if java_home:
        cand = Path(java_home) / "bin" / "java"
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    cands = sorted(Path("/nix/store").glob("*-temurin-bin-25*/bin/java"))
    if cands:
        return str(cands[0])
    return shutil.which("java")


def _rts_classes_dir() -> Path | None:
    """Built RTS classes: explicit env, then the repo ``.build`` tree."""
    env = os.environ.get("WO_B12_CCS7_CLASSES", "")
    if env and Path(env).is_dir():
        return Path(env)
    cand = REPO_ROOT / ".build" / "jvm" / "rts"
    if cand.is_dir() and (cand / "ghcjvm").is_dir():
        return cand
    return None


JVM_PROF_PROBE = """\
import ghcjvm.rts.Abi;
import ghcjvm.rts.CostCentreStack;
import ghcjvm.rts.Fiber;
import ghcjvm.rts.ProfReportEmitter;
import ghcjvm.rts.RaiseOps;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

public class JvmProfProbe {
  public static void main(String[] args) throws Exception {
    String mode = args[0];
    if (mode.equals("good")) {
      ProfReportEmitter.apply(ProfReportEmitter.parseRtsArgs(
          List.of("+RTS", "-p", "-xc", "-RTS")));
      CostCentreStack.CostCentre mainCc =
          CostCentreStack.CostCentre.intern("MAIN", "MAIN");
      CostCentreStack.CostCentre cafCc =
          CostCentreStack.CostCentre.intern("Lib", "CAF");
      ProfReportEmitter.noteEntry(mainCc, 100);
      ProfReportEmitter.noteEntry(cafCc, 40);
      boolean wrote =
          ProfReportEmitter.writeLiveProfReport(Path.of(args[1]), "profdemo");
      System.out.println("PROBE-PROF-WROTE=" + wrote);
      Fiber f = new Fiber(Abi.DEFAULT_FUEL, 64, true);
      f.currentCcs = CostCentreStack.EMPTY.push(cafCc).push(mainCc);
      RaiseOps.raise(f, "xc-boom");
      String trace = ProfReportEmitter.xcTrace(f, f.raised).orElse("NO-TRACE");
      System.out.println("PROBE-XC-BEGIN");
      System.out.println(trace);
      System.out.println("PROBE-XC-END");
    } else if (mode.equals("seam-unwritable")) {
      // -Dghcjvm.rts.profOutput names an existing directory: the
      // at-exit seam (the same call Main makes) must fail closed --
      // false plus a diagnostic, never a throw.
      ProfReportEmitter.apply(ProfReportEmitter.parseRtsArgs(
          List.of("+RTS", "-p", "-RTS")));
      List<String> diags = new ArrayList<>();
      boolean ok =
          ProfReportEmitter.maybeWriteLiveProfAtExit("profdemo", diags);
      System.out.println("SEAM-OK=" + ok);
      System.out.println("SEAM-DIAGS=" + diags.size());
    } else {
      System.out.println("UNKNOWN-MODE=" + mode);
      System.exit(2);
    }
  }
}
"""


class JvmProfLiveParity(unittest.TestCase):
    """Positive (+): live JVM ``.prof`` / ``-xc`` parity with the oracle.

    The JVM legs execute the real ``ghcjvm.rts`` reporting seam on
    Temurin 25 (the same ``noteEntry`` / ``writeLiveProfReport`` /
    ``xcTrace`` calls the backend build arms and ``Main`` invokes at
    exit) and check the identical headed-report predicates the native
    ``.prof`` legs use. Both legs skip loudly when their toolchain is
    absent instead of faking green.
    """

    @classmethod
    def setUpClass(cls) -> None:
        cls.java = _find_java()
        cls.rts = _rts_classes_dir()
        if cls.java is None or cls.rts is None:
            raise unittest.SkipTest(
                "live JVM prof legs need Temurin 25 plus built RTS "
                "classes (make rts-build-fast)")

    def _run_probe(self, workdir: Path, extra_java: list[str],
                   *probe_args: str) -> "subprocess.CompletedProcess[str]":
        probe = workdir / "JvmProfProbe.java"
        probe.write_text(JVM_PROF_PROBE, encoding="utf-8")
        cmd = [self.java, *extra_java, "-cp", str(self.rts),
               str(probe), *probe_args]
        return subprocess.run(cmd, cwd=workdir, capture_output=True,
                              text=True, timeout=300)

    def test_live_prof_report_parity(self) -> None:
        """The live JVM ``.prof`` carries the headed ``COST CENTRE`` /
        ``MODULE`` columns with genuine ``MAIN`` / ``CAF`` rows."""
        with tempfile.TemporaryDirectory(prefix="jvm-prof-live-") as tmp:
            workdir = Path(tmp)
            out = workdir / "profdemo.prof"
            proc = self._run_probe(workdir, [], "good", str(out))
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
            self.assertIn("PROBE-PROF-WROTE=true", proc.stdout)
            text = out.read_text(encoding="utf-8")
            self.assertTrue(PROBE.check_prof_report_headers(text), text)
            self.assertTrue(PROBE.check_prof_report_centres(text), text)
            self.assertIn("MAIN\tMAIN", text)
            self.assertIn("CAF\tLib", text)

    def test_live_xc_trace_names_ccs(self) -> None:
        """The live JVM ``-xc`` trace names the raising CCS path."""
        with tempfile.TemporaryDirectory(prefix="jvm-xc-live-") as tmp:
            workdir = Path(tmp)
            proc = self._run_probe(
                workdir, [], "good", str(workdir / "x.prof"))
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
            self.assertIn("PROBE-XC-BEGIN", proc.stdout)
            body = proc.stdout.split("PROBE-XC-BEGIN")[1]
            self.assertIn("Lib.CAF", body)
            self.assertIn("MAIN.MAIN", body)
            self.assertIn("java.lang.String", body)

    def test_native_jvm_prof_parity_same_predicates(self) -> None:
        """Native ``+RTS -p`` and live-JVM reports pass one predicate set.

        The stock-oracle ``-prof`` build and the live JVM RTS report
        both satisfy ``check_prof_report_headers`` /
        ``check_prof_report_centres``: one headed-report contract,
        two independent executors.
        """
        ghc = _find_stock_ghc()
        if ghc is None:
            raise unittest.SkipTest("no profiling-capable stock GHC 9.14")
        with tempfile.TemporaryDirectory(prefix="prof-parity-") as tmp:
            workdir = Path(tmp)
            (workdir / "ProfLib.hs").write_text(STOCK_LIB, encoding="utf-8")
            (workdir / "ProfMain.hs").write_text(STOCK_MAIN, encoding="utf-8")
            build = subprocess.run(
                [ghc] + PROBE.prof_hc_flags("prof")
                + ["ProfMain.hs", "ProfLib.hs", "-o", "profdemo"],
                cwd=workdir, capture_output=True, text=True, timeout=600)
            self.assertEqual(build.returncode, 0, build.stderr[-2000:])
            run = subprocess.run(
                ["./profdemo", "+RTS", "-p", "-RTS"],
                cwd=workdir, capture_output=True, text=True, timeout=300)
            self.assertEqual(run.returncode, 0, run.stderr[-2000:])
            native_text = (workdir / "profdemo.prof").read_text(
                encoding="utf-8")
            jvm_out = workdir / "jvm.prof"
            proc = self._run_probe(workdir, [], "good", str(jvm_out))
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
            jvm_text = jvm_out.read_text(encoding="utf-8")
            for label, text in (("native", native_text), ("jvm", jvm_text)):
                with self.subTest(executor=label):
                    self.assertTrue(PROBE.check_prof_report_headers(text),
                                    text[:500])
                    self.assertTrue(PROBE.check_prof_report_centres(text),
                                    text[:500])

    def test_live_unwritable_po_fails_closed(self) -> None:
        """Negative (-): an unwritable ``-po`` target fails the at-exit
        seam closed (``false`` plus a diagnostic), never a throw."""
        with tempfile.TemporaryDirectory(prefix="jvm-prof-badpo-") as tmp:
            workdir = Path(tmp)
            # ``-Dghcjvm.rts.profOutput`` names the directory itself:
            # no report can ever be written there.
            proc = self._run_probe(
                workdir,
                ["-Dghcjvm.rts.profOutput=" + str(workdir)],
                "seam-unwritable")
            self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
            self.assertIn("SEAM-OK=false", proc.stdout)
            diags = [line for line in proc.stdout.splitlines()
                     if line.startswith("SEAM-DIAGS=")]
            self.assertEqual(len(diags), 1)
            self.assertGreaterEqual(int(diags[0].split("=")[1]), 1)


if __name__ == "__main__":
    unittest.main()
