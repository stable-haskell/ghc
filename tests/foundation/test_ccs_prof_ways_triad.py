# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 28 Slot 8A (``prof*`` testsuite ways).

Slice 7+1 unblocks the upstream profiling ways: ``prof`` / ``profasm`` /
``profthreaded`` resolve cleanly in the testsuite way table (compile
``-prof -fprof-auto``, run ``+RTS -p -RTS``) while every non-prof way
stays byte-identical.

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


if __name__ == "__main__":
    unittest.main()
