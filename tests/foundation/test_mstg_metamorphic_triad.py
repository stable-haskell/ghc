# SPDX-License-Identifier: Apache-2.0
"""Metamorphic MstgOpt triad (INV-QUAL-003, INV-QUAL-007).

Drives ``native-hs/mstg/MstgMetamorphicCheck.hs``: a deterministic seeded
fuzzer generating 400 valid MSTG programs (expressions, let-bindings,
closures, case-trees, primops, manifest constructor/literal scrutiny)
that verifies ``-dmstg-lint`` cleanliness BEFORE and AFTER every
``MstgOptGeneral`` pass plus ``eval before == eval after`` semantics
equivalence, with corrupt/cyclic/truncated negative mutations failing
closed.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression pins: the verified-clean first-run contract (400 programs x
  6 passes, 10 fail-closed negatives, deterministic seed base, exact
  summary lines, nonzero R3 case-known site count). No product defect
  was found: the first full run was green, so the regression class pins
  verified-clean behavior rather than a fixed bug. If a future run
  fails, the failing seed is the reproducer.
* positives (``+``): the checker builds ``-Wall -Werror`` clean and every
  seeded program commutes through all six passes lint-clean with
  identical evaluator outcomes; the M9/M10 families contribute R3
  case-known elimination sites.
* negatives (``-``): all ten corrupt/cyclic/truncated mutations fail
  closed (nonempty lint errors or evaluator refusal, never a crash or
  hang), and driver usage errors refuse with nonzero exit.

Environment:

* ``PINNED_GHC`` overrides the pinned compiler (default: the Makefile
  ``PINNED_GHC`` path).
* ``MSTG_MMC_CHECK`` points at a built ``mstg-mmc-check`` binary. The
  build leg compiles it from source when a pinned GHC is available;
  binary-dependent legs SKIP when no binary is present.
"""

import os
import re
import subprocess
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

CHECK_SRC = REPO / "native-hs" / "mstg" / "MstgMetamorphicCheck.hs"

BUILD_PACKAGES = ["base", "containers"]
BUILD_INCLUDES = ["native-hs/mstg", "native-hs/jstg"]

SUMMARY_LINE = "mmc: 400 programs x 6 passes, 10 negatives"
PASS_LINE = (
    "mmc: PASS (lint before/after every pass, "
    "eval equivalence, negatives fail closed)"
)
SITES_PREFIX = "mmc: case-known sites: "
# Every direct/nested/default-first M9/M10 variant carries at least one
# input R3 site; cascade variants fire post-R1. Floor keeps the pin
# robust to seed-rotation while proving the tightening is exercised.
MIN_CASE_KNOWN_SITES = 40

EXPECTED_PASSES = [
    "lambda-lift",
    "contify",
    "strict-fusion",
    "general-worker-tier",
    "grin-eval-devirt",
    "demand-producer-clone",
]

EXPECTED_NEGATIVES = [
    "unknown-constructor",
    "duplicate-top-binder",
    "unbound-variable",
    "noncanonical-literal",
    "selector-out-of-range",
    "rec-depth-zero",
    "case-alt-arity-mismatch",
    "case-lit-alt-binds",
    "forced-blackhole",
    "truncated-missing-entry",
]


def pinned_ghc():
    cand = os.environ.get("PINNED_GHC", DEFAULT_GHC)
    if Path(cand).is_file():
        return cand
    return None


def find_checker():
    cand = os.environ.get("MSTG_MMC_CHECK")
    if cand and Path(cand).is_file():
        return cand
    build_root = os.environ.get("BUILD_ROOT", str(REPO / ".build"))
    cand = Path(build_root) / "native-cli" / "bin" / "mstg-mmc-check"
    if cand.is_file():
        return str(cand)
    return None


def _parse_sites(stdout):
    for line in stdout.splitlines():
        if line.startswith(SITES_PREFIX):
            return int(line[len(SITES_PREFIX):].strip())
    raise AssertionError("case-known sites line missing from checker output")


def build_checker(ghc, out_dir):
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "mstg-mmc-check"
    cmd = (
        [ghc, "--make", "-O1", "-Wall", "-Werror", "-threaded",
         "-rtsopts", "-hide-all-packages"]
        + ["-package", BUILD_PACKAGES[0], "-package", BUILD_PACKAGES[1]]
        + ["-i" + inc for inc in
           [str(REPO / inc) for inc in BUILD_INCLUDES]]
        + ["-main-is", "Main", str(CHECK_SRC),
           "-outputdir", str(obj_dir), "-o", str(binary)]
    )
    proc = subprocess.run(
        cmd, capture_output=True, text=True, timeout=280, cwd=str(REPO),
    )
    return proc, str(binary)


class RegressionContractTest(unittest.TestCase):
    """Pin the verified-clean first-run contract of the fuzzer source."""

    def _src(self):
        return CHECK_SRC.read_text(encoding="utf-8")

    def test_note_block_present_and_referenced(self):
        src = self._src()
        self.assertIn("Note [Mmc Metamorphic Lint and Equivalence Fuzzing]",
                      src)
        refs = re.findall(
            r"See Note \[Mmc Metamorphic Lint and Equivalence Fuzzing\]",
            src,
        )
        self.assertGreaterEqual(
            len(refs), 20,
            "every section must cite the Note (%d refs)" % len(refs),
        )

    def test_program_count_and_dispatch(self):
        src = self._src()
        self.assertIn("numPrograms = 400", src)
        self.assertIn("`mod` 10", src)
        for family in ("genM1", "genM2", "genM3", "genM4",
                       "genM5", "genM6", "genM7", "genM8",
                       "genM9", "genM10"):
            self.assertIn(family, src)

    def test_case_known_site_reporting_wired(self):
        src = self._src()
        self.assertIn("countCaseKnownSites", src)
        self.assertIn("totalCaseKnownSites", src)
        self.assertIn("mmc: case-known sites: ", src)

    def test_all_six_general_passes_wired(self):
        src = self._src()
        for name in ("lambdaLift", "contify", "strictFusion",
                     "generalWorkerTier", "grinEvalDevirt",
                     "demandProducerClone"):
            self.assertIn(name, src)
        for label in EXPECTED_PASSES:
            self.assertIn('"%s"' % label, src)
        self.assertIn("moGrinEvalDevirt", src)
        self.assertIn("moDemandProducerClone", src)

    def test_all_ten_negatives_enumerated(self):
        src = self._src()
        for name in EXPECTED_NEGATIVES:
            self.assertIn('"%s"' % name, src)

    def test_fail_closed_exit_contract(self):
        src = self._src()
        self.assertIn("exitFailure", src)
        self.assertIn("mmc: FAIL", src)

    def test_binary_reports_verified_contract(self):
        binary = find_checker()
        if binary is None:
            self.skipTest("mstg-mmc-check not found")
        proc = subprocess.run(
            [binary], capture_output=True, text=True, timeout=280,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertIn(SUMMARY_LINE, proc.stdout)
        self.assertIn(PASS_LINE, proc.stdout)
        sites = _parse_sites(proc.stdout)
        self.assertGreaterEqual(
            sites, MIN_CASE_KNOWN_SITES,
            "R3 tightening must be exercised across seeded inputs",
        )


class PositiveBuildAndCommuteTest(unittest.TestCase):
    """The checker builds warning-clean and every program commutes."""

    def test_wall_werror_build_is_clean(self):
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("pinned GHC not found")
        tmp = REPO / ".build" / "mmc-triad-probe"
        proc, _ = build_checker(ghc, tmp)
        self.assertEqual(
            proc.returncode, 0,
            "metamorphic checker must build -Wall -Werror clean: "
            + proc.stderr[-3000:],
        )

    def test_seeded_suite_passes(self):
        binary = find_checker()
        if binary is None:
            self.skipTest("mstg-mmc-check not found")
        proc = subprocess.run(
            [binary, "--help"], capture_output=True, text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
        self.assertIn("usage: mstg-mmc-check", proc.stdout)
        proc = subprocess.run(
            [binary], capture_output=True, text=True, timeout=280,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertIn(SUMMARY_LINE, proc.stdout)
        self.assertIn(PASS_LINE, proc.stdout)
        sites = _parse_sites(proc.stdout)
        self.assertGreaterEqual(
            sites, MIN_CASE_KNOWN_SITES,
            "seeded inputs must exercise the R3 tightening",
        )


class NegativeRefusalTest(unittest.TestCase):
    """Corrupt inputs and usage errors fail closed."""

    def test_bogus_flag_refused(self):
        binary = find_checker()
        if binary is None:
            self.skipTest("mstg-mmc-check not found")
        proc = subprocess.run(
            [binary, "--bogus-mmc-flag"], capture_output=True, text=True,
            timeout=60,
        )
        self.assertNotEqual(proc.returncode, 0, "bogus flag accepted")
        self.assertNotIn("mmc: PASS", proc.stdout)
        self.assertIn("unknown arguments", proc.stderr)

    def test_extra_positional_refused(self):
        binary = find_checker()
        if binary is None:
            self.skipTest("mstg-mmc-check not found")
        proc = subprocess.run(
            [binary, "seed", "42"], capture_output=True, text=True,
            timeout=60,
        )
        self.assertNotEqual(proc.returncode, 0, "positional args accepted")

    def test_negative_mutations_are_fail_closed_by_construction(self):
        src = CHECK_SRC.read_text(encoding="utf-8")
        # Every negative is either lint-refused (evalNeg False) or an
        # evaluator refusal probe (evalNeg True); none may silently pass.
        self.assertIn("passed -dmstg-lint and is not an eval negative", src)
        self.assertIn("evaluated to", src)


if __name__ == "__main__":
    unittest.main()
