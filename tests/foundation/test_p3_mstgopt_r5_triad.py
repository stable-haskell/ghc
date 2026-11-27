# SPDX-License-Identifier: Apache-2.0
"""R5 strict constructor projection triad (INV-QUAL-007).

Focused ``+`` / ``-`` / regression coverage for the strict-fusion R5
tightening in ``native-hs/mstg/MstgOptGeneral.hs``
(``strictConProjBind`` / ``strictConProjectionElim``): a local
non-recursive ``MLet`` binding a manifest constructor cell whose single
free use scrutinizes it at its known tag projects its surviving fields
into direct bindings and drops dead fields.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression pins: the ``Note [Strict Constructor Field Projection]``
  contract, the R5 wiring inside ``tryFuse`` (R5 before R1/R2), the
  standalone ``strictConProjectionElim`` sweep, the matcher/projection
  helpers, every fail-closed gate (manifest unticked cells only,
  self-mention and capture refusal, single-use count, unique matching
  head with agreeing arity, dead case binder, distinct branch binders,
  no function-position fields), and the ``passStrictConProjection``
  pipeline step. A regression here means the rule was weakened or
  unwired.
* positives (``+``): the rule fires on single-site known-tag scrutiny
  (dead-field pair, both-live pair, nested variable-field chain), the
  probe and checker build ``-Wall -Werror`` clean, all 400 seeded
  programs commute lint-clean with identical evaluator outcomes while
  reporting a nonzero R5 site count, and ``strictFusion`` agrees with
  the standalone sweep on every probe positive.
* negatives (``-``): every R5 refusal shape fails closed — multi-use
  cells, non-matching or multi-head scrutiny, live case binders,
  function-position fields, capture hazards, tick-carrying cells, and
  join-point groups stay intact under the standalone sweep, while
  ``strictFusion`` stays lint-clean and normal-form identical on the
  same inputs.

Environment mirrors ``test_mstg_metamorphic_triad.py``: ``PINNED_GHC``
overrides the pinned compiler, ``MSTG_MMC_CHECK`` points at a built
``mstg-mmc-check`` binary, ``MSTG_R5_PROBE`` at a built
``mstg-r5-probe-check`` binary, binary-dependent legs SKIP when absent.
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

OPT_GENERAL_SRC = REPO / "native-hs" / "mstg" / "MstgOptGeneral.hs"
OPT_SRC = REPO / "native-hs" / "mstg" / "MstgOpt.hs"
CHECK_SRC = REPO / "native-hs" / "mstg" / "MstgMetamorphicCheck.hs"
PROBE_SRC = REPO / "native-hs" / "mstg" / "MstgR5ProjProbe.hs"

BUILD_PACKAGES = ["base", "containers"]
BUILD_INCLUDES = ["native-hs/mstg", "native-hs/jstg"]

NOTE_TITLE = "Note [Strict Constructor Field Projection]"
NOTE_REF = r"See Note \[Strict Constructor Field Projection\]"
CHECKER_SITES_PREFIX = "mmc: strict-con-proj sites: "
MIN_STRICT_CON_PROJ_SITES = 20
CHECKER_SUMMARY_LINE = "mmc: 400 programs x 6 passes, 10 negatives"
PROBE_PASS_LINE = "r5probe: PASS"
PROBE_REFUSAL_PREFIX = "r5probe: negatives refused="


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


def find_probe():
    cand = os.environ.get("MSTG_R5_PROBE")
    if cand and Path(cand).is_file():
        return cand
    build_root = os.environ.get("BUILD_ROOT", str(REPO / ".build"))
    cand = Path(build_root) / "native-cli" / "bin" / "mstg-r5-probe-check"
    if cand.is_file():
        return str(cand)
    return None


def build_module(ghc, main_src, out_dir, binary_name):
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / binary_name
    cmd = (
        [ghc, "--make", "-O1", "-Wall", "-Werror", "-threaded",
         "-rtsopts", "-hide-all-packages"]
        + ["-package", BUILD_PACKAGES[0], "-package", BUILD_PACKAGES[1]]
        + ["-i" + inc for inc in
           [str(REPO / inc) for inc in BUILD_INCLUDES]]
        + ["-main-is", "Main", str(main_src),
           "-outputdir", str(obj_dir), "-o", str(binary)]
    )
    proc = subprocess.run(
        cmd, capture_output=True, text=True, timeout=280, cwd=str(REPO),
    )
    return proc, str(binary)


def _parse_sites(stdout):
    for line in stdout.splitlines():
        if line.startswith(CHECKER_SITES_PREFIX):
            return int(line[len(CHECKER_SITES_PREFIX):].strip())
    raise AssertionError("strict-con-proj sites line missing from checker output")


class RegressionContractTest(unittest.TestCase):
    """Pin the R5 rule contract in ``MstgOptGeneral.hs``."""

    def _src(self):
        return OPT_GENERAL_SRC.read_text(encoding="utf-8")

    def test_note_block_present_and_referenced(self):
        src = self._src()
        self.assertIn(NOTE_TITLE, src)
        refs = re.findall(NOTE_REF, src)
        self.assertGreaterEqual(
            len(refs), 10,
            "rule entry, matchers, projection, and queries must "
            "cite the Note (%d refs)" % len(refs),
        )

    def test_rule_wired_before_r1_r2_and_standalone(self):
        src = self._src()
        self.assertIn("case strictConProjBind binder rhs body of", src)
        self.assertIn("Just proj -> Just (fuseExpr proj)", src)
        self.assertIn(
            "tryProj [MstgBind binder rhs] body False = "
            "strictConProjBind binder rhs body", src)
        self.assertIn("strictConProjectionElim mm = goFix", src)

    def test_matchers_and_projection_present(self):
        src = self._src()
        for name in ("matchProjBranch", "matchProjAlt", "mkProjLets",
                     "tmcFunIdents", "isStrictConProjSite",
                     "countStrictConProjSites", "rewriteSingleProjCase"):
            self.assertIn(name, src)

    def test_fail_closed_gates_present(self):
        src = self._src()
        # Manifest unticked cells only; thunk producers stay R1 territory.
        self.assertIn("MConRhs _ con args Nothing", src)
        # Self-mention and capture refusal.
        self.assertIn("target `Set.notMember` freeVarsRhsSet rhs", src)
        self.assertIn(
            "Set.filter isLocalIdent (freeVarsRhsSet rhs)", src)
        # Exactly one free occurrence, at a bare-variable scrutinee.
        self.assertIn(
            "length (collectUses (Map.singleton target 0) False body) /= 1",
            src)
        self.assertIn("MCase (MVar v) caseBinder _ alts", src)
        # Unique matching head; second or non-matching heads refuse.
        self.assertIn("MDataAlt got -> case found of", src)
        self.assertIn("MDefaultAlt -> go found rest", src)
        self.assertIn("MLitAlt _ -> Nothing", src)
        # Arity agreement and dead case binder.
        self.assertIn("length binders == length args", src)
        self.assertIn(
            "binderIdent caseBinder `Set.notMember` freeVarsExprSet takenRhs",
            src)
        # Distinct branch binders; no function-position fields.
        self.assertIn("Set.fromList (map binderIdent binders)", src)
        self.assertIn("appliedFunIdents takenRhs", src)
        self.assertIn("tmcFunIdents takenRhs", src)
        # Nested single-binding lets (lint groups hold one binding).
        self.assertIn("mkSingle (binder, arg) acc", src)

    def test_pipeline_step_exposed(self):
        src = OPT_SRC.read_text(encoding="utf-8")
        self.assertIn("passStrictConProjection", src)
        self.assertIn("strictConProjectionElim", src)

    def test_no_name_based_special_casing(self):
        src = self._src()
        start = src.index(
            "-- Pass 3 (continued): strict constructor field projection")
        end = src.index("Pass 4: general worker tiering")
        body = src[start:end]
        for token in ("wMmc", "Pair", "nofib", "benchmark"):
            self.assertIsNone(
                re.search(r"\b%s\b" % re.escape(token), body),
                "R5 section must not key on workload symbols (%s)" % token,
            )


class PositiveExerciseTest(unittest.TestCase):
    """The R5 tightening fires and everything still commutes."""

    def test_wall_werror_build_is_clean(self):
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("pinned GHC not found")
        tmp = REPO / ".build" / "r5-probe-triad-checker"
        proc, _ = build_module(ghc, CHECK_SRC, tmp, "mstg-mmc-check")
        self.assertEqual(
            proc.returncode, 0,
            "checker with R5 must build -Wall -Werror clean: "
            + proc.stderr[-3000:],
        )
        tmp = REPO / ".build" / "r5-probe-triad-probe"
        proc, _ = build_module(ghc, PROBE_SRC, tmp, "mstg-r5-probe-check")
        self.assertEqual(
            proc.returncode, 0,
            "R5 probe must build -Wall -Werror clean: "
            + proc.stderr[-3000:],
        )

    def test_seeded_suite_exercises_r5(self):
        binary = find_checker()
        if binary is None:
            self.skipTest("mstg-mmc-check not found")
        proc = subprocess.run(
            [binary], capture_output=True, text=True, timeout=280,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertIn(CHECKER_SUMMARY_LINE, proc.stdout)
        sites = _parse_sites(proc.stdout)
        self.assertGreaterEqual(
            sites, MIN_STRICT_CON_PROJ_SITES,
            "M3/M9 programs must exercise the R5 projection",
        )

    def test_r5_families_cover_dead_field_and_cells(self):
        src = CHECK_SRC.read_text(encoding="utf-8")
        self.assertIn("projBody", src)
        self.assertIn("pCell", src)
        self.assertIn("strictConProjBind", src)
        self.assertIn("countStrictConProjSites", src)
        self.assertIn("mmc: strict-con-proj sites: ", src)

    def test_probe_positives_and_refusals(self):
        binary = find_probe()
        if binary is None:
            self.skipTest("mstg-r5-probe-check not found")
        proc = subprocess.run(
            [binary], capture_output=True, text=True, timeout=120,
        )
        self.assertEqual(proc.returncode, 0, proc.stdout[-2000:])
        self.assertIn(PROBE_PASS_LINE, proc.stdout)
        self.assertIn(PROBE_REFUSAL_PREFIX + "8/8", proc.stdout)


class NegativeRefusalTest(unittest.TestCase):
    """Every R5 refusal shape fails closed."""

    def test_refusal_shapes_in_probe_source(self):
        src = PROBE_SRC.read_text(encoding="utf-8")
        for name in ("negMultiUse", "negWrongHead", "negTwoHeads",
                     "negLiveBinder", "negFunPosition", "negCapture",
                     "negTickedCell", "negJoinPoint"):
            self.assertIn(name, src)
        for name in ("pairDeadField", "pairBothLive", "nestedChain"):
            self.assertIn(name, src)

    def test_bogus_flag_refused(self):
        binary = find_probe()
        if binary is None:
            self.skipTest("mstg-r5-probe-check not found")
        proc = subprocess.run(
            [binary, "--bogus-r5-flag"], capture_output=True, text=True,
            timeout=60,
        )
        self.assertNotEqual(proc.returncode, 0, "bogus flag accepted")
        self.assertIn("unknown arguments", proc.stderr)


if __name__ == "__main__":
    unittest.main()
