# SPDX-License-Identifier: Apache-2.0
"""P2 rb-tree-map / NoFib general-lowering remediation triad (INV-QUAL-007).

Covers the R4 case-of-case default floating in
``native-hs/mstg/MstgOptGeneral.hs`` (``caseDefaultFloat``): a
default-only ``case`` over a single-branch ``case`` scrutinee
reassociates inward, exposing manifest scrutinees to R3
(``caseKnownValue``) and to the cleanup peephole fold. The rule is keyed
strictly on AST shape and free-variable sets (single default head,
single inner branch, bare ``MCase`` scrutinee, no capture of branch
binders); no gate inspects binder, constructor, primop, or literal
identities, so the win is general across algebraic tree/closure
traversals (the nested strict-loop spines GHC emits for ``balance`` /
``insert`` / ``lookupT`` / ``foldInorder``-shaped code) rather than
benchmark-specific.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression pins: the ``Note [Case-of-Case Default Floating]``
  contract, the R4 wiring inside ``fuseExpr`` (float before R3), the
  matcher/query helpers, and every fail-closed gate (single default
  outer, single-branch inner, bare scrutinee, capture avoidance). A
  regression here means the rule was weakened or unwired.
* positives (``+``): the probe builds ``-Wall -Werror`` clean, the R4
  float fires on a tree-spine module (float sites ``1 -> 0`` with the
  ``MCase`` count preserved), the follow-up peephole fold removes one
  dispatch node (``3 -> 2 -> 1``), the two-level spine floats
  (``2 -> 0``), everything stays ``-dmstg-lint`` clean with identical
  evaluator outcomes, and the seeded 400-program suite reports a
  nonzero R4 site count.
* negatives (``-``): every R4 refusal shape fails closed — a
  discriminating outer head, a multi-branch inner, a capture hazard, a
  tick-wrapped scrutinee, and a non-case scrutinee all return the input
  unchanged (``5/5`` refused).

Environment mirrors ``test_mstg_metamorphic_triad.py``: ``PINNED_GHC``
overrides the pinned compiler, ``MSTG_MMC_CHECK`` points at a built
``mstg-mmc-check`` binary, binary-dependent legs SKIP when absent.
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
CHECK_SRC = REPO / "native-hs" / "mstg" / "MstgMetamorphicCheck.hs"
PROBE_SRC = REPO / "native-hs" / "mstg" / "MstgR4FloatProbe.hs"

BUILD_PACKAGES = ["base", "containers"]
BUILD_INCLUDES = ["native-hs/mstg", "native-hs/jstg"]

NOTE_TITLE = "Note [Case-of-Case Default Floating]"
FLOAT_SITES_PREFIX = "mmc: case-default-float sites: "
MIN_FLOAT_SITES = 4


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


def build_probe(ghc, out_dir):
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "r4probe"
    cmd = (
        [ghc, "--make", "-O1", "-Wall", "-Werror", "-threaded",
         "-rtsopts", "-hide-all-packages"]
        + ["-package", BUILD_PACKAGES[0], "-package", BUILD_PACKAGES[1]]
        + ["-i" + inc for inc in
           [str(REPO / inc) for inc in BUILD_INCLUDES]]
        + ["-main-is", "Main", str(PROBE_SRC),
           "-outputdir", str(obj_dir), "-o", str(binary)]
    )
    proc = subprocess.run(
        cmd, capture_output=True, text=True, timeout=280, cwd=str(REPO),
    )
    return proc, str(binary)


def run_probe():
    tmp = REPO / ".build" / "r4-triad-probe"
    ghc = pinned_ghc()
    if ghc is None:
        return None, "pinned GHC not found"
    _proc, binary = build_probe(ghc, tmp)
    if not Path(binary).is_file():
        return None, "probe build failed"
    proc = subprocess.run(
        [binary], capture_output=True, text=True, timeout=120,
    )
    return proc, ""


class RegressionContractTest(unittest.TestCase):
    """Pin the R4 rule contract in ``MstgOptGeneral.hs``."""

    def _src(self):
        return OPT_GENERAL_SRC.read_text(encoding="utf-8")

    def test_note_block_present_and_referenced(self):
        src = self._src()
        self.assertIn(NOTE_TITLE, src)
        refs = re.findall(
            r"See Note \[Case-of-Case Default Floating\]",
            src,
        )
        self.assertGreaterEqual(
            len(refs), 4,
            "rule entry, guard scope, and queries must "
            "cite the Note (%d refs)" % len(refs),
        )

    def test_rule_wired_into_fuse_expr_before_r3(self):
        src = self._src()
        idx_float = src.index("caseDefaultFloat scrut2 binder altType alts2")
        idx_r3 = src.index("case caseKnownValue scrut2 binder alts2")
        self.assertLess(
            idx_float, idx_r3,
            "R4 float must run before R3 so it can expose manifest scrutinees",
        )
        self.assertIn("Just floated -> fuseExpr floated", src)

    def test_matcher_and_queries_present(self):
        src = self._src()
        for name in ("caseDefaultFloat", "isCaseDefaultFloatSite",
                     "countCaseDefaultFloatSites"):
            self.assertIn(name, src)
        self.assertIn("countCaseDefaultFloatSites", src.split(") where")[0])

    def test_fail_closed_gates_present(self):
        src = self._src()
        # Bare single-branch MCase scrutinee only.
        self.assertIn("MCase innerScrut innerBinder innerAltType [MstgAlt innerCon innerBinders innerRhs]", src)
        self.assertIn("_ -> Nothing", src)
        # Single default outer head only.
        self.assertIn("[MstgAlt MDefaultAlt outerDBind outerRhs] <- alts", src)
        # Capture avoidance against inner branch binders.
        self.assertIn("liveAbove", src)
        self.assertIn("boundAbove", src)
        self.assertIn("Set.null (liveAbove `Set.intersection` boundAbove)", src)

    def test_no_name_based_special_casing(self):
        src = self._src()
        start = src.index(NOTE_TITLE)
        end = src.index("-- Pass 4: general worker tiering")
        body = src[start:end]
        for token in ("wMmc", "Pair", "nofib", "benchmark", "rb-tree", "balance", "TreeProbe"):
            self.assertNotIn(token, body)

    def test_mmc_contract_covers_r4(self):
        src = CHECK_SRC.read_text(encoding="utf-8")
        self.assertIn("countCaseDefaultFloatSites", src)
        self.assertIn("mmc: case-default-float sites: ", src)
        self.assertIn("totalCaseDefaultFloatSites", src)


class PositiveExerciseTest(unittest.TestCase):
    """The R4 float fires and everything still commutes."""

    def test_probe_wall_werror_build_is_clean(self):
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("pinned GHC not found")
        tmp = REPO / ".build" / "r4-triad-probe"
        proc, _ = build_probe(ghc, tmp)
        self.assertEqual(
            proc.returncode, 0,
            "R4 probe must build -Wall -Werror clean: "
            + proc.stderr[-3000:],
        )

    def test_probe_float_fires_and_folds(self):
        proc, reason = run_probe()
        if proc is None:
            self.skipTest(reason)
        self.assertEqual(proc.returncode, 0, proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertIn("r4probe: PASS", proc.stdout)
        self.assertIn("r4probe: tree float sites before=1 after=0", proc.stdout)
        self.assertIn("r4probe: tree mcase before=3 fused=2 peeped=1", proc.stdout)
        self.assertIn("r4probe: tree eval-nf peeped=same", proc.stdout)
        self.assertIn("r4probe: spine float sites before=2 after=0", proc.stdout)
        self.assertIn("r4probe: negatives refused=5/5", proc.stdout)

    def test_seeded_suite_exercises_r4(self):
        binary = find_checker()
        if binary is None:
            self.skipTest("mstg-mmc-check not found")
        proc = subprocess.run(
            [binary], capture_output=True, text=True, timeout=280,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertIn("mmc: 400 programs x 6 passes, 10 negatives",
                      proc.stdout)
        self.assertIn("mmc: PASS", proc.stdout)
        for line in proc.stdout.splitlines():
            if line.startswith(FLOAT_SITES_PREFIX):
                sites = int(line[len(FLOAT_SITES_PREFIX):].strip())
                break
        else:
            self.fail("case-default-float sites line missing from checker output")
        self.assertGreaterEqual(
            sites, MIN_FLOAT_SITES,
            "M9 nesting variants must exercise the R4 float",
        )


class NegativeRefusalTest(unittest.TestCase):
    """Every R4 refusal shape fails closed."""

    def test_refusal_gates_in_source(self):
        src = OPT_GENERAL_SRC.read_text(encoding="utf-8")
        # Discriminating outer heads refuse (only a lone default floats).
        self.assertIn("| otherwise -> Nothing", src)
        # Multi-branch inners refuse (the scrutinee pattern demands one).
        self.assertIn("[MstgAlt innerCon innerBinders innerRhs]", src)
        # Wrapped scrutinees refuse (bare MCase only, tick/charge fail closed).
        self.assertIn("case scrut of", src)

    def test_probe_negatives_refused(self):
        proc, reason = run_probe()
        if proc is None:
            self.skipTest(reason)
        self.assertEqual(proc.returncode, 0, proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertIn("r4probe: negatives refused=5/5", proc.stdout)
        self.assertIn("r4probe: PASS", proc.stdout)


if __name__ == "__main__":
    unittest.main()
