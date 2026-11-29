# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for closed-loop-remediation ``rem-p2-perf-sub2x``.

R3 known-value elimination over manifest unboxed-tuple scrutinees in
``native-hs/mstg/MstgOptGeneral.hs`` (``caseKnownValue``): a ``case``
scrutinizing a manifest ``MUnboxedReturn`` at its known tag folds to
the taken branch exactly like the existing ``MCon`` leg, removing one
case dispatch per site on every managed backend (JVM, CoreCLR,
WasmGC, LLVM ``.bc``). The worker-tier pass rewrites manifest
unboxed-layout constructors to ``MUnboxedReturn`` and neither the
cleanup peephole nor R3 folded the resulting scrutinee, so the shape
survived to the final output; R1 substitution of a nullary unboxed
producer exposes the same shape inside ``strictFusion`` itself. The
new leg shares ``matchDataAlt``/``substFieldArgs`` with the ``MCon``
leg, so the dead-binder, single-head, arity, and capture gates are
identical: keyed strictly on AST shape, occurrence, and arity with
zero benchmark/symbol/constant special-casing (INV-QUAL-006).

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression pins: the ``Note [Case-Known Constructor and Literal
  Elimination]`` contract, the ``MUnboxedReturn`` leg inside
  ``caseKnownValue`` sharing ``foldCon`` with the ``MCon`` leg, the
  matcher/query helpers, and every fail-closed gate (single matching
  head, arity agreement, dead case binder, capture/callee/free-list
  avoidance). A regression here means the leg was weakened or
  unwired.
* positives (``+``): the probe builds ``-Wall -Werror`` clean, the
  leg fires on pair and two-level chain spines (sites ``1 -> 0`` /
  ``2 -> 0`` with ``MCase`` counts decremented), the R1-then-R3
  thunk-producer cascade drops one ``MLet`` plus one ``MCase``, the
  seeded 8-member pair/triple family folds ``8/8`` with ``8``
  distinct normal forms identical before and after, and everything
  stays ``-dmstg-lint`` clean with identical evaluator outcomes
  through the real ``runMstgPipeline``.
* negatives (``-``): every refusal shape fails closed -- a live case
  binder, a non-matching data head, a second data head, a
  binder-count mismatch, a capture hazard, and a literal callee all
  return the input unchanged (``6/6`` refused) -- and a malformed
  module (unknown constructor in an unboxed scrutinee) is refused by
  the pipeline input lint.

Environment mirrors ``test_thunk_rbtree_fastpath_triad.py``:
``PINNED_GHC`` overrides the pinned compiler; binary-dependent legs
SKIP when absent.
"""

from __future__ import annotations

import os
import re
import subprocess
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

OPT_GENERAL_SRC = REPO / "native-hs" / "mstg" / "MstgOptGeneral.hs"
PROBE_SRC = REPO / "native-hs" / "mstg" / "MstgR3UnboxedProbe.hs"

BUILD_PACKAGES = ["base", "containers"]
BUILD_INCLUDES = ["native-hs/mstg", "native-hs/jstg"]

NOTE_TITLE = "Note [Case-Known Constructor and Literal Elimination]"


def pinned_ghc():
    cand = os.environ.get("PINNED_GHC", DEFAULT_GHC)
    if Path(cand).is_file():
        return cand
    return None


def build_probe(ghc, out_dir):
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "r3uprobe"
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
    tmp = REPO / ".build" / "r7-triad-probe"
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
    """Pin the R3 unboxed-scrutinee leg contract in ``MstgOptGeneral.hs``."""

    def _src(self):
        return OPT_GENERAL_SRC.read_text(encoding="utf-8")

    def test_note_block_present_and_referenced(self):
        src = self._src()
        self.assertIn(NOTE_TITLE, src)
        refs = re.findall(
            r"See Note \[Case-Known Constructor and Literal Elimination\]",
            src,
        )
        self.assertGreaterEqual(
            len(refs), 6,
            "rule entry, matchers, substitution, and queries must "
            "cite the Note (%d refs)" % len(refs),
        )

    def test_unboxed_leg_wired_into_case_known_value(self):
        src = self._src()
        self.assertIn("MUnboxedReturn con args -> foldCon con args", src)
        self.assertIn("foldCon con args = case matchDataAlt con alts of", src)
        self.assertIn("MCon con args -> foldCon con args", src)
        # The MCon leg must keep its exact gates (shared foldCon).
        self.assertIn("length binders == length args", src)
        self.assertIn("Just known -> fuseExpr known", src)

    def test_matcher_and_queries_present(self):
        src = self._src()
        for name in ("matchDataAlt", "matchLitAlt", "substFieldArgs",
                     "isCaseKnownSite", "countCaseKnownSites",
                     "nestedFree"):
            self.assertIn(name, src)
        self.assertIn("countCaseKnownSites", src.split(") where")[0])

    def test_fail_closed_gates_present(self):
        src = self._src()
        # Single matching head with dead defaults only.
        self.assertIn("MDefaultAlt -> go found rest", src)
        # A second data head refuses (conservative shadowing rule).
        self.assertIn("Just _ -> Nothing", src)
        # Arity agreement between branch binders and scrutinee fields.
        self.assertIn("length binders == length args", src)
        # Dead case binder in the taken branch.
        self.assertIn("binderIdent binder `Set.notMember` freeVarsExprSet rhs",
                      src)
        # Capture avoidance against binders inside the branch.
        self.assertIn("captured `Set.intersection` boundIdentsExpr rhs", src)
        # Literals never replace callees in function position.
        self.assertIn("litFuns `Set.intersection` appliedFunIdents rhs", src)
        # Nested closure free lists are never stranded.
        self.assertIn("targets `Set.intersection` nestedFree rhs", src)

    def test_no_name_based_special_casing(self):
        src = self._src()
        start = src.index("caseKnownValue :: ")
        end = src.index("-- Pass 4: general worker tiering")
        body = src[start:end]
        for token in ("wMmc", "Pair", "Tup2", "Tup3", "wheel-sieve",
                      "bernoulli", "bernouilli", "nofib", "benchmark",
                      "thunk-sieve", "rb-tree"):
            self.assertNotIn(token, body)

    def test_probe_source_covers_triad_legs(self):
        src = PROBE_SRC.read_text(encoding="utf-8")
        for name in ("pairModule", "chainModule", "cascadeModule",
                     "seedModule", "negLiveBinder", "negNonMatching",
                     "negSecondHead", "negArityMismatch", "negCapture",
                     "negLitCallee", "corruptUnknown"):
            self.assertIn(name, src)


class PositiveExerciseTest(unittest.TestCase):
    """The unboxed-scrutinee leg fires and everything still commutes."""

    def test_probe_wall_werror_build_is_clean(self):
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("pinned GHC not found")
        tmp = REPO / ".build" / "r7-triad-probe"
        proc, _ = build_probe(ghc, tmp)
        self.assertEqual(
            proc.returncode, 0,
            "probe with R3 unboxed leg must build -Wall -Werror clean: "
            + proc.stderr[-3000:],
        )

    def test_probe_pair_and_chain_fire_and_commute(self):
        proc, reason = run_probe()
        if proc is None:
            self.skipTest(reason)
        self.assertEqual(proc.returncode, 0, proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertIn("r3uprobe: PASS", proc.stdout)
        self.assertIn("r3uprobe: pair sites before=1 after=0 mcase before=1 after=0", proc.stdout)
        self.assertIn("r3uprobe: pair eval fused=same piped=same", proc.stdout)
        self.assertIn("r3uprobe: chain sites before=2 after=0 mcase before=2 after=0", proc.stdout)
        self.assertIn("r3uprobe: cascade mlet before=1 after=0 mcase before=1 after=0", proc.stdout)
        self.assertIn("r3uprobe: positives lint=ok", proc.stdout)

    def test_probe_seeded_parity_across_pair_triple_family(self):
        proc, reason = run_probe()
        if proc is None:
            self.skipTest(reason)
        self.assertEqual(proc.returncode, 0, proc.stdout[-2000:] + proc.stderr[-2000:])
        # 8 seeds x pair/triple shapes x three primops x dead-default
        # on/off: every member folds, all 8 normal forms are pairwise
        # distinct (real evaluation, not prebaked outputs), and each
        # matches its own input.
        self.assertIn("r3uprobe: seeds folded=8/8 distinct=8 eval=same", proc.stdout)
        self.assertIn("r3uprobe: PASS", proc.stdout)


class NegativeRefusalTest(unittest.TestCase):
    """Every unboxed-scrutinee refusal shape fails closed."""

    def test_refusal_gates_in_source(self):
        src = OPT_GENERAL_SRC.read_text(encoding="utf-8")
        # Unboxed leg shares the MCon foldCon gates.
        self.assertIn("MUnboxedReturn con args -> foldCon con args", src)
        self.assertIn("_ -> Nothing", src)
        # Dead-binder gate (live binder keeps the scrutiny).
        self.assertIn("binderIdent binder `Set.notMember` freeVarsExprSet rhs", src)
        # Arity gate (binder-count mismatch keeps the scrutiny).
        self.assertIn("length binders == length args", src)

    def test_probe_negatives_refused(self):
        proc, reason = run_probe()
        if proc is None:
            self.skipTest(reason)
        self.assertEqual(proc.returncode, 0, proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertIn("r3uprobe: negatives refused=6/6 lint=ok", proc.stdout)
        self.assertIn("r3uprobe: PASS", proc.stdout)

    def test_probe_malformed_ir_refused(self):
        proc, reason = run_probe()
        if proc is None:
            self.skipTest(reason)
        self.assertEqual(proc.returncode, 0, proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertIn("r3uprobe: corrupt pipeline=refused", proc.stdout)
        self.assertIn("r3uprobe: PASS", proc.stdout)


if __name__ == "__main__":
    unittest.main()
