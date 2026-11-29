# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for closed-loop-remediation ``rem-p2-perf-sub2x``.

General enclosing-case collapse (R6) in
``native-hs/mstg/MstgOptGeneral.hs`` (``enclosingCaseCollapse``): a
single-use thunk-like binding scrutinized once by its own enclosing
``case`` collapses into the scrutinee, removing one heap thunk plus
one update frame per site on every managed backend (JVM, CoreCLR,
WasmGC, LLVM ``.bc``). The rule is keyed strictly on AST shape,
occurrence cardinality, and arity: no gate inspects binder,
constructor, primop, or literal identities, so the win is general
across thunk/ADT workloads (the ``let``-then-``case`` spines GHC
emits for scrutinized ``filter``/``sieve``/``ins``/``lookupT``-shaped
calls) rather than benchmark-specific.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression pins: the ``Note [Enclosing-Case Collapse]`` contract,
  the R6 wiring inside ``tryFuse`` (R5, then R1, then R6, then R2),
  the matcher/query helpers, and every fail-closed gate
  (single non-recursive group, collapsible right-hand side,
  whole-body bare-case scrutinee, non-empty alternatives, single use,
  no self-mention, no rebinding, capture avoidance). A regression
  here means the rule was weakened or unwired.
* positives (``+``): the probe builds ``-Wall -Werror`` clean, the
  R6 collapse fires on pair and two-level chain spines (sites
  ``1 -> 0`` / ``2 -> 0`` with dispatch counts preserved and ``MLet``
  counts reduced), the seeded 8-member thunk/ADT family collapses
  ``8/8`` with ``8`` distinct normal-form outcomes identical before
  and after, and everything stays ``-dmstg-lint`` clean with
  identical evaluator outcomes through the real ``runMstgPipeline``.
* negatives (``-``): every R6 refusal shape fails closed -- a
  recursive group, a multi-use binder, a lazy field use of a bottom
  thunk (which stays unentered at WHNF), a multi-argument closure
  right-hand side, and a single use inside a case on an opaque
  scrutinee all return the input unchanged (``5/5`` refused) -- and a
  malformed module (data-alt binder arity disagreeing with the
  constructor) is refused by the pipeline input lint.

Environment mirrors ``test_mstg_general_opt_triad.py``:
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
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

OPT_GENERAL_SRC = REPO / "native-hs" / "mstg" / "MstgOptGeneral.hs"
PROBE_SRC = REPO / "native-hs" / "mstg" / "MstgR6CollapseProbe.hs"

BUILD_PACKAGES = ["base", "containers"]
BUILD_INCLUDES = ["native-hs/mstg", "native-hs/jstg"]

NOTE_TITLE = "Note [Enclosing-Case Collapse]"


def pinned_ghc():
    cand = os.environ.get("PINNED_GHC", DEFAULT_GHC)
    if Path(cand).is_file():
        return cand
    return None


def build_probe(ghc, out_dir):
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "r6probe"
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
    tmp = REPO / ".build" / "r6-triad-probe"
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
    """Pin the R6 rule contract in ``MstgOptGeneral.hs``."""

    def _src(self):
        return OPT_GENERAL_SRC.read_text(encoding="utf-8")

    def test_note_block_present_and_referenced(self):
        src = self._src()
        self.assertIn(NOTE_TITLE, src)
        refs = re.findall(
            r"See Note \[Enclosing-Case Collapse\]",
            src,
        )
        self.assertGreaterEqual(
            len(refs), 4,
            "rule entry, guard scope, and queries must "
            "cite the Note (%d refs)" % len(refs),
        )

    def test_rule_wired_between_r1_and_r2(self):
        src = self._src()
        idx_r1 = src.index("Just fused -> Just (fuseExpr fused)")
        idx_r6 = src.index("Just collapsed -> Just (fuseExpr collapsed)")
        idx_r2 = src.index("Nothing -> fmap fuseExpr (fuseR2 binder rhs body)")
        self.assertLess(idx_r1, idx_r6)
        self.assertLess(idx_r6, idx_r2)
        self.assertIn(
            "Nothing -> case enclosingCaseCollapse binder rhs body of",
            src,
        )

    def test_matcher_and_queries_present(self):
        src = self._src()
        for name in ("enclosingCaseCollapse", "isEnclosingCaseSite",
                     "countEnclosingCaseSites"):
            self.assertIn(name, src)
        self.assertIn("countEnclosingCaseSites", src.split(") where")[0])

    def test_fail_closed_gates_present(self):
        src = self._src()
        # Whole-body bare-case scrutinee with non-empty alternatives.
        self.assertIn("(Just scrutinee, MCase (MVar v) caseBinder altType alts)", src)
        self.assertIn("not (null alts)", src)
        # Thunk-like right-hand sides only; function closures refuse.
        self.assertIn("MClosure _ _ _ [] e _ _ -> Just e", src)
        self.assertIn("MClosure _ _ _ _ _ _ _ -> Nothing", src)
        # Tick-carrying cells refuse (mirrors R5 attribution guard).
        self.assertIn("MConRhs _ con args Nothing -> Just (MCon con args)", src)
        self.assertIn("MConRhs _ _ _ (Just _) -> Nothing", src)
        # Single use, no self-mention, no rebinding, capture avoidance.
        self.assertIn("length (collectUses (Map.singleton target 0) False body) == 1", src)
        self.assertIn("target `Set.notMember` freeVarsRhsSet rhs", src)
        self.assertIn("target `Set.notMember` boundIdentsExpr body", src)
        self.assertIn("Set.null (Set.filter isLocalIdent (freeVarsRhsSet rhs) `Set.intersection` boundIdentsExpr body)", src)
        self.assertIn("_ -> Nothing", src)

    def test_no_name_based_special_casing(self):
        src = self._src()
        start = src.index("-- Note [Enclosing-Case Collapse]\n")
        end = src.index("-- | R6 (enclosing-case collapse)")
        body = src[start:end]
        for token in ("thunk-sieve", "rb-tree", "sieve", "balance",
                      "nofib", "benchmark", "filter", "lookup"):
            self.assertNotIn(token, body)

    def test_probe_source_covers_triad_legs(self):
        src = PROBE_SRC.read_text(encoding="utf-8")
        for name in ("pairModule", "chainModule", "seedModule",
                     "negRecursive", "negMultiUse", "negLazyBottom",
                     "negFunClosure", "negCaseOnOther", "corruptArity"):
            self.assertIn(name, src)


class PositiveExerciseTest(unittest.TestCase):
    """The R6 collapse fires and everything still commutes."""

    def test_probe_wall_werror_build_is_clean(self):
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("pinned GHC not found")
        tmp = REPO / ".build" / "r6-triad-probe"
        proc, _ = build_probe(ghc, tmp)
        self.assertEqual(
            proc.returncode, 0,
            "R6 probe must build -Wall -Werror clean: "
            + proc.stderr[-3000:],
        )

    def test_probe_collapse_fires_and_commutes(self):
        proc, reason = run_probe()
        if proc is None:
            self.skipTest(reason)
        self.assertEqual(proc.returncode, 0, proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertIn("r6probe: PASS", proc.stdout)
        self.assertIn("r6probe: pair sites before=1 after=0", proc.stdout)
        self.assertIn("r6probe: pair mlet before=1 after=0 mcase=1", proc.stdout)
        self.assertIn("r6probe: pair eval fused=same piped=same", proc.stdout)
        self.assertIn("r6probe: chain sites before=2 after=0 mcase=2", proc.stdout)
        self.assertIn("r6probe: positives lint=ok", proc.stdout)

    def test_probe_seeded_parity_across_thunk_adt_family(self):
        proc, reason = run_probe()
        if proc is None:
            self.skipTest(reason)
        self.assertEqual(proc.returncode, 0, proc.stdout[-2000:] + proc.stderr[-2000:])
        # 8 seeds x 3 thunk flavors (thunk / single-entry / nullary
        # closure) x pair/cons ADTs: every member collapses, all 8
        # normal forms are pairwise distinct (real compilation, not
        # prebaked outputs), and each matches its own input.
        self.assertIn("r6probe: seeds collapsed=8/8 distinct=8 eval=same", proc.stdout)
        self.assertIn("r6probe: PASS", proc.stdout)


class NegativeRefusalTest(unittest.TestCase):
    """Every R6 refusal shape fails closed."""

    def test_refusal_gates_in_source(self):
        src = OPT_GENERAL_SRC.read_text(encoding="utf-8")
        # Multi-binding or recursive groups never reach the rule.
        self.assertIn("tryFuse [MstgBind binder rhs] body False =", src)
        self.assertIn("tryFuse _ _ _ = Nothing", src)
        # Empty alternative lists refuse (demanded case must select).
        self.assertIn("not (null alts)", src)
        # Non-scrutinee bodies refuse (only the whole-body case).
        self.assertIn("case (collapseScrutinee rhs, body) of", src)

    def test_probe_negatives_refused(self):
        proc, reason = run_probe()
        if proc is None:
            self.skipTest(reason)
        self.assertEqual(proc.returncode, 0, proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertIn("r6probe: negatives refused=5/5 lint=ok", proc.stdout)
        self.assertIn("r6probe: PASS", proc.stdout)

    def test_probe_lazy_bottom_stays_lazy(self):
        # The lazy-bottom negative is structural: the module is
        # unchanged by the pass and lint-clean, so the diverging
        # payload is never entered (it is not evaluated anywhere --
        # evaluating it would hang the probe, which is exactly the
        # laziness property under test).
        proc, reason = run_probe()
        if proc is None:
            self.skipTest(reason)
        self.assertEqual(proc.returncode, 0, proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertIn("r6probe: negatives refused=5/5 lint=ok", proc.stdout)

    def test_probe_malformed_ir_refused(self):
        proc, reason = run_probe()
        if proc is None:
            self.skipTest(reason)
        self.assertEqual(proc.returncode, 0, proc.stdout[-2000:] + proc.stderr[-2000:])
        self.assertIn("r6probe: corrupt pipeline=refused", proc.stdout)
        self.assertIn("r6probe: PASS", proc.stdout)


if __name__ == "__main__":
    unittest.main()
