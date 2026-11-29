# SPDX-License-Identifier: Apache-2.0
"""Strict-fusion closure free-variable triad (INV-QUAL-007).

Focused ``+`` / ``-`` / regression coverage for the strict-fusion
capture-list gates in ``native-hs/mstg/MstgOptGeneral.hs``
(``closureFreeIdentsExpr``): every binding-removing fusion rule
(``fuseJoinSingle``, ``fuseR1``, ``enclosingCaseCollapse``,
``strictConProjBind``, ``fuseR2``) refuses when the removed binder is
captured in a nested closure's declared ``rhsFree`` list. Without the
gates, removing the binder strands the declaration and ``-dmstg-lint``
fails with ``closure free variable out of scope`` (the ``suite35``
``strict-fusion`` failures naming join binders such as ``$w$j3``,
``$j8`` and ``exit``).

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression pins: the ``closureFreeIdentsExpr`` helper, the five
  rule gates, and every ``Note`` bullet documenting them. A regression
  here means a gate was weakened or unwired.
* positives (``+``): the checker builds ``-Wall -Werror`` clean, the
  regression module stays lint-clean through ``strictFusion`` and the
  ``strict-fusion`` pipeline, and every valid firing shape (same-scope
  join inline, R1+R3 cascade, enclosing-case collapse, constructor
  projection) still fires with identical evaluator outcomes.
* negatives (``-``): every capture-list refusal shape fails closed
  (the input is returned unchanged), and the corrupt-IR leg is
  pipeline-refused.

Environment mirrors ``test_mstg_general_opt_triad.py``: ``PINNED_GHC``
overrides the pinned compiler, ``MSTG_FV_CHECK`` points at a built
``mstg-strictfusion-fv-check`` binary, binary-dependent legs SKIP when
absent.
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
CHECK_SRC = REPO / "native-hs" / "mstg" / "MstgStrictFusionFvCheck.hs"

# Fixed probe build dir: ``ghc --make`` reuses ``obj/`` fingerprints
# across runs, so only the first (cold) build pays full price. Kept
# under ``.build`` (never committed) and disjoint from the shipped
# ``native-cli/bin`` tree.
PROBE_BUILD_DIR = REPO / ".build" / "strictfusion-fv-triad-probe"

BUILD_PACKAGES = ["base", "containers"]
BUILD_INCLUDES = ["native-hs/mstg", "native-hs/jstg"]

JOIN_NOTE_TITLE = "Note [Single-Use Join Inlining]"
R6_NOTE_TITLE = "Note [Enclosing-Case Collapse]"
R5_NOTE_TITLE = "Note [Strict Constructor Field Projection]"


def pinned_ghc():
    cand = os.environ.get("PINNED_GHC", DEFAULT_GHC)
    if Path(cand).is_file():
        return cand
    return None


def find_checker():
    cand = os.environ.get("MSTG_FV_CHECK")
    if cand and Path(cand).is_file():
        return cand
    build_root = os.environ.get("BUILD_ROOT", str(REPO / ".build"))
    cand = Path(build_root) / "native-cli" / "bin" / "mstg-strictfusion-fv-check"
    if cand.is_file():
        return str(cand)
    probe = PROBE_BUILD_DIR / "mstg-strictfusion-fv-check"
    if probe.is_file():
        return str(probe)
    return None


def build_checker(ghc, out_dir):
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "mstg-strictfusion-fv-check"
    # ``-O0``: the checker binary needs no optimization; ``-O1``
    # codegen on ``MstgOptGeneral`` (~4k lines + deps) is what pushed
    # cold builds past 280s. ``-Wall -Werror`` still gates cleanliness.
    cmd = (
        [ghc, "--make", "-O0", "-Wall", "-Werror", "-threaded",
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
    """Pin the capture-list gate contract in ``MstgOptGeneral.hs``."""

    def _src(self):
        return OPT_GENERAL_SRC.read_text(encoding="utf-8")

    def test_helper_present(self):
        src = self._src()
        self.assertIn("closureFreeIdentsExpr :: MstgExpr -> Set.Set MstgIdent",
                      src)
        self.assertIn("Set.fromList free `Set.union` go body", src)

    def test_join_gate_present(self):
        src = self._src()
        self.assertIn("target `Set.notMember` closureFreeIdentsExpr body",
                      src)
        self.assertIn(JOIN_NOTE_TITLE, src)
        self.assertIn("instead of sitting under a closure", src)

    def test_r1_r5_r6_gates_present(self):
        src = self._src()
        # R1, R6 and R5 each refuse captured binders; R2 refuses
        # outside-branch captures.
        self.assertGreaterEqual(
            src.count("closureFreeIdentsExpr body"), 3,
            "fuseJoinSingle, fuseR1, enclosingCaseCollapse and "
            "strictConProjBind must each consult the capture-list gate",
        )
        self.assertIn("target `Set.notMember` outside before after", src)

    def test_notes_document_gates(self):
        src = self._src()
        for title in (JOIN_NOTE_TITLE, R6_NOTE_TITLE, R5_NOTE_TITLE):
            self.assertIn(title, src)
        self.assertIn("closureFreeIdentsExpr", src)

    def test_no_name_based_special_casing(self):
        src = self._src()
        start = src.index("closureFreeIdentsExpr :: ")
        end = src.index("-- Pass 2: contification")
        body = src[start:end]
        for token in ("$w$j", "exit", "nofib", "benchmark", "suite35"):
            self.assertNotIn(token, body)


class PositiveExerciseTest(unittest.TestCase):
    """Valid fusion shapes still fire lint-clean with equal outcomes."""

    def test_wall_werror_build_is_clean(self):
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("pinned GHC not found")
        proc, _ = build_checker(ghc, PROBE_BUILD_DIR)
        self.assertEqual(
            proc.returncode, 0,
            "FV checker must build -Wall -Werror clean: "
            + proc.stderr[-3000:],
        )

    def test_checker_passes(self):
        binary = find_checker()
        if binary is None:
            self.skipTest("mstg-strictfusion-fv-check not found")
        proc = subprocess.run(
            [binary], capture_output=True, text=True, timeout=280,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertIn("fvcheck: PASS", proc.stdout)

    def test_regression_module_refused_lint_clean(self):
        binary = find_checker()
        if binary is None:
            self.skipTest("mstg-strictfusion-fv-check not found")
        proc = subprocess.run(
            [binary], capture_output=True, text=True, timeout=280,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertRegex(proc.stdout, r"regJoin refused=True")
        self.assertRegex(proc.stdout, r"pipeline reg=RIGHT lint-clean")

    def test_positives_fire_with_equal_eval(self):
        binary = find_checker()
        if binary is None:
            self.skipTest("mstg-strictfusion-fv-check not found")
        proc = subprocess.run(
            [binary], capture_output=True, text=True, timeout=280,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertRegex(proc.stdout, r"posJoin lne 1->0")
        self.assertRegex(proc.stdout, r"posR1 mlet 1->0")
        self.assertRegex(proc.stdout, r"posR6 mlet 1->0")
        self.assertRegex(proc.stdout, r"posR5 mlet 1->1")
        self.assertIn("positives lint=True", proc.stdout)

    def test_checker_covers_triad_families(self):
        src = CHECK_SRC.read_text(encoding="utf-8")
        for name in ("regJoin", "posJoin", "posR1", "posR6", "posR5",
                     "negR1", "negR5", "negR2", "corruptArity"):
            self.assertIn(name, src)
        self.assertIn("MLetNoEscape", src)
        self.assertIn("MConRhs", src)
        self.assertIn("MDefaultAlt", src)


class NegativeRefusalTest(unittest.TestCase):
    """Every capture-list refusal shape fails closed."""

    def test_refusals_in_source(self):
        src = OPT_GENERAL_SRC.read_text(encoding="utf-8")
        # Join inlining refuses captured binders.
        self.assertIn("not (hasClosureRhs closureBody)", src)
        self.assertIn("target `Set.notMember` closureFreeIdentsExpr body",
                      src)
        # R2 exempts only the consuming branch.
        self.assertIn("outside before after", src)
        # Every rule returns the input unchanged on refusal.
        self.assertIn("_ -> Nothing", src)

    def test_negatives_refused_and_corrupt_rejected(self):
        binary = find_checker()
        if binary is None:
            self.skipTest("mstg-strictfusion-fv-check not found")
        proc = subprocess.run(
            [binary], capture_output=True, text=True, timeout=280,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        self.assertRegex(proc.stdout, r"negatives refused=3/3")
        self.assertIn("negatives lint=True", proc.stdout)
        self.assertIn("corrupt pipeline=refused", proc.stdout)

    def test_no_weakened_lint_or_eval(self):
        src = CHECK_SRC.read_text(encoding="utf-8")
        # Every leg asserts lint cleanliness and evaluator parity.
        self.assertIn("lintErrors", src)
        self.assertIn("evalOutcome", src)
        self.assertGreaterEqual(len(re.findall(r"evalOutcome \w+ ==",
                                               src)), 5)


if __name__ == "__main__":
    unittest.main()
