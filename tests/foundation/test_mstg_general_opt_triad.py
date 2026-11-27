# SPDX-License-Identifier: Apache-2.0
"""R3 case-known elimination triad (INV-QUAL-007).

Focused ``+`` / ``-`` / regression coverage for the strict-fusion R3
tightening in ``native-hs/mstg/MstgOptGeneral.hs`` (``caseKnownValue``):
a ``case`` over a manifest constructor or literal scrutinee selects
its taken branch directly with capture-avoiding field substitution.

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression pins: the ``Note [Case-Known Constructor and Literal
  Elimination]`` contract, the R3 wiring inside ``fuseExpr``, the
  matcher/substitution helpers, and every fail-closed gate
  (single-head shape, arity agreement, dead case binder, capture,
  literal-callee, nested free-list). A regression here means the rule
  was weakened or unwired.
* positives (``+``): the rule fires on manifest scrutiny (constructor
  and literal heads, thunk-mediated R1+R3 cascades, default-first
  order), the checker builds ``-Wall -Werror`` clean, and all 400
  seeded programs commute lint-clean with identical evaluator
  outcomes while reporting a nonzero R3 site count.
* negatives (``-``): every R3 refusal shape fails closed — tick-wrapped
  scrutinees stay intact, live case binders block the rewrite,
  non-matching/second data heads refuse, data heads under literal
  scrutiny refuse, literal-callee substitution refuses, and the two
  dedicated corrupt mutations (arity mismatch, binding literal head)
  are lint-refused or evaluator-refused.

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

BUILD_PACKAGES = ["base", "containers"]
BUILD_INCLUDES = ["native-hs/mstg", "native-hs/jstg"]

NOTE_TITLE = "Note [Case-Known Constructor and Literal Elimination]"
SITES_PREFIX = "mmc: case-known sites: "
MIN_CASE_KNOWN_SITES = 40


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


def _parse_sites(stdout):
    for line in stdout.splitlines():
        if line.startswith(SITES_PREFIX):
            return int(line[len(SITES_PREFIX):].strip())
    raise AssertionError("case-known sites line missing from checker output")


class RegressionContractTest(unittest.TestCase):
    """Pin the R3 rule contract in ``MstgOptGeneral.hs``."""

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

    def test_rule_wired_into_fuse_expr(self):
        src = self._src()
        self.assertIn("caseKnownValue scrut2 binder alts2", src)
        self.assertIn("Just known -> fuseExpr known", src)

    def test_matchers_and_substitution_present(self):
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
        for token in ("wMmc", "Pair", "nofib", "benchmark"):
            self.assertNotIn(token, body)


class PositiveExerciseTest(unittest.TestCase):
    """The R3 tightening fires and everything still commutes."""

    def test_wall_werror_build_is_clean(self):
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("pinned GHC not found")
        tmp = REPO / ".build" / "general-opt-triad-probe"
        proc, _ = build_checker(ghc, tmp)
        self.assertEqual(
            proc.returncode, 0,
            "checker with R3 must build -Wall -Werror clean: "
            + proc.stderr[-3000:],
        )

    def test_seeded_suite_exercises_r3(self):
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
        sites = _parse_sites(proc.stdout)
        self.assertGreaterEqual(
            sites, MIN_CASE_KNOWN_SITES,
            "M9/M10 programs must exercise the R3 tightening",
        )

    def test_r3_families_cover_constructor_and_literal(self):
        src = CHECK_SRC.read_text(encoding="utf-8")
        self.assertIn("genM9", src)
        self.assertIn("genM10", src)
        self.assertIn("MCon pairC", src)
        self.assertIn("MLitAlt", src)
        # Thunk-mediated R1+R3 cascades in both families.
        self.assertIn("MThunk scrut", src)
        self.assertIn("MThunk (MLit litN)", src)


class NegativeRefusalTest(unittest.TestCase):
    """Every R3 refusal shape fails closed."""

    def test_refusal_gates_in_source(self):
        src = OPT_GENERAL_SRC.read_text(encoding="utf-8")
        # Bare-head gate: tick/charge/allocation wrappers fail closed
        # by matching only MCon/MLit scrutinee heads.
        self.assertIn("MCon con args -> case matchDataAlt con alts", src)
        self.assertIn("MLit lit -> case matchLitAlt lit alts", src)
        self.assertIn("_ -> Nothing", src)
        # Second or non-matching heads refuse.
        self.assertIn("Just _ -> Nothing", src)
        self.assertIn("| got == want -> go (Just (binders, rhs)) rest",
                      src)
        self.assertIn("| otherwise -> Nothing", src)
        # Data heads under literal scrutiny refuse.
        self.assertIn("MDataAlt _ -> Nothing", src)
        # Matching literal heads must bind nothing.
        self.assertIn("| got == want && null binders -> go (Just rhs) rest",
                      src)

    def test_dedicated_negatives_fail_closed_by_construction(self):
        src = CHECK_SRC.read_text(encoding="utf-8")
        lint_src = (REPO / "native-hs" / "mstg" / "MstgLint.hs").read_text(
            encoding="utf-8")
        eval_src = (REPO / "native-hs" / "mstg" / "MstgEval.hs").read_text(
            encoding="utf-8")
        self.assertIn('"case-alt-arity-mismatch"', src)
        self.assertIn('"case-lit-alt-binds"', src)
        # Arity mismatch is lint-refused ...
        self.assertIn("alt binder count disagrees", lint_src)
        # ... while the binding literal head is evaluator-refused.
        self.assertIn("literal alternative binds no variables", eval_src)

    def test_bogus_flag_refused(self):
        binary = find_checker()
        if binary is None:
            self.skipTest("mstg-mmc-check not found")
        proc = subprocess.run(
            [binary, "--bogus-r3-flag"], capture_output=True, text=True,
            timeout=60,
        )
        self.assertNotEqual(proc.returncode, 0, "bogus flag accepted")
        self.assertIn("unknown arguments", proc.stderr)


if __name__ == "__main__":
    unittest.main()
