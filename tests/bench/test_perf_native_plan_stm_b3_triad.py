"""INV-QUAL-007 triad for perf/native-plan-stm-b3 (native plan STM slice).

The owned ``native-hs/plan/`` slice paid O(N^2) list appends,
``nub`` duplicate scans, and repeated linear probes on growing
inputs: left-nested ``(++)`` folds in op-name/app-fun collectors,
``elem``/``notElem`` scans over formals/owned/scope lists,
per-primop ``countPrim`` traversals, repeated table scans for
constructor indexes, and ``nub``-based uniqueness checks. The repair
replaces them with ``Data.Set``/``Data.Map.Strict`` indexes keyed on
``show`` spellings, difference-list accumulation, hoisted per-call
pools, and fused single-pass lowering. Zero new CLI flags
(INV-QUAL-006), zero benchmark-specific special-casing, identical
emission order and fail-closed refusals.

INV-QUAL-007 triad mapping (all legs live in this module plus the
standalone Haskell check it builds and runs):

* regression: the exact new shapes absent pre-fix (``ordNubOn``,
  ``ordNubLastOn``, ``allUniqueOn``, ``censusBanks``, ``firstWinsIx``,
  ``ScopeIx``/``scopeIxFrom``/``scopeIxExtend``/``lookupLocalIx``,
  ``factsD``, ``primCounts``, ``posIx``/``slotIx``, ``conIndexOf``,
  ``opNamesIx``/``isOwnedIx``, ``collectOpNamesD``/``collectAppFunsD``,
  ``sameSet``) plus the absence of every remaining ``nub`` call in the
  owned files, and the live ``PerfNativePlanStmB3Check`` agreement
  that cannot pass on the pre-fix tree (the new entry points do not
  exist there).
* positive (+): valid general behaviour that must stay green -- the
  live check binary builds clean under the strict flag set
  (``-Wall -Werror -Wincomplete-patterns``) and every leg passes
  (order/duplicates/refusal agreement on seeded inputs, table/context
  resolution, sub-quadratic scaling, fail-closed refusals); every
  edited module keeps its export list; the scoped ``git status`` shows
  changes only in the owned set plus the Check and this triad.
* negative (-): refusals and fail-closed behaviour -- missing,
  duplicated, ambiguous, unqualified, and layout-mismatched
  constructor rows refuse deterministically with the exact pinned
  literals (proved inside the check binary); no benchmark, symbol, or
  constant token appears in any new or edited code (INV-QUAL-006); no
  edited library module grows CLI surface.

No timing assertions: this lane pins the mechanism (set/map probes,
difference lists, fused single-pass lowering, byte-identical
emission order), never wall-clock ratios. This module never skips:
an unavailable pinned GHC leg fails loudly instead of passing
vacuously.
"""

from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PLAN = ROOT / "native-hs" / "plan"
CHECK = PLAN / "PerfNativePlanStmB3Check.hs"

PINNED_GHC = os.environ.get(
    "PINNED_GHC",
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc",
)
JAVA_HOME = os.environ.get(
    "JAVA_HOME",
    "/nix/store/jk6z18q3jmjwybr74w54wlavw2in3g5q-temurin-bin-25.0.3",
)

# Owned production files for this batch: the ONLY .hs modules this
# slice may touch (plus the new Check file and this triad).
OWNED = (
    "ModuleAlgebraicBranchContext.hs",
    "ModuleAlgebraicInfo.hs",
    "ModuleAlgebraicTreeMainMethods.hs",
    "ModuleAlgebraicTreePlan.hs",
    "ModuleLexicalCarrierContext.hs",
    "ModuleLexicalInfo.hs",
    "ModuleLexicalThunkMethods.hs",
    "ModuleLexicalThunkPlan.hs",
    "ModuleStmApp.hs",
    "ModuleStmAppLower.hs",
    "ModuleStmEntrySeq.hs",
    "ModuleStmEntrySeqBypass.hs",
    "ModuleStmEntrySeqForward.hs",
    "ModuleStmMainContext.hs",
    "ModuleStmMainLower.hs",
    "ModuleStmMainTables.hs",
)

# Regression pins: new shapes absent pre-fix (each fails on the old tree).
REGRESSION_PINS = (
    (PLAN / "ModuleLexicalThunkPlan.hs", "ordNubOn :: Ord b => (a -> b) -> [a] -> [a]"),
    (PLAN / "ModuleLexicalThunkPlan.hs", "allUniqueOn :: Ord b => (a -> b) -> [a] -> Bool"),
    (PLAN / "ModuleLexicalThunkPlan.hs", "factsD :: Facts -> FactsD"),
    (PLAN / "ModuleLexicalThunkPlan.hs", "firstWinsIx ::"),
    (PLAN / "ModuleLexicalThunkPlan.hs", "scopeIxFrom :: Scope -> ScopeIx"),
    (PLAN / "ModuleLexicalThunkPlan.hs", "scopeIxExtend ::"),
    (PLAN / "ModuleLexicalThunkPlan.hs", "lookupLocalIx ::"),
    (PLAN / "ModuleLexicalThunkPlan.hs", "censusBanks :: [LexicalCapture] -> (Int, Int, Int)"),
    (PLAN / "ModuleLexicalInfo.hs", "let (w,r,_)=censusBanks "),
    (PLAN / "ModuleLexicalInfo.hs", "mapM (lookupLocalIx scopeIx)"),
    (PLAN / "ModuleAlgebraicBranchContext.hs", "sameSet xs ys"),
    (PLAN / "ModuleAlgebraicBranchContext.hs", "allUniqueOn ::"),
    (PLAN / "ModuleStmApp.hs", "opNamesIx :: [String] -> Set.Set String"),
    (PLAN / "ModuleStmApp.hs", "isOwnedIx ::"),
    (PLAN / "ModuleStmApp.hs", "collectOpNamesD ::"),
    (PLAN / "ModuleStmApp.hs", "collectAppFunsD ::"),
    (PLAN / "ModuleStmAppLower.hs", "posIx ::"),
    (PLAN / "ModuleStmAppLower.hs", "slotIx ::"),
    (PLAN / "ModuleStmEntrySeq.hs", "primCounts ::"),
    (PLAN / "ModuleStmEntrySeqBypass.hs", "primCounts ::"),
    (PLAN / "ModuleStmEntrySeqForward.hs", "primCounts ::"),
    (PLAN / "ModuleStmMainTables.hs", "conIndexOf ::"),
    (PLAN / "ModuleStmMainTables.hs", "mtblIndex ::"),
    (PLAN / "ModuleStmMainContext.hs", "conIndexOf ::"),
    (PLAN / "ModuleStmMainContext.hs", "mctxIndex ::"),
    (PLAN / "ModuleStmMainLower.hs", "ordNubLastOn ::"),
    (PLAN / "ModuleStmMainLower.hs", "freeGoWith ::"),
    (PLAN / "ModuleStmMainLower.hs", "ordNubLastOn id"),
    (CHECK, "PerfNativePlanStmB3Check: native plan STM/algebraic/lexical O(N log N) slice"),
)

# Export-list spot pins: these names must stay exported (INV-QUAL-004
# module discipline; the batch preserves every export list).
EXPORT_PINS = (
    (PLAN / "ModuleStmMainTables.hs", "mkMainTables"),
    (PLAN / "ModuleStmMainTables.hs", "mainTablesConIndex"),
    (PLAN / "ModuleStmMainContext.hs", "mkMainContext"),
    (PLAN / "ModuleStmMainContext.hs", "mainContextConIndex"),
    (PLAN / "ModuleStmApp.hs", "flattenCatchSats"),
    (PLAN / "ModuleStmApp.hs", "summarizeStmAppDiagnosis"),
    (PLAN / "ModuleStmEntrySeq.hs", "entrySeqDiagnosis"),
    (PLAN / "ModuleStmEntrySeq.hs", "lowerStmEntrySeqMethods"),
    (PLAN / "ModuleLexicalThunkPlan.hs", "analyzeLexicalThunkPlan"),
    (PLAN / "ModuleLexicalThunkPlan.hs", "lookupLocal"),
)

# Refusal literals: fail-closed behavior the slice must preserve.
REFUSAL_PINS = (
    (PLAN / "ModuleStmMainTables.hs", "stm-main request constructor table lacks the source constructor identity"),
    (PLAN / "ModuleStmMainTables.hs", "stm-main request constructor table duplicates the source constructor identity"),
    (PLAN / "ModuleStmMainTables.hs", "stm-main request constructor tag or field layout disagrees with source"),
    (PLAN / "ModuleStmMainTables.hs", "stm-main constructor request rows disagree with all source boxed constructors"),
    (PLAN / "ModuleStmMainTables.hs", "stm-main allocation constructor identity is not fully qualified"),
)

# New-logic regions must carry zero benchmark tokens (INV-QUAL-006).
# Only distinctive multi-character names are listed: short fragments
# such as "tak"/"fib" occur inside ordinary words ("take") and would
# false-positive on untouched code.
FORBIDDEN_TOKENS = (
    "nofib",
    "bernoulli",
    "pidigits",
    "wheel-sieve",
    "sentinel",
    "showkernel",
    "benchmark-suite",
)


def _text(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _code_text(path: Path) -> str:
    """File text with the order-preserving dedup helper names and quoted
    ``'nub'`` comment mentions removed, so a word-boundary ``nub`` hit
    is always a genuine remaining quadratic call."""
    text = _text(path)
    for token in ("ordNubOn", "ordNubLastOn", "nubOrd", "'nub'"):
        text = text.replace(token, "")
    return text


def _scannable_text(path: Path) -> str:
    """File text minus this triad's own ``FORBIDDEN_TOKENS`` definition
    block, so the token audit cannot false-positive on the denylist
    itself."""
    text = _text(path)
    start = text.find("FORBIDDEN_TOKENS = (")
    if start < 0:
        return text
    end = text.find(")", start)
    if end < 0:
        return text
    return text[:start] + text[end + 1:]


def _ghc_or_fail() -> str:
    ghc = PINNED_GHC
    if not (Path(ghc).is_file() and os.access(ghc, os.X_OK)):
        raise AssertionError(f"live Haskell leg unavailable: no pinned GHC at {ghc}")
    return ghc


def _env() -> dict[str, str]:
    env = dict(os.environ)
    env["JAVA_HOME"] = JAVA_HOME
    env["PATH"] = os.path.join(JAVA_HOME, "bin") + os.pathsep + env.get("PATH", "")
    return env


def _build_and_run(ghc: str, tmp: Path) -> subprocess.CompletedProcess[str]:
    obj = tmp / "obj"
    obj.mkdir(parents=True, exist_ok=True)
    out = tmp / "bin" / "perf-native-plan-stm-b3-check"
    out.parent.mkdir(parents=True, exist_ok=True)
    build = subprocess.run(
        [
            ghc, "--make", "-O1",
            "-Wall", "-Werror", "-Wincomplete-patterns",
            "-threaded", "-rtsopts",
            "-hide-all-packages",
            "-package", "base", "-package", "bytestring",
            "-package", "containers", "-package", "directory",
            "-package", "filepath", "-package", "text", "-package", "unix",
            "-inative-hs/plan", "-inative-hs/driver",
            "-inative-hs/jstg", "-inative-hs/codegen",
            "-main-is", "Main",
            str(CHECK),
            "-outputdir", str(obj), "-o", str(out),
        ],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT), env=_env(),
    )
    if build.returncode != 0:
        raise AssertionError(
            "check binary build failed:\n" + build.stdout[-4000:] + build.stderr[-4000:]
        )
    run = subprocess.run(
        [str(out)], capture_output=True, text=True, timeout=300,
        cwd=str(ROOT), env=_env(),
    )
    return run


class RegressionPinsTests(unittest.TestCase):
    """Regression: lane source pins absent pre-fix."""

    def test_source_pins_present(self) -> None:
        for path, token in REGRESSION_PINS:
            with self.subTest(path=path.name, token=token):
                self.assertTrue(path.is_file(), f"missing owned file {path}")
                self.assertIn(token, _text(path), f"missing pin {token}")

    def test_no_nub_calls_in_owned_files(self) -> None:
        for name in OWNED:
            with self.subTest(module=name):
                text = _code_text(PLAN / name)
                self.assertIsNone(
                    re.search(r"\bnub\b", text),
                    f"remaining nub call in owned file {name}",
                )

    def test_export_lists_preserved(self) -> None:
        for path, token in EXPORT_PINS:
            with self.subTest(path=path.name, token=token):
                self.assertIn(token, _text(path), f"export lost {token}")

    def test_refusal_literals_preserved(self) -> None:
        for path, token in REFUSAL_PINS:
            with self.subTest(path=path.name, token=token):
                self.assertIn(token, _text(path), f"refusal lost {token}")

    def test_change_scope_clean(self) -> None:
        # INV-QUAL-007 scope: tracked changes under the deliverable
        # roots must stay inside the owned set plus the Check and this
        # triad; nothing else in jvm/native-hs/scripts/tests moves.
        allowed = {f"native-hs/plan/{name}" for name in OWNED}
        allowed |= {
            "native-hs/plan/PerfNativePlanStmB3Check.hs",
            "tests/bench/test_perf_native_plan_stm_b3_triad.py",
        }
        probe = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no",
             "--", "jvm", "native-hs", "scripts", "tests"],
            capture_output=True, text=True, timeout=60, cwd=str(ROOT),
        )
        self.assertEqual(probe.returncode, 0, msg=probe.stderr[-2000:])
        stray = [
            line for line in probe.stdout.splitlines()
            if line.strip().split(None, 1)[-1] not in allowed
        ]
        self.assertEqual(stray, [], msg=f"out-of-scope changes: {stray}")


class PositiveTests(unittest.TestCase):
    """Positive (+): the live check builds clean and every leg passes."""

    def test_check_binary_builds_and_passes(self) -> None:
        ghc = _ghc_or_fail()
        with tempfile.TemporaryDirectory(prefix="perf-stm-b3-") as raw:
            run = _build_and_run(ghc, Path(raw))
        self.assertEqual(run.returncode, 0, msg=run.stderr[-4000:])
        self.assertIn("legs=9 failures=0", run.stdout)
        self.assertIn("DONE", run.stdout)


class NegativeTests(unittest.TestCase):
    """Negative (-): refusals stay fail-closed, zero benchmark tokens."""

    def test_no_benchmark_tokens(self) -> None:
        targets = [PLAN / name for name in OWNED] + [CHECK, Path(__file__)]
        for path in targets:
            with self.subTest(path=path.name):
                lowered = _scannable_text(path).lower()
                for token in FORBIDDEN_TOKENS:
                    self.assertNotIn(
                        token, lowered,
                        f"benchmark token {token!r} in {path.name}",
                    )

    def test_no_new_cli_surface_in_libraries(self) -> None:
        for name in OWNED:
            with self.subTest(module=name):
                text = _text(PLAN / name)
                is_main = re.search(r"^module Main\b", text, re.M) is not None
                if is_main:
                    continue
                self.assertNotIn("getArgs", text, f"CLI surface in {name}")
                self.assertNotIn("getProgName", text, f"CLI surface in {name}")

    def test_check_takes_no_flags(self) -> None:
        text = _text(CHECK)
        self.assertNotIn("getArgs", text)
        self.assertNotIn("GetOpt", text)
        # Word-boundary match: helper names must not count as argv use.
        self.assertIsNone(re.search(r"\bargv\b", text))


if __name__ == "__main__":
    unittest.main()
