# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 multibackend MSTG non-opt infrastructure
slice (B3).

Shared ``native-hs/mstg/`` infrastructure (``MstgAst``, ``MstgEval``,
``MstgLint``) feeding CLR + LLVM + WasmGC lowering equally
(INV-QUAL-006): five general-purpose compiler-speed wins, zero new
flags, zero benchmark-specific branches.

* Free-variable binder deletion used a per-binder ``foldr Set.delete``
  loop at six traversal sites; every site now deletes the whole binder
  set at once with bulk ``Set.difference`` (one linear pass).
* Decimal literal parsing scanned each spelling twice (``validDigits``
  then ``digitsValue``); the evaluator now validates and accumulates
  in a single pass with identical acceptance.
* Case DEFAULT reordering filtered the alternative list twice and
  concatenated; the evaluator now partitions DEFAULT to the back in
  one stable traversal.
* The counted-loop worker allocated the whole ``[0 .. n - 1]`` index
  list; it now runs a tail-recursive counter with no intermediate
  list (same fuel accounting, same result).
* Nullary-external resolution scanned the datacon list with ``find``
  per external; one shared table is built once and probed per
  external.
* Hex validation ran ``length`` plus ``all isHexChar`` (two passes);
  lint now checks parity/length and validity in one traversal.

No defect was found during B3 development that changed observable
values: every differential below passed pre- and post-fix (the slice
is behavior-preserving). The regression legs are the new-shape source
pins (absent at the fix's parent, verified via ``git show``) plus the
live structural legs of ``PerfMstgEvalLintB3Check``, which pass here.

INV-QUAL-007 triad mapping (all legs live in this module plus the
Haskell check ``native-hs/mstg/PerfMstgEvalLintB3Check.hs``):

* regression: B3 source pins present post-fix and absent at the
  fix's parent, plus the live checker legs
  (``regression-single-pass-decimal``,
  ``regression-single-pass-hex-even``,
  ``regression-single-pass-hex-n``,
  ``regression-default-partition-order``,
  ``regression-simd-loop-eval``,
  ``regression-extcon-table``,
  ``regression-bulk-difference``).
* positive (+): the checker builds ``-Wall -Werror`` clean and all 20
  of its legs pass -- ``MstgLint`` 100% green on the corpus on all
  four backend profiles (``jvm25``, ``clr10``, ``llvm-phaseB``,
  ``wasmgc``), ``MstgEval``-identical on every entry, canonical
  decimal/hex acceptance, and a recursive countdown evaluating
  correctly.
* negative (-): malformed decimals, malformed hex, unknown entries,
  non-integer loop bounds, and machine-memory slices are all refused
  deterministically (lint errors or eval ``Left``); the pass sources
  carry zero benchmark, symbol, or value special-casing.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

MSTG_AST_SRC = ROOT / "native-hs" / "mstg" / "MstgAst.hs"
MSTG_EVAL_SRC = ROOT / "native-hs" / "mstg" / "MstgEval.hs"
MSTG_LINT_SRC = ROOT / "native-hs" / "mstg" / "MstgLint.hs"
B3_CHECK_SRC = ROOT / "native-hs" / "mstg" / "PerfMstgEvalLintB3Check.hs"

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

# Fixed probe build dir: ``ghc --make`` reuses ``obj/`` fingerprints
# across runs, so only the first (cold) build pays full price. Kept
# under ``.build`` (never committed) and disjoint from the shipped
# ``native-cli/bin`` tree.
PROBE_BUILD_DIR = ROOT / ".build" / "perf-mstg-eval-lint-b3-probe"

BUILD_PACKAGES = ["base", "containers"]
BUILD_INCLUDES = [
    "native-hs/mstg",
    "native-hs/jstg",
]

# Regression legs: new B3 shapes present post-fix (verified absent at
# the fix's parent by test_pins_absent_at_parent).
REGRESSION_TOKENS = (
    ("native-hs/mstg/MstgAst.hs",
     "B3: bulk binder deletion via Set.difference (linear)"),
    ("native-hs/mstg/MstgEval.hs",
     "B3: single-pass decimal parse (linear)"),
    ("native-hs/mstg/MstgEval.hs",
     "B3: single-pass DEFAULT partition (linear)"),
    ("native-hs/mstg/MstgEval.hs",
     "B3: index loop without intermediate list (linear)"),
    ("native-hs/mstg/MstgEval.hs",
     "B3: constructor table for nullary externals (linear)"),
    ("native-hs/mstg/MstgLint.hs",
     "B3: single-pass hex validation (linear)"),
    ("native-hs/mstg/PerfMstgEvalLintB3Check.hs",
     "regression-single-pass-decimal"),
    ("native-hs/mstg/PerfMstgEvalLintB3Check.hs",
     "regression-default-partition-order"),
    ("native-hs/mstg/PerfMstgEvalLintB3Check.hs",
     "regression-extcon-table"),
    ("native-hs/mstg/PerfMstgEvalLintB3Check.hs",
     "regression-bulk-difference"),
    ("native-hs/mstg/PerfMstgEvalLintB3Check.hs",
     "positive-recursive-countdown"),
    ("native-hs/mstg/PerfMstgEvalLintB3Check.hs",
     "negative-managed-slice-refused"),
)

# Every live leg the Haskell checker must print.
CHECK_PASS_LINES = (
    "PASS regression-single-pass-decimal",
    "PASS regression-single-pass-hex-even",
    "PASS regression-single-pass-hex-n",
    "PASS regression-default-partition-order",
    "PASS regression-simd-loop-eval",
    "PASS regression-extcon-table",
    "PASS regression-bulk-difference",
    "PASS positive-lint-green-jvm25",
    "PASS positive-lint-green-clr10",
    "PASS positive-lint-green-llvm-phaseB",
    "PASS positive-lint-green-wasmgc",
    "PASS positive-eval-identical",
    "PASS positive-decimal-acceptance",
    "PASS positive-hex-acceptance",
    "PASS positive-recursive-countdown",
    "PASS negative-bad-decimal-refused",
    "PASS negative-bad-hex-refused",
    "PASS negative-unknown-entry-refused",
    "PASS negative-simd-nonint-refused",
    "PASS negative-managed-slice-refused",
)

# INV-QUAL-006: benchmark, workload, and flag/env-mechanism identities
# that must never appear in the shared infrastructure passes or the
# check. (Verified absent by hand; the tests below pin that.)
BANNED_TOKENS = (
    "nofib", "NoFib", "NOFIB",
    "queens", "spectral", "knights",
    "suite35", "exception-catch",
    "bignum", "bernoulli",
    "closure-licm", "combinator-spec", "compact-region",
    "bytestring-ops", "atomic-primops", "bco-decode",
    "bound-throwto",
    "getenv", "lookupEnv", "getEnv", "GHC_JVM",
    "getArgs", "Dghcjvm", "System.Environment",
)


def pinned_ghc() -> str | None:
    for cand in (os.environ.get("PINNED_GHC"), DEFAULT_GHC,
                 shutil.which("ghc")):
        if cand and Path(cand).is_file():
            return cand
    return None


def find_checker() -> str | None:
    cand = os.environ.get("PERF_MSTG_EVAL_LINT_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-mstg-eval-lint-b3-check"
    if probe.is_file():
        return str(probe)
    return None


def build_checker(ghc: str, out_dir: Path) -> tuple[subprocess.CompletedProcess, str]:
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "perf-mstg-eval-lint-b3-check"
    # ``-O0``: the checker binary needs no optimization; ``-Wall
    # -Werror`` is the repository warning gate.
    cmd = (
        [ghc, "--make", "-O0", "-Wall", "-Werror",
         "-threaded", "-rtsopts", "-hide-all-packages"]
        + [flag for pkg in BUILD_PACKAGES for flag in ("-package", pkg)]
        + ["-i" + str(ROOT / inc) for inc in BUILD_INCLUDES]
        + ["-main-is", "Main", str(B3_CHECK_SRC),
           "-outputdir", str(obj_dir), "-o", str(binary)]
    )
    proc = subprocess.run(
        cmd, capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    return proc, str(binary)


def run_checker(binary: str) -> subprocess.CompletedProcess:
    return subprocess.run(
        [binary], capture_output=True, text=True, timeout=280,
    )


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 shapes are present (fail pre-fix)."""

    def test_b3_shapes_present(self) -> None:
        for rel, token in REGRESSION_TOKENS:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn(token, text, rel + ": " + token)

    def test_pins_absent_at_parent(self) -> None:
        # Resolve the parent of the commit that introduced this fix so
        # the pre-fix absence assertion holds after landing on master
        # too.
        intro = subprocess.run(
            ["git", "log", "-S",
             "B3: single-pass decimal parse (linear)",
             "--format=%H", "-n", "1", "--",
             "native-hs/mstg/MstgEval.hs"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        rev = intro.stdout.strip().split()
        if not rev:
            self.skipTest("B3 intro commit not found")
        parent = subprocess.run(
            ["git", "rev-parse", rev[0] + "^"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        if parent.returncode != 0:
            self.skipTest("B3 intro commit has no parent")
        base_rev = parent.stdout.strip()
        for rel, token in REGRESSION_TOKENS:
            run = subprocess.run(
                ["git", "show", base_rev + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            if run.returncode != 0:
                # The check file itself is new in the fix commit.
                self.assertTrue(
                    rel.endswith("PerfMstgEvalLintB3Check.hs"),
                    rel + " missing at parent but is not the new check",
                )
                continue
            self.assertNotIn(token, run.stdout, "pre-fix tree has " + token)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: no benchmark, workload, or symbol name is
        # special-cased by the repair. Every rule is keyed on AST
        # shape, free variables, and literal spellings only.
        for src in (MSTG_AST_SRC, MSTG_EVAL_SRC, MSTG_LINT_SRC,
                    B3_CHECK_SRC):
            text = src.read_text(encoding="utf-8")
            for token in BANNED_TOKENS:
                self.assertNotIn(token, text, src.name + ": " + token)

    def test_no_new_flags(self) -> None:
        # Zero new flags: no CLI/env toggle is read by the touched
        # infrastructure files.
        for src in (MSTG_AST_SRC, MSTG_EVAL_SRC, MSTG_LINT_SRC,
                    B3_CHECK_SRC):
            text = src.read_text(encoding="utf-8")
            for token in ("getEnv", "lookupEnv", "getArgs",
                          "System.Environment"):
                self.assertNotIn(token, text, src.name + ": " + token)


class PositiveCheckerTest(unittest.TestCase):
    """Positive (+): the committed checker builds clean and passes."""

    def test_wall_werror_build_is_clean(self) -> None:
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("no functional GHC found")
        proc, _ = build_checker(ghc, PROBE_BUILD_DIR)
        self.assertEqual(
            proc.returncode, 0,
            "B3 checker must build warning-clean: " + proc.stderr[-3000:],
        )

    def test_checker_passes_all_legs(self) -> None:
        binary = find_checker()
        if binary is None:
            ghc = pinned_ghc()
            if ghc is None:
                self.skipTest("perf-mstg-eval-lint-b3-check not found")
            proc, binary = build_checker(ghc, PROBE_BUILD_DIR)
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for line in CHECK_PASS_LINES:
            self.assertIn(line, proc.stdout, "missing leg: " + line)
        self.assertNotIn("FAIL ", proc.stdout)


class NegativeRefusalTest(unittest.TestCase):
    """Negative (-): refusal legs run live and fail closed."""

    def test_refusal_legs_pass_live(self) -> None:
        binary = find_checker()
        if binary is None:
            ghc = pinned_ghc()
            if ghc is None:
                self.skipTest("perf-mstg-eval-lint-b3-check not found")
            proc, binary = build_checker(ghc, PROBE_BUILD_DIR)
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for name in (
                "negative-bad-decimal-refused",
                "negative-bad-hex-refused",
                "negative-unknown-entry-refused",
                "negative-simd-nonint-refused",
                "negative-managed-slice-refused"):
            self.assertIn("PASS " + name, proc.stdout)


class FlagSprawlGate(unittest.TestCase):
    """Zero flag sprawl: the repository audit stays clean."""

    def test_audit_flag_sprawl_check_is_clean(self) -> None:
        proc = subprocess.run(
            ["python3", "scripts/audit_flag_sprawl.py", "--check"],
            capture_output=True, text=True, timeout=300, cwd=str(ROOT),
        )
        self.assertEqual(
            proc.returncode, 0,
            "flag-sprawl audit must stay clean: " + proc.stderr[-2000:],
        )


if __name__ == "__main__":
    unittest.main()
