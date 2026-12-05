# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 multibackend core/MSTG optimizer slice (B3).

Shared ``native-hs/mstg/`` optimization and unarise passes (``MstgOpt``,
``MstgOptGeneral``) feeding CLR + LLVM + WasmGC equally (INV-QUAL-006):
four general-purpose wins, zero new flags, zero benchmark-specific
branches.

* Dead pure-let elimination to a free-variable fixpoint over whole
  groups (``MLet`` and ``MLetNoEscape``, recursive or not). The old
  peephole only fired on singleton non-recursive groups, so recursive
  groups and dead join groups kept dead bindings on every backend.
* Case-of-known-constructor over ``MUnboxedReturn`` scrutinees: the
  worker tier had already paid to unbox the cell, but the case over it
  survived. It now folds by the same shape-only rule as ``MCon``.
* Unboxed comparison folding for the full ordered family (``==#``,
  ``/=#``, ``<#``, ``<=#``, ``>#``, ``>=#``) over two decimal
  literals, mirroring ``MstgEval``. Only ``==#``/``<#`` folded before.
* Linear group builders in the TMC pass (``MstgOpt``) and the
  lambda-lift folds (``MstgOptGeneral``): reverse-accumulating cons
  plus one ``reverse`` instead of ``acc ++ [x]``. Order-identical,
  linear in the group size.

No defect was found during B3 development that changed observable
values: every differential below passed pre- and post-fix (the slice
is behavior-preserving plus shrinkage). The regression legs are the
new-shape source pins (absent at the fix's parent, verified via
``git show``) plus the live structural legs of
``PerfMstgOptB3Check``, which fail on the pre-fix pass and pass here
(verified by running the checker against the stashed pre-fix
optimizer: the six behavior legs fail, everything else holds; the
builder-order leg passes on both trees as the refactor pin).

INV-QUAL-007 triad mapping (all legs live in this module plus the
Haskell check ``native-hs/mstg/PerfMstgOptB3Check.hs``):

* regression: B3 source pins present post-fix and absent at the
  fix's parent, plus the live checker legs
  (``regression-multi-dead-eliminated``,
  ``regression-rec-dead-eliminated``,
  ``regression-mutual-dead-eliminated``,
  ``regression-dead-join-eliminated``,
  ``regression-unboxed-known-con-folds``,
  ``regression-ordered-comparison-folds``,
  ``regression-builder-order-preserved``).
* positive (+): the checker builds ``-Wall -Werror`` clean and all 20
  of its legs pass -- ``MstgLint`` 100% green before and after every
  pass on all four backend profiles (``jvm25``, ``clr10``,
  ``llvm-phaseB``, ``wasmgc``), ``MstgEval``-identical per pass and
  end to end, strict IR node shrinkage (40 -> 16) and heap-cell
  shrinkage (2 -> 0) on the combined corpus, and a twice-run full
  pipeline reaching the same fixed point.
* negative (-): the checker proves five refusal shapes stay put under
  the peephole (live chain, live recursive singleton, live mutual
  pair, non-literal primop operands, unknown-constructor case without
  a default); the pass sources carry zero benchmark, symbol, or
  value special-casing.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

MSTG_OPT_SRC = ROOT / "native-hs" / "mstg" / "MstgOpt.hs"
MSTG_OPT_GENERAL_SRC = ROOT / "native-hs" / "mstg" / "MstgOptGeneral.hs"
B3_CHECK_SRC = ROOT / "native-hs" / "mstg" / "PerfMstgOptB3Check.hs"

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

# Fixed probe build dir: ``ghc --make`` reuses ``obj/`` fingerprints
# across runs, so only the first (cold) build pays full price. Kept
# under ``.build`` (never committed) and disjoint from the shipped
# ``native-cli/bin`` tree.
PROBE_BUILD_DIR = ROOT / ".build" / "perf-mstg-opt-b3-probe"

BUILD_PACKAGES = ["base", "containers"]
BUILD_INCLUDES = [
    "native-hs/mstg",
    "native-hs/jstg",
]

# Regression legs: new B3 shapes present post-fix (verified absent at
# the fix's parent commit by test_pins_absent_at_parent).
REGRESSION_TOKENS = (
    ("native-hs/mstg/MstgOpt.hs",
     "B3: dead pure-let elimination over whole binding groups"),
    ("native-hs/mstg/MstgOpt.hs",
     "B3: fixpoint dead-binding elimination for one group"),
    ("native-hs/mstg/MstgOpt.hs",
     "B3: worker-tier 'MUnboxedReturn' cells"),
    ("native-hs/mstg/MstgOpt.hs",
     "B3: the full ordered-comparison family folds"),
    ("native-hs/mstg/MstgOpt.hs",
     "B3: reverse-accumulating fold (linear)"),
    ("native-hs/mstg/MstgOptGeneral.hs",
     "B3: reverse-accumulating fold (linear)"),
    ("native-hs/mstg/PerfMstgOptB3Check.hs",
     "regression-multi-dead-eliminated"),
    ("native-hs/mstg/PerfMstgOptB3Check.hs",
     "regression-unboxed-known-con-folds"),
    ("native-hs/mstg/PerfMstgOptB3Check.hs",
     "regression-ordered-comparison-folds"),
    ("native-hs/mstg/PerfMstgOptB3Check.hs",
     "negativeKept \"unboxed-unknown-con\""),
    ("native-hs/mstg/PerfMstgOptB3Check.hs",
     "positive-alloc-shrinkage"),
)

# Every live leg the Haskell checker must print.
CHECK_PASS_LINES = (
    "PASS regression-multi-dead-eliminated",
    "PASS regression-rec-dead-eliminated",
    "PASS regression-mutual-dead-eliminated",
    "PASS regression-dead-join-eliminated",
    "PASS regression-unboxed-known-con-folds",
    "PASS regression-ordered-comparison-folds",
    "PASS regression-builder-order-preserved",
    "PASS negative-live-chain-kept",
    "PASS negative-rec-live-kept",
    "PASS negative-mutual-live-kept",
    "PASS negative-nonliteral-primop-kept",
    "PASS negative-unboxed-unknown-con-kept",
    "PASS positive-lint-green-jvm25",
    "PASS positive-lint-green-clr10",
    "PASS positive-lint-green-llvm-phaseB",
    "PASS positive-lint-green-wasmgc",
    "PASS positive-eval-identical",
    "PASS positive-node-shrinkage",
    "PASS positive-alloc-shrinkage",
    "PASS positive-idempotent-full",
)

# INV-QUAL-006: benchmark, workload, and flag/env-mechanism identities
# that must never appear in the shared optimizer passes or the check.
# (Verified absent by hand; the tests below pin that.)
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
    cand = os.environ.get("PERF_MSTG_OPT_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-mstg-opt-b3-check"
    if probe.is_file():
        return str(probe)
    return None


def build_checker(ghc: str, out_dir: Path) -> tuple[subprocess.CompletedProcess, str]:
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "perf-mstg-opt-b3-check"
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
             "B3: fixpoint dead-binding elimination for one group",
             "--format=%H", "-n", "1", "--",
             "native-hs/mstg/MstgOpt.hs"],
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
                    rel.endswith("PerfMstgOptB3Check.hs"),
                    rel + " missing at parent but is not the new check",
                )
                continue
            self.assertNotIn(token, run.stdout, "pre-fix tree has " + token)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: no benchmark, workload, or symbol name is
        # special-cased by the repair. Every rule is keyed on AST
        # shape, free variables, and literal spellings only.
        for src in (MSTG_OPT_SRC, MSTG_OPT_GENERAL_SRC, B3_CHECK_SRC):
            text = src.read_text(encoding="utf-8")
            for token in BANNED_TOKENS:
                self.assertNotIn(token, text, src.name + ": " + token)

    def test_no_new_flags(self) -> None:
        # Zero new flags: the optimizer environment gains no fields and
        # no CLI/env toggle is read by the touched passes.
        opt_src = MSTG_OPT_SRC.read_text(encoding="utf-8")
        self.assertIn(
            "data MstgOptEnv = MstgOptEnv\n"
            "  { envProfile :: TargetProfile\n"
            "  , envLint :: Bool\n"
            "  , envModify :: [MstgToDo] -> [MstgToDo]\n"
            "  }",
            opt_src,
        )
        for token in ("getEnv", "lookupEnv", "getArgs", "System.Environment"):
            self.assertNotIn(token, opt_src)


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
                self.skipTest("perf-mstg-opt-b3-check not found")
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

    def test_shrinkage_numbers_are_real(self) -> None:
        # The checker prints its measured counts; re-assert the strict
        # decrease here so a weakened Haskell assertion cannot pass
        # silently.
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-mstg-opt-b3-check not found")
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        nodes = {}
        heaps = {}
        for line in proc.stdout.splitlines():
            if line.startswith("info nodes before="):
                rest = line.split("info nodes before=")[1]
                before, after = rest.split(" after=")
                nodes = (int(before), int(after))
            if line.startswith("info heap before="):
                rest = line.split("info heap before=")[1]
                before, after = rest.split(" after=")
                heaps = (int(before), int(after))
        self.assertEqual(len(nodes), 2)
        self.assertEqual(len(heaps), 2)
        self.assertLess(nodes[1], nodes[0])
        self.assertLess(heaps[1], heaps[0])


class NegativeRefusalTest(unittest.TestCase):
    """Negative (-): refusal legs run live and fail closed."""

    def test_refusal_legs_pass_live(self) -> None:
        binary = find_checker()
        if binary is None:
            ghc = pinned_ghc()
            if ghc is None:
                self.skipTest("perf-mstg-opt-b3-check not found")
            proc, binary = build_checker(ghc, PROBE_BUILD_DIR)
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for name in (
                "negative-live-chain-kept",
                "negative-rec-live-kept",
                "negative-mutual-live-kept",
                "negative-nonliteral-primop-kept",
                "negative-unboxed-unknown-con-kept"):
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
