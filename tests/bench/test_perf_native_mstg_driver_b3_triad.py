# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the Batch 133 native MSTG AST/codec/opt/lint/
multi-target driver pipeline perf slice (B3).

Linearizes the pipeline from quadratic list scans to ``O(N log N)``
set/map passes (``See Note [B3 Mstg Driver Perf]`` in ``MstgAst``),
with zero new flags (INV-QUAL-006):

* ``MstgAst``: canonical structural ``Ord`` on the expression,
  binder, right-hand-side, and item types for set/map keys.
* ``MstgOptGeneral``: order-preserving dedupe over a set
  (``nubOrd``), binder positions over one map per arm
  (``normPath``), advisory facts over one prebuilt set
  (``addFreshAdvisory``), and the declared-free exclusion over one
  prebuilt set (``repairFree``).
* ``MstgOpt``: whole-module use/binder collection over
  difference-list accumulation (``allUses``, ``allBinds``).
* ``MstgLint``: slice-binder collection over difference-list
  accumulation.
* ``PhaseLinter``: single-pass free-variable collection threading
  the bound set downward (identical order and multiplicity) plus
  prebuilt exclusion sets at the capture/shadow call sites; the
  superseded list helpers are deleted and ``stgFreeVars`` is
  exported for the agreement legs.
* ``PhasePipeline``: argument exclusion by set difference
  (``capturesOf``) and single-pass occurrence collection for
  ``stgUsedOnce``.
* ``StgMultiTargetPipeline``: exact-duplicate top-item drops over
  key sets, collision groups accumulating sets, and single-pass
  default-last alternative order.
* ``UnifiedMultiTargetLink``: single-build entry-name resolution,
  one-scan Wasm entry search, and prefix magic checks without list
  unpacking; ``resolveWasmEntry`` is exported for the agreement
  legs.
* ``MstgToJvmClass``: duplicate-module checks by set cardinality,
  label membership over one target set, dead-op sweeps over
  per-round reference/label sets, closure-free exclusion over one
  set, key-set membership by ``Set.member``, and per-frame slot
  maps.
* ``MstgDriverPipeline``: ``commaList`` over ``intercalate``.
* ``MstgCodec``: already single-pass ``Builder``/``ShowS`` emission;
  this slice changes nothing there and pins it by roundtrip plus
  determinism legs.
* ``MstgBridge``, ``MstgEval``, ``MstgToCilDll``, ``MstgTotal``,
  ``PhaseIrs``, ``UnifiedMstgPhasePipe``, ``StgMultiTargetDriver``:
  no quadratic hot path on the exercised surface; covered by
  compilation (``-Wall -Werror -Wincomplete-patterns`` over the
  70-module closure) and the end-to-end behavioral legs. The
  remaining ``elem``/``lookup`` sites are over tiny constant-bounded
  local lists (single-constructor fields, 4-entry flag tables,
  13-entry rep tables, 4 link targets); a set there would
  pessimise, so they stay list-based deliberately.

No defect found during B3 changed observable values: every
differential below passed pre- and post-fix (the slice is
behavior-preserving). The regression legs are the new B3 source
pins (absent at the fix's parent, verified via ``git show``) plus
the live checker legs, which fail on the pre-fix shapes and pass
here (old-model/new-code agreement on every rewrite, strict visit
decreases on the three instrumented models, byte-identical output
across two runs).

INV-QUAL-007 triad mapping (all legs in this module plus the
Haskell check ``native-hs/mstg/PerfNativeMstgDriverB3Check.hs``):

* regression: B3 source pins present post-fix and absent at the
  fix's parent, plus the live checker legs
  (``regression-nubord-agrees``,
  ``regression-advisory-agrees``,
  ``regression-dedupe-agrees``,
  ``regression-dedupe-merge-keeps-one``,
  ``regression-fv-agrees``,
  ``regression-lint-stg-clean``,
  ``regression-core-captures``,
  ``regression-dead-closure-drops``,
  ``regression-virtual-con-marks``,
  ``regression-default-last``,
  ``regression-disambiguate-fixpoint``,
  ``regression-prune-slice``,
  ``regression-entry-resolve``,
  ``regression-codec-roundtrip``,
  ``regression-pipeline-idempotent``,
  ``regression-prepare-deterministic``,
  ``regression-manifest-sorted``,
  ``regression-driver-surface``,
  ``regression-grin-off-identity``,
  ``regression-clone-terminates``,
  ``regression-string-helpers``).
* positive (+): the checker builds ``-Wall -Werror
  -Wincomplete-patterns`` clean and all 32 of its legs pass --
  lint green on every exercised profile, codec roundtrips hold,
  pipeline output is idempotent and byte-identical across runs,
  and new-model visit counts are strictly below old-model counts.
* negative (-): the checker proves eleven refusal shapes stay put
  under the linearization (unknown/ambiguous/non-closure prune
  entries, empty module entry, closure-less Wasm entry, top-name
  collision, unknown driver flag/pass/format/target, truncated
  binary, uncaptured STG variable); the patched sources carry zero
  workload, symbol, or value special-casing and gain no toggle
  mechanisms.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

MSTG_AST_SRC = ROOT / "native-hs" / "mstg" / "MstgAst.hs"
MSTG_OPT_SRC = ROOT / "native-hs" / "mstg" / "MstgOpt.hs"
MSTG_OPT_GENERAL_SRC = ROOT / "native-hs" / "mstg" / "MstgOptGeneral.hs"
MSTG_LINT_SRC = ROOT / "native-hs" / "mstg" / "MstgLint.hs"
PHASE_LINTER_SRC = ROOT / "native-hs" / "mstg" / "PhaseLinter.hs"
PHASE_PIPELINE_SRC = ROOT / "native-hs" / "mstg" / "PhasePipeline.hs"
STG_MULTI_TARGET_PIPELINE_SRC = ROOT / "native-hs" / "mstg" / "StgMultiTargetPipeline.hs"
UNIFIED_LINK_SRC = ROOT / "native-hs" / "mstg" / "UnifiedMultiTargetLink.hs"
TO_JVM_CLASS_SRC = ROOT / "native-hs" / "mstg" / "MstgToJvmClass.hs"
DRIVER_PIPELINE_SRC = ROOT / "native-hs" / "mstg" / "MstgDriverPipeline.hs"
B3_CHECK_SRC = ROOT / "native-hs" / "mstg" / "PerfNativeMstgDriverB3Check.hs"

SLICE_FILES = (
    "native-hs/mstg/MstgAst.hs",
    "native-hs/mstg/MstgBridge.hs",
    "native-hs/mstg/MstgCodec.hs",
    "native-hs/mstg/MstgDriverPipeline.hs",
    "native-hs/mstg/MstgEval.hs",
    "native-hs/mstg/MstgLint.hs",
    "native-hs/mstg/MstgOpt.hs",
    "native-hs/mstg/MstgOptGeneral.hs",
    "native-hs/mstg/MstgToCilDll.hs",
    "native-hs/mstg/MstgToJvmClass.hs",
    "native-hs/mstg/MstgTotal.hs",
    "native-hs/mstg/PhaseIrs.hs",
    "native-hs/mstg/PhaseLinter.hs",
    "native-hs/mstg/PhasePipeline.hs",
    "native-hs/mstg/StgMultiTargetDriver.hs",
    "native-hs/mstg/StgMultiTargetPipeline.hs",
    "native-hs/mstg/UnifiedMstgPhasePipe.hs",
    "native-hs/mstg/UnifiedMultiTargetLink.hs",
    "native-hs/mstg/PerfNativeMstgDriverB3Check.hs",
    "tests/bench/test_perf_native_mstg_driver_b3_triad.py",
)

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

# Fixed probe build dir: ``ghc --make`` reuses ``obj/`` fingerprints
# across runs, so only the first (cold) build pays full price. Kept
# under ``.build`` (never committed) and disjoint from the shipped
# ``native-cli/bin`` tree.
PROBE_BUILD_DIR = ROOT / ".build" / "perf-native-mstg-driver-b3-probe"

BUILD_PACKAGES = ["base", "containers", "bytestring"]
BUILD_INCLUDES = [
    "native-hs/mstg",
    "native-hs/jstg",
    "native-hs/clr",
    "native-hs/codegen",
    "native-hs/wasmgc",
    "native-hs/declscc",
    "native-hs/driver",
]

# Regression legs: new B3 shapes present post-fix (verified absent at
# the fix's parent commit by test_pins_absent_at_parent).
REGRESSION_TOKENS = (
    ("native-hs/mstg/MstgAst.hs",
     "Note [B3 Mstg Driver Perf]"),
    ("native-hs/mstg/MstgAst.hs",
     "  | MSelector Int MstgIdent MstgArg\n  deriving (Eq, Ord, Show)"),
    ("native-hs/mstg/MstgOptGeneral.hs",
     "Map.fromListWith min"),
    ("native-hs/mstg/MstgOptGeneral.hs",
     "v `Set.notMember` freeSet"),
    ("native-hs/mstg/MstgOpt.hs",
     "varUses args acc = foldr varUse acc args"),
    ("native-hs/mstg/MstgLint.hs",
     "bindsInItems (item : rest) acc"),
    ("native-hs/mstg/PhaseLinter.hs",
     "keepBound bound name acc"),
    ("native-hs/mstg/PhaseLinter.hs",
     "  , stgFreeVars"),
    ("native-hs/mstg/PhasePipeline.hs",
     "boundSet (StgNonRec b _)"),
    ("native-hs/mstg/StgMultiTargetPipeline.hs",
     "Set.singleton ident) | ident <- tops"),
    ("native-hs/mstg/StgMultiTargetPipeline.hs",
     "partition isDefault alts"),
    ("native-hs/mstg/UnifiedMultiTargetLink.hs",
     "BS.pack want `BS.isPrefixOf` bytes"),
    ("native-hs/mstg/UnifiedMultiTargetLink.hs",
     "  , resolveWasmEntry"),
    ("native-hs/mstg/MstgToJvmClass.hs",
     "targetSet"),
    ("native-hs/mstg/MstgDriverPipeline.hs",
     "commaList = intercalate"),
    ("native-hs/mstg/PerfNativeMstgDriverB3Check.hs",
     "regression-nubord-agrees"),
    ("native-hs/mstg/PerfNativeMstgDriverB3Check.hs",
     "regression-fv-agrees"),
    ("native-hs/mstg/PerfNativeMstgDriverB3Check.hs",
     "positive-pipeline-green"),
    ("native-hs/mstg/PerfNativeMstgDriverB3Check.hs",
     "negative-stg-uncaptured"),
)

# Every live leg the Haskell checker must print.
CHECK_PASS_LINES = (
    "PASS regression-nubord-agrees",
    "PASS regression-advisory-agrees",
    "PASS regression-dedupe-agrees",
    "PASS regression-dedupe-merge-keeps-one",
    "PASS regression-fv-agrees",
    "PASS regression-lint-stg-clean",
    "PASS regression-core-captures",
    "PASS regression-dead-closure-drops",
    "PASS regression-virtual-con-marks",
    "PASS regression-default-last",
    "PASS regression-disambiguate-fixpoint",
    "PASS regression-prune-slice",
    "PASS regression-entry-resolve",
    "PASS regression-codec-roundtrip",
    "PASS regression-pipeline-idempotent",
    "PASS regression-prepare-deterministic",
    "PASS regression-manifest-sorted",
    "PASS regression-driver-surface",
    "PASS regression-grin-off-identity",
    "PASS regression-clone-terminates",
    "PASS regression-string-helpers",
    "PASS positive-lint-green",
    "PASS positive-codec-deterministic",
    "PASS positive-pipeline-green",
    "PASS negative-prune-unknown-entry",
    "PASS negative-prune-nonclosure-entry",
    "PASS negative-prune-ambiguous-entry",
    "PASS negative-entry-empty-module",
    "PASS negative-wasm-no-closure",
    "PASS negative-unique-collision",
    "PASS negative-driver-refusals",
    "PASS negative-codec-truncated",
    "PASS negative-stg-uncaptured",
)

CHECK_INFO_SHAPES = (
    "nubord",
    "advisory",
    "dedupe",
)

# INV-QUAL-006: workload, symbol, and value identities that must never
# appear in the repaired scans or the check. (Verified absent by hand;
# the tests below pin that.)
BANNED_TOKENS = (
    "nofib", "NoFib", "NOFIB",
    "queens", "spectral", "knights",
    "bignum", "bernoulli",
    "closure-licm", "compact-region",
    "bytestring-ops", "atomic-primops", "bco-decode",
    "bound-throwto",
)

# Toggle-mechanism spellings: the slice must add none. Compared as a
# delta against the fix's parent (existing callers keep their exact
# counts), so pre-existing uses never fail this gate.
MECHANISM_TOKENS = (
    "getEnv", "lookupEnv", "getArgs", "getOpt",
    "System.Environment", "setEnv", "getenv",
)


def pinned_ghc() -> str | None:
    for cand in (os.environ.get("PINNED_GHC"), DEFAULT_GHC,
                 shutil.which("ghc")):
        if cand and Path(cand).is_file():
            return cand
    return None


def find_checker() -> str | None:
    cand = os.environ.get("PERF_NATIVE_MSTG_DRIVER_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-native-mstg-driver-b3-check"
    if probe.is_file():
        return str(probe)
    return None


def build_checker(ghc: str, out_dir: Path) -> tuple[subprocess.CompletedProcess, str]:
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "perf-native-mstg-driver-b3-check"
    # ``-O0``: the checker binary needs no optimization; ``-Wall
    # -Werror -Wincomplete-patterns`` is the repository warning gate.
    cmd = (
        [ghc, "--make", "-O0", "-Wall", "-Werror",
         "-Wincomplete-patterns",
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


def intro_commit() -> str | None:
    run = subprocess.run(
        ["git", "log", "-S",
         "Note [B3 Mstg Driver Perf]",
         "--format=%H", "-n", "1", "--",
         "native-hs/mstg/MstgAst.hs"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    rev = run.stdout.strip().split()
    return rev[0] if rev else None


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
        rev = intro_commit()
        if rev is None:
            self.skipTest("B3 intro commit not found")
        parent = subprocess.run(
            ["git", "rev-parse", rev + "^"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        if parent.returncode != 0:
            self.skipTest("B3 intro commit has no parent")
        base_rev = parent.stdout.strip()
        for rel, token in REGRESSION_TOKENS:
            run = subprocess.run(
                ["git", "show", base_rev + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            if run.returncode != 0:
                # The check files are new in the fix commit.
                self.assertTrue(
                    rel.endswith("PerfNativeMstgDriverB3Check.hs")
                    or rel.endswith("test_perf_native_mstg_driver_b3_triad.py"),
                    rel + " missing at parent but is not a new file",
                )
                continue
            self.assertNotIn(token, run.stdout, "pre-fix tree has " + token)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: no benchmark, workload, or symbol name is
        # special-cased by the repair. Every rule is keyed on
        # list/set shapes and literal spellings only.
        for src in (MSTG_AST_SRC, MSTG_OPT_SRC, MSTG_OPT_GENERAL_SRC,
                    MSTG_LINT_SRC, PHASE_LINTER_SRC, PHASE_PIPELINE_SRC,
                    STG_MULTI_TARGET_PIPELINE_SRC, UNIFIED_LINK_SRC,
                    TO_JVM_CLASS_SRC, DRIVER_PIPELINE_SRC, B3_CHECK_SRC):
            text = src.read_text(encoding="utf-8")
            for token in BANNED_TOKENS:
                self.assertNotIn(token, text, src.name + ": " + token)

    def test_no_new_toggle_mechanisms(self) -> None:
        # Zero new toggles: no file in the slice gains a toggle
        # mechanism relative to the fix's parent. Existing callers
        # keep their exact counts.
        rev = intro_commit()
        if rev is None:
            self.skipTest("B3 intro commit not found")
        parent = subprocess.run(
            ["git", "rev-parse", rev + "^"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        if parent.returncode != 0:
            self.skipTest("B3 intro commit has no parent")
        base_rev = parent.stdout.strip()
        for src in (MSTG_AST_SRC, MSTG_OPT_SRC, MSTG_OPT_GENERAL_SRC,
                    MSTG_LINT_SRC, PHASE_LINTER_SRC, PHASE_PIPELINE_SRC,
                    STG_MULTI_TARGET_PIPELINE_SRC, UNIFIED_LINK_SRC,
                    TO_JVM_CLASS_SRC, DRIVER_PIPELINE_SRC, B3_CHECK_SRC):
            rel = str(src.relative_to(ROOT))
            cur = src.read_text(encoding="utf-8")
            run = subprocess.run(
                ["git", "show", base_rev + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            base = run.stdout if run.returncode == 0 else ""
            for token in MECHANISM_TOKENS:
                self.assertLessEqual(
                    cur.count(token), base.count(token),
                    rel + " gains " + token,
                )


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
                self.skipTest("perf-native-mstg-driver-b3-check not found")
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

    def test_visit_counts_strictly_reduced(self) -> None:
        # The checker prints its measured counts; re-assert the strict
        # decrease here so a weakened Haskell assertion cannot pass
        # silently.
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-mstg-driver-b3-check not found")
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        seen: dict[str, tuple[int, int]] = {}
        for line in proc.stdout.splitlines():
            if not line.startswith("info "):
                continue
            rest = line.split("info ", 1)[1]
            shape, counts = rest.split(" ", 1)
            old_s, new_s = counts.split(" ", 1)
            old = int(old_s.split("=")[1])
            new = int(new_s.split("=")[1])
            seen[shape] = (old, new)
        for shape in CHECK_INFO_SHAPES:
            self.assertIn(shape, seen, "missing info: " + shape)
            old, new = seen[shape]
            self.assertLess(new, old, shape + " visits did not drop")

    def test_checker_output_is_deterministic(self) -> None:
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-mstg-driver-b3-check not found")
        first = run_checker(binary)
        second = run_checker(binary)
        self.assertEqual(first.returncode, 0, first.stderr[-2000:])
        self.assertEqual(second.returncode, 0, second.stderr[-2000:])
        self.assertEqual(first.stdout, second.stdout)


class NegativeRefusalTest(unittest.TestCase):
    """Negative (-): refusal legs run live and fail closed."""

    def test_refusal_legs_pass_live(self) -> None:
        binary = find_checker()
        if binary is None:
            ghc = pinned_ghc()
            if ghc is None:
                self.skipTest("perf-native-mstg-driver-b3-check not found")
            proc, binary = build_checker(ghc, PROBE_BUILD_DIR)
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for name in (
                "negative-prune-unknown-entry",
                "negative-prune-nonclosure-entry",
                "negative-prune-ambiguous-entry",
                "negative-entry-empty-module",
                "negative-wasm-no-closure",
                "negative-unique-collision",
                "negative-driver-refusals",
                "negative-codec-truncated",
                "negative-stg-uncaptured"):
            self.assertIn("PASS " + name, proc.stdout)


class SliceHygieneTest(unittest.TestCase):
    """The commit touches only the owned slice plus the two new files."""

    def test_no_untouched_file_diffs(self) -> None:
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no",
             "--", "jvm", "native-hs", "scripts", "tests"],
            capture_output=True, text=True, timeout=60, cwd=str(ROOT))
        self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
        changed = [
            line[3:].strip()
            for line in proc.stdout.splitlines()
            if line.strip()
        ]
        for path in changed:
            self.assertIn(
                path, SLICE_FILES,
                "diff outside the B3 slice: " + path,
            )

    def test_no_new_flags_in_slice_diff(self) -> None:
        # Zero new flags (INV-QUAL-006): the slice diff must not
        # introduce flag, toggle, or environment-capture spellings.
        # Sparse worktrees omit unrelated dirs, so this gate reads
        # the slice diff directly instead of the global audit.
        proc = subprocess.run(
            ["git", "diff", "--unified=0", "--",
             "native-hs/mstg/MstgAst.hs",
             "native-hs/mstg/MstgBridge.hs",
             "native-hs/mstg/MstgCodec.hs",
             "native-hs/mstg/MstgDriverPipeline.hs",
             "native-hs/mstg/MstgEval.hs",
             "native-hs/mstg/MstgLint.hs",
             "native-hs/mstg/MstgOpt.hs",
             "native-hs/mstg/MstgOptGeneral.hs",
             "native-hs/mstg/MstgToCilDll.hs",
             "native-hs/mstg/MstgToJvmClass.hs",
             "native-hs/mstg/MstgTotal.hs",
             "native-hs/mstg/PhaseIrs.hs",
             "native-hs/mstg/PhaseLinter.hs",
             "native-hs/mstg/PhasePipeline.hs",
             "native-hs/mstg/StgMultiTargetDriver.hs",
             "native-hs/mstg/StgMultiTargetPipeline.hs",
             "native-hs/mstg/UnifiedMstgPhasePipe.hs",
             "native-hs/mstg/UnifiedMultiTargetLink.hs"],
            capture_output=True, text=True, timeout=60, cwd=str(ROOT))
        self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
        added = [
            line[1:]
            for line in proc.stdout.splitlines()
            if line.startswith("+") and not line.startswith("+++")
        ]
        for token in ("--opt-", "--target", "--flag", "getEnv",
                      "lookupEnv", "getArgs", "setEnv",
                      "System.Environment"):
            hits = [line for line in added if token in line]
            self.assertEqual(hits, [], "slice diff gains " + token)


if __name__ == "__main__":
    unittest.main()
