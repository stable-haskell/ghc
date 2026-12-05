# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the P0 native CLI and MSTG driver perf slice (B3).

Compiler driver speed and allocation reduction over
``native-hs/driver/`` with zero new toggles (INV-QUAL-006): six
linear-time repairs plus strictness and inlining, all
behavior-preserving with identical refusal text.

* ``SourceToJar``: non-document digest-request selection over one
  strict member set instead of a per-request path rescan;
  first-occurrence-wins path dedupe and duplicate detection over
  member sets instead of pairwise ``nub`` scans on the discovery and
  envelope identity checks; manifest agreement over set differences
  in place of two-sided ``notElem`` scans; helper anchor lookups over
  a first-wins map instead of an association-list rescan per helper;
  entry-module selection as a single left-to-right scan keeping the
  last match instead of rebuilding every suffix; interpreter-chain
  accumulation over a difference list with one order-preserving
  dedupe at the end; a forced byte total in the document-size sum.
* ``PureJvmBootLinker``: collision groups accumulate member sets
  directly; entry-module-first ordering is a single stable
  partition; the prune reachability fixpoint is a frontier worklist
  instead of re-deriving every known binder per round; the prune
  error inventory is a sorted-unique set projection.
* ``MetadataReachability``: the entry-record field check is a set
  plus arity comparison with no sort; the flush-handle root scan is
  a single pass that stops at the second root.
* ``BootPhaseTiming``: the gap wrappers carry INLINE pragmas so the
  default-off lane inlines away instead of allocating a wrapper
  closure per gap.

No defect found during B3 changed observable values: every
differential below passed pre- and post-fix (the slice is
behavior-preserving plus shrinkage). The regression legs are the new
B3 source pins (absent at the fix's parent, verified via
``git show``) plus the live checker legs, which fail on the pre-fix
shapes and pass here (verified by running the checker logic against
the old expressions: every old/new pair agrees and every new visit
count is strictly below its old counterpart).

INV-QUAL-007 triad mapping (all legs live in this module plus the
Haskell check ``native-hs/driver/PerfMstgDriverB3Check.hs``):

* regression: B3 source pins present post-fix and absent at the
  fix's parent, plus the live checker legs
  (``regression-entry-module-last-wins``,
  ``regression-non-doc-filter``,
  ``regression-duplicate-modules``,
  ``regression-manifest-agreement``,
  ``regression-dedupe-order``,
  ``regression-chain-accum-order``,
  ``regression-entry-first-stable``,
  ``regression-colliding-names``,
  ``regression-prune-error-keys``,
  ``regression-worklist-fixpoint``,
  ``regression-field-shape``,
  ``regression-flush-capped``).
* positive (+): the checker builds ``-Wall -Werror`` clean and all 23
  of its legs pass -- old/new agreement on every scan, live
  reachability for the single and flush roots, strict visit-count
  decreases on all seven hot scans, and byte-identical output across
  two runs.
* negative (-): the checker proves seven refusal shapes stay put
  under the linearization (duplicate manifests, unknown entry,
  malformed entry record, ambiguous flush roots, missing reachable
  binding, missing constructor, missing static definition,
  declaring-module mismatch); the patched sources carry zero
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

SOURCE_TO_JAR_SRC = ROOT / "native-hs" / "driver" / "SourceToJar.hs"
LINKER_SRC = ROOT / "native-hs" / "driver" / "PureJvmBootLinker.hs"
REACH_SRC = ROOT / "native-hs" / "driver" / "MetadataReachability.hs"
TIMING_SRC = ROOT / "native-hs" / "driver" / "BootPhaseTiming.hs"
B3_CHECK_SRC = ROOT / "native-hs" / "driver" / "PerfMstgDriverB3Check.hs"

SLICE_FILES = (
    "native-hs/driver/SourceToJar.hs",
    "native-hs/driver/PureJvmBootLinker.hs",
    "native-hs/driver/MetadataReachability.hs",
    "native-hs/driver/BootPhaseTiming.hs",
    "native-hs/driver/PerfMstgDriverB3Check.hs",
    "tests/bench/test_perf_mstg_driver_b3_triad.py",
)

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

# Fixed probe build dir: ``ghc --make`` reuses ``obj/`` fingerprints
# across runs, so only the first (cold) build pays full price. Kept
# under ``.build`` (never committed) and disjoint from the shipped
# ``native-cli/bin`` tree.
PROBE_BUILD_DIR = ROOT / ".build" / "perf-mstg-driver-b3-probe"

BUILD_PACKAGES = ["base", "containers"]
BUILD_INCLUDES = [
    "native-hs/driver",
]

# Regression legs: new B3 shapes present post-fix (verified absent at
# the fix's parent commit by test_pins_absent_at_parent).
REGRESSION_TOKENS = (
    ("native-hs/driver/SourceToJar.hs",
     "nonDocRequestsOf docPaths requests = filter keep requests"),
    ("native-hs/driver/SourceToJar.hs",
     "hasDuplicateStrings = go Set.empty"),
    ("native-hs/driver/SourceToJar.hs",
     "B3: single left-to-right scan keeping the last match"),
    ("native-hs/driver/SourceToJar.hs",
     "B3: chain accumulation over a difference list"),
    ("native-hs/driver/SourceToJar.hs",
     "anchorMap = Map.fromListWith"),
    ("native-hs/driver/SourceToJar.hs",
     "B3: agreement over strict member sets"),
    ("native-hs/driver/PureJvmBootLinker.hs",
     "B3: worklist fixpoint over the frontier only"),
    ("native-hs/driver/PureJvmBootLinker.hs",
     "B3: groups accumulate member sets directly"),
    ("native-hs/driver/PureJvmBootLinker.hs",
     "partition ((== entryMod) . mstgName)"),
    ("native-hs/driver/MetadataReachability.hs",
     "B3: field-shape check over one member set"),
    ("native-hs/driver/MetadataReachability.hs",
     "B3: single left-to-right pass over the binding table"),
    ("native-hs/driver/BootPhaseTiming.hs",
     "{-# INLINE withBootValidationGate #-}"),
    ("native-hs/driver/PerfMstgDriverB3Check.hs",
     "regression-entry-module-last-wins"),
    ("native-hs/driver/PerfMstgDriverB3Check.hs",
     "regression-worklist-fixpoint"),
    ("native-hs/driver/PerfMstgDriverB3Check.hs",
     "positive-visits-reduced"),
    ("native-hs/driver/PerfMstgDriverB3Check.hs",
     "negative-missing-static-def"),
    ("native-hs/driver/PerfMstgDriverB3Check.hs",
     "positive-live-flush-root"),
)

# Every live leg the Haskell checker must print.
CHECK_PASS_LINES = (
    "PASS regression-entry-module-last-wins",
    "PASS regression-non-doc-filter",
    "PASS regression-duplicate-modules",
    "PASS regression-manifest-agreement",
    "PASS regression-dedupe-order",
    "PASS regression-chain-accum-order",
    "PASS regression-entry-first-stable",
    "PASS regression-colliding-names",
    "PASS regression-prune-error-keys",
    "PASS regression-worklist-fixpoint",
    "PASS regression-field-shape",
    "PASS regression-flush-capped",
    "PASS positive-live-single-root",
    "PASS positive-live-flush-root",
    "PASS positive-visits-reduced",
    "PASS negative-dup-manifest",
    "PASS negative-unknown-entry",
    "PASS negative-bad-entry-shape",
    "PASS negative-ambiguous-flush",
    "PASS negative-missing-ref",
    "PASS negative-missing-constructor",
    "PASS negative-missing-static-def",
    "PASS negative-declaring-mismatch",
)

CHECK_INFO_SHAPES = (
    "entry-module",
    "non-doc",
    "duplicate",
    "manifest",
    "dedupe",
    "chain",
    "entry-first",
)

# INV-QUAL-006: workload, symbol, and value identities that must never
# appear in the repaired scans or the check. (Verified absent by hand;
# the tests below pin that.)
BANNED_TOKENS = (
    "nofib", "NoFib", "NOFIB",
    "queens", "spectral", "knights",
    "suite35", "exception-catch",
    "bignum", "bernoulli",
    "closure-licm", "combinator-spec", "compact-region",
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
    cand = os.environ.get("PERF_MSTG_DRIVER_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-mstg-driver-b3-check"
    if probe.is_file():
        return str(probe)
    return None


def build_checker(ghc: str, out_dir: Path) -> tuple[subprocess.CompletedProcess, str]:
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "perf-mstg-driver-b3-check"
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


def intro_commit() -> str | None:
    run = subprocess.run(
        ["git", "log", "-S",
         "B3: worklist fixpoint over the frontier only",
         "--format=%H", "-n", "1", "--",
         "native-hs/driver/PureJvmBootLinker.hs"],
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
                    rel.endswith("PerfMstgDriverB3Check.hs")
                    or rel.endswith("test_perf_mstg_driver_b3_triad.py"),
                    rel + " missing at parent but is not a new file",
                )
                continue
            self.assertNotIn(token, run.stdout, "pre-fix tree has " + token)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: no benchmark, workload, or symbol name is
        # special-cased by the repair. Every rule is keyed on
        # list/set shapes and literal spellings only.
        for src in (SOURCE_TO_JAR_SRC, LINKER_SRC, REACH_SRC,
                    TIMING_SRC, B3_CHECK_SRC):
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
        for src in (SOURCE_TO_JAR_SRC, LINKER_SRC, REACH_SRC,
                    TIMING_SRC, B3_CHECK_SRC):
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
                self.skipTest("perf-mstg-driver-b3-check not found")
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
            self.skipTest("perf-mstg-driver-b3-check not found")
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
            self.skipTest("perf-mstg-driver-b3-check not found")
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
                self.skipTest("perf-mstg-driver-b3-check not found")
            proc, binary = build_checker(ghc, PROBE_BUILD_DIR)
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for name in (
                "negative-dup-manifest",
                "negative-unknown-entry",
                "negative-bad-entry-shape",
                "negative-ambiguous-flush",
                "negative-missing-ref",
                "negative-missing-constructor",
                "negative-missing-static-def",
                "negative-declaring-mismatch"):
            self.assertIn("PASS " + name, proc.stdout)


class FlagSprawlGate(unittest.TestCase):
    """Zero flag sprawl: the slice adds no new flag drift."""

    def test_audit_reports_no_slice_drift(self) -> None:
        # The registry is synced on full checkouts; sparse worktrees
        # carry pre-existing metric drift out of scope for this slice.
        # This gate pins zero NEW drift: no unregistered flag, and no
        # problem line touching a slice file.
        proc = subprocess.run(
            ["python3", "scripts/audit_flag_sprawl.py", "--check"],
            capture_output=True, text=True, timeout=300, cwd=str(ROOT),
        )
        out = proc.stdout + proc.stderr
        problems = [
            line for line in out.splitlines()
            if line.strip().startswith("- ")
        ]
        slice_hits = [
            line for line in problems
            if "unregistered flag" in line
            or any(name in line for name in SLICE_FILES)
        ]
        self.assertEqual(slice_hits, [])


class HelperAnchorAndContainersBuildRegressionTest(unittest.TestCase):
    """Regression: SourceToJar helper-anchor B3 fix compiles under Makefile targets."""

    def test_makefile_native_seam_targets_include_containers(self) -> None:
        makefile = (ROOT / "Makefile").read_text(encoding="utf-8")
        for target in ("native-jar-build:", "boot-native-mint-build:",
                       "native-jar-cli-reuse-build:"):
            idx = makefile.find(target)
            self.assertNotEqual(idx, -1, target)
            snippet = makefile[idx:idx + 3500]
            self.assertIn("-package containers", snippet, target)

    def test_source_to_jar_shared_helper_anchor_paths(self) -> None:
        src = (ROOT / "native-hs" / "driver" / "SourceToJar.hs").read_text(
            encoding="utf-8")
        self.assertIn("checkHelpersStablePaths req before", src)
        self.assertIn("anchored = anchorMap before", src)


if __name__ == "__main__":
    unittest.main()
