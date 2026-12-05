from __future__ import annotations

# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the remaining native driver slice (B3).

General performance optimization across the driver modules not owned
by earlier B3 batches -- ``BootEnvelopeCensus``,
``DemoHighlightsAccept``, ``DemoHighlightsBuilder``,
``DemoHighlightsCatalog``, ``DemoHighlightsCli``,
``NativeDriverMain``, ``NofibScalingCorpus``,
``NofibScalingRunner``, ``ProjectedProductionOps``,
``PruneStage`` (hex predicate only), ``ResourceAdmission``,
``ResourceDigestBatch``, ``SchemaProbe``, ``SchemaProbeInput`` and
``SelfHostedCompilerMain`` -- with zero new flags (INV-QUAL-006):
order-preserving set dedupe instead of quadratic ``nub``, fused
single-pass partitions with early duplicate exit, short-circuit
lookup recursion, one member set per ``--only`` filter, range
dispatch over constant spellings instead of per-character ``elem``
scans, drop-then-compare suffix tests instead of double ``reverse``
traversals, ``ShowS`` difference-list rendering, and one fused
strict count pass. ``Main``, ``DemoHighlightsMain``,
``DemoHighlightsPins`` (generated), ``ProcAdapter`` and
``PruneCore`` (already Batch 134) stay byte-identical.

No defect found during B3 changed observable values: every
differential below passed pre- and post-fix (the slice is
behavior-preserving plus shrinkage). The regression legs are the new
B3 source pins (absent at the fix's parent, verified via
``git show``) plus the live checker legs.

Modes note: this slice is the native Haskell helper pipeline (no
JVM child is launched by the checker). The positive mode legs run
the checker binary under distinct RTS threading/GC configurations
plus a clean-locale run, asserting byte-identical PASS output
across all of them.

INV-QUAL-007 triad mapping (all legs live in this module plus the
Haskell check ``native-hs/driver/PerfNativeDriverRemainingB3Check.hs``):

* regression: B3 source pins present post-fix and absent at the
  fix's parent, old shapes gone from the edited modules, plus the
  live checker legs (old/new agreement on every scan).
* positive (+): the checker builds ``-Wall -Werror
  -Wincomplete-patterns`` clean and all 25 of its legs pass --
  old/new agreement on every scan, live catalog/manifest/cli/
  corpus/census behavior, strict visit-count decreases on all nine
  hot scans, byte-identical output across runs and across
  RTS/threading modes.
* negative (-): the checker proves the refusal groups stay put
  under the linearization (empty/truncated/mistyped census input,
  over-cap limits, empty/nonzero-rc CLI runs, unknown programs,
  admission mismatch/duplication); the patched sources carry zero
  workload, symbol, or value special-casing, gain no toggle
  mechanism, add no CLI flag, and touch no file outside the owned
  slice.
"""

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CENSUS_SRC = ROOT / "native-hs" / "driver" / "BootEnvelopeCensus.hs"
ACCEPT_SRC = ROOT / "native-hs" / "driver" / "DemoHighlightsAccept.hs"
BUILDER_SRC = ROOT / "native-hs" / "driver" / "DemoHighlightsBuilder.hs"
CATALOG_SRC = ROOT / "native-hs" / "driver" / "DemoHighlightsCatalog.hs"
CLI_SRC = ROOT / "native-hs" / "driver" / "DemoHighlightsCli.hs"
NATIVEDRIVER_SRC = ROOT / "native-hs" / "driver" / "NativeDriverMain.hs"
CORPUS_SRC = ROOT / "native-hs" / "driver" / "NofibScalingCorpus.hs"
RUNNER_SRC = ROOT / "native-hs" / "driver" / "NofibScalingRunner.hs"
PROJECTED_SRC = ROOT / "native-hs" / "driver" / "ProjectedProductionOps.hs"
PRUNESTAGE_SRC = ROOT / "native-hs" / "driver" / "PruneStage.hs"
ADMISSION_SRC = ROOT / "native-hs" / "driver" / "ResourceAdmission.hs"
DIGESTBATCH_SRC = ROOT / "native-hs" / "driver" / "ResourceDigestBatch.hs"
SCHEMAPROBE_SRC = ROOT / "native-hs" / "driver" / "SchemaProbe.hs"
SCHEMAINPUT_SRC = ROOT / "native-hs" / "driver" / "SchemaProbeInput.hs"
SELFHOSTED_SRC = ROOT / "native-hs" / "driver" / "SelfHostedCompilerMain.hs"
B3_CHECK_SRC = ROOT / "native-hs" / "driver" / "PerfNativeDriverRemainingB3Check.hs"

SLICE_FILES = (
    "native-hs/driver/BootEnvelopeCensus.hs",
    "native-hs/driver/DemoHighlightsAccept.hs",
    "native-hs/driver/DemoHighlightsBuilder.hs",
    "native-hs/driver/DemoHighlightsCatalog.hs",
    "native-hs/driver/DemoHighlightsCli.hs",
    "native-hs/driver/NativeDriverMain.hs",
    "native-hs/driver/NofibScalingCorpus.hs",
    "native-hs/driver/NofibScalingRunner.hs",
    "native-hs/driver/ProjectedProductionOps.hs",
    "native-hs/driver/PruneStage.hs",
    "native-hs/driver/ResourceAdmission.hs",
    "native-hs/driver/ResourceDigestBatch.hs",
    "native-hs/driver/SchemaProbe.hs",
    "native-hs/driver/SchemaProbeInput.hs",
    "native-hs/driver/SelfHostedCompilerMain.hs",
    "native-hs/driver/PerfNativeDriverRemainingB3Check.hs",
    "tests/bench/test_perf_native_driver_remaining_b3_triad.py",
)

# Owned but deliberately byte-identical: generated pins, the tiny
# linkmeta Main, the demo operator Main, the already-linear process
# adapter, and the Batch-134 prune core.
UNTOUCHED_OWNED = (
    "native-hs/driver/Main.hs",
    "native-hs/driver/DemoHighlightsMain.hs",
    "native-hs/driver/DemoHighlightsPins.hs",
    "native-hs/driver/ProcAdapter.hs",
    "native-hs/driver/PruneCore.hs",
)

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

# Fixed probe build dir outside the repo: ``ghc --make`` reuses
# ``obj/`` fingerprints across runs, so only the first (cold) build
# pays full price. Never inside the worktree (no repo dirt).
PROBE_BUILD_DIR = Path("/tmp/perf-native-driver-remaining-b3-probe")

BUILD_PACKAGES = ["base", "containers"]
BUILD_INCLUDES = [
    "native-hs/driver",
]

# Regression legs: new B3 shapes present post-fix (verified absent at
# the fix's parent by test_pins_absent_at_parent).
REGRESSION_TOKENS = (
    ("native-hs/driver/BootEnvelopeCensus.hs",
     "isSimpleEscape"),
    ("native-hs/driver/DemoHighlightsAccept.hs",
     "Data.List.foldl' count"),
    ("native-hs/driver/DemoHighlightsAccept.hs",
     "boolJson (matched == total)"),
    ("native-hs/driver/DemoHighlightsBuilder.hs",
     "parentDirSlash"),
    ("native-hs/driver/DemoHighlightsBuilder.hs",
     "dedupeStable"),
    ("native-hs/driver/DemoHighlightsCatalog.hs",
     "Set.toAscList (Set.fromList (concatMap amDeps catalog))"),
    ("native-hs/driver/DemoHighlightsCli.hs",
     "One index scan plus one 'take'"),
    ("native-hs/driver/NativeDriverMain.hs",
     "'ShowS' composition instead of a left-nested (++) spine"),
    ("native-hs/driver/NofibScalingCorpus.hs",
     "short-circuit recursion instead of 'filter'"),
    ("native-hs/driver/NofibScalingRunner.hs",
     "Set.fromList names"),
    ("native-hs/driver/ProjectedProductionOps.hs",
     "range dispatch instead of an 'elem' scan"),
    ("native-hs/driver/PruneStage.hs",
     "range dispatch instead of an 'elem' scan"),
    ("native-hs/driver/ResourceAdmission.hs",
     "fails fast on the second match"),
    ("native-hs/driver/ResourceDigestBatch.hs",
     "range dispatch instead of an 'elem' scan"),
    ("native-hs/driver/SchemaProbe.hs",
     "foldr (\\child acc -> (depth + 1, child) : acc)"),
    ("native-hs/driver/SchemaProbeInput.hs",
     "direct dispatch instead of a 'notElem' scan"),
    ("native-hs/driver/SelfHostedCompilerMain.hs",
     "partitionLinkJson"),
    ("native-hs/driver/SelfHostedCompilerMain.hs",
     "takeExtension"),
    ("native-hs/driver/SelfHostedCompilerMain.hs",
     "cardinality by pattern match"),
    ("native-hs/driver/PerfNativeDriverRemainingB3Check.hs",
     "regression-dedupe-order"),
    ("native-hs/driver/PerfNativeDriverRemainingB3Check.hs",
     "positive-visits-reduced"),
    ("native-hs/driver/PerfNativeDriverRemainingB3Check.hs",
     "negative-admit-unknown"),
    ("native-hs/driver/PerfNativeDriverRemainingB3Check.hs",
     "Note [B3 Native Driver Remaining Perf]"),
)

# Old shapes that must be gone from the edited modules.
OLD_SHAPES_GONE = (
    ("native-hs/driver/DemoHighlightsCatalog.hs",
     "sort (nub (concatMap"),
    ("native-hs/driver/DemoHighlightsCatalog.hs",
     "case filter (\\m -> amApp m == a) catalog of"),
    ("native-hs/driver/DemoHighlightsBuilder.hs",
     "reverse suf `isPrefixOf` reverse s"),
    ("native-hs/driver/DemoHighlightsBuilder.hs",
     "L.nub [m |"),
    ("native-hs/driver/DemoHighlightsBuilder.hs",
     "concatMap esc s"),
    ("native-hs/driver/DemoHighlightsBuilder.hs",
     "reverse (dropWhile (/= '/') (reverse"),
    ("native-hs/driver/DemoHighlightsAccept.hs",
     "intercalate \","),
    ("native-hs/driver/DemoHighlightsAccept.hs",
     "length (filter svMatch verdicts)"),
    ("native-hs/driver/DemoHighlightsCli.hs",
     "reverse . dropWhile (== ' ') . reverse"),
    ("native-hs/driver/NofibScalingCorpus.hs",
     "filter ((== name) . progName)"),
    ("native-hs/driver/NofibScalingRunner.hs",
     "concatMap esc s"),
    ("native-hs/driver/NofibScalingRunner.hs",
     "`elem` names"),
    ("native-hs/driver/BootEnvelopeCensus.hs",
     "ch `elem` \"{[\\\"-tfn\""),
    ("native-hs/driver/ResourceAdmission.hs",
     "filter (matches request)"),
    ("native-hs/driver/ResourceDigestBatch.hs",
     "all (`elem` \"0123456789abcdef\")"),
    ("native-hs/driver/PruneStage.hs",
     "all (`elem` \"0123456789abcdef\")"),
    ("native-hs/driver/ProjectedProductionOps.hs",
     "all (`elem` \"0123456789abcdef\")"),
    ("native-hs/driver/SchemaProbe.hs",
     "map (\\child -> (depth + 1, child)) children ++ rest"),
    ("native-hs/driver/SchemaProbeInput.hs",
     "notElem` [\"--boot\""),
    ("native-hs/driver/SelfHostedCompilerMain.hs",
     "\"-\" `elem` ins && length ins > 1"),
    ("native-hs/driver/SelfHostedCompilerMain.hs",
     "reverse (takeWhile (/= '.') (reverse path))"),
    ("native-hs/driver/SelfHostedCompilerMain.hs",
     "all (`elem` ['0' .. '9'])"),
)

# Every live leg the Haskell checker must print.
CHECK_PASS_LINES = (
    "PASS regression-dedupe-order",
    "PASS regression-catalog-units",
    "PASS regression-catalog-manifest",
    "PASS regression-cli-rstrip",
    "PASS regression-cli-triad",
    "PASS regression-cli-normalize",
    "PASS regression-corpus-lookup",
    "PASS regression-corpus-tiers",
    "PASS regression-json-escape",
    "PASS regression-render-combinators",
    "PASS regression-admit-scan",
    "PASS regression-hex-pred",
    "PASS regression-partition",
    "PASS regression-take-extension",
    "PASS regression-usage-bytes",
    "PASS regression-shape-push",
    "PASS regression-census-predicates",
    "PASS regression-census-live",
    "PASS positive-lookup-visits",
    "PASS positive-nameset-visits",
    "PASS positive-pins-cover",
    "PASS positive-visits-reduced",
    "PASS negative-census-refusals",
    "PASS negative-cli-refusals",
    "PASS negative-admit-unknown",
)

# Aggregate visit shapes the checker must report (besides the
# per-line rstrip-N and takeext-line details).
CHECK_INFO_SHAPES = (
    "dedupe",
    "lookup",
    "admit",
    "nameset",
    "partition",
    "hex",
    "takeext",
    "shape",
)

# Toggle-mechanism spellings: the slice must add none. Compared as a
# delta against the fix's parent (existing callers keep their exact
# counts), so pre-existing uses never fail this gate.
MECHANISM_TOKENS = (
    "getEnv",
    "lookupEnv",
    "getArgs",
    "getOpt",
    "System.Environment",
    "setEnv",
    "getenv",
)


def pinned_ghc() -> str | None:
    for cand in (os.environ.get("PINNED_GHC"), DEFAULT_GHC,
                 shutil.which("ghc")):
        if cand and Path(cand).is_file():
            return cand
    return None


def find_checker() -> str | None:
    cand = os.environ.get("PERF_NATIVE_DRIVER_REMAINING_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-native-driver-remaining-b3-check"
    if probe.is_file():
        return str(probe)
    return None


def build_checker(ghc: str, out_dir: Path) -> tuple[subprocess.CompletedProcess, str]:
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "perf-native-driver-remaining-b3-check"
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


def run_checker(binary: str, *extra: str,
                env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(
        [binary, *extra], capture_output=True, text=True, timeout=280,
        env=env,
    )


def fix_commit() -> str | None:
    # The commit that introduced the B3 note; absent before landing.
    run = subprocess.run(
        ["git", "log", "-S",
         "Note [B3 Native Driver Remaining Perf]",
         "--format=%H", "-n", "1", "--",
         "native-hs/driver/DemoHighlightsCatalog.hs"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    rev = run.stdout.strip().split()
    return rev[0] if rev else None


def base_rev() -> str:
    # The fix's parent when the commit exists, else HEAD (pre-commit
    # worktree: HEAD *is* the parent).
    rev = fix_commit()
    if rev is None:
        return "HEAD"
    parent = subprocess.run(
        ["git", "rev-parse", rev + "^"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if parent.returncode != 0:
        return "HEAD"
    return parent.stdout.strip()


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 shapes are present (fail pre-fix)."""

    def test_b3_shapes_present(self) -> None:
        for rel, token in REGRESSION_TOKENS:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn(token, text, rel + ": " + token)

    def test_old_shapes_are_gone(self) -> None:
        for rel, token in OLD_SHAPES_GONE:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertNotIn(token, text, rel + " keeps " + token)

    def test_pins_absent_at_parent(self) -> None:
        # Resolve the parent of the commit that introduced this fix so
        # the pre-fix absence assertion holds after landing on master
        # too. Pre-commit, HEAD is the parent.
        base = base_rev()
        for rel, token in REGRESSION_TOKENS:
            run = subprocess.run(
                ["git", "show", base + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            if run.returncode != 0:
                # The check files are new in the fix commit.
                self.assertTrue(
                    rel.endswith("PerfNativeDriverRemainingB3Check.hs")
                    or rel.endswith("test_perf_native_driver_remaining_b3_triad.py"),
                    rel + " missing at parent but is not a new file",
                )
                continue
            self.assertNotIn(token, run.stdout, "pre-fix tree has " + token)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: no benchmark, workload, or symbol name is
        # special-cased by the repair. The added lines carry no
        # program-name literal comparison and no new environment,
        # argv, or option reads.
        base = base_rev()
        run = subprocess.run(
            ["git", "diff", "-U0", base, "--",
             *[str(ROOT / rel) for rel, _ in REGRESSION_TOKENS
               if rel.endswith(".hs")]],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        added = [line[1:] for line in run.stdout.splitlines()
                 if line.startswith("+") and not line.startswith("+++")]
        prog_lit = re.compile(r'progName\s+\S+\s*==\s*"')
        name_lit = re.compile(r'==\s*"(tak|queens|spectral|catalan|digits|nofib)"')
        for line in added:
            self.assertIsNone(
                prog_lit.search(line), "program-name literal: " + line)
            self.assertIsNone(
                name_lit.search(line), "workload literal: " + line)
            for token in MECHANISM_TOKENS:
                self.assertNotIn(token, line, "new toggle read: " + line)

    def test_no_new_toggle_mechanisms(self) -> None:
        # Zero new toggles: no file in the slice gains a toggle
        # mechanism relative to the fix's parent. Existing callers
        # keep their exact counts.
        base = base_rev()
        for rel, _ in REGRESSION_TOKENS:
            if not rel.endswith(".hs"):
                continue
            if "PerfNativeDriverRemainingB3Check" in rel:
                continue
            src = ROOT / rel
            cur = src.read_text(encoding="utf-8")
            run = subprocess.run(
                ["git", "show", base + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            base_text = run.stdout if run.returncode == 0 else ""
            for token in MECHANISM_TOKENS:
                self.assertLessEqual(
                    cur.count(token), base_text.count(token),
                    rel + " gains " + token,
                )

    def test_no_new_cli_flags(self) -> None:
        # Zero new CLI flags (INV-QUAL-006): the set of long-flag
        # spellings across the slice is unchanged relative to the
        # fix's parent.
        base = base_rev()
        flag_re = re.compile(r"--[a-z][a-z0-9-]*")
        cur_flags: set[str] = set()
        base_flags: set[str] = set()
        for rel, _ in REGRESSION_TOKENS:
            if not rel.endswith(".hs"):
                continue
            if "PerfNativeDriverRemainingB3Check" in rel:
                continue
            src = ROOT / rel
            cur_flags |= set(flag_re.findall(src.read_text(encoding="utf-8")))
            run = subprocess.run(
                ["git", "show", base + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            if run.returncode == 0:
                base_flags |= set(flag_re.findall(run.stdout))
        self.assertEqual(cur_flags, base_flags)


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
                self.skipTest("perf-native-driver-remaining-b3-check not found")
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
        # silently. Every info line must drop strictly.
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-driver-remaining-b3-check not found")
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        seen: dict[str, list[tuple[int, int]]] = {}
        for line in proc.stdout.splitlines():
            if not line.startswith("info "):
                continue
            rest = line.split("info ", 1)[1]
            shape, counts = rest.split(" ", 1)
            old_s, new_s = counts.split(" ", 1)
            old = int(old_s.split("=")[1])
            new = int(new_s.split("=")[1])
            seen.setdefault(shape, []).append((old, new))
        for shape in CHECK_INFO_SHAPES:
            self.assertIn(shape, seen, "missing info: " + shape)
        for shape, pairs in seen.items():
            for old, new in pairs:
                self.assertLess(new, old, shape + " visits did not drop")

    def test_checker_output_is_deterministic(self) -> None:
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-driver-remaining-b3-check not found")
        first = run_checker(binary)
        second = run_checker(binary)
        self.assertEqual(first.returncode, 0, first.stderr[-2000:])
        self.assertEqual(second.returncode, 0, second.stderr[-2000:])
        self.assertEqual(first.stdout, second.stdout)

    def test_modes_agree_byte_identical(self) -> None:
        # Mode coverage for the native helper: serial vs parallel RTS
        # threading plus an alternate allocation area and a clean
        # locale must all agree byte-for-byte.
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-driver-remaining-b3-check not found")
        default = run_checker(binary)
        self.assertEqual(default.returncode, 0, default.stderr[-2000:])
        serial = run_checker(binary, "+RTS", "-N1", "-A16m", "-RTS")
        self.assertEqual(serial.returncode, 0, serial.stderr[-2000:])
        parallel_env = dict(os.environ)
        parallel_env["LC_ALL"] = "C"
        parallel = run_checker(
            binary, "+RTS", "-N2", "-A64m", "-RTS", env=parallel_env)
        self.assertEqual(parallel.returncode, 0, parallel.stderr[-2000:])
        self.assertEqual(serial.stdout, default.stdout)
        self.assertEqual(parallel.stdout, default.stdout)
        for line in CHECK_PASS_LINES:
            self.assertIn(line, parallel.stdout)


class NegativeRefusalTest(unittest.TestCase):
    """Negative (-): refusal legs run live and fail closed."""

    def test_refusal_legs_pass_live(self) -> None:
        binary = find_checker()
        if binary is None:
            ghc = pinned_ghc()
            if ghc is None:
                self.skipTest("perf-native-driver-remaining-b3-check not found")
            proc, binary = build_checker(ghc, PROBE_BUILD_DIR)
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for name in (
                "negative-census-refusals",
                "negative-cli-refusals",
                "negative-admit-unknown"):
            self.assertIn("PASS " + name, proc.stdout)

    def test_no_untouched_file_diffs(self) -> None:
        # The slice edits ONLY its owned files plus the new check and
        # triad files: no unrelated module, doc, report, or the
        # Makefile may change. Uses the porcelain short form scoped
        # to the source trees.
        allowed = set(SLICE_FILES)
        changed: set[str] = set()
        status = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no",
             "--", "jvm", "native-hs", "scripts", "tests"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(status.returncode, 0, status.stderr[-1000:])
        for line in status.stdout.splitlines():
            line = line.rstrip()
            if not line:
                continue
            changed.add(line[3:].strip())
        head = subprocess.run(
            ["git", "diff", "--name-only", "HEAD"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        for line in head.stdout.splitlines():
            if line.strip():
                changed.add(line.strip())
        # The Makefile or any non-slice tracked path must never appear.
        self.assertNotIn("Makefile", changed)
        unexpected = {p for p in changed if p not in allowed}
        self.assertEqual(unexpected, set())

    def test_owned_untouched_stay_byte_identical(self) -> None:
        # Files owned by this slice but deliberately unchanged
        # (generated pins, tiny mains, already-linear/optimized
        # modules) carry no worktree or HEAD delta.
        base = base_rev()
        for rel in UNTOUCHED_OWNED:
            cur = (ROOT / rel).read_text(encoding="utf-8")
            run = subprocess.run(
                ["git", "show", base + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60)
            self.assertEqual(run.returncode, 0, rel + " missing at " + base)
            self.assertEqual(cur, run.stdout, rel + " drifted")


class FlagSprawlGate(unittest.TestCase):
    """Zero flag sprawl: the slice adds no new flag drift."""

    def test_audit_reports_no_slice_drift(self) -> None:
        # Sparse worktrees omit tests/provenance data the registry
        # audit needs; never fail closed on its environmental errors.
        # This gate pins zero NEW drift: no unregistered flag, and no
        # problem line touching a slice file.
        script = ROOT / "scripts" / "audit_flag_sprawl.py"
        if not script.is_file():
            self.skipTest("flag-sprawl audit not present in worktree")
        proc = subprocess.run(
            ["python3", str(script), "--check"],
            capture_output=True, text=True, timeout=300, cwd=str(ROOT),
        )
        out = proc.stdout + proc.stderr
        if proc.returncode != 0 and (
                "No such file" in out or "not found" in out.lower()
                or "missing" in out.lower()):
            self.skipTest("flag-sprawl audit lacks sparse-worktree inputs")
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


if __name__ == "__main__":
    unittest.main()
