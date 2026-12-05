from __future__ import annotations

# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the native metadata prune/compact driver slice (B3).

General performance optimization across ``native-hs/driver/`` metadata
pruning and compaction passes with zero new flags (INV-QUAL-006): graph
reachability over member sets and strict last-wins maps instead of
list ``elem``/``nub`` rescans, serialization over a single-pass
difference-list renderer instead of per-value ``(++)`` segments, and
strict ``foldl'`` accumulation plus fused single-pass counting across
metadata pruning and compaction.

* ``PruneCore``: last-wins reference tables over strict maps instead
  of a per-key association-list rescan; order-preserving set dedupe
  instead of quadratic ``nub``; FIFO worklist with set-visited
  probes; alias closure over a member set; verdict classes over one
  member set each.
* ``LinkMetadata``: canonical rendering over a single-pass
  difference-list (``ShowS``) renderer; hoisted identity keys for
  constructor merging; sorted-copy duplicate detection on the hot
  path with the legacy first-duplicate message on the outlined cold
  path; strict digit accumulation.
* ``MetadataPrunePlan`` / ``MetadataPruneCompact``: fused strict
  filter-plus-counts passes (no ``filterM`` + two recounts); strict
  single-pass composite size accounting (no ``mapM`` + ``sum`` +
  ``length``); set-plus-arity entry shape check.
* ``MetadataPruneTransport``: strict ``foldM`` totals, fused
  single-pass composite sizes, allocation-free suffix test.
* ``MetadataReachability``: hoisted kind-field lookup, pattern-match
  two-root cap.
* ``PruneStage``: order-preserving set dedupe for tool/path lists.
* ``MetadataPruneTiming``: ``INLINE`` on the default-off wrapper so
  the disabled lane inlines away instead of allocating a closure.
* ``MetadataPruneMemDiag``: retained totals over one strict left
  pass instead of two lazy ``sum (map ...)`` traversals.

No defect found during B3 changed observable values: every
differential below passed pre- and post-fix (the slice is
behavior-preserving plus shrinkage). The regression legs are the new
B3 source pins (absent at the fix's parent, verified via
``git show``) plus the live checker legs, which fail on the pre-fix
shapes and pass here (verified by running the checker logic against
the old expressions: every old/new pair agrees and every new visit
count is strictly below its old counterpart).

Modes note: this slice is the native Haskell helper pipeline (no
JVM child is launched by the checker). The JVM mode spellings from
the batch brief (``-Xint``, ``TieredStopAtLevel=1``,
``-XX:+UseCompactObjectHeaders``) name no knob in this slice, so the
positive mode legs run the checker binary under distinct RTS
threading/GC configurations (serial, parallel, alternate allocation
area) plus a clean-locale run, asserting byte-identical PASS output
across all of them.

INV-QUAL-007 triad mapping (all legs live in this module plus the
Haskell check ``native-hs/driver/PerfNativeDriverPruneB3Check.hs``):

* regression: B3 source pins present post-fix and absent at the
  fix's parent, plus the live checker legs
  (``regression-closure-agreement``,
  ``regression-dedupe-order``, ``regression-last-wins``,
  ``regression-render-bytes``, ``regression-escape-bytes``,
  ``regression-size-fusion``, ``regression-alias-order``,
  ``regression-field-shape``, ``regression-suffix-agreement``,
  ``regression-dup-detect``, ``regression-ctor-merge-order``).
* positive (+): the checker builds ``-Wall -Werror`` clean and all 31
  of its legs pass -- old/new agreement on every scan, live
  reachability for the single and flush roots, fused filtering with
  exact counts, byte-exact manifest round trip, strict visit-count
  decreases on all seven hot scans, byte-identical output across
  runs and across RTS/threading modes.
* negative (-): the checker proves ten refusal groups stay put under
  the linearization (duplicate manifests, unknown entry, malformed
  entry record, ambiguous flush roots, missing reachable binding,
  missing constructor, missing static definition, declaring-module
  mismatch, prune-core and transport refusals); the patched sources
  carry zero workload, symbol, or value special-casing, gain no
  toggle mechanism, add no CLI flag, and touch no file outside the
  owned slice.
"""

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PRUNECORE_SRC = ROOT / "native-hs" / "driver" / "PruneCore.hs"
LINKMETA_SRC = ROOT / "native-hs" / "driver" / "LinkMetadata.hs"
PLAN_SRC = ROOT / "native-hs" / "driver" / "MetadataPrunePlan.hs"
COMPACT_SRC = ROOT / "native-hs" / "driver" / "MetadataPruneCompact.hs"
TRANSPORT_SRC = ROOT / "native-hs" / "driver" / "MetadataPruneTransport.hs"
REACH_SRC = ROOT / "native-hs" / "driver" / "MetadataReachability.hs"
STAGE_SRC = ROOT / "native-hs" / "driver" / "PruneStage.hs"
TIMING_SRC = ROOT / "native-hs" / "driver" / "MetadataPruneTiming.hs"
MEMDIAG_SRC = ROOT / "native-hs" / "driver" / "MetadataPruneMemDiag.hs"
B3_CHECK_SRC = ROOT / "native-hs" / "driver" / "PerfNativeDriverPruneB3Check.hs"

SLICE_FILES = (
    "native-hs/driver/PruneCore.hs",
    "native-hs/driver/LinkMetadata.hs",
    "native-hs/driver/MetadataPrunePlan.hs",
    "native-hs/driver/MetadataPruneCompact.hs",
    "native-hs/driver/MetadataPruneTransport.hs",
    "native-hs/driver/MetadataReachability.hs",
    "native-hs/driver/PruneStage.hs",
    "native-hs/driver/MetadataPruneTiming.hs",
    "native-hs/driver/MetadataPruneMemDiag.hs",
    "native-hs/driver/PerfNativeDriverPruneB3Check.hs",
    "tests/bench/test_perf_native_driver_prune_b3_triad.py",
)

# MetadataPruneMain/Envelope are owned but already optimal (bounded
# envelope decoder, Text.foldl' number accumulation): the slice
# intentionally leaves them byte-identical.
UNTOUCHED_OWNED = (
    "native-hs/driver/MetadataPruneMain.hs",
    "native-hs/driver/MetadataPruneEnvelope.hs",
)

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

# Fixed probe build dir outside the repo: ``ghc --make`` reuses
# ``obj/`` fingerprints across runs, so only the first (cold) build
# pays full price. Never inside the worktree (no repo dirt).
PROBE_BUILD_DIR = Path("/tmp/perf-native-driver-prune-b3-probe")

BUILD_PACKAGES = ["base", "containers", "bytestring", "text"]
BUILD_INCLUDES = [
    "native-hs/driver",
]

# Regression legs: new B3 shapes present post-fix (verified absent at
# the fix's parent commit by test_pins_absent_at_parent).
REGRESSION_TOKENS = (
    ("native-hs/driver/PruneCore.hs",
     "B3: last-wins tables over strict maps"),
    ("native-hs/driver/PruneCore.hs",
     "B3: order-preserving set dedupe instead of the quadratic 'nub'"),
    ("native-hs/driver/PruneCore.hs",
     "B3: the pending queue keeps legacy FIFO order"),
    ("native-hs/driver/PruneCore.hs",
     "B3: one member set per verdict class"),
    ("native-hs/driver/PruneCore.hs",
     "B3: the reached set accumulates in a 'Set'"),
    ("native-hs/driver/LinkMetadata.hs",
     "B3: single-pass difference-list ('ShowS') rendering instead of one"),
    ("native-hs/driver/LinkMetadata.hs",
     "B3: each identity key is rendered once"),
    ("native-hs/driver/LinkMetadata.hs",
     "B3: the hot path (no duplicates, the common case)"),
    ("native-hs/driver/MetadataPrunePlan.hs",
     "B3: filter and count bindings in one strict left pass"),
    ("native-hs/driver/MetadataPrunePlan.hs",
     "B3: fused strict filter-plus-counts over binding rows"),
    ("native-hs/driver/MetadataPrunePlan.hs",
     "B3: fused strict filter-plus-counts over static rows"),
    ("native-hs/driver/MetadataPruneCompact.hs",
     "B3: one strict left pass per composite"),
    ("native-hs/driver/MetadataPruneCompact.hs",
     "B3: fused strict filter-plus-counts over binding rows"),
    ("native-hs/driver/MetadataPruneCompact.hs",
     "B3: field-shape check over one member set plus an arity check"),
    ("native-hs/driver/MetadataPruneTransport.hs",
     "B3: one strict left pass per composite"),
    ("native-hs/driver/MetadataPruneTransport.hs",
     "B3: the suffix test runs over the original strings"),
    ("native-hs/driver/MetadataPruneTransport.hs",
     "B3: strict running total. 'foldM' only forces the 'Either'"),
    ("native-hs/driver/MetadataReachability.hs",
     "B3: the two-root cap is a pattern match"),
    ("native-hs/driver/MetadataReachability.hs",
     "B3: the kind field is looked up once per binding instead"),
    ("native-hs/driver/PruneStage.hs",
     "B3: order-preserving set dedupe with 'nub' semantics (first"),
    ("native-hs/driver/MetadataPruneTiming.hs",
     "B3: INLINE so the default-off lane inlines away"),
    ("native-hs/driver/MetadataPruneMemDiag.hs",
     "B3: one strict left pass instead of two lazy"),
    ("native-hs/driver/PerfNativeDriverPruneB3Check.hs",
     "regression-closure-agreement"),
    ("native-hs/driver/PerfNativeDriverPruneB3Check.hs",
     "positive-e2e-plan"),
    ("native-hs/driver/PerfNativeDriverPruneB3Check.hs",
     "negative-transport-refusals"),
    ("native-hs/driver/PerfNativeDriverPruneB3Check.hs",
     "positive-visits-reduced"),
)

# Every live leg the Haskell checker must print.
CHECK_PASS_LINES = (
    "PASS regression-closure-agreement",
    "PASS regression-dedupe-order",
    "PASS regression-last-wins",
    "PASS regression-render-bytes",
    "PASS regression-escape-bytes",
    "PASS regression-size-fusion",
    "PASS regression-alias-order",
    "PASS regression-field-shape",
    "PASS regression-suffix-agreement",
    "PASS regression-dup-detect",
    "PASS regression-ctor-merge-order",
    "PASS positive-live-single-root",
    "PASS positive-live-flush-root",
    "PASS positive-visits-reduced",
    "PASS positive-manifest-roundtrip",
    "PASS positive-plan-filter",
    "PASS positive-plan-filter-direct",
    "PASS positive-compact-size",
    "PASS positive-transport-guards",
    "PASS positive-e2e-plan",
    "PASS positive-prunecore-verdicts",
    "PASS negative-dup-manifest",
    "PASS negative-unknown-entry",
    "PASS negative-bad-entry-shape",
    "PASS negative-ambiguous-flush",
    "PASS negative-missing-ref",
    "PASS negative-missing-constructor",
    "PASS negative-missing-static-def",
    "PASS negative-declaring-mismatch",
    "PASS negative-prunecore-refusals",
    "PASS negative-transport-refusals",
)

CHECK_INFO_SHAPES = (
    "closure",
    "dedupe",
    "lastwins",
    "render",
    "escape",
    "size",
    "alias",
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
    cand = os.environ.get("PERF_NATIVE_DRIVER_PRUNE_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-native-driver-prune-b3-check"
    if probe.is_file():
        return str(probe)
    return None


def build_checker(ghc: str, out_dir: Path) -> tuple[subprocess.CompletedProcess, str]:
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "perf-native-driver-prune-b3-check"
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


def run_checker(binary: str, *extra: str,
                env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(
        [binary, *extra], capture_output=True, text=True, timeout=280,
        env=env,
    )


def intro_commit() -> str | None:
    run = subprocess.run(
        ["git", "log", "-S",
         "B3: last-wins tables over strict maps",
         "--format=%H", "-n", "1", "--",
         "native-hs/driver/PruneCore.hs"],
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
                    rel.endswith("PerfNativeDriverPruneB3Check.hs")
                    or rel.endswith("test_perf_native_driver_prune_b3_triad.py"),
                    rel + " missing at parent but is not a new file",
                )
                continue
            self.assertNotIn(token, run.stdout, "pre-fix tree has " + token)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: no benchmark, workload, or symbol name is
        # special-cased by the repair. Every rule is keyed on
        # list/set shapes and literal spellings only.
        for src in (PRUNECORE_SRC, LINKMETA_SRC, PLAN_SRC,
                    COMPACT_SRC, TRANSPORT_SRC, REACH_SRC,
                    STAGE_SRC, TIMING_SRC, MEMDIAG_SRC, B3_CHECK_SRC):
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
        for src in (PRUNECORE_SRC, LINKMETA_SRC, PLAN_SRC,
                    COMPACT_SRC, TRANSPORT_SRC, REACH_SRC,
                    STAGE_SRC, TIMING_SRC, MEMDIAG_SRC, B3_CHECK_SRC):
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

    def test_no_new_cli_flags(self) -> None:
        # Zero new CLI flags (INV-QUAL-006): the set of long-flag
        # spellings across the slice is unchanged relative to the
        # fix's parent.
        rev = intro_commit()
        if rev is None:
            self.skipTest("B3 intro commit not found")
        parent = subprocess.run(
            ["git", "rev-parse", rev + "^"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        if parent.returncode != 0:
            self.skipTest("B3 intro commit has no parent")
        base_rev = parent.stdout.strip()
        flag_re = re.compile(r"--[a-z][a-z0-9-]*")
        cur_flags: set[str] = set()
        base_flags: set[str] = set()
        for src in (PRUNECORE_SRC, LINKMETA_SRC, PLAN_SRC,
                    COMPACT_SRC, TRANSPORT_SRC, REACH_SRC,
                    STAGE_SRC, TIMING_SRC, MEMDIAG_SRC):
            rel = str(src.relative_to(ROOT))
            cur_flags |= set(flag_re.findall(src.read_text(encoding="utf-8")))
            run = subprocess.run(
                ["git", "show", base_rev + ":" + rel],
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
                self.skipTest("perf-native-driver-prune-b3-check not found")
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
            self.skipTest("perf-native-driver-prune-b3-check not found")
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
            self.skipTest("perf-native-driver-prune-b3-check not found")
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
            self.skipTest("perf-native-driver-prune-b3-check not found")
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
                self.skipTest("perf-native-driver-prune-b3-check not found")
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
                "negative-declaring-mismatch",
                "negative-prunecore-refusals",
                "negative-transport-refusals"):
            self.assertIn("PASS " + name, proc.stdout)

    def test_untouched_files_are_clean(self) -> None:
        # The slice edits ONLY its owned files plus the new check and
        # triad files: no unrelated module, doc, report, or the
        # Makefile may change. Works pre- and post-commit via the
        # working tree plus the HEAD delta.
        allowed = set(SLICE_FILES) | set(UNTOUCHED_OWNED)
        changed: set[str] = set()
        status = subprocess.run(
            ["git", "status", "--short"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(status.returncode, 0, status.stderr[-1000:])
        for line in status.stdout.splitlines():
            line = line.rstrip()
            if not line or line.startswith("??"):
                if line.startswith("??"):
                    changed.add(line[3:].strip())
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


if __name__ == "__main__":
    unittest.main()
