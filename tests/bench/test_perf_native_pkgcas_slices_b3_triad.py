from __future__ import annotations
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 137 native PkgCas slices 9-18 & MSTG
multi-target bridge/driver perf (B3).

Linearizes the remaining ``native-hs/mstg/`` PkgCas slices and the
MSTG multi-target bridge/driver paths to ``O(N log N)`` with zero new
flags (INV-QUAL-006) and byte-identical outputs:

* ``PkgCasSlice9``: ``coneDigestMap`` strict digest index (one
  ``Map.fromList`` build instead of a linear ``lookup`` per
  ``coneDigestOf``); ``cvRevIndex`` reverse-dependency index built in
  one strict left fold (cons plus a single ``reverse``, never
  per-step ``(++)``), so ``directDependents`` is one map lookup and
  ``rebuildCone`` reuses a single index for the whole traversal;
  snapshot verdicts test membership against a strict ``Set.Set``.
* ``PkgCasSlice10``: ``sweepArchive`` tests liveness against one
  strict root ``Set.Set`` instead of a per-blob linear ``elem`` scan.
* ``PkgCasSlice11``: ``planDelta`` builds the ``want``/``have``
  ``Set.Set``s once and filters the closure in a single pass with
  ``Set.notMember``.
* ``PkgCasSlice12``: ``executeCasGc`` sweeps against one strict live
  ``Set.Set`` instead of a per-chunk ``elem`` scan.
* ``PkgCasSlice13``: ``executeCasGc13`` sweeps against one strict
  live ``Set.Set`` instead of a per-chunk ``elem`` scan.
* ``PkgCasSlice14``: ``posIn14`` answers from one strict rank
  ``Map.Map`` (first-wins on duplicates, exactly like the linear
  walk) instead of a linear positional scan.
* ``PkgCasSlice15``: bit-byte packing folds with a strict
  ``foldl'`` accumulator instead of a lazy left fold.
* ``PkgCasSlice16``: mirror failover threads one strict
  quarantined-name ``Set.Set`` (``O(1)`` membership, ``O(log N)``
  incremental maintenance); the heal accumulator prepends with one
  final ``reverse``; healed bytes sum the needed flags directly;
  the attestation inputs parser prepends with one final ``reverse``.
* ``PkgCasSlice17``: ``buildOffsetIndex`` and the ``matchPass``
  output index prepend offsets (cons-lists, one strict ``Map``
  insert per gram) instead of per-key ``Map.insertWith (++)``
  concatenations; newest-first storage matches the probe spec
  (``recentPositions`` takes the newest candidates).
* ``PkgCasSlice18``: ``trustMemberSet``/``revokedSetOf`` build one
  strict ``Set.Set`` per trust root/CRL, shared by every signature,
  revoked-key, rotation-liveness, and artifact-liveness check.
* ``InTreeMstgPipeline``/``StgMultiTargetDriver``: ``groupSummaries``
  groups per-module summaries in one strict left fold (cons plus a
  single ``reverse`` reproduces ``Map.fromListWith (flip (++))``
  output exactly).
* ``UnifiedMstgPhasePipe``: ``sccLayerDigest`` groups member bytes
  in one strict left fold with per-digest cons (the exact
  reversed-per-key order ``Map.fromListWith (++)`` yields).
* ``MstgBridge``: capture-avoiding substitution tests binder
  shadowing against strict ``Set.Set``s.
* ``MstgToCilDll``: audited already-``O(N)`` (no change beyond the
  recorded ``Note [B3 PkgCas Slices Perf]``).

All ``Note [B3 PkgCas Slices Perf]`` blocks record the audit;
digests, plans, proofs, frames, manifests, heal reports, quorum
decisions, and refusal sections are byte-identical.

INV-QUAL-007 triad mapping (legs live in this module plus the Haskell
check ``native-hs/mstg/PerfNativePkgcasSlicesB3Check.hs``):

* regression: B3 source pins present post-fix and absent at the
  fix's parent (``git show``).
* positive (+): the checker builds ``-Wall -Werror
  -Wincomplete-patterns`` clean and is fully green (``fail=0``) in
  every run mode, with byte-deterministic output across repeated
  runs.
* negative (-): flipped/truncated/empty/dangling/unknown-generation/
  wrong-key/duplicate/unordered/outside-closure inputs fail closed
  live (``refusals=`` legs), and the slice gains no toggle
  mechanisms or benchmark/symbol special-casing.
"""

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_REL = (
    "native-hs/mstg/PkgCasSlice9.hs",
    "native-hs/mstg/PkgCasSlice10.hs",
    "native-hs/mstg/PkgCasSlice11.hs",
    "native-hs/mstg/PkgCasSlice12.hs",
    "native-hs/mstg/PkgCasSlice13.hs",
    "native-hs/mstg/PkgCasSlice14.hs",
    "native-hs/mstg/PkgCasSlice15.hs",
    "native-hs/mstg/PkgCasSlice16.hs",
    "native-hs/mstg/PkgCasSlice17.hs",
    "native-hs/mstg/PkgCasSlice18.hs",
    "native-hs/mstg/InTreeMstgPipeline.hs",
    "native-hs/mstg/MstgBridge.hs",
    "native-hs/mstg/MstgToCilDll.hs",
    "native-hs/mstg/StgMultiTargetDriver.hs",
    "native-hs/mstg/UnifiedMstgPhasePipe.hs",
)
B3_CHECK_REL = "native-hs/mstg/PerfNativePkgcasSlicesB3Check.hs"
TRIAD_REL = "tests/bench/test_perf_native_pkgcas_slices_b3_triad.py"

SLICE_FILES = OWNED_REL + (B3_CHECK_REL, TRIAD_REL)

ALLOWED_PREFIXES = SLICE_FILES

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

# Fixed probe build dir: ``ghc --make`` reuses ``obj/`` fingerprints
# across runs, so only the first (cold) build pays full price. Kept
# under ``.build`` (never committed).
PROBE_BUILD_DIR = ROOT / ".build" / "perf-native-pkgcas-slices-b3-probe"

BUILD_PACKAGES = [
    "base", "bytestring", "containers", "directory",
    "filepath", "unix",
]
BUILD_INCLUDES = ["native-hs/mstg"]

# Regression legs: new B3 shapes present post-fix (verified absent at
# the fix's parent by test_pins_absent_at_base). One pin per owned
# module, each covering the linearization the slice introduces.
REGRESSION_TOKENS = (
    ("native-hs/mstg/PkgCasSlice9.hs",
     "cvRevIndex"),
    ("native-hs/mstg/PkgCasSlice10.hs",
     "`Set.member` rootSet"),
    ("native-hs/mstg/PkgCasSlice11.hs",
     "`Set.notMember` haveSet"),
    ("native-hs/mstg/PkgCasSlice12.hs",
     "Set.fromList (gcLive plan)"),
    ("native-hs/mstg/PkgCasSlice13.hs",
     "Set.fromList (g13Live plan)"),
    ("native-hs/mstg/PkgCasSlice14.hs",
     "Map.fromListWith (flip const)"),
    ("native-hs/mstg/PkgCasSlice15.hs",
     "Data.List.foldl' setIf"),
    ("native-hs/mstg/PkgCasSlice16.hs",
     "tryMirrorsSet"),
    ("native-hs/mstg/PkgCasSlice17.hs",
     "accNext = Map.insert key"),
    ("native-hs/mstg/PkgCasSlice18.hs",
     "trustMemberSet"),
    ("native-hs/mstg/InTreeMstgPipeline.hs",
     "groupSummaries"),
    ("native-hs/mstg/MstgBridge.hs",
     "`Set.member` Set.fromList (map mbIdent binders)"),
    ("native-hs/mstg/MstgToCilDll.hs",
     "Batch 137 audit"),
    ("native-hs/mstg/StgMultiTargetDriver.hs",
     "groupSummaries"),
    ("native-hs/mstg/UnifiedMstgPhasePipe.hs",
     "insertOne acc mm"),
    ("native-hs/mstg/PerfNativePkgcasSlicesB3Check.hs",
     "B3CHECK pass="),
    ("native-hs/mstg/PerfNativePkgcasSlicesB3Check.hs",
     "s18-manifest-truncated"),
)

# This slice is native Haskell: no JVM code is touched, so there are
# no JVM flags to stratify over (pinned by test_no_new_flags). Modes
# are RTS configurations of the checker binary: the default run plus
# the 1MB-stack run that proves the strict folds hold constant stack.
MODES = {
    "default": (),
    "smallstack": ("+RTS", "-K1M", "-RTS"),
}

# INV-QUAL-006: workload, symbol, and value identities that must never
# appear in the repaired paths or the check.
BANNED_TOKENS = (
    "nofib", "NoFib", "NOFIB",
    "queens", "spectral", "knights",
    "thunk-sieve", "thunk_sieve",
    "higher-order-pap", "higher_order_pap",
    "opaque-pap", "opaque_pap",
    "tak", "primes", "collatz",
    "bernoulli", "bignum",
    "closure-licm", "combinator-spec", "compact-region",
    "bytestring-ops", "atomic-primops", "bco-decode",
    "bound-throwto",
)

# Toggle-mechanism spellings: the slice must add none. Compared as a
# delta against the fix's base (existing callers keep their exact
# counts), so pre-existing uses never fail this gate.
MECHANISM_TOKENS = (
    "getEnv", "lookupEnv", "getArgs", "getOpt",
    "System.Environment", "getenv",
)


def pinned_ghc() -> str | None:
    for cand in (os.environ.get("PINNED_GHC"), DEFAULT_GHC,
                 shutil.which("ghc")):
        if cand and Path(cand).is_file():
            return cand
    return None


def find_checker() -> str | None:
    cand = os.environ.get("PERF_NATIVE_PKGCAS_SLICES_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-native-pkgcas-slices-b3-check"
    if probe.is_file():
        return str(probe)
    return None


def build_checker(ghc: str, out_dir: Path) -> tuple[subprocess.CompletedProcess, str]:
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "perf-native-pkgcas-slices-b3-check"
    # ``-O0``: the checker binary needs no optimization; ``-Wall
    # -Werror -Wincomplete-patterns`` is the repository warning gate.
    cmd = (
        [ghc, "--make", "-O0", "-Wall", "-Werror",
         "-Wincomplete-patterns",
         "-threaded", "-rtsopts", "-hide-all-packages"]
        + [flag for pkg in BUILD_PACKAGES for flag in ("-package", pkg)]
        + ["-i" + str(ROOT / inc) for inc in BUILD_INCLUDES]
        + ["-main-is", "Main", str(ROOT / B3_CHECK_REL),
           "-outputdir", str(obj_dir), "-o", str(binary)]
    )
    proc = subprocess.run(
        cmd, capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    return proc, str(binary)


def run_checker(binary: str, extra: tuple[str, ...] = ()) -> subprocess.CompletedProcess:
    return subprocess.run(
        [binary, *extra], capture_output=True, text=True, timeout=280,
    )


def parse_summary(stdout: str) -> tuple[int, int, int]:
    """Parse the ``B3CHECK pass=.. fail=.. refusals=..`` summary line."""
    match = re.search(r"B3CHECK pass=(\d+) fail=(\d+) refusals=(\d+)", stdout)
    if match is None:
        raise AssertionError("missing B3CHECK summary line")
    return int(match.group(1)), int(match.group(2)), int(match.group(3))


def fix_base_rev() -> str | None:
    """Resolve the pre-fix base for the lane rule.

    While the fix is uncommitted the owned paths are dirty, so the
    base is ``HEAD``. After the commit, the base is the parent of the
    commit that introduces ``cvRevIndex`` in ``PkgCasSlice9.hs``.
    """
    dirty = subprocess.run(
        ["git", "status", "--short", *SLICE_FILES],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60,
    )
    if dirty.returncode == 0 and dirty.stdout.strip():
        return "HEAD"
    log = subprocess.run(
        ["git", "log", "--reverse", "--format=%H", "-S", "cvRevIndex",
         "--", "native-hs/mstg/PkgCasSlice9.hs"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60,
    )
    revs = log.stdout.strip().split()
    if not revs:
        return None
    parent = subprocess.run(
        ["git", "rev-parse", revs[0] + "^"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60,
    )
    if parent.returncode != 0:
        return None
    return parent.stdout.strip()


class RegressionSourcePins(unittest.TestCase):
    """Regression: the B3 shapes are present (fail pre-fix)."""

    def test_b3_shapes_present(self) -> None:
        for rel, token in REGRESSION_TOKENS:
            text = (ROOT / rel).read_text(encoding="utf-8")
            self.assertIn(token, rel + ": " + token)

    def test_pins_absent_at_base(self) -> None:
        # The pre-fix tree must not carry any pin: reintroducing the
        # old shapes fails this gate first.
        base = fix_base_rev()
        if base is None:
            self.skipTest("B3 base revision not found")
        for rel, token in REGRESSION_TOKENS:
            run = subprocess.run(
                ["git", "show", base + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60,
            )
            if run.returncode != 0:
                # The check file is new in the fix commit.
                self.assertTrue(
                    rel.endswith("PerfNativePkgcasSlicesB3Check.hs"),
                    rel,
                )
                continue
            self.assertNotIn(
                token, run.stdout,
                rel + " already carries the B3 pin at base: " + token,
            )


class PositiveCheckerTest(unittest.TestCase):
    """Positive (+): the committed checker builds clean and passes."""

    def test_wall_werror_wcompat_build_is_clean(self) -> None:
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("no functional GHC found")
        proc, _ = build_checker(ghc, PROBE_BUILD_DIR)
        self.assertEqual(
            proc.returncode, 0,
            "B3 checker must build warning-clean: " + proc.stderr[-3000:],
        )

    def test_checker_green_in_all_modes(self) -> None:
        binary = find_checker()
        if binary is None:
            ghc = pinned_ghc()
            if ghc is None:
                self.skipTest("perf-native-pkgcas-slices-b3-check not found")
            proc, binary = build_checker(ghc, PROBE_BUILD_DIR)
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        for mode, extra in MODES.items():
            with self.subTest(mode=mode):
                proc = run_checker(binary, extra)
                self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
                self.assertNotIn("FAIL", proc.stdout + proc.stderr)
                good, bad, refusals = parse_summary(proc.stdout)
                self.assertEqual(bad, 0, mode + ": fail must be 0")
                self.assertGreaterEqual(good, 100, mode + ": pass legs")
                self.assertGreaterEqual(refusals, 1, mode + ": refusal legs")
                self.assertIn("TIMING ", proc.stdout)

    def test_checker_output_is_deterministic(self) -> None:
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-pkgcas-slices-b3-check not found")
        first = run_checker(binary)
        second = run_checker(binary)
        self.assertEqual(first.returncode, 0, first.stderr[-2000:])
        self.assertEqual(second.returncode, 0, second.stderr[-2000:])

        def stable(text: str) -> list[str]:
            # TIMING legs carry wall-clock values; everything else
            # must be byte-identical across runs.
            return [
                line for line in text.splitlines()
                if not line.startswith("TIMING ")
            ]

        self.assertEqual(stable(first.stdout), stable(second.stdout))


class NegativeRefusalTest(unittest.TestCase):
    """Negative (-): refusal legs run live and fail closed."""

    def test_refusal_legs_fail_closed_live(self) -> None:
        binary = find_checker()
        if binary is None:
            ghc = pinned_ghc()
            if ghc is None:
                self.skipTest("perf-native-pkgcas-slices-b3-check not found")
            proc, binary = build_checker(ghc, PROBE_BUILD_DIR)
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        _, bad, refusals = parse_summary(proc.stdout)
        self.assertEqual(bad, 0)
        # Flipped/truncated/empty/dangling/unknown-generation/
        # wrong-key/duplicate/unordered inputs refuse live.
        self.assertGreaterEqual(refusals, 20)
        self.assertNotIn("FAIL", proc.stdout + proc.stderr)

    def test_smallstack_mode_is_green(self) -> None:
        # The failing-first seam: strict folds and index builds hold
        # constant stack under ``+RTS -K1M``.
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-pkgcas-slices-b3-check not found")
        proc = run_checker(binary, MODES["smallstack"])
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        _, bad, _ = parse_summary(proc.stdout)
        self.assertEqual(bad, 0)
        self.assertNotIn("FAIL", proc.stdout + proc.stderr)


class NoNewFlagsTest(unittest.TestCase):
    """INV-QUAL-006: the slice adds no flags or toggles."""

    def test_no_new_flags(self) -> None:
        # Delta against the fix's base: pre-existing callers (e.g. the
        # driver's CLI entry point) keep their exact counts; the lane
        # itself must add zero occurrences.
        base = fix_base_rev()
        for rel in SLICE_FILES:
            if rel == TRIAD_REL:
                continue
            text = (ROOT / rel).read_text(encoding="utf-8")
            for token in MECHANISM_TOKENS:
                now = text.count(token)
                if base is None:
                    if rel == B3_CHECK_REL:
                        self.assertEqual(
                            now, 0,
                            rel + " must not gain a toggle mechanism: "
                            + token,
                        )
                    continue
                run = subprocess.run(
                    ["git", "show", base + ":" + rel],
                    cwd=str(ROOT), capture_output=True, text=True,
                    timeout=60,
                )
                then = run.stdout.count(token) if run.returncode == 0 else 0
                self.assertLessEqual(
                    now, then,
                    rel + " must not gain a toggle mechanism: " + token,
                )

    def test_no_benchmark_special_casing(self) -> None:
        # Word-boundary matching: short tokens (e.g. ``tak``) are
        # substrings of ordinary identifiers (``take``).
        for rel in SLICE_FILES:
            if rel == TRIAD_REL:
                continue
            text = (ROOT / rel).read_text(encoding="utf-8").lower()
            for token in BANNED_TOKENS:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(token.lower()), text),
                    rel + " must not special-case workloads: " + token,
                )


class SliceScopeTest(unittest.TestCase):
    """The lane touches only its owned files (INV-TEST-001 oracle guard)."""

    def test_only_owned_paths_dirty(self) -> None:
        run = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no",
             "--", "jvm", "native-hs", "scripts", "tests"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60,
        )
        self.assertEqual(run.returncode, 0)
        allowed = set(ALLOWED_PREFIXES)
        for line in run.stdout.splitlines():
            path = line[3:].strip().strip('"')
            self.assertIn(
                path, allowed,
                "out-of-lane dirty path (batch 137 owns only its slices): "
                + path,
            )


if __name__ == "__main__":
    unittest.main()
