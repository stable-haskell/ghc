from __future__ import annotations
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 124 native PkgCas & codec pipeline perf (B3).

Linearizes wire encoding/decoding, hash computation, section lookup, and
CAS read/write buffering across nine owned ``native-hs/mstg/`` modules
with zero new flags (INV-QUAL-006) and byte-identical formats:

* ``PkgCasFormat``: single-pass ``BB.Builder`` UTF-8 encode/decode
  (``foldMap encChar``), no intermediate ``[Word8]`` per character.
* ``PkgCasHash``: strict difference-list hex rendering (one linear
  pass, no ``B.unpack`` / per-byte ``String`` appends); ``mixLoop``
  strict index ranges replace intermediate enumeration lists; the
  ``Acc8`` strict 8-lane tuple replaces the ``[Word64]``
  ``splitAt``/``(++)`` lane update, with ``foldl'`` over fixed lanes.
* ``PkgCasReader``: ``BB.Builder`` accumulation rendered once; linear
  adjacent-pair sortedness check per coherence run (no per-bucket
  ``take``/``drop`` copy plus re-sort); single index walks per slice;
  export-chase edges grouped once per call; tail-recursive
  constant-stack loops.
* ``PkgCasWriter``: Schwartzian order computed once, map-held index
  slots, ``Map.fromList`` batch construction, strict left folds.
* ``PkgCasPhaseHook``: tail-recursive strict snapshot accumulation
  (constant stack over long key lists); outlined cold
  ``missingKeyRefusal`` path.
* ``PkgCasUnitLoader``: no ``sortBy compare (us ++ newly)`` re-sort
  and re-allocation per emitted unit during multi-unit resolution.
* ``MstgCodec``: ``Builder``-first binary/text emission rendered once
  (``Strict . BB.toLazyByteString . foldMap utf8Char``); strict
  folds for integer/hex digit loops; constant-stack record decode
  (the old recursive decoder held one frame per record).
* ``MstgDriverPipeline``: ``knownPassesTable`` hoisted to top level
  (no per-call closure rebuild of the descriptor list); ``baseNoExt``
  shared by the output- and dump-name helpers (one traversal pair).
* ``LegacyHiProjector``: ``foldMap encodeRecord sorted`` streams
  records into one ``BB.Builder``; explicit-cursor decode with a
  single ``reverse`` (no per-record stack frame).

Binary formats, corrupt-input refusals (INV-QUAL-003), and
``-Wall -Werror -Wcompat`` guarantees are exact.

INV-QUAL-007 triad mapping (legs live in this module plus the Haskell
check ``native-hs/mstg/PerfNativePkgCasB3Check.hs``):

* regression: B3 source pins present post-fix and absent at the
  fix's parent (``git show``), plus the live 60000-record
  constant-stack decode leg, which fails pre-fix under ``+RTS -K1M``
  (one frame per record) and passes here.
* positive (+): the checker builds ``-Wall -Werror -Wcompat`` clean
  and is fully green (``fail=0``) in every run mode, with
  byte-deterministic output across repeated runs.
* negative (-): flipped/truncated/empty/mistyped inputs fail closed
  live (``refusals=`` legs), tampered digests and version skew are
  refused, and the slice gains no toggle mechanisms or
  benchmark/symbol special-casing.
"""

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_REL = (
    "native-hs/mstg/PkgCasFormat.hs",
    "native-hs/mstg/PkgCasHash.hs",
    "native-hs/mstg/PkgCasPhaseHook.hs",
    "native-hs/mstg/PkgCasReader.hs",
    "native-hs/mstg/PkgCasUnitLoader.hs",
    "native-hs/mstg/PkgCasWriter.hs",
    "native-hs/mstg/MstgCodec.hs",
    "native-hs/mstg/MstgDriverPipeline.hs",
    "native-hs/mstg/LegacyHiProjector.hs",
)
B3_CHECK_REL = "native-hs/mstg/PerfNativePkgCasB3Check.hs"
TRIAD_REL = "tests/bench/test_perf_native_pkgcas_b3_triad.py"

SLICE_FILES = OWNED_REL + (B3_CHECK_REL, TRIAD_REL)

ALLOWED_PREFIXES = SLICE_FILES

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

# Fixed probe build dir: ``ghc --make`` reuses ``obj/`` fingerprints
# across runs, so only the first (cold) build pays full price. Kept
# under ``.build`` (never committed).
PROBE_BUILD_DIR = ROOT / ".build" / "perf-native-pkgcas-b3-probe"

BUILD_PACKAGES = [
    "base", "bytestring", "containers", "directory",
    "filepath", "process", "unix",
]
BUILD_INCLUDES = ["native-hs/mstg", "native-hs/jstg"]

# Regression legs: new B3 shapes present post-fix (verified absent at
# the fix's parent by test_pins_absent_at_base). One pin per owned
# module, each covering the linearization the slice introduces.
REGRESSION_TOKENS = (
    ("native-hs/mstg/PkgCasFormat.hs",
     "Single-pass 'BB.Builder' fold"),
    ("native-hs/mstg/PkgCasHash.hs",
     "data Acc8"),
    ("native-hs/mstg/PkgCasHash.hs",
     "Strict difference-list"),
    ("native-hs/mstg/PkgCasPhaseHook.hs",
     "Tail-recursive strict accumulation"),
    ("native-hs/mstg/PkgCasReader.hs",
     "adjacent-pair scan"),
    ("native-hs/mstg/PkgCasUnitLoader.hs",
     "re-allocated the whole set"),
    ("native-hs/mstg/PkgCasWriter.hs",
     "Schwartzian"),
    ("native-hs/mstg/MstgCodec.hs",
     "Strict . BB.toLazyByteString . foldMap utf8Char"),
    ("native-hs/mstg/MstgDriverPipeline.hs",
     "no closure rebuild"),
    ("native-hs/mstg/LegacyHiProjector.hs",
     "foldMap encodeRecord sorted"),
    ("native-hs/mstg/PerfNativePkgCasB3Check.hs",
     "B3CHECK pass="),
    ("native-hs/mstg/PerfNativePkgCasB3Check.hs",
     "deep decode count"),
)

# This slice is native Haskell: no JVM code is touched, so there are
# no JVM flags to stratify over (pinned by test_no_new_flags). Modes
# are RTS configurations of the checker binary: the default run plus
# the 1MB-stack run that proves the linearized decoders hold constant
# stack on the 60000-record deep-decode seam.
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
    cand = os.environ.get("PERF_NATIVE_PKGCAS_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-native-pkgcas-b3-check"
    if probe.is_file():
        return str(probe)
    return None


def build_checker(ghc: str, out_dir: Path) -> tuple[subprocess.CompletedProcess, str]:
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "perf-native-pkgcas-b3-check"
    # ``-O0``: the checker binary needs no optimization; ``-Wall
    # -Werror -Wcompat`` is the repository warning gate for this lane.
    cmd = (
        [ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat",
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
    commit that introduces ``data Acc8`` in ``PkgCasHash.hs``.
    """
    dirty = subprocess.run(
        ["git", "status", "--short", *SLICE_FILES],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60,
    )
    if dirty.returncode == 0 and dirty.stdout.strip():
        return "HEAD"
    log = subprocess.run(
        ["git", "log", "--reverse", "--format=%H", "-S", "data Acc8",
         "--", "native-hs/mstg/PkgCasHash.hs"],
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
            self.assertIn(token, text, rel + ": " + token)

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
                    rel.endswith("PerfNativePkgCasB3Check.hs"),
                    rel + " missing at base but is not a new file",
                )
                continue
            self.assertNotIn(token, run.stdout, "pre-fix tree has " + token)

    def test_lane_touches_only_owned_paths(self) -> None:
        """This lane's own diff stays inside its owned paths."""
        names: set[str] = set()
        base = fix_base_rev()
        if base == "HEAD" or base is None:
            run = subprocess.run(
                ["git", "status", "--short", *SLICE_FILES],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60,
            )
            # Any dirty file outside the lane fails the gate.
            wide = subprocess.run(
                ["git", "status", "--short"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60,
            )
            for line in wide.stdout.splitlines():
                parts = line.split()
                if len(parts) >= 2:
                    names.add(parts[-1])
            self.assertTrue(names, "expected a non-empty lane diff")
        else:
            log = subprocess.run(
                ["git", "log", "--reverse", "--format=%H", "-S", "data Acc8",
                 "--", "native-hs/mstg/PkgCasHash.hs"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60,
            )
            revs = log.stdout.strip().split()
            self.assertTrue(revs, "expected a B3 intro commit")
            shown = subprocess.run(
                ["git", "show", "--name-only", "--format=", revs[0]],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60,
            )
            names.update(
                line for line in shown.stdout.splitlines() if line.strip()
            )
            self.assertTrue(names, "expected a non-empty lane diff")
        for name in names:
            self.assertTrue(
                any(name == p or name.startswith(p) for p in ALLOWED_PREFIXES),
                "out-of-lane touch: " + name,
            )

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: no benchmark, workload, or symbol name shapes
        # the repair. Every rule is keyed on buffer/list shapes only.
        # Word-boundary matching: short tokens (e.g. ``tak``) are
        # substrings of ordinary identifiers (``take``).
        for rel in OWNED_REL + (B3_CHECK_REL,):
            text = (ROOT / rel).read_text(encoding="utf-8").lower()
            for token in BANNED_TOKENS:
                self.assertIsNone(
                    re.search(r"\b%s\b" % re.escape(token), text),
                    rel + ": " + token,
                )

    def test_no_new_toggle_mechanisms(self) -> None:
        # Zero new toggles: no owned file gains a toggle mechanism
        # relative to the fix's base. Existing callers keep exact
        # counts.
        base = fix_base_rev()
        if base is None:
            self.skipTest("B3 base revision not found")
        for rel in OWNED_REL:
            cur = (ROOT / rel).read_text(encoding="utf-8")
            run = subprocess.run(
                ["git", "show", base + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60,
            )
            base_text = run.stdout if run.returncode == 0 else ""
            for token in MECHANISM_TOKENS:
                self.assertLessEqual(
                    cur.count(token), base_text.count(token),
                    rel + " gains " + token,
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
                self.skipTest("perf-native-pkgcas-b3-check not found")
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
            self.skipTest("perf-native-pkgcas-b3-check not found")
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
                self.skipTest("perf-native-pkgcas-b3-check not found")
            proc, binary = build_checker(ghc, PROBE_BUILD_DIR)
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        _, bad, refusals = parse_summary(proc.stdout)
        self.assertEqual(bad, 0)
        # Flipped/truncated/empty/mistyped inputs, tampered digests,
        # version skew, and unknown ways/extensions all refuse.
        self.assertGreaterEqual(refusals, 20)
        self.assertNotIn("FAIL", proc.stdout + proc.stderr)

    def test_smallstack_deep_decode_is_constant_stack(self) -> None:
        # The failing-first seam: the 60000-record legacy-HI decode
        # runs green under a 1MB stack. The old recursive decoder
        # held one frame per record and overflowed here.
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-pkgcas-b3-check not found")
        proc = run_checker(binary, MODES["smallstack"])
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        _, bad, _ = parse_summary(proc.stdout)
        self.assertEqual(bad, 0)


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
