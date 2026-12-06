# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the native MSTG-probes perf slice (B3).

Replaces quadratic list operations (``++`` in loops, ``nub``,
``elem``, repeated linear scans) with strict ``Data.Map``/``Data.Set``,
``ShowS`` difference lists, reverse-cons accumulation, and strict
``foldl'`` across 8 owned ``native-hs`` probe/wrapper modules with zero
new flags (INV-QUAL-006) and byte-identical outputs/encodings/errors:

* ``GHC.Core.Cas.SemHash``: ``Note [B3 SemHash Perf]`` plus
  single-pass batch hashing (``hSemOfSources``), order-preserving
  set dedup (``nubHashHex``), and ``ShowS`` rendering
  (``renderHashHexLines``).
* ``GHC.Driver.DeclScc``: ``Note [B3 DeclScc Perf]`` plus a strict
  layer index (``layerIndexOf``, fail-closed on duplicates), a
  strict membership set (``sccMemberSet``), and a strict member
  count (``countLayerMembers``).
* ``MstgR3UnboxedProbe``/``MstgR4FloatProbe``/``MstgR5ProjProbe``/
  ``MstgR6CollapseProbe``: ``Note [B3 Mstg Probe Perf]`` plus strict
  ``foldl'`` tally accumulation and ``Set``-based seed-distinct
  counts (replacing ``sum (map ...)`` traversals and the quadratic
  ``foldr``/``elem`` nub).
* ``W18FastPathProbe``: ``Note [B3 W18 Probe Perf]`` plus
  single-pass ``BS.isInfixOf`` needle search and ``BS.count`` opcode
  tallies (replacing unpacked ``[Word8]`` intermediate lists).
* ``W18ContractProbe``: ``Note [B3 W18 Probe Perf]`` pinning the
  already single-pass constant-time assertion character.

INV-QUAL-007 triad mapping (legs live in this module plus the Haskell
check ``native-hs/mstg/PerfNativeMstgProbesB3Check.hs``):

* regression: B3 source pins present post-fix and absent at the
  fix's parent (``git show``), plus the live checker agreement legs,
  which fail on the pre-fix quadratic shapes and pass here (batch
  vs one-at-a-time hashes, set vs naive dedup/tally/count, ``ShowS``
  vs naive render, ``BS`` vs unpacked byte scans).
* positive (+): the checker builds ``-Wall -Werror
  -Wincomplete-patterns`` clean and is fully green (``fail=0``) in
  every run mode, with byte-deterministic output across repeated
  runs and TIMING legs bounding every 4x-input scaling ratio under
  10x (quadratic would read ~16x).
* negative (-): headerless sources, unterminated comments, duplicate
  layer members, and unknown-member lookups fail closed live
  (``refusals=`` legs), and the slice gains no toggle mechanisms or
  benchmark/symbol special-casing.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_REL = (
    "native-hs/mstg/GHC/Core/Cas/SemHash.hs",
    "native-hs/mstg/GHC/Driver/DeclScc.hs",
    "native-hs/mstg/MstgR3UnboxedProbe.hs",
    "native-hs/mstg/MstgR4FloatProbe.hs",
    "native-hs/mstg/MstgR5ProjProbe.hs",
    "native-hs/mstg/MstgR6CollapseProbe.hs",
    "native-hs/codegen/W18ContractProbe.hs",
    "native-hs/codegen/W18FastPathProbe.hs",
)
B3_CHECK_REL = "native-hs/mstg/PerfNativeMstgProbesB3Check.hs"
TRIAD_REL = "tests/bench/test_perf_native_mstg_probes_b3_triad.py"

SLICE_FILES = OWNED_REL + (B3_CHECK_REL, TRIAD_REL)

ALLOWED_PREFIXES = SLICE_FILES

DEFAULT_GHC = (
    "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-"
    "ghc-9.14.1/bin/ghc"
)

# Fixed probe build dir: ``ghc --make`` reuses ``obj/`` fingerprints
# across runs, so only the first (cold) build pays full price. Kept
# under ``.build`` (never committed).
PROBE_BUILD_DIR = ROOT / ".build" / "perf-native-mstg-probes-b3-probe"

BUILD_PACKAGES = ["base", "bytestring", "containers"]
BUILD_INCLUDES = ["native-hs/mstg"]

# Regression legs: new B3 shapes present post-fix (verified absent at
# the fix's base by test_pins_absent_at_base). One pin per repaired
# module plus the check summary markers.
REGRESSION_TOKENS = (
    ("native-hs/mstg/GHC/Core/Cas/SemHash.hs",
     "Note [B3 SemHash Perf]"),
    ("native-hs/mstg/GHC/Core/Cas/SemHash.hs",
     "hSemOfSources"),
    ("native-hs/mstg/GHC/Core/Cas/SemHash.hs",
     "nubHashHex"),
    ("native-hs/mstg/GHC/Core/Cas/SemHash.hs",
     "renderHashHexLines"),
    ("native-hs/mstg/GHC/Driver/DeclScc.hs",
     "Note [B3 DeclScc Perf]"),
    ("native-hs/mstg/GHC/Driver/DeclScc.hs",
     "layerIndexOf"),
    ("native-hs/mstg/GHC/Driver/DeclScc.hs",
     "sccMemberSet"),
    ("native-hs/mstg/GHC/Driver/DeclScc.hs",
     "countLayerMembers"),
    ("native-hs/mstg/MstgR3UnboxedProbe.hs",
     "Note [B3 Mstg Probe Perf]"),
    ("native-hs/mstg/MstgR4FloatProbe.hs",
     "Note [B3 Mstg Probe Perf]"),
    ("native-hs/mstg/MstgR5ProjProbe.hs",
     "Note [B3 Mstg Probe Perf]"),
    ("native-hs/mstg/MstgR6CollapseProbe.hs",
     "Note [B3 Mstg Probe Perf]"),
    ("native-hs/codegen/W18FastPathProbe.hs",
     "Note [B3 W18 Probe Perf]"),
    ("native-hs/codegen/W18FastPathProbe.hs",
     "BS.isInfixOf"),
    ("native-hs/codegen/W18FastPathProbe.hs",
     "BS.count"),
    ("native-hs/codegen/W18ContractProbe.hs",
     "Note [B3 W18 Probe Perf]"),
    ("native-hs/mstg/PerfNativeMstgProbesB3Check.hs",
     "B3CHECK pass="),
    ("native-hs/mstg/PerfNativeMstgProbesB3Check.hs",
     "TIMING "),
)

# Key live legs the checker must print (parity, refusal, scaling).
KEY_PASS_LINES = (
    "PASS batch-equals-singles",
    "PASS nub-equals-naive",
    "PASS render-equals-naive",
    "PASS count-equals-naive",
    "PASS index-lookup",
    "PASS members-agree",
    "PASS tally-distinct-agrees",
    "PASS contains-agrees",
    "PASS count-agrees",
    "PASS refusal:index-duplicate",
    "PASS refusal:single-headerless",
    "PASS refusal:batch-short-circuits",
    "PASS distinct-scales-linear",
    "PASS render-scales-linear",
    "PASS layercount-scales-linear",
    "PASS bytecount-scales-linear",
)

# This slice is native Haskell: no JVM code is touched, so there are
# no JVM flags to stratify over (pinned by test_no_new_flags_in_slice).
# Modes are RTS configurations of the checker binary: the default run
# plus the single-capability run proving schedule-identical bytes
# under ``-N1``.
MODES = {
    "default": (),
    "serial": ("+RTS", "-N1", "-RTS"),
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


def head_rev() -> str | None:
    run = subprocess.run(
        ["git", "rev-parse", "HEAD"],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60,
    )
    rev = run.stdout.strip()
    return rev if run.returncode == 0 and rev else None


def find_checker() -> str | None:
    cand = os.environ.get("PERF_NATIVE_MSTG_PROBES_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-native-mstg-probes-b3-check"
    if probe.is_file():
        return str(probe)
    return None


def build_checker(ghc: str,
                  out_dir: Path) -> tuple[subprocess.CompletedProcess, str]:
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "perf-native-mstg-probes-b3-check"
    # ``-O1`` with the slice warning gate (totality checks included).
    cmd = (
        [ghc, "--make", "-O1", "-Wall", "-Werror",
         "-Wincomplete-patterns",
         "-threaded", "-rtsopts", "-hide-all-packages"]
        + [flag for pkg in BUILD_PACKAGES for flag in ("-package", pkg)]
        + ["-i" + str(ROOT / inc) for inc in BUILD_INCLUDES]
        + ["-main-is", "Main", str(ROOT / B3_CHECK_REL),
           "-outputdir", str(obj_dir), "-o", str(binary)]
    )
    proc = subprocess.run(
        cmd, capture_output=True, text=True, timeout=900, cwd=str(ROOT),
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


def parse_timings(stdout: str) -> list[tuple[str, int, float]]:
    """Parse ``TIMING <leg> n=<n> ratio4x=<r>`` legs."""
    found = re.findall(r"^TIMING (\S+) n=(\d+) ratio4x=(\S+)", stdout,
                       flags=re.MULTILINE)
    return [(leg, int(n), float(r)) for leg, n, r in found]


def fix_base_rev() -> str | None:
    """Resolve the pre-fix base for the lane rule.

    While the fix is uncommitted the owned paths are dirty, so the
    base is ``HEAD``. After the commit, the base is the parent of the
    commit that introduces ``Note [B3 SemHash Perf]``.
    """
    dirty = subprocess.run(
        ["git", "status", "--short", *SLICE_FILES],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60,
    )
    if dirty.returncode == 0 and dirty.stdout.strip():
        return "HEAD"
    log = subprocess.run(
        ["git", "log", "--reverse", "--format=%H", "-S",
         "Note [B3 SemHash Perf]",
         "--", "native-hs/mstg/GHC/Core/Cas/SemHash.hs"],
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
            self.assertIn(token, text, rel + " missing " + token)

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
                # The check and triad files are new in the fix commit.
                self.assertTrue(
                    rel.endswith("PerfNativeMstgProbesB3Check.hs")
                    or rel.endswith("test_perf_native_mstg_probes_b3_triad.py"),
                    rel + " missing at base but is not a new file",
                )
                continue
            self.assertNotIn(token, run.stdout, "pre-fix tree has " + token)

    def test_lane_touches_only_owned_paths(self) -> None:
        """This lane's own diff stays inside its owned paths."""
        names: set[str] = set()
        base = fix_base_rev()
        if base == "HEAD" or base is None:
            wide = subprocess.run(
                ["git", "status", "--short"],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60,
            )
            for line in wide.stdout.splitlines():
                parts = line.split()
                if len(parts) >= 2:
                    names.add(parts[-1].strip('"'))
            self.assertTrue(names, "expected a non-empty lane diff")
        else:
            log = subprocess.run(
                ["git", "log", "--reverse", "--format=%H", "-S",
                 "Note [B3 SemHash Perf]",
                 "--", "native-hs/mstg/GHC/Core/Cas/SemHash.hs"],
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
            # Build byproducts under .build/ are outside the gate's
            # source scope (gitignored, never committed).
            if name.startswith(".build/"):
                continue
            self.assertTrue(
                any(name == p or name.startswith(p) for p in ALLOWED_PREFIXES),
                "out-of-lane touch: " + name,
            )

    def test_no_untouched_file_diffs(self) -> None:
        """Only the lane's own files differ; the scope guard uses the
        exact sparse-worktree-safe status form."""
        run = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no", "--",
             "jvm", "native-hs", "scripts", "tests"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60,
        )
        self.assertEqual(run.returncode, 0, run.stderr)
        for line in run.stdout.splitlines():
            parts = line.split()
            if len(parts) >= 2:
                self.assertTrue(
                    any(parts[-1] == p or parts[-1].startswith(p)
                        for p in ALLOWED_PREFIXES),
                    "unexpected diff outside the lane: " + line,
                )

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: no benchmark, workload, or symbol name shapes
        # the repair. Word-boundary matching: short tokens (e.g.
        # ``tak``) are substrings of ordinary identifiers (``take``).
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

    def test_wall_werror_build_is_clean(self) -> None:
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
                self.skipTest("perf-native-mstg-probes-b3-check not found")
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
                for line in KEY_PASS_LINES:
                    self.assertIn(line, proc.stdout, mode + ": " + line)
                good, bad, refusals = parse_summary(proc.stdout)
                self.assertEqual(bad, 0, mode + ": fail must be 0")
                self.assertGreaterEqual(good, 40, mode + ": pass legs")
                self.assertGreaterEqual(refusals, 6, mode + ": refusal legs")
                self.assertIn("TIMING ", proc.stdout)

    def test_checker_output_is_deterministic(self) -> None:
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-mstg-probes-b3-check not found")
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

    def test_scaling_ratios_bound_linear(self) -> None:
        # O(N) scaling: every 4x-input TIMING leg must read well under
        # the ~16x a quadratic shape would produce.
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-mstg-probes-b3-check not found")
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        timings = parse_timings(proc.stdout)
        self.assertGreaterEqual(len(timings), 4, "expected TIMING legs")
        for leg, n, ratio in timings:
            self.assertGreater(n, 0, leg + ": input size")
            self.assertLess(ratio, 10.0, leg + ": scaling ratio")


class NegativeRefusalTest(unittest.TestCase):
    """Negative (-): refusal legs run live and fail closed."""

    def test_refusal_legs_fail_closed_live(self) -> None:
        binary = find_checker()
        if binary is None:
            ghc = pinned_ghc()
            if ghc is None:
                self.skipTest("perf-native-mstg-probes-b3-check not found")
            proc, binary = build_checker(ghc, PROBE_BUILD_DIR)
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        _, bad, refusals = parse_summary(proc.stdout)
        self.assertEqual(bad, 0)
        # Headerless/unterminated sources, duplicate layer members,
        # and unknown-member lookups all fail closed.
        self.assertGreaterEqual(refusals, 6)
        self.assertNotIn("FAIL", proc.stdout + proc.stderr)

    def test_serial_mode_green(self) -> None:
        # The failing-first seam for schedule invariance: the same
        # binary seals identical bytes under a single capability.
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-mstg-probes-b3-check not found")
        proc = run_checker(binary, MODES["serial"])
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        _, bad, _ = parse_summary(proc.stdout)
        self.assertEqual(bad, 0)


class SliceHygieneTest(unittest.TestCase):
    """The lane diff touches only owned files and adds no flags."""

    def test_no_new_flags_in_slice_diff(self) -> None:
        # Zero new flags (INV-QUAL-006): the slice diff (staged or
        # unstaged, read via HEAD) must not introduce flag, toggle, or
        # environment-capture spellings.
        proc = subprocess.run(
            ["git", "diff", "HEAD", "--unified=0", "--", *OWNED_REL],
            capture_output=True, text=True, timeout=60, cwd=str(ROOT))
        self.assertEqual(proc.returncode, 0, proc.stderr[-1000:])
        added = [
            line[1:]
            for line in proc.stdout.splitlines()
            if line.startswith("+") and not line.startswith("+++")
        ]
        for token in ("--opt-", "--target", "--flag", "--ghc-", "getEnv",
                      "lookupEnv", "getArgs", "setEnv",
                      "System.Environment"):
            hits = [line for line in added if token in line]
            self.assertEqual(hits, [], "slice diff gains " + token)


if __name__ == "__main__":
    unittest.main()
