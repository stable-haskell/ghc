from __future__ import annotations

# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the native prune/diag driver slice (B3).

General performance optimization across ``native-hs/driver/`` metadata
pruning, capture, supervision, demo-highlight and stage-policy probe
helpers with zero new flags (INV-QUAL-006): quadratic ``(++)``
diagnostic chains become single ``ShowS`` difference-list
compositions, repeated ``length``/``take``/``concatMap`` traversals
fuse into single-pass builders, association-list scans become strict
``Map`` probes, and worklist pushes fuse their map-plus-append passes.

* ``Capture``: one strict left fold per offered chunk (kept spine plus
  both counts in a single pass) instead of ``length``/``length``/
  ``reverse``; the verdict reads the strict kept counter instead of
  re-scanning the kept spine.
* ``SupervisedCapture``: ``finishCounted`` reuses the strict kept
  counter (``captureKeptLen``) instead of ``length kept``.
* ``MetadataPruneMemDiagPhaseAlloc``: both renderers are one ``ShowS``
  composition each instead of six/two ``(++)`` intermediates.
* ``MetadataPruneMain``: per-link labels, stage names, classify tags,
  the unavailable-phase line and the refusal line render through one
  ``ShowS`` composition each instead of nested ``(++)`` chains.
* ``MetadataPruneEnvelope``: every refusal diagnostic renders through
  one ``ShowS`` composition; the hot bounded-flush decoder is
  unchanged (already single-pass).
* ``BootCanonicalJsonProbe``: array pushes use ``foldr (:)`` and the
  shape walk fuses its map-plus-append into one ``foldr`` push.
* ``BootEnvelopeCensusProbe``: rows render via ``ShowS``; the input
  force is a strict spine walk.
* ``StagePolicyOsProbe``: ``validDigest`` in one strict pass (no
  ``length`` + ``all``), ``underRoot`` without allocating
  ``root ++ "/"``, ``diagnosticText`` in one input pass, kept length
  from stored outcome counters, ``exactDrain`` without the redundant
  ``length`` rescan, ``intercalate`` replaced by a ``ShowS`` join, and
  all rows via ``ShowS``.
* ``DemoHighlightsMain``: summary rows via ``ShowS``; the ``cbits``
  leg streams per manifest instead of ``concatMap`` materialization.
* ``DemoHighlightsPins``: ``lookupPin`` probes one strict ``Map``
  built once instead of walking the 54-entry association list.
* ``Main`` (linkmeta): usage and refusal rows via one ``ShowS`` each.
* ``ProcAdapter``: the frozen argv conses the fixed flags directly
  onto the tool arguments instead of copying a prefix with ``(++)``.
* ``CompilerFrontendPipePolicy``: single constant rule line, audited
  and intentionally byte-identical.

No defect found during B3 changed observable values: every old/new
differential below agrees exactly and every new visit count is
strictly below its old counterpart (behavior-preserving plus
shrinkage). The regression legs are the new B3 source pins (absent at
the fix's parent, verified via ``git show``) plus the live checker
legs, which fail on the pre-fix shapes and pass here. Modules whose
entry point is ``module Main`` or which need a live child/policy
root are covered by faithful local mirrors plus source pins; the
checker itself links only the importable production APIs and
otherwise stays pure (no subprocess, no fixture files, no clock).

Modes note: this slice is the native Haskell helper pipeline (no JVM
child is launched by the checker). The JVM mode spellings from the
batch brief (``-Xint``, ``TieredStopAtLevel=1``,
``-XX:+UseCompactObjectHeaders``) name no knob in this slice, so the
positive mode legs run the checker binary under distinct RTS
threading/GC configurations (serial, parallel, alternate allocation
area) plus a clean-locale run, asserting byte-identical PASS output
across all of them.

INV-QUAL-007 triad mapping (all legs live in this module plus the
Haskell check ``native-hs/driver/PerfNativePruneDiagB3Check.hs``):

* regression: B3 shapes present post-fix and absent at the fix's
  parent, plus the live checker legs
  (``regression-feed-agreement``,
  ``regression-finish-agreement``, ``regression-render-row``,
  ``regression-render-unavailable``, ``regression-digest-agreement``,
  ``regression-underroot-agreement``,
  ``regression-diagnostic-agreement``, ``regression-drain-exact``,
  ``regression-shape-agreement``, ``regression-argv-agreement``,
  ``regression-pin-agreement``, ``regression-describe-agreement``,
  ``regression-cbits-stream``, ``regression-usage-agreement``).
* positive (+): the checker builds ``-Wall -Werror
  -Wincomplete-patterns`` clean and all 26 of its legs pass --
  old/new agreement on every scan, live capture/pins/phasealloc/
  argv/exit/rule/envelope behavior, strict visit-count decreases on
  all fourteen hot scans, byte-identical output across runs and
  across RTS/threading modes.
* negative (-): the checker proves four refusal groups stay put under
  the linearization (capture cap/drain bounds, supervisor argv
  validation, envelope refusals, missing pin); the patched sources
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

CAPTURE_SRC = ROOT / "native-hs" / "driver" / "Capture.hs"
SUPERVISED_SRC = ROOT / "native-hs" / "driver" / "SupervisedCapture.hs"
PHASEALLOC_SRC = ROOT / "native-hs" / "driver" / "MetadataPruneMemDiagPhaseAlloc.hs"
PRUNEMAIN_SRC = ROOT / "native-hs" / "driver" / "MetadataPruneMain.hs"
ENVELOPE_SRC = ROOT / "native-hs" / "driver" / "MetadataPruneEnvelope.hs"
CANONPROBE_SRC = ROOT / "native-hs" / "driver" / "BootCanonicalJsonProbe.hs"
CENSUSPROBE_SRC = ROOT / "native-hs" / "driver" / "BootEnvelopeCensusProbe.hs"
STAGEPROBE_SRC = ROOT / "native-hs" / "driver" / "StagePolicyOsProbe.hs"
DEMOMAIN_SRC = ROOT / "native-hs" / "driver" / "DemoHighlightsMain.hs"
DEMOPINS_SRC = ROOT / "native-hs" / "driver" / "DemoHighlightsPins.hs"
LINKMAIN_SRC = ROOT / "native-hs" / "driver" / "Main.hs"
PROCADAPTER_SRC = ROOT / "native-hs" / "driver" / "ProcAdapter.hs"
FRONTPIPE_SRC = ROOT / "native-hs" / "driver" / "CompilerFrontendPipePolicy.hs"
B3_CHECK_SRC = ROOT / "native-hs" / "driver" / "PerfNativePruneDiagB3Check.hs"

OWNED_SOURCES = (
    CAPTURE_SRC,
    SUPERVISED_SRC,
    PHASEALLOC_SRC,
    PRUNEMAIN_SRC,
    ENVELOPE_SRC,
    CANONPROBE_SRC,
    CENSUSPROBE_SRC,
    STAGEPROBE_SRC,
    DEMOMAIN_SRC,
    DEMOPINS_SRC,
    LINKMAIN_SRC,
    PROCADAPTER_SRC,
    FRONTPIPE_SRC,
)

SLICE_FILES = (
    "native-hs/driver/MetadataPruneEnvelope.hs",
    "native-hs/driver/MetadataPruneMain.hs",
    "native-hs/driver/MetadataPruneMemDiagPhaseAlloc.hs",
    "native-hs/driver/BootCanonicalJsonProbe.hs",
    "native-hs/driver/BootEnvelopeCensusProbe.hs",
    "native-hs/driver/Capture.hs",
    "native-hs/driver/CompilerFrontendPipePolicy.hs",
    "native-hs/driver/DemoHighlightsMain.hs",
    "native-hs/driver/DemoHighlightsPins.hs",
    "native-hs/driver/Main.hs",
    "native-hs/driver/ProcAdapter.hs",
    "native-hs/driver/StagePolicyOsProbe.hs",
    "native-hs/driver/SupervisedCapture.hs",
    "native-hs/driver/PerfNativePruneDiagB3Check.hs",
    "tests/bench/test_perf_native_prune_diag_b3_triad.py",
)

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

# Fixed probe build dir outside the repo: ``ghc --make`` reuses
# ``obj/`` fingerprints across runs, so only the first (cold) build
# pays full price. Never inside the worktree (no repo dirt).
PROBE_BUILD_DIR = Path("/tmp/perf-native-prune-diag-b3-probe")

BUILD_PACKAGES = ["base", "containers", "text", "unix"]
BUILD_INCLUDES = [
    "native-hs/driver",
]

# Regression legs: new B3 shapes present post-fix (verified absent at
# the fix's parent commit by test_pins_absent_at_parent).
REGRESSION_TOKENS = (
    ("native-hs/driver/Capture.hs",
     "Note [B3 Prune Diag Perf]"),
    ("native-hs/driver/Capture.hs",
     "captureKeptLen"),
    ("native-hs/driver/SupervisedCapture.hs",
     "Note [B3 Prune Diag Perf]"),
    ("native-hs/driver/SupervisedCapture.hs",
     "captureKeptLen"),
    ("native-hs/driver/MetadataPruneMemDiagPhaseAlloc.hs",
     "Note [B3 Prune Diag Perf]"),
    ("native-hs/driver/MetadataPruneMain.hs",
     'showString "link"'),
    ("native-hs/driver/MetadataPruneEnvelope.hs",
     "Note [B3 Prune Diag Perf]"),
    ("native-hs/driver/BootCanonicalJsonProbe.hs",
     "Note [B3 Prune Diag Perf]"),
    ("native-hs/driver/BootCanonicalJsonProbe.hs",
     "foldr (:) rest values"),
    ("native-hs/driver/BootEnvelopeCensusProbe.hs",
     "Note [B3 Prune Diag Perf]"),
    ("native-hs/driver/StagePolicyOsProbe.hs",
     "Note [B3 Prune Diag Perf]"),
    ("native-hs/driver/StagePolicyOsProbe.hs",
     "joinOrS"),
    ("native-hs/driver/StagePolicyOsProbe.hs",
     "doTotal drained - doDrained drained"),
    ("native-hs/driver/DemoHighlightsMain.hs",
     "Note [B3 Prune Diag Perf]"),
    ("native-hs/driver/DemoHighlightsMain.hs",
     "(describeCbits m))"),
    ("native-hs/driver/DemoHighlightsPins.hs",
     "Note [B3 Prune Diag Perf]"),
    ("native-hs/driver/DemoHighlightsPins.hs",
     "Map.fromList pinTable"),
    ("native-hs/driver/Main.hs",
     "Note [B3 Prune Diag Perf]"),
    ("native-hs/driver/ProcAdapter.hs",
     "Note [B3 Prune Diag Perf]"),
    ("native-hs/driver/ProcAdapter.hs",
     '"--" : tool : srToolArgs req'),
    ("native-hs/driver/CompilerFrontendPipePolicy.hs",
     "B3 slice intentionally leaves the value byte-identical"),
    ("native-hs/driver/PerfNativePruneDiagB3Check.hs",
     "regression-feed-agreement"),
    ("native-hs/driver/PerfNativePruneDiagB3Check.hs",
     "positive-visits-reduced"),
    ("native-hs/driver/PerfNativePruneDiagB3Check.hs",
     "negative-pin-missing"),
    ("native-hs/driver/PerfNativePruneDiagB3Check.hs",
     "positive-live-envelope"),
)

# Every live leg the Haskell checker must print.
CHECK_PASS_LINES = (
    "PASS regression-feed-agreement",
    "PASS regression-finish-agreement",
    "PASS regression-render-row",
    "PASS regression-render-unavailable",
    "PASS regression-digest-agreement",
    "PASS regression-underroot-agreement",
    "PASS regression-diagnostic-agreement",
    "PASS regression-drain-exact",
    "PASS regression-shape-agreement",
    "PASS regression-argv-agreement",
    "PASS regression-pin-agreement",
    "PASS regression-describe-agreement",
    "PASS regression-cbits-stream",
    "PASS regression-usage-agreement",
    "PASS positive-live-capture",
    "PASS positive-live-pins",
    "PASS positive-live-phasealloc",
    "PASS positive-live-proc-argv",
    "PASS positive-live-proc-exit",
    "PASS positive-live-frontend-rule",
    "PASS positive-live-envelope",
    "PASS positive-visits-reduced",
    "PASS negative-cap-refusals",
    "PASS negative-argv-refusals",
    "PASS negative-envelope-refusals",
    "PASS negative-pin-missing",
)

CHECK_INFO_SHAPES = (
    "feed",
    "finish",
    "render",
    "render-unavailable",
    "digest",
    "underroot",
    "diag",
    "exactdrain",
    "shape",
    "argv",
    "pins",
    "describe",
    "cbits",
    "usage",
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
    cand = os.environ.get("PERF_NATIVE_PRUNE_DIAG_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-native-prune-diag-b3-check"
    if probe.is_file():
        return str(probe)
    return None


def build_checker(ghc: str, out_dir: Path) -> tuple[subprocess.CompletedProcess, str]:
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "perf-native-prune-diag-b3-check"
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


def intro_commit() -> str | None:
    run = subprocess.run(
        ["git", "log", "-S",
         "captureKeptLen",
         "--format=%H", "-n", "1", "--",
         "native-hs/driver/Capture.hs"],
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
                    rel.endswith("PerfNativePruneDiagB3Check.hs")
                    or rel.endswith("test_perf_native_prune_diag_b3_triad.py"),
                    rel + " missing at parent but is not a new file",
                )
                continue
            self.assertNotIn(token, run.stdout, "pre-fix tree has " + token)

    def test_no_benchmark_special_casing(self) -> None:
        # INV-QUAL-006: no benchmark, workload, or symbol name is
        # special-cased by the repair. Every rule is keyed on
        # list/set shapes and literal spellings only.
        for src in (*OWNED_SOURCES, B3_CHECK_SRC):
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
        for src in (*OWNED_SOURCES, B3_CHECK_SRC):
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
        for src in OWNED_SOURCES:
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
                self.skipTest("perf-native-prune-diag-b3-check not found")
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
            self.skipTest("perf-native-prune-diag-b3-check not found")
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
            self.skipTest("perf-native-prune-diag-b3-check not found")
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
            self.skipTest("perf-native-prune-diag-b3-check not found")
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
                self.skipTest("perf-native-prune-diag-b3-check not found")
            proc, binary = build_checker(ghc, PROBE_BUILD_DIR)
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        for name in (
                "negative-cap-refusals",
                "negative-argv-refusals",
                "negative-envelope-refusals",
                "negative-pin-missing"):
            self.assertIn("PASS " + name, proc.stdout)

    def test_slice_scope_is_clean(self) -> None:
        # The slice edits ONLY its owned files plus the new check and
        # triad files: no unrelated module, doc, report, or the
        # Makefile may change. Scoped to the task's exact status
        # command (tracked paths under jvm/native-hs/scripts/tests).
        allowed = set(SLICE_FILES)
        status = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no",
             "--", "jvm", "native-hs", "scripts", "tests"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60)
        self.assertEqual(status.returncode, 0, status.stderr[-1000:])
        changed: set[str] = set()
        for line in status.stdout.splitlines():
            line = line.rstrip()
            if not line:
                continue
            changed.add(line[3:].strip())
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
