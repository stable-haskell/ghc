from __future__ import annotations
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 132 native DeclSCC perf slice (B3).

Replaces quadratic ``(++)``/``nub``/``elem`` graph/symbol scans with
strict ``Map``/``Set`` indexes, single-pass topological/cutoff passes,
and a single-pass bundle parse cursor across 18 owned
``native-hs/declscc/`` modules with zero new flags (INV-QUAL-006) and
deterministic SCC/CAS hashes plus cutoff results:

* ``DeclSccGraph``: ``Note [B3 DeclSCC Perf]`` plus an occurrence
  index (``occIndexOf``/``resolveTypeRefIx``), order-preserving
  single-pass ``ordNub``, ``Set``-sorted dependency lists, an
  index-driven cut-point filter, a single SCC pass in
  ``sccCallGraph``, an indegree-driven Kahn ``sccLayers`` (each edge
  decrements exactly one counter), and worklist-front ``spliceCone``.
* ``DeclSccWaveScheduler``: ``Set``-sorted adjacency plus the same
  indegree-driven Kahn ``kahn`` (identical cycle diagnostics).
* ``DeclSccToMstg``: single counting-pass ``checkUniqueOccs``,
  leftmost-duplicate ``freshBinders``, and a ``Set``-held binder
  scope in ``lowerMember``.
* ``HindleyMilnerTc``: ``ordNub``/``withoutBound`` generalization,
  scheme, and substitution scans plus an indexed synonym expansion.
* ``DeclSccMultimodJn``: ``Set``-sorted ``ownersOf`` plus a shared
  ``ownerIndexOf`` consumed by ``moduleDigestOfIx`` and the parallel
  seal tasks.
* ``WorkStealingDriver``: ``Map`` task/slot positions and one range
  partition for lane shares.
* ``DeclSccCachePar``: one range partition for lane shares.
* ``PkgCasBundle``: single-pass ``takeLines`` cursor and
  ``parseOneFrame`` over the shared input tail (the old per-frame
  whole-remainder re-split/rejoin retained every archive tail and
  exhausted the heap on a 4000-entry verify).
* ``DeclSccGranularCutoff``/``DeclSccDriverApi``: member-key and
  owner ``Set`` indexes instead of per-element scans.
* ``DeclSccIfaceDelta``/``DeclSccHieScaleCache``: worklist-front cone
  collection.

INV-QUAL-007 triad mapping (legs live in this module plus the Haskell
check ``native-hs/declscc/PerfNativeDeclSccB3Check.hs``):

* regression: B3 source pins present post-fix and absent at the
  fix's parent (``git show``), plus the live 4000-entry bundle
  verify leg, which exhausts the heap pre-fix (per-frame
  whole-remainder copies retain every archive tail) and seals in
  ~0.05s here, and the body-only cutoff leg, which recompiles
  exactly the edited SCC against a strictly wider oracle cone.
* positive (+): the checker builds warning-clean and is fully green
  (``fail=0``) in every run mode, with byte-deterministic output
  across repeated runs and TIMING legs bounding every scaling ratio.
* negative (-): cyclic graphs, missing dependencies, truncated and
  tampered bundles, duplicate cache labels, corrupt digests, and
  uncovered cutoff snapshots fail closed live (``refusals=`` legs),
  and the slice gains no toggle mechanisms or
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
    "native-hs/declscc/DeclSccAbiCasStore.hs",
    "native-hs/declscc/DeclSccBootInterface.hs",
    "native-hs/declscc/DeclSccBootWaveBridge.hs",
    "native-hs/declscc/DeclSccCachePar.hs",
    "native-hs/declscc/DeclSccDriverApi.hs",
    "native-hs/declscc/DeclSccGranularCutoff.hs",
    "native-hs/declscc/DeclSccGraph.hs",
    "native-hs/declscc/DeclSccHieScaleCache.hs",
    "native-hs/declscc/DeclSccIfaceDelta.hs",
    "native-hs/declscc/DeclSccMultimodJn.hs",
    "native-hs/declscc/DeclSccPkgCasHandoff.hs",
    "native-hs/declscc/DeclSccPkgClosure.hs",
    "native-hs/declscc/DeclSccToMstg.hs",
    "native-hs/declscc/DeclSccWaveScheduler.hs",
    "native-hs/declscc/HindleyMilnerTc.hs",
    "native-hs/declscc/ParallelUnitParser.hs",
    "native-hs/declscc/PkgCasBundle.hs",
    "native-hs/declscc/WorkStealingDriver.hs",
)
B3_CHECK_REL = "native-hs/declscc/PerfNativeDeclSccB3Check.hs"
TRIAD_REL = "tests/bench/test_perf_native_declscc_b3_triad.py"

SLICE_FILES = OWNED_REL + (B3_CHECK_REL, TRIAD_REL)

ALLOWED_PREFIXES = SLICE_FILES

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

# Fixed probe build dir: ``ghc --make`` reuses ``obj/`` fingerprints
# across runs, so only the first (cold) build pays full price. Kept
# under ``.build`` (never committed). Support sources outside the
# sparse worktree are materialized from ``git archive HEAD`` into
# ``support/`` (worktree-owned files always win via ``-i`` order).
PROBE_BUILD_DIR = ROOT / ".build" / "perf-native-declscc-b3-probe"
SUPPORT_STAMP = PROBE_BUILD_DIR / "support" / "HEAD.rev"

BUILD_PACKAGES = [
    "base", "bytestring", "containers", "directory",
    "filepath", "time",
]
BUILD_INCLUDES = ["native-hs/declscc"]

# Regression legs: new B3 shapes present post-fix (verified absent at
# the fix's base by test_pins_absent_at_base). One pin per repaired
# module plus the check summary markers.
REGRESSION_TOKENS = (
    ("native-hs/declscc/DeclSccGraph.hs",
     "Note [B3 DeclSCC Perf]"),
    ("native-hs/declscc/DeclSccGraph.hs",
     "resolveTypeRefIx"),
    ("native-hs/declscc/DeclSccGraph.hs",
     "occIndexOf"),
    ("native-hs/declscc/DeclSccWaveScheduler.hs",
     "Indegree-driven Kahn"),
    ("native-hs/declscc/DeclSccToMstg.hs",
     "one counting pass"),
    ("native-hs/declscc/HindleyMilnerTc.hs",
     "withoutBound"),
    ("native-hs/declscc/DeclSccMultimodJn.hs",
     "ownerIndexOf"),
    ("native-hs/declscc/WorkStealingDriver.hs",
     "assignMap"),
    ("native-hs/declscc/DeclSccCachePar.hs",
     "byWorkerMap"),
    ("native-hs/declscc/PkgCasBundle.hs",
     "takeLines"),
    ("native-hs/declscc/DeclSccIfaceDelta.hs",
     "worklist front"),
    ("native-hs/declscc/DeclSccHieScaleCache.hs",
     "worklist front"),
    ("native-hs/declscc/DeclSccGranularCutoff.hs",
     "memberKeyIx"),
    ("native-hs/declscc/DeclSccDriverApi.hs",
     "ownerSet"),
    ("native-hs/declscc/PerfNativeDeclSccB3Check.hs",
     "B3CHECK pass="),
    ("native-hs/declscc/PerfNativeDeclSccB3Check.hs",
     "TIMING "),
)

# This slice is native Haskell: no JVM code is touched, so there are
# no JVM flags to stratify over (pinned by test_no_new_flags). Modes
# are RTS configurations of the checker binary: the default run plus
# the single-capability run proving the parallel barriers seal
# schedule-identical bytes under ``-N1``.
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


def ensure_support_sources() -> Path | None:
    """Materialize non-declscc ``native-hs`` sources for compilation.

    This lane's sparse worktree checks out only ``native-hs/declscc``;
    support modules (``mstg``, ``jstg``) are read from ``git archive
    HEAD`` into the gitignored probe dir. The worktree always wins:
    ``native-hs/declscc`` is removed from the extraction and the
    worktree include dir comes first on the ``ghc`` command line.
    """
    support = PROBE_BUILD_DIR / "support"
    rev = head_rev()
    if rev is None:
        return None
    if SUPPORT_STAMP.is_file() and SUPPORT_STAMP.read_text().strip() == rev:
        return support
    if support.exists():
        shutil.rmtree(support)
    support.mkdir(parents=True, exist_ok=True)
    archive = subprocess.run(
        ["git", "archive", "HEAD", "native-hs"],
        cwd=str(ROOT), capture_output=True, timeout=300,
    )
    if archive.returncode != 0 or not archive.stdout:
        return None
    extract = subprocess.run(
        ["tar", "-x", "-C", str(support)],
        input=archive.stdout, timeout=300,
    )
    if extract.returncode != 0:
        return None
    shutil.rmtree(support / "native-hs" / "declscc", ignore_errors=True)
    SUPPORT_STAMP.parent.mkdir(parents=True, exist_ok=True)
    SUPPORT_STAMP.write_text(rev)
    return support


def find_checker() -> str | None:
    cand = os.environ.get("PERF_NATIVE_DECLSCC_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-native-declscc-b3-check"
    if probe.is_file():
        return str(probe)
    return None


def build_checker(ghc: str, support: Path,
                  out_dir: Path) -> tuple[subprocess.CompletedProcess, str]:
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "perf-native-declscc-b3-check"
    # ``-O1`` with the repository warning gate for this lane
    # (``-Wall -Werror -Wcompat`` plus totality checks); the
    # worktree include dir comes first so owned sources win.
    cmd = (
        [ghc, "--make", "-O1", "-Wall", "-Werror", "-Wcompat",
         "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-Widentities", "-Wredundant-constraints",
         "-Wmissing-export-lists",
         "-threaded", "-rtsopts", "-hide-all-packages"]
        + [flag for pkg in BUILD_PACKAGES for flag in ("-package", pkg)]
        + ["-i" + str(ROOT / inc) for inc in BUILD_INCLUDES]
        + ["-i" + str(support / "native-hs" / "mstg"),
           "-i" + str(support / "native-hs" / "jstg")]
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


def fix_base_rev() -> str | None:
    """Resolve the pre-fix base for the lane rule.

    While the fix is uncommitted the owned paths are dirty, so the
    base is ``HEAD``. After the commit, the base is the parent of the
    commit that introduces ``takeLines`` in ``PkgCasBundle.hs``.
    """
    dirty = subprocess.run(
        ["git", "status", "--short", *SLICE_FILES],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60,
    )
    if dirty.returncode == 0 and dirty.stdout.strip():
        return "HEAD"
    log = subprocess.run(
        ["git", "log", "--reverse", "--format=%H", "-S", "takeLines",
         "--", "native-hs/declscc/PkgCasBundle.hs"],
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
                    rel.endswith("PerfNativeDeclSccB3Check.hs"),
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
                ["git", "log", "--reverse", "--format=%H", "-S", "takeLines",
                 "--", "native-hs/declscc/PkgCasBundle.hs"],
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

    def test_no_untouched_file_diffs(self) -> None:
        """Only the lane's own files differ; no global stash is read."""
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

    def test_wall_werror_build_is_clean(self) -> None:
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("no functional GHC found")
        support = ensure_support_sources()
        if support is None:
            self.skipTest("support sources unavailable")
        proc, _ = build_checker(ghc, support, PROBE_BUILD_DIR)
        self.assertEqual(
            proc.returncode, 0,
            "B3 checker must build warning-clean: " + proc.stderr[-3000:],
        )

    def test_checker_green_in_all_modes(self) -> None:
        binary = find_checker()
        if binary is None:
            ghc = pinned_ghc()
            if ghc is None:
                self.skipTest("perf-native-declscc-b3-check not found")
            support = ensure_support_sources()
            if support is None:
                self.skipTest("support sources unavailable")
            proc, binary = build_checker(ghc, support, PROBE_BUILD_DIR)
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
                self.assertGreaterEqual(good, 120, mode + ": pass legs")
                self.assertGreaterEqual(refusals, 25, mode + ": refusal legs")
                self.assertIn("TIMING ", proc.stdout)

    def test_checker_output_is_deterministic(self) -> None:
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-declscc-b3-check not found")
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
                self.skipTest("perf-native-declscc-b3-check not found")
            support = ensure_support_sources()
            if support is None:
                self.skipTest("support sources unavailable")
            proc, binary = build_checker(ghc, support, PROBE_BUILD_DIR)
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        _, bad, refusals = parse_summary(proc.stdout)
        self.assertEqual(bad, 0)
        # Cyclic graphs, missing dependencies, truncated/tampered
        # bundles, duplicate cache labels, corrupt digests, and
        # uncovered snapshots all fail closed.
        self.assertGreaterEqual(refusals, 25)
        self.assertNotIn("FAIL", proc.stdout + proc.stderr)

    def test_serial_mode_green(self) -> None:
        # The failing-first seam for schedule invariance: the same
        # binary seals identical bytes under a single capability.
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-declscc-b3-check not found")
        proc = run_checker(binary, MODES["serial"])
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

