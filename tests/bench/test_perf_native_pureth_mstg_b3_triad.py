from __future__ import annotations
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for Batch 133 PureTH/STG-to-MSTG perf (B3).

Linearizes the PureTH AST/parser/reifier/CAS-cache slice and the
StgToMstg/StgToMstgDriver/StgToMstgThHook/RepoAbiExtractor aggregation
paths to O(N log N) single-pass traversals with zero new flags
(INV-QUAL-006) and byte-identical outputs:

* ``PureThAst``: ``ShowS`` difference-list renders (``showsExp``,
  ``showsDec``, ``showsType``, ...), accumulator ``patNamesD``,
  ``Set``-based shadowing (``shadows``), single-traversal
  ``expChildren``/``stmtExps``, accumulator ``flattenAppD``.
* ``PureThCasCache``: accumulator ``*NamesD`` collection, ``Set``
  ``sliceEnv``, ``Data.List.sortOn`` + ``ShowS`` ``renderEnv``
  (replacing the hand-rolled insertion sort).
* ``PureThImpurityGate``: accumulator ``scan*`` diagnostic
  difference lists, single-fold table scans, precomputed ``Set``
  service tables (``purePrimopSet``, ``pureServiceSet``,
  ``blessedQuasiSet``).
* ``PureThParser``: ``isSymChar``/``opTable`` lexing, ``ShowS``
  ``splitBracket``, reversed ``moreUnboxed``/``moreCxt``, ``ShowS``
  ``renderToks``, run-collecting ``mergeFunDs``/``collectSame``.
* ``PureThReify``: accumulator ``headTypeNamesD``, single-pass
  ``extractFirst`` instance/role attachment.
* ``PureThDerive``: accumulator ``*UniquesD``, ``Set``
  ``bindersDisjoint``, reused ``intercalate``, single-pass
  ``tyConParams``.
* ``PureThCrossTarget``: single-fold ``targetsAgreeOn``.
* ``RepoAbiExtractor``: cons-accumulating constant buckets,
  ``Set`` name tables, single-pass ``hasMarkers``, ``ShowS``
  canonical keys.
* ``StgToMstg``: cons-chain ``identKey`` optional fields.
* ``StgToMstgDriver``: ``Set`` ``nubSort``, single-pass
  ``addIface``, range-checked ``isOptArg``.
* ``StgToMstgThHook``: difference-list declaration folding.

This sparse worktree only carries ``native-hs/mstg`` (plus
``scripts`` and ``tests/bench``): ``MstgCasHasher``, ``Jstg.*``,
``BcoV2*``, and the GHC API live outside it. The live check binary
accordingly exercises the portable core (agreement + scaling +
fail-closed refusal legs) while every owned module carries
source-level regression pins (present post-fix, absent at the fix's
parent).

INV-QUAL-007 triad mapping (legs live in this module plus the Haskell
check ``native-hs/mstg/PerfNativePureThMstgB3Check.hs``):

* regression: B3 source pins present post-fix and absent at the
  fix's parent (``git show``), plus the live deep-render scaling
  legs, which fail pre-fix under quadratic re-copying.
* positive (+): the checker builds ``-Wall -Werror
  -Wincomplete-patterns`` clean and is fully green (``fail=0``) in
  every run mode, with byte-deterministic output across repeated
  runs.
* negative (-): impurity and parse refusals fail closed live
  (``refusals=`` legs: ``runIO``, ``unsafePerformIO``, ``iserv``,
  foreign imports, unknown quasi-quoters, malformed quotes), and
  the slice gains no toggle mechanisms or benchmark/symbol
  special-casing.
"""

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED_REL = (
    "native-hs/mstg/PureThAst.hs",
    "native-hs/mstg/PureThCasCache.hs",
    "native-hs/mstg/PureThCrossTarget.hs",
    "native-hs/mstg/PureThDerive.hs",
    "native-hs/mstg/PureThImpurityGate.hs",
    "native-hs/mstg/PureThParser.hs",
    "native-hs/mstg/PureThReify.hs",
    "native-hs/mstg/RepoAbiExtractor.hs",
    "native-hs/mstg/StgToMstg.hs",
    "native-hs/mstg/StgToMstgDriver.hs",
    "native-hs/mstg/StgToMstgThHook.hs",
)
B3_CHECK_REL = "native-hs/mstg/PerfNativePureThMstgB3Check.hs"
TRIAD_REL = "tests/bench/test_perf_native_pureth_mstg_b3_triad.py"

SLICE_FILES = OWNED_REL + (B3_CHECK_REL, TRIAD_REL)

ALLOWED_PREFIXES = SLICE_FILES

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

# Fixed probe build dir: ``ghc --make`` reuses ``obj/`` fingerprints
# across runs, so only the first (cold) build pays full price. Kept
# under ``.build`` (never committed).
PROBE_BUILD_DIR = ROOT / ".build" / "perf-native-pureth-mstg-b3-probe"

BUILD_PACKAGES = [
    "base", "containers",
]
BUILD_INCLUDES = ["native-hs/mstg"]

# Regression legs: new B3 shapes present post-fix (verified absent at
# the fix's parent by test_pins_absent_at_base). One pin per owned
# module, each covering the linearization the slice introduces.
REGRESSION_TOKENS = (
    ("native-hs/mstg/PureThAst.hs",
     "Note [B3 PureTH Mstg Perf]"),
    ("native-hs/mstg/PureThAst.hs",
     "sepShows"),
    ("native-hs/mstg/PureThAst.hs",
     "flattenAppD"),
    ("native-hs/mstg/PureThAst.hs",
     "shadows n ps"),
    ("native-hs/mstg/PureThCasCache.hs",
     "expNamesD"),
    ("native-hs/mstg/PureThCasCache.hs",
     "S.fromList (expNames e)"),
    ("native-hs/mstg/PureThCasCache.hs",
     "import Data.List (sortOn)"),
    ("native-hs/mstg/PureThCrossTarget.hs",
     "foldl step"),
    ("native-hs/mstg/PureThDerive.hs",
     "boundUniquesD"),
    ("native-hs/mstg/PureThDerive.hs",
     "S.fromList (boundUniques b)"),
    ("native-hs/mstg/PureThImpurityGate.hs",
     "scanServiceNameD"),
    ("native-hs/mstg/PureThImpurityGate.hs",
     "purePrimopSet"),
    ("native-hs/mstg/PureThImpurityGate.hs",
     "blessedQuasiSet"),
    ("native-hs/mstg/PureThParser.hs",
     "isSymChar"),
    ("native-hs/mstg/PureThParser.hs",
     "opTable"),
    ("native-hs/mstg/PureThParser.hs",
     "collectSame"),
    ("native-hs/mstg/PureThParser.hs",
     "showsToks"),
    ("native-hs/mstg/PureThReify.hs",
     "extractFirst"),
    ("native-hs/mstg/PureThReify.hs",
     "headTypeNamesD"),
    ("native-hs/mstg/RepoAbiExtractor.hs",
     "hasMarkers"),
    ("native-hs/mstg/RepoAbiExtractor.hs",
     "statusNameSet"),
    ("native-hs/mstg/RepoAbiExtractor.hs",
     "showsCommaWith"),
    ("native-hs/mstg/StgToMstg.hs",
     "Note [B3 StgToMstg Perf]"),
    ("native-hs/mstg/StgToMstg.hs",
     "optField"),
    ("native-hs/mstg/StgToMstgDriver.hs",
     "Set.toAscList . Set.fromList"),
    ("native-hs/mstg/StgToMstgDriver.hs",
     "insertIface"),
    ("native-hs/mstg/StgToMstgThHook.hs",
     "Note [B3 StgToMstgThHook Perf]"),
    ("native-hs/mstg/StgToMstgThHook.hs",
     "decls . (decs ++)"),
    ("native-hs/mstg/PerfNativePureThMstgB3Check.hs",
     "B3CHECK pass="),
    ("native-hs/mstg/PerfNativePureThMstgB3Check.hs",
     "render 20k list"),
)

# This slice is portable Haskell over the PureTH core: no JVM code is
# touched, so there are no JVM flags to stratify over (pinned by
# test_no_new_flags). Modes are RTS configurations of the checker
# binary: the default run plus the 1MB-stack run that proves the
# linearized render/parse/gate paths hold bounded stack on deep and
# wide inputs.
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
    cand = os.environ.get("PERF_NATIVE_PURETH_MSTG_B3_CHECK")
    if cand and Path(cand).is_file():
        return cand
    probe = PROBE_BUILD_DIR / "perf-native-pureth-mstg-b3-check"
    if probe.is_file():
        return str(probe)
    return None


def build_checker(ghc: str, out_dir: Path) -> tuple[subprocess.CompletedProcess, str]:
    out_dir.mkdir(parents=True, exist_ok=True)
    obj_dir = out_dir / "obj"
    obj_dir.mkdir(exist_ok=True)
    binary = out_dir / "perf-native-pureth-mstg-b3-check"
    # ``-O0``: the checker binary needs no optimization; ``-Wall
    # -Werror -Wincomplete-patterns`` is the repository warning gate
    # for this lane (task-specified).
    cmd = (
        [ghc, "--make", "-O0", "-Wall", "-Werror", "-Wincomplete-patterns",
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
    commit that introduces ``PerfNativePureThMstgB3Check.hs``.
    """
    dirty = subprocess.run(
        ["git", "status", "--short", *SLICE_FILES],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60,
    )
    if dirty.returncode == 0 and dirty.stdout.strip():
        return "HEAD"
    log = subprocess.run(
        ["git", "log", "--reverse", "--format=%H", "-S", "B3CHECK pass=",
         "--", B3_CHECK_REL],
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
                    rel.endswith("PerfNativePureThMstgB3Check.hs"),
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
                ["git", "log", "--reverse", "--format=%H", "-S", "B3CHECK pass=",
                 "--", B3_CHECK_REL],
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
        # Compared as a delta against the fix's base: pre-existing
        # mentions (e.g. a suite-path comment) are out of this lane's
        # scope, but the lane must add none. Word-boundary matching:
        # short tokens (e.g. ``tak``) are substrings of ordinary
        # identifiers (``take``).
        base = fix_base_rev()
        if base is None:
            self.skipTest("B3 base revision not found")
        for rel in OWNED_REL + (B3_CHECK_REL,):
            text = (ROOT / rel).read_text(encoding="utf-8").lower()
            run = subprocess.run(
                ["git", "show", base + ":" + rel],
                cwd=str(ROOT), capture_output=True, text=True, timeout=60,
            )
            base_text = run.stdout.lower() if run.returncode == 0 else ""
            for token in BANNED_TOKENS:
                pattern = r"\b%s\b" % re.escape(token)
                base_hits = re.findall(pattern, base_text)
                cur_hits = re.findall(pattern, text)
                self.assertLessEqual(
                    len(cur_hits), len(base_hits),
                    rel + " gains " + token,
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

    def test_no_untouched_file_diffs(self) -> None:
        # Hygiene: every dirty file under the repo source dirs is a
        # lane file. Never inspects global stash state.
        run = subprocess.run(
            ["git", "status", "--porcelain", "--untracked-files=no", "--",
             "jvm", "native-hs", "scripts", "tests"],
            cwd=str(ROOT), capture_output=True, text=True, timeout=60,
        )
        self.assertEqual(run.returncode, 0)
        for line in run.stdout.splitlines():
            parts = line.split()
            if len(parts) >= 2:
                name = parts[-1]
                self.assertTrue(
                    any(name == p or name.startswith(p)
                        for p in ALLOWED_PREFIXES),
                    "untracked-by-lane diff: " + name,
                )


class PositiveCheckerTest(unittest.TestCase):
    """Positive (+): the committed checker builds clean and passes."""

    def test_wall_werror_incomplete_patterns_build_is_clean(self) -> None:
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
                self.skipTest("perf-native-pureth-mstg-b3-check not found")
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
                self.assertGreaterEqual(good, 50, mode + ": pass legs")
                self.assertGreaterEqual(refusals, 10, mode + ": refusal legs")
                self.assertIn("TIME ", proc.stderr)

    def test_checker_output_is_deterministic(self) -> None:
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-pureth-mstg-b3-check not found")
        first = run_checker(binary)
        second = run_checker(binary)
        self.assertEqual(first.returncode, 0, first.stderr[-2000:])
        self.assertEqual(second.returncode, 0, second.stderr[-2000:])

        def stable(text: str) -> list[str]:
            # TIME legs carry wall-clock values; everything else
            # must be byte-identical across runs.
            return [
                line for line in text.splitlines()
                if not line.startswith("TIME ")
            ]

        self.assertEqual(stable(first.stdout), stable(second.stdout))
        self.assertEqual(stable(first.stderr), stable(second.stderr))


class NegativeRefusalTest(unittest.TestCase):
    """Negative (-): refusal legs run live and fail closed."""

    def test_refusal_legs_fail_closed_live(self) -> None:
        binary = find_checker()
        if binary is None:
            ghc = pinned_ghc()
            if ghc is None:
                self.skipTest("perf-native-pureth-mstg-b3-check not found")
            proc, binary = build_checker(ghc, PROBE_BUILD_DIR)
            self.assertEqual(
                proc.returncode, 0,
                "B3 checker must build warning-clean: " + proc.stderr[-3000:],
            )
        proc = run_checker(binary)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        _, bad, refusals = parse_summary(proc.stdout)
        self.assertEqual(bad, 0)
        # Impure symbols, foreign imports, unknown quasi-quoters,
        # malformed quotes, and unknown reify targets all refuse.
        self.assertGreaterEqual(refusals, 15)
        self.assertNotIn("FAIL", proc.stdout + proc.stderr)

    def test_smallstack_deep_render_is_bounded_stack(self) -> None:
        # The scaling seam: the deep-render and wide-parse legs run
        # green under a 1MB stack. Quadratic re-copying would blow
        # time, not stack, but this pins the linearized paths to
        # bounded-stack behavior on adversarial inputs.
        binary = find_checker()
        if binary is None:
            self.skipTest("perf-native-pureth-mstg-b3-check not found")
        proc = run_checker(binary, MODES["smallstack"])
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        _, bad, _ = parse_summary(proc.stdout)
        self.assertEqual(bad, 0)


if __name__ == "__main__":
    unittest.main()
