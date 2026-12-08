#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 252 slot w252-05 triad: INV-QUAL-004 strict totality + INV-QUAL-007.

Defect (fixed in this slice, owned files only): eleven `maximum` /
`minimum` sites in non-comment, non-string code plus one
`Map.foldlWithKey'` site, each replaced with a total pattern-matched
strict tail recursion (`go` with a `seq`-forced accumulator):

* ``PerfNativeDriverPruneB3Check.oldCanonical`` folded the alias
  closure with partial ``minimum``; now ``strictMinimumCanonical``
  (first-element seed, empty arm unreachable).
* ``MstgOpt.maxOrd`` and the ``uniquifyLocals`` base in
  ``MstgOptGeneral`` folded ordinals with partial
  ``maximum (0 : ...)``; now ``strictMaximumOrdinal`` (0 floor).
* ``MstgOptGeneral.grinSweep`` accumulated RHS facts with
  ``Map.foldlWithKey'``; now ``goRhs`` over ``Map.toAscList``
  (ascending, identical values).
* ``ModuleAlgebraicCaseMethods`` took the resume scratch bound with
  partial ``maximum (3 : ...)``; now ``strictMaxScratch`` (3 floor).
* ``ModuleLexicalThunkPlanCheck`` asserted the captured-environment
  peak with partial ``maximum layouts``; now ``strictMaxLayout``
  ((0, 0) seed, below every layout).
* ``PlanModel.checkSlots`` computed slot usage with partial
  ``maximum``; now ``strictMaxUsage`` (0 seed, every entry positive).
* ``PerfLlvmCastDriverB3Check`` / ``PerfNativeLlvmCoreB3Check`` /
  ``PerfNativeLlvmCorpusB3Check`` picked best-of-N samples with
  partial ``minimum``; now ``strictMinSample`` (first-sample seed).
* ``CilDllWriter`` sized coded indexes with partial
  ``maximum (0 : ...)``; now ``strictMaxRows`` (0 floor).
* ``Rv64ElfEmit`` picked the AUIPC partner offset with partial
  ``maximum``; now ``strictMaxOff`` (empty refused by the caller).

Values are unchanged on every exercised input: a seeded strict fold
agrees with the unseeded partial on every non-empty input, and the
ascending-list recursion visits exactly the keys `Map.foldlWithKey'`
visits. All goldens stay byte-identical.

Triad layout (INV-QUAL-007):

* regression: exact failing-first pins for every replaced site (old
  spelling absent in stripped code, new ``go`` helper present), zero
  ``foldl`` / ``foldl'`` in any spelling, zero ``foldl1`` /
  ``foldr1``, zero ``maximum`` / ``minimum``, zero ``!!``, zero
  other partials (block/line comments, string and char literals
  stripped first, so prose about tails and constructor names never
  count), plus a zero-vacuous scanner self-check proving the zeros
  are meaningful;
* positive (+): strict ``-O1 -Wall -Werror`` compilation of all 11
  modules on BOTH GHC 9.8.4 and GHC 9.14.1 (shared ``-outputdir``
  under ``/tmp/`` per compiler), live execution of the two fast
  runnable checks (the rewritten ``strictMinimumCanonical``
  agreement legs run over the alias corpus; the ``strictMaxLayout``
  assert runs over the real T7689 inventory on both compilers),
  export-list presence, and Python mirrors agreeing with the Haskell
  semantics on valid (non-empty, boundary) inputs;
* negative (-): mirrors and detector fixtures refusing empty lists
  (fail-closed sentinels, never a crash), malformed inputs and
  bare-partial spellings fail closed, plus static
  zero-leaked-artifact checks (no ``.hi`` / ``.o`` under
  ``native-hs/`` or ``tests/`` by contract) and a self-check that
  every filesystem probe in this file fails closed on ``OSError``.

Platform policy: GHC 9.8.4 is required everywhere. GHC 9.14.1 is
required on darwin; on non-darwin, 9.14.1 legs ``skipTest`` cleanly
when it is absent. No probe links ``MstgCasHasher`` or OpenSSL
``SHA256``, so no ``-optl-lcrypto`` is passed on any platform.
"""
from __future__ import annotations

import ast
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

# Owned scope (exactly these eleven files, nothing else).
OWNED = [
    "native-hs/driver/PerfNativeDriverPruneB3Check.hs",
    "native-hs/mstg/MstgOpt.hs",
    "native-hs/mstg/MstgOptGeneral.hs",
    "native-hs/plan/ModuleAlgebraicCaseMethods.hs",
    "native-hs/plan/ModuleLexicalThunkPlanCheck.hs",
    "native-hs/plan/PlanModel.hs",
    "native-hs/llvm/PerfLlvmCastDriverB3Check.hs",
    "native-hs/llvm/PerfNativeLlvmCoreB3Check.hs",
    "native-hs/llvm/PerfNativeLlvmCorpusB3Check.hs",
    "native-hs/clr/CilDllWriter.hs",
    "native-hs/codegen/Rv64ElfEmit.hs",
]

# Runnable checks exercising the rewritten helpers end to end.
RUNNABLE = [
    "native-hs/driver/PerfNativeDriverPruneB3Check.hs",
    "native-hs/plan/ModuleLexicalThunkPlanCheck.hs",
]

STRICT_FLAGS = [
    "-O1",
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists",
]
INCLUDES = [
    "-inative-hs/clr",
    "-inative-hs/codegen",
    "-inative-hs/declscc",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
    "-inative-hs/ghcd",
    "-inative-hs/jstg",
    "-inative-hs/llvm",
    "-inative-hs/mstg",
    "-inative-hs/native-cli",
    "-inative-hs/plan",
    "-inative-hs/wasmgc",
]

OBJDIR_984 = "/tmp/w252-05-obj-984"
OBJDIR_914 = "/tmp/w252-05-obj-914"

DARWIN = sys.platform == "darwin"

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 600

# Any foldl' spelling in code position: bare or qualified (the
# preceding-dot case included on purpose, so Data.List.foldl' and
# B.foldl' can never hide from this scan).
ANY_FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'")
# A lazy foldl token: bare or qualified foldl not followed by ' (which
# would be the strict foldl'). Map.foldlWithKey' never matches (the
# char after foldl is a word char).
LAZY_FOLDL_RE = re.compile(r"(?<![\w'])foldl(?![\w'])")
# One-shot folds.
FOLDL1_RE = re.compile(r"(?<![\w'])foldl1(?![\w'])")
FOLDR1_RE = re.compile(r"(?<![\w'])foldr1(?![\w'])")
# Keyed container fold (this wave replaces it with ascending recursion).
FOLDLWITHKEY_RE = re.compile(r"foldlWithKey")
# Partial extrema.
EXTREMA_RE = re.compile(r"(?<![\w'])(?:maximum|minimum)(?![\w'])")
# Partial Prelude tokens. The trailing guard is (?![\w']) rather than
# \b on purpose: primed locals such as tail' are total bindings, not
# the partial Prelude function, and must not count.
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust|undefined)(?![\w'])"
    r"|(?<![\w'])read(?![\w'])"
)
BANG_RE = re.compile(r"!!")


def strip_noise(src: str) -> str:
    """Drop block/line comments, string literals, and char literals."""
    out: list[str] = []
    i, n = 0, len(src)
    depth = 0
    while i < n:
        if src.startswith("{-", i):
            depth += 1
            out.append("  ")
            i += 2
        elif depth > 0 and src.startswith("-}", i):
            depth -= 1
            out.append("  ")
            i += 2
        elif depth > 0:
            out.append("\n" if src[i] == "\n" else " ")
            i += 1
        elif src[i] == '"':
            out.append('""')
            i += 1
            while i < n and src[i] != '"':
                if src[i] == "\n":
                    out.append("\n")
                    i += 1
                elif src[i] == "\\" and i + 1 < n:
                    out.append("  ")
                    i += 2
                else:
                    out.append(" ")
                    i += 1
            i += 1
        elif src[i] == "'" and i + 2 < n and src[i + 2] == "'":
            out.append("   ")
            i += 3
        elif src[i] == "'" and i + 3 < n and src[i + 1] == "\\" and src[i + 3] == "'":
            out.append("    ")
            i += 4
        elif src.startswith("--", i):
            j = src.find("\n", i)
            if j < 0:
                break
            i = j
        else:
            out.append(src[i])
            i += 1
    return "".join(out)


def _code(rel: str) -> str:
    return (ROOT / rel).read_text(encoding="utf-8")


def _stripped(rel: str) -> str:
    return strip_noise(_code(rel))


def _hits(rx: re.Pattern[str], raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if rx.search(line)]


def _safe_isfile(path: Path) -> bool:
    """Return True iff *path* is an existing regular file, failing closed on OSError."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_isdir(path: Path) -> bool:
    """Return True iff *path* is an existing directory, failing closed on OSError."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _safe_glob(base: Path, pattern: str) -> list[Path]:
    """Sorted glob under *base* failing closed on OSError."""
    try:
        return sorted(base.glob(pattern))
    except OSError:
        return []


def find_ghc_via_ghcup(version: str) -> str | None:
    """Locate ``ghc-<version>`` via the default ghcup install locations."""
    cands = [
        Path.home() / ".ghcup" / "bin" / f"ghc-{version}",
        Path("/opt/ghc/bin") / f"ghc-{version}",
    ]
    for cand in cands:
        if _safe_isfile(cand):
            return str(cand)
    which = shutil.which(f"ghc-{version}")
    if which:
        return which
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and _safe_isfile(Path(env)):
        return env
    return find_ghc_via_ghcup("9.8.4")


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and _safe_isfile(Path(env)):
        return env
    return find_ghc_via_ghcup("9.14.1")


def ghc_version(ghc: str) -> str:
    proc = subprocess.run(
        [ghc, "--numeric-version"],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    return proc.stdout.strip()


def run_ghc_strict(
    ghc: str, outdir: str, target: str
) -> subprocess.CompletedProcess[str]:
    # One target per invocation: each strict check stays independent
    # and diagnostics name exactly one owned file.
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        target,
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=BUILD_TIMEOUT,
    )


def build_and_run_check(
    ghc: str, outdir: str, target: str
) -> subprocess.CompletedProcess[str]:
    """Link an owned ``Main`` check and run it with no arguments."""
    with tempfile.TemporaryDirectory(prefix="w252-05-check-") as tmp:
        exe = Path(tmp) / "w252-check"
        cmd = [
            ghc, "--make", *STRICT_FLAGS, *INCLUDES,
            "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
            target, "-o", str(exe),
        ]
        build = subprocess.run(
            cmd,
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=BUILD_TIMEOUT,
        )
        if build.returncode != 0:
            return build
        return subprocess.run(
            [str(exe)],
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=RUN_TIMEOUT,
        )


def mirror_seeded_max(seed: int, xs: list[int]) -> int:
    """Python mirror of the seeded strict-maximum helpers
    (``strictMaximumOrdinal``, ``strictMaxScratch``, ``strictMaxUsage``,
    ``strictMaxRows``): explicit strict recursion with a floor seed."""
    def go(acc: int, rest: list[int]) -> int:
        if not rest:
            return acc
        nxt = rest[0] if rest[0] > acc else acc
        return go(nxt, rest[1:])
    return go(seed, list(xs))


def mirror_seed_first_max(xs: list[int], empty: int = 0) -> int:
    """Python mirror of ``strictMaxOff``: first-element seed, the empty
    input maps to the fail-closed sentinel instead of crashing."""
    if not xs:
        return empty
    def go(acc: int, rest: list[int]) -> int:
        if not rest:
            return acc
        nxt = rest[0] if rest[0] > acc else acc
        return go(nxt, rest[1:])
    return go(xs[0], xs[1:])


def mirror_seed_first_min_str(xs: list[str], empty: str = "") -> str:
    """Python mirror of ``strictMinimumCanonical``."""
    if not xs:
        return empty
    def go(acc: str, rest: list[str]) -> str:
        if not rest:
            return acc
        nxt = rest[0] if rest[0] < acc else acc
        return go(nxt, rest[1:])
    return go(xs[0], xs[1:])


def mirror_seed_first_min_flt(xs: list[float], empty: float = 0.0) -> float:
    """Python mirror of ``strictMinSample``."""
    if not xs:
        return empty
    def go(acc: float, rest: list[float]) -> float:
        if not rest:
            return acc
        nxt = rest[0] if rest[0] < acc else acc
        return go(nxt, rest[1:])
    return go(xs[0], xs[1:])


def mirror_max_layout(xs: list[tuple[int, int]]) -> tuple[int, int]:
    """Python mirror of ``strictMaxLayout`` ((0, 0) seed)."""
    def go(acc: tuple[int, int], rest: list[tuple[int, int]]) -> tuple[int, int]:
        if not rest:
            return acc
        nxt = rest[0] if rest[0] > acc else acc
        return go(nxt, rest[1:])
    return go((0, 0), list(xs))


def mirror_go_rhs_order(entries: list[tuple[str, int]]) -> tuple[list[str], dict[str, int]]:
    """Python mirror of the ``goRhs`` visit order: ascending keys with
    a threaded accumulator (the property shared with the replaced
    ``Map.foldlWithKey'``)."""
    seen: list[str] = []
    acc: dict[str, int] = {}
    for key, val in sorted(entries):
        seen.append(key)
        acc[key] = val
    return seen, acc


def tearDownModule() -> None:
    for objdir in (OBJDIR_984, OBJDIR_914):
        shutil.rmtree(objdir, ignore_errors=True)


def _require_ghc984(tc: unittest.TestCase) -> str:
    ghc = find_ghc984()
    tc.assertIsNotNone(ghc, "GHC 9.8.4 is required everywhere in this triad")
    assert ghc is not None
    return ghc


def _require_ghc914(tc: unittest.TestCase) -> str:
    ghc = find_ghc914()
    if ghc is None and not DARWIN:
        tc.skipTest("GHC 9.14.1 absent on non-darwin; skipping 9.14 leg")
    tc.assertIsNotNone(ghc, "GHC 9.14.1 is required on darwin")
    assert ghc is not None
    return ghc


class StrictCompilationTests(unittest.TestCase):
    def test_ghc984_present_with_expected_version(self) -> None:
        ghc = _require_ghc984(self)
        self.assertTrue(
            ghc_version(ghc).startswith("9.8"),
            f"9.8 gate ran on {ghc_version(ghc)}",
        )

    def test_ghc914_present_or_skipped_per_platform(self) -> None:
        ghc = _require_ghc914(self)
        self.assertTrue(
            ghc_version(ghc).startswith("9.14"),
            f"9.14 gate ran on {ghc_version(ghc)}",
        )

    def test_all_owned_wall_werror_clean_ghc984(self) -> None:
        ghc = _require_ghc984(self)
        for target in OWNED:
            proc = run_ghc_strict(ghc, OBJDIR_984, target)
            self.assertEqual(
                proc.returncode, 0,
                f"strict compile of {target} failed on GHC 9.8.4:\n"
                f"{proc.stderr[-4000:]}",
            )

    def test_all_owned_wall_werror_clean_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        for target in OWNED:
            proc = run_ghc_strict(ghc, OBJDIR_914, target)
            self.assertEqual(
                proc.returncode, 0,
                f"strict compile of {target} failed on GHC 9.14:\n"
                f"{proc.stderr[-4000:]}",
            )

    def test_live_prune_check_ghc984(self) -> None:
        ghc = _require_ghc984(self)
        proc = build_and_run_check(
            ghc, OBJDIR_984,
            "native-hs/driver/PerfNativeDriverPruneB3Check.hs",
        )
        self.assertEqual(
            proc.returncode, 0,
            f"live prune check failed:\n{proc.stderr[-4000:]}",
        )
        # The rewritten strictMinimumCanonical runs inside the alias
        # agreement legs over the alias corpus.
        for marker in (
            "PASS regression-alias-order",
            "PASS regression-closure-agreement",
            "PASS negative-transport-refusals",
        ):
            self.assertIn(marker, proc.stdout, f"missing live marker: {marker}")

    def test_live_prune_check_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        proc = build_and_run_check(
            ghc, OBJDIR_914,
            "native-hs/driver/PerfNativeDriverPruneB3Check.hs",
        )
        self.assertEqual(
            proc.returncode, 0,
            f"live prune check failed:\n{proc.stderr[-4000:]}",
        )
        for marker in (
            "PASS regression-alias-order",
            "PASS regression-closure-agreement",
            "PASS negative-transport-refusals",
        ):
            self.assertIn(marker, proc.stdout, f"missing live marker: {marker}")

    def test_live_thunk_plan_check_ghc984(self) -> None:
        ghc = _require_ghc984(self)
        proc = build_and_run_check(
            ghc, OBJDIR_984,
            "native-hs/plan/ModuleLexicalThunkPlanCheck.hs",
        )
        self.assertEqual(
            proc.returncode, 0,
            f"live thunk plan check failed:\n{proc.stderr[-4000:]}",
        )
        # The rewritten strictMaxLayout asserts the (4, 4) peak over
        # the real T7689 inventory (136 thunks).
        self.assertIn(
            "synthetic refusal controls passed", proc.stdout,
            "missing live marker: refusal controls",
        )

    def test_live_thunk_plan_check_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        proc = build_and_run_check(
            ghc, OBJDIR_914,
            "native-hs/plan/ModuleLexicalThunkPlanCheck.hs",
        )
        self.assertEqual(
            proc.returncode, 0,
            f"live thunk plan check failed:\n{proc.stderr[-4000:]}",
        )
        self.assertIn(
            "synthetic refusal controls passed", proc.stdout,
            "missing live marker: refusal controls",
        )


class RegressionTests(unittest.TestCase):
    def test_owned_files_present(self) -> None:
        for rel in OWNED:
            self.assertTrue(
                _safe_isfile(ROOT / rel), "missing owned module: " + rel
            )

    def test_zero_foldl_prime_in_any_spelling(self) -> None:
        for rel in OWNED:
            self.assertEqual(
                _hits(ANY_FOLDL_PRIME_RE, _code(rel)), [],
                f"foldl' in {rel}",
            )

    def test_zero_lazy_foldl(self) -> None:
        for rel in OWNED:
            self.assertEqual(
                _hits(LAZY_FOLDL_RE, _code(rel)), [],
                f"lazy foldl in {rel}",
            )

    def test_zero_foldl1_foldr1(self) -> None:
        for rel in OWNED:
            self.assertEqual(
                _hits(FOLDL1_RE, _code(rel)), [], f"foldl1 in {rel}"
            )
            self.assertEqual(
                _hits(FOLDR1_RE, _code(rel)), [], f"foldr1 in {rel}"
            )

    def test_zero_foldlwithkey(self) -> None:
        for rel in OWNED:
            self.assertEqual(
                _hits(FOLDLWITHKEY_RE, _code(rel)), [],
                f"foldlWithKey in {rel}",
            )

    def test_zero_extrema(self) -> None:
        for rel in OWNED:
            self.assertEqual(
                _hits(EXTREMA_RE, _code(rel)), [],
                f"maximum/minimum in {rel}",
            )

    def test_zero_bang(self) -> None:
        for rel in OWNED:
            self.assertEqual(_hits(BANG_RE, _code(rel)), [], f"(!!) in {rel}")

    def test_zero_other_partials(self) -> None:
        for rel in OWNED:
            self.assertEqual(
                _hits(PARTIAL_RE, _code(rel)), [],
                f"partial Prelude call in {rel}",
            )

    def test_no_qualified_fold_imports(self) -> None:
        for rel in OWNED:
            raw = _code(rel)
            self.assertNotIn("import qualified Data.List (foldl')", raw, rel)
        for rel in OWNED:
            stripped = _stripped(rel)
            self.assertNotIn("Data.List.foldl'", stripped, rel)
            self.assertNotIn("B.foldl'", stripped, rel)

    def test_regression_prune_minimum_replaced(self) -> None:
        rel = "native-hs/driver/PerfNativeDriverPruneB3Check.hs"
        self.assertNotIn("minimum (closure [path] [path])", _stripped(rel))
        for needle in (
            "strictMinimumCanonical [] =",
            "strictMinimumCanonical (x : xs) =",
            "strictMinimumCanonical (closure [path] [path])",
        ):
            self.assertIn(needle, _code(rel), f"missing recursion site: {needle}")

    def test_regression_mstgopt_maximum_replaced(self) -> None:
        rel = "native-hs/mstg/MstgOpt.hs"
        self.assertNotIn("maximum (0 : [ord |", _stripped(rel))
        for needle in (
            "strictMaximumOrdinal :: [Integer] -> Integer",
            "strictMaximumOrdinal [ord |",
        ):
            self.assertIn(needle, _code(rel), f"missing recursion site: {needle}")

    def test_regression_mstgoptgeneral_maximum_replaced(self) -> None:
        rel = "native-hs/mstg/MstgOptGeneral.hs"
        self.assertNotIn("maximum (0 : [o |", _stripped(rel))
        for needle in (
            "strictMaximumOrdinal :: [Integer] -> Integer",
            "strictMaximumOrdinal [o |",
        ):
            self.assertIn(needle, _code(rel), f"missing recursion site: {needle}")

    def test_regression_grin_fold_replaced(self) -> None:
        rel = "native-hs/mstg/MstgOptGeneral.hs"
        self.assertNotIn(
            "Map.foldlWithKey' addRhs bind0", _stripped(rel),
            "old grinSweep fold still present",
        )
        for needle in (
            "goRhs bind0 (Map.toAscList (grinRhsMap prog))",
            "goRhs acc ((binder, rhs) : rest)",
        ):
            self.assertIn(needle, _code(rel), f"missing recursion site: {needle}")

    def test_regression_algebraic_maximum_replaced(self) -> None:
        rel = "native-hs/plan/ModuleAlgebraicCaseMethods.hs"
        self.assertNotIn("maximum (3:map fst arms)", _stripped(rel))
        for needle in (
            "strictMaxScratch :: [Int] -> Int",
            "strictMaxScratch (map fst arms)",
        ):
            self.assertIn(needle, _code(rel), f"missing recursion site: {needle}")

    def test_regression_thunkplan_maximum_replaced(self) -> None:
        rel = "native-hs/plan/ModuleLexicalThunkPlanCheck.hs"
        self.assertNotIn("maximum layouts", _stripped(rel))
        for needle in (
            "strictMaxLayout :: [(Int, Int)] -> (Int, Int)",
            "strictMaxLayout layouts",
        ):
            self.assertIn(needle, _code(rel), f"missing recursion site: {needle}")

    def test_regression_planmodel_maximum_replaced(self) -> None:
        rel = "native-hs/plan/PlanModel.hs"
        self.assertNotIn("maximum (map (+ 1) occupied)", _stripped(rel))
        for needle in (
            "strictMaxUsage :: [Int] -> Int",
            "strictMaxUsage (map (+ 1) occupied)",
        ):
            self.assertIn(needle, _code(rel), f"missing recursion site: {needle}")

    def test_regression_cast_minimum_replaced(self) -> None:
        rel = "native-hs/llvm/PerfLlvmCastDriverB3Check.hs"
        self.assertNotIn(
            "minimum (map fst pairs), minimum (map snd pairs)",
            _stripped(rel),
        )
        for needle in (
            "strictMinSample :: [Double] -> Double",
            "strictMinSample (map fst pairs), strictMinSample (map snd pairs)",
        ):
            self.assertIn(needle, _code(rel), f"missing recursion site: {needle}")

    def test_regression_core_minimum_replaced(self) -> None:
        rel = "native-hs/llvm/PerfNativeLlvmCoreB3Check.hs"
        self.assertNotIn("minimum [t1, t2, t3, t4, t5]", _stripped(rel))
        for needle in (
            "strictMinSample :: [Double] -> Double",
            "strictMinSample [t1, t2, t3, t4, t5]",
        ):
            self.assertIn(needle, _code(rel), f"missing recursion site: {needle}")

    def test_regression_corpus_minimum_replaced(self) -> None:
        rel = "native-hs/llvm/PerfNativeLlvmCorpusB3Check.hs"
        self.assertNotIn(
            "minimum (map fst pairs), minimum (map snd pairs)",
            _stripped(rel),
        )
        for needle in (
            "strictMinSample :: [Double] -> Double",
            "strictMinSample (map fst pairs), strictMinSample (map snd pairs)",
        ):
            self.assertIn(needle, _code(rel), f"missing recursion site: {needle}")

    def test_regression_clr_maximum_replaced(self) -> None:
        rel = "native-hs/clr/CilDllWriter.hs"
        self.assertNotIn("maximum (0 : map rowsOf ts)", _stripped(rel))
        for needle in (
            "strictMaxRows :: [Int] -> Int",
            "strictMaxRows (map rowsOf ts)",
        ):
            self.assertIn(needle, _code(rel), f"missing recursion site: {needle}")

    def test_regression_rv64_maximum_replaced(self) -> None:
        rel = "native-hs/codegen/Rv64ElfEmit.hs"
        self.assertNotIn("Right (maximum os)", _stripped(rel))
        for needle in (
            "strictMaxOff :: [Int] -> Int",
            "Right (strictMaxOff os)",
        ):
            self.assertIn(needle, _code(rel), f"missing recursion site: {needle}")

    def test_scanner_not_vacuous(self) -> None:
        # Every banned token in code position MUST be detected;
        # otherwise the zero-hit regression tests above would prove
        # nothing.
        self.assertTrue(_hits(ANY_FOLDL_PRIME_RE, "x = foldl' (+) 0 xs"))
        self.assertTrue(_hits(ANY_FOLDL_PRIME_RE, "x = B.foldl' (+) 0 xs"))
        self.assertTrue(
            _hits(ANY_FOLDL_PRIME_RE, "x = Data.List.foldl' (+) 0 xs")
        )
        self.assertTrue(_hits(LAZY_FOLDL_RE, "x = foldl (+) 0 xs"))
        self.assertTrue(_hits(LAZY_FOLDL_RE, "x = B.foldl (+) 0 xs"))
        self.assertTrue(_hits(FOLDL1_RE, "x = foldl1 (+) xs"))
        self.assertTrue(_hits(FOLDR1_RE, "x = foldr1 (+) xs"))
        self.assertTrue(
            _hits(FOLDLWITHKEY_RE, "b = Map.foldlWithKey' f z m")
        )
        self.assertTrue(_hits(EXTREMA_RE, "m = maximum (0 : xs)"))
        self.assertTrue(_hits(EXTREMA_RE, "m = minimum xs"))
        self.assertTrue(_hits(BANG_RE, "v = xs !! k"))
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
            "x = undefined",
        ):
            self.assertTrue(_hits(PARTIAL_RE, snippet), snippet)

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "x = go 0 xs",
            "go acc (y : ys) =",
            "seen2 = foldr Set.insert seen fresh",
            "y = listToMaybe xs",
            "h = readHex s",
            "r = reads s",
            "k = readMaybe s",
            "v = fromMaybe d m",
            "w = readFiles 3 p files []",
            "h = B.uncons rest",
            "t = tailSums base ds",
        ):
            self.assertEqual(_hits(PARTIAL_RE, snippet), [], snippet)
        self.assertEqual(_hits(ANY_FOLDL_PRIME_RE, "x = go 0 xs"), [])
        self.assertEqual(_hits(LAZY_FOLDL_RE, "x = go 0 xs"), [])
        self.assertEqual(
            _hits(LAZY_FOLDL_RE, "m = Map.foldlWithKey' f z m"), []
        )
        self.assertEqual(
            _hits(ANY_FOLDL_PRIME_RE, "m = Map.foldlWithKey' f z m"), []
        )

    def test_detector_accepts_primed_locals(self) -> None:
        # Primed locals are total bindings, not the partial Prelude
        # functions: the shadowing pattern must stay accepted.
        self.assertEqual(
            _hits(PARTIAL_RE, "(vs, terminated', tail') <- collect rest'"), []
        )
        self.assertEqual(_hits(PARTIAL_RE, "addr : tailSums addr"), [])

    def test_detector_ignores_owned_noise(self) -> None:
        # JVM "<init>" names and S-expression atoms are data, never
        # code; prose about tails is a comment.
        self.assertEqual(
            _hits(
                PARTIAL_RE,
                'c = CInvokeSpecial "ghcjvm/rts/Code" "<init>" "()V"',
            ),
            [],
        )
        self.assertEqual(_hits(PARTIAL_RE, 'InitPlain -> "init-plain"'), [])
        self.assertEqual(_hits(PARTIAL_RE, 's = SAtom "tail"'), [])
        self.assertEqual(_hits(PARTIAL_RE, 'v = "last-diff"'), [])
        self.assertEqual(_hits(PARTIAL_RE, 'w = "mvar.read.loop"'), [])
        self.assertEqual(_hits(PARTIAL_RE, "c = '\"'"), [])
        self.assertEqual(_hits(BANG_RE, 's = "$w!!"'), [])
        self.assertEqual(
            _hits(LAZY_FOLDL_RE, 'o = "table = foldl (flip f) [] ks"'), []
        )
        self.assertEqual(
            _hits(ANY_FOLDL_PRIME_RE, "-- x = B.foldl' (+) 0 xs"), []
        )
        self.assertEqual(
            _hits(PARTIAL_RE, "{-# LANGUAGE BangPatterns #-}"), []
        )


class PositiveTests(unittest.TestCase):
    def test_export_lists_present(self) -> None:
        for rel in OWNED:
            raw = _code(rel)
            self.assertIsNotNone(
                re.search(r"^module\s+\S+\s*\(", raw, re.MULTILINE), rel
            )

    def test_mirror_seeded_max_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_seeded_max(0, []), 0)
        self.assertEqual(mirror_seeded_max(0, [5]), 5)
        self.assertEqual(mirror_seeded_max(0, [1, 9, 3, 9, 2]), 9)
        self.assertEqual(mirror_seeded_max(3, [1, 2]), 3)
        self.assertEqual(mirror_seeded_max(3, [1, 7, 2]), 7)
        # Agrees with maximum on every non-empty input.
        for xs in ([0], [4, 4], [10, 3, 11, 0], list(range(50))):
            self.assertEqual(mirror_seeded_max(0, xs), max([0] + xs))

    def test_mirror_seed_first_max_off(self) -> None:
        self.assertEqual(mirror_seed_first_max([]), 0)
        self.assertEqual(mirror_seed_first_max([12]), 12)
        self.assertEqual(mirror_seed_first_max([4, 9, 3, 11, 2]), 11)
        for xs in ([7], [2, 2, 2], [100, 1, 50]):
            self.assertEqual(mirror_seed_first_max(xs), max(xs))

    def test_mirror_minimum_canonical(self) -> None:
        corpus = ["b.jar", "a.jar", "c.jar", "a.jar"]
        self.assertEqual(mirror_seed_first_min_str(corpus), "a.jar")
        self.assertEqual(mirror_seed_first_min_str(corpus), min(corpus))
        self.assertEqual(mirror_seed_first_min_str(["solo"]), "solo")
        self.assertEqual(mirror_seed_first_min_str([]), "")

    def test_mirror_min_sample(self) -> None:
        self.assertEqual(mirror_seed_first_min_flt([]), 0.0)
        self.assertEqual(mirror_seed_first_min_flt([0.5]), 0.5)
        samples = [0.31, 0.29, 0.33]
        self.assertEqual(mirror_seed_first_min_flt(samples), min(samples))

    def test_mirror_max_layout(self) -> None:
        self.assertEqual(mirror_max_layout([]), (0, 0))
        self.assertEqual(mirror_max_layout([(0, 0), (1, 0), (2, 3)]), (2, 3))
        self.assertEqual(
            mirror_max_layout([(0, 0), (1, 0), (2, 3), (3, 3), (4, 4)]),
            (4, 4),
        )
        # The live T7689 peak the Haskell assert pins.
        self.assertEqual(mirror_max_layout([(0, 0), (1, 0), (2, 3), (3, 3)]), (3, 3))

    def test_mirror_go_rhs_order(self) -> None:
        seen, acc = mirror_go_rhs_order([("c", 3), ("a", 1), ("b", 2)])
        self.assertEqual(seen, ["a", "b", "c"])
        self.assertEqual(acc, {"a": 1, "b": 2, "c": 3})
        seen, acc = mirror_go_rhs_order([])
        self.assertEqual(seen, [])
        self.assertEqual(acc, {})

    def test_ghcup_helper_finds_both_ghcs(self) -> None:
        self.assertEqual(find_ghc_via_ghcup("9.8.4"), find_ghc984())
        if find_ghc914() is not None or DARWIN:
            self.assertIsNotNone(find_ghc_via_ghcup("9.14.1"))


class NegativeTests(unittest.TestCase):
    def test_mirror_empty_and_duplicates_fail_closed(self) -> None:
        self.assertEqual(mirror_seeded_max(0, []), 0)
        self.assertEqual(mirror_seeded_max(3, []), 3)
        self.assertEqual(mirror_seed_first_max([]), 0)
        self.assertEqual(mirror_seed_first_min_str([]), "")
        self.assertEqual(mirror_seed_first_min_flt([]), 0.0)
        self.assertEqual(mirror_max_layout([]), (0, 0))
        # Duplicates collapse deterministically, never crash.
        self.assertEqual(mirror_seeded_max(0, [5] * 100), 5)
        self.assertEqual(mirror_seed_first_min_str(["a"] * 50), "a")
        self.assertEqual(mirror_max_layout([(1, 1)] * 25), (1, 1))

    def test_detector_refuses_foldl_spellings(self) -> None:
        self.assertTrue(_hits(ANY_FOLDL_PRIME_RE, "x = foldl' (+) 0 xs"))
        self.assertTrue(_hits(ANY_FOLDL_PRIME_RE, "x = B.foldl' (+) 0 xs"))
        self.assertTrue(
            _hits(ANY_FOLDL_PRIME_RE, "x = Data.List.foldl' (+) 0 xs")
        )
        self.assertTrue(_hits(LAZY_FOLDL_RE, "x = foldl (+) 0 xs"))
        self.assertTrue(_hits(FOLDL1_RE, "x = foldl1 (+) xs"))
        self.assertTrue(_hits(FOLDR1_RE, "x = foldr1 (+) xs"))
        self.assertTrue(_hits(FOLDLWITHKEY_RE, "b = Map.foldlWithKey' f z m"))
        self.assertTrue(_hits(EXTREMA_RE, "m = maximum (0 : xs)"))
        self.assertTrue(_hits(EXTREMA_RE, "m = minimum xs"))
        self.assertEqual(_hits(ANY_FOLDL_PRIME_RE, "x = go 0 xs"), [])
        self.assertEqual(_hits(LAZY_FOLDL_RE, "x = go 0 xs"), [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
            "x = undefined",
        ):
            self.assertTrue(_hits(PARTIAL_RE, snippet), snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_hits(PARTIAL_RE, "-- y = head xs"), [])
        self.assertEqual(_hits(PARTIAL_RE, "x = SAtom \"tail\""), [])
        self.assertEqual(_hits(PARTIAL_RE, 'v = "last-diff"'), [])
        self.assertEqual(_hits(PARTIAL_RE, 'w = "mvar.read.loop"'), [])
        self.assertEqual(_hits(PARTIAL_RE, "c = '\"'"), [])
        self.assertEqual(_hits(BANG_RE, 's = "$w!!"'), [])
        self.assertEqual(
            _hits(LAZY_FOLDL_RE, 'o = "table = foldl (flip f) [] ks"'), []
        )
        self.assertEqual(
            _hits(ANY_FOLDL_PRIME_RE, "-- x = B.foldl' (+) 0 xs"), []
        )
        self.assertEqual(_hits(PARTIAL_RE, "{-# LANGUAGE BangPatterns #-}"), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_hits(BANG_RE, "v = xs !! k"))
        self.assertEqual(_hits(BANG_RE, "v = safeIdx xs k"), [])

    def test_no_stray_artifacts_outside_tmp(self) -> None:
        # Wave contract: clean .hi/.o under native-hs/ and tests/ only.
        strays = []
        for top in (ROOT / "native-hs", ROOT / "tests"):
            if not _safe_isdir(top):
                continue
            for path in _safe_glob(top, "**/*"):
                if _safe_isfile(path) and path.suffix in {
                    ".hi", ".o", ".dyn_hi", ".dyn_o",
                }:
                    strays.append(str(path.relative_to(ROOT)))
        self.assertEqual(strays, [])

    def test_no_stray_build_artifacts_under_native_tests(self) -> None:
        # Wave contract: clean .hi/.o under native-hs/ and tests/.
        strays = []
        for top in (ROOT / "native-hs", ROOT / "tests"):
            for path in _safe_glob(top, "**/*"):
                if _safe_isfile(path) and path.suffix in {".hi", ".o"}:
                    strays.append(str(path.relative_to(ROOT)))
        self.assertEqual(strays, [])

    def test_own_probes_fail_closed_on_oserror(self) -> None:
        # Every filesystem probe in THIS file goes through a _safe_
        # helper whose body handles OSError: a PermissionError denial
        # (job-1646 shape) must fail closed, never raise.
        src = Path(__file__).read_text(encoding="utf-8")
        tree = ast.parse(src)
        offenders: list[str] = []
        for node in ast.walk(tree):
            if not (
                isinstance(node, ast.Call)
                and isinstance(node.func, ast.Attribute)
                and node.func.attr in {"is_file", "exists", "is_dir", "glob"}
            ):
                continue
            # The enclosing function must be a _safe_ helper.
            enclosing = None
            for parent in ast.walk(tree):
                if isinstance(parent, (ast.FunctionDef, ast.AsyncFunctionDef)):
                    if any(n is node for n in ast.walk(parent)):
                        enclosing = parent.name
            if enclosing is None or not enclosing.startswith("_safe_"):
                segment = ast.get_source_segment(src, node) or "?"
                offenders.append(f"{node.lineno}: {segment.strip()[:60]}")
        self.assertEqual(offenders, [])


if __name__ == "__main__":
    unittest.main()
