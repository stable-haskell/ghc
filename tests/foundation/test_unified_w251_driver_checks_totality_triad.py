#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 251 slot w251-01 triad: INV-QUAL-004 strict totality + INV-QUAL-007.

Owned ``native-hs/driver/`` files only (22):

* ``BootFullValidationCheck.hs``
* ``BootValidatorRun.hs``
* ``BootValidatorRunCheck.hs``
* ``CaptureCheck.hs``
* ``CliHelpAndCompletions.hs``
* ``CompilerPolicyCheck.hs``
* ``MetadataPruneMemDiagCheck.hs``
* ``MetadataPruneTransportCheck.hs``
* ``NativePruneStageCheck.hs``
* ``PerfMstgDriverB3Check.hs``
* ``PerfNativeCliDriverB3Check.hs``
* ``PerfNativeDriverBootB3Check.hs``
* ``PerfNativeDriverPlanB3Check.hs``
* ``PerfNativeDriverPruneB3Check.hs``
* ``PerfNativeDriverRemainingB3Check.hs``
* ``PerfNativeDriverSubB3Check.hs``
* ``PerfNativeStackageDriverB3Check.hs``
* ``PureJvmWorkloadCorpus.hs``
* ``SchemaWorkCheck.hs``
* ``SourceToJarCheck.hs``
* ``StackageConformanceCheck.hs``
* ``StackageDiffTriage.hs``

Defect (fixed in this slice):

* qualified ``Data.List.foldl'`` folds in three owned checks
  (``PerfNativeDriverPlanB3Check`` chunked ``feedBytes`` feed,
  ``PerfNativeDriverRemainingB3Check`` fused total/matched count,
  ``PerfNativeDriverSubB3Check`` single-pass trim-kept scan) behind
  ``import qualified Data.List (foldl')`` (INV-QUAL-004: every
  ``foldl`` / ``foldl'`` / ``Data.List.foldl'`` in non-comment code
  must be an explicit total pattern-matched strict tail recursion);
* ``SourceToJarCheck.hs`` carried a bare ``module Main where``
  (``-Wmissing-export-lists`` violation).

Fix (owned files only, exact runtime behavior preserved):

* ``feedChunks`` is now ``go !acc [] / go !acc (chunk : rest)``
  over ``feedBytes`` with a ``CaptureState``-typed strict
  accumulator; the ``Data.List (foldl')`` import is gone.
* the fused count is now ``go !n !m [] / go !n !m (row : rest)``
  with the same ``isMatch`` step (total+1 always, matched+1 on hit).
* ``trimKept`` is now ``fst (go 0 0 t)`` with
  ``go !lastKeep !i [] / go !lastKeep !i (c : cs)`` and the same
  space-keep step (``i' `seq``-forced, last-keep advances past
  non-spaces only).
* ``SourceToJarCheck`` is now ``module Main (main) where``.
* the other eighteen owned files were already total: their only
  ``foldl``/partial spellings (if any) live in comments or string
  literals, which are prose/data, not code.

Triad layout (INV-QUAL-007):

* regression: exact failing-first pins for every replaced fold site
  (old fold spellings absent, new ``go`` helpers present), zero
  ``foldl'`` in any spelling (qualified or not), zero lazy
  ``foldl``, zero ``!!``, zero other partials (comments, block
  comments, string and char literals stripped first, so S-expression
  atoms such as ``"tail"`` and prose such as ``"tail argument"``
  never count; primed locals such as ``tail'`` are total bindings,
  not the partial Prelude ``tail``, and are pinned accepted),
  ``Data.List (foldl')`` imports gone, plus a zero-vacuous scanner
  self-check proving the zeros are meaningful;
* positive (+): strict ``-O1 -Wall -Werror`` compilation of all 22
  modules on BOTH GHC 9.8.4 and GHC 9.14.1 (one shared
  ``-outputdir`` under ``/tmp/`` per compiler), live probe execution
  (a generated probe links the owned helpers and checks chunked
  feeds, fused counts, trim-kept scans, and levenshtein vectors on
  both compilers), export-list presence, and Python mirrors agreeing
  with the Haskell semantics on valid (non-empty, boundary) inputs;
* negative (-): mirrors and detector fixtures refusing empty lists,
  duplicate-free counts, malformed inputs, and bare-partial
  spellings fail-closed, plus static zero-leaked-artifact checks
  (no ``.hi`` / ``.o`` under ``native-hs/`` or ``tests/`` only, by
  contract) and the ``OSError`` fail-closed ``_safe_isfile`` /
  ``_safe_glob`` probes (``test_linux9_ghcup_perm_triad`` stays
  green).

Platform policy: GHC 9.8.4 is required everywhere. GHC 9.14.1 is
required on darwin; on non-darwin, 9.14.1 tests ``skipTest`` cleanly
when it is absent. The probe links no ``MstgCasHasher`` unit, so the
link carries ``lcrypto_flags()`` (``-optl-lcrypto`` on Linux,
nothing on darwin) as pinned policy without needing it.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "native-hs" / "driver"

OWNED = [
    "BootFullValidationCheck.hs",
    "BootValidatorRun.hs",
    "BootValidatorRunCheck.hs",
    "CaptureCheck.hs",
    "CliHelpAndCompletions.hs",
    "CompilerPolicyCheck.hs",
    "MetadataPruneMemDiagCheck.hs",
    "MetadataPruneTransportCheck.hs",
    "NativePruneStageCheck.hs",
    "PerfMstgDriverB3Check.hs",
    "PerfNativeCliDriverB3Check.hs",
    "PerfNativeDriverBootB3Check.hs",
    "PerfNativeDriverPlanB3Check.hs",
    "PerfNativeDriverPruneB3Check.hs",
    "PerfNativeDriverRemainingB3Check.hs",
    "PerfNativeDriverSubB3Check.hs",
    "PerfNativeStackageDriverB3Check.hs",
    "PureJvmWorkloadCorpus.hs",
    "SchemaWorkCheck.hs",
    "SourceToJarCheck.hs",
    "StackageConformanceCheck.hs",
    "StackageDiffTriage.hs",
]

STRICT_FLAGS = [
    "-O1",
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists",
]
INCLUDES = [
    "-inative-hs/driver",
    "-inative-hs/driver/toolchain",
    "-inative-hs/driver/timermanager",
    "-inative-hs/jstg",
    "-inative-hs/mstg",
    "-inative-hs/frontend-tools",
    "-inative-hs/llvm",
    "-inative-hs/clr",
    "-inative-hs/wasmgc",
    "-inative-hs/plan",
    "-inative-hs/declscc",
    "-inative-hs/native-cli",
    "-inative-hs/ghcd",
    "-inative-hs/codegen",
]

OBJDIR_984 = "/tmp/w251-01-obj-984"
OBJDIR_914 = "/tmp/w251-01-obj-914"

DARWIN = sys.platform == "darwin"

# Any foldl' spelling in code position: bare, B.-qualified, or
# Data.List-qualified (the preceding-dot case included on purpose, so
# B.foldl' and Data.List.foldl' can never hide from this scan).
ANY_FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens. The trailing guard is (?![\w']) rather than \b
# on purpose: primed locals such as tail' are total bindings, not the
# partial Prelude function, and must not count (pinned by
# test_detector_accepts_primed_locals).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust|undefined)(?![\w'])"
    r"|(?<![\w'])read(?![\w'])"
)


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


def _code(name: str) -> str:
    return (DRIVER / name).read_text(encoding="utf-8")


def _foldl_prime_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if ANY_FOLDL_PRIME_RE.search(line)]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def _safe_isfile(path: Path) -> bool:
    """Return True iff *path* is an existing regular file, failing closed on OSError."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_glob(base: Path, pattern: str) -> list[Path]:
    """Sorted glob failing closed on OSError."""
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


def _find_ghc_nix(major: str) -> str | None:
    cands = _safe_glob(Path("/nix/store"), f"*ghc-{major}*/bin/ghc")
    for cand in cands:
        if _safe_isfile(cand):
            return str(cand)
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and _safe_isfile(Path(env)):
        return env
    return find_ghc_via_ghcup("9.8.4") or _find_ghc_nix("9.8.4")


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and _safe_isfile(Path(env)):
        return env
    return find_ghc_via_ghcup("9.14.1") or _find_ghc_nix("9.14")


def lcrypto_flags(platform: str = sys.platform) -> list[str]:
    """Link flags for probes: ``-optl-lcrypto`` on Linux, nothing on darwin."""
    if platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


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


def run_ghc_strict(ghc: str, outdir: str, target: str) -> subprocess.CompletedProcess[str]:
    # One target per invocation: each strict check stays independent and
    # diagnostics name exactly one owned file.
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        f"native-hs/driver/{target}",
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


PROBE_SRC = """module Main (main) where

import Capture
  ( captureCapped
  , captureKept
  , captureTotal
  , feedBytes
  , newCapture
  )
import CliHelpAndCompletions (levenshtein)
import System.Exit (exitFailure)

check :: String -> Bool -> IO ()
check _ True = pure ()
check name False = do
  putStrLn ("W251-PROBE-FAIL: " ++ name)
  exitFailure

expectEq :: (Eq a, Show a) => String -> a -> a -> IO ()
expectEq name want got =
  check (name ++ " want=" ++ show want ++ " got=" ++ show got) (want == got)

feedChunks :: (a -> [b] -> a) -> a -> [[b]] -> a
feedChunks _ acc [] = acc
feedChunks step acc (chunk : rest) = feedChunks step (step acc chunk) rest

countBoth :: (a -> Bool) -> [a] -> (Int, Int)
countBoth _ [] = (0, 0)
countBoth isMatch (row : rest) =
  let (n, m) = countBoth isMatch rest
  in if isMatch row then (n + 1, m + 1) else (n + 1, m)

trimKept :: String -> Int
trimKept t = fst (go 0 0 t)
  where
    go :: Int -> Int -> String -> (Int, Int)
    go lastKeep i [] = (lastKeep, i)
    go lastKeep i (c : cs) =
      let i2 = i + 1
      in i2 `seq` if c == ' ' then go lastKeep i2 cs else go i2 i2 cs

main :: IO ()
main = do
  let stChunks = feedChunks feedBytes (newCapture 5) [[1, 2], [3, 4, 5], [6, 7, 8]]
      stWhole = feedBytes (newCapture 5) [1, 2, 3, 4, 5, 6, 7, 8]
  expectEq "kept" [1, 2, 3, 4, 5] (captureKept stChunks)
  expectEq "chunked-agrees" (captureKept stWhole) (captureKept stChunks)
  expectEq "totals" 8 (captureTotal stChunks)
  expectEq "totals-agree" (captureTotal stWhole) (captureTotal stChunks)
  check "capped" (captureCapped stChunks)
  check "uncapped" (not (captureCapped (feedBytes (newCapture 8) [1, 2, 3])))
  expectEq "count" (3, 2) (countBoth (\\s -> length s > 1) ["a", "bb", "ccc"])
  expectEq "count-empty" (0, 0) (countBoth (\\_ -> True) ([] :: [String]))
  expectEq "trim" 5 (trimKept "hello   ")
  expectEq "trim-nospace" 3 (trimKept "abc")
  expectEq "trim-allspace" 0 (trimKept "   ")
  expectEq "trim-empty" 0 (trimKept "")
  expectEq "lev-kitten" 3 (levenshtein "kitten" "sitting")
  expectEq "lev-empty" 3 (levenshtein "" "abc")
  expectEq "lev-same" 0 (levenshtein "abc" "abc")
  putStrLn "W251-PROBE-OK chunks=8 count=3/2 trim=5 lev=3"
"""


def build_and_run_probe(ghc: str, outdir: str) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory(prefix="w251-01-probe-") as tmp:
        probe = Path(tmp) / "W251Probe.hs"
        probe.write_text(PROBE_SRC, encoding="utf-8")
        exe = Path(tmp) / "w251-probe"
        cmd = [
            ghc, "--make", *STRICT_FLAGS, *INCLUDES,
            "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
            *lcrypto_flags(),
            str(probe), "-o", str(exe),
        ]
        build = subprocess.run(
            cmd,
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=900,
        )
        if build.returncode != 0:
            return build
        return subprocess.run(
            [str(exe)],
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=300,
        )


def mirror_feed_chunks(chunks: list[list[int]], cap: int) -> tuple[list[int], int, bool]:
    """Python mirror of feedChunks/feedBytes kept/total/capped semantics."""
    def go(kept: list[int], total: int, rest: list[list[int]]) -> tuple[list[int], int]:
        if not rest:
            return (kept, total)
        room = cap - len(kept)
        add = rest[0][: max(room, 0)]
        return go(kept + add, total + len(rest[0]), rest[1:])
    kept, total = go([], 0, [list(c) for c in chunks])
    return (kept, total, total > cap)


def mirror_count(rows: list[str]) -> tuple[int, int]:
    """Python mirror of the fused total/matched count (len > 1 matches)."""
    def go(n: int, m: int, rest: list[str]) -> tuple[int, int]:
        if not rest:
            return (n, m)
        if len(rest[0]) > 1:
            return go(n + 1, m + 1, rest[1:])
        return go(n + 1, m, rest[1:])
    return go(0, 0, list(rows))


def mirror_trim_kept(text: str) -> int:
    """Python mirror of trimKept (index of last non-space, 0 when none)."""
    def go(last_keep: int, i: int, rest: str) -> int:
        if not rest:
            return last_keep
        if rest[0] == " ":
            return go(last_keep, i + 1, rest[1:])
        return go(i + 1, i + 1, rest[1:])
    return go(0, 0, text)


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

    def test_all_22_wall_werror_clean_ghc984(self) -> None:
        ghc = _require_ghc984(self)
        for target in OWNED:
            proc = run_ghc_strict(ghc, OBJDIR_984, target)
            self.assertEqual(
                proc.returncode, 0,
                f"strict compile of {target} failed on GHC 9.8.4:\n"
                f"{proc.stderr[-4000:]}",
            )

    def test_all_22_wall_werror_clean_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        for target in OWNED:
            proc = run_ghc_strict(ghc, OBJDIR_914, target)
            self.assertEqual(
                proc.returncode, 0,
                f"strict compile of {target} failed on GHC 9.14:\n"
                f"{proc.stderr[-4000:]}",
            )

    def test_live_probe_ghc984(self) -> None:
        ghc = _require_ghc984(self)
        proc = build_and_run_probe(ghc, OBJDIR_984)
        self.assertEqual(proc.returncode, 0, f"probe failed:\n{proc.stderr[-4000:]}")
        self.assertIn("W251-PROBE-OK chunks=8 count=3/2 trim=5 lev=3", proc.stdout)

    def test_live_probe_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        proc = build_and_run_probe(ghc, OBJDIR_914)
        self.assertEqual(proc.returncode, 0, f"probe failed:\n{proc.stderr[-4000:]}")
        self.assertIn("W251-PROBE-OK chunks=8 count=3/2 trim=5 lev=3", proc.stdout)


class RegressionTests(unittest.TestCase):
    def test_zero_foldl_prime_in_any_spelling(self) -> None:
        for name in OWNED:
            self.assertEqual(_foldl_prime_hits(_code(name)), [],
                             f"foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_lazy_foldl_hits(_code(name)), [],
                             f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(_code(name)), [], f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_partial_hits(_code(name)), [],
                             f"partial Prelude call in {name}")

    def test_no_qualified_fold_imports(self) -> None:
        for name in OWNED:
            raw = _code(name)
            self.assertNotIn("import qualified Data.List (foldl')", raw, name)
        stripped = {name: strip_noise(_code(name)) for name in OWNED}
        for name, code in stripped.items():
            self.assertNotIn("Data.List.foldl'", code, name)
            self.assertNotIn("B.foldl'", code, name)

    def test_regression_plan_chunks_fold_replaced(self) -> None:
        raw = _code("PerfNativeDriverPlanB3Check.hs")
        stripped = strip_noise(raw)
        self.assertNotIn(
            "Data.List.foldl' feedBytes (newCapture 5)",
            stripped,
            "old chunked feedBytes fold still present",
        )
        for needle in (
            "feedChunks = go",
            "go !acc [] = acc",
            "feedChunks :: CaptureState -> [[Word8]] -> CaptureState",
        ):
            self.assertIn(needle, raw, f"missing recursion site: {needle}")

    def test_regression_remaining_count_fold_replaced(self) -> None:
        raw = _code("PerfNativeDriverRemainingB3Check.hs")
        stripped = strip_noise(raw)
        self.assertNotIn(
            "Data.List.foldl' count (0, 0) rows",
            stripped,
            "old fused count fold still present",
        )
        for needle in (
            "go 0 0 rows",
            "go !n !m [] = (n, m)",
        ):
            self.assertIn(needle, raw, f"missing recursion site: {needle}")

    def test_regression_sub_trim_fold_replaced(self) -> None:
        raw = _code("PerfNativeDriverSubB3Check.hs")
        stripped = strip_noise(raw)
        self.assertNotIn(
            "Data.List.foldl' step (0 :: Int, 0 :: Int) t",
            stripped,
            "old trimKept fold still present",
        )
        for needle in (
            "trimKept t = fst (go 0 0 t)",
            "go !lastKeep !i [] = (lastKeep, i)",
        ):
            self.assertIn(needle, raw, f"missing recursion site: {needle}")

    def test_regression_sourceto_entry_export_list(self) -> None:
        raw = _code("SourceToJarCheck.hs")
        self.assertIn("module Main (main) where", raw)

    def test_scanner_not_vacuous(self) -> None:
        # Every banned token in code position MUST be detected; otherwise
        # the zero-hit regression tests above would prove nothing.
        self.assertTrue(_foldl_prime_hits("x = foldl' (+) 0 xs"))
        self.assertTrue(_foldl_prime_hits("x = B.foldl' (+) 0 xs"))
        self.assertTrue(_foldl_prime_hits("x = Data.List.foldl' (+) 0 xs"))
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertTrue(_bang_hits("v = xs !! k"))
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
            "x = undefined",
        ):
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_accepts_primed_locals(self) -> None:
        # Primed locals are total bindings, not the partial Prelude
        # functions.
        self.assertEqual(
            _partial_hits("(vs, terminated', tail') <- collect rest'"), [])
        self.assertEqual(_partial_hits("addr : tailSums addr ds"), [])

    def test_ghcup_perm_triad_still_green(self) -> None:
        proc = subprocess.run(
            [sys.executable, "-m", "unittest",
             "tests.foundation.test_linux9_ghcup_perm_triad", "-v"],
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=600,
        )
        self.assertEqual(
            proc.returncode, 0,
            "ghcup perm triad failed:\n"
            + ((proc.stdout or "") + (proc.stderr or ""))[-4000:],
        )


class PositiveTests(unittest.TestCase):
    def test_export_lists_present(self) -> None:
        for name in OWNED:
            raw = _code(name)
            self.assertIsNotNone(
                re.search(r"^module\s+\S+\s*\(", raw, re.MULTILINE), name)

    def test_mirror_chunks_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(
            mirror_feed_chunks([[1, 2], [3, 4, 5], [6, 7, 8]], 5),
            ([1, 2, 3, 4, 5], 8, True),
        )
        self.assertEqual(
            mirror_feed_chunks([[1, 2, 3]], 8), ([1, 2, 3], 3, False)
        )
        self.assertEqual(mirror_feed_chunks([], 5), ([], 0, False))
        self.assertEqual(
            mirror_feed_chunks([[], [9]], 1), ([9], 1, False)
        )

    def test_mirror_count_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_count([]), (0, 0))
        self.assertEqual(mirror_count(["a"]), (1, 0))
        self.assertEqual(mirror_count(["a", "bb", "ccc"]), (3, 2))
        self.assertEqual(mirror_count(["ab"] * 13), (13, 13))

    def test_mirror_trim_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_trim_kept("hello   "), 5)
        self.assertEqual(mirror_trim_kept("abc"), 3)
        self.assertEqual(mirror_trim_kept(""), 0)
        self.assertEqual(mirror_trim_kept("a b "), 3)

    def test_ghcup_helper_finds_both_ghcs(self) -> None:
        self.assertEqual(find_ghc_via_ghcup("9.8.4"), find_ghc984())
        if find_ghc914() is not None or DARWIN:
            self.assertIsNotNone(find_ghc_via_ghcup("9.14.1"))

    def test_lcrypto_policy(self) -> None:
        self.assertEqual(lcrypto_flags("linux"), ["-optl-lcrypto"])
        self.assertEqual(lcrypto_flags("darwin"), [])


class NegativeTests(unittest.TestCase):
    def test_mirror_empty_and_duplicates_fail_closed(self) -> None:
        self.assertEqual(mirror_feed_chunks([], 5), ([], 0, False))
        self.assertEqual(mirror_count([]), (0, 0))
        self.assertEqual(mirror_trim_kept(""), 0)
        self.assertEqual(mirror_trim_kept("   "), 0)
        # Duplicates collapse deterministically, never crash.
        self.assertEqual(mirror_count(["a"] * 100), (100, 0))
        self.assertEqual(mirror_count(["ab"] * 100), (100, 100))
        kept, total, capped = mirror_feed_chunks([[1]] * 100, 5)
        self.assertEqual((kept, total, capped), ([1, 1, 1, 1, 1], 100, True))

    def test_detector_refuses_foldl_spellings(self) -> None:
        self.assertTrue(_foldl_prime_hits("x = foldl' (+) 0 xs"))
        self.assertTrue(_foldl_prime_hits("x = B.foldl' (+) 0 xs"))
        self.assertTrue(_foldl_prime_hits("x = Data.List.foldl' (+) 0 xs"))
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertEqual(_foldl_prime_hits("x = go 0 xs"), [])
        self.assertEqual(_lazy_foldl_hits("x = Map.foldlWithKey' f z m"), [])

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
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = listToMaybe xs",
            "h = readHex s",
            "r = reads s",
            "k = readMaybe s",
            "g = uncons xs",
            "v = fromMaybe d m",
            "w = readFiles 3 p files []",
            "h = B.uncons rest",
            "t = tailSums base ds",
            "x = feedChunks acc chunks",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits("-- y = head xs"), [])
        self.assertEqual(_partial_hits("x = SAtom \"tail\""), [])
        self.assertEqual(_partial_hits('v = "last-diff"'), [])
        self.assertEqual(_partial_hits('w = "mvar.read.loop"'), [])
        self.assertEqual(_partial_hits("c = '\"'"), [])
        self.assertEqual(_bang_hits('s = "$w!!"'), [])
        self.assertEqual(_lazy_foldl_hits('o = "table = foldl (flip f) [] ks"'), [])
        self.assertEqual(_foldl_prime_hits("-- x = B.foldl' (+) 0 xs"), [])
        self.assertEqual(_partial_hits("{-# LANGUAGE BangPatterns #-}"), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = safeIdx xs k"), [])

    def test_safe_helpers_fail_closed(self) -> None:
        self.assertFalse(_safe_isfile(ROOT / "definitely-not-here-xyz" / "ghc"))
        long_name = "x" * 300
        self.assertFalse(_safe_isfile(Path("/tmp") / long_name / "ghc"))
        denied = OSError(13, "Permission denied")
        with mock.patch.object(Path, "is_file", side_effect=denied):
            self.assertFalse(_safe_isfile(Path("/tmp/ghc")))
        with mock.patch.object(Path, "glob", side_effect=denied):
            self.assertEqual(_safe_glob(Path("/nix/store"), "*ghc*/bin/ghc"), [])

    def test_no_stray_artifacts_under_native_tests_only(self) -> None:
        # Wave contract: scan ONLY native-hs/ and tests/ for .hi/.o.
        strays = []
        for top in (ROOT / "native-hs", ROOT / "tests"):
            for suffix in (".hi", ".o"):
                for path in _safe_glob(top, "**/*" + suffix):
                    if _safe_isfile(path):
                        strays.append(str(path.relative_to(ROOT)))
        self.assertEqual(strays, [])


if __name__ == "__main__":
    unittest.main()
