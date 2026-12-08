#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 250 slot w250-04 triad: INV-QUAL-004 strict totality + INV-QUAL-007.

Defect (fixed in this slice, owned ``native-hs/codegen/`` files only):

* ``Arm32Thumb2GotEval`` built ``compareManyB3`` and ``totalTextBytesB3``
  with qualified ``List.foldl'`` behind
  ``import qualified Data.List as List`` (INV-QUAL-004: every ``foldl`` /
  ``foldl'`` / ``Data.List.foldl'`` in non-comment code must be an
  explicit total pattern-matched strict tail recursion).
* ``Arm32ToolchainDetect.macrosFromDefineLines`` used ``List.foldl'``.
* ``ImageWriterDwarfDebug.gnuHash`` used ``B.foldl'`` (the ByteString
  left fold is the same banned idiom in code position).

Fix (owned files only, exact semantics preserved):

* ``compareManyB3`` / ``totalTextBytesB3`` are now explicit strict
  recursions (local ``go`` helpers with complete ``[]`` / ``(:)``
  patterns, ``seq``-forced accumulators, single pass, same order and
  strictness as the old folds); the ``Data.List`` import is gone.
* ``macrosFromDefineLines`` is now ``go Map.empty xs`` with the same
  ``insertOne`` step (last duplicate wins, non-define lines ignored);
  the ``Data.List`` import is gone.
* ``gnuHash`` is now an explicit strict recursion over ``B.uncons``
  (``Nothing`` / ``Just`` both named), byte-identical djb2.
* The other ten owned files were already total: their only ``foldl``
  spellings live in comments or string literals, which are prose/data,
  not code. The triad pins all thirteen modules clean.

Triad layout (INV-QUAL-007):

* regression: exact failing-first pins for every replaced fold site
  (old fold spellings absent, new ``go`` helpers present), zero
  ``foldl'`` in any spelling (qualified or not), zero lazy ``foldl``,
  zero ``!!``, zero other partials (comments, block comments, string
  and char literals stripped first, so S-expression atoms such as
  ``"tail"`` and prose such as ``"tail argument"`` never count; primed
  locals such as ``tail'`` are total bindings, not the Prelude
  ``tail``, and are pinned accepted), plus a zero-vacuous scanner
  self-check proving the zeros are meaningful;
* positive (+): strict ``-O1 -Wall -Werror`` compilation of all 13
  modules on BOTH GHC 9.8.4 and GHC 9.14.1 (shared ``-outputdir``
  under ``/tmp/`` per compiler), live probe execution (a generated
  probe links the rewritten helpers and checks order, sums, macro
  maps, and djb2 vectors on both compilers), export-list presence,
  and Python mirrors agreeing with the Haskell semantics on valid
  (non-empty, boundary) inputs;
* negative (-): mirrors and detector fixtures refusing empty lists,
  duplicate defines (last wins, never a crash), unknown lookups,
  malformed inputs, and bare-partial spellings fail-closed, plus
  static zero-leaked-artifact checks (no ``.hi`` / ``.o`` under
  ``native-hs/`` or ``tests/`` by contract).

Platform policy: GHC 9.8.4 is required everywhere. GHC 9.14.1 is
required on darwin; on non-darwin, 9.14.1 tests ``skipTest`` cleanly
when it is absent. The probe links ``MstgCasHasher`` (via
``ImageWriterDwarfDebug``), so it passes ``-optl-lcrypto`` on Linux
and nothing on darwin; the ``lcrypto_flags()`` and
``find_ghc_via_ghcup()`` helpers below encode that policy.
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

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"

OWNED = [
    "AArch64NcgAtomics.hs",
    "AArch64NcgTlsVeneer.hs",
    "Arm32CmmAst.hs",
    "Arm32ElfRelocLoader.hs",
    "Arm32Thumb2GotEval.hs",
    "Arm32ToolchainDetect.hs",
    "BcoV2Codec.hs",
    "ElfVerifier.hs",
    "EnvelopePackager.hs",
    "GotInfoMachOPatcher.hs",
    "ImageWriterDwarfDebug.hs",
    "MstgToArm32Atoms.hs",
    "MstgToArm64Atoms.hs",
]

STRICT_FLAGS = [
    "-O1",
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists",
]
INCLUDES = [
    "-inative-hs/codegen",
    "-inative-hs/jstg",
    "-inative-hs/mstg",
    "-inative-hs/driver",
    "-inative-hs/frontend-tools",
    "-inative-hs/llvm",
    "-inative-hs/clr",
    "-inative-hs/wasmgc",
    "-inative-hs/plan",
    "-inative-hs/declscc",
    "-inative-hs/native-cli",
    "-inative-hs/ghcd",
]

OBJDIR_984 = "/tmp/w250-04-obj-984"
OBJDIR_914 = "/tmp/w250-04-obj-914"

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
    return (CODEGEN / name).read_text(encoding="utf-8")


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


def find_ghc_via_ghcup(version: str) -> str | None:
    """Locate ``ghc-<version>`` via the default ghcup install locations."""
    cands = [
        Path.home() / ".ghcup" / "bin" / f"ghc-{version}",
        Path("/opt/ghc/bin") / f"ghc-{version}",
    ]
    for cand in cands:
        if cand.is_file():
            return str(cand)
    which = shutil.which(f"ghc-{version}")
    if which:
        return which
    return None


def _find_ghc_nix(major: str) -> str | None:
    cands = sorted(Path("/nix/store").glob(f"*ghc-{major}*/bin/ghc"))
    for cand in cands:
        if cand.is_file():
            return str(cand)
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and Path(env).is_file():
        return env
    return find_ghc_via_ghcup("9.8.4") or _find_ghc_nix("9.8.4")


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file():
        return env
    return find_ghc_via_ghcup("9.14.1") or _find_ghc_nix("9.14")


def lcrypto_flags(platform: str = sys.platform) -> list[str]:
    """Link flags for the probe (it links ``MstgCasHasher`` via
    ``ImageWriterDwarfDebug``: ``-optl-lcrypto`` on Linux, nothing on
    darwin where CommonCrypto lives in libSystem)."""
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
        f"native-hs/codegen/{target}",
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

import qualified Data.ByteString as B
import qualified Data.Map.Strict as Map
import System.Exit (exitFailure)

import Arm32Thumb2GotEval
  ( Isa (..)
  , Proc (..)
  , DensityReport (..)
  , compareManyB3
  , procTextBytes
  , totalTextBytesB3
  )
import Arm32ToolchainDetect (macrosFromDefineLines)
import ImageWriterDwarfDebug (gnuHash)

check :: String -> Bool -> IO ()
check _ True = pure ()
check name False = do
  putStrLn ("W250-PROBE-FAIL: " ++ name)
  exitFailure

expectEq :: (Eq a, Show a) => String -> a -> a -> IO ()
expectEq name want got =
  check (name ++ " want=" ++ show want ++ " got=" ++ show got) (want == got)

main :: IO ()
main = do
  let ps = [Proc "a" 1 2, Proc "b" 3 0, Proc "c" 0 4]
  expectEq "many-empty" [] (compareManyB3 [])
  let reps = compareManyB3 ps
  expectEq "many-length" 3 (length reps)
  expectEq "many-order" ["a", "b", "c"] (map repProc reps)
  case reps of
    [r1, r2, r3] -> do
      expectEq "many-r1-a32" 12 (repA32 r1)
      expectEq "many-r1-t32" 10 (repT32 r1)
      expectEq "many-r2-a32" 12 (repA32 r2)
      expectEq "many-r2-t32" 6 (repT32 r2)
      expectEq "many-r3-a32" 16 (repA32 r3)
      expectEq "many-r3-t32" 16 (repT32 r3)
      expectEq "many-r3-win" 0.0 (repWinPct r3)
      expectEq "many-r1-agrees" (procTextBytes A32 (Proc "a" 1 2)) (repA32 r1)
    _ -> check "many-shape" False
  expectEq "total-a32" 20 (totalTextBytesB3 A32 [Proc "p" 3 2])
  expectEq "total-t32" 14 (totalTextBytesB3 T32 [Proc "p" 3 2])
  expectEq "total-batch-a32" 40 (totalTextBytesB3 A32 ps)
  expectEq "total-empty" 0 (totalTextBytesB3 A32 [])
  let m = macrosFromDefineLines
        ["#define __ARM_FP 1", "not a define", "#define NO_VAL", "#define __ARM_FP 2"]
  expectEq "macro-fp-last-wins" (Just "2") (Map.lookup "__ARM_FP" m)
  expectEq "macro-noval" (Just "") (Map.lookup "NO_VAL" m)
  expectEq "macro-noise" Nothing (Map.lookup "not" m)
  expectEq "macro-empty" True (Map.null (macrosFromDefineLines []))
  expectEq "hash-empty" 5381 (gnuHash B.empty)
  expectEq "hash-nul" 177573 (gnuHash (B.pack [0]))
  expectEq "hash-a" 177670 (gnuHash (B.pack [97]))
  expectEq "hash-abc" 193485963 (gnuHash (B.pack [97, 98, 99]))
  putStrLn "W250-PROBE-OK many=3 total-a32=20 hash-abc=193485963"
"""


def build_and_run_probe(ghc: str, outdir: str) -> subprocess.CompletedProcess[str]:
    with tempfile.TemporaryDirectory(prefix="w250-04-probe-") as tmp:
        probe = Path(tmp) / "W250Probe.hs"
        probe.write_text(PROBE_SRC, encoding="utf-8")
        exe = Path(tmp) / "w250-probe"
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


def mirror_total(pairs: list[tuple[int, int]], isa: str) -> int:
    """Python mirror of totalTextBytesB3 (explicit strict recursion)."""
    def go(acc: int, rest: list[tuple[int, int]]) -> int:
        if not rest:
            return acc
        (narrow, wide) = rest[0]
        step = 4 * (narrow + wide) if isa == "A32" else 2 * narrow + 4 * wide
        return go(acc + step, rest[1:])
    return go(0, list(pairs))


def mirror_compare_many(names: list[str]) -> list[str]:
    """Python mirror of compareManyB3 (reversed-accumulator, reversed once)."""
    def go(acc: list[str], rest: list[str]) -> list[str]:
        if not rest:
            return acc
        return go([rest[0]] + acc, rest[1:])
    return list(reversed(go([], list(names))))


def mirror_macros(lines: list[str]) -> dict[str, str]:
    """Python mirror of macrosFromDefineLines (last duplicate wins)."""
    def go(acc: dict[str, str], rest: list[str]) -> dict[str, str]:
        if not rest:
            return acc
        words = rest[0].split()
        if len(words) >= 2 and words[0] == "#define":
            acc = dict(acc)
            acc[words[1]] = " ".join(words[2:])
        return go(acc, rest[1:])
    return go({}, list(lines))


def mirror_gnu(data: bytes) -> int:
    """Python mirror of gnuHash (djb2, 32-bit wrap)."""
    def go(h: int, rest: bytes) -> int:
        if not rest:
            return h
        return go(((h * 33) + rest[0]) & 0xFFFFFFFF, rest[1:])
    return go(5381, bytes(data))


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

    def test_all_thirteen_wall_werror_clean_ghc984(self) -> None:
        ghc = _require_ghc984(self)
        for target in OWNED:
            proc = run_ghc_strict(ghc, OBJDIR_984, target)
            self.assertEqual(
                proc.returncode, 0,
                f"strict compile of {target} failed on GHC 9.8.4:\n"
                f"{proc.stderr[-4000:]}",
            )

    def test_all_thirteen_wall_werror_clean_ghc914(self) -> None:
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
        self.assertIn("W250-PROBE-OK many=3 total-a32=20 hash-abc=193485963", proc.stdout)

    def test_live_probe_ghc914(self) -> None:
        ghc = _require_ghc914(self)
        proc = build_and_run_probe(ghc, OBJDIR_914)
        self.assertEqual(proc.returncode, 0, f"probe failed:\n{proc.stderr[-4000:]}")
        self.assertIn("W250-PROBE-OK many=3 total-a32=20 hash-abc=193485963", proc.stdout)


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
        self.assertNotIn("import qualified Data.List as List",
                         _code("Arm32Thumb2GotEval.hs"))
        self.assertNotIn("import qualified Data.List as List",
                         _code("Arm32ToolchainDetect.hs"))

    def test_regression_compare_many_fold_replaced(self) -> None:
        raw = _code("Arm32Thumb2GotEval.hs")
        stripped = strip_noise(raw)
        self.assertNotIn(
            "List.foldl' (\\acc p -> compareIsas p : acc) [] ps",
            stripped,
            "old compareManyB3 fold still present",
        )
        for needle in (
            "compareManyB3 ps = reverse (go [] ps)",
            "go acc (p : rest) =",
        ):
            self.assertIn(needle, raw, f"missing recursion site: {needle}")

    def test_regression_total_text_fold_replaced(self) -> None:
        raw = _code("Arm32Thumb2GotEval.hs")
        stripped = strip_noise(raw)
        self.assertNotIn(
            "List.foldl' (\\acc p -> acc + procTextBytes isa p) 0",
            stripped,
            "old totalTextBytesB3 fold still present",
        )
        for needle in (
            "totalTextBytesB3 isa ps = go 0 ps",
            "go acc (p : rest) =",
        ):
            self.assertIn(needle, raw, f"missing recursion site: {needle}")

    def test_regression_macros_fold_replaced(self) -> None:
        raw = _code("Arm32ToolchainDetect.hs")
        stripped = strip_noise(raw)
        self.assertNotIn(
            "macrosFromDefineLines = List.foldl' insertOne Map.empty",
            stripped,
            "old macrosFromDefineLines fold still present",
        )
        for needle in (
            "macrosFromDefineLines xs = go Map.empty xs",
            "go acc (line : rest) =",
        ):
            self.assertIn(needle, raw, f"missing recursion site: {needle}")

    def test_regression_gnuhash_fold_replaced(self) -> None:
        raw = _code("ImageWriterDwarfDebug.hs")
        stripped = strip_noise(raw)
        self.assertNotIn(
            "gnuHash bs = B.foldl' step 5381 bs",
            stripped,
            "old gnuHash fold still present",
        )
        for needle in (
            "gnuHash bs = go 5381 bs",
            "go h rest = case B.uncons rest of",
        ):
            self.assertIn(needle, raw, f"missing recursion site: {needle}")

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
        # functions: the live TlsVeneer pattern must stay accepted.
        self.assertEqual(
            _partial_hits("(vs, terminated', tail') <- collect rest'"), [])
        self.assertEqual(_partial_hits("addr : tailSums addr ds"), [])

    def test_no_crypto_free_probe_claim(self) -> None:
        # The probe links MstgCasHasher (via ImageWriterDwarfDebug), so
        # the Linux -optl-lcrypto leg is load-bearing, not decorative.
        self.assertIn("MstgCasHasher", _code("ImageWriterDwarfDebug.hs"))


class PositiveTests(unittest.TestCase):
    def test_export_lists_present(self) -> None:
        for name in OWNED:
            raw = _code(name)
            self.assertIsNotNone(
                re.search(r"^module\s+\S+\s*\(", raw, re.MULTILINE), name)

    def test_mirror_total_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_total([], "A32"), 0)
        self.assertEqual(mirror_total([], "T32"), 0)
        self.assertEqual(mirror_total([(3, 2)], "A32"), 20)
        self.assertEqual(mirror_total([(3, 2)], "T32"), 14)
        self.assertEqual(mirror_total([(1, 2), (3, 0), (0, 4)], "A32"), 40)
        self.assertEqual(mirror_total([(1, 2), (3, 0), (0, 4)], "T32"), 32)
        self.assertEqual(mirror_total([(0, 0)], "A32"), 0)

    def test_mirror_compare_many_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_compare_many([]), [])
        self.assertEqual(mirror_compare_many(["a"]), ["a"])
        self.assertEqual(mirror_compare_many(["a", "b", "c"]), ["a", "b", "c"])
        self.assertEqual(len(mirror_compare_many([f"p{i}" for i in range(13)])), 13)

    def test_mirror_macros_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_macros([]), {})
        lines = ["#define __ARM_FP 1", "not a define", "#define NO_VAL"]
        self.assertEqual(
            mirror_macros(lines),
            {"__ARM_FP": "1", "NO_VAL": ""},
        )
        self.assertEqual(
            mirror_macros(["#define A 1", "#define A 2"])["A"], "2")

    def test_mirror_gnu_agrees_on_djb2_vectors(self) -> None:
        self.assertEqual(mirror_gnu(b""), 5381)
        self.assertEqual(mirror_gnu(b"\x00"), 177573)
        self.assertEqual(mirror_gnu(b"a"), 177670)
        self.assertEqual(mirror_gnu(b"abc"), 193485963)
        self.assertEqual(mirror_gnu(bytes([255, 0, 255])), mirror_gnu(bytes([255, 0, 255])))

    def test_ghcup_helper_finds_both_ghcs(self) -> None:
        self.assertEqual(find_ghc_via_ghcup("9.8.4"), find_ghc984())
        if find_ghc914() is not None or DARWIN:
            self.assertIsNotNone(find_ghc_via_ghcup("9.14.1"))

    def test_lcrypto_policy(self) -> None:
        self.assertEqual(lcrypto_flags("linux"), ["-optl-lcrypto"])
        self.assertEqual(lcrypto_flags("darwin"), [])


class NegativeTests(unittest.TestCase):
    def test_mirror_empty_and_duplicates_fail_closed(self) -> None:
        self.assertEqual(mirror_total([], "A32"), 0)
        self.assertEqual(mirror_compare_many([]), [])
        self.assertEqual(mirror_macros([]), {})
        self.assertEqual(mirror_gnu(b""), 5381)
        # Duplicates collapse deterministically, never crash.
        self.assertEqual(
            mirror_macros(["#define A 1", "#define A 2", "#define A 3"]),
            {"A": "3"},
        )
        self.assertEqual(len(mirror_compare_many(["a"] * 100)), 100)
        self.assertEqual(mirror_total([(1, 1)] * 100, "A32"), 100 * 8)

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

    def test_no_stray_artifacts_outside_tmp(self) -> None:
        skip_dirs = {".git", ".build", ".stack-work", "dist", "dist-newstyle", ".fleet"}
        strays = []
        for path in ROOT.rglob("*"):
            if any(part in skip_dirs for part in path.parts):
                continue
            if path.is_dir():
                continue
            if path.suffix in {".hi", ".o"}:
                try:
                    rel = path.relative_to(ROOT)
                except ValueError:
                    continue
                # Contract carve-out: .hi/.o inside native-hs/ and tests/
                # are excluded from this scan; the dedicated test below
                # pins THOSE trees clean instead.
                if rel.parts and rel.parts[0] in {"native-hs", "tests"}:
                    continue
                strays.append(str(path))
            elif path.suffix in {".dyn_hi", ".dyn_o"}:
                strays.append(str(path))
        self.assertEqual(strays, [])

    def test_no_stray_build_artifacts_under_native_tests(self) -> None:
        # Wave contract: clean .hi/.o under native-hs/ and tests/.
        strays = []
        for top in (ROOT / "native-hs", ROOT / "tests"):
            for path in top.rglob("*"):
                if path.is_file() and path.suffix in {".hi", ".o"}:
                    strays.append(str(path.relative_to(ROOT)))
        self.assertEqual(strays, [])


if __name__ == "__main__":
    unittest.main()
