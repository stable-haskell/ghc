#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: WasmGC batch-1 totality (w250-02).

Defect (INV-QUAL-004): four WasmGC modules threaded partial folds
through total code paths -- ``WasmGcArraySimd.canonVecTableB11``,
``WasmGcCallbackTable.canonSigsB11``,
``WasmGcClosureLayout.layoutCensusB3`` and
``WasmGcJsFfiAst.parsePlaceholderIndex`` each used ``foldl'`` /
``List.foldl'`` (lazy-accumulator partial-style left folds, one
``Prelude hiding (foldl')`` shim per module on GHC >= 9.10) instead of
total pattern-matched strict tail recursion (``go !acc ...``).

Fix: each fold becomes an explicit strict ``go`` with ``BangPatterns``
(``{-# LANGUAGE BangPatterns #-}`` added where missing), ``[]`` /
``(x : rest)`` pattern matches only, no ``head`` / ``tail`` /
``fromJust`` / ``!!`` / ``read`` / ``undefined`` anywhere, and the
``Data.List (foldl')`` / ``Prelude hiding`` imports are deleted.
``WasmGcClosureLayout`` keeps ``import Data.List (sort)``,
``WasmGcCallbackTable`` keeps ``sortOn``, ``WasmGcJsFfiAst`` keeps
``(nub, sort)``; behaviour is byte-identical.

Triad (INV-QUAL-007), self-contained Haskell probe over the pure
slices (no benchmark emitters, INV-TEST-004 scope discipline):

* regression: the source scan finds zero ``foldl`` / partial tokens
  in non-comment, non-string code (fails on the pre-fix sources);
  the probe pins B11/reference agreement on the exact previously
  folded inputs plus exact decimal values;
* positive (+): empty / singleton / duplicate / large-boundary valid
  inputs agree across both projections, ``maxBound :: Int``
  parses, leading zeros parse;
* negative (-): ``$0``, empty, non-digit and past-``Int``-range
  placeholder runs fail closed with distinct errors, bare ``$``
  fails, and every negative leg terminates (no hang, no crash).

Failing-first evidence: against the pre-fix sources the source scan
reports ``foldl'`` in non-comment code in all four modules; after the
fix the scan is clean, the probe builds ``-Wall -Werror`` clean under
the mandated strict flags on both GHCs, and every leg passes.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

OWNED = [
    "native-hs/wasmgc/MstgToWasmGc.hs",
    "native-hs/wasmgc/PerfNativeWasmgcRemB3Check.hs",
    "native-hs/wasmgc/PerfWasmgcEmitB3Check.hs",
    "native-hs/wasmgc/PerfWasmgcHostFfiB3Check.hs",
    "native-hs/wasmgc/WasmGcArraySimd.hs",
    "native-hs/wasmgc/WasmGcBenchCorpus.hs",
    "native-hs/wasmgc/WasmGcCallbackTable.hs",
    "native-hs/wasmgc/WasmGcCanonicalE2eCheck.hs",
    "native-hs/wasmgc/WasmGcClosureLayout.hs",
    "native-hs/wasmgc/WasmGcClosureSliceCheck.hs",
    "native-hs/wasmgc/WasmGcHeapCheck.hs",
    "native-hs/wasmgc/WasmGcHeapLowering.hs",
    "native-hs/wasmgc/WasmGcJsFfiAst.hs",
    "native-hs/wasmgc/WasmGcJsFfiCheck.hs",
    "native-hs/wasmgc/WasmGcJsStringBuiltins.hs",
    "native-hs/wasmgc/WasmGcLiveBenchCorpus.hs",
]

STRICT_FLAGS = [
    "-O1", "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists",
]

# Real GHCs on this host. Darwin requires both; elsewhere 9.14.1 may
# be absent (clean skip).
GHC_984 = shutil.which("ghc-9.8.4")
GHC_9141 = shutil.which("ghc-9.14.1")

PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w250-02 probe: WasmGC batch-1 totality triad over the pure slices.
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Word (Word8)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

import WasmGcArraySimd
  ( SimdVec (..)
  , SimdWidth (..)
  , VecArith (..)
  , canonVecTable
  , canonVecTableB11
  )
import WasmGcCallbackTable
  ( CbSig (..)
  , CbVal (..)
  , canonSigs
  , canonSigsB11
  )
import WasmGcClosureLayout
  ( ClosureDesc (..)
  , ClosureKind (..)
  , ClosureLayout (..)
  , closureKindCounts
  , fieldHistogram
  , layoutCensusB3
  )
import WasmGcJsFfiAst
  ( PlaceholderIndexError (..)
  , parsePlaceholderIndex
  , parsePlaceholders
  )

-- ---------------------------------------------------------------------------
-- Harness
-- ---------------------------------------------------------------------------

report :: IORef Int -> IORef Int -> String -> Bool -> IO ()
report passRef failRef name ok =
  if ok
    then do
      modifyIORef' passRef (1 +)
      putStrLn ("PASS " ++ name)
    else do
      modifyIORef' failRef (1 +)
      putStrLn ("FAIL " ++ name)

-- ---------------------------------------------------------------------------
-- Fixtures
-- ---------------------------------------------------------------------------

sigA :: CbSig
sigA = CbSig [CbI32] [CbI64]

sigB :: CbSig
sigB = CbSig [CbI64, CbI32] [CbI32]

vecA :: SimdVec
vecA = VecOp VAdd W32x4

vecB :: SimdVec
vecB = VecSplat W64x2

vecC :: SimdVec
vecC = VecShuffle ([0 .. 15] :: [Word8])

mkLayout :: [ClosureDesc] -> ClosureLayout
mkLayout ds = ClosureLayout 1 2 ds 0 0 0 []

descFun :: Int -> ClosureDesc
descFun n = ClosureDesc (fromIntegral n) CK_Fun 0 []

descCon :: Int -> Int -> ClosureDesc
descCon n f = ClosureDesc (fromIntegral n) CK_Con f []

descThunk :: Int -> ClosureDesc
descThunk n = ClosureDesc (fromIntegral n) CK_Thunk 2 []

-- ---------------------------------------------------------------------------
-- Main
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  passRef <- newIORef (0 :: Int)
  failRef <- newIORef (0 :: Int)
  let rep = report passRef failRef

  -- -- regression: B11/total projections agree with the references ----
  rep "regression/vec-b11-agrees"
    (canonVecTableB11 [vecA, vecB, vecA, vecC, vecB]
      == canonVecTable [vecA, vecB, vecA, vecC, vecB])
  rep "regression/sigs-b11-agrees"
    (canonSigsB11 [sigA, sigB, sigA, sigA, sigB]
      == canonSigs [sigA, sigB, sigA, sigA, sigB])
  let lay = mkLayout [descFun 0, descCon 1 2, descCon 2 3, descThunk 3, descFun 4]
  rep "regression/census-b3-agrees"
    (layoutCensusB3 lay == (closureKindCounts lay, fieldHistogram lay))
  rep "regression/decimal-123"
    (parsePlaceholderIndex "123" == Right 123)
  rep "regression/decimal-1"
    (parsePlaceholderIndex "1" == Right 1)

  -- -- positive (+): valid boundary inputs ---------------------------
  rep "positive/empty-agree"
    (canonVecTableB11 [] == canonVecTable []
      && canonSigsB11 [] == canonSigs []
      && layoutCensusB3 (mkLayout [])
        == (closureKindCounts (mkLayout []), fieldHistogram (mkLayout [])))
  rep "positive/singleton-dup-agree"
    (canonVecTableB11 [vecA, vecA] == canonVecTable [vecA, vecA]
      && canonSigsB11 [sigA, sigA] == canonSigs [sigA, sigA])
  let bigVecs = take 1000 (cycle [vecA, vecB, vecC])
      bigSigs = take 1000 (cycle [sigA, sigB])
  rep "positive/thousand-agree"
    (canonVecTableB11 bigVecs == canonVecTable bigVecs
      && canonSigsB11 bigSigs == canonSigs bigSigs)
  rep "positive/maxbound-parses"
    (parsePlaceholderIndex (show (maxBound :: Int))
      == Right (maxBound :: Int))
  rep "positive/leading-zeros"
    (parsePlaceholderIndex "007" == Right 7)
  rep "positive/placeholders-multi"
    (parsePlaceholders "f($1, $2)" == Right [1, 2])

  -- -- negative (-): fail closed, terminate --------------------------
  rep "negative/zero-refused"
    (parsePlaceholderIndex "0" == Left PlaceholderIndexZero)
  rep "negative/empty-malformed"
    (parsePlaceholderIndex "" == Left PlaceholderIndexMalformed)
  rep "negative/nondigit-malformed"
    (parsePlaceholderIndex "12a" == Left PlaceholderIndexMalformed)
  rep "negative/huge-refused"
    (parsePlaceholderIndex (replicate 30 '9')
      == Left PlaceholderIndexHuge)
  rep "negative/bare-dollar-refused"
    (case parsePlaceholders "f($)" of
      Left _ -> True
      Right _ -> False)
  rep "negative/dollar-zero-refused"
    (case parsePlaceholders "f($0)" of
      Left _ -> True
      Right _ -> False)
  rep "negative/dollar-huge-refused"
    (case parsePlaceholders ("f($" ++ replicate 30 '9' ++ ")") of
      Left _ -> True
      Right _ -> False)

  npass <- readIORef passRef
  nfail <- readIORef failRef
  putStrLn ("SUMMARY pass=" ++ show npass ++ " fail=" ++ show nfail)
  if nfail == 0 then exitSuccess else exitFailure
"""

REGRESSION_LINES = [
    "PASS regression/vec-b11-agrees",
    "PASS regression/sigs-b11-agrees",
    "PASS regression/census-b3-agrees",
    "PASS regression/decimal-123",
    "PASS regression/decimal-1",
]

POSITIVE_LINES = [
    "PASS positive/empty-agree",
    "PASS positive/singleton-dup-agree",
    "PASS positive/thousand-agree",
    "PASS positive/maxbound-parses",
    "PASS positive/leading-zeros",
    "PASS positive/placeholders-multi",
]

NEGATIVE_LINES = [
    "PASS negative/zero-refused",
    "PASS negative/empty-malformed",
    "PASS negative/nondigit-malformed",
    "PASS negative/huge-refused",
    "PASS negative/bare-dollar-refused",
    "PASS negative/dollar-zero-refused",
    "PASS negative/dollar-huge-refused",
]

# Identifier tokens banned from non-comment, non-string code. ``foldl``
# covers ``foldl'`` textually but the regex lists both spellings so the
# refusal message names the exact offender.
PARTIAL_RE = re.compile(
    r"(?<![A-Za-z0-9_'])(foldl'|foldl|head|tail|init|last|fromJust|undefined|read)"
    r"(?![A-Za-z0-9_'])|!!"
)


def _code_part(line: str) -> str:
    """Strip string literals and ``--`` comments (approximate)."""
    out: list[str] = []
    i = 0
    n = len(line)
    in_str = False
    while i < n:
        c = line[i]
        if in_str:
            if c == "\\":
                i += 2
                continue
            if c == '"':
                in_str = False
                out.append(" ")
                i += 1
                continue
            i += 1
            continue
        if c == '"':
            in_str = True
            out.append(" ")
            i += 1
            continue
        if c == "-" and i + 1 < n and line[i + 1] == "-":
            break
        out.append(c)
        i += 1
    return "".join(out)


def _partial_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, line in enumerate(path.read_text(encoding="utf-8").splitlines(), 1):
        stripped = line.strip()
        if stripped.startswith("--") or stripped.startswith("{-#"):
            continue
        code = _code_part(line)
        m = PARTIAL_RE.search(code)
        if m:
            hits.append(f"{path.name}:{lineno}: {m.group(0)}: {line.strip()[:160]}")
    return hits


def _strict_build(ghc: str, tmp: Path, tag: str) -> subprocess.CompletedProcess[str]:
    src = tmp / f"MbW250Probe{tag}.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmp / f"obj{tag}"
    objdir.mkdir(exist_ok=True)
    binary = tmp / f"probe{tag}"
    return subprocess.run(
        [ghc, "--make"] + STRICT_FLAGS + [
            "-hide-all-packages",
            "-package", "base", "-package", "bytestring",
            "-package", "containers",
            "-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg",
            str(src), "-outputdir", str(objdir), "-o", str(binary),
        ],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )


def _strict_check(ghc: str, target: Path, tmp: Path) -> subprocess.CompletedProcess[str]:
    objdir = tmp / f"chk-{target.stem}-{Path(ghc).name}"
    objdir.mkdir(parents=True, exist_ok=True)
    return subprocess.run(
        [ghc, "--make", "-fno-code"] + STRICT_FLAGS + [
            "-hide-all-packages",
            "-package", "base", "-package", "bytestring",
            "-package", "containers", "-package", "array",
            "-package", "mtl", "-package", "transformers",
            "-package", "filepath", "-package", "directory",
            "-package", "process", "-package", "time",
            "-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg",
            "-inative-hs/codegen", "-inative-hs/frontend-tools",
            str(target), "-outputdir", str(objdir),
        ],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )


class MbW250Batch1TotalityTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if GHC_984 is None and GHC_9141 is None:
            raise unittest.SkipTest("no GHC available (ghc-9.8.4/ghc-9.14.1)")
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        cls.builds: dict[str, subprocess.CompletedProcess[str]] = {}
        cls.runs: dict[str, subprocess.CompletedProcess[str]] = {}
        for tag, ghc in (("98", GHC_984), ("914", GHC_9141)):
            if ghc is None:
                continue
            build = _strict_build(ghc, tmp, tag)
            cls.builds[tag] = build
            if build.returncode == 0:
                binary = tmp / f"probe{tag}"
                cls.runs[tag] = subprocess.run(
                    [str(binary)], capture_output=True, text=True,
                    timeout=300, cwd=str(ROOT),
                )

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- regression ---------------------------------------------------

    def test_no_partials_in_owned_code(self) -> None:
        """Zero fold/partial tokens in non-comment, non-string code."""
        hits: list[str] = []
        for rel in OWNED:
            hits.extend(_partial_hits(ROOT / rel))
        self.assertEqual(hits, [], msg="partial tokens remain:\n" + "\n".join(hits))

    def test_explicit_export_lists(self) -> None:
        missing = []
        for rel in OWNED:
            lines = (ROOT / rel).read_text(encoding="utf-8").splitlines()
            found = False
            for i, line in enumerate(lines):
                if re.match(r"^module\s+\S+", line):
                    window = " ".join(lines[i:i + 3])
                    if "(" in window:
                        found = True
                    break
            if not found:
                missing.append(rel)
        self.assertEqual(missing, [], msg=f"missing export lists: {missing}")

    def test_strict_clean_both_ghcs(self) -> None:
        import platform

        required = {"98": GHC_984, "914": GHC_9141}
        if platform.system() != "Darwin" and GHC_9141 is None:
            required.pop("914", None)
        else:
            for tag, ghc in required.items():
                self.assertIsNotNone(ghc, msg=f"ghc tag {tag} required but absent")
        tmp = Path(self.tmpdir.name) / "strict"
        tmp.mkdir(exist_ok=True)
        for tag, ghc in required.items():
            assert ghc is not None
            for rel in OWNED:
                with self.subTest(ghc=tag, target=rel):
                    run = _strict_check(ghc, Path(rel), tmp)
                    self.assertEqual(
                        run.returncode, 0,
                        msg=f"{rel} not strict-clean on {ghc}:\n"
                        f"{run.stderr[-4000:]}")

    def test_probe_builds_strict_clean(self) -> None:
        for tag, build in self.builds.items():
            with self.subTest(ghc=tag):
                self.assertEqual(
                    build.returncode, 0,
                    msg=f"probe build failed on {tag}:\n{build.stderr[-4000:]}")

    def test_regression_legs(self) -> None:
        self.assertTrue(self.runs, "no green probe build to run")
        for tag, run in self.runs.items():
            self.assertEqual(run.returncode, 0, msg=f"probe {tag} failed:\n{run.stdout[-4000:]}")
            for line in REGRESSION_LINES:
                with self.subTest(ghc=tag, line=line):
                    self.assertIn(line, run.stdout)

    # -- positive (+) --------------------------------------------------

    def test_positive_legs(self) -> None:
        for tag, run in self.runs.items():
            for line in POSITIVE_LINES:
                with self.subTest(ghc=tag, line=line):
                    self.assertIn(line, run.stdout)

    # -- negative (-) --------------------------------------------------

    def test_negative_legs(self) -> None:
        for tag, run in self.runs.items():
            for line in NEGATIVE_LINES:
                with self.subTest(ghc=tag, line=line):
                    self.assertIn(line, run.stdout)


if __name__ == "__main__":
    unittest.main(verbosity=2)
