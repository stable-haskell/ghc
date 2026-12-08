#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: `w207` CLR foldl'/total-indexing hardening.

Across the ten owned `native-hs/clr` corpus/verifier/oracle modules:

* every code-level bare `foldl'` becomes `Data.List.foldl'` behind
  `import qualified Data.List (foldl')` (GHC 9.8.4 + 9.14 clean);
* every partial `(!!)` becomes a total `indexList` lookup that fails
  closed (`CilSimOracle.fibRef` negative index, `OSwitch` out-of-range
  selector fallthrough, `PeCliVerifier.decodeCoded` bad-tag refusal);
* no other partial Prelude calls (`head`/`tail`/`init`/`last`/
  `fromJust`/`read`) remain in code (strings/comments stripped first).

This triad pins:

* regression: the exact new shapes (qualified folds, `indexList`,
  `Note [Total List Indexing]`, preserved bad-tag diagnostic) plus a
  strict `-Wall -Werror` build of all ten modules with tempdir
  `-outputdir` and zero `.hi`/`.o` under `native-hs/`;
* positive: oracle reference values, switch-hit dispatch, a real tier
  kernel evaluate, corpus/NoFib/dispatch lookups, valid-DLL verify;
* negative: fail-closed refusal of empty/truncated/magic-corrupt/
  header-corrupt PE bytes, unknown kernels, and missing lookups.

No `make` target is used: the strict build is driven directly so the
exact warning flags are asserted here.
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
CLR = ROOT / "native-hs" / "clr"

OWNED = [
    "ClrLiveBenchCorpus.hs",
    "ClrLiveKernelsTier1.hs",
    "ClrLiveKernelsTier2.hs",
    "ClrLiveKernelsTier2b.hs",
    "ClrLiveKernelsTier3.hs",
    "ClrLiveKernelsTier4.hs",
    "ClrLiveNofibCorpus.hs",
    "ClrLiveNofibKernels.hs",
    "CilSimOracle.hs",
    "PeCliVerifier.hs",
]

# Modules whose Haskell code performs a strict fold: they must carry
# the qualified import and spell every use qualified.
FOLD_MODULES = [
    "ClrLiveKernelsTier1.hs",
    "ClrLiveKernelsTier2.hs",
    "ClrLiveKernelsTier3.hs",
    "ClrLiveKernelsTier4.hs",
    "ClrLiveNofibCorpus.hs",
    "ClrLiveNofibKernels.hs",
    "CilSimOracle.hs",
]

# Modules with no code-level fold: `foldl'` must be absent from code.
NOFOLD_MODULES = [
    "ClrLiveBenchCorpus.hs",
    "ClrLiveKernelsTier2b.hs",
    "PeCliVerifier.hs",
]

PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
    r"|\s!!\s"
)


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def find_ghc() -> str:
    """Pinned GHC if present, else any matching nix store GHC, else PATH."""
    env = os.environ.get("PINNED_GHC", "")
    if env and Path(env).is_file():
        return env
    default = (
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc"
    )
    if Path(default).is_file():
        return default
    store = Path("/nix/store")
    if store.is_dir():
        cands = sorted(store.glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
        for cand in cands:
            if cand.is_file():
                return str(cand)
    return "ghc"


NIX_GHC = find_ghc()

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]
INCLUDES = [
    "-inative-hs/codegen",
    "-inative-hs/clr",
    "-inative-hs/mstg",
    "-inative-hs/jstg",
]

# Every probe case the Haskell driver must report PASS for.
EXPECTED = [
    # -- regression: exact new total shapes -----------------------
    "r-fib20",
    "r-switch-fallthrough",
    "r-nofib-count",
    "r-nofib-index",
    "r-corpus-count",
    "r-dispatch-index",
    "r-pe-valid",
    # -- positive: oracle/verifier/kernel behavior -----------------
    "p-oracle-values",
    "p-switch-hit",
    "p-assemblies-verify",
    "p-corpus-lookup",
    "p-nofib-lookup",
    "p-tier-names-distinct",
    "p-pe-eval",
    # -- negative: fail-closed refusals -----------------------------
    "n-pe-empty",
    "n-pe-truncated",
    "n-pe-magic",
    "n-pe-corrupt",
    "n-oracle-unknown",
    "n-lookup-missing",
]


def run(
    cmd: list[str], env: dict[str, str], timeout: int
) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=timeout,
    )


def base_env() -> dict[str, str]:
    env = dict(os.environ)
    ghc_dir = str(Path(NIX_GHC).parent)
    if Path(ghc_dir).is_dir():
        env["PATH"] = ghc_dir + ":" + env.get("PATH", "")
    return env


PROBE = r"""module Main (main) where

import Data.Either (isLeft)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, nub)
import qualified Data.ByteString as BS
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

import CilAst
  ( CilAssembly
  , CilInstr (..)
  , CilMethod
  , CilType (..)
  , CilTypeDef (..)
  , Label (..)
  , rtObject
  )
import CilDllWriter (writeDll)
import CilSimOracle
  ( OracleValue (..)
  , dispatchIndexB3
  , evalMethod
  , expectedResults
  , lookupDispatchB3
  , methodKeyB3
  )
import ClrLiveBenchCorpus
  ( LiveCell (..)
  , allLiveCells
  , liveCellCount
  , liveCellCountB10
  , liveCellIds
  , liveCellIdsB10
  , lookupLiveCellB10
  )
import ClrLiveKernelCommon
  ( RealKernel (..)
  , mkTimedAssembly
  , runSite
  , staticMethod
  , writeI64Site
  )
import ClrLiveKernelsTier1 (tier1Kernels)
import ClrLiveKernelsTier2 (tier2Kernels)
import ClrLiveKernelsTier2b (tier2bKernels)
import ClrLiveKernelsTier3 (tier3Kernels)
import ClrLiveKernelsTier4 (tier4Kernels)
import ClrLiveNofibCorpus
  ( LiveProgram (..)
  , allPrograms
  , lookupProgramB3
  , memberProgramB3
  , programCountB3
  )
import ClrLiveNofibKernels (lookupNofibB3, nofibKernels)
import PeCliVerifier (verifyDll)

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W207 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
    ++ take 160 detail)

expectEq
  :: (Eq a, Show a)
  => IORef Int -> String -> a -> a -> IO ()
expectEq ref name want got
  | want == got = report ref name True (show got)
  | otherwise =
      report ref name False ("want " ++ show want ++ " got " ++ show got)

expectLeft :: IORef Int -> String -> Either String a -> IO ()
expectLeft ref name got = case got of
  Left err -> report ref name True (take 120 err)
  Right _ -> report ref name False "want Left, got Right"

expectLeftSub
  :: IORef Int -> String -> String -> Either String a -> IO ()
expectLeftSub ref name sub got = case got of
  Left err
    | sub `isInfixOf` err -> report ref name True err
    | otherwise ->
        report ref name False ("missing " ++ show sub ++ " in: " ++ err)
  Right _ -> report ref name False "want Left, got Right"

-- | Tiny switch fixture: @Switch(x)@ is 10/20 on selectors 0/1 and
-- 99 otherwise (out-of-range selectors fall through, never throw).
switchMethod :: CilMethod
switchMethod = staticMethod "Switch" TInt32 [("x", TInt32)] []
  [ ILdArg 0
  , ISwitch [Label "c0", Label "c1"]
  , ILdcI4 99, IRet
  , ILabel (Label "c0"), ILdcI4 10, IRet
  , ILabel (Label "c1"), ILdcI4 20, IRet
  ]

runMethod :: CilMethod
runMethod = staticMethod "Run" TInt64 [] [] [ILdcI8 0, IRet]

printOracleMethod :: CilMethod
printOracleMethod =
  staticMethod "PrintOracle" TVoid [] []
    [ ICall runSite
    , ICall writeI64Site
    , IRet
    ]

switchAsm :: CilAssembly
switchAsm = mkTimedAssembly "w207switch"
  (CilTypeDef "Bench" "Program" True True True rtObject []
    [runMethod, switchMethod, printOracleMethod])
  []

allTierKernels :: [RealKernel]
allTierKernels =
  tier1Kernels ++ tier2Kernels ++ tier2bKernels ++ tier3Kernels
    ++ tier4Kernels

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  -- -- regression: exact new total shapes -------------------------
  expectEq ref "r-fib20" (Just (VInt 6765)) (lookup "fib20" expectedResults)
  expectEq ref "r-nofib-count" (length allPrograms) programCountB3
  expectEq ref "r-nofib-index" True
    (and [ case lookupNofibB3 (rkBenchmark k) of
             Just k' -> rkBenchmark k' == rkBenchmark k
             Nothing -> False
         | k <- nofibKernels
         ])
  expectEq ref "r-corpus-count" (39, 39, True)
    (liveCellCount, liveCellCountB10 allLiveCells
    , liveCellIds == liveCellIdsB10 allLiveCells
      && length allLiveCells == 39)
  let idx = dispatchIndexB3
        [("Bench.Program", "Run"), ("Bench.Program", "PrintOracle")]
  expectEq ref "r-dispatch-index"
    ([("Bench.Program", "Run")], [], "bench.program.run")
    ( lookupDispatchB3 idx "BENCH.PROGRAM" "RUN"
    , lookupDispatchB3 idx "Nope" "Run"
    , methodKeyB3 "Bench.Program" "Run"
    )
  case writeDll switchAsm of
    Left err -> do
      report ref "r-pe-valid" False err
      report ref "r-switch-fallthrough" False "no dll"
      report ref "p-switch-hit" False "no dll"
      report ref "p-pe-eval" False "no dll"
      report ref "p-assemblies-verify" False "no dll"
      report ref "n-pe-truncated" False "no dll"
      report ref "n-pe-magic" False "no dll"
      report ref "n-pe-corrupt" False "no dll"
      report ref "n-oracle-unknown" False "no dll"
    Right dll -> do
      case verifyDll dll of
        Right _ -> report ref "r-pe-valid" True "switch fixture verifies"
        Left err -> report ref "r-pe-valid" False err
      expectEq ref "r-switch-fallthrough" (Right (VInt 99))
        (evalMethod dll "Switch" [5])
      expectEq ref "p-switch-hit" (Right (VInt 10), Right (VInt 20))
        (evalMethod dll "Switch" [0], evalMethod dll "Switch" [1])
      expectEq ref "p-pe-eval" (Right (VInt 0)) (evalMethod dll "Run" [])
      let asmResults =
            [ (rkBenchmark k, writeDll (rkAssembly k) >>= verifyDll)
            | k <- allTierKernels ++ nofibKernels
            ]
          bad = [n | (n, r) <- asmResults, isLeft r]
      report ref "p-assemblies-verify" (null bad)
        (show (length asmResults) ++ " emitted+verified, bad=" ++ show bad)
      expectLeft ref "n-pe-truncated"
        (verifyDll (BS.take (BS.length dll `div` 2) dll))
      expectLeft ref "n-pe-magic" (verifyDll (BS.pack [0, 0] <> BS.drop 2 dll))
      expectLeft ref "n-pe-corrupt"
        (verifyDll (BS.take 60 dll <> BS.singleton 0xFF <> BS.drop 61 dll))
      expectLeftSub ref "n-oracle-unknown" "no method named"
        (evalMethod dll "Nope" [])
  -- -- positive: oracle/verifier/kernel behavior -------------------
  let wantVals =
        [ ("hello", VStr "hello")
        , ("fib20", VInt 6765)
        , ("tak", VInt 7)
        , ("collatz27", VInt 111)
        , ("tailSum10000", VInt 50005000)
        , ("diamond", VInt 84)
        , ("deepRec50000", VInt 50000)
        , ("nqueens", VInt 92)
        , ("rb-treemap", VInt 80)
        , ("byteArraySieve", VInt 168)
        , ("mutVarMVarAccum", VInt 6204)
        ]
  expectEq ref "p-oracle-values"
    [(k, Just v) | (k, v) <- wantVals]
    [(k, lookup k expectedResults) | (k, _) <- wantVals]
  expectEq ref "p-corpus-lookup" True
    (and [ lookupLiveCellB10 (cellBenchmark c) (cellVariant c) allLiveCells
            == Just c
         | c <- allLiveCells
         ]
      && lookupLiveCellB10 "no-such" "no-such" allLiveCells == Nothing
      && liveCellCountB10 [] == 0
      && liveCellIdsB10 [] == [])
  expectEq ref "p-nofib-lookup" True
    (and [ lookupProgramB3 (lpBench p) allPrograms == Just p
         | p <- allPrograms
         ]
      && and [memberProgramB3 (lpBench p) | p <- allPrograms])
  expectEq ref "p-tier-names-distinct" True
    (let names = map (\k -> (rkBenchmark k, rkVariant k)) allTierKernels
     in nub names == names
        && and [not (null (rkExpectedStdout k)) | k <- allTierKernels])
  -- -- negative: fail-closed refusals ------------------------------
  expectLeft ref "n-pe-empty" (verifyDll BS.empty)
  let idx2 = dispatchIndexB3 [("Bench.Program", "Run")]
  expectEq ref "n-lookup-missing" (Nothing, Nothing, False, [])
    ( lookupNofibB3 "no-such"
    , lookupProgramB3 "no-such" allPrograms
    , memberProgramB3 "no-such"
    , lookupDispatchB3 idx2 "Nope" "Run"
    )
  fails <- readIORef ref
  putStrLn ("W207 SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w207-clr-foldl-probe: FAILURES" >> exitFailure
    else return ()
"""


def owned_text(name: str) -> str:
    return (CLR / name).read_text(encoding="utf-8")


class SourcePinsTest(unittest.TestCase):
    """Regression: qualified folds and zero partial calls in owned code."""

    def test_qualified_foldl_import_where_used(self) -> None:
        for name in FOLD_MODULES:
            text = owned_text(name)
            self.assertIn(
                "import qualified Data.List (foldl')", text,
                "qualified foldl' import missing in " + name)
            self.assertIn(
                "Data.List.foldl'", text,
                "qualified foldl' use missing in " + name)

    def test_no_unqualified_foldl_import(self) -> None:
        for name in OWNED:
            text = owned_text(name)
            self.assertNotRegex(
                text, r"(?m)^import Data\.List \(.*foldl'",
                "unqualified foldl' import in " + name)

    def test_no_bare_foldl_in_code(self) -> None:
        for name in OWNED:
            clean = strip_noise(owned_text(name))
            stripped = clean.replace("Data.List.foldl'", "")
            for i, line in enumerate(stripped.splitlines(), 1):
                if line.strip().startswith("import"):
                    continue
                self.assertNotIn(
                    "foldl'", line, "bare foldl' at %s:%d" % (name, i))

    def test_no_foldl_in_nofold_modules(self) -> None:
        for name in NOFOLD_MODULES:
            clean = strip_noise(owned_text(name))
            self.assertNotIn("foldl'", clean, "foldl' in " + name)

    def test_zero_partial_calls_in_code(self) -> None:
        for name in OWNED:
            clean = strip_noise(owned_text(name))
            self.assertEqual(
                PARTIAL.findall(clean), [],
                "partial Prelude call in " + name)

    def test_total_index_helpers_present(self) -> None:
        for name in ("CilSimOracle.hs", "PeCliVerifier.hs"):
            text = owned_text(name)
            self.assertIn("Note [Total List Indexing]", text,
                          "total-indexing Note missing in " + name)
            self.assertIn("indexList ::", text,
                          "total indexList missing in " + name)
            self.assertIn("See Note [Total List Indexing]", text,
                          "Note reference missing in " + name)

    def test_bad_tag_diagnostic_preserved(self) -> None:
        self.assertIn("has bad tag", owned_text("PeCliVerifier.hs"))

    def test_fibref_fail_closed_message(self) -> None:
        self.assertIn("fibRef: negative index",
                      owned_text("CilSimOracle.hs"))


class StrictBuildProbeTest(unittest.TestCase):
    """Strict build plus runtime + / - / regression triad."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w207-clr-foldl-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W207ClrFoldlProbe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        env = base_env()
        cls.env = env
        ghc_ok = shutil.which("ghc") is not None or Path(NIX_GHC).is_file()
        cls.ghc_ok = ghc_ok
        cls.probe_bin = tmp / "bin" / "w207-clr-foldl-probe"
        cls.build_proc = run(
            [NIX_GHC, "--make", "-j2", *STRICT_FLAGS,
             *INCLUDES,
             "-i" + str(tmp), str(probe),
             "-outputdir", str(tmp / "obj"), "-o", str(cls.probe_bin)],
            env,
            timeout=1500,
        )
        if cls.build_proc.returncode == 0:
            cls.probe_proc = run([str(cls.probe_bin)], env, timeout=600)
            cls.probe_output = cls.probe_proc.stdout
        else:
            cls.probe_proc = None
            cls.probe_output = ""

    # -- regression: exact new total shapes -----------------------
    def test_regression_strict_probe_build_clean(self) -> None:
        self.assertTrue(self.ghc_ok, "no GHC available for strict build")
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror build of the w207 slice failed:\n"
            + self.build_proc.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every new total shape must hold."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w207 clr-foldl probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W207 SUMMARY failures=0", self.probe_output)

    def test_regression_all_cases_present(self) -> None:
        """No case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED:
            with self.subTest(case=name):
                self.assertIn(
                    f"W207 {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    def test_regression_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("r-")]:
            with self.subTest(case=name):
                self.assertIn(f"W207 {name} PASS", self.probe_output)

    def test_no_stray_build_products_in_repo(self) -> None:
        """Tempdir outputdir: zero .hi/.o under native-hs/."""
        strays = []
        for root, _, files in os.walk(ROOT / "native-hs"):
            for f in files:
                if f.endswith(".hi") or f.endswith(".o"):
                    strays.append(os.path.join(root, f))
        self.assertEqual(strays, [])

    # -- positive: oracle/verifier/kernel behavior ------------------
    def test_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("p-")]:
            with self.subTest(case=name):
                self.assertIn(f"W207 {name} PASS", self.probe_output)

    # -- negative: fail-closed refusals -------------------------------
    def test_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("n-")]:
            with self.subTest(case=name):
                self.assertIn(f"W207 {name} PASS", self.probe_output)

    def test_negative_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)


if __name__ == "__main__":
    unittest.main()


