#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: `w213` WasmGC runner/pipeline/WASI foldl'/total-list hardening.

Across the five owned `native-hs/wasmgc` runner/pipeline/WASI modules:

* every code-level bare `foldl'` becomes `Data.List.foldl'` behind
  `import qualified Data.List (foldl')` (`WasmGcLiveRunner.hs`,
  `WasmGcPipeline.hs` already qualified);
* the one real partial Prelude call (`last` in
  `WasmGcWasiDriver.analyzeParamCase`) becomes a total
  `reverse`-fields match with both arms closed
  (See Note [Total List Access in the WASI Driver]);
* no other partial Prelude calls (`head`/`tail`/`init`/`last`/
  `fromJust`/`!!`/`read`) remain in code (strings/comments stripped first).

This triad pins:

* regression: the exact new shapes (qualified folds, total last-field
  access, B3 byte-identity twins) plus a strict `-Wall -Werror` build
  of all five modules on BOTH GHC 9.8.4 and GHC 9.14 with tempdir
  `-hidir`/`-odir`/`-outputdir` and zero `.hi`/`.o` under `native-hs/`;
* positive: strict-mean/live-stdout/kernel-lookup behavior, pipeline
  program selection, SIMD/elem-section encoding, WASI driver constants;
* negative: fail-closed refusal of malformed/empty/truncated/oob
  inputs across sections, SIMD lanes, globals, and driver entry.

No `make` target is used: the strict builds are driven directly so the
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
WASMG = ROOT / "native-hs" / "wasmgc"

OWNED = [
    "WasmGcLiveRunner.hs",
    "WasmGcLiveWasiEmitter.hs",
    "WasmGcPipeline.hs",
    "WasmGcSimdTables.hs",
    "WasmGcWasiDriver.hs",
]

# Modules whose Haskell code performs a strict fold: they must carry
# the qualified import and spell every use qualified.
FOLD_MODULES = [
    "WasmGcLiveRunner.hs",
    "WasmGcPipeline.hs",
]

# Modules with no code-level fold: `foldl'` must be absent from code.
NOFOLD_MODULES = [
    "WasmGcLiveWasiEmitter.hs",
    "WasmGcSimdTables.hs",
    "WasmGcWasiDriver.hs",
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


def owned_text(name: str) -> str:
    return (WASMG / name).read_text(encoding="utf-8")


def find_probe_ghc() -> str | None:
    """GHC for the full-codegen probe: prefer a 9.14 provider (a
    nix-provided 9.14 carries a working assembler, while a ghcup GHC
    cannot find `gcc` under a scrubbed devshell PATH)."""
    env = os.environ.get("PINNED_GHC", "")
    if env and Path(env).is_file():
        return env
    store = Path("/nix/store")
    if store.is_dir():
        found = sorted(store.glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
        if found:
            return str(found[0])
    for cand in (Path.home() / ".ghcup" / "bin" / "ghc-9.14.1",
                 Path("/opt/ghc/9.14.1/bin/ghc-9.14.1")):
        if cand.is_file():
            return str(cand)
    which = shutil.which("ghc")
    if which:
        return which
    return find_ghc("9.8.4")


def find_ghc(version: str) -> str | None:
    """Resolve one GHC by version: ghcup binary, nix store, then PATH."""
    cands = [
        Path.home() / ".ghcup" / "bin" / f"ghc-{version}",
        Path(f"/opt/ghc/{version}/bin/ghc-{version}"),
    ]
    for cand in cands:
        if cand.is_file():
            return str(cand)
    which = shutil.which(f"ghc-{version}")
    if which:
        return which
    if version.startswith("9.14"):
        env = os.environ.get("PINNED_GHC", "")
        if env and Path(env).is_file():
            return env
        store = Path("/nix/store")
        if store.is_dir():
            found = sorted(store.glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
            if found:
                return str(found[0])
    return shutil.which("ghc")


STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]
INCLUDES = [
    "-inative-hs/wasmgc",
    "-inative-hs/mstg",
    "-inative-hs/codegen",
    "-inative-hs/jstg",
]

# Every probe case the Haskell driver must report PASS for.
EXPECTED = [
    # -- regression: exact new total shapes -----------------------
    "r-mean-agree",
    "r-parse-agree",
    "r-firstline-agree",
    "r-kernel-agree",
    "r-assemble-identical",
    "r-framers-identical",
    "r-census-agree",
    "r-e2e-names-agree",
    "r-vecentries-agree",
    "r-elemsec-identical",
    # -- positive: runner/pipeline/table/driver behavior ----------
    "p-mean-values",
    "p-slug",
    "p-kernel-lookup",
    "p-parse-values",
    "p-firstline-values",
    "p-interleave",
    "p-e2e-names",
    "p-simd-check",
    "p-simd-const-props",
    "p-wasi-consts",
    "p-orderednub",
    "p-decodesimd-empty",
    # -- negative: fail-closed refusals -----------------------------
    "n-split-badmagic",
    "n-split-empty",
    "n-codepayload-missing",
    "n-main-export-missing",
    "n-tailcalls-missing",
    "n-simd-short-const",
    "n-simd-lane-oob",
    "n-global-truncated",
    "n-elem-truncated",
    "n-data-truncated",
    "n-driver-noentry",
    "n-parse-junk",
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
    return dict(os.environ)


PROBE = r"""module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Word (Word8, Word32)
import qualified Data.ByteString as BS
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

import MstgAst (MstgModule (..))
import WasmGcAst (WasmModule (..))
import WasmGcLiveRunner
  ( firstLineOf
  , firstLineOfB3
  , interleavePairsB3
  , kernelByProgramName
  , kernelByProgramNameB3
  , meanDouble
  , meanDoubleB3
  , parseLiveStdout
  , parseLiveStdoutB3
  , slugOf
  )
import WasmGcLiveWasiEmitter
  ( assemble
  , assembleB3
  , blk
  , blkB3
  , eif
  , eifB3
  , lop
  , lopB3
  , mkLoc
  , mkLocB3
  )
import WasmGcPipeline
  ( canonicalE2eNames
  , censusTailCalls
  , censusTailCallsB3
  , codePayloadSize
  , requireMainExport
  , requireTailCalls
  , selectE2ePrograms
  , selectE2eProgramsB3
  , splitE2eSections
  )
import WasmGcPrograms (wpName)
import WasmGcSimdTables
  ( ElemMode (..)
  , ElemSeg (..)
  , GlobalEnv (..)
  , SimdArithOp (..)
  , SimdInstr (..)
  , SimdLaneOp (..)
  , checkSimd
  , decodeDataSection
  , decodeElemSection
  , decodeGlobalSection
  , decodeSimdAll
  , encodeElemSection
  , encodeElemSectionB3
  , isUniformConst
  , isZeroConst
  , vecEntries
  , vecEntriesB3
  )
import WasmGcWasiDriver
  ( analyzePairedDriver
  , orderedNubB3
  , wasiCliMemoryPages
  , wasiImportModule
  , wasiImportNames
  )

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W213 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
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

emptyWasm :: WasmModule
emptyWasm = WasmModule [] [] [] [] [] Nothing [] []

emptyMstg :: MstgModule
emptyMstg = MstgModule "" "" "" "" [] [] [] [] [] []

emptyEnv :: GlobalEnv
emptyEnv = GlobalEnv 0 0 []

liveSample :: String
liveSample = "fib20\n11\n22\n33\n44\n55\n"

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  -- -- regression: exact new total shapes -------------------------
  expectEq ref "r-mean-agree" (meanDouble [1, 2, 3], meanDouble [])
    (meanDoubleB3 [1, 2, 3], meanDoubleB3 [])
  expectEq ref "r-parse-agree" (parseLiveStdout liveSample)
    (parseLiveStdoutB3 liveSample)
  expectEq ref "r-firstline-agree" (firstLineOf "a\nb", firstLineOf "")
    (firstLineOfB3 "a\nb", firstLineOfB3 "")
  expectEq ref "r-kernel-agree"
    (kernelByProgramName "collatz:default")
    (kernelByProgramNameB3 "collatz:default")
  expectEq ref "r-assemble-identical"
    (assemble [] [] False 0) (assembleB3 [] [] False 0)
  expectEq ref "r-framers-identical"
    (blk [0x40] [[0x00], [0x0B]], lop [0x40] [[0x00]], eif [0x40] [[0x00]] [[0x01]],
     eif [0x40] [[0x00]] [], mkLoc [0x7F, 0x7E])
    (blkB3 [0x40] [[0x00], [0x0B]], lopB3 [0x40] [[0x00]], eifB3 [0x40] [[0x00]] [[0x01]],
     eifB3 [0x40] [[0x00]] [], mkLocB3 [0x7F, 0x7E])
  expectEq ref "r-census-agree"
    (censusTailCalls emptyWasm) (censusTailCallsB3 emptyWasm)
  case (selectE2ePrograms, selectE2eProgramsB3) of
    (Right a, Right b) ->
      expectEq ref "r-e2e-names-agree" (map wpName a) (map wpName b)
    _ -> report ref "r-e2e-names-agree" False "selection failed"
  expectEq ref "r-vecentries-agree"
    (vecEntries [[0x01, 0x02], [0x03] :: [Word8]])
    (vecEntriesB3 [[0x01, 0x02], [0x03]])
  expectEq ref "r-elemsec-identical"
    (encodeElemSection [ElemSeg ElemPassive [0, 1]])
    (encodeElemSectionB3 [ElemSeg ElemPassive [0, 1]])
  -- -- positive: runner/pipeline/table/driver behavior ------------
  expectEq ref "p-mean-values" (0 :: Double, 2.0 :: Double)
    (meanDoubleB3 [], meanDoubleB3 [1, 2, 3])
  expectEq ref "p-slug" "a-b-c" (slugOf "a:b/c")
  expectEq ref "p-kernel-lookup" True
    (case kernelByProgramNameB3 "collatz:default" of
      Just _ -> True
      Nothing -> False)
  expectEq ref "p-parse-values" (Just ("fib20", [11, 22, 33, 44, 55 :: Double]))
    (parseLiveStdoutB3 liveSample)
  expectEq ref "p-firstline-values" (Just "a", Nothing)
    (firstLineOfB3 "a\nb", firstLineOfB3 "")
  expectEq ref "p-interleave" ["a", "b", "c", "d"]
    (interleavePairsB3 [("a", "b"), ("c", "d")])
  case selectE2ePrograms of
    Right progs ->
      expectEq ref "p-e2e-names" canonicalE2eNames (map wpName progs)
    Left err -> report ref "p-e2e-names" False err
  expectEq ref "p-simd-check" (Right ()) (checkSimd (SimdArith I8x16Add))
  expectEq ref "p-simd-const-props" (True, True, False)
    ( isZeroConst (SimdConst (replicate 16 0))
    , isUniformConst (SimdConst (replicate 16 7))
    , isZeroConst (SimdArith F64x2Add)
    )
  expectEq ref "p-wasi-consts"
    ("wasi_snapshot_preview1", 5, 2 :: Word32,
     ["args_sizes_get", "args_get", "fd_write", "clock_time_get", "proc_exit"])
    (wasiImportModule, length wasiImportNames, wasiCliMemoryPages
    , wasiImportNames)
  expectEq ref "p-orderednub" [3, 1, 2 :: Int] (orderedNubB3 [3, 1, 3, 2, 1])
  expectEq ref "p-decodesimd-empty" (Right [] :: Either String [SimdInstr])
    (decodeSimdAll BS.empty)
  -- -- negative: fail-closed refusals -------------------------------
  expectLeft ref "n-split-badmagic" (splitE2eSections (BS.pack [0, 1, 2]))
  expectLeft ref "n-split-empty" (splitE2eSections BS.empty)
  expectLeft ref "n-codepayload-missing" (codePayloadSize [])
  expectLeft ref "n-main-export-missing" (requireMainExport emptyWasm)
  expectLeft ref "n-tailcalls-missing" (requireTailCalls "p" emptyWasm)
  expectLeft ref "n-simd-short-const" (checkSimd (SimdConst [0, 1]))
  expectLeft ref "n-simd-lane-oob"
    (checkSimd (SimdLanes (I8x16ExtractS 16)))
  expectLeft ref "n-global-truncated"
    (decodeGlobalSection emptyEnv (BS.pack [6]))
  expectLeft ref "n-elem-truncated"
    (decodeElemSection emptyEnv 2 1 (BS.pack [9, 5, 1]))
  expectLeft ref "n-data-truncated"
    (decodeDataSection emptyEnv 1 65536 (BS.pack [11, 5, 1]))
  expectLeft ref "n-driver-noentry" (analyzePairedDriver emptyMstg "main")
  expectEq ref "n-parse-junk" (Nothing :: Maybe (String, [Double]))
    (parseLiveStdoutB3 "junk")
  fails <- readIORef ref
  putStrLn ("W213 SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w213-wasmgc-runner-foldl-probe: FAILURES" >> exitFailure
    else return ()
"""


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

    def test_total_last_field_access_in_wasi_driver(self) -> None:
        text = owned_text("WasmGcWasiDriver.hs")
        self.assertIn("Note [Total List Access in the WASI Driver]", text)
        self.assertIn("See Note [Total List Access in the WASI Driver]", text)
        self.assertIn("reverse fields", text)
        clean = strip_noise(text)
        self.assertNotIn("last fields", clean)


class StrictBuildBothGhcsTest(unittest.TestCase):
    """Strict -Wall -Werror build of the five owned modules on both GHCs.

    GHC 9.14 accepts the full five-module closure. On GHC 9.8.4 the
    closure was blocked by a pre-existing defect in the explicitly
    excluded (do-not-modify) `WasmGcLiveJson.hs:418`: a bare `foldl'`
    behind only `import Data.List (intercalate)`. Wave 207 repaired
    that file (qualified `Data.List.foldl'`), so GHC 9.8.4 now
    compiles the full closure too. The 9.8.4 legs below therefore
    pin the repaired closure: the four owned modules whose closures
    avoid the excluded file must build clean, and the full
    five-target run must build clean as well, with the repaired
    qualified-fold shape pinned against regression.
    """

    # Owned modules whose transitive closures avoid the excluded
    # `WasmGcLiveJson` (which only `WasmGcLiveRunner` imports).
    GHC984_TARGETS = [
        "WasmGcLiveWasiEmitter.hs",
        "WasmGcPipeline.hs",
        "WasmGcSimdTables.hs",
        "WasmGcWasiDriver.hs",
    ]

    @classmethod
    def setUpClass(cls) -> None:
        cls.results: dict[str, subprocess.CompletedProcess[str]] = {}
        cls.ghcs: dict[str, str | None] = {
            "9.8.4": find_ghc("9.8.4"),
            "9.14.1": find_ghc("9.14.1"),
        }
        cls.tmpdirs: list[str] = []
        cls.env = base_env()

        def build(version: str, names: list[str], tag: str):
            ghc = cls.ghcs[version]
            if ghc is None:
                return
            tmp = tempfile.mkdtemp(prefix=f"w213-wasmgc-foldl-{tag}-")
            cls.tmpdirs.append(tmp)
            obj = os.path.join(tmp, "obj")
            os.makedirs(obj, exist_ok=True)
            targets = [f"native-hs/wasmgc/{n}" for n in names]
            cls.results[tag] = run(
                [ghc, "--make", "-fno-code", *STRICT_FLAGS,
                 *INCLUDES,
                 "-outputdir", obj, "-hidir", obj, "-odir", obj,
                 *targets],
                cls.env,
                timeout=1500,
            )

        build("9.8.4", cls.GHC984_TARGETS, "984-four")
        build("9.8.4", OWNED, "984-full")
        build("9.14.1", OWNED, "914-full")

    def test_both_ghcs_found(self) -> None:
        for version, ghc in self.ghcs.items():
            self.assertIsNotNone(ghc, "no GHC %s available" % version)

    def test_strict_clean_984_without_excluded_dep(self) -> None:
        proc = self.results.get("984-four")
        self.assertIsNotNone(proc, "GHC 9.8.4 build did not run")
        assert proc is not None
        self.assertEqual(
            proc.returncode, 0,
            msg="strict build failed on GHC 9.8.4:\n" + proc.stdout[-4000:])

    def test_strict_clean_914(self) -> None:
        proc = self.results.get("914-full")
        self.assertIsNotNone(proc, "GHC 9.14.1 build did not run")
        assert proc is not None
        self.assertEqual(
            proc.returncode, 0,
            msg="strict build failed on GHC 9.14.1:\n" + proc.stdout[-4000:])

    def test_984_full_closure_resolved_and_clean(self) -> None:
        """Pin the repaired 9.8.4 closure: the full five-target run
        must now compile clean (Wave 207 qualified the excluded
        `WasmGcLiveJson.hs` bare `foldl'`), and the repaired
        qualified-fold shape must persist -- a syntax/fold regression
        in `WasmGcLiveJson.hs` fails this leg at the strict build or
        at the shape pin below. No error line may name any of the
        five owned files."""
        proc = self.results.get("984-full")
        self.assertIsNotNone(proc, "GHC 9.8.4 full build did not run")
        assert proc is not None
        self.assertEqual(
            proc.returncode, 0,
            msg="strict build failed on GHC 9.8.4:\n" + proc.stdout[-4000:])
        # Regression pin on the repaired excluded dep: the qualified
        # import and use stay, and no bare foldl' returns to code
        # (the 9.8.4-only breaker).
        live_json = (WASMG / "WasmGcLiveJson.hs").read_text(encoding="utf-8")
        self.assertIn("import qualified Data.List (foldl')", live_json)
        self.assertIn("Data.List.foldl'", live_json)
        stripped = strip_noise(live_json).replace("Data.List.foldl'", "")
        for i, line in enumerate(stripped.splitlines(), 1):
            if line.strip().startswith("import"):
                continue
            self.assertNotIn(
                "foldl'", line,
                "bare foldl' at WasmGcLiveJson.hs:%d" % i)
        # Attribute every reported error location: all must live in
        # files outside the five owned modules.
        for name in OWNED:
            self.assertFalse(
                any(name in ln and re.search(r"\berror\b", ln, re.IGNORECASE)
                    for ln in proc.stdout.splitlines()),
                "9.8.4 error attributed to owned file " + name)

    def test_no_stray_build_products_in_repo(self) -> None:
        """Tempdir hidir/odir/outputdir: zero .hi/.o under native-hs/."""
        strays = []
        for root, _, files in os.walk(ROOT / "native-hs"):
            for f in files:
                if f.endswith(".hi") or f.endswith(".o"):
                    strays.append(os.path.join(root, f))
        self.assertEqual(strays, [])


class StrictBuildProbeTest(unittest.TestCase):
    """Strict probe build plus runtime + / - / regression triad."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w213-wasmgc-foldl-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W213WasmgcFoldlProbe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        env = base_env()
        cls.env = env
        ghc = find_probe_ghc()
        cls.ghc = ghc
        cls.probe_bin = tmp / "bin" / "w213-wasmgc-foldl-probe"
        obj = tmp / "obj"
        if ghc is None:
            cls.build_proc = None
            cls.probe_proc = None
            cls.probe_output = ""
            return
        cls.build_proc = run(
            [ghc, "--make", "-O1", *STRICT_FLAGS,
             *INCLUDES,
             "-i" + str(tmp), str(probe),
             "-outputdir", str(obj),
             "-hidir", str(obj), "-odir", str(obj),
             "-o", str(cls.probe_bin)],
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
        self.assertIsNotNone(self.ghc, "no GHC available for strict build")
        assert self.build_proc is not None
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror probe build of the w213 slice failed:\n"
            + self.build_proc.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every new total shape must hold."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w213 wasmgc-runner-foldl probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W213 SUMMARY failures=0", self.probe_output)

    def test_regression_all_cases_present(self) -> None:
        """No case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED:
            with self.subTest(case=name):
                self.assertIn(
                    f"W213 {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    def test_regression_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("r-")]:
            with self.subTest(case=name):
                self.assertIn(f"W213 {name} PASS", self.probe_output)

    def test_no_stray_build_products_in_repo(self) -> None:
        """Tempdir outputdir: zero .hi/.o under native-hs/."""
        strays = []
        for root, _, files in os.walk(ROOT / "native-hs"):
            for f in files:
                if f.endswith(".hi") or f.endswith(".o"):
                    strays.append(os.path.join(root, f))
        self.assertEqual(strays, [])

    # -- positive: runner/pipeline/table/driver behavior ------------
    def test_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("p-")]:
            with self.subTest(case=name):
                self.assertIn(f"W213 {name} PASS", self.probe_output)

    # -- negative: fail-closed refusals -------------------------------
    def test_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("n-")]:
            with self.subTest(case=name):
                self.assertIn(f"W213 {name} PASS", self.probe_output)

    def test_negative_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)


if __name__ == "__main__":
    unittest.main()
