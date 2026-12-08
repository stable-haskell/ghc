#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: `w235` WasmGC tables strict-totality hardening.

Across the seven owned `native-hs/wasmgc` table/layout modules
(`WasmGcClosureLayout.hs`, `WasmGcClosureSliceCheck.hs`,
`WasmGcArraySimd.hs`, `WasmGcSimdTables.hs`,
`WasmGcSimdTablesCheck.hs`, `WasmGcCallbackTable.hs`,
`WasmGcTailAndWasiAst.hs`):

* every lazy `foldl` becomes the strict unqualified `foldl'`
  (`countInstrs` in `WasmGcTailAndWasiAst.hs` was the one lazy fold);
* every qualified `Data.List.foldl'` becomes the strict unqualified
  `foldl'` behind `import Data.List (foldl', ...)`
  (`WasmGcClosureLayout.hs`, `WasmGcArraySimd.hs`,
  `WasmGcCallbackTable.hs`, `WasmGcTailAndWasiAst.hs`), with a
  `__GLASGOW_HASKELL__ >= 910` CPP gate hiding Prelude's copy exactly
  where base-4.20 provides it (GHC 9.10+, CLC #167) so one source stays
  strict-clean on GHC 9.8.4 and 9.14 alike;
* no partial Prelude calls (`head`/`tail`/`init`/`last`/`fromJust`/`!!`)
  remain in code (strings/comments stripped first).

This triad pins:

* regression: the pre-fix ancestor `6a30cb2fc` (NOT HEAD) still carries
  the exact violations (qualified fold imports/uses plus the lazy
  `countInstrs = foldl`), while the working tree carries the repaired
  shapes; a strict `-Wall -Werror` probe build plus runtime agreement
  of every repaired fold twin (`layoutCensusB3`, `canonVecTableB11`,
  `canonSigsB11`/`canonSigsB3`, `sigIndexOfB3`, `countInstrsB3`)
  proves byte-identical behavior;
* positive: strict-clean `-Wall -Werror` builds of all seven modules on
  BOTH GHC 9.8.4 and GHC 9.14 with tempdir `-hidir`/`-odir`/`-outputdir`
  and zero `.hi`/`.o` under `native-hs/`, plus valid boundary inputs
  (empty/singleton tables, identity shuffles, uniform splats) across
  the repaired paths;
* negative: fail-closed refusals of malformed/empty/truncated/oob
  inputs across closure packing, array copies, SIMD lanes, globals,
  and callback tables (never a crash or silent miscompilation).

`WasmGcLive*` modules are explicitly out of scope and untouched.
No `make` target is used: the strict builds are driven directly so the
exact warning flags are asserted here.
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
WASMG = ROOT / "native-hs" / "wasmgc"

# Pre-fix ancestor pinned by this triad (NOT HEAD): it must still carry
# the exact violations this slice repairs.
ANCESTOR = "6a30cb2fc"

OWNED = [
    "WasmGcClosureLayout.hs",
    "WasmGcClosureSliceCheck.hs",
    "WasmGcArraySimd.hs",
    "WasmGcSimdTables.hs",
    "WasmGcSimdTablesCheck.hs",
    "WasmGcCallbackTable.hs",
    "WasmGcTailAndWasiAst.hs",
]

# Modules whose Haskell code performs a strict fold: they must carry the
# unqualified import and spell every use unqualified.
FOLD_MODULES = [
    "WasmGcClosureLayout.hs",
    "WasmGcArraySimd.hs",
    "WasmGcCallbackTable.hs",
    "WasmGcTailAndWasiAst.hs",
]

# Modules with no code-level fold: `foldl'` must be absent from code.
NOFOLD_MODULES = [
    "WasmGcClosureSliceCheck.hs",
    "WasmGcSimdTables.hs",
    "WasmGcSimdTablesCheck.hs",
]

PARTIAL = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|\!\!"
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


def ancestor_text(name: str) -> str:
    proc = subprocess.run(
        ["git", "show", "%s:native-hs/wasmgc/%s" % (ANCESTOR, name)],
        cwd=str(ROOT),
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        timeout=60,
    )
    if proc.returncode != 0:
        raise AssertionError(
            "cannot read ancestor %s for %s:\n%s" % (ANCESTOR, name, proc.stderr)
        )
    return proc.stdout


def _safe_is_file(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents (EACCES)."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_is_dir(path: Path) -> bool:
    """``is_dir`` that fails closed on unreadable parents (EACCES)."""
    try:
        return path.is_dir()
    except OSError:
        return False


def find_ghc(version: str) -> str | None:
    """Resolve one GHC by version: ghcup binary, nix store, then PATH."""
    cands = [
        Path.home() / ".ghcup" / "bin" / f"ghc-{version}",
        Path(f"/opt/ghc/{version}/bin/ghc-{version}"),
    ]
    for cand in cands:
        if _safe_is_file(cand):
            return str(cand)
    which = shutil.which(f"ghc-{version}")
    if which:
        return which
    if version.startswith("9.14"):
        env = os.environ.get("PINNED_GHC", "")
        if env and _safe_is_file(Path(env)):
            return env
        store = Path("/nix/store")
        if _safe_is_dir(store):
            found = sorted(store.glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
            if found:
                return str(found[0])
    return shutil.which("ghc")


def find_probe_ghc() -> str | None:
    """GHC for the full-codegen probe: prefer a 9.14 provider (a
    nix-provided 9.14 carries a working assembler, while a ghcup GHC
    cannot find `gcc` under a scrubbed devshell PATH)."""
    env = os.environ.get("PINNED_GHC", "")
    if env and _safe_is_file(Path(env)):
        return env
    store = Path("/nix/store")
    if _safe_is_dir(store):
        found = sorted(store.glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
        if found:
            return str(found[0])
    for cand in (Path.home() / ".ghcup" / "bin" / "ghc-9.14.1",
                 Path("/opt/ghc/9.14.1/bin/ghc-9.14.1")):
        if _safe_is_file(cand):
            return str(cand)
    which = shutil.which("ghc")
    if which:
        return which
    return find_ghc("9.8.4")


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
    # -- regression: repaired fold twins agree --------------------
    "r-censusB3-agree",
    "r-vec-table-agree",
    "r-primop-agree",
    "r-sigs-agree",
    "r-sigsB3-agree",
    "r-sigidx-agree",
    "r-count-agree",
    # -- positive: boundary/valid inputs across repaired paths -----
    "p-empty-inputs",
    "p-singleton-inputs",
    "p-checks-accept",
    "p-splat-props",
    "p-tail-pred",
    "p-copy-exec",
    "p-dispatch-guard-admits",
    # -- negative: fail-closed refusals -----------------------------
    "n-closure-packing",
    "n-copy-bounds",
    "n-simd-lane",
    "n-simd-truncated",
    "n-callback-table",
    "n-callback-dispatch",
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
import Data.Word (Word8)
import qualified Data.ByteString as BS
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

import WasmGcArraySimd
  ( CopySpec (..)
  , SimdVec (..)
  , SimdWidth (..)
  , VecArith (..)
  , canonVecTable
  , canonVecTableB11
  , checkArrayCopyBounds
  , checkPrimopTable
  , checkPrimopTableB11
  , checkVec
  , isSplatConst
  , isZeroLanes
  , simArrayCopy
  )
import WasmGcAst (BlockType (..), Instr (..))
import WasmGcCallbackTable
  ( CallbackEntry (..)
  , CallbackTable (..)
  , CbMask (..)
  , CbSig (..)
  , CbVal (..)
  , TokenRef (..)
  , canonSigs
  , canonSigsB11
  , canonSigsB3
  , checkCallbackTable
  , checkCallIndirect
  , checkDispatchNull
  , checkReentry
  , checkTokenSealed
  , growCallbackTable
  , sigIndexOf
  , sigIndexOfB3
  )
import WasmGcClosureLayout
  ( ClosureDesc (..)
  , ClosureKind (..)
  , ClosureLayout (..)
  , checkClosureFieldCounts
  , closureKindCounts
  , fieldHistogram
  , layoutCensusB3
  )
import WasmGcSimdTables
  ( SimdArithOp (..)
  , SimdInstr (..)
  , SimdLaneOp (..)
  , checkSimd
  , decodeSimdAt
  )
import WasmGcTailAndWasiAst (countInstrs, countInstrsB3, isTailCallInstr)

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W235 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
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

fixtureLayout :: ClosureLayout
fixtureLayout = ClosureLayout
  { clRecGroups = 1
  , clFlatTypes = 3
  , clDescs =
      [ ClosureDesc 0 CK_Fun 2 []
      , ClosureDesc 1 CK_Thunk 1 []
      , ClosureDesc 2 CK_Con 3 []
      ]
  , clTailCalls = 1
  , clTailRefCalls = 0
  , clStructNews = 2
  , clElemFuncs = [0]
  }

fixtureSigs :: [CbSig]
fixtureSigs =
  [ CbSig [CbI32] [CbI32]
  , CbSig [CbI32] [CbI32]
  , CbSig [CbI64] [CbI64]
  ]

fixtureTable :: CallbackTable
fixtureTable = CallbackTable
  { ctSigs = [CbSig [CbI32] [CbI32]]
  , ctEntries = [CallbackEntry 0 0 (TokSealed 7)]
  , ctCommitted = 1
  , ctBudget = 8
  }

fixtureInstrs :: [Instr]
fixtureInstrs =
  [ I_ReturnCall 0
  , I_ReturnCallRef 1
  , I_Call 2
  , I_Block BT_Empty [I_ReturnCall 3]
  , I_If BT_Empty [I_Call 4] [I_ReturnCallRef 5]
  ]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  -- -- regression: repaired fold twins agree ----------------------
  expectEq ref "r-censusB3-agree"
    (closureKindCounts fixtureLayout, fieldHistogram fixtureLayout)
    (layoutCensusB3 fixtureLayout)
  let vecs = [VecOp VAdd W32x4, VecSplat W32x4, VecOp VAdd W32x4]
  expectEq ref "r-vec-table-agree" (canonVecTable vecs) (canonVecTableB11 vecs)
  expectEq ref "r-primop-agree" checkPrimopTable checkPrimopTableB11
  expectEq ref "r-sigs-agree" (canonSigs fixtureSigs)
    (canonSigsB11 fixtureSigs)
  expectEq ref "r-sigsB3-agree"
    (canonSigs fixtureSigs :: [CbSig]) (canonSigsB3 fixtureSigs)
  expectEq ref "r-sigidx-agree"
    (sigIndexOf (canonSigs fixtureSigs) (CbSig [CbI64] [CbI64]))
    (sigIndexOfB3 (canonSigs fixtureSigs) (CbSig [CbI64] [CbI64]))
  expectEq ref "r-count-agree"
    (countInstrs fixtureInstrs) (countInstrsB3 fixtureInstrs)
  -- -- positive: boundary/valid inputs across repaired paths ------
  let emptyLayout = fixtureLayout { clDescs = [] }
  expectEq ref "p-empty-inputs"
    ((0, 0, 0) :: (Int, Int, Int), [] :: [(Int, Int)])
    (let ((f, c, t), h) = layoutCensusB3 emptyLayout in ((f, c, t), h))
  expectEq ref "p-empty-inputs"
    (([] :: [SimdVec], [] :: [Int]), ([] :: [CbSig]))
    (canonVecTableB11 [], canonSigsB3 [])
  expectEq ref "p-empty-inputs" ((0, 0) :: (Int, Int)) (countInstrsB3 [])
  expectEq ref "p-singleton-inputs"
    (canonVecTable [VecSplat W64x2]) (canonVecTableB11 [VecSplat W64x2])
  expectEq ref "p-singleton-inputs"
    (countInstrs [I_ReturnCall 0]) (countInstrsB3 [I_ReturnCall 0])
  expectEq ref "p-checks-accept"
    (Right () :: Either String ()) (checkVec (VecSplat W32x4))
  expectEq ref "p-checks-accept"
    (Right () :: Either String ()) (checkSimd (SimdArith I8x16Add))
  expectEq ref "p-checks-accept"
    (Right () :: Either String ()) (checkCallbackTable fixtureTable)
  expectEq ref "p-checks-accept"
    (Right [2, 1, 3] :: Either String [Int])
    (checkClosureFieldCounts fixtureLayout)
  expectEq ref "p-splat-props"
    (Just 7 :: Maybe Word8, True, False)
    (isSplatConst (replicate 16 7), isZeroLanes (replicate 16 0)
    , isZeroLanes (replicate 16 7))
  expectEq ref "p-tail-pred" (True, False)
    (isTailCallInstr (I_ReturnCall 0), isTailCallInstr (I_Call 0))
  expectEq ref "p-copy-exec"
    (Right [3, 4, 3, 4] :: Either String [Word8])
    (simArrayCopy [1, 2, 3, 4 :: Word8] (CopySpec True 4 4 2 0 2))
  expectEq ref "p-copy-exec"
    (Right [1, 1, 2, 3] :: Either String [Word8])
    (simArrayCopy [1, 2, 3, 4 :: Word8] (CopySpec True 4 4 0 1 3))
  -- -- negative: fail-closed refusals -------------------------------
  expectLeft ref "n-closure-packing" (checkClosureFieldCounts emptyLayout)
  expectLeft ref "n-closure-packing"
    (checkClosureFieldCounts
      (fixtureLayout { clDescs = [ClosureDesc 0 CK_Fun 999 []] }))
  expectLeft ref "n-copy-bounds"
    (checkArrayCopyBounds (CopySpec True 4 4 (-1) 0 1))
  expectLeft ref "n-copy-bounds"
    (checkArrayCopyBounds (CopySpec True 4 4 0 0 9))
  expectLeft ref "n-simd-lane"
    (checkSimd (SimdLanes (I8x16ExtractS 16)))
  expectLeft ref "n-simd-lane" (checkSimd (SimdConst [0x00]))
  expectLeft ref "n-simd-truncated" (decodeSimdAt (BS.pack [0xFD]) 0)
  expectLeft ref "n-simd-truncated" (decodeSimdAt BS.empty 0)
  expectLeft ref "n-callback-table"
    (growCallbackTable fixtureTable 100)
  expectLeft ref "n-callback-table"
    (checkTokenSealed (TokRawClosure 1))
  expectLeft ref "n-callback-table"
    (checkReentry CbMaskedUninterruptible (TokSealed 1))
  expectLeft ref "n-callback-dispatch"
    (checkCallIndirect [CbSig [CbI32] [CbI32]] 0 5)
  expectLeft ref "n-callback-dispatch" (checkDispatchNull Nothing False)
  expectEq ref "p-dispatch-guard-admits"
    (Right () :: Either String ()) (checkDispatchNull (Just 0) False)
  fails <- readIORef ref
  putStrLn ("W235 SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w235-wasmgc-tables-totality-probe: FAILURES" >> exitFailure
    else return ()
"""


class SourcePinsTest(unittest.TestCase):
    """Regression: strict unqualified folds, zero partials in owned code."""

    def test_ancestor_carries_prefix_violations(self) -> None:
        """Failing-first pin: ancestor 6a30cb2fc (NOT HEAD) has them."""
        qualified = 0
        for name in FOLD_MODULES:
            text = ancestor_text(name)
            self.assertIn(
                "import qualified Data.List (foldl')", text,
                "ancestor qualified import missing in " + name)
            self.assertIn(
                "Data.List.foldl'", text,
                "ancestor qualified foldl' use missing in " + name)
            qualified += 1
        self.assertEqual(qualified, 4)
        tail = ancestor_text("WasmGcTailAndWasiAst.hs")
        self.assertIn("countInstrs = foldl add (0, 0)", tail)

    def test_strict_unqualified_foldl_import_where_used(self) -> None:
        for name in FOLD_MODULES:
            text = owned_text(name)
            self.assertNotIn(
                "import qualified Data.List (foldl')", text,
                "qualified foldl' import survives in " + name)
            self.assertNotIn(
                "Data.List.foldl'", strip_noise(text),
                "qualified foldl' use survives in " + name)
            self.assertRegex(
                text, r"(?m)^import Data\.List \(.*foldl'",
                "unqualified foldl' import missing in " + name)
            # One source must stay strict-clean on GHC 9.8.4 (whose
            # Prelude lacks `foldl'`) and GHC 9.14 (whose Prelude
            # exports it since base-4.20): the CPP gate hides
            # Prelude's copy exactly where it exists so the explicit
            # import is never redundant and never dodgy.
            self.assertIn("{-# LANGUAGE CPP #-}", text,
                          "CPP pragma missing in " + name)
            self.assertIn("#if __GLASGOW_HASKELL__ >= 910", text,
                          "Prelude-hiding version gate missing in " + name)
            self.assertIn("import Prelude hiding (foldl')", text,
                          "Prelude hiding import missing in " + name)

    def test_no_bare_lazy_foldl_in_code(self) -> None:
        for name in OWNED:
            clean = strip_noise(owned_text(name))
            for i, line in enumerate(clean.splitlines(), 1):
                if line.strip().startswith("import"):
                    continue
                self.assertIsNone(
                    re.search(r"(?<![\w'])foldl(?!')", line),
                    "lazy/qualified fold remnant at %s:%d" % (name, i))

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

    def test_live_modules_untouched(self) -> None:
        live = sorted(p.name for p in WASMG.glob("WasmGcLive*.hs"))
        self.assertGreater(len(live), 0, "expected WasmGcLive* modules")
        proc = subprocess.run(
            ["git", "status", "--porcelain", "--", "native-hs/wasmgc/"],
            cwd=str(ROOT),
            text=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=60,
        )
        touched = [
            ln[3:] for ln in proc.stdout.splitlines()
            if ln.strip() and "WasmGcLive" in ln
        ]
        self.assertEqual(touched, [], "WasmGcLive* must stay untouched")


STUB_MSTG_AST = """{-# OPTIONS_GHC -Wno-unused-top-binds #-}
module MstgAst (MstgIdent, MstgModule, TargetProfile) where
-- Sparse-worktree import-boundary stub: this checkout carries only
-- `native-hs/wasmgc`, so the real `MstgAst` (another source tree) is
-- absent. `WasmGcClosureLayout` uses these three types opaquely
-- (signatures plus pass-through into `compileModule`; it never
-- constructs or matches on them), so compiling it against this
-- boundary-faithful stub is a genuine strict typecheck of the owned
-- file. Anything needing real MSTG values (`WasmGcPrograms`,
-- `WasmGcClosureSliceCheck` end-to-end) stays on the real modules
-- and is environment-gated below, never stubbed.
data MstgIdent = MstgIdent
data MstgModule = MstgModule
data TargetProfile = TargetProfile
"""

STUB_MSTG_TO_WASMGC = """{-# OPTIONS_GHC -Wno-unused-top-binds #-}
module MstgToWasmGc (compileModule) where
-- Sparse-worktree import-boundary stub (see STUB_MSTG_AST): the real
-- 8988-line pipeline needs the real `MstgAst`. The stub mirrors the
-- exact boundary `WasmGcClosureLayout` calls; the probe never invokes
-- it (it exercises the pure census/packing projections only).
import MstgAst (MstgIdent, MstgModule, TargetProfile)
import WasmGcAst (WasmModule)
compileModule :: TargetProfile -> MstgModule -> MstgIdent
  -> Either String WasmModule
compileModule _ _ _ = Left "stub: no MSTG pipeline in sparse check"
"""

# Library modules whose transitive closure stays inside
# `native-hs/wasmgc`: strict-built directly, no stubs needed.
LOCAL_LIBS = [
    "WasmGcArraySimd.hs",
    "WasmGcSimdTables.hs",
    "WasmGcCallbackTable.hs",
    "WasmGcTailAndWasiAst.hs",
]


class StrictBuildBothGhcsTest(unittest.TestCase):
    """Strict -Wall -Werror build of the seven owned modules on both GHCs.

    The checkout is sparse (`native-hs/wasmgc` plus `tests/foundation`
    only), so the real `MstgAst` tree is absent:

    * the four `LOCAL_LIBS` plus the `WasmGcSimdTablesCheck` main build
      directly (each main in its own `--make` invocation: two `Main`
      modules in one invocation is a GHC-29235 error);
    * `WasmGcClosureLayout` builds against the opaque-boundary stubs
      above (it uses the MSTG types opaquely, so the strict typecheck
      is faithful);
    * `WasmGcClosureSliceCheck` (needs real MSTG values via
      `WasmGcPrograms`) is attempted without stubs: it passes on a
      full tree and SKIPs here iff the only failure is the absent
      `MstgAst` module. Any other error fails the leg.
    """

    @classmethod
    def setUpClass(cls) -> None:
        cls.results: dict[str, subprocess.CompletedProcess[str]] = {}
        cls.ghcs: dict[str, str | None] = {
            "9.8.4": find_ghc("9.8.4"),
            "9.14": find_ghc("9.14.1") or find_ghc("9.14"),
        }
        cls.tmpdirs: list[str] = []
        cls.env = base_env()
        cls.stubdir: str | None = None

        def build(version: str, names: list[str], tag: str,
                  extra_inc: list[str] | None = None):
            ghc = cls.ghcs[version]
            if ghc is None:
                return
            tmp = tempfile.mkdtemp(prefix="w235-wasmgc-tables-%s-" % tag)
            cls.tmpdirs.append(tmp)
            obj = os.path.join(tmp, "obj")
            os.makedirs(obj, exist_ok=True)
            inc: list[str] = []
            if extra_inc:
                inc.extend(extra_inc)
            inc.extend(INCLUDES)
            targets = ["native-hs/wasmgc/%s" % n for n in names]
            cls.results[tag] = run(
                [ghc, "--make", "-fno-code", *STRICT_FLAGS,
                 *inc,
                 "-outputdir", obj, "-hidir", obj, "-odir", obj,
                 *targets],
                cls.env,
                timeout=1500,
            )

        def stubs() -> list[str]:
            if cls.stubdir is None:
                tmp = tempfile.mkdtemp(prefix="w235-wasmgc-tables-stubs-")
                cls.tmpdirs.append(tmp)
                Path(tmp, "MstgAst.hs").write_text(
                    STUB_MSTG_AST, encoding="utf-8")
                Path(tmp, "MstgToWasmGc.hs").write_text(
                    STUB_MSTG_TO_WASMGC, encoding="utf-8")
                cls.stubdir = tmp
            return ["-i" + cls.stubdir]

        for version in ("9.8.4", "9.14"):
            build(version, LOCAL_LIBS, "%s-libs" % version)
            build(version, ["WasmGcSimdTablesCheck.hs"],
                  "%s-simdcheck" % version)
            build(version, ["WasmGcClosureLayout.hs"],
                  "%s-layout" % version, extra_inc=stubs())
            build(version, ["WasmGcClosureLayout.hs",
                            "WasmGcClosureSliceCheck.hs"],
                  "%s-slicecheck" % version)

    def test_both_ghcs_found(self) -> None:
        for version, ghc in self.ghcs.items():
            self.assertIsNotNone(ghc, "no GHC %s available" % version)

    def _must_pass(self, tag: str) -> None:
        proc = self.results.get(tag)
        self.assertIsNotNone(proc, "build %s did not run" % tag)
        assert proc is not None
        self.assertEqual(
            proc.returncode, 0,
            msg="strict build %s failed:\n" % tag + proc.stdout[-4000:])

    def test_libs_strict_clean_984(self) -> None:
        self._must_pass("9.8.4-libs")

    def test_libs_strict_clean_914(self) -> None:
        self._must_pass("9.14-libs")

    def test_simdcheck_strict_clean_984(self) -> None:
        self._must_pass("9.8.4-simdcheck")

    def test_simdcheck_strict_clean_914(self) -> None:
        self._must_pass("9.14-simdcheck")

    def test_layout_stub_strict_clean_984(self) -> None:
        self._must_pass("9.8.4-layout")

    def test_layout_stub_strict_clean_914(self) -> None:
        self._must_pass("9.14-layout")

    def test_slicecheck_strict_or_sparse_skip(self) -> None:
        """Full-tree strict proof when `MstgAst` exists; sparse SKIP.

        `WasmGcClosureSliceCheck` needs real MSTG values, which this
        sparse checkout cannot provide. Pass when the build is clean;
        SKIP iff the failure is exactly the absent `MstgAst` module;
        FAIL on any error naming an owned file.
        """
        for version in ("9.8.4", "9.14"):
            with self.subTest(version=version):
                proc = self.results.get("%s-slicecheck" % version)
                self.assertIsNotNone(proc, "slicecheck build did not run")
                assert proc is not None
                if proc.returncode == 0:
                    continue
                log = proc.stdout
                missing_mstg = ("Could not find module" in log
                                and "MstgAst" in log)
                owned_error = any(
                    ln for ln in log.splitlines()
                    if "error" in ln.lower()
                    and any(n in ln for n in OWNED))
                if missing_mstg and not owned_error:
                    self.skipTest(
                        "sparse checkout: real MstgAst absent on GHC %s"
                        % version)
                self.assertEqual(
                    proc.returncode, 0,
                    msg="slicecheck build failed on GHC %s:\n" % version
                    + log[-4000:])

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
        tmp = Path(tempfile.mkdtemp(prefix="w235-wasmgc-tables-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        stubs_dir = tmp / "stubs"
        stubs_dir.mkdir(parents=True)
        (stubs_dir / "MstgAst.hs").write_text(
            STUB_MSTG_AST, encoding="utf-8")
        (stubs_dir / "MstgToWasmGc.hs").write_text(
            STUB_MSTG_TO_WASMGC, encoding="utf-8")
        probe = tmp / "W235WasmgcTablesProbe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        env = base_env()
        cls.env = env
        ghc = find_probe_ghc()
        cls.ghc = ghc
        cls.probe_bin = tmp / "bin" / "w235-wasmgc-tables-probe"
        obj = tmp / "obj"
        if ghc is None:
            cls.build_proc = None
            cls.probe_proc = None
            cls.probe_output = ""
            return
        cls.build_proc = run(
            [ghc, "--make", "-O1", *STRICT_FLAGS,
             "-i" + str(stubs_dir),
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

    # -- regression: repaired fold twins agree ---------------------
    def test_regression_strict_probe_build_clean(self) -> None:
        self.assertIsNotNone(self.ghc, "no GHC available for strict build")
        assert self.build_proc is not None
        self.assertEqual(
            self.build_proc.returncode,
            0,
            msg="strict -Wall -Werror probe build of the w235 slice failed:\n"
            + self.build_proc.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every repaired shape must hold."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w235 wasmgc-tables-totality probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W235 SUMMARY failures=0", self.probe_output)

    def test_regression_all_cases_present(self) -> None:
        """No case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED:
            with self.subTest(case=name):
                self.assertIn(
                    "W235 %s PASS" % name, self.probe_output,
                    msg="probe case missing or failing: %s\n" % name
                    + self.probe_output[-2000:],
                )

    def test_regression_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("r-")]:
            with self.subTest(case=name):
                self.assertIn("W235 %s PASS" % name, self.probe_output)

    def test_no_stray_build_products_in_repo(self) -> None:
        """Tempdir outputdir: zero .hi/.o under native-hs/."""
        strays = []
        for root, _, files in os.walk(ROOT / "native-hs"):
            for f in files:
                if f.endswith(".hi") or f.endswith(".o"):
                    strays.append(os.path.join(root, f))
        self.assertEqual(strays, [])

    # -- positive: boundary/valid inputs across repaired paths ------
    def test_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("p-")]:
            with self.subTest(case=name):
                self.assertIn("W235 %s PASS" % name, self.probe_output)

    # -- negative: fail-closed refusals -------------------------------
    def test_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("n-")]:
            with self.subTest(case=name):
                self.assertIn("W235 %s PASS" % name, self.probe_output)

    def test_negative_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)


if __name__ == "__main__":
    unittest.main()
