#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 220 triad: total Prelude audit across the CLR CIL AST/sig/FFI/verifier slice.

Owned ``native-hs/clr/`` modules: ``CilAst``, ``CilBlobSig``,
``ClrFfiLowering``, ``PeCliVerifier``, ``ClrLiveCheck`` (INV-QUAL-004).

Audit finding: all five modules are already total. A rigorous
comment/string-stripped scan finds zero bare ``foldl'``, zero lazy
``foldl``, zero ``(!!)``, and zero ``head``/``tail``/``init``/``last``/
``fromJust``/``read`` tokens in real code. Totality is carried by:

* ``CilAst``: exhaustive ``passB8`` equations, strict single-pass
  counters (``countInstrsB3``), set-based label collection (``labelsB3``),
  and the deep ``hasVolatileDeep`` scan;
* ``CilBlobSig``: ``Either``-closed compressed-integer/type/method/
  field/property/locals decoders with ``checkSigCount``/
  ``checkCodedCount``/``checkGenericArity`` fail-closed gates, plus
  sort-then-dedup ``canonicalBlobsB3``;
* ``ClrFfiLowering``: ``refusedRtsB8`` single-pass refusal,
  ``sortNubB8`` dedup, ``checkFfiModeB3`` void-arg refusal;
* ``PeCliVerifier``: bounds-checked ``getU8``/``getSlice`` readers,
  ``checkRangeInRaw`` section containment, the ``checkTailCallRanges``
  ``tail.`` shape gate, and ``dedupSortedB3``/``allDistinctB3``/
  ``countDistinctB3`` helpers;
* ``ClrLiveCheck``: ``endsNewline`` (the documented total replacement
  for ``last``) and the ``balanced`` paren scan.

No ``.hs`` change was required; this triad pins the clean state so any
future partial call fails the gate.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/``(!!)``/partial
  tokens (comments and string literals stripped first), exact total
  shape needles, strict ``-Wall -Werror`` compilation of all 5 modules
  on BOTH GHC 9.8.4 and GHC 9.14 (tempdir ``-outputdir``), zero
  ``.hi``/``.o`` under ``native-hs/``, and a runnable probe pinning
  AST folds, blob roundtrips, FFI lowering, and verifier gates;
* positive (+): total helper shapes, preserved emission constants,
  Python mirrors agreeing with the total shapes on valid (non-empty,
  boundary) inputs, and probe success cases;
* negative (-): mirrors and probe refusing empty lists,
  out-of-range indices, truncated blobs, over-range counts, nil coded
  indexes, void FFI args, and malformed ``tail.`` ranges fail-closed,
  plus detector fixtures refusing bare-partial spellings.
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
CLR = ROOT / "native-hs" / "clr"

OWNED = [
    "CilAst.hs",
    "CilBlobSig.hs",
    "ClrFfiLowering.hs",
    "PeCliVerifier.hs",
    "ClrLiveCheck.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
INCLUDES = ["-inative-hs/clr", "-inative-hs/jstg", "-inative-hs/mstg"]

QUALIFIED_IMPORT = "import qualified Data.List (foldl')"

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; readHex/reads/Map lookups never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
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


def _code(path: Path) -> str:
    return path.read_text(encoding="utf-8")


def _bare_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if QUALIFIED_IMPORT not in line and BARE_FOLDL_RE.search(line)
    ]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and Path(env).is_file():
        return env
    cands = sorted(Path("/nix/store").glob("*ghc-jvm-native-oracle-9.14/bin/ghc"))
    for cand in cands:
        if cand.is_file():
            return str(cand)
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and Path(env).is_file():
        return env
    cands = sorted(Path("/nix/store").glob("*ghc-9.8.4/bin/ghc"))
    for cand in cands:
        if cand.is_file():
            return str(cand)
    return None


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


def run_ghc_strict(ghc: str, outdir: str) -> subprocess.CompletedProcess[str]:
    cmd = [
        ghc, "--make", *STRICT_FLAGS, *INCLUDES,
        "-outputdir", outdir, "-fno-code",
        *(f"native-hs/clr/{n}" for n in OWNED),
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


def mirror_endsNewline(s: str) -> bool:
    """Python mirror of `ClrLiveCheck.endsNewline` (total `last` replacement)."""
    if not s:
        return False
    return s[-1] == "\n"


def mirror_balanced(s: str) -> bool:
    """Python mirror of the `balanced` paren scan in `ClrLiveCheck`."""
    return s.count("(") == s.count(")")


def mirror_dedupSorted(xs: list) -> list:
    """Python mirror of `PeCliVerifier.dedupSortedB3`."""
    return sorted(set(xs))


def mirror_encodeCompressedUInt(v: int) -> list[int]:
    """Python mirror of `CilBlobSig.encodeCompressedUInt` (incl. 5-byte ext)."""
    if v <= 0x7F:
        return [v]
    if v <= 0x3FFF:
        return [0x80 | (v >> 8), v & 0xFF]
    if v <= 0x1FFFFFFF:
        return [0xC0 | (v >> 24), (v >> 16) & 0xFF, (v >> 8) & 0xFF, v & 0xFF]
    return [0xFF, v & 0xFF, (v >> 8) & 0xFF, (v >> 16) & 0xFF, (v >> 24) & 0xFF]


def mirror_calli(args: list[str], ret: str) -> str:
    """Python mirror of `ClrFfiLowering.ffiCalliSig`."""
    return "calli unmanaged cdecl " + ret + "(" + ", ".join(args) + ")"


# Every probe case the Haskell driver must report PASS for.
EXPECTED = [
    # -- regression: exact total shapes -----------------------
    "r-blob-cu-roundtrip",
    "r-blob-ci-roundtrip",
    "r-typesig-roundtrip",
    "r-methodsig-roundtrip",
    "r-fieldsig-roundtrip",
    "r-localsig-roundtrip",
    "r-ast-peephole",
    "r-ast-savings",
    "r-ast-splice",
    "r-ast-labels",
    "r-ast-volatile",
    "r-tailgate-ok",
    # -- positive: preserved behavior --------------------------
    "p-ffi-leaf",
    "p-ffi-clock",
    "p-ffi-pp",
    "p-verifier-dedup",
    "p-verifier-audit",
    "p-blob-primitives",
    # -- negative: fail-closed refusals -------------------------
    "n-cu-truncated",
    "n-cu-sigcount",
    "n-coded-nil",
    "n-genericinst-empty",
    "n-field-badcode",
    "n-methoddefsig-badconv",
    "n-localsig-badcode",
    "n-ffi-voidarg",
    "n-ffi-entry",
    "n-ffi-rts",
    "n-tailgate-no-ret",
    "n-tailgate-protected",
    "n-tailgate-dangling",
    "n-stack-empty",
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
    ghc = find_ghc914()
    if ghc is not None:
        ghc_dir = str(Path(ghc).parent)
        if Path(ghc_dir).is_dir():
            env["PATH"] = ghc_dir + ":" + env.get("PATH", "")
    return env


PROBE = r"""module Main (main) where

import Data.Either (isLeft, isRight)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.ByteString as BS
import Data.List (isPrefixOf)
import Data.Word (Word8, Word32)
import System.Exit (exitFailure)
import System.IO
  (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)

import CilAst
  ( CilInstr (..)
  , CilLocal (..)
  , CilType (..)
  , CilTypeRef (..)
  , Label (..)
  , concatInstrsB3
  , countInstrsB3
  , hasDuplicateLabelsB3
  , hasVolatileDeep
  , labelsB3
  , peepholeB8
  , peepholeSavingsB8
  , spliceInstrsB3
  )
import CilBlobSig
  ( TypeDefOrRef (..)
  , decodeCompressedInt
  , decodeCompressedUInt
  , decodeFieldSig
  , decodeLocalVarSig
  , decodeMethodDefSig
  , decodeTypeSig
  , encodeCompressedInt
  , encodeCompressedUInt
  , encodeFieldSig
  , encodeSigCount
  , encodeTypeDefOrRef
  , encodeTypeSig
  , maxSigCount
  , verifyFieldSigRoundtrip
  , verifyLocalSigRoundtrip
  , verifyMethodSigRoundtrip
  , verifyTypeSigRoundtrip
  )
import ClrFfiLowering
  ( FfiLowered (..)
  , FfiMode (..)
  , FfiPrim (..)
  , FfiSafety (..)
  , checkFfiModeB3
  , isClockDowncall
  , isLeafDowncall
  , lowerFfi
  , ppFfiB8
  , refusedRts
  )
import PeCliVerifier
  ( CliHeaderInfo (..)
  , DecodedInstr (..)
  , DllSummary (..)
  , OpEffect (..)
  , allDistinctB3
  , auditVolatileBarriers
  , checkTailCallRanges
  , countDistinctB3
  , dedupSortedB3
  , listMethods
  , maxStackVerify
  )

import qualified Data.Set as Set

report :: IORef Int -> String -> Bool -> String -> IO ()
report ref name ok detail = do
  modifyIORef' ref (\n -> if ok then n else n + 1)
  putStrLn ("W220 " ++ name ++ " " ++ (if ok then "PASS " else "FAIL ")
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

ref0 :: CilTypeRef
ref0 = CilTypeRef (Just "mscorlib") "System" "Object"

resolve0 :: CilTypeRef -> Either String TypeDefOrRef
resolve0 _ = Right (TDORTypeRef 1)

unresolve0 :: TypeDefOrRef -> Either String CilTypeRef
unresolve0 (TDORTypeRef 1) = Right ref0
unresolve0 _ = Left "w220probe: no unresolve"

mkInstr :: Int -> String -> DecodedInstr
mkInstr off nm =
  DecodedInstr off nm 2 Nothing [] True (EffFixed 0 0)

emptySummary :: DllSummary
emptySummary = DllSummary
  []
  (CliHeaderInfo 72 2 0 0 0 0 0)
  "v4.0.30319"
  (2, 0)
  0
  []
  []
  BS.empty
  []
  []
  []
  []
  []
  []

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  ref <- newIORef (0 :: Int)
  -- -- regression: exact total shapes -------------------------
  let cuVals :: [Word32]
      cuVals = [0, 1, 0x7F, 0x80, 0x3FFF, 0x4000, 0x1FFFFFFF, 0x20000000]
      cuOk = and
        [ decodeCompressedUInt (encodeCompressedUInt v) == Right (v, [])
        | v <- cuVals
        ]
  expectEq ref "r-blob-cu-roundtrip" True cuOk
  let ciVals = [-64, -1, 0, 63, -8192, 8191, -0x10000000, 0x0FFFFFFF]
      ciOk = and
        [ case encodeCompressedInt v of
            Left _ -> False
            Right bs -> decodeCompressedInt bs == Right (v, [])
        | v <- ciVals
        ]
  expectEq ref "r-blob-ci-roundtrip" True ciOk
  let sigTys =
        [ TVoid, TBool, TChar, TUInt8, TInt32, TInt64, TNativeInt
        , TFloat32, TFloat64, TString, TObject
        , TSzArray TInt32, TByRef TInt32
        , TClass ref0, TValueType ref0
        , TGenericInst (TClass ref0) [TInt32, TString], TMVar 7
        ]
      sigOk = and
        [ isRight (verifyTypeSigRoundtrip resolve0 unresolve0 ty)
        | ty <- sigTys
        ]
  expectEq ref "r-typesig-roundtrip" True sigOk
  expectEq ref "r-methodsig-roundtrip"
    (Right (), Right ())
    ( verifyMethodSigRoundtrip resolve0 unresolve0 True 0 TInt64 [TInt32, TString]
    , verifyMethodSigRoundtrip resolve0 unresolve0 False 2 TVoid [TMVar 0]
    )
  expectEq ref "r-fieldsig-roundtrip" (Right ())
    (verifyFieldSigRoundtrip resolve0 unresolve0 (TSzArray TChar))
  expectEq ref "r-localsig-roundtrip" (Right ())
    (verifyLocalSigRoundtrip resolve0 unresolve0
      [CilLocal TInt64 False, CilLocal TString True])
  let deadBody =
        [ILdcI4 7, IPop, INop, IDup, IPop, ILdNull, IPop]
  expectEq ref "r-ast-peephole" ([] :: [CilInstr]) (peepholeB8 deadBody)
  expectEq ref "r-ast-savings" 7
    (peepholeSavingsB8 deadBody (peepholeB8 deadBody))
  expectEq ref "r-ast-splice"
    ([IRet, IPop, INop], [IRet, IDup, IPop], 3)
    ( concatInstrsB3 [[IRet], [IPop]] [INop]
    , spliceInstrsB3 [IRet] [IDup] [IPop]
    , countInstrsB3 [IRet, IDup, IPop]
    )
  let dupBody = [ILabel (Label "L1"), INop, ILabel (Label "L1")]
      oneBody = [ILabel (Label "L1"), INop]
  expectEq ref "r-ast-labels" (True, False, 1)
    ( hasDuplicateLabelsB3 dupBody
    , hasDuplicateLabelsB3 oneBody
    , Set.size (labelsB3 dupBody)
    )
  expectEq ref "r-ast-volatile" (True, False)
    ( hasVolatileDeep [ITail (IVolatile INop)]
    , hasVolatileDeep [INop, IRet]
    )
  let tailOk = [mkInstr 0 "tail.", mkInstr 2 "call", mkInstr 7 "ret"]
  expectEq ref "r-tailgate-ok" (Right ())
    (checkTailCallRanges 0x100 [] tailOk)
  -- -- positive: preserved behavior ---------------------------
  let leafMode =
        FfiDowncall FfiUnsafe "c" "my_entry" [FfiInt, FfiDouble] FfiInt False
  case lowerFfi leafMode of
    Right f -> expectEq ref "p-ffi-leaf"
      (True, False, False, False, True
      , "calli unmanaged cdecl int64(int64, float64)")
      ( loweredHasSuppressGc f
      , loweredSupportsLastError f
      , loweredEnterSafe f
      , loweredReversePInvoke f
      , isLeafDowncall f
      , loweredCalli f
      )
    Left err -> report ref "p-ffi-leaf" False err
  let clockMode =
        FfiDowncall FfiUnsafe "libm" "getMonotonicNSec" [] FfiWord False
  expectEq ref "p-ffi-clock" (True, True)
    ( isClockDowncall FfiUnsafe "getMonotonicNSec" [] FfiWord
    , case lowerFfi clockMode of
        Right f -> "framework call" `isPrefixOf` loweredCalli f
        Left _ -> False
    )
  case lowerFfi leafMode of
    Right f -> expectEq ref "p-ffi-pp"
      "entry=my_entry suppressGc=True lastError=False calli=calli unmanaged cdecl int64(int64, float64)"
      (ppFfiB8 f "")
    Left err -> report ref "p-ffi-pp" False err
  expectEq ref "p-verifier-dedup" ([1, 2, 3], True, False, 2)
    ( dedupSortedB3 [3, 1, 2, 1 :: Int]
    , allDistinctB3 [1, 2, 3 :: Int]
    , allDistinctB3 [1, 1 :: Int]
    , countDistinctB3 ["b", "a", "b"]
    )
  expectEq ref "p-verifier-audit" ([("T", "M", 1, 0)], [])
    ( auditVolatileBarriers emptySummary [("T", "M", 1)]
    , listMethods emptySummary
    )
  expectEq ref "p-blob-primitives"
    (Right [0x08], Right [0x06, 0x08])
    (encodeTypeSig resolve0 TInt32, encodeFieldSig resolve0 TInt32)
  -- -- negative: fail-closed refusals --------------------------
  let trunc2 = decodeCompressedUInt ([0x80] :: [Word8])
      trunc4 = decodeCompressedUInt ([0xC0, 0x01, 0x02] :: [Word8])
  expectEq ref "n-cu-truncated" (True, True, True)
    ( isLeft (decodeCompressedUInt ([] :: [Word8]))
    , isLeft trunc2
    , isLeft trunc4
    )
  expectLeft ref "n-cu-sigcount" (encodeSigCount (maxSigCount + 1))
  expectEq ref "n-coded-nil" (True, True)
    ( isLeft (encodeTypeDefOrRef (TDORTypeDef 0))
    , isLeft (decodeTypeSig unresolve0 ([0x12, 0x01] :: [Word8]))
    )
  expectLeft ref "n-genericinst-empty"
    (decodeTypeSig unresolve0 ([0x15, 0x12, 0x01, 0x00] :: [Word8]))
  expectLeft ref "n-field-badcode"
    (decodeFieldSig unresolve0 ([0x00] :: [Word8]))
  expectLeft ref "n-methoddefsig-badconv"
    (decodeMethodDefSig unresolve0 ([0x40] :: [Word8]))
  expectLeft ref "n-localsig-badcode"
    (decodeLocalVarSig unresolve0 ([0x00] :: [Word8]))
  expectLeft ref "n-ffi-voidarg"
    (lowerFfi (FfiDowncall FfiUnsafe "c" "e" [FfiVoid] FfiInt False))
  expectEq ref "n-ffi-entry" (True, True)
    ( isLeft (lowerFfi (FfiDowncall FfiUnsafe "c" "" [] FfiInt False))
    , isLeft (lowerFfi (FfiDowncall FfiUnsafe "c" "a\0b" [] FfiInt False))
    )
  expectEq ref "n-ffi-rts" (True, False, True)
    ( refusedRts "StgClosure_run"
    , refusedRts "my_entry"
    , isLeft (checkFfiModeB3 (FfiWrapper "e" [FfiVoid] FfiVoid))
    )
  let noRet = [mkInstr 0 "tail.", mkInstr 2 "call", mkInstr 7 "pop"]
  expectLeft ref "n-tailgate-no-ret"
    (checkTailCallRanges 0x100 [] noRet)
  expectLeft ref "n-tailgate-protected"
    (checkTailCallRanges 0x100 [(0, 4)] tailOk)
  expectLeft ref "n-tailgate-dangling"
    (checkTailCallRanges 0x100 [] [mkInstr 0 "tail."])
  expectLeft ref "n-stack-empty" (maxStackVerify BS.empty)
  fails <- readIORef ref
  putStrLn ("W220 SUMMARY failures=" ++ show fails)
  if fails /= 0
    then hPutStrLn stderr "w220-clr-cil-probe: FAILURES" >> exitFailure
    else return ()
"""


def owned_text(name: str) -> str:
    return (CLR / name).read_text(encoding="utf-8")


class StrictCompilationTests(unittest.TestCase):
    def test_both_ghcs_present_with_expected_versions(self) -> None:
        ghc914 = find_ghc914()
        ghc984 = find_ghc984()
        self.assertIsNotNone(ghc914, "no GHC 9.14 available for strict gate")
        self.assertIsNotNone(ghc984, "no GHC 9.8.4 available for strict gate")
        assert ghc914 is not None and ghc984 is not None
        self.assertTrue(
            ghc_version(ghc914).startswith("9.14"),
            f"9.14 gate ran on {ghc_version(ghc914)}",
        )
        self.assertTrue(
            ghc_version(ghc984).startswith("9.8"),
            f"9.8 gate ran on {ghc_version(ghc984)}",
        )

    def test_all_five_compile_wall_werror_clean_both_ghcs(self) -> None:
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available")
            assert ghc is not None
            with tempfile.TemporaryDirectory(prefix=f"w220-strict-{tag}-") as out:
                proc = run_ghc_strict(ghc, out)
                self.assertEqual(
                    proc.returncode, 0,
                    f"strict compile failed on GHC {tag}:\n"
                    f"{proc.stderr[-4000:]}",
                )

    def test_no_hi_o_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_bare_foldl_hits(owned_text(name)), [],
                             f"bare foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_lazy_foldl_hits(owned_text(name)), [],
                             f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(owned_text(name)), [],
                             f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_partial_hits(owned_text(name)), [],
                             f"partial Prelude call in {name}")

    def test_zero_hi_o(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        self.assertEqual(strays, [])

    def test_total_shapes_present(self) -> None:
        needles = {
            "CilAst.hs": (
                "hasVolatileDeep = any instrVolatile",
                "passB8 [] = []",
                "countInstrsB3 :: [CilInstr] -> Int",
                "labelsB3 :: [CilInstr] -> Set.Set String",
            ),
            "CilBlobSig.hs": (
                "decodeCompressedUInt :: [Word8] -> Either String (Word32, [Word8])",
                "checkSigCount :: Word32 -> Either String ()",
                "canonicalBlobsB3 = sort . dedupBlobsB3",
                "splitTypeDefOrRef :: Word32 -> Either String TypeDefOrRef",
            ),
            "ClrFfiLowering.hs": (
                "refusedRtsB8 :: String -> Bool",
                "sortNubB8 :: Ord a => [a] -> [a]",
                "checkFfiModeB3 :: FfiMode -> Either String FfiMode",
                "isClockDowncall :: FfiSafety -> String -> [FfiPrim] -> FfiPrim -> Bool",
            ),
            "PeCliVerifier.hs": (
                "checkTailCallRanges :: Word32 -> [(Int, Int)] -> [DecodedInstr]",
                "getU8 :: ByteString -> Int -> Either String Word8",
                "dedupSortedB3 :: Ord a => [a] -> [a]",
                "allDistinctB3 :: Ord a => [a] -> Bool",
            ),
            "ClrLiveCheck.hs": (
                "endsNewline :: Bool -> String -> Bool",
                "case reverse s of",
                "balanced :: String -> Bool",
            ),
        }
        for name, lines in needles.items():
            for needle in lines:
                self.assertIn(needle, owned_text(name),
                              f"missing total shape in {name}: {needle}")


class PositiveTests(unittest.TestCase):
    def test_no_fold_spelling_anywhere(self) -> None:
        for name in OWNED:
            self.assertNotIn("foldl'", strip_noise(owned_text(name)), name)

    def test_emission_constants_preserved(self) -> None:
        needles = {
            "CilAst.hs": (
                "version0000 = CilVersion 0 0 0 0",
                'mscorlibRef "System" "Object"',
            ),
            "CilBlobSig.hs": ("maxSigCount = 0x1FFFFFFF",),
            "ClrFfiLowering.hs": (
                "pinvokeSupportsLastError = 0x0040",
                '"getMonotonicNSec"',
            ),
            "PeCliVerifier.hs": ("0x424A5342",),
        }
        for name, lines in needles.items():
            for needle in lines:
                self.assertIn(needle, owned_text(name),
                              f"lost emission constant in {name}: {needle}")

    def test_mirror_endsNewline_on_valid_inputs(self) -> None:
        self.assertTrue(mirror_endsNewline("7\n"))
        self.assertTrue(mirror_endsNewline("a\nb\n"))
        self.assertTrue(mirror_balanced("(a (b))"))
        self.assertTrue(mirror_balanced("no parens"))

    def test_mirror_dedupSorted_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_dedupSorted([3, 1, 2, 1]), [1, 2, 3])
        self.assertEqual(mirror_dedupSorted([]), [])
        self.assertEqual(mirror_dedupSorted(["b", "a", "b"]), ["a", "b"])

    def test_mirror_compressed_uint_vectors(self) -> None:
        self.assertEqual(mirror_encodeCompressedUInt(0x7F), [0x7F])
        self.assertEqual(mirror_encodeCompressedUInt(0x80), [0x80, 0x80])
        self.assertEqual(mirror_encodeCompressedUInt(0x3FFF), [0xBF, 0xFF])
        self.assertEqual(
            mirror_encodeCompressedUInt(0x4000), [0xC0, 0x00, 0x40, 0x00])
        self.assertEqual(
            mirror_encodeCompressedUInt(0x1FFFFFFF), [0xDF, 0xFF, 0xFF, 0xFF])

    def test_mirror_calli_shapes(self) -> None:
        self.assertEqual(mirror_calli([], "int64"), "calli unmanaged cdecl int64()")
        self.assertEqual(
            mirror_calli(["int64", "float64"], "int64"),
            "calli unmanaged cdecl int64(int64, float64)")


class NegativeTests(unittest.TestCase):
    def test_mirror_refuses_empty(self) -> None:
        self.assertFalse(mirror_endsNewline(""))
        self.assertFalse(mirror_balanced("(oops"))
        self.assertFalse(mirror_balanced("oops)"))

    def test_detector_refuses_bare_foldl_fixture(self) -> None:
        self.assertTrue(_bare_foldl_hits("x = foldl' (+) 0 xs"))
        self.assertEqual(_bare_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])
        self.assertEqual(
            _bare_foldl_hits("import qualified Data.List (foldl')"), [])

    def test_detector_refuses_lazy_foldl_fixture(self) -> None:
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertEqual(_lazy_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
        ):
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = totalLast xs",
            "h = readHex s",
            "r = reads s",
            "offsets = scanStarts base counts",
            "site = indexList args idx",
            "b = tailBytes",
            "n = endsNewline True s",
            "ok = balanced src",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits('-- y = head xs'), [])
        self.assertEqual(_partial_hits('x = SAtom "tail"'), [])
        self.assertEqual(_partial_hits('v = "last-diff"'), [])
        self.assertEqual(_partial_hits('w = "mvar.read.loop"'), [])
        self.assertEqual(_bang_hits('s = "$w!!"'), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = indexList xs k"), [])


class RuntimeProbeTest(unittest.TestCase):
    """Strict build plus runtime + / - / regression triad."""

    @classmethod
    def setUpClass(cls) -> None:
        tmp = Path(tempfile.mkdtemp(prefix="w220-clr-cil-"))
        cls.tmp = tmp
        (tmp / "obj").mkdir(parents=True)
        (tmp / "bin").mkdir(parents=True)
        probe = tmp / "W220ClrCilProbe.hs"
        probe.write_text(PROBE, encoding="utf-8")
        env = base_env()
        cls.env = env
        ghc = find_ghc914()
        cls.ghc_ok = ghc is not None and Path(ghc).is_file()
        cls.probe_bin = tmp / "bin" / "w220-clr-cil-probe"
        cls.build_proc = run(
            [str(ghc), "--make", "-O0", *STRICT_FLAGS,
             *INCLUDES,
             "-i" + str(tmp), str(probe),
             "-outputdir", str(tmp / "obj"), "-o", str(cls.probe_bin)],
            env,
            timeout=900,
        )
        if cls.build_proc.returncode == 0:
            cls.probe_proc = run([str(cls.probe_bin)], env, timeout=300)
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
            msg="strict -Wall -Werror build of the w220 slice failed:\n"
            + self.build_proc.stdout[-4000:],
        )

    def test_regression_probe_zero_failures(self) -> None:
        """Failing-first reproducer: every total shape must hold."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        assert self.probe_proc is not None
        self.assertEqual(
            self.probe_proc.returncode,
            0,
            msg="w220 clr-cil probe reported failures:\n"
            + self.probe_output[-4000:],
        )
        self.assertIn("W220 SUMMARY failures=0", self.probe_output)

    def test_regression_all_cases_present(self) -> None:
        """No case may silently disappear from the probe."""
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in EXPECTED:
            with self.subTest(case=name):
                self.assertIn(
                    f"W220 {name} PASS", self.probe_output,
                    msg=f"probe case missing or failing: {name}\n"
                    + self.probe_output[-2000:],
                )

    def test_regression_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("r-")]:
            with self.subTest(case=name):
                self.assertIn(f"W220 {name} PASS", self.probe_output)

    def test_no_stray_build_products_in_repo(self) -> None:
        """Tempdir outputdir: zero .hi/.o under native-hs/."""
        strays = []
        for root, _, files in os.walk(ROOT / "native-hs"):
            for f in files:
                if f.endswith(".hi") or f.endswith(".o"):
                    strays.append(os.path.join(root, f))
        self.assertEqual(strays, [])

    # -- positive: preserved behavior ----------------------
    def test_positive_cases_pass(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("p-")]:
            with self.subTest(case=name):
                self.assertIn(f"W220 {name} PASS", self.probe_output)

    # -- negative: fail-closed refusals -------------------------------
    def test_negative_cases_refused(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        for name in [n for n in EXPECTED if n.startswith("n-")]:
            with self.subTest(case=name):
                self.assertIn(f"W220 {name} PASS", self.probe_output)

    def test_negative_no_fail_lines(self) -> None:
        self.assertIsNotNone(self.probe_proc, msg="strict build failed first")
        self.assertNotIn(" FAIL", self.probe_output)


if __name__ == "__main__":
    unittest.main()


