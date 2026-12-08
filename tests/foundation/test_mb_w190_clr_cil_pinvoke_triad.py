#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: CLR CIL writer P/Invoke hardening (w190).

Owns the hardening fixes in ``native-hs/clr/CilDllWriter.hs``,
``native-hs/clr/CilBlobSig.hs`` and ``native-hs/clr/ClrFfiLowering.hs``:

* decoded ``TypeDefOrRef`` coded indexes above the 29-bit compressed
  range (only expressible through the non-standard 5-byte writer
  extension) refuse instead of decoding under a lenient unresolver;
* ``PInvokeMap`` mapping flags are validated before reaching the
  16-bit ``ImplMap.MappingFlags`` column: values wider than 16 bits
  (which ``u16`` would silently truncate), unknown II.23.1.8 bits,
  out-of-range calling conventions, and doubly-set best-fit /
  unmappable-char masks all refuse fail-closed;
* the ``#Strings`` heap funnel (``internStr``) refuses embedded NUL
  bytes, which would otherwise silently truncate the type, method,
  module, or import name CoreCLR resolves (``#US`` user strings stay
  length-prefixed and may still carry NULs);
* ``lowerFfi`` routes every mode through ``checkFfiModeB3``, so
  ``void`` in argument position refuses for exports and wrappers
  exactly as it already did for downcalls, and NUL bytes in the FFI
  library and entry names refuse at the FFI front.

Triad layout (INV-QUAL-007), verified against ``PeCliVerifier``:

* regression: the exact previously-accepted shapes (oversized coded
  index under an accept-all unresolver, 17-bit/truncated P/Invoke
  flags, unknown flag bits, NUL-carrying method name, ``void``
  export argument) now fail closed;
* positive (+): a joint assembly (managed method plus leaves with
  flags ``0x0000``/``cdecl``/max-valid-combo) encodes and verifies,
  small coded indexes round-trip, non-void exports and void wrappers
  lower, and NUL-carrying ``#US`` user strings still encode;
* negative (-): invalid calling conventions, doubly-set masks,
  NUL-carrying FFI names and import names, ``void`` wrapper
  arguments, and oversized GENERICINST-head coded indexes refuse.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)


def _find_ghc() -> str | None:
    for cand in (os.environ.get("PINNED_GHC"), shutil.which("ghc"),
                 PINNED_GHC_DEFAULT,
                 str(Path.home() / ".ghcup" / "bin" / "ghc"),
                 "/usr/local/bin/ghc", "/opt/homebrew/bin/ghc"):
        # job-1646: is_file() raises PermissionError when a candidate's
        # parent dir is unreadable (e.g. /root/.ghcup for non-root).
        try:
            if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
                return cand
        except OSError:
            continue
    return None


GHC = _find_ghc()

REGRESSION_LABELS = [
    "REGRESSION-CODED-BOUND",
    "REGRESSION-FLAGS-TRUNC",
    "REGRESSION-FLAGS-UNKNOWN",
    "REGRESSION-NUL-STRING",
    "REGRESSION-EXPORT-VOID",
]

POSITIVE_LABELS = [
    "POSITIVE-DLL-VERIFIES",
    "POSITIVE-CODED-ROUNDTRIP",
    "POSITIVE-EXPORT-LOWER",
    "POSITIVE-NUL-US",
    "POSITIVE-WRAPPER-LOWER",
]

NEGATIVE_LABELS = [
    "NEGATIVE-FLAGS-CALLCONV",
    "NEGATIVE-FLAGS-MASKS",
    "NEGATIVE-NUL-FFI",
    "NEGATIVE-NUL-IMPORT",
    "NEGATIVE-VOID-FFI",
    "NEGATIVE-CODED-HEAD",
]


def probe_source() -> str:
    return PROBE


PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w190 CLR CIL writer P/Invoke triad probe: coded-index bounds on
-- the blob decoder, PInvokeMap flag validation, the #Strings NUL
-- funnel, and fail-closed FFI lowering across all modes.
module Main (main) where

import CilAst
  ( CilAssembly (..), CilInstr (..), CilMethod (..)
  , CilPInvoke (..)
  , CilType (..), CilTypeDef (..), CilTypeRef (..)
  , sysObject, version0000
  )
import CilBlobSig
  ( TypeDefOrRef (..)
  , decodeTypeSig
  , verifyMethodSigRoundtrip, verifyTypeSigRoundtrip
  )
import CilDllWriter (pinvokeFlagsCdecl, writeDll)
import ClrFfiLowering
  ( FfiMode (..), FfiPrim (..), FfiSafety (..)
  , isLeafDowncall, lowerFfi
  , loweredCalli, loweredHasSuppressGc, loweredReversePInvoke
  )
import PeCliVerifier (verifyDll)
import Data.List (isInfixOf)
import Data.Word (Word8)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

refuseWith :: String -> Either String a -> String -> IO Bool
refuseWith label res frag = case res of
  Right _ -> do
    hPutStrLn stderr (label ++ " unexpectedly succeeded")
    check label False
  Left why
    | frag `isInfixOf` why -> check label True
    | otherwise -> do
        hPutStrLn stderr (label ++ " misrefused: " ++ why)
        check label False

-- | Single-row resolver pair over one external reference.
blobRef :: CilTypeRef
blobRef = CilTypeRef (Just "mscorlib") "System" "Object"

blobResolver :: CilTypeRef -> Either String TypeDefOrRef
blobResolver ref
  | ref == blobRef = Right (TDORTypeRef 1)
  | otherwise = Left "w190probe: unlinked local type"

blobUnresolver :: TypeDefOrRef -> Either String CilTypeRef
blobUnresolver tdor = case tdor of
  TDORTypeRef 1 -> Right blobRef
  _ -> Left "w190probe: unknown type row"

-- | An unresolver that accepts every row: exposes decoder bounds the
-- strict unresolver would mask behind row lookup.
acceptAllUnresolver :: TypeDefOrRef -> Either String CilTypeRef
acceptAllUnresolver _ = Right (CilTypeRef Nothing "W190" "T")

-- | 5-byte little-endian extension form of 0x20000000 (above maxSigCount).
big5 :: [Word8]
big5 = [0xFF, 0x00, 0x00, 0x00, 0x20]

-- Regression: an oversized TypeDefOrRef coded index decoded cleanly
-- under a lenient unresolver.
regCodedBound :: IO Bool
regCodedBound = refuseWith "REGRESSION-CODED-BOUND"
  (decodeTypeSig acceptAllUnresolver ([0x12] ++ big5))
  "coded index"

-- | A single static P/Invoke leaf over one import.
leafMethod :: String -> CilPInvoke -> CilMethod
leafMethod name pinv = CilMethod
  { metName = name
  , metReturn = TInt32
  , metParams = []
  , metStatic = True
  , metPublic = True
  , metVirtual = False
  , metInitLocals = False
  , metLocals = []
  , metMaxStack = Nothing
  , metBody = []
  , metPInvoke = Just pinv
  , metUnmanagedCallersOnly = False
  }

-- | Minimal assembly holding one P/Invoke leaf.
leafAsm :: String -> String -> CilPInvoke -> CilAssembly
leafAsm asmName methName pinv = CilAssembly
  { caName = asmName
  , caVersion = version0000
  , caTypes =
      [ CilTypeDef
          { tdNamespace = "W190"
          , tdName = "Leaf"
          , tdPublic = True
          , tdSealed = False
          , tdAbstract = False
          , tdExtends = sysObject
          , tdFields = []
          , tdMethods = [leafMethod methName pinv]
          }
      ]
  , caEntryPoint = Nothing
  }

-- Regression: 17-bit flags encoded cleanly (silently truncated by u16).
regFlagsTrunc :: IO Bool
regFlagsTrunc = refuseWith "REGRESSION-FLAGS-TRUNC"
  (writeDll (leafAsm "W190Trunc" "f" (CilPInvoke "m" "e" 0x10203)))
  "16-bit"

-- Regression: unknown PInvokeMap bits encoded cleanly.
regFlagsUnknown :: IO Bool
regFlagsUnknown = refuseWith "REGRESSION-FLAGS-UNKNOWN"
  (writeDll (leafAsm "W190Unknown" "f" (CilPInvoke "m" "e" 0x0800)))
  "unknown"

-- Regression: a NUL-carrying method name encoded cleanly (the heap
-- entry would read back truncated at the NUL).
regNulString :: IO Bool
regNulString = refuseWith "REGRESSION-NUL-STRING"
  (writeDll (leafAsm "W190Nul" "a\0b" (CilPInvoke "m" "e" pinvokeFlagsCdecl)))
  "NUL"

-- Regression: a void export argument lowered cleanly.
regExportVoid :: IO Bool
regExportVoid = refuseWith "REGRESSION-EXPORT-VOID"
  (lowerFfi (FfiExport "cb" [FfiVoid] FfiInt))
  "void only in return position"

-- | Managed identity over int64 plus three P/Invoke leaves covering
-- the flag boundary: zero, the blessed cdecl leaf, and the largest
-- valid combination (NoMangle|Ansi|BestFitUseAssem|LastError|
-- CallConvFastcall|ThrowOnUnmappableUseAssem = 0x2567).
w190Assembly :: CilAssembly
w190Assembly = CilAssembly
  { caName = "W190Pinvoke"
  , caVersion = version0000
  , caTypes =
      [ CilTypeDef
          { tdNamespace = "W190"
          , tdName = "Pinvoke"
          , tdPublic = True
          , tdSealed = False
          , tdAbstract = False
          , tdExtends = sysObject
          , tdFields = []
          , tdMethods =
              [ identMethod
              , leafMethod "zero" (CilPInvoke "m" "e0" 0x0000)
              , leafMethod "cdecl" (CilPInvoke "m" "e1" pinvokeFlagsCdecl)
              , leafMethod "maxvalid" (CilPInvoke "m" "e2" 0x2567)
              ]
          }
      ]
  , caEntryPoint = Nothing
  }

identMethod :: CilMethod
identMethod = CilMethod
  { metName = "ident"
  , metReturn = TInt64
  , metParams = [("x", TInt64)]
  , metStatic = True
  , metPublic = True
  , metVirtual = False
  , metInitLocals = False
  , metLocals = []
  , metMaxStack = Nothing
  , metBody = [ILdArg 0, IRet]
  , metPInvoke = Nothing
  , metUnmanagedCallersOnly = False
  }

-- Positive: the joint boundary assembly encodes and verifies.
posDllVerifies :: IO Bool
posDllVerifies = case writeDll w190Assembly of
  Left why -> do
    hPutStrLn stderr ("encode refused: " ++ why)
    check "POSITIVE-DLL-VERIFIES" False
  Right dll -> case verifyDll dll of
    Left why -> do
      hPutStrLn stderr ("verify refused: " ++ why)
      check "POSITIVE-DLL-VERIFIES" False
    Right _ -> check "POSITIVE-DLL-VERIFIES" True

-- Positive: small coded indexes still decode and round-trip.
posCodedRoundtrip :: IO Bool
posCodedRoundtrip = case steps of
  Left why -> do
    hPutStrLn stderr ("roundtrip refused: " ++ why)
    check "POSITIVE-CODED-ROUNDTRIP" False
  Right _ -> check "POSITIVE-CODED-ROUNDTRIP" True
  where
    steps :: Either String ()
    steps = do
      _ <- verifyTypeSigRoundtrip blobResolver blobUnresolver
             (TClass blobRef)
      _ <- verifyTypeSigRoundtrip blobResolver blobUnresolver
             (TGenericInst (TClass blobRef) [TInt64])
      _ <- verifyMethodSigRoundtrip blobResolver blobUnresolver
             False 0 TInt64 [TInt64]
      Right ()

-- Positive: a non-void export lowers onto a reverse-P/Invoke stub.
posExportLower :: IO Bool
posExportLower =
  case lowerFfi (FfiExport "cb" [FfiInt] FfiInt) of
    Left why -> do
      hPutStrLn stderr ("export lower refused: " ++ why)
      check "POSITIVE-EXPORT-LOWER" False
    Right f -> check "POSITIVE-EXPORT-LOWER"
      (loweredReversePInvoke f
        && "reverse-PInvoke" `isInfixOf` loweredCalli f)

-- | Assembly whose only string constant carries an embedded NUL: the
-- #US heap is length-prefixed, so this must still encode and verify.
nulUsAssembly :: CilAssembly
nulUsAssembly = CilAssembly
  { caName = "W190NulUs"
  , caVersion = version0000
  , caTypes =
      [ CilTypeDef
          { tdNamespace = "W190"
          , tdName = "NulUs"
          , tdPublic = True
          , tdSealed = False
          , tdAbstract = False
          , tdExtends = sysObject
          , tdFields = []
          , tdMethods = [nulUsMethod]
          }
      ]
  , caEntryPoint = Nothing
  }

nulUsMethod :: CilMethod
nulUsMethod = CilMethod
  { metName = "str"
  , metReturn = TVoid
  , metParams = []
  , metStatic = True
  , metPublic = True
  , metVirtual = False
  , metInitLocals = False
  , metLocals = []
  , metMaxStack = Nothing
  , metBody = [ILdStr "a\0b", IPop, IRet]
  , metPInvoke = Nothing
  , metUnmanagedCallersOnly = False
  }

-- Positive: NUL-carrying #US user strings still encode and verify.
posNulUs :: IO Bool
posNulUs = case writeDll nulUsAssembly of
  Left why -> do
    hPutStrLn stderr ("NUL #US encode refused: " ++ why)
    check "POSITIVE-NUL-US" False
  Right dll -> case verifyDll dll of
    Left why -> do
      hPutStrLn stderr ("NUL #US verify refused: " ++ why)
      check "POSITIVE-NUL-US" False
    Right _ -> check "POSITIVE-NUL-US" True

-- Positive: a void-returning wrapper still lowers after the
-- checkFfiModeB3 wiring (only void *arguments* refuse).
posWrapperLower :: IO Bool
posWrapperLower =
  case lowerFfi (FfiWrapper "mk_cb" [] FfiVoid) of
    Left why -> do
      hPutStrLn stderr ("wrapper lower refused: " ++ why)
      check "POSITIVE-WRAPPER-LOWER" False
    Right f -> check "POSITIVE-WRAPPER-LOWER"
      (loweredReversePInvoke f && not (loweredHasSuppressGc f))

-- Negative: out-of-range calling conventions refuse.
negFlagsCallconv :: IO Bool
negFlagsCallconv = do
  a <- refuseWith "NEGATIVE-FLAGS-CALLCONV/win6"
    (writeDll (leafAsm "W190Cc6" "f" (CilPInvoke "m" "e" 0x0600)))
    "calling convention"
  b <- refuseWith "NEGATIVE-FLAGS-CALLCONV/win7"
    (writeDll (leafAsm "W190Cc7" "f" (CilPInvoke "m" "e" 0x0700)))
    "calling convention"
  check "NEGATIVE-FLAGS-CALLCONV" (a && b)

-- Negative: doubly-set best-fit / unmappable masks refuse.
negFlagsMasks :: IO Bool
negFlagsMasks = do
  a <- refuseWith "NEGATIVE-FLAGS-MASKS/bestfit"
    (writeDll (leafAsm "W190Bf" "f" (CilPInvoke "m" "e" 0x0030)))
    "best-fit"
  b <- refuseWith "NEGATIVE-FLAGS-MASKS/unmappable"
    (writeDll (leafAsm "W190Um" "f" (CilPInvoke "m" "e" 0x3000)))
    "unmappable"
  check "NEGATIVE-FLAGS-MASKS" (a && b)

-- Negative: NUL bytes in the FFI library and entry refuse at the front.
negNulFfi :: IO Bool
negNulFfi = do
  a <- refuseWith "NEGATIVE-NUL-FFI/lib"
    (lowerFfi (FfiDowncall FfiUnsafe "m\0" "f" [] FfiInt False))
    "NUL"
  b <- refuseWith "NEGATIVE-NUL-FFI/entry"
    (lowerFfi (FfiDowncall FfiUnsafe "m" "f\0" [] FfiInt False))
    "NUL"
  check "NEGATIVE-NUL-FFI" (a && b)

-- Negative: a NUL-carrying import module refuses at emission.
negNulImport :: IO Bool
negNulImport = refuseWith "NEGATIVE-NUL-IMPORT"
  (writeDll (leafAsm "W190NulMod" "f" (CilPInvoke "li\0b" "e" pinvokeFlagsCdecl)))
  "NUL"

-- Negative: void wrapper arguments refuse like void export arguments.
negVoidFfi :: IO Bool
negVoidFfi = refuseWith "NEGATIVE-VOID-FFI"
  (lowerFfi (FfiWrapper "mk_cb" [FfiVoid] FfiInt))
  "void only in return position"

-- Negative: oversized coded indexes refuse in every head position.
negCodedHead :: IO Bool
negCodedHead = do
  a <- refuseWith "NEGATIVE-CODED-HEAD/valuetype"
    (decodeTypeSig acceptAllUnresolver ([0x11] ++ big5))
    "coded index"
  b <- refuseWith "NEGATIVE-CODED-HEAD/genericinst"
    (decodeTypeSig acceptAllUnresolver ([0x15, 0x12] ++ big5 ++ [0x01, 0x08]))
    "coded index"
  check "NEGATIVE-CODED-HEAD" (a && b)

-- | An unsafe leaf still carries suppression with a cdecl calli.
leafShape :: IO Bool
leafShape =
  case lowerFfi (FfiDowncall FfiUnsafe "m" "puts" [FfiAddr] FfiInt False) of
    Left why -> do
      hPutStrLn stderr ("leaf lower refused: " ++ why)
      check "LEAF-SHAPE" False
    Right f -> check "LEAF-SHAPE"
      (loweredHasSuppressGc f && isLeafDowncall f
        && "cdecl" `isInfixOf` loweredCalli f)

main :: IO ()
main = do
  rs <- sequence
    [ regCodedBound, regFlagsTrunc, regFlagsUnknown
    , regNulString, regExportVoid
    , posDllVerifies, posCodedRoundtrip, posExportLower
    , posNulUs, posWrapperLower
    , negFlagsCallconv, negFlagsMasks, negNulFfi
    , negNulImport, negVoidFfi, negCodedHead
    , leafShape
    ]
  if and rs then exitSuccess else exitFailure
"""


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path]:
    """Compile the probe with strict warnings; return (build, binary)."""
    assert GHC is not None
    src = tmp / "W190Probe.hs"
    src.write_text(probe_source())
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "w190-probe"
    build = subprocess.run(
        [GHC, "--make", "-j4", "-O0", "-Wall", "-Werror", "-Wcompat",
         "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-Widentities", "-Wredundant-constraints",
         "-hide-all-packages",
         "-package", "base", "-package", "bytestring", "-package",
         "containers",
         "-inative-hs/clr", "-inative-hs/jstg",
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        cwd=ROOT, capture_output=True, text=True, timeout=900,
    )
    return build, binary


class MbW190ClrCilPinvokeTriad(unittest.TestCase):
    """CLR CIL writer P/Invoke hardening triad (w190)."""

    @classmethod
    def setUpClass(cls) -> None:
        if GHC is None:  # pragma: no cover - toolchain missing
            raise unittest.SkipTest("no pinned ghc available")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w190-"))
        cls.build, cls.binary = _build_probe(cls.tmp)
        cls.probe_run = None
        if cls.build.returncode == 0:
            cls.probe_run = subprocess.run(
                [str(cls.binary)], capture_output=True, text=True,
                timeout=600)

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def test_probe_builds_strict_clean(self) -> None:
        self.assertEqual(
            self.build.returncode, 0,
            "probe (-Wall -Werror + compat, -j4) build failed:\n"
            + self.build.stderr[-4000:])

    def test_probe_runs_green(self) -> None:
        assert self.probe_run is not None
        self.assertEqual(self.probe_run.returncode, 0,
                         "probe failed:\n" + self.probe_run.stdout
                         + self.probe_run.stderr)

    def test_regression_defects_now_refused(self) -> None:
        assert self.probe_run is not None
        for label in REGRESSION_LABELS:
            self.assertIn("PASS " + label, self.probe_run.stdout)

    def test_positive_valid_shapes(self) -> None:
        assert self.probe_run is not None
        for label in POSITIVE_LABELS:
            self.assertIn("PASS " + label, self.probe_run.stdout)

    def test_negative_refusals(self) -> None:
        assert self.probe_run is not None
        for label in NEGATIVE_LABELS:
            self.assertIn("PASS " + label, self.probe_run.stdout)

    def test_no_probe_failures(self) -> None:
        assert self.probe_run is not None
        self.assertNotIn("FAIL ", self.probe_run.stdout)

    def test_fix_source_pins(self) -> None:
        blob = (ROOT / "native-hs" / "clr" / "CilBlobSig.hs").read_text()
        writer = (ROOT / "native-hs" / "clr" / "CilDllWriter.hs").read_text()
        ffi = (ROOT / "native-hs" / "clr" / "ClrFfiLowering.hs").read_text()
        for pin in ("checkCodedCount",
                    "coded index exceeds 29-bit"):
            self.assertIn(pin, blob, "missing blob pin: " + pin)
        for pin in ("knownPInvokeMask",
                    "checkPInvokeFlags",
                    "NUL byte in #Strings entry",
                    "exceed 16-bit MappingFlags",
                    "unknown PInvokeMap bits"):
            self.assertIn(pin, writer, "missing writer pin: " + pin)
        for pin in ("checkFfiModeB3 mode0",
                    "NUL byte in FFI entry point",
                    "NUL byte in FFI library",
                    "void only in return position"):
            self.assertIn(pin, ffi, "missing ffi pin: " + pin)


if __name__ == "__main__":
    unittest.main()
