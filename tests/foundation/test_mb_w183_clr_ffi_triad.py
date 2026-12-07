#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: CLR FFI lowering + blob signatures (w183).

Owns the soundness fixes in ``native-hs/clr/ClrFfiLowering.hs`` and
``native-hs/clr/CilBlobSig.hs``:

* ``[SuppressGCTransition]`` is withheld whenever the errno channel is
  observed (``Marshal.GetLastPInvokeError`` needs the GC transition the
  suppression would remove);
* ``Addr#``/``ByteArray#`` pinning lifetimes are explicit per path
  (``INV-FFI-002``): unsafe leaves hold the ``(owner, byteOffset)``
  ``GCHandle``/``fixed`` anchor leaf-scoped, safe/interruptible
  downcalls hold it across ``enterSafeForeignCall`` /
  ``exitSafeForeignCall``;
* ``void`` in argument position refuses fail-closed (it is only valid
  as a return type);
* ECMA-335 signature counts and coded indexes that would exceed the
  29-bit compressed range (``0x1FFFFFFF``) refuse instead of emitting
  the 5-byte writer extension that ``PeCliVerifier`` rejects.

Triad layout (INV-QUAL-007), verified against ``PeCliVerifier``:

* regression: the exact previously-unsound shapes (unsafe+errno kept
  suppression, ``void`` argument lowered, oversized generic arity /
  ``TypeDefOrRef`` / ``MVAR`` encoded) now fail closed or lower clean;
* positive (+): unsafe leaves carry suppression with a ``cdecl`` calli
  and leaf-scoped pin note, safe downcalls bracket with a cross-call
  pin note, blob round-trips hold, and a joint assembly with a
  P/Invoke leaf verifies;
* negative (-): empty entry/library, private RTS symbols, ``void``
  arguments, truncated/invalid blobs, degenerate ``GENERICINST`` and
  oversized counts refuse closed.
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
                 PINNED_GHC_DEFAULT):
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


GHC = _find_ghc()

REGRESSION_LABELS = [
    "REGRESSION-ERRNO-NO-SUPPRESS",
    "REGRESSION-VOID-ARG-REFUSED",
    "REGRESSION-GENARITY-BOUND",
    "REGRESSION-TDOR-BOUND",
    "REGRESSION-MVAR-BOUND",
]

POSITIVE_LABELS = [
    "POSITIVE-UNSAFE-LEAF",
    "POSITIVE-SAFE-BRACKET",
    "POSITIVE-BLOB-ROUNDTRIP",
    "POSITIVE-DLL-VERIFIES",
]

NEGATIVE_LABELS = [
    "NEGATIVE-EMPTY-ENTRY",
    "NEGATIVE-EMPTY-LIB",
    "NEGATIVE-RTS",
    "NEGATIVE-TRUNCATED",
    "NEGATIVE-ZERO-GENERIC",
    "NEGATIVE-INVALID-PREFIX",
]


def probe_source() -> str:
    return PROBE


PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w183 CLR FFI triad probe: SuppressGCTransition selection, Addr#
-- pinning lifetimes (INV-FFI-002), and ECMA-335 blob limits.
module Main (main) where

import CilAst
  ( CilAssembly (..), CilInstr (..), CilLocal (..), CilMethod (..)
  , CilPInvoke (..)
  , CilType (..), CilTypeDef (..), CilTypeRef (..)
  , sysObject, version0000
  )
import CilBlobSig
  ( TypeDefOrRef (..)
  , decodeCompressedUInt, decodeTypeSig
  , encodeMethodDefSig, encodeSigCount, encodeTypeDefOrRef, encodeTypeSig
  , maxSigCount
  , verifyFieldSigRoundtrip, verifyLocalSigRoundtrip
  , verifyMethodSigRoundtrip, verifyTypeSigRoundtrip
  )
import CilDllWriter (pinvokeFlagsCdecl, writeDll)
import ClrFfiLowering
  ( FfiMode (..), FfiPrim (..), FfiSafety (..)
  , ffiCalliSig, isLeafDowncall, lowerFfi
  , loweredCalli, loweredEnterSafe, loweredHasSuppressGc
  , loweredNotes, loweredSupportsLastError
  )
import PeCliVerifier (verifyDll)
import Data.List (isInfixOf)
import Data.Word (Word8, Word32)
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
  | otherwise = Left "w183probe: unlinked local type"

blobUnresolver :: TypeDefOrRef -> Either String CilTypeRef
blobUnresolver tdor = case tdor of
  TDORTypeRef 1 -> Right blobRef
  _ -> Left "w183probe: unknown type row"

-- Regression: unsafe+errno must NOT carry SuppressGCTransition.
regErrnoNoSuppress :: IO Bool
regErrnoNoSuppress =
  case lowerFfi (FfiDowncall FfiUnsafe "libc" "open"
                  [FfiAddr, FfiInt] FfiInt True) of
    Left why -> do
      hPutStrLn stderr ("errno lower refused: " ++ why)
      check "REGRESSION-ERRNO-NO-SUPPRESS" False
    Right f -> check "REGRESSION-ERRNO-NO-SUPPRESS"
      (not (loweredHasSuppressGc f)
        && loweredSupportsLastError f
        && not (isLeafDowncall f)
        && any ("errno" `isInfixOf`) (loweredNotes f))

-- Regression: void in argument position refuses fail-closed.
regVoidArg :: IO Bool
regVoidArg = refuseWith "REGRESSION-VOID-ARG-REFUSED"
  (lowerFfi (FfiDowncall FfiUnsafe "m" "f" [FfiInt, FfiVoid] FfiInt False))
  "void only in return position"

-- Regression: oversized generic arity refuses (29-bit bound).
regGenArity :: IO Bool
regGenArity = refuseWith "REGRESSION-GENARITY-BOUND"
  (encodeMethodDefSig blobResolver False 0x20000000 TInt64 [])
  "29-bit"

-- Regression: oversized TypeDefOrRef coded index refuses.
regTdor :: IO Bool
regTdor = refuseWith "REGRESSION-TDOR-BOUND"
  (encodeTypeDefOrRef (TDORTypeRef 0x08000000))
  "29-bit"

-- Regression: oversized MVAR number refuses.
regMvar :: IO Bool
regMvar = refuseWith "REGRESSION-MVAR-BOUND"
  (encodeTypeSig blobResolver (TMVar 0xFFFFFFFF))
  "29-bit"

-- Positive: unsafe leaf carries suppression, cdecl calli, pin note.
posUnsafeLeaf :: IO Bool
posUnsafeLeaf =
  case lowerFfi (FfiDowncall FfiUnsafe "m" "abs" [FfiInt] FfiInt False) of
    Left why -> do
      hPutStrLn stderr ("unsafe leaf refused: " ++ why)
      check "POSITIVE-UNSAFE-LEAF" False
    Right f -> check "POSITIVE-UNSAFE-LEAF"
      (loweredHasSuppressGc f
        && not (loweredSupportsLastError f)
        && not (loweredEnterSafe f)
        && isLeafDowncall f
        && "cdecl" `isInfixOf` loweredCalli f
        && loweredCalli f == ffiCalliSig [FfiInt] FfiInt
        && any ("GCHandle" `isInfixOf`) (loweredNotes f)
        && any ("INV-FFI-002" `isInfixOf`) (loweredNotes f))

-- Positive: safe downcall brackets and pins across the transition.
posSafeBracket :: IO Bool
posSafeBracket =
  case lowerFfi (FfiDowncall FfiSafe "m" "read"
                  [FfiAddr, FfiInt] FfiInt False) of
    Left why -> do
      hPutStrLn stderr ("safe lower refused: " ++ why)
      check "POSITIVE-SAFE-BRACKET" False
    Right f -> check "POSITIVE-SAFE-BRACKET"
      (not (loweredHasSuppressGc f)
        && loweredSupportsLastError f
        && loweredEnterSafe f
        && not (isLeafDowncall f)
        && any ("enterSafeForeignCall" `isInfixOf`) (loweredNotes f)
        && any ("MaskFrame" `isInfixOf`) (loweredNotes f)
        && any ("across enterSafeForeignCall" `isInfixOf`)
             (loweredNotes f)
        && any ("INV-FFI-002" `isInfixOf`) (loweredNotes f))

-- Positive: blob round-trips hold with empty remainders.
posBlobRoundtrip :: IO Bool
posBlobRoundtrip = case steps of
  Left why -> do
    hPutStrLn stderr ("roundtrip refused: " ++ why)
    check "POSITIVE-BLOB-ROUNDTRIP" False
  Right _ -> check "POSITIVE-BLOB-ROUNDTRIP" True
  where
    steps :: Either String ()
    steps = do
      _ <- verifyTypeSigRoundtrip blobResolver blobUnresolver TInt64
      _ <- verifyTypeSigRoundtrip blobResolver blobUnresolver
             (TGenericInst (TClass blobRef) [TInt64, TString])
      _ <- verifyMethodSigRoundtrip blobResolver blobUnresolver
             False 0 TInt64 [TInt64, TString]
      _ <- verifyFieldSigRoundtrip blobResolver blobUnresolver TInt64
      _ <- verifyLocalSigRoundtrip blobResolver blobUnresolver
             [CilLocal TInt64 True, CilLocal TString False]
      _ <- verifySigCount maxSigCount
      Right ()
    verifySigCount :: Word32 -> Either String ()
    verifySigCount n = case encodeSigCount n of
      Left why -> Left ("maxSigCount encode: " ++ why)
      Right _ -> Right ()

-- | Managed identity over int64 plus a blittable P/Invoke leaf.
dupMethod :: String -> CilMethod
dupMethod name = CilMethod
  { metName = name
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

pinvokeMethod :: CilMethod
pinvokeMethod = CilMethod
  { metName = "puts"
  , metReturn = TInt32
  , metParams = [("s", TNativeInt)]
  , metStatic = True
  , metPublic = True
  , metVirtual = False
  , metInitLocals = False
  , metLocals = []
  , metMaxStack = Nothing
  , metBody = []
  , metPInvoke = Just (CilPInvoke "libc" "puts" pinvokeFlagsCdecl)
  , metUnmanagedCallersOnly = False
  }

w183Assembly :: CilAssembly
w183Assembly = CilAssembly
  { caName = "W183Ffi"
  , caVersion = version0000
  , caTypes =
      [ CilTypeDef
          { tdNamespace = "W183"
          , tdName = "Ffi"
          , tdPublic = True
          , tdSealed = False
          , tdAbstract = False
          , tdExtends = sysObject
          , tdFields = []
          , tdMethods = [dupMethod "dupA", dupMethod "dupB", pinvokeMethod]
          }
      ]
  , caEntryPoint = Nothing
  }

-- Positive: the joint assembly encodes and verifies.
posDllVerifies :: IO Bool
posDllVerifies = case writeDll w183Assembly of
  Left why -> do
    hPutStrLn stderr ("encode refused: " ++ why)
    check "POSITIVE-DLL-VERIFIES" False
  Right dll -> case verifyDll dll of
    Left why -> do
      hPutStrLn stderr ("verify refused: " ++ why)
      check "POSITIVE-DLL-VERIFIES" False
    Right _ -> check "POSITIVE-DLL-VERIFIES" True

-- Negative: empty entry point refuses.
negEmptyEntry :: IO Bool
negEmptyEntry = refuseWith "NEGATIVE-EMPTY-ENTRY"
  (lowerFfi (FfiDowncall FfiUnsafe "m" "" [FfiInt] FfiInt False))
  "refuses empty FFI entry point"

-- Negative: empty library refuses.
negEmptyLib :: IO Bool
negEmptyLib = refuseWith "NEGATIVE-EMPTY-LIB"
  (lowerFfi (FfiDowncall FfiUnsafe "" "puts" [FfiAddr] FfiInt False))
  "refuses empty FFI library"

-- Negative: private GHC RTS symbol refuses.
negRts :: IO Bool
negRts = refuseWith "NEGATIVE-RTS"
  (lowerFfi (FfiDowncall FfiUnsafe "rts" "StgClosure_apply"
              [FfiAddr] FfiAddr False))
  "private GHC RTS symbol"

-- Negative: truncated and corrupt blobs refuse.
negTruncated :: IO Bool
negTruncated = do
  a <- refuseWith "NEGATIVE-TRUNCATED/empty"
    (decodeCompressedUInt ([] :: [Word8]))
    "truncated"
  b <- refuseWith "NEGATIVE-TRUNCATED/short5"
    (decodeCompressedUInt ([0xFF] :: [Word8]))
    "truncated"
  c <- refuseWith "NEGATIVE-TRUNCATED/class"
    (decodeTypeSig blobUnresolver ([0x12] :: [Word8]))
    "truncated"
  check "NEGATIVE-TRUNCATED" (a && b && c)

-- Negative: degenerate empty GENERICINST refuses on both sides.
negZeroGeneric :: IO Bool
negZeroGeneric = do
  a <- refuseWith "NEGATIVE-ZERO-GENERIC/decode"
    (decodeTypeSig blobUnresolver
      ([0x15, 0x12, 0x05, 0x00] :: [Word8]))
    "at least one argument"
  b <- refuseWith "NEGATIVE-ZERO-GENERIC/encode"
    (encodeTypeSig blobResolver
      (TGenericInst (TClass blobRef) []))
    "at least one argument"
  check "NEGATIVE-ZERO-GENERIC" (a && b)

-- Negative: invalid compressed prefix refuses.
negInvalidPrefix :: IO Bool
negInvalidPrefix = refuseWith "NEGATIVE-INVALID-PREFIX"
  (decodeCompressedUInt ([0xF0] :: [Word8]))
  "invalid"

main :: IO ()
main = do
  rs <- sequence
    [ regErrnoNoSuppress, regVoidArg, regGenArity, regTdor, regMvar
    , posUnsafeLeaf, posSafeBracket, posBlobRoundtrip, posDllVerifies
    , negEmptyEntry, negEmptyLib, negRts
    , negTruncated, negZeroGeneric, negInvalidPrefix
    ]
  if and rs then exitSuccess else exitFailure
"""


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path]:
    """Compile the probe with strict warnings; return (build, binary)."""
    assert GHC is not None
    src = tmp / "W183Probe.hs"
    src.write_text(probe_source())
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "w183-probe"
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


class MbW183ClrFfiTriad(unittest.TestCase):
    """CLR FFI lowering + blob signature triad (w183)."""

    @classmethod
    def setUpClass(cls) -> None:
        if GHC is None:  # pragma: no cover - toolchain missing
            raise unittest.SkipTest("no pinned ghc available")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w183-"))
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

    def test_regression_soundness_fixes(self) -> None:
        assert self.probe_run is not None
        for label in REGRESSION_LABELS:
            self.assertIn("PASS " + label, self.probe_run.stdout)

    def test_positive_valid_lowering(self) -> None:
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
        ffi = (ROOT / "native-hs" / "clr" / "ClrFfiLowering.hs").read_text()
        blob = (ROOT / "native-hs" / "clr" / "CilBlobSig.hs").read_text()
        for pin in ("not errno",
                    "void only in return position",
                    "INV-FFI-002",
                    "SuppressGCTransition withheld",
                    "across enterSafeForeignCall"):
            self.assertIn(pin, ffi, "missing FFI pin: " + pin)
        for pin in ("maxSigCount",
                    "29-bit compressed range",
                    "encodeSigCount"):
            self.assertIn(pin, blob, "missing blob pin: " + pin)


if __name__ == "__main__":
    unittest.main()
