#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: CLR signature decoding + single-cap gate (w186).

Owns the hardening fixes in ``native-hs/clr/CilAst.hs``,
``native-hs/clr/CilBlobSig.hs`` and ``native-hs/clr/ClrAotSingleCapOpt.hs``:

* signature decoders refuse calling-convention bytes outside the Day-1
  set (``DEFAULT`` + ``HASTHIS`` + ``GENERIC``), a ``GENERIC`` bit with
  a zero arity, and counts/arities wider than the 29-bit compressed
  range (only expressible through the non-standard 5-byte writer
  extension, which ``decodeCompressedUInt`` still accepts for heap
  lengths);
* the startup capability check accumulates digits in ``Integer`` so a
  ``-N<k>`` wider than 64 bits cannot wrap to ``1`` and slip through;
* a machine-checked ``verifySingleCapImage`` verdict ties the link-time
  gate, the runtime refusal, the frozen-capability guard, and a deep
  ``volatile`` scan together, closing the ``ITail``-nested barrier hole
  that escapes both stripping and top-level telemetry.

Triad layout (INV-QUAL-007):

* regression: the exact previously-accepted shapes (``GENERIC`` + zero
  arity, 5-byte arity, ``VARARG`` convention, ``2^64 + 1`` capability,
  ``ITail``-nested barrier invisible to the telemetry) now fail closed
  or are demonstrably caught;
* positive (+): standard signature round-trips (including
  ``HASTHIS`` + ``GENERIC``), the ``maxSigCount`` boundary, the raw
  5-byte extension contract, stripped-image verification, and accepted
  runtime vectors;
* negative (-): unsupported conventions, degenerate/wide arities and
  counts, wrapped/multi capabilities, and unsound images refuse closed.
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
    "REGRESSION-GENERIC-ZERO-ARITY",
    "REGRESSION-BIG-ARITY",
    "REGRESSION-BAD-CONV",
    "REGRESSION-CAP-WRAP",
    "REGRESSION-TAIL-VOLATILE-HOLE",
]

POSITIVE_LABELS = [
    "POSITIVE-SIG-ROUNDTRIP",
    "POSITIVE-MAX-SIGCOUNT",
    "POSITIVE-AOT-STRIPPED-VERIFIES",
    "POSITIVE-RT-ACCEPTS",
]

NEGATIVE_LABELS = [
    "NEGATIVE-CONV",
    "NEGATIVE-ARITY",
    "NEGATIVE-WIDE-COUNTS",
    "NEGATIVE-RUNTIME",
    "NEGATIVE-IMAGE",
]


def probe_source() -> str:
    return PROBE


PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w186 CLR signature/gate triad probe: decoder refusal of invalid
-- compressed-uint shapes and generic arities, wrap-safe startup cap
-- parsing, and machine-checked single-cap image verdicts.
module Main (main) where

import CilAst
  ( CilAssembly (..), CilInstr (..), CilLocal (..), CilMethod (..)
  , CallSite (..)
  , CilType (..), CilTypeDef (..), CilTypeRef (..)
  , hasVolatileDeep, sysObject, version0000
  )
import CilBlobSig
  ( TypeDefOrRef (..)
  , decodeCompressedUInt, decodeLocalVarSig, decodeMethodDefSig
  , decodePropertySig, decodeTypeSig
  , encodeCompressedUInt, encodePropertySig
  , encodeSigCount
  , maxSigCount
  , verifyFieldSigRoundtrip, verifyLocalSigRoundtrip
  , verifyMethodSigRoundtrip, verifyTypeSigRoundtrip
  )
import ClrAotSingleCapOpt
  ( checkRuntimeSingleCap, countVolatileBarriers, hasSingleCapGuard
  , optimizeCilForAotSingleCap, singleCapSavings, verifySingleCapImage
  )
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
  | otherwise = Left "w186probe: unlinked local type"

blobUnresolver :: TypeDefOrRef -> Either String CilTypeRef
blobUnresolver tdor = case tdor of
  TDORTypeRef 1 -> Right blobRef
  _ -> Left "w186probe: unknown type row"

-- 5-byte little-endian extension form of 0x20000000 (above maxSigCount).
big5 :: [Word8]
big5 = [0xFF, 0x00, 0x00, 0x00, 0x20]

-- Regression: GENERIC bit with a zero arity decoded cleanly before
-- (convention GENERIC, arity 0, 0 params, int32 return).
regGenericZeroArity :: IO Bool
regGenericZeroArity = refuseWith "REGRESSION-GENERIC-ZERO-ARITY"
  (decodeMethodDefSig blobUnresolver ([0x10, 0x00, 0x00, 0x08] :: [Word8]))
  "positive arity"

-- Regression: a 29-bit-busting arity via the 5-byte extension decoded.
regBigArity :: IO Bool
regBigArity = refuseWith "REGRESSION-BIG-ARITY"
  (decodeMethodDefSig blobUnresolver ([0x10] ++ big5 ++ [0x00, 0x08]))
  "29-bit"

-- Regression: VARARG convention decoded under the wrong convention.
regBadConv :: IO Bool
regBadConv = refuseWith "REGRESSION-BAD-CONV"
  (decodeMethodDefSig blobUnresolver ([0x05, 0x00, 0x08] :: [Word8]))
  "calling convention"

-- Regression: 2^64 + 1 wraps to 1 in a fixed-width parse and was
-- accepted as a single capability.
regCapWrap :: IO Bool
regCapWrap = refuseWith "REGRESSION-CAP-WRAP"
  (checkRuntimeSingleCap ["-N18446744073709551617"])
  "refusing -N18446744073709551617"

-- | A method whose barrier nests inside @tail.@.
tailCallSite :: CallSite
tailCallSite = CallSite sysObject "m" False [] TVoid []

tailMethod :: CilMethod
tailMethod = CilMethod
  { metName = "tail"
  , metReturn = TVoid
  , metParams = []
  , metStatic = True
  , metPublic = True
  , metVirtual = False
  , metInitLocals = False
  , metLocals = []
  , metMaxStack = Nothing
  , metBody = [ITail (IVolatile (ICall tailCallSite)), IRet]
  , metPInvoke = Nothing
  , metUnmanagedCallersOnly = False
  }

tailAsm :: CilAssembly
tailAsm = CilAssembly "W186Tail" version0000
  [CilTypeDef "W186" "K" True True False sysObject [] [tailMethod]]
  Nothing

bodiesOf :: CilAssembly -> [CilInstr]
bodiesOf asm = [i | t <- caTypes asm, m <- tdMethods t, i <- metBody m]

-- Regression: the ITail-nested barrier is invisible to the top-level
-- telemetry and survives the strip pass, so the old "stripped" story
-- was unsound for this shape. The new deep scan sees the survivor.
regTailVolatileHole :: IO Bool
regTailVolatileHole =
  let stripped = optimizeCilForAotSingleCap True ["-N1"] tailAsm
  in check "REGRESSION-TAIL-VOLATILE-HOLE"
    (countVolatileBarriers tailAsm == 0
      && hasVolatileDeep (bodiesOf tailAsm)
      && countVolatileBarriers stripped == 0
      && hasVolatileDeep (bodiesOf stripped))

-- | A method with top-level barriers (strippable positions).
barMethod :: CilMethod
barMethod = CilMethod
  { metName = "bar"
  , metReturn = TVoid
  , metParams = []
  , metStatic = True
  , metPublic = True
  , metVirtual = False
  , metInitLocals = False
  , metLocals = []
  , metMaxStack = Nothing
  , metBody = [IVolatile INop, IVolatile INop, IRet]
  , metPInvoke = Nothing
  , metUnmanagedCallersOnly = False
  }

barAsm :: CilAssembly
barAsm = CilAssembly "W186Bar" version0000
  [CilTypeDef "W186" "K" True True False sysObject [] [barMethod]]
  Nothing

-- Positive: standard round-trips hold, including HASTHIS + GENERIC.
posSigRoundtrip :: IO Bool
posSigRoundtrip = case steps of
  Left why -> do
    hPutStrLn stderr ("roundtrip refused: " ++ why)
    check "POSITIVE-SIG-ROUNDTRIP" False
  Right _ -> check "POSITIVE-SIG-ROUNDTRIP" True
  where
    steps :: Either String ()
    steps = do
      _ <- verifyTypeSigRoundtrip blobResolver blobUnresolver TInt64
      _ <- verifyTypeSigRoundtrip blobResolver blobUnresolver
             (TGenericInst (TClass blobRef) [TInt64, TString])
      _ <- verifyMethodSigRoundtrip blobResolver blobUnresolver
             False 0 TInt64 [TInt64, TString]
      _ <- verifyMethodSigRoundtrip blobResolver blobUnresolver
             True 2 (TMVar 0) [TMVar 1]
      _ <- verifyFieldSigRoundtrip blobResolver blobUnresolver TInt64
      _ <- verifyLocalSigRoundtrip blobResolver blobUnresolver
             [CilLocal TInt64 True, CilLocal TString False]
      propBytes <- encodePropertySig blobResolver True TInt64 [TInt32]
      case decodePropertySig blobUnresolver propBytes of
        Left why -> Left ("property roundtrip: " ++ why)
        Right (hasThis, ret, params, rest)
          | hasThis && ret == TInt64 && params == [TInt32]
              && null rest -> Right ()
          | otherwise -> Left "property roundtrip mismatch"

-- Positive: the maxSigCount boundary encodes, and the raw 5-byte
-- writer extension still decodes at the compressed-uint layer (the
-- Tier6 contract, unchanged).
posMaxSigCount :: IO Bool
posMaxSigCount = case steps of
  Left why -> do
    hPutStrLn stderr ("boundary refused: " ++ why)
    check "POSITIVE-MAX-SIGCOUNT" False
  Right _ -> check "POSITIVE-MAX-SIGCOUNT" True
  where
    steps :: Either String ()
    steps = do
      _ <- encodeSigCount maxSigCount
      case decodeCompressedUInt (encodeCompressedUInt 0x20000000) of
        Left why -> Left ("5-byte extension: " ++ why)
        Right (got, rest)
          | got == 0x20000000 && null rest -> Right ()
          | otherwise -> Left "5-byte extension mismatch"

-- Positive: a stripped top-level-barrier image verifies end to end.
posAotStrippedVerifies :: IO Bool
posAotStrippedVerifies =
  let stripped = optimizeCilForAotSingleCap True ["-N1"] barAsm
  in check "POSITIVE-AOT-STRIPPED-VERIFIES"
    (countVolatileBarriers barAsm == 2
      && singleCapSavings True ["-N1"] barAsm == 2
      && countVolatileBarriers stripped == 0
      && hasSingleCapGuard stripped
      && verifySingleCapImage True ["-N1"] [] stripped == Right ())

-- Positive: default, -N1, leading-zero -N01, and wrapped vectors pass.
posRtAccepts :: IO Bool
posRtAccepts = check "POSITIVE-RT-ACCEPTS"
  (checkRuntimeSingleCap [] == Right ()
    && checkRuntimeSingleCap ["-N1"] == Right ()
    && checkRuntimeSingleCap ["-N01"] == Right ()
    && checkRuntimeSingleCap ["+RTS", "-N1", "-RTS"] == Right ())

-- Negative: unsupported calling conventions refuse.
negConv :: IO Bool
negConv = do
  a <- refuseWith "NEGATIVE-CONV/vararg"
    (decodeMethodDefSig blobUnresolver ([0x05, 0x00, 0x08] :: [Word8]))
    "calling convention"
  b <- refuseWith "NEGATIVE-CONV/explicit"
    (decodeMethodDefSig blobUnresolver ([0x40, 0x00, 0x08] :: [Word8]))
    "calling convention"
  check "NEGATIVE-CONV" (a && b)

-- Negative: degenerate and wide-open arities refuse.
negArity :: IO Bool
negArity = do
  a <- refuseWith "NEGATIVE-ARITY/generic-zero"
    (decodeMethodDefSig blobUnresolver ([0x10, 0x00, 0x00, 0x08] :: [Word8]))
    "positive arity"
  b <- refuseWith "NEGATIVE-ARITY/big-arity"
    (decodeMethodDefSig blobUnresolver ([0x10] ++ big5 ++ [0x00, 0x08]))
    "29-bit"
  c <- refuseWith "NEGATIVE-ARITY/big-count"
    (decodeMethodDefSig blobUnresolver ([0x00] ++ big5 ++ [0x08]))
    "29-bit"
  check "NEGATIVE-ARITY" (a && b && c)

-- Negative: wide-open counts in TMVAR, locals, and GENERICINST refuse.
negWideCounts :: IO Bool
negWideCounts = do
  a <- refuseWith "NEGATIVE-WIDE-COUNTS/mvar"
    (decodeTypeSig blobUnresolver ([0x1E] ++ big5))
    "29-bit"
  b <- refuseWith "NEGATIVE-WIDE-COUNTS/locals"
    (decodeLocalVarSig blobUnresolver ([0x07] ++ big5))
    "29-bit"
  c <- refuseWith "NEGATIVE-WIDE-COUNTS/genericinst"
    (decodeTypeSig blobUnresolver ([0x15, 0x12, 0x05] ++ big5))
    "29-bit"
  d <- refuseWith "NEGATIVE-WIDE-COUNTS/zero-args"
    (decodeTypeSig blobUnresolver ([0x15, 0x12, 0x05, 0x00] :: [Word8]))
    "at least one argument"
  check "NEGATIVE-WIDE-COUNTS" (a && b && c && d)

-- Negative: wrapped, multi, and bare capabilities refuse.
negRuntime :: IO Bool
negRuntime = do
  a <- refuseWith "NEGATIVE-RUNTIME/wrap"
    (checkRuntimeSingleCap ["-N18446744073709551617"])
    "refusing -N18446744073709551617"
  b <- refuseWith "NEGATIVE-RUNTIME/N2"
    (checkRuntimeSingleCap ["-N2"])
    "refusing -N2"
  c <- refuseWith "NEGATIVE-RUNTIME/bareN"
    (checkRuntimeSingleCap ["-N"])
    "refusing -N"
  d <- refuseWith "NEGATIVE-RUNTIME/N0"
    (checkRuntimeSingleCap ["-N0"])
    "refusing -N0"
  check "NEGATIVE-RUNTIME" (a && b && c && d)

-- Negative: unsound images refuse the single-cap verdict.
negImage :: IO Bool
negImage = do
  let stripped = optimizeCilForAotSingleCap True ["-N1"] barAsm
      tailStripped = optimizeCilForAotSingleCap True ["-N1"] tailAsm
  a <- refuseWith "NEGATIVE-IMAGE/tail-survivor"
    (verifySingleCapImage True ["-N1"] [] tailStripped)
    "survives stripping"
  b <- refuseWith "NEGATIVE-IMAGE/no-guard"
    (verifySingleCapImage True ["-N1"] [] barAsm)
    "guard missing"
  c <- refuseWith "NEGATIVE-IMAGE/gate-closed"
    (verifySingleCapImage False ["-N1"] [] stripped)
    "not a frozen single-cap"
  d <- refuseWith "NEGATIVE-IMAGE/runtime-N2"
    (verifySingleCapImage True ["-N1"] ["-N2"] stripped)
    "refusing -N2"
  check "NEGATIVE-IMAGE" (a && b && c && d)

main :: IO ()
main = do
  rs <- sequence
    [ regGenericZeroArity, regBigArity, regBadConv, regCapWrap
    , regTailVolatileHole
    , posSigRoundtrip, posMaxSigCount
    , posAotStrippedVerifies, posRtAccepts
    , negConv, negArity, negWideCounts, negRuntime, negImage
    ]
  if and rs then exitSuccess else exitFailure
"""


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path]:
    """Compile the probe with strict warnings; return (build, binary)."""
    assert GHC is not None
    src = tmp / "W186Probe.hs"
    src.write_text(probe_source())
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "w186-probe"
    build = subprocess.run(
        [GHC, "--make", "-j4", "-O0", "-Wall", "-Werror", "-Wcompat",
         "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-Widentities", "-Wredundant-constraints",
         "-hide-all-packages",
         "-package", "base", "-package", "containers", "-package",
         "filepath",
         "-inative-hs/clr",
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        cwd=ROOT, capture_output=True, text=True, timeout=900,
    )
    return build, binary


class MbW186ClrSigTriad(unittest.TestCase):
    """CLR signature decoding + single-cap gate triad (w186)."""

    @classmethod
    def setUpClass(cls) -> None:
        if GHC is None:  # pragma: no cover - toolchain missing
            raise unittest.SkipTest("no pinned ghc available")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w186-"))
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
        ast = (ROOT / "native-hs" / "clr" / "CilAst.hs").read_text()
        blob = (ROOT / "native-hs" / "clr" / "CilBlobSig.hs").read_text()
        gate = (ROOT / "native-hs" / "clr"
                / "ClrAotSingleCapOpt.hs").read_text()
        for pin in ("hasVolatileDeep",
                    "Note [Volatile Strippability]"):
            self.assertIn(pin, ast, "missing AST pin: " + pin)
        for pin in ("checkSigCount",
                    "checkMethodCallConv",
                    "checkGenericArity",
                    "unsupported method calling convention",
                    "positive arity"):
            self.assertIn(pin, blob, "missing blob pin: " + pin)
        for pin in ("verifySingleCapImage",
                    "capValue",
                    "survives stripping",
                    "guard missing",
                    "2^64 + 1"):
            self.assertIn(pin, gate, "missing gate pin: " + pin)


if __name__ == "__main__":
    unittest.main()
