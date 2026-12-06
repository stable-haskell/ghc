#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: LLVM/CLR bit-manipulation + narrowing parity (w156).

Defect (fixed in this slice, owned files ``native-hs/llvm/`` and
``native-hs/clr/``): two real-primop families GHC emits for ordinary
``.hs`` bit-twiddling and fixed-width integral code refused loudly on
exactly one backend each, so no single real document using them could
lower on both targets:

* LLVM ``MstgToLlvmBitcode.lowerPrimop`` had no ``bitReverse#`` family
  (``bitReverse#``/``8#``/``16#``/``32#``/``64#``, emitted for
  ``Data.Bits.bitReverse``) and no width-implied ``byteSwap#`` alias:
  every use died at ``unsupported primop``. The declaration table
  (``bitIntrinDecl``) likewise rejected ``llvm.bitreverse.*``.
* CLR ``JstgToCil.convTable`` had no in-place *signed* narrowings
  (``narrow8Int#``/``narrow16Int#``/``narrow32Int#``, which GHC emits
  to normalize every ``Int8#``/``Int16#``/``Int32#`` result): every
  use died at ``unknown primop``. Only the unsigned ``narrow8/16/32Word#``
  masks existed, and a mask is the wrong operation for signed lanes
  (it keeps the high bits zero, mis-signing negatives).

Fix (same owned files):

* LLVM: ``bitReverse#``/``8/16/32/64#`` lower through the matching
  ``llvm.bitreverse.iN`` intrinsic (``bitReverse`` helper, narrow
  widths reversing the low ``w`` bits exactly like GHC), ``byteSwap#``
  aliases the 64-bit ``byteSwap`` lane, and ``bitIntrinDecl`` declares
  the ``llvm.bitreverse.iN`` prototype once per module. See
  Note [Canonical Bit-Manipulation Lowering] there.
* CLR: ``narrow8Int#``/``narrow16Int#``/``narrow32Int#`` lower to the
  single truncating conversions ``conv.i1``/``conv.i2``/``conv.i4``
  staying in ``TInt64`` (truncate, then sign-extend -- exactly the
  LLVM ``narrowInt CSExt`` lane). See Note [Signed Narrowing Primops].

Triad layout (INV-QUAL-007), all on self-authored in-memory JSTG
fixtures (never the canonical kernels, INV-TEST-004):

* regression: ``bitReverse64#`` (LLVM) previously died at
  ``unsupported primop`` and ``narrow8Int#`` (CLR) previously died at
  ``unknown primop``; both now lower with the exact intrinsic /
  conversion present in the shown output;
* positive (+): the remaining widths lower -- ``bitReverse#``/``8#``/
  ``16#``/``32#`` plus the ``byteSwap#`` alias on LLVM;
  ``narrow16Int#``/``narrow32Int#`` on CLR;
* negative (-): a genuinely unknown primop (``frobNicate#``) and an
  arity-violating use (two arguments to a one-argument primop) still
  refuse loudly on *both* backends, never a silent stub.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PARENT_JSTG = Path("/Users/angerman/Projects/zw3rk/jvm-ghc/native-hs/jstg")

# Pinned GHC default (Makefile ``PINNED_GHC ?= ...``); ``$PINNED_GHC``
# and ``PATH`` win when present.
PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzgvxdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)


def find_ghc() -> str | None:
    """Resolve a real ``ghc`` or return None (probe legs skip)."""
    candidates = [os.environ.get("PINNED_GHC"), shutil.which("ghc"),
                  PINNED_GHC_DEFAULT]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


GHC = find_ghc()

PROBE = """-- SPDX-License-Identifier: Apache-2.0
-- | w156 parity probe: bit-reversal (LLVM) and signed narrowing (CLR).
module Main (main) where

import Data.List (isInfixOf)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import Jstg.Ast
import qualified JstgToCil as CLR
import qualified MstgToLlvmBitcode as LLVM

gIdent :: String -> AstIdent
gIdent n =
  AstIdent BindingEntity (Just "w156") (Just "Parity") "v" n Nothing Nothing

topBox :: String -> AstBinder
topBox n = AstBinder (gIdent n) [AstRep "lifted"] (Just True)

topWord64 :: String -> AstBinder
topWord64 n = AstBinder (gIdent n) [AstRep "word64"] (Just True)

wordLit :: Integer -> AstArg
wordLit k = AstLitArg (NumberLiteral "word" (show k))

intLit :: Integer -> AstArg
intLit k = AstLitArg (NumberLiteral "int" (show k))

llvmDoc :: String -> String -> [AstArg] -> AstDoc
llvmDoc name prim args = AstDoc
  "2.2-draft" "w156" "Parity" []
  [AstBindGroup False [AstBind (topWord64 name) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "current" [] []
      (AstOp (PrimOp prim) args [AstRep "word64"] Nothing)
      (Just [AstRep "word64"]) Nothing

clrDoc :: String -> String -> String -> [AstArg] -> AstDoc
clrDoc name prim rep args = AstDoc
  "2.2-draft" "w156" "Parity" []
  [AstBindGroup False [AstBind (topBox name) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "current" [] []
      (AstOp (PrimOp prim) args [AstRep rep] Nothing)
      (Just [AstRep rep]) Nothing

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

llvmLowersWith :: String -> String -> [AstArg] -> String -> IO Bool
llvmLowersWith label prim args needle =
  case LLVM.lowerDoc (llvmDoc ("w156" ++ label) prim args) of
    Right modul -> return (needle `isInfixOf` show modul)
    Left err -> do
      hPutStrLn stderr ("llvm refuse: " ++ err)
      return False

llvmRefuses :: String -> [AstArg] -> IO Bool
llvmRefuses prim args =
  case LLVM.lowerDoc (llvmDoc "w156Neg" prim args) of
    Left _ -> return True
    Right _ -> return False

clrLowersWith :: String -> String -> String -> [AstArg] -> String -> IO Bool
clrLowersWith label prim rep args needle =
  case CLR.lowerDoc (clrDoc ("w156" ++ label) prim rep args) of
    Right asm -> return (needle `isInfixOf` show asm)
    Left err -> do
      hPutStrLn stderr ("clr refuse: " ++ err)
      return False

clrRefuses :: String -> String -> [AstArg] -> IO Bool
clrRefuses prim rep args =
  case CLR.lowerDoc (clrDoc "w156Neg" prim rep args) of
    Left _ -> return True
    Right _ -> return False

main :: IO ()
main = do
  r1 <- check "REGRESSION-LLVM-BITREVERSE-OK"
    =<< llvmLowersWith "Brev64" "bitReverse64#" [wordLit 1] "llvm.bitreverse.i64"
  r2 <- check "REGRESSION-CLR-NARROW-OK"
    =<< clrLowersWith "Narrow8" "narrow8Int#" "int" [intLit 385] "ConvI1"
  p1 <- check "POSITIVE-LLVM-BITREVERSE-WIDTHS-OK" . and
    =<< sequence
      [ llvmLowersWith "Brev" "bitReverse#" [wordLit 1] "llvm.bitreverse.i64"
      , llvmLowersWith "Brev32" "bitReverse32#" [wordLit 1] "llvm.bitreverse.i32"
      , llvmLowersWith "Brev16" "bitReverse16#" [wordLit 1] "llvm.bitreverse.i16"
      , llvmLowersWith "Brev8" "bitReverse8#" [wordLit 1] "llvm.bitreverse.i8"
      ]
  p2 <- check "POSITIVE-LLVM-BYTESWAP-ALIAS-OK"
    =<< llvmLowersWith "Bswap" "byteSwap#" [wordLit 1] "llvm.bswap.i64"
  p3 <- check "POSITIVE-CLR-NARROW-WIDTHS-OK" . and
    =<< sequence
      [ clrLowersWith "Narrow16" "narrow16Int#" "int" [intLit 131071] "ConvI2"
      , clrLowersWith "Narrow32" "narrow32Int#" "int" [intLit 1] "ConvI4"
      ]
  n1 <- check "NEGATIVE-UNKNOWN-PRIMOP-REFUSED-OK" . and
    =<< sequence
      [ llvmRefuses "frobNicate#" [wordLit 1]
      , clrRefuses "frobNicate#" "int" [intLit 1]
      ]
  n2 <- check "NEGATIVE-ARITY-MISMATCH-REFUSED-OK" . and
    =<< sequence
      [ llvmRefuses "bitReverse64#" [wordLit 1, wordLit 2]
      , clrRefuses "narrow8Int#" "int" [intLit 1, intLit 2]
      ]
  if and [r1, r2, p1, p2, p3, n1, n2]
    then exitSuccess
    else exitFailure
"""


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path]:
    """Compile the probe with -Wall -Werror; return (build, binary)."""
    assert GHC is not None
    src = tmp / "W156Probe.hs"
    src.write_text(PROBE)
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "w156-probe"
    build = subprocess.run(
        [GHC, "--make", "-O0", "-Wall", "-Werror",
         "-hide-all-packages",
         "-package", "base", "-package", "bytestring", "-package",
         "containers",
         "-inative-hs/llvm", "-inative-hs/clr",
         "-i" + str(PARENT_JSTG),
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=900,
    )
    return build, binary


class MbW156LlvmClrParityTriad(unittest.TestCase):
    """LLVM bit-reversal / CLR signed-narrowing parity triad."""

    @classmethod
    def setUpClass(cls) -> None:
        if GHC is None:  # pragma: no cover - toolchain missing
            raise unittest.SkipTest("no pinned ghc available")
        if not PARENT_JSTG.is_dir():  # pragma: no cover - checkout oddity
            raise unittest.SkipTest("parent jstg sources unavailable")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w156-parity-"))
        cls.build, cls.binary = _build_probe(cls.tmp)
        if cls.build.returncode != 0:
            return
        cls.probe_run = subprocess.run(
            [str(cls.binary)],
            capture_output=True,
            text=True,
            timeout=300,
        )

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def test_probe_builds_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.build.returncode, 0,
            "probe (-Wall -Werror) build failed:\n"
            + self.build.stderr[-4000:],
        )

    def test_probe_runs_green(self) -> None:
        self.assertEqual(self.probe_run.returncode, 0,
                         "probe failed:\n" + self.probe_run.stdout
                         + self.probe_run.stderr)

    def test_regression_bitreverse_and_narrow_lower(self) -> None:
        self.assertIn("PASS REGRESSION-LLVM-BITREVERSE-OK", self.probe_run.stdout)
        self.assertIn("PASS REGRESSION-CLR-NARROW-OK", self.probe_run.stdout)

    def test_positive_widths_and_aliases(self) -> None:
        self.assertIn("PASS POSITIVE-LLVM-BITREVERSE-WIDTHS-OK",
                      self.probe_run.stdout)
        self.assertIn("PASS POSITIVE-LLVM-BYTESWAP-ALIAS-OK", self.probe_run.stdout)
        self.assertIn("PASS POSITIVE-CLR-NARROW-WIDTHS-OK", self.probe_run.stdout)

    def test_negative_unknown_and_arity_refused(self) -> None:
        self.assertIn("PASS NEGATIVE-UNKNOWN-PRIMOP-REFUSED-OK",
                      self.probe_run.stdout)
        self.assertIn("PASS NEGATIVE-ARITY-MISMATCH-REFUSED-OK",
                      self.probe_run.stdout)

    def test_fix_source_pins(self) -> None:
        llvm = (ROOT / "native-hs" / "llvm" / "MstgToLlvmBitcode.hs"
                ).read_text()
        clr = (ROOT / "native-hs" / "clr" / "JstgToCil.hs").read_text()
        for pin in ('"bitReverse#" -> bitReverse 64',
                    '"bitReverse64#" -> bitReverse 64',
                    '"byteSwap#" -> byteSwap 64',
                    '["llvm", "bitreverse",',
                    "Note [Canonical Bit-Manipulation Lowering]"):
            self.assertIn(pin, llvm, "missing LLVM pin: " + pin)
        for pin in ('"narrow8Int#"',
                    '"narrow16Int#"',
                    '"narrow32Int#"',
                    "Note [Signed Narrowing Primops]"):
            self.assertIn(pin, clr, "missing CLR pin: " + pin)


if __name__ == "__main__":
    unittest.main()
