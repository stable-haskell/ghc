#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: CLR atomic IntArray read-modify-write parity (w164).

Defect (fixed in this slice, owned file ``native-hs/clr/JstgToCil.hs``):
real ``.hs`` using the full-word atomic ``MutableByteArray#`` family died
at ``unknown primop: fetchSubIntArray#`` (and its siblings) on the CLR
backend. Verified with the pinned ``ghc -O2``: a direct ``GHC.Exts``
kernel naming ``atomicWriteIntArray#`` / ``fetchSubIntArray#`` /
``fetchAndIntArray#`` / ``fetchOrIntArray#`` / ``fetchXorIntArray#`` /
``fetchNandIntArray#`` keeps every spelling in ``Main.dump-stg-final``
(the pre-existing ``fetchAddIntArray#`` / ``atomicReadIntArray#`` /
``casIntArray#`` arms from the tier-23 slice covered only the CAS loop,
so any fetch-ALU or atomic-store use refused loudly before any CIL was
emitted).

Fix (same owned file): the six missing spellings are admitted to
``isStatefulPrimop`` and lower through one shared ``fetchAlu`` helper
plus the shared ``writeWordOp`` store lane -- the observed word boxes
into the pair result and the cell rewrites through a re-read plus the
ALU operator (``fetchNandIntArray#`` stores ``~(old .&. operand)``,
verified against the pinned native run). Like ``fetchAddIntArray#``
and ``lowerCasIntArray``, the sequence is single-capability exact
(this tier has no preemptive scheduler, ``INV-RTS-001``); true
multi-threaded atomicity arrives with the scheduler. See Note [Atomic
IntArray Read-Modify-Write] there. The ``sub-word`` CAS spellings
(``casInt8Array#`` and friends) keep refusing loudly as the separate
concurrency slice the element-lane Note already reserves.

Triad layout (INV-QUAL-007), all on self-authored in-memory JSTG
fixtures (never the canonical kernels, INV-TEST-004):

* regression: each of the six spellings previously died at ``unknown
  primop``; now each lowers to the word-lane carrier (a focused
  new-array-then-fetch document per spelling);
* positive (+): one chained kernel threads a single cell through all
  six ops plus a final read, then lowers, encodes (``writeDll``),
  verifies (``PeCliVerifier.verifyDll``) and evaluates
  (``CilSimOracle.evalMethod``) to exactly ``36`` -- the pinned native
  ``ghc -O2`` checksum for the same chain (olds ``7,6,6,14,13``,
  final ``-10``), proving every old-value lane and every store agrees
  with native;
* negative (-): an arity-violating use (one value argument to a
  three-operand fetch) refuses loudly through the stateful fallthrough
  (``unknown-primop`` class with the shape summary, same convention as
  the ``casIntArray#`` family), and a genuinely unknown primop
  (``frobNicate#``) still refuses; neither silently stubs.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

# Pinned GHC default (Makefile ``PINNED_GHC ?= ...``); the
# ``$PINNED_GHC`` environment override and ``PATH`` win when present.
PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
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
-- | w164 parity probe: CLR atomic IntArray read-modify-write lowering.
module Main (main) where

import Data.List (isInfixOf)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import CilDllWriter (writeDll)
import CilSimOracle (OracleValue (..), evalMethod)
import Jstg.Ast
import JstgToCil (refusalClass)
import qualified JstgToCil as CLR
import PeCliVerifier (verifyDll)

gIdent :: String -> AstIdent
gIdent n = AstIdent BindingEntity (Just "w164") (Just "Parity") "v" n Nothing Nothing

lIdent :: String -> Integer -> AstIdent
lIdent n o = AstIdent BindingEntity Nothing Nothing "v" n Nothing (Just o)

topBinder :: String -> AstBinder
topBinder n = AstBinder (gIdent n) [AstRep "lifted"] (Just True)

objBinder :: String -> Integer -> AstBinder
objBinder n o = AstBinder (lIdent n o) [AstRep "lifted"] Nothing

stateBinder :: String -> Integer -> AstBinder
stateBinder n o = AstBinder (lIdent n o) [AstRep "unlifted"] Nothing

intBinder :: String -> Integer -> AstBinder
intBinder n o = AstBinder (lIdent n o) [AstRep "int"] Nothing

intArg :: Integer -> AstArg
intArg k = AstLitArg (NumberLiteral "int" (show k))

nullState :: AstArg
nullState = AstLitArg NullAddrLiteral

primOpR :: String -> [AstArg] -> [String] -> AstExpr
primOpR name args reps = AstOp (PrimOp name) args (map AstRep reps) Nothing

primOp :: String -> [AstArg] -> AstExpr
primOp name args = AstOp (PrimOp name) args [AstRep "int"] Nothing

varE :: AstIdent -> AstExpr
varE v = AstApp v []

cIdent :: String -> AstIdent
cIdent n = AstIdent ConstructorEntity (Just "w164") (Just "Parity") "d" n Nothing Nothing

tIdent :: String -> AstIdent
tIdent n = AstIdent TyconEntity (Just "w164") (Just "Parity") "t" n Nothing Nothing

tupDecl :: AstConstructor
tupDecl = AstConstructor (cIdent "(#,#)") (tIdent "(#,#)") 1 2 (UnboxedLayout "tuple")

multiCase :: AstExpr -> String -> Integer -> [AstBinder] -> AstExpr -> AstExpr
multiCase scrut binderName ord lanes body =
  AstCase scrut (stateBinder binderName ord)
    (MultiAlt (fromIntegral (length lanes)))
    [AstAlt DefaultAlt lanes body]

arrVar :: Integer -> AstArg
arrVar o = AstVar (lIdent "arr" o)

-- | Focused single-op document: fresh cell, one fetch/store, project
-- the old value (or unit for the store). Pre-fix every spelling died
-- at @unknown primop@; post-fix each lowers.
singleDoc :: String -> AstExpr -> AstDoc
singleDoc entry tail_ = AstDoc
  "2.2-draft" "w164" "Parity" []
  [AstBindGroup False [AstBind (topBinder entry) rhs]] [tupDecl] [] []
  where
    rhs = AstClosure "reentrant" "current" [] []
      (multiCase
        (primOpR "newByteArray#" [intArg 8, nullState] ["lifted"])
        "st" 100 [stateBinder "s" 101, objBinder "arr" 102]
        tail_)
      (Just [AstRep "int"]) Nothing

fetchDoc :: String -> String -> AstDoc
fetchDoc entry prim = singleDoc entry $
  multiCase
    (primOpR prim [arrVar 102, intArg 0, intArg 3, nullState] ["lifted"])
    "st2" 103 [stateBinder "s2" 104, intBinder "o" 105]
    (varE (lIdent "o" 105))

storeDoc :: String -> AstDoc
storeDoc entry = singleDoc entry $
  multiCase
    (primOpR "atomicWriteIntArray#" [arrVar 102, intArg 0, intArg 7, nullState] ["lifted"])
    "st2" 106 [stateBinder "s2" 107, objBinder "u" 108]
    (multiCase
      (primOpR "readIntArray#" [arrVar 102, intArg 0, nullState] ["lifted"])
      "st3" 109 [stateBinder "s3" 110, intBinder "f" 111]
      (varE (lIdent "f" 111)))

-- | Chained kernel: 100 -write-> 7 -sub1-> 6 -and6-> 6 -or8-> 14
-- -xor3-> 13 -nand11-> -10; checksum 7+6+6+14+13-10 = 36, the pinned
-- native @ghc -O2@ value for the same chain.
chainDoc :: AstDoc
chainDoc = AstDoc
  "2.2-draft" "w164" "Parity" []
  [AstBindGroup False [AstBind (topBinder "fetchChain") rhs]] [tupDecl] [] []
  where
    rhs = AstClosure "reentrant" "current" [] [] body (Just [AstRep "int"]) Nothing
    body = kNew
    kNew = multiCase
      (primOpR "newByteArray#" [intArg 8, nullState] ["lifted"])
      "st" 200 [stateBinder "s" 201, objBinder "arr" 202] kWrite
    kWrite = multiCase
      (primOpR "writeIntArray#" [arrVar 202, intArg 0, intArg 100, nullState] ["lifted"])
      "st2" 203 [stateBinder "s2" 204, objBinder "v" 205] kStore
    kStore = multiCase
      (primOpR "atomicWriteIntArray#" [arrVar 202, intArg 0, intArg 7, nullState] ["lifted"])
      "st3" 206 [stateBinder "s3" 207, objBinder "w" 208] kSub
    kSub = multiCase
      (primOpR "fetchSubIntArray#" [arrVar 202, intArg 0, intArg 1, nullState] ["lifted"])
      "st4" 209 [stateBinder "s4" 210, intBinder "o1" 211] kAnd
    kAnd = multiCase
      (primOpR "fetchAndIntArray#" [arrVar 202, intArg 0, intArg 6, nullState] ["lifted"])
      "st5" 212 [stateBinder "s5" 213, intBinder "o2" 214] kOr
    kOr = multiCase
      (primOpR "fetchOrIntArray#" [arrVar 202, intArg 0, intArg 8, nullState] ["lifted"])
      "st6" 215 [stateBinder "s6" 216, intBinder "o3" 217] kXor
    kXor = multiCase
      (primOpR "fetchXorIntArray#" [arrVar 202, intArg 0, intArg 3, nullState] ["lifted"])
      "st7" 218 [stateBinder "s7" 219, intBinder "o4" 220] kNand
    kNand = multiCase
      (primOpR "fetchNandIntArray#" [arrVar 202, intArg 0, intArg 11, nullState] ["lifted"])
      "st8" 221 [stateBinder "s8" 222, intBinder "o5" 223] kRead
    kRead = multiCase
      (primOpR "readIntArray#" [arrVar 202, intArg 0, nullState] ["lifted"])
      "st9" 224 [stateBinder "s9" 225, intBinder "f" 226] kSum12
    kSum12 = sumBind
      (primOp "+#" [AstVar (lIdent "o1" 211), AstVar (lIdent "o2" 214)])
      "p12" 227 kSum123
    kSum123 = sumBind
      (primOp "+#" [AstVar (lIdent "p12" 227), AstVar (lIdent "o3" 217)])
      "p123" 229 kSum1234
    kSum1234 = sumBind
      (primOp "+#" [AstVar (lIdent "p123" 229), AstVar (lIdent "o4" 220)])
      "p1234" 231 kSum12345
    kSum12345 = sumBind
      (primOp "+#" [AstVar (lIdent "p1234" 231), AstVar (lIdent "o5" 223)])
      "p12345" 233 kTotal
    kTotal = primOp "+#" [AstVar (lIdent "p12345" 233), AstVar (lIdent "f" 226)]
    -- | Bind a scalar sum for the checksum: the scalar scrutinee lands
    -- in the case slot, so the body reads it back as an @Int#@ var.
    sumBind :: AstExpr -> String -> Integer -> AstExpr -> AstExpr
    sumBind scrut name ord cont = multiCase scrut name ord [] cont

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

-- | Minimal single-binding doc (no tables) for refusal-surface checks.
miniDoc :: String -> String -> [AstArg] -> [String] -> AstDoc
miniDoc name prim args reps = AstDoc
  "2.2-draft" "w164" "Parity" []
  [AstBindGroup False [AstBind (topBinder name) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "current" [] []
      (primOpR prim args reps) (Just [AstRep "lifted"]) Nothing

main :: IO ()
main = do
  r1 <- case CLR.lowerDoc (fetchDoc "w164Sub" "fetchSubIntArray#") of
    Right _ -> check "REGRESSION-FETCH-SUB-LOWERS" True
    Left err -> do
      hPutStrLn stderr ("fetchSubIntArray# refused: " ++ err)
      check "REGRESSION-FETCH-SUB-LOWERS" False
  r2 <- case CLR.lowerDoc (fetchDoc "w164And" "fetchAndIntArray#") of
    Right _ -> check "REGRESSION-FETCH-AND-LOWERS" True
    Left err -> do
      hPutStrLn stderr ("fetchAndIntArray# refused: " ++ err)
      check "REGRESSION-FETCH-AND-LOWERS" False
  r3 <- case CLR.lowerDoc (fetchDoc "w164Or" "fetchOrIntArray#") of
    Right _ -> check "REGRESSION-FETCH-OR-LOWERS" True
    Left err -> do
      hPutStrLn stderr ("fetchOrIntArray# refused: " ++ err)
      check "REGRESSION-FETCH-OR-LOWERS" False
  r4 <- case CLR.lowerDoc (fetchDoc "w164Xor" "fetchXorIntArray#") of
    Right _ -> check "REGRESSION-FETCH-XOR-LOWERS" True
    Left err -> do
      hPutStrLn stderr ("fetchXorIntArray# refused: " ++ err)
      check "REGRESSION-FETCH-XOR-LOWERS" False
  r5 <- case CLR.lowerDoc (fetchDoc "w164Nand" "fetchNandIntArray#") of
    Right _ -> check "REGRESSION-FETCH-NAND-LOWERS" True
    Left err -> do
      hPutStrLn stderr ("fetchNandIntArray# refused: " ++ err)
      check "REGRESSION-FETCH-NAND-LOWERS" False
  r6 <- case CLR.lowerDoc (storeDoc "w164Store") of
    Right _ -> check "REGRESSION-ATOMIC-WRITE-LOWERS" True
    Left err -> do
      hPutStrLn stderr ("atomicWriteIntArray# refused: " ++ err)
      check "REGRESSION-ATOMIC-WRITE-LOWERS" False
  p1 <- case CLR.lowerDoc chainDoc of
    Right asm -> case writeDll asm of
      Right dll -> case verifyDll dll of
        Right _ -> case evalMethod dll "fetchChain" [] of
          Right (VInt 36) -> check "POSITIVE-CHAIN-36" True
          Right got -> do
            hPutStrLn stderr ("eval got: " ++ show got)
            check "POSITIVE-CHAIN-36" False
          Left err -> do
            hPutStrLn stderr ("eval refused: " ++ err)
            check "POSITIVE-CHAIN-36" False
        Left err -> do
          hPutStrLn stderr ("verify refused: " ++ err)
          check "POSITIVE-CHAIN-36" False
      Left err -> do
        hPutStrLn stderr ("encode refused: " ++ err)
        check "POSITIVE-CHAIN-36" False
    Left err -> do
      hPutStrLn stderr ("lower refused: " ++ err)
      check "POSITIVE-CHAIN-36" False
  n1 <- case CLR.lowerDoc (miniDoc "w164Neg" "fetchSubIntArray#" [intArg 1] ["lifted"]) of
    Left err -> check "NEGATIVE-FETCH-ARITY"
      (refusalClass err == "unknown-primop" && "fetchSubIntArray#" `isInfixOf` err)
    Right _ -> check "NEGATIVE-FETCH-ARITY" False
  n2 <- case CLR.lowerDoc (miniDoc "w164Neg2" "frobNicate#" [intArg 1] ["int"]) of
    Left err -> check "NEGATIVE-UNKNOWN-PRIMOP"
      (refusalClass err == "unknown-primop" && "frobNicate#" `isInfixOf` err)
    Right _ -> check "NEGATIVE-UNKNOWN-PRIMOP" False
  if and [r1, r2, r3, r4, r5, r6, p1, n1, n2]
    then exitSuccess
    else exitFailure
"""


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path]:
    """Compile the probe with strict warnings; return (build, binary)."""
    assert GHC is not None
    src = tmp / "W164Probe.hs"
    src.write_text(PROBE)
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "w164-probe"
    build = subprocess.run(
        [GHC, "--make", "-O0", "-Wall", "-Werror", "-Wcompat",
         "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-Widentities", "-Wredundant-constraints",
         "-hide-all-packages",
         "-package", "base", "-package", "bytestring", "-package",
         "containers",
         "-inative-hs/clr", "-inative-hs/jstg",
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        cwd=ROOT,
        capture_output=True,
        text=True,
        timeout=900,
    )
    return build, binary


class MbW164ClrSuiteTriad(unittest.TestCase):
    """CLR atomic IntArray read-modify-write lowering triad."""

    @classmethod
    def setUpClass(cls) -> None:
        if GHC is None:  # pragma: no cover - toolchain missing
            raise unittest.SkipTest("no pinned ghc available")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w164-parity-"))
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

    def test_probe_builds_strict_clean(self) -> None:
        self.assertEqual(
            self.build.returncode, 0,
            "probe (-Wall -Werror + compat) build failed:\n"
            + self.build.stderr[-4000:],
        )

    def test_probe_runs_green(self) -> None:
        self.assertEqual(self.probe_run.returncode, 0,
                         "probe failed:\n" + self.probe_run.stdout
                         + self.probe_run.stderr)

    def test_regression_fetch_family_lowers(self) -> None:
        for leg in ("REGRESSION-FETCH-SUB-LOWERS",
                    "REGRESSION-FETCH-AND-LOWERS",
                    "REGRESSION-FETCH-OR-LOWERS",
                    "REGRESSION-FETCH-XOR-LOWERS",
                    "REGRESSION-FETCH-NAND-LOWERS",
                    "REGRESSION-ATOMIC-WRITE-LOWERS"):
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.probe_run.stdout)

    def test_positive_chain_36(self) -> None:
        self.assertIn("PASS POSITIVE-CHAIN-36",
                      self.probe_run.stdout)

    def test_negative_arity_and_unknown_refused(self) -> None:
        self.assertIn("PASS NEGATIVE-FETCH-ARITY",
                      self.probe_run.stdout)
        self.assertIn("PASS NEGATIVE-UNKNOWN-PRIMOP",
                      self.probe_run.stdout)

    def test_fix_source_pins(self) -> None:
        clr = (ROOT / "native-hs" / "clr" / "JstgToCil.hs"
               ).read_text()
        for pin in ('"fetchSubIntArray#", "fetchAndIntArray#"',
                    '"fetchOrIntArray#"',
                    '"fetchXorIntArray#", "fetchNandIntArray#"',
                    '"atomicWriteIntArray#"',
                    "fetchAlu",
                    "Note [Atomic IntArray Read-Modify-Write]"):
            self.assertIn(pin, clr, "missing CLR pin: " + pin)


if __name__ == "__main__":
    unittest.main()
