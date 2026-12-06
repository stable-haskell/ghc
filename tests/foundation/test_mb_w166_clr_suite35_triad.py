#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: CLR address-atomic word read-modify-write (w166).

Defect (fixed in this slice, owned file ``native-hs/clr/JstgToCil.hs``):
real ``.hs`` using the full-word address-atomic ``Addr#`` family died
at ``unknown primop: fetchAddWordAddr#`` (and its siblings) on the CLR
backend. Verified with the pinned ``ghc -O2``: a direct ``GHC.Exts``
kernel naming ``atomicWriteWordAddr#`` / ``fetchAddWordAddr#`` /
``fetchSubWordAddr#`` / ``fetchAndWordAddr#`` / ``fetchOrWordAddr#`` /
``fetchXorWordAddr#`` / ``fetchNandWordAddr#`` / ``atomicReadWordAddr#``
/ ``atomicCasWordAddr#`` keeps every spelling in ``Main.dump-stg-final``
(the pre-existing ``atomicExchangeAddrAddr#`` arm covers only ``Addr#``
object exchange, so any word-lane address atomic refused loudly before
any CIL was emitted). The ``*WordArray#`` spellings do not exist in GHC
9.14 (the oracle suggests the ``*WordAddr#`` family instead), and the
sub-word ``atomicCasWord8Addr#`` keeps refusing loudly.

Fix (same owned file): the nine full-word spellings are admitted to
``isAddrMemOp`` and lower through ``lowerAddrMemOp``: the address
decomposes to ``(array, byte offset)`` and the word sub-index is
``offset >> 3`` (exact under GHC word alignment), reusing the shared
``readWordOp`` / ``writeWordOp`` / ``fetchAlu`` word lanes plus a CAS
mirror of ``lowerCasIntArray`` (``fetchNandWordAddr#`` stores
``~(old .&. operand)``, verified against the pinned native run). Like
the array-indexed family, the sequence is single-capability exact (this
tier has no preemptive scheduler, ``INV-RTS-001``); true
multi-threaded atomicity arrives with the scheduler. See Note [Atomic
Address Read-Modify-Write] there.

Triad layout (INV-QUAL-007), all on self-authored in-memory JSTG
fixtures (never the canonical kernels, INV-TEST-004):

* regression: each of the nine spellings previously died at ``unknown
  primop``; now each lowers (a focused new-array-then-address-then-op
  document per spelling);
* positive (+): one chained kernel threads a single cell through the
  store, all six fetch ops, a read, and a CAS, then lowers, encodes
  (``writeDll``), verifies (``PeCliVerifier.verifyDll``) and evaluates
  (``CilSimOracle.evalMethod``) to exactly ``322`` -- the pinned native
  ``ghc -O2`` checksum for the same chain (olds ``100,107,100,4,13,0``
  then ``maxBound`` twice, summed mod 2^64), proving every old-value
  lane and every store agrees with native;
* negative (-): an arity-violating use (one value argument to a
  two-operand fetch) refuses loudly through the address-memop
  fallthrough (``primop-arity`` class with the shape summary, same
  convention as the ``casIntArray#`` family), and the real-but-reserved
  sub-word ``atomicCasWord8Addr#`` refuses as ``unknown-primop``;
  neither silently stubs.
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
-- | w166 parity probe: CLR address-atomic word read-modify-write lowering.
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
gIdent n = AstIdent BindingEntity (Just "w166") (Just "Parity") "v" n Nothing Nothing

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
cIdent n = AstIdent ConstructorEntity (Just "w166") (Just "Parity") "d" n Nothing Nothing

tIdent :: String -> AstIdent
tIdent n = AstIdent TyconEntity (Just "w166") (Just "Parity") "t" n Nothing Nothing

tupDecl :: AstConstructor
tupDecl = AstConstructor (cIdent "(#,#)") (tIdent "(#,#)") 1 2 (UnboxedLayout "tuple")

multiCase :: AstExpr -> String -> Integer -> [AstBinder] -> AstExpr -> AstExpr
multiCase scrut binderName ord lanes body =
  AstCase scrut (stateBinder binderName ord)
    (MultiAlt (fromIntegral (length lanes)))
    [AstAlt DefaultAlt lanes body]

arrVar :: Integer -> AstArg
arrVar o = AstVar (lIdent "arr" o)

addrVar :: Integer -> AstArg
addrVar o = AstVar (lIdent "addr" o)

objLet :: String -> Integer -> [AstIdent] -> AstExpr -> AstBind
objLet nm o free rhs = AstBind (objBinder nm o)
  (AstClosure "reentrant" "dont-care" free [] rhs Nothing Nothing)

-- | Focused single-op document: fresh cell, its base address, then one
-- address-atomic op. Pre-fix every spelling died at @unknown
-- primop@; post-fix each lowers.
singleAddrDoc :: String -> AstExpr -> AstDoc
singleAddrDoc entry tail_ = AstDoc
  "2.2-draft" "w166" "Parity" []
  [AstBindGroup False [AstBind (topBinder entry) rhs]] [tupDecl] [] []
  where
    rhs = AstClosure "reentrant" "current" [] []
      (multiCase
        (primOpR "newByteArray#" [intArg 8, nullState] ["lifted"])
        "st" 100 [stateBinder "s" 101, objBinder "arr" 102]
        (AstLet False
          [objLet "addr" 103 [lIdent "arr" 102]
            (primOpR "byteArrayContents#" [arrVar 102] ["addr"])]
          tail_))
      (Just [AstRep "int"]) Nothing

fetchAddrDoc :: String -> String -> Integer -> AstDoc
fetchAddrDoc entry prim val = singleAddrDoc entry $
  multiCase
    (primOpR prim [addrVar 103, intArg val, nullState] ["lifted"])
    "st2" 104 [stateBinder "s2" 105, intBinder "o" 106]
    (varE (lIdent "o" 106))

readAddrDoc :: String -> AstDoc
readAddrDoc entry = singleAddrDoc entry $
  multiCase
    (primOpR "atomicReadWordAddr#" [addrVar 103, nullState] ["lifted"])
    "st2" 104 [stateBinder "s2" 105, intBinder "o" 106]
    (varE (lIdent "o" 106))

writeAddrDoc :: String -> AstDoc
writeAddrDoc entry = singleAddrDoc entry $
  multiCase
    (primOpR "atomicWriteWordAddr#" [addrVar 103, intArg 100, nullState] ["lifted"])
    "st2" 104 [stateBinder "s2" 105, objBinder "u" 106]
    (multiCase
      (primOpR "atomicReadWordAddr#" [addrVar 103, nullState] ["lifted"])
      "st3" 107 [stateBinder "s3" 108, intBinder "f" 109]
      (varE (lIdent "f" 109)))

casAddrDoc :: String -> AstDoc
casAddrDoc entry = singleAddrDoc entry $
  multiCase
    (primOpR "atomicCasWordAddr#" [addrVar 103, intArg 0, intArg 42, nullState] ["lifted"])
    "st2" 104 [stateBinder "s2" 105, intBinder "o" 106]
    (varE (lIdent "o" 106))

-- | Chained kernel: 100 -write-> 7 -add-> 107 -sub-> 100 -and15-> 4
-- -or9-> 13 -xor13-> 0 -nand3-> maxBound; read and CAS report
-- maxBound; checksum 100+107+100+4+13+0+2*maxBound = 322 mod 2^64,
-- the pinned native @ghc -O2@ value for the same chain.
chainDoc :: AstDoc
chainDoc = AstDoc
  "2.2-draft" "w166" "Parity" []
  [AstBindGroup False [AstBind (topBinder "fetchChain") rhs]] [tupDecl] [] []
  where
    rhs = AstClosure "reentrant" "current" [] [] body (Just [AstRep "int"]) Nothing
    body = kNew
    kNew = multiCase
      (primOpR "newByteArray#" [intArg 8, nullState] ["lifted"])
      "st" 200 [stateBinder "s" 201, objBinder "arr" 202] kLet
    kLet = AstLet False
      [objLet "addr" 203 [lIdent "arr" 202]
        (primOpR "byteArrayContents#" [arrVar 202] ["addr"])]
      kWrite
    kWrite = multiCase
      (primOpR "atomicWriteWordAddr#" [addrVar 203, intArg 100, nullState] ["lifted"])
      "st2" 204 [stateBinder "s2" 205, objBinder "v" 206] kAdd
    kAdd = multiCase
      (primOpR "fetchAddWordAddr#" [addrVar 203, intArg 7, nullState] ["lifted"])
      "st3" 207 [stateBinder "s3" 208, intBinder "o1" 209] kSub
    kSub = multiCase
      (primOpR "fetchSubWordAddr#" [addrVar 203, intArg 7, nullState] ["lifted"])
      "st4" 210 [stateBinder "s4" 211, intBinder "o2" 212] kAnd
    kAnd = multiCase
      (primOpR "fetchAndWordAddr#" [addrVar 203, intArg 15, nullState] ["lifted"])
      "st5" 213 [stateBinder "s5" 214, intBinder "o3" 215] kOr
    kOr = multiCase
      (primOpR "fetchOrWordAddr#" [addrVar 203, intArg 9, nullState] ["lifted"])
      "st6" 216 [stateBinder "s6" 217, intBinder "o4" 218] kXor
    kXor = multiCase
      (primOpR "fetchXorWordAddr#" [addrVar 203, intArg 13, nullState] ["lifted"])
      "st7" 219 [stateBinder "s7" 220, intBinder "o5" 221] kNand
    kNand = multiCase
      (primOpR "fetchNandWordAddr#" [addrVar 203, intArg 3, nullState] ["lifted"])
      "st8" 222 [stateBinder "s8" 223, intBinder "o6" 224] kRead
    kRead = multiCase
      (primOpR "atomicReadWordAddr#" [addrVar 203, nullState] ["lifted"])
      "st9" 225 [stateBinder "s9" 226, intBinder "g" 227] kCas
    kCas = multiCase
      (primOpR "atomicCasWordAddr#" [addrVar 203, AstVar (lIdent "g" 227), intArg 42, nullState] ["lifted"])
      "st10" 228 [stateBinder "s10" 229, intBinder "h" 230] kSum12
    kSum12 = sumBind
      (primOp "+#" [AstVar (lIdent "o1" 209), AstVar (lIdent "o2" 212)])
      "p12" 231 kSum123
    kSum123 = sumBind
      (primOp "+#" [AstVar (lIdent "p12" 231), AstVar (lIdent "o3" 215)])
      "p123" 232 kSum1234
    kSum1234 = sumBind
      (primOp "+#" [AstVar (lIdent "p123" 232), AstVar (lIdent "o4" 218)])
      "p1234" 233 kSum12345
    kSum12345 = sumBind
      (primOp "+#" [AstVar (lIdent "p1234" 233), AstVar (lIdent "o5" 221)])
      "p12345" 234 kSum123456
    kSum123456 = sumBind
      (primOp "+#" [AstVar (lIdent "p12345" 234), AstVar (lIdent "o6" 224)])
      "p123456" 235 kSum1234567
    kSum1234567 = sumBind
      (primOp "+#" [AstVar (lIdent "p123456" 235), AstVar (lIdent "g" 227)])
      "p1234567" 236 kTotal
    kTotal = primOp "+#" [AstVar (lIdent "p1234567" 236), AstVar (lIdent "h" 230)]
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
  "2.2-draft" "w166" "Parity" []
  [AstBindGroup False [AstBind (topBinder name) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "current" [] []
      (primOpR prim args reps) (Just [AstRep "lifted"]) Nothing

main :: IO ()
main = do
  r1 <- case CLR.lowerDoc (readAddrDoc "w166Read") of
    Right _ -> check "REGRESSION-ADDR-READ-LOWERS" True
    Left err -> do
      hPutStrLn stderr ("atomicReadWordAddr# refused: " ++ err)
      check "REGRESSION-ADDR-READ-LOWERS" False
  r2 <- case CLR.lowerDoc (writeAddrDoc "w166Write") of
    Right _ -> check "REGRESSION-ADDR-WRITE-LOWERS" True
    Left err -> do
      hPutStrLn stderr ("atomicWriteWordAddr# refused: " ++ err)
      check "REGRESSION-ADDR-WRITE-LOWERS" False
  r3 <- case CLR.lowerDoc (fetchAddrDoc "w166Add" "fetchAddWordAddr#" 7) of
    Right _ -> check "REGRESSION-ADDR-ADD-LOWERS" True
    Left err -> do
      hPutStrLn stderr ("fetchAddWordAddr# refused: " ++ err)
      check "REGRESSION-ADDR-ADD-LOWERS" False
  r4 <- case CLR.lowerDoc (fetchAddrDoc "w166Sub" "fetchSubWordAddr#" 7) of
    Right _ -> check "REGRESSION-ADDR-SUB-LOWERS" True
    Left err -> do
      hPutStrLn stderr ("fetchSubWordAddr# refused: " ++ err)
      check "REGRESSION-ADDR-SUB-LOWERS" False
  r5 <- case CLR.lowerDoc (fetchAddrDoc "w166And" "fetchAndWordAddr#" 15) of
    Right _ -> check "REGRESSION-ADDR-AND-LOWERS" True
    Left err -> do
      hPutStrLn stderr ("fetchAndWordAddr# refused: " ++ err)
      check "REGRESSION-ADDR-AND-LOWERS" False
  r6 <- case CLR.lowerDoc (fetchAddrDoc "w166Or" "fetchOrWordAddr#" 9) of
    Right _ -> check "REGRESSION-ADDR-OR-LOWERS" True
    Left err -> do
      hPutStrLn stderr ("fetchOrWordAddr# refused: " ++ err)
      check "REGRESSION-ADDR-OR-LOWERS" False
  r7 <- case CLR.lowerDoc (fetchAddrDoc "w166Xor" "fetchXorWordAddr#" 13) of
    Right _ -> check "REGRESSION-ADDR-XOR-LOWERS" True
    Left err -> do
      hPutStrLn stderr ("fetchXorWordAddr# refused: " ++ err)
      check "REGRESSION-ADDR-XOR-LOWERS" False
  r8 <- case CLR.lowerDoc (fetchAddrDoc "w166Nand" "fetchNandWordAddr#" 3) of
    Right _ -> check "REGRESSION-ADDR-NAND-LOWERS" True
    Left err -> do
      hPutStrLn stderr ("fetchNandWordAddr# refused: " ++ err)
      check "REGRESSION-ADDR-NAND-LOWERS" False
  r9 <- case CLR.lowerDoc (casAddrDoc "w166Cas") of
    Right _ -> check "REGRESSION-ADDR-CAS-LOWERS" True
    Left err -> do
      hPutStrLn stderr ("atomicCasWordAddr# refused: " ++ err)
      check "REGRESSION-ADDR-CAS-LOWERS" False
  p1 <- case CLR.lowerDoc chainDoc of
    Right asm -> case writeDll asm of
      Right dll -> case verifyDll dll of
        Right _ -> case evalMethod dll "fetchChain" [] of
          Right (VInt 322) -> check "POSITIVE-ADDR-CHAIN-322" True
          Right got -> do
            hPutStrLn stderr ("eval got: " ++ show got)
            check "POSITIVE-ADDR-CHAIN-322" False
          Left err -> do
            hPutStrLn stderr ("eval refused: " ++ err)
            check "POSITIVE-ADDR-CHAIN-322" False
        Left err -> do
          hPutStrLn stderr ("verify refused: " ++ err)
          check "POSITIVE-ADDR-CHAIN-322" False
      Left err -> do
        hPutStrLn stderr ("encode refused: " ++ err)
        check "POSITIVE-ADDR-CHAIN-322" False
    Left err -> do
      hPutStrLn stderr ("lower refused: " ++ err)
      check "POSITIVE-ADDR-CHAIN-322" False
  n1 <- case CLR.lowerDoc (miniDoc "w166Neg" "fetchAddWordAddr#" [intArg 0] ["lifted"]) of
    Left err -> check "NEGATIVE-ADDR-FETCH-ARITY"
      (refusalClass err == "primop-arity" && "fetchAddWordAddr#" `isInfixOf` err)
    Right _ -> check "NEGATIVE-ADDR-FETCH-ARITY" False
  n2 <- case CLR.lowerDoc (miniDoc "w166Neg2" "atomicCasWord8Addr#" [intArg 0, intArg 1] ["lifted"]) of
    Left err -> check "NEGATIVE-ADDR-SUBWORD-CAS"
      (refusalClass err == "unknown-primop" && "atomicCasWord8Addr#" `isInfixOf` err)
    Right _ -> check "NEGATIVE-ADDR-SUBWORD-CAS" False
  if and [r1, r2, r3, r4, r5, r6, r7, r8, r9, p1, n1, n2]
    then exitSuccess
    else exitFailure
"""


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path]:
    """Compile the probe with strict warnings; return (build, binary)."""
    assert GHC is not None
    src = tmp / "W166Probe.hs"
    src.write_text(PROBE)
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "w166-probe"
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


class MbW166ClrSuite35Triad(unittest.TestCase):
    """CLR address-atomic word read-modify-write lowering triad."""

    @classmethod
    def setUpClass(cls) -> None:
        if GHC is None:  # pragma: no cover - toolchain missing
            raise unittest.SkipTest("no pinned ghc available")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w166-parity-"))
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

    def test_regression_addr_family_lowers(self) -> None:
        for leg in ("REGRESSION-ADDR-READ-LOWERS",
                    "REGRESSION-ADDR-WRITE-LOWERS",
                    "REGRESSION-ADDR-ADD-LOWERS",
                    "REGRESSION-ADDR-SUB-LOWERS",
                    "REGRESSION-ADDR-AND-LOWERS",
                    "REGRESSION-ADDR-OR-LOWERS",
                    "REGRESSION-ADDR-XOR-LOWERS",
                    "REGRESSION-ADDR-NAND-LOWERS",
                    "REGRESSION-ADDR-CAS-LOWERS"):
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.probe_run.stdout)

    def test_positive_chain_322(self) -> None:
        self.assertIn("PASS POSITIVE-ADDR-CHAIN-322",
                      self.probe_run.stdout)

    def test_negative_arity_and_subword_refused(self) -> None:
        self.assertIn("PASS NEGATIVE-ADDR-FETCH-ARITY",
                      self.probe_run.stdout)
        self.assertIn("PASS NEGATIVE-ADDR-SUBWORD-CAS",
                      self.probe_run.stdout)

    def test_fix_source_pins(self) -> None:
        clr = (ROOT / "native-hs" / "clr" / "JstgToCil.hs"
               ).read_text()
        for pin in ('"atomicReadWordAddr#", "atomicWriteWordAddr#"',
                    '"fetchAddWordAddr#", "fetchSubWordAddr#"',
                    '"fetchAndWordAddr#", "fetchOrWordAddr#"',
                    '"fetchXorWordAddr#", "fetchNandWordAddr#"',
                    '"atomicCasWordAddr#"',
                    "fetchAddrAlu",
                    "Note [Atomic Address Read-Modify-Write]"):
            self.assertIn(pin, clr, "missing CLR pin: " + pin)


if __name__ == "__main__":
    unittest.main()

