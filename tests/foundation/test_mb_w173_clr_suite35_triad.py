#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: CLR address-relative sub-word CAS (w173).

Defect (fixed in this slice, owned file ``native-hs/clr/JstgToCil.hs``):
real ``.hs`` using ``atomicCasWord8Addr#``, ``atomicCasWord16Addr#``,
``atomicCasWord32Addr#`` or ``atomicCasWord64Addr#`` died at
``unknown primop`` on the CLR backend. Verified with the pinned
``ghc -O2``: a direct ``GHC.Exts`` kernel keeps all four spellings in
``Main.dump-stg-final``.

Fix (same owned file): the four spellings lower through
``lowerAddrMemOp`` over the compare-and-store core ``casLaneBody``
shared with the ``casIntNArray#`` family; the lane zero-extends so the
observed ``WordN#`` matches native. See Note [Sub-word Address
Compare-and-Swap].

Triad layout (INV-QUAL-007), all on self-authored in-memory JSTG
fixtures (never the canonical kernels, INV-TEST-004):

* regression: each of the four spellings previously died at
  ``unknown primop``; now each lowers;
* positive (+): one chained kernel lowers, encodes, verifies and
  evaluates to exactly ``1316815003084378754`` -- the pinned native
  ``ghc -O2`` checksum of the same kernel (matching and mismatching
  8/16/32/64-bit swaps, a zero-extension check on a stored ``0xFB``,
  two word read-backs);
* negative (-): arity-violating ``atomicCasWord8Addr#`` and
  ``atomicCasWord64Addr#`` refuse closed (``primop-arity``).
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

PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w173 parity probe: CLR ByteArray#-to-Addr# copy lowering.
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
gIdent n = AstIdent BindingEntity (Just "w173") (Just "Parity") "v" n Nothing Nothing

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
cIdent n = AstIdent ConstructorEntity (Just "w173") (Just "Parity") "d" n Nothing Nothing

tIdent :: String -> AstIdent
tIdent n = AstIdent TyconEntity (Just "w173") (Just "Parity") "t" n Nothing Nothing

tupDecl :: AstConstructor
tupDecl = AstConstructor (cIdent "(#,#)") (tIdent "(#,#)") 1 2 (UnboxedLayout "tuple")

multiCase :: AstExpr -> String -> Integer -> [AstBinder] -> AstExpr -> AstExpr
multiCase scrut binderName ord lanes body =
  AstCase scrut (stateBinder binderName ord)
    (MultiAlt (fromIntegral (length lanes)))
    [AstAlt DefaultAlt lanes body]

objLet :: String -> Integer -> [AstIdent] -> AstExpr -> AstBind
objLet nm o free rhs = AstBind (objBinder nm o)
  (AstClosure "reentrant" "dont-care" free [] rhs Nothing Nothing)

vr :: String -> Integer -> AstArg
vr n o = AstVar (lIdent n o)

-- | Stateful step: run @prim args s@, bind the payload lane.
step :: Integer -> String -> [AstArg] -> AstBinder -> AstExpr -> AstExpr
step ord prim args payload cont =
  multiCase (primOpR prim (args ++ [nullState]) ["lifted"]) "st" ord
    [stateBinder "s" (ord + 1), payload] cont

-- | Read back one Int# lane and bind it as an int.
readStep :: Integer -> Integer -> AstExpr -> AstExpr
readStep ord ix cont =
  multiCase (primOpR "readIntArray#" [vr "dst" 302, intArg ix, nullState] ["lifted"])
    "st" ord [stateBinder "s" (ord + 1), intBinder ("r" ++ show ix) (ord + 2)] cont

-- | The pinned @ghc -O2@ kernel (checksum 1316815003084378754).
chainDoc :: AstDoc
chainDoc = AstDoc
  "2.2-draft" "w173" "Parity" []
  [AstBindGroup False [AstBind (topBinder "casChain") rhs]] [tupDecl] [] []
  where
    rhs = AstClosure "reentrant" "current" [] [] body
      (Just [AstRep "int"]) Nothing
    addrAt n o k = objLet n o [lIdent "a0" 320]
      (primOp "plusAddr#" [vr "a0" 320, intArg k])
    cas ord prim addr old new res = step ord prim
      [vr addr (addrOrd addr), intArg old, intArg new] (intBinder res (ord + 2))
    addrOrd addr = case addr of
      "a1" -> 321
      "a2" -> 322
      "a4" -> 323
      _ -> 324
    body =
      step 300 "newPinnedByteArray#" [intArg 16] (objBinder "dst" 302) $
      step 304 "setByteArray#" [vr "dst" 302, intArg 0, intArg 16, intArg 0]
        (objBinder "z" 305) $
      AstLet False
        [ objLet "a0" 320 [lIdent "dst" 302]
            (primOpR "mutableByteArrayContents#" [vr "dst" 302] ["addr"])
        , addrAt "a1" 321 1, addrAt "a2" 322 2
        , addrAt "a4" 323 4, addrAt "a8" 324 8
        ] $
      step 330 "writeIntOffAddr#" [vr "a0" 320, intArg 0, intArg 0x1122334455667788]
        (objBinder "w" 331) $
      cas 340 "atomicCasWord8Addr#" "a1" 0x77 0xFB "r1" $
      cas 344 "atomicCasWord8Addr#" "a2" 0 1 "r2" $
      cas 348 "atomicCasWord16Addr#" "a4" 0x3344 0xFEDC "r3" $
      cas 352 "atomicCasWord32Addr#" "a8" 0 0xDEADBEEF "r4" $
      cas 356 "atomicCasWord64Addr#" "a8" 0xDEADBEEF 0x0123456789ABCDEF "r5" $
      cas 360 "atomicCasWord8Addr#" "a1" 0xFB 0x10 "r6" $
      readStep 370 0 $ readStep 374 1 $
      addAll 380 [("r1", 342), ("r2", 346), ("r3", 350), ("r4", 354)
                 , ("r5", 358), ("r6", 362), ("r0", 372), ("r1", 376)]

-- | Fold @+#@ over bound int lanes ending in the final binder.
addAll :: Integer -> [(String, Integer)] -> AstExpr
addAll ord ((n0, o0) : (n1, o1) : rest) = go ord (vr n0 o0) (vr n1 o1) rest
  where
    go k x y [] = multiCase (primOp "+#" [x, y]) "t" k [] (varE (lIdent "t" k))
    go k x y ((n, o) : more) =
      multiCase (primOp "+#" [x, y]) "t" k [] (go (k + 1) (vr "t" k) (vr n o) more)
addAll _ _ = varE (lIdent "t" 0)

singleDoc :: String -> String -> [AstArg] -> AstDoc
singleDoc entry prim args = AstDoc
  "2.2-draft" "w173" "Parity" []
  [AstBindGroup False [AstBind (topBinder entry) rhs]] [tupDecl] [] []
  where
    rhs = AstClosure "reentrant" "current" [] [] body
      (Just [AstRep "int"]) Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 8, nullState] ["lifted"])
      "st" 100 [stateBinder "s" 101, objBinder "a" 102]
      (multiCase
        (primOpR prim (args ++ [nullState]) ["lifted"])
        "st2" 104 [stateBinder "s2" 105, objBinder "o" 106]
        (primOp "+#" [intArg 0, intArg 0]))

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

miniDoc :: String -> String -> [AstArg] -> [String] -> AstDoc
miniDoc name prim args reps = AstDoc
  "2.2-draft" "w173" "Parity" []
  [AstBindGroup False [AstBind (topBinder name) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "current" [] []
      (primOpR prim args reps) (Just [AstRep "lifted"]) Nothing

lowers :: String -> AstDoc -> IO Bool
lowers label doc = case CLR.lowerDoc doc of
  Right _ -> check label True
  Left err -> do
    hPutStrLn stderr (label ++ " refused: " ++ err)
    check label False

-- | Wrong-arity application must refuse closed (never stub) with the given
-- class: stateful arms fall through to the unknown-primop refusal, the
-- address-relative arms report primop-arity.
arityRefused :: String -> String -> String -> [AstArg] -> IO Bool
arityRefused cls label prim args =
  case CLR.lowerDoc (miniDoc ("w173" ++ label) prim args ["lifted"]) of
    Left err -> check label
      (refusalClass err == cls && prim `isInfixOf` err)
    Right _ -> check label False

main :: IO ()
main = do
  let nullA = AstLitArg NullAddrLiteral
  r1 <- lowers "REGRESSION-CAS8-ADDR-LOWERS" (singleDoc "w173A" "atomicCasWord8Addr#" [nullA, intArg 0, intArg 0])
  r2 <- lowers "REGRESSION-CAS16-ADDR-LOWERS" (singleDoc "w173B" "atomicCasWord16Addr#" [nullA, intArg 0, intArg 0])
  r3 <- lowers "REGRESSION-CAS32-ADDR-LOWERS" (singleDoc "w173C" "atomicCasWord32Addr#" [nullA, intArg 0, intArg 0])
  r4 <- lowers "REGRESSION-CAS64-ADDR-LOWERS" (singleDoc "w173D" "atomicCasWord64Addr#" [nullA, intArg 0, intArg 0])
  let posLabel = "POSITIVE-CAS-CHAIN-1316815003084378754"
  p1 <- case CLR.lowerDoc chainDoc of
    Right asm -> case writeDll asm of
      Right dll -> case verifyDll dll of
        Right _ -> case evalMethod dll "casChain" [] of
          Right (VInt 1316815003084378754) -> check posLabel True
          Right got -> do
            hPutStrLn stderr ("eval got: " ++ show got)
            check posLabel False
          Left err -> do
            hPutStrLn stderr ("eval refused: " ++ err)
            check posLabel False
        Left err -> do
          hPutStrLn stderr ("verify refused: " ++ err)
          check posLabel False
      Left err -> do
        hPutStrLn stderr ("encode refused: " ++ err)
        check posLabel False
    Left err -> do
      hPutStrLn stderr ("lower refused: " ++ err)
      check posLabel False
  n1 <- arityRefused "primop-arity" "NEGATIVE-CAS8-ARITY" "atomicCasWord8Addr#" [intArg 0]
  n2 <- arityRefused "primop-arity" "NEGATIVE-CAS64-ARITY" "atomicCasWord64Addr#" [intArg 0, intArg 1]
  if and [r1, r2, r3, r4, p1, n1, n2] then exitSuccess else exitFailure
"""


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path]:
    """Compile the probe with strict warnings; return (build, binary)."""
    assert GHC is not None
    src = tmp / "W173Probe.hs"
    src.write_text(PROBE)
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "w173-probe"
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


class MbW173ClrSuite35Triad(unittest.TestCase):
    """CLR address-relative sub-word CAS lowering triad."""

    @classmethod
    def setUpClass(cls) -> None:
        if GHC is None:  # pragma: no cover - toolchain missing
            raise unittest.SkipTest("no pinned ghc available")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w173-parity-"))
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

    def test_regression_cas_family_lowers(self) -> None:
        for leg in ("REGRESSION-CAS8-ADDR-LOWERS",
                    "REGRESSION-CAS16-ADDR-LOWERS",
                    "REGRESSION-CAS32-ADDR-LOWERS",
                    "REGRESSION-CAS64-ADDR-LOWERS"):
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.probe_run.stdout)

    def test_positive_chain_matches_native(self) -> None:
        self.assertIn("PASS POSITIVE-CAS-CHAIN-1316815003084378754",
                      self.probe_run.stdout)

    def test_negative_arity_refused(self) -> None:
        self.assertIn("PASS NEGATIVE-CAS8-ARITY", self.probe_run.stdout)
        self.assertIn("PASS NEGATIVE-CAS64-ARITY", self.probe_run.stdout)

    def test_fix_source_pins(self) -> None:
        clr = (ROOT / "native-hs" / "clr" / "JstgToCil.hs").read_text()
        for pin in ('"atomicCasWord8Addr#"', '"atomicCasWord16Addr#"',
                    '"atomicCasWord32Addr#"', '"atomicCasWord64Addr#"',
                    "Note [Sub-word Address Compare-and-Swap]"):
            self.assertIn(pin, clr, "missing CLR pin: " + pin)


if __name__ == "__main__":
    unittest.main()
