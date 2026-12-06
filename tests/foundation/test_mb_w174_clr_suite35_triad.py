#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: CLR resizeMutableByteArray# (w174).

Defect (fixed in this slice, owned files ``native-hs/clr/JstgToCil.hs``
and ``native-hs/clr/GhcClrRtsGen.hs``): real ``.hs`` using
``resizeMutableByteArray#`` died at ``unknown primop`` on the CLR
backend. Verified with the pinned ``ghc -O2``: a direct ``GHC.Exts``
kernel keeps the primop in ``Main.dump-stg-final``.

Fix: the stateful arm calls the new runtime ``GhcByteArray.Resize``
(shrink in place, otherwise allocate and copy). See Note [Resize
Mutable Byte Array].

Triad layout (INV-QUAL-007), all on self-authored in-memory JSTG
fixtures (never the canonical kernels, INV-TEST-004):

* regression: ``resizeMutableByteArray#`` previously died at
  ``unknown primop``; now it lowers;
* positive (+): one kernel (grow 8->24 keeping contents, write/read the
  new tail, shrink 24->8, size read-backs) lowers, encodes, verifies and
  evaluates to exactly ``2469211232873017213`` -- the pinned native
  ``ghc -O2`` result of the same kernel;
* negative (-): wrong-arity ``resizeMutableByteArray#`` refuses closed.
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
-- | w174 parity probe: CLR resizeMutableByteArray# lowering.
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
gIdent n = AstIdent BindingEntity (Just "w174") (Just "Parity") "v" n Nothing Nothing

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
cIdent n = AstIdent ConstructorEntity (Just "w174") (Just "Parity") "d" n Nothing Nothing

tIdent :: String -> AstIdent
tIdent n = AstIdent TyconEntity (Just "w174") (Just "Parity") "t" n Nothing Nothing

tupDecl :: AstConstructor
tupDecl = AstConstructor (cIdent "(#,#)") (tIdent "(#,#)") 1 2 (UnboxedLayout "tuple")

multiCase :: AstExpr -> String -> Integer -> [AstBinder] -> AstExpr -> AstExpr
multiCase scrut binderName ord lanes body =
  AstCase scrut (stateBinder binderName ord)
    (MultiAlt (fromIntegral (length lanes)))
    [AstAlt DefaultAlt lanes body]

vr :: String -> Integer -> AstArg
vr n o = AstVar (lIdent n o)

-- | Stateful step: run @prim args s@, bind the payload lane.
step :: Integer -> String -> [AstArg] -> AstBinder -> AstExpr -> AstExpr
step ord prim args payload cont =
  multiCase (primOpR prim (args ++ [nullState]) ["lifted"]) "st" ord
    [stateBinder "s" (ord + 1), payload] cont

-- | The pinned @ghc -O2@ kernel (result 2469211232873017213).
chainDoc :: AstDoc
chainDoc = AstDoc
  "2.2-draft" "w174" "Parity" []
  [AstBindGroup False [AstBind (topBinder "resizeChain") rhs]] [tupDecl] [] []
  where
    rhs = AstClosure "reentrant" "current" [] [] body
      (Just [AstRep "int"]) Nothing
    rd ord arr ix res =
      multiCase (primOpR "readIntArray#" [arr, intArg ix, nullState] ["lifted"])
        "st" ord [stateBinder "s" (ord + 1), intBinder res (ord + 2)]
    sz ord arr res =
      multiCase (primOpR "getSizeofMutableByteArray#" [arr, nullState] ["lifted"])
        "st" ord [stateBinder "s" (ord + 1), intBinder res (ord + 2)]
    body =
      step 300 "newByteArray#" [intArg 8] (objBinder "a" 302) $
      step 304 "writeIntArray#" [vr "a" 302, intArg 0, intArg 0x1122334455667788]
        (objBinder "z" 305) $
      step 308 "resizeMutableByteArray#" [vr "a" 302, intArg 24]
        (objBinder "b" 310) $
      rd 312 (vr "b" 310) 0 "r0" $
      step 316 "writeIntArray#" [vr "b" 310, intArg 2, intArg 77]
        (objBinder "z2" 317) $
      rd 320 (vr "b" 310) 2 "r2" $
      sz 324 (vr "b" 310) "n1" $
      step 328 "resizeMutableByteArray#" [vr "b" 310, intArg 8]
        (objBinder "c" 330) $
      sz 332 (vr "c" 330) "n2" $
      rd 336 (vr "c" 330) 0 "r3" $
      addAll 340 [("r0", 314), ("r2", 322), ("n1", 326), ("n2", 334), ("r3", 338)]

-- | Fold @+#@ over bound int lanes ending in the final binder.
addAll :: Integer -> [(String, Integer)] -> AstExpr
addAll ord ((n0, o0) : (n1, o1) : rest) = go ord (vr n0 o0) (vr n1 o1) rest
  where
    go k x y [] = multiCase (primOp "+#" [x, y]) "t" k [] (varE (lIdent "t" k))
    go k x y ((n, o) : more) =
      multiCase (primOp "+#" [x, y]) "t" k [] (go (k + 1) (vr "t" k) (vr n o) more)
addAll _ _ = varE (lIdent "t" 0)

-- | Allocate, then apply one stateful primop to the array.
singleDoc :: String -> String -> [AstArg] -> AstDoc
singleDoc entry prim args = AstDoc
  "2.2-draft" "w174" "Parity" []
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
  "2.2-draft" "w174" "Parity" []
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
  case CLR.lowerDoc (miniDoc ("w174" ++ label) prim args ["lifted"]) of
    Left err -> check label
      (refusalClass err == cls && prim `isInfixOf` err)
    Right _ -> check label False

main :: IO ()
main = do
  r1 <- lowers "REGRESSION-RESIZE-LOWERS"
    (singleDoc "w174A" "resizeMutableByteArray#" [vr "a" 102, intArg 24])
  let posLabel = "POSITIVE-RESIZE-CHAIN-2469211232873017213"
  p1 <- case CLR.lowerDoc chainDoc of
    Right asm -> case writeDll asm of
      Right dll -> case verifyDll dll of
        Right _ -> case evalMethod dll "resizeChain" [] of
          Right (VInt 2469211232873017213) -> check posLabel True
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
  n1 <- arityRefused "unknown-primop" "NEGATIVE-RESIZE-ARITY"
    "resizeMutableByteArray#" [intArg 0]
  n2 <- arityRefused "unknown-primop" "NEGATIVE-RESIZE-NOARGS"
    "resizeMutableByteArray#" []
  if and [r1, p1, n1, n2] then exitSuccess else exitFailure
"""


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path]:
    """Compile the probe with strict warnings; return (build, binary)."""
    assert GHC is not None
    src = tmp / "W174Probe.hs"
    src.write_text(PROBE)
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "w174-probe"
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


class MbW174ClrSuite35Triad(unittest.TestCase):
    """CLR resizeMutableByteArray# lowering triad."""

    @classmethod
    def setUpClass(cls) -> None:
        if GHC is None:  # pragma: no cover - toolchain missing
            raise unittest.SkipTest("no pinned ghc available")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w174-parity-"))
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

    def test_regression_resize_lowers(self) -> None:
        self.assertIn("PASS REGRESSION-RESIZE-LOWERS", self.probe_run.stdout)

    def test_positive_chain_matches_native(self) -> None:
        self.assertIn("PASS POSITIVE-RESIZE-CHAIN-2469211232873017213",
                      self.probe_run.stdout)

    def test_negative_arity_refused(self) -> None:
        self.assertIn("PASS NEGATIVE-RESIZE-ARITY", self.probe_run.stdout)
        self.assertIn("PASS NEGATIVE-RESIZE-NOARGS", self.probe_run.stdout)

    def test_fix_source_pins(self) -> None:
        clr = (ROOT / "native-hs" / "clr" / "JstgToCil.hs").read_text()
        rts = (ROOT / "native-hs" / "clr" / "GhcClrRtsGen.hs").read_text()
        for pin in ('"resizeMutableByteArray#"', "byteArrayResize"):
            self.assertIn(pin, clr, "missing CLR pin: " + pin)
        for pin in ('mkMethod "Resize"',
                    "Note [Resize Mutable Byte Array]"):
            self.assertIn(pin, rts, "missing RTS pin: " + pin)


if __name__ == "__main__":
    unittest.main()
