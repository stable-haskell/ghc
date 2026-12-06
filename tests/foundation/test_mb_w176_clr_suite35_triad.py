#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: CLR pinned/size byte-array queries (w176).

Defect (fixed in this slice, owned files ``native-hs/clr/JstgToCil.hs``
and ``native-hs/clr/GhcClrRtsGen.hs``): real ``.hs`` using
``sizeofMutableByteArray#``, ``isByteArrayPinned#`` or
``isMutableByteArrayPinned#`` died at ``unknown primop`` on the CLR
backend. The pinned ``ghc -O2`` answers ``[0,1,0,0,0,1,8]`` for
unpinned/pinned/large arrays, a frozen pinned array and a size query
(only explicitly pinned arrays are pinned).

Fix: pure array primops; the runtime ``GhcByteArray`` gains a ``pinned``
flag set by ``NewPinned`` and carried through ``Freeze``/``Resize``.
See Note [Pinned Byte Arrays].

Triad layout (INV-QUAL-007), self-authored in-memory JSTG fixtures:

* regression: each of the three primops previously died at
  ``unknown primop``; now they lower;
* positive (+): a kernel (size 16 *1000 + pinned(newPinned) *100 +
  pinned(newByteArray) *10 + pinned(frozen pinned)) lowers, encodes,
  verifies and evaluates to exactly ``16101`` -- the pinned native
  ``ghc -O2`` result of the same kernel;
* negative (-): wrong-arity applications refuse closed.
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
-- | w176 parity probe: CLR pinned/size byte-array query lowering.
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
gIdent n = AstIdent BindingEntity (Just "w176") (Just "Parity") "v" n Nothing Nothing

lIdent :: String -> Integer -> AstIdent
lIdent n o = AstIdent BindingEntity Nothing Nothing "v" n Nothing (Just o)

topBinder :: String -> AstBinder
topBinder n = AstBinder (gIdent n) [AstRep "lifted"] (Just True)

objBinder :: String -> Integer -> AstBinder
objBinder n o = AstBinder (lIdent n o) [AstRep "lifted"] Nothing

stateBinder :: String -> Integer -> AstBinder
stateBinder n o = AstBinder (lIdent n o) [AstRep "unlifted"] Nothing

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
cIdent n = AstIdent ConstructorEntity (Just "w176") (Just "Parity") "d" n Nothing Nothing

tIdent :: String -> AstIdent
tIdent n = AstIdent TyconEntity (Just "w176") (Just "Parity") "t" n Nothing Nothing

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

-- | The pinned @ghc -O2@ kernel (result 16101).
chainDoc :: AstDoc
chainDoc = AstDoc
  "2.2-draft" "w176" "Parity" []
  [AstBindGroup False [AstBind (topBinder "pinChain") rhs]] [tupDecl] [] []
  where
    rhs = AstClosure "reentrant" "current" [] [] body
      (Just [AstRep "int"]) Nothing
    -- bind @prim args@ (pure, int result) to an int lane, then continue
    pureI ord prim args cont =
      multiCase (primOp prim args) "t" ord [] cont
    body =
      step 300 "newPinnedByteArray#" [intArg 16] (objBinder "a" 302) $
      step 304 "newByteArray#" [intArg 16] (objBinder "b" 306) $
      step 308 "unsafeFreezeByteArray#" [vr "a" 302] (objBinder "f" 310) $
      pureI 400 "sizeofMutableByteArray#" [vr "b" 306] $
      pureI 401 "*#" [vr "t" 400, intArg 1000] $
      pureI 402 "isMutableByteArrayPinned#" [vr "a" 302] $
      pureI 403 "*#" [vr "t" 402, intArg 100] $
      pureI 404 "isMutableByteArrayPinned#" [vr "b" 306] $
      pureI 405 "*#" [vr "t" 404, intArg 10] $
      pureI 406 "isByteArrayPinned#" [vr "f" 310] $
      addAll 410 [("t", 401), ("t", 403), ("t", 405), ("t", 406)]

-- | Fold @+#@ over bound int lanes ending in the final binder.
addAll :: Integer -> [(String, Integer)] -> AstExpr
addAll ord ((n0, o0) : (n1, o1) : rest) = go ord (vr n0 o0) (vr n1 o1) rest
  where
    go k x y [] = multiCase (primOp "+#" [x, y]) "t" k [] (varE (lIdent "t" k))
    go k x y ((n, o) : more) =
      multiCase (primOp "+#" [x, y]) "t" k [] (go (k + 1) (vr "t" k) (vr n o) more)
addAll _ _ = varE (lIdent "t" 0)

-- | Allocate a byte array, then apply one pure int-result primop to it.
pureDoc :: String -> String -> AstDoc
pureDoc entry prim = AstDoc
  "2.2-draft" "w176" "Parity" []
  [AstBindGroup False [AstBind (topBinder entry) rhs]] [tupDecl] [] []
  where
    rhs = AstClosure "reentrant" "current" [] [] body
      (Just [AstRep "int"]) Nothing
    body = step 100 "newByteArray#" [intArg 8] (objBinder "a" 102)
      (primOp prim [vr "a" 102])

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

miniDoc :: String -> String -> [AstArg] -> [String] -> AstDoc
miniDoc name prim args reps = AstDoc
  "2.2-draft" "w176" "Parity" []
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
  case CLR.lowerDoc (miniDoc ("w176" ++ label) prim args ["lifted"]) of
    Left err -> check label
      (refusalClass err == cls && prim `isInfixOf` err)
    Right _ -> check label False

main :: IO ()
main = do
  r1 <- lowers "REGRESSION-SIZEOF-MUTABLE-LOWERS"
    (pureDoc "w176A" "sizeofMutableByteArray#")
  r2 <- lowers "REGRESSION-IS-BYTEARRAY-PINNED-LOWERS"
    (pureDoc "w176B" "isByteArrayPinned#")
  r3 <- lowers "REGRESSION-IS-MUTABLE-PINNED-LOWERS"
    (pureDoc "w176C" "isMutableByteArrayPinned#")
  let posLabel = "POSITIVE-PINNED-CHAIN-16101"
  p1 <- case CLR.lowerDoc chainDoc of
    Right asm -> case writeDll asm of
      Right dll -> case verifyDll dll of
        Right _ -> case evalMethod dll "pinChain" [] of
          Right (VInt 16101) -> check posLabel True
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
  n1 <- arityRefused "primop-arity" "NEGATIVE-SIZEOF-MUTABLE-ARITY"
    "sizeofMutableByteArray#" []
  n2 <- arityRefused "primop-arity" "NEGATIVE-IS-PINNED-ARITY"
    "isByteArrayPinned#" []
  n3 <- arityRefused "primop-arity" "NEGATIVE-IS-MUTABLE-PINNED-ARITY"
    "isMutableByteArrayPinned#" [intArg 0, intArg 1]
  if and [r1, r2, r3, p1, n1, n2, n3] then exitSuccess else exitFailure
"""


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path]:
    """Compile the probe with strict warnings; return (build, binary)."""
    assert GHC is not None
    src = tmp / "W176Probe.hs"
    src.write_text(PROBE)
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "w176-probe"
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


class MbW176ClrSuite35Triad(unittest.TestCase):
    """CLR pinned/size byte-array query lowering triad."""

    @classmethod
    def setUpClass(cls) -> None:
        if GHC is None:  # pragma: no cover - toolchain missing
            raise unittest.SkipTest("no pinned ghc available")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w176-parity-"))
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

    def test_regression_lowers(self) -> None:
        for lab in ("REGRESSION-SIZEOF-MUTABLE-LOWERS",
                    "REGRESSION-IS-BYTEARRAY-PINNED-LOWERS",
                    "REGRESSION-IS-MUTABLE-PINNED-LOWERS"):
            self.assertIn("PASS " + lab, self.probe_run.stdout)

    def test_positive_chain_matches_native(self) -> None:
        self.assertIn("PASS POSITIVE-PINNED-CHAIN-16101",
                      self.probe_run.stdout)

    def test_negative_arity_refused(self) -> None:
        for lab in ("NEGATIVE-SIZEOF-MUTABLE-ARITY",
                    "NEGATIVE-IS-PINNED-ARITY",
                    "NEGATIVE-IS-MUTABLE-PINNED-ARITY"):
            self.assertIn("PASS " + lab, self.probe_run.stdout)

    def test_fix_source_pins(self) -> None:
        clr = (ROOT / "native-hs" / "clr" / "JstgToCil.hs").read_text()
        rts = (ROOT / "native-hs" / "clr" / "GhcClrRtsGen.hs").read_text()
        for pin in ('"isByteArrayPinned#"', "byteArrayNewPinned"):
            self.assertIn(pin, clr, "missing CLR pin: " + pin)
        for pin in ('mkMethod "IsPinned"', "Note [Pinned Byte Arrays]"):
            self.assertIn(pin, rts, "missing RTS pin: " + pin)


if __name__ == "__main__":
    unittest.main()
