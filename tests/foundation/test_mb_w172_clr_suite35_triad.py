#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: CLR ByteArray#-to-Addr# copies (w172).

Defect (fixed in this slice, owned file ``native-hs/clr/JstgToCil.hs``):
real ``.hs`` using ``copyByteArrayToAddr#``,
``copyMutableByteArrayToAddr#`` or
``copyMutableByteArrayNonOverlapping#`` died at ``unknown primop`` on
the CLR backend. Verified with the pinned ``ghc -O2``: a direct
``GHC.Exts`` kernel keeps all three spellings in
``Main.dump-stg-final``.

Fix (same owned file): the two ``...ToAddr#`` spellings lower through
``lowerAddrMemOp`` over the shared ``byteArrayBlit`` lane with the
destination ``Addr#`` decomposed to ``(array, offset)``; the
non-overlapping copy joins the ``copyMutableByteArray#`` arm. See Note
[ByteArray to Address Copies].

Triad layout (INV-QUAL-007), all on self-authored in-memory JSTG
fixtures (never the canonical kernels, INV-TEST-004):

* regression: each of the three spellings previously died at
  ``unknown primop``; now each lowers;
* positive (+): one chained kernel lowers, encodes, verifies and
  evaluates to exactly ``1445952395837374977`` -- the pinned native
  ``ghc -O2`` checksum of the same kernel (non-overlapping copy at 8,
  mutable copy-to-addr at +20, frozen copy-to-addr at +4, three word
  read-backs);
* negative (-): arity-violating ``copyByteArrayToAddr#`` and
  ``copyMutableByteArrayNonOverlapping#`` refuse closed (``primop-arity`` and ``unknown-primop`` respectively).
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
-- | w172 parity probe: CLR ByteArray#-to-Addr# copy lowering.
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
gIdent n = AstIdent BindingEntity (Just "w172") (Just "Parity") "v" n Nothing Nothing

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
cIdent n = AstIdent ConstructorEntity (Just "w172") (Just "Parity") "d" n Nothing Nothing

tIdent :: String -> AstIdent
tIdent n = AstIdent TyconEntity (Just "w172") (Just "Parity") "t" n Nothing Nothing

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

-- | The pinned @ghc -O2@ kernel (checksum 1445952395837374977).
chainDoc :: AstDoc
chainDoc = AstDoc
  "2.2-draft" "w172" "Parity" []
  [AstBindGroup False [AstBind (topBinder "copyChain") rhs]] [tupDecl] [] []
  where
    rhs = AstClosure "reentrant" "current" [] [] body
      (Just [AstRep "int"]) Nothing
    body =
      step 300 "newByteArray#" [intArg 8] (objBinder "src" 301) $
      step 304 "writeIntArray#" [vr "src" 301, intArg 0, intArg 578437695752307201]
        (objBinder "w" 305) $
      step 308 "newPinnedByteArray#" [intArg 24] (objBinder "dst" 302) $
      step 312 "setByteArray#" [vr "dst" 302, intArg 0, intArg 24, intArg 0]
        (objBinder "z" 313) $
      step 316 "copyMutableByteArrayNonOverlapping#"
        [vr "src" 301, intArg 0, vr "dst" 302, intArg 8, intArg 8]
        (objBinder "c1" 317) $
      AstLet False
        [ objLet "a0" 320 [lIdent "dst" 302]
            (primOpR "mutableByteArrayContents#" [vr "dst" 302] ["addr"])
        , objLet "a20" 321 [lIdent "a0" 320]
            (primOp "plusAddr#" [vr "a0" 320, intArg 20])
        , objLet "a4" 322 [lIdent "a0" 320]
            (primOp "plusAddr#" [vr "a0" 320, intArg 4])
        ] $
      step 330 "copyMutableByteArrayToAddr#"
        [vr "src" 301, intArg 0, vr "a20" 321, intArg 4] (objBinder "c2" 331) $
      step 334 "unsafeFreezeByteArray#" [vr "src" 301] (objBinder "fsrc" 335) $
      step 338 "copyByteArrayToAddr#"
        [vr "fsrc" 335, intArg 4, vr "a4" 322, intArg 4] (objBinder "c3" 339) $
      readStep 342 0 $ readStep 346 1 $ readStep 350 2 $
      multiCase (primOp "+#" [vr "r0" 344, vr "r1" 348]) "p" 360
        [] (multiCase (primOp "+#" [vr "p" 360, vr "r2" 352]) "q" 361 []
             (varE (lIdent "q" 361)))

singleDoc :: String -> String -> [AstArg] -> AstDoc
singleDoc entry prim args = AstDoc
  "2.2-draft" "w172" "Parity" []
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
  "2.2-draft" "w172" "Parity" []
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
  case CLR.lowerDoc (miniDoc ("w172" ++ label) prim args ["lifted"]) of
    Left err -> check label
      (refusalClass err == cls && prim `isInfixOf` err)
    Right _ -> check label False

main :: IO ()
main = do
  let a = vr "a" 102
  r1 <- lowers "REGRESSION-COPY-TO-ADDR-LOWERS" (singleDoc "w172A" "copyByteArrayToAddr#"
          [a, intArg 0, AstLitArg NullAddrLiteral, intArg 0])
  r2 <- lowers "REGRESSION-COPY-MUT-TO-ADDR-LOWERS" (singleDoc "w172B" "copyMutableByteArrayToAddr#"
          [a, intArg 0, AstLitArg NullAddrLiteral, intArg 0])
  r3 <- lowers "REGRESSION-COPY-NONOVERLAP-LOWERS" (singleDoc "w172C" "copyMutableByteArrayNonOverlapping#"
          [a, intArg 0, a, intArg 0, intArg 0])
  p1 <- case CLR.lowerDoc chainDoc of
    Right asm -> case writeDll asm of
      Right dll -> case verifyDll dll of
        Right _ -> case evalMethod dll "copyChain" [] of
          Right (VInt 1445952395837374977) -> check "POSITIVE-COPY-CHAIN-1445952395837374977" True
          Right got -> do
            hPutStrLn stderr ("eval got: " ++ show got)
            check "POSITIVE-COPY-CHAIN-1445952395837374977" False
          Left err -> do
            hPutStrLn stderr ("eval refused: " ++ err)
            check "POSITIVE-COPY-CHAIN-1445952395837374977" False
        Left err -> do
          hPutStrLn stderr ("verify refused: " ++ err)
          check "POSITIVE-COPY-CHAIN-1445952395837374977" False
      Left err -> do
        hPutStrLn stderr ("encode refused: " ++ err)
        check "POSITIVE-COPY-CHAIN-1445952395837374977" False
    Left err -> do
      hPutStrLn stderr ("lower refused: " ++ err)
      check "POSITIVE-COPY-CHAIN-1445952395837374977" False
  n1 <- arityRefused "primop-arity" "NEGATIVE-COPY-TO-ADDR-ARITY" "copyByteArrayToAddr#" [intArg 0]
  n2 <- arityRefused "unknown-primop" "NEGATIVE-NONOVERLAP-ARITY" "copyMutableByteArrayNonOverlapping#" [intArg 0, intArg 1]
  if and [r1, r2, r3, p1, n1, n2] then exitSuccess else exitFailure
"""


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path]:
    """Compile the probe with strict warnings; return (build, binary)."""
    assert GHC is not None
    src = tmp / "W172Probe.hs"
    src.write_text(PROBE)
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "w172-probe"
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


class MbW172ClrSuite35Triad(unittest.TestCase):
    """CLR ByteArray#-to-Addr# copy lowering triad."""

    @classmethod
    def setUpClass(cls) -> None:
        if GHC is None:  # pragma: no cover - toolchain missing
            raise unittest.SkipTest("no pinned ghc available")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w172-parity-"))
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

    def test_regression_copy_family_lowers(self) -> None:
        for leg in ("REGRESSION-COPY-TO-ADDR-LOWERS",
                    "REGRESSION-COPY-MUT-TO-ADDR-LOWERS",
                    "REGRESSION-COPY-NONOVERLAP-LOWERS"):
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.probe_run.stdout)

    def test_positive_chain_matches_native(self) -> None:
        self.assertIn("PASS POSITIVE-COPY-CHAIN-1445952395837374977",
                      self.probe_run.stdout)

    def test_negative_arity_refused(self) -> None:
        self.assertIn("PASS NEGATIVE-COPY-TO-ADDR-ARITY",
                      self.probe_run.stdout)
        self.assertIn("PASS NEGATIVE-NONOVERLAP-ARITY",
                      self.probe_run.stdout)

    def test_fix_source_pins(self) -> None:
        clr = (ROOT / "native-hs" / "clr" / "JstgToCil.hs").read_text()
        for pin in ('"copyByteArrayToAddr#"',
                    '"copyMutableByteArrayToAddr#"',
                    '"copyMutableByteArrayNonOverlapping#"',
                    "Note [ByteArray to Address Copies]"):
            self.assertIn(pin, clr, "missing CLR pin: " + pin)


if __name__ == "__main__":
    unittest.main()
