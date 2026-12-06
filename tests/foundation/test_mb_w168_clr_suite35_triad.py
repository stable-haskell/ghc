#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: CLR sub-word array compare-and-swap (w168).

Defect (fixed in this slice, owned file ``native-hs/clr/JstgToCil.hs``):
real ``.hs`` using the narrow ``MutableByteArray#`` compare-and-swap
family died at ``unknown primop: casInt8Array#`` (and its 16/32/64
siblings) on the CLR backend. Verified with the pinned ``ghc -O2``: a
direct ``GHC.Exts`` kernel keeps ``casInt8Array#`` / ``casInt16Array#``
/ ``casInt32Array#`` / ``casInt64Array#`` in ``Main.dump-stg-final``.
The pre-existing ``casIntArray#`` arm is the full-word index, so any
narrow spelling refused before CIL was emitted. The address-relative
``atomicCasWord8Addr#`` spelling stays refused (the w166 sentinel).

Fix (same owned file): the four spellings lower through
``lowerCasArray``. The element index is scaled by the shared lane
(``laneSub``), the observed element is sign-extended, and the store
reuses ``elemWriteCode`` so neighbouring bytes stay intact. The
expected operand is sign-extended the same way before ``ceq`` (``Int8#``
``-5`` matches a stored ``0xFB``). Single-capability exact, like
``casIntArray#`` (``INV-RTS-001``); true multi-threaded atomicity
arrives with the scheduler. See Note [Sub-word Array Compare-and-Swap].

Triad layout (INV-QUAL-007), all on self-authored in-memory JSTG
fixtures (never the canonical kernels, INV-TEST-004):

* regression: each of the four spellings previously died at ``unknown
  primop``; now each lowers (a focused new-array-then-cas document);
* positive (+): one chained kernel zeroes a 16-byte array, then runs
  the nine CAS steps and six read-backs below, and lowers, encodes
  (``writeDll``), verifies (``PeCliVerifier.verifyDll``) and evaluates
  (``CilSimOracle.evalMethod``) to exactly ``20000201069`` -- the
  pinned native ``ghc -O2`` checksum. Observed olds are ``0, 100, -5,
  0, 1000, 0, 100000, 0, 10000000000`` and the read-backs are byte0
  ``0``, byte1 ``-5``, byte2 ``-24`` (low byte of little-endian
  ``1000``), byte3 ``3``, the ``Int32#`` ``100000`` and the ``Int64#``
  ``10000000000``. The byte2/byte3 pair is the neighbour-preservation
  oracle: the 16-bit CAS must not clobber byte1, and the 32-bit CAS
  must not clobber bytes 2-3;
* negative (-): an arity-violating ``casInt8Array#`` (one argument)
  refuses as ``primop-arity``, and the reserved address spelling
  ``atomicCasWord8Addr#`` still refuses as ``unknown-primop``. Neither
  silently stubs.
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
-- | w168 parity probe: CLR sub-word array compare-and-swap lowering.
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
gIdent n = AstIdent BindingEntity (Just "w168") (Just "Parity") "v" n Nothing Nothing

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
cIdent n = AstIdent ConstructorEntity (Just "w168") (Just "Parity") "d" n Nothing Nothing

tIdent :: String -> AstIdent
tIdent n = AstIdent TyconEntity (Just "w168") (Just "Parity") "t" n Nothing Nothing

tupDecl :: AstConstructor
tupDecl = AstConstructor (cIdent "(#,#)") (tIdent "(#,#)") 1 2 (UnboxedLayout "tuple")

multiCase :: AstExpr -> String -> Integer -> [AstBinder] -> AstExpr -> AstExpr
multiCase scrut binderName ord lanes body =
  AstCase scrut (stateBinder binderName ord)
    (MultiAlt (fromIntegral (length lanes)))
    [AstAlt DefaultAlt lanes body]

arrVar :: AstArg
arrVar = AstVar (lIdent "arr" 202)

-- | One step of the native-matched chain. 'CasS' is
-- @prim ix expected new@; 'ReadS' reads the element back.
data Step
  = CasS String Integer Integer Integer
  | ReadS String Integer

-- | The pinned @ghc -O2@ chain. Olds then read-backs sum to
-- 20000201069. Byte 2 reading -24 is the little-endian low byte of
-- the stored Int16# 1000, and it proves the later Int32# CAS did not
-- clobber that lane.
steps :: [Step]
steps =
  [ CasS "casInt8Array#" 1 0 100
  , CasS "casInt8Array#" 1 100 (-5)
  , CasS "casInt8Array#" 1 0 1
  , CasS "casInt16Array#" 1 0 1000
  , CasS "casInt16Array#" 1 1 2
  , CasS "casInt32Array#" 1 0 100000
  , CasS "casInt32Array#" 1 1 2
  , CasS "casInt64Array#" 1 0 10000000000
  , CasS "casInt64Array#" 1 1 2
  , ReadS "readInt8Array#" 0
  , ReadS "readInt8Array#" 1
  , ReadS "readInt8Array#" 2
  , ReadS "readInt8Array#" 3
  , ReadS "readInt32Array#" 1
  , ReadS "readInt64Array#" 1
  ]

stepCase :: Integer -> Step -> AstExpr -> AstExpr
stepCase ord step cont =
  let resOrd = ord + 2
      call = case step of
        CasS prim ix ev nv ->
          primOpR prim
            [arrVar, intArg ix, intArg ev, intArg nv, nullState] ["lifted"]
        ReadS prim ix ->
          primOpR prim [arrVar, intArg ix, nullState] ["lifted"]
  in multiCase call "st" ord
       [stateBinder "s" (ord + 1), intBinder "v" resOrd] cont

-- | Left-associated sum of the step results. The empty list is
-- unreachable (the chain is nonempty) and still total.
sumVals :: [AstIdent] -> AstExpr
sumVals [] = primOp "+#" [intArg 0, intArg 0]
sumVals (v : vs) = foldPairs v vs 800

foldPairs :: AstIdent -> [AstIdent] -> Integer -> AstExpr
foldPairs acc [] _ = varE acc
foldPairs acc (w : ws) ord =
  let s = lIdent "p" ord
  in multiCase (primOp "+#" [AstVar acc, AstVar w]) "p" ord []
       (foldPairs s ws (ord + 1))

buildChain :: AstExpr
buildChain = foldr wrap (sumVals ids) (zip [0 ..] steps)
  where
    ids :: [AstIdent]
    ids = [lIdent "v" (400 + toInteger i * 3 + 2) | i <- [0 .. n - 1]]
    n :: Int
    n = length steps
    wrap :: (Int, Step) -> AstExpr -> AstExpr
    wrap (i, st) cont = stepCase (400 + toInteger i * 3) st cont

-- | Focused single-op document. Pre-fix every spelling died at
-- @unknown primop@; post-fix each lowers.
singleCasDoc :: String -> String -> AstDoc
singleCasDoc entry prim = AstDoc
  "2.2-draft" "w168" "Parity" []
  [AstBindGroup False [AstBind (topBinder entry) rhs]] [tupDecl] [] []
  where
    rhs = AstClosure "reentrant" "current" [] [] body
      (Just [AstRep "int"]) Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 8, nullState] ["lifted"])
      "st" 100 [stateBinder "s" 101, objBinder "a" 102]
      (multiCase
        (primOpR prim
          [AstVar (lIdent "a" 102), intArg 0, intArg 0, intArg 1, nullState]
          ["lifted"])
        "st2" 104 [stateBinder "s2" 105, intBinder "o" 106]
        (varE (lIdent "o" 106)))

-- | Chained kernel matching the pinned native @ghc -O2@ program:
-- explicit zero fill, nine CAS steps, six read-backs, checksum
-- 20000201069.
chainDoc :: AstDoc
chainDoc = AstDoc
  "2.2-draft" "w168" "Parity" []
  [AstBindGroup False [AstBind (topBinder "casChain") rhs]] [tupDecl] [] []
  where
    rhs = AstClosure "reentrant" "current" [] [] body
      (Just [AstRep "int"]) Nothing
    body = multiCase
      (primOpR "newByteArray#" [intArg 16, nullState] ["lifted"])
      "st" 200 [stateBinder "s" 201, objBinder "arr" 202]
      (multiCase
        (primOpR "setByteArray#"
          [arrVar, intArg 0, intArg 16, intArg 0, nullState] ["lifted"])
        "st2" 210 [stateBinder "s2" 211, objBinder "u" 212]
        buildChain)

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

-- | Minimal single-binding doc (no tables) for refusal-surface checks.
miniDoc :: String -> String -> [AstArg] -> [String] -> AstDoc
miniDoc name prim args reps = AstDoc
  "2.2-draft" "w168" "Parity" []
  [AstBindGroup False [AstBind (topBinder name) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "current" [] []
      (primOpR prim args reps) (Just [AstRep "lifted"]) Nothing

main :: IO ()
main = do
  r8 <- case CLR.lowerDoc (singleCasDoc "w168Cas8" "casInt8Array#") of
    Right _ -> check "REGRESSION-CAS8-LOWERS" True
    Left err -> do
      hPutStrLn stderr ("casInt8Array# refused: " ++ err)
      check "REGRESSION-CAS8-LOWERS" False
  r16 <- case CLR.lowerDoc (singleCasDoc "w168Cas16" "casInt16Array#") of
    Right _ -> check "REGRESSION-CAS16-LOWERS" True
    Left err -> do
      hPutStrLn stderr ("casInt16Array# refused: " ++ err)
      check "REGRESSION-CAS16-LOWERS" False
  r32 <- case CLR.lowerDoc (singleCasDoc "w168Cas32" "casInt32Array#") of
    Right _ -> check "REGRESSION-CAS32-LOWERS" True
    Left err -> do
      hPutStrLn stderr ("casInt32Array# refused: " ++ err)
      check "REGRESSION-CAS32-LOWERS" False
  r64 <- case CLR.lowerDoc (singleCasDoc "w168Cas64" "casInt64Array#") of
    Right _ -> check "REGRESSION-CAS64-LOWERS" True
    Left err -> do
      hPutStrLn stderr ("casInt64Array# refused: " ++ err)
      check "REGRESSION-CAS64-LOWERS" False
  p1 <- case CLR.lowerDoc chainDoc of
    Right asm -> case writeDll asm of
      Right dll -> case verifyDll dll of
        Right _ -> case evalMethod dll "casChain" [] of
          Right (VInt 20000201069) -> check "POSITIVE-CAS-CHAIN-20000201069" True
          Right got -> do
            hPutStrLn stderr ("eval got: " ++ show got)
            check "POSITIVE-CAS-CHAIN-20000201069" False
          Left err -> do
            hPutStrLn stderr ("eval refused: " ++ err)
            check "POSITIVE-CAS-CHAIN-20000201069" False
        Left err -> do
          hPutStrLn stderr ("verify refused: " ++ err)
          check "POSITIVE-CAS-CHAIN-20000201069" False
      Left err -> do
        hPutStrLn stderr ("encode refused: " ++ err)
        check "POSITIVE-CAS-CHAIN-20000201069" False
    Left err -> do
      hPutStrLn stderr ("lower refused: " ++ err)
      check "POSITIVE-CAS-CHAIN-20000201069" False
  n1 <- case CLR.lowerDoc (miniDoc "w168Neg" "casInt8Array#" [intArg 0] ["lifted"]) of
    Left err -> check "NEGATIVE-CAS-ARITY"
      (refusalClass err == "primop-arity" && "casInt8Array#" `isInfixOf` err)
    Right _ -> check "NEGATIVE-CAS-ARITY" False
  n2 <- case CLR.lowerDoc (miniDoc "w168Neg2" "atomicCasWord8Addr#" [intArg 0, intArg 1] ["lifted"]) of
    Left err -> check "NEGATIVE-ADDR-SUBWORD-STAYS"
      (refusalClass err == "unknown-primop" && "atomicCasWord8Addr#" `isInfixOf` err)
    Right _ -> check "NEGATIVE-ADDR-SUBWORD-STAYS" False
  if and [r8, r16, r32, r64, p1, n1, n2]
    then exitSuccess
    else exitFailure
"""


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path]:
    """Compile the probe with strict warnings; return (build, binary)."""
    assert GHC is not None
    src = tmp / "W168Probe.hs"
    src.write_text(PROBE)
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "w168-probe"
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


class MbW168ClrSuite35Triad(unittest.TestCase):
    """CLR sub-word array compare-and-swap lowering triad."""

    @classmethod
    def setUpClass(cls) -> None:
        if GHC is None:  # pragma: no cover - toolchain missing
            raise unittest.SkipTest("no pinned ghc available")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w168-parity-"))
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
        for leg in ("REGRESSION-CAS8-LOWERS",
                    "REGRESSION-CAS16-LOWERS",
                    "REGRESSION-CAS32-LOWERS",
                    "REGRESSION-CAS64-LOWERS"):
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.probe_run.stdout)

    def test_positive_chain_matches_native(self) -> None:
        self.assertIn("PASS POSITIVE-CAS-CHAIN-20000201069",
                      self.probe_run.stdout)

    def test_negative_arity_and_addr_subword_refused(self) -> None:
        self.assertIn("PASS NEGATIVE-CAS-ARITY", self.probe_run.stdout)
        self.assertIn("PASS NEGATIVE-ADDR-SUBWORD-STAYS",
                      self.probe_run.stdout)

    def test_fix_source_pins(self) -> None:
        clr = (ROOT / "native-hs" / "clr" / "JstgToCil.hs").read_text()
        for pin in ('"casInt8Array#"',
                    '"casInt16Array#"',
                    '"casInt32Array#"',
                    '"casInt64Array#"',
                    "casArrayLanes",
                    "lowerCasArray",
                    "Note [Sub-word Array Compare-and-Swap]"):
            self.assertIn(pin, clr, "missing CLR pin: " + pin)


if __name__ == "__main__":
    unittest.main()
