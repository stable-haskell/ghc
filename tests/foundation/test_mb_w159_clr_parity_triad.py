#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: CLR async-delivery `killThread#` parity (w159).

Defect (fixed in this slice, owned file ``native-hs/clr/JstgToCil.hs``):
GHC 9.14 implements both ``throwTo`` and ``killThread`` directly over the
``killThread#`` primop (``GHC.Internal.Conc.Sync.throwTo``), and the
inliner exposes it in Final STG -- verified with the pinned ``ghc -O2``::

    case killThread# [tid1 Conc.t2 void#] of s1 { ... }

so any real ``.hs`` using ``throwTo``/``killThread`` with inlining died
at ``unknown primop: killThread#`` on the CLR backend (observed
pre-fix: ``unknown primop: killThread# (2 args: ["lit","lit"])``).

Fix (same owned file): ``killThread#`` is admitted to
``isStatefulPrimop`` and lowers through the existing cooperative
``MaskEnqueue`` delivery path, exactly like ``throwTo#`` -- the target
thread id carries no schedulable content on this tier (children are
verified, never scheduled, ``INV-RTS-001``), so the arm drops the
target and enqueues the boxed payload; delivery surfaces at the next
safe point (``MaskPop``, ``catch#`` entry) instead of by preemption
(``INV-RTS-002``). See Note [Concurrency Core Lowering] there.

Triad layout (INV-QUAL-007), all on self-authored in-memory JSTG
fixtures (never the canonical kernels, INV-TEST-004):

* regression: ``killThread#`` previously died at ``unknown primop``;
  now lowers with the ``MaskEnqueue`` call present in the assembly;
* positive (+): the masked-delivery kernel (``maskAsyncExceptions#``
  around a self-``killThread#`` of ``77``, ``catch#`` outside unwraps)
  lowers, encodes (``writeDll``), verifies (``PeCliVerifier.verifyDll``)
  and evaluates (``CilSimOracle.evalMethod``) to exactly ``77`` --
  the ``throwTo#`` ``maskThrowCatch`` shape with the delivery
  primitive swapped in;
* negative (-): an arity-violating use (one value argument) refuses
  loudly through the stateful fallthrough (``unknown-primop`` class
  with the ``killThread#`` shape summary, same convention as the
  ``throwTo#`` family), and a genuinely unknown primop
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
-- | w159 parity probe: CLR killThread# async-delivery lowering.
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
gIdent n = AstIdent BindingEntity (Just "w159") (Just "Parity") "v" n Nothing Nothing

lIdent :: String -> Integer -> AstIdent
lIdent n o = AstIdent BindingEntity Nothing Nothing "v" n Nothing (Just o)

topBinder :: String -> AstBinder
topBinder n = AstBinder (gIdent n) [AstRep "lifted"] (Just True)

intBinder :: String -> Integer -> AstBinder
intBinder n o = AstBinder (lIdent n o) [AstRep "int"] Nothing

objBinder :: String -> Integer -> AstBinder
objBinder n o = AstBinder (lIdent n o) [AstRep "lifted"] Nothing

stateBinder :: String -> Integer -> AstBinder
stateBinder n o = AstBinder (lIdent n o) [AstRep "unlifted"] Nothing

intArg :: Integer -> AstArg
intArg k = AstLitArg (NumberLiteral "int" (show k))

intExpr :: Integer -> AstExpr
intExpr k = AstLit (NumberLiteral "int" (show k))

nullState :: AstArg
nullState = AstLitArg NullAddrLiteral

primOpR :: String -> [AstArg] -> [String] -> AstExpr
primOpR name args reps = AstOp (PrimOp name) args (map AstRep reps) Nothing

cIdent :: String -> AstIdent
cIdent n = AstIdent ConstructorEntity (Just "w159") (Just "Parity") "d" n Nothing Nothing

tIdent :: String -> AstIdent
tIdent n = AstIdent TyconEntity (Just "w159") (Just "Parity") "t" n Nothing Nothing

tupDecl :: AstConstructor
tupDecl = AstConstructor (cIdent "(#,#)") (tIdent "(#,#)") 1 2 (UnboxedLayout "tuple")

conExpr :: String -> [AstArg] -> AstExpr
conExpr c args = AstCon (cIdent c) args []

multiCase :: AstExpr -> String -> Integer -> [AstBinder] -> AstExpr -> AstExpr
multiCase scrut binderName ord lanes body =
  AstCase scrut (stateBinder binderName ord)
    (MultiAlt (fromIntegral (length lanes)))
    [AstAlt DefaultAlt lanes body]

-- | Minimal single-binding doc (no tables) for refusal/surface checks.
miniDoc :: String -> String -> [AstArg] -> [String] -> AstDoc
miniDoc name prim args reps = AstDoc
  "2.2-draft" "w159" "Parity" []
  [AstBindGroup False [AstBind (topBinder name) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "current" [] []
      (primOpR prim args reps) (Just [AstRep "lifted"]) Nothing

-- | maskKillCatch: maskAsyncExceptions# around an action that reads its
-- own thread id and killThread#s 77 to it; catch# outside unwraps.
-- Expect 77 (the throwTo# maskThrowCatch shape with the real delivery
-- primitive swapped in).
maskKillCatchDoc :: AstDoc
maskKillCatchDoc = AstDoc
  "2.2-draft" "w159" "Parity" []
  [AstBindGroup False [AstBind (topBinder "maskKillCatch") mainRhs]] [tupDecl] [] []
  where
    thrower = lIdent "thrower" 1000
    actC = lIdent "actC" 1001
    hdl = lIdent "hdl" 1002
    mainRhs = AstClosure "reentrant" "current" [] []
      (AstLet False [throwerBind, actCBind, hdlBind] (multiCase
        (primOpR "catch#" [AstVar actC, AstVar hdl, nullState] ["lifted"])
        "st" 1012 [stateBinder "s1" 1013, intBinder "v" 1014]
        (primOpR "+#" [AstVar (lIdent "v" 1014), intArg 0] ["int"])))
      (Just [AstRep "int"]) Nothing
    throwerBind = AstBind (AstBinder thrower [AstRep "lifted"] Nothing)
      (AstClosure "reentrant" "current" [] [stateBinder "s" 1003]
        throwerBody (Just [AstRep "lifted"]) Nothing)
    throwerBody = multiCase
      (primOpR "myThreadId#" [nullState] ["lifted"])
      "st" 1004 [stateBinder "s2" 1005, objBinder "tid" 1006]
      (multiCase
        (primOpR "killThread#"
          [AstVar (lIdent "tid" 1006), intArg 77, nullState] ["lifted"])
        "st" 1007 [stateBinder "s3" 1008, objBinder "u" 1009]
        (AstLet False
          [AstBind (intBinder "z" 1010)
            (AstClosure "reentrant" "dont-care" [] [] (intExpr 0)
              Nothing Nothing)]
          (conExpr "(#,#)"
            [AstLitArg NullAddrLiteral, AstVar (lIdent "z" 1010)])))
    actCBind = AstBind (AstBinder actC [AstRep "lifted"] Nothing)
      (AstClosure "reentrant" "current" [thrower]
        [stateBinder "s" 1011]
        actCBody (Just [AstRep "lifted"]) Nothing)
    actCBody = multiCase
      (primOpR "maskAsyncExceptions#" [AstVar thrower, nullState]
        ["lifted"])
      "st" 1015 [stateBinder "s4" 1016, objBinder "r0" 1017]
      (conExpr "(#,#)"
        [AstLitArg NullAddrLiteral, AstVar (lIdent "r0" 1017)])
    hdlBind = AstBind (AstBinder hdl [AstRep "lifted"] Nothing)
      (AstClosure "reentrant" "current" []
        [objBinder "e" 1018, stateBinder "s" 1019]
        (conExpr "(#,#)"
          [AstLitArg NullAddrLiteral, AstVar (lIdent "e" 1018)])
        (Just [AstRep "lifted"]) Nothing)

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

main :: IO ()
main = do
  r1 <- case CLR.lowerDoc (miniDoc "w159Kill" "killThread#" [intArg 0, intArg 41, nullState] ["lifted"]) of
    Right asm -> check "REGRESSION-KILLTHREAD-LOWERS" ("MaskEnqueue" `isInfixOf` show asm)
    Left err -> do
      hPutStrLn stderr ("killThread# refused: " ++ err)
      check "REGRESSION-KILLTHREAD-LOWERS" False
  p1 <- case CLR.lowerDoc maskKillCatchDoc of
    Right asm -> case writeDll asm of
      Right dll -> case verifyDll dll of
        Right _ -> case evalMethod dll "maskKillCatch" [] of
          Right (VInt 77) -> check "POSITIVE-MASK-KILL-CATCH-77" True
          Right got -> do
            hPutStrLn stderr ("eval got: " ++ show got)
            check "POSITIVE-MASK-KILL-CATCH-77" False
          Left err -> do
            hPutStrLn stderr ("eval refused: " ++ err)
            check "POSITIVE-MASK-KILL-CATCH-77" False
        Left err -> do
          hPutStrLn stderr ("verify refused: " ++ err)
          check "POSITIVE-MASK-KILL-CATCH-77" False
      Left err -> do
        hPutStrLn stderr ("encode refused: " ++ err)
        check "POSITIVE-MASK-KILL-CATCH-77" False
    Left err -> do
      hPutStrLn stderr ("lower refused: " ++ err)
      check "POSITIVE-MASK-KILL-CATCH-77" False
  n1 <- case CLR.lowerDoc (miniDoc "w159Neg" "killThread#" [intArg 1, nullState] ["lifted"]) of
    Left err -> check "NEGATIVE-KILLTHREAD-ARITY"
      (refusalClass err == "unknown-primop" && "killThread#" `isInfixOf` err)
    Right _ -> check "NEGATIVE-KILLTHREAD-ARITY" False
  n2 <- case CLR.lowerDoc (miniDoc "w159Neg2" "frobNicate#" [intArg 1] ["int"]) of
    Left err -> check "NEGATIVE-UNKNOWN-PRIMOP"
      (refusalClass err == "unknown-primop" && "frobNicate#" `isInfixOf` err)
    Right _ -> check "NEGATIVE-UNKNOWN-PRIMOP" False
  if and [r1, p1, n1, n2]
    then exitSuccess
    else exitFailure
"""


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path]:
    """Compile the probe with -Wall -Werror; return (build, binary)."""
    assert GHC is not None
    src = tmp / "W159Probe.hs"
    src.write_text(PROBE)
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "w159-probe"
    build = subprocess.run(
        [GHC, "--make", "-O0", "-Wall", "-Werror",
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


class MbW159ClrParityTriad(unittest.TestCase):
    """CLR killThread# async-delivery lowering triad."""

    @classmethod
    def setUpClass(cls) -> None:
        if GHC is None:  # pragma: no cover - toolchain missing
            raise unittest.SkipTest("no pinned ghc available")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w159-parity-"))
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

    def test_regression_killthread_lowers(self) -> None:
        self.assertIn("PASS REGRESSION-KILLTHREAD-LOWERS",
                      self.probe_run.stdout)

    def test_positive_mask_kill_catch_77(self) -> None:
        self.assertIn("PASS POSITIVE-MASK-KILL-CATCH-77",
                      self.probe_run.stdout)

    def test_negative_arity_and_unknown_refused(self) -> None:
        self.assertIn("PASS NEGATIVE-KILLTHREAD-ARITY",
                      self.probe_run.stdout)
        self.assertIn("PASS NEGATIVE-UNKNOWN-PRIMOP",
                      self.probe_run.stdout)

    def test_fix_source_pins(self) -> None:
        clr = (ROOT / "native-hs" / "clr" / "JstgToCil.hs"
               ).read_text()
        for pin in ('"killThread#", "yield#"',
                    '("killThread#", [_, val])',
                    "Note [Concurrency Core Lowering]"):
            self.assertIn(pin, clr, "missing CLR pin: " + pin)


if __name__ == "__main__":
    unittest.main()
