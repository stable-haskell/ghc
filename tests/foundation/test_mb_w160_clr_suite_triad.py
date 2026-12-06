#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: CLR pacing-sleep ``delay#`` parity (w160).

Defect (fixed in this slice, owned file ``native-hs/clr/JstgToCil.hs``):
real ``.hs`` using ``threadDelay`` died at ``unknown primop: delay#``
on the CLR backend. Verified with the pinned ``ghc -O2``: ``main =
threadDelay 1000`` exposes ``case delay# [1000# void#] of s' ...`` in
Final STG on the unbound-thread path, so any inlined pacing sleep in a
``suite35``/``NoFib`` program refused loudly before any CIL was
emitted (pre-fix: ``unknown primop: delay# (1 args: ["lit"])``).

Fix (same owned file): ``delay#`` is admitted to
``isStatefulPrimop`` and lowers to a completed unit exactly like
``yield#`` -- this tier has no timer manager or preemptive scheduler
(``INV-RTS-001``), so the microsecond duration carries no schedulable
content and is dropped; sequencing (values, exceptions, masking) is
preserved while wall-clock pacing is target-defined. The bound-thread
``threadDelay1`` RTS-call path keeps refusing as an unsupported
foreign operation rather than silently miscompiling. See Note
[Concurrency Core Lowering] there.

Triad layout (INV-QUAL-007), all on self-authored in-memory JSTG
fixtures (never the canonical kernels, INV-TEST-004):

* regression: ``delay#`` previously died at ``unknown primop``;
  now lowers to the unit-pair carrier;
* positive (+): a ``delay#``-then-``+#`` kernel lowers, encodes
  (``writeDll``), verifies (``PeCliVerifier.verifyDll``) and
  evaluates (``CilSimOracle.evalMethod``) to exactly ``42`` --
  proving the sleep sequences like a unit effect and the value lane
  is untouched;
* negative (-): an arity-violating use (zero value arguments)
  refuses loudly through the stateful fallthrough (``unknown-primop``
  class with the ``delay#`` shape summary, same convention as the
  ``yield#`` family), and a genuinely unknown primop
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
-- | w160 parity probe: CLR delay# pacing-sleep lowering.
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
gIdent n = AstIdent BindingEntity (Just "w160") (Just "Parity") "v" n Nothing Nothing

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

cIdent :: String -> AstIdent
cIdent n = AstIdent ConstructorEntity (Just "w160") (Just "Parity") "d" n Nothing Nothing

tIdent :: String -> AstIdent
tIdent n = AstIdent TyconEntity (Just "w160") (Just "Parity") "t" n Nothing Nothing

tupDecl :: AstConstructor
tupDecl = AstConstructor (cIdent "(#,#)") (tIdent "(#,#)") 1 2 (UnboxedLayout "tuple")

multiCase :: AstExpr -> String -> Integer -> [AstBinder] -> AstExpr -> AstExpr
multiCase scrut binderName ord lanes body =
  AstCase scrut (stateBinder binderName ord)
    (MultiAlt (fromIntegral (length lanes)))
    [AstAlt DefaultAlt lanes body]

-- | Minimal single-binding doc (no tables) for refusal/surface checks.
miniDoc :: String -> String -> [AstArg] -> [String] -> AstDoc
miniDoc name prim args reps = AstDoc
  "2.2-draft" "w160" "Parity" []
  [AstBindGroup False [AstBind (topBinder name) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "current" [] []
      (primOpR prim args reps) (Just [AstRep "lifted"]) Nothing

-- | delayThen: sequence a 1000us pacing sleep, then answer 42.
-- Expect 42 (the sleep completes as a unit; the value lane is
-- untouched by the dropped duration).
delayThenDoc :: AstDoc
delayThenDoc = AstDoc
  "2.2-draft" "w160" "Parity" []
  [AstBindGroup False [AstBind (topBinder "delayThen") mainRhs]] [tupDecl] [] []
  where
    mainRhs = AstClosure "reentrant" "current" [] []
      (multiCase
        (primOpR "delay#" [intArg 1000, nullState] ["lifted"])
        "st" 2000 [stateBinder "s1" 2001, objBinder "u" 2002]
        (primOp "+#" [intArg 41, intArg 1]))
      (Just [AstRep "int"]) Nothing

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

main :: IO ()
main = do
  r1 <- case CLR.lowerDoc (miniDoc "w160Delay" "delay#" [intArg 1000, nullState] ["lifted"]) of
    Right asm -> check "REGRESSION-DELAY-LOWERS" ("ValueTuple2" `isInfixOf` show asm)
    Left err -> do
      hPutStrLn stderr ("delay# refused: " ++ err)
      check "REGRESSION-DELAY-LOWERS" False
  p1 <- case CLR.lowerDoc delayThenDoc of
    Right asm -> case writeDll asm of
      Right dll -> case verifyDll dll of
        Right _ -> case evalMethod dll "delayThen" [] of
          Right (VInt 42) -> check "POSITIVE-DELAY-THEN-42" True
          Right got -> do
            hPutStrLn stderr ("eval got: " ++ show got)
            check "POSITIVE-DELAY-THEN-42" False
          Left err -> do
            hPutStrLn stderr ("eval refused: " ++ err)
            check "POSITIVE-DELAY-THEN-42" False
        Left err -> do
          hPutStrLn stderr ("verify refused: " ++ err)
          check "POSITIVE-DELAY-THEN-42" False
      Left err -> do
        hPutStrLn stderr ("encode refused: " ++ err)
        check "POSITIVE-DELAY-THEN-42" False
    Left err -> do
      hPutStrLn stderr ("lower refused: " ++ err)
      check "POSITIVE-DELAY-THEN-42" False
  n1 <- case CLR.lowerDoc (miniDoc "w160Neg" "delay#" [nullState] ["lifted"]) of
    Left err -> check "NEGATIVE-DELAY-ARITY"
      (refusalClass err == "unknown-primop" && "delay#" `isInfixOf` err)
    Right _ -> check "NEGATIVE-DELAY-ARITY" False
  n2 <- case CLR.lowerDoc (miniDoc "w160Neg2" "frobNicate#" [intArg 1] ["int"]) of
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
    src = tmp / "W160Probe.hs"
    src.write_text(PROBE)
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "w160-probe"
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


class MbW160ClrSuiteTriad(unittest.TestCase):
    """CLR delay# pacing-sleep lowering triad."""

    @classmethod
    def setUpClass(cls) -> None:
        if GHC is None:  # pragma: no cover - toolchain missing
            raise unittest.SkipTest("no pinned ghc available")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w160-parity-"))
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

    def test_regression_delay_lowers(self) -> None:
        self.assertIn("PASS REGRESSION-DELAY-LOWERS",
                      self.probe_run.stdout)

    def test_positive_delay_then_42(self) -> None:
        self.assertIn("PASS POSITIVE-DELAY-THEN-42",
                      self.probe_run.stdout)

    def test_negative_arity_and_unknown_refused(self) -> None:
        self.assertIn("PASS NEGATIVE-DELAY-ARITY",
                      self.probe_run.stdout)
        self.assertIn("PASS NEGATIVE-UNKNOWN-PRIMOP",
                      self.probe_run.stdout)

    def test_fix_source_pins(self) -> None:
        clr = (ROOT / "native-hs" / "clr" / "JstgToCil.hs"
               ).read_text()
        for pin in ('"killThread#", "yield#", "delay#"',
                    '("delay#", [_])',
                    "Note [Concurrency Core Lowering]"):
            self.assertIn(pin, clr, "missing CLR pin: " + pin)


if __name__ == "__main__":
    unittest.main()
