#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: CLR ``pdep``/``pext``/``mulIntMayOflo#`` (w178).

Defect (fixed in this slice, owned file ``native-hs/clr/JstgToCil.hs``):
real ``.hs`` using ``mulIntMayOflo#`` or any of the ``pdep#``/``pext#``
(plain, 8/16/32/64-bit) primops died at ``unknown primop`` on the CLR
backend.

Fix: ``mulIntMayOflo#`` reuses the exact 128-bit signed multiply core of
``timesInt2#``; ``pdep``/``pext`` lower to a portable per-mask-bit loop
(no x86 BMI2 intrinsics). See Note [Exact Multiply Overflow Probe] and
Note [Parallel Bit Deposit and Extract] in ``JstgToCil.hs``.

Triad layout (INV-QUAL-007), self-authored in-memory JSTG fixtures:

* regression: every spelling previously died at ``unknown primop``; now
  each lowers;
* positive (+): each case lowers, encodes, verifies and evaluates in the
  CIL simulator to exactly the value the pinned native ``ghc -O2``
  computes for the same arguments (differential, run at test time);
* negative (-): wrong-arity applications refuse closed with
  ``primop-arity``.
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

M64 = (1 << 64) - 1


def find_ghc() -> str | None:
    """Resolve a real ``ghc`` or return None (probe legs skip)."""
    candidates = [os.environ.get("PINNED_GHC"), shutil.which("ghc"),
                  PINNED_GHC_DEFAULT]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


GHC = find_ghc()

# (label, primop, operands). Word operands are unsigned 64-bit values;
# ``mulIntMayOflo#`` operands are signed. ``mulIntMayOflo#`` is only
# specified up to zero/nonzero, so its observable is ``r /= 0``.
WORD_CASES = [
    ("PDEP-BASIC", "pdep#", (0b1011, 0xF0F0)),
    ("PDEP-FULL-MASK", "pdep#", (0x123456789ABCDEF0, M64)),
    ("PDEP-HIGH", "pdep#", (0xFFFF, 0xFFFF000000000000)),
    ("PDEP-ZERO-MASK", "pdep#", (M64, 0)),
    ("PDEP64", "pdep64#", (0xDEADBEEF, 0x0F0F0F0F0F0F0F0F)),
    ("PDEP32-NARROWS", "pdep32#", (0x1FFFFFFFF, 0xFF00FF00FF)),
    ("PDEP16-NARROWS", "pdep16#", (0x1ABCD, 0x1F0F0)),
    ("PDEP8-NARROWS", "pdep8#", (0x1FF, 0x1AA)),
    ("PEXT-BASIC", "pext#", (0xABCD, 0xF0F0)),
    ("PEXT-FULL-MASK", "pext#", (0x123456789ABCDEF0, M64)),
    ("PEXT-HIGH", "pext#", (0xFEDC000000000000, 0xFFFF000000000000)),
    ("PEXT-ZERO-MASK", "pext#", (M64, 0)),
    ("PEXT64", "pext64#", (0xDEADBEEFCAFE, 0x0F0F0F0F0F0F0F0F)),
    ("PEXT32-NARROWS", "pext32#", (0x1FFFFFFFF, 0xFF00FF00FF)),
    ("PEXT16-NARROWS", "pext16#", (0x1ABCD, 0x1F0F0)),
    ("PEXT8-NARROWS", "pext8#", (0x1FF, 0x1AA)),
]
MUL_CASES = [
    ("MULOFLO-SMALL", (3, 4)),
    ("MULOFLO-ZERO", (0, -9223372036854775807)),
    ("MULOFLO-POS-OVERFLOW", (9223372036854775807, 2)),
    ("MULOFLO-NEG-OVERFLOW", (-4611686018427387905, 2)),
    ("MULOFLO-MIN-EXACT", (-4611686018427387904, 2)),
    ("MULOFLO-POS-EDGE", (4611686018427387904, -2)),
    ("MULOFLO-NEG-NEG-OVERFLOW", (-4611686018427387904, -2)),
    ("MULOFLO-NEG-NEG-SMALL", (-3037000499, -3037000499)),
]


def _s64(v: int) -> int:
    """Signed 64-bit view of an unsigned word."""
    v &= M64
    return v - (1 << 64) if v >> 63 else v


def native_source() -> str:
    """Native reference program printing ``VAL <label> <int>`` lines."""
    lines = []
    for label, prim, (a, b) in WORD_CASES:
        if prim.endswith("64#"):  # Word64# operands and result
            expr = (f"W# (word64ToWord# ({prim} (wordToWord64# {a}##)"
                    f" (wordToWord64# {b}##)))")
        else:
            expr = f"W# ({prim} {a}## {b}##)"
        lines.append(f'  putStrLn ("VAL {label} " ++ show ({expr}))')
    for label, (a, b) in MUL_CASES:
        lines.append(
            f'  putStrLn ("VAL {label} " ++ show (I# (mulIntMayOflo#'
            f' ({a}#) ({b}#) /=# 0#)))')
    return ("{-# LANGUAGE MagicHash #-}\nmodule Main (main) where\n"
            "import GHC.Exts\nmain :: IO ()\nmain = do\n"
            + "\n".join(lines) + "\n")


def probe_source() -> str:
    """CLR probe: lower, encode, verify, evaluate; print ``VAL`` lines."""
    words = ",\n    ".join(
        f'("{l}", "{p}", [{_s64(a)}, {_s64(b)}], False)'
        for l, p, (a, b) in WORD_CASES)
    muls = ",\n    ".join(
        f'("{l}", "mulIntMayOflo#", [{a}, {b}], True)'
        for l, (a, b) in MUL_CASES)
    return PROBE.replace("@@CASES@@", words + ",\n    " + muls)


PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w178 parity probe: CLR pdep/pext/mulIntMayOflo# lowering.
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
gIdent n = AstIdent BindingEntity (Just "w178") (Just "Parity") "v" n Nothing Nothing

lIdent :: String -> Integer -> AstIdent
lIdent n o = AstIdent BindingEntity Nothing Nothing "v" n Nothing (Just o)

topBinder :: String -> AstBinder
topBinder n = AstBinder (gIdent n) [AstRep "lifted"] (Just True)

intArg :: Integer -> AstArg
intArg k = AstLitArg (NumberLiteral "int" (show k))

primOp :: String -> [AstArg] -> AstExpr
primOp name args = AstOp (PrimOp name) args [AstRep "int"] Nothing

-- | @prim args@, optionally observed as @r /=# 0@.
body :: String -> [AstArg] -> Bool -> AstExpr
body prim args False = primOp prim args
body prim args True =
  AstCase (primOp prim args) (AstBinder (lIdent "r" 1) [AstRep "unlifted"] Nothing)
    (MultiAlt 0)
    [AstAlt DefaultAlt []
      (primOp "/=#" [AstVar (lIdent "r" 1), intArg 0])]

kernelDoc :: String -> String -> [Integer] -> Bool -> AstDoc
kernelDoc entry prim ops obs = AstDoc
  "2.2-draft" "w178" "Parity" []
  [AstBindGroup False [AstBind (topBinder entry) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "current" [] []
      (body prim (map intArg ops) obs) (Just [AstRep "int"]) Nothing

cases :: [(String, String, [Integer], Bool)]
cases =
    [ @@CASES@@
    ]

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

-- | Regression + positive: lower, encode, verify, evaluate.
runCase :: (String, String, [Integer], Bool) -> IO Bool
runCase (label, prim, ops, obs) =
  case CLR.lowerDoc (kernelDoc "w178k" prim ops obs) of
    Left err -> refuse ("lower refused: " ++ err)
    Right asm -> do
      _ <- check ("REGRESSION-LOWERS-" ++ label) True
      case writeDll asm of
        Left err -> refuse ("encode refused: " ++ err)
        Right dll -> case verifyDll dll of
          Left err -> refuse ("verify refused: " ++ err)
          Right _ -> case evalMethod dll "w178k" [] of
            Right (VInt n) -> do
              putStrLn ("VAL " ++ label ++ " " ++ show (toWord n))
              check ("POSITIVE-EVAL-" ++ label) True
            Right got -> refuse ("eval got: " ++ show got)
            Left err -> refuse ("eval refused: " ++ err)
  where
    refuse msg = hPutStrLn stderr (label ++ " " ++ msg)
      >> check ("REGRESSION-LOWERS-" ++ label) False
    -- Word results print unsigned; the observed flag is 0/1 anyway.
    toWord n
      | obs = toInteger n
      | n < 0 = toInteger n + 2 ^ (64 :: Int)
      | otherwise = toInteger n

-- | Wrong arity must refuse closed (never stub) as primop-arity.
arityRefused :: String -> String -> [Integer] -> IO Bool
arityRefused label prim ops =
  case CLR.lowerDoc (kernelDoc "w178n" prim ops False) of
    Left err -> check label
      (refusalClass err == "primop-arity" && prim `isInfixOf` err)
    Right _ -> check label False

main :: IO ()
main = do
  rs <- mapM runCase cases
  n1 <- arityRefused "NEGATIVE-PDEP-ARITY-1" "pdep#" [1]
  n2 <- arityRefused "NEGATIVE-PEXT64-ARITY-3" "pext64#" [1, 2, 3]
  n3 <- arityRefused "NEGATIVE-PDEP8-ARITY-0" "pdep8#" []
  n4 <- arityRefused "NEGATIVE-MULOFLO-ARITY-1" "mulIntMayOflo#" [7]
  if and (rs ++ [n1, n2, n3, n4]) then exitSuccess else exitFailure
"""


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path]:
    """Compile the probe with strict warnings; return (build, binary)."""
    assert GHC is not None
    src = tmp / "W178Probe.hs"
    src.write_text(probe_source())
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "w178-probe"
    build = subprocess.run(
        [GHC, "--make", "-O0", "-Wall", "-Werror", "-Wcompat",
         "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-Widentities", "-Wredundant-constraints",
         "-hide-all-packages",
         "-package", "base", "-package", "bytestring", "-package",
         "containers",
         "-inative-hs/clr", "-inative-hs/jstg",
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        cwd=ROOT, capture_output=True, text=True, timeout=900,
    )
    return build, binary


def _native_values(tmp: Path) -> dict[str, str]:
    """Run the same cases through pinned native ``ghc -O2``."""
    assert GHC is not None
    src = tmp / "W178Native.hs"
    src.write_text(native_source())
    objdir = tmp / "nobj"
    objdir.mkdir()
    binary = tmp / "w178-native"
    build = subprocess.run(
        [GHC, "-O2", str(src), "-outputdir", str(objdir), "-o",
         str(binary)],
        capture_output=True, text=True, timeout=900)
    assert build.returncode == 0, build.stderr[-4000:]
    out = subprocess.run([str(binary)], capture_output=True, text=True,
                         timeout=60).stdout
    return _vals(out)


def _vals(text: str) -> dict[str, str]:
    """Parse ``VAL <label> <value>`` lines."""
    vals = {}
    for line in text.splitlines():
        parts = line.split()
        if len(parts) == 3 and parts[0] == "VAL":
            vals[parts[1]] = parts[2]
    return vals


class MbW178ClrSuite35Triad(unittest.TestCase):
    """CLR pdep/pext/mulIntMayOflo# lowering triad."""

    @classmethod
    def setUpClass(cls) -> None:
        if GHC is None:  # pragma: no cover - toolchain missing
            raise unittest.SkipTest("no pinned ghc available")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w178-parity-"))
        cls.native = _native_values(cls.tmp)
        cls.build, cls.binary = _build_probe(cls.tmp)
        if cls.build.returncode != 0:
            return
        cls.probe_run = subprocess.run(
            [str(cls.binary)], capture_output=True, text=True, timeout=300)
        cls.clr = _vals(cls.probe_run.stdout)

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def test_probe_builds_strict_clean(self) -> None:
        self.assertEqual(
            self.build.returncode, 0,
            "probe (-Wall -Werror + compat) build failed:\n"
            + self.build.stderr[-4000:])

    def test_probe_runs_green(self) -> None:
        self.assertEqual(self.probe_run.returncode, 0,
                         "probe failed:\n" + self.probe_run.stdout
                         + self.probe_run.stderr)

    def test_regression_lowers(self) -> None:
        labels = [c[0] for c in WORD_CASES] + [c[0] for c in MUL_CASES]
        for lab in labels:
            self.assertIn("PASS REGRESSION-LOWERS-" + lab,
                          self.probe_run.stdout)

    def test_positive_matches_native_ghc_o2(self) -> None:
        labels = [c[0] for c in WORD_CASES] + [c[0] for c in MUL_CASES]
        self.assertEqual(len(self.native), len(labels))
        for lab in labels:
            self.assertEqual(self.clr.get(lab), self.native.get(lab), lab)

    def test_negative_arity_refused(self) -> None:
        for lab in ("NEGATIVE-PDEP-ARITY-1", "NEGATIVE-PEXT64-ARITY-3",
                    "NEGATIVE-PDEP8-ARITY-0", "NEGATIVE-MULOFLO-ARITY-1"):
            self.assertIn("PASS " + lab, self.probe_run.stdout)

    def test_fix_source_pins(self) -> None:
        clr = (ROOT / "native-hs" / "clr" / "JstgToCil.hs").read_text()
        for pin in ('"mulIntMayOflo#"', "lowerPdepPext",
                    "Note [Parallel Bit Deposit and Extract]",
                    "Note [Exact Multiply Overflow Probe]"):
            self.assertIn(pin, clr, "missing CLR pin: " + pin)


if __name__ == "__main__":
    unittest.main()
