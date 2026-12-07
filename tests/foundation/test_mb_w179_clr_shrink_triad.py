#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: CLR small-array shrink and CAS (w179).

Defect (fixed in this slice, owned files ``native-hs/clr/JstgToCil.hs``
and ``native-hs/clr/GhcClrRtsGen.hs``): real ``.hs`` using
``shrinkSmallMutableArray#``, ``casSmallArray#`` or ``casArray#`` died at
``unknown primop`` on the CLR backend (``shrinkMutableByteArray#`` and the
size primops were already lowered).

Fix: ``GhcArray.Shrink`` truncates the logical length in place and
``GhcArray.CompareExchange`` is a reference-equality CAS whose previous
element the lowerer turns into the native ``(# flag, value #)`` pair. See
Note [Small Array Shrink and Compare-Exchange] in ``GhcClrRtsGen.hs``.

Triad layout (INV-QUAL-007), self-authored in-memory JSTG fixtures:

* regression: every kernel previously died at ``unknown primop``; now
  each lowers;
* positive (+): each kernel lowers, encodes, verifies and evaluates in the
  CIL simulator to exactly the value the pinned native ``ghc -O2``
  computes for the same program (differential, run at test time);
* negative (-): wrong-arity applications refuse closed with
  ``primop-arity``, and losing CAS attempts report flag ``1`` (checked
  against native).

Each kernel is a step list rendered twice: as a native ``IO`` program and
as a nested JSTG ``AstCase`` chain.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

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

# Steps (variables are small ints):
#   ("new", v, size, init, big)      array v of ``size`` copies of boxed init
#   ("shrink", arr, n)               shrinkSmallMutableArray#
#   ("size", v, arr)                 getSizeofSmallMutableArray#
#   ("freeze", v, arr)               unsafeFreezeSmallArray#
#   ("sizef", v, frozen)             sizeofSmallArray#
#   ("read", v, arr, i, big)         element read
#   ("cas", f, v, arr, i, exp, new, big)  flag in f, value in v
# Result: ("var", x) or ("comb", x, y) = x * 10 + y.
KERNELS = [
    ("SHRINK-SIZE",
     [("new", 1, 8, 7, False), ("shrink", 1, 3), ("size", 2, 1)],
     ("var", 2)),
    ("SHRINK-SAME",
     [("new", 1, 8, 7, False), ("shrink", 1, 8), ("size", 2, 1)],
     ("var", 2)),
    ("SHRINK-TO-ZERO",
     [("new", 1, 8, 7, False), ("shrink", 1, 0), ("size", 2, 1)],
     ("var", 2)),
    ("SHRINK-TWICE",
     [("new", 1, 8, 7, False), ("shrink", 1, 6), ("shrink", 1, 2),
      ("size", 2, 1)],
     ("var", 2)),
    ("SHRINK-FROZEN-SIZE",
     [("new", 1, 8, 7, False), ("shrink", 1, 5), ("freeze", 2, 1),
      ("sizef", 3, 2)],
     ("var", 3)),
    ("SHRINK-ELEM-SURVIVES",
     [("new", 1, 8, 7, False), ("shrink", 1, 4),
      ("read", 2, 1, 3, False),
      ("cas", 3, 4, 1, 3, 2, 2, False)],
     ("var", 3)),
    ("CAS-WIN",
     [("new", 1, 4, 7, False), ("new", 2, 1, 9, False),
      ("read", 3, 1, 1, False), ("read", 4, 2, 0, False),
      ("cas", 5, 6, 1, 0, 3, 4, False)],
     ("var", 5)),
    ("CAS-WIN-STORED",
     [("new", 1, 4, 7, False), ("new", 2, 1, 9, False),
      ("read", 3, 1, 1, False), ("read", 4, 2, 0, False),
      ("cas", 5, 6, 1, 0, 3, 4, False),
      ("cas", 7, 8, 1, 0, 4, 4, False)],
     ("comb", 5, 7)),
    ("CAS-WIN-VALUE-IS-NEW",
     [("new", 1, 4, 7, False), ("new", 2, 1, 9, False),
      ("read", 3, 1, 1, False), ("read", 4, 2, 0, False),
      ("cas", 5, 6, 1, 0, 3, 4, False),
      ("cas", 7, 8, 2, 0, 6, 4, False)],
     ("comb", 5, 7)),
    ("CAS-LOSE",
     [("new", 1, 4, 7, False), ("new", 2, 1, 9, False),
      ("read", 4, 2, 0, False),
      ("cas", 5, 6, 1, 1, 4, 4, False)],
     ("var", 5)),
    ("CAS-LOSE-VALUE-IS-ACTUAL",
     [("new", 1, 4, 7, False), ("new", 2, 1, 9, False),
      ("read", 4, 2, 0, False),
      ("cas", 5, 6, 1, 1, 4, 4, False),
      ("cas", 7, 8, 1, 1, 6, 4, False)],
     ("comb", 5, 7)),
    ("CAS-LOSE-LEAVES-ELEMENT",
     [("new", 1, 4, 7, False), ("new", 2, 1, 9, False),
      ("read", 3, 1, 1, False), ("read", 4, 2, 0, False),
      ("cas", 5, 6, 1, 1, 4, 4, False),
      ("cas", 7, 8, 1, 1, 3, 4, False)],
     ("comb", 5, 7)),
    ("CAS-ARRAY-WIN",
     [("new", 1, 4, 7, True), ("new", 2, 1, 9, True),
      ("read", 3, 1, 1, True), ("read", 4, 2, 0, True),
      ("cas", 5, 6, 1, 0, 3, 4, True),
      ("cas", 7, 8, 1, 0, 4, 4, True)],
     ("comb", 5, 7)),
    ("CAS-ARRAY-LOSE",
     [("new", 1, 4, 7, True), ("new", 2, 1, 9, True),
      ("read", 4, 2, 0, True),
      ("cas", 5, 6, 1, 1, 4, 4, True)],
     ("var", 5)),
    ("CAS-AFTER-SHRINK",
     [("new", 1, 4, 7, False), ("new", 2, 1, 9, False),
      ("shrink", 1, 2),
      ("read", 3, 1, 1, False), ("read", 4, 2, 0, False),
      ("cas", 5, 6, 1, 1, 3, 4, False),
      ("size", 7, 1)],
     ("comb", 5, 7)),
]

# Names of the kernels whose observable is a CAS flag (negative: a
# losing swap reports 1, never 0).
LOSING = {"CAS-LOSE": 1, "CAS-ARRAY-LOSE": 1}


def _nat(big: bool) -> tuple[str, str, str, str]:
    """(new, read, cas, size-tag) primop names for the array flavour."""
    if big:
        return ("newArray#", "readArray#", "casArray#", "")
    return ("newSmallArray#", "readSmallArray#", "casSmallArray#", "")


def native_kernel(steps: list, result: tuple) -> str:
    """Render a step list as a native ``IO Int`` do block."""
    lines = []
    for st in steps:
        op = st[0]
        if op == "new":
            _, v, size, init, big = st
            fn = "newBig" if big else "newSmall"
            lines.append(f"  a{v} <- {fn} {size}# ({init} :: Int)")
        elif op == "shrink":
            lines.append(f"  shrinkSmall a{st[1]} {st[2]}#")
        elif op == "size":
            lines.append(f"  v{st[1]} <- sizeSmall a{st[2]}")
        elif op == "freeze":
            lines.append(f"  a{st[1]} <- freezeSmall a{st[2]}")
        elif op == "sizef":
            lines.append(f"  v{st[1]} <- sizeFrozen a{st[2]}")
        elif op == "read":
            _, v, arr, i, big = st
            fn = "readBig" if big else "readSmall"
            lines.append(f"  v{v} <- {fn} a{arr} {i}#")
        elif op == "cas":
            _, f, v, arr, i, e, n, big = st
            fn = "casBig" if big else "casSmall"
            lines.append(f"  (v{f}, v{v}) <- {fn} a{arr} {i}# v{e} v{n}")
    if result[0] == "var":
        lines.append(f"  return (v{result[1]})")
    else:
        lines.append(f"  return (v{result[1]} * 10 + v{result[2]})")
    return "do\n" + "\n".join(lines)


NATIVE_PRELUDE = r"""{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts
import GHC.IO (IO (..))

data Small = Small (SmallMutableArray# RealWorld Int)
data Big = Big (MutableArray# RealWorld Int)
data Frozen = Frozen (SmallArray# Int)

newSmall :: Int# -> Int -> IO Small
newSmall n x = IO (\s -> case newSmallArray# n x s of
  (# s1, a #) -> (# s1, Small a #))
{-# NOINLINE newSmall #-}

newBig :: Int# -> Int -> IO Big
newBig n x = IO (\s -> case newArray# n x s of
  (# s1, a #) -> (# s1, Big a #))
{-# NOINLINE newBig #-}

shrinkSmall :: Small -> Int# -> IO ()
shrinkSmall (Small a) n = IO (\s -> case shrinkSmallMutableArray# a n s of
  s1 -> (# s1, () #))
{-# NOINLINE shrinkSmall #-}

sizeSmall :: Small -> IO Int
sizeSmall (Small a) = IO (\s -> case getSizeofSmallMutableArray# a s of
  (# s1, n #) -> (# s1, I# n #))
{-# NOINLINE sizeSmall #-}

freezeSmall :: Small -> IO Frozen
freezeSmall (Small a) = IO (\s -> case unsafeFreezeSmallArray# a s of
  (# s1, f #) -> (# s1, Frozen f #))
{-# NOINLINE freezeSmall #-}

sizeFrozen :: Frozen -> IO Int
sizeFrozen (Frozen f) = IO (\s -> (# s, I# (sizeofSmallArray# f) #))
{-# NOINLINE sizeFrozen #-}

readSmall :: Small -> Int# -> IO Int
readSmall (Small a) i = IO (\s -> readSmallArray# a i s)
{-# NOINLINE readSmall #-}

readBig :: Big -> Int# -> IO Int
readBig (Big a) i = IO (\s -> readArray# a i s)
{-# NOINLINE readBig #-}

-- Element identity is observed through the CAS flag alone, so the
-- boxed Int stays the carrier and the flag the Int observable.
casSmall :: Small -> Int# -> Int -> Int -> IO (Int, Int)
casSmall (Small a) i e n = IO (\s -> case casSmallArray# a i e n s of
  (# s1, f, v #) -> (# s1, (I# f, v) #))
{-# NOINLINE casSmall #-}

casBig :: Big -> Int# -> Int -> Int -> IO (Int, Int)
casBig (Big a) i e n = IO (\s -> case casArray# a i e n s of
  (# s1, f, v #) -> (# s1, (I# f, v) #))
{-# NOINLINE casBig #-}
"""


def native_source() -> str:
    """Native reference program printing ``VAL <label> <int>`` lines."""
    defs, mains = [], []
    for n, (label, steps, result) in enumerate(KERNELS):
        defs.append(f"k{n} :: IO Int\nk{n} = "
                    + native_kernel(steps, result))
        mains.append(f'  k{n} >>= \\r -> putStrLn ("VAL {label} " ++ show r)')
    return (NATIVE_PRELUDE + "\n" + "\n\n".join(defs)
            + "\n\nmain :: IO ()\nmain = do\n" + "\n".join(mains) + "\n")


def _ar(big: bool) -> str:
    return "newArray#" if big else "newSmallArray#"


def probe_kernel(steps: list, result: tuple) -> str:
    """Render a step list as a nested Haskell ``AstExpr`` builder."""
    def go(rest: list) -> str:
        if not rest:
            if result[0] == "var":
                return f'comb1 (vr {result[1]})'
            return f'comb2 (vr {result[1]}) (vr {result[2]})'
        st, tail = rest[0], go(rest[1:])
        op = st[0]
        if op == "new":
            _, v, size, init, big = st
            return (f'st1 {v} "lifted" "{_ar(big)}" '
                    f'[intArg {size}, intArg {init}] ({tail})')
        if op == "shrink":
            return (f'st0 "shrinkSmallMutableArray#" '
                    f'[vr {st[1]}, intArg {st[2]}] ({tail})')
        if op == "size":
            return (f'st1 {st[1]} "int" "getSizeofSmallMutableArray#" '
                    f'[vr {st[2]}] ({tail})')
        if op == "freeze":
            return (f'st1 {st[1]} "lifted" "unsafeFreezeSmallArray#" '
                    f'[vr {st[2]}] ({tail})')
        if op == "sizef":
            return (f'st1 {st[1]} "int" "sizeofSmallArray#" '
                    f'[vr {st[2]}] ({tail})')
        if op == "read":
            _, v, arr, i, big = st
            nm = "readArray#" if big else "readSmallArray#"
            return f'st1 {v} "lifted" "{nm}" [vr {arr}, intArg {i}] ({tail})'
        _, f, v, arr, i, e, n, big = st
        nm = "casArray#" if big else "casSmallArray#"
        return (f'st2 {f} {v} "{nm}" '
                f'[vr {arr}, intArg {i}, vr {e}, vr {n}] ({tail})')
    return go(steps)


def probe_source() -> str:
    """CLR probe: lower, encode, verify, evaluate; print ``VAL`` lines."""
    rows = ",\n    ".join(
        f'("{label}", {probe_kernel(steps, result)})'
        for label, steps, result in KERNELS)
    return PROBE.replace("@@CASES@@", rows)


PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w179 parity probe: CLR small-array shrink and CAS lowering.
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
gIdent n = AstIdent BindingEntity (Just "w179") (Just "Parity") "v" n Nothing Nothing

lIdent :: String -> Integer -> AstIdent
lIdent n o = AstIdent BindingEntity Nothing Nothing "v" n Nothing (Just o)

topBinder :: String -> AstBinder
topBinder n = AstBinder (gIdent n) [AstRep "lifted"] (Just True)

intArg :: Integer -> AstArg
intArg k = AstLitArg (NumberLiteral "int" (show k))

vr :: Integer -> AstArg
vr n = AstVar (lIdent ("x" ++ show n) n)

primOp :: String -> [AstArg] -> AstExpr
primOp name args = AstOp (PrimOp name) args [AstRep "int"] Nothing

binder :: Integer -> String -> AstBinder
binder n rep = AstBinder (lIdent ("x" ++ show n) n) [AstRep rep] Nothing

-- | Stateful primop with one payload (state token erased).
st1 :: Integer -> String -> String -> [AstArg] -> AstExpr -> AstExpr
st1 n rep op args rest =
  AstCase (primOp op args) (binder (n + 1000) "unlifted") (MultiAlt 1)
    [AstAlt DefaultAlt [binder n rep] rest]

-- | Stateful primop with no payload (state only).
st0 :: String -> [AstArg] -> AstExpr -> AstExpr
st0 op args rest =
  AstCase (primOp op args) (binder 2000 "unlifted") (MultiAlt 0)
    [AstAlt DefaultAlt [] rest]

-- | CAS-shaped primop: (# flag, value #) with the state erased.
st2 :: Integer -> Integer -> String -> [AstArg] -> AstExpr -> AstExpr
st2 f v op args rest =
  AstCase (primOp op args) (binder (f + 1000) "unlifted") (MultiAlt 2)
    [AstAlt DefaultAlt [binder f "int", binder v "lifted"] rest]

comb1 :: AstArg -> AstExpr
comb1 x = primOp "+#" [x, intArg 0]

comb2 :: AstArg -> AstArg -> AstExpr
comb2 x y =
  AstCase (primOp "*#" [x, intArg 10]) (binder 3000 "unlifted") (MultiAlt 0)
    [AstAlt DefaultAlt [] (primOp "+#" [vr 3000, y])]

kernelDoc :: String -> AstExpr -> AstDoc
kernelDoc entry e = AstDoc
  "2.2-draft" "w179" "Parity" []
  [AstBindGroup False [AstBind (topBinder entry) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "current" [] [] e (Just [AstRep "int"]) Nothing

cases :: [(String, AstExpr)]
cases =
    [ @@CASES@@
    ]

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

-- | Regression + positive: lower, encode, verify, evaluate.
runCase :: (String, AstExpr) -> IO Bool
runCase (label, e) =
  case CLR.lowerDoc (kernelDoc "w179k" e) of
    Left err -> refuse ("lower refused: " ++ err)
    Right asm -> do
      _ <- check ("REGRESSION-LOWERS-" ++ label) True
      case writeDll asm of
        Left err -> refuse ("encode refused: " ++ err)
        Right dll -> case verifyDll dll of
          Left err -> refuse ("verify refused: " ++ err)
          Right _ -> case evalMethod dll "w179k" [] of
            Right (VInt n) -> do
              putStrLn ("VAL " ++ label ++ " " ++ show n)
              check ("POSITIVE-EVAL-" ++ label) True
            Right got -> refuse ("eval got: " ++ show got)
            Left err -> refuse ("eval refused: " ++ err)
  where
    refuse msg = hPutStrLn stderr (label ++ " " ++ msg)
      >> check ("REGRESSION-LOWERS-" ++ label) False

-- | Wrong arity must refuse closed (never stub) under the given class:
-- stateful table primops refuse as unknown-primop in strict mode, the
-- dedicated CAS lowering as primop-arity.
arityRefused :: String -> String -> String -> [Integer] -> IO Bool
arityRefused label cls prim ops =
  case CLR.lowerDoc (kernelDoc "w179n" (primOp prim (map intArg ops))) of
    Left err -> check label
      (refusalClass err == cls && prim `isInfixOf` err)
    Right _ -> check label False

main :: IO ()
main = do
  rs <- mapM runCase cases
  n1 <- arityRefused "NEGATIVE-SHRINK-ARITY-1" "unknown-primop" "shrinkSmallMutableArray#" [1]
  n2 <- arityRefused "NEGATIVE-CASSMALL-ARITY-3" "primop-arity" "casSmallArray#" [1, 2, 3]
  n3 <- arityRefused "NEGATIVE-CASARRAY-ARITY-0" "primop-arity" "casArray#" []
  if and (rs ++ [n1, n2, n3]) then exitSuccess else exitFailure
"""


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path]:
    """Compile the probe with strict warnings; return (build, binary)."""
    assert GHC is not None
    src = tmp / "W179Probe.hs"
    src.write_text(probe_source())
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "w179-probe"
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


def _vals(text: str) -> dict[str, str]:
    """Parse ``VAL <label> <value>`` lines."""
    vals = {}
    for line in text.splitlines():
        parts = line.split()
        if len(parts) == 3 and parts[0] == "VAL":
            vals[parts[1]] = parts[2]
    return vals


def _native_values(tmp: Path) -> tuple[dict[str, str], str]:
    """Run the same kernels through pinned native ``ghc -O2``."""
    assert GHC is not None
    src = tmp / "W179Native.hs"
    src.write_text(native_source())
    objdir = tmp / "nobj"
    objdir.mkdir()
    binary = tmp / "w179-native"
    build = subprocess.run(
        [GHC, "-O2", str(src), "-outputdir", str(objdir), "-o",
         str(binary)],
        capture_output=True, text=True, timeout=900)
    assert build.returncode == 0, build.stderr[-4000:]
    out = subprocess.run([str(binary)], capture_output=True, text=True,
                         timeout=60).stdout
    return _vals(out), out


class MbW179ClrShrinkTriad(unittest.TestCase):
    """CLR shrinkSmallMutableArray# / casSmallArray# / casArray# triad."""

    @classmethod
    def setUpClass(cls) -> None:
        if GHC is None:  # pragma: no cover - toolchain missing
            raise unittest.SkipTest("no pinned ghc available")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w179-parity-"))
        cls.native, _ = _native_values(cls.tmp)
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
        for label, _, _ in KERNELS:
            self.assertIn("PASS REGRESSION-LOWERS-" + label,
                          self.probe_run.stdout)

    def test_positive_matches_native_ghc_o2(self) -> None:
        self.assertEqual(len(self.native), len(KERNELS))
        for label, _, _ in KERNELS:
            self.assertEqual(self.clr.get(label), self.native.get(label),
                             label)

    def test_native_pins_expected_semantics(self) -> None:
        """Guard the oracle itself: shrink sizes and CAS flags."""
        want = {"SHRINK-SIZE": "3", "SHRINK-SAME": "8",
                "SHRINK-TO-ZERO": "0", "SHRINK-TWICE": "2",
                "SHRINK-FROZEN-SIZE": "5", "CAS-WIN": "0",
                "CAS-LOSE": "1", "CAS-ARRAY-LOSE": "1"}
        for label, val in want.items():
            self.assertEqual(self.native.get(label), val, label)

    def test_negative_losing_cas_reports_flag_one(self) -> None:
        for label, flag in LOSING.items():
            self.assertEqual(self.clr.get(label), str(flag), label)

    def test_negative_arity_refused(self) -> None:
        for lab in ("NEGATIVE-SHRINK-ARITY-1", "NEGATIVE-CASSMALL-ARITY-3",
                    "NEGATIVE-CASARRAY-ARITY-0"):
            self.assertIn("PASS " + lab, self.probe_run.stdout)

    def test_fix_source_pins(self) -> None:
        clr = (ROOT / "native-hs" / "clr" / "JstgToCil.hs").read_text()
        rts = (ROOT / "native-hs" / "clr" / "GhcClrRtsGen.hs").read_text()
        for pin in ('"shrinkSmallMutableArray#"', "lowerCasObjArray",
                    '"casSmallArray#"', "ghcArrayShrink"):
            self.assertIn(pin, clr, "missing CLR pin: " + pin)
        for pin in ("Note [Small Array Shrink and Compare-Exchange]",
                    '"CompareExchange"', '"Shrink"'):
            self.assertIn(pin, rts, "missing RTS pin: " + pin)


if __name__ == "__main__":
    unittest.main()
