#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: CLR interlocked atomics + compensated math (w180).

Owns the unfinished valid improvements cherry-picked from
``w179_04_clr_wip.patch`` (see ``native-hs/clr/JstgToCil.hs``,
``native-hs/clr/GhcClrRtsGen.hs``, ``native-hs/clr/CilSimOracle.hs``):

* word-lane atomics ride ``System.Threading.Interlocked`` through
  ``GhcByteArray`` (``AtomicRead``/``AtomicWrite``/``AtomicCas``/
  ``AtomicFetch`` + ``AtomicOp`` table; see Note [Interlocked
  Word-Lane Atomics]): ``casIntArray#``, ``fetch*IntArray#``,
  ``atomicReadIntArray#`` and ``atomicWriteIntArray#`` are atomic
  against any preemptive writer;
* ``expm1``/``log1p`` lower to the cancellation-free compensated forms
  of Note [Compensated expm1 and log1p] (the naive ``exp(x)-1`` keeps
  only seven correct digits for ``x = 1e-10``);
* one-operand float spellings are guarded by ``isUnary`` so binary and
  ternary spellings (``**##``, ``powerFloat#``, the ``fma`` family)
  applied to one argument refuse closed with ``primop-arity``.

Triad layout (INV-QUAL-007), differential against pinned native ``ghc``:

* regression: every kernel lowers, encodes and passes the PE verifier;
* positive (+): atomic kernels evaluate in the CIL simulator to exactly
  the native value; math kernels run on real CoreCLR (``dotnet``) and
  match native within a few ulps (exact for signed zeros, infinities,
  and NaN-ness);
* negative (-): wrong-arity applications refuse closed, an out-of-range
  cell index fails closed in the simulator, and the fixed source pins
  are present.
"""

from __future__ import annotations

import math
import os
import shutil
import struct
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)
DOTNET_DEFAULT = (
    "/nix/store/4k2a5xkhx8ylrw3gj0lgn5285mkhmz0h-dotnet-sdk-wrapped-10.0.302"
    "/bin/dotnet"
)


def _find(env: str, which: str, default: str) -> str | None:
    for cand in (os.environ.get(env), shutil.which(which), default):
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


GHC = _find("PINNED_GHC", "ghc", PINNED_GHC_DEFAULT)
DOTNET = _find("DOTNET", "dotnet", DOTNET_DEFAULT)


def dhex(v: float) -> str:
    return "%016x" % struct.unpack(">Q", struct.pack(">d", v))[0]


def fhex(v: float) -> str:
    return "%08x" % struct.unpack(">I", struct.pack(">f", v))[0]


# (label, primop, kind, bits-hex) with kind "d" (Double in/out) or
# "f" (Float in/out, observed as signed 32-bit pattern).
DBL_INPUTS = [
    ("SMLPOS", dhex(1e-10)), ("SMLNEG", dhex(-1e-10)),
    ("HALF", dhex(0.5)), ("NEGHALF", dhex(-0.5)),
    ("ONE", dhex(1.0)), ("TWO", dhex(2.0)),
    ("NEG1", dhex(-1.0)), ("NEG2", dhex(-2.0)),
    ("BIG", dhex(1e300)), ("HUGE", dhex(700.0)),
    ("SATPOS", dhex(745.0)), ("SATNEG", dhex(-745.0)),
    ("ZERO", dhex(0.0)), ("NEGZERO", dhex(-0.0)),
    ("PINF", dhex(math.inf)), ("NINF", dhex(-math.inf)),
    ("QNAN", "7ff8000000000000"), ("PAYLOAD", "7ff8000000001234"),
]
FLT_INPUTS = [
    ("SML", fhex(1e-7)), ("NEGSML", fhex(-1e-7)),
    ("HALF", fhex(0.5)), ("ONE", fhex(1.0)),
    ("ZERO", fhex(0.0)), ("NEGZERO", fhex(-0.0)),
    ("PINF", fhex(math.inf)), ("NINF", fhex(-math.inf)),
    ("QNAN", "7fc00000"), ("PAYLOAD", "7fc01000"),
    ("NEG1", fhex(-1.0)), ("BIG", fhex(88.0)),
    ("SAT", fhex(100.0)), ("NEGSAT", fhex(-100.0)),
]

MATH_KERNELS: list[tuple[str, str, str, str]] = []
for _nm, _bits in DBL_INPUTS:
    MATH_KERNELS.append(("DEXP-" + _nm, "expm1Double#", "d", _bits))
    MATH_KERNELS.append(("DLOG-" + _nm, "log1pDouble#", "d", _bits))
for _nm, _bits in FLT_INPUTS:
    MATH_KERNELS.append(("FEXP-" + _nm, "expm1Float#", "f", _bits))
    MATH_KERNELS.append(("FLOG-" + _nm, "log1pFloat#", "f", _bits))

# (label, op, init, x, y): cas uses (expected, new), fetch uses
# (operand, _), atomicrw uses (value, _).
ATOMIC_KERNELS: list[tuple[str, str, int, int, int]] = [
    ("CASWIN", "cas", 41, 41, 42),
    ("CASLOSE", "cas", 41, 7, 42),
    ("FETCHADD", "fetchAddIntArray#", 100, 5, 0),
    ("FETCHSUB", "fetchSubIntArray#", 100, 7, 0),
    ("FETCHAND", "fetchAndIntArray#", 12, 10, 0),
    ("FETCHOR", "fetchOrIntArray#", 12, 10, 0),
    ("FETCHXOR", "fetchXorIntArray#", 12, 10, 0),
    ("FETCHNAND", "fetchNandIntArray#", 12, 10, 0),
    ("ATOMICRW", "atomicrw", 0, 7, 0),
    ("OVERFLOW", "fetchAddIntArray#", 9223372036854775807, 1, 0),
]

ATOMIC_PREV = [k for k in ATOMIC_KERNELS if k[1] != "atomicrw"]
ATOMIC_FINAL = [k for k in ATOMIC_KERNELS if k[0] != "ATOMICRW"]

ATOMIC_VALS = [k[0] + "-PREV" for k in ATOMIC_PREV] + [
    k[0] + "-FINAL" for k in ATOMIC_KERNELS]


def _order64(u: int) -> int:
    return (u ^ 0x8000000000000000) if u < 0x8000000000000000 else (~u & 0xFFFFFFFFFFFFFFFF)


def _order32(u: int) -> int:
    return (u ^ 0x80000000) if u < 0x80000000 else (~u & 0xFFFFFFFF)


def ulp64(a: int, b: int) -> int:
    return abs(_order64(a & 0xFFFFFFFFFFFFFFFF) - _order64(b & 0xFFFFFFFFFFFFFFFF))


def ulp32(a: int, b: int) -> int:
    return abs(_order32(a & 0xFFFFFFFF) - _order32(b & 0xFFFFFFFF))


def is_nan64(u: int) -> bool:
    return (u & 0x7FF0000000000000) == 0x7FF0000000000000 and (u & 0xFFFFFFFFFFFFF) != 0


def is_nan32(u: int) -> bool:
    return (u & 0x7F800000) == 0x7F800000 and (u & 0x7FFFFF) != 0


def native_source() -> str:
    """Native reference: every kernel prints ``VAL <label> <int>``."""
    pre = r"""{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts
import GHC.Float (castDoubleToWord64, castFloatToWord32, castWord64ToDouble, castWord32ToFloat)
import GHC.Word (Word64, Word32)
import GHC.IO (IO (..))
import Data.Int (Int32)

-- State is threaded explicitly: 'MutableByteArray# RealWorld' is
-- unlifted, so it cannot be boxed in 'IO' and never escapes the case
-- scope that binds it.
eD :: (Double -> Double) -> Double -> Int
eD f x = fromIntegral (castDoubleToWord64 (f x))
{-# NOINLINE eD #-}

eF :: (Float -> Float) -> Float -> Int
eF f x = fromIntegral (fromIntegral (castFloatToWord32 (f x)) :: Int32)
{-# NOINLINE eF #-}

expm1D :: Double -> Double
expm1D (D# x) = D# (expm1Double# x)
{-# NOINLINE expm1D #-}

log1pD :: Double -> Double
log1pD (D# x) = D# (log1pDouble# x)
{-# NOINLINE log1pD #-}

expm1F :: Float -> Float
expm1F (F# x) = F# (expm1Float# x)
{-# NOINLINE expm1F #-}

log1pF :: Float -> Float
log1pF (F# x) = F# (log1pFloat# x)
{-# NOINLINE log1pF #-}

dbl :: Word64 -> Double
dbl = castWord64ToDouble
{-# NOINLINE dbl #-}

flt :: Word32 -> Float
flt = castWord32ToFloat
{-# NOINLINE flt #-}

main :: IO ()
main = do
"""
    lines = []
    for label, prim, kind, bits in MATH_KERNELS:
        fn = {"expm1Double#": "expm1D", "log1pDouble#": "log1pD",
              "expm1Float#": "expm1F", "log1pFloat#": "log1pF"}[prim]
        if kind == "d":
            call = f"eD {fn} (dbl ({_i64(bits)}))"
        else:
            call = f"eF {fn} (flt (fromIntegral (0x{bits} :: Word)))"
        lines.append(f'  putStrLn ("VAL {label} " ++ show ({call}))')
    for label, op, init, x, y in ATOMIC_KERNELS:
        if op == "cas":
            lines.append(_atom_prev(label, init, f"casIntArray# a 0# {x}# {y}#"))
            lines.append(_atom_final(label, init, f"casIntArray# a 0# {x}# {y}#"))
        elif op == "atomicrw":
            lines.append(f'  f <- IO $ \\s0 -> case newByteArray# 8# s0 of')
            lines.append(f'    (# s1, a #) -> case atomicWriteIntArray# a 0# {x}# s1 of')
            lines.append(f'      s2 -> case atomicReadIntArray# a 0# s2 of')
            lines.append(f'        (# s3, x# #) -> (# s3, I# x# #)')
            lines.append(f'  putStrLn ("VAL {label}-FINAL " ++ show f)')
        else:
            lines.append(_atom_prev(label, init, f"{op} a 0# {x}#"))
            lines.append(_atom_final(label, init, f"{op} a 0# {x}#"))
    return pre + "\n".join(lines) + "\n"


def _atom_prev(label: str, init: int, opapp: str) -> str:
    """Native block printing the previously stored word."""
    return "\n".join([
        f'  p <- IO $ \\s0 -> case newByteArray# 8# s0 of',
        f'    (# s1, a #) -> case writeIntArray# a 0# {init}# s1 of',
        f'      s2 -> case {opapp} s2 of',
        f'        (# s3, x# #) -> (# s3, I# x# #)',
        f'  putStrLn ("VAL {label}-PREV " ++ show p)',
    ])


def _atom_final(label: str, init: int, opapp: str) -> str:
    """Native block printing the cell contents after the operation."""
    return "\n".join([
        f'  f <- IO $ \\s0 -> case newByteArray# 8# s0 of',
        f'    (# s1, a #) -> case writeIntArray# a 0# {init}# s1 of',
        f'      s2 -> case {opapp} s2 of',
        f'        (# s3, _ #) -> case readIntArray# a 0# s3 of',
        f'          (# s4, x# #) -> (# s4, I# x# #)',
        f'  putStrLn ("VAL {label}-FINAL " ++ show f)',
    ])


def _i64(w: str) -> str:
    return f"(fromIntegral (0x{w} :: Word) :: Word64)"


def _lit(kind: str, bits: str) -> str:
    if kind == "f":
        return f'AstLitArg (FloatBits "{bits}")'
    return f'AstLitArg (DoubleBits "{bits}")'


def math_kernel(label: str, prim: str, kind: str, bits: str) -> str:
    """Render one math kernel as a Haskell ``AstExpr`` builder expression."""
    lit = _lit(kind, bits)
    if kind == "d":
        return (f'bindD 1 "{prim}" "double" [{lit}] '
                f'(bindW 2 "castDoubleToWord64#" "word64" [vr 1] '
                f'(primOp "word2Int#" [vr 2]))')
    return (f'bindD 1 "{prim}" "double" [{lit}] '
            f'(bindW32 2 "castFloatToWord32#" [vr 1] '
            f'(primOp "+#" [vr 2, intArg 0]))')


def atom_doc(label: str, op: str, init: int, x: int, y: int, which: str) -> str:
    """Render one atomic (label, entry, doc) triple for the probe."""
    entry = f"w180-{label.lower()}-{which.lower()}"
    if op == "cas":
        fn = "casPrevDoc" if which == "PREV" else "casFinalDoc"
        return f'("{label}-{which}", "{entry}", ({fn} "{entry}" {init} {x} {y}))'
    if op == "atomicrw":
        return f'("{label}-FINAL", "{entry}", (atomicRWDoc "{entry}" {x}))'
    fn = "fetchPrevDoc" if which == "PREV" else "fetchFinalDoc"
    return f'("{label}-{which}", "{entry}", ({fn} "{entry}" "{op}" {init} {x}))'


def probe_source() -> str:
    atom_rows = []
    for label, op, init, x, y in ATOMIC_KERNELS:
        if op == "atomicrw":
            atom_rows.append(atom_doc(label, op, init, x, y, "FINAL"))
        else:
            atom_rows.append(atom_doc(label, op, init, x, y, "PREV"))
            atom_rows.append(atom_doc(label, op, init, x, y, "FINAL"))
    math_rows = ",\n    ".join(
        f'("{label}", {math_kernel(label, prim, kind, bits)})'
        for label, prim, kind, bits in MATH_KERNELS)
    return PROBE.replace("@@ATOMDOCS@@", ",\n    ".join(atom_rows)).replace(
        "@@MATHCASES@@", math_rows)


PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w180 parity probe: CLR interlocked atomics + compensated expm1/log1p.
module Main (main) where

import qualified Data.ByteString as BS
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import CilAst
  ( CallSite (..), CilAssembly (..), CilEntryPoint (..), CilInstr (..)
  , CilMethod (..), CilType (..), CilTypeDef (..), CilTypeRef (..)
  , sysConsole )
import CilDllWriter (writeDll, writeDllAnyCpu, writeRuntimeConfig)
import CilSimOracle (OracleValue (..), evalMethod)
import Jstg.Ast
import JstgToCil (refusalClass)
import qualified JstgToCil as CLR
import PeCliVerifier (verifyDll)

gIdent :: String -> AstIdent
gIdent n = AstIdent BindingEntity (Just "w180") (Just "Parity") "v" n Nothing Nothing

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

nullState :: AstArg
nullState = AstLitArg NullAddrLiteral

voidArg :: AstArg
voidArg = AstVar (gIdent "void#")

vr :: Integer -> AstArg
vr n = AstVar (lIdent ("x" ++ show n) n)

arrVar :: Integer -> AstArg
arrVar o = AstVar (lIdent "arr" o)

primOp :: String -> [AstArg] -> AstExpr
primOp name args = AstOp (PrimOp name) args [AstRep "int"] Nothing

primOpR :: String -> [AstArg] -> [String] -> AstExpr
primOpR name args reps = AstOp (PrimOp name) args (map AstRep reps) Nothing

varE :: AstIdent -> AstExpr
varE v = AstApp v []

cIdent :: String -> AstIdent
cIdent n = AstIdent ConstructorEntity
  (Just "w180") (Just "Parity") "d" n Nothing Nothing

tIdent :: String -> AstIdent
tIdent n = AstIdent TyconEntity
  (Just "w180") (Just "Parity") "t" n Nothing Nothing

tupDecl :: AstConstructor
tupDecl = AstConstructor (cIdent "(#,#)") (tIdent "(#,#)") 1 2 (UnboxedLayout "tuple")

multiCase :: AstExpr -> String -> Integer -> [AstBinder] -> AstExpr -> AstExpr
multiCase scrut binderName ord lanes body =
  AstCase scrut (stateBinder binderName ord)
    (MultiAlt (fromIntegral (length lanes)))
    [AstAlt DefaultAlt lanes body]

binder :: Integer -> String -> AstBinder
binder n rep = AstBinder (lIdent ("x" ++ show n) n) [AstRep rep] Nothing

bindR :: String -> Integer -> String -> String -> [AstArg] -> AstExpr -> AstExpr
bindR rep n op _ args rest =
  AstCase (AstOp (PrimOp op) args [AstRep rep] Nothing) (binder n rep) PolyAlt
    [AstAlt DefaultAlt [] rest]

-- | Bind a pure scalar primop result of the given rep and continue.
bindD :: Integer -> String -> String -> [AstArg] -> AstExpr -> AstExpr
bindD n op rep = bindR rep n op rep

bindW :: Integer -> String -> String -> [AstArg] -> AstExpr -> AstExpr
bindW n op rep = bindR rep n op rep

bindW32 :: Integer -> String -> [AstArg] -> AstExpr -> AstExpr
bindW32 n op args rest =
  AstCase (AstOp (PrimOp op) args [AstRep "word32"] Nothing)
    (binder n "word32") PolyAlt
    [AstAlt DefaultAlt [] rest]

-- | Fresh 8-byte cell holding @initVal@, then @tail_@ sees the array.
withCell :: Integer -> (AstArg -> AstExpr) -> AstExpr
withCell initVal tail_ =
  multiCase (primOpR "newByteArray#" [intArg 8, nullState] ["lifted"])
    "st" 100 [stateBinder "s" 101, objBinder "arr" 102]
    (multiCase (primOpR "writeIntArray#"
        [arrVar 102, intArg 0, intArg initVal, nullState] ["lifted"])
      "st2" 103 [stateBinder "s2" 104, objBinder "w" 105]
      (tail_ (arrVar 102)))

singleDoc :: String -> AstExpr -> AstDoc
singleDoc entry tail_ = AstDoc
  "2.2-draft" "w180" "Parity" []
  [AstBindGroup False [AstBind (topBinder entry) rhs]] [tupDecl] [] []
  where
    rhs = AstClosure "reentrant" "current" [] [] tail_ (Just [AstRep "int"]) Nothing

-- | Previous-value kernel for a fetch op.
fetchPrevDoc :: String -> String -> Integer -> Integer -> AstDoc
fetchPrevDoc entry prim initVal operand = singleDoc entry $
  withCell initVal $ \arr ->
    multiCase (primOpR prim [arr, intArg 0, intArg operand, nullState] ["lifted"])
      "st3" 106 [stateBinder "s3" 107, intBinder "o" 108]
      (varE (lIdent "o" 108))

-- | Final-value kernel for a fetch op.
fetchFinalDoc :: String -> String -> Integer -> Integer -> AstDoc
fetchFinalDoc entry prim initVal operand = singleDoc entry $
  withCell initVal $ \arr ->
    multiCase (primOpR prim [arr, intArg 0, intArg operand, nullState] ["lifted"])
      "st3" 106 [stateBinder "s3" 107, intBinder "o" 108]
      (multiCase (primOpR "readIntArray#" [arr, intArg 0, nullState] ["lifted"])
        "st4" 109 [stateBinder "s4" 110, intBinder "f" 111]
        (varE (lIdent "f" 111)))

-- | Previous-value kernel for @casIntArray#@ (state token is @void#@,
-- which 'stripVoidArgs' drops; a null token would miss the 4-arity).
casPrevDoc :: String -> Integer -> Integer -> Integer -> AstDoc
casPrevDoc entry initVal expected newVal = singleDoc entry $
  withCell initVal $ \arr ->
    multiCase (primOpR "casIntArray#"
        [arr, intArg 0, intArg expected, intArg newVal, voidArg] ["lifted"])
      "st3" 106 [stateBinder "s3" 107, intBinder "o" 108]
      (varE (lIdent "o" 108))

-- | Final-value kernel for @casIntArray#@.
casFinalDoc :: String -> Integer -> Integer -> Integer -> AstDoc
casFinalDoc entry initVal expected newVal = singleDoc entry $
  withCell initVal $ \arr ->
    multiCase (primOpR "casIntArray#"
        [arr, intArg 0, intArg expected, intArg newVal, voidArg] ["lifted"])
      "st3" 106 [stateBinder "s3" 107, intBinder "o" 108]
      (multiCase (primOpR "readIntArray#" [arr, intArg 0, nullState] ["lifted"])
        "st4" 109 [stateBinder "s4" 110, intBinder "f" 111]
        (varE (lIdent "f" 111)))

-- | @atomicWriteIntArray#@ then @atomicReadIntArray#@.
atomicRWDoc :: String -> Integer -> AstDoc
atomicRWDoc entry val = singleDoc entry $
  withCell 0 $ \arr ->
    multiCase (primOpR "atomicWriteIntArray#"
        [arr, intArg 0, intArg val, nullState] ["lifted"])
      "st3" 106 [stateBinder "s3" 107, objBinder "u" 108]
      (multiCase (primOpR "atomicReadIntArray#" [arr, intArg 0, nullState] ["lifted"])
        "st4" 109 [stateBinder "s4" 110, intBinder "f" 111]
        (varE (lIdent "f" 111)))

kernelDoc :: [(String, AstExpr)] -> AstDoc
kernelDoc ks = AstDoc
  "2.2-draft" "w180" "Parity" []
  [AstBindGroup False
     [AstBind (topBinder n) (rhs e) | (n, e) <- ks]] [] [] []
  where
    rhs e = AstClosure "reentrant" "current" [] [] e (Just [AstRep "int"]) Nothing

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

-- | Regression: each atomic kernel lowers, encodes and verifies.
runAtomDoc :: (String, String, AstDoc) -> IO Bool
runAtomDoc (label, _, doc) =
  case CLR.lowerDoc doc of
    Left err -> refuse ("lower refused: " ++ err)
    Right asm -> case writeDll asm of
      Left err -> refuse ("encode refused: " ++ err)
      Right dll -> case verifyDll dll of
        Left err -> refuse ("verify refused: " ++ err)
        Right _ -> check ("REGRESSION-LOWERS-" ++ label) True
  where
    refuse msg = hPutStrLn stderr (label ++ " " ++ msg)
      >> check ("REGRESSION-LOWERS-" ++ label) False

-- | Positive: the simulator evaluates the kernel to the native value.
evalAtomDoc :: (String, String, AstDoc) -> IO Bool
evalAtomDoc (label, entry, doc) =
  case CLR.lowerDoc doc of
    Left err -> refuse ("lower refused: " ++ err)
    Right asm -> case writeDll asm of
      Left err -> refuse ("encode refused: " ++ err)
      Right dll -> case verifyDll dll of
        Left err -> refuse ("verify refused: " ++ err)
        Right _ -> case evalMethod dll entry [] of
          Right (VInt n) -> do
            putStrLn ("VAL " ++ label ++ " " ++ show n)
            check ("EVAL-OK-" ++ label) True
          Right got -> refuse ("eval gave " ++ show got)
          Left err -> refuse ("eval refused: " ++ err)
  where
    refuse msg = hPutStrLn stderr (label ++ " " ++ msg)
      >> check ("EVAL-OK-" ++ label) False

-- | Wrong arity must refuse closed under the given class.
refused :: String -> String -> String -> [AstArg] -> IO Bool
refused label cls prim ops =
  case CLR.lowerDoc (kernelDoc [("w180n", AstOp (PrimOp prim) ops [AstRep "int"] Nothing)]) of
    Left err -> do
      let ok = refusalClass err == cls && prim `isInfixOf` err
      if ok then return () else hPutStrLn stderr (label ++ " got: " ++ err)
      check label ok
    Right _ -> check label False

-- | A mini doc with lifted reps for stateful arity checks.
miniDoc :: String -> String -> [AstArg] -> [String] -> AstDoc
miniDoc name prim args reps = AstDoc
  "2.2-draft" "w180" "Parity" []
  [AstBindGroup False [AstBind (topBinder name) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "current" [] []
      (primOpR prim args reps) (Just [AstRep "lifted"]) Nothing

refusedLifted :: String -> String -> String -> [AstArg] -> IO Bool
refusedLifted label cls prim ops =
  case CLR.lowerDoc (miniDoc "w180neg" prim ops ["lifted"]) of
    Left err -> do
      let ok = refusalClass err == cls && prim `isInfixOf` err
      if ok then return () else hPutStrLn stderr (label ++ " got: " ++ err)
      check label ok
    Right _ -> check label False

-- | Out-of-range cell index fails closed in the simulator.
oobDoc :: AstDoc
oobDoc = singleDoc "w180-oob" $
  multiCase (primOpR "newByteArray#" [intArg 8, nullState] ["lifted"])
    "st" 100 [stateBinder "s" 101, objBinder "arr" 102]
    (multiCase (primOpR "readIntArray#" [arrVar 102, intArg 5, nullState] ["lifted"])
      "st2" 103 [stateBinder "s2" 104, intBinder "f" 105]
      (varE (lIdent "f" 105)))

oobCheck :: IO Bool
oobCheck =
  case CLR.lowerDoc oobDoc of
    Left err -> hPutStrLn stderr ("oob lower refused: " ++ err) >> check "NEGATIVE-OOB" False
    Right asm -> case writeDll asm of
      Left err -> hPutStrLn stderr ("oob encode refused: " ++ err) >> check "NEGATIVE-OOB" False
      Right dll -> case verifyDll dll of
        Left err -> hPutStrLn stderr ("oob verify refused: " ++ err) >> check "NEGATIVE-OOB" False
        Right _ -> case evalMethod dll "w180-oob" [] of
          Left err
            | "out of range" `isInfixOf` err -> check "NEGATIVE-OOB" True
            | otherwise -> hPutStrLn stderr ("oob wrong refusal: " ++ err)
                >> check "NEGATIVE-OOB" False
          Right got -> hPutStrLn stderr ("oob evaluated to " ++ show got)
            >> check "NEGATIVE-OOB" False

atomDocs :: [(String, String, AstDoc)]
atomDocs =
    [ @@ATOMDOCS@@
    ]

runAtomic :: IO Bool
runAtomic = do
  rs <- mapM runAtomDoc atomDocs
  es <- mapM evalAtomDoc atomDocs
  n1 <- refused "NEGATIVE-POWERF-ARITY" "primop-arity" "powerFloat#" [intArg 1]
  n2 <- refused "NEGATIVE-POWD-ARITY" "primop-arity" "**##" [intArg 1]
  n3 <- refused "NEGATIVE-FMA-ARITY" "primop-arity" "fmsubDouble#" [intArg 1]
  n4 <- refused "NEGATIVE-EXPM1-ARITY" "primop-arity" "expm1Double#" [intArg 1, intArg 2]
  n5 <- refusedLifted "NEGATIVE-FETCH-ARITY" "unknown-primop" "fetchAddIntArray#" [intArg 1]
  n6 <- case CLR.lowerDoc (miniDoc "w180neg2" "casIntArray#" [intArg 1] ["lifted"]) of
    Left err -> check "NEGATIVE-CAS-ARITY"
      (refusalClass err == "primop-arity" && "casIntArray#" `isInfixOf` err)
    Right _ -> check "NEGATIVE-CAS-ARITY" False
  n7 <- oobCheck
  return (and (rs ++ es ++ [n1, n2, n3, n4, n5, n6, n7]))

mathCases :: [(String, AstExpr)]
mathCases =
    [ @@MATHCASES@@
    ]

-- | One assembly with every math kernel and a @Main@ printing results.
runnable :: FilePath -> IO Bool
runnable dir =
  case CLR.lowerDoc (kernelDoc [("w180m" ++ show i, e) | (i, (_, e)) <- zip [0 :: Int ..] mathCases]) of
    Left err -> hPutStrLn stderr ("runnable lower refused: " ++ err) >> return False
    Right asm -> do
      let tys = caTypes asm
          codeDef = last tys
          ref = CilTypeRef Nothing (tdNamespace codeDef) (tdName codeDef)
          wl = CallSite sysConsole "WriteLine" False [] TVoid [TInt64]
          body = concat
            [ [ICall (CallSite ref ("w180m" ++ show i) False [] TInt64 []), ICall wl]
            | (i, _) <- zip [0 :: Int ..] mathCases ] ++ [IRet]
          mainM = CilMethod "Main" TVoid [("args", TSzArray TString)] True True
            False True [] Nothing body Nothing False
          codeDef' = codeDef { tdMethods = tdMethods codeDef ++ [mainM] }
          asm' = asm { caTypes = init tys ++ [codeDef']
                     , caEntryPoint = Just (CilEntryPoint (tdNamespace codeDef)
                         (tdName codeDef) "Main") }
      case writeDllAnyCpu asm' of
        Left err -> hPutStrLn stderr ("runnable encode refused: " ++ err) >> return False
        Right dll -> case verifyDll dll of
          Left err -> hPutStrLn stderr ("runnable verify refused: " ++ err) >> return False
          Right _ -> do
            BS.writeFile (dir ++ "/w180math.dll") dll
            writeFile (dir ++ "/w180math.runtimeconfig.json") (writeRuntimeConfig "w180math")
            check "RUNNABLE-ASSEMBLY-VERIFIES" True

main :: IO ()
main = do
  args <- getArgs
  ok <- case args of
    [dir] -> runnable dir
    _ -> runAtomic
  if ok then exitSuccess else exitFailure
"""


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path]:
    """Compile the probe with strict warnings; return (build, binary)."""
    assert GHC is not None
    src = tmp / "W180Probe.hs"
    src.write_text(probe_source())
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "w180-probe"
    build = subprocess.run(
        [GHC, "--make", "-j4", "-O0", "-Wall", "-Werror", "-Wcompat",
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


def _native_values(tmp: Path) -> dict[str, str]:
    """Run the same kernels through pinned native ``ghc -O2``."""
    assert GHC is not None
    src = tmp / "W180Native.hs"
    src.write_text(native_source())
    objdir = tmp / "nobj"
    objdir.mkdir()
    binary = tmp / "w180-native"
    build = subprocess.run(
        [GHC, "-j4", "-O2", str(src), "-outputdir", str(objdir), "-o",
         str(binary)],
        capture_output=True, text=True, timeout=900)
    assert build.returncode == 0, build.stderr[-4000:]
    out = subprocess.run([str(binary)], capture_output=True, text=True,
                         timeout=120).stdout
    return _vals(out)


class MbW180ClrTriad(unittest.TestCase):
    """CLR interlocked atomics + compensated expm1/log1p triad (w180)."""

    @classmethod
    def setUpClass(cls) -> None:
        if GHC is None:  # pragma: no cover - toolchain missing
            raise unittest.SkipTest("no pinned ghc available")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w180-"))
        cls.native = _native_values(cls.tmp)
        cls.build, cls.binary = _build_probe(cls.tmp)
        cls.atomic_vals: dict[str, str] = {}
        cls.probe_run = None
        cls.math_vals: dict[str, str] = {}
        cls.dotnet_run = None
        if cls.build.returncode != 0:
            return
        cls.probe_run = subprocess.run(
            [str(cls.binary)], capture_output=True, text=True,
            timeout=600)
        for line in (cls.probe_run.stdout.splitlines()
                     if cls.probe_run is not None else []):
            parts = line.split()
            if len(parts) == 3 and parts[0] == "VAL":
                cls.atomic_vals[parts[1]] = parts[2]
        out = cls.tmp / "out"
        out.mkdir()
        math_run = subprocess.run(
            [str(cls.binary), str(out)], capture_output=True, text=True,
            timeout=600)
        cls.math_probe_run = math_run
        if DOTNET is None or not (out / "w180math.dll").is_file():
            return
        env = dict(os.environ,
                   DOTNET_CLI_TELEMETRY_OPTOUT="1", DOTNET_NOLOGO="1",
                   DOTNET_CLI_HOME=str(cls.tmp / "dnhome"),
                   DOTNET_SKIP_FIRST_TIME_EXPERIENCE="1")
        cls.dotnet_run = subprocess.run(
            [DOTNET, str(out / "w180math.dll")], capture_output=True,
            text=True, timeout=600, env=env)
        lines = cls.dotnet_run.stdout.split()
        if len(lines) == len(MATH_KERNELS):
            cls.math_vals = {k[0]: v for k, v in zip(MATH_KERNELS, lines)}

    @classmethod
    def tearDownClass(cls) -> None:
        shutil.rmtree(cls.tmp, ignore_errors=True)

    def test_probe_builds_strict_clean(self) -> None:
        self.assertEqual(
            self.build.returncode, 0,
            "probe (-Wall -Werror + compat, -j4) build failed:\n"
            + self.build.stderr[-4000:])

    def test_probe_runs_green(self) -> None:
        assert self.probe_run is not None
        self.assertEqual(self.probe_run.returncode, 0,
                         "probe failed:\n" + self.probe_run.stdout
                         + self.probe_run.stderr)

    def test_regression_lowers(self) -> None:
        assert self.probe_run is not None
        for label in ATOMIC_VALS:
            self.assertIn("PASS REGRESSION-LOWERS-" + label,
                          self.probe_run.stdout)

    def test_atomic_matches_native_ghc_o2(self) -> None:
        self.assertEqual(len(self.atomic_vals), len(ATOMIC_VALS),
                         self.probe_run.stdout[-2000:]
                         if self.probe_run is not None else "")
        bad = [(label, self.atomic_vals.get(label),
                self.native.get(label))
               for label in ATOMIC_VALS
               if self.atomic_vals.get(label) != self.native.get(label)]
        self.assertEqual(bad, [], "label, clr-sim, native mismatches")

    def test_overflow_wraps_at_int64(self) -> None:
        """Overflow edge: maxBound + 1 wraps to minBound on both sides."""
        self.assertEqual(self.native.get("OVERFLOW-PREV"), str(2**63 - 1))
        self.assertEqual(self.native.get("OVERFLOW-FINAL"), str(-(2**63)))
        self.assertEqual(self.atomic_vals.get("OVERFLOW-PREV"), str(2**63 - 1))
        self.assertEqual(self.atomic_vals.get("OVERFLOW-FINAL"), str(-(2**63)))

    def test_math_runs_on_coreclr(self) -> None:
        self.assertIsNotNone(DOTNET, "no dotnet available")
        assert self.dotnet_run is not None
        self.assertEqual(self.dotnet_run.returncode, 0,
                         self.dotnet_run.stdout + self.dotnet_run.stderr)
        self.assertEqual(len(self.math_vals), len(MATH_KERNELS),
                         self.dotnet_run.stdout[-2000:])

    def _check_math(self, tol_d: int, tol_f: int) -> list[str]:
        bad = []
        kinds = {label: kind for label, _, kind, _ in MATH_KERNELS}
        for label in kinds:
            c, n = self.math_vals.get(label), self.native.get(label)
            if c is None or n is None:
                bad.append((label, c, n, "missing"))
                continue
            kind = kinds[label]
            ci, ni = int(c), int(n)
            if kind == "d":
                cu, nu = ci & 0xFFFFFFFFFFFFFFFF, ni & 0xFFFFFFFFFFFFFFFF
                if is_nan64(nu):
                    if not is_nan64(cu):
                        bad.append((label, c, n, "expected NaN"))
                elif "INF" in label or "ZERO" in label:
                    if cu != nu:
                        bad.append((label, c, n, "edge bits differ"))
                elif ulp64(cu, nu) > tol_d:
                    bad.append((label, c, n,
                                f"ulp {ulp64(cu, nu)} > {tol_d}"))
            else:
                cu, nu = ci & 0xFFFFFFFF, ni & 0xFFFFFFFF
                if is_nan32(nu):
                    if not is_nan32(cu):
                        bad.append((label, c, n, "expected NaN"))
                elif "INF" in label or "ZERO" in label:
                    if cu != nu:
                        bad.append((label, c, n, "edge bits differ"))
                elif ulp32(cu, nu) > tol_f:
                    bad.append((label, c, n,
                                f"ulp {ulp32(cu, nu)} > {tol_f}"))
        return bad

    def test_math_matches_native_ghc_o2(self) -> None:
        self.assertEqual(len(self.native), len(MATH_KERNELS) + len(ATOMIC_VALS))
        bad = self._check_math(32, 16)
        self.assertEqual(bad, [], "label, clr, native mismatches")

    def test_math_smallx_cancellation_free(self) -> None:
        """Failing-first: naive exp(x)-1 keeps ~7 digits at 1e-10 (~1e9
        ulps off); the compensated form lands within a few ulps."""
        for label in ("DEXP-SMLPOS", "DEXP-SMLNEG", "DLOG-SMLPOS",
                      "DLOG-SMLNEG", "FEXP-SML", "FEXP-NEGSML",
                      "FLOG-SML", "FLOG-NEGSML"):
            kind = "d" if label.startswith("D") else "f"
            c, n = self.math_vals.get(label), self.native.get(label)
            self.assertIsNotNone(c, label)
            self.assertIsNotNone(n, label)
            assert c is not None and n is not None
            dist = (ulp64(int(c), int(n)) if kind == "d"
                    else ulp32(int(c), int(n)))
            self.assertLessEqual(dist, 8, label)

    def test_negative_arity_refused(self) -> None:
        assert self.probe_run is not None
        for lab in ("NEGATIVE-POWERF-ARITY", "NEGATIVE-POWD-ARITY",
                    "NEGATIVE-FMA-ARITY", "NEGATIVE-EXPM1-ARITY",
                    "NEGATIVE-FETCH-ARITY", "NEGATIVE-CAS-ARITY",
                    "NEGATIVE-OOB"):
            self.assertIn("PASS " + lab, self.probe_run.stdout)

    def test_fix_source_pins(self) -> None:
        clr = (ROOT / "native-hs" / "clr" / "JstgToCil.hs").read_text()
        rts = (ROOT / "native-hs" / "clr" / "GhcClrRtsGen.hs").read_text()
        sim = (ROOT / "native-hs" / "clr" / "CilSimOracle.hs").read_text()
        for pin in ("Note [Compensated expm1 and log1p]",
                    "isUnary", "compensated True True",
                    "fetchAtomic", "byteArrayAtomicCas",
                    "Note [IEEE Bit Casts and Decoders]"):
            self.assertIn(pin, clr, "missing CLR pin: " + pin)
        for pin in ("Note [Interlocked Word-Lane Atomics]",
                    "wordSlotAddr", "AtomicFetch", '"AtomicOp"'):
            self.assertIn(pin, rts, "missing RTS pin: " + pin)
        for pin in ("byteArrayAtomics", "nativeByteArrayAtomic",
                    "doByteArrayAtomic"):
            self.assertIn(pin, sim, "missing oracle pin: " + pin)


if __name__ == "__main__":
    unittest.main()
