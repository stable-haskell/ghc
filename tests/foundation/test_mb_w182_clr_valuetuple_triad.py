#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: CoreCLR (mb-dotnet) first-class struct value-type
lowering for unboxed tuples / multi-value returns (w182).

`native-hs/clr/JstgToCil.hs` (see Note [Value-tuple structs]) lowers
`(# a, b #)` pairs onto stack-allocated sealed value types (`Vt2II`,
`Vt2IF`, `Vt2IO`, `Vt2FI`, `Vt2FF`, `Vt2FO`, `Vt2OI`, `Vt2OF`,
`Vt2OO`, defined in `native-hs/clr/GhcClrRtsGen.hs`) instead of the
heap-allocated `ValueTuple2` reference carrier whenever both lanes
canonicalize: `int`-family lanes widen with `conv.i8` exactly like
`boxCanon`, `float`/`double` lanes ride `float64`, and
lifted/boxed/unlifted/addr lanes ride `object`. Stateful primop pairs
(`readIntArray#`, `newByteArray#`, `casMutVar#`, ...) pair into the
all-object `Vt2OO` struct, and two-rep function results ride structs
across direct calls. Higher-order / generic-apply boundaries keep the
exact boxed fallback (`box` at `object` crossings), and arities other
than two keep the nested `ValueTuple2` carrier untouched.

Triad layout (INV-QUAL-007), differential against pinned native `ghc`:

* regression: every pair kernel lowers, encodes and passes the PE
  verifier; lowered guest IL for hot kernels carries no
  `newobj ValueTuple2` (zero-heap guest carriers) and does carry the
  struct `newobj`; all nine lane combos map to the right struct;
  non-canonical lanes keep the boxed fallback;
* positive (+): simulator evaluates every kernel to the exact native
  value (ints and the `1.5 + 2.5` double), and the runnable assembly
  runs on real CoreCLR (`dotnet`) with stdout identical to native;
* negative (-): a 3-binder case over a pair, a tagged data arm over a
  struct scrutinee, a `TVoid` pair lane, and a 17-arity tuple all
  refuse closed; malformed shapes never misproject.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SELF = Path("tests/foundation/test_mb_w182_clr_valuetuple_triad.py")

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
ILVERIFY = _find("ILVERIFY", "ilverify", "/nonexistent-ilverify")

STRICT_FLAGS = [
    "-O0",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

# (rep, rep, expected struct name).
LANE_CASES: list[tuple[str, str, str]] = [
    ("int", "int", "Vt2II"),
    ("int", "double", "Vt2IF"),
    ("int", "lifted", "Vt2IO"),
    ("double", "int", "Vt2FI"),
    ("double", "double", "Vt2FF"),
    ("double", "lifted", "Vt2FO"),
    ("lifted", "int", "Vt2OI"),
    ("lifted", "double", "Vt2OF"),
    ("lifted", "lifted", "Vt2OO"),
]

# (VAL label, native expression type-tag).
VAL_LABELS = ["II-SUM", "STATE-READ", "LEAF-SUM", "DBL-SUM"]

REGRESSION_LABELS = [
    "R-LOWER-PAIR",
    "R-LOWER-STATE",
    "R-LOWER-LEAF",
    "R-LOWER-DBL",
    "R-NOHEAP-PAIR",
    "R-NOHEAP-STATE",
    "R-NOHEAP-LEAF",
    "R-RTS-STRUCTS",
    "R-UNIT-II",
    "R-UNIT-OI",
    "R-FALLBACK-BOOL",
    "R-LANES-ALL9",
]

NEGATIVE_LABELS = [
    "N-ARITY-MULTI",
    "N-TAG-DATA",
    "N-BADLANE",
    "N-ARITY17",
]


def native_source() -> str:
    return """{-# LANGUAGE MagicHash, UnboxedTuples, ScopedTypeVariables #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Native oracle: real unboxed-tuple / multi-value programs.
module Main (main) where

import Control.Monad.ST (ST, runST)
import Data.Array.ST (STUArray, newArray, readArray, writeArray)
import GHC.Exts (Double (..), Double#, Int (..), Int#, (+##), (+#))

pairSum :: Int
pairSum = case (# 41#, 1# #) of (# x, y #) -> I# (x +# y)

stateRead :: Int
stateRead = runST fill
  where
    fill :: forall s. ST s Int
    fill = do
      arr <- newArray (0, 0) (0 :: Int)
      let arr' = arr :: STUArray s Int Int
      writeArray arr' 0 (7 :: Int)
      readArray arr' 0

pairFn :: Int# -> (# Int#, Int# #)
pairFn k = (# k, 22# #)

leafSum :: Int
leafSum = case pairFn 20# of (# x, y #) -> I# (x +# y)

dblSum :: Double
dblSum = case (# 1.5##, 2.5## #) of (# a, b #) -> D# (a +## b)

main :: IO ()
main = do
  putStrLn ("VAL II-SUM " ++ show pairSum)
  putStrLn ("VAL STATE-READ " ++ show stateRead)
  putStrLn ("VAL LEAF-SUM " ++ show leafSum)
  putStrLn ("VAL DBL-SUM " ++ show dblSum)
"""


PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w182 value-tuple struct probe: struct lowering, zero-heap IL,
-- simulator parity, and fail-closed malformed shapes.
module Main (main) where

import qualified Data.ByteString as BS
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import CilAst
  ( CallSite (..), CilAssembly (..), CilEntryPoint (..), CilInstr (..)
  , CilMethod (..), CilType (..), CilTypeDef (..), CilTypeRef (..)
  , ConvKind (..), sysConsole, sysValueType )
import CilDllWriter (writeDll, writeDllAnyCpu, writeRuntimeConfig)
import CilSimOracle (OracleValue (..), evalMethod)
import qualified GhcClrRtsGen as Rts
import Jstg.Ast
import JstgToCil
  ( ConShape (..), VtDesc (..), VtLane (..)
  , lowerConShape, refusalClass, vtDescOfType, vtLaneOfType
  , vtPairType )
import qualified JstgToCil as CLR
import PeCliVerifier (verifyDll)

gIdent :: String -> AstIdent
gIdent n = AstIdent BindingEntity (Just "w182") (Just "Tuples") "v" n Nothing Nothing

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

dblBinder :: String -> Integer -> AstBinder
dblBinder n o = AstBinder (lIdent n o) [AstRep "double"] Nothing

intArg :: Integer -> AstArg
intArg k = AstLitArg (NumberLiteral "int" (show k))

dblArg :: String -> AstArg
dblArg hexText = AstLitArg (DoubleBits hexText)

nullState :: AstArg
nullState = AstLitArg NullAddrLiteral

primOpR :: String -> [AstArg] -> [String] -> AstExpr
primOpR name args reps = AstOp (PrimOp name) args (map AstRep reps) Nothing

varE :: AstIdent -> AstExpr
varE v = AstApp v []

cIdent :: String -> AstIdent
cIdent n = AstIdent ConstructorEntity
  (Just "w182") (Just "Tuples") "d" n Nothing Nothing

tIdent :: String -> AstIdent
tIdent n = AstIdent TyconEntity
  (Just "w182") (Just "Tuples") "t" n Nothing Nothing

pairCon :: AstIdent
pairCon = cIdent "(#,#)"

pairTy :: AstIdent
pairTy = tIdent "(#,#)"

tupDecl :: AstConstructor
tupDecl = AstConstructor pairCon pairTy 1 2 (UnboxedLayout "tuple")

conERI :: AstArg -> AstArg -> AstExpr
conERI a b =
  AstCon pairCon [a, b] [[AstRep "int"], [AstRep "int"]]

conERD :: AstArg -> AstArg -> AstExpr
conERD a b =
  AstCon pairCon [a, b] [[AstRep "double"], [AstRep "double"]]

multiCase :: AstExpr -> String -> Integer -> [AstBinder] -> AstExpr -> AstExpr
multiCase scrut binderName ord lanes body =
  AstCase scrut (stateBinder binderName ord)
    (MultiAlt (fromIntegral (length lanes)))
    [AstAlt DefaultAlt lanes body]

addOp :: AstIdent -> AstIdent -> AstExpr
addOp x y = AstOp (PrimOp "addInt#") [AstVar x, AstVar y] [AstRep "int"] Nothing

singleDoc :: String -> AstExpr -> AstDoc
singleDoc entry tail_ = AstDoc
  "2.2-draft" "w182" "Tuples" []
  [AstBindGroup False [AstBind (topBinder entry) rhs]] [tupDecl] [] []
  where
    rhs = AstClosure "reentrant" "current" [] [] tail_ (Just [AstRep "int"]) Nothing

-- | `(# 41, 1 #)` cased to `x + y`: exercises Vt2II construction and
-- both lane projections.
pairSumDoc :: AstDoc
pairSumDoc = singleDoc "w182-pair" $
  AstCase (conERI (intArg 41) (intArg 1)) (stateBinder "st" 100) (MultiAlt 2)
    [AstAlt (DataAlt pairCon) [intBinder "x" 101, intBinder "y" 102]
      (addOp (lIdent "x" 101) (lIdent "y" 102))]

-- | Stateful pair through `Vt2OO`: write 7, read it back.
statePairDoc :: AstDoc
statePairDoc = singleDoc "w182-state" $
  multiCase (primOpR "newByteArray#" [intArg 8, nullState] ["lifted"])
    "st" 100 [stateBinder "s" 101, objBinder "arr" 102]
    (multiCase (primOpR "writeIntArray#"
        [AstVar (lIdent "arr" 102), intArg 0, intArg 7, nullState] ["lifted"])
      "st2" 103 [stateBinder "s2" 104, objBinder "u" 105]
      (multiCase (primOpR "readIntArray#"
          [AstVar (lIdent "arr" 102), intArg 0, nullState] ["lifted"])
        "st3" 106 [stateBinder "s3" 107, intBinder "f" 108]
        (varE (lIdent "f" 108))))

-- | `(# 1.5, 2.5 #)` cased to `a + b`: exercises Vt2FF lanes.
dblPairDoc :: AstDoc
dblPairDoc = AstDoc
  "2.2-draft" "w182" "Tuples" []
  [AstBindGroup False [AstBind (topBinder "w182-dbl") rhs]] [tupDecl] [] []
  where
    rhs = AstClosure "reentrant" "current" [] [] body (Just [AstRep "double"]) Nothing
    body = AstCase
      (conERD (dblArg "3ff8000000000000") (dblArg "4004000000000000"))
      (stateBinder "st" 100) (MultiAlt 2)
      [AstAlt (DataAlt pairCon) [dblBinder "a" 101, dblBinder "b" 102]
        (AstOp (PrimOp "plusDouble#")
          [AstVar (lIdent "a" 101), AstVar (lIdent "b" 102)]
          [AstRep "double"] Nothing)]

-- | Cross-function pair: `pairfn` returns its pair on the Vt2II
-- carrier and the entry cases it (multi-value return over a direct
-- call).
leafDoc :: AstDoc
leafDoc = AstDoc
  "2.2-draft" "w182" "Tuples" []
  [AstBindGroup False
    [ AstBind (topBinder "w182-pairfn") pairFnRhs
    , AstBind (topBinder "w182-leaf") leafRhs
    ]] [tupDecl] [] []
  where
    pairFnRhs = AstClosure "reentrant" "current" [] []
      (conERI (intArg 20) (intArg 22)) (Just [AstRep "int", AstRep "int"]) Nothing
    leafRhs = AstClosure "reentrant" "current" [] []
      (AstCase (AstApp (gIdent "w182-pairfn") []) (stateBinder "st" 100) (MultiAlt 2)
        [AstAlt (DataAlt pairCon) [intBinder "x" 101, intBinder "y" 102]
          (addOp (lIdent "x" 101) (lIdent "y" 102))])
      (Just [AstRep "int"]) Nothing

-- | Three-binder case over a pair: refused, never misprojected.
negArityDoc :: AstDoc
negArityDoc = singleDoc "w182-neg-arity" $
  AstCase (conERI (intArg 1) (intArg 2)) (stateBinder "st" 100) (MultiAlt 3)
    [AstAlt (DataAlt pairCon)
      [intBinder "x" 101, intBinder "y" 102, intBinder "z" 103]
      (varE (lIdent "x" 101))]

intTycon :: AstTycon
intTycon = AstTycon (tIdent "Int") [(cIdent "I#", 1)]

intConDecl :: AstConstructor
intConDecl =
  AstConstructor (cIdent "I#") (tIdent "Int") 1 1 (FieldReps [AstRep "int"])

-- | Tagged data arm over a struct scrutinee: refused, never
-- mis-tagged.
negTagDoc :: AstDoc
negTagDoc = AstDoc
  "2.2-draft" "w182" "Tuples" []
  [AstBindGroup False [AstBind (topBinder "w182-neg-tag") rhs]]
  [tupDecl, intConDecl] [intTycon] []
  where
    rhs = AstClosure "reentrant" "current" [] [] body (Just [AstRep "int"]) Nothing
    body = AstCase (conERI (intArg 1) (intArg 2)) (stateBinder "st" 100)
      (AlgAlt (tIdent "Int"))
      [AstAlt (DataAlt (cIdent "I#")) [intBinder "x" 101]
        (varE (lIdent "x" 101))]

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  return ok

countNewObj :: String -> [CilInstr] -> Int
countNewObj want = length . filter isWant
  where
    isWant (INewObj cs) = ctrName (csType cs) == want
    isWant _ = False

hasNewObj :: String -> [CilInstr] -> Bool
hasNewObj want = any isWant
  where
    isWant (INewObj cs) = ctrName (csType cs) == want
    isWant _ = False

isVt :: CilType -> Bool
isVt ty = case vtDescOfType ty of
  Just _ -> True
  Nothing -> False

pairShape :: ConShape
pairShape = ConTuple 1 2

-- | Unit: `(int64, int64)` builds the Vt2II carrier.
unitII :: IO Bool
unitII =
  case lowerConShape "(#,#)" pairShape
      [(TInt64, [ILdcI8 41]), (TInt64, [ILdcI8 1])] of
    Right (ty, code)
      | isVt ty && hasNewObj "Vt2II" code -> check "R-UNIT-II" True
      | otherwise -> bail ("wrong carrier: " ++ show ty)
    Left msg -> bail msg
  where
    bail m = hPutStrLn stderr ("R-UNIT-II: " ++ m) >> check "R-UNIT-II" False

-- | Unit: `(object, int32)` widens the narrow lane onto Vt2OI.
unitOI :: IO Bool
unitOI =
  case lowerConShape "(#,#)" pairShape
      [(TObject, [ILdNull]), (TInt32, [ILdcI4 7])] of
    Right (ty, code)
      | isVt ty && hasNewObj "Vt2OI" code && any (== IConv ConvI8) code ->
          check "R-UNIT-OI" True
      | otherwise -> bail ("wrong carrier: " ++ show ty)
    Left msg -> bail msg
  where
    bail m = hPutStrLn stderr ("R-UNIT-OI: " ++ m) >> check "R-UNIT-OI" False

-- | Positive fallback: a non-canonical lane keeps the boxed carrier.
fallbackBool :: IO Bool
fallbackBool =
  case lowerConShape "(#,#)" pairShape
      [(TBool, [ILdcI4 1]), (TInt64, [ILdcI8 2])] of
    Right (ty, code)
      | not (isVt ty) && hasNewObj "ValueTuple2" code ->
          check "R-FALLBACK-BOOL" True
      | otherwise -> bail ("lost boxed fallback: " ++ show ty)
    Left msg -> bail ("refused covered lane: " ++ msg)
  where
    bail m = hPutStrLn stderr ("R-FALLBACK-BOOL: " ++ m)
      >> check "R-FALLBACK-BOOL" False

-- | Negative: a void lane refuses exactly like the boxed path.
badLane :: IO Bool
badLane =
  case lowerConShape "(#,#)" pairShape [(TVoid, []), (TInt64, [ILdcI8 1])] of
    Left err
      | "cannot box" `isInfixOf` err -> check "N-BADLANE" True
      | otherwise -> bail ("wrong refusal: " ++ err)
    Right (ty, _) -> bail ("accepted void lane: " ++ show ty)
  where
    bail m = hPutStrLn stderr ("N-BADLANE: " ++ m) >> check "N-BADLANE" False

-- | Negative: arity 17 refuses on count.
arity17 :: IO Bool
arity17 =
  case lowerConShape "(#,#)" (ConTuple 1 17)
      (replicate 17 (TInt64, [ILdcI8 0])) of
    Left err
      | "constructor field count mismatch" `isInfixOf` err ->
          check "N-ARITY17" True
      | otherwise -> bail ("wrong refusal: " ++ err)
    Right (ty, _) -> bail ("accepted arity 17: " ++ show ty)
  where
    bail m = hPutStrLn stderr ("N-ARITY17: " ++ m) >> check "N-ARITY17" False

-- | Positive: all nine rep pairs map to the right struct and
-- round-trip through the type descriptor.
lanesAll9 :: IO Bool
lanesAll9 = do
  rs <- mapM oneLane lanes
  check "R-LANES-ALL9"
    (and rs && vtLaneOfType TBool == Nothing
      && vtLaneOfType TInt32 == Just VtI64)
  where
    lanes =
      [ ("int", "int", "Vt2II"), ("int", "double", "Vt2IF")
      , ("int", "lifted", "Vt2IO"), ("double", "int", "Vt2FI")
      , ("double", "double", "Vt2FF"), ("double", "lifted", "Vt2FO")
      , ("lifted", "int", "Vt2OI"), ("lifted", "double", "Vt2OF")
      , ("lifted", "lifted", "Vt2OO") ]
    oneLane (r1, r2, want) =
      case vtPairType [AstRep r1, AstRep r2] of
        Just desc -> case vtType desc of
          TValueType ref
            | ctrName ref == want
            , ctrNamespace ref == Rts.rtsAssemblyName
            , Just back <- vtDescOfType (vtType desc)
            , back == desc -> return True
          _ -> hPutStrLn stderr ("lane " ++ r1 ++ " " ++ r2 ++ " mismatch")
            >> return False
        Nothing -> hPutStrLn stderr ("lane " ++ r1 ++ " " ++ r2 ++ " refused")
          >> return False

-- | The runtime model carries all nine structs as value types.
rtsStructs :: IO Bool
rtsStructs = do
  let names =
        ["Vt2II", "Vt2IF", "Vt2IO", "Vt2FI", "Vt2FF"
        , "Vt2FO", "Vt2OI", "Vt2OF", "Vt2OO"]
      have = [(tdName td, tdExtends td) | td <- Rts.rtsTypeDefs]
      present n = (n, sysValueType) `elem` have
      ok = all present names
  if ok then check "R-RTS-STRUCTS" True
    else hPutStrLn stderr "missing struct value-type defs"
      >> check "R-RTS-STRUCTS" False

-- | Regression: a kernel lowers, encodes and passes the PE verifier.
lowerVerify :: String -> AstDoc -> IO (Maybe CilAssembly)
lowerVerify label doc =
  case CLR.lowerDoc doc of
    Left err -> hPutStrLn stderr (label ++ " lower refused: " ++ err)
      >> check ("R-LOWER-" ++ label) False >> return Nothing
    Right asm -> case writeDll asm of
      Left err -> hPutStrLn stderr (label ++ " encode refused: " ++ err)
        >> check ("R-LOWER-" ++ label) False >> return Nothing
      Right dll -> case verifyDll dll of
        Left err -> hPutStrLn stderr (label ++ " verify refused: " ++ err)
          >> check ("R-LOWER-" ++ label) False >> return Nothing
        Right _ -> check ("R-LOWER-" ++ label) True >> return (Just asm)

-- | Regression: hot guest code carries no boxed pair allocation and
-- does carry its struct allocation. Pre-existing @GhcClr.Rts@ helper
-- internals keep their boxed carriers (whole-assembly verification
-- still covers them); the claim here is the guest lowering.
noHeap :: String -> String -> CilAssembly -> IO Bool
noHeap label want asm =
  let is = guestInstrs asm
      boxed = countNewObj "ValueTuple2" is
      got = countNewObj want is
  in if boxed == 0 && got >= 1
    then check ("R-NOHEAP-" ++ label) True
    else hPutStrLn stderr
        (label ++ ": boxed=" ++ show boxed ++ " " ++ want ++ "=" ++ show got)
      >> check ("R-NOHEAP-" ++ label) False

-- | Instructions of guest code methods only (outside @GhcClr.Rts@).
guestInstrs :: CilAssembly -> [CilInstr]
guestInstrs asm =
  [i | td <- caTypes asm, tdNamespace td /= Rts.rtsAssemblyName
     , m <- tdMethods td, i <- metBody m]

-- | Positive: the simulator evaluates the kernel to the native value.
evalKernel :: String -> String -> AstDoc -> IO Bool
evalKernel label entry doc =
  case CLR.lowerDoc doc of
    Left err -> hPutStrLn stderr (label ++ " lower refused: " ++ err)
      >> check ("EVAL-OK-" ++ label) False
    Right asm -> case writeDll asm of
      Left err -> hPutStrLn stderr (label ++ " encode refused: " ++ err)
        >> check ("EVAL-OK-" ++ label) False
      Right dll -> case verifyDll dll of
        Left err -> hPutStrLn stderr (label ++ " verify refused: " ++ err)
          >> check ("EVAL-OK-" ++ label) False
        Right _ -> case evalMethod dll entry [] of
          Right (VInt n) -> putStrLn ("VAL " ++ label ++ " " ++ show n)
            >> check ("EVAL-OK-" ++ label) True
          Right (VDouble d) -> putStrLn ("VAL " ++ label ++ " " ++ show d)
            >> check ("EVAL-OK-" ++ label) True
          Right got -> hPutStrLn stderr (label ++ " eval gave " ++ show got)
            >> check ("EVAL-OK-" ++ label) False
          Left err -> hPutStrLn stderr (label ++ " eval refused: " ++ err)
            >> check ("EVAL-OK-" ++ label) False

-- | Negative: a malformed shape refuses under the expected class.
refused :: String -> String -> AstDoc -> IO Bool
refused label cls doc =
  case CLR.lowerDoc doc of
    Left err
      | refusalClass err == cls -> check label True
      | otherwise -> hPutStrLn stderr (label ++ " wrong class: " ++ err)
          >> check label False
    Right _ -> hPutStrLn stderr (label ++ " lowered unexpectedly")
      >> check label False

-- | One assembly with every int kernel and a `Main` printing results.
runnableDoc :: AstDoc
runnableDoc = AstDoc
  "2.2-draft" "w182" "Tuples" []
  [AstBindGroup False
    [ AstBind (topBinder "w182-pairfn") pairFnRhs
    , AstBind (topBinder "w182k0") (intRhs pairSumE)
    , AstBind (topBinder "w182k1") (intRhs stateE)
    , AstBind (topBinder "w182k2") (intRhs leafE)
    ]] [tupDecl] [] []
  where
    intRhs e = AstClosure "reentrant" "current" [] [] e (Just [AstRep "int"]) Nothing
    pairFnRhs = AstClosure "reentrant" "current" [] []
      (conERI (intArg 20) (intArg 22)) (Just [AstRep "int", AstRep "int"]) Nothing
    pairSumE = AstCase (conERI (intArg 41) (intArg 1))
      (stateBinder "st" 100) (MultiAlt 2)
      [AstAlt (DataAlt pairCon) [intBinder "x" 101, intBinder "y" 102]
        (addOp (lIdent "x" 101) (lIdent "y" 102))]
    stateE =
      multiCase (primOpR "newByteArray#" [intArg 8, nullState] ["lifted"])
        "st" 100 [stateBinder "s" 101, objBinder "arr" 102]
        (multiCase (primOpR "writeIntArray#"
            [AstVar (lIdent "arr" 102), intArg 0, intArg 7, nullState] ["lifted"])
          "st2" 103 [stateBinder "s2" 104, objBinder "u" 105]
          (multiCase (primOpR "readIntArray#"
              [AstVar (lIdent "arr" 102), intArg 0, nullState] ["lifted"])
            "st3" 106 [stateBinder "s3" 107, intBinder "f" 108]
            (varE (lIdent "f" 108))))
    leafE = AstCase (AstApp (gIdent "w182-pairfn") [])
      (stateBinder "st" 100) (MultiAlt 2)
      [AstAlt (DataAlt pairCon) [intBinder "x" 101, intBinder "y" 102]
        (addOp (lIdent "x" 101) (lIdent "y" 102))]

-- | One verifiable assembly with a `Main` printing every int kernel.
runnable :: FilePath -> IO Bool
runnable dir =
  case CLR.lowerDoc runnableDoc of
    Left err -> hPutStrLn stderr ("runnable lower refused: " ++ err)
      >> return False
    Right asm -> do
      let tys = caTypes asm
          codeDef = last tys
          ref = CilTypeRef Nothing (tdNamespace codeDef) (tdName codeDef)
          wl = CallSite sysConsole "WriteLine" False [] TVoid [TInt64]
          body = concat
            [ [ICall (CallSite ref ("w182k" ++ show i) False [] TInt64 []), ICall wl]
            | i <- [0 :: Int .. 2] ] ++ [IRet]
          mainM = CilMethod "Main" TVoid [("args", TSzArray TString)] True True
            False True [] Nothing body Nothing False
          codeDef' = codeDef { tdMethods = tdMethods codeDef ++ [mainM] }
          asm' = asm { caTypes = init tys ++ [codeDef']
                     , caEntryPoint = Just (CilEntryPoint (tdNamespace codeDef)
                         (tdName codeDef) "Main") }
      case writeDllAnyCpu asm' of
        Left err -> hPutStrLn stderr ("runnable encode refused: " ++ err)
          >> return False
        Right dll -> case verifyDll dll of
          Left err -> hPutStrLn stderr ("runnable verify refused: " ++ err)
            >> return False
          Right _ -> do
            BS.writeFile (dir ++ "/w182tuples.dll") dll
            writeFile (dir ++ "/w182tuples.runtimeconfig.json")
              (writeRuntimeConfig "w182tuples")
            check "RUNNABLE-ASSEMBLY-VERIFIES" True

runChecks :: IO Bool
runChecks = do
  rs <- sequence
    [ unitII, unitOI, fallbackBool, badLane, arity17, lanesAll9, rtsStructs
    , refused "N-ARITY-MULTI" "multi-arity" negArityDoc
    , refused "N-TAG-DATA" "con-shape" negTagDoc
    ]
  asmPair <- lowerVerify "PAIR" pairSumDoc
  asmState <- lowerVerify "STATE" statePairDoc
  asmLeaf <- lowerVerify "LEAF" leafDoc
  _asmDbl <- lowerVerify "DBL" dblPairDoc
  heaps <- sequence
    [ maybe (return False) (noHeap "PAIR" "Vt2II") asmPair
    , maybe (return False) (noHeap "STATE" "Vt2OO") asmState
    , maybe (return False) (noHeap "LEAF" "Vt2II") asmLeaf
    ]
  evals <- sequence
    [ evalKernel "II-SUM" "w182-pair" pairSumDoc
    , evalKernel "STATE-READ" "w182-state" statePairDoc
    , evalKernel "LEAF-SUM" "w182-leaf" leafDoc
    , evalKernel "DBL-SUM" "w182-dbl" dblPairDoc
    ]
  return (and (rs ++ heaps ++ evals))

main :: IO ()
main = do
  args <- getArgs
  ok <- case args of
    [dir] -> runnable dir
    _ -> runChecks
  if ok then exitSuccess else exitFailure
"""


def _build_probe(tmp: Path) -> tuple[subprocess.CompletedProcess[str], Path]:
    """Compile the probe with strict warnings; return (build, binary)."""
    assert GHC is not None
    src = tmp / "W182Probe.hs"
    src.write_text(PROBE)
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "w182-probe"
    build = subprocess.run(
        [GHC, "--make", "-j4"] + STRICT_FLAGS + [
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
    src = tmp / "W182Native.hs"
    src.write_text(native_source())
    objdir = tmp / "nobj"
    objdir.mkdir()
    binary = tmp / "w182-native"
    build = subprocess.run(
        [GHC, "-j4", "-O2", str(src), "-outputdir", str(objdir), "-o",
         str(binary)],
        capture_output=True, text=True, timeout=900)
    assert build.returncode == 0, build.stderr[-4000:]
    out = subprocess.run([str(binary)], capture_output=True, text=True,
                         timeout=120).stdout
    return _vals(out)


class MbW182ClrValueTupleTriad(unittest.TestCase):
    """CLR struct value-type lowering for unboxed pairs triad (w182)."""

    @classmethod
    def setUpClass(cls) -> None:
        if GHC is None:  # pragma: no cover - toolchain missing
            raise unittest.SkipTest("no pinned ghc available")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w182-"))
        cls.native = _native_values(cls.tmp)
        cls.build, cls.binary = _build_probe(cls.tmp)
        cls.sim_vals: dict[str, str] = {}
        cls.probe_run = None
        cls.math_probe_run = None
        cls.dotnet_run = None
        cls.dotnet_out: list[str] = []
        cls.ilverify_run = None
        if cls.build.returncode != 0:
            return
        cls.probe_run = subprocess.run(
            [str(cls.binary)], capture_output=True, text=True,
            timeout=600)
        cls.sim_vals = _vals(cls.probe_run.stdout)
        out = cls.tmp / "out"
        out.mkdir()
        cls.math_probe_run = subprocess.run(
            [str(cls.binary), str(out)], capture_output=True, text=True,
            timeout=600)
        dll = out / "w182tuples.dll"
        if DOTNET is None or not dll.is_file():
            return
        env = dict(os.environ,
                   DOTNET_CLI_TELEMETRY_OPTOUT="1", DOTNET_NOLOGO="1",
                   DOTNET_CLI_HOME=str(cls.tmp / "dnhome"),
                   DOTNET_SKIP_FIRST_TIME_EXPERIENCE="1")
        cls.dotnet_run = subprocess.run(
            [DOTNET, str(dll)], capture_output=True, text=True,
            timeout=600, env=env)
        cls.dotnet_out = cls.dotnet_run.stdout.split()
        if ILVERIFY is not None:
            cls.ilverify_run = subprocess.run(
                [ILVERIFY, str(dll)], capture_output=True, text=True,
                timeout=600, env=env)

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

    def test_regression_labels_present(self) -> None:
        assert self.probe_run is not None
        for label in REGRESSION_LABELS:
            self.assertIn("PASS " + label, self.probe_run.stdout)

    def test_negative_labels_present(self) -> None:
        assert self.probe_run is not None
        for label in NEGATIVE_LABELS:
            self.assertIn("PASS " + label, self.probe_run.stdout)

    def test_sim_matches_native_ghc_o2(self) -> None:
        self.assertEqual(len(self.sim_vals), len(VAL_LABELS),
                         self.probe_run.stdout[-2000:]
                         if self.probe_run is not None else "")
        bad = [(label, self.sim_vals.get(label),
                self.native.get(label))
               for label in VAL_LABELS
               if self.sim_vals.get(label) != self.native.get(label)]
        self.assertEqual(bad, [], "label, clr-sim, native mismatches")

    def test_dotnet_runs(self) -> None:
        self.assertIsNotNone(DOTNET, "no dotnet available")
        assert self.dotnet_run is not None
        self.assertEqual(self.dotnet_run.returncode, 0,
                         self.dotnet_run.stdout + self.dotnet_run.stderr)
        self.assertIn("PASS RUNNABLE-ASSEMBLY-VERIFIES",
                      self.math_probe_run.stdout
                      if self.math_probe_run is not None else "")

    def test_dotnet_stdout_matches_native(self) -> None:
        self.assertEqual(self.dotnet_out, ["42", "7", "42"],
                         "dotnet stdout differs from native values")

    def test_ilverify_if_available(self) -> None:
        if self.ilverify_run is None:
            self.assertIsNone(ILVERIFY, "ilverify skipped: not installed")
            return
        self.assertEqual(self.ilverify_run.returncode, 0,
                         self.ilverify_run.stdout + self.ilverify_run.stderr)

    def test_fix_source_pins(self) -> None:
        clr = (ROOT / "native-hs" / "clr" / "JstgToCil.hs").read_text()
        rts = (ROOT / "native-hs" / "clr" / "GhcClrRtsGen.hs").read_text()
        for pin in ("Note [Value-tuple structs]",
                    "vtBuildPair", "vtDescOfType", "vtPairType",
                    "multiProjectStruct", "vtCarrierSuffix",
                    "unsupported unboxed data alternative"):
            self.assertIn(pin, clr, "missing CLR pin: " + pin)
        for pin in ("Note [Value-tuple structs]",
                    "mkVt2", "mkStruct", '"Vt2II"', '"Vt2OO"'):
            self.assertIn(pin, rts, "missing RTS pin: " + pin)


if __name__ == "__main__":
    unittest.main()



