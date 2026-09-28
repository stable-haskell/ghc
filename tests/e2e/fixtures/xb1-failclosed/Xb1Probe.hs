-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE LambdaCase #-}
-- | XB-1 synthetic-STG probe (test-only fixture, never shipped).
--
-- GHC's representation-polymorphism check rejects every
-- representation-polymorphic primop use except result-position-only ones
-- (GHC-55287), and only the five never-returning raise primops have a
-- result-only representation variable — so no source program feeds a
-- non-raise primop with an unknowable result lane to the exporter. This
-- probe feeds such an 'StgOpApp' to 'exportModule' directly, plus one
-- control per raise primop (the placeholder must stay) and one concrete
-- non-raise control (exact derivation must stay).
--
-- Exit 0 with @XB1 SUMMARY: 7\/7 pass@ when every check passes; exit 1
-- otherwise. On pre-XB-1 exporter sources the @+#-at-TYPE-r@ case exports
-- with the @\"lifted\"@ placeholder and the probe fails.
module Main (main) where

import Data.Word (Word64)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import GHC.Builtin.PrimOps (PrimOp (..))
import GHC.Builtin.Types (manyDataConTy, runtimeRepTy)
import GHC.Builtin.Types.Prim (intPrimTy, realWorldStatePrimTy)
import GHC.Core.Type (mkTYPEapp, mkTyVarTy)
import GHC.Core.TyCo.Rep (Type, mkVisFunTy)
import GHC.Stg.Syntax
import GHC.Types.CostCentre (dontCareCCS)
import GHC.Types.Id (mkLocalId)
import GHC.Types.Name (mkInternalName)
import GHC.Types.Name.Occurrence (mkTyVarOcc, mkVarOcc)
import GHC.Types.SrcLoc (noSrcSpan)
import GHC.Types.Unique (mkUnique)
import GHC.Types.Var (mkTyVar)
import GHC.Types.Var.Set (emptyDVarSet)
import GHC.Unit.Module (mkModule, mkModuleName)
import GHC.Unit.Types (stringToUnit)

import GhcJvm.Frontend.Export (ExportInput (..), exportModule)
import GhcJvm.Frontend.Json (J (..))

refusal :: String
refusal = "representation not known: operation result"

-- | One synthetic module: @top = \args -> pop args :: resTy@.
caseInput :: String -> PrimOp -> [(String, Type)] -> Type -> ExportInput
caseInput topName pop args resTy =
  let u n = mkUnique 'x' (n :: Word64)
      mkId n occ ty = mkLocalId (mkInternalName (u n) occ noSrcSpan) manyDataConTy ty
      argIds = zipWith (\n (s, t) -> mkId n (mkVarOcc s) t) [10 ..] args
      topTy = foldr (mkVisFunTy manyDataConTy) resTy (map snd args)
      topId = mkId 2 (mkVarOcc topName) topTy
      body = StgOpApp (StgPrimOp pop) (map StgVarArg argIds) resTy
      rhs = StgRhsClosure emptyDVarSet dontCareCCS ReEntrant argIds body resTy
  in ExportInput
      { eiModule = mkModule (stringToUnit "xb1-probe") (mkModuleName "Xb1Probe")
      , eiOpt = "-O0"
      , eiOptFlags = []
      , eiGhcVersion = "9.14"
      , eiFrontendVersion = "xb1-probe"
      , eiTyCons = []
      , eiBinds = [StgTopLifted (StgNonRec topId rhs)]
      }

-- | Every @result_reps@ array of every @op@ node, in document order.
opReps :: J -> [[String]]
opReps = go
  where
    go (JObj kvs)
      | Just (JStr "op") <- lookup "e" kvs =
          [ [ s | JStr s <- rs ]
          | JArr rs <- [r | ("result_reps", r) <- kvs]
          ]
      | otherwise = concatMap (go . snd) kvs
    go (JArr xs) = concatMap go xs
    go _ = []

data Expect
  = ExpectRefusal
  | ExpectReps [String]

check :: String -> ExportInput -> Expect -> IO Bool
check label input expect = do
  let bad why = do
        hPutStrLn stderr ("XB1 " ++ label ++ ": FAIL " ++ why)
        pure False
      good why = do
        putStrLn ("XB1 " ++ label ++ ": PASS " ++ why)
        pure True
  case (exportModule input, expect) of
    (Left [msg], ExpectRefusal)
      | msg == refusal -> good ("refused: " ++ msg)
      | otherwise -> bad ("wrong refusal: " ++ show msg)
    (Left msgs, ExpectRefusal) -> bad ("wrong refusal list: " ++ show msgs)
    (Right doc, ExpectReps want) -> case opReps doc of
      [have]
        | have == want -> good ("result_reps=" ++ show have)
        | otherwise -> bad ("result_reps=" ++ show have ++ ", want " ++ show want)
      have -> bad ("op lanes: " ++ show have)
    (Right doc, ExpectRefusal) ->
      bad ("exported, want refusal: " ++ show (opReps doc))
    (Left msgs, ExpectReps want) ->
      bad ("refused " ++ show msgs ++ ", want " ++ show want)

main :: IO ()
main = do
  let mkN n occ = mkInternalName (mkUnique 'x' n) occ noSrcSpan
      rVar = mkTyVar (mkN 1 (mkTyVarOcc "r")) runtimeRepTy
      repPoly = mkTyVarTy (mkTyVar (mkN 3 (mkTyVarOcc "b")) (mkTYPEapp (mkTyVarTy rVar)))
      x = ("x", intPrimTy)
      y = ("y", intPrimTy)
      s = ("s", realWorldStatePrimTy)
  results <-
    sequence
      [ check "non-raise-unknown-refused" (caseInput "neg" IntAddOp [x, y] repPoly) ExpectRefusal
      , check "raise-kept" (caseInput "cRaise" RaiseOp [x] repPoly) (ExpectReps ["lifted"])
      , check "raiseIO-kept" (caseInput "cRaiseIO" RaiseIOOp [x, s] repPoly) (ExpectReps ["lifted"])
      , check "raiseUnderflow-kept" (caseInput "cUnderflow" RaiseUnderflowOp [x] repPoly) (ExpectReps ["lifted"])
      , check "raiseOverflow-kept" (caseInput "cOverflow" RaiseOverflowOp [x] repPoly) (ExpectReps ["lifted"])
      , check "raiseDivZero-kept" (caseInput "cDivZero" RaiseDivZeroOp [x] repPoly) (ExpectReps ["lifted"])
      , check "non-raise-concrete-kept" (caseInput "cAdd" IntAddOp [x, y] intPrimTy) (ExpectReps ["int"])
      ]
  let passed = length (filter id results)
      total = length results
  putStrLn ("XB1 SUMMARY: " ++ show passed ++ "/" ++ show total ++ " pass")
  if passed /= total then exitFailure else pure ()
