-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused source-shape and emitted-method checks for scalar FMA lowering.
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import ModuleFpFmaLower
import ModuleRequest

main :: IO ()
main = do
  checkFloat
  checkDouble
  refusalChecks
  putStrLn "ModuleFpFmaLowerCheck: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

data Fixture = Fixture AstDoc ModuleRequest RefBodyAlt

fixture :: String -> String -> Fixture
fixture modul op = Fixture doc request alt
  where
    rep = if op == "fmaddFloat#" then "float" else "double"
    entry = LM.Identity "binding" "test-unit" modul "workerFma" "v" (Just 17) Nothing
    full ident = AstIdent BindingEntity (Just "test-unit") (Just modul) "v" ident Nothing (Just 17)
    local name ordinal = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)
    formals =
      [ AstBinder (local "lhs" 0) [AstRep rep] Nothing
      , AstBinder (local "factor" 1) [AstRep rep] Nothing
      , AstBinder (local "addend" 2) [AstRep rep] Nothing
      ]
    args = map (AstVar . binderIdent) formals
    rhs = AstClosure "reentrant" "current" [] formals
      (AstOp (PrimOp op) args [AstRep rep] Nothing) (Just [AstRep rep]) Nothing
    doc = AstDoc "2.2-draft" "test-unit" modul []
      [AstBindGroup False [AstBind (AstBinder (full "workerFma") [AstRep "lifted"] Nothing) rhs]]
      [] [] []
    alt = RefBodyAlt entry 7 Function 3 7 [] [] (replicate 3 rep) [rep]
    binding = ModuleBinding entry LM.KindFunction (Just 7) (Just 3)
      (Just (replicate 3 rep)) (Just [rep]) Nothing Nothing [] Nothing
      (Just (BodyInfo "b7.info" (replicate 3 rep) [] Nothing))
    request = ModuleRequest "test-unit" modul (replicate 64 'a') (replicate 64 'b')
      [entry] Nothing [] [] [] [] [] [binding] [entry] [] [] [alt]

checkFloat :: IO ()
checkFloat = case fixture "Worker" "fmaddFloat#" of
  Fixture doc req alt -> do
    assert "Float# source shape accepts a non-Main module and generated worker name"
      (fpFmaShape doc (rbaIdent alt))
    case lowerFpFmaMethod doc req alt of
      Left err -> ioError (userError ("Float# lowering refused: " ++ err))
      Right method -> do
        assert "Float# entry info is W3/R0" (fmInfos method == [MethodInfo 7 Function "b7" 3 3 0 0 0 False])
        assert "Float# owner follows source module" (fmOwner method == "hs/test-unit/Worker")
        assert "Float# output remains zero-extended raw bits in W0"
          (drop (length (fmCode method) - 6) (fmCode method)
            == [FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0,
                FArrayStoreLong, FLdcInt 0, FIReturn])
        assert "Float# uses one fused Java operation and the raw-bit lane"
          (count (FInvokeStatic "java.lang.Math" "fma" "(FFF)F") (fmCode method) == 1
            && FFMul `notElem` fmCode method && FFAdd `notElem` fmCode method
            && FInvokeStatic "java.lang.Float" "floatToRawIntBits" "(F)I" `elem` fmCode method
            && map (\slot -> count (FLoadWord slot) (fmCode method)) [2,4,6] == [1,1,1]
            && count (FInvokeStatic "java.lang.Float" "intBitsToFloat" "(I)F") (fmCode method) == 3)

checkDouble :: IO ()
checkDouble = case fixture "Numeric.Worker" "fmaddDouble#" of
  Fixture doc req alt -> case lowerFpFmaMethod doc req alt of
    Left err -> ioError (userError ("Double# lowering refused: " ++ err))
    Right method -> do
      assert "Double# owner follows non-Main source module"
        (fmOwner method == "hs/test-unit/Numeric/Worker")
      assert "Double# uses exact fused primitive and raw-long path"
        (count (FInvokeStatic "java.lang.Math" "fma" "(DDD)D") (fmCode method) == 1
          && FDMul `notElem` fmCode method && FDAdd `notElem` fmCode method
          && FInvokeStatic "java.lang.Double" "longBitsToDouble" "(J)D" `elem` fmCode method
          && FInvokeStatic "java.lang.Double" "doubleToRawLongBits" "(D)J" `elem` fmCode method
          && map (\slot -> count (FLoadWord slot) (fmCode method)) [2,4,6] == [1,1,1]
          && count (FInvokeStatic "java.lang.Double" "longBitsToDouble" "(J)D") (fmCode method) == 3)

refusalChecks :: IO ()
refusalChecks = case fixture "Worker" "fmaddFloat#" of
  Fixture doc req alt -> do
    assert "wrong full entry identity refuses"
      (not (fpFmaShape doc (LM.Identity "binding" "test-unit" "Worker" "other" "v" (Just 17) Nothing)))
    assert "wrong global result representation refuses" (isLeft (lowerFpFmaMethod doc req
      (alt { rbaResultReps = ["double"] })))
    assert "placement disagreement refuses" (isLeft (lowerFpFmaMethod doc
      (req { mrBindings = map (\binding -> binding { mbLabel = Just 8 }) (mrBindings req) }) alt))
    let altered = replaceBody doc (AstOp (PrimOp "fmaddFloat#")
          [AstVar (localArg 1), AstVar (localArg 0), AstVar (localArg 2)] [AstRep "float"] Nothing)
    assert "reordered source operands refuse" (not (fpFmaShape altered (rbaIdent alt)))
    let duplicateSource = doc { astItems = astItems doc ++ astItems doc }
    assert "duplicate full source binding identity refuses" (not (fpFmaShape duplicateSource (rbaIdent alt)))
  where
    localArg ordinal = AstIdent BindingEntity Nothing Nothing "v"
      (["lhs", "factor", "addend"] !! ordinal) Nothing (Just (fromIntegral ordinal))

replaceBody :: AstDoc -> AstExpr -> AstDoc
replaceBody doc body = doc
  { astItems = map replaceItem (astItems doc) }
  where
    replaceItem (AstBindGroup recursive [AstBind binder rhs@AstClosure{}]) =
      AstBindGroup recursive [AstBind binder (rhs { closureBody = body })]
    replaceItem item = item

count :: Eq a => a -> [a] -> Int
count target = length . filter (== target)
