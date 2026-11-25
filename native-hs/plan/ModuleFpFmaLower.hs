-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound lowering for the eight scalar fused multiply-add/subtract primops.
--
-- The frontend carries Float#/Double# arguments as raw machine words in the
-- Fiber word bank. This helper preserves those bits through local loads and
-- uses only the fixed JDK bit conversions plus the matching Math.fma overload.
-- It recognizes one direct, closed, reentrant three-formal source function;
-- it does not dispatch on generated binding names or extend PlanModel. After
-- writing W0 it returns Abi.RETURN (2), letting Dispatcher resume the
-- explicit caller continuation from Fiber.topInfo; CONTINUE would run the
-- stale Fiber.next entry again.
module ModuleFpFmaLower
  ( FpFmaShape (..)
  , fpFmaShape
  , lowerFpFmaMethod
  ) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (FinishedMethod)
  , FinishedOp (..)
  , InfoKind (Function)
  , MethodInfo (MethodInfo)
  )
import Jstg.Ast
  ( AstArg (AstVar)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstDoc (..)
  , AstExpr (AstOp)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstOperation (PrimOp)
  , AstRep (AstRep)
  , AstRhs (AstClosure)
  , Entity (BindingEntity)
  , astItems
  , binderIdent
  , binderReps
  )
import ModuleRequest
  ( ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  , BodyInfo (..)
  )

data FpFmaShape = FpFmaShape
  { ffsEntry :: LM.Identity
  , ffsRep :: String
  , ffsPrimop :: String
  , ffsFormals :: [AstIdent]
  } deriving (Eq, Show)

-- | Recognize a source closure by its full inventory identity. Generated
-- names have no role in selecting or validating this lane.
fpFmaShape :: AstDoc -> LM.Identity -> Bool
fpFmaShape doc wanted = either (const False) (const True) (sourceShape doc wanted)

sourceShape :: AstDoc -> LM.Identity -> Either String FpFmaShape
sourceShape doc wanted = do
  unless (LM.identEntity wanted == "binding" && LM.identUnit wanted == astUnit doc
      && LM.identModule wanted == astModule doc && LM.identNs wanted == "v"
      && not (null (LM.identName wanted)))
    (Left "FMA entry identity is outside the source module inventory")
  (binder, rhs) <- case
      [(recursive, b, r) | AstBindGroup recursive binds <- astItems doc, AstBind b r <- binds
        , bindingIdentity (binderIdent b) == Just wanted] of
    [(False, b, r)] -> Right (b, r)
    [] -> Left "FMA entry is missing from the source document"
    [_] -> Left "FMA source entry belongs to a recursive binding group"
    _ -> Left "FMA entry is not unique in the source document"
  case rhs of
    AstClosure "reentrant" _ [] formals body (Just [AstRep resultRep]) Nothing -> do
      unless (binderReps binder == [AstRep "lifted"])
        (Left "FMA source entry is not a lifted function closure")
      (primop, expectedRep) <- case body of
        AstOp (PrimOp name) args [AstRep rep] Nothing -> do
          expected <- case name of
            "fmaddFloat#" -> Right "float"
            "fmsubFloat#" -> Right "float"
            "fnmaddFloat#" -> Right "float"
            "fnmsubFloat#" -> Right "float"
            "fmaddDouble#" -> Right "double"
            "fmsubDouble#" -> Right "double"
            "fnmaddDouble#" -> Right "double"
            "fnmsubDouble#" -> Right "double"
            _ -> Left "source body is not a supported scalar FMA primop"
          unless (rep == expected && length args == 3)
            (Left "FMA source operation result or arity disagrees with its primitive")
          actuals <- mapM asVariable args
          let formalIds = map binderIdent formals
          unless (actuals == formalIds)
            (Left "FMA source operation does not use its three formals in order")
          Right (name, expected)
        AstOp{} -> Left "FMA source body is not the exact direct primop shape"
        _ -> Left "FMA source body is not a direct primop"
      unless (resultRep == expectedRep && length formals == 3
          && all ((== [AstRep expectedRep]) . binderReps) formals)
        (Left "FMA source closure does not have three matching FP-word formals")
      let ids = map binderIdent formals
      unless (all validLocal ids && distinct ids)
        (Left "FMA source formals are not three distinct local identities")
      Right (FpFmaShape wanted expectedRep primop ids)
    AstClosure{} -> Left "FMA source entry is not a closed reentrant closure"
    _ -> Left "FMA source entry is not a closure"
  where
    asVariable (AstVar ident) = Right ident
    asVariable _ = Left "FMA source operands must be variables"

-- | Re-derive the exact source closure and all request placement metadata,
-- then emit its complete W3-to-W0 method. The collection owns global label
-- allocation; this helper checks that the supplied row and alternative agree.
lowerFpFmaMethod :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerFpFmaMethod doc req alt = do
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left "FMA request module differs from its source document")
  unless (not (null (mrDocHash req)) && not (null (mrSrcHash req)))
    (Left "FMA request lacks source and document hashes")
  unless (count (rbaIdent alt) (mrInventory req) == 1
      && count (rbaIdent alt) (mrBlockEntries req) == 1
      && count alt (mrBodyAlts req) == 1)
    (Left "FMA source entry is not placed by the request inventory")
  shape <- sourceShape doc (rbaIdent alt)
  unless (rbaLabel alt >= 0 && rbaLabel alt <= 2147483647
      && rbaInfoIndex alt == fromInteger (rbaLabel alt))
    (Left "FMA source label and info index disagree")
  unless (rbaKind alt == Function && rbaArity alt == 3
      && rbaArgSpells alt == replicate 3 (ffsRep shape)
      && rbaResultReps alt == [ffsRep shape]
      && null (rbaRefs alt) && null (rbaCaptures alt))
    (Left "FMA body alternative disagrees with the source closure contract")
  row <- case [binding | binding <- mrBindings req, mbId binding == ffsEntry shape] of
    [binding] -> Right binding
    [] -> Left "FMA request has no binding placement row"
    _ -> Left "FMA request has duplicate binding placement rows"
  checkPlacement shape alt row
  let rep = ffsRep shape
      label = fromInteger (rbaLabel alt)
      info = MethodInfo label Function ("b" ++ show label) 3 3 0 0 0 False
      code = [FLabel ("b" ++ show label)] ++ inputLoads
        ++ fmaOps rep (ffsPrimop shape) ++ [FStoreWord 2] ++ outputStore ++ [FLdcInt 2, FIReturn]
  Right (FinishedMethod
    (ffsEntry shape)
    ("hs/" ++ astUnit doc ++ "/" ++ map moduleSlash (astModule doc))
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 8 [info] code)
  where
    inputLoads = concat
      [ [FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt i
        , FArrayLoadLong, FStoreWord (2 + 2 * i)]
      | i <- [0..2]
      ]
    outputStore =
      [ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0
      , FLoadWord 2
      , FArrayStoreLong
      ]
    checkPlacement shape_ alt_ row = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just 3 && mbArgReps row == Just (replicate 3 (ffsRep shape_))
          && mbResultReps row == Just [ffsRep shape_]
          && null (mbRefs row) && mbBody row == Nothing)
        (Left "FMA binding placement disagrees with source or body alternative")
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == replicate 3 (ffsRep shape_)
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left "FMA body metadata disagrees with its word-formal source closure")
        Nothing -> Left "FMA binding placement lacks body metadata"

fmaOps :: String -> String -> [FinishedOp]
fmaOps rep primop = concatMap (toggleSign rep) (signSlots primop)
  ++ if rep == "float"
    then concatMap floatArg [2,4,6]
      ++ [ FInvokeStatic "java.lang.Math" "fma" "(FFF)F"
         , FInvokeStatic "java.lang.Float" "floatToRawIntBits" "(F)I"
         , FI2L, FLdcLong 4294967295, FLAnd
         ]
    else concatMap doubleArg [2,4,6]
      ++ [ FInvokeStatic "java.lang.Math" "fma" "(DDD)D"
         , FInvokeStatic "java.lang.Double" "doubleToRawLongBits" "(D)J"
         ]

-- GHC defines fmsub as x*y-z, fnmadd as -x*y+z, and fnmsub as -x*y-z.
-- Negating raw input signs before bit-casting is exact and adds no rounding.
signSlots :: String -> [Int]
signSlots "fmaddFloat#" = []
signSlots "fmaddDouble#" = []
signSlots "fmsubFloat#" = [6]
signSlots "fmsubDouble#" = [6]
signSlots "fnmaddFloat#" = [2]
signSlots "fnmaddDouble#" = [2]
signSlots "fnmsubFloat#" = [2,6]
signSlots "fnmsubDouble#" = [2,6]
signSlots _ = []

toggleSign :: String -> Int -> [FinishedOp]
toggleSign rep slot =
  [ FLoadWord slot
  , FLdcLong (if rep == "float" then 0x80000000 else -9223372036854775808)
  , FLXor
  , FStoreWord slot
  ]

floatArg :: Int -> [FinishedOp]
floatArg slot =
  [ FLoadWord slot, FL2I
  , FInvokeStatic "java.lang.Float" "intBitsToFloat" "(I)F"
  ]

doubleArg :: Int -> [FinishedOp]
doubleArg slot =
  [ FLoadWord slot
  , FInvokeStatic "java.lang.Double" "longBitsToDouble" "(J)D"
  ]

bindingIdentity :: AstIdent -> Maybe LM.Identity
bindingIdentity (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal)
  | not (null unit) && not (null modul) && not (null name)
  , maybe True (\n -> 0 <= n && n <= 2147483647) ordinal =
      Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
bindingIdentity _ = Nothing

validLocal :: AstIdent -> Bool
validLocal (AstIdent BindingEntity Nothing Nothing "v" name _ ordinal) =
  not (null name) && maybe True (\n -> n >= 0 && n <= 2147483647) ordinal
validLocal _ = False

distinct :: Eq a => [a] -> Bool
distinct [] = True
distinct (x:xs) = x `notElem` xs && distinct xs

count :: Eq a => a -> [a] -> Int
count target = length . filter (== target)

moduleSlash :: Char -> Char
moduleSlash '.' = '/'
moduleSlash c = c
