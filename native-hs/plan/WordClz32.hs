-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Original clz32# only, using the existing v1.4 typed Float/LONG ops.
-- The Float normalization is a semantic construction within the frozen
-- plan envelope; it makes no performance claim. The result is the full Word.
-- Caller owes the same bounded, fully validated original typed document,
-- jvm64 profile, exact source/hash, and compiler-recorded method/bank inputs.
-- Hashes assert provenance, not capture or source validity. No new IR or ABI.
-- Actual Haskell, capture, native, and JAR qualification remains UNRUN.
module WordClz32 (projectWordClz32Plan) where

import Control.Monad (unless)
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV14)
import PlanModel

-- Note [B3 Plan Word Arith Perf]
-- Batch 135 linearizes the Ast-typed Word#/Word64# kernel projector: the
-- closed control tag matches with direct equality instead of an @`elem`@
-- filter. Emission is already a single literal fragment.
-- Outputs and refusal verdicts are byte-identical.

boundedName :: String -> Bool
boundedName [] = False
boundedName value = length (take 1048577 value) <= 1048576

ordinal :: Maybe Integer -> Bool
ordinal Nothing = True
ordinal (Just n) = n >= 0 && n <= 2147483647

valueIdentity :: Bool -> AstIdent -> Either String ()
valueIdentity top ident = do
  unless (identEntity ident == BindingEntity && identNamespace ident == "v"
      && identParent ident == Nothing && boundedName (identName ident)
      && ordinal (identOrdinal ident)) (Left "invalid complete value identity")
  if top
    then case (identUnit ident, identModule ident) of
      (Just unit, Just modul) | boundedName unit && boundedName modul -> Right ()
      _ -> Left "top identity must be fully qualified"
    else unless (identUnit ident == Nothing && identModule ident == Nothing
        && identOrdinal ident /= Nothing) (Left "formal must be an ordinal-bearing local")

-- Scan the complete bounded top list, including strings, before selecting.
-- Do not accept a prefix, erase an ordinal, or hide an ambiguous short key.
selectWorker :: WantedWorker -> AstDoc -> Either String (AstBinder, AstRhs)
selectWorker wanted doc = do
  (_, found) <- items 65537 Nothing (astItems doc)
  maybe (Left "wanted worker is absent") Right found
  where
    matches binder = let ident = binderIdent binder in
      identUnit ident == Just (wwUnit wanted) && identModule ident == Just (wwModule wanted)
      && identName ident == wwName wanted && identNamespace ident == wwNs wanted
    add found binder rhs
      | not (matches binder) = Right found
      | otherwise = case (found, rhs) of
          (Nothing, Just body) -> Right (Just (binder, body))
          (Nothing, Nothing) -> Left "wanted worker is a string"
          _ -> Left "wanted qualified worker is ambiguous"
    items :: Int -> Maybe (AstBinder, AstRhs) -> [AstItem]
      -> Either String (Int, Maybe (AstBinder, AstRhs))
    items fuel found [] = Right (fuel, found)
    items fuel found (item : rest)
      | fuel <= 0 = Left "typed selection bound exceeded"
      | otherwise = do
          (remaining, selected) <- case item of
            AstString binder _ -> do
              chosen <- add found binder Nothing
              Right (fuel - 1, chosen)
            AstBindGroup recursive binds -> do
              case (recursive, binds) of
                (_, []) -> Left "empty top binding group"
                (False, [_]) -> Right ()
                (False, _) -> Left "nonrecursive group must be a singleton"
                (True, _) -> Right ()
              bindings (fuel - 1) found binds
          items remaining selected rest
    bindings :: Int -> Maybe (AstBinder, AstRhs) -> [AstBind]
      -> Either String (Int, Maybe (AstBinder, AstRhs))
    bindings fuel found [] = Right (fuel, found)
    bindings fuel found (AstBind binder rhs : rest)
      | fuel <= 0 = Left "typed selection bound exceeded"
      | otherwise = do
          chosen <- add found binder (Just rhs)
          bindings (fuel - 1) chosen rest

canonicalMethod :: String -> Bool
canonicalMethod ('b' : digits) = not (null digits)
  && length (take 11 digits) <= 10 && all (\c -> c >= '0' && c <= '9') digits
  && (digits == "0" || take 1 digits /= "0")
  && (length digits < 10 || digits <= "2147483647")
canonicalMethod _ = False

projectWordClz32Plan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectWordClz32Plan wanted method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  admission <- emitAdmissionV14 worker docHash sourceHash
  unless (wwNs wanted == "v") (Left "wanted namespace must be v")
  unless (astVersion doc == "2.2-draft" && astUnit doc == wwUnit wanted
      && astModule doc == wwModule wanted) (Left "document identity/version differs")
  unless (msBankX method == 0 && msBankY method == 1) (Left "banks must be exactly X0/Y1")
  unless (msOwner method == "hs/" ++ wwUnit wanted ++ "/"
      ++ map (\c -> if c == '.' then '/' else c) (wwModule wanted))
    (Left "method owner differs from exact worker unit/module law")
  unless (canonicalMethod (msName method)) (Left "method must be canonical b<label>")
  (top, rhs) <- selectWorker wanted doc
  valueIdentity True (binderIdent top)
  unless (binderReps top == [AstRep "lifted"] && binderExported top /= Nothing)
    (Left "top binder must be lifted with an exported field")
  (formal, body) <- case rhs of
    AstClosure "reentrant" ccs [] [argument] expression (Just [AstRep "word"]) Nothing
      | ccs == "current" || ccs == "dont-care" -> do
          valueIdentity False (binderIdent argument)
          unless (binderReps argument == [AstRep "word"] && binderExported argument == Nothing)
            (Left "formal representation/export differs")
          Right (binderIdent argument, expression)
    _ -> Left "expected a closed nonprofiling reentrant unary Word closure without dead_end"
  case body of
    AstOp (PrimOp "clz32#") [AstVar ident] [AstRep "word"] Nothing -> do
      valueIdentity False ident
      unless (ident == formal) (Left "clz32 complete formal differs")
      Right ()
    _ -> Left "body must be one original direct clz32# count of its formal"
  -- First select a nonzero 16-bit half when possible. For u in 1..65535,
  -- floatBits(0x3f800000+u) is exactly 1+u*2^-23; subtracting 1.0f is
  -- exact and exposes exponent 104+floor(log2 u). Thus 119-e is the upper
  -- half's leading-zero count, and 135-e is 16 plus the lower half's count.
  -- If both halves are zero, e=0 and 135 is clamped to the defined count32.
  let code =
        [ OLabel "entry" [0, 1], OALoad 1, OGetField, OLdcInt 0, OLALoad
        , OLdcLong 4294967295, OLAnd, OLStore 2
        , OLLoad 2, OLdcInt 16, OLUShr, OLdcLong 0, OLCmp, OIfeq "low"
        , OLLoad 2, OLdcInt 16, OLUShr, OLStore 2, OLdcLong 119, OLStore 6
        , OGoto "normalize"
        , OLabel "low" [0, 1, 2]
        , OLLoad 2, OLdcLong 65535, OLAnd, OLStore 2
        , OLdcLong 135, OLStore 6
        , OLabel "normalize" [0, 1, 2, 6]
        , OLLoad 2, OLdcLong 1065353216, OLAdd, OLStore 2
        , OLLoad 2, OL2I, OIntBitsToFloat
        , OLdcInt (-1082130432), OIntBitsToFloat, OFAdd, OFloatToRawIntBits
        , OI2L, OLdcLong 4294967295, OLAnd, OLStore 4
        , OLLoad 6, OLLoad 4, OLdcInt 23, OLUShr, OLSub, OLStore 4
        , OLLoad 4, OLdcLong 32, OLCmp, OIflt "done", OLdcLong 32, OLStore 4
        , OLabel "done" [0, 1, 2, 4, 6]
        , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        code admission
  validatePlan plan
  Right plan
