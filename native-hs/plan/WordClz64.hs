-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Original clz64# only, using existing v1.4 LONG/Double operations.
-- The normalization is a semantic construction within the frozen plan
-- envelope; it makes no performance claim. Result is the full Word.
-- Actual Haskell, capture, native, and JAR qualification remains UNRUN.
module WordClz64 (projectWordClz64Plan) where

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

-- Scan every bounded top item, including strings, before selecting. Preserve
-- complete identities and reject ambiguity instead of accepting a prefix.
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

projectWordClz64Plan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectWordClz64Plan wanted method docHash sourceHash doc = do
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
          unless (binderReps argument == [AstRep "word64"] && binderExported argument == Nothing)
            (Left "formal representation/export differs")
          Right (binderIdent argument, expression)
    _ -> Left "expected a closed nonprofiling reentrant unary Word64-to-Word closure without dead_end"
  case body of
    AstOp (PrimOp "clz64#") [AstVar ident] [AstRep "word"] Nothing -> do
      valueIdentity False ident
      unless (ident == formal) (Left "clz64 complete formal differs")
      Right ()
    _ -> Left "body must be one original direct clz64# count of its formal"
  -- Select the high 12 bits when nonzero, otherwise the low 52 bits. For
  -- payload p in 1..2^52-1, the raw Double for 1+p*2^-52 is exact, and
  -- subtracting 1.0 is exact by Sterbenz's lemma. Its exponent is
  -- 971+floor(log2 p). Bases 982 (high12) and 1034 (low52) therefore give
  -- the exact 64-bit leading-zero count. Zero yields exponent 0 and clamps
  -- to 64. All output bits are defined; input is not masked or narrowed.
  let code =
        [ OLabel "entry" [0, 1], OALoad 1, OGetField, OLdcInt 0, OLALoad
        , OLStore 2
        , OLLoad 2, OLdcInt 52, OLUShr, OLStore 6
        , OLLoad 6, OLdcLong 0, OLCmp, OIfeq "low"
        , OLdcLong 982, OLStore 4, OGoto "normalize"
        , OLabel "low" [0, 1, 2, 6]
        , OLLoad 2, OLdcLong 4503599627370495, OLAnd, OLStore 6
        , OLdcLong 1034, OLStore 4
        , OLabel "normalize" [0, 1, 2, 4, 6]
        , OLLoad 6, OLdcLong 4607182418800017408, OLAdd, OLongBitsToDouble
        , OLdcLong (-4616189618054758400), OLongBitsToDouble, ODAdd
        , ODoubleToRawLongBits, OLdcInt 52, OLUShr, OLStore 6
        , OLLoad 4, OLLoad 6, OLSub, OLStore 4
        , OLLoad 4, OLdcLong 64, OLCmp, OIflt "done", OLdcLong 64, OLStore 4
        , OLabel "done" [0, 1, 2, 4, 6]
        , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        code admission
  validatePlan plan
  Right plan
