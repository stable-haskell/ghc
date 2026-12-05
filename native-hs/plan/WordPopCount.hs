-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Separate original Word population-count source family, existing v1.2.
-- All five rows return a FULLY defined Word count; narrow inputs alone mask.
-- popCnt64# has word64 input and word output, never a same-rep shortcut.
-- Caller owes the SAME bounded fully validated original typed document,
-- jvm64 profile, original hash bindings and compiler-recorded method/banks.
-- Hashes assert provenance, not source correctness or fresh capture.
-- Source2c2ebfa8 primops963-972 and rts/prim/popcnt.c define low-width counts.
-- Actual original capture and native/JAR qualification remain BET/UNRUN.
module WordPopCount (projectWordPopCountPlan, assemble) where

import Control.Monad (unless)
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV12)
import PlanModel

-- Note [B3 Plan Word Arith Perf]
-- Batch 135 linearizes the Ast-typed Word#/Word64# kernel projectors with
-- single-pass builders: emission fragments combine with 'assemble' (each
-- element consed once, left-to-right) instead of per-node @(++)@,
-- multi-stage lowering folds in one pass, and closed control tags match
-- with direct equality instead of @`elem`@ filters.
-- Outputs and refusal verdicts are byte-identical.
-- | Single-pass fragment assembly: each element is consed once,
-- left-to-right, with no repeated @(++)@ left-spine copy
-- (See Note [B3 Plan Word Arith Perf]).
assemble :: [[Op]] -> [Op]
assemble frags = foldr (\frag rest -> foldr (:) rest frag) [] frags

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

data Lane = Pop8 | Pop16 | Pop32 | Pop64 | PopWord

originalLane :: String -> Either String Lane
originalLane "popCnt8#" = Right Pop8
originalLane "popCnt16#" = Right Pop16
originalLane "popCnt32#" = Right Pop32
originalLane "popCnt64#" = Right Pop64
originalLane "popCnt#" = Right PopWord
originalLane _ = Left "only original popCnt8#/16#/32#/64#/# are admitted"

inputRep :: Lane -> AstRep
inputRep Pop64 = AstRep "word64"
inputRep _ = AstRep "word"

-- Narrow input masks precede the first store, not the result observer.
inputMask :: Lane -> [Op]
inputMask Pop8 = [OLdcLong 255,OLAnd]
inputMask Pop16 = [OLdcLong 65535,OLAnd]
inputMask Pop32 = [OLdcLong 4294967295,OLAnd]
inputMask _ = []

-- Fixed SWAR tree: left x/term first in all three stages. Multiplication
-- MUST wrap modulo2^64, exactly the physical JVM lmul semantics. No call or
-- hidden macro; shifts are immediately preceded by literal1/2/4/56 counts.
popCountCode :: [Op]
popCountCode = assemble
  [ [OLLoad 2,OLLoad 2,OLdcInt 1,OLUShr,OLdcLong 6148914691236517205,OLAnd,OLSub,OLStore 2]
  , [OLLoad 2,OLdcLong 3689348814741910323,OLAnd,OLLoad 2,OLdcInt 2,OLUShr,
     OLdcLong 3689348814741910323,OLAnd,OLAdd,OLStore 2]
  , [OLLoad 2,OLLoad 2,OLdcInt 4,OLUShr,OLAdd,OLdcLong 1085102592571150095,OLAnd,OLStore 2]
  , [OLLoad 2,OLdcLong 72340172838076673,OLMul,OLdcInt 56,OLUShr,OLStore 4]
  ]

projectWordPopCountPlan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectWordPopCountPlan wanted method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  admission <- emitAdmissionV12 worker docHash sourceHash
  unless (wwNs wanted == "v") (Left "wanted namespace must be v")
  unless (astVersion doc == "2.2-draft" && astUnit doc == wwUnit wanted
      && astModule doc == wwModule wanted) (Left "document identity/version differs")
  unless (msBankX method == 0 && msBankY method == 1) (Left "banks must be exactly X0/Y1")
  unless (canonicalMethod (msName method)) (Left "method must be canonical b<label>")
  (top, rhs) <- selectWorker wanted doc
  valueIdentity True (binderIdent top)
  unless (binderReps top == [AstRep "lifted"] && binderExported top /= Nothing)
    (Left "top binder must be lifted with an exported field")
  (argument, body) <- case rhs of
    AstClosure "reentrant" ccs [] [formal] expression (Just [AstRep "word"]) Nothing
      | ccs == "current" || ccs == "dont-care" -> do
          valueIdentity False (binderIdent formal)
          unless (binderExported formal == Nothing) (Left "formal has an exported field")
          Right (formal, expression)
    _ -> Left "expected a closed nonprofiling reentrant unary Word-result closure without dead_end"
  lane <- case body of
    AstOp (PrimOp name) [AstVar ident] [AstRep "word"] Nothing -> do
      selected <- originalLane name
      valueIdentity False ident
      unless (ident == binderIdent argument) (Left "popcount complete formal differs")
      unless (binderReps argument == [inputRep selected]) (Left "operation-derived input representation differs")
      Right selected
    _ -> Left "body must be one original direct population count of its formal"
  let code = assemble
        [ [OLabel "entry" [0,1],OALoad 1,OGetField,OLdcInt 0,OLALoad]
        , inputMask lane
        , [OLStore 2]
        , popCountCode
        , [OALoad 1,OGetField,OLdcInt 0,OLLoad 4,OLAStore,OLdcInt 2,OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong,SlotDecl 4 2 TyLong] code admission
  validatePlan plan
  Right plan
