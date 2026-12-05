-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Separate direct Word byte-swap source family, existing v1.2 LONG ops.
-- The original op fixes Word/Word64 representations and byte width.
-- Narrow rows choose zero upper result bits, matching the existing JVM
-- emitter. GHC defines only their low16/32 bits; NEW fixture observers mask
-- those bits before stdout. Full-word native equality is NOT claimed there.
-- Caller owes the SAME bounded fully validated original typed document,
-- jvm64 profile, original hash bindings and compiler-recorded method/banks.
-- Hashes assert provenance, not correct lowering or fresh source capture.
-- No Java call, dynamic shift, new opcode, carrier or ABI is introduced.
-- Actual original fixture capture and native/JAR qualification remain owed.
module WordByteSwap (projectWordByteSwapPlan, assemble) where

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

-- The original primop fixes both width and source representation.
row :: String -> Either String (Integer, String)
row "byteSwap#" = Right (64, "word")
row "byteSwap64#" = Right (64, "word64")
row "byteSwap16#" = Right (16, "word")
row "byteSwap32#" = Right (32, "word")
row _ = Left "unsupported original byte-swap operation"

-- Each term is five explicit ops; OR immediately after every later term.
-- The left mask selects a source byte before shifting. A right-shifted
-- term masks the DESTINATION byte. All counts are fixed 8/24/40/56.
byteTerms :: Integer -> [Op] -> [Op]
byteTerms width rest = foldr (\i acc -> term i (if i == 0 then acc else OLOr : acc)) rest [0 .. div width 8 - 1]
  where
    term i cont =
      let source = 8 * i
          target = width - 8 - source
          delta = target - source
      in if delta > 0
        then OLLoad 2 : OLdcLong (255 * 2 ^ source) : OLAnd : OLdcInt delta : OLShl : cont
        else OLLoad 2 : OLdcInt (-delta) : OLUShr : OLdcLong (255 * 2 ^ target) : OLAnd : cont

projectWordByteSwapPlan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectWordByteSwapPlan wanted method docHash sourceHash doc = do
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
  (rep, formal, body) <- case rhs of
    AstClosure "reentrant" ccs [] [argument] expression (Just [AstRep rep]) Nothing
      | (ccs == "current" || ccs == "dont-care") && (rep == "word" || rep == "word64") -> do
          valueIdentity False (binderIdent argument)
          unless (binderReps argument == [AstRep rep] && binderExported argument == Nothing)
            (Left "formal representation/export differs")
          Right (rep, binderIdent argument, expression)
    _ -> Left "expected a closed nonprofiling reentrant unary Word closure without dead_end"
  width <- case body of
    AstOp (PrimOp name) [AstVar ident] [AstRep result] Nothing -> do
      (bits, expected) <- row name
      valueIdentity False ident
      unless (ident == formal && rep == expected && result == expected)
        (Left "byte-swap complete formal/result/representation differs")
      Right bits
    _ -> Left "body must be one original direct byte swap of its formal"
  let code = assemble
        [ [OLabel "entry" [0, 1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2]
        , byteTerms width [OLStore 4]
        , [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]
        ]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] code admission
  validatePlan plan
  Right plan
