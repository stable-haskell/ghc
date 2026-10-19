-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Separate Goal0029 raw FP bitcast source family, using v1.1 LONG traffic.
-- All bits, including NaN payload/sign/signaling bits, are copied exactly.
-- No floating materialization, arithmetic, conversion or Java call occurs.
-- ADR0028's addition source envelope and fixed FP operations stay unchanged.
--
-- Prerequisites: the SAME bounded, fully validated original typed document,
-- jvm64 profile, caller-established hashes and compiler-recorded MethodSpec.
-- Hashes are assertions, not semantic or fresh-source proofs. Original
-- NOINLINE fixture capture/unique selection/native/JAR qualification is owed.
module FpBitcast (projectFpBitcastPlan) where

import Control.Monad (unless)
import Jstg.Ast
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV11)
import PlanModel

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

-- A complete bounded scan also sees strings and later duplicate candidates.
-- Never accept an early prefix or disambiguate a full identity by short name.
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

-- Original op alone fixes both distinct representations and the word width.
-- No caller-supplied width/rep reinterpretation or source-op rewrite exists.
castRow :: String -> Maybe (String, String, Maybe Integer)
castRow name = lookup name
  [("castFloatToWord32#", ("float", "word32", Just 4294967295))
  ,("castWord32ToFloat#", ("word32", "float", Just 4294967295))
  ,("castDoubleToWord64#", ("double", "word64", Nothing))
  ,("castWord64ToDouble#", ("word64", "double", Nothing))]

projectFpBitcastPlan
  :: WantedWorker -> MethodSpec -> String -> String -> AstDoc -> Either String Plan
projectFpBitcastPlan wanted method docHash sourceHash doc = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  admission <- emitAdmissionV11 worker docHash sourceHash
  unless (wwNs wanted == "v") (Left "wanted namespace must be v")
  unless (astVersion doc == "2.2-draft" && astUnit doc == wwUnit wanted
      && astModule doc == wwModule wanted) (Left "document identity/version differs")
  unless (msBankX method == 0 && msBankY method == 1) (Left "banks must be exactly X0/Y1")
  unless (canonicalMethod (msName method)) (Left "method must be canonical b<label>")
  (top, rhs) <- selectWorker wanted doc
  valueIdentity True (binderIdent top)
  unless (binderReps top == [AstRep "lifted"] && binderExported top /= Nothing)
    (Left "top binder must be lifted with an exported field")
  mask <- case rhs of
    AstClosure "reentrant" ccs [] [formal] expression (Just result) Nothing
      | ccs `elem` ["current", "dont-care"] -> case expression of
          AstOp (PrimOp name) [AstVar ident] bodyReps Nothing -> do
            (inputRep, outputRep, widthMask) <- maybe (Left "not an original raw FP bitcast") Right (castRow name)
            valueIdentity False (binderIdent formal)
            valueIdentity False ident
            unless (binderReps formal == [AstRep inputRep] && binderExported formal == Nothing
                && result == [AstRep outputRep] && bodyReps == [AstRep outputRep]
                && ident == binderIdent formal) (Left "bitcast formal/result/full identity differs")
            Right widthMask
          _ -> Left "body must be one original raw bitcast on its exact formal VAR"
    _ -> Left "expected a closed nonprofiling reentrant unary closure without dead_end"
  let copy = case mask of
        Just bits -> [OLLoad 2, OLdcLong bits, OLAnd, OLStore 4]
        Nothing -> [OLLoad 2, OLStore 4]
      code = [OLabel "entry" [0, 1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2]
        ++ copy
        ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]
      plan = Plan worker (MethodRef (msOwner method) (msName method)) docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] code admission
  validatePlan plan
  Right plan
