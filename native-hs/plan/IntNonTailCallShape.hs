-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-shape recognition only. This does not define a native frame,
-- replay protocol, target method layout, or PlanModel operation. A consumer
-- must separately check the final target as Function / arity 1 / word 1 /
-- reference 0 before relying on this source match.
module IntNonTailCallShape
  ( IntNonTailCallFacts (..)
  , matchIntNonTailCallShape
  , isReentrantCcs
  ) where

import Control.Monad (unless)
import Jstg.Ast
import PlanAdmission (WantedWorker (..))

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
isReentrantCcs :: String -> Bool
isReentrantCcs "current" = True
isReentrantCcs "dont-care" = True
isReentrantCcs _ = False

-- | Exact identities retained from the selected source shape. In particular,
-- worker names are never guessed from emitted bN method labels.
data IntNonTailCallFacts = IntNonTailCallFacts
  { callerIdentity :: AstIdent
  , callerFirstFormal :: AstIdent
  , callerCallFormal :: AstIdent
  , calleeIdentity :: AstIdent
  , calleeFormal :: AstIdent
  , continuationResult :: AstIdent
  } deriving (Eq, Show)

boundedName :: String -> Bool
boundedName [] = False
boundedName value = length (take 1048577 value) <= 1048576

localIdentity :: AstIdent -> Either String ()
localIdentity ident = do
  unless (identEntity ident == BindingEntity && identUnit ident == Nothing
      && identModule ident == Nothing && identNamespace ident == "v"
      && boundedName (identName ident) && identParent ident == Nothing)
    (Left "expected a bounded binding local identity")
  case identOrdinal ident of
    Just ordinal | ordinal >= 0 && ordinal <= 2147483647 -> Right ()
    _ -> Left "local identity needs a bounded canonical ordinal"

globalIdentity :: AstDoc -> AstIdent -> Either String ()
globalIdentity doc ident =
  unless (identEntity ident == BindingEntity
      && identUnit ident == Just (astUnit doc)
      && identModule ident == Just (astModule doc)
      && identNamespace ident == "v" && boundedName (identName ident)
      && identParent ident == Nothing && identOrdinal ident == Nothing)
    (Left "expected this document's complete top-level value identity")

expectedGlobal :: WantedWorker -> AstIdent
expectedGlobal wanted = AstIdent BindingEntity (Just (wwUnit wanted))
  (Just (wwModule wanted)) (wwNs wanted) (wwName wanted) Nothing Nothing

type Selected = (AstBinder, AstRhs)

-- Scan every bounded top-level item and binding. A string, duplicate, or
-- grouped/recursive match is a refusal rather than a first-match selection.
selectTop :: AstIdent -> AstDoc -> Either String Selected
selectTop wanted doc = do
  found <- items 65537 Nothing (astItems doc)
  maybe (Left "complete top-level identity is absent") Right found
  where
    consider :: Maybe Selected -> AstBinder -> AstRhs -> Either String (Maybe Selected)
    consider found binder rhs
      | binderIdent binder /= wanted = Right found
      | otherwise = case found of
          Nothing -> Right (Just (binder, rhs))
          Just _ -> Left "complete top-level identity is ambiguous"

    items :: Int -> Maybe Selected -> [AstItem] -> Either String (Maybe Selected)
    items _ found [] = Right found
    items fuel _ _ | fuel <= 0 = Left "top-level binding scan bound exceeded"
    items fuel found (item : rest) = case item of
      AstString binder _ -> do
        selected <- if binderIdent binder == wanted
          then Left "selected top-level identity is a string"
          else Right found
        items (fuel - 1) selected rest
      AstBindGroup recursive binds -> do
        let containsWanted = any (\(AstBind binder _) -> binderIdent binder == wanted) binds
        unless (not containsWanted || (not recursive && length binds == 1))
          (Left "selected worker must be a nonrecursive singleton binding")
        (remaining, selected) <- bindings (fuel - 1) found binds
        items remaining selected rest

    bindings :: Int -> Maybe Selected -> [AstBind] -> Either String (Int, Maybe Selected)
    bindings fuel found [] = Right (fuel, found)
    bindings fuel _ _ | fuel <= 0 = Left "top-level binding scan bound exceeded"
    bindings fuel found (AstBind binder rhs : rest)
      | binderIdent binder /= wanted = bindings (fuel - 1) found rest
      | otherwise = do
          selected <- consider found binder rhs
          bindings (fuel - 1) selected rest

matchIntNonTailCallShape :: WantedWorker -> AstDoc -> Either String IntNonTailCallFacts
matchIntNonTailCallShape wanted doc = do
  unless (wwNs wanted == "v" && boundedName (wwUnit wanted)
      && boundedName (wwModule wanted) && boundedName (wwName wanted))
    (Left "wanted caller identity is outside the bounded value namespace")
  unless (astVersion doc == "2.2-draft" && astUnit doc == wwUnit wanted
      && astModule doc == wwModule wanted)
    (Left "document version or complete module identity differs")
  let callerID = expectedGlobal wanted
  globalIdentity doc callerID
  (callerBinder, callerRhs) <- selectTop callerID doc
  unless (binderReps callerBinder == [AstRep "lifted"]
      && binderExported callerBinder == Just True)
    (Left "caller top binder must be an exported lifted value")
  (firstFormal, callFormal, resultLocal, calledID) <- case callerRhs of
    AstClosure "reentrant" ccs [] [firstArg, callArg] body
        (Just [AstRep "int"]) Nothing
      | isReentrantCcs ccs -> do
          firstID <- formal firstArg
          callID <- formal callArg
          unless (firstID /= callID) (Left "caller formals must have distinct full local identities")
          (resultID, calleeID) <- case body of
            AstCase (AstApp target [AstVar actual]) resultBinder
                (PrimAlt (AstRep "int"))
                [AstAlt DefaultAlt [] continuation] -> do
              resultID <- localBinder resultBinder
              unless (actual == callID) (Left "callee argument must be the second caller formal")
              unless (resultID /= firstID && resultID /= callID)
                (Left "case result local must differ from both caller formals")
              unless (resultBinder /= firstArg && resultBinder /= callArg)
                (Left "case result binder differs from caller formals")
              case continuation of
                AstOp (PrimOp "+#") [AstVar left, AstVar right]
                    [AstRep "int"] Nothing -> do
                  unless (left == firstID && right == resultID)
                    (Left "continuation must add first formal then case result")
                  Right ()
                _ -> Left "continuation must be one direct Int# addition"
              Right (resultID, target)
            _ -> Left "caller must case on one direct unary call with a DEFAULT alternative"
          Right (firstID, callID, resultID, calleeID)
    _ -> Left "caller must be a closed reentrant two-Int# to Int# closure"
  globalIdentity doc calledID
  unless (calledID /= callerID) (Left "non-tail callee identity must differ from caller")
  (calleeBinder, calleeRhs) <- selectTop calledID doc
  unless (binderReps calleeBinder == [AstRep "lifted"]
      && binderExported calleeBinder == Just True)
    (Left "callee top binder must be an exported lifted value")
  calleeArgument <- case calleeRhs of
    AstClosure "reentrant" ccs [] [argument] body (Just [AstRep "int"]) Nothing
      | isReentrantCcs ccs -> do
          argumentID <- formal argument
          case body of
            AstOp (PrimOp "+#") [AstVar used, AstLitArg (NumberLiteral "int" "1")]
                [AstRep "int"] Nothing ->
              unless (used == argumentID)
                (Left "callee body must add its formal to canonical Int# one")
            _ -> Left "callee must return one direct formal-plus-one Int# operation"
          Right argumentID
    _ -> Left "callee must be a closed reentrant unary Int# to Int# closure"
  Right IntNonTailCallFacts
    { callerIdentity = callerID
    , callerFirstFormal = firstFormal
    , callerCallFormal = callFormal
    , calleeIdentity = calledID
    , calleeFormal = calleeArgument
    , continuationResult = resultLocal
    }
  where
    formal = localBinder

    localBinder binder = do
      let ident = binderIdent binder
      unless (binderReps binder == [AstRep "int"] && binderExported binder == Nothing)
        (Left "local binder must have exactly local Int# representation and no export")
      localIdentity ident
      Right ident
