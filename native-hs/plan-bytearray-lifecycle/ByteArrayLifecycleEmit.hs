-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native FinishedOp emission for the pinned-lifecycle family, plus the
-- source-proved let-no-escape fingerprint tail.
--
-- Caller prerequisites: the chain levels come from
-- 'ByteArrayLifecycleChain.classifyLifecycleChain' (per-primop signature,
-- full constructor/state-token identities and alternative layout already
-- proved) and the tail input is the recognized 'FingerprintJoinBlocked'
-- join RHS. This module proves the tail shape and spells exact
-- 'FinishedMethod'/'FinishedOp' operations reusing the existing carrier;
-- it invents no new IR, ABI, carrier version, runtime behavior, quota
-- semantics or normalizer. The mechanical Java writer replays the returned
-- ops; heap/fence triples stay blocked until Root admits the writer
-- extension named in 'ByteArrayLifecycleChain.chainHeapCalls'.
--
-- Word semantics reuse existing native fragments only: @word8ToWord#@ is
-- the @word8@-to-@word@ zero-extension (@FLdcLong 255@/@FLAnd@, the
-- 'SizedWordCast' mask-255 contract); @word2Int#@ is identity bits (no
-- ops). Integer @+#@/@*#@ reuse the existing long add/mul operations
-- (@FLAdd@/@FLMul@, the 'FinishedBodyAdapter' @OLAdd@/@OLMul@ mapping).
-- Allocation names the charged guest-accounting wrapper
-- @AllocationCharge.newAlignedPinnedByteArrayCharged@ (Fiber is the
-- implicit slot-1 receiver; the wrapper allocates THEN debits once after
-- success); @touch#@ names the RTS fence helper @Thunk.touch@. No
-- uncharged allocation, no omitted fence, no new quota.
module ByteArrayLifecycleEmit
  ( emitWordOps
  , emitHeapOp
  , emissionOps
  , FingerprintStep (..)
  , maxFingerprintLevels
  , classifyFingerprintTail
  , fingerprintTerminalOp
  ) where

import ByteArrayLifecycleChain (HeapCall (..), LevelEmission (..), WordFragment (..))
import FinishedMethod (FinishedOp (..))
import Jstg.Ast

-- | Longest linear fingerprint tail admitted. The retained join carries 37
-- levels; the bound is slack for that shape while refusing absurd inputs
-- with a named diagnostic instead of looping.
maxFingerprintLevels :: Int
maxFingerprintLevels = 64

-- | Exact 'FinishedOp' fragment for one proved word operation.
emitWordOps :: WordFragment -> [FinishedOp]
emitWordOps wf = case wfMask wf of
  Just 255 -> [FLdcLong 255, FLAnd]
  Just _ -> []
  Nothing -> []

-- | Exact helper call for one proved heap/fence triple. The single
-- 'FInvokeStatic' names the closed allowlist entry; operand loads, locals
-- and frame budgets ride the existing mechanical consumer path.
emitHeapOp :: HeapCall -> FinishedOp
emitHeapOp hc = FInvokeStatic (hcOwner hc) (hcName hc) (hcDesc hc)

-- | Exact 'FinishedOp' fragment for one proved level emission. Word levels
-- replay existing word ops only; heap/fence levels name their exact triple
-- and stay blocked until Root admits the writer extension.
emissionOps :: LevelEmission -> [FinishedOp]
emissionOps (EmitWordFragment wf) = emitWordOps wf
emissionOps (EmitHeapCall hc) = [emitHeapOp hc]
emissionOps EmitKeepAlive = []

-- | One proved fingerprint-tail level: the primop with its argument shapes
-- (replayed downstream, never interpreted here), result reps and case
-- binder. Only the closed integer/word set admits.
data FingerprintStep = FingerprintStep
  { fpPrim :: String
  , fpArgs :: [AstArg]
  , fpReps :: [String]
  , fpBinder :: AstBinder
  } deriving (Eq, Show)

-- | Admitted fingerprint primops in first-appearance order.
admittedFingerprintPrimops :: [String]
admittedFingerprintPrimops = ["*#", "word8ToWord#", "word2Int#", "+#"]

-- | Peel the join-RHS linear tail: single-alternative @default@ primop
-- cases whose value rides the case binder, ending in the terminal @+#@
-- operation. Proves per-level result reps, @PrimAlt@ layout, @DefaultAlt@
-- with no binders, and case-binder agreement. The terminal is never
-- classified beyond the proved @+#@ operation shape.
classifyFingerprintTail :: AstExpr -> Either String ([FingerprintStep], AstExpr)
classifyFingerprintTail = go 1
  where
    go :: Int -> AstExpr -> Either String ([FingerprintStep], AstExpr)
    go depth expr
      | depth > maxFingerprintLevels + 1 =
          Left "fingerprint tail exceeds 64 linear levels"
      | otherwise = case expr of
          AstCase scrut caseBinder (PrimAlt rep) [AstAlt DefaultAlt [] rhs] -> do
            (name, args, reps) <- tailScrutinee depth scrut
            unlessEq depth name (map repSpelling reps) [repSpelling rep]
              "result disagrees with the admitted fingerprint signature"
            unlessEq depth name (map repSpelling (binderReps caseBinder)) [repSpelling rep]
              "case binder disagrees with the admitted fingerprint signature"
            checkTailRow depth name args reps
            (rest, terminal) <- go (depth + 1) rhs
            Right (FingerprintStep name args (map repSpelling reps) caseBinder : rest, terminal)
          AstCase _ _ _ _ ->
            Left ("fingerprint tail level " ++ show depth ++ " is not a single-default primop case")
          _ | depth == 1 -> Left "fingerprint tail is not a primop case chain"
            | otherwise -> Right ([], expr)

    tailScrutinee :: Int -> AstExpr -> Either String (String, [AstArg], [AstRep])
    tailScrutinee depth scrut = case scrut of
      AstOp (PrimOp name) args reps _
        | name `elem` admittedFingerprintPrimops -> Right (name, args, reps)
        | otherwise ->
            Left ("fingerprint tail level " ++ show depth
              ++ " uses a primop outside the admitted fingerprint set: " ++ name)
      AstOp _ _ _ _ ->
        Left ("fingerprint tail level " ++ show depth
          ++ " scrutinee is a primcall or foreign operation")
      _ ->
        Left ("fingerprint tail level " ++ show depth ++ " scrutinee is not a primop")

    checkTailRow :: Int -> String -> [AstArg] -> [AstRep] -> Either String ()
    checkTailRow depth name args reps = case name of
      "*#" -> checkArity depth name 2 args >> checkReps depth name ["int"] reps >> checkVarsOrIntLit depth name args
      "+#" -> checkArity depth name 2 args >> checkReps depth name ["int"] reps >> checkVarsOrIntLit depth name args
      "word8ToWord#" -> checkArity depth name 1 args >> checkReps depth name ["word"] reps >> checkVar depth name args
      "word2Int#" -> checkArity depth name 1 args >> checkReps depth name ["int"] reps >> checkVar depth name args
      _ -> Left ("fingerprint tail level " ++ show depth ++ " unexpected primop: " ++ name)

    checkArity :: Int -> String -> Int -> [AstArg] -> Either String ()
    checkArity depth name want args =
      if length args == want then Right ()
      else Left ("fingerprint tail level " ++ show depth ++ " primop " ++ name
        ++ " expects " ++ show want ++ " arguments, found " ++ show (length args))

    checkReps :: Int -> String -> [String] -> [AstRep] -> Either String ()
    checkReps depth name want reps =
      if map repSpelling reps == want then Right ()
      else Left ("fingerprint tail level " ++ show depth ++ " primop " ++ name
        ++ " result disagrees with the admitted fingerprint signature")

    checkVar :: Int -> String -> [AstArg] -> Either String ()
    checkVar _ _ [AstVar _] = Right ()
    checkVar depth name _ =
      Left ("fingerprint tail level " ++ show depth ++ " primop " ++ name
        ++ " operand disagrees with the admitted fingerprint signature")

    checkVarsOrIntLit :: Int -> String -> [AstArg] -> Either String ()
    checkVarsOrIntLit depth name args =
      if all isVarOrIntLit args then Right ()
      else Left ("fingerprint tail level " ++ show depth ++ " primop " ++ name
        ++ " operand disagrees with the admitted fingerprint signature")
      where
        isVarOrIntLit (AstVar _) = True
        isVarOrIntLit (AstLitArg (NumberLiteral typ _)) = typ == "int"
        isVarOrIntLit _ = False

    unlessEq :: Int -> String -> [String] -> [String] -> String -> Either String ()
    unlessEq depth name got want why =
      if got == want then Right ()
      else Left ("fingerprint tail level " ++ show depth ++ " primop " ++ name ++ " " ++ why)

-- | Prove the fingerprint terminal is the closing @+#@ operation over two
-- operands with an @int@ result. Returns its name, arguments and result
-- reps for the mechanical consumer. Never synthesizes a literal.
fingerprintTerminalOp :: AstExpr -> Either String (String, [AstArg], [String])
fingerprintTerminalOp (AstOp (PrimOp "+#") args reps _) =
  if length args == 2 && map repSpelling reps == ["int"] then Right ("+#", args, ["int"])
  else Left "fingerprint terminal is not the admitted +# operation shape"
fingerprintTerminalOp _ = Left "fingerprint terminal is not the admitted +# operation shape"
