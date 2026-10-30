-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source contract for the pinned-lifecycle state-threaded primop case chain.
--
-- Caller prerequisites: the pinned JSTG document has passed canonical JSON,
-- schema/header/semantic validation and input resource bounds. This is a
-- worker-shape gate over the decoded typed document, not another document
-- validator. Nothing here executes, lowers, or emits a program.
--
-- Admitted shape: a LINEAR chain of single-alternative primop @case@s, one
-- per level, where each alternative right-hand side is the next level (or
-- the terminal expression). Every scrutinee is a direct @PrimOp@ whose name
-- is in 'admittedChainPrimops' -- the exact twelve primops the retained
-- @PinnedLifecycle.entry@ worker threads, nothing else. Each alternative
-- constructor is an unboxed-tuple datum (@MkSolo#@, which binds the value
-- alongside the erased state, or @(##)@, which binds state only) or the
-- @default@ of a pure value level. Any other alternative, any
-- multi-alternative case, any primcall\/foreign scrutinee, or any primop
-- outside the admitted set refuses with the offending level named.
--
-- Deliberately NOT decided here (single source of truth stays downstream):
-- per-primop arity and representation signatures (replayed by the existing
-- 'ModuleProduce' value\/result-rep machinery and the Java @Primops@ specs),
-- binder well-formedness and scope threading (replayed by the existing
-- case-binder\/alternative-binder scope extension), VOID erasure of the
-- @void#@ state token (the existing erased external), and emission itself
-- (the existing @ByteArrayFamily@ and sibling Java emitters already implement
-- every admitted primop except @word8ToWord#@, which is reported as a
-- dependency, not invented here). No generic unchecked primitive dispatch:
-- the admitted set is closed and every refusal names its level.
--
-- Integration seam (Root-owned; this module is only called, never wired,
-- from here): @ModuleProduce.extractSkeleton@ first tries
-- 'classifyLifecycleChain'. On success it replays each level through the
-- existing per-scrutinee checks and scope extension in order and segments the
-- returned terminal through the existing @headParts@; on family refusal it
-- keeps the existing behavior (including the @nested case is outside the
-- producer scope@ refusal) unchanged. The retained program's @let-no-escape@
-- fingerprint join is returned as the terminal, never admitted: it is the
-- named milestone-2 boundary.
module ByteArrayLifecycleChain
  ( admittedChainPrimops
  , ChainAlt (..)
  , ChainLevel (..)
  , classifyLifecycleChain
  , lifecycleChainShape
  ) where

import Jstg.Ast

-- | Longest linear chain admitted. The retained worker threads 46 levels;
-- the bound is slack for that shape while refusing absurd inputs with a
-- named diagnostic instead of looping. Decoded documents are already
-- resource-bounded upstream, so this is a shape bound, not a validator.
maxChainLevels :: Int
maxChainLevels = 128

-- | The closed admitted primop set: exactly the twelve primops threaded by
-- the retained @PinnedLifecycle.entry@ chain, in first-appearance order.
-- Anything else -- including the fingerprint arithmetic inside the
-- @let-no-escape@ terminal -- refuses at its level.
admittedChainPrimops :: [String]
admittedChainPrimops =
  [ "newAlignedPinnedByteArray#"
  , "writeWord8Array#"
  , "copyMutableByteArray#"
  , "unsafeFreezeByteArray#"
  , "readWord8Array#"
  , "copyByteArray#"
  , "resizeMutableByteArray#"
  , "getSizeofMutableByteArray#"
  , "touch#"
  , "indexWord8Array#"
  , "word8ToWord#"
  , "word2Int#"
  ]

-- | The alternative kind of one chain level: @MkSolo#@ binds the produced
-- value (state is VOID-erased), @(##)@ binds state only, and @default@
-- carries a pure value level through its case binder.
data ChainAlt = AltSolo | AltUnit | AltDefault
  deriving (Eq, Show)

-- | One admitted chain level: the scrutinee primop with its arguments and
-- result representation spellings (replayed downstream, never interpreted
-- here), the alternative kind, the level's case binder (whose spells are
-- the downstream use-site check and scope entry, exactly as in the existing
-- single-level path), and the alternative binders (scoped downstream by the
-- existing machinery).
data ChainLevel = ChainLevel
  { clPrim :: String
  , clArgs :: [AstArg]
  , clResultReps :: [String]
  , clAlt :: ChainAlt
  , clCaseBinder :: AstBinder
  , clBinders :: [AstBinder]
  } deriving (Eq, Show)

-- | Source-only shape predicate over one worker body.
lifecycleChainShape :: AstExpr -> Bool
lifecycleChainShape body = case classifyLifecycleChain body of
  Right (levels, _) -> not (null levels)
  Left _ -> False

-- | Peel a linear single-alternative primop case chain. Returns the levels
-- in source order plus the terminal expression (the first non-case,
-- replayed downstream through the existing straight-line checks). The
-- terminal is never classified: a @let-no-escape@ fingerprint join comes
-- back as the terminal and stays a downstream decision.
classifyLifecycleChain :: AstExpr -> Either String ([ChainLevel], AstExpr)
classifyLifecycleChain = go 1
  where
    go :: Int -> AstExpr -> Either String ([ChainLevel], AstExpr)
    go depth expr
      | depth > maxChainLevels =
          Left "lifecycle chain exceeds 128 linear levels"
      | otherwise = case expr of
          AstCase scrut caseBinder _ [AstAlt con binders rhs] -> do
            (name, args, reps) <- chainScrutinee depth scrut
            alt <- chainAlt depth con
            (rest, terminal) <- go (depth + 1) rhs
            Right (ChainLevel name args (map repSpelling reps) alt caseBinder binders : rest, terminal)
          AstCase _ _ _ _ ->
            Left ("lifecycle chain level " ++ show depth ++ " is not a single-alternative case")
          _ | depth == 1 -> Left "lifecycle body is not a primop case chain"
            | otherwise -> Right ([], expr)

    chainScrutinee :: Int -> AstExpr -> Either String (String, [AstArg], [AstRep])
    chainScrutinee depth scrut = case scrut of
      AstOp (PrimOp name) args reps _
        | name `elem` admittedChainPrimops -> Right (name, args, reps)
        | otherwise ->
            Left ("lifecycle chain level " ++ show depth
              ++ " uses a primop outside the admitted set: " ++ name)
      AstOp _ _ _ _ ->
        Left ("lifecycle chain level " ++ show depth
          ++ " scrutinee is a primcall or foreign operation")
      _ ->
        Left ("lifecycle chain level " ++ show depth ++ " scrutinee is not a primop")

    chainAlt :: Int -> AstAltCon -> Either String ChainAlt
    chainAlt depth con = case con of
      DataAlt ident
        | identName ident == "MkSolo#" -> Right AltSolo
        | identName ident == "(##)" -> Right AltUnit
        | otherwise ->
            Left ("lifecycle chain level " ++ show depth
              ++ " alternative names an unadmitted constructor: " ++ identName ident)
      DefaultAlt -> Right AltDefault
      LitAlt _ ->
        Left ("lifecycle chain level " ++ show depth ++ " alternative is a literal")
