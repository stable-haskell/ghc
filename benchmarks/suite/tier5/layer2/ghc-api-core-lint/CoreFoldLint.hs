{-# LANGUAGE BangPatterns #-}
-- SPDX-License-Identifier: Apache-2.0
-- Total Core fold and structural lint for the Tier 5 ghc-api-core-lint
-- family. Every function is total (no partial functions): violations are
-- returned as plain strings, never thrown. The fold counts binders,
-- per-constructor expression nodes and case alternatives, and tracks the
-- maximum nesting depth, so the driver can fail closed on an empty or
-- degenerate Core pipeline stage while folding a deterministic digest.
module CoreFoldLint
  ( CoreStats (..)
  , emptyStats
  , foldBinds
  , lintStats
  ) where

import GHC.Core (Alt (..), Bind (..), CoreBind, CoreBndr, CoreExpr, Expr (..))

-- | Structural summary of one module's (or a whole corpus's) Core.
data CoreStats = CoreStats
  { stBinds :: !Int
  , stNodes :: !Int
  , stApps :: !Int
  , stLams :: !Int
  , stLets :: !Int
  , stCases :: !Int
  , stCasts :: !Int
  , stTicks :: !Int
  , stAlts :: !Int
  , stDepth :: !Int
  } deriving (Eq, Show)

-- | Neutral element for corpus accumulation.
emptyStats :: CoreStats
emptyStats = CoreStats 0 0 0 0 0 0 0 0 0 0

-- | Fold a whole module's top-level binds into the accumulator.
foldBinds :: [CoreBind] -> CoreStats
foldBinds = foldl (foldBindAt 0) emptyStats

foldBindAt :: Int -> CoreStats -> CoreBind -> CoreStats
foldBindAt d s (NonRec _ e) = go d (s {stBinds = stBinds s + 1}) e
foldBindAt d s (Rec pairs) = foldl step (s {stBinds = stBinds s + length pairs}) pairs
  where
    step :: CoreStats -> (a, CoreExpr) -> CoreStats
    step a (_, e) = go d a e

-- | Single-pass fold over one expression at the given nesting depth.
go :: Int -> CoreStats -> CoreExpr -> CoreStats
go d s e = case e of
  Var _ -> node s d
  Lit _ -> node s d
  Type _ -> node s d
  Coercion _ -> node s d
  App f a -> go (d + 1) (go (d + 1) (node (s {stApps = stApps s + 1}) d) f) a
  Lam _ b -> go (d + 1) (node (s {stLams = stLams s + 1}) d) b
  Let b rhs -> go (d + 1) (node (foldBindAt (d + 1) s b) d) rhs
  Case scrut _ _ alts ->
    go (d + 1) (foldl goAlt (node (s {stCases = stCases s + 1, stAlts = stAlts s + length alts}) d) alts) scrut
    where
      goAlt :: CoreStats -> Alt CoreBndr -> CoreStats
      goAlt a (Alt _ _ r) = go (d + 1) a r
  Cast x _ -> go (d + 1) (node (s {stCasts = stCasts s + 1}) d) x
  Tick _ x -> go (d + 1) (node (s {stTicks = stTicks s + 1}) d) x

-- | Count one node and widen the maximum depth.
node :: CoreStats -> Int -> CoreStats
node s d = s {stNodes = stNodes s + 1, stDepth = max (stDepth s) d}

-- | Structural lint over a corpus summary. The empty list means clean;
-- every entry describes a degenerate pipeline stage (no binds, no
-- expression nodes, or no nesting), which can only arise from a broken
-- parse/typecheck/desugar stage, never from valid generated modules.
lintStats :: CoreStats -> [String]
lintStats s =
  ["no top-level Core binds" | stBinds s <= 0]
    ++ ["no Core expression nodes" | stNodes s <= 0]
    ++ ["degenerate Core depth" | stDepth s <= 0]
