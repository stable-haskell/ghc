-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source identity traversal shared by family lowerings and placement.
-- Kept below the lowerings so layout proofs can depend on each other
-- without a module cycle. Traversal order and exclusions are unchanged.
module ModuleGlobalRefs (caseGlobalRefs) where

import qualified Data.Set as Set
import qualified LinkMetadata as LM
import Jstg.Ast
import ModuleRefTailLower (voidPrimIdentity)

-- Note [B3 Plan Fp Mod Perf]
-- Batch 135 replaces the quadratic list idioms on the Float / Double /
-- Fp / Char / Sized / Module lowering path with single-pass builders
-- and @O(N log N)@ ordered-container probes, with byte-identical
-- output:
--
-- * 'hasNoDupKeys' \/ 'Set.size' probes replace @length (nub ..)@
--   duplicate scans (one 'Set.fromList' build, no @O(N^2)@ tail).
-- * 'ordNub' \/ 'ordNubOn' replace 'nub' with order-preserving
--   first-occurrence dedup over a 'Set' (@O(N log N)@, exact 'nub'
--   output for every input); 'ordNubIdent' and 'LM.identityKey'
--   cover key types ('AstIdent', 'LM.Identity') that carry no 'Ord'
--   instance.
-- * Multi-spine @(++)@ code assembly is fused into a single
--   'concat' traversal (one pass, no left-nested append spine), and
--   recursive reference walks accumulate through difference lists.
-- * Growing membership probes ('elem' over scopes, tables, word
--   lanes) and linear 'elemIndex' slot lookups ride prebuilt
--   'Set' \/ 'Map' indexes; only fixed-vocabulary probes (reps,
--   call constructors, object keys) keep constant 'elem'.
-- Callers in this slice share this note
-- (See Note [B3 Plan Fp Mod Perf]) instead of restating it.

-- | Keyed order-preserving dedup, exact 'nub' output for a key that
-- is injective on the element equality
-- (See Note [B3 Plan Fp Mod Perf]).
ordNubOn :: Ord b => (a -> b) -> [a] -> [a]
ordNubOn keyOf = go Set.empty
  where
    go _ [] = []
    go seen (x : xs) =
      let k = keyOf x
      in if k `Set.member` seen
        then go seen xs
        else x : go (Set.insert k seen) xs

bindingKey :: AstIdent -> Maybe LM.Identity
bindingKey (AstIdent BindingEntity (Just u) (Just m) "v" n p o)
  | not (null u), not (null m), not (null n)
  , maybe True (\x -> x >= 0 && x <= 2147483647) o =
      Just (LM.Identity "binding" u m n "v" (fmap fromInteger o) p)
bindingKey _ = Nothing

bodyOf :: AstRhs -> AstExpr
bodyOf AstClosure{closureBody = e} = e
bodyOf _ = AstLit NullAddrLiteral

caseGlobalRefs :: AstExpr -> [LM.Identity]
caseGlobalRefs e = ordNubOn LM.identityKey (collect e [])
  where
    -- | Single-pass difference-list walk: each node's own references
    -- are emitted once, in the exact order the old per-node @(++)@
    -- spine produced (See Note [B3 Plan Fp Mod Perf]).
    collect :: AstExpr -> [LM.Identity] -> [LM.Identity]
    collect (AstApp f as) acc = nodeKeys (f : [a | AstVar a <- as]) True ++ acc
    collect (AstCon _ as _) acc = nodeKeys [v | AstVar v <- as] False ++ acc
    collect (AstOp _ args _ _) acc = nodeKeys [v | AstVar v <- args] True ++ acc
    collect (AstCase s _ _ as) acc =
      collect s (foldr (\(AstAlt _ _ r) rest -> collect r rest) acc as)
    collect (AstLet False bindings body) acc =
      foldr conRef (foldr closureRef (collect body acc) bindings) bindings
      where
        conRef (AstBind _ (AstConRhs _ con args _)) rest =
          collect (AstCon con args []) rest
        conRef _ rest = rest
        closureRef (AstBind _ rhs@AstClosure{}) rest = collect (bodyOf rhs) rest
        closureRef _ rest = rest
    collect (AstLetNoEscape False bindings body) acc =
      foldr closureRef (collect body acc) bindings
      where
        closureRef (AstBind _ rhs@AstClosure{}) rest = collect (bodyOf rhs) rest
        closureRef _ rest = rest
    collect _ acc = acc
    nodeKeys :: [AstIdent] -> Bool -> [LM.Identity]
    nodeKeys vs skipVoid =
      [k | v <- vs, not skipVoid || v /= voidPrimIdentity, Just k <- [bindingKey v]]

