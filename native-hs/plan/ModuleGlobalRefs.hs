-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source identity traversal shared by family lowerings and placement.
-- Kept below the lowerings so layout proofs can depend on each other
-- without a module cycle. Traversal order and exclusions are unchanged.
module ModuleGlobalRefs (caseGlobalRefs) where

import Data.List (nub)
import qualified LinkMetadata as LM
import Jstg.Ast
import ModuleRefTailLower (voidPrimIdentity)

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
caseGlobalRefs e = nub $ case e of
  AstApp f as -> [k | v <- f : [a | AstVar a <- as], v /= voidPrimIdentity, Just k <- [bindingKey v]]
  AstCon _ as _ -> [k | AstVar v <- as, Just k <- [bindingKey v]]
  AstOp _ args _ _ -> [k | AstVar v <- args, v /= voidPrimIdentity, Just k <- [bindingKey v]]
  AstCase s _ _ as -> caseGlobalRefs s ++ concat [caseGlobalRefs r | AstAlt _ _ r <- as]
  AstLet False bindings body -> concat [caseGlobalRefs (AstCon con args []) | AstBind _ (AstConRhs _ con args _) <- bindings]
    ++ concat [caseGlobalRefs (bodyOf rhs) | AstBind _ rhs@AstClosure{} <- bindings]
    ++ caseGlobalRefs body
  AstLetNoEscape False bindings body -> concat [caseGlobalRefs (bodyOf rhs) | AstBind _ rhs@AstClosure{} <- bindings]
    ++ caseGlobalRefs body
  _ -> []

