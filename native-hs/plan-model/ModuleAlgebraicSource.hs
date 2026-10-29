-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Shared source probes; no label assignment or method emission.
module ModuleAlgebraicSource
 ( algebraicFunctionShape, algebraicTreeMainShape, algebraicTreeMainRefs ) where
import qualified LinkMetadata as LM
import Jstg.Ast (AstDoc)
import ModuleAlgebraicBranchContext (deriveAlgebraicFunctionContext)
import ModuleAlgebraicTreePlan

algebraicFunctionShape :: AstDoc -> LM.Identity -> Bool
algebraicFunctionShape doc owner=either (const False) (const True) (deriveAlgebraicFunctionContext doc owner)
algebraicTreeMainShape :: AstDoc -> LM.Identity -> Bool
algebraicTreeMainShape doc owner=either (const False) (const True) (mainPlan doc owner)
algebraicTreeMainRefs :: AstDoc -> LM.Identity -> Either String [LM.Identity]
algebraicTreeMainRefs doc owner=do
 plan<-mainPlan doc owner
 pure [heightTreeFunction (algebraicTreeFunction plan)]
mainPlan :: AstDoc -> LM.Identity -> Either String AlgebraicTreePlan
mainPlan doc owner=do
 constructors<-algebraicTreeSourceConstructors doc
 lowerAlgebraicTreePlan doc constructors owner
