-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-derived controls for the captured cgrun007 tree workload.
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleAlgebraicTreePlan
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  let path = case args of
        candidate : _ -> candidate
        _ -> "tests/e2e/fixtures/upstream-cgrun007/Main.jstg.json"
  raw <- readFile path
  doc <- either fail pure (parseJson raw >>= readAstDoc)
  constructors <- either fail pure (algebraicTreeSourceConstructors doc)
  let entry = LM.Identity "binding" "main" "Main" "main_sat" "v" (Just 0) Nothing
  plan <- either fail pure (lowerAlgebraicTreePlan doc constructors entry)
  changedWords <- either fail pure (lowerAlgebraicTreePlan
    (mapExpressions replaceIntOne doc) constructors entry)
  assert "captured constructor chain and recursive function are derived from source"
    (length (algebraicTreeCells plan) == 17
      && LM.identName (heightTreeFunction (algebraicTreeFunction plan)) == "height"
      && LM.identName (heightTreeTycon (algebraicTreeFunction plan)) == "Tree"
      && map (LM.identName . treeCellConstructor) (algebraicTreeCells plan)
        == ["I#", "Leaf", "I#", "Leaf", "Branch", "I#", "Leaf", "I#", "Leaf",
          "I#", "Leaf", "Branch", "Branch", "I#", "Leaf", "Branch", "Branch"])
  assert "Tree tags, constructor layouts, and recursive call operands come from the capture"
    (heightTreeLeafWord (algebraicTreeFunction plan) == 1
      && heightTreeBranchWord (algebraicTreeFunction plan) == 1
      && length (heightTreeRecursiveThunks (algebraicTreeFunction plan)) == 2
      && heightTreeRecursiveThunkCaptures (algebraicTreeFunction plan)
        == map (:[]) (reverse (heightTreeBranchFields (algebraicTreeFunction plan)))
      && [treeCellTag cell | cell <- algebraicTreeCells plan, treeCellConstructor cell == heightTreeBranchConstructor (algebraicTreeFunction plan)]
        == replicate 5 (head [treeCellTag cell | cell <- algebraicTreeCells plan, treeCellConstructor cell == heightTreeBranchConstructor (algebraicTreeFunction plan)])
  assert "entry references include the reentrant worker and source-owned numeric call spines"
    (map LM.identName (algebraicTreeRefs plan) == ["height", "max", "$fOrdInt", "+", "$fNumInt"])
  assert "request constructor order is preserved in source-derived local constructor indexes"
    (case lowerAlgebraicTreePlan doc (reverse constructors) entry of
      Right reversed -> map treeCellConstructorIndex (algebraicTreeCells reversed)
        == map ((length constructors - 1) -) (map treeCellConstructorIndex (algebraicTreeCells plan))
      Left _ -> False)
  assert "I# payloads in both case arms and local tree cells come from source literals"
    (heightTreeLeafWord (algebraicTreeFunction changedWords) == 2
      && heightTreeBranchWord (algebraicTreeFunction changedWords) == 2
      && all (all changedCellField . treeCellFields) (algebraicTreeCells changedWords))
  assert "wrong terminal tree root refuses"
    (isLeft (lowerAlgebraicTreePlan (mapExpressions replaceTerminalRoot doc) constructors entry))
  assert "recursive thunk calling another function refuses"
    (isLeft (lowerAlgebraicTreePlan (mapExpressions replaceRecursiveTarget doc) constructors entry))
  assert "Branch max omitting one recursive result refuses"
    (isLeft (lowerAlgebraicTreePlan (mapExpressions dropMaxOperand doc) constructors entry))
  assert "mismatched Tree constructor field layout refuses"
    (isLeft (lowerAlgebraicTreePlan (mapConstructors changeBranchLayout doc) constructors entry))
  assert "entry must be selected by its fully qualified source identity"
    (isLeft (lowerAlgebraicTreePlan doc constructors entry {LM.identOrd = Just 1}))
  let remappedDoc = remapTreeTags doc
  remappedConstructors <- either fail pure (algebraicTreeSourceConstructors remappedDoc)
  remappedPlan <- either fail pure (lowerAlgebraicTreePlan remappedDoc remappedConstructors entry)
  assert "distinct non-canonical source tags still lower without name matching"
    (length (algebraicTreeCells remappedPlan) == length (algebraicTreeCells plan)
      && heightTreeLeafConstructor (algebraicTreeFunction remappedPlan) == heightTreeLeafConstructor (algebraicTreeFunction plan)
      && heightTreeBranchConstructor (algebraicTreeFunction remappedPlan) == heightTreeBranchConstructor (algebraicTreeFunction plan)
      && [treeCellTag cell | cell <- algebraicTreeCells remappedPlan, treeCellConstructor cell == heightTreeBranchConstructor (algebraicTreeFunction remappedPlan)] == replicate 5 9
      && [treeCellTag cell | cell <- algebraicTreeCells remappedPlan, treeCellConstructor cell == heightTreeLeafConstructor (algebraicTreeFunction remappedPlan)] == replicate 6 7)
  putStrLn "ModuleAlgebraicTreePlanCheck: captured tree plan and source refusals passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

mapExpressions :: (AstExpr -> AstExpr) -> AstDoc -> AstDoc
mapExpressions change doc = doc {astItems = map mapItem (astItems doc)}
  where
    mapItem (AstBindGroup recursive binds) = AstBindGroup recursive (map mapBind binds)
    mapItem (AstString binder bytes) = AstString binder bytes
    mapBind (AstBind binder rhs) = AstBind binder $ case rhs of
      closure@AstClosure{} -> closure {closureBody = walk (closureBody closure)}
      AstConRhs ccs con args ticks -> AstConRhs ccs con (map mapArg args) ticks
    mapArg (AstVar ident) = AstVar ident
    mapArg (AstLitArg literal) = AstLitArg (changeLiteral literal)
    walk expression = case expression of
      AstApp fun args -> change (AstApp fun (map mapArg args))
      AstCase scrut binder typ alts ->
        change (AstCase (walk scrut) binder typ [AstAlt con fields (walk rhs) | AstAlt con fields rhs <- alts])
      AstLet recursive binds body ->
        change (AstLet recursive (map mapBind binds) (walk body))
      AstLetNoEscape recursive binds body ->
        change (AstLetNoEscape recursive (map mapBind binds) (walk body))
      AstCon con args reps -> change (AstCon con (map mapArg args) reps)
      AstTick tick body -> change (AstTick tick (walk body))
      other -> change other

changeLiteral :: AstLiteral -> AstLiteral
changeLiteral (NumberLiteral "int" "1") = NumberLiteral "int" "2"
changeLiteral literal = literal

replaceIntOne :: AstExpr -> AstExpr
replaceIntOne expression = case expression of
  AstApp function args -> AstApp function (map replaceArg args)
  AstCon con args reps -> AstCon con (map replaceArg args) reps
  AstLit literal -> AstLit (changeLiteral literal)
  other -> other
  where
    replaceArg (AstVar ident) = AstVar ident
    replaceArg (AstLitArg literal) = AstLitArg (changeLiteral literal)

changedCellField :: TreeField -> Bool
changedCellField (TreeIntWord word) = word == 2
changedCellField _ = True

mapConstructors :: (AstConstructor -> AstConstructor) -> AstDoc -> AstDoc
mapConstructors change doc = doc {astConstructors = map change (astConstructors doc)}

replaceTerminalRoot :: AstExpr -> AstExpr
replaceTerminalRoot expression = case expression of
  AstApp function [AstVar _]
    | identEntity function == BindingEntity ->
        AstApp function [AstVar (AstIdent BindingEntity Nothing Nothing "v" "notTheRoot" Nothing Nothing)]
  other -> other

replaceRecursiveTarget :: AstExpr -> AstExpr
replaceRecursiveTarget expression = case expression of
  AstApp function [AstVar child]
    | identEntity function == BindingEntity
    , identOrdinal child == Just 0 ->
        AstApp (AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Base")
          "v" "id" Nothing Nothing) [AstVar child]
  other -> other

dropMaxOperand :: AstExpr -> AstExpr
dropMaxOperand expression = case expression of
  AstApp function [dictionary, left, _right]
    | identName function == "max" -> AstApp function [dictionary, left, left]
  other -> other

changeBranchLayout :: AstConstructor -> AstConstructor
changeBranchLayout row@(AstConstructor _ _ _ _ (FieldReps fields))
  | length fields == 2 = case row of
      AstConstructor con tycon tag arity (FieldReps reps) ->
        AstConstructor con tycon tag arity (FieldReps (take 1 reps))
  | otherwise = row
changeBranchLayout row = row

remapTreeTags :: AstDoc -> AstDoc
remapTreeTags doc = doc { astConstructors = map remapCon (astConstructors doc)
                        , astTycons = map remapTycon (astTycons doc) }
 where
  remapCon row@(AstConstructor _ _ tag _ (FieldReps fields))
    | tag == 1 && map repSpelling fields == ["lifted"] = remapConTag row 7
    | tag == 2 && map repSpelling fields == ["lifted", "lifted"] = remapConTag row 9
    | otherwise = row
  remapCon row = row
  remapConTag (AstConstructor con tycon _ arity layout) newTag = AstConstructor con tycon newTag arity layout
  remapTycon (AstTycon ident tags)
    | length tags == 2 = AstTycon ident (map remapTag tags)
    | otherwise = AstTycon ident tags
  remapTag (con, 1) = (con, 7)
  remapTag (con, 2) = (con, 9)
  remapTag other = other
