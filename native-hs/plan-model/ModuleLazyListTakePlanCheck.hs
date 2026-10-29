-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Positive and refusal controls for the captured cgrun006 source plan.
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleLazyListTakePlan
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  let path = case args of
        candidate : _ -> candidate
        _ -> "tests/e2e/fixtures/upstream-cgrun006/Main.jstg.json"
  raw <- readFile path
  doc <- either fail pure (parseJson raw >>= readAstDoc)
  let entry = LM.Identity "binding" "main" "Main" "main_sat" "v" (Just 0) Nothing
      constructors = lazyListTakeSourceConstructors doc
  plan <- either fail pure (lowerLazyListTakePlan doc constructors entry)
  assert "captured source enters through the uniquely selected full CAF identity"
    (lazyListTakeEntry plan == entry && lazyListTakeOwnerPath plan == [])
  assert "closed ordinary thunk retains its private source identity and placement path"
    (lazyListTakePrivateKind plan == ClosedOrdinaryThunk0
      && lazyListTakePrivatePath plan == [0]
      && identName (lazyListTakePrivateThunk plan) == "main_sat"
      && LM.identName (lazyListTakeEntry plan) == identName (lazyListTakePrivateThunk plan)
      && LM.identOrd (lazyListTakeEntry plan) == Just 0
      && identOrdinal (lazyListTakePrivateThunk plan) == Just 0
      && LM.identUnit (lazyListTakeEntry plan) == "main"
      && identUnit (lazyListTakePrivateThunk plan) == Nothing
      && lazyListTakePrivateSourcePath plan == [LetRhsAt 0])
  assert "private thunk body path follows its AstLet body to the local I# RHS"
    (lazyListTakeIntCellSourcePath plan == [LetRhsAt 0, LetBody, LetRhsAt 0]
      && lazyListTakeIntWord plan == 13
      && LM.identName (lazyListTakeIntConstructor plan) == "I#"
      && lazyListTakeIntConstructorIndex plan == 1)
  assert "recursive static is the actual same-module ones1 self-cycle"
    (map LM.identName [lazyListTakeCycleHead plan, lazyListTakeCycleTail plan]
       == ["ones", "ones1"])
  assert "entry and private method expose only their source generic Apply spines"
    (lazyListTakeSpines plan ==
      [ ApplySpine (global "GHC.Internal.Data.Foldable" "length")
          [StaticBinding (global "GHC.Internal.Data.Foldable" "$fFoldableList"),
           PrivateThunk (lazyListTakePrivateThunk plan)]
      , ApplySpine (global "GHC.Internal.List" "take")
          [LocalConstructor (lazyListTakeIntCell plan),
           StaticBinding (LM.Identity "binding" "main" "Main" "ones1" "v" (Just 0) Nothing)]
      ])
  assert "request references retain all four global call/data identities in source order"
    (map LM.identName (lazyListTakeRefs plan)
      == ["length", "$fFoldableList", "take", "ones1"])
  assert "source projection distinguishes local constructor indices from the recursive static"
    (map LM.identName (map LM.ctorId constructors) == [":", "I#", "Module", "TrNameS"]
      && LM.identName (lazyListTakeCycleTail plan) `notElem` map LM.identName (map LM.ctorId constructors))
  refusalControls doc constructors entry
  putStrLn "ModuleLazyListTakePlanCheck: captured source, paths, cycle, and refusal controls passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

global :: String -> String -> LM.Identity
global modul name = LM.Identity "binding" "ghc-internal" modul name "v" Nothing Nothing

refusalControls :: AstDoc -> [LM.Constructor] -> LM.Identity -> IO ()
refusalControls doc constructors entry = do
  assertRefuses "top static self-cycle mutation refuses"
    (mapItemsOnly shortenCycleTail doc)
  assertRefuses "local I# payload mutation refuses"
    (mapDocument id rhsChangedLiteral doc)
  assertRefuses "generic take argument order mutation refuses"
    (mapDocument swapTakeArguments id doc)
  assertRefuses "ordinary local thunk update semantics mutation refuses"
    (mapDocument id changePrivateUpdate doc)
  assert "constructor request order mutation refuses"
    (isLeft (lowerLazyListTakePlan doc (reverse constructors) entry))
  assert "wrong source-private top owner identity refuses"
    (isLeft (lowerLazyListTakePlan doc constructors entry {LM.identOrd = Just 1}))
  where
    assertRefuses label changed = assert label (isLeft (lowerLazyListTakePlan changed constructors entry))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

mapDocument :: (AstExpr -> AstExpr) -> (AstRhs -> AstRhs) -> AstDoc -> AstDoc
mapDocument changeExpr changeRhs doc = doc {astItems = map mapItem (astItems doc)}
  where
    mapItem (AstBindGroup recursive binds) =
      AstBindGroup recursive (map mapBind binds)
    mapItem (AstString binder bytes) = AstString binder bytes
    mapBind (AstBind binder rhs) = AstBind binder (mapRhs rhs)
    mapRhs rhs = changeRhs $ case rhs of
      closure@AstClosure{} -> closure {closureBody = mapExpr (closureBody closure)}
      other -> other
    mapExpr expr = changeExpr $ case expr of
      AstLet recursive binds body -> AstLet recursive (map mapBind binds) (mapExpr body)
      AstLetNoEscape recursive binds body -> AstLetNoEscape recursive (map mapBind binds) (mapExpr body)
      AstCase scrut binder altType alts -> AstCase (mapExpr scrut) binder altType
        [AstAlt con binders (mapExpr body) | AstAlt con binders body <- alts]
      AstTick tick body -> AstTick tick (mapExpr body)
      other -> other

mapItemsOnly :: ([AstItem] -> [AstItem]) -> AstDoc -> AstDoc
mapItemsOnly f doc = doc {astItems = f (astItems doc)}

shortenCycleTail :: [AstItem] -> [AstItem]
shortenCycleTail = map $ \item -> case item of
  AstBindGroup True [AstBind binder (AstConRhs ccs con [headArg, AstVar tailId] ticks)]
    | identName (binderIdent binder) == "ones1" ->
        AstBindGroup True [AstBind binder (AstConRhs ccs con [headArg, AstVar (headIdentity tailId)] ticks)]
  other -> other
  where
    headIdentity tailId = tailId {identName = "ones"}

rhsChangedLiteral :: AstRhs -> AstRhs
rhsChangedLiteral = change
  where
    change (AstConRhs ccs con [AstLitArg (NumberLiteral "int" "13")] ticks) =
      AstConRhs ccs con [AstLitArg (NumberLiteral "int" "12")] ticks
    change rhs = rhs

swapTakeArguments :: AstExpr -> AstExpr
swapTakeArguments (AstApp fun [first, second])
  | identModule fun == Just "GHC.Internal.List" && identName fun == "take" = AstApp fun [second, first]
swapTakeArguments expr = expr

changePrivateUpdate :: AstRhs -> AstRhs
changePrivateUpdate = change
  where
    change closure@AstClosure{}
      | closureCcs closure == "current" && null (closureArgs closure) && null (closureFree closure) =
          closure {closureUpdate = "single-entry"}
    change rhs = rhs
