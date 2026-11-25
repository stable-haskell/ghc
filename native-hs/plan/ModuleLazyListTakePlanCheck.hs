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
  let count12Doc = mapDocument id rhsChangedLiteral doc
      renamedDoc = renameCapturedIds doc
      head2Doc = mapItemsOnly changeStaticHeadLiteral doc
  count12 <- either fail pure (lowerLazyListTakePlan count12Doc constructors entry)
  renamed <- either fail pure (lowerLazyListTakePlan renamedDoc constructors entry)
  head2 <- either fail pure (lowerLazyListTakePlan head2Doc constructors entry)
  assert "source I# counts are emitted from their signed-64-bit literal"
    (lazyListTakeIntWord plan == 13 && lazyListTakeIntWord count12 == 12)
  assert "cycle names and both colliding local names are derived from source identities"
    (map LM.identName [lazyListTakeCycleHead renamed, lazyListTakeCycleTail renamed]
        == ["streamHead", "streamCycle"]
      && identName (lazyListTakePrivateThunk renamed) == "delayedLocal"
      && identName (lazyListTakeIntCell renamed) == "countLocal")
  assert "cycle head payload is source-derived, not pinned to the upstream example value"
    (lazyListTakeCycleHead head2 == lazyListTakeCycleHead plan
      && topStaticLiteral head2Doc "ones" == Just "2")
  assert "wrong I# constructor field layout refuses"
    (isLeft (lowerLazyListTakePlan (docWithWrongIntLayout doc) constructors entry))
  assert "a direct-call external declaration cannot masquerade as the generic Apply value"
    (isLeft (lowerLazyListTakePlan (docWithFunctionTake doc) constructors entry))
  assert "captured source enters through the uniquely selected full CAF identity"
    (lazyListTakeEntry plan == entry && lazyListTakeOwnerPath plan == [])
  assert "closed ordinary thunk retains its private source identity and placement path"
    (lazyListTakePrivateKind plan == ClosedOrdinaryThunk0
      && lazyListTakePrivatePath plan == []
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
    (mapDocument id rhsOutOfRange doc)
  assertRefuses "generic take argument order mutation refuses"
    (mapDocument swapTakeArguments id doc)
  assertRefuses "ordinary local thunk update semantics mutation refuses"
    (mapDocument id changePrivateUpdate doc)
  assertRefuses "capturing local thunk mutation refuses"
    (mapDocument id addPrivateCapture doc)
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

changeStaticHeadLiteral :: [AstItem] -> [AstItem]
changeStaticHeadLiteral = map $ \item -> case item of
  AstBindGroup False [AstBind binder (AstConRhs ccs con [AstLitArg (NumberLiteral "int" "1")] ticks)]
    | identName (binderIdent binder) == "ones" ->
        AstBindGroup False [AstBind binder (AstConRhs ccs con
          [AstLitArg (NumberLiteral "int" "2")] ticks)]
  other -> other

topStaticLiteral :: AstDoc -> String -> Maybe String
topStaticLiteral doc name = case
  [spelling | AstBindGroup False [AstBind binder (AstConRhs _ _ [AstLitArg (NumberLiteral "int" spelling)] _)] <- astItems doc
    , identName (binderIdent binder) == name] of
  [spelling] -> Just spelling
  _ -> Nothing

rhsChangedLiteral :: AstRhs -> AstRhs
rhsChangedLiteral = change
  where
    change (AstConRhs ccs con [AstLitArg (NumberLiteral "int" "13")] ticks) =
      AstConRhs ccs con [AstLitArg (NumberLiteral "int" "12")] ticks
    change rhs = rhs

rhsOutOfRange :: AstRhs -> AstRhs
rhsOutOfRange (AstConRhs ccs con [AstLitArg (NumberLiteral "int" "13")] ticks) =
  AstConRhs ccs con [AstLitArg (NumberLiteral "int" "9223372036854775808")] ticks
rhsOutOfRange rhs = rhs

renameCapturedIds :: AstDoc -> AstDoc
renameCapturedIds doc = doc {astItems = map renameItem (astItems doc)}
  where
    renameItem (AstBindGroup recursive binds) =
      AstBindGroup recursive (map renameBind binds)
    renameItem (AstString binder bytes) = AstString (renameBinder binder) bytes
    renameBind (AstBind binder rhs) = AstBind (renameBinder binder) (renameRhs rhs)
    renameBinder binder = binder {binderIdent = renameIdent (binderIdent binder)}
    renameRhs rhs = case rhs of
      closure@AstClosure{} -> closure
        { closureFree = map renameIdent (closureFree closure)
        , closureArgs = map renameBinder (closureArgs closure)
        , closureBody = renameExpr (closureBody closure)
        }
      AstConRhs ccs con args ticks -> AstConRhs ccs (renameIdent con)
        (map renameArg args) ticks
    renameExpr expr = case expr of
      AstApp fun args -> AstApp (renameIdent fun) (map renameArg args)
      AstLit literal -> AstLit literal
      AstCon con args reps -> AstCon (renameIdent con) (map renameArg args) reps
      AstOp op args reps call -> AstOp op (map renameArg args) reps (fmap renameIdent call)
      AstCase scrut binder altType alts -> AstCase (renameExpr scrut)
        (renameBinder binder) (renameAltType altType) (map renameAlt alts)
      AstLet recursive binds body -> AstLet recursive (map renameBind binds) (renameExpr body)
      AstLetNoEscape recursive binds body ->
        AstLetNoEscape recursive (map renameBind binds) (renameExpr body)
      AstTick tick body -> AstTick tick (renameExpr body)
    renameArg (AstVar ident) = AstVar (renameIdent ident)
    renameArg (AstLitArg literal) = AstLitArg literal
    renameAlt (AstAlt con binders body) = AstAlt (renameAltCon con)
      (map renameBinder binders) (renameExpr body)
    renameAltCon DefaultAlt = DefaultAlt
    renameAltCon (DataAlt ident) = DataAlt (renameIdent ident)
    renameAltCon (LitAlt literal) = LitAlt literal
    renameAltType (AlgAlt ident) = AlgAlt (renameIdent ident)
    renameAltType other = other
    renameIdent ident
      | identEntity ident == BindingEntity
      , identUnit ident == Just "main", identModule ident == Just "Main" =
          case identName ident of
            "ones" -> ident {identName = "streamHead"}
            "ones1" -> ident {identName = "streamCycle"}
            _ -> ident
      | identEntity ident == BindingEntity
      , identUnit ident == Nothing, identModule ident == Nothing
      , identName ident == "main_sat" = case identOrdinal ident of
          Just 0 -> ident {identName = "delayedLocal"}
          Just 1 -> ident {identName = "countLocal"}
          _ -> ident
      | otherwise = ident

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

addPrivateCapture :: AstRhs -> AstRhs
addPrivateCapture closure@AstClosure{}
  | closureCcs closure == "current" && null (closureArgs closure) =
      closure {closureFree =
        [AstIdent BindingEntity (Just "main") (Just "Main") "v" "ones1" Nothing (Just 0)]}
addPrivateCapture rhs = rhs

docWithWrongIntLayout :: AstDoc -> AstDoc
docWithWrongIntLayout doc = doc
  { astConstructors = map change (astConstructors doc) }
  where
    change (AstConstructor con tycon tag arity layout)
      | identEntity con == ConstructorEntity && identName con == "I#" =
          AstConstructor con tycon tag arity (FieldReps [AstRep "lifted"])
      | otherwise = AstConstructor con tycon tag arity layout

docWithFunctionTake :: AstDoc -> AstDoc
docWithFunctionTake doc = doc
  { astExternals = map change (astExternals doc) }
  where
    change (AstExternal ident arity _ details reps dead)
      | identName ident == "take" && identModule ident == Just "GHC.Internal.List" =
          AstExternal ident arity "function" details reps dead
    change external = external
