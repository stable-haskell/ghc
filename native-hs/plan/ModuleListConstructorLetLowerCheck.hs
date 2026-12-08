-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source and emitted-operation controls for the captured cgrun004 list let.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified LinkMetadata as LM
import FinishedMethod (FinishedOp (..))
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleListConstructorLetLower
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  let path = case args of
        candidate : _ -> candidate
        _ -> "tests/e2e/fixtures/upstream-cgrun004/Main.jstg.json"
  raw <- readFile path
  doc <- either fail pure (parseJson raw >>= readAstDoc)
  let entry = LM.Identity "binding" "main" "Main" "main_sat" "v" (Just 0) Nothing
      constructors = sourceConstructors doc
  case lowerListConstructorLet doc constructors entry of
    Left why -> fail ("captured list-let refused: " ++ why)
    Right _ -> pure ()
  assert "captured source matches the list-let source shape"
    (listConstructorLetShape doc entry)
  refs <- either fail pure (listConstructorLetRefs doc entry)
  assert "producer source hook receives exact terminal globals and empty-list value"
    (map LM.identName refs == ["length", "$fFoldableList", "[]"]
      && all ((== "ghc-internal") . LM.identUnit) refs)
  plan <- either fail pure (lowerListConstructorLet doc constructors entry)
  assert "source plan retains entry owner, list length, and terminal application identities"
    (listLetEntry plan == entry && listLetOwner plan == "hs/main/Main"
      && length (listLetCells plan) == 18
      && LM.identName (listLetTailCallee plan) == "length"
      && LM.identName (listLetDictionary plan) == "$fFoldableList"
      && LM.identName (listLetNil plan) == "[]"
      && identName (listLetResult plan) == "main_sat")
  assert "I# and cons constructor order comes from the complete source table"
    (map (LM.identName . listCellConstructor) (listLetCells plan)
      == concat (replicate 9 ["I#", ":"]))
  let statics = [LM.StaticEntry (listLetTailCallee plan) "closure"
                ,LM.StaticEntry (listLetDictionary plan) "closure"
                ,LM.StaticEntry (listLetNil plan) "static"]
  ops <- either fail pure (emitListConstructorLet plan statics)
  positiveOps plan ops
  let shortDoc = onePairDoc doc entry
      renamedDoc = renameLocalChain doc entry
  shortPlan <- either fail pure (lowerListConstructorLet shortDoc constructors entry)
  shortOps <- either fail pure (emitListConstructorLet shortPlan statics)
  assert "the family accepts one pair without being fixed to the captured nine-element list"
    (length (listLetCells shortPlan) == 2
      && count (FNew "ghcjvm.rts.Con$W1") shortOps == 1
      && count (FNew "ghcjvm.rts.Con$R2") shortOps == 1)
  renamedPlan <- either fail pure (lowerListConstructorLet renamedDoc constructors entry)
  assert "local compiler names are source identities, not selectors"
    (all (\cell -> "_renamed" `isInfixOf` identName (listCellLocal cell))
      (listLetCells renamedPlan))
  sourceRefusalControls doc constructors entry
  staticRefusalControls plan statics
  putStrLn "ModuleListConstructorLetLowerCheck: source and allocation controls passed"

positiveOps :: ListConstructorLet -> [FinishedOp] -> IO ()
positiveOps plan ops = do
  let cells = listLetCells plan
  assert "one reservation precedes all allocations"
    (case ops of
      FLoadRef 1 : FLdcInt 0 : FLdcInt 2 : FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z" : FIfNe "list_reserved" : _ ->
        firstIndex isAllocation ops > firstIndex (== FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z") ops
      _ -> False)
  assert "every source constructor has one fresh shape allocation and exact source cons-index load"
    (count (FNew "ghcjvm.rts.Con$W1") ops == 9
      && count (FNew "ghcjvm.rts.Con$R2") ops == 9
      && count (FGetField "hs/main/Main" "cons" "[Lghcjvm/rts/Info;") ops == 36
      && count (FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(Lghcjvm/rts/Info;J)V") ops == 9
      && count (FInvokeSpecial "ghcjvm.rts.Con$R2" "<init>"
          "(Lghcjvm/rts/Info;Ljava/lang/Object;Ljava/lang/Object;)V") ops == 9)
  assert "constructor charge uses the exact source Info size formula after construction"
    (count (FInvokeStatic "ghcjvm.rts.HeapClosureOps" "constructorSizeWords" "(Lghcjvm/rts/Info;)I") ops == 18
      && count (FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess"
          "(Lghcjvm/rts/Fiber;J)V") ops == 18
      && countSequence [FInvokeStatic "ghcjvm.rts.HeapClosureOps" "constructorSizeWords" "(Lghcjvm/rts/Info;)I"
          , FI2L, FLdcLong 8, FLMul, FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess"
              "(Lghcjvm/rts/Fiber;J)V"] ops == 18)
  assert "two Fiber scratch registers alternate and publish before the next allocation"
    (publishedBeforeNextAllocation ops
      && count (FArrayStore) ops == length cells
      && count (FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;") ops >= 36)
  assert "terminal length applies after pushing its list argument and clears temporary roots"
    (length [() | FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" _ <- ops] == 1
      && count (FInvokeStatic "ghcjvm.rts.Apply" "applyRef"
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I") ops == 1
      && count (FInvokeVirtual "ghcjvm.rts.Fiber" "takeR" "(I)Ljava/lang/Object;") ops == 2
      && countSequence [FLoadRef 1, FLdcInt 0,
            FInvokeVirtual "ghcjvm.rts.Fiber" "takeR" "(I)Ljava/lang/Object;", FStoreRef 2] ops == 1
      && countSequence [FLoadRef 1, FLdcInt 1,
            FInvokeVirtual "ghcjvm.rts.Fiber" "takeR" "(I)Ljava/lang/Object;", FStoreRef 2] ops == 1
      && FPop `notElem` ops
      && endsWithReturn ops)
  assert "bounded straight-line method has only receiver, Fiber, and one temporary JVM local"
    (listLetMaxLocals plan == 3)
  assert "every JVM type descriptor uses internal slashes while owners stay dotted"
    (all (not . ("Lghcjvm.rts/" `isInfixOf`)) (concatMap opDescriptors ops)
      && count (FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V") ops == 1
      && count (FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z") ops == 1)
  assert "no local identity is reused and source allocation indices match table order"
    (length (map listCellLocal cells) == length (unique (map listCellLocal cells))
      && map listCellIndex cells == concat (replicate 9 [1,0]))

sourceRefusalControls :: AstDoc -> [LM.Constructor] -> LM.Identity -> IO ()
sourceRefusalControls doc constructors entry = do
  let changedBody transform = doc {astItems = map transform (astItems doc)}
      mutateEntry f item@(AstBindGroup False [AstBind b rhs])
        | toIdentity (binderIdent b) == entry = AstBindGroup False [AstBind b (f rhs)]
        | otherwise = item
      mutateEntry _ item = item
      recursive = changedBody (\item -> case item of
        AstBindGroup False [AstBind b rhs] | toIdentity (binderIdent b) == entry ->
          case rhs of AstClosure u c f a body reps dead -> AstBindGroup True [AstBind b (AstClosure u c f a body reps dead)]; _ -> item
        _ -> item)
      badTail = changedBody (mutateEntry (\rhs -> case rhs of
        AstClosure u c f a body reps dead -> AstClosure u c f a (replaceTail body) reps dead
        _ -> rhs))
      replaceTail expr = case expr of
        AstLet rec binds body -> AstLet rec binds (replaceTail body)
        AstApp fun args -> AstApp fun (drop 1 args)
        _ -> expr
      badLiteral = changedBody (mutateEntry (\rhs -> case rhs of
        AstClosure u c f a body reps dead -> AstClosure u c f a (replaceFirstLiteral body) reps dead
        _ -> rhs))
      replaceFirstLiteral expr = case expr of
        AstLet False [AstBind b (AstConRhs c con [AstLitArg (NumberLiteral "int" value)] ticks)] body ->
          AstLet False [AstBind b (AstConRhs c con [AstLitArg (NumberLiteral "word" value)] ticks)] body
        _ -> expr
      duplicateExtern = doc {astExternals = astExternals doc ++
        [AstExternal (global "GHC.Internal.Data.Foldable" "length") 1 "absent" "class-op" (Just [AstRep "lifted"]) Nothing]}
  assert "recursive owner refuses" (not (listConstructorLetShape recursive entry))
  assert "wrong terminal arity refuses" (not (listConstructorLetShape badTail entry))
  assert "non-INT boxed payload refuses" (not (listConstructorLetShape badLiteral entry))
  assert "duplicate full external identity refuses" (not (listConstructorLetShape duplicateExtern entry))
  assert "request constructor ordering is exact" (isLeft (lowerListConstructorLet doc (reverse constructors) entry))
  case [ (binder,rhs)
       | AstBindGroup _ bindings <- astItems doc
       , AstBind binder rhs <- bindings
       , toIdentity (binderIdent binder) == entry ] of
    [(ownerBinder,ownerRhs)] -> do
      let recursiveDuplicate = doc { astItems = astItems doc ++
            [AstBindGroup True [AstBind ownerBinder ownerRhs]] }
          multibindingDuplicate = doc { astItems = astItems doc ++
            [AstBindGroup False [AstBind ownerBinder ownerRhs, AstBind ownerBinder ownerRhs]] }
      assert "matching owner inside recursive group is counted before eligibility"
        (isLeft (lowerListConstructorLet recursiveDuplicate constructors entry))
      assert "matching owner inside multibinding group is counted before eligibility"
        (isLeft (lowerListConstructorLet multibindingDuplicate constructors entry))
    _ -> fail "captured fixture must contain exactly one list-let owner for duplicate controls"

staticRefusalControls :: ListConstructorLet -> [LM.StaticEntry] -> IO ()
staticRefusalControls plan statics = do
  let ops = emitListConstructorLet plan statics
      missing = emitListConstructorLet plan (drop 1 statics)
      duplicate = case statics of
        first : _ -> emitListConstructorLet plan (statics ++ [first])
        [] -> Left "fixture lacks statics"
      wrongKind = emitListConstructorLet plan (LM.StaticEntry (listLetNil plan) "closure" : take 2 statics)
  assert "resolved request statics emit the list method body" (not (isLeft ops))
  assert "missing length/dictionary/nil static rows refuse" (isLeft missing)
  assert "duplicate terminal static identity refuses" (isLeft duplicate)
  assert "wrong nullary-list static kind refuses" (isLeft wrongKind)

onePairDoc :: AstDoc -> LM.Identity -> AstDoc
onePairDoc doc entry = updateEntryBody doc entry makeShort
  where
    makeShort body =
      let (bindings, terminal) = unroll body
      in case (take 2 bindings, terminal) of
        (two, AstApp callee [dictionary, _])
          | length two == 2 -> case two of
              [first, second] -> rebuild [first, second]
                (AstApp callee [dictionary, AstVar (binderIdentOf second)])
              _ -> body
        _ -> body
    unroll (AstLet False [binding] tailBody) =
      let (rest, terminal) = unroll tailBody in (binding : rest, terminal)
    unroll other = ([], other)
    rebuild [] terminal = terminal
    rebuild (binding:rest) terminal = AstLet False [binding] (rebuild rest terminal)
    binderIdentOf (AstBind binder _) = binderIdent binder

renameLocalChain :: AstDoc -> LM.Identity -> AstDoc
renameLocalChain doc entry = updateEntryBody doc entry renameExpr
  where
    renameExpr (AstLet False [AstBind binder (AstConRhs ccs con args ticks)] tailBody) =
      AstLet False [AstBind (renameBinder binder)
        (AstConRhs ccs con (map renameArg args) ticks)] (renameExpr tailBody)
    renameExpr (AstApp callee args) = AstApp callee (map renameArg args)
    renameExpr other = other
    renameBinder (AstBinder ident reps exported) = AstBinder (renameLocal ident) reps exported
    renameArg (AstVar ident) = AstVar (renameLocal ident)
    renameArg literal = literal
    renameLocal (AstIdent BindingEntity Nothing Nothing ns name parent ord) =
      AstIdent BindingEntity Nothing Nothing ns (name ++ "_renamed") parent ord
    renameLocal ident = ident

updateEntryBody :: AstDoc -> LM.Identity -> (AstExpr -> AstExpr) -> AstDoc
updateEntryBody doc entry transform = doc { astItems = map updateItem (astItems doc) }
  where
    updateItem (AstBindGroup recursive bindings) =
      AstBindGroup recursive (map updateBinding bindings)
    updateItem other = other
    updateBinding (AstBind binder rhs) =
      AstBind binder (case rhs of
        AstClosure update ccs free args body reps dead
          | toIdentity (binderIdent binder) == entry ->
              AstClosure update ccs free args (transform body) reps dead
        _ -> rhs)

sourceConstructors :: AstDoc -> [LM.Constructor]
sourceConstructors doc =
  [ LM.Constructor ident (fromInteger tag) (map repSpelling reps)
  | AstConstructor ident_ _ tag _ (FieldReps reps) <- astConstructors doc
  , let ident = toIdentity ident_
  ]

toIdentity :: AstIdent -> LM.Identity
toIdentity (AstIdent BindingEntity (Just unit) (Just modul) ns name parent ord) =
  LM.Identity "binding" unit modul name ns (fmap fromInteger ord) parent
toIdentity (AstIdent ConstructorEntity (Just unit) (Just modul) ns name parent ord) =
  LM.Identity "constructor" unit modul name ns (fmap fromInteger ord) parent
toIdentity ident = LM.Identity "local" "" "" (identName ident) "v" Nothing Nothing

global :: String -> String -> AstIdent
global modul name = AstIdent BindingEntity (Just "ghc-internal") (Just modul) "v" name Nothing Nothing

count :: Eq a => a -> [a] -> Int
count target = length . filter (== target)

countSequence :: Eq a => [a] -> [a] -> Int
countSequence [] _ = 0
countSequence target values
  | target `prefixOf` values = 1 + countSequence target (drop (length target) values)
  | otherwise = case values of
      [] -> 0
      _ : rest -> countSequence target rest

prefixOf :: Eq a => [a] -> [a] -> Bool
prefixOf [] _ = True
prefixOf _ [] = False
prefixOf (x:xs) (y:ys) = x == y && prefixOf xs ys

firstIndex :: (a -> Bool) -> [a] -> Int
firstIndex predicate values = length (takeWhile (not . predicate) values)

isAllocation :: FinishedOp -> Bool
isAllocation (FNew name) = "ghcjvm.rts.Con$" `isInfixOf` name
isAllocation _ = False

opDescriptors :: FinishedOp -> [String]
opDescriptors op = case op of
  FGetField _ _ descriptor -> [descriptor]
  FPutField _ _ descriptor -> [descriptor]
  FInvokeSpecial _ _ descriptor -> [descriptor]
  FInvokeStatic _ _ descriptor -> [descriptor]
  FInvokeVirtual _ _ descriptor -> [descriptor]
  _ -> []

publishedBeforeNextAllocation :: [FinishedOp] -> Bool
publishedBeforeNextAllocation = go False
  where
    go _ [] = True
    go pending (op:rest)
      | isAllocation op && pending = False
      | isAllocation op = go True rest
      | pending && op == FArrayStore = go False rest
      | otherwise = go pending rest

unique :: Eq a => [a] -> [a]
unique [] = []
unique (x:xs) = x : unique (filter (/= x) xs)

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

-- Note [INV-QUAL-004 Strict totality]
-- 'endsWithReturn' is the total replacement for the partial 'last'
-- at the terminal-return gate above: identical on non-empty op
-- streams, fail-closed ('False') on empty instead of crashing.
endsWithReturn :: [FinishedOp] -> Bool
endsWithReturn [] = False
endsWithReturn [op] = op == FIReturn
endsWithReturn (_ : rest) = endsWithReturn rest

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))
