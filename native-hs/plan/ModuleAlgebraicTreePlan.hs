-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-owned plan for a recursive algebraic-tree workload. The plan
-- records constructor cells and explicit recursive-call thunks; it never
-- evaluates source recursion or assigns runtime labels.
module ModuleAlgebraicTreePlan
  ( AlgebraicTreePlan
  , TreeCell (..)
  , TreeField (..)
  , HeightTreePlan (..)
  , lowerAlgebraicTreePlan
  , lowerHeightFunction
  , heightTreeRefs
  , algebraicTreeSourceConstructors
  , algebraicTreeEntry
  , algebraicTreeRoot
  , algebraicTreeCells
  , algebraicTreeFunction
  , algebraicTreeRefs
  ) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import Jstg.Ast
import ModuleApplyTailLower (staticWordLiteral)

data TreeField = TreeCellRef Int | TreeIntWord Integer
  deriving (Eq, Show)

data TreeCell = TreeCell
  { treeCellLocal :: AstIdent
  , treeCellConstructor :: LM.Identity
  , treeCellConstructorIndex :: Int
  , treeCellTag :: Int
  , treeCellFields :: [TreeField]
  } deriving (Eq, Show)

data HeightTreePlan = HeightTreePlan
  { heightTreeFunction :: LM.Identity
  , heightTreeArgument :: AstIdent
  , heightTreeTycon :: LM.Identity
  , heightTreeLeafConstructor :: LM.Identity
  , heightTreeBranchConstructor :: LM.Identity
  , heightTreeLeafField :: AstIdent
  , heightTreeBranchFields :: [AstIdent]
  , heightTreeRecursiveThunks :: [AstIdent]
  , heightTreeRecursiveThunkCaptures :: [[AstIdent]]
  , heightTreeMaxFunction :: LM.Identity
  , heightTreeMaxDictionary :: LM.Identity
  , heightTreeAddFunction :: LM.Identity
  , heightTreeAddDictionary :: LM.Identity
  , heightTreeLeafWord :: Integer
  , heightTreeBranchWord :: Integer
  } deriving (Eq, Show)

data AlgebraicTreePlan = AlgebraicTreePlan
  { algebraicTreeEntry :: LM.Identity
  , algebraicTreeRoot :: AstIdent
  , algebraicTreeCells :: [TreeCell]
  , algebraicTreeFunction :: HeightTreePlan
  , algebraicTreeRefs :: [LM.Identity]
  } deriving (Eq, Show)

algebraicTreeSourceConstructors :: AstDoc -> Either String [LM.Constructor]
algebraicTreeSourceConstructors doc = mapM row (astConstructors doc)
  where
    row (AstConstructor con _ tag _ (FieldReps reps)) = do
      ident <- maybe (Left "tree constructor lacks a full source identity") Right (constructorKey con)
      unless (tag >= 0 && tag <= 2147483647)
        (Left "tree constructor tag exceeds request range")
      pure (LM.Constructor ident (fromInteger tag) (map repSpelling reps))
    row (AstConstructor _ _ _ _ (UnboxedLayout shape)) =
      Left ("tree constructor table includes an unboxed layout: " ++ shape)

lowerAlgebraicTreePlan
  :: AstDoc -> [LM.Constructor] -> LM.Identity -> Either String AlgebraicTreePlan
lowerAlgebraicTreePlan doc constructors wanted = do
  unless (LM.identEntity wanted == "binding" && LM.identNs wanted == "v"
      && LM.identUnit wanted == astUnit doc && LM.identModule wanted == astModule doc)
    (Left "tree entry identity is outside the source module")
  (entryBinder, entryRhs) <- uniqueEntry
  unless (binderReps entryBinder == [lifted] && binderExported entryBinder /= Just True)
    (Left "tree entry must be an inventoried, non-exported lifted binding")
  entryBody <- case entryRhs of
    AstClosure "updatable" "caf" [] [] body (Just [rep]) dead
      | rep == lifted && dead /= Just True -> Right body
    _ -> Left "tree entry is not a closed lifted updatable CAF"
  (pending, root, heightId) <- treeLetChain entryBody
  height <- lowerHeightFunction doc heightId
  unless (not (null pending) && length pending <= 64)
    (Left "tree constructor chain must contain 1..64 source cells")
  validateTreeDeclarations doc height pending
  cells <- mapM (resolveCell constructors) pending
  pure (AlgebraicTreePlan wanted root cells height (ordNubOn show (heightTreeRefs height)))
  where
    lifted = AstRep "lifted"
    uniqueEntry = case
      [(recursive, length binds, b, r)
      | AstBindGroup recursive binds <- astItems doc
      , AstBind b r <- binds
      , bindingKey (binderIdent b) == Just wanted] of
      [(False, 1, b, r)] -> Right (b, r)
      [] -> Left "tree entry source binding is missing"
      _ -> Left "tree entry source binding is duplicated or has an incompatible group"

    -- See Note [B3 Native Plan Stm Perf]: the chain threads reversed
    -- cells plus 'Set'/'Map' indexes instead of snoc-appended lists and
    -- repeated 'elem'/index scans, so the whole chain lowers in
    -- O(N log N) with byte-identical cells and diagnostics.
    treeLetChain = walk [] Set.empty Map.empty
    walk revCells localIx cellIx expression = case expression of
      AstLet False [AstBind local rhs] tailExpr -> do
        unless (binderReps local == [lifted] && binderExported local == Nothing)
          (Left "tree cell binder is not a non-exported lifted local")
        let localId = binderIdent local
        unless (validLocal localId && not (Set.member (show localId) localIx))
          (Left "tree cell local identity is invalid or duplicated")
        (constructor, fields) <- constructorRhs cellIx rhs
        walk (PendingCell localId constructor fields : revCells)
          (Set.insert (show localId) localIx)
          (Map.insert (show localId) (Map.size cellIx) cellIx) tailExpr
      AstApp callee [AstVar root] -> do
        unless (Set.member (show root) localIx && case revCells of
          PendingCell lastLocal _ _ : _ -> lastLocal == root
          [] -> False)
          (Left "tree terminal call does not consume the final local constructor")
        function <- maybe (Left "tree terminal callee is not a fully qualified binding") Right (bindingKey callee)
        pure (reverse revCells, root, function)
      AstLet True _ _ -> Left "recursive tree constructor lets are outside the source profile"
      AstLetNoEscape _ _ _ -> Left "tree entry let-no-escape is outside the source profile"
      _ -> Left "tree entry must end in one source function call on its final local cell"

    constructorRhs cellIx rhs = case rhs of
      AstConRhs "current" con args ticks
        | ticks == Nothing || ticks == Just [] -> do
            constructor <- maybe (Left "tree constructor RHS identity is not fully qualified") Right (constructorKey con)
            fields <- mapM (fieldFor cellIx) args
            pure (constructor, fields)
        | otherwise -> Left "tree constructor RHS has unsupported CCS ticks"
      _ -> Left "tree local binding RHS is not a source constructor cell"

    fieldFor cellIx arg = case arg of
      AstLitArg literal -> do
        word <- staticWordLiteral literal
        case literal of
          NumberLiteral "int" _ -> Right (TreeIntWord word)
          _ -> Left "tree constructor literal field is not a source INT literal"
      -- 'localIx' uniqueness above makes the position index
      -- single-valued, so the old ambiguity refusal is unreachable on
      -- admitted inputs; missing locals refuse exactly as before.
      AstVar local -> case Map.lookup (show local) cellIx of
        Just index -> Right (TreeCellRef index)
        Nothing -> Left "tree constructor field does not refer to an earlier local cell"

    resolveCell rows (PendingCell local constructor fields) = do
      index <- case [n | (n,row) <- zip [0..] rows, LM.ctorId row == constructor] of
        [n] | n <= 2147483647 -> Right n
        [] -> Left "request constructor table lacks a tree source constructor"
        _ -> Left "request constructor table duplicates or overflows a tree source constructor index"
      row <- maybe (Left "tree constructor index exceeds request table") Right (atMay rows index)
      unless (LM.ctorFieldReps row == map fieldRep fields)
        (Left "request constructor row layout disagrees with captured tree constructor fields")
      pure (TreeCell local constructor index (LM.ctorTag row) fields)

    fieldRep (TreeCellRef _) = "lifted"
    fieldRep (TreeIntWord _) = "int"

data PendingCell = PendingCell AstIdent LM.Identity [TreeField]
pendingFields :: PendingCell -> [TreeField]
pendingFields (PendingCell _ _ fields) = fields

-- Note [B3 Native Plan Stm Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- This slice lowers in O(N log N). 'ordNubOn' over a strict 'Set'
-- index (keyed on 'show' spellings: 'LM.Identity' is 'Eq'-only)
-- replaces the quadratic 'nub' dedup; the constructor-row containment
-- checks below compare one 'Set' per side instead of nested 'elem'
-- scans; 'treeLetChain' threads reversed cells plus 'Set'/'Map'
-- indexes instead of snoc-appended lists. Emission order and refusal
-- behavior are unchanged.
ordNubOn :: Ord b => (a -> b) -> [a] -> [a]
ordNubOn keyOf = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | Set.member (keyOf x) seen = go seen xs
      | otherwise = x : go (Set.insert (keyOf x) seen) xs

lowerHeightFunction :: AstDoc -> LM.Identity -> Either String HeightTreePlan
lowerHeightFunction doc wanted = do
  (recursive, binder, rhs) <- case
    [(rec, b, r) | AstBindGroup rec binds <- astItems doc, AstBind b r <- binds
      , bindingKey (binderIdent b) == Just wanted] of
    [one] -> Right one
    [] -> Left "tree call target is not declared in the source module"
    _ -> Left "tree call target has duplicate source declarations"
  unless (recursive && binderReps binder == [AstRep "lifted"])
    (Left "tree worker must be one recursive lifted function binding")
  (argument, body) <- case rhs of
    AstClosure "reentrant" "dont-care" [] [arg] expression (Just [AstRep "lifted"]) dead
      | dead /= Just True && binderReps arg == [AstRep "lifted"] -> Right (binderIdent arg, expression)
    _ -> Left "tree worker is not a one-argument reentrant lifted closure"
  (tycon, alternatives) <- case body of
    AstCase (AstApp scrutinee []) _ (AlgAlt typeId) alts
      | scrutinee == argument -> do
          typeKey <- maybe (Left "tree case tycon identity is not fully qualified") Right (tyconKey typeId)
          Right (typeKey, alts)
    _ -> Left "tree worker body is not a direct algebraic case on its argument"
  unless (length alternatives == 2)
    (Left "tree worker must have exactly two exhaustive constructor alternatives")
  (leafConstructor, leafField, leafWord) <- leafAlternative doc tycon alternatives
  (branchConstructor, branchFields, recursiveThunks, captures, maxFunction, maxDictionary,
    branchWord, addFunction, addDictionary) <-
      branchAlternative doc wanted tycon alternatives
  pure (HeightTreePlan wanted argument tycon leafConstructor branchConstructor leafField
    branchFields recursiveThunks captures maxFunction maxDictionary addFunction addDictionary
    leafWord branchWord)

leafAlternative :: AstDoc -> LM.Identity -> [AstAlt] -> Either String (LM.Identity, AstIdent, Integer)
leafAlternative doc tycon alternatives = case
  [(constructor, fields, spelling)
  | AstAlt (DataAlt constructorAst) fields (AstCon resultCon [AstLitArg (NumberLiteral "int" spelling)] _) <- alternatives
  , Just constructor <- [constructorKey constructorAst]
  , constructorKey resultCon == Just intCon
  , [field] <- [fields]
  , binderReps field == [AstRep "lifted"]
  ] of
  [(constructor, [field], spelling)] -> do
    value <- signedWord spelling
    checkConstructor doc tycon constructor ["lifted"]
    pure (constructor, binderIdent field, value)
  _ -> Left "tree Leaf arm must return a source boxed I# literal from its one lifted field alternative"

branchAlternative
  :: AstDoc -> LM.Identity -> LM.Identity -> [AstAlt]
  -> Either String
       (LM.Identity, [AstIdent], [AstIdent], [[AstIdent]], LM.Identity, LM.Identity,
        Integer, LM.Identity, LM.Identity)
branchAlternative doc worker tycon alternatives = case
  [(constructor, fields, rhs) | AstAlt (DataAlt constructorAst) fields rhs <- alternatives
    , Just constructor <- [constructorKey constructorAst], length fields == 2] of
  [(constructor, fields, rhs)] -> do
    checkConstructor doc tycon constructor ["lifted", "lifted"]
    unless (all ((== [AstRep "lifted"]) . binderReps) fields)
      (Left "tree Branch pattern fields are not both lifted")
    (thunks, captures, maxFunction, maxDictionary, baseWord, addFunction, addDictionary) <-
      branchBody doc worker fields rhs
    pure (constructor, map binderIdent fields, thunks, captures, maxFunction,
      maxDictionary, baseWord, addFunction, addDictionary)
  _ -> Left "tree Branch arm must bind exactly two lifted child fields"

branchBody
  :: AstDoc -> LM.Identity -> [AstBinder] -> AstExpr
  -> Either String ([AstIdent], [[AstIdent]], LM.Identity, LM.Identity, Integer, LM.Identity, LM.Identity)
branchBody _doc worker fields expression = case expression of
  AstLet False [AstBind resultThunk
      (AstClosure "updatable" "current" free [] body (Just [rep]) dead)] tailExpr
    | binderReps resultThunk == [AstRep "lifted"] && rep == AstRep "lifted" && dead /= Just True -> do
        unless (free == map binderIdent fields)
          (Left "tree Branch result thunk does not capture the exact source child binders")
        (thunks, captures, maxFunction, maxDictionary) <- collectChildCalls worker body
        (baseWord, addFunction, addDictionary) <- branchAddition resultThunk tailExpr
        pure (thunks, captures, maxFunction, maxDictionary, baseWord, addFunction, addDictionary)
  _ -> Left "tree Branch arm does not produce its result through a source updatable thunk"

collectChildCalls
  :: LM.Identity -> AstExpr
  -> Either String ([AstIdent], [[AstIdent]], LM.Identity, LM.Identity)
collectChildCalls worker = go [] []
  where
    go thunks captures expression = case expression of
      AstLet False [AstBind thunk
          (AstClosure "updatable" "current" free [] body (Just [rep]) dead)] tailExpr
        | rep == AstRep "lifted" && dead /= Just True -> do
            actual <- case body of
              AstApp function [AstVar child]
                | bindingKey function == Just worker -> Right child
              _ -> Left "tree recursive thunk body is not a unary call to the source tree worker"
            unless (free == [actual] && binderReps thunk == [AstRep "lifted"])
              (Left "tree recursive thunk capture differs from its application operand")
            unless (length thunks < 2) (Left "tree Branch has more than two recursive call thunks")
            go (thunks ++ [binderIdent thunk]) (captures ++ [free]) tailExpr
      AstApp function [AstVar dictionary, AstVar left, AstVar right] -> do
        fn <- maybe (Left "tree max function identity is not fully qualified") Right (bindingKey function)
        dict <- maybe (Left "tree max dictionary identity is not fully qualified") Right (bindingKey dictionary)
        unless (LM.identName fn == "max" && LM.identModule fn == "GHC.Internal.Classes"
            && LM.identUnit fn == "ghc-internal" && LM.identName dict == "$fOrdInt"
            && LM.identUnit dict == "ghc-internal" && length thunks == 2
            && [left, right] == reverse thunks)
          (Left "tree recursive child thunks do not feed the captured Ord Int max application")
        pure (thunks, captures, fn, dict)
      _ -> Left "tree recursive thunk chain does not terminate in a three-argument max application"

branchAddition
  :: AstBinder -> AstExpr -> Either String (Integer, LM.Identity, LM.Identity)
branchAddition resultThunk expression = case expression of
  AstLet False [AstBind base (AstConRhs "current" con
      [AstLitArg (NumberLiteral "int" spelling)] ticks)]
      (AstApp function [AstVar dictionary, AstVar baseRef, AstVar resultRef])
    | binderIdent base == baseRef && constructorKey con == Just intCon
    , ticks == Nothing || ticks == Just [] -> do
        word <- signedWord spelling
        fn <- maybe (Left "tree addition function identity is not fully qualified") Right (bindingKey function)
        dict <- maybe (Left "tree addition dictionary identity is not fully qualified") Right (bindingKey dictionary)
        unless (LM.identName fn == "+" && LM.identModule fn == "GHC.Internal.Num"
            && LM.identUnit fn == "ghc-internal" && LM.identName dict == "$fNumInt"
            && LM.identUnit dict == "ghc-internal" && resultRef == binderIdent resultThunk)
          (Left "tree Branch result is not source Int addition over its recursive result thunk")
        pure (word, fn, dict)
  _ -> Left "tree Branch result is not a source I# binding followed by Int addition"

validateTreeDeclarations :: AstDoc -> HeightTreePlan -> [PendingCell] -> Either String ()
validateTreeDeclarations doc height cells = do
  let treeTycon = heightTreeTycon height
      leaf = heightTreeLeafConstructor height
      branch = heightTreeBranchConstructor height
      constructorRows = [(constructorKey con, tag, map repSpelling reps)
        | AstConstructor con tc tag _ (FieldReps reps) <- astConstructors doc
        , tyconKey tc == Just treeTycon]
  leafTag <- tagFor leaf ["lifted"]
  branchTag <- tagFor branch ["lifted", "lifted"]
  unless (leaf /= branch && leafTag /= branchTag)
    (Left "source Tree constructor declarations are missing, duplicated, or incompatible")
  let expected = [(Just leaf, leafTag, ["lifted"]), (Just branch, branchTag, ["lifted", "lifted"])]
  unless (length constructorRows == length expected
      && Set.fromList (map show constructorRows) == Set.fromList (map show expected))
    (Left "source Tree constructor declarations are missing, duplicated, or incompatible")
  unless (all supportedCell cells)
    (Left "tree entry contains a constructor outside its source Tree and Int cells")
  unless (all (all validField . pendingFields) cells)
    (Left "tree constructor field points outside the captured local cell chain")
  validateTyconTags doc height
  validateExternal doc (heightTreeMaxFunction height) 1 "class-op"
  validateExternal doc (heightTreeMaxDictionary height) 0 "other"
  validateExternal doc (heightTreeAddFunction height) 1 "class-op"
  validateExternal doc (heightTreeAddDictionary height) 0 "other"
  where
    supportedCell (PendingCell _ constructor fields)
      | constructor == intCon = fieldsAre ["int"] fields
      | constructor == heightTreeLeafConstructor height = fieldsAre ["lifted"] fields
      | constructor == heightTreeBranchConstructor height = fieldsAre ["lifted", "lifted"] fields
      | otherwise = False
    fieldsAre reps fields = reps == map fieldRep fields
    fieldRep (TreeCellRef _) = "lifted"
    fieldRep (TreeIntWord _) = "int"
    validField (TreeCellRef index) = index >= 0 && index < length cells
    validField (TreeIntWord _) = True
    tagFor wanted reps = case
      [tag | AstConstructor con tc tag _ (FieldReps fields) <- astConstructors doc
           , constructorKey con == Just wanted
           , tyconKey tc == Just (heightTreeTycon height)
           , map repSpelling fields == reps
           , tag >= 0 && tag <= 2147483647] of
      [tag] -> Right tag
      _ -> Left "source Tree constructor declarations are missing, duplicated, or incompatible"

validateTyconTags :: AstDoc -> HeightTreePlan -> Either String ()
validateTyconTags doc height = case
  [tags | AstTycon ident tags <- astTycons doc, tyconKey ident == Just (heightTreeTycon height)] of
  [tags] -> do
    unless (length tags == 2) (Left "Tree tycon tag table disagrees with source constructor identities")
    case (lookup (fullConstructorIdent (heightTreeLeafConstructor height)) tags
         ,lookup (fullConstructorIdent (heightTreeBranchConstructor height)) tags) of
      (Just leafTag, Just branchTag) | leafTag /= branchTag -> Right ()
      _ -> Left "Tree tycon tag table disagrees with source constructor identities"
  [] -> Left "source Tree tycon declaration is missing"
  _ -> Left "source Tree tycon declaration is duplicated"

validateExternal :: AstDoc -> LM.Identity -> Integer -> String -> Either String ()
validateExternal doc wanted arity details = case
  [(a, lf, ds, dead) | AstExternal ident a lf ds (Just [AstRep "lifted"]) dead <- astExternals doc,
      bindingKey ident == Just wanted] of
  [(actualArity, actualLf, actualDetails, dead)]
    | actualArity == arity && actualLf == "absent" && actualDetails == details && dead /= Just True -> Right ()
  [] -> Left ("tree source external is missing: " ++ LM.identityKey wanted)
  _ -> Left ("tree source external declaration is ambiguous or incompatible: " ++ LM.identityKey wanted)

heightTreeRefs :: HeightTreePlan -> [LM.Identity]
heightTreeRefs plan = [heightTreeFunction plan, heightTreeMaxFunction plan,
  heightTreeMaxDictionary plan, heightTreeAddFunction plan, heightTreeAddDictionary plan]

checkConstructor :: AstDoc -> LM.Identity -> LM.Identity -> [String] -> Either String ()
checkConstructor doc tycon constructor reps = do
  unless (LM.identEntity constructor == "constructor" && LM.identUnit constructor == LM.identUnit tycon
      && LM.identModule constructor == LM.identModule tycon
      && LM.identNs constructor == "d")
    (Left "Tree case constructor does not belong to its captured source tycon")
  case [map repSpelling fields
      | AstConstructor con tc _ arity (FieldReps fields) <- astConstructors doc
      , constructorKey con == Just constructor, tyconKey tc == Just tycon
      , arity == toInteger (length reps)] of
    [fields] | fields == reps -> Right ()
    _ -> Left "Tree case constructor layout disagrees with its source declaration"

bindingKey :: AstIdent -> Maybe LM.Identity
bindingKey (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal)
  | not (null unit) && not (null modul) && not (null name)
  , maybe True (\value -> value >= 0 && value <= 2147483647) ordinal =
      Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
bindingKey _ = Nothing

constructorKey :: AstIdent -> Maybe LM.Identity
constructorKey (AstIdent ConstructorEntity (Just unit) (Just modul) "d" name parent Nothing)
  | not (null unit) && not (null modul) && not (null name) =
      Just (LM.Identity "constructor" unit modul name "d" Nothing parent)
constructorKey _ = Nothing

tyconKey :: AstIdent -> Maybe LM.Identity
tyconKey (AstIdent TyconEntity (Just unit) (Just modul) "t" name parent Nothing)
  | not (null unit) && not (null modul) && not (null name) =
      Just (LM.Identity "tycon" unit modul name "t" Nothing parent)
tyconKey _ = Nothing

fullConstructorIdent :: LM.Identity -> AstIdent
fullConstructorIdent ident = AstIdent ConstructorEntity (Just (LM.identUnit ident))
  (Just (LM.identModule ident)) (LM.identNs ident) (LM.identName ident)
  (LM.identParent ident) Nothing

validLocal :: AstIdent -> Bool
validLocal (AstIdent BindingEntity Nothing Nothing "v" name _ ordinal) =
  not (null name) && maybe True (\value -> value >= 0 && value <= 2147483647) ordinal
validLocal _ = False

atMay :: [a] -> Int -> Maybe a
atMay _ index | index < 0 = Nothing
atMay xs index = case drop index xs of
  one : _ -> Just one
  [] -> Nothing

readInteger :: String -> Maybe Integer
readInteger spelling = case reads spelling of
  [(value, "")] -> Just value
  _ -> Nothing

signedWord :: String -> Either String Integer
signedWord spelling = do
  value <- maybe (Left "tree I# source word is malformed") Right (readInteger spelling)
  unless (value >= negate (2 ^ (63 :: Int)) && value < 2 ^ (63 :: Int))
    (Left "tree I# source word exceeds signed-64-bit range")
  pure value

intCon :: LM.Identity
intCon = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing
