-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound plan for the captured lazy cyclic-list @take@ entry.
--
-- This module describes source-owned private paths and two generic Apply
-- spines. It emits no wire, bytecode, RTS representation, or runtime state.
-- The source-named static cycle remains a top-level constructor definition
-- for the existing Linker SCC/holder protocol.
module ModuleLazyListTakePlan
  ( LazyListTakePlan (..)
  , SourcePathStep (..)
  , PrivateThunkKind (..)
  , ApplySpine (..)
  , ApplyArgument (..)
  , lowerLazyListTakePlan
  , lazyListTakeShape
  , lazyListTakeSourceShape
  , lazyListTakeSourceConstructors
  ) where

import Control.Monad (unless)
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import Jstg.Ast

-- Note [B3 Plan Fp Mod Perf]: see 'ModuleGlobalRefs' for the full
-- note. Reference dedup over keyless 'LM.Identity' rides
-- 'LM.identityKey' through keyed order-preserving dedup (@O(N log N)@,
-- byte-identical output).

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

data ApplyArgument
  = StaticBinding LM.Identity
  | PrivateThunk AstIdent
  | LocalConstructor AstIdent
  deriving (Eq, Show)

data ApplySpine = ApplySpine
  { applySpineCallee :: LM.Identity
  , applySpineArguments :: [ApplyArgument]
  } deriving (Eq, Show)

-- | AST path operations, distinct from generated method labels or wire paths.
data SourcePathStep = LetRhsAt Int | LetBody
  deriving (Eq, Show)

data PrivateThunkKind = ClosedOrdinaryThunk0
  deriving (Eq, Show)

data LazyListTakePlan = LazyListTakePlan
  { lazyListTakeEntry :: LM.Identity
  , lazyListTakeOwnerPath :: [Int]
  , lazyListTakePrivateThunk :: AstIdent
  -- Existing @private_infos0@ paths name the allocating Let node, not its RHS.
  , lazyListTakePrivatePath :: [Int]
  -- This typed path is the separate AST traversal from that Let RHS.
  , lazyListTakePrivateSourcePath :: [SourcePathStep]
  , lazyListTakePrivateKind :: PrivateThunkKind
  , lazyListTakeIntCell :: AstIdent
  , lazyListTakeIntCellSourcePath :: [SourcePathStep]
  , lazyListTakeIntWord :: Integer
  , lazyListTakeIntConstructor :: LM.Identity
  , lazyListTakeIntConstructorIndex :: Int
  , lazyListTakeListConstructor :: LM.Identity
  , lazyListTakeCycleHead :: LM.Identity
  , lazyListTakeCycleTail :: LM.Identity
  , lazyListTakeSpines :: [ApplySpine]
  , lazyListTakeRefs :: [LM.Identity]
  } deriving (Eq, Show)

-- | Source-only check; callers still bind placement, request tables, and
-- private Info rows through their existing exact request interfaces.
lazyListTakeShape :: AstDoc -> [LM.Constructor] -> LM.Identity -> Bool
lazyListTakeShape doc constructors entry = case lowerLazyListTakePlan doc constructors entry of
  Right _ -> True
  Left _ -> False

-- | Lower the bounded closed CAF, one ordinary closed THUNK0, one local
-- signed-64-bit @I#@ cell, and a source-named static lazy-list knot.
lazyListTakeSourceShape :: AstDoc -> LM.Identity -> Bool
lazyListTakeSourceShape doc = lazyListTakeShape doc (lazyListTakeSourceConstructors doc)

lowerLazyListTakePlan
  :: AstDoc -> [LM.Constructor] -> LM.Identity -> Either String LazyListTakePlan
lowerLazyListTakePlan doc requestConstructors wanted = do
  unless (LM.identEntity wanted == "binding" && LM.identNs wanted == "v"
      && LM.identUnit wanted == astUnit doc && LM.identModule wanted == astModule doc
      && LM.identOrd wanted /= Nothing)
    (Left "lazy-list-take entry identity is outside the source module")
  validateConstructors
  unless (requestConstructors == lazyListTakeSourceConstructors doc)
    (Left "lazy-list-take request constructors disagree with source order")
  (entryBinder, entryRhs) <- uniqueTop wanted
  unless (binderReps entryBinder == [lifted] && binderExported entryBinder == Just False)
    (Left "lazy-list-take entry must be a private lifted top binding")
  entryBody <- case entryRhs of
    AstClosure "updatable" "caf" [] [] body (Just [AstRep "lifted"]) dead
      | dead /= Just True -> Right body
    _ -> Left "lazy-list-take owner is not a closed updatable lifted CAF"
  (thunkBinder, thunkRhs, entrySpine) <- case entryBody of
    AstLet False [AstBind binder rhs@AstClosure{}] tailExpr -> do
      spine <- lengthSpine tailExpr (binderIdent binder)
      Right (binder, rhs, spine)
    _ -> Left "lazy-list-take owner must bind one ordinary thunk before length"
  unless (binderReps thunkBinder == [lifted] && binderExported thunkBinder == Nothing
      && localIdentity (binderIdent thunkBinder))
    (Left "lazy-list-take private thunk binder is not one lifted local identity")
  thunkBody <- case thunkRhs of
    AstClosure "updatable" "current" [] [] body (Just [AstRep "lifted"]) dead
      | dead /= Just True -> Right body
    _ -> Left "lazy-list-take local value is not a closed ordinary updatable THUNK0"
  (intBinder, intWord, takeSpine, cycleTailFromTake) <- case thunkBody of
    AstLet False [AstBind binder (AstConRhs "current" con [AstLitArg literal] ticks)] tailExpr -> do
      unless (ticks == Nothing || ticks == Just [])
        (Left "lazy-list-take I# cell has unsupported ticks")
      constructor <- fullConstructorE "I# constructor" con
      unless (constructor == intConstructor)
        (Left "lazy-list-take local cell is not source GHC.Internal.Types.I#")
      word <- case literal of
        NumberLiteral "int" text -> maybe (Left "lazy-list-take I# literal is not an integer") Right (readMaybeInt text)
        _ -> Left "lazy-list-take I# payload is not an INT literal"
      (spine, cycleTail) <- takeSpineFor tailExpr (binderIdent binder)
      Right (binder, word, spine, cycleTail)
    _ -> Left "lazy-list-take private thunk must allocate one I# before take"
  unless (binderReps intBinder == [lifted] && binderExported intBinder == Nothing
      && localIdentity (binderIdent intBinder))
    (Left "lazy-list-take I# binder is not a lifted source-local identity")
  unless (signed64 intWord)
    (Left "lazy-list-take local I# literal is outside signed 64-bit range")
  (cycleHead, cycleTail) <- validateCycle cycleTailFromTake
  intIndex <- sourceIntIndex
  let orderedRefs = ordNubOn LM.identityKey
        [ applySpineCallee entrySpine
        , dictionaryId
        , applySpineCallee takeSpine
        , cycleTail
        ]
  pure LazyListTakePlan
    { lazyListTakeEntry = wanted
    , lazyListTakeOwnerPath = []
    , lazyListTakePrivateThunk = binderIdent thunkBinder
    , lazyListTakePrivatePath = []
    , lazyListTakePrivateSourcePath = [LetRhsAt 0]
    , lazyListTakePrivateKind = ClosedOrdinaryThunk0
    , lazyListTakeIntCell = binderIdent intBinder
    , lazyListTakeIntCellSourcePath = [LetRhsAt 0, LetBody, LetRhsAt 0]
    , lazyListTakeIntWord = intWord
    , lazyListTakeIntConstructor = intConstructor
    , lazyListTakeIntConstructorIndex = intIndex
    , lazyListTakeListConstructor = listConstructor
    , lazyListTakeCycleHead = cycleHead
    , lazyListTakeCycleTail = cycleTail
    , lazyListTakeSpines = [entrySpine, takeSpine]
    , lazyListTakeRefs = orderedRefs
    }
  where
    lifted = AstRep "lifted"
    intConstructor = bindingConstructor "I#"
    listConstructor = bindingConstructor ":"
    lengthId = externalBinding "GHC.Internal.Data.Foldable" "length"
    dictionaryId = externalBinding "GHC.Internal.Data.Foldable" "$fFoldableList"
    takeId = externalBinding "GHC.Internal.List" "take"

    externalBinding modul name =
      LM.Identity "binding" "ghc-internal" modul name "v" Nothing Nothing
    bindingConstructor name =
      LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" name "d" Nothing Nothing

    uniqueTop key = case
      [(binder, rhs) | AstBindGroup _ binds <- astItems doc
                     , AstBind binder rhs <- binds
                     , fullBinding (binderIdent binder) == Just key] of
      [one] -> Right one
      [] -> Left ("lazy-list-take source binding is missing: " ++ LM.prettyIdentity key)
      _ -> Left ("lazy-list-take source binding is duplicated: " ++ LM.prettyIdentity key)

    lengthSpine expr thunk = case expr of
      AstApp fun [AstVar dictionary, AstVar value] -> do
        callee <- fullIdentity "length callee" fun
        dict <- fullIdentity "length dictionary" dictionary
        unless (callee == lengthId && dict == dictionaryId && value == thunk)
          (Left "lazy-list-take owner does not apply Foldable List length to its private thunk")
        checkExternal lengthId 1 "absent" "class-op"
        checkExternal dictionaryId 0 "absent" "other"
        Right (ApplySpine lengthId [StaticBinding dictionaryId, PrivateThunk thunk])
      _ -> Left "lazy-list-take owner tail is not the captured length application"

    takeSpineFor expr intLocal = case expr of
      AstApp fun [AstVar value, AstVar cycleValue] -> do
        callee <- fullIdentity "take callee" fun
        cycleKey <- fullBindingE "take cycle argument" cycleValue
        unless (callee == takeId && value == intLocal
            && sameModuleBinding cycleKey)
          (Left "lazy-list-take thunk body does not apply take to its I# cell and a source-local static list")
        checkExternal takeId 0 "absent" "other"
        Right (ApplySpine takeId [LocalConstructor intLocal, StaticBinding cycleKey], cycleKey)
      _ -> Left "lazy-list-take thunk tail is not a two-reference take application"

    validateCycle cycleTail = do
      unless (sameModuleBinding cycleTail)
        (Left "lazy-list-take recursive static identity is outside the source module")
      cycleGroups <- case
        [(rec, length binds, binder, rhs) | AstBindGroup rec binds <- astItems doc
          , AstBind binder rhs <- binds
          , fullBinding (binderIdent binder) == Just cycleTail] of
        [one] -> Right [one]
        [] -> Left "lazy-list-take take operand does not name a source static binding"
        _ -> Left "lazy-list-take take operand names a duplicated source static binding"
      case cycleGroups of
        [(True, 1, cycleBinder, AstConRhs "dont-care" con
          [AstVar headValue, AstVar tailValue] ticks)] -> do
          constructor <- fullConstructorE "list constructor" con
          headKey <- fullBindingE "cycle head" headValue
          tailKey <- fullBindingE "cycle tail" tailValue
          unless (binderReps cycleBinder == [lifted] && constructor == listConstructor
              && headKey /= cycleTail && tailKey == cycleTail
              && (ticks == Nothing || ticks == Just []))
            (Left "lazy-list-take static list is not a source constructor knot with a self-tail")
          (headBinder, headRhs) <- uniqueTop headKey
          let headGroups =
                [(rec, length binds) | AstBindGroup rec binds <- astItems doc
                  , AstBind binder _ <- binds
                  , fullBinding (binderIdent binder) == Just headKey]
          unless (headGroups == [(False, 1)] && binderReps headBinder == [lifted]
              && sameModuleBinding headKey)
            (Left "lazy-list-take cycle head is not one source non-recursive lifted static")
          case headRhs of
            AstConRhs "dont-care" headCon [AstLitArg literal] headTicks -> do
              headConstructor <- fullConstructorE "cycle head I#" headCon
              headWord <- case literal of
                NumberLiteral "int" spelling -> maybe
                  (Left "lazy-list-take cycle head I# is not an integer") Right (readMaybeInt spelling)
                _ -> Left "lazy-list-take cycle head payload is not an INT literal"
              unless (headConstructor == intConstructor && signed64 headWord
                  && (headTicks == Nothing || headTicks == Just []))
                (Left "lazy-list-take cycle head is not a source signed-64-bit I# static")
              pure (headKey, cycleTail)
            _ -> Left "lazy-list-take cycle head is not an I# constructor static"
        _ -> Left "lazy-list-take list static is not one recursive constructor definition"

    sameModuleBinding ident = LM.identEntity ident == "binding"
      && LM.identNs ident == "v" && LM.identUnit ident == astUnit doc
      && LM.identModule ident == astModule doc && LM.identOrd ident /= Nothing

    validateConstructors = do
      let intRows = [(tag, arity, layout) | AstConstructor ident _ tag arity layout <- astConstructors doc
                     , fullConstructor ident == Just intConstructor]
          consRows = [(tag, arity, layout) | AstConstructor ident _ tag arity layout <- astConstructors doc
                      , fullConstructor ident == Just listConstructor]
          nilConstructor = bindingConstructor "[]"
          intTycon = tycon "Int"
          listTycon = tycon "List"
      unless (intRows == [(1, 1, FieldReps [AstRep "int"])]
          && consRows == [(2, 2, FieldReps [lifted, lifted])])
        (Left "lazy-list-take source Int/List constructor declarations are missing or incompatible")
      let declaredTags = map (\(con, tag) -> (fullConstructor con, tag))
          intTags = [declaredTags tags | AstTycon ident tags <- astTycons doc,
                      fullTycon ident == Just intTycon]
          listTags = [declaredTags tags | AstTycon ident tags <- astTycons doc,
                       fullTycon ident == Just listTycon]
      unless (intTags == [[(Just intConstructor, 1)]]
          && listTags == [[(Just nilConstructor, 1), (Just listConstructor, 2)]])
        (Left "lazy-list-take source Int/List tycon tag declarations disagree")

    sourceIntIndex = do
      let constructors = lazyListTakeSourceConstructors doc
          indexes = [index | (index, row) <- zip [0..] constructors, LM.ctorId row == intConstructor]
      case indexes of
        [index] | index <= 2147483647 -> Right index
        [] -> Left "lazy-list-take source constructor table lacks I#"
        _ -> Left "lazy-list-take source constructor table duplicates I#"

    checkExternal wantedExternal arity lf details = case
      [(actualArity, actualLf, actualDetails, reps, dead)
      | AstExternal ident actualArity actualLf actualDetails reps dead <- astExternals doc
      , fullBinding ident == Just wantedExternal] of
      [(actualArity, actualLf, actualDetails, Just [AstRep "lifted"], dead)]
        | actualArity == arity && actualLf == lf && actualDetails == details
        && dead /= Just True -> Right ()
      [] -> Left ("lazy-list-take external declaration is missing: " ++ LM.prettyIdentity wantedExternal)
      _ -> Left ("lazy-list-take external declaration is ambiguous or incompatible: " ++ LM.prettyIdentity wantedExternal)

    fullIdentity label ident = maybe (Left ("lazy-list-take " ++ label ++ " lacks a full identity")) Right (fullBinding ident)
    fullBindingE = fullIdentity
    fullConstructorE label ident = maybe (Left ("lazy-list-take " ++ label ++ " lacks a full identity")) Right (fullConstructor ident)

readMaybeInt :: String -> Maybe Integer
readMaybeInt text = case reads text of
  [(value, "")] -> Just value
  _ -> Nothing

signed64 :: Integer -> Bool
signed64 value = value >= negate (2 ^ (63 :: Int)) && value < 2 ^ (63 :: Int)

fullBinding :: AstIdent -> Maybe LM.Identity
fullBinding (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal)
  | not (null unit) && not (null modul) && not (null name) =
      Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
fullBinding _ = Nothing

localIdentity :: AstIdent -> Bool
localIdentity (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)) =
  not (null name) && ordinal >= 0 && ordinal <= 2147483647
localIdentity _ = False

-- | Constructor rows are projected from the actual document in source order.
lazyListTakeSourceConstructors :: AstDoc -> [LM.Constructor]
lazyListTakeSourceConstructors doc =
  [ LM.Constructor identity (fromInteger tag) (map repSpelling reps)
  | AstConstructor ident _ tag _ (FieldReps reps) <- astConstructors doc
  , Just identity <- [fullConstructor ident]
  , tag >= 0 && tag <= 2147483647
  ]

fullConstructor :: AstIdent -> Maybe LM.Identity
fullConstructor (AstIdent ConstructorEntity (Just unit) (Just modul) "d" name parent Nothing)
  | not (null unit) && not (null modul) && not (null name) =
      Just (LM.Identity "constructor" unit modul name "d" Nothing parent)
fullConstructor _ = Nothing

tycon :: String -> LM.Identity
tycon name = LM.Identity "tycon" "ghc-internal" "GHC.Internal.Types" name "t" Nothing Nothing

fullTycon :: AstIdent -> Maybe LM.Identity
fullTycon (AstIdent TyconEntity (Just unit) (Just modul) "t" name parent Nothing)
  | not (null unit) && not (null modul) && not (null name) =
      Just (LM.Identity "tycon" unit modul name "t" Nothing parent)
fullTycon _ = Nothing
