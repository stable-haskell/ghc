-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-derived plan for a direct reentrant constructor worker.
--
-- This profile accepts one or two lifted source formals returned directly
-- as the fields of the source DataCon. It does not select by worker name and
-- does not allocate method labels or Info indices.
module ModuleConstructorWorkerPlan
  ( ConstructorWorkerPlan
  , workerEntry
  , workerOwner
  , workerConstructor
  , workerConstructorIndex
  , workerConstructorTag
  , workerFormals
  , workerArity
  , workerConstructorRows
  , constructorWorkerShape
  , lowerConstructorWorkerPlan
  , emitConstructorWorkerBody
  ) where

import Control.Monad (unless)
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import FinishedMethod (FinishedOp (..))
import Jstg.Ast
  ( AstArg (AstVar)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstConstructor (AstConstructor)
  , AstDoc (..)
  , AstExpr (AstCon)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstRep (AstRep)
  , AstRhs (AstClosure)
  , AstTycon (AstTycon)
  , ConstructorLayout (FieldReps, UnboxedLayout)
  , Entity (BindingEntity, ConstructorEntity, TyconEntity)
  , astItems
  )

-- Note [B3 Plan Fp Mod Perf]: see 'ModuleGlobalRefs' for the full
-- note. 'AstIdent' and 'LM.Identity' carry no 'Ord' instance, so tag
-- agreement and formal-distinctness probes ride keyed 'Set.size'
-- checks and a strict single-pass distinctness fold (@O(N log N)@,
-- same verdicts as the old @nub@\/quadratic scans).

-- | 'AstIdent' carries no 'Ord' instance; probe and dedup on its
-- exact identity key (See Note [B3 Plan Fp Mod Perf]).
astIdentKey :: AstIdent -> (Int, Maybe String, Maybe String, String, String, Maybe String, Maybe Integer)
astIdentKey i =
  ( entityCode (identEntity i), identUnit i, identModule i
  , identNamespace i, identName i, identParent i, identOrdinal i
  )
  where
    entityCode BindingEntity = 0
    entityCode ConstructorEntity = 1
    entityCode TyconEntity = 2

-- | Keyed tag for @(identity, tag)@ rows: the canonical link key plus
-- the numeric tag (See Note [B3 Plan Fp Mod Perf]).
tagKey :: (LM.Identity, Integer) -> (String, Integer)
tagKey (ident_, tag) = (LM.identityKey ident_, tag)

data ConstructorWorkerPlan = ConstructorWorkerPlan
  LM.Identity String LM.Identity Int Int [AstIdent]
  deriving (Eq, Show)

workerEntry :: ConstructorWorkerPlan -> LM.Identity
workerEntry (ConstructorWorkerPlan entry _ _ _ _ _) = entry

workerOwner :: ConstructorWorkerPlan -> String
workerOwner (ConstructorWorkerPlan _ owner _ _ _ _) = owner

workerConstructor :: ConstructorWorkerPlan -> LM.Identity
workerConstructor (ConstructorWorkerPlan _ _ constructor _ _ _) = constructor

workerConstructorIndex :: ConstructorWorkerPlan -> Int
workerConstructorIndex (ConstructorWorkerPlan _ _ _ index _ _) = index

workerConstructorTag :: ConstructorWorkerPlan -> Int
workerConstructorTag (ConstructorWorkerPlan _ _ _ _ tag _) = tag

workerFormals :: ConstructorWorkerPlan -> [AstIdent]
workerFormals (ConstructorWorkerPlan _ _ _ _ _ formals) = formals

workerArity :: ConstructorWorkerPlan -> Int
workerArity = length . workerFormals

workerConstructorRows :: AstDoc -> Either String [LM.Constructor]
workerConstructorRows doc = mapM sourceRow (astConstructors doc)
  where
    sourceRow (AstConstructor ident_ _ tag _ (FieldReps reps)) = do
      full <- maybe (Left "source DataCon identity is not fully qualified") Right (toIdentity ident_)
      unless (tag >= 0 && tag <= 2147483647)
        (Left "source DataCon tag exceeds the FinishedMethod operand range")
      pure (LM.Constructor full (fromInteger tag) (map repText reps))
    sourceRow (AstConstructor _ _ _ _ (UnboxedLayout shape)) =
      Left ("constructor-worker source has an unboxed DataCon: " ++ shape)
    repText (AstRep spelling) = spelling

constructorWorkerShape :: AstDoc -> LM.Identity -> Bool
constructorWorkerShape doc entry = case workerConstructorRows doc >>= (\rows ->
    lowerConstructorWorkerPlan doc rows entry) of
  Right _ -> True
  Left _ -> False

-- | Match the full inventoried binding identity, exact DataCon row, source
-- formal order and all constructor-table positions from the caller's row.
lowerConstructorWorkerPlan
  :: AstDoc -> [LM.Constructor] -> LM.Identity -> Either String ConstructorWorkerPlan
lowerConstructorWorkerPlan doc requestConstructors entry = do
  unless (LM.identEntity entry == "binding" && LM.identUnit entry == astUnit doc
      && LM.identModule entry == astModule doc && LM.identNs entry == "v"
      && not (null (LM.identName entry)))
    (Left "constructor-worker entry is outside the source module inventory")
  (formals, con) <- sourceWorker
  sourceRows <- workerConstructorRows doc
  unless (requestConstructors == sourceRows)
    (Left "request constructor rows/order disagree with all source DataCons")
  (tycon, sourceTag, reps) <- sourceConstructor con
  unless (length reps == length formals && reps == replicate (length formals) "lifted")
    (Left "constructor-worker DataCon fields are not its lifted formals in source order")
  tyconTags <- case [(tags) | AstTycon id_ tags <- astTycons doc, toIdentity id_ == Just tycon] of
    [tags] -> Right tags
    [] -> Left "constructor-worker DataCon has no unique source TyCon"
    _ -> Left "constructor-worker TyCon declaration is duplicated"
  let expectedTags =
        [(identity, fromInteger tag) | AstConstructor conId conTycon tag _ _ <- astConstructors doc
          , toIdentity conTycon == Just tycon
          , Just identity <- [toIdentity conId]]
  actualTags <- (mapM (\(conId, tag) -> do
      full <- maybe (Left "source TyCon constructor identity is not fully qualified") Right (toIdentity conId)
      pure (full, fromInteger tag)) tyconTags :: Either String [(LM.Identity, Integer)])
  let expectedTagSet = Set.fromList (map tagKey expectedTags)
  unless (length actualTags == length expectedTags && all (`Set.member` expectedTagSet) (map tagKey actualTags)
      && Set.size (Set.fromList (map tagKey actualTags)) == length actualTags)
    (Left "source TyCon tags disagree with source constructor declarations")
  let matches = [index | (index, row) <- zip [0..] requestConstructors,
        LM.ctorId row == con]
  index <- case matches of
    [one] -> Right one
    [] -> Left "request constructor table lacks the full source DataCon identity"
    _ -> Left "request constructor table duplicates the full source DataCon identity"
  unless (index <= 2147483647)
    (Left "constructor-worker DataCon index exceeds the FinishedMethod operand range")
  row <- atConstructor index requestConstructors
  unless (LM.ctorTag row == fromInteger sourceTag && LM.ctorFieldReps row == reps)
    (Left "request DataCon tag/layout disagrees with its source declaration")
  let owner = "hs/" ++ astUnit doc ++ "/" ++ map moduleSlash (astModule doc)
  pure (ConstructorWorkerPlan entry owner con index (fromInteger sourceTag) formals)
  where
    sourceWorker = case
      [(recursive, length binds, binder, rhs)
      | AstBindGroup recursive binds <- astItems doc
      , AstBind binder rhs <- binds
      , toIdentity (binderIdent binder) == Just entry] of
      [(False, 1, binder, AstClosure "reentrant" "dont-care" [] formals
          (AstCon con args []) (Just [AstRep "lifted"]) dead)] -> do
        unless (binderReps binder == [AstRep "lifted"] && dead /= Just True)
          (Left "constructor worker must be a non-dead-end lifted closure")
        unless (length formals >= 1 && length formals <= 2)
          (Left "constructor worker needs one or two lifted source formals")
        let formalIds = map binderIdent formals
        unless (all liftedFormal formals && distinct formalIds)
          (Left "constructor worker formals must be distinct local lifted bindings")
        unless (map asVariable args == map Just formalIds)
          (Left "constructor worker body must return its lifted formals in source order")
        unless (length args == length formalIds)
          (Left "constructor worker source constructor arity differs from its formals")
        conId <- maybe (Left "constructor-worker body DataCon is not fully qualified") Right
          (toIdentity con)
        pure (formalIds, conId)
      [] -> Left "constructor-worker entry is missing from source inventory"
      _ -> Left "constructor-worker entry is duplicated or outside the direct reentrant shape"

    sourceConstructor wanted = case
      [(tycon, tag, arity, map repText reps)
      | AstConstructor con tycon tag arity (FieldReps reps) <- astConstructors doc
      , toIdentity con == Just wanted] of
      [(tycon, tag, arity, reps)]
        | arity == toInteger (length reps) -> do
            fullTycon <- maybe (Left "source DataCon TyCon identity is not fully qualified") Right (toIdentity tycon)
            Right (fullTycon, tag, reps)
      [] -> Left "source DataCon declaration is missing or unboxed"
      _ -> Left "source DataCon declaration is duplicated or has invalid rep arity"

    liftedFormal (AstBinder ident_ [AstRep "lifted"] _) = validLocal ident_
    liftedFormal _ = False

    -- | Strict single-pass distinctness over the identity key:
    -- @O(N log N)@, same verdict as the old quadratic 'notElem'
    -- scan (See Note [B3 Plan Fp Mod Perf]).
    distinct = go Set.empty
      where
        go _ [] = True
        go seen (ident_ : rest) =
          let k = astIdentKey ident_
          in if k `Set.member` seen
            then False
            else go (Set.insert k seen) rest

    asVariable (AstVar ident_) = Just ident_
    asVariable _ = Nothing

    -- | Total strict row selection: pattern-matched walk over the
    -- request constructor table with total cases.
    atConstructor :: Int -> [LM.Constructor] -> Either String LM.Constructor
    atConstructor n rows
      | n < 0 = Left "constructor-worker table index is negative"
      | otherwise = go n rows
     where
      go _ [] = Left "request constructor table lacks the full source DataCon identity"
      go 0 (row : _) = Right row
      go k (_ : ys) = let k' = k - 1 in k' `seq` go k' ys

    repText (AstRep spelling) = spelling

    moduleSlash '.' = '/'
    moduleSlash c = c

-- | Emit a complete FUNCTION method body. The constructed result is published
-- in Fiber.r[0] before charging/clearing, then the stale REF bank is cleared
-- before returning Abi.RETURN. No callback, scheduler transfer or branch is
-- permitted after the allocation.
emitConstructorWorkerBody :: ConstructorWorkerPlan -> [FinishedOp]
emitConstructorWorkerBody plan =
  allocation ++ publish ++ charge ++ clearStale ++ [FLdcInt 2, FIReturn]
  where
    owner = workerOwner plan
    constructor = constructorClass (workerArity plan)
    constructorArgs = concat
      [ [ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
        , FLdcInt index, FArrayLoad]
      | index <- [0 .. workerArity plan - 1]
      ]
    allocation =
      [ FNew constructor, FDup, FLoadRef 0
      , FGetField owner "cons" "[Lghcjvm/rts/Info;"
      , FLdcInt (workerConstructorIndex plan), FArrayLoad
      ] ++ constructorArgs ++
      [ FInvokeSpecial constructor "<init>" (constructorDescriptor (workerArity plan))
      , FStoreRef 2
      ]
    publish =
      [ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
      , FLdcInt 0, FLoadRef 2, FArrayStore
      ]
    charge =
      [ FLoadRef 1, FLoadRef 0, FGetField owner "cons" "[Lghcjvm/rts/Info;"
      , FLdcInt (workerConstructorIndex plan), FArrayLoad
      , FInvokeStatic "ghcjvm.rts.HeapClosureOps" "constructorSizeWords"
          "(Lghcjvm/rts/Info;)I"
      , FI2L, FLdcLong 8, FLMul
      , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess"
          "(Lghcjvm/rts/Fiber;J)V"
      ]
    clearStale = concat
      [ [ FLoadRef 1, FLdcInt index
        , FInvokeVirtual "ghcjvm.rts.Fiber" "takeR" "(I)Ljava/lang/Object;"
        , FStoreRef 2
        ]
      | index <- [1..63]
      ]

    constructorClass 1 = "ghcjvm.rts.Con$R1"
    constructorClass _ = "ghcjvm.rts.Con$R2"

    constructorDescriptor 1 = "(Lghcjvm/rts/Info;Ljava/lang/Object;)V"
    constructorDescriptor _ = "(Lghcjvm/rts/Info;Ljava/lang/Object;Ljava/lang/Object;)V"


toIdentity :: AstIdent -> Maybe LM.Identity
toIdentity (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal)
  | not (null unit) && not (null modul) && not (null name) =
      Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
toIdentity (AstIdent ConstructorEntity (Just unit) (Just modul) "d" name parent ordinal)
  | not (null unit) && not (null modul) && not (null name) =
      Just (LM.Identity "constructor" unit modul name "d" (fmap fromInteger ordinal) parent)
toIdentity (AstIdent TyconEntity (Just unit) (Just modul) "t" name parent ordinal)
  | not (null unit) && not (null modul) && not (null name) =
      Just (LM.Identity "tycon" unit modul name "t" (fmap fromInteger ordinal) parent)
toIdentity _ = Nothing

validLocal :: AstIdent -> Bool
validLocal (AstIdent BindingEntity Nothing Nothing "v" name parent (Just ordinal)) =
  not (null name) && parent == Nothing && 0 <= ordinal && ordinal <= 2147483647
validLocal _ = False
