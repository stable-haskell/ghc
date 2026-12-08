-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound plan and physical allocation fragment for a literal
-- @[Int]@ assembled from local @I#@ and @:@ constructor bindings.
--
-- This module does not select an entry by its generated name and does not
-- allocate method labels or Info indices. A caller supplies the inventoried
-- entry and the exact request constructor/static tables. Fresh cells are
-- held in two physical Fiber reference scratch registers before another cell
-- is allocated. Those values are not saved THUNK0 frame roots: this lane
-- relies on its bounded no-dispatcher-poll profile, then transfers the final
-- list through an explicit generic Apply frame.
module ModuleListConstructorLetLower
  ( ListConstructorLet
  , listLetEntry
  , listLetOwner
  , listLetCells
  , listLetTailCallee
  , listLetDictionary
  , listLetResult
  , listLetNil
  , listLetMaxLocals
  , ListCell (..)
  , ListCellField (..)
  , listConstructorLetShape
  , listConstructorLetRefs
  , lowerListConstructorLet
  , emitListConstructorLet
  , listLast
  ) where

import Control.Monad (unless, when)
import qualified LinkMetadata as LM
import FinishedMethod (FinishedOp (..))
import Jstg.Ast
import ModuleApplyTailLower (staticWordLiteral)

-- | Source-only shape predicate for a producer route. It does not depend on
-- placement, labels, statics or a ModuleProduce import.
listConstructorLetShape :: AstDoc -> LM.Identity -> Bool
listConstructorLetShape doc entry = case sourceConstructorRows doc of
  Left _ -> False
  Right rows -> case lowerListConstructorLet doc rows entry of
    Left _ -> False
    Right _ -> True

-- | Only the source-proven terminal globals and nullary @[]@ value need
-- module static rows. Local @I#@ and @:@ constructors resolve through cons[].
listConstructorLetRefs :: AstDoc -> LM.Identity -> Either String [LM.Identity]
listConstructorLetRefs doc entry = do
  rows <- sourceConstructorRows doc
  plan <- lowerListConstructorLet doc rows entry
  pure (deduplicate [listLetTailCallee plan, listLetDictionary plan, listLetNil plan])

sourceConstructorRows :: AstDoc -> Either String [LM.Constructor]
sourceConstructorRows doc = mapM row (astConstructors doc)
  where
    row (AstConstructor ident_ _ tag _ (FieldReps reps)) = do
      full <- maybe (Left "source constructor lacks a fully qualified identity") Right (toIdentity ident_)
      unless (tag >= 0 && tag <= 2147483647)
        (Left "source constructor tag exceeds request range")
      pure (LM.Constructor full (fromInteger tag) (map repSpelling reps))
    row (AstConstructor _ _ _ _ (UnboxedLayout shape)) =
      Left ("source constructor list contains an unboxed layout: " ++ shape)

deduplicate :: Eq a => [a] -> [a]
deduplicate [] = []
deduplicate (x:xs) = x : deduplicate (filter (/= x) xs)

-- | Total last-element probe over a cell spine: explicit recursion,
-- never the partial 'last' (INV-QUAL-004). An empty spine yields
-- 'Nothing' so the call site refuses instead of crashing.
listLast :: [a] -> Maybe a
listLast [] = Nothing
listLast [x] = Just x
listLast (_ : xs) = listLast xs

data ListCellField = CellWord Integer | CellLocal Int | CellNil
  deriving (Eq, Show)

data ListCell = ListCell
  { listCellLocal :: AstIdent
  , listCellConstructor :: LM.Identity
  , listCellIndex :: Int
  , listCellTag :: Int
  , listCellFields :: [ListCellField]
  } deriving (Eq, Show)

data ListConstructorLet = ListConstructorLet
  LM.Identity String [ListCell] LM.Identity LM.Identity AstIdent LM.Identity
  deriving (Eq, Show)

listLetEntry :: ListConstructorLet -> LM.Identity
listLetEntry (ListConstructorLet entry _ _ _ _ _ _) = entry

listLetOwner :: ListConstructorLet -> String
listLetOwner (ListConstructorLet _ owner _ _ _ _ _) = owner

listLetCells :: ListConstructorLet -> [ListCell]
listLetCells (ListConstructorLet _ _ cells _ _ _ _) = cells

listLetTailCallee :: ListConstructorLet -> LM.Identity
listLetTailCallee (ListConstructorLet _ _ _ callee _ _ _) = callee

listLetDictionary :: ListConstructorLet -> LM.Identity
listLetDictionary (ListConstructorLet _ _ _ _ dictionary _ _) = dictionary

listLetResult :: ListConstructorLet -> AstIdent
listLetResult (ListConstructorLet _ _ _ _ _ result _) = result

listLetNil :: ListConstructorLet -> LM.Identity
listLetNil (ListConstructorLet _ _ _ _ _ _ nil) = nil

data Pending = Pending AstBinder LM.Identity Int [ListCellField]

-- | Admit a closed CAF whose body is a nonempty alternating chain of local
-- literal @I#@ values and two-reference list constructors, ending in the
-- source @length dictionary list@ application. The entry identity comes from
-- the caller's inventory; local compiler names are opaque identities.
lowerListConstructorLet
  :: AstDoc -> [LM.Constructor] -> LM.Identity -> Either String ListConstructorLet
lowerListConstructorLet doc constructors wanted = do
  unless (LM.identEntity wanted == "binding" && LM.identUnit wanted == astUnit doc
      && LM.identModule wanted == astModule doc && LM.identNs wanted == "v")
    (Left "list-let entry identity is outside the source module")
  (binder, rhs) <- uniqueEntry
  unless (binderReps binder == [lifted] && binderExported binder /= Just True)
    (Left "list-let entry must be an inventoried, non-exported lifted binding")
  body <- case rhs of
    AstClosure "updatable" "caf" [] [] expression (Just [rep]) dead
      | rep == lifted && dead /= Just True -> Right expression
    _ -> Left "list-let owner is not a closed lifted updatable CAF"
  (pending, tailCallee, dictionary, result) <- flatten [] [] Nothing body
  unless (not (null pending) && even (length pending) && length pending <= 64)
    (Left "list-let must have 1..32 complete I#/: pairs within the Fiber.r bank bound")
  validateListConstructors
  cells <- mapM resolveCell pending
  tailId <- fullIdentity "length callee" tailCallee
  dictionaryId <- fullIdentity "length dictionary" dictionary
  let lengthId = binding "ghc-internal" "GHC.Internal.Data.Foldable" "length"
      dictionaryExpected = binding "ghc-internal" "GHC.Internal.Data.Foldable" "$fFoldableList"
  unless (tailId == lengthId && dictionaryId == dictionaryExpected)
    (Left "list-let tail is not the source Foldable List length application")
  checkExternal lengthId 1 "absent" "class-op" [lifted]
  checkExternal dictionaryExpected 0 "absent" "other" [lifted]
  checkExternalBinding nilWorker
  validateRequestConstructors
  let entryName = "hs/" ++ astUnit doc ++ "/" ++ map slash (astModule doc)
  pure (ListConstructorLet wanted entryName cells tailId dictionaryId result nilWorker)
  where
    lifted = AstRep "lifted"
    intCon = constructor "ghc-internal" "GHC.Internal.Types" "I#"
    listCon = constructor "ghc-internal" "GHC.Internal.Types" ":"
    listTycon = tycon "ghc-internal" "GHC.Internal.Types" "List"
    intTycon = tycon "ghc-internal" "GHC.Internal.Types" "Int"
    nilId = constructor "ghc-internal" "GHC.Internal.Types" "[]"
    nilWorker = binding "ghc-internal" "GHC.Internal.Types" "[]"

    uniqueEntry = case
      [(recursive, length binds, b, r)
      | AstBindGroup recursive binds <- astItems doc
      , AstBind b r <- binds
      , toIdentity (binderIdent b) == Just wanted] of
      [(False, 1, b, r)] -> Right (b, r)
      [] -> Left "list-let source entry is missing"
      _ -> Left "list-let source entry is duplicated or belongs to an incompatible binding group"

    flatten cells scope lastHead expression = case expression of
      AstLet False [AstBind local rhs_] tailExpr -> do
        let localId = binderIdent local
        unless (binderReps local == [lifted] && binderExported local == Nothing && validLocal localId)
          (Left "list-let cell binder is not a lifted local identity")
        when (localId `elem` scope) (Left "list-let repeats a local binder identity")
        pending <- parseCell cells local rhs_ lastHead
        flatten (cells ++ [pending]) (scope ++ [localId])
          (if pendingCon pending == intCon then Just localId else lastHead) tailExpr
      AstApp fun [AstVar dict, AstVar finalList] -> do
        unless (finalList `elem` scope && maybe False (== finalList) (lastListLocal cells))
          (Left "list-let tail does not consume the final local list cell")
        finalCon <- case listLast cells of
          Just cell -> Right (pendingCon cell)
          Nothing -> Left "list-let tail is not preceded by a complete cons cell"
        unless (length cells >= 2 && finalCon == listCon)
          (Left "list-let tail is not preceded by a complete cons cell")
        pure (cells, fun, dict, finalList)
      AstLet True _ _ -> Left "recursive list-let group is outside the list-chain lane"
      AstLetNoEscape _ _ _ -> Left "let-no-escape is outside the list-chain lane"
      _ -> Left "list-let must terminate in a two-argument Foldable length application"

    parseCell cells local rhs_ lastHead = case rhs_ of
      AstConRhs "current" con args ticks
        | ticks == Nothing || ticks == Just [] -> do
            ident <- maybe (Left "list-let constructor identity is not fully qualified") Right (toIdentity con)
            if ident == intCon
              then case (args, length cells `mod` 2) of
                ([AstLitArg literal], 0) -> do
                  word <- staticWordLiteral literal
                  case literal of
                    NumberLiteral "int" _ -> pure ()
                    _ -> Left "list-let I# payload is not an INT literal"
                  pure (Pending local ident 1 [CellWord word])
                _ -> Left "list-let I# cells must alternate with cons cells and hold one literal"
              else if ident == listCon
                then case (args, length cells `mod` 2, lastHead) of
                  ([AstVar headRef, AstVar tailRef], 1, Just headId) -> do
                    unless (headRef == headId) (Left "list-let cons head is not the immediately preceding I# cell")
                    tailField <- case previousList cells of
                      Just (localIndex, previousBinder) ->
                        if tailRef == binderIdent previousBinder
                          then Right (CellLocal localIndex)
                          else Left "list-let cons tail does not retain the previous list cell"
                      _ -> if tailRef == externalIdent nilWorker
                          then Right CellNil
                          else Left "first list cons does not use the source [] constructor value"
                    pure (Pending local ident 2 [CellLocal (length cells - 1), tailField])
                  _ -> Left "list-let cons cells must follow one I# and have two ordered local fields"
                else Left "list-let constructor is outside the I# and : source subset"
        | otherwise -> Left "list-let constructor CCS/ticks are outside the current unticked form"
      _ -> Left "list-let binding RHS is not a source constructor cell"

    pendingCon (Pending _ con _ _) = con
    previousList cells = case reverse (zip [0..] cells) of
      (index, Pending b con _ _) : _ | con == listCon -> Just (index, b)
      (_, Pending _ intCon' _ _) : rest | intCon' == intCon -> case rest of
        (index, Pending b con _ _) : _ | con == listCon -> Just (index, b)
        _ -> Nothing
      _ -> Nothing
    lastListLocal cells = case reverse cells of
      Pending b con _ _ : _ | con == listCon -> Just (binderIdent b)
      _ -> Nothing
    resolveCell (Pending b con tag fields) = do
      ci <- case [n | (n,row) <- zip [0..] constructors, LM.ctorId row == con] of
        [one] | one <= 2147483647 -> Right one
        [] -> Left "request constructor table lacks a source list-cell constructor"
        _ -> Left "request constructor table duplicates or overflows a source constructor index"
      row <- case drop ci constructors of
        one : _ -> Right one
        [] -> Left "request constructor index exceeds constructor table"
      unless (LM.ctorTag row == tag && LM.ctorFieldReps row == (if con == intCon then ["int"] else ["lifted","lifted"]))
        (Left "request constructor tag/layout disagrees with a source list-cell constructor")
      pure (ListCell (binderIdent b) con ci tag fields)

    validateListConstructors = do
      let rows = [(con,tc,tag,arity,layout) | AstConstructor con tc tag arity layout <- astConstructors doc]
          intRows = [(tc,tag,arity,layout) | (con,tc,tag,arity,layout) <- rows, toIdentity con == Just intCon]
          consRows = [(tc,tag,arity,layout) | (con,tc,tag,arity,layout) <- rows, toIdentity con == Just listCon]
          nilRows = [(tc,tag,arity,layout) | (con,tc,tag,arity,layout) <- rows, toIdentity con == Just nilId]
      unless (intRows == [(toAst intTycon,1,1,FieldReps [AstRep "int"])]
          && consRows == [(toAst listTycon,2,2,FieldReps [lifted,lifted])]
          && nilRows == [(toAst listTycon,1,0,FieldReps [])])
        (Left "source Int/List constructor declarations are missing, duplicated, or incompatible")
      unless ([(tc,tags) | AstTycon tc tags <- astTycons doc, tc == toAst intTycon] ==
              [(toAst intTycon, [(toAst intCon,1)])]
          && [(tc,tags) | AstTycon tc tags <- astTycons doc, tc == toAst listTycon] ==
              [(toAst listTycon, [(toAst nilId,1),(toAst listCon,2)])])
        (Left "source Int/List tycon constructor order disagrees with source declarations")

    validateRequestConstructors = do
      rows <- mapM requestConstructor (astConstructors doc)
      unless (rows == constructors) (Left "request constructors/order do not exactly match the source document")
    requestConstructor (AstConstructor ident_ _ tag _ (FieldReps reps)) = do
      full <- maybe (Left "source constructor is missing full identity") Right (toIdentity ident_)
      pure (LM.Constructor full (fromInteger tag) (map repSpelling reps))
    requestConstructor (AstConstructor _ _ _ _ (UnboxedLayout shape)) =
      Left ("source list module has an unsupported unboxed constructor layout: " ++ shape)

    checkExternal target arity lf details reps = case
      [(arity_,lf_,details_,reps_,dead) | AstExternal ident arity_ lf_ details_ reps_ dead <- astExternals doc
        , toIdentity ident == Just target] of
      [(arity_,lf_,details_,Just reps_,dead)]
        | arity_ == arity && lf_ == lf && details_ == details
          && reps_ == reps && dead /= Just True -> Right ()
      _ -> Left ("source external is missing, duplicated or incompatible: " ++ LM.identityKey target)
    checkExternalBinding target = case
      [(arity,lf,details,reps,dead) | AstExternal ident arity lf details reps dead <- astExternals doc
        , toIdentity ident == Just target] of
      [(0,"constructor","con-worker",Just [rep],dead)] | rep == lifted && dead /= Just True -> Right ()
      _ -> Left ("source [] constructor external is missing, duplicated or incompatible")

    fullIdentity label ident = maybe (Left (label ++ " is not fully qualified")) Right (toIdentity ident)
    toAst (LM.Identity entity unit modul name ns ordinal parent) = AstIdent
      (case entity of "constructor" -> ConstructorEntity; "tycon" -> TyconEntity; _ -> BindingEntity)
      (Just unit) (Just modul) ns name parent (fmap toInteger ordinal)
    slash '.' = '/'
    slash c = c

    binding unit modul name = LM.Identity "binding" unit modul name "v" Nothing Nothing
    constructor unit modul name = LM.Identity "constructor" unit modul name "d" Nothing Nothing
    tycon unit modul name = LM.Identity "tycon" unit modul name "t" Nothing Nothing

-- | Maximum physical locals used by the emitted straight-line body: receiver,
-- Fiber, and one temporary reference. The temporary is overwritten before
-- any subsequent constructor allocation or dispatcher transfer.
listLetMaxLocals :: ListConstructorLet -> Int
listLetMaxLocals _ = 3

-- | Emit the bounded, straight-line constructor chain. During this method the
-- values in Fiber.r[0..1] are physical scratch references, not Haskell frame
-- slots described by the incoming THUNK0 Info. After each successful
-- constructor allocation, charge through the non-yielding constructor-size
-- helper and publish into the next scratch register before another allocation.
-- No dispatcher poll, callback, branch, or safe-point transfer occurs inside
-- the chain. A future allocation poll or bounce must use a materialized
-- continuation instead of extending this lane. The terminal list is first
-- pushed into its explicit REF ApplyFrame; both scratch registers are then
-- cleared before Apply.
emitListConstructorLet
  :: ListConstructorLet -> [LM.StaticEntry] -> Either String [FinishedOp]
emitListConstructorLet (ListConstructorLet _ owner cells callee dictionary result nilId) statics = do
  calleeSlot <- staticSlot callee "closure"
  dictionarySlot <- staticSlot dictionary "closure"
  nilSlot <- staticSlot nilId "static"
  let finalIndex = length cells - 1
      finalLocalSlot = if even finalIndex then 0 else 1
      reserve =
        [ FLoadRef 1, FLdcInt 0, FLdcInt 2
        , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
        , FIfNe "list_reserved"
        , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I", FIReturn
        , FLabel "list_reserved"
        ]
  allocations <- concat <$> mapM (emitCell nilSlot) (zip [0..] cells)
  let tailCode =
        [ FLoadRef 1, FLoadRef 1
        , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
        , FLdcInt finalLocalSlot, FArrayLoad
        , FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V"
        , FLoadRef 1, FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;"
        , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
        ] ++ clearRegister 0 ++ clearRegister 1 ++
        [FLoadRef 1] ++ loadStatic calleeSlot ++ loadStatic dictionarySlot ++
        [ FInvokeStatic "ghcjvm.rts.Apply" "applyRef"
            "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
        , FIReturn
        ]
  finalCell <- case listLast cells of
    Just cell -> Right cell
    Nothing -> Left "list-let final local changed after source proof"
  unless (result == listCellLocal finalCell) (Left "list-let final local changed after source proof")
  pure (reserve ++ allocations ++ tailCode)
  where
    staticSlot wanted kind = case
      [(ix, LM.staticEntryKind row) | (ix,row) <- zip [0..] statics, LM.staticEntryId row == wanted] of
      [(ix,actual)] | actual == kind && ix <= 2147483647 -> Right ix
      [] -> Left ("request statics lack list-let terminal value " ++ LM.identityKey wanted)
      _ -> Left ("request statics duplicate or misclassify list-let terminal value " ++ LM.identityKey wanted)

    emitCell nilSlot (index, cell) = do
      let (className, descriptor, fields) = case listCellFields cell of
            [CellWord word] -> ("ghcjvm.rts.Con$W1", "(Lghcjvm/rts/Info;J)V", [FLdcLong word])
            [CellLocal headSlot, tailField] -> ("ghcjvm.rts.Con$R2",
              "(Lghcjvm/rts/Info;Ljava/lang/Object;Ljava/lang/Object;)V",
              loadRoot headSlot ++ loadListTail nilSlot tailField)
            _ -> ("", "", [])
          targetRoot = index `mod` 2
          allocate =
            [FNew className, FDup, FLoadRef 0,
             FGetField owner "cons" "[Lghcjvm/rts/Info;",
             FLdcInt (listCellIndex cell), FArrayLoad]
              ++ fields
              ++ [FInvokeSpecial className "<init>" descriptor,
                  FStoreRef 2]
              ++ constructorCharge (listCellIndex cell)
              ++ [FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;",
                  FLdcInt targetRoot, FLoadRef 2, FArrayStore]
      unless (listCellTag cell > 0 && listCellIndex cell >= 0)
        (Left "list-let cell has an invalid source constructor tag/index")
      pure allocate
    loadRoot slot = [FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;",
                    FLdcInt (slot `mod` 2), FArrayLoad]
    loadListTail nilSlot CellNil = loadStatic nilSlot
    loadListTail _ (CellLocal slot) = loadRoot slot
    loadListTail _ _ = []
    loadStatic slot = [FLoadRef 0, FGetField owner "statics" "[Ljava/lang/Object;",
                      FLdcInt slot, FArrayLoad]
    constructorCharge index =
      [ FLoadRef 1, FLoadRef 0, FGetField owner "cons" "[Lghcjvm/rts/Info;"
      , FLdcInt index, FArrayLoad
      , FInvokeStatic "ghcjvm.rts.HeapClosureOps" "constructorSizeWords" "(Lghcjvm/rts/Info;)I"
      , FI2L, FLdcLong 8, FLMul
      , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess"
          "(Lghcjvm/rts/Fiber;J)V"
      ]
    clearRegister index =
      [ FLoadRef 1, FLdcInt index
      , FInvokeVirtual "ghcjvm.rts.Fiber" "takeR" "(I)Ljava/lang/Object;"
      , FStoreRef 2
      ]

toIdentity :: AstIdent -> Maybe LM.Identity
toIdentity (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal)
  | not (null unit), not (null modul), not (null name) =
      Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
toIdentity (AstIdent ConstructorEntity (Just unit) (Just modul) "d" name parent ordinal)
  | not (null unit), not (null modul), not (null name) =
      Just (LM.Identity "constructor" unit modul name "d" (fmap fromInteger ordinal) parent)
toIdentity _ = Nothing

externalIdent :: LM.Identity -> AstIdent
externalIdent (LM.Identity "constructor" unit modul name ns ordinal parent) =
  AstIdent ConstructorEntity (Just unit) (Just modul) ns name parent (fmap toInteger ordinal)
externalIdent (LM.Identity _ unit modul name ns ordinal parent) =
  AstIdent BindingEntity (Just unit) (Just modul) ns name parent (fmap toInteger ordinal)

validLocal :: AstIdent -> Bool
validLocal (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)) =
  not (null name) && ordinal >= 0 && ordinal <= 2147483647
validLocal _ = False
