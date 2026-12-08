-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound emitter for the one lifted @I#@ local in @Main.consume@.
--
-- The caller supplies the constructor table in request/manifest order and
-- the module method owner. This module resolves the full source constructor
-- identity against that table, derives the word/local slots from the source
-- closure formals, emits the fresh @Con$W1@ allocation, applies the pinned
-- two-word logical allocation charge after successful construction, and
-- stores the new value in a Fiber reference root before returning the tail
-- application to the generic Apply consumer. It does not manufacture Info
-- indices or consume a CAF/static slot. This fixture allocates no new local
-- method Info: @consume_sat@ is only a lifted value local; its constructor
-- Info index comes from the full source/request constructor sequence.
module ModuleIntConstructorLetLower
  ( IntConstructorLet
  , iclEntry
  , iclOwner
  , iclLocalBinder
  , iclConstructor
  , iclConstructorIndex
  , iclConstructorTag
  , iclField
  , iclWordLocal
  , iclReferenceLocal
  , iclReferenceRoot
  , iclMaxLocals
  , iclTailCallee
  , iclTailDictionary
  , iclTailValue
  , lowerIntConstructorLet
  , lowerValueSensitiveIntConstructorLet
  , emitIntConstructorAllocation
  ) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod (FinishedOp (..))
import Jstg.Ast
  ( AstArg (AstVar)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstConstructor (AstConstructor)
  , AstDoc (..)
  , AstExpr (AstApp, AstLet)
  , AstExternal (AstExternal)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstRep (AstRep)
  , AstRhs (AstClosure, AstConRhs)
  , AstTycon (AstTycon)
  , ConstructorLayout (FieldReps, UnboxedLayout)
  , Entity (BindingEntity, ConstructorEntity, TyconEntity)
  , astExternals
  , astItems
  , binderIdent
  , binderReps
  )

data IntConstructorLet = IntConstructorLet
  LM.Identity String AstBinder LM.Identity Int Int AstIdent Int Int Int Int
    LM.Identity AstIdent AstIdent
  deriving (Eq, Show)

-- These are ordinary getter functions, deliberately not exported record
-- labels: clients cannot forge or record-update a source-validated plan.
iclEntry :: IntConstructorLet -> LM.Identity
iclEntry (IntConstructorLet entry _ _ _ _ _ _ _ _ _ _ _ _ _) = entry

iclOwner :: IntConstructorLet -> String
iclOwner (IntConstructorLet _ owner _ _ _ _ _ _ _ _ _ _ _ _) = owner

iclLocalBinder :: IntConstructorLet -> AstBinder
iclLocalBinder (IntConstructorLet _ _ binder _ _ _ _ _ _ _ _ _ _ _) = binder

iclConstructor :: IntConstructorLet -> LM.Identity
iclConstructor (IntConstructorLet _ _ _ con _ _ _ _ _ _ _ _ _ _) = con

iclConstructorIndex :: IntConstructorLet -> Int
iclConstructorIndex (IntConstructorLet _ _ _ _ index _ _ _ _ _ _ _ _ _) = index

iclConstructorTag :: IntConstructorLet -> Int
iclConstructorTag (IntConstructorLet _ _ _ _ _ tag _ _ _ _ _ _ _ _) = tag

iclField :: IntConstructorLet -> AstIdent
iclField (IntConstructorLet _ _ _ _ _ _ field _ _ _ _ _ _ _) = field

iclWordLocal :: IntConstructorLet -> Int
iclWordLocal (IntConstructorLet _ _ _ _ _ _ _ slot _ _ _ _ _ _) = slot

iclReferenceLocal :: IntConstructorLet -> Int
iclReferenceLocal (IntConstructorLet _ _ _ _ _ _ _ _ slot _ _ _ _ _) = slot

iclReferenceRoot :: IntConstructorLet -> Int
iclReferenceRoot (IntConstructorLet _ _ _ _ _ _ _ _ _ slot _ _ _ _) = slot

iclMaxLocals :: IntConstructorLet -> Int
iclMaxLocals (IntConstructorLet _ _ _ _ _ _ _ _ _ _ slots _ _ _) = slots

iclTailCallee :: IntConstructorLet -> LM.Identity
iclTailCallee (IntConstructorLet _ _ _ _ _ _ _ _ _ _ _ callee _ _) = callee

iclTailDictionary :: IntConstructorLet -> AstIdent
iclTailDictionary (IntConstructorLet _ _ _ _ _ _ _ _ _ _ _ _ dict _) = dict

iclTailValue :: IntConstructorLet -> AstIdent
iclTailValue (IntConstructorLet _ _ _ _ _ _ _ _ _ _ _ _ _ value) = value

-- | Admit one top-level reentrant closure with the bounded local boxed-Int
-- binding. The entry identity is taken from the source inventory; generated
-- source names and module names do not select the lane. The constructor table
-- is the exact resolved @mrConstructors@/manifest sequence, whose position is
-- the @cons[]@ index used by the generated class and Linker.
lowerIntConstructorLet
  :: AstDoc -> [LM.Constructor] -> LM.Identity -> Either String IntConstructorLet
lowerIntConstructorLet doc constructors entry = do
  let unit = astUnit doc
      intCon = constructor "ghc-internal" "GHC.Internal.Types" "I#"
      intTycon = tycon "ghc-internal" "GHC.Internal.Types" "Int"
      showDict = binding "ghc-internal" "GHC.Internal.Show" "$fShowInt"
      printFun = binding "ghc-internal" "GHC.Internal.System.IO" "print"
  unless (LM.identEntity entry == "binding" && LM.identUnit entry == unit
      && LM.identModule entry == astModule doc && LM.identNs entry == "v"
      && not (null (LM.identName entry)))
    (Left "constructor-let entry identity is outside the source module inventory")
  (binder, closure) <- uniqueEntry entry
  case closure of
    AstClosure update ccs free formals body reps dead -> do
      unless (binderReps binder == [AstRep "lifted"]
          && update == "reentrant" && ccs == "dont-care" && null free
          && reps == Just [AstRep "lifted"] && dead /= Just True)
        (Left "constructor-let entry is outside the source reentrant lifted closure shape")
      (formalSlotsByIdent, referenceLocal, maxLocals) <- formalSlots formals
      (localBinder, fieldIdent, wordLocal, tailDict, tailValue) <- case body of
        AstLet False [AstBind local (AstConRhs ccs_ con [AstVar field] ticks)]
          (AstApp callee [AstVar dict, AstVar localValue]) -> do
            unless (ccs_ == "current" && (ticks == Nothing || ticks == Just []))
              (Left "local I# constructor binding must preserve current CCS without ticks")
            unless (binderReps local == [AstRep "lifted"] && validLocal (binderIdent local))
              (Left "local I# constructor binder must be one lifted local identity")
            unless (binderIdent local `notElem` map fst formalSlotsByIdent)
              (Left "local I# constructor binder reuses a source formal identity")
            unless (toIdentity con == Just intCon)
              (Left "local constructor binding is not the exact source I# identity")
            wordLocal <- case lookup field formalSlotsByIdent of
              Just slot -> Right slot
              Nothing -> Left "local I# payload does not reference one source Int# formal"
            unless (callee == ident printFun && dict == ident showDict
                && localValue == binderIdent local)
              (Left "local I# constructor tail is not print($fShowInt, localValue)")
            Right (local, field, wordLocal, dict, localValue)
        _ -> Left "entry body is not one constructor let followed by print application"
      validateExternal printFun
      validateExternal showDict
      (tag, constructorIndex) <- validateConstructor intCon intTycon constructors
      pure (IntConstructorLet entry
        ("hs/" ++ astUnit doc ++ "/" ++ map slash (astModule doc))
        localBinder intCon constructorIndex tag fieldIdent wordLocal
        referenceLocal 0 maxLocals printFun tailDict tailValue)
    _ -> Left "Main.consume is not a source closure"
  where
    slash '.' = '/'
    slash c = c

    uniqueEntry wanted = case
      [(b, rhs) | AstBindGroup _ binds <- astItems doc, AstBind b rhs <- binds
        , toIdentity (binderIdent b) == Just wanted] of
      [one] -> Right one
      [] -> Left "Main.consume source closure is missing"
      _ -> Left "Main.consume source closure is ambiguous"

    formalSlots formals = do
      unless (not (null formals) && length formals <= 2)
        (Left "constructor-let closure must have one or two Int# formals")
      identities <- mapM formalIdentity formals
      unless (distinct identities)
        (Left "constructor-let source formals must have distinct local identities")
      let starts = scanl (+) 2 (map (const 2) formals)
          slots = zip identities starts
          referenceSlot = case reverse starts of
            (lastSlot : _) -> lastSlot
            [] -> 2
      pure (slots, referenceSlot, referenceSlot + 1)
      where
        formalIdentity (AstBinder ident_ [AstRep "int"] _) | validLocal ident_ = Right ident_
        formalIdentity _ = Left "constructor-let source formals must each be one local Int#"

    distinct [] = True
    distinct (ident_ : rest) = ident_ `notElem` rest && distinct rest

    validateExternal wanted = case
      [(arity, reps, dead) | AstExternal ident_ arity _ _ reps dead <- astExternals doc
        , toIdentity ident_ == Just wanted] of
      [(0, Just [AstRep "lifted"], dead)] | dead /= Just True -> Right ()
      [] -> Left ("source external is missing: " ++ LM.identityKey wanted)
      _ -> Left ("source external is ambiguous or incompatible: " ++ LM.identityKey wanted)

    validateConstructor wanted wantedTycon table = do
      expectedTable <- mapM sourceConstructorRow (astConstructors doc)
      unless (table == expectedTable)
        (Left "request constructor rows or ordering disagree with all source constructors")
      sourceTag <- case
        [(tycon_, tag, arity, layout) | AstConstructor ident_ tycon_ tag arity layout <- astConstructors doc
          , ident_ == ident wanted] of
        [(tycon_, tag, arity, FieldReps [AstRep "int"])]
          | tycon_ == ident wantedTycon && tag == 1 && arity == 1 -> Right tag
        [] -> Left "source JSTG lacks the unique I# constructor with one INT field"
        _ -> Left "source I# constructor declaration is duplicated or incompatible"
      let tyconRows = [(tags, lookup (ident wanted) tags)
            | AstTycon ident_ tags <- astTycons doc, ident_ == ident wantedTycon]
      unless (tyconRows == [([(ident wanted, sourceTag)], Just sourceTag)])
        (Left "source Int tycon does not uniquely bind I# tag 1")
      let matches = [ix | (ix, row) <- zip [0..] table, LM.ctorId row == wanted]
      index <- case matches of
        [ix] -> Right ix
        [] -> Left "request constructor table lacks the full source I# identity"
        _ -> Left "request constructor table duplicates the full source I# identity"
      unless (index <= 2147483647)
        (Left "source I# constructor index exceeds the FinishedMethod int operand range")
      row <- atTable index table
      unless (LM.ctorTag row == fromInteger sourceTag && LM.ctorFieldReps row == ["int"])
        (Left "request I# constructor tag or field layout disagrees with source JSTG")
      pure (fromInteger sourceTag, index)

    sourceConstructorRow (AstConstructor ident_ _ tag _ (FieldReps reps)) = do
      identity <- maybe (Left "source constructor identity is not fully qualified") Right
        (toIdentity ident_)
      unless (0 <= tag && tag <= 2147483647)
        (Left "source constructor tag exceeds the request constructor range")
      pure (LM.Constructor identity (fromInteger tag) (map repText reps))
    sourceConstructorRow (AstConstructor _ _ _ _ (UnboxedLayout shape)) =
      Left ("value-sensitive fixture contains an unboxed constructor layout: " ++ shape)

    -- | Total strict table selection: pattern-matched walk over the
    -- request constructor table with total cases.
    atTable :: Int -> [LM.Constructor] -> Either String LM.Constructor
    atTable n rows
      | n < 0 = Left "source I# constructor table index is negative"
      | otherwise = go n rows
     where
      go _ [] = Left "request constructor table lacks the full source I# identity"
      go 0 (row : _) = Right row
      go k (_ : ys) = let k' = k - 1 in k' `seq` go k' ys
    repText (AstRep spelling) = spelling

    binding unit modul name = LM.Identity "binding" unit modul name "v" Nothing Nothing
    constructor unit modul name = LM.Identity "constructor" unit modul name "d" Nothing Nothing
    tycon unit modul name = LM.Identity "tycon" unit modul name "t" Nothing Nothing
    ident (LM.Identity entity unit modul name ns ordinal parent) = AstIdent
      (case entity of
        "binding" -> BindingEntity
        "constructor" -> ConstructorEntity
        "tycon" -> TyconEntity
        _ -> BindingEntity)
      (Just unit) (Just modul) ns name parent (fmap toInteger ordinal)

-- | Compatibility convenience for the captured fixture check. Production
-- consumers call 'lowerIntConstructorLet' with the source inventory identity.
lowerValueSensitiveIntConstructorLet
  :: AstDoc -> [LM.Constructor] -> Either String IntConstructorLet
lowerValueSensitiveIntConstructorLet doc constructors =
  lowerIntConstructorLet doc constructors
    (LM.Identity "binding" (astUnit doc) "Main" "consume" "v" (Just 0) Nothing)

-- | Emit the source-derived physical allocation fragment. The call that
-- follows is emitted by the existing generic Apply-tail consumer using the
-- recorded local reference and external dictionary identities. Slot 0 is
-- the receiver and slot 1 is Fiber; source formals occupy long slots 2 and 4.
-- The lifted local is slot 6 and Fiber.r[0] roots it before Apply can reach a
-- safe point. A one-INT I# has the pinned logical size of two machine words
-- (one header plus one payload word), so the exact existing charge is 16 B.
emitIntConstructorAllocation :: IntConstructorLet -> [FinishedOp]
emitIntConstructorAllocation plan =
  [ FNew "ghcjvm.rts.Con$W1"
  , FDup
  , FLoadRef 0
  , FGetField (iclOwner plan) "cons" "[Lghcjvm/rts/Info;"
  , FLdcInt (iclConstructorIndex plan)
  , FArrayLoad
  , FLoadWord (iclWordLocal plan)
  , FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(Lghcjvm/rts/Info;J)V"
  , FLoadRef 1
  , FLdcLong 16
  , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess"
      "(Lghcjvm/rts/Fiber;J)V"
  , FStoreRef (iclReferenceLocal plan)
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt (iclReferenceRoot plan)
  , FLoadRef (iclReferenceLocal plan)
  , FArrayStore
  ]

toIdentity :: AstIdent -> Maybe LM.Identity
toIdentity ident_ = case ident_ of
  AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal
    | not (null unit) && not (null modul) && not (null name) ->
        Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
  AstIdent ConstructorEntity (Just unit) (Just modul) "d" name parent ordinal
    | not (null unit) && not (null modul) && not (null name) ->
        Just (LM.Identity "constructor" unit modul name "d" (fmap fromInteger ordinal) parent)
  AstIdent TyconEntity (Just unit) (Just modul) "t" name parent ordinal
    | not (null unit) && not (null modul) && not (null name) ->
        Just (LM.Identity "tycon" unit modul name "t" (fmap fromInteger ordinal) parent)
  _ -> Nothing

validLocal :: AstIdent -> Bool
validLocal (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)) =
  not (null name) && ordinal >= 0 && ordinal <= 2147483647
validLocal _ = False
