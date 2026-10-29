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
-- indices or consume a CAF/static slot.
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
  , ConstructorLayout (FieldReps)
  , Entity (BindingEntity, ConstructorEntity, TyconEntity)
  , astExternals
  , astItems
  , binderIdent
  , binderReps
  )

data IntConstructorLet = IntConstructorLet
  { iclEntry :: LM.Identity
  , iclOwner :: String
  , iclLocalBinder :: AstBinder
  , iclConstructor :: LM.Identity
  , iclConstructorIndex :: Int
  , iclConstructorTag :: Int
  , iclField :: AstIdent
  , iclWordLocal :: Int
  , iclReferenceLocal :: Int
  , iclReferenceRoot :: Int
  , iclMaxLocals :: Int
  , iclTailCallee :: LM.Identity
  , iclTailDictionary :: AstIdent
  , iclTailValue :: AstIdent
  } deriving (Eq, Show)

-- | Admit exactly the captured @Main.consume@ constructor-let body. The
-- constructor table is the resolved @mrConstructors@/manifest sequence;
-- its position is the @cons[]@ index used by the generated class and Linker.
lowerValueSensitiveIntConstructorLet
  :: AstDoc -> [LM.Constructor] -> Either String IntConstructorLet
lowerValueSensitiveIntConstructorLet doc constructors = do
  let unit = astUnit doc
      entry = LM.Identity "binding" unit "Main" "consume" "v" (Just 0) Nothing
      intCon = constructor "ghc-internal" "GHC.Internal.Types" "I#"
      intTycon = tycon "ghc-internal" "GHC.Internal.Types" "Int"
      showDict = binding "ghc-internal" "GHC.Internal.Show" "$fShowInt"
      printFun = binding "ghc-internal" "GHC.Internal.System.IO" "print"
  unless (astModule doc == "Main" && astUnit doc == "main")
    (Left "value-sensitive constructor let requires the exact Main source module")
  (binder, closure) <- uniqueEntry entry
  case closure of
    AstClosure update ccs free formals body reps dead -> do
      unless (binderReps binder == [AstRep "lifted"]
          && update == "reentrant" && ccs == "dont-care" && null free
          && reps == Just [AstRep "lifted"] && dead /= Just True)
        (Left "Main.consume is outside the source reentrant lifted closure shape")
      (wordIdent, wordLocal, referenceLocal, maxLocals) <- formalSlots formals
      (localBinder, fieldIdent, tailDict, tailValue) <- case body of
        AstLet False [AstBind local (AstConRhs ccs_ con [AstVar field] ticks)]
          (AstApp callee [AstVar dict, AstVar localValue]) -> do
            unless (ccs_ == "current" && (ticks == Nothing || ticks == Just []))
              (Left "local I# constructor binding must preserve current CCS without ticks")
            unless (binderReps local == [AstRep "lifted"] && validLocal (binderIdent local))
              (Left "local I# constructor binder must be one lifted local identity")
            unless (identName (binderIdent local) == "consume_sat"
                && identOrdinal (binderIdent local) == Just 0)
              (Left "local I# constructor binder identity drifted from consume_sat[0]")
            unless (toIdentity con == Just intCon)
              (Left "local constructor binding is not the exact source I# identity")
            unless (field == wordIdent)
              (Left "local I# constructor payload is not the first source Int# formal")
            unless (callee == ident printFun && dict == ident showDict
                && localValue == binderIdent local)
              (Left "local I# constructor tail is not print($fShowInt, localValue)")
            Right (local, field, dict, localValue)
        _ -> Left "Main.consume body is not one constructor let followed by print application"
      validateExternal printFun
      validateExternal showDict
      (tag, constructorIndex) <- validateConstructor intCon intTycon constructors
      pure IntConstructorLet
        { iclEntry = entry
        , iclOwner = "hs/" ++ astUnit doc ++ "/" ++ map slash (astModule doc)
        , iclLocalBinder = localBinder
        , iclConstructor = intCon
        , iclConstructorIndex = constructorIndex
        , iclConstructorTag = tag
        , iclField = fieldIdent
        , iclWordLocal = wordLocal
        , iclReferenceLocal = referenceLocal
        , iclReferenceRoot = 0
        , iclMaxLocals = maxLocals
        , iclTailCallee = printFun
        , iclTailDictionary = tailDict
        , iclTailValue = tailValue
        }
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

    formalSlots formals = case formals of
      [AstBinder word [AstRep "int"] _, AstBinder second [AstRep "int"] _]
        | validLocal word && validLocal second && word /= second
        , identName word == "x" && identOrdinal word == Just 0
        , identName second == "ds" && identOrdinal second == Just 0 ->
            let firstWordSlot = 2
                referenceSlot = firstWordSlot + 2 + 2
            in Right (word, firstWordSlot, referenceSlot, referenceSlot + 1)
      _ -> Left "Main.consume must have exactly two Int# formals with source local identities"

    validateExternal wanted = case
      [(arity, reps, dead) | AstExternal ident_ arity _ _ reps dead <- astExternals doc
        , toIdentity ident_ == Just wanted] of
      [(0, Just [AstRep "lifted"], dead)] | dead /= Just True -> Right ()
      [] -> Left ("source external is missing: " ++ LM.identityKey wanted)
      _ -> Left ("source external is ambiguous or incompatible: " ++ LM.identityKey wanted)

    validateConstructor wanted wantedTycon table = do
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
      let row = table !! index
      unless (LM.ctorTag row == fromInteger sourceTag && LM.ctorFieldReps row == ["int"])
        (Left "request I# constructor tag or field layout disagrees with source JSTG")
      pure (fromInteger sourceTag, index)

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
