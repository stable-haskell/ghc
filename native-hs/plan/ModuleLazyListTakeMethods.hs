-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-bound methods for the captured lazy-list @take@ CAF and its
-- one closed private THUNK0. Existing RefLetBodyAlt/private Info rows carry
-- placement; this module adds no wire or runtime representation.
module ModuleLazyListTakeMethods (lowerLazyListTakeMethods) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import ModuleLazyListTakePlan
import ModuleProduce (bindingPlacement)
import ModulePrivateInfo (PrivateInfo (..), privateInfoMethodInfo)
import ModuleRequest

lowerLazyListTakeMethods
  :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerLazyListTakeMethods doc req alt@RefLetBodyAlt{} = do
  let entry = rbaIdent alt
      sourceConstructors = lazyListTakeSourceConstructors doc
  plan <- lowerLazyListTakePlan doc sourceConstructors entry
  ensure (mrUnit req == astUnit doc && mrModule req == astModule doc
      && not (null (mrDocHash req)) && not (null (mrSrcHash req)))
    "lazy-list-take request source/module binding disagrees with JSTG"
  ensure (entry `elem` mrInventory req && alt `elem` mrBodyAlts req)
    "lazy-list-take RefLetBodyAlt owner is not inventoried and declared"
  (baseLabel, blockLabels, _) <- bindingPlacement doc entry
  ensure (baseLabel >= 0
      && baseLabel <= toInteger (maxBound :: Int))
    "lazy-list-take owner placement is not one source primary label"
  let privateLabel = baseLabel + 1
  ensure (blockLabels == [baseLabel, privateLabel])
    "lazy-list-take placement does not reserve exactly one source private method label"
  ensure (rbaLabel alt == baseLabel && rbaInfoIndex alt == fromInteger baseLabel
      && rbaKind alt == Thunk && rbaArity alt == 0
      && rbaCaptures alt == [] && rbaArgSpells alt == []
      && rbaResultReps alt == ["lifted"])
    "lazy-list-take RefLetBodyAlt owner metadata disagrees with source placement"
  ensure (rbaRefs alt == lazyListTakeRefs plan)
    "lazy-list-take request refs disagree with the source generic-application spines"
  ensure (privateLabel <= toInteger (maxBound :: Int))
    "lazy-list-take private Info placement exceeds native Int range"
  let expectedPrivate =
        [PrivateInfo entry (lazyListTakePrivateThunk plan)
          (lazyListTakePrivatePath plan) privateLabel (fromInteger privateLabel)]
  ensure (bodyAltPrivateInfos alt == expectedPrivate)
    "lazy-list-take private Info row disagrees with source preorder path and placement"
  privateInfo <- case expectedPrivate of
    [one] -> Right one
    _ -> Left "lazy-list-take source must declare exactly one private Info row"
  ensure (mrConstructors req == sourceConstructors)
    "lazy-list-take constructor request rows/order disagree with JSTG"
  ensureOwnerBinding entry baseLabel (lazyListTakeRefs plan) req
  lengthSlot <- externalSlot (mrStatics req) (astExternals doc)
    (global "GHC.Internal.Data.Foldable" "length") "closure"
  dictionarySlot <- externalSlot (mrStatics req) (astExternals doc)
    (global "GHC.Internal.Data.Foldable" "$fFoldableList") "closure"
  takeSlot <- externalSlot (mrStatics req) (astExternals doc)
    (global "GHC.Internal.List" "take") "closure"
  cycleSlot <- sourceCycleStaticSlot doc req plan
  let ownerMethod = emitOwner req plan alt privateInfo lengthSlot dictionarySlot
      privateMethod = emitPrivate req plan alt privateInfo takeSlot cycleSlot
  pure [ownerMethod, privateMethod]
lowerLazyListTakeMethods _ _ _ =
  Left "lazy-list-take emitter requires the explicit RefLetBodyAlt variant"

ensureOwnerBinding :: LM.Identity -> Integer -> [LM.Identity] -> ModuleRequest -> Either String ()
ensureOwnerBinding entry label refs req = case
  [binding | binding <- mrBindings req, mbId binding == entry] of
  [binding] -> ensure
    (mbKind binding == LM.KindCaf && mbLabel binding == Just label
      && mbArity binding == Nothing && mbArgReps binding == Nothing
      && mbResultReps binding == Nothing && mbBytes binding == Nothing
      && mbRefusal binding == Nothing && mbRefs binding == refs
      && mbBody binding == Nothing
      && mbInfo binding == Just (BodyInfo ("b" ++ show label ++ ".info") [] [] Nothing))
    "lazy-list-take owner binding metadata disagrees with RefLetBodyAlt"
  [] -> Left "lazy-list-take source owner binding is missing from request"
  _ -> Left "lazy-list-take source owner binding is duplicated in request"

externalSlot :: [LM.StaticEntry] -> [AstExternal] -> LM.Identity -> String -> Either String Int
externalSlot statics externals wanted kind = do
  case [(reps, dead) | AstExternal ident _ _ _ reps dead <- externals
        , fullBinding ident == Just wanted] of
    [(Just [AstRep "lifted"], dead)] | dead /= Just True -> pure ()
    [] -> Left ("lazy-list-take source external is absent: " ++ LM.identityKey wanted)
    _ -> Left ("lazy-list-take source external declaration is ambiguous or not lifted: "
      ++ LM.identityKey wanted)
  staticSlot statics wanted kind

sourceCycleStaticSlot :: AstDoc -> ModuleRequest -> LazyListTakePlan -> Either String Int
sourceCycleStaticSlot doc req plan = do
  let cycleTail = lazyListTakeCycleTail plan
      cycleHead = lazyListTakeCycleHead plan
      cons = lazyListTakeListConstructor plan
      expectedDef = LM.StaticDef cycleTail cons
        [LM.ArgStatic cycleHead "binding", LM.ArgStatic cycleTail "binding"]
  case [entry | entry <- mrStatics req, LM.staticEntryId entry == cycleTail] of
    [entry] | LM.staticEntryKind entry == "static" -> pure ()
    [] -> Left "lazy-list-take recursive static lacks its source static row"
    _ -> Left "lazy-list-take recursive static row is ambiguous or not a constructor static"
  case [binding | binding <- mrBindings req, mbId binding == cycleTail] of
    [binding] | mbKind binding == LM.KindStatic
        && mbLabel binding == Nothing && mbArity binding == Nothing
        && mbArgReps binding == Nothing && mbResultReps binding == Nothing
        && mbBytes binding == Nothing && mbRefusal binding == Nothing
        && mbRefs binding == [cons, cycleHead, cycleTail]
        && mbBody binding == Nothing && mbInfo binding == Nothing -> pure ()
    _ -> Left "lazy-list-take recursive source static binding is missing or incompatible"
  case [definition | definition <- mrStaticDefs req, LM.staticDefId definition == cycleTail] of
    [definition] | definition == expectedDef -> pure ()
    [] -> Left "lazy-list-take recursive source static definition is missing"
    _ -> Left "lazy-list-take recursive source static definition disagrees with the captured cycle"
  validateCycleHeadStatic doc req plan
  let sourceCycleDefs =
        [ (binderKey binder, constructorKey con, args)
        | AstBindGroup True [AstBind binder (AstConRhs _ con args ticks)] <- astItems doc
        , binderKey binder == Just cycleTail
        , ticks == Nothing || ticks == Just [] ]
  unless (sourceCycleDefs == [(Just cycleTail, Just cons,
      [AstVar (fullIdent cycleHead), AstVar (fullIdent cycleTail)])])
    (Left "lazy-list-take request static does not match the source self-cycle")
  staticSlot (mrStatics req) cycleTail "static"

validateCycleHeadStatic :: AstDoc -> ModuleRequest -> LazyListTakePlan -> Either String ()
validateCycleHeadStatic doc req plan = do
  let cycleHead = lazyListTakeCycleHead plan
      constructor = lazyListTakeIntConstructor plan
  expectedDef <- case
    [ (con, word, ticks)
    | AstBindGroup False [AstBind binder (AstConRhs _ con
        [AstLitArg (NumberLiteral "int" spelling)] ticks)] <- astItems doc
    , fullBinding (binderIdent binder) == Just cycleHead
    , Just word <- [readInt spelling]
    ] of
    [(con, word, ticks)]
      | constructorKey con == Just constructor
      , word >= negate (2 ^ (63 :: Int)), word < 2 ^ (63 :: Int)
      , ticks == Nothing || ticks == Just [] ->
          Right (LM.StaticDef cycleHead constructor [LM.ArgWord (show word)])
    _ -> Left "lazy-list-take source cycle head is not one signed-64-bit I# static"
  case [entry | entry <- mrStatics req, LM.staticEntryId entry == cycleHead] of
    [entry] | entry == LM.StaticEntry cycleHead "static" -> pure ()
    [] -> Left "lazy-list-take cycle head lacks its source static row"
    _ -> Left "lazy-list-take cycle head static row is duplicated or incompatible"
  case [binding | binding <- mrBindings req, mbId binding == cycleHead] of
    [binding] | mbKind binding == LM.KindStatic && mbLabel binding == Nothing
        && mbArity binding == Nothing && mbArgReps binding == Nothing
        && mbResultReps binding == Nothing && mbBytes binding == Nothing
        && mbRefusal binding == Nothing && mbRefs binding == [constructor]
        && mbBody binding == Nothing && mbInfo binding == Nothing -> pure ()
    _ -> Left "lazy-list-take cycle head binding does not match its source I# constructor"
  case [definition | definition <- mrStaticDefs req, LM.staticDefId definition == cycleHead] of
    [definition] | definition == expectedDef -> pure ()
    [] -> Left "lazy-list-take cycle head static definition is missing"
    _ -> Left "lazy-list-take cycle head static definition disagrees with its source literal"
  _ <- staticSlot (mrStatics req) cycleHead "static"
  pure ()

staticSlot :: [LM.StaticEntry] -> LM.Identity -> String -> Either String Int
staticSlot statics wanted expectedKind = case
  [(index, LM.staticEntryKind entry) | (index, entry) <- zip [0..] statics
    , LM.staticEntryId entry == wanted] of
  [(index, kind)] | kind == expectedKind && index <= 2147483647 -> Right index
  [] -> Left ("lazy-list-take static row is missing: " ++ LM.identityKey wanted)
  [_] -> Left ("lazy-list-take static row has the wrong lifetime: " ++ LM.identityKey wanted)
  _ -> Left ("lazy-list-take static row is ambiguous: " ++ LM.identityKey wanted)

emitOwner
  :: ModuleRequest -> LazyListTakePlan -> RefBodyAlt -> PrivateInfo
  -> Int -> Int -> FinishedMethod
emitOwner req plan alt privateInfo lengthSlot dictionarySlot =
  FinishedMethod entry owner ("b" ++ show label) refDescriptor
    (mrDocHash req) (mrSrcHash req) 3 [ownerInfo]
    (FLabel ("b" ++ show label) : reserveTwoR ++
      [ FNew "ghcjvm.rts.Thunk", FDup
      , FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;"
      , FLdcInt (piInfoIndex privateInfo), FArrayLoad
      , FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;)V"
      , FStoreRef 2
      , FLoadRef 1, FLoadRef 2
      , FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V"
      , FLoadRef 1
      , FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;"
      , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
      , FLoadRef 1
      ] ++ loadStatic owner lengthSlot ++ loadStatic owner dictionarySlot ++
      [ FInvokeStatic "ghcjvm.rts.Apply" "applyRef"
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
      , FIReturn
      ])
  where
    entry = lazyListTakeEntry plan
    label = rbaLabel alt
    owner = ownerPath (mrUnit req) (mrModule req)
    ownerInfo = MethodInfo (rbaInfoIndex alt) Thunk ("b" ++ show label) 0 0 0 0 0 False

emitPrivate
  :: ModuleRequest -> LazyListTakePlan -> RefBodyAlt -> PrivateInfo
  -> Int -> Int -> FinishedMethod
emitPrivate req plan _alt privateInfo takeSlot cycleSlot =
  FinishedMethod entry owner ("b" ++ show label) refDescriptor
    (mrDocHash req) (mrSrcHash req) 3 [info]
    (FLabel ("b" ++ show label) : reserveTwoR ++
      [ FNew "ghcjvm.rts.Con$W1", FDup
      , FLoadRef 0, FGetField owner "cons" "[Lghcjvm/rts/Info;"
      , FLdcInt (lazyListTakeIntConstructorIndex plan), FArrayLoad
      , FLdcLong (lazyListTakeIntWord plan)
      , FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(Lghcjvm/rts/Info;J)V"
      , FLoadRef 1, FLdcLong 16
      , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess"
          "(Lghcjvm/rts/Fiber;J)V"
      , FStoreRef 2
      , FLoadRef 1
      ] ++ loadStatic owner cycleSlot ++
      [ FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V"
      , FLoadRef 1
      , FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;"
      , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
      , FLoadRef 1
      ] ++ loadStatic owner takeSlot ++
      [ FLoadRef 2
      , FInvokeStatic "ghcjvm.rts.Apply" "applyRef"
          "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
      , FIReturn
      ])
  where
    entry = lazyListTakeEntry plan
    label = piLabel privateInfo
    info = privateInfoMethodInfo privateInfo
    owner = ownerPath (mrUnit req) (mrModule req)

reserveTwoR :: [FinishedOp]
reserveTwoR =
  [ FLoadRef 1, FLdcInt 0, FLdcInt 2
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
  , FIfNe "apply_frame_reserved"
  , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I", FIReturn
  , FLabel "apply_frame_reserved"
  ]

loadStatic :: String -> Int -> [FinishedOp]
loadStatic owner slot =
  [FLoadRef 0, FGetField owner "statics" "[Ljava/lang/Object;", FLdcInt slot, FArrayLoad]

fullBinding :: AstIdent -> Maybe LM.Identity
fullBinding (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal)
  | not (null unit) && not (null modul) && not (null name)
  , maybe True (\value -> value >= 0 && value <= 2147483647) ordinal =
      Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
fullBinding _ = Nothing

binderKey :: AstBinder -> Maybe LM.Identity
binderKey = fullBinding . binderIdent

constructorKey :: AstIdent -> Maybe LM.Identity
constructorKey (AstIdent ConstructorEntity (Just unit) (Just modul) "d" name parent ordinal)
  | not (null unit) && not (null modul) && not (null name) && ordinal == Nothing =
      Just (LM.Identity "constructor" unit modul name "d" Nothing parent)
constructorKey _ = Nothing

readInt :: String -> Maybe Integer
readInt spelling = case reads spelling of
  [(value, "")] -> Just value
  _ -> Nothing

fullIdent :: LM.Identity -> AstIdent
fullIdent ident = AstIdent BindingEntity (Just (LM.identUnit ident))
  (Just (LM.identModule ident)) "v" (LM.identName ident)
  (LM.identParent ident) (fmap toInteger (LM.identOrd ident))

global :: String -> String -> LM.Identity
global modul name = LM.Identity "binding" "ghc-internal" modul name "v" Nothing Nothing

ownerPath :: String -> String -> String
ownerPath unit modul = "hs/" ++ unit ++ "/" ++ map slash modul
  where slash '.' = '/'; slash c = c

refDescriptor :: String
refDescriptor = "(Lghcjvm/rts/Fiber;)I"

ensure :: Bool -> String -> Either String ()
ensure condition message = unless condition (Left message)
