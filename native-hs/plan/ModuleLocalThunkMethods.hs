-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Emit the bounded ordinary local-thunk methods in a source-validated
-- closed let. Placement, static references and constructor indices are
-- joined against the exact JSTG and ModuleRequest before any bytecode is
-- returned. Local thunks use the ordinary mutable @Thunk(Info)@ constructor;
-- they are never CAF cells.
module ModuleLocalThunkMethods (lowerClosedLetMethods) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import ModuleApplyTailLower (staticWordLiteral)
import ModuleLetBodyLower
import ModulePrivateInfo
import ModuleProduce (bindingPlacement)
import ModuleRequest

lowerClosedLetMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerClosedLetMethods doc req alt@RefLetBodyAlt{} = do
  let entry = rbaIdent alt
  ensure (entry `elem` mrInventory req) "closed-let owner is not an inventoried binding"
  ensure (rbaKind alt == Thunk && rbaArity alt == 0
      && rbaCaptures alt == [] && rbaArgSpells alt == []
      && rbaResultReps alt == ["lifted"])
    "closed-let request owner metadata is not a closed THUNK0"
  ensure (mrUnit req == astUnit doc && mrModule req == astModule doc
      && mrDocHash req /= "" && mrSrcHash req /= "")
    "closed-let request source/module binding disagrees with JSTG"
  (baseLabel, blockLabels, _) <- bindingPlacement doc entry
  ensure (baseLabel == rbaLabel alt && rbaInfoIndex alt == fromInteger baseLabel)
    "closed-let primary placement disagrees with the module allocator"
  sourcePlan <- closedLetSource doc entry
  ensure (blockLabels == [baseLabel .. baseLabel + toInteger (length (closedLetMethods sourcePlan)) - 1])
    "closed-let private labels disagree with the module allocator"
  expectedPrivate <- closedLetPrivateInfos doc entry baseLabel
  ensure (bodyAltPrivateInfos alt == expectedPrivate && alt `elem` mrBodyAlts req)
    "closed-let private Info rows disagree with source preorder placement"
  let methods = closedLetMethods sourcePlan
      refs = closedLetRefs sourcePlan
  ensure (not (null methods) && length methods == 1 + length expectedPrivate
      && rbaRefs alt == refs)
    "closed-let request refs or method count disagree with source"
  ctorRows <- sourceConstructors doc
  ensure (mrConstructors req == ctorRows)
    "closed-let constructor request rows/order disagree with JSTG"
  ownerName <- ownerPath doc
  (ownerMethod, privateMethods) <- case methods of
    ownerPlan : localPlans -> do
      ensure (letMethodKey ownerPlan == Nothing)
        "closed-let first method is not the primary owner"
      owner <- emitOne doc req alt ownerName entry baseLabel
        (rbaInfoIndex alt) (ownerInfo alt) ownerPlan ctorRows expectedPrivate
      locals <- mapM (emitPrivate ownerName entry ctorRows expectedPrivate)
        (zip localPlans expectedPrivate)
      pure (owner, locals)
    [] -> Left "closed-let source contains no primary method"
  pure (ownerMethod : privateMethods)
  where
    emitPrivate ownerName entry ctorRows infos (method, info) = do
      ensure (letMethodKey method == Just (piLocal info, piPath info)
          && piOwner info == entry && piInfoIndex info == fromInteger (piLabel info))
        "closed-let method key does not join its private Info row"
      emitOne doc req alt ownerName entry (piLabel info) (piInfoIndex info)
        (privateInfoMethodInfo info) method ctorRows infos
lowerClosedLetMethods _ _ _ = Left "local-thunk emitter requires the explicit RefLetBodyAlt variant"

ownerInfo :: RefBodyAlt -> MethodInfo
ownerInfo alt = MethodInfo (rbaInfoIndex alt) (rbaKind alt)
  ("b" ++ show (rbaLabel alt)) (rbaArity alt) 0 0 0 0 False

emitOne
  :: AstDoc -> ModuleRequest -> RefBodyAlt -> String -> LM.Identity
  -> Integer -> Int -> MethodInfo -> LetMethod -> [LM.Constructor]
  -> [PrivateInfo] -> Either String FinishedMethod
emitOne doc req _alt owner entry label infoIndex info method _constructors privateInfos = do
  ensure (0 <= label && label <= 2147483647 && infoIndex == fromInteger label)
    "closed-let method label or Info index is out of range"
  ensure (miIndex info == infoIndex && miName info == "b" ++ show label
      && miKind info == Thunk && miFormalArity info == 0
      && miIncomingW info == 0 && miIncomingR info == 0
      && miSavedW info == 0 && miSavedR info == 0)
    "closed-let method Info does not match source placement"
  let bindings = letMethodBindings method
  ensure (length bindings == 2) "closed-let emitted method must allocate two bindings"
  calleeSlot <- staticSlot doc req (letMethodCallee method)
  firstArgSlot <- staticSlot doc req (letMethodFirstArg method)
  localSlots <- mapM (emitBinding doc req owner privateInfos) (zip [2,3] bindings)
  let code = reserveFourR ++ concat localSlots ++
        [ FLoadRef 1
        ] ++ loadStatic owner calleeSlot ++ loadStatic owner firstArgSlot ++
        [ FInvokeStatic "ghcjvm.rts.Apply" "applyRef"
            "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
        , FIReturn
        ]
  pure (FinishedMethod entry owner ("b" ++ show label) refDescriptor
    (mrDocHash req) (mrSrcHash req) 4 [info] (FLabel ("b" ++ show label) : code))

emitBinding
  :: AstDoc -> ModuleRequest -> String -> [PrivateInfo]
  -> (Int, LocalBinding) -> Either String [FinishedOp]
emitBinding doc req owner privateInfos (slot, LocalBinding binder value) = do
  ensure (binderReps binder == [AstRep "lifted"])
    "closed-let allocation binder is not one lifted value"
  allocation <- case value of
    LocalConstructor "current" con [AstLitArg literal] ticks -> do
      ensure (ticks == Nothing || ticks == Just [])
        "closed-let constructor allocation carries unsupported ticks"
      constructorIndex <- intConstructorIndex doc (mrConstructors req) con
      word <- either Left Right (staticWordLiteral literal)
      pure
        [ FNew "ghcjvm.rts.Con$W1", FDup
        , FLoadRef 0, FGetField owner "cons" "[Lghcjvm/rts/Info;"
        , FLdcInt constructorIndex, FArrayLoad, FLdcLong word
        , FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(Lghcjvm/rts/Info;J)V"
        , FLoadRef 1, FLdcLong 16
        , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess"
            "(Lghcjvm/rts/Fiber;J)V"
        ]
    LocalThunk local OrdinaryThunkCell "updatable" "current" [] [] _ [AstRep "lifted"] dead -> do
      ensure (local == binderIdent binder && dead /= Just True)
        "closed-let ordinary thunk binder/dead-end metadata mismatch"
      row <- case [p | p <- privateInfos, piLocal p == local] of
        [one] -> Right one
        [] -> Left "closed-let ordinary thunk lacks its source private Info row"
        _ -> Left "closed-let ordinary thunk private Info row is ambiguous"
      pure
        [ FNew "ghcjvm.rts.Thunk", FDup
        , FLoadRef 0, FGetField owner "infos" "[Lghcjvm/rts/Info;"
        , FLdcInt (piInfoIndex row), FArrayLoad
        , FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;)V"
        ]
    _ -> Left "closed-let allocation is outside the ordinary thunk or literal I# subset"
  pure (allocation ++ publishLocal slot)

-- Keep every newly allocated closure in Fiber roots and an explicit REF
-- ApplyFrame before the next allocation. The aggregate reservation is done
-- once at method entry, before either allocation.
publishLocal :: Int -> [FinishedOp]
publishLocal slot =
  [ FStoreRef slot
  , FLoadRef 1, FLoadRef slot
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V"
  , FLoadRef 1
  , FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;"
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
  ]

reserveFourR :: [FinishedOp]
reserveFourR =
  [ FLoadRef 1, FLdcInt 0, FLdcInt 4
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
  , FIfNe "locals_reserved"
  , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I", FIReturn
  , FLabel "locals_reserved"
  ]

loadStatic :: String -> Int -> [FinishedOp]
loadStatic owner slot =
  [FLoadRef 0,FGetField owner "statics" "[Ljava/lang/Object;",FLdcInt slot,FArrayLoad]

staticSlot :: AstDoc -> ModuleRequest -> LM.Identity -> Either String Int
staticSlot doc req wanted = do
  case [(reps, dead) | AstExternal ident _ _ _ reps dead <- astExternals doc,
        toIdentity ident == Just wanted] of
    [(Just [AstRep "lifted"], dead)] | dead /= Just True -> pure ()
    [] -> Left ("closed-let external is absent or has incompatible source declaration: " ++ LM.identityKey wanted)
    _ -> Left ("closed-let external source declaration is duplicated: " ++ LM.identityKey wanted)
  case [(index, LM.staticEntryKind row) | (index,row) <- zip [0..] (mrStatics req),
        LM.staticEntryId row == wanted] of
    [(index, "closure")] -> Right index
    [] -> Left ("closed-let external lacks one closure static row: " ++ LM.identityKey wanted)
    _ -> Left ("closed-let external closure static row is ambiguous: " ++ LM.identityKey wanted)

intConstructorIndex :: AstDoc -> [LM.Constructor] -> AstIdent -> Either String Int
intConstructorIndex doc rows ident = do
  wanted <- maybe (Left "closed-let I# source identity is incomplete") Right (toIdentity ident)
  let sourceRows = [LM.Constructor key (fromInteger tag) (map repText reps)
        | AstConstructor con _ tag _ (FieldReps reps) <- astConstructors doc
        , Just key <- [toIdentity con], tag >= 0, tag <= 2147483647]
      matches = [index | (index,row) <- zip [0..] rows, LM.ctorId row == wanted]
  ensure (rows == sourceRows) "closed-let request constructor rows disagree with source order"
  case matches of
    [index] | index <= 2147483647 && rowsMatch rows sourceRows index -> Right index
    [] -> Left "closed-let request lacks the full source I# constructor identity"
    _ -> Left "closed-let I# constructor identity is duplicated or out of range"
  where repText (AstRep rep) = rep

sourceConstructors :: AstDoc -> Either String [LM.Constructor]
sourceConstructors doc = mapM row (astConstructors doc)
  where
    row (AstConstructor con _ tag _ (FieldReps reps)) = do
      ident <- maybe (Left "closed-let source constructor identity is incomplete") Right (toIdentity con)
      ensure (tag >= 0 && tag <= 2147483647) "closed-let constructor tag is out of range"
      pure (LM.Constructor ident (fromInteger tag) (map repText reps))
    row _ = Left "closed-let constructor table contains an unsupported unboxed layout"
    repText (AstRep rep) = rep

ownerPath :: AstDoc -> Either String String
ownerPath doc = do
  ensure (not (null (astUnit doc)) && not (null (astModule doc)))
    "closed-let source module identity is incomplete"
  pure ("hs/" ++ astUnit doc ++ "/" ++ map slash (astModule doc))
  where slash '.' = '/'; slash c = c

toIdentity :: AstIdent -> Maybe LM.Identity
toIdentity ident = case ident of
  AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal
    | not (null unit) && not (null modul) && not (null name)
    , maybe True (\n -> n >= 0 && n <= 2147483647) ordinal ->
        Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
  AstIdent ConstructorEntity (Just unit) (Just modul) "d" name parent ordinal
    | not (null unit) && not (null modul) && not (null name)
    , maybe True (\n -> n >= 0 && n <= 2147483647) ordinal ->
        Just (LM.Identity "constructor" unit modul name "d" (fmap fromInteger ordinal) parent)
  _ -> Nothing

refDescriptor :: String
refDescriptor = "(Lghcjvm/rts/Fiber;)I"

-- Note [INV-QUAL-004 Strict totality]
-- 'rowAt' and 'rowsMatch' are the total replacements for the partial
-- ('!!') at the constructor-identity gate above: identical when the
-- candidate index resolves on both tables, fail-closed ('False')
-- outside instead of crashing.
rowAt :: [a] -> Int -> Maybe a
rowAt xs n = go n xs
  where
    go !_ [] = Nothing
    go !k (y : ys)
      | k == 0 = Just y
      | k > 0 = go (k - 1) ys
      | otherwise = Nothing

rowsMatch :: [LM.Constructor] -> [LM.Constructor] -> Int -> Bool
rowsMatch rows sourceRows index =
  case (rowAt rows index, rowAt sourceRows index) of
    (Just r, Just s) -> r == s
    _ -> False

ensure :: Bool -> String -> Either String ()
ensure condition message = unless condition (Left message)
