-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Source-derived parked-foreign facts and refusal controls,
-- mirroring the @ModuleParkedInputLowerCheck@ idiom: synthetic
-- miniatures prove every role gate, info row and emission window,
-- and the captured parked program (@jstg\/Main.jstg.json@) proves the
-- per-body survey below.
--
-- Per-body survey (each role lowers against its verified RTS leg):
--
-- * The literal-fd write body (source @emit@) replays the
--   synchronous unsafe @FdWrite.write@ leg over fd @1#@
--   (@FdWrite.java:47@, @Codegen.java:7672@).
-- * The formal-fd write body (source @c_write@) replays the same leg
--   over the formal fd and boxes the @int@ result into @I#@ through
--   the established @Con$W1@ window (@ModuleBoxedWordCall.hs:262@).
-- * The two-address belch body (source @c_belch@) replays the frozen
--   @ErrorBelchOps.errorBelch2@ leg (@ErrorBelchOps.java:107@,
--   @Codegen.java:6037@) and publishes the lifted @()@ worker.
-- * The ready-marker body (source @emitReady@) replays the same
--   belch leg over two STATIC string globals and publishes nothing.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import Jstg.Json (parseJson)
import ModuleRequest
import ModuleParkedInputForeign
import System.Environment (getArgs)

main :: IO ()
main = do
  argv <- getArgs
  case argv of
    [] -> pure ()
    [capturePath] -> checkCaptured capturePath
    _ -> fail "usage: ModuleParkedInputForeignCheck [captured-parked-Main.jstg.json]"
  assert "admission proposal pins the two synchronous unsafe legs"
    (proposedForeignAdmission ==
      [ ("ghcjvm.rts.FdWrite", "write", "(JLjava/lang/Object;J)J")
      , ("ghcjvm.rts.ErrorBelchOps", "errorBelch2", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V")
      ])
  checkWriteLit
  checkWriteFormal
  checkBelchFormal
  checkBelchReady
  checkRenamed
  checkRenamed2

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)

right :: String -> Either String a -> IO a
right label = either (fail . ((label ++ ": ") ++)) pure

unit, modul :: String
unit = "parksynth"
modul = "ParkMini"

intR, liftedR, addrR, wordR :: AstRep
intR = AstRep "int"
liftedR = AstRep "lifted"
addrR = AstRep "addr"
wordR = AstRep "word"

voidTok :: AstIdent
voidTok = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing

-- | A source-local binder: no unit\/module, so it never classifies as
-- a global.
localB :: String -> Integer -> [AstRep] -> AstBinder
localB name ord reps =
  AstBinder (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)) reps Nothing

-- | A top-level binder of the miniature document.
topB :: String -> [AstRep] -> AstBinder
topB name reps =
  AstBinder (AstIdent BindingEntity (Just unit) (Just modul) "v" name Nothing Nothing) reps (Just True)

soloC, unitC, intBoxC, intTyconC :: AstIdent
soloC = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
unitC = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "(##)" Nothing Nothing
intBoxC = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "I#" Nothing Nothing
intTyconC = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
  "t" "Int" Nothing Nothing

miniIdentity :: String -> LM.Identity
miniIdentity name = LM.Identity "binding" unit modul name "v" Nothing Nothing

voidCon :: AstExpr
voidCon = AstCon unitC [] []

-- | One foreign case over the named static operation.
foreignCase :: String -> String -> [AstArg] -> [AstRep] -> AstExpr -> AstExpr
foreignCase conv label args reps altTail =
  foreignCaseS conv "unsafe" label args reps altTail

-- | One foreign case with explicit safety (the safe-import refusal rows).
foreignCaseS :: String -> String -> String -> [AstArg] -> [AstRep] -> AstExpr -> AstExpr
foreignCaseS conv safety label args reps altTail = AstCase
  (AstOp (ForeignStatic conv safety label True) (args ++ [AstVar voidTok]) reps Nothing)
  (localB "wild" 9 reps) (MultiAlt (toInteger (length reps)))
  [AstAlt (DataAlt (if null reps then unitC else soloC))
    (if null reps then [] else [localB "ds" 9 reps]) altTail]

foreignReq :: LM.Identity -> Integer -> Int -> [String] -> [String] -> [LM.Identity]
  -> [LM.StaticEntry] -> [LM.Constructor] -> ModuleRequest
foreignReq ident label arity spells result refs statics ctors = ModuleRequest
  { mrUnit = unit
  , mrModule = modul
  , mrDocHash = "parksynth"
  , mrSrcHash = "parksynth"
  , mrBlockEntries = []
  , mrProgramEntry = Nothing
  , mrImports = []
  , mrStatics = statics
  , mrStaticDefs = []
  , mrConstructors = ctors
  , mrLiterals = []
  , mrBindings = [row]
  , mrInventory = [ident]
  , mrRefusedBindings = []
  , mrRefusedRefs = []
  , mrBodyAlts = []
  }
  where
    row = ModuleBinding ident LM.KindFunction (Just label) (Just (toInteger arity))
      (Just spells) (Just result) Nothing Nothing refs Nothing Nothing

foreignAlt :: LM.Identity -> Integer -> Int -> [String] -> [String] -> [LM.Identity] -> RefBodyAlt
foreignAlt ident label arity spells result refs = RefBodyAlt ident label Function
  arity (fromInteger label) refs [] spells result

writeWrapper, belchSym :: String
writeWrapper = "ghczuwrapperZC0ZCmainZCMainZCwrite"
belchSym = "errorBelch2"

-- | The literal-fd write miniature (source @emit@ shape).
writeLitDoc :: AstDoc
writeLitDoc = AstDoc "2.2-draft" unit modul []
  [AstBindGroup False [AstBind (topB "emit" [liftedR]) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "dont-care" []
      [localB "addr" 0 [addrR], localB "n" 0 [wordR], localB "void" 0 []]
      (foreignCase "capi" writeWrapper
        [ AstLitArg (NumberLiteral "int" "1")
        , AstVar (binderIdent (localB "addr" 0 [addrR]))
        , AstVar (binderIdent (localB "n" 0 [wordR]))
        ] [intR] voidCon)
      (Just []) Nothing

writeLitReq :: ModuleRequest
writeLitReq = foreignReq emitIdentity 50 3 ["addr", "word", "void"] [] [] [] []

writeLitAlt :: RefBodyAlt
writeLitAlt = foreignAlt emitIdentity 50 3 ["addr", "word", "void"] [] []

emitIdentity :: LM.Identity
emitIdentity = miniIdentity "emit"

checkWriteLit :: IO ()
checkWriteLit = do
  assert "write-lit shape admits" (parkedForeignShape writeLitDoc emitIdentity)
  methods <- right "write-lit lowering"
    (lowerParkedForeignMethods writeLitDoc writeLitReq writeLitAlt)
  case methods of
    [m] -> do
      assert "write-lit lowers to one b50 method" (fmName m == "b50")
      assert "write-lit info counts the word lane and the ref lane"
        (fmInfos m == [MethodInfo 50 Function "b50" 3 1 1 0 0 False])
      assert "write-lit method carries the request hashes and descriptor"
        (fmDocHash m == "parksynth" && fmSrcHash m == "parksynth"
          && fmDescriptor m == "(Lghcjvm/rts/Fiber;)I"
          && fmOwner m == "hs/parksynth/ParkMini" && fmMaxLocals m == 5)
      let code = fmCode m
      assert "write-lit banks the address and count formals"
        ([ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 0
         , FArrayLoad, FStoreRef 2
         , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0
         , FArrayLoadLong, FStoreWord 3
         ] `isInfixOf` code)
      assert "write-lit replays FdWrite.write over fd 1 and returns RETURN"
        ([ FLdcLong 1, FLoadRef 2, FLoadWord 3
         , FInvokeStatic "ghcjvm.rts.FdWrite" "write" "(JLjava/lang/Object;J)J"
         , FPop2, FLdcInt 2, FIReturn
         ] `isInfixOf` code)
    _ -> fail "write-lit did not lower to exactly one method"
  assert "belch label on a write body refuses"
    (not (parkedForeignShape writeLitBelchLabelDoc emitIdentity))
  case lowerParkedForeignMethods writeLitBelchLabelDoc writeLitReq writeLitAlt of
    Left got -> assert "wrong label refused by name"
      (got == "parked foreign write body label disagrees with the captured "
        ++ writeWrapper ++ " contract: " ++ belchSym)
    Right _ -> fail "mislabeled write body unexpectedly admitted"
  case lowerParkedForeignMethods writeLitCcallDoc writeLitReq writeLitAlt of
    Left got -> assert "wrong conv refused by name"
      (got == "parked foreign write body conv disagrees with the captured capi contract: ccall")
    Right _ -> fail "ccall write body unexpectedly admitted"
  case lowerParkedForeignMethods writeLitFd2Doc writeLitReq writeLitAlt of
    Left got -> assert "wrong fd refused by name"
      (got == "parked foreign write body fd literal disagrees with the captured fd-1 contract: int 2")
    Right _ -> fail "fd-2 write body unexpectedly admitted"
  case lowerParkedForeignMethods writeLitArityDoc writeLitReq writeLitAlt of
    Left got -> assert "wrong arity refused by name"
      (got == "parked foreign write body arity disagrees with the captured 4-argument contract: 3")
    Right _ -> fail "short write body unexpectedly admitted"
  assert "safe import refuses"
    (not (parkedForeignShape writeLitSafeDoc emitIdentity))
  case lowerParkedForeignMethods writeLitSafeDoc writeLitReq writeLitAlt of
    Left got -> assert "wrong safety refused by name"
      (got == "parked foreign write body safety disagrees with the captured unsafe contract: safe")
    Right _ -> fail "safe write body unexpectedly admitted"
  assert "void result refuses"
    (not (parkedForeignShape writeLitVoidResultDoc emitIdentity))
  case lowerParkedForeignMethods writeLitVoidResultDoc writeLitReq writeLitAlt of
    Left got -> assert "wrong result refused by name"
      (got == "parked foreign write body result reps disagree with the captured [int] contract")
    Right _ -> fail "void-result write-lit body unexpectedly admitted"
  putStrLn "ModuleParkedInputForeignCheck: literal-fd write lowering and refusals passed"

-- | The formal-fd write miniature (source @c_write@ shape): the
-- scrutinee result is boxed into @I#@ by a non-recursive let and
-- returned lifted.
writeFormalDoc :: AstDoc
writeFormalDoc = AstDoc "2.2-draft" unit modul []
  [AstBindGroup False [AstBind (topB "c_write" [liftedR]) rhs]]
  [AstConstructor intBoxC intTyconC 1 1 (FieldReps [intR])]
  [AstTycon intTyconC [(intBoxC, 1)]] []
  where
    rhs = AstClosure "reentrant" "dont-care" []
      [ localB "fd" 0 [intR], localB "buf" 0 [addrR]
      , localB "count" 0 [wordR], localB "void" 0 []]
      (foreignCase "capi" writeWrapper
        [ AstVar (binderIdent (localB "fd" 0 [intR]))
        , AstVar (binderIdent (localB "buf" 0 [addrR]))
        , AstVar (binderIdent (localB "count" 0 [wordR]))
        ] [intR] boxTail)
      (Just [liftedR]) Nothing
    boxTail = AstLet False
      [AstBind (localB "sat" 1 [liftedR])
        (AstConRhs "current" intBoxC [AstVar resIdent] Nothing)]
      (AstCon soloC [AstVar (binderIdent (localB "sat" 1 [liftedR]))] [])
    resIdent = binderIdent (localB "ds" 9 [intR])

writeFormalCtor :: LM.Constructor
writeFormalCtor = LM.Constructor
  (LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing)
  1 ["int"]

writeFormalReq :: ModuleRequest
writeFormalReq = foreignReq cWriteIdentity 51 4
  ["int", "addr", "word", "void"] ["lifted"] [] [] [writeFormalCtor]

writeFormalAlt :: RefBodyAlt
writeFormalAlt = foreignAlt cWriteIdentity 51 4
  ["int", "addr", "word", "void"] ["lifted"] []

cWriteIdentity :: LM.Identity
cWriteIdentity = miniIdentity "c_write"

checkWriteFormal :: IO ()
checkWriteFormal = do
  assert "write-formal shape admits" (parkedForeignShape writeFormalDoc cWriteIdentity)
  methods <- right "write-formal lowering"
    (lowerParkedForeignMethods writeFormalDoc writeFormalReq writeFormalAlt)
  case methods of
    [m] -> do
      assert "write-formal lowers to one b51 method" (fmName m == "b51")
      assert "write-formal info counts both word-lane formals and the ref lane"
        (fmInfos m == [MethodInfo 51 Function "b51" 4 2 1 0 0 False])
      assert "write-formal method carries the request hashes and descriptor"
        (fmDocHash m == "parksynth" && fmSrcHash m == "parksynth"
          && fmDescriptor m == "(Lghcjvm/rts/Fiber;)I"
          && fmOwner m == "hs/parksynth/ParkMini" && fmMaxLocals m == 10)
      let code = fmCode m
      assert "write-formal banks the fd, buffer and count without overlap"
        ([ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 0
         , FArrayLoadLong, FStoreWord 2
         , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 0
         , FArrayLoad, FStoreRef 4
         , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J", FLdcInt 1
         , FArrayLoadLong, FStoreWord 5
         ] `isInfixOf` code)
      assert "write-formal replays FdWrite.write over the formal fd"
        ([ FLoadWord 2, FLoadRef 4, FLoadWord 5
         , FInvokeStatic "ghcjvm.rts.FdWrite" "write" "(JLjava/lang/Object;J)J"
         ] `isInfixOf` code)
      assert "write-formal narrows the long result to the int lane"
        ([FL2I, FI2L, FStoreWord 7] `isInfixOf` code)
      assert "write-formal boxes the int into I# through the cons window"
        ([ FNew "ghcjvm.rts.Con$W1", FDup
         , FLoadRef 0, FGetField "hs/parksynth/ParkMini" "cons" "[Lghcjvm/rts/Info;"
         , FLdcInt 0, FArrayLoad
         , FLoadWord 7
         , FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(Lghcjvm/rts/Info;J)V"
         , FLoadRef 1, FLdcLong 16
         , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess"
             "(Lghcjvm/rts/Fiber;J)V"
         , FStoreRef 9
         ] `isInfixOf` code)
      assert "write-formal publishes the box and returns RETURN"
        ([ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 0
         , FLoadRef 9, FArrayStore, FLdcInt 2, FIReturn
         ] `isInfixOf` code)
    _ -> fail "write-formal did not lower to exactly one method"
  case lowerParkedForeignMethods writeFormalVoidTailDoc writeFormalReq writeFormalAlt of
    Left got -> assert "wrong tail refused by name"
      (got == "parked foreign write body tail disagrees with the captured I# box contract")
    Right _ -> fail "void-tailed write-formal body unexpectedly admitted"
  case lowerParkedForeignMethods writeFormalVoidResultDoc writeFormalReq writeFormalAlt of
    Left got -> assert "wrong result refused by name"
      (got == "parked foreign write body result reps disagree with the captured [int] contract")
    Right _ -> fail "void-result write-formal body unexpectedly admitted"
  assert "ccall conv refuses"
    (not (parkedForeignShape writeFormalCcallDoc cWriteIdentity))
  case lowerParkedForeignMethods writeFormalCcallDoc writeFormalReq writeFormalAlt of
    Left got -> assert "wrong conv refused by name"
      (got == "parked foreign write body conv disagrees with the captured capi contract: ccall")
    Right _ -> fail "ccall write-formal body unexpectedly admitted"
  assert "safe import refuses"
    (not (parkedForeignShape writeFormalSafeDoc cWriteIdentity))
  case lowerParkedForeignMethods writeFormalSafeDoc writeFormalReq writeFormalAlt of
    Left got -> assert "wrong safety refused by name"
      (got == "parked foreign write body safety disagrees with the captured unsafe contract: safe")
    Right _ -> fail "safe write-formal body unexpectedly admitted"
  assert "belch label on a write body refuses"
    (not (parkedForeignShape writeFormalBelchLabelDoc cWriteIdentity))
  case lowerParkedForeignMethods writeFormalBelchLabelDoc writeFormalReq writeFormalAlt of
    Left got -> assert "wrong label refused by name"
      (got == "parked foreign write body label disagrees with the captured "
        ++ writeWrapper ++ " contract: " ++ belchSym)
    Right _ -> fail "mislabeled write-formal body unexpectedly admitted"
  assert "short arity refuses"
    (not (parkedForeignShape writeFormalArityDoc cWriteIdentity))
  case lowerParkedForeignMethods writeFormalArityDoc writeFormalReq writeFormalAlt of
    Left got -> assert "wrong arity refused by name"
      (got == "parked foreign write body arity disagrees with the captured 4-argument contract: 3")
    Right _ -> fail "short write-formal body unexpectedly admitted"
  putStrLn "ModuleParkedInputForeignCheck: formal-fd write lowering and refusals passed"
  where
    writeFormalVoidTailDoc = AstDoc "2.2-draft" unit modul []
      [AstBindGroup False [AstBind (topB "c_write" [liftedR]) rhs]]
      [AstConstructor intBoxC intTyconC 1 1 (FieldReps [intR])]
      [AstTycon intTyconC [(intBoxC, 1)]] []
      where
        rhs = AstClosure "reentrant" "dont-care" []
          [ localB "fd" 0 [intR], localB "buf" 0 [addrR]
          , localB "count" 0 [wordR], localB "void" 0 []]
          (foreignCase "capi" writeWrapper
            [ AstVar (binderIdent (localB "fd" 0 [intR]))
            , AstVar (binderIdent (localB "buf" 0 [addrR]))
            , AstVar (binderIdent (localB "count" 0 [wordR]))
            ] [intR] voidCon)
          (Just [liftedR]) Nothing
    writeFormalVoidResultDoc = AstDoc "2.2-draft" unit modul []
      [AstBindGroup False [AstBind (topB "c_write" [liftedR]) rhs]]
      [AstConstructor intBoxC intTyconC 1 1 (FieldReps [intR])]
      [AstTycon intTyconC [(intBoxC, 1)]] []
      where
        rhs = AstClosure "reentrant" "dont-care" []
          [ localB "fd" 0 [intR], localB "buf" 0 [addrR]
          , localB "count" 0 [wordR], localB "void" 0 []]
          (foreignCase "capi" writeWrapper
            [ AstVar (binderIdent (localB "fd" 0 [intR]))
            , AstVar (binderIdent (localB "buf" 0 [addrR]))
            , AstVar (binderIdent (localB "count" 0 [wordR]))
            ] [] voidCon)
          (Just [liftedR]) Nothing
    writeFormalCcallDoc = AstDoc "2.2-draft" unit modul []
      [AstBindGroup False [AstBind (topB "c_write" [liftedR]) rhs]]
      [AstConstructor intBoxC intTyconC 1 1 (FieldReps [intR])]
      [AstTycon intTyconC [(intBoxC, 1)]] []
      where
        rhs = AstClosure "reentrant" "dont-care" []
          [ localB "fd" 0 [intR], localB "buf" 0 [addrR]
          , localB "count" 0 [wordR], localB "void" 0 []]
          (foreignCase "ccall" writeWrapper
            [ AstVar (binderIdent (localB "fd" 0 [intR]))
            , AstVar (binderIdent (localB "buf" 0 [addrR]))
            , AstVar (binderIdent (localB "count" 0 [wordR]))
            ] [intR] boxTail)
          (Just [liftedR]) Nothing
        boxTail = AstLet False
          [AstBind (localB "sat" 1 [liftedR])
            (AstConRhs "current" intBoxC [AstVar resIdent] Nothing)]
          (AstCon soloC [AstVar (binderIdent (localB "sat" 1 [liftedR]))] [])
        resIdent = binderIdent (localB "ds" 9 [intR])
    writeFormalSafeDoc = AstDoc "2.2-draft" unit modul []
      [AstBindGroup False [AstBind (topB "c_write" [liftedR]) rhs]]
      [AstConstructor intBoxC intTyconC 1 1 (FieldReps [intR])]
      [AstTycon intTyconC [(intBoxC, 1)]] []
      where
        rhs = AstClosure "reentrant" "dont-care" []
          [ localB "fd" 0 [intR], localB "buf" 0 [addrR]
          , localB "count" 0 [wordR], localB "void" 0 []]
          (foreignCaseS "capi" "safe" writeWrapper
            [ AstVar (binderIdent (localB "fd" 0 [intR]))
            , AstVar (binderIdent (localB "buf" 0 [addrR]))
            , AstVar (binderIdent (localB "count" 0 [wordR]))
            ] [intR] boxTail)
          (Just [liftedR]) Nothing
        boxTail = AstLet False
          [AstBind (localB "sat" 1 [liftedR])
            (AstConRhs "current" intBoxC [AstVar resIdent] Nothing)]
          (AstCon soloC [AstVar (binderIdent (localB "sat" 1 [liftedR]))] [])
        resIdent = binderIdent (localB "ds" 9 [intR])
    writeFormalBelchLabelDoc = AstDoc "2.2-draft" unit modul []
      [AstBindGroup False [AstBind (topB "c_write" [liftedR]) rhs]]
      [AstConstructor intBoxC intTyconC 1 1 (FieldReps [intR])]
      [AstTycon intTyconC [(intBoxC, 1)]] []
      where
        rhs = AstClosure "reentrant" "dont-care" []
          [ localB "fd" 0 [intR], localB "buf" 0 [addrR]
          , localB "count" 0 [wordR], localB "void" 0 []]
          (foreignCase "capi" belchSym
            [ AstVar (binderIdent (localB "fd" 0 [intR]))
            , AstVar (binderIdent (localB "buf" 0 [addrR]))
            , AstVar (binderIdent (localB "count" 0 [wordR]))
            ] [intR] boxTail)
          (Just [liftedR]) Nothing
        boxTail = AstLet False
          [AstBind (localB "sat" 1 [liftedR])
            (AstConRhs "current" intBoxC [AstVar resIdent] Nothing)]
          (AstCon soloC [AstVar (binderIdent (localB "sat" 1 [liftedR]))] [])
        resIdent = binderIdent (localB "ds" 9 [intR])
    writeFormalArityDoc = AstDoc "2.2-draft" unit modul []
      [AstBindGroup False [AstBind (topB "c_write" [liftedR]) rhs]]
      [AstConstructor intBoxC intTyconC 1 1 (FieldReps [intR])]
      [AstTycon intTyconC [(intBoxC, 1)]] []
      where
        rhs = AstClosure "reentrant" "dont-care" []
          [ localB "fd" 0 [intR], localB "buf" 0 [addrR]
          , localB "count" 0 [wordR], localB "void" 0 []]
          (foreignCase "capi" writeWrapper
            [ AstVar (binderIdent (localB "fd" 0 [intR]))
            , AstVar (binderIdent (localB "buf" 0 [addrR]))
            ] [intR] boxTail)
          (Just [liftedR]) Nothing
        boxTail = AstLet False
          [AstBind (localB "sat" 1 [liftedR])
            (AstConRhs "current" intBoxC [AstVar resIdent] Nothing)]
          (AstCon soloC [AstVar (binderIdent (localB "sat" 1 [liftedR]))] [])
        resIdent = binderIdent (localB "ds" 9 [intR])
writeLitBelchLabelDoc :: AstDoc
writeLitBelchLabelDoc = AstDoc "2.2-draft" unit modul []
      [AstBindGroup False [AstBind (topB "emit" [liftedR]) rhs]] [] [] []
      where
        rhs = AstClosure "reentrant" "dont-care" []
          [localB "addr" 0 [addrR], localB "n" 0 [wordR], localB "void" 0 []]
          (foreignCase "capi" belchSym
            [ AstLitArg (NumberLiteral "int" "1")
            , AstVar (binderIdent (localB "addr" 0 [addrR]))
            , AstVar (binderIdent (localB "n" 0 [wordR]))
            ] [intR] voidCon)
          (Just []) Nothing
writeLitCcallDoc :: AstDoc
writeLitCcallDoc = AstDoc "2.2-draft" unit modul []
      [AstBindGroup False [AstBind (topB "emit" [liftedR]) rhs]] [] [] []
      where
        rhs = AstClosure "reentrant" "dont-care" []
          [localB "addr" 0 [addrR], localB "n" 0 [wordR], localB "void" 0 []]
          (foreignCase "ccall" writeWrapper
            [ AstLitArg (NumberLiteral "int" "1")
            , AstVar (binderIdent (localB "addr" 0 [addrR]))
            , AstVar (binderIdent (localB "n" 0 [wordR]))
            ] [intR] voidCon)
          (Just []) Nothing
writeLitFd2Doc :: AstDoc
writeLitFd2Doc = AstDoc "2.2-draft" unit modul []
      [AstBindGroup False [AstBind (topB "emit" [liftedR]) rhs]] [] [] []
      where
        rhs = AstClosure "reentrant" "dont-care" []
          [localB "addr" 0 [addrR], localB "n" 0 [wordR], localB "void" 0 []]
          (foreignCase "capi" writeWrapper
            [ AstLitArg (NumberLiteral "int" "2")
            , AstVar (binderIdent (localB "addr" 0 [addrR]))
            , AstVar (binderIdent (localB "n" 0 [wordR]))
            ] [intR] voidCon)
          (Just []) Nothing
writeLitArityDoc :: AstDoc
writeLitArityDoc = AstDoc "2.2-draft" unit modul []
      [AstBindGroup False [AstBind (topB "emit" [liftedR]) rhs]] [] [] []
      where
        rhs = AstClosure "reentrant" "dont-care" []
          [localB "addr" 0 [addrR], localB "n" 0 [wordR], localB "void" 0 []]
          (foreignCase "capi" writeWrapper
            [ AstVar (binderIdent (localB "addr" 0 [addrR]))
            , AstVar (binderIdent (localB "n" 0 [wordR]))
            ] [intR] voidCon)
          (Just []) Nothing
writeLitSafeDoc :: AstDoc
writeLitSafeDoc = AstDoc "2.2-draft" unit modul []
      [AstBindGroup False [AstBind (topB "emit" [liftedR]) rhs]] [] [] []
      where
        rhs = AstClosure "reentrant" "dont-care" []
          [localB "addr" 0 [addrR], localB "n" 0 [wordR], localB "void" 0 []]
          (foreignCaseS "capi" "safe" writeWrapper
            [ AstLitArg (NumberLiteral "int" "1")
            , AstVar (binderIdent (localB "addr" 0 [addrR]))
            , AstVar (binderIdent (localB "n" 0 [wordR]))
            ] [intR] voidCon)
          (Just []) Nothing
writeLitVoidResultDoc :: AstDoc
writeLitVoidResultDoc = AstDoc "2.2-draft" unit modul []
      [AstBindGroup False [AstBind (topB "emit" [liftedR]) rhs]] [] [] []
      where
        rhs = AstClosure "reentrant" "dont-care" []
          [localB "addr" 0 [addrR], localB "n" 0 [wordR], localB "void" 0 []]
          (foreignCase "capi" writeWrapper
            [ AstLitArg (NumberLiteral "int" "1")
            , AstVar (binderIdent (localB "addr" 0 [addrR]))
            , AstVar (binderIdent (localB "n" 0 [wordR]))
            ] [] voidCon)
          (Just []) Nothing

unitWorkerIdent :: AstIdent
unitWorkerIdent = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Tuple")
  "v" "()" Nothing Nothing

unitWorkerIdentity :: LM.Identity
unitWorkerIdentity = LM.Identity "binding" "ghc-internal" "GHC.Internal.Tuple" "()" "v" Nothing Nothing

-- | The two-address belch miniature (source @c_belch@ shape): the
-- tail returns the lifted @()@ worker proven by its unique external
-- con-worker declaration.
belchFormalDoc :: AstDoc
belchFormalDoc = AstDoc "2.2-draft" unit modul []
  [AstBindGroup False [AstBind (topB "c_belch" [liftedR]) rhs]] [] []
  [AstExternal unitWorkerIdent 0 "constructor" "con-worker" (Just [liftedR]) Nothing]
  where
    rhs = AstClosure "reentrant" "dont-care" []
      [localB "fmt" 0 [addrR], localB "msg" 0 [addrR], localB "void" 0 []]
      (foreignCase "ccall" belchSym
        [ AstVar (binderIdent (localB "fmt" 0 [addrR]))
        , AstVar (binderIdent (localB "msg" 0 [addrR]))
        ] [] unitTail)
      (Just [liftedR]) Nothing
    unitTail = AstCon soloC [AstVar unitWorkerIdent] []

belchFormalReq :: ModuleRequest
belchFormalReq = foreignReq cBelchIdentity 52 3
  ["addr", "addr", "void"] ["lifted"] [unitWorkerIdentity]
  [LM.StaticEntry unitWorkerIdentity "static"] []

belchFormalAlt :: RefBodyAlt
belchFormalAlt = foreignAlt cBelchIdentity 52 3
  ["addr", "addr", "void"] ["lifted"] [unitWorkerIdentity]

cBelchIdentity :: LM.Identity
cBelchIdentity = miniIdentity "c_belch"

checkBelchFormal :: IO ()
checkBelchFormal = do
  assert "belch-formal shape admits" (parkedForeignShape belchFormalDoc cBelchIdentity)
  methods <- right "belch-formal lowering"
    (lowerParkedForeignMethods belchFormalDoc belchFormalReq belchFormalAlt)
  case methods of
    [m] -> do
      assert "belch-formal lowers to one b52 method" (fmName m == "b52")
      assert "belch-formal info counts both address formals on the ref bank"
        (fmInfos m == [MethodInfo 52 Function "b52" 3 0 2 0 0 False])
      assert "belch-formal method carries the request hashes and descriptor"
        (fmDocHash m == "parksynth" && fmSrcHash m == "parksynth"
          && fmDescriptor m == "(Lghcjvm/rts/Fiber;)I"
          && fmOwner m == "hs/parksynth/ParkMini" && fmMaxLocals m == 4)
      let code = fmCode m
      assert "belch-formal replays errorBelch2 with the fiber first"
        ([ FLoadRef 1, FLoadRef 2, FLoadRef 3
         , FInvokeStatic "ghcjvm.rts.ErrorBelchOps" "errorBelch2"
             "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V"
         ] `isInfixOf` code)
      assert "belch-formal publishes the () worker from statics and returns RETURN"
        ([ FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 0
         , FLoadRef 0, FGetField "hs/parksynth/ParkMini" "statics" "[Ljava/lang/Object;"
         , FLdcInt 0, FArrayLoad, FArrayStore, FLdcInt 2, FIReturn
         ] `isInfixOf` code)
    _ -> fail "belch-formal did not lower to exactly one method"
  case lowerParkedForeignMethods belchFormalCapiDoc belchFormalReq belchFormalAlt of
    Left got -> assert "wrong conv refused by name"
      (got == "parked foreign belch body conv disagrees with the captured ccall contract: capi")
    Right _ -> fail "capi belch body unexpectedly admitted"
  case lowerParkedForeignMethods belchFormalVoidTailDoc belchFormalReq belchFormalAlt of
    Left got -> assert "wrong tail refused by name"
      (got == "parked foreign belch body tail disagrees with the captured () worker contract")
    Right _ -> fail "void-tailed belch-formal body unexpectedly admitted"
  assert "safe import refuses"
    (not (parkedForeignShape belchFormalSafeDoc cBelchIdentity))
  case lowerParkedForeignMethods belchFormalSafeDoc belchFormalReq belchFormalAlt of
    Left got -> assert "wrong safety refused by name"
      (got == "parked foreign belch body safety disagrees with the captured unsafe contract: safe")
    Right _ -> fail "safe belch body unexpectedly admitted"
  assert "write label on a belch body refuses"
    (not (parkedForeignShape belchFormalWriteLabelDoc cBelchIdentity))
  case lowerParkedForeignMethods belchFormalWriteLabelDoc belchFormalReq belchFormalAlt of
    Left got -> assert "wrong label refused by name"
      (got == "parked foreign belch body label disagrees with the captured errorBelch2 contract: "
        ++ writeWrapper)
    Right _ -> fail "mislabeled belch-formal body unexpectedly admitted"
  assert "short arity refuses"
    (not (parkedForeignShape belchFormalArityDoc cBelchIdentity))
  case lowerParkedForeignMethods belchFormalArityDoc belchFormalReq belchFormalAlt of
    Left got -> assert "wrong arity refused by name"
      (got == "parked foreign belch body arity disagrees with the captured 3-argument contract: 2")
    Right _ -> fail "short belch-formal body unexpectedly admitted"
  assert "int result refuses"
    (not (parkedForeignShape belchFormalIntResultDoc cBelchIdentity))
  case lowerParkedForeignMethods belchFormalIntResultDoc belchFormalReq belchFormalAlt of
    Left got -> assert "wrong result refused by name"
      (got == "parked foreign belch body result reps disagree with the captured [] contract")
    Right _ -> fail "int-result belch-formal body unexpectedly admitted"
  assert "unproven unit worker refuses"
    (not (parkedForeignShape belchFormalBareUnitDoc cBelchIdentity))
  case lowerParkedForeignMethods belchFormalBareUnitDoc belchFormalReq belchFormalAlt of
    Left got -> assert "unproven callee refused by name"
      (got == "parked foreign belch body unit actual lacks a unique lifted nullary constructor declaration")
    Right _ -> fail "unproven-callee belch-formal body unexpectedly admitted"
  putStrLn "ModuleParkedInputForeignCheck: two-address belch lowering and refusals passed"

belchFormalCapiDoc :: AstDoc
belchFormalCapiDoc = AstDoc "2.2-draft" unit modul []
  [AstBindGroup False [AstBind (topB "c_belch" [liftedR]) rhs]] [] []
  [AstExternal unitWorkerIdent 0 "constructor" "con-worker" (Just [liftedR]) Nothing]
  where
    rhs = AstClosure "reentrant" "dont-care" []
      [localB "fmt" 0 [addrR], localB "msg" 0 [addrR], localB "void" 0 []]
      (foreignCase "capi" belchSym
        [ AstVar (binderIdent (localB "fmt" 0 [addrR]))
        , AstVar (binderIdent (localB "msg" 0 [addrR]))
        ] [] unitTail)
      (Just [liftedR]) Nothing
    unitTail = AstCon soloC [AstVar unitWorkerIdent] []

belchFormalVoidTailDoc :: AstDoc
belchFormalVoidTailDoc = AstDoc "2.2-draft" unit modul []
  [AstBindGroup False [AstBind (topB "c_belch" [liftedR]) rhs]] [] []
  [AstExternal unitWorkerIdent 0 "constructor" "con-worker" (Just [liftedR]) Nothing]
  where
    rhs = AstClosure "reentrant" "dont-care" []
      [localB "fmt" 0 [addrR], localB "msg" 0 [addrR], localB "void" 0 []]
      (foreignCase "ccall" belchSym
        [ AstVar (binderIdent (localB "fmt" 0 [addrR]))
        , AstVar (binderIdent (localB "msg" 0 [addrR]))
        ] [] voidCon)
      (Just [liftedR]) Nothing

belchFormalSafeDoc :: AstDoc
belchFormalSafeDoc = AstDoc "2.2-draft" unit modul []
  [AstBindGroup False [AstBind (topB "c_belch" [liftedR]) rhs]] [] []
  [AstExternal unitWorkerIdent 0 "constructor" "con-worker" (Just [liftedR]) Nothing]
  where
    rhs = AstClosure "reentrant" "dont-care" []
      [localB "fmt" 0 [addrR], localB "msg" 0 [addrR], localB "void" 0 []]
      (foreignCaseS "ccall" "safe" belchSym
        [ AstVar (binderIdent (localB "fmt" 0 [addrR]))
        , AstVar (binderIdent (localB "msg" 0 [addrR]))
        ] [] unitTail)
      (Just [liftedR]) Nothing
    unitTail = AstCon soloC [AstVar unitWorkerIdent] []

belchFormalWriteLabelDoc :: AstDoc
belchFormalWriteLabelDoc = AstDoc "2.2-draft" unit modul []
  [AstBindGroup False [AstBind (topB "c_belch" [liftedR]) rhs]] [] []
  [AstExternal unitWorkerIdent 0 "constructor" "con-worker" (Just [liftedR]) Nothing]
  where
    rhs = AstClosure "reentrant" "dont-care" []
      [localB "fmt" 0 [addrR], localB "msg" 0 [addrR], localB "void" 0 []]
      (foreignCase "ccall" writeWrapper
        [ AstVar (binderIdent (localB "fmt" 0 [addrR]))
        , AstVar (binderIdent (localB "msg" 0 [addrR]))
        ] [] unitTail)
      (Just [liftedR]) Nothing
    unitTail = AstCon soloC [AstVar unitWorkerIdent] []

belchFormalArityDoc :: AstDoc
belchFormalArityDoc = AstDoc "2.2-draft" unit modul []
  [AstBindGroup False [AstBind (topB "c_belch" [liftedR]) rhs]] [] []
  [AstExternal unitWorkerIdent 0 "constructor" "con-worker" (Just [liftedR]) Nothing]
  where
    rhs = AstClosure "reentrant" "dont-care" []
      [localB "fmt" 0 [addrR], localB "msg" 0 [addrR], localB "void" 0 []]
      (foreignCase "ccall" belchSym
        [ AstVar (binderIdent (localB "fmt" 0 [addrR]))
        ] [] unitTail)
      (Just [liftedR]) Nothing
    unitTail = AstCon soloC [AstVar unitWorkerIdent] []

belchFormalIntResultDoc :: AstDoc
belchFormalIntResultDoc = AstDoc "2.2-draft" unit modul []
  [AstBindGroup False [AstBind (topB "c_belch" [liftedR]) rhs]] [] []
  [AstExternal unitWorkerIdent 0 "constructor" "con-worker" (Just [liftedR]) Nothing]
  where
    rhs = AstClosure "reentrant" "dont-care" []
      [localB "fmt" 0 [addrR], localB "msg" 0 [addrR], localB "void" 0 []]
      (foreignCase "ccall" belchSym
        [ AstVar (binderIdent (localB "fmt" 0 [addrR]))
        , AstVar (binderIdent (localB "msg" 0 [addrR]))
        ] [intR] voidCon)
      (Just [liftedR]) Nothing

-- | The two-address belch shape with no external declaration for the
-- @()@ worker: the unproven-callee refusal row.
belchFormalBareUnitDoc :: AstDoc
belchFormalBareUnitDoc = AstDoc "2.2-draft" unit modul []
  [AstBindGroup False [AstBind (topB "c_belch" [liftedR]) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "dont-care" []
      [localB "fmt" 0 [addrR], localB "msg" 0 [addrR], localB "void" 0 []]
      (foreignCase "ccall" belchSym
        [ AstVar (binderIdent (localB "fmt" 0 [addrR]))
        , AstVar (binderIdent (localB "msg" 0 [addrR]))
        ] [] unitTail)
      (Just [liftedR]) Nothing
    unitTail = AstCon soloC [AstVar unitWorkerIdent] []

fmtIdent, msgIdent :: AstIdent
fmtIdent = AstIdent BindingEntity (Just unit) (Just modul) "v" "fmt" Nothing Nothing
msgIdent = AstIdent BindingEntity (Just unit) (Just modul) "v" "msg" Nothing Nothing

fmtIdentity, msgIdentity :: LM.Identity
fmtIdentity = LM.Identity "binding" unit modul "fmt" "v" Nothing Nothing
msgIdentity = LM.Identity "binding" unit modul "msg" "v" Nothing Nothing

-- | The ready-marker miniature (source @emitReady@ shape): the
-- scrutinee runs @errorBelch2@ over two DISTINCT STATIC string
-- globals and the tail is void.
belchReadyDoc :: AstDoc
belchReadyDoc = AstDoc "2.2-draft" unit modul []
  [ AstBindGroup False [AstBind (topB "emitReady" [liftedR]) rhs]
  , AstString (topB "fmt" [addrR]) "fmt-bytes"
  , AstString (topB "msg" [addrR]) "msg-bytes"
  ] [] [] []
  where
    rhs = AstClosure "reentrant" "dont-care" [] [localB "void" 0 []]
      (foreignCase "ccall" belchSym [AstVar fmtIdent, AstVar msgIdent] [] voidCon)
      (Just []) Nothing

belchReadyReq :: ModuleRequest
belchReadyReq = foreignReq emitReadyIdentity 53 1 ["void"] [] [fmtIdentity, msgIdentity]
  [LM.StaticEntry fmtIdentity "addr", LM.StaticEntry msgIdentity "addr"] []

belchReadyAlt :: RefBodyAlt
belchReadyAlt = foreignAlt emitReadyIdentity 53 1 ["void"] [] [fmtIdentity, msgIdentity]

emitReadyIdentity :: LM.Identity
emitReadyIdentity = miniIdentity "emitReady"

checkBelchReady :: IO ()
checkBelchReady = do
  assert "belch-ready shape admits" (parkedForeignShape belchReadyDoc emitReadyIdentity)
  methods <- right "belch-ready lowering"
    (lowerParkedForeignMethods belchReadyDoc belchReadyReq belchReadyAlt)
  case methods of
    [m] -> do
      assert "belch-ready lowers to one b53 method" (fmName m == "b53")
      assert "belch-ready info is one FUNCTION row at the base"
        (fmInfos m == [MethodInfo 53 Function "b53" 1 0 0 0 0 False])
      assert "belch-ready method carries the request hashes and descriptor"
        (fmDocHash m == "parksynth" && fmSrcHash m == "parksynth"
          && fmDescriptor m == "(Lghcjvm/rts/Fiber;)I"
          && fmOwner m == "hs/parksynth/ParkMini" && fmMaxLocals m == 2)
      let code = fmCode m
      assert "belch-ready replays errorBelch2 over the two statics and returns RETURN"
        ([ FLoadRef 1
         , FLoadRef 0, FGetField "hs/parksynth/ParkMini" "statics" "[Ljava/lang/Object;"
         , FLdcInt 0, FArrayLoad
         , FLoadRef 0, FGetField "hs/parksynth/ParkMini" "statics" "[Ljava/lang/Object;"
         , FLdcInt 1, FArrayLoad
         , FInvokeStatic "ghcjvm.rts.ErrorBelchOps" "errorBelch2"
             "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V"
         , FLdcInt 2, FIReturn
         ] `isInfixOf` code)
    _ -> fail "belch-ready did not lower to exactly one method"
  assert "safe import refuses"
    (not (parkedForeignShape belchReadySafeDoc emitReadyIdentity))
  case lowerParkedForeignMethods belchReadySafeDoc belchReadyReq belchReadyAlt of
    Left got -> assert "wrong safety refused by name"
      (got == "parked foreign belch body safety disagrees with the captured unsafe contract: safe")
    Right _ -> fail "safe belch body unexpectedly admitted"
  assert "duplicated globals refuse"
    (not (parkedForeignShape belchReadyDupDoc emitReadyIdentity))
  case lowerParkedForeignMethods belchReadyDupDoc belchReadyReq belchReadyAlt of
    Left got -> assert "duplicated globals refused by name"
      (got == "parked foreign belch body format and message globals are not distinct")
    Right _ -> fail "duplicated-global belch body unexpectedly admitted"
  assert "capi conv refuses"
    (not (parkedForeignShape belchReadyCapiDoc emitReadyIdentity))
  case lowerParkedForeignMethods belchReadyCapiDoc belchReadyReq belchReadyAlt of
    Left got -> assert "wrong conv refused by name"
      (got == "parked foreign belch body conv disagrees with the captured ccall contract: capi")
    Right _ -> fail "capi belch-ready body unexpectedly admitted"
  assert "write label on a belch body refuses"
    (not (parkedForeignShape belchReadyWriteLabelDoc emitReadyIdentity))
  case lowerParkedForeignMethods belchReadyWriteLabelDoc belchReadyReq belchReadyAlt of
    Left got -> assert "wrong label refused by name"
      (got == "parked foreign belch body label disagrees with the captured errorBelch2 contract: "
        ++ writeWrapper)
    Right _ -> fail "mislabeled belch-ready body unexpectedly admitted"
  assert "short arity refuses"
    (not (parkedForeignShape belchReadyArityDoc emitReadyIdentity))
  case lowerParkedForeignMethods belchReadyArityDoc belchReadyReq belchReadyAlt of
    Left got -> assert "wrong arity refused by name"
      (got == "parked foreign belch body arity disagrees with the captured 3-argument contract: 2")
    Right _ -> fail "short belch-ready body unexpectedly admitted"
  assert "int result refuses"
    (not (parkedForeignShape belchReadyIntResultDoc emitReadyIdentity))
  case lowerParkedForeignMethods belchReadyIntResultDoc belchReadyReq belchReadyAlt of
    Left got -> assert "wrong result refused by name"
      (got == "parked foreign belch body result reps disagree with the captured [] contract")
    Right _ -> fail "int-result belch-ready body unexpectedly admitted"
  assert "undeclared string global refuses"
    (not (parkedForeignShape belchReadyBareDoc emitReadyIdentity))
  case lowerParkedForeignMethods belchReadyBareDoc belchReadyReq belchReadyAlt of
    Left got -> assert "unproven callee refused by name"
      (got == "parked foreign belch body string global lacks a unique source STATIC addr declaration")
    Right _ -> fail "unproven-callee belch-ready body unexpectedly admitted"
  putStrLn "ModuleParkedInputForeignCheck: ready-marker lowering and refusals passed"

belchReadySafeDoc :: AstDoc
belchReadySafeDoc = AstDoc "2.2-draft" unit modul []
  [ AstBindGroup False [AstBind (topB "emitReady" [liftedR]) rhs]
  , AstString (topB "fmt" [addrR]) "fmt-bytes"
  , AstString (topB "msg" [addrR]) "msg-bytes"
  ] [] [] []
  where
    rhs = AstClosure "reentrant" "dont-care" [] [localB "void" 0 []]
      (safeCase [AstVar fmtIdent, AstVar msgIdent]) (Just []) Nothing
    safeCase args = AstCase
      (AstOp (ForeignStatic "ccall" "safe" belchSym True) (args ++ [AstVar voidTok]) [] Nothing)
      (localB "wild" 9 []) (MultiAlt 0)
      [AstAlt (DataAlt unitC) [] voidCon]

belchReadyDupDoc :: AstDoc
belchReadyDupDoc = AstDoc "2.2-draft" unit modul []
  [ AstBindGroup False [AstBind (topB "emitReady" [liftedR]) rhs]
  , AstString (topB "fmt" [addrR]) "fmt-bytes"
  , AstString (topB "msg" [addrR]) "msg-bytes"
  ] [] [] []
  where
    rhs = AstClosure "reentrant" "dont-care" [] [localB "void" 0 []]
      (foreignCase "ccall" belchSym [AstVar fmtIdent, AstVar fmtIdent] [] voidCon)
      (Just []) Nothing

belchReadyCapiDoc :: AstDoc
belchReadyCapiDoc = AstDoc "2.2-draft" unit modul []
  [ AstBindGroup False [AstBind (topB "emitReady" [liftedR]) rhs]
  , AstString (topB "fmt" [addrR]) "fmt-bytes"
  , AstString (topB "msg" [addrR]) "msg-bytes"
  ] [] [] []
  where
    rhs = AstClosure "reentrant" "dont-care" [] [localB "void" 0 []]
      (foreignCase "capi" belchSym [AstVar fmtIdent, AstVar msgIdent] [] voidCon)
      (Just []) Nothing

belchReadyWriteLabelDoc :: AstDoc
belchReadyWriteLabelDoc = AstDoc "2.2-draft" unit modul []
  [ AstBindGroup False [AstBind (topB "emitReady" [liftedR]) rhs]
  , AstString (topB "fmt" [addrR]) "fmt-bytes"
  , AstString (topB "msg" [addrR]) "msg-bytes"
  ] [] [] []
  where
    rhs = AstClosure "reentrant" "dont-care" [] [localB "void" 0 []]
      (foreignCase "ccall" writeWrapper [AstVar fmtIdent, AstVar msgIdent] [] voidCon)
      (Just []) Nothing

belchReadyArityDoc :: AstDoc
belchReadyArityDoc = AstDoc "2.2-draft" unit modul []
  [ AstBindGroup False [AstBind (topB "emitReady" [liftedR]) rhs]
  , AstString (topB "fmt" [addrR]) "fmt-bytes"
  , AstString (topB "msg" [addrR]) "msg-bytes"
  ] [] [] []
  where
    rhs = AstClosure "reentrant" "dont-care" [] [localB "void" 0 []]
      (foreignCase "ccall" belchSym [AstVar fmtIdent] [] voidCon)
      (Just []) Nothing

belchReadyIntResultDoc :: AstDoc
belchReadyIntResultDoc = AstDoc "2.2-draft" unit modul []
  [ AstBindGroup False [AstBind (topB "emitReady" [liftedR]) rhs]
  , AstString (topB "fmt" [addrR]) "fmt-bytes"
  , AstString (topB "msg" [addrR]) "msg-bytes"
  ] [] [] []
  where
    rhs = AstClosure "reentrant" "dont-care" [] [localB "void" 0 []]
      (foreignCase "ccall" belchSym [AstVar fmtIdent, AstVar msgIdent] [intR] voidCon)
      (Just []) Nothing

-- | The ready-marker shape with no STATIC string declarations: the
-- unproven-callee refusal row.
belchReadyBareDoc :: AstDoc
belchReadyBareDoc = AstDoc "2.2-draft" unit modul []
  [AstBindGroup False [AstBind (topB "emitReady" [liftedR]) rhs]] [] [] []
  where
    rhs = AstClosure "reentrant" "dont-care" [] [localB "void" 0 []]
      (foreignCase "ccall" belchSym [AstVar fmtIdent, AstVar msgIdent] [] voidCon)
      (Just []) Nothing

-- | The renamed-fixture control: every Haskell-level name is
-- consistently renamed (bindings and string globals alike; the
-- C-ABI foreign labels and the GHC-external @()@ worker are
-- untouched) and every role still resolves. Role resolution never
-- depends on spelling.
checkRenamed :: IO ()
checkRenamed = do
  assert "renamed write-lit shape admits"
    (parkedForeignShape renamedDoc (miniIdentity "emit2"))
  renamedMethods <- right "renamed write-lit lowering"
    (lowerParkedForeignMethods renamedDoc renamedReq renamedAlt)
  assert "renamed write-lit lowers to one method" (length renamedMethods == 1)
  assert "renamed belch-ready shape admits"
    (parkedForeignShape renamedReadyDoc (miniIdentity "emitReady2"))
  renamedReady <- right "renamed belch-ready lowering"
    (lowerParkedForeignMethods renamedReadyDoc renamedReadyReq renamedReadyAlt)
  assert "renamed belch-ready lowers to one method" (length renamedReady == 1)
  putStrLn "ModuleParkedInputForeignCheck: renamed-fixture roles resolve"
  where
    renamedDoc = AstDoc "2.2-draft" unit modul []
      [AstBindGroup False [AstBind (topB "emit2" [liftedR]) rhs]] [] [] []
      where
        rhs = AstClosure "reentrant" "dont-care" []
          [localB "addr" 0 [addrR], localB "n" 0 [wordR], localB "void" 0 []]
          (foreignCase "capi" writeWrapper
            [ AstLitArg (NumberLiteral "int" "1")
            , AstVar (binderIdent (localB "addr" 0 [addrR]))
            , AstVar (binderIdent (localB "n" 0 [wordR]))
            ] [intR] voidCon)
          (Just []) Nothing
    renamedReq = foreignReq (miniIdentity "emit2") 50 3 ["addr", "word", "void"] [] [] [] []
    renamedAlt = foreignAlt (miniIdentity "emit2") 50 3 ["addr", "word", "void"] [] []
    renamedReadyDoc = AstDoc "2.2-draft" unit modul []
      [ AstBindGroup False [AstBind (topB "emitReady2" [liftedR]) rhs]
      , AstString (topB "fmt2" [addrR]) "fmt-bytes"
      , AstString (topB "msg2" [addrR]) "msg-bytes"
      ] [] [] []
      where
        rhs = AstClosure "reentrant" "dont-care" [] [localB "void" 0 []]
          (foreignCase "ccall" belchSym [AstVar fmt2Ident, AstVar msg2Ident] [] voidCon)
          (Just []) Nothing
        fmt2Ident = AstIdent BindingEntity (Just unit) (Just modul) "v" "fmt2" Nothing Nothing
        msg2Ident = AstIdent BindingEntity (Just unit) (Just modul) "v" "msg2" Nothing Nothing
    renamedReadyReq = foreignReq (miniIdentity "emitReady2") 53 1 ["void"] []
      [fmt2Identity, msg2Identity]
      [LM.StaticEntry fmt2Identity "addr", LM.StaticEntry msg2Identity "addr"] []
    renamedReadyAlt = foreignAlt (miniIdentity "emitReady2") 53 1 ["void"] []
      [fmt2Identity, msg2Identity]
    fmt2Identity = LM.Identity "binding" unit modul "fmt2" "v" Nothing Nothing
    msg2Identity = LM.Identity "binding" unit modul "msg2" "v" Nothing Nothing

-- | The second renamed-program control: all four roles respelled at
-- fresh placements (labels 70-73), plus non-foreign decoys under
-- parked-program names. Every role still resolves by body, the old
-- spellings resolve nothing, and the decoys (a @readerChild2@ over
-- write-lit formals, a @$wprog2@ over write-formal formals, both with
-- non-foreign bodies) stay outside the family: role resolution never
-- depends on spelling or placement.
checkRenamed2 :: IO ()
checkRenamed2 = do
  assert "renamed2 write-lit shape admits"
    (parkedForeignShape writeLitBDoc (miniIdentity "emitB"))
  assert "old write-lit spelling resolves nothing in the renamed doc"
    (not (parkedForeignShape writeLitBDoc emitIdentity))
  writeLitBMethods <- right "renamed2 write-lit lowering"
    (lowerParkedForeignMethods writeLitBDoc writeLitBReq writeLitBAlt)
  assert "renamed2 write-lit lowers to one b70 method over FdWrite.write"
    (map fmName writeLitBMethods == ["b70"]
      && any (FInvokeStatic "ghcjvm.rts.FdWrite" "write" "(JLjava/lang/Object;J)J" `elem`)
        (map fmCode writeLitBMethods))
  assert "renamed2 write-formal shape admits"
    (parkedForeignShape writeFormalBDoc (miniIdentity "c_writeB"))
  assert "old write-formal spelling resolves nothing in the renamed doc"
    (not (parkedForeignShape writeFormalBDoc cWriteIdentity))
  writeFormalBMethods <- right "renamed2 write-formal lowering"
    (lowerParkedForeignMethods writeFormalBDoc writeFormalBReq writeFormalBAlt)
  assert "renamed2 write-formal lowers to one b71 method boxing I#"
    (map fmName writeFormalBMethods == ["b71"]
      && any (FNew "ghcjvm.rts.Con$W1" `elem`) (map fmCode writeFormalBMethods))
  assert "renamed2 belch-formal shape admits"
    (parkedForeignShape belchFormalBDoc (miniIdentity "c_belchB"))
  assert "old belch-formal spelling resolves nothing in the renamed doc"
    (not (parkedForeignShape belchFormalBDoc cBelchIdentity))
  belchFormalBMethods <- right "renamed2 belch-formal lowering"
    (lowerParkedForeignMethods belchFormalBDoc belchFormalBReq belchFormalBAlt)
  assert "renamed2 belch-formal lowers to one b72 method over errorBelch2"
    (map fmName belchFormalBMethods == ["b72"]
      && any (FInvokeStatic "ghcjvm.rts.ErrorBelchOps" "errorBelch2"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V" `elem`)
        (map fmCode belchFormalBMethods))
  assert "renamed2 belch-ready shape admits"
    (parkedForeignShape belchReadyBDoc (miniIdentity "emitReadyB"))
  assert "old belch-ready spelling resolves nothing in the renamed doc"
    (not (parkedForeignShape belchReadyBDoc emitReadyIdentity))
  belchReadyBMethods <- right "renamed2 belch-ready lowering"
    (lowerParkedForeignMethods belchReadyBDoc belchReadyBReq belchReadyBAlt)
  assert "renamed2 belch-ready lowers to one b73 method over errorBelch2"
    (map fmName belchReadyBMethods == ["b73"]
      && any (FInvokeStatic "ghcjvm.rts.ErrorBelchOps" "errorBelch2"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V" `elem`)
        (map fmCode belchReadyBMethods))
  assert "renamed readerChild2 decoy stays outside the family"
    (not (parkedForeignShape decoyRDoc (miniIdentity "readerChild2")))
  case lowerParkedForeignMethods decoyRDoc decoyRReq decoyRAlt of
    Left got -> assert "decoy refused by name"
      (got == "parked foreign write body is not a single-alternative foreign case")
    Right _ -> fail "non-foreign readerChild2 body unexpectedly admitted"
  assert "renamed $wprog2 decoy stays outside the family"
    (not (parkedForeignShape decoyWDoc (miniIdentity "$wprog2")))
  case lowerParkedForeignMethods decoyWDoc decoyWReq decoyWAlt of
    Left got -> assert "decoy refused by name"
      (got == "parked foreign write body is not a single-alternative foreign case")
    Right _ -> fail "non-foreign $wprog2 body unexpectedly admitted"
  putStrLn "ModuleParkedInputForeignCheck: second renamed-program roles resolve"
  where
    writeLitBDoc = AstDoc "2.2-draft" unit modul []
      [AstBindGroup False [AstBind (topB "emitB" [liftedR]) rhs]] [] [] []
      where
        rhs = AstClosure "reentrant" "dont-care" []
          [localB "addr" 0 [addrR], localB "n" 0 [wordR], localB "void" 0 []]
          (foreignCase "capi" writeWrapper
            [ AstLitArg (NumberLiteral "int" "1")
            , AstVar (binderIdent (localB "addr" 0 [addrR]))
            , AstVar (binderIdent (localB "n" 0 [wordR]))
            ] [intR] voidCon)
          (Just []) Nothing
    writeLitBReq = foreignReq (miniIdentity "emitB") 70 3 ["addr", "word", "void"] [] [] [] []
    writeLitBAlt = foreignAlt (miniIdentity "emitB") 70 3 ["addr", "word", "void"] [] []
    writeFormalBDoc = AstDoc "2.2-draft" unit modul []
      [AstBindGroup False [AstBind (topB "c_writeB" [liftedR]) rhs]]
      [AstConstructor intBoxC intTyconC 1 1 (FieldReps [intR])]
      [AstTycon intTyconC [(intBoxC, 1)]] []
      where
        rhs = AstClosure "reentrant" "dont-care" []
          [ localB "fd" 0 [intR], localB "buf" 0 [addrR]
          , localB "count" 0 [wordR], localB "void" 0 []]
          (foreignCase "capi" writeWrapper
            [ AstVar (binderIdent (localB "fd" 0 [intR]))
            , AstVar (binderIdent (localB "buf" 0 [addrR]))
            , AstVar (binderIdent (localB "count" 0 [wordR]))
            ] [intR] boxTail)
          (Just [liftedR]) Nothing
        boxTail = AstLet False
          [AstBind (localB "sat" 1 [liftedR])
            (AstConRhs "current" intBoxC [AstVar resIdent] Nothing)]
          (AstCon soloC [AstVar (binderIdent (localB "sat" 1 [liftedR]))] [])
        resIdent = binderIdent (localB "ds" 9 [intR])
    writeFormalBReq = foreignReq (miniIdentity "c_writeB") 71 4
      ["int", "addr", "word", "void"] ["lifted"] [] [] [writeFormalCtor]
    writeFormalBAlt = foreignAlt (miniIdentity "c_writeB") 71 4
      ["int", "addr", "word", "void"] ["lifted"] []
    belchFormalBDoc = AstDoc "2.2-draft" unit modul []
      [AstBindGroup False [AstBind (topB "c_belchB" [liftedR]) rhs]] [] []
      [AstExternal unitWorkerIdent 0 "constructor" "con-worker" (Just [liftedR]) Nothing]
      where
        rhs = AstClosure "reentrant" "dont-care" []
          [localB "fmt" 0 [addrR], localB "msg" 0 [addrR], localB "void" 0 []]
          (foreignCase "ccall" belchSym
            [ AstVar (binderIdent (localB "fmt" 0 [addrR]))
            , AstVar (binderIdent (localB "msg" 0 [addrR]))
            ] [] unitTail)
          (Just [liftedR]) Nothing
        unitTail = AstCon soloC [AstVar unitWorkerIdent] []
    belchFormalBReq = foreignReq (miniIdentity "c_belchB") 72 3
      ["addr", "addr", "void"] ["lifted"] [unitWorkerIdentity]
      [LM.StaticEntry unitWorkerIdentity "static"] []
    belchFormalBAlt = foreignAlt (miniIdentity "c_belchB") 72 3
      ["addr", "addr", "void"] ["lifted"] [unitWorkerIdentity]
    belchReadyBDoc = AstDoc "2.2-draft" unit modul []
      [ AstBindGroup False [AstBind (topB "emitReadyB" [liftedR]) rhs]
      , AstString (topB "fmtB" [addrR]) "fmt-bytes"
      , AstString (topB "msgB" [addrR]) "msg-bytes"
      ] [] [] []
      where
        rhs = AstClosure "reentrant" "dont-care" [] [localB "void" 0 []]
          (foreignCase "ccall" belchSym [AstVar fmtBIdent, AstVar msgBIdent] [] voidCon)
          (Just []) Nothing
        fmtBIdent = AstIdent BindingEntity (Just unit) (Just modul) "v" "fmtB" Nothing Nothing
        msgBIdent = AstIdent BindingEntity (Just unit) (Just modul) "v" "msgB" Nothing Nothing
    belchReadyBReq = foreignReq (miniIdentity "emitReadyB") 73 1 ["void"] []
      [fmtBIdentity, msgBIdentity]
      [LM.StaticEntry fmtBIdentity "addr", LM.StaticEntry msgBIdentity "addr"] []
    belchReadyBAlt = foreignAlt (miniIdentity "emitReadyB") 73 1 ["void"] []
      [fmtBIdentity, msgBIdentity]
    fmtBIdentity = LM.Identity "binding" unit modul "fmtB" "v" Nothing Nothing
    msgBIdentity = LM.Identity "binding" unit modul "msgB" "v" Nothing Nothing
    decoyRDoc = AstDoc "2.2-draft" unit modul []
      [AstBindGroup False [AstBind (topB "readerChild2" [liftedR]) rhs]] [] [] []
      where
        rhs = AstClosure "reentrant" "dont-care" []
          [localB "addr" 0 [addrR], localB "n" 0 [wordR], localB "void" 0 []]
          (AstCase (AstOp (PrimOp "touch#") [AstVar voidTok] [] Nothing)
            (localB "wild" 9 []) (MultiAlt 0)
            [AstAlt (DataAlt unitC) [] voidCon])
          (Just []) Nothing
    decoyRReq = foreignReq (miniIdentity "readerChild2") 70 3
      ["addr", "word", "void"] [] [] [] []
    decoyRAlt = foreignAlt (miniIdentity "readerChild2") 70 3
      ["addr", "word", "void"] [] []
    decoyWDoc = AstDoc "2.2-draft" unit modul []
      [AstBindGroup False [AstBind (topB "$wprog2" [liftedR]) rhs]] [] [] []
      where
        rhs = AstClosure "reentrant" "dont-care" []
          [ localB "fd" 0 [intR], localB "buf" 0 [addrR]
          , localB "count" 0 [wordR], localB "void" 0 []]
          (AstCase (AstOp (PrimOp "touch#") [AstVar voidTok] [] Nothing)
            (localB "wild" 9 []) (MultiAlt 0)
            [AstAlt (DataAlt unitC) [] voidCon])
          (Just []) Nothing
    decoyWReq = foreignReq (miniIdentity "$wprog2") 71 4
      ["int", "addr", "word", "void"] ["lifted"] [] [] []
    decoyWAlt = foreignAlt (miniIdentity "$wprog2") 71 4
      ["int", "addr", "word", "void"] ["lifted"] []

-- | The captured parked program proves the survey: the four foreign
-- bodies engage the parked foreign family with the exact miniature
-- contracts, while the non-foreign parked bindings stay outside it.
-- Lowering without a request placement row fails closed on the
-- placement gate, proving the gate engages on real input.
checkCaptured :: FilePath -> IO ()
checkCaptured path = do
  raw <- readFile path
  value <- right "captured parked JSON" (parseJson raw)
  doc <- right "captured parked JSTG" (readAstDoc value)
  let cap name = LM.Identity "binding" "main" "Main" name "v" Nothing Nothing
      capMain modName name = LM.Identity "binding" "main" modName name "v" Nothing Nothing
  assert "emit admits captured" (parkedForeignShape doc (cap "emit"))
  assert "c_write admits captured" (parkedForeignShape doc (cap "c_write"))
  assert "c_belch admits captured" (parkedForeignShape doc (cap "c_belch"))
  assert "emitReady admits captured" (parkedForeignShape doc (cap "emitReady"))
  assert "awaitPark stays outside the foreign family"
    (not (parkedForeignShape doc (cap "awaitPark")))
  assert "readerChild stays outside the foreign family"
    (not (parkedForeignShape doc (cap "readerChild")))
  assert "$wprog stays outside the foreign family"
    (not (parkedForeignShape doc (cap "$wprog")))
  assert "prog stays outside the foreign family"
    (not (parkedForeignShape doc (cap "prog")))
  assert "main stays outside the foreign family"
    (not (parkedForeignShape doc (cap "main")))
  assert ":Main.main stays outside the foreign family"
    (not (parkedForeignShape doc (capMain ":Main" "main")))
  let lvl2 = LM.Identity "binding" "main" "Main" "lvl2" "v" (Just 0) Nothing
      lvl3 = LM.Identity "binding" "main" "Main" "lvl3" "v" (Just 0) Nothing
      unitTuple = LM.Identity "binding" "ghc-internal" "GHC.Internal.Tuple" "()" "v" Nothing Nothing
      ctors =
        [ LM.Constructor cid (fromInteger tag) (map repSpelling reps)
        | AstConstructor con _ tag _ (FieldReps reps) <- astConstructors doc
        , Just cid <- [ctorIdent con]
        ]
      req = ModuleRequest "main" "Main" "captured" "captured" [] Nothing [] [] [] ctors [] bindings
        [cap "emit", cap "c_write", cap "c_belch", cap "emitReady"] [] [] []
      bindings =
        [ ModuleBinding (cap "emit") LM.KindFunction (Just 60) (Just 3)
            (Just ["addr", "word", "void"]) (Just []) Nothing Nothing [] Nothing Nothing
        , ModuleBinding (cap "c_write") LM.KindFunction (Just 61) (Just 4)
            (Just ["int", "addr", "word", "void"]) (Just ["lifted"]) Nothing Nothing [] Nothing Nothing
        , ModuleBinding (cap "c_belch") LM.KindFunction (Just 62) (Just 3)
            (Just ["addr", "addr", "void"]) (Just ["lifted"]) Nothing Nothing
            [unitTuple] Nothing Nothing
        , ModuleBinding (cap "emitReady") LM.KindFunction (Just 63) (Just 1)
            (Just ["void"]) (Just []) Nothing Nothing [lvl2, lvl3] Nothing Nothing
        ]
      -- NOTE: the statics rows below are filled in by 'withStatics';
      -- the request record above carries [] and each lowering below
      -- runs against the request extended with exactly the rows its
      -- role consumes. Splitting them keeps each role's static
      -- lifecycle agreement visible at the use site.
      withStatics extra = req { mrStatics = extra }
      alt ident label arity spells result refs =
        RefBodyAlt ident label Function arity (fromInteger label) refs [] spells result
  emitMethods <- right "captured emit lowering"
    (lowerParkedForeignMethods doc (withStatics []) (alt (cap "emit") 60 3 ["addr", "word", "void"] [] []))
  assert "captured emit lowers to one b60 method over FdWrite.write"
    (map fmName emitMethods == ["b60"]
      && any (FInvokeStatic "ghcjvm.rts.FdWrite" "write" "(JLjava/lang/Object;J)J" `elem`) (map fmCode emitMethods))
  cWriteMethods <- right "captured c_write lowering"
    (lowerParkedForeignMethods doc (withStatics [])
      (alt (cap "c_write") 61 4 ["int", "addr", "word", "void"] ["lifted"] []))
  assert "captured c_write lowers to one b61 method boxing I# at cons index 1"
    (map fmName cWriteMethods == ["b61"]
      && any ([ FNew "ghcjvm.rts.Con$W1", FDup
              , FLoadRef 0, FGetField "hs/main/Main" "cons" "[Lghcjvm/rts/Info;"
              , FLdcInt 1, FArrayLoad
              ] `isInfixOf`) (map fmCode cWriteMethods))
  cBelchMethods <- right "captured c_belch lowering"
    (lowerParkedForeignMethods doc (withStatics [LM.StaticEntry unitTuple "static"])
      (alt (cap "c_belch") 62 3 ["addr", "addr", "void"] ["lifted"] [unitTuple]))
  assert "captured c_belch lowers to one b62 method over errorBelch2"
    (map fmName cBelchMethods == ["b62"]
      && any (FInvokeStatic "ghcjvm.rts.ErrorBelchOps" "errorBelch2"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V" `elem`) (map fmCode cBelchMethods))
  readyMethods <- right "captured emitReady lowering"
    (lowerParkedForeignMethods doc
      (withStatics [LM.StaticEntry lvl2 "addr", LM.StaticEntry lvl3 "addr"])
      (alt (cap "emitReady") 63 1 ["void"] [] [lvl2, lvl3]))
  assert "captured emitReady lowers to one b63 method over errorBelch2"
    (map fmName readyMethods == ["b63"]
      && any (FInvokeStatic "ghcjvm.rts.ErrorBelchOps" "errorBelch2"
        "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V" `elem`) (map fmCode readyMethods))
  assert "captured methods carry the request hashes and descriptor"
    (all (\m -> fmDocHash m == "captured" && fmSrcHash m == "captured"
      && fmDescriptor m == "(Lghcjvm/rts/Fiber;)I"
      && fmOwner m == "hs/main/Main") (concat [emitMethods, cWriteMethods, cBelchMethods, readyMethods]))
  let bareReq = ModuleRequest "main" "Main" "captured" "captured" [] Nothing [] [] [] [] [] [] [] [] [] []
      bareAlt ident = RefBodyAlt ident 0 Function 0 0 [] [] [] []
  case lowerParkedForeignMethods doc bareReq (bareAlt (cap "emit")) of
    Left got -> assert "unplaced lowering refuses"
      (got == "parked foreign binding placement is not a unique request row")
    Right _ -> fail "unplaced lowering unexpectedly admitted"
  putStrLn "ModuleParkedInputForeignCheck: captured parked foreign survey and lowering passed"
  where
    ctorIdent (AstIdent ConstructorEntity (Just u) (Just m) ns name parent ordinal) =
      Just (LM.Identity "constructor" u m name ns (fmap fromInteger ordinal) parent)
    ctorIdent _ = Nothing
