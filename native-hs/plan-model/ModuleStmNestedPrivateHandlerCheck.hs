-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the nested-sat @catchSTM#@ handler lane
-- (@writeProtected@ outer sat: the lifted exception formal plus one
-- erased void formal, forcing the exception, delegating to the owned
-- write-word worker, reboxing into the source-declared single-int
-- constructor).
--
-- Source-only: every document below is synthetic and built in code
-- (unit @test-unit@, module @NestWorker@); no fixture files, no JVM
-- execution. Field values copy the production @CatchStmEntry@
-- capture: binder representations, @dont-care@\/@current@\/@caf@ cost
-- centres, the global @void#@ token, the @I#@\/@MkSolo#@ constructor
-- identities and the @(##)@ unit alternative with the erased void
-- binder. The positives pin recognition facts, the exact emitted
-- entry plus force plus word-result methods and the join
-- re-derivation; the refusal table pins the first deviation of every
-- non-member shape, including eager-unbox and worker-mismatch
-- geometries.
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import System.IO (hPutStrLn, stderr)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (Function, ReturnPoint)
  , MethodInfo (..)
  )
import Jstg.Ast
  ( AstArg (AstVar, AstLitArg)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstDoc (..)
  , AstExpr (AstApp, AstCase, AstCon, AstLet, AstOp)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstLiteral (NumberLiteral)
  , AstOperation (PrimOp)
  , AstRep (AstRep)
  , AstRhs (AstClosure, AstConRhs)
  , AstAlt (AstAlt)
  , AstAltCon (DataAlt)
  , AstAltType (MultiAlt, AlgAlt)
  , AstConstructor (AstConstructor)
  , ConstructorLayout (FieldReps, UnboxedLayout)
  , AstTycon (AstTycon)
  , Entity (BindingEntity, ConstructorEntity, TyconEntity)
  )
import ModuleRequest
  ( BodyInfo (..)
  , CaseResume (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  )
import ModuleSchedSat
  ( SatCapture (satArityLeft, satFreeR, satFreeW)
  )
import ModuleStmApp (CatchStmAppShape (..))
import ModuleStmNestedPrivate
  ( NestedPrivateShape (..)
  , nestedChildInfo
  , nestedHandlerEntryInfo
  , nestedHandlerResumeInfos
  , nestedHandlerResumes
  , nestedPrivateDiagnosis
  )
import ModuleStmNestedPrivateHandler
import qualified ModuleStmSatNest as SatNest

main :: IO ()
main = do
  ok <- and <$> sequence
    [ positiveShape
    , positiveRows
    , positiveLower
    , joinRoundTrip
    , refusalTable
    , lowerRefusalTable
    , admissionsPin
    ]
  unless ok (hPutStrLn stderr "ModuleStmNestedPrivateHandlerCheck: FAILED" >> ioError (userError "nested private handler checks failed"))
  putStrLn "ModuleStmNestedPrivateHandlerCheck: focused checks passed"

assert :: String -> Bool -> IO Bool
assert label condition = do
  unless condition (hPutStrLn stderr ("FAIL " ++ label))
  pure condition

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

lifted :: AstRep
lifted = AstRep "lifted"

unlifted :: AstRep
unlifted = AstRep "unlifted"

intRep :: AstRep
intRep = AstRep "int"

-- ---------------------------------------------------------- identities

entryIdent :: AstIdent
entryIdent = AstIdent BindingEntity (Just "test-unit") (Just "NestWorker") "v" "nestProt" Nothing (Just 0)

entryKey :: LM.Identity
entryKey = LM.Identity "binding" "test-unit" "NestWorker" "nestProt" "v" (Just 0) Nothing

satLocal :: String -> Integer -> AstIdent
satLocal name ord = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)

satHIdent, satCIdent :: AstIdent
satHIdent = satLocal "nestProt_sat" 0
satCIdent = satLocal "nestProt_sat" 2

tvIdent :: AstIdent
tvIdent = AstIdent BindingEntity Nothing Nothing "v" "tv" Nothing (Just 0)

tvBinder :: AstBinder
tvBinder = AstBinder tvIdent [unlifted] Nothing

voidFormal :: Integer -> AstBinder
voidFormal ord = AstBinder (AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just ord)) [] Nothing

voidPrim :: AstIdent
voidPrim = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

workerIdent :: AstIdent
workerIdent = AstIdent BindingEntity (Just "test-unit") (Just "NestWorker") "v" "nestWorker" Nothing (Just 0)

valueIdent :: AstIdent
valueIdent = AstIdent BindingEntity (Just "test-unit") (Just "NestWorker") "v" "nestVal" Nothing (Just 4)

raiseIdent :: AstIdent
raiseIdent = AstIdent BindingEntity (Just "test-unit") (Just "NestWorker") "v" "nestRaise" Nothing (Just 3)

raisePayIdent :: AstIdent
raisePayIdent = AstIdent BindingEntity (Just "test-unit") (Just "NestWorker") "v" "nestPay" Nothing (Just 2)

wordWorkerIdent :: AstIdent
wordWorkerIdent = AstIdent BindingEntity (Just "test-unit") (Just "NestWorker") "v" "nestWWorker" Nothing (Just 0)

wordWorkerKey :: LM.Identity
wordWorkerKey = LM.Identity "binding" "test-unit" "NestWorker" "nestWWorker" "v" (Just 0) Nothing

wordValueIdent :: AstIdent
wordValueIdent = AstIdent BindingEntity (Just "test-unit") (Just "NestWorker") "v" "nestWVal" Nothing (Just 5)

unitCon :: AstIdent
unitCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing

intCon :: AstIdent
intCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing

iHashId :: LM.Identity
iHashId = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing

mkSoloCon :: AstIdent
mkSoloCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

intTycon :: AstIdent
intTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Int" Nothing Nothing

soloTycon :: AstIdent
soloTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Solo#" Nothing Nothing

local :: String -> Integer -> [String] -> AstBinder
local name ord reps = AstBinder (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ord)) (map AstRep reps) Nothing

excBinder :: AstBinder
excBinder = local "ds" 0 ["lifted"]

wwBinder :: AstBinder
wwBinder = local "ww" 0 ["int"]

ww2Binder :: AstBinder
ww2Binder = local "ww2" 0 ["int"]

satBoxBinder :: AstBinder
satBoxBinder = local "nestProt_sat" 1 ["lifted"]

-- ---------------------------------------------------------- RHS shapes

writeScrut :: AstIdent -> AstIdent -> AstExpr
writeScrut tvUse valName = AstOp (PrimOp "writeTVar#") [AstVar tvUse, AstVar valName, AstVar voidPrim] [] Nothing

workerRhs :: AstRhs
workerRhs = AstClosure "reentrant" "dont-care" []
  [tvBinder, voidFormal 0]
  (AstCase (writeScrut tvIdent valueIdent) (local "s1" 0 []) (MultiAlt 0)
    [AstAlt (DataAlt unitCon) [] (AstApp raiseIdent [])])
  (Just [lifted]) (Just True)

valueRhs :: AstRhs
valueRhs = AstConRhs "dont-care" intCon [AstLitArg (NumberLiteral "int" "99")] Nothing

raiseRhs :: AstRhs
raiseRhs = AstClosure "updatable" "caf" [] []
  (AstOp (PrimOp "raise#") [AstVar raisePayIdent] [lifted] Nothing)
  (Just [lifted]) Nothing

raisePayRhs :: AstRhs
raisePayRhs = AstConRhs "dont-care" intCon [AstLitArg (NumberLiteral "int" "42")] Nothing

wordWorkerRhs :: AstRhs
wordWorkerRhs = AstClosure "reentrant" "dont-care" []
  [tvBinder, wwBinder, voidFormal 0]
  (AstCase (writeScrut tvIdent wordValueIdent) (local "s1" 1 []) (MultiAlt 0)
    [AstAlt (DataAlt unitCon) []
      (AstCon mkSoloCon [AstVar (binderIdent wwBinder)] [])])
  (Just [intRep]) Nothing

wordValueRhs :: AstRhs
wordValueRhs = AstConRhs "dont-care" intCon [AstLitArg (NumberLiteral "int" "7")] Nothing

childSatRhs :: AstRhs
childSatRhs = AstClosure "reentrant" "dont-care" [tvIdent]
  [voidFormal 2]
  (AstApp workerIdent [AstVar tvIdent, AstVar voidPrim])
  (Just [lifted]) Nothing

handlerSatRhs :: AstRhs
handlerSatRhs = AstClosure "reentrant" "current" [tvIdent]
  [excBinder, voidFormal 1]
  (AstCase (AstApp (binderIdent excBinder) []) (local "wild" 0 ["lifted"]) (AlgAlt intTycon)
    [AstAlt (DataAlt intCon) [wwBinder]
      (AstCase (AstApp wordWorkerIdent [AstVar tvIdent, AstVar (binderIdent wwBinder), AstVar voidPrim])
        (local "wild1" 0 ["int"]) (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [ww2Binder]
          (AstLet False [AstBind satBoxBinder
            (AstConRhs "current" intCon [AstVar (binderIdent ww2Binder)] Nothing)]
            (AstCon mkSoloCon [AstVar (binderIdent satBoxBinder)] []))])])
  (Just [lifted]) Nothing

catchBody :: AstExpr
catchBody = AstOp (PrimOp "catchSTM#")
  [AstVar satCIdent, AstVar satHIdent, AstVar voidPrim] [lifted] Nothing

synthDoc :: AstDoc
synthDoc = AstDoc "2.2-draft" "test-unit" "NestWorker" []
  [ AstBindGroup False [AstBind (AstBinder entryIdent [lifted] (Just True))
      (AstClosure "reentrant" "dont-care" [] [tvBinder, voidFormal 0]
        (AstLet False [AstBind (AstBinder satHIdent [lifted] Nothing) handlerSatRhs]
          (AstLet False [AstBind (AstBinder satCIdent [lifted] Nothing) childSatRhs] catchBody))
        (Just [lifted]) Nothing)]
  , AstBindGroup False [AstBind (AstBinder workerIdent [lifted] (Just True)) workerRhs]
  , AstBindGroup False [AstBind (AstBinder valueIdent [lifted] (Just True)) valueRhs]
  , AstBindGroup False [AstBind (AstBinder raiseIdent [lifted] (Just True)) raiseRhs]
  , AstBindGroup False [AstBind (AstBinder raisePayIdent [lifted] (Just True)) raisePayRhs]
  , AstBindGroup False [AstBind (AstBinder wordWorkerIdent [lifted] (Just True)) wordWorkerRhs]
  , AstBindGroup False [AstBind (AstBinder wordValueIdent [lifted] (Just True)) wordValueRhs]
  ]
  [ AstConstructor intCon intTycon 1 1 (FieldReps [intRep])
  , AstConstructor mkSoloCon soloTycon 1 1 (UnboxedLayout "tuple")
  ]
  [AstTycon intTycon [(intCon, 1)]] []

nestAlt :: RefBodyAlt
nestAlt = RefBodyAlt entryKey 41 Function 2 41 [] [] ["unlifted", "void"] ["lifted"]

synthReq :: ModuleRequest
synthReq = ModuleRequest "test-unit" "NestWorker"
  (replicate 64 'a') (replicate 64 'b') [entryKey, wordWorkerKey] Nothing [] [] []
  [LM.Constructor iHashId 1 ["int"]] []
  [ ModuleBinding entryKey LM.KindFunction (Just 41) (Just 2)
      (Just ["unlifted", "void"]) (Just ["lifted"]) Nothing Nothing [] Nothing
      (Just (BodyInfo "b41.info" ["unlifted", "void"] [] Nothing))
  , ModuleBinding wordWorkerKey LM.KindFunction (Just 7) (Just 3)
      (Just ["unlifted", "int", "void"]) (Just ["int"]) Nothing Nothing [] Nothing Nothing
  ] [entryKey, wordWorkerKey] [] [] [nestAlt]

-- ---------------------------------------------------------- positives

positiveShape :: IO Bool
positiveShape = case nestedPrivateDiagnosis synthDoc entryKey of
  Left err -> assert ("nested private diagnosis refused: " ++ err) False
  Right got -> and <$> sequence
    [ assert "nested private proves the handler sat and worker"
        (npsHandler got == satHIdent
          && npsHandlerWorker got == wordWorkerIdent && npsHandlerWorkerKey got == wordWorkerKey)
    , assert "nested private proves the rebox constructor"
        (npsBoxCon got == intCon)
    , assert "nested private proves the handler void formal and capture env"
        (npsHandlerVoid got == voidFormal 1
          && satFreeW (npsHandlerCapture got) == [] && satFreeR (npsHandlerCapture got) == [tvIdent]
          && satArityLeft (npsHandlerCapture got) == 2)
    , assert "nested private agrees with the sat-nest lane on the shape"
        (SatNest.satNestDiagnosis synthDoc entryKey
          == Right (CatchStmAppShape entryKey [satHIdent, satCIdent] [tvIdent, tvIdent] satCIdent satHIdent))
    ]

positiveRows :: IO Bool
positiveRows = case nestedPrivateDiagnosis synthDoc entryKey of
  Left err -> assert ("nested private rows prelude refused: " ++ err) False
  Right got -> and <$> sequence
    [ assert "nested private files the child action row"
        (nestedChildInfo (npsChildCapture got) 41
          == Right (MethodInfo 42 Function "nestProt_sat" 1 0 1 0 0 False))
    , assert "nested private files the handler entry row with the applied exception lane"
        (nestedHandlerEntryInfo (npsHandlerCapture got) 41
          == Right (MethodInfo 43 Function "nestProt_sat" 2 0 2 0 0 False))
    , assert "nested private files the force and word-result resume rows"
        (nestedHandlerResumeInfos 41
          == [ MethodInfo 44 ReturnPoint "b44" 1 0 1 0 1 False
             , MethodInfo 45 ReturnPoint "b45" 1 1 0 0 0 False
             ])
    , assert "nested private files the matching resume claims"
        (nestedHandlerResumes 41
          == [CaseResume 44 1 1, CaseWordResultResume 45 0 0 1])
    ]

positiveLower :: IO Bool
positiveLower = case lowerNestedPrivateHandlerMethods synthDoc synthReq nestAlt of
  Left err -> assert ("nested private handler lowering refused: " ++ err) False
  Right [entry, force, resume] -> and <$> sequence
    [ assert "handler entry method name and single entry info row"
        (fmName entry == "b43"
          && fmInfos entry == [MethodInfo 43 Function "nestProt_sat" 2 0 2 0 0 False])
    , assert "handler entry method binding and bound"
        (fmBinding entry == entryKey && fmMaxLocals entry == 2)
    , assert "handler entry stages tv, installs force, ENTERs the exception"
        (fmCode entry ==
          [ FLabel "b43"
          , FLoadRef 1, FLdcInt 0, FLdcInt 2
          , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
          , FIfNe "b43res"
          , FLoadRef 1
          , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
          , FIReturn
          , FLabel "b43res"
          , FLoadRef 1
          , FLoadRef 1
          , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
          , FLdcInt 0
          , FArrayLoad
          , FInvokeVirtual "ghcjvm.rts.Fiber" "pushR" "(Ljava/lang/Object;)V"
          , FLoadRef 1
          , FLoadRef 0
          , FGetField "hs/test-unit/NestWorker" "infos" "[Lghcjvm/rts/Info;"
          , FLdcInt 44
          , FArrayLoad
          , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
          , FLoadRef 1
          , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
          , FLdcInt 0
          , FLoadRef 1
          , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
          , FLdcInt 1
          , FArrayLoad
          , FArrayStore
          , FLdcInt 1
          , FIReturn
          ])
    , assert "force resume name and single resume info row"
        (fmName force == "b44"
          && fmInfos force == [MethodInfo 44 ReturnPoint "b44" 1 0 1 0 1 False])
    , assert "force resume method binding and bound"
        (fmBinding force == entryKey && fmMaxLocals force == 9)
    , assert "force pops tv, unboxes, Pap-enters the worker tv-word-void"
        (fmCode force ==
          [ FLabel "b44"
          , FLoadRef 1, FLdcInt 0, FLdcInt 1
          , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
          , FIfNe "b44ok"
          , FLoadRef 1
          , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
          , FIReturn
          , FLabel "b44ok"
          , FLoadRef 1
          , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
          , FPop
          , FLoadRef 1
          , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
          , FStoreRef 8
          , FLoadRef 1
          , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
          , FLdcInt 0
          , FArrayLoad
          , FCheckCast "ghcjvm.rts.Con$W1"
          , FGetField "ghcjvm.rts.Con$W1" "w0" "J"
          , FStoreWord 2
          , FNewWordArray 0
          , FStoreRef 4
          , FNewRefArray 0
          , FStoreRef 5
          , FNewByteArray 0
          , FStoreRef 6
          , FNew "ghcjvm.rts.Pap"
          , FDup
          , FLoadRef 0
          , FGetField "hs/test-unit/NestWorker" "infos" "[Lghcjvm/rts/Info;"
          , FLdcInt 7
          , FArrayLoad
          , FGetField "ghcjvm.rts.Info" "name" "Ljava/lang/String;"
          , FInvokeStatic "ghcjvm.rts.Pap" "descriptor" "(Ljava/lang/String;)Lghcjvm/rts/Info;"
          , FLoadRef 0
          , FGetField "hs/test-unit/NestWorker" "infos" "[Lghcjvm/rts/Info;"
          , FLdcInt 7
          , FArrayLoad
          , FLoadRef 4
          , FLoadRef 5
          , FLoadRef 6
          , FLdcInt 3
          , FInvokeSpecial "ghcjvm.rts.Pap" "<init>" "(Lghcjvm/rts/Info;Lghcjvm/rts/Info;[J[Ljava/lang/Object;[BI)V"
          , FStoreRef 7
          , FLoadRef 1
          , FLoadRef 0
          , FGetField "hs/test-unit/NestWorker" "infos" "[Lghcjvm/rts/Info;"
          , FLdcInt 45
          , FArrayLoad
          , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
          , FLoadRef 1, FLoadRef 7, FLoadRef 8
          , FInvokeStatic "ghcjvm.rts.Apply" "applyRef" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
          , FDup
          , FLdcInt (-2)
          , FIAdd
          , FIfEq "b44g1"
          , FIReturn
          , FLabel "b44g1"
          , FPop
          , FLoadRef 1
          , FLoadRef 1
          , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
          , FLdcInt 0
          , FArrayLoad
          , FLoadWord 2
          , FInvokeStatic "ghcjvm.rts.Apply" "applyWord" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"
          , FDup
          , FLdcInt (-2)
          , FIAdd
          , FIfEq "b44g2"
          , FIReturn
          , FLabel "b44g2"
          , FPop
          , FLoadRef 1
          , FLoadRef 1
          , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
          , FLdcInt 0
          , FArrayLoad
          , FInvokeStatic "ghcjvm.rts.Apply" "applyVoid" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
          , FIReturn
          ])
    , assert "word-result resume name and single resume info row"
        (fmName resume == "b45"
          && fmInfos resume == [MethodInfo 45 ReturnPoint "b45" 1 1 0 0 0 False])
    , assert "word-result resume method binding and bound"
        (fmBinding resume == entryKey && fmMaxLocals resume == 5)
    , assert "word-result resume reboxes the delivered word and ENTERs it"
        (fmCode resume ==
          [ FLabel "b45"
          , FLoadRef 1, FLdcInt 0, FLdcInt 0
          , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
          , FIfNe "b45ok"
          , FLoadRef 1
          , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
          , FIReturn
          , FLabel "b45ok"
          , FLoadRef 1
          , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
          , FPop
          , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J"
          , FLdcInt 0, FArrayLoadLong
          , FStoreWord 2
          , FNew "ghcjvm.rts.Con$W1", FDup
          , FLoadRef 0, FGetField "hs/test-unit/NestWorker" "cons" "[Lghcjvm/rts/Info;"
          , FLdcInt 0, FArrayLoad
          , FLoadWord 2
          , FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(Lghcjvm/rts/Info;J)V"
          , FLoadRef 1, FLdcLong 16
          , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess"
              "(Lghcjvm/rts/Fiber;J)V"
          , FStoreRef 4
          , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
          , FLdcInt 0, FLoadRef 4, FArrayStore
          , FLdcInt 1
          , FIReturn
          ])
    ]
  Right _ -> assert "handler lowering mints exactly three methods" False

joinRoundTrip :: IO Bool
joinRoundTrip = case lowerNestedPrivateHandlerMethods synthDoc synthReq nestAlt of
  Left err -> assert ("nested private handler join prelude refused: " ++ err) False
  Right methods -> assert "nested private handler join re-derives the supplied methods"
    (checkNestedPrivateHandlerJoin synthDoc synthReq nestAlt methods == Right ())

-- ---------------------------------------------------------- refusals

-- | Rebuild the canonical document around a variant handler sat.
docWithHandlerSat :: AstRhs -> AstDoc
docWithHandlerSat satRhs = case synthDoc of
  AstDoc version unit modul header _ cons tycons externals ->
    AstDoc version unit modul header
      [ AstBindGroup False [AstBind (AstBinder entryIdent [lifted] (Just True))
          (AstClosure "reentrant" "dont-care" [] [tvBinder, voidFormal 0]
            (AstLet False [AstBind (AstBinder satHIdent [lifted] Nothing) satRhs]
              (AstLet False [AstBind (AstBinder satCIdent [lifted] Nothing) childSatRhs] catchBody))
            (Just [lifted]) Nothing)]
      , AstBindGroup False [AstBind (AstBinder workerIdent [lifted] (Just True)) workerRhs]
      , AstBindGroup False [AstBind (AstBinder valueIdent [lifted] (Just True)) valueRhs]
      , AstBindGroup False [AstBind (AstBinder raiseIdent [lifted] (Just True)) raiseRhs]
      , AstBindGroup False [AstBind (AstBinder raisePayIdent [lifted] (Just True)) raisePayRhs]
      , AstBindGroup False [AstBind (AstBinder wordWorkerIdent [lifted] (Just True)) wordWorkerRhs]
      , AstBindGroup False [AstBind (AstBinder wordValueIdent [lifted] (Just True)) wordValueRhs]
      ] cons tycons externals

-- | Rebuild the canonical document around a variant write-word worker.
docWithWordWorker :: AstRhs -> AstDoc
docWithWordWorker workerRhs_ = case synthDoc of
  AstDoc version unit modul header _ cons tycons externals ->
    AstDoc version unit modul header
      [ AstBindGroup False [AstBind (AstBinder entryIdent [lifted] (Just True))
          (AstClosure "reentrant" "dont-care" [] [tvBinder, voidFormal 0]
            (AstLet False [AstBind (AstBinder satHIdent [lifted] Nothing) handlerSatRhs]
              (AstLet False [AstBind (AstBinder satCIdent [lifted] Nothing) childSatRhs] catchBody))
            (Just [lifted]) Nothing)]
      , AstBindGroup False [AstBind (AstBinder workerIdent [lifted] (Just True)) workerRhs]
      , AstBindGroup False [AstBind (AstBinder valueIdent [lifted] (Just True)) valueRhs]
      , AstBindGroup False [AstBind (AstBinder raiseIdent [lifted] (Just True)) raiseRhs]
      , AstBindGroup False [AstBind (AstBinder raisePayIdent [lifted] (Just True)) raisePayRhs]
      , AstBindGroup False [AstBind (AstBinder wordWorkerIdent [lifted] (Just True)) workerRhs_]
      , AstBindGroup False [AstBind (AstBinder wordValueIdent [lifted] (Just True)) wordValueRhs]
      ] cons tycons externals

refusalTable :: IO Bool
refusalTable = and <$> sequence
  [ assert "direct-application handler sat refuses (no outer unbox case)"
      (nestedPrivateDiagnosis (docWithHandlerSat directAppSatRhs) entryKey
        == Left "stm catchSTM# nested private nested handler entry body is not the outer unbox case")
  , assert "handler sat forcing a bare local refuses"
      (nestedPrivateDiagnosis (docWithHandlerSat bareForceSatRhs) entryKey
        == Left "stm catchSTM# nested private nested handler scrutinee is not the bare exception application")
  , assert "outer case on the wrong tycon refuses"
      (nestedPrivateDiagnosis (docWithHandlerSat wrongTyconSatRhs) entryKey
        == Left "stm catchSTM# nested private nested handler outer case is not the Int case")
  , assert "inner worker application missing the word refuses"
      (nestedPrivateDiagnosis (docWithHandlerSat missingWordSatRhs) entryKey
        == Left "stm catchSTM# nested private nested handler worker application does not pass the unboxed word")
  , assert "inner worker application with a foreign void refuses"
      (nestedPrivateDiagnosis (docWithHandlerSat foreignVoidSatRhs) entryKey
        == Left "stm catchSTM# nested private nested handler void token is not the erased void token")
  , assert "terminal wrapping the delivered word refuses (no rebox let)"
      (nestedPrivateDiagnosis (docWithHandlerSat noReboxSatRhs) entryKey
        == Left "stm catchSTM# nested private nested handler inner alternative body is not the sat rebox let")
  , assert "rebox wrapping the outer word refuses (stale binder)"
      (nestedPrivateDiagnosis (docWithHandlerSat staleBoxSatRhs) entryKey
        == Left "stm catchSTM# nested private nested handler sat box does not wrap the inner int")
  , assert "recursive rebox let refuses"
      (nestedPrivateDiagnosis (docWithHandlerSat recursiveBoxSatRhs) entryKey
        == Left "stm catchSTM# nested private nested handler sat rebox group is recursive")
  , assert "non write-word worker refuses (word-forward shape)"
      (isInfixOf "not a proven write-word worker"
        (case nestedPrivateDiagnosis (docWithWordWorker forwardWorkerRhs) entryKey of
          Left why -> why
          Right _ -> ""))
  , assert "worker writing a foreign tv refuses"
      (isInfixOf "does not write the entry tv"
        (case nestedPrivateDiagnosis (docWithWordWorker foreignTvWorkerRhs) entryKey of
          Left why -> why
          Right _ -> ""))
  ]
  where
    directAppSatRhs = AstClosure "reentrant" "current" [tvIdent]
      [excBinder, voidFormal 1]
      (AstApp wordWorkerIdent [AstVar tvIdent, AstVar (binderIdent wwBinder), AstVar voidPrim])
      (Just [lifted]) Nothing
    bareForceSatRhs = AstClosure "reentrant" "current" [tvIdent]
      [excBinder, voidFormal 1]
      (AstCase (AstApp tvIdent []) (local "wild" 0 ["lifted"]) (AlgAlt intTycon)
        [AstAlt (DataAlt intCon) [wwBinder]
          (AstApp wordWorkerIdent [AstVar tvIdent, AstVar (binderIdent wwBinder), AstVar voidPrim])])
      (Just [lifted]) Nothing
    wrongTyconSatRhs = AstClosure "reentrant" "current" [tvIdent]
      [excBinder, voidFormal 1]
      (AstCase (AstApp (binderIdent excBinder) []) (local "wild" 0 ["lifted"]) (AlgAlt soloTycon)
        [AstAlt (DataAlt intCon) [wwBinder]
          (AstApp wordWorkerIdent [AstVar tvIdent, AstVar (binderIdent wwBinder), AstVar voidPrim])])
      (Just [lifted]) Nothing
    missingWordSatRhs = case handlerSatRhs of
      AstClosure upd ccs free [dsB, voidB]
        (AstCase scrut outerB _ [AstAlt (DataAlt altC) [wwB] inner]) typeReps deadEnd ->
          AstClosure upd ccs free [dsB, voidB]
            (AstCase scrut outerB (AlgAlt intTycon)
              [AstAlt (DataAlt altC) [wwB]
                (case inner of
                  AstCase _ innerB altT [AstAlt (DataAlt altC2) [ww2B] cont] ->
                    AstCase (AstApp wordWorkerIdent [AstVar tvIdent, AstVar tvIdent, AstVar voidPrim])
                      innerB altT [AstAlt (DataAlt altC2) [ww2B] cont]
                  _ -> inner)])
            typeReps deadEnd
      _ -> handlerSatRhs
    foreignVoidSatRhs = case handlerSatRhs of
      AstClosure upd ccs free [dsB, voidB]
        (AstCase scrut outerB altT [AstAlt (DataAlt altC) [wwB] inner]) typeReps deadEnd ->
          AstClosure upd ccs free [dsB, voidB]
            (AstCase scrut outerB altT
              [AstAlt (DataAlt altC) [wwB]
                (case inner of
                  AstCase _ innerB altT2 [AstAlt (DataAlt altC2) [ww2B] cont] ->
                    AstCase (AstApp wordWorkerIdent [AstVar tvIdent, AstVar (binderIdent wwB), AstVar tvIdent])
                      innerB altT2 [AstAlt (DataAlt altC2) [ww2B] cont]
                  _ -> inner)])
            typeReps deadEnd
      _ -> handlerSatRhs
    noReboxSatRhs = case handlerSatRhs of
      AstClosure upd ccs free [dsB, voidB]
        (AstCase scrut outerB altT [AstAlt (DataAlt altC) [wwB] inner]) typeReps deadEnd ->
          AstClosure upd ccs free [dsB, voidB]
            (AstCase scrut outerB altT
              [AstAlt (DataAlt altC) [wwB]
                (case inner of
                  AstCase app innerB altT2 [AstAlt (DataAlt altC2) [ww2B] _] ->
                    AstCase app innerB altT2
                      [AstAlt (DataAlt altC2) [ww2B]
                        (AstCon mkSoloCon [AstVar (binderIdent ww2B)] [])]
                  _ -> inner)])
            typeReps deadEnd
      _ -> handlerSatRhs
    staleBoxSatRhs = case handlerSatRhs of
      AstClosure upd ccs free [dsB, voidB]
        (AstCase scrut outerB altT [AstAlt (DataAlt altC) [wwB] inner]) typeReps deadEnd ->
          AstClosure upd ccs free [dsB, voidB]
            (AstCase scrut outerB altT
              [AstAlt (DataAlt altC) [wwB]
                (case inner of
                  AstCase app innerB altT2 [AstAlt (DataAlt altC2) [ww2B] (AstLet rec [AstBind satB _] term)] ->
                    AstCase app innerB altT2
                      [AstAlt (DataAlt altC2) [ww2B]
                        (AstLet rec [AstBind satB
                          (AstConRhs "current" intCon [AstVar (binderIdent wwB)] Nothing)] term)]
                  _ -> inner)])
            typeReps deadEnd
      _ -> handlerSatRhs
    recursiveBoxSatRhs = case handlerSatRhs of
      AstClosure upd ccs free args
        (AstCase scrut outerB altT [AstAlt (DataAlt altC) [wwB] inner]) typeReps deadEnd ->
          AstClosure upd ccs free args
            (AstCase scrut outerB altT
              [AstAlt (DataAlt altC) [wwB]
                (case inner of
                  AstCase app innerB altT2 [AstAlt (DataAlt altC2) [ww2B] (AstLet _ [bind] term)] ->
                    AstCase app innerB altT2
                      [AstAlt (DataAlt altC2) [ww2B] (AstLet True [bind] term)]
                  _ -> inner)])
            typeReps deadEnd
      _ -> handlerSatRhs
    forwardWorkerRhs = AstClosure "reentrant" "dont-care" []
      [wwBinder, voidFormal 3]
      (AstCon mkSoloCon [AstVar (binderIdent wwBinder)] [])
      (Just [intRep]) Nothing
    foreignTvWorkerRhs = AstClosure "reentrant" "dont-care" []
      [local "tv2" 7 ["unlifted"], wwBinder, voidFormal 0]
      (AstCase (writeScrut (binderIdent (local "tv2" 7 ["unlifted"])) wordValueIdent) (local "s1" 1 []) (MultiAlt 0)
        [AstAlt (DataAlt unitCon) []
          (AstCon mkSoloCon [AstVar (binderIdent wwBinder)] [])])
      (Just [intRep]) Nothing

lowerRefusalTable :: IO Bool
lowerRefusalTable = and <$> sequence
  [ assert "plain case alternative refuses (no private tail)"
      (isLeft (lowerNestedPrivateHandlerMethods synthDoc synthReq caseAlt))
  , assert "request module mismatch refuses"
      (isLeft (lowerNestedPrivateHandlerMethods otherUnitDoc synthReq nestAlt))
  , assert "missing worker placement row refuses"
      (lowerNestedPrivateHandlerMethods synthDoc noWorkerReq nestAlt
        == Left "stm catchSTM# nested private handler request has no worker placement row")
  , assert "colliding worker label refuses"
      (lowerNestedPrivateHandlerMethods synthDoc collidingWorkerReq nestAlt
        == Left "stm catchSTM# nested private handler worker label collides with the handler private placement")
  , assert "missing rebox descriptor refuses"
      (lowerNestedPrivateHandlerMethods synthDoc noCtorReq nestAlt
        == Left "stm catchSTM# nested private handler request lacks the source rebox descriptor")
  , assert "mistagged rebox descriptor refuses"
      (lowerNestedPrivateHandlerMethods synthDoc wrongTagCtorReq nestAlt
        == Left "stm catchSTM# nested private handler request rebox descriptor disagrees with the source layout")
  , assert "oversized placement refuses"
      (lowerNestedPrivateHandlerMethods synthDoc hugeReq hugeAlt
        == Left "stm catchSTM# nested private handler resume placement exceeds Info-index bounds")
  , assert "missing hashes refuses"
      (isLeft (lowerNestedPrivateHandlerMethods synthDoc synthReq
        { mrDocHash = "", mrSrcHash = "" } nestAlt))
  ]
  where
    otherUnitDoc = case synthDoc of
      AstDoc _ _ modul header items cons tycons externals ->
        AstDoc "2.2-draft" "other-unit" modul header items cons tycons externals
    caseAlt = RefCaseBodyAlt entryKey 41 Function 2 41 [] [] ["unlifted", "void"] ["lifted"] []
    noWorkerReq = synthReq
      { mrBindings = [row | row <- mrBindings synthReq, mbId row == entryKey]
      }
    collidingWorkerReq = synthReq
      { mrBindings =
          [ row | row <- mrBindings synthReq, mbId row == entryKey ]
          ++ [ ModuleBinding wordWorkerKey LM.KindFunction (Just 44) (Just 3)
                 (Just ["unlifted", "int", "void"]) (Just ["int"]) Nothing Nothing [] Nothing Nothing
             ]
      , mrInventory = [entryKey, wordWorkerKey]
      }
    noCtorReq = synthReq { mrConstructors = [] }
    wrongTagCtorReq = synthReq { mrConstructors = [LM.Constructor iHashId 2 ["int"]] }
    hugeAlt = RefBodyAlt entryKey 2147483647 Function 2 2147483647 [] [] ["unlifted", "void"] ["lifted"]
    hugeReq = synthReq { mrBodyAlts = hugeAlt : mrBodyAlts synthReq }

admissionsPin :: IO Bool
admissionsPin = assert "nested private handler lane proposes no new runtime admission"
  (null proposedNestedPrivateHandlerAdmissions)
