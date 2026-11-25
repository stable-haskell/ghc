-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the nested-sat @catchSTM#@ child action lane
-- (@writeProtected@ inner sat: one erased void formal, direct
-- application of the closed write-then-raise worker).
--
-- Source-only: every document below is synthetic and built in code
-- (unit @test-unit@, module @NestWorker@); no fixture files, no JVM
-- execution. Field values copy the production @CatchStmEntry@
-- capture: binder representations, @dont-care@\/@caf@ cost centres,
-- the global @void#@ token, the @(##)@ unit alternative with the
-- erased void binder, and the presence\/absence of @dead_end@
-- markers. The positives pin recognition facts, the exact emitted
-- child method and the join re-derivation; the refusal table pins
-- the first deviation of every non-member shape, including
-- case-body child sats (which belong to no nested private lane).
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import System.IO (hPutStrLn, stderr)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (Function)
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
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  )
import ModuleStmApp (CatchStmAppShape (..))
import ModuleSchedSat
  ( SatCapture (satArityLeft, satFreeR, satFreeW)
  )
import ModuleStmNestedPrivate
  ( NestedPrivateShape (..)
  , nestedPrivateDiagnosis
  )
import ModuleStmNestedPrivateChild
import qualified ModuleStmSatNest as SatNest

main :: IO ()
main = do
  ok <- and <$> sequence
    [ positiveShape
    , positiveLower
    , joinRoundTrip
    , refusalTable
    , lowerRefusalTable
    , admissionsPin
    ]
  unless ok (hPutStrLn stderr "ModuleStmNestedPrivateChildCheck: FAILED" >> ioError (userError "nested private child checks failed"))
  putStrLn "ModuleStmNestedPrivateChildCheck: focused checks passed"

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

workerKey :: LM.Identity
workerKey = LM.Identity "binding" "test-unit" "NestWorker" "nestWorker" "v" (Just 0) Nothing

valueIdent :: AstIdent
valueIdent = AstIdent BindingEntity (Just "test-unit") (Just "NestWorker") "v" "nestVal" Nothing (Just 4)

valueKey :: LM.Identity
valueKey = LM.Identity "binding" "test-unit" "NestWorker" "nestVal" "v" (Just 4) Nothing

raiseIdent :: AstIdent
raiseIdent = AstIdent BindingEntity (Just "test-unit") (Just "NestWorker") "v" "nestRaise" Nothing (Just 3)

raiseKey :: LM.Identity
raiseKey = LM.Identity "binding" "test-unit" "NestWorker" "nestRaise" "v" (Just 3) Nothing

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

-- ---------------------------------------------------------- RHS shapes

writeScrut :: AstIdent -> AstExpr
writeScrut valName = AstOp (PrimOp "writeTVar#") [AstVar tvIdent, AstVar valName, AstVar voidPrim] [] Nothing

workerRhs :: AstRhs
workerRhs = AstClosure "reentrant" "dont-care" []
  [tvBinder, voidFormal 0]
  (AstCase (writeScrut valueIdent) (local "s1" 0 []) (MultiAlt 0)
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
  [tvBinder, local "ww" 0 ["int"], voidFormal 0]
  (AstCase (writeScrut wordValueIdent) (local "s1" 1 []) (MultiAlt 0)
    [AstAlt (DataAlt unitCon) []
      (AstCon mkSoloCon [AstVar (binderIdent (local "ww" 0 ["int"]))] [])])
  (Just [intRep]) Nothing

wordValueRhs :: AstRhs
wordValueRhs = AstConRhs "dont-care" intCon [AstLitArg (NumberLiteral "int" "7")] Nothing

childSatRhs :: AstRhs
childSatRhs = AstClosure "reentrant" "dont-care" [tvIdent]
  [voidFormal 2]
  (AstApp workerIdent [AstVar tvIdent, AstVar voidPrim])
  (Just [lifted]) Nothing

-- | The production-shaped handler sat body: the outer unbox case
-- over the applied exception plus the inner worker case over the
-- owned write-word worker plus the sat rebox let and the @MkSolo#@
-- terminal.
handlerSatRhs :: AstRhs
handlerSatRhs = AstClosure "reentrant" "current" [tvIdent]
  [excBinder, voidFormal 1]
  (AstCase (AstApp (binderIdent excBinder) []) (local "wild" 0 ["lifted"]) (AlgAlt intTycon)
    [AstAlt (DataAlt intCon) [local "ww" 0 ["int"]]
      (AstCase (AstApp wordWorkerIdent [AstVar tvIdent, AstVar (binderIdent (local "ww" 0 ["int"])), AstVar voidPrim])
        (local "wild1" 0 ["int"]) (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [local "ww2" 0 ["int"]]
          (AstLet False [AstBind (local "nestProt_sat" 1 ["lifted"])
            (AstConRhs "current" intCon [AstVar (binderIdent (local "ww2" 0 ["int"]))] Nothing)]
            (AstCon mkSoloCon [AstVar (binderIdent (local "nestProt_sat" 1 ["lifted"]))] []))])])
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
  (replicate 64 'a') (replicate 64 'b') [entryKey] Nothing []
  [LM.StaticEntry valueKey "static", LM.StaticEntry raiseKey "caf"] [] [] []
  [ ModuleBinding entryKey LM.KindFunction (Just 41) (Just 2)
      (Just ["unlifted", "void"]) (Just ["lifted"]) Nothing Nothing [] Nothing
      (Just (BodyInfo "b41.info" ["unlifted", "void"] [] Nothing))
  ] [entryKey] [] [] [nestAlt]

-- ---------------------------------------------------------- positives

positiveShape :: IO Bool
positiveShape = case nestedPrivateDiagnosis synthDoc entryKey of
  Left err -> assert ("nested private diagnosis refused: " ++ err) False
  Right got -> and <$> sequence
    [ assert "nested private proves the child sat and worker"
        (npsChild got == satCIdent
          && npsChildWorker got == workerIdent && npsChildWorkerKey got == workerKey)
    , assert "nested private proves the child inlined value and raise identities"
        (npsChildWriteValue got == valueKey && npsChildRaiseCaf got == raiseKey)
    , assert "nested private proves the child void formal and capture env"
        (npsChildVoid got == voidFormal 2
          && satFreeW (npsChildCapture got) == [] && satFreeR (npsChildCapture got) == [tvIdent]
          && satArityLeft (npsChildCapture got) == 1)
    , assert "nested private proves the handler sat, worker and box"
        (npsHandler got == satHIdent
          && npsHandlerWorker got == wordWorkerIdent && npsHandlerWorkerKey got == wordWorkerKey
          && npsBoxCon got == intCon)
    , assert "nested private proves the handler void formal and capture env"
        (npsHandlerVoid got == voidFormal 1
          && satFreeW (npsHandlerCapture got) == [] && satFreeR (npsHandlerCapture got) == [tvIdent]
          && satArityLeft (npsHandlerCapture got) == 2)
    , assert "nested private proves the shared tv"
        (npsTv got == tvIdent && npsEntry got == entryKey)
    , assert "nested private agrees with the sat-nest lane on the shape"
        (SatNest.satNestDiagnosis synthDoc entryKey
          == Right (CatchStmAppShape entryKey [satHIdent, satCIdent] [tvIdent, tvIdent] satCIdent satHIdent))
    ]

positiveLower :: IO Bool
positiveLower = case lowerNestedPrivateChildMethod synthDoc synthReq nestAlt of
  Left err -> assert ("nested private child lowering refused: " ++ err) False
  Right method -> and <$> sequence
    [ assert "child method name and single private info row"
        (fmName method == "b42"
          && fmInfos method == [MethodInfo 42 Function "nestProt_sat" 1 0 1 0 0 False])
    , assert "child method binding and bound"
        (fmBinding method == entryKey && fmMaxLocals method == 2)
    , assert "child emits the exact write-then-raise window"
        (fmCode method ==
          [ FLabel "b42"
          , FLoadRef 1
          , FLoadRef 1
          , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
          , FLdcInt 0
          , FArrayLoad
          , FCheckCast "ghcjvm.rts.TVar"
          , FLoadRef 0
          , FGetField "hs/test-unit/NestWorker" "statics" "[Ljava/lang/Object;"
          , FLdcInt 0
          , FArrayLoad
          , FInvokeStatic "ghcjvm.rts.Stm" "writeTVar" "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V"
          , FLoadRef 1
          , FLoadRef 0
          , FGetField "hs/test-unit/NestWorker" "statics" "[Ljava/lang/Object;"
          , FLdcInt 1
          , FArrayLoad
          , FInvokeStatic "ghcjvm.rts.Apply" "applyVoid" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
          , FIReturn
          ])
    ]

joinRoundTrip :: IO Bool
joinRoundTrip = case lowerNestedPrivateChildMethod synthDoc synthReq nestAlt of
  Left err -> assert ("nested private child join prelude refused: " ++ err) False
  Right method -> assert "nested private child join re-derives the supplied method"
    (checkNestedPrivateChildJoin synthDoc synthReq nestAlt method == Right ())

-- ---------------------------------------------------------- refusals

-- | Rebuild the canonical document around a variant child sat body.
docWithChildBody :: AstExpr -> AstDoc
docWithChildBody body = case synthDoc of
  AstDoc version unit modul header _ cons tycons externals ->
    AstDoc version unit modul header
      [ AstBindGroup False [AstBind (AstBinder entryIdent [lifted] (Just True))
          (AstClosure "reentrant" "dont-care" [] [tvBinder, voidFormal 0]
            (AstLet False [AstBind (AstBinder satHIdent [lifted] Nothing) handlerSatRhs]
              (AstLet False [AstBind (AstBinder satCIdent [lifted] Nothing)
                (AstClosure "reentrant" "dont-care" [tvIdent] [voidFormal 2] body (Just [lifted]) Nothing)]
                catchBody))
            (Just [lifted]) Nothing)]
      , AstBindGroup False [AstBind (AstBinder workerIdent [lifted] (Just True)) workerRhs]
      , AstBindGroup False [AstBind (AstBinder valueIdent [lifted] (Just True)) valueRhs]
      , AstBindGroup False [AstBind (AstBinder raiseIdent [lifted] (Just True)) raiseRhs]
      , AstBindGroup False [AstBind (AstBinder raisePayIdent [lifted] (Just True)) raisePayRhs]
      , AstBindGroup False [AstBind (AstBinder wordWorkerIdent [lifted] (Just True)) wordWorkerRhs]
      , AstBindGroup False [AstBind (AstBinder wordValueIdent [lifted] (Just True)) wordValueRhs]
      ] cons tycons externals

-- | Rebuild the canonical document around a variant child worker.
docWithWorker :: AstRhs -> AstDoc
docWithWorker workerRhs_ = case synthDoc of
  AstDoc version unit modul header _ cons tycons externals ->
    AstDoc version unit modul header
      [ AstBindGroup False [AstBind (AstBinder entryIdent [lifted] (Just True))
          (AstClosure "reentrant" "dont-care" [] [tvBinder, voidFormal 0]
            (AstLet False [AstBind (AstBinder satHIdent [lifted] Nothing) handlerSatRhs]
              (AstLet False [AstBind (AstBinder satCIdent [lifted] Nothing) childSatRhs] catchBody))
            (Just [lifted]) Nothing)]
      , AstBindGroup False [AstBind (AstBinder workerIdent [lifted] (Just True)) workerRhs_]
      , AstBindGroup False [AstBind (AstBinder valueIdent [lifted] (Just True)) valueRhs]
      , AstBindGroup False [AstBind (AstBinder raiseIdent [lifted] (Just True)) raiseRhs]
      , AstBindGroup False [AstBind (AstBinder raisePayIdent [lifted] (Just True)) raisePayRhs]
      , AstBindGroup False [AstBind (AstBinder wordWorkerIdent [lifted] (Just True)) wordWorkerRhs]
      , AstBindGroup False [AstBind (AstBinder wordValueIdent [lifted] (Just True)) wordValueRhs]
      ] cons tycons externals

refusalTable :: IO Bool
refusalTable = and <$> sequence
  [ assert "single sat is not the nested private family"
      (nestedPrivateDiagnosis singleSatDoc entryKey
        == Left "stm catchSTM# nested private family does not bind exactly two sats")
  , assert "triple sat is not the nested private family"
      (nestedPrivateDiagnosis tripleDoc entryKey
        == Left "stm catchSTM# nested private family does not bind exactly two sats")
  , assert "swapped child and handler refuses"
      (nestedPrivateDiagnosis (docWithCatch swappedCatch) entryKey
        == Left "stm catchSTM# child is not a sat action")
  , assert "case-body child sat refuses"
      (nestedPrivateDiagnosis (docWithChildBody caseBody) entryKey
        == Left "stm catchSTM# nested private nested child sat body is not the direct worker application")
  , assert "literal child sat body refuses"
      (nestedPrivateDiagnosis (docWithChildBody litBody) entryKey
        == Left "stm catchSTM# sat does not reference an owned worker")
  , assert "three-operand child application refuses"
      (nestedPrivateDiagnosis (docWithChildBody threeArgBody) entryKey
        == Left "stm catchSTM# nested private nested child sat application does not take exactly the tv and void operands")
  , assert "non-void token refuses"
      (nestedPrivateDiagnosis (docWithChildBody badTokenBody) entryKey
        == Left "stm catchSTM# nested private nested child sat application token is not the void token")
  , assert "dead-end child sat refuses"
      (nestedPrivateDiagnosis deadEndDoc entryKey
        == Left "stm catchSTM# nested private nested child sat carries a dead-end marker")
  , assert "non-write worker refuses (foreign shape)"
      (isInfixOf "not a proven closed write-then-raise worker"
        (case lowerNestedPrivateChildMethod (docWithWorker constWorkerRhs) synthReq nestAlt of
          Left why -> why
          Right _ -> ""))
  , assert "worker writing a foreign tv refuses"
      (nestedPrivateDiagnosis foreignTvDoc entryKey
        == Left "stm catchSTM# nested private nested child worker does not write the applied tv")
  ]
  where
    -- | A true single-sat document: one action let plus the primop
    -- over the owned global handler (the single-sat lane owns it;
    -- the shared proof succeeds and the nested gate refuses).
    singleSatDoc = case synthDoc of
      AstDoc version unit modul header _ cons tycons externals ->
        AstDoc version unit modul header
          [ AstBindGroup False [AstBind (AstBinder entryIdent [lifted] (Just True))
              (AstClosure "reentrant" "dont-care" [] [tvBinder, voidFormal 0]
                (AstLet False [AstBind (AstBinder satCIdent [lifted] Nothing) childSatRhs]
                  (AstOp (PrimOp "catchSTM#")
                    [AstVar satCIdent, AstVar wordWorkerIdent, AstVar voidPrim] [lifted] Nothing))
                (Just [lifted]) Nothing)]
          , AstBindGroup False [AstBind (AstBinder workerIdent [lifted] (Just True)) workerRhs]
          , AstBindGroup False [AstBind (AstBinder valueIdent [lifted] (Just True)) valueRhs]
          , AstBindGroup False [AstBind (AstBinder raiseIdent [lifted] (Just True)) raiseRhs]
          , AstBindGroup False [AstBind (AstBinder raisePayIdent [lifted] (Just True)) raisePayRhs]
          , AstBindGroup False [AstBind (AstBinder wordWorkerIdent [lifted] (Just True)) wordWorkerRhs]
          , AstBindGroup False [AstBind (AstBinder wordValueIdent [lifted] (Just True)) wordValueRhs]
          ] cons tycons externals
    tripleDoc = case synthDoc of
      AstDoc version unit modul header _ cons tycons externals ->
        AstDoc version unit modul header
          [ AstBindGroup False [AstBind (AstBinder entryIdent [lifted] (Just True))
              (AstClosure "reentrant" "dont-care" [] [tvBinder, voidFormal 0]
                (AstLet False [AstBind (AstBinder satHIdent [lifted] Nothing) handlerSatRhs]
                  (AstLet False [AstBind (AstBinder (satLocal "nestProt_sat" 1) [lifted] Nothing) childSatRhs]
                    (AstLet False [AstBind (AstBinder satCIdent [lifted] Nothing) childSatRhs] catchBody)))
                (Just [lifted]) Nothing)]
          , AstBindGroup False [AstBind (AstBinder workerIdent [lifted] (Just True)) workerRhs]
          , AstBindGroup False [AstBind (AstBinder valueIdent [lifted] (Just True)) valueRhs]
          , AstBindGroup False [AstBind (AstBinder raiseIdent [lifted] (Just True)) raiseRhs]
          , AstBindGroup False [AstBind (AstBinder raisePayIdent [lifted] (Just True)) raisePayRhs]
          , AstBindGroup False [AstBind (AstBinder wordWorkerIdent [lifted] (Just True)) wordWorkerRhs]
          , AstBindGroup False [AstBind (AstBinder wordValueIdent [lifted] (Just True)) wordValueRhs]
          ] cons tycons externals
    swappedCatch = AstOp (PrimOp "catchSTM#")
      [AstVar satHIdent, AstVar satCIdent, AstVar voidPrim] [lifted] Nothing
    caseBody = AstCase (AstApp workerIdent [AstVar tvIdent, AstVar voidPrim])
      (local "s9" 0 ["lifted"]) (MultiAlt 1)
      [AstAlt (DataAlt unitCon) [] (AstCon unitCon [] [])]
    litBody = AstCon unitCon [] []
    threeArgBody = AstApp workerIdent [AstVar tvIdent, AstVar voidPrim, AstVar voidPrim]
    badTokenBody = AstApp workerIdent [AstVar tvIdent, AstVar tvIdent]
    constWorkerRhs = AstClosure "reentrant" "dont-care" []
      [tvBinder, voidFormal 0]
      (AstCon unitCon [] []) (Just [lifted]) (Just True)
    deadEndDoc = case synthDoc of
      AstDoc version unit modul header _ cons tycons externals ->
        AstDoc version unit modul header
          [ AstBindGroup False [AstBind (AstBinder entryIdent [lifted] (Just True))
              (AstClosure "reentrant" "dont-care" [] [tvBinder, voidFormal 0]
                (AstLet False [AstBind (AstBinder satHIdent [lifted] Nothing) handlerSatRhs]
                  (AstLet False [AstBind (AstBinder satCIdent [lifted] Nothing) deadEndSatRhs] catchBody))
                (Just [lifted]) Nothing)]
          , AstBindGroup False [AstBind (AstBinder workerIdent [lifted] (Just True)) workerRhs]
          , AstBindGroup False [AstBind (AstBinder valueIdent [lifted] (Just True)) valueRhs]
          , AstBindGroup False [AstBind (AstBinder raiseIdent [lifted] (Just True)) raiseRhs]
          , AstBindGroup False [AstBind (AstBinder raisePayIdent [lifted] (Just True)) raisePayRhs]
          , AstBindGroup False [AstBind (AstBinder wordWorkerIdent [lifted] (Just True)) wordWorkerRhs]
          , AstBindGroup False [AstBind (AstBinder wordValueIdent [lifted] (Just True)) wordValueRhs]
          ] cons tycons externals
      where
        deadEndSatRhs = AstClosure "reentrant" "dont-care" [tvIdent]
          [voidFormal 2]
          (AstApp workerIdent [AstVar tvIdent, AstVar voidPrim])
          (Just [lifted]) (Just True)
    foreignTvDoc = case synthDoc of
      AstDoc version unit modul header _ cons tycons externals ->
        AstDoc version unit modul header
          [ AstBindGroup False [AstBind (AstBinder entryIdent [lifted] (Just True))
              (AstClosure "reentrant" "dont-care" [] [tvBinder, voidFormal 0]
                (AstLet False [AstBind (AstBinder satHIdent [lifted] Nothing) handlerSatRhs]
                  (AstLet False [AstBind (AstBinder satCIdent [lifted] Nothing) childSatRhs] catchBody))
                (Just [lifted]) Nothing)]
          , AstBindGroup False [AstBind (AstBinder workerIdent [lifted] (Just True)) foreignWorkerRhs]
          , AstBindGroup False [AstBind (AstBinder valueIdent [lifted] (Just True)) valueRhs]
          , AstBindGroup False [AstBind (AstBinder raiseIdent [lifted] (Just True)) raiseRhs]
          , AstBindGroup False [AstBind (AstBinder raisePayIdent [lifted] (Just True)) raisePayRhs]
          , AstBindGroup False [AstBind (AstBinder wordWorkerIdent [lifted] (Just True)) wordWorkerRhs]
          , AstBindGroup False [AstBind (AstBinder wordValueIdent [lifted] (Just True)) wordValueRhs]
          ] cons tycons externals
      where
        foreignTv = AstIdent BindingEntity Nothing Nothing "v" "tv2" Nothing (Just 7)
        foreignWorkerRhs = AstClosure "reentrant" "dont-care" []
          [AstBinder foreignTv [unlifted] Nothing, voidFormal 0]
          (AstCase (AstOp (PrimOp "writeTVar#") [AstVar foreignTv, AstVar valueIdent, AstVar voidPrim] [] Nothing)
            (local "s1" 2 []) (MultiAlt 0)
            [AstAlt (DataAlt unitCon) [] (AstApp raiseIdent [])])
          (Just [lifted]) (Just True)

-- | Rebuild the canonical document around a variant primop tail.
docWithCatch :: AstExpr -> AstDoc
docWithCatch tailBody = case synthDoc of
  AstDoc version unit modul header _ cons tycons externals ->
    AstDoc version unit modul header
      [ AstBindGroup False [AstBind (AstBinder entryIdent [lifted] (Just True))
          (AstClosure "reentrant" "dont-care" [] [tvBinder, voidFormal 0]
            (AstLet False [AstBind (AstBinder satHIdent [lifted] Nothing) handlerSatRhs]
              (AstLet False [AstBind (AstBinder satCIdent [lifted] Nothing) childSatRhs] tailBody))
            (Just [lifted]) Nothing)]
      , AstBindGroup False [AstBind (AstBinder workerIdent [lifted] (Just True)) workerRhs]
      , AstBindGroup False [AstBind (AstBinder valueIdent [lifted] (Just True)) valueRhs]
      , AstBindGroup False [AstBind (AstBinder raiseIdent [lifted] (Just True)) raiseRhs]
      , AstBindGroup False [AstBind (AstBinder raisePayIdent [lifted] (Just True)) raisePayRhs]
      , AstBindGroup False [AstBind (AstBinder wordWorkerIdent [lifted] (Just True)) wordWorkerRhs]
      , AstBindGroup False [AstBind (AstBinder wordValueIdent [lifted] (Just True)) wordValueRhs]
      ] cons tycons externals

lowerRefusalTable :: IO Bool
lowerRefusalTable = and <$> sequence
  [ assert "plain case alternative refuses (no action tail)"
      (isLeft (lowerNestedPrivateChildMethod synthDoc synthReq caseAlt))
  , assert "request module mismatch refuses"
      (isLeft (lowerNestedPrivateChildMethod otherUnitDoc synthReq nestAlt))
  , assert "missing value static refuses"
      (isLeft (lowerNestedPrivateChildMethod synthDoc noValueReq nestAlt))
  , assert "missing raise CAF cell refuses"
      (lowerNestedPrivateChildMethod synthDoc noCafReq nestAlt
        == Left "stm catchSTM# nested private child raise target has no static CAF cell row")
  , assert "non-CAF raise target refuses"
      (lowerNestedPrivateChildMethod synthDoc wrongKindCafReq nestAlt
        == Left "stm catchSTM# nested private child raise target static row is not a CAF cell: static")
  , assert "refs mismatch refuses"
      (isLeft (lowerNestedPrivateChildMethod synthDoc synthReq badRefsAlt))
  , assert "missing hashes refuses"
      (isLeft (lowerNestedPrivateChildMethod synthDoc synthReq
        { mrDocHash = "", mrSrcHash = "" } nestAlt))
  ]
  where
    otherUnitDoc = case synthDoc of
      AstDoc _ _ modul header items cons tycons externals ->
        AstDoc "2.2-draft" "other-unit" modul header items cons tycons externals
    caseAlt = RefCaseBodyAlt entryKey 41 Function 2 41 [] [] ["unlifted", "void"] ["lifted"] []
    badRefsAlt = RefBodyAlt entryKey 41 Function 2 41 [workerKey] [] ["unlifted", "void"] ["lifted"]
    noValueReq = synthReq
      { mrStatics = [LM.StaticEntry raiseKey "caf"] }
    noCafReq = synthReq
      { mrStatics = [LM.StaticEntry valueKey "static"] }
    wrongKindCafReq = synthReq
      { mrStatics = [LM.StaticEntry valueKey "static", LM.StaticEntry raiseKey "static"] }

admissionsPin :: IO Bool
admissionsPin = assert "nested private child lane proposes no new runtime admission"
  (null proposedNestedPrivateChildAdmissions)
