-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the direct-application sat action lane
-- (@discardProtected@: outer @catchSTM#@ sat let whose sat directly
-- applies the closed write-then-raise worker, no case analysis).
--
-- Source-only: every document below is synthetic and built in code
-- (unit @test-unit@, module @Worker@); no fixture files, no JVM
-- execution. Field values copy the production @CatchStmEntry@
-- capture (@-O1@ worker\/wrapper split): binder representations,
-- @dont-care@\/@caf@ cost centres, the global @void#@ token, the
-- @(##)@ unit alternative with the erased void binder, and the
-- presence\/absence of @dead_end@ markers. The positives pin
-- recognition facts, the exact emitted op list and the join
-- re-derivation; the refusal table pins the first deviation of every
-- non-member shape, including case-body sats (which belong to the
-- case-analysis family, never to this lane).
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
  , AstAltType (MultiAlt)
  , Entity (BindingEntity, ConstructorEntity)
  )
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  )
import ModuleStmSatDirectApp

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
  unless ok (hPutStrLn stderr "ModuleStmSatDirectAppCheck: FAILED" >> ioError (userError "direct-app sat checks failed"))
  putStrLn "ModuleStmSatDirectAppCheck: focused checks passed"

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

-- ---------------------------------------------------------- identities

entryIdent :: String -> AstIdent
entryIdent name = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" name Nothing (Just 0)

-- | The sat binder and its child reference are LOCAL identities (the
-- sibling spine proof requires @isLocalIdent@ on the sat binder).
satLocal :: String -> AstIdent
satLocal name = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just 0)

entryKey :: String -> LM.Identity
entryKey name = LM.Identity "binding" "test-unit" "Worker" name "v" (Just 0) Nothing

workerIdent :: String -> AstIdent
workerIdent name = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" name Nothing (Just 0)

handlerIdent :: AstIdent
handlerIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "discardHandler" Nothing (Just 0)

handlerKey :: LM.Identity
handlerKey = LM.Identity "binding" "test-unit" "Worker" "discardHandler" "v" (Just 0) Nothing

valueIdent :: String -> AstIdent
valueIdent name = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" name Nothing (Just 4)

valueKey :: String -> LM.Identity
valueKey name = LM.Identity "binding" "test-unit" "Worker" name "v" (Just 4) Nothing

raiseIdent :: String -> AstIdent
raiseIdent name = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" name Nothing (Just 3)

raiseKey :: String -> LM.Identity
raiseKey name = LM.Identity "binding" "test-unit" "Worker" name "v" (Just 3) Nothing

raisePayIdent :: String -> AstIdent
raisePayIdent name = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" name Nothing (Just 2)

tvIdent :: AstIdent
tvIdent = AstIdent BindingEntity Nothing Nothing "v" "tv" Nothing (Just 0)

voidIdent :: AstIdent
voidIdent = AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)

caseIdent :: AstIdent
caseIdent = AstIdent BindingEntity Nothing Nothing "v" "s1" Nothing (Just 0)

voidPrim :: AstIdent
voidPrim = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

unitCon :: AstIdent
unitCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing

intCon :: AstIdent
intCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing

-- ---------------------------------------------------------- RHS shapes

-- | The exact @writeTVar#@ scrutinee over the worker tv formal, the
-- module value static and the void token (no result reps: unboxed
-- unit scrutinee, like the production capture).
writeScrut :: AstIdent -> AstExpr
writeScrut valName = AstOp (PrimOp "writeTVar#") [AstVar tvIdent, AstVar valName, AstVar voidPrim] [] Nothing

-- | The closed write-then-raise worker body: the unit case over the
-- write scrutinee continuing into the direct nullary raise CAF.
workerBody :: AstIdent -> AstIdent -> AstExpr
workerBody valName raiseName = AstCase (writeScrut valName) (AstBinder caseIdent [] Nothing) (MultiAlt 0)
  [AstAlt (DataAlt unitCon) [] (AstApp raiseName [])]

workerRhs :: AstIdent -> AstIdent -> AstRhs
workerRhs valName raiseName = AstClosure "reentrant" "dont-care" []
  [AstBinder tvIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
  (workerBody valName raiseName) (Just [lifted]) (Just True)

valueRhs :: AstRhs
valueRhs = AstConRhs "dont-care" intCon [AstLitArg (NumberLiteral "int" "99")] Nothing

raiseRhs :: AstIdent -> AstRhs
raiseRhs payName = AstClosure "updatable" "caf" [] []
  (AstOp (PrimOp "raise#") [AstVar payName] [lifted] Nothing)
  (Just [lifted]) Nothing

raisePayRhs :: AstRhs
raisePayRhs = AstConRhs "dont-care" intCon [AstLitArg (NumberLiteral "int" "42")] Nothing

handlerRhs :: AstRhs
handlerRhs = AstClosure "reentrant" "dont-care" [] [AstBinder voidIdent [] Nothing]
  (AstCon unitCon [] []) (Just [lifted]) Nothing

-- | The direct-application sat body: the applied worker over exactly
-- the captured tv plus the void token.
satBody :: AstIdent -> AstExpr
satBody workerName = AstApp workerName [AstVar tvIdent, AstVar voidPrim]

satRhs :: AstIdent -> AstRhs
satRhs workerName = AstClosure "reentrant" "dont-care" [tvIdent]
  [AstBinder voidIdent [] Nothing] (satBody workerName) (Just [lifted]) Nothing

-- | The @catchSTM#@ terminal over the sat child, the owned handler
-- and the void token.
catchBody :: AstIdent -> AstExpr
catchBody satName = AstOp (PrimOp "catchSTM#")
  [AstVar satName, AstVar handlerIdent, AstVar voidPrim] [lifted] Nothing

-- | The canonical entry body: the single-sat let plus the primop.
entryBody :: String -> AstIdent -> AstExpr
entryBody satName workerName = AstLet False
  [AstBind (AstBinder (satLocal satName) [lifted] Nothing) (satRhs workerName)]
  (catchBody (satLocal satName))

entryRhs :: String -> AstIdent -> AstRhs
entryRhs satName workerName = AstClosure "reentrant" "dont-care" []
  [AstBinder tvIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
  (entryBody satName workerName) (Just [lifted]) Nothing

-- | The canonical production-shaped document, parameterized by the
-- entry, sat, worker, value, raise and payload names: the provider
-- of the positive plus the renamed positive proving generated names
-- play no role.
directDoc :: (String, String, String, String, String, String) -> (AstDoc, LM.Identity, AstIdent)
directDoc (entryN, satN, workerN, valN, raiseN, payN) =
  (doc, entryKey entryN, workerIdent workerN)
  where
    doc = AstDoc "2.2-draft" "test-unit" "Worker" []
      [ AstBindGroup False [AstBind (AstBinder (entryIdent entryN) [lifted] (Just True)) (entryRhs satN (workerIdent workerN))]
      , AstBindGroup False [AstBind (AstBinder (workerIdent workerN) [lifted] (Just True)) (workerRhs (valueIdent valN) (raiseIdent raiseN))]
      , AstBindGroup False [AstBind (AstBinder (valueIdent valN) [lifted] (Just True)) valueRhs]
      , AstBindGroup False [AstBind (AstBinder (raiseIdent raiseN) [lifted] (Just True)) (raiseRhs (raisePayIdent payN))]
      , AstBindGroup False [AstBind (AstBinder (raisePayIdent payN) [lifted] (Just True)) raisePayRhs]
      , AstBindGroup False [AstBind (AstBinder handlerIdent [lifted] (Just True)) handlerRhs]
      ] [] [] []

names0 :: (String, String, String, String, String, String)
names0 = ("discardProtected", "discardProtected_sat", "discardBody", "lvl4", "lvl3", "lvl3Pay")

names1 :: (String, String, String, String, String, String)
names1 = ("protEntry", "protSat", "protWorker", "protVal", "protRaise", "protPay")

canonNames :: (String, String, String, String, String, String)
canonNames = names0

directReq :: LM.Identity -> (ModuleRequest, RefBodyAlt)
directReq theEntryKey = (req, alt)
  where
    alt = RefBodyAlt theEntryKey 11 Function 2 11 [handlerKey] [] ["unlifted", "void"] ["lifted"]
    req = ModuleRequest
      { mrUnit = "test-unit", mrModule = "Worker"
      , mrDocHash = replicate 64 'a', mrSrcHash = replicate 64 'b'
      , mrBlockEntries = [theEntryKey], mrProgramEntry = Nothing, mrImports = []
      , mrStatics = [LM.StaticEntry (valueKey "lvl4") "static", LM.StaticEntry (raiseKey "lvl3") "caf"]
      , mrStaticDefs = [], mrConstructors = []
      , mrLiterals = []
      , mrBindings =
          [ ModuleBinding theEntryKey LM.KindFunction (Just 11) (Just 2)
              (Just ["unlifted", "void"]) (Just ["lifted"]) Nothing Nothing [handlerKey] Nothing
              (Just (BodyInfo "b11.info" ["unlifted", "void"] [] Nothing))
          , ModuleBinding handlerKey LM.KindFunction (Just 5) (Just 1)
              (Just ["void"]) (Just ["lifted"]) Nothing Nothing [] Nothing Nothing
          ]
      , mrInventory = [theEntryKey, handlerKey], mrRefusedBindings = [], mrRefusedRefs = []
      , mrBodyAlts = [alt]
      }

-- ---------------------------------------------------------- positives

positiveShape :: IO Bool
positiveShape = and <$> sequence
  [ checkNames "production names" names0
  , checkNames "renamed locals" names1
  ]
  where
    checkNames label names@(_, _, workerN, _, _, _) =
      let (doc, theEntryKey, workerFun) = directDoc names
      in and <$> sequence
        [ assert ("direct-app selects " ++ label)
            (directAppShape doc theEntryKey)
        , assert ("direct-app facts carry the worker " ++ label)
            (case directAppFacts doc theEntryKey of
              Just (_, fun) -> fun == workerIdent workerN && fun == workerFun
              Nothing -> False)
        , assert ("direct-app diagnosis proves the shape " ++ label)
            (case directAppDiagnosis doc theEntryKey of
              Right (_, fun) -> fun == workerIdent workerN
              Left _ -> False)
        ]

positiveLower :: IO Bool
positiveLower =
  let (doc, theEntryKey, _) = directDoc canonNames
      (req, alt) = directReq theEntryKey
      owner = "hs/test-unit/Worker"
  in case lowerCatchStmSatDirectAppMethod doc req alt of
    Left err -> assert ("direct-app lowering refused: " ++ err) False
    Right action -> and <$> sequence
      [ assert "action method name"
          (fmName action == "b12")
      , assert "action method infos"
          (fmInfos action == [MethodInfo 12 Function "discardProtected_sat" 1 0 1 0 0 False])
      , assert "action method binding"
          (fmBinding action == theEntryKey)
      , assert "action method max locals"
          (fmMaxLocals action == 2)
      , assert "action emits the exact write-then-raise window"
          (fmCode action ==
            [ FLabel "b12"
            , FLoadRef 1
            , FLoadRef 1
            , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
            , FLdcInt 0
            , FArrayLoad
            , FCheckCast "ghcjvm.rts.TVar"
            , FLoadRef 0
            , FGetField owner "statics" "[Ljava/lang/Object;"
            , FLdcInt 0
            , FArrayLoad
            , FInvokeStatic "ghcjvm.rts.Stm" "writeTVar" "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V"
            , FLoadRef 1
            , FLoadRef 0
            , FGetField owner "statics" "[Ljava/lang/Object;"
            , FLdcInt 1
            , FArrayLoad
            , FInvokeStatic "ghcjvm.rts.Apply" "applyVoid" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
            , FIReturn
            ])
      ]

joinRoundTrip :: IO Bool
joinRoundTrip =
  let (doc, theEntryKey, _) = directDoc canonNames
      (req, alt) = directReq theEntryKey
  in case lowerCatchStmSatDirectAppMethod doc req alt of
    Left err -> assert ("direct-app join prelude refused: " ++ err) False
    Right action -> assert "direct-app join re-derives the supplied method"
      (checkStmSatDirectAppJoin doc req alt action == Right ())

-- ---------------------------------------------------------- refusals

-- | Rebuild the canonical document around a variant sat body.
docWithSatBody :: AstExpr -> AstDoc
docWithSatBody body = case directDoc canonNames of
  (AstDoc version unit modul header _ cons tycons externals, _, _) ->
    AstDoc version unit modul header
      [ AstBindGroup False [AstBind (AstBinder (entryIdent "discardProtected") [lifted] (Just True))
          (AstClosure "reentrant" "dont-care" []
            [AstBinder tvIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
            (AstLet False [AstBind (AstBinder (satLocal "discardProtected_sat") [lifted] Nothing)
              (AstClosure "reentrant" "dont-care" [tvIdent]
                [AstBinder voidIdent [] Nothing] body (Just [lifted]) Nothing)]
              (catchBody (satLocal "discardProtected_sat")))
            (Just [lifted]) Nothing)]
      , AstBindGroup False [AstBind (AstBinder (workerIdent "discardBody") [lifted] (Just True))
          (workerRhs (valueIdent "lvl4") (raiseIdent "lvl3"))]
      , AstBindGroup False [AstBind (AstBinder (valueIdent "lvl4") [lifted] (Just True)) valueRhs]
      , AstBindGroup False [AstBind (AstBinder (raiseIdent "lvl3") [lifted] (Just True))
          (raiseRhs (raisePayIdent "lvl3Pay"))]
      , AstBindGroup False [AstBind (AstBinder (raisePayIdent "lvl3Pay") [lifted] (Just True)) raisePayRhs]
      , AstBindGroup False [AstBind (AstBinder handlerIdent [lifted] (Just True)) handlerRhs]
      ] cons tycons externals

-- | Rebuild the canonical document around a variant worker closure.
docWithWorker :: AstRhs -> AstDoc
docWithWorker workerRhs_ = case directDoc canonNames of
  (AstDoc version unit modul header _ cons tycons externals, _, _) ->
    AstDoc version unit modul header
      [ AstBindGroup False [AstBind (AstBinder (entryIdent "discardProtected") [lifted] (Just True))
          (entryRhs "discardProtected_sat" (workerIdent "discardBody"))]
      , AstBindGroup False [AstBind (AstBinder (workerIdent "discardBody") [lifted] (Just True)) workerRhs_]
      , AstBindGroup False [AstBind (AstBinder (valueIdent "lvl4") [lifted] (Just True)) valueRhs]
      , AstBindGroup False [AstBind (AstBinder (raiseIdent "lvl3") [lifted] (Just True))
          (raiseRhs (raisePayIdent "lvl3Pay"))]
      , AstBindGroup False [AstBind (AstBinder (raisePayIdent "lvl3Pay") [lifted] (Just True)) raisePayRhs]
      , AstBindGroup False [AstBind (AstBinder handlerIdent [lifted] (Just True)) handlerRhs]
      ] cons tycons externals

refusalTable :: IO Bool
refusalTable = and <$> sequence
  [ assert "case-body sat is not the direct application (case family owns it)"
      (not (directAppShape caseDoc caseKey)
        && directAppDiagnosis caseDoc caseKey
          == Left "stm catchSTM# direct sat sat body is not the direct worker application (case-body sats belong to the case-analysis family)")
  , assert "literal sat body refuses (no owned worker application)"
      (directAppDiagnosis (docWithSatBody litBody) canonKey
        == Left "stm catchSTM# sat does not reference an owned worker")
  , assert "three-operand sat application refuses"
      (directAppDiagnosis (docWithSatBody threeArgBody) canonKey
        == Left "stm catchSTM# direct sat sat application does not take exactly the tv and void operands")
  , assert "local callee refuses at the owned-worker gate"
      (directAppDiagnosis (docWithSatBody localWorkerBody) canonKey
        == Left "stm catchSTM# sat does not reference an owned worker")
  , assert "non-write worker refuses (foreign shape)"
      (isInfixOf "not a proven closed write-then-raise worker"
        (case lowerCatchStmSatDirectAppMethod (docWithWorker constWorkerRhs) canonReq canonAlt of
          Left why -> why
          Right _ -> ""))
  , assert "write-value worker refuses (case family owns it)"
      (isInfixOf "not a proven closed write-then-raise worker"
        (case lowerCatchStmSatDirectAppMethod (docWithWorker writeValueRhs) canonReq canonAlt of
          Left why -> why
          Right _ -> ""))
  , assert "non-void token refuses"
      (lowerCatchStmSatDirectAppMethod doc canonReq canonAlt
        == Left "stm catchSTM# direct sat sat application token is not the void token")
  ]
  where
    (_, canonKey, _) = directDoc canonNames
    (canonReq, canonAlt) = directReq canonKey
    litBody = AstCon unitCon [] []
    threeArgBody = AstApp (workerIdent "discardBody")
      [AstVar tvIdent, AstVar voidPrim, AstVar voidPrim]
    localWorkerBody = AstApp (AstIdent BindingEntity Nothing Nothing "v" "sat" Nothing (Just 8))
      [AstVar tvIdent, AstVar voidPrim]
    constWorkerRhs = AstClosure "reentrant" "dont-care" []
      [AstBinder tvIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
      (AstCon unitCon [] []) (Just [lifted]) (Just True)
    writeValueRhs = AstClosure "reentrant" "dont-care" []
      [AstBinder tvIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
      (AstCase (writeScrut (valueIdent "lvl4")) (AstBinder caseIdent [lifted] Nothing) (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [AstBinder (AstIdent BindingEntity Nothing Nothing "v" "ww" Nothing (Just 0)) [AstRep "int"] Nothing]
          (AstCon mkSoloCon [AstVar tvIdent] [])])
      (Just [lifted]) (Just True)
    mkSoloCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
    -- the token gate reads the sat body, not the alt: rebuild the doc
    -- with a swapped token instead
    doc = docWithSatBody (AstApp (workerIdent "discardBody") [AstVar tvIdent, AstVar tvIdent])
    -- discriminator document: the sat cases on the worker result
    caseKey = entryKey "caseProtected"
    caseDoc = case directDoc ("caseProtected", "caseProtected_sat", "discardBody", "lvl4", "lvl3", "lvl3Pay") of
      (AstDoc version unit modul header _ cons tycons externals, _, _) ->
        AstDoc version unit modul header
          [ AstBindGroup False [AstBind (AstBinder (entryIdent "caseProtected") [lifted] (Just True))
              (AstClosure "reentrant" "dont-care" []
                [AstBinder tvIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
                (AstLet False [AstBind (AstBinder (satLocal "caseProtected_sat") [lifted] Nothing)
                  (AstClosure "reentrant" "dont-care" [tvIdent]
                    [AstBinder voidIdent [] Nothing]
                    (AstCase (AstApp (workerIdent "discardBody") [AstVar tvIdent, AstVar voidPrim])
                      (AstBinder caseIdent [lifted] Nothing) (MultiAlt 1)
                      [AstAlt (DataAlt unitCon) [] (AstCon unitCon [] [])])
                    (Just [lifted]) Nothing)]
                  (catchBody (satLocal "caseProtected_sat")))
                (Just [lifted]) Nothing)]
          , AstBindGroup False [AstBind (AstBinder (workerIdent "discardBody") [lifted] (Just True))
              (workerRhs (valueIdent "lvl4") (raiseIdent "lvl3"))]
          , AstBindGroup False [AstBind (AstBinder (valueIdent "lvl4") [lifted] (Just True)) valueRhs]
          , AstBindGroup False [AstBind (AstBinder (raiseIdent "lvl3") [lifted] (Just True))
              (raiseRhs (raisePayIdent "lvl3Pay"))]
          , AstBindGroup False [AstBind (AstBinder (raisePayIdent "lvl3Pay") [lifted] (Just True)) raisePayRhs]
          , AstBindGroup False [AstBind (AstBinder handlerIdent [lifted] (Just True)) handlerRhs]
          ] cons tycons externals

lowerRefusalTable :: IO Bool
lowerRefusalTable = and <$> sequence
  [ assert "plain case alternative refuses (no action tail)"
      (isLeft (lowerCatchStmSatDirectAppMethod doc0 req0 caseAlt))
  , assert "request module mismatch refuses"
      (isLeft (lowerCatchStmSatDirectAppMethod otherUnitDoc req0 alt0))
  , assert "colliding handler label refuses"
      (lowerCatchStmSatDirectAppMethod doc0 collidingReq alt0
        == Left "stm catchSTM# direct sat handler label collides with the sat private placement")
  , assert "missing value static refuses"
      (isLeft (lowerCatchStmSatDirectAppMethod doc0 noValueReq alt0))
  , assert "missing raise CAF cell refuses"
      (lowerCatchStmSatDirectAppMethod doc0 noCafReq alt0
        == Left "stm catchSTM# direct sat raise target has no static CAF cell row")
  , assert "non-CAF raise target refuses"
      (lowerCatchStmSatDirectAppMethod doc0 wrongKindCafReq alt0
        == Left "stm catchSTM# direct sat raise target static row is not a CAF cell: static")
  , assert "refs mismatch refuses"
      (isLeft (lowerCatchStmSatDirectAppMethod doc0 req0 badRefsAlt))
  ]
  where
    (doc0, entryKey0, _) = directDoc canonNames
    (req0, alt0) = directReq entryKey0
    otherUnitDoc = case doc0 of
      AstDoc version _ modul header items cons tycons externals ->
        AstDoc version "other-unit" modul header items cons tycons externals
    caseAlt = RefCaseBodyAlt entryKey0 11 Function 2 11 [handlerKey] [] ["unlifted", "void"] ["lifted"] []
    badRefsAlt = RefBodyAlt entryKey0 11 Function 2 11 [] [] ["unlifted", "void"] ["lifted"]
    collidingReq = req0
      { mrBindings =
          [ ModuleBinding entryKey0 LM.KindFunction (Just 11) (Just 2)
              (Just ["unlifted", "void"]) (Just ["lifted"]) Nothing Nothing [handlerKey] Nothing
              (Just (BodyInfo "b11.info" ["unlifted", "void"] [] Nothing))
          , ModuleBinding handlerKey LM.KindFunction (Just 12) (Just 1)
              (Just ["void"]) (Just ["lifted"]) Nothing Nothing [] Nothing Nothing
          ]
      }
    noValueReq = req0
      { mrStatics = [LM.StaticEntry (raiseKey "lvl3") "caf"] }
    noCafReq = req0
      { mrStatics = [LM.StaticEntry (valueKey "lvl4") "static"] }
    wrongKindCafReq = req0
      { mrStatics = [LM.StaticEntry (valueKey "lvl4") "static", LM.StaticEntry (raiseKey "lvl3") "static"] }

admissionsPin :: IO Bool
admissionsPin = assert "direct-app lane proposes no new runtime admission"
  (null proposedStmSatDirectAppAdmissions)
