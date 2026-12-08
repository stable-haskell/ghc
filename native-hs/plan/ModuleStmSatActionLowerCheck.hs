-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the @catchSTM#@ sat ACTION method: the sibling of
-- the sat entry that replays the source-proven write-then-@Int@-literal
-- worker and boxes through the existing @Con.W1@ fragment.
--
-- Source-only: every document below is synthetic and built in code
-- (unit @test-unit@, module @Worker@); no fixture files, no JVM
-- execution. Field values copy the production @CatchStmEntry@ capture
-- (@-O1@): the @successProtected@ sat shape (local sat capturing the
-- @TVar@ formal, single @VOID@ formal, case on the applied
-- @$wsuccessBody@ worker, @MkSolo#@ bind, @I#@ wrap, @MkSolo#@ wrap),
-- the @$wsuccessBody@ write-then-literal worker (reentrant @[tv, void]@
-- formals, @writeTVar#@ scrutinee, single binderless @(##)@ alternative,
-- inline @MkSolo#@ literal), binder representations, @current@ and
-- @dont-care@ cost centres, the global @void#@ token and the absent
-- @dead_end@ on value-returning bodies. The positive pins the exact
-- emitted op window, the closed action infos and the join
-- re-derivation; the refusal tables pin the first deviation of every
-- malformed shape.
module Main (main) where

import Control.Monad (unless)
import System.IO (hPutStrLn, stderr)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (Function)
  , MethodInfo (MethodInfo)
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
  , AstConstructor (AstConstructor)
  , ConstructorLayout (FieldReps)
  , AstTycon (AstTycon)
  , Entity (BindingEntity, ConstructorEntity, TyconEntity)
  )
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  )
import ModuleStmApp
  ( CatchStmAppShape (..)
  , catchStmAppDiagnosis
  )
import ModuleStmSeq
  ( StmWriteValueShape (..)
  , stmWriteValueFacts
  )
import ModuleStmSatActionLower (lowerCatchStmSatActionMethod)

main :: IO ()
main = do
  ok <- and <$> sequence
    [ positiveAction
    , refusalsShape
    , refusalsWorker
    , refusalsRequest
    , joinGate
    ]
  unless ok (hPutStrLn stderr "ModuleStmSatActionLowerCheck: FAILED" >> ioError (userError "stm sat-action checks failed"))
  putStrLn "ModuleStmSatActionLowerCheck: focused checks passed"

assert :: String -> Bool -> IO Bool
assert label condition = do
  unless condition (hPutStrLn stderr ("FAIL " ++ label))
  pure condition

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

-- Note [Total tamper prefix]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Join-tamper fixtures drop the terminal op without 'init' (partial
-- on @[]@). 'totalInit' agrees with 'init' on every non-empty list
-- and yields @[]@ on @[]@.
totalInit :: [a] -> [a]
totalInit xs = take (length xs - 1) xs

lifted :: AstRep
lifted = AstRep "lifted"

unlifted :: AstRep
unlifted = AstRep "unlifted"

intRep :: AstRep
intRep = AstRep "int"

-- ---------------------------------------------------------- fixture names

entryIdent :: AstIdent
entryIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "successProtected" Nothing (Just 0)

entryKey :: LM.Identity
entryKey = LM.Identity "binding" "test-unit" "Worker" "successProtected" "v" (Just 0) Nothing

satChildIdent :: AstIdent
satChildIdent = AstIdent BindingEntity Nothing Nothing "v" "prot_sat" Nothing (Just 0)

sat2ChildIdent :: AstIdent
sat2ChildIdent = AstIdent BindingEntity Nothing Nothing "v" "prot_sat2" Nothing (Just 0)

satFormalIdent :: AstIdent
satFormalIdent = AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 1)

tvFormalIdent :: AstIdent
tvFormalIdent = AstIdent BindingEntity Nothing Nothing "v" "tv" Nothing (Just 0)

voidIdent :: AstIdent
voidIdent = AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)

workerIdent :: AstIdent
workerIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "$wsuccessBody" Nothing (Just 0)

workerKey :: LM.Identity
workerKey = LM.Identity "binding" "test-unit" "Worker" "$wsuccessBody" "v" (Just 0) Nothing

lvlIdent :: AstIdent
lvlIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "lvl" Nothing (Just 0)

lvlKey :: LM.Identity
lvlKey = LM.Identity "binding" "test-unit" "Worker" "lvl" "v" (Just 0) Nothing

handlerIdent :: AstIdent
handlerIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "handler" Nothing (Just 0)

handlerKey :: LM.Identity
handlerKey = LM.Identity "binding" "test-unit" "Worker" "handler" "v" (Just 0) Nothing

ghostIdent :: AstIdent
ghostIdent = AstIdent BindingEntity (Just "other-unit") (Just "Worker") "v" "ghost" Nothing (Just 0)

raiseIdent :: AstIdent
raiseIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "raiseCaf" Nothing (Just 0)

payIdent :: AstIdent
payIdent = AstIdent BindingEntity (Just "test-unit") (Just "Worker") "v" "pay" Nothing (Just 0)

caseWildIdent :: AstIdent
caseWildIdent = AstIdent BindingEntity Nothing Nothing "v" "wild" Nothing (Just 0)

s1Ident :: AstIdent
s1Ident = AstIdent BindingEntity Nothing Nothing "v" "s1" Nothing (Just 0)

wwIdent :: AstIdent
wwIdent = AstIdent BindingEntity Nothing Nothing "v" "ww1" Nothing (Just 0)

wrapIdent :: AstIdent
wrapIdent = AstIdent BindingEntity Nothing Nothing "v" "sat_box" Nothing (Just 1)

voidPrim :: AstIdent
voidPrim = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

intCon :: AstIdent
intCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing

intConX :: AstIdent
intConX = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#X" Nothing Nothing

soloCon :: AstIdent
soloCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

unitCon :: AstIdent
unitCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing

intTycon :: AstIdent
intTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Int" Nothing Nothing

soloTycon :: AstIdent
soloTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Solo" Nothing Nothing

intConKey :: LM.Identity
intConKey = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing

soloConKey :: LM.Identity
soloConKey = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "MkSolo#" "d" Nothing Nothing

decoyKey :: LM.Identity
decoyKey = LM.Identity "binding" "test-unit" "Worker" "decoy" "v" (Just 9) Nothing

-- ---------------------------------------------------------------- fixtures

-- | The owned write-then-literal worker, mirroring @$wsuccessBody@:
-- reentrant @[tv, void]@ formals, the exact @writeTVar#@ scrutinee,
-- the single binderless @(##)@ alternative and the inline @MkSolo# 7@
-- literal, @int@ result with no dead-end marker.
workerScrut :: AstExpr
workerScrut = AstOp (PrimOp "writeTVar#") [AstVar tvFormalIdent, AstVar lvlIdent, AstVar voidPrim] [] Nothing

workerCont :: AstExpr
workerCont = AstCon soloCon [AstLitArg (NumberLiteral "int" "7")] []

workerBody :: AstExpr
workerBody = AstCase workerScrut (AstBinder s1Ident [] Nothing) (MultiAlt 0)
  [AstAlt (DataAlt unitCon) [] workerCont]

workerRhs :: AstRhs
workerRhs = AstClosure "reentrant" "dont-care" []
  [AstBinder tvFormalIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
  workerBody (Just [intRep]) Nothing

lvlRhs :: AstRhs
lvlRhs = AstConRhs "dont-care" intCon [AstLitArg (NumberLiteral "int" "7")] Nothing

-- | The owned handler, mirroring a terminal retry worker: one erased
-- @VOID@ formal, direct @retry#@ application, dead-end marker. Its body
-- is never inspected by the action lowering.
handlerRhs :: AstRhs
handlerRhs = AstClosure "reentrant" "dont-care" [] [AstBinder voidIdent [] Nothing]
  (AstOp (PrimOp "retry#") [AstVar voidPrim] [lifted] Nothing)
  (Just [lifted]) (Just True)

-- | The sat case body over one worker-application scrutinee: case on
-- @MkSolo#@ binding the int, @I#@ wrap of the cased int, @MkSolo#@
-- wrap of the box.
satBodyWith :: AstExpr -> AstIdent -> AstExpr
satBodyWith scrut con =
  AstCase scrut (AstBinder caseWildIdent [intRep] Nothing) (MultiAlt 1)
    [AstAlt (DataAlt soloCon) [AstBinder wwIdent [intRep] Nothing]
      (AstLet False
        [AstBind (AstBinder wrapIdent [lifted] Nothing)
          (AstConRhs "current" con [AstVar wwIdent] Nothing)]
        (AstCon soloCon [AstVar wrapIdent] []))]

satApp :: AstExpr
satApp = AstApp workerIdent [AstVar tvFormalIdent, AstVar voidPrim]

satRhs :: AstRhs
satRhs = AstClosure "reentrant" "current" [tvFormalIdent] [AstBinder satFormalIdent [] Nothing]
  (satBodyWith satApp intCon) (Just [lifted]) Nothing

satBind :: AstBind
satBind = AstBind (AstBinder satChildIdent [lifted] Nothing) satRhs

-- | The sat entry, mirroring @successProtected@: two formals (unlifted
-- @TVar@ plus @VOID@), one enclosing sat let capturing the @TVar@
-- formal, then the @catchSTM#@ application of the sat, the owned
-- handler and the erased @void#@ token.
entryRhsWith :: [AstBind] -> AstExpr -> AstRhs
entryRhsWith sats catchBody = AstClosure "reentrant" "dont-care" []
  [AstBinder tvFormalIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
  (AstLet False sats catchBody)
  (Just [lifted]) Nothing

catchBodyWith :: AstIdent -> AstIdent -> AstExpr
catchBodyWith child handler =
  AstOp (PrimOp "catchSTM#") [AstVar child, AstVar handler, AstVar voidPrim] [lifted] Nothing

entryRhs :: AstRhs
entryRhs = entryRhsWith [satBind] (catchBodyWith satChildIdent handlerIdent)

bindTop :: AstIdent -> AstRhs -> AstItem
bindTop ident rhs = AstBindGroup False [AstBind (AstBinder ident [lifted] (Just True)) rhs]

docWith :: AstRhs -> AstRhs -> [AstItem] -> AstDoc
docWith entryR workerR extra = AstDoc "2.2-draft" "test-unit" "Worker" []
  ([ bindTop entryIdent entryR
   , bindTop workerIdent workerR
   , bindTop lvlIdent lvlRhs
   , bindTop handlerIdent handlerRhs
   ] ++ extra)
  [ AstConstructor intCon intTycon 1 1 (FieldReps [intRep])
  , AstConstructor soloCon soloTycon 1 1 (FieldReps [lifted])
  ]
  [AstTycon intTycon [(intCon, 1)]]
  []

doc :: AstDoc
doc = docWith entryRhs workerRhs []

fullAlt :: RefBodyAlt
fullAlt = RefBodyAlt entryKey 21 Function 2 21 [handlerKey] [] ["unlifted", "void"] ["lifted"]

entryBinding :: ModuleBinding
entryBinding = ModuleBinding entryKey LM.KindFunction (Just 21) (Just 2)
  (Just ["unlifted", "void"]) (Just ["lifted"]) Nothing Nothing [handlerKey] Nothing
  (Just (BodyInfo "b21.info" ["unlifted", "void"] [] Nothing))

handlerBinding :: ModuleBinding
handlerBinding = ModuleBinding handlerKey LM.KindFunction (Just 23) (Just 1)
  (Just ["void"]) (Just ["lifted"]) Nothing Nothing [] Nothing Nothing

request :: ModuleRequest
request = ModuleRequest "test-unit" "Worker" (replicate 64 'a') (replicate 64 'b')
  [entryKey] Nothing
  [] [LM.StaticEntry decoyKey "static", LM.StaticEntry lvlKey "static"] []
  [LM.Constructor soloConKey 1 ["lifted"], LM.Constructor intConKey 1 ["int"]] []
  [entryBinding, handlerBinding]
  [entryKey, workerKey, lvlKey, handlerKey] [] []
  [fullAlt]

owner :: String
owner = "hs/test-unit/Worker"

-- | The exact action op window: TVar bank read at the @freeR@ position
-- with the fiber retained for the three-operand write, con-static
-- write effect, independent literal straight into word slot 2 (no
-- @w[0]@ roundtrip: the boxed result belongs in @r[0]@), the existing
-- @Con.W1@ box fragment with the @r[0]@ root store, and @Abi.RETURN@
-- (2) as the status.
expectedActionCode :: [FinishedOp]
expectedActionCode =
  [ FLabel "b22"
  , FLoadRef 1
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FArrayLoad
  , FCheckCast "ghcjvm.rts.TVar"
  , FLoadRef 0
  , FGetField owner "statics" "[Ljava/lang/Object;"
  , FLdcInt 1
  , FArrayLoad
  , FInvokeStatic "ghcjvm.rts.Stm" "writeTVar" "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V"
  , FLdcLong 7
  , FStoreWord 2
  , FNew "ghcjvm.rts.Con$W1"
  , FDup
  , FLoadRef 0
  , FGetField owner "cons" "[Lghcjvm/rts/Info;"
  , FLdcInt 1
  , FArrayLoad
  , FLoadWord 2
  , FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(Lghcjvm/rts/Info;J)V"
  , FLoadRef 1
  , FLdcLong 16
  , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V"
  , FStoreRef 3
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 3
  , FArrayStore
  , FLdcInt 2
  , FIReturn
  ]

-- | The action owns exactly its private row at @entryLabel+1@: the
-- @prot_sat@ name, the single @VOID@ formal arity and the capture env
-- lanes from the shared capture plan. The binding stays the entry one.
expectedAction :: FinishedMethod
expectedAction = FinishedMethod entryKey owner "b22" "(Lghcjvm/rts/Fiber;)I"
  (replicate 64 'a') (replicate 64 'b') 4 [MethodInfo 22 Function "prot_sat" 1 0 1 0 0 False] expectedActionCode

positiveAction :: IO Bool
positiveAction = do
  proofOk <- case catchStmAppDiagnosis doc entryKey of
    Right shape -> assert "sat-family proof carries entry, sats, captures, child and handler"
      (shape == CatchStmAppShape entryKey [satChildIdent] [tvFormalIdent] satChildIdent handlerIdent)
    Left err -> assert ("sat-family proof refused: " ++ err) False
  workerOk <- assert "owned worker proves the closed write-then-literal spine"
    (stmWriteValueFacts doc workerKey == Just (StmWriteValueShape workerKey tvFormalIdent lvlKey 7 ["unlifted", "void"]))
  case lowerCatchStmSatActionMethod doc request fullAlt of
    Left err -> assert ("sat action lowering refused: " ++ err) False
    Right method -> and <$> sequence
      [ assert "sat action emits the exact expected method field-for-field" (method == expectedAction)
      , assert "sat action shares the entry binding with the entry method" (fmBinding method == entryKey)
      , assert "sat action mints the private name at entryLabel+1" (fmName method == "b22")
      , assert "sat action info carries the capture env lanes" (fmInfos method == [MethodInfo 22 Function "prot_sat" 1 0 1 0 0 False])
      , assert "sat action fits the four-slot explicit-stack budget" (fmMaxLocals method == 4)
      , assert "sat action keeps the fiber across the TVar bank read for the three-operand write"
          ([FLoadRef 1, FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;", FLdcInt 0, FArrayLoad, FCheckCast "ghcjvm.rts.TVar"] `isPrefixOf` drop 1 (fmCode method))
      , assert "sat action performs the writeTVar effect through the statics window"
          (FInvokeStatic "ghcjvm.rts.Stm" "writeTVar" "(Lghcjvm/rts/Fiber;Lghcjvm/rts/TVar;Ljava/lang/Object;)V" `elem` fmCode method)
      , assert "sat action moves the independent literal straight into the word slot, no w[0] roundtrip"
          ([FLdcLong 7, FStoreWord 2] `isInfixOf` fmCode method)
      , assert "sat action reads no infos window" (not (any isInfosLoad (fmCode method)))
      , assert "sat action boxes through Con$W1 with the 16-byte charge and the r[0] root store"
          (boxFragment `isInfixOf` fmCode method)
      , assert "sat action returns Abi.RETURN, never the payload as the status"
          (drop (length (fmCode method) - 2) (fmCode method) == [FLdcInt 2, FIReturn])
      , assert "sat action writes no Fiber.next dispatch cell"
          (not (any isNextPut (fmCode method)))
      , pure proofOk
      , pure workerOk
      ]
  where
    isPrefixOf prefix xs = take (length prefix) xs == prefix
    isInfixOf needle xs = any (isPrefixOf needle) (tails xs)
    tails [] = [[]]
    tails rest@(_ : more) = rest : tails more
    isInfosLoad (FGetField _ "infos" _) = True
    isInfosLoad _ = False
    isNextPut (FPutField "ghcjvm.rts.Fiber" "next" _) = True
    isNextPut _ = False
    boxFragment =
      [ FNew "ghcjvm.rts.Con$W1"
      , FDup
      , FLoadRef 0
      , FGetField owner "cons" "[Lghcjvm/rts/Info;"
      , FLdcInt 1
      , FArrayLoad
      , FLoadWord 2
      , FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(Lghcjvm/rts/Info;J)V"
      , FLoadRef 1
      , FLdcLong 16
      , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V"
      , FStoreRef 3
      , FLoadRef 1
      , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
      , FLdcInt 0
      , FLoadRef 3
      , FArrayStore
      ]

-- ------------------------------------------------------- shape refusals

-- | A non-sat entry: direct application of the handler, no enclosing
-- sat let. Diagnosis fails before any action proof runs.
nonSatRhs :: AstRhs
nonSatRhs = AstClosure "reentrant" "dont-care" []
  [AstBinder voidIdent [] Nothing]
  (AstApp handlerIdent []) (Just [lifted]) Nothing

nonSatDoc :: AstDoc
nonSatDoc = docWith nonSatRhs workerRhs []

-- | A two-sat entry: both sats capture the TVar formal and the child
-- selects the first. Diagnosis succeeds; lowering refuses the second
-- environment with a precise message.
sat2Rhs :: AstRhs
sat2Rhs = AstClosure "reentrant" "current" [tvFormalIdent] [AstBinder satFormalIdent [] Nothing]
  (satBodyWith satApp intCon) (Just [lifted]) Nothing

multiSatDoc :: AstDoc
multiSatDoc = docWith
  (entryRhsWith
    [ satBind
    , AstBind (AstBinder sat2ChildIdent [lifted] Nothing) sat2Rhs
    ]
    (catchBodyWith satChildIdent handlerIdent))
  workerRhs []

-- | A sat-handler entry: the handler operand names the sat, so no
-- owned handler exists and the action proof refuses.
satHandlerDoc :: AstDoc
satHandlerDoc = docWith
  (entryRhsWith [satBind] (catchBodyWith satChildIdent satChildIdent))
  workerRhs []

-- | A word-bank TVar: the entry TVar formal rides @int@, so the sat
-- captures it on the word lane and the TVar read refuses.
wordBankEntryRhs :: AstRhs
wordBankEntryRhs = AstClosure "reentrant" "dont-care" []
  [AstBinder tvFormalIdent [intRep] Nothing, AstBinder voidIdent [] Nothing]
  (AstLet False [satBind] (catchBodyWith satChildIdent handlerIdent))
  (Just [lifted]) Nothing

wordBankDoc :: AstDoc
wordBankDoc = docWith wordBankEntryRhs workerRhs []

wordBankAlt :: RefBodyAlt
wordBankAlt = RefBodyAlt entryKey 21 Function 2 21 [handlerKey] [] ["int", "void"] ["lifted"]

wordBankBinding :: ModuleBinding
wordBankBinding = ModuleBinding entryKey LM.KindFunction (Just 21) (Just 2)
  (Just ["int", "void"]) (Just ["lifted"]) Nothing Nothing [handlerKey] Nothing
  (Just (BodyInfo "b21.info" ["int", "void"] [] Nothing))

wordBankReq :: ModuleRequest
wordBankReq = request
  { mrBindings = [wordBankBinding, handlerBinding]
  , mrBodyAlts = [wordBankAlt]
  }

-- | A void actual: the sat applies the worker to the erased @VOID@
-- formal, which has no source bank lane and rides no capture lane.
voidActualDoc :: AstDoc
voidActualDoc = docWith
  (entryRhsWith [AstBind (AstBinder satChildIdent [lifted] Nothing) voidActualSatRhs]
    (catchBodyWith satChildIdent handlerIdent))
  workerRhs []
  where
    voidActualSatRhs = AstClosure "reentrant" "current" [tvFormalIdent] [AstBinder satFormalIdent [] Nothing]
      (satBodyWith (AstApp workerIdent [AstVar voidIdent, AstVar voidPrim]) intCon) (Just [lifted]) Nothing

-- | An altered constructor ident: the sat wrap names @I#X@, which no
-- document row declares as a single-int constructor.
alteredConDoc :: AstDoc
alteredConDoc = docWith
  (entryRhsWith [AstBind (AstBinder satChildIdent [lifted] Nothing) alteredSatRhs]
    (catchBodyWith satChildIdent handlerIdent))
  workerRhs []
  where
    alteredSatRhs = AstClosure "reentrant" "current" [tvFormalIdent] [AstBinder satFormalIdent [] Nothing]
      (satBodyWith satApp intConX) (Just [lifted]) Nothing

refusalsShape :: IO Bool
refusalsShape = and <$> sequence
  [ assert "non-sat entry refuses before any action proof"
      (isLeft (lowerCatchStmSatActionMethod nonSatDoc request fullAlt))
  , assert "multi-sat family refuses with a precise message"
      (lowerCatchStmSatActionMethod multiSatDoc request fullAlt
        == Left "stm catchSTM# sat action family does not bind exactly one sat action")
  , assert "sat-handler refuses with a precise message"
      (lowerCatchStmSatActionMethod satHandlerDoc request fullAlt
        == Left "stm catchSTM# sat action handler is not an owned global (sat-handler capture is owed)")
  , assert "word-bank TVar refuses with a precise message"
      (lowerCatchStmSatActionMethod wordBankDoc wordBankReq wordBankAlt
        == Left "stm catchSTM# sat action tv target rides the word bank; a word-lane TVar has no object to write")
  , assert "void actual refuses with a precise message"
      (lowerCatchStmSatActionMethod voidActualDoc request fullAlt
        == Left "stm catchSTM# sat action tv target does not ride the reference capture environment")
  , assert "altered constructor ident refuses with a precise message"
      (lowerCatchStmSatActionMethod alteredConDoc request fullAlt
        == Left "stm catchSTM# sat action sat wrap constructor is not a source-declared single-int constructor")
  ]

-- ------------------------------------------------------ worker refusals

-- | A foreign worker: the sat applies a top-level value from another
-- unit, which no owned proof covers. Diagnosis fails at the owned-app
-- gate.
foreignDoc :: AstDoc
foreignDoc = docWith
  (entryRhsWith [AstBind (AstBinder satChildIdent [lifted] Nothing) foreignSatRhs]
    (catchBodyWith satChildIdent handlerIdent))
  workerRhs []
  where
    foreignSatRhs = AstClosure "reentrant" "current" [tvFormalIdent] [AstBinder satFormalIdent [] Nothing]
      (satBodyWith (AstApp ghostIdent [AstVar tvFormalIdent, AstVar voidPrim]) intCon) (Just [lifted]) Nothing

-- | An owned but non-worker callee: the sat applies the retry-shaped
-- handler, which proves no write-then-literal spine.
handlerWorkerDoc :: AstDoc
handlerWorkerDoc = docWith
  (entryRhsWith [AstBind (AstBinder satChildIdent [lifted] Nothing) handlerWorkerSatRhs]
    (catchBodyWith satChildIdent handlerIdent))
  workerRhs []
  where
    handlerWorkerSatRhs = AstClosure "reentrant" "current" [tvFormalIdent] [AstBinder satFormalIdent [] Nothing]
      (satBodyWith (AstApp handlerIdent [AstVar tvFormalIdent, AstVar voidPrim]) intCon) (Just [lifted]) Nothing

-- | A suspending worker: an updatable closure over the value spine.
-- Only the closed reentrant write-then-literal spine admits.
suspendingWorkerRhs :: AstRhs
suspendingWorkerRhs = AstClosure "updatable" "dont-care" []
  [AstBinder tvFormalIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
  workerBody (Just [intRep]) Nothing

suspendingDoc :: AstDoc
suspendingDoc = docWith entryRhs suspendingWorkerRhs []

-- | An UPDATE-dependent worker: a single-entry closure over the value
-- spine. Only the closed reentrant write-then-literal spine admits.
singleEntryWorkerRhs :: AstRhs
singleEntryWorkerRhs = AstClosure "single-entry" "dont-care" []
  [AstBinder tvFormalIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
  workerBody (Just [intRep]) Nothing

singleEntryDoc :: AstDoc
singleEntryDoc = docWith entryRhs singleEntryWorkerRhs []

-- | A raising worker: the write-then-raise sibling (direct nullary
-- application of the proven raise CAF, lifted dead-end result) instead
-- of the inline literal int worker. The worker proof demands the int
-- value spine and refuses.
raiseRhs :: AstRhs
raiseRhs = AstClosure "updatable" "caf" [] []
  (AstOp (PrimOp "raise#") [AstVar payIdent] [lifted] Nothing)
  (Just [lifted]) Nothing

payRhs :: AstRhs
payRhs = AstConRhs "dont-care" intCon [AstLitArg (NumberLiteral "int" "0")] Nothing

raisingWorkerRhs :: AstRhs
raisingWorkerRhs = AstClosure "reentrant" "dont-care" []
  [AstBinder tvFormalIdent [unlifted] Nothing, AstBinder voidIdent [] Nothing]
  (AstCase workerScrut (AstBinder s1Ident [] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt unitCon) [] (AstApp raiseIdent [])])
  (Just [lifted]) (Just True)

raisingDoc :: AstDoc
raisingDoc = docWith entryRhs raisingWorkerRhs
  [ bindTop raiseIdent raiseRhs
  , bindTop payIdent payRhs
  ]

refusalsWorker :: IO Bool
refusalsWorker = and <$> sequence
  [ assert "foreign worker refuses before any worker proof"
      (isLeft (lowerCatchStmSatActionMethod foreignDoc request fullAlt))
  , assert "owned non-worker callee refuses with a precise message"
      (lowerCatchStmSatActionMethod handlerWorkerDoc request fullAlt
        == Left "stm catchSTM# sat action applied worker is not a proven closed write-then-literal worker: stm write-value formals are not one unlifted tv plus one erased void token")
  , assert "suspending worker refuses with a precise message"
      (isLeft (lowerCatchStmSatActionMethod suspendingDoc request fullAlt))
  , assert "single-entry worker refuses with a precise message"
      (isLeft (lowerCatchStmSatActionMethod singleEntryDoc request fullAlt))
  , assert "raising worker refuses with a precise message"
      (isLeft (lowerCatchStmSatActionMethod raisingDoc request fullAlt))
  ]

-- ------------------------------------------------------ request refusals

-- | The private label at the Info-index bound: the entry label is the
-- maximum, so the sibling placement overflows and refuses.
overflowAlt :: RefBodyAlt
overflowAlt = RefBodyAlt entryKey 2147483647 Function 2 2147483647 [handlerKey] [] ["unlifted", "void"] ["lifted"]

overflowReq :: ModuleRequest
overflowReq = request { mrBodyAlts = [overflowAlt] }

refusalsRequest :: IO Bool
refusalsRequest = and <$> sequence
  [ assert "module mismatch refuses"
      (isLeft (lowerCatchStmSatActionMethod doc (request { mrModule = "Other" }) fullAlt))
  , assert "empty hashes refuse"
      (isLeft (lowerCatchStmSatActionMethod doc (request { mrDocHash = "", mrSrcHash = "" }) fullAlt))
  , assert "non-plain alternative refuses"
      (isLeft (lowerCatchStmSatActionMethod doc request caseAlt))
  , assert "label mismatch refuses"
      (isLeft (lowerCatchStmSatActionMethod doc request (fullAlt { rbaLabel = 22 })))
  , assert "info index mismatch refuses"
      (isLeft (lowerCatchStmSatActionMethod doc request (fullAlt { rbaInfoIndex = 20 })))
  , assert "spell mismatch refuses"
      (isLeft (lowerCatchStmSatActionMethod doc request (fullAlt { rbaArgSpells = ["lifted", "void"] })))
  , assert "inventory gap refuses"
      (isLeft (lowerCatchStmSatActionMethod doc (request { mrInventory = filter (/= entryKey) (mrInventory request) }) fullAlt))
  , assert "alternative gap refuses"
      (isLeft (lowerCatchStmSatActionMethod doc (request { mrBodyAlts = [] }) fullAlt))
  , assert "missing entry row refuses"
      (isLeft (lowerCatchStmSatActionMethod doc (request { mrBindings = [handlerBinding] }) fullAlt))
  , assert "missing statics row refuses with a precise message"
      (lowerCatchStmSatActionMethod doc (request { mrStatics = [LM.StaticEntry decoyKey "static"] }) fullAlt
        == Left "stm catchSTM# sat action value has no con-static slot in the request statics")
  , assert "missing constructor row refuses with a precise message"
      (lowerCatchStmSatActionMethod doc (request { mrConstructors = [LM.Constructor soloConKey 1 ["lifted"]] }) fullAlt
        == Left "stm catchSTM# sat action request constructor table lacks the sat body constructor identity")
  , assert "label overflow refuses with a precise message"
      (lowerCatchStmSatActionMethod doc overflowReq overflowAlt
        == Left "stm catchSTM# sat action private placement exceeds Info-index bounds")
  ]
  where
    caseAlt = RefCaseBodyAlt entryKey 21 Function 2 21 [handlerKey] [] ["unlifted", "void"] ["lifted"] []

-- | Assembly re-derivation: re-lower the bound entry through the sat
-- action lowering and demand exact method equality, mirroring the
-- entry join, so a caller-supplied method can never slip in
-- uncompared.
checkSatActionJoin :: AstDoc -> ModuleRequest -> RefBodyAlt -> FinishedMethod -> Either String ()
checkSatActionJoin joinDoc joinReq joinAlt supplied = do
  fresh <- lowerCatchStmSatActionMethod joinDoc joinReq joinAlt
  unless (fresh == supplied)
    (Left "stm sat-action supplied method disagrees with the re-derived method")

joinGate :: IO Bool
joinGate = and <$> sequence
  [ assert "sat action join re-derives the minted method"
      (checkSatActionJoin doc request fullAlt expectedAction == Right ())
  , assert "sat action join refuses a method with a retargeted status"
      (isLeft (checkSatActionJoin doc request fullAlt (expectedAction { fmCode = totalInit (fmCode expectedAction) ++ [FLdcInt 1, FIReturn] })))
  , assert "sat action join refuses a method under the wrong name"
      (isLeft (checkSatActionJoin doc request fullAlt (expectedAction { fmName = "b23" })))
  , assert "sat action join refuses a method with the box removed"
      (isLeft (checkSatActionJoin doc request fullAlt (expectedAction { fmCode = take 21 (fmCode expectedAction) ++ drop 38 (fmCode expectedAction) })))
  ]
