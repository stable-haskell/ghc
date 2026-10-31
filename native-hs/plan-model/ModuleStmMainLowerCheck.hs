-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the STM Main-document lowering: every Main
-- binding classified, every wrapper callee resolution pinned, the three
-- implemented tails (@main@ R1, @main6@ R4+Pap, @:Main.main@ R1)
-- minted as their exact methods through the existing REF\/import lane,
-- every fail-closed lane pinned to its exact owed message, the
-- no-primop proof, and the join re-derivation gate.
--
-- Source-only: every document below is synthetic and built in code
-- (unit @main@, module @Main@); no fixture files, no JVM execution.
-- Field values copy the production @Main@ capture (@-O1@, doc SHA
-- @00f3bcc630685bbb3d42604c818f23c47781f44d617afa0de25c290b2f248@):
-- binder representations, @dont-care@ cost centres, @reentrant@
-- updates, erased @void@ formals at ord 0\/1, the global @void#@
-- token, @int@\/@lifted@ result representations and the absent
-- @dead_end@ on application entries. Items small enough to copy
-- exactly (@$wrunSuccess@, @runSuccess@, @main@, @main6@, @:Main.main@,
-- @$trModule3@, @main5@) are driven field-for-field from the capture;
-- the large continuation bodies (@runSuccess1@, @$wmain@, @main1@)
-- keep the exact discriminating spine the classifier reads (headers,
-- formal lists, scrutinee shapes, result representations) while
-- uninspected rebox\/print sub-bodies stand reduced, exactly as the
-- established sibling checks reduce uninspected operand bodies. The
-- positives pin recognition facts, callee identities, the exact
-- emitted op lists and the join re-derivation; the refusal tables pin
-- the first deviation of every non-member shape.
--
-- Protected fixtures tests\/primops\/fixtures\/catch-stm (expected70B
-- outputs: success 707 bytes, handler-discards 4200, handler-writes
-- 4207, retry-bypass 11) are read-only references here and are never
-- modified: the four @$wrun*@ wrappers name exactly those four
-- scenarios through their @$wentry*@ callees.
module Main (main) where

import Control.Monad (unless)
import System.IO (hPutStrLn, stderr)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (Function)
  , MethodInfo (..)
  )
import Jstg.Ast
  ( AstAlt (AstAlt)
  , AstAltCon (DataAlt)
  , AstAltType (MultiAlt)
  , AstArg (AstVar)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstDoc (..)
  , AstExpr (..)
  , AstExternal (AstExternal)
  , AstIdent (..)
  , AstItem (..)
  , AstOperation (PrimOp)
  , AstRep (AstRep)
  , AstRhs (..)
  , Entity (..)
  )
import ModuleRefTailLower
  ( RefContext (..)
  , RefInfoDecl (..)
  , lowerRefTailMethod
  )
import ModuleStmMainLower

main :: IO ()
main = do
  ok <- and <$> sequence
    [ positiveWRun
    , positiveMainTail
    , positiveMain6Import
    , positiveColonMain
    , positiveRunFamily
    , positiveDriverUnit
    , positiveConString
    , noPrimopProof
    , joins
    ]
  unless ok (hPutStrLn stderr "ModuleStmMainLowerCheck: FAILED" >> ioError (userError "stm-main-lower checks failed"))
  putStrLn "ModuleStmMainLowerCheck: focused checks passed"

assert :: String -> Bool -> IO Bool
assert label condition = do
  unless condition (hPutStrLn stderr ("FAIL " ++ label))
  pure condition

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

lifted :: AstRep
lifted = AstRep "lifted"

intRep :: AstRep
intRep = AstRep "int"

addrRep :: AstRep
addrRep = AstRep "addr"

docHash :: String
docHash = replicate 64 'a'

srcHash :: String
srcHash = replicate 64 'b'

owner :: String
owner = "hs/main/Main"

voidPrim :: AstIdent
voidPrim = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

void0Ident :: AstIdent
void0Ident = AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)

void1Ident :: AstIdent
void1Ident = AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 1)

void0 :: AstBinder
void0 = AstBinder void0Ident [] Nothing

void1 :: AstBinder
void1 = AstBinder void1Ident [] Nothing

topMain :: String -> AstIdent
topMain name = AstIdent BindingEntity (Just "main") (Just "Main") "v" name Nothing Nothing

topKey :: String -> LM.Identity
topKey name = LM.Identity "binding" "main" "Main" name "v" Nothing Nothing

stubIdent :: AstIdent
stubIdent = AstIdent BindingEntity Nothing Nothing "v" "stub" Nothing (Just 7)

ghostIdent :: AstIdent
ghostIdent = AstIdent BindingEntity (Just "main") (Just "Main") "v" "ghost" Nothing Nothing

ghostKey :: LM.Identity
ghostKey = LM.Identity "binding" "main" "Main" "ghost" "v" Nothing Nothing

otherKey :: LM.Identity
otherKey = LM.Identity "binding" "main" "Other" "other" "v" Nothing Nothing

-- ------------------------------------------------- $wrunSuccess lane

-- | Field-for-field from the capture: two erased formals (ord 0 and
-- ord 1), direct saturated application of @$wentrySuccess@ to @void#@,
-- @int@ result, no dead-end marker.
wrunSuccessIdent :: AstIdent
wrunSuccessIdent = topMain "$wrunSuccess"

wrunSuccessKey :: LM.Identity
wrunSuccessKey = topKey "$wrunSuccess"

entrySuccessIdent :: AstIdent
entrySuccessIdent = AstIdent BindingEntity (Just "main") (Just "CatchStmEntry") "v" "$wentrySuccess" Nothing Nothing

entrySuccessKey :: LM.Identity
entrySuccessKey = LM.Identity "binding" "main" "CatchStmEntry" "$wentrySuccess" "v" Nothing Nothing

wrunRhs :: AstRhs
wrunRhs = AstClosure "reentrant" "dont-care" [] [void0, void1]
  (AstApp entrySuccessIdent [AstVar voidPrim]) (Just [intRep]) Nothing

wrunItem :: AstItem
wrunItem = AstBindGroup False [AstBind (AstBinder wrunSuccessIdent [lifted] (Just True)) wrunRhs]

wrunExternal :: AstExternal
wrunExternal = AstExternal entrySuccessIdent 1 "function" "other" (Just [lifted]) Nothing

docWrun :: AstDoc
docWrun = AstDoc "2.2-draft" "main" "Main" [] [wrunItem] [] [] [wrunExternal]

wrunDecl :: RefInfoDecl
wrunDecl = RefInfoDecl wrunSuccessKey Function 2 21 "b21"

ctxWrun :: RefContext
ctxWrun = RefContext [entrySuccessKey] [] [] [wrunDecl]
  [LM.Import entrySuccessKey 1 ["void"] (Just ["int"])] [(entrySuccessKey, 0)]

positiveWRun :: IO Bool
positiveWRun = and <$> sequence
  [ assert "wrun wrapper classifies to its helper callee"
      (classifyMainBinding docWrun wrunSuccessKey == Right (KindWRunImport entrySuccessKey))
  , assert "wrun wrapper selects the import-wrapper shape"
      (mainWRunImportShape docWrun wrunSuccessKey)
  , assert "wrun wrapper is not a tail"
      (not (mainTailShape docWrun wrunSuccessKey))
  , assert "wrun wrapper callee resolves to the declared imported entry"
      (mainWRunCallee docWrun wrunSuccessKey == Right entrySuccessKey)
  , assert "wrun wrapper resolves through the source item"
      (mainBindingItem docWrun wrunSuccessKey == Just wrunItem)
  , assert "wrun lowering fails closed with the exact owed message"
      (lowerMainBindingMethod ctxWrun docHash srcHash docWrun wrunItem
        == Left (owedWRunFormalsMessage wrunSuccessKey entrySuccessKey))
  , assert "existing REF/import lane corroborates the owed pin"
      (lowerRefTailMethod ctxWrun docHash srcHash docWrun wrunItem
        == Left "ref tail closure formals are not VOID-only")
  , assert "tail-only entry point declines the wrapper"
      (isLeft (lowerMainTailMethod ctxWrun docHash srcHash docWrun wrunItem))
  , assert "wrun document carries no primop site"
      (mainDocumentHasNoPrimops docWrun && mainPrimopOffenders docWrun == [])
  , assert "callee resolution refuses a non-wrapper"
      (mainWRunCallee docWrun ghostKey
        == Left "stm-main entry is missing from the source document")
  ]

-- ------------------------------------------------------------ main R1

-- | Field-for-field from the capture: single erased formal, direct
-- saturated application of the owned @main1@ to @void#@, lifted
-- result, no dead-end marker. The @main1@ stub below is synthetic
-- (headers only): the R1 lane reads the callee formals, never the
-- callee body, and the capture's @main1@ body is covered separately
-- by the unit-continuation case.
mainIdent :: AstIdent
mainIdent = topMain "main"

mainKey :: LM.Identity
mainKey = topKey "main"

main1Ident :: AstIdent
main1Ident = topMain "main1"

main1Key :: LM.Identity
main1Key = topKey "main1"

mainRhs :: AstRhs
mainRhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstApp main1Ident [AstVar voidPrim]) (Just [lifted]) Nothing

mainItem :: AstItem
mainItem = AstBindGroup False [AstBind (AstBinder mainIdent [lifted] (Just True)) mainRhs]

main1StubRhs :: AstRhs
main1StubRhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstApp stubIdent [AstVar voidPrim]) (Just [lifted]) Nothing

main1StubItem :: AstItem
main1StubItem = AstBindGroup False [AstBind (AstBinder main1Ident [lifted] (Just True)) main1StubRhs]

main6Ident :: AstIdent
main6Ident = topMain "main6"

main6Key :: LM.Identity
main6Key = topKey "main6"

main6StubRhs :: AstRhs
main6StubRhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstApp stubIdent [AstVar voidPrim]) (Just [lifted]) Nothing

main6StubItem :: AstItem
main6StubItem = AstBindGroup False [AstBind (AstBinder main6Ident [lifted] (Just True)) main6StubRhs]

colonIdent :: AstIdent
colonIdent = AstIdent BindingEntity (Just "main") (Just ":Main") "v" "main" Nothing Nothing

colonKey :: LM.Identity
colonKey = LM.Identity "binding" "main" ":Main" "main" "v" Nothing Nothing

colonRhs :: AstRhs
colonRhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstApp main6Ident [AstVar voidPrim]) (Just [lifted]) Nothing

colonItem :: AstItem
colonItem = AstBindGroup False [AstBind (AstBinder colonIdent [lifted] (Just True)) colonRhs]

docMain :: AstDoc
docMain = AstDoc "2.2-draft" "main" "Main" []
  [mainItem, main1StubItem, main6StubItem, colonItem] [] [] []

mainDecl :: RefInfoDecl
mainDecl = RefInfoDecl mainKey Function 1 11 "b11"

main1Decl :: RefInfoDecl
main1Decl = RefInfoDecl main1Key Function 1 12 "b12"

main6Decl :: RefInfoDecl
main6Decl = RefInfoDecl main6Key Function 1 13 "b13"

colonDecl :: RefInfoDecl
colonDecl = RefInfoDecl colonKey Function 1 14 "b14"

ctxMain :: RefContext
ctxMain = RefContext [] [] [] [mainDecl, main1Decl, main6Decl, colonDecl] [] []

expectedMainCode :: [FinishedOp]
expectedMainCode =
  [ FLabel "e"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 12
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedMain :: FinishedMethod
expectedMain = FinishedMethod mainKey owner "b11" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 11 Function "e" 1 0 0 0 0 False] expectedMainCode

positiveMainTail :: IO Bool
positiveMainTail = do
  shapeOk <- assert "main classifies to its owned tail callee"
    (classifyMainBinding docMain mainKey == Right (KindMainTail main1Key))
  tailOk <- and <$> sequence
    [ assert "main selects the tail shape" (mainTailShape docMain mainKey)
    , assert "main does not select the import-wrapper shape"
        (not (mainWRunImportShape docMain mainKey))
    ]
  case lowerMainBindingMethod ctxMain docHash srcHash docMain mainItem of
    Left err -> assert ("main lowering refused: " ++ err) False
    Right method -> and <$> sequence
      [ assert "main emits the exact expected method field-for-field" (method == expectedMain)
      , assert "main owner follows the source module" (fmOwner method == owner)
      , assert "main entry info counts the erased void formal" (fmInfos method == [MethodInfo 11 Function "e" 1 0 0 0 0 False])
      , assert "main declared arity counts the erased void formal" (map miFormalArity (fmInfos method) == [1])
      , assert "main dispatches through the owned infos window"
          (FGetField owner "infos" "[Lghcjvm/rts/Info;" `elem` fmCode method)
      , assert "main never touches the imports window"
          (not (any isImportsLoad (fmCode method)))
      , assert "main pushes no frame carrier"
          (not (any isPush (fmCode method)))
      , assert "main returns CONTINUE 0"
          (drop (length (fmCode method) - 2) (fmCode method) == [FLdcInt 0, FIReturn])
      , assert "main join re-derives the minted method"
          (checkStmMainJoin ctxMain docHash srcHash docMain mainItem method == Right ())
      , assert "tail-only entry point agrees with the full dispatch"
          (lowerMainTailMethod ctxMain docHash srcHash docMain mainItem == Right expectedMain)
      , pure shapeOk
      , pure tailOk
      ]
  where
    isImportsLoad (FGetField _ "imports" _) = True
    isImportsLoad _ = False
    isPush (FInvokeStatic _ name _) = name == "push"
    isPush _ = False

-- ----------------------------------------------------------- main6 R4

-- | Field-for-field from the capture: single erased formal, direct
-- saturated application of the imported @runMainIO1@ to the owned
-- @main1@ plus @void#@, lifted result, no dead-end marker.
topHandlerIdent :: AstIdent
topHandlerIdent = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.TopHandler") "v" "runMainIO1" Nothing Nothing

topHandlerKey :: LM.Identity
topHandlerKey = LM.Identity "binding" "ghc-internal" "GHC.Internal.TopHandler" "runMainIO1" "v" Nothing Nothing

main6Rhs :: AstRhs
main6Rhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstApp topHandlerIdent [AstVar main1Ident, AstVar voidPrim]) (Just [lifted]) Nothing

main6Item :: AstItem
main6Item = AstBindGroup False [AstBind (AstBinder main6Ident [lifted] (Just True)) main6Rhs]

docMain6 :: AstDoc
docMain6 = AstDoc "2.2-draft" "main" "Main" [] [main6Item, main1StubItem] [] []
  [AstExternal topHandlerIdent 2 "function" "other" (Just [lifted]) Nothing]

ctxMain6 :: RefContext
ctxMain6 = RefContext [topHandlerKey] [] [] [main6Decl, main1Decl]
  [LM.Import topHandlerKey 2 ["lifted", "void"] (Just ["lifted"])] [(topHandlerKey, 0)]

expectedMain6Code :: [FinishedOp]
expectedMain6Code =
  [ FLabel "e"
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 12
  , FArrayLoad
  , FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"
  , FArrayStore
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "imports" "[Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedMain6 :: FinishedMethod
expectedMain6 = FinishedMethod main6Key owner "b13" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 13 Function "e" 1 0 0 0 0 False] expectedMain6Code

positiveMain6Import :: IO Bool
positiveMain6Import = do
  shapeOk <- assert "main6 classifies to its import callee and operand"
    (classifyMainBinding docMain6 main6Key == Right (KindMain6Import topHandlerKey main1Key))
  tailOk <- and <$> sequence
    [ assert "main6 selects the tail shape" (mainTailShape docMain6 main6Key)
    , assert "main6 is not an import wrapper" (not (mainWRunImportShape docMain6 main6Key))
    , assert "callee resolution refuses the import tail"
        (mainWRunCallee docMain6 main6Key
          == Left "stm-main entry is not a $wrun import wrapper: main6")
    ]
  case lowerMainBindingMethod ctxMain6 docHash srcHash docMain6 main6Item of
    Left err -> assert ("main6 lowering refused: " ++ err) False
    Right method -> and <$> sequence
      [ assert "main6 emits the exact expected method field-for-field" (method == expectedMain6)
      , assert "main6 banks the owned operand through Pap.ofFunction"
          (FInvokeStatic "ghcjvm.rts.Pap" "ofFunction" "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;" `elem` fmCode method)
      , assert "main6 reads exactly one reference bank slot"
          (length [() | FGetField "ghcjvm.rts.Fiber" "r" _ <- fmCode method] == 1)
      , assert "main6 dispatches through the imports window at position 0"
          (FGetField owner "imports" "[Lghcjvm/rts/Info;" `elem` fmCode method)
      , assert "main6 pushes no frame carrier"
          (not (any isPush (fmCode method)))
      , assert "main6 join re-derives the minted method"
          (checkStmMainJoin ctxMain6 docHash srcHash docMain6 main6Item method == Right ())
      , pure shapeOk
      , pure tailOk
      ]
  where
    isPush (FInvokeStatic _ name _) = name == "push"
    isPush _ = False

-- ------------------------------------------------------- :Main.main R1

expectedColonCode :: [FinishedOp]
expectedColonCode =
  [ FLabel "e"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 13
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedColon :: FinishedMethod
expectedColon = FinishedMethod colonKey owner "b14" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 14 Function "e" 1 0 0 0 0 False] expectedColonCode

positiveColonMain :: IO Bool
positiveColonMain = and <$> sequence
  [ assert ":Main.main classifies to its owned tail callee"
      (classifyMainBinding docMain colonKey == Right (KindMainTail main6Key))
  , assert ":Main.main selects the tail shape" (mainTailShape docMain colonKey)
  , assert ":Main.main emits the exact expected method field-for-field"
      (lowerMainBindingMethod ctxMain docHash srcHash docMain colonItem == Right expectedColon)
  , assert ":Main.main join re-derives the minted method"
      (checkStmMainJoin ctxMain docHash srcHash docMain colonItem expectedColon == Right ())
  ]

-- ------------------------------------------------- run forward family

-- | @runSuccess@ field-for-field from the capture: lifted formal plus
-- erased void, direct application forwarding both to the owned
-- @runSuccess1@, lifted result.
runSuccessIdent :: AstIdent
runSuccessIdent = topMain "runSuccess"

runSuccessKey :: LM.Identity
runSuccessKey = topKey "runSuccess"

runSuccess1Ident :: AstIdent
runSuccess1Ident = topMain "runSuccess1"

runSuccess1Key :: LM.Identity
runSuccess1Key = topKey "runSuccess1"

etaIdent :: AstIdent
etaIdent = AstIdent BindingEntity Nothing Nothing "v" "eta" Nothing (Just 0)

etaBinder :: AstBinder
etaBinder = AstBinder etaIdent [lifted] Nothing

runSuccessRhs :: AstRhs
runSuccessRhs = AstClosure "reentrant" "dont-care" [] [etaBinder, void0]
  (AstApp runSuccess1Ident [AstVar etaIdent, AstVar voidPrim]) (Just [lifted]) Nothing

runSuccessItem :: AstItem
runSuccessItem = AstBindGroup False [AstBind (AstBinder runSuccessIdent [lifted] (Just True)) runSuccessRhs]

-- | @runSuccess1@ keeps the exact discriminating spine of the capture
-- (lifted formal plus erased void; outer case scrutinizing the formal
-- with an @I#@ alternative; inner case scrutinizing the @$wrunSuccess@
-- application with an @MkSolo#@ alternative; lifted result) while the
-- uninspected @I#@\/@MkSolo#@ rebox sat-let stands reduced to an
-- application stub, exactly as sibling checks reduce uninspected
-- operand bodies.
dsIdent :: AstIdent
dsIdent = AstIdent BindingEntity Nothing Nothing "v" "ds" Nothing (Just 0)

dsBinder :: AstBinder
dsBinder = AstBinder dsIdent [lifted] Nothing

wildIdent :: AstIdent
wildIdent = AstIdent BindingEntity Nothing Nothing "v" "wild" Nothing (Just 0)

wild1Ident :: AstIdent
wild1Ident = AstIdent BindingEntity Nothing Nothing "v" "wild1" Nothing (Just 0)

wwIdent :: AstIdent
wwIdent = AstIdent BindingEntity Nothing Nothing "v" "ww" Nothing (Just 0)

ww2Ident :: AstIdent
ww2Ident = AstIdent BindingEntity Nothing Nothing "v" "ww2" Nothing (Just 0)

iCon :: AstIdent
iCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing

mkSoloCon :: AstIdent
mkSoloCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

unitHashVar :: AstIdent
unitHashVar = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "v" "(##)" Nothing Nothing

runSuccess1Rhs :: AstRhs
runSuccess1Rhs = AstClosure "reentrant" "dont-care" [] [dsBinder, void0]
  (AstCase (AstApp dsIdent []) (AstBinder wildIdent [lifted] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt iCon) [AstBinder wwIdent [intRep] Nothing]
      (AstCase (AstApp wrunSuccessIdent [AstVar voidPrim, AstVar unitHashVar])
        (AstBinder wild1Ident [intRep] Nothing) (MultiAlt 0)
        [AstAlt (DataAlt mkSoloCon) [AstBinder ww2Ident [intRep] Nothing]
          (AstApp stubIdent [])])])
  (Just [lifted]) Nothing

runSuccess1Item :: AstItem
runSuccess1Item = AstBindGroup False [AstBind (AstBinder runSuccess1Ident [lifted] (Just True)) runSuccess1Rhs]

docRun :: AstDoc
docRun = AstDoc "2.2-draft" "main" "Main" [] [runSuccessItem, runSuccess1Item] [] [] []

positiveRunFamily :: IO Bool
positiveRunFamily = and <$> sequence
  [ assert "runSuccess forwards to its continuation"
      (classifyMainBinding docRun runSuccessKey == Right (KindRunForward runSuccess1Key))
  , assert "runSuccess1 scrutinizes its wrapper"
      (classifyMainBinding docRun runSuccess1Key == Right (KindRunContinuation wrunSuccessKey))
  , assert "runSuccess lowering fails closed with the exact owed message"
      (lowerMainBindingMethod ctxMain docHash srcHash docRun runSuccessItem
        == Left (owedRunForwardMessage runSuccessKey runSuccess1Key))
  , assert "runSuccess1 lowering fails closed with the exact owed message"
      (lowerMainBindingMethod ctxMain docHash srcHash docRun runSuccess1Item
        == Left (owedRunContinuationMessage runSuccess1Key wrunSuccessKey))
  , assert "neither forward selects a tail or wrapper shape"
      (not (mainTailShape docRun runSuccessKey)
        && not (mainWRunImportShape docRun runSuccessKey)
        && not (mainTailShape docRun runSuccess1Key)
        && not (mainWRunImportShape docRun runSuccess1Key))
  ]

-- --------------------------------------------- driver and unit cases

-- | @$wmain@ keeps the exact discriminating spine of the capture
-- (single erased formal, case body over an @$wrun*@ application, empty
-- result representations): the capture nests four such int-case levels
-- plus the @hPutStr2@\/@itos@\/@unpackAppendCString#@ print
-- applications, which need no representation here since the driver
-- gate reads only this spine.
wmainIdent :: AstIdent
wmainIdent = topMain "$wmain"

wmainKey :: LM.Identity
wmainKey = topKey "$wmain"

wmainRhs :: AstRhs
wmainRhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstCase (AstApp wrunSuccessIdent [AstVar voidPrim, AstVar unitHashVar])
    (AstBinder wild1Ident [intRep] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt mkSoloCon) [AstBinder ww2Ident [intRep] Nothing]
      (AstApp stubIdent [])])
  (Just []) Nothing

wmainItem :: AstItem
wmainItem = AstBindGroup False [AstBind (AstBinder wmainIdent [lifted] (Just True)) wmainRhs]

docDriver :: AstDoc
docDriver = AstDoc "2.2-draft" "main" "Main" [] [wmainItem] [] [] []

-- | @main1@ keeps the exact discriminating spine of the capture
-- (single erased formal, unit case over the @$wmain@ application with
-- a single @(##)@ alternative, lifted result): the capture's
-- alternative rebuilds @MkSolo#@ of @()@, an uninspected con
-- application reduced to a stub here.
unitHashCon :: AstIdent
unitHashCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing

main1Rhs :: AstRhs
main1Rhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstCase (AstApp wmainIdent [AstVar voidPrim])
    (AstBinder wwIdent [] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt unitHashCon) [] (AstApp stubIdent [])])
  (Just [lifted]) Nothing

main1Item :: AstItem
main1Item = AstBindGroup False [AstBind (AstBinder main1Ident [lifted] (Just True)) main1Rhs]

docUnit :: AstDoc
docUnit = AstDoc "2.2-draft" "main" "Main" [] [main1Item] [] [] []

positiveDriverUnit :: IO Bool
positiveDriverUnit = and <$> sequence
  [ assert "$wmain classifies as the sequencing driver"
      (classifyMainBinding docDriver wmainKey == Right KindWMainDriver)
  , assert "$wmain lowering fails closed with the exact owed message"
      (lowerMainBindingMethod ctxMain docHash srcHash docDriver wmainItem
        == Left (owedWMainMessage wmainKey))
  , assert "main1 classifies as the unit continuation"
      (classifyMainBinding docUnit main1Key == Right KindMain1Unit)
  , assert "main1 lowering fails closed with the exact owed message"
      (lowerMainBindingMethod ctxMain docHash srcHash docUnit main1Item
        == Left (owedMain1Message main1Key))
  ]

-- ---------------------------------------------- con static + string

-- | @$trModule3@ field-for-field from the capture: @TrNameS@ con
-- static over the @$trModule4@ static. Con arguments are uninspected,
-- so the target needs no document entry.
trModule3Ident :: AstIdent
trModule3Ident = topMain "$trModule3"

trModule3Key :: LM.Identity
trModule3Key = topKey "$trModule3"

trNameSIdent :: AstIdent
trNameSIdent = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "TrNameS" Nothing Nothing

trModule3Rhs :: AstRhs
trModule3Rhs = AstConRhs "dont-care" trNameSIdent [AstVar (topMain "$trModule4")] Nothing

trModule3Item :: AstItem
trModule3Item = AstBindGroup False [AstBind (AstBinder trModule3Ident [lifted] (Just True)) trModule3Rhs]

-- | @main5@ with the exact capture bytes (@success @).
main5Ident :: AstIdent
main5Ident = topMain "main5"

main5Key :: LM.Identity
main5Key = topKey "main5"

main5Item :: AstItem
main5Item = AstString (AstBinder main5Ident [addrRep] (Just True)) "7375636365737320"

docCon :: AstDoc
docCon = AstDoc "2.2-draft" "main" "Main" [] [trModule3Item, main5Item] [] [] []

positiveConString :: IO Bool
positiveConString = and <$> sequence
  [ assert "$trModule3 classifies as a TrNameS static"
      (classifyMainBinding docCon trModule3Key == Right KindTrNameCon)
  , assert "$trModule3 lowering fails closed with the exact owed message"
      (lowerMainBindingMethod ctxMain docHash srcHash docCon trModule3Item
        == Left (owedConStaticMessage trModule3Key))
  , assert "main5 classifies as a string static"
      (classifyMainBinding docCon main5Key == Right KindStringStatic)
  , assert "main5 lowering reports the exact facts-only message"
      (lowerMainBindingMethod ctxMain docHash srcHash docCon main5Item
        == Left (owedStringStaticMessage main5Key))
  , assert "tail-only entry point declines con and string items"
      (isLeft (lowerMainTailMethod ctxMain docHash srcHash docCon trModule3Item)
        && isLeft (lowerMainTailMethod ctxMain docHash srcHash docCon main5Item))
  ]

-- --------------------------------------- no-primop proof + refusals

-- | A @main@-shaped closure whose body carries a primop site: the only
-- way 'mainPrimopOffenders' can fire on this family.
badRhs :: AstRhs
badRhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstOp (PrimOp "catchSTM#") [AstVar main1Ident, AstVar main1Ident, AstVar voidPrim] [lifted] Nothing)
  (Just [lifted]) Nothing

badItem :: AstItem
badItem = AstBindGroup False [AstBind (AstBinder mainIdent [lifted] (Just True)) badRhs]

badDoc :: AstDoc
badDoc = AstDoc "2.2-draft" "main" "Main" [] [badItem, main1StubItem] [] [] []

updatableItem :: AstItem
updatableItem = AstBindGroup False
  [AstBind (AstBinder mainIdent [lifted] (Just True))
    (AstClosure "updatable" "dont-care" [] [void0]
      (AstApp main1Ident [AstVar voidPrim]) (Just [lifted]) Nothing)]

noPrimopProof :: IO Bool
noPrimopProof = and <$> sequence
  [ assert "every synthetic Main document carries no primop site"
      (all mainDocumentHasNoPrimops [docWrun, docMain, docMain6, docRun, docDriver, docUnit, docCon])
  , assert "offender list is empty on every synthetic document"
      (all (== []) (map mainPrimopOffenders [docWrun, docMain, docMain6, docRun, docDriver, docUnit, docCon]))
  , assert "an injected primop site names its binding"
      (mainPrimopOffenders badDoc == ["main"])
  , assert "an injected primop site fails the admission proof"
      (not (mainDocumentHasNoPrimops badDoc))
  , assert "missing entry refuses"
      (classifyMainBinding docMain ghostKey
        == Left "stm-main entry is missing from the source document")
  , assert "foreign-module identity refuses"
      (classifyMainBinding docMain otherKey
        == Left "stm-main entry identity is outside the source module inventory")
  , assert "recursive group refuses"
      (classifyMainBinding (docMain { astItems = [upRecItem] }) mainKey
        == Left "stm-main source entry belongs to a recursive binding group")
  , assert "duplicate entry refuses"
      (isLeft (classifyMainBinding (docMain { astItems = astItems docMain ++ [mainItem] }) mainKey))
  , assert "non-reentrant closure refuses"
      (classifyMainBinding (docMain { astItems = [updatableItem, main1StubItem] }) mainKey
        == Left "stm-main entry is not a reentrant closure")
  , assert "wrong result reps refuse the family"
      (classifyMainBinding (docMain { astItems = [intResultItem, main1StubItem] }) mainKey
        == Left "stm-main entry body matches no Main family")
  ]
  where
    upRecItem = AstBindGroup True [AstBind (AstBinder mainIdent [lifted] (Just True)) mainRhs]
    intResultItem = AstBindGroup False
      [AstBind (AstBinder mainIdent [lifted] (Just True))
        (AstClosure "reentrant" "dont-care" [] [void0]
          (AstApp main1Ident [AstVar voidPrim]) (Just [intRep]) Nothing)]

-- ------------------------------------------------------------ joins

ghostItem :: AstItem
ghostItem = AstBindGroup False [AstBind (AstBinder ghostIdent [lifted] (Just True)) mainRhs]

joins :: IO Bool
joins = and <$> sequence
  [ assert "join re-derives the main tail"
      (checkStmMainJoin ctxMain docHash srcHash docMain mainItem expectedMain == Right ())
  , assert "join refuses a tampered method"
      (checkStmMainJoin ctxMain docHash srcHash docMain mainItem tampered
        == Left "stm-main supplied method disagrees with the re-derived method")
  , assert "join refuses a method for an owed wrapper"
      (checkStmMainJoin ctxWrun docHash srcHash docWrun wrunItem expectedMain
        == Left "stm-main supplied alternative matches no implemented main lowering")
  , assert "join refuses a foreign-owner method"
      (checkStmMainJoin ctxMain docHash srcHash docMain mainItem
        (expectedMain { fmOwner = "hs/main/Other" })
        == Left "stm-main supplied method disagrees with the re-derived method")
  , assert "join refuses an item missing from the document"
      (checkStmMainJoin ctxMain docHash srcHash docMain ghostItem expectedMain
        == Left "stm-main supplied alternative matches no implemented main lowering")
  ]
  where
    tampered = expectedMain { fmCode = init (fmCode expectedMain) ++ [FLdcInt 1, FIReturn] }
