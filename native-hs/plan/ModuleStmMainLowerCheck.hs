-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the STM Main-document lowering: every Main
-- binding classified, every wrapper callee resolution pinned (through
-- the declared import contract: a renamed-helper case proves no
-- fixture-module spelling selects the lane), the four @$wrun*@
-- import wrappers minted as exact imported-tail methods (two erased
-- VOID formals, @int@ result), the four @run*@ forwards minted as
-- exact owned-tail methods, the four @run*1@ continuations proved
-- through the source-derived two-level spine (entry plus two resume
-- methods for proven direct tails; entry plus two resumes with the
-- @Con$W1@ allocation and @Abi.RETURN@ for the capture's sat-let
-- rebox tail through the validated source-bound constructor table;
-- the exact owed message for arithmetic\/non-@I#@ combinations), the
-- sequencing driver minted as the exact entry-plus-resumes chain over
-- its worker nest (saved @Fiber.w@ lanes plus explicit Haskell frame
-- word slots with truthful @savedW@ metadata across every entered
-- call -- a discriminating clobbering-callee case pins the frame
-- shape and refuses the banks-only predecessor; a worker-refs pin
-- certifies the proven levels are exactly the source-derived @$wrun*@
-- inventory the driver binding row must carry; positional reload
-- and direct final dispatch, or the lazy captured-closure print
-- finale (per-level outer\/inner @Thunk@ bodies plus the @hPutStr2@
-- resumes and the @Abi.RETURN@ end -- a discriminating
-- ignored-lazy-tail case pins the lazy emission and refuses the
-- strict-entering variant; the exact owed message for combinations
-- outside both tail shapes), the unit continuation
-- minted as entry plus resume (direct tail, or the nullary @Con$C0@
-- rebuild through the constructor table), the three implemented
-- tails (@main@ R1, @main6@ R4+Pap, @:Main.main@ R1) minted as their
-- exact methods through the existing REF\/import lane, every
-- fail-closed lane pinned to its exact owed message, the no-primop
-- proof, and the join re-derivation gate.
--
-- Source-only: every document below is synthetic and built in code
-- (unit @main@, module @Main@); no fixture files, no JVM execution.
-- Field values copy the production @Main@ capture (@-O1@, doc SHA
-- @00f3bcc630685bbb3d42604c818f23c47781f44d617afa0de25c290b2f248@):
-- binder representations, @dont-care@ cost centres, @reentrant@
-- updates, erased @void@ formals at ord 0\/1, the global @void#@
-- token, the declared-erased @(##)@ second worker actual, @int@\/
-- @lifted@ result representations and the absent @dead_end@ on
-- application entries. Items small enough to copy exactly
-- (@$wrunSuccess@, @runSuccess@, @main@, @main6@, @:Main.main@,
-- @$trModule3@, @main5@) are driven field-for-field from the capture;
-- the large continuation bodies (@runSuccess1@, @$wmain@, @main1@)
-- keep the exact discriminating spine the classifier and the proof
-- read (headers, formal lists, scrutinee shapes including the
-- @void#@\/@(##)@ worker spine, @AlgAlt Int@ outer case with the
-- table-proved @I#@ alternative, the sat-let @I#@ rebox tail, the
-- worker nest with direct final dispatch, the unit case with direct
-- and nullary-rebuild tails, result representations) while only
-- genuinely unowned combination sub-bodies stand reduced,
-- exactly as the established sibling checks reduce uninspected
-- operand bodies. The one-level print finale (@docPrint@) carries
-- the full sat-let pair, @hPutStr2@ case and @(##)@ end at small
-- scale, proving the print shape the production @$wmain@ nests four
-- deep; it lowers to true captured @Thunk@s whose private bodies
-- carry the only @itos@\/@unpackAppendCString#@ dispatches, so the
-- driver chain never enters them. The companion strict-entering
-- variant (@docPrintStrictInner@, whose outer body scrutinizes the
-- inner sat instead of passing it to @unpackAppendCString#@) is
-- refused as owed by both the proof and the lowering. A two-level
-- print driver (@docPrint2@) pins the non-last @hPutStr2@ @savedW@
-- to the current-frame count (@N-i@, with the next-frame reserve
-- staying @N-i-1@) plus per-level frame preservation, and refuses
-- the stale next-frame count at the join. The positives
-- pin recognition facts, callee identities, the exact emitted op
-- lists and the join re-derivation; the refusal tables pin the first
-- deviation of every non-member shape.
--
-- Protected fixtures tests\/primops\/fixtures\/catch-stm (expected70B
-- outputs: success 707 bytes, handler-discards 4200, handler-writes
-- 4207, retry-bypass 11) are read-only references here and are never
-- modified: the four @$wrun*@ wrappers name exactly those four
-- scenarios through their @$wentry*@ callees.
--
-- The Writes chain mirrors a second full real scenario end to end
-- (wrapper, forward and sat-let rebox continuation over the same int
-- tables, lowered and joined through the validated boxed tables);
-- the Discards and Bypass wrappers prove every remaining real
-- @$wrun*@ identity resolves to its declared handler entry. The
-- Module static mirrors the real @$trModule@ two-argument shape (a
-- one-argument Module and a two-argument TrNameS both refuse as
-- non-statics). The print-driver unit continuation mirrors the real
-- @main1@ (unit case over a print driver with the @()@ rebuild,
-- joined through the tables path). The real-tables agreement mirrors
-- the production constructor table field-for-field (eight rows,
-- including the unboxed @(##)@\/@MkSolo#@ rows) and proves the boxed
-- agreement resolves every real index while refusing missing,
-- mistagged and mislaid rows.
module Main (main) where

import Control.Monad (unless)
import System.IO (hPutStrLn, stderr)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (Function, ReturnPoint, Thunk)
  , MethodInfo (..)
  )
import Jstg.Ast
  ( AstAlt (AstAlt)
  , AstAltCon (DataAlt)
  , AstAltType (AlgAlt, MultiAlt)
  , AstArg (AstVar)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstConstructor (..)
  , AstDoc (..)
  , AstExpr (..)
  , AstExternal (AstExternal)
  , AstIdent (..)
  , AstItem (..)
  , AstOperation (PrimOp)
  , AstRep (AstRep)
  , AstRhs (..)
  , AstTycon (..)
  , ConstructorLayout (..)
  , Entity (..)
  )
import ModuleRefTailLower
  ( RefContext (..)
  , RefInfoDecl (..)
  , RefStaticKind (..)
  , lowerRefTailMethod
  )
import ModuleRefTailJoin
  ( RefJoinRefusal (..)
  , mainAttempt
  , mainJoinContext
  )
import ModuleStmMainLower
import ModuleStmMainTables (mkMainTables, mainTablesConIndex)

main :: IO ()
main = do
  ok <- and <$> sequence
    [ positiveWRun
    , positiveWRunRenamed
    , positiveMainTail
    , positiveMain6Import
    , positiveColonMain
    , positiveRunForward
    , positiveRunContImport
    , positiveRunContOwned
    , positiveRunContOwed
    , positiveRunContRebox
    , positiveDriverUnit
    , positiveDriverDirect
    , positiveDriverFramePreservation
    , positiveDriverOwed
    , positiveDriverWorkerRefs
    , positiveDriverPrint
    , positiveDriverPrintLazy
    , positiveDriverPrintTwoLevel
    , positivePrintContracts
    , positiveMain1Direct
    , positiveMainJoinTables
    , positiveMainCrossFamily
    , positiveMain1Unit
    , positiveConString
    , positiveWrunWritesBypass
    , positiveWritesChain
    , positiveModuleStatic
    , positiveMain1OverPrint
    , positiveRealTables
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

-- Note [Total list projections]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Join-tamper and method-projection fixtures avoid partial 'init'
-- and '(!!)'. 'totalInit' agrees with 'init' on every non-empty
-- list and yields @[]@ on @[]@; 'codeAt'/'infosAt' project a
-- method's code/infos with a @[]@ default on an out-of-range
-- index; single-method tampers project through
-- 'take 1 (drop n ...)' to a 'Maybe' (see 'staleHput1').
totalInit :: [a] -> [a]
totalInit xs = take (length xs - 1) xs

codeAt :: Int -> [FinishedMethod] -> [FinishedOp]
codeAt n ms = case take 1 (drop n ms) of
  [m] -> fmCode m
  _ -> []

infosAt :: Int -> [FinishedMethod] -> [MethodInfo]
infosAt n ms = case take 1 (drop n ms) of
  [m] -> fmInfos m
  _ -> []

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

expectedWrunCode :: [FinishedOp]
expectedWrunCode =
  [ FLabel "b21"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "imports" "[Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedWrun :: FinishedMethod
expectedWrun = FinishedMethod wrunSuccessKey owner "b21" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 21 Function "b21" 2 0 0 0 0 False] expectedWrunCode

positiveWRun :: IO Bool
positiveWRun = do
  shapeOk <- and <$> sequence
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
    ]
  case lowerMainBindingMethod ctxWrun docHash srcHash docWrun wrunItem of
    Left err -> assert ("wrun lowering refused: " ++ err) False
    Right [method] -> and <$> sequence
      [ assert "wrun emits the exact expected method field-for-field" (method == expectedWrun)
      , assert "wrun dispatches through the imports window at position 0"
          (FGetField owner "imports" "[Lghcjvm/rts/Info;" `elem` fmCode method)
      , assert "wrun never touches the owned infos window"
          (not (any isInfosLoad (fmCode method)))
      , assert "wrun banks no formal: both formals are erased"
          (not (any isBankStore (fmCode method)))
      , assert "wrun pushes no frame carrier"
          (not (any isPush (fmCode method)))
      , assert "wrun returns CONTINUE 0"
          (drop (length (fmCode method) - 2) (fmCode method) == [FLdcInt 0, FIReturn])
      , assert "wrun declared arity counts both erased formals"
          (map miFormalArity (fmInfos method) == [2])
      , assert "wrun join re-derives the minted method"
          (checkStmMainJoin ctxWrun docHash srcHash docWrun wrunItem method == Right ())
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
      , pure shapeOk
      ]
    Right _ -> assert ("wrun minted more than one method") False
  where
    isInfosLoad (FGetField _ "infos" _) = True
    isInfosLoad _ = False
    isBankStore FArrayStore = True
    isBankStore _ = False
    isPush (FInvokeStatic _ name _) = name == "push"
    isPush _ = False

-- --------------------------------------- renamed helper module
--
-- The import-wrapper selector follows the declared import contract
-- (unit plus membership in the document's declared imported
-- functions), never a fixture-module spelling: a wrapper over a
-- renamed helper module classifies and lowers identically, while a
-- wrapper over an undeclared callee matches no family.
entryHIdent :: AstIdent
entryHIdent = AstIdent BindingEntity (Just "main") (Just "HelperRenamed") "v" "$wentryH" Nothing Nothing

entryHKey :: LM.Identity
entryHKey = LM.Identity "binding" "main" "HelperRenamed" "$wentryH" "v" Nothing Nothing

wrunHIdent :: AstIdent
wrunHIdent = topMain "$wrunH"

wrunHKey :: LM.Identity
wrunHKey = topKey "$wrunH"

wrunHRhs :: AstRhs
wrunHRhs = AstClosure "reentrant" "dont-care" [] [void0, void1]
  (AstApp entryHIdent [AstVar voidPrim]) (Just [intRep]) Nothing

wrunHItem :: AstItem
wrunHItem = AstBindGroup False [AstBind (AstBinder wrunHIdent [lifted] (Just True)) wrunHRhs]

wrunHExternal :: AstExternal
wrunHExternal = AstExternal entryHIdent 1 "function" "other" (Just [lifted]) Nothing

docWrunH :: AstDoc
docWrunH = AstDoc "2.2-draft" "main" "Main" [] [wrunHItem] [] [] [wrunHExternal]

docWrunHUndeclared :: AstDoc
docWrunHUndeclared = AstDoc "2.2-draft" "main" "Main" [] [wrunHItem] [] [] [unitHashExternal]

wrunHDecl :: RefInfoDecl
wrunHDecl = RefInfoDecl wrunHKey Function 2 21 "b21"

ctxWrunH :: RefContext
ctxWrunH = RefContext [entryHKey] [] [] [wrunHDecl]
  [LM.Import entryHKey 1 ["void"] (Just ["int"])] [(entryHKey, 0)]

positiveWRunRenamed :: IO Bool
positiveWRunRenamed = and <$> sequence
  [ assert "wrapper over a renamed helper module classifies to its declared callee"
      (classifyMainBinding docWrunH wrunHKey == Right (KindWRunImport entryHKey))
  , assert "renamed-helper callee resolves through the declared import"
      (mainWRunCallee docWrunH wrunHKey == Right entryHKey)
  , assert "renamed-helper wrapper lowers through the import family"
      (case lowerMainWRunImportMethod ctxWrunH docHash srcHash docWrunH wrunHItem of
        Right method -> FGetField owner "imports" "[Lghcjvm/rts/Info;" `elem` fmCode method
        Left _ -> False)
  , assert "wrapper over an undeclared callee matches no Main family"
      (classifyMainBinding docWrunHUndeclared wrunHKey
        == Left "stm-main entry body matches no Main family")
  , assert "undeclared callee resolves to no import wrapper"
      (isLeft (mainWRunCallee docWrunHUndeclared wrunHKey))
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
    Right [method] -> and <$> sequence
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
    Right _ -> assert ("main minted more than one method") False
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
    Right [method] -> and <$> sequence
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
    Right _ -> assert ("main6 minted more than one method") False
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
      (lowerMainBindingMethod ctxMain docHash srcHash docMain colonItem == Right [expectedColon])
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

-- | The @Int@ tycon identity the outer case proves against.
intTycon :: AstIdent
intTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Int" Nothing Nothing

-- | The capture's @I#@ constructor-table row: @I#@ over @Int@ with a
-- single @int@ field.
intConTable :: AstConstructor
intConTable = AstConstructor iCon intTycon 1 1 (FieldReps [intRep])

-- | The capture's @Int@ tycon-table row: @I#@ at tag 1.
intTyconTable :: AstTycon
intTyconTable = AstTycon intTycon [(iCon, 1)]

-- | The capture's @(##)@ external row: a nullary constructor with
-- empty representations, hence a declared erased token at the second
-- worker-actual position.
unitHashExternal :: AstExternal
unitHashExternal = AstExternal unitHashVar 0 "constructor" "con-worker" (Just []) Nothing

-- | Synthetic import target for the direct import-tail continuation:
-- arity 2 over an @int@ position (the proven result binder) and a
-- @void@ position.
boxTargetIdent :: AstIdent
boxTargetIdent = AstIdent BindingEntity (Just "main") (Just "CatchStmEntry") "v" "combineResult" Nothing Nothing

boxTargetKey :: LM.Identity
boxTargetKey = LM.Identity "binding" "main" "CatchStmEntry" "combineResult" "v" Nothing Nothing

boxTargetExternal :: AstExternal
boxTargetExternal = AstExternal boxTargetIdent 2 "function" "other" (Just [lifted]) Nothing

-- | Synthetic owned target for the direct owned-tail continuation: a
-- reentrant capture-free closure over exactly one erased formal,
-- returning lifted.
doneStepIdent :: AstIdent
doneStepIdent = topMain "doneStep"

doneStepKey :: LM.Identity
doneStepKey = topKey "doneStep"

doneStepRhs :: AstRhs
doneStepRhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstApp stubIdent [AstVar voidPrim]) (Just [lifted]) Nothing

doneStepItem :: AstItem
doneStepItem = AstBindGroup False [AstBind (AstBinder doneStepIdent [lifted] (Just True)) doneStepRhs]

-- | The capture's @runSuccess1_sat@ binder: the lifted sat rebuilding
-- @I#@ from the proven result word.
satIdent :: AstIdent
satIdent = AstIdent BindingEntity Nothing Nothing "v" "runSuccess1_sat" Nothing (Just 0)

satBinder :: AstBinder
satBinder = AstBinder satIdent [lifted] Nothing

-- | @runSuccess1@ field-for-field from the capture: lifted formal
-- plus erased void; outer @AlgAlt Int@ case over the formal with the
-- table-proved @I#@ alternative; inner case over the saturated
-- @$wrunSuccess void# (##)@ worker application with the @MkSolo#@
-- alternative; sat-let rebox tail (@I# ww2@ rebuilt, wrapped in
-- @MkSolo#@); lifted result. The tail is outside the direct-tail
-- shapes, so this is the owed continuation.
runSuccess1SatRhs :: AstRhs
runSuccess1SatRhs = AstClosure "reentrant" "dont-care" [] [dsBinder, void0]
  (AstCase (AstApp dsIdent []) (AstBinder wildIdent [lifted] Nothing) (AlgAlt intTycon)
    [AstAlt (DataAlt iCon) [AstBinder wwIdent [intRep] Nothing]
      (AstCase (AstApp wrunSuccessIdent [AstVar voidPrim, AstVar unitHashVar])
        (AstBinder wild1Ident [intRep] Nothing) (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [AstBinder ww2Ident [intRep] Nothing]
          (AstLet False [AstBind satBinder (AstConRhs "current" iCon [AstVar ww2Ident] Nothing)]
            (AstCon mkSoloCon [AstVar satIdent] []))])])
  (Just [lifted]) Nothing

runSuccess1SatItem :: AstItem
runSuccess1SatItem = AstBindGroup False [AstBind (AstBinder runSuccess1Ident [lifted] (Just True)) runSuccess1SatRhs]

-- | @runSuccess1@ with a proven direct import tail: the same
-- two-level spine, but the inner result flows into the imported
-- @combineResult@ at its @int@ position. This is the implemented
-- continuation.
runSuccess1ContImportRhs :: AstRhs
runSuccess1ContImportRhs = AstClosure "reentrant" "dont-care" [] [dsBinder, void0]
  (AstCase (AstApp dsIdent []) (AstBinder wildIdent [lifted] Nothing) (AlgAlt intTycon)
    [AstAlt (DataAlt iCon) [AstBinder wwIdent [intRep] Nothing]
      (AstCase (AstApp wrunSuccessIdent [AstVar voidPrim, AstVar unitHashVar])
        (AstBinder wild1Ident [intRep] Nothing) (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [AstBinder ww2Ident [intRep] Nothing]
          (AstApp boxTargetIdent [AstVar ww2Ident, AstVar voidPrim])])])
  (Just [lifted]) Nothing

runSuccess1ContImportItem :: AstItem
runSuccess1ContImportItem = AstBindGroup False [AstBind (AstBinder runSuccess1Ident [lifted] (Just True)) runSuccess1ContImportRhs]

-- | @runSuccess1@ with a proven direct owned tail: the same
-- two-level spine, but the inner resume jumps to the owned void-only
-- @doneStep@. This is the implemented continuation.
runSuccess1ContOwnedRhs :: AstRhs
runSuccess1ContOwnedRhs = AstClosure "reentrant" "dont-care" [] [dsBinder, void0]
  (AstCase (AstApp dsIdent []) (AstBinder wildIdent [lifted] Nothing) (AlgAlt intTycon)
    [AstAlt (DataAlt iCon) [AstBinder wwIdent [intRep] Nothing]
      (AstCase (AstApp wrunSuccessIdent [AstVar voidPrim, AstVar unitHashVar])
        (AstBinder wild1Ident [intRep] Nothing) (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [AstBinder ww2Ident [intRep] Nothing]
          (AstApp doneStepIdent [AstVar voidPrim])])])
  (Just [lifted]) Nothing

runSuccess1ContOwnedItem :: AstItem
runSuccess1ContOwnedItem = AstBindGroup False [AstBind (AstBinder runSuccess1Ident [lifted] (Just True)) runSuccess1ContOwnedRhs]

docFwd :: AstDoc
docFwd = AstDoc "2.2-draft" "main" "Main" []
  [runSuccessItem, runSuccess1SatItem, wrunItem] [intConTable] [intTyconTable] [unitHashExternal, wrunExternal]

docContImport :: AstDoc
docContImport = AstDoc "2.2-draft" "main" "Main" []
  [runSuccess1ContImportItem, wrunItem] [intConTable] [intTyconTable]
  [unitHashExternal, boxTargetExternal, wrunExternal]

docContOwned :: AstDoc
docContOwned = AstDoc "2.2-draft" "main" "Main" []
  [runSuccess1ContOwnedItem, wrunItem, doneStepItem] [intConTable] [intTyconTable]
  [unitHashExternal, wrunExternal]

docContOwed :: AstDoc
docContOwed = AstDoc "2.2-draft" "main" "Main" []
  [runSuccess1SatItem, wrunItem] [intConTable] [intTyconTable] [unitHashExternal, wrunExternal]

runSuccessDecl :: RefInfoDecl
runSuccessDecl = RefInfoDecl runSuccessKey Function 2 22 "b22"

runSuccess1FwdDecl :: RefInfoDecl
runSuccess1FwdDecl = RefInfoDecl runSuccess1Key Function 2 23 "b23"

contEntryDecl :: RefInfoDecl
contEntryDecl = RefInfoDecl runSuccess1Key Function 2 31 "b31"

contOuterDecl :: RefInfoDecl
contOuterDecl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "runSuccess1" "v" Nothing (Just "resume-outer"))
  ReturnPoint 1 32 "b32"

contInnerDecl :: RefInfoDecl
contInnerDecl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "runSuccess1" "v" Nothing (Just "resume-inner"))
  ReturnPoint 1 33 "b33"

doneStepDecl :: RefInfoDecl
doneStepDecl = RefInfoDecl doneStepKey Function 1 24 "b24"

ctxFwd :: RefContext
ctxFwd = RefContext [] [] [] [runSuccessDecl, runSuccess1FwdDecl] [] []

ctxContImport :: RefContext
ctxContImport = RefContext [boxTargetKey] [] []
  [contEntryDecl, wrunDecl, contOuterDecl, contInnerDecl]
  [LM.Import boxTargetKey 2 ["int", "void"] (Just ["lifted"])] [(boxTargetKey, 0)]

ctxContOwned :: RefContext
ctxContOwned = RefContext [] [] []
  [contEntryDecl, wrunDecl, contOuterDecl, contInnerDecl, doneStepDecl] [] []

ctxContOwed :: RefContext
ctxContOwed = RefContext [] [] [] [contEntryDecl, wrunDecl] [] []

expectedFwdCode :: [FinishedOp]
expectedFwdCode =
  [ FLabel "b22"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 23
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedFwd :: FinishedMethod
expectedFwd = FinishedMethod runSuccessKey owner "b22" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 22 Function "b22" 2 0 1 0 0 False] expectedFwdCode

expectedContEntryCode :: [FinishedOp]
expectedContEntryCode =
  [ FLabel "b31"
  , FLoadRef 1
  , FLdcInt 0
  , FLdcInt 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
  , FIfNe "b31_ok"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  , FLabel "b31_ok"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 32
  , FArrayLoad
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FArrayLoad
  , FArrayStore
  , FLdcInt 1
  , FIReturn
  ]

expectedContEntry :: FinishedMethod
expectedContEntry = FinishedMethod runSuccess1Key owner "b31" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 31 Function "b31" 2 0 1 0 0 False] expectedContEntryCode

expectedContOuterCode :: [FinishedOp]
expectedContOuterCode =
  [ FLabel "b32"
  , FLoadRef 1
  , FLdcInt 0
  , FLdcInt 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
  , FIfNe "b32_ok"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  , FLabel "b32_ok"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
  , FPop
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FArrayLoad
  , FCheckCast "ghcjvm.rts.Con$W1"
  , FGetField "ghcjvm.rts.Con$W1" "w0" "J"
  , FStoreWord 2
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 33
  , FArrayLoad
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 21
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedContOuter :: FinishedMethod
expectedContOuter = FinishedMethod runSuccess1Key owner "b32" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 4 [MethodInfo 32 ReturnPoint "b32" 1 0 1 0 0 False] expectedContOuterCode

expectedContInnerImportCode :: [FinishedOp]
expectedContInnerImportCode =
  [ FLabel "b33"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
  , FPop
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "imports" "[Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedContInnerImport :: FinishedMethod
expectedContInnerImport = FinishedMethod runSuccess1Key owner "b33" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 33 ReturnPoint "b33" 1 1 0 0 0 False] expectedContInnerImportCode

expectedContInnerOwnedCode :: [FinishedOp]
expectedContInnerOwnedCode =
  [ FLabel "b33"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
  , FPop
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 24
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedContInnerOwned :: FinishedMethod
expectedContInnerOwned = FinishedMethod runSuccess1Key owner "b33" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 33 ReturnPoint "b33" 1 1 0 0 0 False] expectedContInnerOwnedCode

positiveRunForward :: IO Bool
positiveRunForward = do
  shapeOk <- and <$> sequence
    [ assert "runSuccess forwards to its continuation"
        (classifyMainBinding docFwd runSuccessKey == Right (KindRunForward runSuccess1Key))
    , assert "runSuccess selects the forward shape"
        (mainRunForwardShape docFwd runSuccessKey)
    , assert "runSuccess1 scrutinizes its wrapper"
        (classifyMainBinding docFwd runSuccess1Key == Right (KindRunContinuation wrunSuccessKey))
    , assert "neither forward selects a tail or wrapper shape"
        (not (mainTailShape docFwd runSuccessKey)
          && not (mainWRunImportShape docFwd runSuccessKey)
          && not (mainTailShape docFwd runSuccess1Key)
          && not (mainWRunImportShape docFwd runSuccess1Key))
    ]
  case lowerMainBindingMethod ctxFwd docHash srcHash docFwd runSuccessItem of
    Left err -> assert ("runSuccess lowering refused: " ++ err) False
    Right [method] -> and <$> sequence
      [ assert "runSuccess emits the exact expected method field-for-field" (method == expectedFwd)
      , assert "runSuccess dispatches through the owned infos window at its continuation"
          (FGetField owner "infos" "[Lghcjvm/rts/Info;" `elem` fmCode method
            && FLdcInt 23 `elem` fmCode method)
      , assert "runSuccess never touches the imports window"
          (not (any isImportsLoad (fmCode method)))
      , assert "runSuccess banks nothing: the lifted formal rides the bank through untouched"
          (FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;" `notElem` fmCode method)
      , assert "runSuccess carries the single-reference ride-through info"
          (map miIncomingR (fmInfos method) == [1])
      , assert "runSuccess returns CONTINUE 0"
          (drop (length (fmCode method) - 2) (fmCode method) == [FLdcInt 0, FIReturn])
      , assert "runSuccess join re-derives the minted method"
          (checkStmMainJoin ctxFwd docHash srcHash docFwd runSuccessItem method == Right ())
      , assert "tail-only entry point declines the forward"
          (isLeft (lowerMainTailMethod ctxFwd docHash srcHash docFwd runSuccessItem))
      , pure shapeOk
      ]
    Right _ -> assert ("runSuccess minted more than one method") False
  where
    isImportsLoad (FGetField _ "imports" _) = True
    isImportsLoad _ = False

positiveRunContImport :: IO Bool
positiveRunContImport = do
  shapeOk <- and <$> sequence
    [ assert "runSuccess1 proves its worker, result binder and import tail"
        (mainRunContProof docContImport runSuccess1Key
          == Right (MainRunContProof wrunSuccessKey ww2Ident
            (ContTailImport boxTargetKey [AstVar ww2Ident, AstVar voidPrim])))
    , assert "runSuccess1 selects the continuation shape"
        (mainRunContinuationShape docContImport runSuccess1Key)
    ]
  case lowerMainRunContinuationMethods ctxContImport docHash srcHash docContImport runSuccess1ContImportItem of
    Left err -> assert ("runSuccess1 import-tail lowering refused: " ++ err) False
    Right methods ->
      and <$> sequence
      [ assert "runSuccess1 mints the exact entry/outer/inner triple field-for-field"
          (methods == [expectedContEntry, expectedContOuter, expectedContInnerImport])
      , assert "entry reserves its frame slot before pushing the outer resume"
          (FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z" `elem` codeAt 0 methods)
      , assert "entry enters the lifted formal with ENTER"
          (drop (length (codeAt 0 methods) - 2) (codeAt 0 methods) == [FLdcInt 1, FIReturn])
      , assert "outer resume pops its own frame before pushing the inner resume"
          (FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;" `elem` codeAt 1 methods)
      , assert "outer resume enters the proven worker through the owned window"
          (FLdcInt 21 `elem` codeAt 1 methods)
      , assert "inner resume dispatches the proven import tail"
          (FGetField owner "imports" "[Lghcjvm/rts/Info;" `elem` codeAt 2 methods)
      , assert "full dispatch agrees with the direct lowering"
          (lowerMainBindingMethod ctxContImport docHash srcHash docContImport runSuccess1ContImportItem
            == Right [expectedContEntry, expectedContOuter, expectedContInnerImport])
      , assert "join re-derives every triple member"
          (and [ checkStmMainJoin ctxContImport docHash srcHash docContImport runSuccess1ContImportItem m == Right ()
               | m <- [expectedContEntry, expectedContOuter, expectedContInnerImport] ])
      , assert "join refuses a tampered resume"
          (checkStmMainJoin ctxContImport docHash srcHash docContImport runSuccess1ContImportItem
            (expectedContOuter { fmCode = totalInit (fmCode expectedContOuter) ++ [FLdcInt 1, FIReturn] })
            == Left "stm-main supplied method disagrees with the re-derived method")
      , pure shapeOk
      ]

positiveRunContOwned :: IO Bool
positiveRunContOwned = do
  shapeOk <- assert "runSuccess1 proves its worker, result binder and owned tail"
    (mainRunContProof docContOwned runSuccess1Key
      == Right (MainRunContProof wrunSuccessKey ww2Ident
        (ContTailOwned doneStepKey 1)))
  case lowerMainRunContinuationMethods ctxContOwned docHash srcHash docContOwned runSuccess1ContOwnedItem of
    Left err -> assert ("runSuccess1 owned-tail lowering refused: " ++ err) False
    Right methods -> and <$> sequence
      [ assert "runSuccess1 mints the exact entry/outer/inner triple field-for-field"
          (methods == [expectedContEntry, expectedContOuter, expectedContInnerOwned])
      , assert "inner resume jumps to the owned void-only target"
          (FLdcInt 24 `elem` codeAt 2 methods
            && FGetField owner "infos" "[Lghcjvm/rts/Info;" `elem` codeAt 2 methods)
      , assert "full dispatch agrees with the direct lowering"
          (lowerMainBindingMethod ctxContOwned docHash srcHash docContOwned runSuccess1ContOwnedItem
            == Right [expectedContEntry, expectedContOuter, expectedContInnerOwned])
      , assert "join re-derives every triple member"
          (and [ checkStmMainJoin ctxContOwned docHash srcHash docContOwned runSuccess1ContOwnedItem m == Right ()
               | m <- [expectedContEntry, expectedContOuter, expectedContInnerOwned] ])
      , pure shapeOk
      ]

positiveRunContOwed :: IO Bool
positiveRunContOwed = and <$> sequence
  [ assert "runSuccess1 classifies as the continuation over its wrapper"
      (classifyMainBinding docContOwed runSuccess1Key == Right (KindRunContinuation wrunSuccessKey))
  , assert "runSuccess1 sat-let tail is implemented, not owed"
      (mainRunContProof docContOwed runSuccess1Key
        == Right (MainRunContProof wrunSuccessKey ww2Ident (ContTailRebox satIdent)))
  , assert "runSuccess1 document carries no primop site"
      (mainDocumentHasNoPrimops docContOwed && mainPrimopOffenders docContOwed == [])
  ]

-- --------------------------------------- sat-let rebox tail

-- | The source @I#@ constructor identity for the rebox table row.
iConKey :: LM.Identity
iConKey = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing

-- | The request constructor table agreeing with the source rows:
-- the single @I#@ row over @Int@ with one @int@ field at tag 1.
reboxTable :: [LM.Constructor]
reboxTable = [LM.Constructor iConKey 1 ["int"]]

-- | The continuation context with both resume decls placed: the
-- rebox tail needs the full triple placement, unlike the owed-only
-- context above.
ctxContRebox :: RefContext
ctxContRebox = RefContext [] [] []
  [contEntryDecl, wrunDecl, contOuterDecl, contInnerDecl] [] []

-- | The exact rebox resume: pop the frame, take the worker word from
-- the @w[0]@ result lane, allocate @Con$W1@ over @cons[0]@,
-- charge 16 B, root @r[0]@, and return @Abi.RETURN@ with the boxed
-- lifted value.
expectedContInnerReboxCode :: [FinishedOp]
expectedContInnerReboxCode =
  [ FLabel "b33"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
  , FPop
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 0
  , FArrayLoadLong
  , FStoreWord 2
  , FNew "ghcjvm.rts.Con$W1"
  , FDup
  , FLoadRef 0
  , FGetField owner "cons" "[Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FArrayLoad
  , FLoadWord 2
  , FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(Lghcjvm/rts/Info;J)V"
  , FLoadRef 1
  , FLdcLong 16
  , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V"
  , FStoreRef 4
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 4
  , FArrayStore
  , FLdcInt 2
  , FIReturn
  ]

expectedContInnerRebox :: FinishedMethod
expectedContInnerRebox = FinishedMethod runSuccess1Key owner "b33" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 5 [MethodInfo 33 ReturnPoint "b33" 1 1 0 0 0 False] expectedContInnerReboxCode

positiveRunContRebox :: IO Bool
positiveRunContRebox = do
  shapeOk <- assert "runSuccess1 proves its worker, result binder and rebox tail"
    (mainRunContProof docContOwed runSuccess1Key
      == Right (MainRunContProof wrunSuccessKey ww2Ident (ContTailRebox satIdent)))
  tablesOk <- case mkMainTables docContOwed reboxTable of
    Left err -> assert ("rebox table agreement refused: " ++ err) False
    Right mctx -> and <$> sequence
      [ case lowerMainRunContinuationMethodsWith ctxContRebox mctx docHash srcHash docContOwed runSuccess1SatItem of
          Left err -> assert ("rebox lowering refused: " ++ err) False
          Right methods -> and <$> sequence
            [ assert "rebox mints the exact entry/outer/inner triple field-for-field"
                (methods == [expectedContEntry, expectedContOuter, expectedContInnerRebox])
            , assert "rebox inner allocates Con$W1 over the table-resolved cons window"
                (FNew "ghcjvm.rts.Con$W1" `elem` codeAt 2 methods
                  && FGetField owner "cons" "[Lghcjvm/rts/Info;" `elem` codeAt 2 methods)
            , assert "rebox inner charges 16 B and roots r[0]"
                (FLdcLong 16 `elem` codeAt 2 methods
                  && FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;" `elem` codeAt 2 methods)
            , assert "rebox inner takes the word from w[0] and returns Abi.RETURN 2"
                (FGetField "ghcjvm.rts.Fiber" "w" "[J" `elem` codeAt 2 methods
                  && drop (length (codeAt 2 methods) - 2) (codeAt 2 methods) == [FLdcInt 2, FIReturn])
            , assert "full With dispatch agrees with the direct lowering"
                (lowerMainBindingMethodWith ctxContRebox mctx docHash srcHash docContOwed runSuccess1SatItem
                  == Right [expectedContEntry, expectedContOuter, expectedContInnerRebox])
            , assert "With join re-derives every triple member"
                (and [ checkStmMainJoinWith ctxContRebox mctx docHash srcHash docContOwed runSuccess1SatItem m == Right ()
                     | m <- [expectedContEntry, expectedContOuter, expectedContInnerRebox] ])
            , assert "With join refuses a tampered resume"
                (checkStmMainJoinWith ctxContRebox mctx docHash srcHash docContOwed runSuccess1SatItem
                  (expectedContInnerRebox { fmCode = totalInit (fmCode expectedContInnerRebox) ++ [FLdcInt 0, FIReturn] })
                  == Left "stm-main supplied method disagrees with the re-derived method")
            ]
      , assert "table-free entrypoint reports the tables message"
          (lowerMainBindingMethod ctxContRebox docHash srcHash docContOwed runSuccess1SatItem
            == Left (mainReboxTablesMessage runSuccess1Key))
      , assert "table-free join refuses the rebox item"
          (checkStmMainJoin ctxContOwed docHash srcHash docContOwed runSuccess1SatItem expectedContInnerRebox
            == Left "stm-main supplied alternative matches no implemented main lowering")
      ]
  disagreeOk <- and <$> sequence
    [ assert "disagreeing tag refuses the table agreement"
        (isLeft (mkMainTables docContOwed [LM.Constructor iConKey 2 ["int"]]))
    , assert "disagreeing layout refuses the table agreement"
        (isLeft (mkMainTables docContOwed [LM.Constructor iConKey 1 ["lifted"]]))
    , assert "missing row refuses the table agreement"
        (isLeft (mkMainTables docContOwed []))
    ]
  pure (shapeOk && tablesOk && disagreeOk)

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

-- --------------------------------- sequencing driver, direct final

-- | Two synthetic workers standing in for two of the capture's four
-- @$wrun*@ wrappers: same spine (two erased formals, direct
-- saturated application, @int@ result), distinct callees and names.
wrunAIdent :: AstIdent
wrunAIdent = topMain "$wrunA"

wrunAKey :: LM.Identity
wrunAKey = topKey "$wrunA"

entryAIdent :: AstIdent
entryAIdent = AstIdent BindingEntity (Just "main") (Just "CatchStmEntry") "v" "$wentryA" Nothing Nothing

wrunBIdent :: AstIdent
wrunBIdent = topMain "$wrunB"

wrunBKey :: LM.Identity
wrunBKey = topKey "$wrunB"

entryBIdent :: AstIdent
entryBIdent = AstIdent BindingEntity (Just "main") (Just "CatchStmEntry") "v" "$wentryB" Nothing Nothing

wrunAItem :: AstItem
wrunAItem = AstBindGroup False [AstBind (AstBinder wrunAIdent [lifted] (Just True))
  (AstClosure "reentrant" "dont-care" [] [void0, void1]
    (AstApp entryAIdent [AstVar voidPrim]) (Just [intRep]) Nothing)]

wrunBItem :: AstItem
wrunBItem = AstBindGroup False [AstBind (AstBinder wrunBIdent [lifted] (Just True))
  (AstClosure "reentrant" "dont-care" [] [void0, void1]
    (AstApp entryBIdent [AstVar voidPrim]) (Just [intRep]) Nothing)]

-- | The synthetic final import target: arity 3 over two int
-- positions (the two saved words) and one void position.
printTargetIdent :: AstIdent
printTargetIdent = AstIdent BindingEntity (Just "main") (Just "CatchStmEntry") "v" "printResult" Nothing Nothing

printTargetKey :: LM.Identity
printTargetKey = LM.Identity "binding" "main" "CatchStmEntry" "printResult" "v" Nothing Nothing

printTargetExternal :: AstExternal
printTargetExternal = AstExternal printTargetIdent 3 "function" "other" (Just [lifted]) Nothing

-- | Level binders and case binders for the two-level nest.
wwAIdent :: AstIdent
wwAIdent = AstIdent BindingEntity Nothing Nothing "v" "wwA" Nothing (Just 0)

wwBIdent :: AstIdent
wwBIdent = AstIdent BindingEntity Nothing Nothing "v" "wwB" Nothing (Just 0)

wildAIdent :: AstIdent
wildAIdent = AstIdent BindingEntity Nothing Nothing "v" "wildA" Nothing (Just 0)

wildBIdent :: AstIdent
wildBIdent = AstIdent BindingEntity Nothing Nothing "v" "wildB" Nothing (Just 0)

drvIdent :: AstIdent
drvIdent = topMain "$wdrv"

drvKey :: LM.Identity
drvKey = topKey "$wdrv"

drvRhs :: AstRhs
drvRhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstCase (AstApp wrunAIdent [AstVar voidPrim, AstVar unitHashVar])
    (AstBinder wildAIdent [intRep] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt mkSoloCon) [AstBinder wwAIdent [intRep] Nothing]
      (AstCase (AstApp wrunBIdent [AstVar voidPrim, AstVar unitHashVar])
        (AstBinder wildBIdent [intRep] Nothing) (MultiAlt 0)
        [AstAlt (DataAlt mkSoloCon) [AstBinder wwBIdent [intRep] Nothing]
          (AstApp printTargetIdent [AstVar wwAIdent, AstVar wwBIdent, AstVar voidPrim])])])
  (Just []) Nothing

drvItem :: AstItem
drvItem = AstBindGroup False [AstBind (AstBinder drvIdent [lifted] (Just True)) drvRhs]

docDriver2 :: AstDoc
docDriver2 = AstDoc "2.2-draft" "main" "Main" []
  [wrunAItem, wrunBItem, drvItem] [] []
  [ AstExternal entryAIdent 1 "function" "other" (Just [lifted]) Nothing
  , AstExternal entryBIdent 1 "function" "other" (Just [lifted]) Nothing
  , unitHashExternal
  , printTargetExternal
  ]

drvEntryDecl :: RefInfoDecl
drvEntryDecl = RefInfoDecl drvKey Function 1 41 "b41"

drvResume1Decl :: RefInfoDecl
drvResume1Decl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "$wdrv" "v" Nothing (Just "resume-1"))
  ReturnPoint 1 42 "b42"

drvResume2Decl :: RefInfoDecl
drvResume2Decl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "$wdrv" "v" Nothing (Just "resume-2"))
  ReturnPoint 1 43 "b43"

wrunADecl :: RefInfoDecl
wrunADecl = RefInfoDecl wrunAKey Function 2 44 "b44"

wrunBDecl :: RefInfoDecl
wrunBDecl = RefInfoDecl wrunBKey Function 2 45 "b45"

ctxDriver2 :: RefContext
ctxDriver2 = RefContext [printTargetKey] [] []
  [drvEntryDecl, wrunADecl, wrunBDecl, drvResume1Decl, drvResume2Decl]
  [LM.Import printTargetKey 3 ["int", "int", "void"] (Just ["lifted"])] [(printTargetKey, 0)]

expectedDrvEntryCode :: [FinishedOp]
expectedDrvEntryCode =
  [ FLabel "b41"
  , FLoadRef 1
  , FLdcInt 0
  , FLdcInt 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
  , FIfNe "b41_ok"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  , FLabel "b41_ok"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 42
  , FArrayLoad
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 44
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedDrvEntry :: FinishedMethod
expectedDrvEntry = FinishedMethod drvKey owner "b41" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 41 Function "b41" 1 0 0 0 0 False] expectedDrvEntryCode

expectedDrvResume1Code :: [FinishedOp]
expectedDrvResume1Code =
  [ FLabel "b42"
  , FLoadRef 1
  , FLdcInt 1
  , FLdcInt 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
  , FIfNe "b42_ok"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  , FLabel "b42_ok"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
  , FPop
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 1
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 0
  , FArrayLoadLong
  , FArrayStoreLong
  , FLoadRef 1
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 1
  , FArrayLoadLong
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushW" "(J)V"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 43
  , FArrayLoad
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 45
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedDrvResume1 :: FinishedMethod
expectedDrvResume1 = FinishedMethod drvKey owner "b42" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 42 ReturnPoint "b42" 1 1 0 0 0 False] expectedDrvResume1Code

expectedDrvResume2Code :: [FinishedOp]
expectedDrvResume2Code =
  [ FLabel "b43"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
  , FPop
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 1
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "popW" "()J"
  , FArrayStoreLong
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 2
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 0
  , FArrayLoadLong
  , FArrayStoreLong
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 1
  , FArrayLoadLong
  , FStoreWord 2
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 2
  , FArrayLoadLong
  , FStoreWord 4
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 0
  , FLoadWord 2
  , FArrayStoreLong
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 1
  , FLoadWord 4
  , FArrayStoreLong
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "imports" "[Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedDrvResume2 :: FinishedMethod
expectedDrvResume2 = FinishedMethod drvKey owner "b43" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 6 [MethodInfo 43 ReturnPoint "b43" 1 1 0 1 0 False] expectedDrvResume2Code

positiveDriverDirect :: IO Bool
positiveDriverDirect = do
  shapeOk <- assert "driver proves its worker nest and direct final tail"
    (mainWMainProof docDriver2 drvKey
      == Right (MainWMainProof [(wrunAKey, wwAIdent), (wrunBKey, wwBIdent)]
        (WMainDirect (ContTailImport printTargetKey [AstVar wwAIdent, AstVar wwBIdent, AstVar voidPrim]))))
  shapeOk2 <- assert "driver selects the driver shape only"
    (mainWMainShape docDriver2 drvKey
      && not (mainTailShape docDriver2 drvKey)
      && not (mainMain1Shape docDriver2 drvKey))
  shapeOk3 <- assert "driver resume keys match the coordinator role mapping"
    (mainDriverResumeKey drvKey 1 == ridIdentity drvResume1Decl
      && mainDriverResumeKey drvKey 2 == ridIdentity drvResume2Decl)
  case lowerMainWMainMethods ctxDriver2 docHash srcHash docDriver2 drvItem of
    Left err -> assert ("driver lowering refused: " ++ err) False
    Right methods -> and <$> sequence
      [ assert "driver mints the exact entry/resume1/resume2 triple field-for-field"
          (methods == [expectedDrvEntry, expectedDrvResume1, expectedDrvResume2])
      , assert "entry enters the first worker through the owned window"
          (FLdcInt 44 `elem` codeAt 0 methods
            && FGetField owner "infos" "[Lghcjvm/rts/Info;" `elem` codeAt 0 methods)
      , assert "middle resume saves its word into bank lane 1"
          (FGetField "ghcjvm.rts.Fiber" "w" "[J" `elem` codeAt 1 methods
            && FLdcInt 1 `elem` codeAt 1 methods)
      , assert "final resume reloads both saved words into lanes 0 and 1"
          (FStoreWord 2 `elem` codeAt 2 methods
            && FStoreWord 4 `elem` codeAt 2 methods
            && FLoadWord 2 `elem` codeAt 2 methods
            && FLoadWord 4 `elem` codeAt 2 methods)
      , assert "final resume dispatches the proven import tail and returns CONTINUE"
          (FGetField owner "imports" "[Lghcjvm/rts/Info;" `elem` codeAt 2 methods
            && drop (length (codeAt 2 methods) - 2) (codeAt 2 methods) == [FLdcInt 0, FIReturn])
      , assert "full dispatch agrees with the direct lowering"
          (lowerMainBindingMethod ctxDriver2 docHash srcHash docDriver2 drvItem
            == Right [expectedDrvEntry, expectedDrvResume1, expectedDrvResume2])
      , assert "join re-derives every triple member"
          (and [ checkStmMainJoin ctxDriver2 docHash srcHash docDriver2 drvItem m == Right ()
               | m <- [expectedDrvEntry, expectedDrvResume1, expectedDrvResume2] ])
      , assert "driver banks nothing into the reference bank"
          (not (any isRefStore (concatMap fmCode methods)))
      , pure shapeOk
      , pure shapeOk2
      , pure shapeOk3
      ]
  where
    isRefStore FArrayStore = True
    isRefStore _ = False

-- --------------------------------- driver frame-word preservation
--
-- The worker wrappers jump to imported callees, and @incomingW=0@ is
-- not a clobber mask: an imported function may legally write any
-- bank but @w[0]@ while returning its one @Int@. Caller-live words
-- therefore ride explicit Haskell frame word slots across every
-- entered call, with truthful @savedW@ resume metadata.
positiveDriverFramePreservation :: IO Bool
positiveDriverFramePreservation = do
  loweredOk <- case lowerMainWMainMethods ctxDriver2 docHash srcHash docDriver2 drvItem of
    Left err -> assert ("frame-preservation lowering refused: " ++ err) False
    Right methods -> assert "frame-preserving lowering mints the exact triple"
      (methods == [expectedDrvEntry, expectedDrvResume1, expectedDrvResume2])
  restOk <- and <$> sequence
    [ assert "middle resume reserves its frame word plus its frame"
      (take 5 expectedDrvResume1Code
        == [ FLabel "b42", FLoadRef 1, FLdcInt 1, FLdcInt 1
           , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z" ])
    , assert "middle resume pushes its word into a frame slot before entering the worker"
      (FInvokeVirtual "ghcjvm.rts.Fiber" "pushW" "(J)V" `elem` expectedDrvResume1Code)
    , assert "final resume pops its frame word back into its bank lane"
      (FInvokeVirtual "ghcjvm.rts.Fiber" "popW" "()J" `elem` expectedDrvResume2Code)
    , assert "final resume restores the frame word before reloading the positional lanes"
      (breakIndex popWOp expectedDrvResume2Code < breakIndex (FStoreWord 2) expectedDrvResume2Code)
    , assert "resume savedW metadata counts the popped frame words"
      (map firstSavedW [expectedDrvEntry, expectedDrvResume1, expectedDrvResume2]
        == [0, 0, 1])
    , assert "final resume carries no reserve: it pushes nothing"
      (not (any isReserve expectedDrvResume2Code))
    , assert "banks-only middle resume no longer joins (a clobbering callee would win)"
      (checkStmMainJoin ctxDriver2 docHash srcHash docDriver2 drvItem banksOnlyResume1
        == Left "stm-main supplied method disagrees with the re-derived method")
    ]
  pure (loweredOk && restOk)
  where
    firstSavedW m = case fmInfos m of
      (info : _) -> miSavedW info
      _ -> -1
    popWOp = FInvokeVirtual "ghcjvm.rts.Fiber" "popW" "()J"
    breakIndex op code = length (fst (break (== op) code))
    isReserve (FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" _) = True
    isReserve (FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" _) = True
    isReserve _ = False
    banksOnlyResume1 = FinishedMethod drvKey owner "b42" "(Lghcjvm/rts/Fiber;)I"
      docHash srcHash 2 [MethodInfo 42 ReturnPoint "b42" 1 1 0 0 0 False] banksOnlyResume1Code
    banksOnlyResume1Code =
      [ FLabel "b42"
      , FLoadRef 1
      , FLdcInt 0
      , FLdcInt 1
      , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
      , FIfNe "b42_ok"
      , FLoadRef 1
      , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
      , FIReturn
      , FLabel "b42_ok"
      , FLoadRef 1
      , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
      , FPop
      , FLoadRef 1
      , FGetField "ghcjvm.rts.Fiber" "w" "[J"
      , FLdcInt 1
      , FLoadRef 1
      , FGetField "ghcjvm.rts.Fiber" "w" "[J"
      , FLdcInt 0
      , FArrayLoadLong
      , FArrayStoreLong
      , FLoadRef 1
      , FLoadRef 0
      , FGetField owner "infos" "[Lghcjvm/rts/Info;"
      , FLdcInt 43
      , FArrayLoad
      , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
      , FLoadRef 1
      , FLoadRef 0
      , FGetField owner "infos" "[Lghcjvm/rts/Info;"
      , FLdcInt 45
      , FArrayLoad
      , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
      , FLdcInt 0
      , FIReturn
      ]

-- | The driver over a constructor final: the worker nest is proven,
-- but the constructor final is outside the direct-tail and
-- print-finale shapes, so the whole binding stays owed.
drvOwedRhs :: AstRhs
drvOwedRhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstCase (AstApp wrunAIdent [AstVar voidPrim, AstVar unitHashVar])
    (AstBinder wildAIdent [intRep] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt mkSoloCon) [AstBinder wwAIdent [intRep] Nothing]
      (AstCon mkSoloCon [AstVar wwAIdent] [])])
  (Just []) Nothing

drvOwedItem :: AstItem
drvOwedItem = AstBindGroup False [AstBind (AstBinder drvIdent [lifted] (Just True)) drvOwedRhs]

docDriverOwed :: AstDoc
docDriverOwed = AstDoc "2.2-draft" "main" "Main" []
  [wrunAItem, drvOwedItem] [] []
  [ AstExternal entryAIdent 1 "function" "other" (Just [lifted]) Nothing
  , unitHashExternal
  ]

-- | The driver sequencing a strict subset of the document workers:
-- one of two wrappers is skipped.
drvSubsetRhs :: AstRhs
drvSubsetRhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstCase (AstApp wrunAIdent [AstVar voidPrim, AstVar unitHashVar])
    (AstBinder wildAIdent [intRep] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt mkSoloCon) [AstBinder wwAIdent [intRep] Nothing]
      (AstApp printTargetIdent [AstVar wwAIdent, AstVar voidPrim, AstVar voidPrim])])
  (Just []) Nothing

drvSubsetItem :: AstItem
drvSubsetItem = AstBindGroup False [AstBind (AstBinder drvIdent [lifted] (Just True)) drvSubsetRhs]

docDriverSubset :: AstDoc
docDriverSubset = AstDoc "2.2-draft" "main" "Main" []
  [wrunAItem, wrunBItem, drvSubsetItem] [] []
  [ AstExternal entryAIdent 1 "function" "other" (Just [lifted]) Nothing
  , AstExternal entryBIdent 1 "function" "other" (Just [lifted]) Nothing
  , unitHashExternal
  , printTargetExternal
  ]

ctxDriverSubset :: RefContext
ctxDriverSubset = RefContext [printTargetKey] [] []
  [drvEntryDecl, wrunADecl, wrunBDecl, drvResume1Decl]
  [LM.Import printTargetKey 3 ["int", "void", "void"] (Just ["lifted"])] [(printTargetKey, 0)]

-- | The owed-driver context carries no imports table: the owed doc
-- declares no print import, so validation must see empty tables.
ctxDriverOwed :: RefContext
ctxDriverOwed = RefContext [] [] []
  [drvEntryDecl, wrunADecl, drvResume1Decl] [] []

positiveDriverOwed :: IO Bool
positiveDriverOwed = and <$> sequence
  [ assert "driver classifies as the sequencing driver"
      (classifyMainBinding docDriverOwed drvKey == Right KindWMainDriver)
  , assert "driver with a print-combination final fails closed with the exact owed message"
      (lowerMainBindingMethod ctxDriverOwed docHash srcHash docDriverOwed drvOwedItem
        == Left (owedWMainMessage drvKey))
  , assert "driver skipping a worker refuses the coverage gate"
      (mainWMainProof docDriverSubset drvKey
        == Left "stm-main sequencing driver does not sequence every $wrun worker exactly once")
  , assert "subset driver fails closed"
      (isLeft (lowerMainBindingMethod ctxDriverSubset docHash srcHash docDriverSubset drvSubsetItem))
  ]

-- | The driver worker list is source-derived, never hardcoded: for
-- the two-worker @$wmain@-shaped fixture the document inventory, the
-- proof levels and the nest-order refs agree exactly, each worker a
-- provided top-level binding classifying to its import wrapper. The
-- driver binding row must carry exactly these refs (as the body
-- alternative does): filing @[]@ would drop the worker
-- Loader\/static\/CAF reachability edges the envelope gate requires
-- to agree.
positiveDriverWorkerRefs :: IO Bool
positiveDriverWorkerRefs = and <$> sequence
  [ assert "document inventory lists exactly the two fixture workers in order"
      (docWRunWorkerKeys docDriver2 == [wrunAKey, wrunBKey])
  , assert "proven levels cover exactly the document inventory, each once"
      (case mainWMainProof docDriver2 drvKey of
        Right proof ->
          let workers = map fst (mwmLevels proof)
          in length workers == length (docWRunWorkerKeys docDriver2)
            && all (`elem` docWRunWorkerKeys docDriver2) workers
            && length workers == 2
        Left _ -> False)
  , assert "nest-order worker refs match the fixture nest exactly"
      (mainWMainWorkerRefs docDriver2 drvKey == Right [wrunAKey, wrunBKey])
  , assert "each worker is a provided top-level binding of the document"
      (all (\key -> case mainBindingItem docDriver2 key of
          Just (AstBindGroup False [_]) -> True
          _ -> False) [wrunAKey, wrunBKey])
  , assert "each worker classifies to its declared import wrapper"
      (all (\key -> case classifyMainBinding docDriver2 key of
          Right (KindWRunImport _) -> True
          _ -> False) (docWRunWorkerKeys docDriver2))
  , assert "worker refs are non-empty: emptying them would drop reachability edges"
      (case mainWMainWorkerRefs docDriver2 drvKey of
        Right workers -> not (null workers)
        Left _ -> False)
  , assert "single-worker document derives a singleton inventory"
      (docWRunWorkerKeys docDriverOwed == [wrunAKey])
  ]

-- --------------------------------------- print finale
--
-- A one-worker driver with a one-level print finale, mirroring the
-- capture's @$wmain@ tail at small scale: one @$wrun*@ worker level,
-- one sat-let pair (@itos@ over the word and @[]@, wrapped by
-- @unpackAppendCString#@ over the owned prefix string), one
-- @hPutStr2@ case, and the erased @(##)@ end. The helper lives in a
-- deliberately renamed module, proving the import-wrapper selector
-- follows the declared import contract rather than a fixture
-- spelling.
printHelperUnit :: String
printHelperUnit = "main"

printHelperModule :: String
printHelperModule = "PrintHelper"

wrunPIdent :: AstIdent
wrunPIdent = topMain "$wrunP"

wrunPKey :: LM.Identity
wrunPKey = topKey "$wrunP"

entryPIdent :: AstIdent
entryPIdent = AstIdent BindingEntity (Just printHelperUnit) (Just printHelperModule) "v" "$wentryP" Nothing Nothing

entryPKey :: LM.Identity
entryPKey = LM.Identity "binding" printHelperUnit printHelperModule "$wentryP" "v" Nothing Nothing

entryPExtternal :: AstExternal
entryPExtternal = AstExternal entryPIdent 1 "function" "other" (Just [lifted]) Nothing

wrunPItem :: AstItem
wrunPItem = AstBindGroup False [AstBind (AstBinder wrunPIdent [lifted] (Just True))
  (AstClosure "reentrant" "dont-care" [] [void0, void1]
    (AstApp entryPIdent [AstVar voidPrim]) (Just [intRep]) Nothing)]

itosIdent :: AstIdent
itosIdent = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Show") "v" "itos" Nothing Nothing

itosKey :: LM.Identity
itosKey = LM.Identity "binding" "ghc-internal" "GHC.Internal.Show" "itos" "v" Nothing Nothing

itosExternal :: AstExternal
itosExternal = AstExternal itosIdent 2 "function" "other" (Just [lifted]) Nothing

unpackIdent :: AstIdent
unpackIdent = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.CString") "v" "unpackAppendCString#" Nothing Nothing

unpackKey :: LM.Identity
unpackKey = LM.Identity "binding" "ghc-internal" "GHC.Internal.CString" "unpackAppendCString#" "v" Nothing Nothing

unpackExternal :: AstExternal
unpackExternal = AstExternal unpackIdent 2 "function" "other" (Just [lifted]) Nothing

hputIdent :: AstIdent
hputIdent = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.IO.Handle.Text") "v" "hPutStr2" Nothing Nothing

hputKey :: LM.Identity
hputKey = LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.Text" "hPutStr2" "v" Nothing Nothing

hputExternal :: AstExternal
hputExternal = AstExternal hputIdent 4 "function" "other" (Just [lifted]) Nothing

nilIdent :: AstIdent
nilIdent = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "v" "[]" Nothing Nothing

nilKey :: LM.Identity
nilKey = LM.Identity "binding" "ghc-internal" "GHC.Internal.Types" "[]" "v" Nothing Nothing

nilExternal :: AstExternal
nilExternal = AstExternal nilIdent 0 "constructor" "con-worker" (Just [lifted]) Nothing

stdoutIdent :: AstIdent
stdoutIdent = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.IO.Handle.FD") "v" "stdout" Nothing Nothing

stdoutKey :: LM.Identity
stdoutKey = LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.FD" "stdout" "v" Nothing Nothing

stdoutExternal :: AstExternal
stdoutExternal = AstExternal stdoutIdent 0 "thunk" "other" (Just [lifted]) Nothing

trueIdent :: AstIdent
trueIdent = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "v" "True" Nothing Nothing

trueKey :: LM.Identity
trueKey = LM.Identity "binding" "ghc-internal" "GHC.Internal.Types" "True" "v" Nothing Nothing

trueExternal :: AstExternal
trueExternal = AstExternal trueIdent 0 "constructor" "con-worker" (Just [lifted]) Nothing

mainPIdent :: AstIdent
mainPIdent = topMain "mainP"

mainPKey :: LM.Identity
mainPKey = topKey "mainP"

mainPItem :: AstItem
mainPItem = AstString (AstBinder mainPIdent [addrRep] (Just True)) "7072696e7420"

wwPIdent :: AstIdent
wwPIdent = AstIdent BindingEntity Nothing Nothing "v" "wwP" Nothing (Just 0)

wildPIdent :: AstIdent
wildPIdent = AstIdent BindingEntity Nothing Nothing "v" "wildP" Nothing (Just 0)

satEvenIdent :: AstIdent
satEvenIdent = AstIdent BindingEntity Nothing Nothing "v" "satEven" Nothing (Just 0)

satOddIdent :: AstIdent
satOddIdent = AstIdent BindingEntity Nothing Nothing "v" "satOdd" Nothing (Just 0)

dsPIdent :: AstIdent
dsPIdent = AstIdent BindingEntity Nothing Nothing "v" "dsP" Nothing (Just 0)

ipvPIdent :: AstIdent
ipvPIdent = AstIdent BindingEntity Nothing Nothing "v" "ipvP" Nothing (Just 0)

drvPIdent :: AstIdent
drvPIdent = topMain "$wdrvP"

drvPKey :: LM.Identity
drvPKey = topKey "$wdrvP"

drvPRhs :: AstRhs
drvPRhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstCase (AstApp wrunPIdent [AstVar voidPrim, AstVar unitHashVar])
    (AstBinder wildPIdent [intRep] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt mkSoloCon) [AstBinder wwPIdent [intRep] Nothing]
      (AstLet False
        [AstBind (AstBinder satEvenIdent [lifted] Nothing)
          (AstClosure "updatable" "current" [wwPIdent] []
            (AstLet False
              [AstBind (AstBinder satOddIdent [lifted] Nothing)
                (AstClosure "single-entry" "current" [wwPIdent] []
                  (AstApp itosIdent [AstVar wwPIdent, AstVar nilIdent]) (Just [lifted]) Nothing)]
              (AstApp unpackIdent [AstVar mainPIdent, AstVar satOddIdent]))
            (Just [lifted]) Nothing)]
        (AstCase (AstApp hputIdent [AstVar stdoutIdent, AstVar satEvenIdent, AstVar trueIdent, AstVar voidPrim])
          (AstBinder dsPIdent [lifted] Nothing) (MultiAlt 1)
          [AstAlt (DataAlt mkSoloCon) [AstBinder ipvPIdent [lifted] Nothing]
            (AstCon unitHashCon [] [])]))])
  (Just []) Nothing

drvPItem :: AstItem
drvPItem = AstBindGroup False [AstBind (AstBinder drvPIdent [lifted] (Just True)) drvPRhs]

docPrint :: AstDoc
docPrint = AstDoc "2.2-draft" "main" "Main" []
  [wrunPItem, mainPItem, drvPItem] [] []
  [ entryPExtternal
  , unitHashExternal
  , itosExternal
  , unpackExternal
  , hputExternal
  , nilExternal
  , stdoutExternal
  , trueExternal
  ]

drvPEntryDecl :: RefInfoDecl
drvPEntryDecl = RefInfoDecl drvPKey Function 1 41 "b41"

drvPResume1Decl :: RefInfoDecl
drvPResume1Decl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "$wdrvP" "v" Nothing (Just "resume-1"))
  ReturnPoint 1 42 "b42"

wrunPDecl :: RefInfoDecl
wrunPDecl = RefInfoDecl wrunPKey Function 2 40 "b40"

drvPOuterDecl :: RefInfoDecl
drvPOuterDecl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "$wdrvP" "v" Nothing (Just "print-1-outer"))
  Thunk 0 43 "b43"

drvPInnerDecl :: RefInfoDecl
drvPInnerDecl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "$wdrvP" "v" Nothing (Just "print-1-inner"))
  Thunk 0 44 "b44"

drvPHPutDecl :: RefInfoDecl
drvPHPutDecl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "$wdrvP" "v" Nothing (Just "print-1-hput"))
  ReturnPoint 1 45 "b45"

ctxPrint :: RefContext
ctxPrint = RefContext [itosKey, unpackKey, hputKey, entryPKey]
  [nilKey, stdoutKey, trueKey, mainPKey]
  [(nilKey, RefConValue), (stdoutKey, RefCafCell), (trueKey, RefConValue), (mainPKey, RefAddressBytes)]
  [drvPEntryDecl, drvPResume1Decl, wrunPDecl, drvPOuterDecl, drvPInnerDecl, drvPHPutDecl]
  [ LM.Import itosKey 2 ["int", "lifted"] (Just ["lifted"])
  , LM.Import unpackKey 2 ["addr", "lifted"] (Just ["lifted"])
  , LM.Import hputKey 4 ["lifted", "lifted", "lifted", "void"] (Just ["lifted"])
  ]
  [(itosKey, 0), (unpackKey, 1), (hputKey, 2)]

expectedPrintFinale :: MainPrintFinale
expectedPrintFinale = MainPrintFinale itosIdent unpackIdent hputIdent nilIdent stdoutIdent trueIdent
  [MainPrintLevel wwPIdent mainPIdent satEvenIdent satOddIdent ipvPIdent]

expectedPrintEntryCode :: [FinishedOp]
expectedPrintEntryCode =
  [ FLabel "b41"
  , FLoadRef 1
  , FLdcInt 0
  , FLdcInt 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
  , FIfNe "b41_ok"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  , FLabel "b41_ok"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 42
  , FArrayLoad
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 40
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedPrintEntry :: FinishedMethod
expectedPrintEntry = FinishedMethod drvPKey owner "b41" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 41 Function "b41" 1 0 0 0 0 False] expectedPrintEntryCode

-- | The final worker resume allocates the level's outer @Thunk@
-- (capturing the saved word in bank lane 1) and enters @hPutStr2@
-- with it: the only import dispatch in the driver chain, at the
-- @hPutStr2@ position. No @itos@ or @unpackAppendCString#@ dispatch
-- appears here; those imports run only inside the private @THUNK@
-- bodies below.
expectedPrintWorkerResumeCode :: [FinishedOp]
expectedPrintWorkerResumeCode =
  [ FLabel "b42"
  , FLoadRef 1
  , FLdcInt 0
  , FLdcInt 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
  , FIfNe "b42_ok"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  , FLabel "b42_ok"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
  , FPop
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 1
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 0
  , FArrayLoadLong
  , FArrayStoreLong
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 0
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 1
  , FArrayLoadLong
  , FArrayStoreLong
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 1
  , FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureWords" "([JI)[J"
  , FStoreRef 3
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureRefs" "([Ljava/lang/Object;I)[Ljava/lang/Object;"
  , FStoreRef 4
  , FNew "ghcjvm.rts.Thunk"
  , FDup
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 43
  , FArrayLoad
  , FLoadRef 3
  , FLoadRef 4
  , FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V"
  , FStoreRef 2
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 1
  , FLoadRef 2
  , FArrayStore
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 0
  , FGetField owner "statics" "[Ljava/lang/Object;"
  , FLdcInt 1
  , FArrayLoad
  , FArrayStore
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 2
  , FLoadRef 0
  , FGetField owner "statics" "[Ljava/lang/Object;"
  , FLdcInt 2
  , FArrayLoad
  , FArrayStore
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 45
  , FArrayLoad
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "imports" "[Lghcjvm/rts/Info;"
  , FLdcInt 2
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedPrintWorkerResume :: FinishedMethod
expectedPrintWorkerResume = FinishedMethod drvPKey owner "b42" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 5 [MethodInfo 42 ReturnPoint "b42" 1 1 0 0 0 False] expectedPrintWorkerResumeCode

-- | The entered outer @THUNK@ body: allocate the inner @Thunk@
-- (capturing the RTS-staged word in bank lane 0) and tail-call
-- @unpackAppendCString#@ with the level prefix and the inner thunk.
-- The only @unpackAppendCString#@ dispatch in the whole chain, at
-- the unpack position; no reserve, push or pop.
expectedPrintOuterCode :: [FinishedOp]
expectedPrintOuterCode =
  [ FLabel "b43"
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 0
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 0
  , FArrayLoadLong
  , FArrayStoreLong
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 1
  , FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureWords" "([JI)[J"
  , FStoreRef 3
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FInvokeStatic "ghcjvm.rts.HeapClosureOps" "captureRefs" "([Ljava/lang/Object;I)[Ljava/lang/Object;"
  , FStoreRef 4
  , FNew "ghcjvm.rts.Thunk"
  , FDup
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 44
  , FArrayLoad
  , FLoadRef 3
  , FLoadRef 4
  , FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V"
  , FStoreRef 2
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 0
  , FGetField owner "statics" "[Ljava/lang/Object;"
  , FLdcInt 3
  , FArrayLoad
  , FArrayStore
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 1
  , FLoadRef 2
  , FArrayStore
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "imports" "[Lghcjvm/rts/Info;"
  , FLdcInt 1
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedPrintOuter :: FinishedMethod
expectedPrintOuter = FinishedMethod drvPKey owner "b43" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 5 [MethodInfo 43 Thunk "b43" 1 1 0 1 0 True] expectedPrintOuterCode

-- | The last level's @hPutStr2@ resume pops its frame and returns
-- the final @hPutStr2@ result with @Abi.RETURN@ as the empty driver
-- value. No import dispatch, no allocation.
expectedPrintHPutCode :: [FinishedOp]
expectedPrintHPutCode =
  [ FLabel "b45"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
  , FPop
  , FLdcInt 2
  , FIReturn
  ]

expectedPrintHPut :: FinishedMethod
expectedPrintHPut = FinishedMethod drvPKey owner "b45" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 45 ReturnPoint "b45" 1 0 1 0 0 False] expectedPrintHPutCode

-- | The entered inner @THUNK@ body: tail-call @itos@ with the
-- RTS-staged word (already in bank lane 0) and the @[]@ static. The
-- only @itos@ dispatch in the whole chain, at the itos position; no
-- allocation, no reserve, no push, no pop.
expectedPrintInnerCode :: [FinishedOp]
expectedPrintInnerCode =
  [ FLabel "b44"
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 0
  , FGetField owner "statics" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FArrayLoad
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

expectedPrintInner :: FinishedMethod
expectedPrintInner = FinishedMethod drvPKey owner "b44" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 44 Thunk "b44" 1 1 0 1 0 True] expectedPrintInnerCode

positiveDriverPrint :: IO Bool
positiveDriverPrint = do
  shapeOk <- assert "print driver proves its worker nest and print finale"
    (mainWMainProof docPrint drvPKey
      == Right (MainWMainProof [(wrunPKey, wwPIdent)] (WMainPrint expectedPrintFinale)))
  shapeOk2 <- assert "print finale proves its scope rows directly"
    (mainPrintFinaleProof docPrint drvPKey [wwPIdent] printTailExpr == Right expectedPrintFinale)
  shapeOk3 <- assert "print role keys match the coordinator role mapping"
    (mainPrintThunkKey drvPKey 1 "outer" == ridIdentity drvPOuterDecl
      && mainPrintThunkKey drvPKey 1 "inner" == ridIdentity drvPInnerDecl
      && mainPrintResumeKey drvPKey 1 "hput" == ridIdentity drvPHPutDecl)
  case lowerMainWMainMethods ctxPrint docHash srcHash docPrint drvPItem of
    Left err -> assert ("print lowering refused: " ++ err) False
    Right methods ->
      and <$> sequence
      [ assert "print driver mints the exact entry/resume/return/outer/inner chain field-for-field"
          (methods == [expectedPrintEntry, expectedPrintWorkerResume, expectedPrintHPut, expectedPrintOuter, expectedPrintInner])
      , assert "final hput resume returns Abi.RETURN with the last print result"
          (drop (length (codeAt 2 methods) - 2) (codeAt 2 methods) == [FLdcInt 2, FIReturn])
      , assert "private thunk bodies carry truthful capture rows"
          (infosAt 3 methods == [MethodInfo 43 Thunk "b43" 1 1 0 1 0 True]
            && infosAt 4 methods == [MethodInfo 44 Thunk "b44" 1 1 0 1 0 True])
      , assert "full dispatch agrees with the direct lowering"
          (lowerMainBindingMethod ctxPrint docHash srcHash docPrint drvPItem
            == Right [expectedPrintEntry, expectedPrintWorkerResume, expectedPrintHPut, expectedPrintOuter, expectedPrintInner])
      , assert "join re-derives every chain member"
          (and [ checkStmMainJoin ctxPrint docHash srcHash docPrint drvPItem m == Right ()
               | m <- [expectedPrintEntry, expectedPrintWorkerResume, expectedPrintHPut, expectedPrintOuter, expectedPrintInner] ])
      , assert "missing itos import declaration refuses with its exact message"
          (lowerMainBindingMethod ctxPrintNoItos docHash srcHash docPrint drvPItem
            == Left ("stm-main imported target has no declared import: " ++ LM.prettyIdentity itosKey))
      , assert "missing stdout static slot refuses with its exact message"
          (lowerMainBindingMethod ctxPrintNoStdout docHash srcHash docPrint drvPItem
            == Left ("stm-main print stdout has no proven static slot: " ++ LM.prettyIdentity stdoutKey))
      , assert "reentrant sat refuses the print shape as owed"
          (mainWMainProof docPrintBadSat drvPKey == Left (owedWMainMessage drvPKey))
      , pure shapeOk
      , pure shapeOk2
      , pure shapeOk3
      ]
  where
    printTailExpr = case drvPRhs of
      AstClosure _ _ _ _ (AstCase _ _ _ [AstAlt _ [wwB] nest]) _ _
        | binderIdent wwB == wwPIdent -> nest
      _ -> AstApp stubIdent []

-- | The discriminating laziness regression: the ignored-lazy-tail
-- scenario. If the first imported function (@itos@) raises while the
-- second (@unpackAppendCString#@) ignores its lazy tail, the source
-- prints normally without entering the first thunk -- so the driver
-- chain must never dispatch @itos@ or @unpackAppendCString#@
-- itself. This pins that structural property: per-method import
-- positions show @hPutStr2@ only in the driver resumes, @itos@ only
-- in the inner thunk body, @unpackAppendCString#@ only in the outer
-- thunk body, and heap @Thunk@s are born only where the source sats
-- allocate them. The companion strict-entering variant (whose outer
-- body scrutinizes the inner sat instead of passing it along) is
-- refused as owed by both the proof and the lowering.
positiveDriverPrintLazy :: IO Bool
positiveDriverPrintLazy = do
  lazyOk <- assert "driver chain dispatches only hPutStr2, thunk bodies only their own import"
    (case lowerMainWMainMethods ctxPrint docHash srcHash docPrint drvPItem of
      Right methods ->
        map importPositions methods == [[], [2], [], [1], [0]]
      _ -> False)
  allocOk <- assert "heap Thunks are born only at the source sat sites"
    (case lowerMainWMainMethods ctxPrint docHash srcHash docPrint drvPItem of
      Right methods ->
        map hasThunkNew methods == [False, True, False, True, False]
        && map hasCaptureInit methods == [False, True, False, True, False]
      _ -> False)
  strictOk <- assert "strict-entering outer body refuses the print shape as owed"
    (mainPrintFinaleProof docPrintStrictInner drvPKey [wwPIdent] strictTailExpr
      == Left (owedWMainMessage drvPKey))
  strictOk2 <- assert "strict-entering driver refuses the print shape as owed"
    (mainWMainProof docPrintStrictInner drvPKey == Left (owedWMainMessage drvPKey))
  strictOk3 <- assert "strict-entering lowering refuses the print shape as owed"
    (lowerMainBindingMethod ctxPrint docHash srcHash docPrintStrictInner drvPStrictInnerItem
      == Left (owedWMainMessage drvPKey))
  pure (lazyOk && allocOk && strictOk && strictOk2 && strictOk3)
  where
    importPositions method = collectOps (fmCode method)
      where
        collectOps (FGetField _ "imports" _ : FLdcInt pos : restOps) = pos : collectOps restOps
        collectOps (_ : restOps) = collectOps restOps
        collectOps [] = []
    hasThunkNew method = any isThunkBirth (fmCode method)
      where
        isThunkBirth (FNew "ghcjvm.rts.Thunk") = True
        isThunkBirth _ = False
    hasCaptureInit method =
      FInvokeSpecial "ghcjvm.rts.Thunk" "<init>" "(Lghcjvm/rts/Info;[J[Ljava/lang/Object;)V"
        `elem` fmCode method
    strictTailExpr = case drvPStrictInnerRhs of
      AstClosure _ _ _ _ (AstCase _ _ _ [AstAlt _ [wwB] nest]) _ _
        | binderIdent wwB == wwPIdent -> nest
      _ -> AstApp stubIdent []

-- | The print context without the @itos@ import declaration.
ctxPrintNoItos :: RefContext
ctxPrintNoItos = RefContext [unpackKey, hputKey, entryPKey]
  [nilKey, stdoutKey, trueKey, mainPKey]
  [(nilKey, RefConValue), (stdoutKey, RefCafCell), (trueKey, RefConValue), (mainPKey, RefAddressBytes)]
  [drvPEntryDecl, drvPResume1Decl, wrunPDecl, drvPOuterDecl, drvPInnerDecl, drvPHPutDecl]
  [ LM.Import unpackKey 2 ["addr", "lifted"] (Just ["lifted"])
  , LM.Import hputKey 4 ["lifted", "lifted", "lifted", "void"] (Just ["lifted"])
  ]
  [(unpackKey, 0), (hputKey, 1)]

-- | The print context without the @stdout@ static slot.
ctxPrintNoStdout :: RefContext
ctxPrintNoStdout = RefContext [itosKey, unpackKey, hputKey, entryPKey]
  [nilKey, trueKey, mainPKey]
  [(nilKey, RefConValue), (trueKey, RefConValue), (mainPKey, RefAddressBytes)]
  [drvPEntryDecl, drvPResume1Decl, wrunPDecl, drvPOuterDecl, drvPInnerDecl, drvPHPutDecl]
  [ LM.Import itosKey 2 ["int", "lifted"] (Just ["lifted"])
  , LM.Import unpackKey 2 ["addr", "lifted"] (Just ["lifted"])
  , LM.Import hputKey 4 ["lifted", "lifted", "lifted", "void"] (Just ["lifted"])
  ]
  [(itosKey, 0), (unpackKey, 1), (hputKey, 2)]

-- | The print driver with a reentrant (non-sat) inner closure: the
-- shape is no print finale, so the whole binding stays owed.
drvPBadSatRhs :: AstRhs
drvPBadSatRhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstCase (AstApp wrunPIdent [AstVar voidPrim, AstVar unitHashVar])
    (AstBinder wildPIdent [intRep] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt mkSoloCon) [AstBinder wwPIdent [intRep] Nothing]
      (AstLet False
        [AstBind (AstBinder satEvenIdent [lifted] Nothing)
          (AstClosure "updatable" "current" [wwPIdent] []
            (AstLet False
              [AstBind (AstBinder satOddIdent [lifted] Nothing)
                (AstClosure "reentrant" "current" [wwPIdent] []
                  (AstApp itosIdent [AstVar wwPIdent, AstVar nilIdent]) (Just [lifted]) Nothing)]
              (AstApp unpackIdent [AstVar mainPIdent, AstVar satOddIdent]))
            (Just [lifted]) Nothing)]
        (AstCase (AstApp hputIdent [AstVar stdoutIdent, AstVar satEvenIdent, AstVar trueIdent, AstVar voidPrim])
          (AstBinder dsPIdent [lifted] Nothing) (MultiAlt 1)
          [AstAlt (DataAlt mkSoloCon) [AstBinder ipvPIdent [lifted] Nothing]
            (AstCon unitHashCon [] [])]))])
  (Just []) Nothing

docPrintBadSat :: AstDoc
docPrintBadSat = AstDoc "2.2-draft" "main" "Main" []
  [wrunPItem, mainPItem, AstBindGroup False [AstBind (AstBinder drvPIdent [lifted] (Just True)) drvPBadSatRhs]] [] []
  [ entryPExtternal
  , unitHashExternal
  , itosExternal
  , unpackExternal
  , hputExternal
  , nilExternal
  , stdoutExternal
  , trueExternal
  ]

-- | The print driver whose outer sat body scrutinizes the inner sat
-- instead of passing it to @unpackAppendCString#@: the source enters
-- the inner closure strictly, so the shape is no lazy print finale
-- and the whole binding stays owed. This is the discriminating
-- counterpart to the ignored-lazy-tail regression: a callee that
-- ignores its tail never enters it, but a body that scrutinizes its
-- tail is strict and must not lower through the lazy lane.
drvPStrictInnerRhs :: AstRhs
drvPStrictInnerRhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstCase (AstApp wrunPIdent [AstVar voidPrim, AstVar unitHashVar])
    (AstBinder wildPIdent [intRep] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt mkSoloCon) [AstBinder wwPIdent [intRep] Nothing]
      (AstLet False
        [AstBind (AstBinder satEvenIdent [lifted] Nothing)
          (AstClosure "updatable" "current" [wwPIdent] []
            (AstLet False
              [AstBind (AstBinder satOddIdent [lifted] Nothing)
                (AstClosure "single-entry" "current" [wwPIdent] []
                  (AstApp itosIdent [AstVar wwPIdent, AstVar nilIdent]) (Just [lifted]) Nothing)]
              (AstCase (AstApp satOddIdent [])
                (AstBinder dsPIdent [lifted] Nothing) (MultiAlt 1)
                [AstAlt (DataAlt mkSoloCon) [AstBinder ipvPIdent [lifted] Nothing]
                  (AstApp unpackIdent [AstVar mainPIdent, AstVar satOddIdent])]))
            (Just [lifted]) Nothing)]
        (AstCase (AstApp hputIdent [AstVar stdoutIdent, AstVar satEvenIdent, AstVar trueIdent, AstVar voidPrim])
          (AstBinder dsPIdent [lifted] Nothing) (MultiAlt 1)
          [AstAlt (DataAlt mkSoloCon) [AstBinder ipvPIdent [lifted] Nothing]
            (AstCon unitHashCon [] [])]))])
  (Just []) Nothing

drvPStrictInnerItem :: AstItem
drvPStrictInnerItem = AstBindGroup False [AstBind (AstBinder drvPIdent [lifted] (Just True)) drvPStrictInnerRhs]

docPrintStrictInner :: AstDoc
docPrintStrictInner = AstDoc "2.2-draft" "main" "Main" []
  [wrunPItem, mainPItem, drvPStrictInnerItem] [] []
  [ entryPExtternal
  , unitHashExternal
  , itosExternal
  , unpackExternal
  , hputExternal
  , nilExternal
  , stdoutExternal
  , trueExternal
  ]

-- --------------------------------------- two-level print finale
--
-- A two-worker driver with a two-level print finale: the
-- discriminating savedW regression. The non-last @hPutStr2@ resume
-- pops the CURRENT frame's @N-i@ words (here @i=1@, @N=2@: the one
-- word the worker-final resume pushed), so its info row must carry
-- @savedW=1@; the reserve for the NEXT frame stays @0@. A row
-- carrying the stale next-frame count (@0@) fails the join, and an
-- async unwind through @Fiber.popFrameSlots@\/@snapAndPop@ would
-- misread the stack.
entryAKey :: LM.Identity
entryAKey = LM.Identity "binding" "main" "CatchStmEntry" "$wentryA" "v" Nothing Nothing

entryBKey :: LM.Identity
entryBKey = LM.Identity "binding" "main" "CatchStmEntry" "$wentryB" "v" Nothing Nothing

mainQIdent :: AstIdent
mainQIdent = topMain "mainQ"

mainQKey :: LM.Identity
mainQKey = topKey "mainQ"

mainQItem :: AstItem
mainQItem = AstString (AstBinder mainQIdent [addrRep] (Just True)) "7072696e7431"

satEven2Ident :: AstIdent
satEven2Ident = AstIdent BindingEntity Nothing Nothing "v" "satEven2" Nothing (Just 0)

satOdd2Ident :: AstIdent
satOdd2Ident = AstIdent BindingEntity Nothing Nothing "v" "satOdd2" Nothing (Just 0)

ipv2Ident :: AstIdent
ipv2Ident = AstIdent BindingEntity Nothing Nothing "v" "ipvP2" Nothing (Just 0)

drv2PIdent :: AstIdent
drv2PIdent = topMain "$wdrv2P"

drv2PKey :: LM.Identity
drv2PKey = topKey "$wdrv2P"

-- | One print level over its worker word: the sat-let pair around
-- one @hPutStr2@ case, ending in the given tail. Every callee is
-- the shared print import; only the word, sats, prefix and tail
-- vary per level.
printLevelTail :: AstIdent -> AstIdent -> AstIdent -> AstIdent -> AstIdent -> AstExpr -> AstExpr
printLevelTail ww satEven satOdd ipv prefix next =
  AstLet False
    [AstBind (AstBinder satEven [lifted] Nothing)
      (AstClosure "updatable" "current" [ww] []
        (AstLet False
          [AstBind (AstBinder satOdd [lifted] Nothing)
            (AstClosure "single-entry" "current" [ww] []
              (AstApp itosIdent [AstVar ww, AstVar nilIdent]) (Just [lifted]) Nothing)]
          (AstApp unpackIdent [AstVar prefix, AstVar satOdd]))
        (Just [lifted]) Nothing)]
    (AstCase (AstApp hputIdent [AstVar stdoutIdent, AstVar satEven, AstVar trueIdent, AstVar voidPrim])
      (AstBinder dsPIdent [lifted] Nothing) (MultiAlt 1)
      [AstAlt (DataAlt mkSoloCon) [AstBinder ipv [lifted] Nothing] next])

drv2PRhs :: AstRhs
drv2PRhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstCase (AstApp wrunAIdent [AstVar voidPrim, AstVar unitHashVar])
    (AstBinder wildAIdent [intRep] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt mkSoloCon) [AstBinder wwAIdent [intRep] Nothing]
      (AstCase (AstApp wrunBIdent [AstVar voidPrim, AstVar unitHashVar])
        (AstBinder wildBIdent [intRep] Nothing) (MultiAlt 0)
        [AstAlt (DataAlt mkSoloCon) [AstBinder wwBIdent [intRep] Nothing]
          (printLevelTail wwAIdent satEvenIdent satOddIdent ipvPIdent mainPIdent
            (printLevelTail wwBIdent satEven2Ident satOdd2Ident ipv2Ident mainQIdent
              (AstCon unitHashCon [] [])))])])
  (Just []) Nothing

drv2PItem :: AstItem
drv2PItem = AstBindGroup False [AstBind (AstBinder drv2PIdent [lifted] (Just True)) drv2PRhs]

docPrint2 :: AstDoc
docPrint2 = AstDoc "2.2-draft" "main" "Main" []
  [wrunAItem, wrunBItem, mainPItem, mainQItem, drv2PItem] [] []
  [ AstExternal entryAIdent 1 "function" "other" (Just [lifted]) Nothing
  , AstExternal entryBIdent 1 "function" "other" (Just [lifted]) Nothing
  , unitHashExternal
  , itosExternal
  , unpackExternal
  , hputExternal
  , nilExternal
  , stdoutExternal
  , trueExternal
  ]

drv2PEntryDecl :: RefInfoDecl
drv2PEntryDecl = RefInfoDecl drv2PKey Function 1 61 "b61"

drv2PResume1Decl :: RefInfoDecl
drv2PResume1Decl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "$wdrv2P" "v" Nothing (Just "resume-1"))
  ReturnPoint 1 62 "b62"

drv2PResume2Decl :: RefInfoDecl
drv2PResume2Decl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "$wdrv2P" "v" Nothing (Just "resume-2"))
  ReturnPoint 1 63 "b63"

drv2POuter1Decl :: RefInfoDecl
drv2POuter1Decl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "$wdrv2P" "v" Nothing (Just "print-1-outer"))
  Thunk 0 64 "b64"

drv2PInner1Decl :: RefInfoDecl
drv2PInner1Decl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "$wdrv2P" "v" Nothing (Just "print-1-inner"))
  Thunk 0 65 "b65"

drv2PHPut1Decl :: RefInfoDecl
drv2PHPut1Decl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "$wdrv2P" "v" Nothing (Just "print-1-hput"))
  ReturnPoint 1 66 "b66"

drv2POuter2Decl :: RefInfoDecl
drv2POuter2Decl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "$wdrv2P" "v" Nothing (Just "print-2-outer"))
  Thunk 0 67 "b67"

drv2PInner2Decl :: RefInfoDecl
drv2PInner2Decl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "$wdrv2P" "v" Nothing (Just "print-2-inner"))
  Thunk 0 68 "b68"

drv2PHPut2Decl :: RefInfoDecl
drv2PHPut2Decl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "$wdrv2P" "v" Nothing (Just "print-2-hput"))
  ReturnPoint 1 69 "b69"

ctxPrint2 :: RefContext
ctxPrint2 = RefContext [itosKey, unpackKey, hputKey, entryAKey, entryBKey]
  [nilKey, stdoutKey, trueKey, mainPKey, mainQKey]
  [(nilKey, RefConValue), (stdoutKey, RefCafCell), (trueKey, RefConValue)
  , (mainPKey, RefAddressBytes), (mainQKey, RefAddressBytes)]
  [drv2PEntryDecl, drv2PResume1Decl, drv2PResume2Decl, wrunADecl, wrunBDecl
  , drv2POuter1Decl, drv2PInner1Decl, drv2PHPut1Decl
  , drv2POuter2Decl, drv2PInner2Decl, drv2PHPut2Decl]
  [ LM.Import itosKey 2 ["int", "lifted"] (Just ["lifted"])
  , LM.Import unpackKey 2 ["addr", "lifted"] (Just ["lifted"])
  , LM.Import hputKey 4 ["lifted", "lifted", "lifted", "void"] (Just ["lifted"])
  ]
  [(itosKey, 0), (unpackKey, 1), (hputKey, 2)]

expectedPrintFinale2 :: MainPrintFinale
expectedPrintFinale2 = MainPrintFinale itosIdent unpackIdent hputIdent nilIdent stdoutIdent trueIdent
  [ MainPrintLevel wwAIdent mainPIdent satEvenIdent satOddIdent ipvPIdent
  , MainPrintLevel wwBIdent mainQIdent satEven2Ident satOdd2Ident ipv2Ident
  ]

positiveDriverPrintTwoLevel :: IO Bool
positiveDriverPrintTwoLevel =
  case lowerMainWMainMethods ctxPrint2 docHash srcHash docPrint2 drv2PItem of
    Left err -> assert ("two-level print lowering refused: " ++ err) False
    Right methods -> and <$> sequence
      [ assert "two-level print proves its worker nest and print finale"
          (mainWMainProof docPrint2 drv2PKey
            == Right (MainWMainProof [(wrunAKey, wwAIdent), (wrunBKey, wwBIdent)]
              (WMainPrint expectedPrintFinale2)))
      , assert "two-level print mints entry, two resumes and three rows per level"
          (length methods == 9)
      , assert "non-last hput savedW counts the CURRENT frame words (N-i = 1)"
          (infosAt 3 methods == [MethodInfo 66 ReturnPoint "b66" 1 0 1 1 0 False])
      , assert "worker-final resume savedW counts its incoming frame words"
          (infosAt 2 methods == [MethodInfo 63 ReturnPoint "b63" 1 1 0 1 0 False])
      , assert "last hput resume carries no frame words"
          (infosAt 6 methods == [MethodInfo 69 ReturnPoint "b69" 1 0 1 0 0 False])
      , assert "private thunk bodies carry truthful capture rows"
          (infosAt 4 methods == [MethodInfo 64 Thunk "b64" 1 1 0 1 0 True]
            && infosAt 5 methods == [MethodInfo 65 Thunk "b65" 1 1 0 1 0 True]
            && infosAt 7 methods == [MethodInfo 67 Thunk "b67" 1 1 0 1 0 True]
            && infosAt 8 methods == [MethodInfo 68 Thunk "b68" 1 1 0 1 0 True])
      , assert "non-last hput reserves only the NEXT frame (kept count 0)"
          (take 5 (codeAt 3 methods)
            == [ FLabel "b66", FLoadRef 1, FLdcInt 0, FLdcInt 1
               , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z" ])
      , assert "non-last hput pops its one frame word and pushes none"
          (countOp (FInvokeVirtual "ghcjvm.rts.Fiber" "popW" "()J") (codeAt 3 methods) == 1
            && not (FInvokeVirtual "ghcjvm.rts.Fiber" "pushW" "(J)V" `elem` codeAt 3 methods))
      , assert "stale next-frame savedW no longer joins"
          (case staleHput1 methods of
            Just sm -> isLeft (checkStmMainJoin ctxPrint2 docHash srcHash docPrint2 drv2PItem sm)
            Nothing -> False)
      , assert "driver chain dispatches only hPutStr2, thunk bodies only their own import"
          (map importPositions methods == [[], [], [2], [2], [1], [0], [], [1], [0]])
      , assert "heap Thunks are born only at the source sat sites"
          (map hasThunkNew methods == [False, False, True, True, True, False, False, True, False])
      , assert "print role keys match the coordinator role mapping"
          (mainPrintThunkKey drv2PKey 1 "outer" == ridIdentity drv2POuter1Decl
            && mainPrintThunkKey drv2PKey 1 "inner" == ridIdentity drv2PInner1Decl
            && mainPrintResumeKey drv2PKey 1 "hput" == ridIdentity drv2PHPut1Decl
            && mainPrintThunkKey drv2PKey 2 "outer" == ridIdentity drv2POuter2Decl
            && mainPrintThunkKey drv2PKey 2 "inner" == ridIdentity drv2PInner2Decl
            && mainPrintResumeKey drv2PKey 2 "hput" == ridIdentity drv2PHPut2Decl
            && mainDriverResumeKey drv2PKey 1 == ridIdentity drv2PResume1Decl
            && mainDriverResumeKey drv2PKey 2 == ridIdentity drv2PResume2Decl)
      , assert "join re-derives every chain member"
          (and [ checkStmMainJoin ctxPrint2 docHash srcHash docPrint2 drv2PItem m == Right ()
               | m <- methods ])
      ]
  where
    staleHput1 ms = case take 1 (drop 3 ms) of
      [m] -> Just (m { fmInfos = [MethodInfo 66 ReturnPoint "b66" 1 0 1 0 0 False] })
      _ -> Nothing
    importPositions method = collectOps (fmCode method)
      where
        collectOps (FGetField _ "imports" _ : FLdcInt pos : restOps) = pos : collectOps restOps
        collectOps (_ : restOps) = collectOps restOps
        collectOps [] = []
    hasThunkNew method = any isThunkBirth (fmCode method)
      where
        isThunkBirth (FNew "ghcjvm.rts.Thunk") = True
        isThunkBirth _ = False
    countOp op = length . filter (== op)

-- --------------------------------------- print contract projection
--
-- The two pure producer projections over the one-level print driver:
-- the import contracts pin each proven triple field-for-field, the
-- static keys pin the nil\/stdout\/true plus prefix order, and the
-- refusal table pins forged external rows and unknown driver keys to
-- the existing owed message.

-- | The one-level print driver with caller-supplied externals, so
-- forged rows exercise the proof gates without touching the shared
-- fixture.
docPrintWithExternals :: [AstExternal] -> AstDoc
docPrintWithExternals exts = AstDoc "2.2-draft" "main" "Main" []
  [wrunPItem, mainPItem, drvPItem] [] [] exts

-- | The print driver with the @itos@ external row forged: arity 3,
-- wrong representations, and a missing result in turn.
docPrintForgedArity :: AstDoc
docPrintForgedArity = docPrintWithExternals
  [ entryPExtternal
  , unitHashExternal
  , AstExternal itosIdent 3 "function" "other" (Just [lifted]) Nothing
  , unpackExternal
  , hputExternal
  , nilExternal
  , stdoutExternal
  , trueExternal
  ]

docPrintForgedReps :: AstDoc
docPrintForgedReps = docPrintWithExternals
  [ entryPExtternal
  , unitHashExternal
  , AstExternal itosIdent 2 "function" "other" (Just [intRep]) Nothing
  , unpackExternal
  , hputExternal
  , nilExternal
  , stdoutExternal
  , trueExternal
  ]

docPrintForgedResult :: AstDoc
docPrintForgedResult = docPrintWithExternals
  [ entryPExtternal
  , unitHashExternal
  , AstExternal itosIdent 2 "function" "other" Nothing Nothing
  , unpackExternal
  , hputExternal
  , nilExternal
  , stdoutExternal
  , trueExternal
  ]

-- | An unrelated top-level binding reusing the driver-scope @satEven@
-- local identity (ord 0) with an @int@ representation: Export clears
-- local ordinals before each top-level RHS, so real documents collide
-- like this. The projection reads the selected driver proof scope
-- only, so this collision must not move the driver's contracts (the
-- old whole-document binder scan refused them as owed here).
collisionIdent :: AstIdent
collisionIdent = topMain "collision"

collisionItem :: AstItem
collisionItem = AstBindGroup False [AstBind (AstBinder collisionIdent [lifted] (Just True))
  (AstClosure "reentrant" "dont-care" [] [AstBinder satEvenIdent [intRep] Nothing]
    (AstApp entryPIdent [AstVar voidPrim]) (Just [lifted]) Nothing)]

docPrintCollision :: AstDoc
docPrintCollision = AstDoc "2.2-draft" "main" "Main" []
  [wrunPItem, mainPItem, drvPItem, collisionItem] [] []
  [ entryPExtternal
  , unitHashExternal
  , itosExternal
  , unpackExternal
  , hputExternal
  , nilExternal
  , stdoutExternal
  , trueExternal
  ]

positivePrintContracts :: IO Bool
positivePrintContracts = and <$> sequence
  [ assert "print contracts project the proven itos/unpack/hPutStr2 triples"
      (printCallImportContracts docPrint drvPKey == Right
        [ (itosIdent, 2, ["int", "lifted"], ["lifted"])
        , (unpackIdent, 2, ["addr", "lifted"], ["lifted"])
        , (hputIdent, 4, ["lifted", "lifted", "lifted", "void"], ["lifted"])
        ])
  , assert "print static keys project nil, stdout, true and the level prefix"
      (printValueStaticKeys docPrint drvPKey
        == Right [nilKey, stdoutKey, trueKey, mainPKey])
  , assert "unrelated RHS reusing a driver local with a different rep leaves contracts unchanged"
      (printCallImportContracts docPrintCollision drvPKey
        == printCallImportContracts docPrint drvPKey
        && printCallImportContracts docPrintCollision drvPKey == Right
        [ (itosIdent, 2, ["int", "lifted"], ["lifted"])
        , (unpackIdent, 2, ["addr", "lifted"], ["lifted"])
        , (hputIdent, 4, ["lifted", "lifted", "lifted", "void"], ["lifted"])
        ])
  , assert "unrelated RHS reusing a driver local with a different rep leaves static keys unchanged"
      (printValueStaticKeys docPrintCollision drvPKey
        == Right [nilKey, stdoutKey, trueKey, mainPKey])
  , assert "forged itos arity refuses the contracts as owed"
      (printCallImportContracts docPrintForgedArity drvPKey
        == Left (owedWMainMessage drvPKey))
  , assert "forged itos representations refuse the contracts as owed"
      (printCallImportContracts docPrintForgedReps drvPKey
        == Left (owedWMainMessage drvPKey))
  , assert "missing itos result refuses the contracts as owed"
      (printCallImportContracts docPrintForgedResult drvPKey
        == Left (owedWMainMessage drvPKey))
  , assert "forged itos arity refuses the static keys as owed"
      (printValueStaticKeys docPrintForgedArity drvPKey
        == Left (owedWMainMessage drvPKey))
  , assert "unknown driver key refuses the contracts as owed"
      (printCallImportContracts docPrint ghostKey
        == Left (owedWMainMessage ghostKey))
  , assert "unknown driver key refuses the static keys as owed"
      (printValueStaticKeys docPrint ghostKey
        == Left (owedWMainMessage ghostKey))
  ]

-- --------------------------------------- unit continuation

-- | The unit continuation over the proven two-level driver with a
-- direct owned tail: @main1@ cases on the driver application with
-- the unit alternative and jumps to the owned void-only target.
main1DirectRhs :: AstRhs
main1DirectRhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstCase (AstApp drvIdent [AstVar voidPrim])
    (AstBinder wwIdent [] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt unitHashCon) [] (AstApp doneStepIdent [AstVar voidPrim])])
  (Just [lifted]) Nothing

main1DirectItem :: AstItem
main1DirectItem = AstBindGroup False [AstBind (AstBinder main1Ident [lifted] (Just True)) main1DirectRhs]

docMain1Direct :: AstDoc
docMain1Direct = AstDoc "2.2-draft" "main" "Main" []
  [wrunAItem, wrunBItem, drvItem, main1DirectItem, doneStepItem] [] []
  [ AstExternal entryAIdent 1 "function" "other" (Just [lifted]) Nothing
  , AstExternal entryBIdent 1 "function" "other" (Just [lifted]) Nothing
  , unitHashExternal
  , printTargetExternal
  ]

main1EntryDecl :: RefInfoDecl
main1EntryDecl = RefInfoDecl main1Key Function 1 51 "b51"

main1ResumeDecl :: RefInfoDecl
main1ResumeDecl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "main1" "v" Nothing (Just "resume"))
  ReturnPoint 1 52 "b52"

ctxMain1Direct :: RefContext
ctxMain1Direct = RefContext [] [] []
  [main1EntryDecl, drvEntryDecl, wrunADecl, wrunBDecl, drvResume1Decl, drvResume2Decl
  , main1ResumeDecl, doneStepDecl] [] []

expectedMain1EntryCode :: [FinishedOp]
expectedMain1EntryCode =
  [ FLabel "b51"
  , FLoadRef 1
  , FLdcInt 0
  , FLdcInt 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
  , FIfNe "b51_ok"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  , FLabel "b51_ok"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 52
  , FArrayLoad
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 41
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedMain1Entry :: FinishedMethod
expectedMain1Entry = FinishedMethod main1Key owner "b51" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 51 Function "b51" 1 0 0 0 0 False] expectedMain1EntryCode

expectedMain1ResumeDirectCode :: [FinishedOp]
expectedMain1ResumeDirectCode =
  [ FLabel "b52"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
  , FPop
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 24
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedMain1ResumeDirect :: FinishedMethod
expectedMain1ResumeDirect = FinishedMethod main1Key owner "b52" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 52 ReturnPoint "b52" 1 0 0 0 0 False] expectedMain1ResumeDirectCode

positiveMain1Direct :: IO Bool
positiveMain1Direct = do
  shapeOk <- assert "main1 proves its driver and direct owned tail"
    (mainMain1Proof docMain1Direct main1Key
      == Right (MainMain1Proof drvKey (Main1TailOwned doneStepKey 1)))
  shapeOk2 <- assert "main1 selects the unit shape and its resume key matches the role mapping"
    (mainMain1Shape docMain1Direct main1Key
      && mainMain1ResumeKey main1Key == ridIdentity main1ResumeDecl)
  case lowerMainMain1Methods ctxMain1Direct docHash srcHash docMain1Direct main1DirectItem of
    Left err -> assert ("main1 lowering refused: " ++ err) False
    Right methods -> and <$> sequence
      [ assert "main1 mints the exact entry/resume pair field-for-field"
          (methods == [expectedMain1Entry, expectedMain1ResumeDirect])
      , assert "entry enters the proven driver through the owned window"
          (FLdcInt 41 `elem` codeAt 0 methods
            && FGetField owner "infos" "[Lghcjvm/rts/Info;" `elem` codeAt 0 methods)
      , assert "resume jumps to the owned void-only target and returns CONTINUE"
          (FLdcInt 24 `elem` codeAt 1 methods
            && drop (length (codeAt 1 methods) - 2) (codeAt 1 methods) == [FLdcInt 0, FIReturn])
      , assert "full dispatch agrees with the direct lowering"
          (lowerMainBindingMethod ctxMain1Direct docHash srcHash docMain1Direct main1DirectItem
            == Right [expectedMain1Entry, expectedMain1ResumeDirect])
      , assert "join re-derives every pair member"
          (and [ checkStmMainJoin ctxMain1Direct docHash srcHash docMain1Direct main1DirectItem m == Right ()
               | m <- [expectedMain1Entry, expectedMain1ResumeDirect] ])
      , pure shapeOk
      , pure shapeOk2
      ]

-- --------------------------------------- coordinator join wiring

-- | The placed triples the coordinator derives for the direct unit
-- continuation: one single-method entry per binding, so 'refDeclFor'
-- resolves each declaration exactly.
joinTriples :: [(LM.Identity, Integer, [MethodInfo])]
joinTriples =
  [ (main1Key, 51, [MethodInfo 51 Function "b51" 1 0 0 0 0 False])
  , (drvKey, 41, [MethodInfo 41 Function "b41" 1 0 0 0 0 False])
  , (doneStepKey, 24, [MethodInfo 24 Function "b24" 1 0 0 0 0 False])
  ]

-- | The coordinator-owned Main join path for the direct unit
-- continuation: the join context resolves the entry declaration plus
-- the proven driver, owned-tail target and resume declarations (the
-- driver declaration was missing before this slice, so the lowering
-- below refused with a contradiction); the tables-carrying attempt
-- lowers the exact entry/resume pair over the validated empty
-- tables; a disagreeing constructor table contradicts the join
-- instead of resolving an index; and the With join re-derives every
-- pair member.
positiveMainJoinTables :: IO Bool
positiveMainJoinTables = and <$> sequence
  [ assert "main1 join context resolves entry, driver, target and resume decls"
      (case mainJoinContext docMain1Direct [] [] joinTriples main1Key of
        Right (ctx, item) -> item == main1DirectItem
          && rcDecls ctx == [main1EntryDecl, drvEntryDecl, doneStepDecl, main1ResumeDecl]
        Left _ -> False)
  , case mainAttempt docMain1Direct [] [] [] joinTriples (main1Key, 51, [MethodInfo 51 Function "b51" 1 0 0 0 0 False]) docHash srcHash of
      Just (Right methods) -> assert "main1 attempt lowers the exact pair through validated tables"
        (methods == [expectedMain1Entry, expectedMain1ResumeDirect])
      _ -> assert "main1 attempt lowers the exact pair through validated tables" False
  , case mainAttempt docMain1Direct [] [] unitTable joinTriples (main1Key, 51, [MethodInfo 51 Function "b51" 1 0 0 0 0 False]) docHash srcHash of
      Just (Left (RefJoinContradiction _)) -> assert "tables disagreement contradicts the join" True
      _ -> assert "tables disagreement contradicts the join" False
  , case (mainJoinContext docMain1Direct [] [] joinTriples main1Key, mkMainTables docMain1Direct []) of
      (Right (ctx, _), Right mctx) -> assert "With join re-derives every pair member"
        (and [ checkStmMainJoinWith ctx mctx docHash srcHash docMain1Direct main1DirectItem m == Right ()
             | m <- [expectedMain1Entry, expectedMain1ResumeDirect] ])
      _ -> assert "With join re-derives every pair member" False
  ]

-- --------------------------------- cross-family discrimination
--
-- The installed args program
-- (@tests/e2e/fixtures-finished-method/native-args@: @main = mapM_
-- putStrLn =<< getArgs@) is not a Main-family document: its @$wmain@
-- cases on the imported allocation call (never an owned worker), its
-- list loop is self-recursive, and its unit continuation cases on the
-- non-driver. The old driver header claimed @$wmain@ from the buried
-- owned reference alone, engaging the Main lane and converting the
-- precise nested-case producer refusal into a spurious contradiction.
-- These impostors mirror that document's essentials: no Main shape
-- engages them, while every genuine family still engages through the
-- same gates.

-- | Impostor driver: one erased formal, case body, empty result reps
-- -- but the top scrutinee applies the imported helper (the args
-- program scrutinizes its allocation call), with an owned Main
-- reference buried in the tail.
argsWMainIdent :: AstIdent
argsWMainIdent = topMain "$argsWMain"

argsWMainKey :: LM.Identity
argsWMainKey = topKey "$argsWMain"

argsWMainRhs :: AstRhs
argsWMainRhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstCase (AstApp entryAIdent [AstVar voidPrim])
    (AstBinder wild1Ident [intRep] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt mkSoloCon) [AstBinder ww2Ident [intRep] Nothing]
      (AstApp argsMain2Ident [AstVar voidPrim])])
  (Just []) Nothing

argsWMainItem :: AstItem
argsWMainItem = AstBindGroup False [AstBind (AstBinder argsWMainIdent [lifted] (Just True)) argsWMainRhs]

-- | Impostor continuation: the lifted\/erased formal pair over a case
-- on the formal -- but the only owned reference is the binding itself
-- (the args loop recurses), and no case scrutinizes an owned worker.
argsMain2Ident :: AstIdent
argsMain2Ident = topMain "argsMain2"

argsMain2Key :: LM.Identity
argsMain2Key = topKey "argsMain2"

argsMain2Rhs :: AstRhs
argsMain2Rhs = AstClosure "reentrant" "dont-care" [] [dsBinder, void0]
  (AstCase (AstApp dsIdent []) (AstBinder wildIdent [lifted] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt mkSoloCon) [AstBinder ww2Ident [intRep] Nothing]
      (AstApp argsMain2Ident [AstVar dsIdent, AstVar voidPrim])])
  (Just [lifted]) Nothing

argsMain2Item :: AstItem
argsMain2Item = AstBindGroup False [AstBind (AstBinder argsMain2Ident [lifted] (Just True)) argsMain2Rhs]

-- | Impostor unit: the exact unit spine over the impostor driver. The
-- header still classifies it (as it does the bad-driver fragment the
-- proof refuses), but dispatch never engages a unit whose driver is
-- not a driver.
argsMain1Ident :: AstIdent
argsMain1Ident = topMain "argsMain1"

argsMain1Key :: LM.Identity
argsMain1Key = topKey "argsMain1"

argsMain1Rhs :: AstRhs
argsMain1Rhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstCase (AstApp argsWMainIdent [AstVar voidPrim])
    (AstBinder wwIdent [] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt unitHashCon) [] (AstApp stubIdent [])])
  (Just [lifted]) Nothing

argsMain1Item :: AstItem
argsMain1Item = AstBindGroup False [AstBind (AstBinder argsMain1Ident [lifted] (Just True)) argsMain1Rhs]

docArgsFamily :: AstDoc
docArgsFamily = AstDoc "2.2-draft" "main" "Main" [] [argsWMainItem, argsMain2Item, argsMain1Item] [] [] []

positiveMainCrossFamily :: IO Bool
positiveMainCrossFamily = and <$> sequence
  [ assert "alloca-scrutinee case is not a sequencing driver"
      (classifyMainBinding docArgsFamily argsWMainKey
        == Left "stm-main entry body matches no Main family")
  , assert "alloca-scrutinee case selects no driver shape"
      (not (mainWMainShape docArgsFamily argsWMainKey))
  , assert "self-recursive loop scrutinizes no Main worker"
      (classifyMainBinding docArgsFamily argsMain2Key
        == Left "stm-main run continuation scrutinizes no Main worker")
  , assert "self-recursive loop selects no continuation shape"
      (not (mainRunContinuationShape docArgsFamily argsMain2Key))
  , assert "unit over a non-driver keeps its header classification"
      (classifyMainBinding docArgsFamily argsMain1Key == Right KindMain1Unit)
  , assert "unit over a non-driver selects no unit shape"
      (not (mainMain1Shape docArgsFamily argsMain1Key))
  , assert "genuine driver still engages through the same gate"
      (mainWMainShape docDriver2 drvKey)
  , assert "genuine unit still engages through the same gate"
      (mainMain1Shape docMain1Direct main1Key)
  , assert "genuine continuation still engages through the same gate"
      (mainRunContinuationShape docContImport runSuccess1Key)
  ]

-- --------------------------------------- unit nullary rebuild

-- | The source-declared nullary constructor the unit alternative
-- rebuilds under the erased @MkSolo#@ wrapper.
unitConIdent :: AstIdent
unitConIdent = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Tuple") "d" "()" Nothing Nothing

unitConKey :: LM.Identity
unitConKey = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Tuple" "()" "d" Nothing Nothing

-- | The @()@ value as referenced in expression position: a nullary
-- constructor is a variable, never a nested @AstCon@ argument (field
-- for field from the capture: binding entity, @v@ namespace).
unitConVar :: AstIdent
unitConVar = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Tuple") "v" "()" Nothing Nothing

unitConTable :: AstConstructor
unitConTable = AstConstructor unitConIdent
  (AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Tuple" Nothing Nothing)
  0 0 (FieldReps [])

-- | The unit continuation with the nullary rebuild tail.
main1UnitRhs :: AstRhs
main1UnitRhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstCase (AstApp drvIdent [AstVar voidPrim])
    (AstBinder wwIdent [] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt unitHashCon) [] (AstCon mkSoloCon [AstVar unitConVar] [])])
  (Just [lifted]) Nothing

main1UnitItem :: AstItem
main1UnitItem = AstBindGroup False [AstBind (AstBinder main1Ident [lifted] (Just True)) main1UnitRhs]

docMain1Unit :: AstDoc
docMain1Unit = AstDoc "2.2-draft" "main" "Main" []
  [wrunAItem, wrunBItem, drvItem, main1UnitItem] [unitConTable] []
  [ AstExternal entryAIdent 1 "function" "other" (Just [lifted]) Nothing
  , AstExternal entryBIdent 1 "function" "other" (Just [lifted]) Nothing
  , unitHashExternal
  , printTargetExternal
  ]

unitTable :: [LM.Constructor]
unitTable = [LM.Constructor unitConKey 0 []]

ctxMain1Unit :: RefContext
ctxMain1Unit = RefContext [] [] []
  [main1EntryDecl, drvEntryDecl, wrunADecl, wrunBDecl, drvResume1Decl, drvResume2Decl
  , main1ResumeDecl] [] []

expectedMain1ResumeUnitCode :: [FinishedOp]
expectedMain1ResumeUnitCode =
  [ FLabel "b52"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
  , FPop
  , FNew "ghcjvm.rts.Con$C0"
  , FDup
  , FLoadRef 0
  , FGetField owner "cons" "[Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FArrayLoad
  , FInvokeSpecial "ghcjvm.rts.Con$C0" "<init>" "(Lghcjvm/rts/Info;)V"
  , FLoadRef 1
  , FLdcLong 8
  , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V"
  , FStoreRef 2
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 2
  , FArrayStore
  , FLdcInt 2
  , FIReturn
  ]

expectedMain1ResumeUnit :: FinishedMethod
expectedMain1ResumeUnit = FinishedMethod main1Key owner "b52" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 3 [MethodInfo 52 ReturnPoint "b52" 1 0 0 0 0 False] expectedMain1ResumeUnitCode

positiveMain1Unit :: IO Bool
positiveMain1Unit = do
  shapeOk <- assert "main1 proves its driver and nullary rebuild tail"
    (mainMain1Proof docMain1Unit main1Key
      == Right (MainMain1Proof drvKey (Main1TailUnit unitConIdent)))
  tablesOk <- case mkMainTables docMain1Unit unitTable of
    Left err -> assert ("unit table agreement refused: " ++ err) False
    Right mctx -> and <$> sequence
      [ case lowerMainMain1MethodsWith ctxMain1Unit mctx docHash srcHash docMain1Unit main1UnitItem of
          Left err -> assert ("main1 rebuild lowering refused: " ++ err) False
          Right methods -> and <$> sequence
            [ assert "main1 mints the exact entry/resume pair field-for-field"
                (methods == [expectedMain1Entry, expectedMain1ResumeUnit])
            , assert "rebuild resume allocates Con$C0 over the table-resolved cons window"
                (FNew "ghcjvm.rts.Con$C0" `elem` codeAt 1 methods
                  && FInvokeSpecial "ghcjvm.rts.Con$C0" "<init>" "(Lghcjvm/rts/Info;)V" `elem` codeAt 1 methods)
            , assert "rebuild resume charges 8 B, roots r[0] and returns Abi.RETURN 2"
                (FLdcLong 8 `elem` codeAt 1 methods
                  && FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;" `elem` codeAt 1 methods
                  && drop (length (codeAt 1 methods) - 2) (codeAt 1 methods) == [FLdcInt 2, FIReturn])
            , assert "full With dispatch agrees with the direct lowering"
                (lowerMainBindingMethodWith ctxMain1Unit mctx docHash srcHash docMain1Unit main1UnitItem
                  == Right [expectedMain1Entry, expectedMain1ResumeUnit])
            , assert "With join re-derives every pair member"
                (and [ checkStmMainJoinWith ctxMain1Unit mctx docHash srcHash docMain1Unit main1UnitItem m == Right ()
                     | m <- [expectedMain1Entry, expectedMain1ResumeUnit] ])
            ]
      , assert "table-free entrypoint reports the tables message"
          (lowerMainMain1Methods ctxMain1Unit docHash srcHash docMain1Unit main1UnitItem
            == Left (mainMain1TablesMessage main1Key))
      ]
  pure (shapeOk && tablesOk)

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
      (all mainDocumentHasNoPrimops
        [docWrun, docMain, docMain6, docFwd, docContImport, docContOwned, docContOwed
        , docDriver, docUnit, docCon, docWrunDWB, docWrunOneFormal, docWrites
        , docModule, docModuleOneArg, docTrNameSTwoArg
        , docMain1Print, docMain1BadDrv, docRealTables, docArgsFamily])
  , assert "offender list is empty on every synthetic document"
      (all (== []) (map mainPrimopOffenders
        [docWrun, docMain, docMain6, docFwd, docContImport, docContOwned, docContOwed
        , docDriver, docUnit, docCon, docWrunDWB, docWrunOneFormal, docWrites
        , docModule, docModuleOneArg, docTrNameSTwoArg
        , docMain1Print, docMain1BadDrv, docRealTables, docArgsFamily]))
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
  , assert "join re-derives the wrun import method"
      (checkStmMainJoin ctxWrun docHash srcHash docWrun wrunItem expectedWrun == Right ())
  , assert "join re-derives the run forward method"
      (checkStmMainJoin ctxFwd docHash srcHash docFwd runSuccessItem expectedFwd == Right ())
  , assert "join refuses a method for an owed driver"
      (checkStmMainJoin ctxMain docHash srcHash docDriver wmainItem expectedMain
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
    tampered = expectedMain { fmCode = totalInit (fmCode expectedMain) ++ [FLdcInt 1, FIReturn] }

-- ----------------- remaining real wrappers: Discards/Writes/Bypass
--
-- The three remaining production wrappers keep the exact spine of
-- @$wrunSuccess@ (two erased formals, direct saturated application of
-- the declared handler entry to @void#@, @int@ result) under their
-- real scenario identities.
entryHDIdent :: AstIdent
entryHDIdent = AstIdent BindingEntity (Just "main") (Just "CatchStmEntry") "v" "$wentryHandlerDiscards" Nothing Nothing

entryHDKey :: LM.Identity
entryHDKey = LM.Identity "binding" "main" "CatchStmEntry" "$wentryHandlerDiscards" "v" Nothing Nothing

entryHDExternal :: AstExternal
entryHDExternal = AstExternal entryHDIdent 1 "function" "other" (Just [lifted]) Nothing

wrunDIdent :: AstIdent
wrunDIdent = topMain "$wrunDiscards"

wrunDKey :: LM.Identity
wrunDKey = topKey "$wrunDiscards"

wrunDItem :: AstItem
wrunDItem = AstBindGroup False [AstBind (AstBinder wrunDIdent [lifted] (Just True))
  (AstClosure "reentrant" "dont-care" [] [void0, void1]
    (AstApp entryHDIdent [AstVar voidPrim]) (Just [intRep]) Nothing)]

entryHWIdent :: AstIdent
entryHWIdent = AstIdent BindingEntity (Just "main") (Just "CatchStmEntry") "v" "$wentryHandlerWrites" Nothing Nothing

entryHWKey :: LM.Identity
entryHWKey = LM.Identity "binding" "main" "CatchStmEntry" "$wentryHandlerWrites" "v" Nothing Nothing

entryHWExternal :: AstExternal
entryHWExternal = AstExternal entryHWIdent 1 "function" "other" (Just [lifted]) Nothing

wrunWIdent :: AstIdent
wrunWIdent = topMain "$wrunWrites"

wrunWKey :: LM.Identity
wrunWKey = topKey "$wrunWrites"

wrunWItem :: AstItem
wrunWItem = AstBindGroup False [AstBind (AstBinder wrunWIdent [lifted] (Just True))
  (AstClosure "reentrant" "dont-care" [] [void0, void1]
    (AstApp entryHWIdent [AstVar voidPrim]) (Just [intRep]) Nothing)]

entryRBIdent :: AstIdent
entryRBIdent = AstIdent BindingEntity (Just "main") (Just "CatchStmEntry") "v" "$wentryRetryBypass" Nothing Nothing

entryRBKey :: LM.Identity
entryRBKey = LM.Identity "binding" "main" "CatchStmEntry" "$wentryRetryBypass" "v" Nothing Nothing

entryRBExternal :: AstExternal
entryRBExternal = AstExternal entryRBIdent 1 "function" "other" (Just [lifted]) Nothing

wrunByIdent :: AstIdent
wrunByIdent = topMain "$wrunBypass"

wrunByKey :: LM.Identity
wrunByKey = topKey "$wrunBypass"

wrunByItem :: AstItem
wrunByItem = AstBindGroup False [AstBind (AstBinder wrunByIdent [lifted] (Just True))
  (AstClosure "reentrant" "dont-care" [] [void0, void1]
    (AstApp entryRBIdent [AstVar voidPrim]) (Just [intRep]) Nothing)]

docWrunDWB :: AstDoc
docWrunDWB = AstDoc "2.2-draft" "main" "Main" []
  [wrunDItem, wrunWItem, wrunByItem] [] []
  [entryHDExternal, entryHWExternal, entryRBExternal]

wrunWDecl :: RefInfoDecl
wrunWDecl = RefInfoDecl wrunWKey Function 2 81 "b81"

ctxWrunW :: RefContext
ctxWrunW = RefContext [entryHWKey] [] [] [wrunWDecl]
  [LM.Import entryHWKey 1 ["void"] (Just ["int"])] [(entryHWKey, 0)]

expectedWrunWCode :: [FinishedOp]
expectedWrunWCode =
  [ FLabel "b81"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "imports" "[Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedWrunW :: FinishedMethod
expectedWrunW = FinishedMethod wrunWKey owner "b81" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 81 Function "b81" 2 0 0 0 0 False] expectedWrunWCode

-- | A one-formal wrapper over a declared entry: the import-wrapper
-- spine needs the erased pair, so this matches no Main family.
wrunOneFormalItem :: AstItem
wrunOneFormalItem = AstBindGroup False [AstBind (AstBinder wrunWIdent [lifted] (Just True))
  (AstClosure "reentrant" "dont-care" [] [void0]
    (AstApp entryHWIdent [AstVar voidPrim]) (Just [intRep]) Nothing)]

docWrunOneFormal :: AstDoc
docWrunOneFormal = AstDoc "2.2-draft" "main" "Main" [] [wrunOneFormalItem] [] [] [entryHWExternal]

positiveWrunWritesBypass :: IO Bool
positiveWrunWritesBypass = do
  shapeOk <- and <$> sequence
    [ assert "$wrunDiscards classifies to its handler-discards callee"
        (classifyMainBinding docWrunDWB wrunDKey == Right (KindWRunImport entryHDKey))
    , assert "$wrunWrites classifies to its handler-writes callee"
        (classifyMainBinding docWrunDWB wrunWKey == Right (KindWRunImport entryHWKey))
    , assert "$wrunBypass classifies to its retry-bypass callee"
        (classifyMainBinding docWrunDWB wrunByKey == Right (KindWRunImport entryRBKey))
    , assert "$wrunWrites selects the import-wrapper shape"
        (mainWRunImportShape docWrunDWB wrunWKey)
    , assert "$wrunWrites callee resolves through the declared import"
        (mainWRunCallee docWrunDWB wrunWKey == Right entryHWKey)
    , assert "one-formal wrapper matches no Main family"
        (classifyMainBinding docWrunOneFormal wrunWKey
          == Left "stm-main entry body matches no Main family")
    ]
  case lowerMainWRunImportMethod ctxWrunW docHash srcHash docWrunDWB wrunWItem of
    Left err -> assert ("$wrunWrites lowering refused: " ++ err) False
    Right method -> and <$> sequence
      [ assert "$wrunWrites emits the exact expected method field-for-field"
          (method == expectedWrunW)
      , assert "$wrunWrites dispatches through the imports window at position 0"
          (FGetField owner "imports" "[Lghcjvm/rts/Info;" `elem` fmCode method)
      , assert "$wrunWrites returns CONTINUE 0"
          (drop (length (fmCode method) - 2) (fmCode method) == [FLdcInt 0, FIReturn])
      , assert "$wrunWrites join re-derives the minted method"
          (checkStmMainJoin ctxWrunW docHash srcHash docWrunDWB wrunWItem method == Right ())
      , pure shapeOk
      ]

-- ----------------- full Writes scenario: wrapper, forward, rebox
--
-- The production handler-writes chain keeps the exact spine of the
-- success chain (forward over the lifted formal, two-level case
-- continuation with the sat-let @I#@ rebox tail) under its real
-- scenario identities.
runWritesIdent :: AstIdent
runWritesIdent = topMain "runWrites"

runWritesKey :: LM.Identity
runWritesKey = topKey "runWrites"

runWrites1Ident :: AstIdent
runWrites1Ident = topMain "runWrites1"

runWrites1Key :: LM.Identity
runWrites1Key = topKey "runWrites1"

runWritesRhs :: AstRhs
runWritesRhs = AstClosure "reentrant" "dont-care" [] [etaBinder, void0]
  (AstApp runWrites1Ident [AstVar etaIdent, AstVar voidPrim]) (Just [lifted]) Nothing

runWritesItem :: AstItem
runWritesItem = AstBindGroup False [AstBind (AstBinder runWritesIdent [lifted] (Just True)) runWritesRhs]

satWIdent :: AstIdent
satWIdent = AstIdent BindingEntity Nothing Nothing "v" "runWrites1_sat" Nothing (Just 0)

satWBinder :: AstBinder
satWBinder = AstBinder satWIdent [lifted] Nothing

runWrites1Rhs :: AstRhs
runWrites1Rhs = AstClosure "reentrant" "dont-care" [] [dsBinder, void0]
  (AstCase (AstApp dsIdent []) (AstBinder wildIdent [lifted] Nothing) (AlgAlt intTycon)
    [AstAlt (DataAlt iCon) [AstBinder wwIdent [intRep] Nothing]
      (AstCase (AstApp wrunWIdent [AstVar voidPrim, AstVar unitHashVar])
        (AstBinder wild1Ident [intRep] Nothing) (MultiAlt 1)
        [AstAlt (DataAlt mkSoloCon) [AstBinder ww2Ident [intRep] Nothing]
          (AstLet False [AstBind satWBinder (AstConRhs "current" iCon [AstVar ww2Ident] Nothing)]
            (AstCon mkSoloCon [AstVar satWIdent] []))])])
  (Just [lifted]) Nothing

runWrites1Item :: AstItem
runWrites1Item = AstBindGroup False [AstBind (AstBinder runWrites1Ident [lifted] (Just True)) runWrites1Rhs]

docWrites :: AstDoc
docWrites = AstDoc "2.2-draft" "main" "Main" []
  [wrunWItem, runWritesItem, runWrites1Item] [intConTable] [intTyconTable]
  [entryHWExternal, unitHashExternal]

fwdWDecl :: RefInfoDecl
fwdWDecl = RefInfoDecl runWritesKey Function 2 82 "b82"

contWEntryDecl :: RefInfoDecl
contWEntryDecl = RefInfoDecl runWrites1Key Function 2 83 "b83"

contWOuterDecl :: RefInfoDecl
contWOuterDecl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "runWrites1" "v" Nothing (Just "resume-outer"))
  ReturnPoint 1 84 "b84"

contWInnerDecl :: RefInfoDecl
contWInnerDecl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "runWrites1" "v" Nothing (Just "resume-inner"))
  ReturnPoint 1 85 "b85"

ctxWritesFwd :: RefContext
ctxWritesFwd = RefContext [] [] [] [fwdWDecl, contWEntryDecl] [] []

ctxWritesCont :: RefContext
ctxWritesCont = RefContext [] [] []
  [contWEntryDecl, wrunWDecl, contWOuterDecl, contWInnerDecl] [] []

expectedFwdWCode :: [FinishedOp]
expectedFwdWCode =
  [ FLabel "b82"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 83
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedFwdW :: FinishedMethod
expectedFwdW = FinishedMethod runWritesKey owner "b82" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 82 Function "b82" 2 0 1 0 0 False] expectedFwdWCode

expectedContWEntryCode :: [FinishedOp]
expectedContWEntryCode =
  [ FLabel "b83"
  , FLoadRef 1
  , FLdcInt 0
  , FLdcInt 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
  , FIfNe "b83_ok"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  , FLabel "b83_ok"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 84
  , FArrayLoad
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FArrayLoad
  , FArrayStore
  , FLdcInt 1
  , FIReturn
  ]

expectedContWEntry :: FinishedMethod
expectedContWEntry = FinishedMethod runWrites1Key owner "b83" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 83 Function "b83" 2 0 1 0 0 False] expectedContWEntryCode

expectedContWOuterCode :: [FinishedOp]
expectedContWOuterCode =
  [ FLabel "b84"
  , FLoadRef 1
  , FLdcInt 0
  , FLdcInt 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z"
  , FIfNe "b84_ok"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  , FLabel "b84_ok"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
  , FPop
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FArrayLoad
  , FCheckCast "ghcjvm.rts.Con$W1"
  , FGetField "ghcjvm.rts.Con$W1" "w0" "J"
  , FStoreWord 2
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 85
  , FArrayLoad
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 81
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedContWOuter :: FinishedMethod
expectedContWOuter = FinishedMethod runWrites1Key owner "b84" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 4 [MethodInfo 84 ReturnPoint "b84" 1 0 1 0 0 False] expectedContWOuterCode

expectedContWInnerReboxCode :: [FinishedOp]
expectedContWInnerReboxCode =
  [ FLabel "b85"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
  , FPop
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "w" "[J"
  , FLdcInt 0
  , FArrayLoadLong
  , FStoreWord 2
  , FNew "ghcjvm.rts.Con$W1"
  , FDup
  , FLoadRef 0
  , FGetField owner "cons" "[Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FArrayLoad
  , FLoadWord 2
  , FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(Lghcjvm/rts/Info;J)V"
  , FLoadRef 1
  , FLdcLong 16
  , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V"
  , FStoreRef 4
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 4
  , FArrayStore
  , FLdcInt 2
  , FIReturn
  ]

expectedContWInnerRebox :: FinishedMethod
expectedContWInnerRebox = FinishedMethod runWrites1Key owner "b85" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 5 [MethodInfo 85 ReturnPoint "b85" 1 1 0 0 0 False] expectedContWInnerReboxCode

positiveWritesChain :: IO Bool
positiveWritesChain = do
  shapeOk <- and <$> sequence
    [ assert "runWrites forwards to its continuation"
        (classifyMainBinding docWrites runWritesKey == Right (KindRunForward runWrites1Key))
    , assert "runWrites1 proves its worker, result binder and rebox tail"
        (mainRunContProof docWrites runWrites1Key
          == Right (MainRunContProof wrunWKey ww2Ident (ContTailRebox satWIdent)))
    , assert "runWrites1 selects the continuation shape"
        (mainRunContinuationShape docWrites runWrites1Key)
    ]
  fwdOk <- case lowerMainBindingMethod ctxWritesFwd docHash srcHash docWrites runWritesItem of
    Left err -> assert ("runWrites lowering refused: " ++ err) False
    Right [method] -> and <$> sequence
      [ assert "runWrites emits the exact expected method field-for-field"
          (method == expectedFwdW)
      , assert "runWrites join re-derives the minted method"
          (checkStmMainJoin ctxWritesFwd docHash srcHash docWrites runWritesItem method == Right ())
      ]
    Right _ -> assert "runWrites minted more than one method" False
  tablesOk <- case mkMainTables docWrites [LM.Constructor iConKey 1 ["int"]] of
    Left err -> assert ("writes table agreement refused: " ++ err) False
    Right mctx -> and <$> sequence
      [ case lowerMainRunContinuationMethodsWith ctxWritesCont mctx docHash srcHash docWrites runWrites1Item of
          Left err -> assert ("runWrites1 lowering refused: " ++ err) False
          Right methods -> and <$> sequence
            [ assert "runWrites1 mints the exact entry/outer/inner triple field-for-field"
                (methods == [expectedContWEntry, expectedContWOuter, expectedContWInnerRebox])
            , assert "full With dispatch agrees with the direct lowering"
                (lowerMainBindingMethodWith ctxWritesCont mctx docHash srcHash docWrites runWrites1Item
                  == Right [expectedContWEntry, expectedContWOuter, expectedContWInnerRebox])
            , assert "With join re-derives every triple member"
                (and [ checkStmMainJoinWith ctxWritesCont mctx docHash srcHash docWrites runWrites1Item m == Right ()
                     | m <- [expectedContWEntry, expectedContWOuter, expectedContWInnerRebox] ])
            ]
      , assert "table-free entrypoint reports the tables message"
          (lowerMainBindingMethod ctxWritesCont docHash srcHash docWrites runWrites1Item
            == Left (mainReboxTablesMessage runWrites1Key))
      ]
  pure (shapeOk && fwdOk && tablesOk)

-- ----------------- Module constructor static
--
-- The production @$trModule@ static wraps two statics under the
-- @Module@ constructor (the package and module names): a Module row
-- with any other arity, like a TrNameS row with any other arity, is
-- no constructor static.
moduleCon :: AstIdent
moduleCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "Module" Nothing Nothing

moduleConKey :: LM.Identity
moduleConKey = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "Module" "d" Nothing Nothing

trModuleIdent :: AstIdent
trModuleIdent = topMain "$trModule"

trModuleKey :: LM.Identity
trModuleKey = topKey "$trModule"

trModuleRhs :: AstRhs
trModuleRhs = AstConRhs "dont-care" moduleCon [AstVar (topMain "$trModule3"), AstVar (topMain "$trModule1")] Nothing

trModuleItem :: AstItem
trModuleItem = AstBindGroup False [AstBind (AstBinder trModuleIdent [lifted] (Just True)) trModuleRhs]

docModule :: AstDoc
docModule = AstDoc "2.2-draft" "main" "Main" [] [trModuleItem] [] [] []

moduleOneArgItem :: AstItem
moduleOneArgItem = AstBindGroup False [AstBind (AstBinder trModuleIdent [lifted] (Just True))
  (AstConRhs "dont-care" moduleCon [AstVar (topMain "$trModule3")] Nothing)]

docModuleOneArg :: AstDoc
docModuleOneArg = AstDoc "2.2-draft" "main" "Main" [] [moduleOneArgItem] [] [] []

trNameSTwoArgItem :: AstItem
trNameSTwoArgItem = AstBindGroup False [AstBind (AstBinder trModule3Ident [lifted] (Just True))
  (AstConRhs "dont-care" trNameSIdent [AstVar (topMain "$trModule4"), AstVar (topMain "$trModule2")] Nothing)]

docTrNameSTwoArg :: AstDoc
docTrNameSTwoArg = AstDoc "2.2-draft" "main" "Main" [] [trNameSTwoArgItem] [] [] []

positiveModuleStatic :: IO Bool
positiveModuleStatic = and <$> sequence
  [ assert "$trModule classifies as a Module static"
      (classifyMainBinding docModule trModuleKey == Right KindModuleCon)
  , assert "$trModule lowering fails closed with the exact owed message"
      (lowerMainBindingMethod ctxMain docHash srcHash docModule trModuleItem
        == Left (owedConStaticMessage trModuleKey))
  , assert "one-argument Module matches no constructor static"
      (classifyMainBinding docModuleOneArg trModuleKey
        == Left "stm-main constructor static is not a TrNameS/Module static")
  , assert "two-argument TrNameS matches no constructor static"
      (classifyMainBinding docTrNameSTwoArg trModule3Key
        == Left "stm-main constructor static is not a TrNameS/Module static")
  , assert "tail-only entry point declines the Module item"
      (isLeft (lowerMainTailMethod ctxMain docHash srcHash docModule trModuleItem))
  ]

-- ----------------- unit continuation over a print driver
--
-- The production @main1@ cases on the print driver (not a direct-tail
-- driver) and rebuilds @()@ under the erased @MkSolo#@ wrapper: the
-- proof must accept the print driver, and the rebuild lowers through
-- the validated boxed tables.
main1PrintRhs :: AstRhs
main1PrintRhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstCase (AstApp drvPIdent [AstVar voidPrim])
    (AstBinder wwIdent [] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt unitHashCon) [] (AstCon mkSoloCon [AstVar unitConVar] [])])
  (Just [lifted]) Nothing

main1PrintItem :: AstItem
main1PrintItem = AstBindGroup False [AstBind (AstBinder main1Ident [lifted] (Just True)) main1PrintRhs]

docMain1Print :: AstDoc
docMain1Print = AstDoc "2.2-draft" "main" "Main" []
  [wrunPItem, mainPItem, drvPItem, main1PrintItem] [unitConTable] []
  [ entryPExtternal
  , unitHashExternal
  , itosExternal
  , unpackExternal
  , hputExternal
  , nilExternal
  , stdoutExternal
  , trueExternal
  ]

main1PrintEntryDecl :: RefInfoDecl
main1PrintEntryDecl = RefInfoDecl main1Key Function 1 71 "b71"

main1PrintResumeDecl :: RefInfoDecl
main1PrintResumeDecl = RefInfoDecl
  (LM.Identity "binding" "main" "Main" "main1" "v" Nothing (Just "resume"))
  ReturnPoint 1 72 "b72"

ctxMain1Print :: RefContext
ctxMain1Print = RefContext [] [] []
  [main1PrintEntryDecl, main1PrintResumeDecl, drvPEntryDecl, drvPResume1Decl, wrunPDecl] [] []

expectedMain1PrintEntryCode :: [FinishedOp]
expectedMain1PrintEntryCode =
  [ FLabel "b71"
  , FLoadRef 1
  , FLdcInt 0
  , FLdcInt 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z"
  , FIfNe "b71_ok"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn
  , FLabel "b71_ok"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 72
  , FArrayLoad
  , FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
  , FLoadRef 1
  , FLoadRef 0
  , FGetField owner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt 41
  , FArrayLoad
  , FPutField "ghcjvm.rts.Fiber" "next" "Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FIReturn
  ]

expectedMain1PrintEntry :: FinishedMethod
expectedMain1PrintEntry = FinishedMethod main1Key owner "b71" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 2 [MethodInfo 71 Function "b71" 1 0 0 0 0 False] expectedMain1PrintEntryCode

expectedMain1PrintResumeCode :: [FinishedOp]
expectedMain1PrintResumeCode =
  [ FLabel "b72"
  , FLoadRef 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;"
  , FPop
  , FNew "ghcjvm.rts.Con$C0"
  , FDup
  , FLoadRef 0
  , FGetField owner "cons" "[Lghcjvm/rts/Info;"
  , FLdcInt 0
  , FArrayLoad
  , FInvokeSpecial "ghcjvm.rts.Con$C0" "<init>" "(Lghcjvm/rts/Info;)V"
  , FLoadRef 1
  , FLdcLong 8
  , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V"
  , FStoreRef 2
  , FLoadRef 1
  , FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0
  , FLoadRef 2
  , FArrayStore
  , FLdcInt 2
  , FIReturn
  ]

expectedMain1PrintResume :: FinishedMethod
expectedMain1PrintResume = FinishedMethod main1Key owner "b72" "(Lghcjvm/rts/Fiber;)I"
  docHash srcHash 3 [MethodInfo 72 ReturnPoint "b72" 1 0 0 0 0 False] expectedMain1PrintResumeCode

-- | The unit continuation over a non-driver: @main1@ can only enter a
-- lowering driver, so the whole binding stays owed.
badMain1Rhs :: AstRhs
badMain1Rhs = AstClosure "reentrant" "dont-care" [] [void0]
  (AstCase (AstApp wrunPIdent [AstVar voidPrim])
    (AstBinder wwIdent [] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt unitHashCon) [] (AstApp doneStepIdent [AstVar voidPrim])])
  (Just [lifted]) Nothing

badMain1Item :: AstItem
badMain1Item = AstBindGroup False [AstBind (AstBinder main1Ident [lifted] (Just True)) badMain1Rhs]

docMain1BadDrv :: AstDoc
docMain1BadDrv = AstDoc "2.2-draft" "main" "Main" [] [wrunPItem, badMain1Item] [] [] []

positiveMain1OverPrint :: IO Bool
positiveMain1OverPrint = do
  shapeOk <- assert "main1 over a print driver proves its driver and rebuild tail"
    (mainMain1Proof docMain1Print main1Key
      == Right (MainMain1Proof drvPKey (Main1TailUnit unitConIdent)))
  tablesOk <- case mkMainTables docMain1Print unitTable of
    Left err -> assert ("print-driver unit table agreement refused: " ++ err) False
    Right mctx -> and <$> sequence
      [ case lowerMainMain1MethodsWith ctxMain1Print mctx docHash srcHash docMain1Print main1PrintItem of
          Left err -> assert ("main1 over print lowering refused: " ++ err) False
          Right methods -> and <$> sequence
            [ assert "main1 over print mints the exact entry/resume pair field-for-field"
                (methods == [expectedMain1PrintEntry, expectedMain1PrintResume])
            , assert "full With dispatch agrees with the direct lowering"
                (lowerMainBindingMethodWith ctxMain1Print mctx docHash srcHash docMain1Print main1PrintItem
                  == Right [expectedMain1PrintEntry, expectedMain1PrintResume])
            , assert "With join re-derives every pair member"
                (and [ checkStmMainJoinWith ctxMain1Print mctx docHash srcHash docMain1Print main1PrintItem m == Right ()
                     | m <- [expectedMain1PrintEntry, expectedMain1PrintResume] ])
            ]
      , assert "table-free entrypoint reports the tables message"
          (lowerMainMain1Methods ctxMain1Print docHash srcHash docMain1Print main1PrintItem
            == Left (mainMain1TablesMessage main1Key))
      , assert "main1 over a non-driver refuses with the exact owed message"
          (mainMain1Proof docMain1BadDrv main1Key == Left (owedMain1Message main1Key))
      ]
  pure (shapeOk && tablesOk)

-- ----------------- production constructor table agreement
--
-- The production capture declares eight constructor rows; @(##)@ and
-- @MkSolo#@ decode as @UnboxedLayout "tuple"@ (no field
-- representations, no runtime value) and are skipped, so the six
-- boxed rows agree in document order. Every other deviation --
-- missing, mistagged or mislaid row -- refuses.
unitTycon :: AstIdent
unitTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Tuple") "t" "Unit" Nothing Nothing

hashTycon :: AstIdent
hashTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing

soloTycon :: AstIdent
soloTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Solo#" Nothing Nothing

moduleTycon :: AstIdent
moduleTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Module" Nothing Nothing

trNameTycon :: AstIdent
trNameTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "TrName" Nothing Nothing

boolTycon :: AstIdent
boolTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Bool" Nothing Nothing

listTycon :: AstIdent
listTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "List" Nothing Nothing

unitConRow :: AstConstructor
unitConRow = AstConstructor unitConIdent unitTycon 1 0 (FieldReps [])

hashConRow :: AstConstructor
hashConRow = AstConstructor unitHashCon hashTycon 1 0 (UnboxedLayout "tuple")

soloConRow :: AstConstructor
soloConRow = AstConstructor mkSoloCon soloTycon 1 1 (UnboxedLayout "tuple")

moduleConRow :: AstConstructor
moduleConRow = AstConstructor moduleCon moduleTycon 1 2 (FieldReps [lifted, lifted])

trNameSConRow :: AstConstructor
trNameSConRow = AstConstructor trNameSIdent trNameTycon 1 1 (FieldReps [addrRep])

trueCon :: AstIdent
trueCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "True" Nothing Nothing

trueConKey :: LM.Identity
trueConKey = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "True" "d" Nothing Nothing

trueConRow :: AstConstructor
trueConRow = AstConstructor trueCon boolTycon 2 0 (FieldReps [])

nilCon :: AstIdent
nilCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "[]" Nothing Nothing

nilConKey :: LM.Identity
nilConKey = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "[]" "d" Nothing Nothing

nilConRow :: AstConstructor
nilConRow = AstConstructor nilCon listTycon 1 0 (FieldReps [])

trNameSConKey :: LM.Identity
trNameSConKey = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "TrNameS" "d" Nothing Nothing

-- | The production boxed rows in document order: @()@, @I#@, @Module@,
-- @TrNameS@, @True@, @[]@. The two unboxed rows need no request rows.
realBoxedTable :: [LM.Constructor]
realBoxedTable =
  [ LM.Constructor unitConKey 1 []
  , LM.Constructor iConKey 1 ["int"]
  , LM.Constructor moduleConKey 1 ["lifted", "lifted"]
  , LM.Constructor trNameSConKey 1 ["addr"]
  , LM.Constructor trueConKey 2 []
  , LM.Constructor nilConKey 1 []
  ]

docRealTables :: AstDoc
docRealTables = AstDoc "2.2-draft" "main" "Main" []
  [wrunItem]
  [unitConRow, hashConRow, intConTable, soloConRow, moduleConRow, trNameSConRow, trueConRow, nilConRow]
  []
  []

positiveRealTables :: IO Bool
positiveRealTables =
  case mkMainTables docRealTables realBoxedTable of
    Left err -> assert ("real-table agreement refused: " ++ err) False
    Right tbl -> and <$> sequence
      [ assert "real I# resolves to index 1"
          (mainTablesConIndex tbl iCon ["int"] == Right 1)
      , assert "real () resolves to index 0"
          (mainTablesConIndex tbl unitConIdent [] == Right 0)
      , assert "real Module resolves to index 2"
          (mainTablesConIndex tbl moduleCon ["lifted", "lifted"] == Right 2)
      , assert "real TrNameS resolves to index 3"
          (mainTablesConIndex tbl trNameSIdent ["addr"] == Right 3)
      , assert "real True resolves to index 4"
          (mainTablesConIndex tbl trueCon [] == Right 4)
      , assert "real [] resolves to index 5"
          (mainTablesConIndex tbl nilCon [] == Right 5)
      , assert "unboxed token resolves to no cons index"
          (isLeft (mainTablesConIndex tbl unitHashCon []))
      , assert "unboxed rows need no request rows: six boxed rows agree over eight source rows"
          (length realBoxedTable == 6)
      , assert "missing row refuses the real-table agreement"
          (isLeft (mkMainTables docRealTables (totalInit realBoxedTable)))
      , assert "mistagged row refuses the real-table agreement"
          (isLeft (mkMainTables docRealTables (map mistag realBoxedTable)))
      , assert "mislaid row refuses the real-table agreement"
          (isLeft (mkMainTables docRealTables (map mislay realBoxedTable)))
      ]
  where
    mistag row
      | LM.ctorId row == iConKey = row { LM.ctorTag = 9 }
      | otherwise = row
    mislay row
      | LM.ctorId row == iConKey = row { LM.ctorFieldReps = ["lifted"] }
      | otherwise = row
