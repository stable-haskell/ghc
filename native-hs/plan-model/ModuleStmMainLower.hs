-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Main-document application\/continuation coverage for the captured
-- @Main.jstg.json@ (beside @CatchStmEntry.jstg.json@ in the production
-- @catch-stm@ frontend capture, doc SHA
-- @00f3bcc630685bbb3d42604c818f23c47781f44d617afa0de25c290b2f248@).
--
-- The Main document contains NO primop sites ('mainPrimopOffenders' is
-- @[]@ on the capture: every body node is @app@\/@case@\/@let@\/@con@,
-- and the externals table declares only functions, thunks, the erased
-- @void#@ and constructor workers). Its @$wrun*$\/@run*@ wrappers are
-- cross-module @App@ nodes of the helper @$wentry*@ workers, i.e. the
-- EXISTING REF\/import lowering territory, not a new STM lane: each
-- wrapper resolves through 'ModuleRefTailLower' (R1 owned jump, R4
-- imported jump), and every continuation is judged against the same
-- existing lanes ('ModuleRefTailLower', 'ModuleTerminalForward').
--
-- Per-binding classification against the actual document (entry module
-- @Main@, unit @main@; the @:Main.main@ program-entry wrapper is
-- admitted by the inventory gate and classified as an owned tail):
--
-- * @main5@, @main4@, @main3@, @main2@, @$trModule2@, @$trModule4@:
--   @KindStringStatic@. Address-bytes statics; facts only, never a
--   method (the lane reports
--   @ref tail string binding has no tail-call method@).
-- * @$wrunSuccess@, @$wrunDiscards@, @$wrunWrites@, @$wrunBypass@:
--   @KindWRunImport@ of @$wentrySuccess@, @$wentryHandlerDiscards@,
--   @$wentryHandlerWrites@, @$wentryRetryBypass@ respectively. Each
--   callee resolves through the existing import territory (declared
--   imported @FUNCTION@ in the document externals, R4 imported-jump
--   shape), but the caller-formals gate of the existing lane declines:
--   the wrappers carry TWO erased formals (@void@ ord 0 and ord 1)
--   while the existing lane's caller-formals gate pins the exact ord-0
--   shape, so lowering fails closed with 'owedWRunFormalsMessage'.
--   The owed piece is the caller-formals pin (GOAL29-D follow-up);
--   this module never weakens the gate.
-- * @runSuccess1@, @runDiscards1@, @runWrites1@, @runBypass1@:
--   @KindRunContinuation@ of the matching @$wrun*@ worker. Outer case
--   scrutinizes the lifted formal, inner case scrutinizes the @$wrun*@
--   application with @I#@\/@MkSolo#@ unbox\/rebox. Case bodies are
--   outside the REF\/import lane (which excludes
--   case\/heap\/let\/op\/con\/lit\/tick), so lowering fails closed with
--   'owedRunContinuationMessage'.
-- * @runSuccess@, @runDiscards@, @runWrites@, @runBypass@:
--   @KindRunForward@ of the matching @run*1@ continuation. The
--   VOID-only lane declines lifted-carrying callers and the
--   terminal-forward lane admits only proven terminal raise callees,
--   so lowering fails closed with 'owedRunForwardMessage'.
-- * @$wmain@: @KindWMainDriver@. Nested int cases over the four @$wrun*@
--   workers (empty result representations) sequencing into the @hPutStr2@
--   print applications. Fails closed with 'owedWMainMessage'.
-- * @main1@: @KindMain1Unit@. Unit case over the @$wmain@ application.
--   Fails closed with 'owedMain1Message'.
-- * @$trModule3@, @$trModule1@: @KindTrNameCon@; @$trModule@:
--   @KindModuleCon@. Constructor statics; facts only, never a dispatch
--   ('owedConStaticMessage': coordinator-owned constructor-static
--   kinds, the explicitly owed 'ModuleRefTailLower' follow-up).
-- * @main@: @KindMainTail@ of @main1@. Real lowering through the
--   existing R1 owned jump ('lowerMainTailMethod' delegates to
--   'ModuleRefTailLower.lowerRefTailMethod').
-- * @main6@: @KindMain6Import@ of @GHC.Internal.TopHandler.runMainIO1@
--   over the @main1@ operand. Real lowering through the existing R4
--   imported jump with a @Pap@ operand bank (same delegation).
-- * @:Main.main@: @KindMainTail@ of @main6@. Real lowering through the
--   existing R1 owned jump (the lane does not gate the caller module;
--   the program-entry meaning of the colon module stays Root-owned).
--
-- Root binding decisions applied here (mandatory): value results ride
-- @Fiber.w[0]@ as signed64 with dispatcher status @Abi.RETURN=2@
-- (never the Haskell value as the JVM status); STM-family frames use
-- @CatchStmFrame.push@, never @CatchFrame.pushCompiled@ (the latter is
-- the @catch#@ USER-exception geometry, not the STM child-transaction
-- geometry). Continuation treatment follows the explicit-stack
-- discipline: at every semantic safe point no unique live Haskell
-- state exists only in Java locals or frames, so the @run*1@\/@$wmain@\/
-- @main1@ continuations need kept-frame S4 resume methods, never a
-- Java-stack-carried chain. This module invents no RTS API and mints
-- no method itself: the three implemented tails delegate byte-for-byte
-- to the existing lane, everything else refuses with an exact owed
-- message naming the missing piece.
{-
SEAM-PROPOSAL (plain text; the parent\/Root applies it to shared files;
this module applies nothing itself).

1. Produce dispatch (native-hs\/plan-model\/ModuleProduce.hs, guard
chain beside the catchRetryAppShape line; import ModuleStmMainLower
(mainWRunCallee, mainWRunImportShape, owedWRunFormalsMessage)):

      else if mainWRunImportShape doc ident then case mainWRunCallee doc ident of
        Right callee -> Left ("STM Main $wrun wrapper is owed on the caller-formals pin: " ++ owedWRunFormalsMessage ident callee)
        Left why -> Left ("STM Main $wrun wrapper lacks its import proof: " ++ why)

   The guard must sit before the refForwardShape\/refBodyShape
   fallthrough (the catchRetryAppShape line already does): without it a
   @$wrun*@ wrapper would fall into the generic closure path and only
   refuse later with the bare lane message. The @main@\/@main6@\/
   @:Main.main@ tails need NO new Produce wiring provided the existing
   refBodyShape\/refForwardShape probes already select them; the parent
   confirms this by running the producer probe over @Main.jstg.json@
   (expected: tails engage the REF\/import tail assembly with
   coordinator labels, @$wrun*@\/case\/con\/string items take their
   existing static\/closure paths or the explicit refusal above).

2. Envelope collection\/assembly gates
(native-hs\/plan-model\/ModuleEnvelope.hs): no new guard. Tails ride
the existing refTailAttempt\/refForwardTailAttempt path; owed items
carry no body alternative because Produce refuses them. Optional
coordinator-join sketch (the join inputs are the REF-lane inputs plus
the resolved item, never a forged method):

      case mainBindingItem doc ident of
        Just item -> case checkStmMainJoin ctx docHash srcHash doc item suppliedMethod of
          Right () -> Right ()
          Left why -> Left (InvalidDocument ("library STM Main join contradicts its source shape: " ++ why))
        Nothing -> Left (InvalidDocument ("library STM Main join names no source item: " ++ LM.prettyIdentity ident))

   using ModuleStmMainLower.checkStmMainJoin, where @ctx@ is the
   coordinator-derived RefContext the existing attempt already builds.

3. Validator (native-hs\/plan-model\/FinishedMethod.hs; Root review):
no new admissions. The three implemented tails use only pre-existing
vocabulary (module @infos@\/@imports@ windows, @Pap.ofFunction@,
@Fiber.next@, @CONTINUE@ epilogue); no frame push appears in any Main
method.

4. Makefile (beside native-stm-app-lower-check-build):

.PHONY: native-stm-main-lower-check-build
.NOTPARALLEL: native-stm-main-lower-check-build
native-stm-main-lower-check-build: ## Strict STM Main-document lowering checks (exact -i closure plan-model, jstg-ast, jstg-reader, link-metadata; separate owned obj/dumps; pure legs, no tools needed)
	@set -eu; \
	OUTDIR="$(BUILD_ROOT)/native-cli/stmmainlowercheck-obj"; DUMPDIR="$(BUILD_ROOT)/native-cli/stm-main-lower-dumps"; mkdir -p "$$OUTDIR" "$$DUMPDIR" "$(BUILD_ROOT)/native-cli/bin"; \
	timeout -k 60 600 "$(PINNED_GHC)" --make -Wall -Werror -threaded -rtsopts -hide-all-packages \
	  -package base \
	  -inative-hs/plan-model -inative-hs/jstg-ast -inative-hs/jstg-reader -inative-hs/link-metadata \
	  -dumpdir "$$DUMPDIR" -ddump-file-prefix stm-main-lower-check \
	  -main-is Main \
	  native-hs/plan-model/ModuleStmMainLowerCheck.hs \
	  -outputdir "$$OUTDIR" -o "$(BUILD_ROOT)/native-cli/bin/stm-main-lower-check"

.PHONY: native-stm-main-lower-check
native-stm-main-lower-check: native-stm-main-lower-check-build ## Run STM Main-document classification/lowering regressions (component checks, not compiled-Haskell qualification)
	@timeout -k 5 30 "$(BUILD_ROOT)/native-cli/bin/stm-main-lower-check" +RTS -M384m -RTS
-}
module ModuleStmMainLower
  ( MainBindingKind (..)
  , classifyMainBinding
  , mainWRunImportShape
  , mainTailShape
  , mainBindingItem
  , mainDocumentHasNoPrimops
  , mainPrimopOffenders
  , mainWRunCallee
  , lowerMainTailMethod
  , lowerMainBindingMethod
  , checkStmMainJoin
  , owedWRunFormalsMessage
  , owedRunForwardMessage
  , owedRunContinuationMessage
  , owedWMainMessage
  , owedMain1Message
  , owedConStaticMessage
  , owedStringStaticMessage
  ) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod (FinishedMethod)
import Jstg.Ast
  ( AstAlt (AstAlt)
  , AstAltCon (DataAlt)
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
  , Entity (BindingEntity)
  , astExternals
  , astItems
  , astModule
  , astUnit
  , binderIdent
  , binderReps
  , identName
  )
import ModuleRefTailLower (RefContext, lowerRefTailMethod)

-- | Every Main-document binding family in the capture. Import-wrapper,
-- forward and continuation constructors carry the resolved target
-- identity the existing lane (or the owed follow-up) must agree
-- against; driver\/unit\/static constructors carry facts only.
data MainBindingKind
  = KindStringStatic
  | KindTrNameCon
  | KindModuleCon
  | KindWRunImport LM.Identity
  | KindRunForward LM.Identity
  | KindRunContinuation LM.Identity
  | KindWMainDriver
  | KindMain1Unit
  | KindMainTail LM.Identity
  | KindMain6Import LM.Identity LM.Identity
  deriving (Eq, Show)

-- | Recognize a @$wrun*@ import wrapper by its full inventory identity.
-- Generated names play no role in selecting or validating this lane.
mainWRunImportShape :: AstDoc -> LM.Identity -> Bool
mainWRunImportShape doc wanted = case classifyMainBinding doc wanted of
  Right (KindWRunImport _) -> True
  _ -> False

-- | Recognize an implemented Main tail (@main@, @main6@, @:Main.main@)
-- by its full inventory identity.
mainTailShape :: AstDoc -> LM.Identity -> Bool
mainTailShape doc wanted = case classifyMainBinding doc wanted of
  Right (KindMainTail _) -> True
  Right (KindMain6Import _ _) -> True
  _ -> False

-- | The wanted identity names a top-level value of the Main document.
-- The @:Main@ program-entry module is admitted beside @Main@: the
-- capture declares @:Main.main@ there and the existing tail lane does
-- not gate the caller module.
inMainInventory :: AstDoc -> LM.Identity -> Bool
inMainInventory doc wanted =
  LM.identEntity wanted == "binding"
  && LM.identUnit wanted == astUnit doc
  && (LM.identModule wanted == astModule doc
    || LM.identModule wanted == (":" ++ astModule doc))
  && LM.identNs wanted == "v"
  && not (null (LM.identName wanted))

-- | A top-level value identity from a binding position.
bindingIdentity :: AstIdent -> Maybe LM.Identity
bindingIdentity (AstIdent BindingEntity (Just unit) (Just modul) "v" name _ ordinal)
  | not (null unit) && not (null modul) && not (null name)
  , maybe True (\n -> 0 <= n && n <= 2147483647) ordinal =
      Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) Nothing)
bindingIdentity _ = Nothing

-- | The erased global @void#@ token (unit @ghc-internal@, module
-- @GHC.Internal.Prim@), the only admitted void operand.
voidPrimIdentity :: AstIdent
voidPrimIdentity =
  AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim")
    "v" "void#" Nothing Nothing

-- | An erased local void formal: a local @v@-namespace binder with no
-- representations. Any ordinal in range is admitted here: the
-- classification below is deliberately more lenient than the existing
-- R4 caller gate (which pins ord 0); that exact pin is the owed piece
-- reported by 'owedWRunFormalsMessage', never silently absorbed.
isErasedFormal :: AstBinder -> Bool
isErasedFormal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && null reps && ordInRange ordinal
  _ -> False

-- | A local @v@-namespace lifted binder.
isLiftedLocal :: AstBinder -> Bool
isLiftedLocal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && reps == [AstRep "lifted"] && ordInRange ordinal
  _ -> False

ordInRange :: Maybe Integer -> Bool
ordInRange Nothing = True
ordInRange (Just n) = 0 <= n && n <= 2147483647

-- | Every document item mentioning the wanted identity.
mainBindingMatches :: AstDoc -> LM.Identity -> [AstItem]
mainBindingMatches doc wanted = filter mentions (astItems doc)
  where
    mentions (AstBindGroup _ binds) =
      any (\(AstBind binder _) -> bindingIdentity (binderIdent binder) == Just wanted) binds
    mentions (AstString binder _) =
      bindingIdentity (binderIdent binder) == Just wanted

-- | The first document item mentioning the wanted identity, if any.
-- Callers that need uniqueness use 'classifyMainBinding' (or the
-- lowering entry points, which refuse duplicates) instead.
mainBindingItem :: AstDoc -> LM.Identity -> Maybe AstItem
mainBindingItem doc wanted = case mainBindingMatches doc wanted of
  (item : _) -> Just item
  [] -> Nothing

-- | The document externals declared as function values, by full
-- identity: the import territory every wrapper callee must resolve
-- through (the same membership gate the existing R4 lane applies
-- before its import-declaration lookup).
importedFunctionKeys :: AstDoc -> [LM.Identity]
importedFunctionKeys doc =
  [ key
  | AstExternal ident _ lf _ _ _ <- astExternals doc
  , lf == "function"
  , Just key <- [bindingIdentity ident]
  ]

-- | Every applied function identity occurring anywhere in a body,
-- including inside nested lets and case alternatives.
collectAppFuns :: AstExpr -> [AstIdent]
collectAppFuns expr = case expr of
  AstApp fun _ -> [fun]
  AstLit _ -> []
  AstCon _ _ _ -> []
  AstOp _ _ _ _ -> []
  AstCase scrut _ _ alts ->
    collectAppFuns scrut ++ concatMap collectAltAppFuns alts
  AstLet _ binds body ->
    concatMap collectBindAppFuns binds ++ collectAppFuns body
  AstLetNoEscape _ binds body ->
    concatMap collectBindAppFuns binds ++ collectAppFuns body
  AstTick _ body -> collectAppFuns body

collectAltAppFuns :: AstAlt -> [AstIdent]
collectAltAppFuns (AstAlt _ _ rhs) = collectAppFuns rhs

collectBindAppFuns :: AstBind -> [AstIdent]
collectBindAppFuns (AstBind _ rhs) = rhsAppFuns rhs

rhsAppFuns :: AstRhs -> [AstIdent]
rhsAppFuns (AstClosure _ _ _ _ body _ _) = collectAppFuns body
rhsAppFuns (AstConRhs _ _ _ _) = []

-- | Owned Main-module globals applied anywhere in a body, in
-- occurrence order: the worker set a continuation scrutinizes.
mainGlobalApps :: AstDoc -> AstExpr -> [LM.Identity]
mainGlobalApps doc expr =
  [ key
  | fun <- collectAppFuns expr
  , Just key <- [bindingIdentity fun]
  , LM.identUnit key == astUnit doc
  , LM.identModule key == astModule doc
  ]

-- | Every primop name occurring anywhere in an expression body.
collectPrimopNames :: AstExpr -> [String]
collectPrimopNames expr = case expr of
  AstApp _ _ -> []
  AstLit _ -> []
  AstCon _ _ _ -> []
  AstOp op _ _ _ -> case op of
    PrimOp name -> [name]
    _ -> []
  AstCase scrut _ _ alts ->
    collectPrimopNames scrut ++ concatMap collectAltPrimops alts
  AstLet _ binds body ->
    concatMap collectBindPrimops binds ++ collectPrimopNames body
  AstLetNoEscape _ binds body ->
    concatMap collectBindPrimops binds ++ collectPrimopNames body
  AstTick _ body -> collectPrimopNames body

collectAltPrimops :: AstAlt -> [String]
collectAltPrimops (AstAlt _ _ rhs) = collectPrimopNames rhs

collectBindPrimops :: AstBind -> [String]
collectBindPrimops (AstBind _ rhs) = rhsPrimops rhs

rhsPrimops :: AstRhs -> [String]
rhsPrimops (AstClosure _ _ _ _ body _ _) = collectPrimopNames body
rhsPrimops (AstConRhs _ _ _ _) = []

-- | Diagnose one identity against the Main-document families: 'Right'
-- carries the binding kind with every resolved target; 'Left' names
-- the first source deviation. Generated names play no role in
-- selecting a family; every target below is a full identity proved
-- from positions and document tables.
classifyMainBinding :: AstDoc -> LM.Identity -> Either String MainBindingKind
classifyMainBinding doc wanted = do
  unless (inMainInventory doc wanted)
    (Left "stm-main entry identity is outside the source module inventory")
  item <- case mainBindingMatches doc wanted of
    [found] -> Right found
    [] -> Left "stm-main entry is missing from the source document"
    _ -> Left "stm-main entry is not unique in the source document"
  case item of
    AstString binder _ -> do
      unless (binderReps binder == [AstRep "addr"])
        (Left "stm-main string static is not address bytes")
      Right KindStringStatic
    AstBindGroup True _ ->
      Left "stm-main source entry belongs to a recursive binding group"
    AstBindGroup False [AstBind binder rhs] -> do
      unless (bindingIdentity (binderIdent binder) == Just wanted)
        (Left "stm-main entry is not unique in the source document")
      classifyRhs doc binder rhs
    AstBindGroup False _ ->
      Left "stm-main entry is not a single binding"

classifyRhs :: AstDoc -> AstBinder -> AstRhs -> Either String MainBindingKind
classifyRhs doc binder rhs = case rhs of
  AstConRhs _ con args _ -> case (identName con, length args) of
    ("TrNameS", 1) -> Right KindTrNameCon
    ("Module", 2) -> Right KindModuleCon
    _ -> Left "stm-main constructor static is not a TrNameS/Module static"
  AstClosure update _ free args body typeReps _ -> do
    unless (update == "reentrant")
      (Left "stm-main entry is not a reentrant closure")
    unless (null free)
      (Left "stm-main entry captures free variables")
    unless (binderReps binder == [AstRep "lifted"])
      (Left "stm-main entry binder is not lifted")
    classifyBody doc args body typeReps

classifyBody :: AstDoc -> [AstBinder] -> AstExpr -> Maybe [AstRep] -> Either String MainBindingKind
classifyBody doc [f0, f1] (AstApp callee [AstVar voidArg]) (Just [AstRep "int"])
  | isErasedFormal f0 && isErasedFormal f1 && voidArg == voidPrimIdentity
  , Just calleeKey <- bindingIdentity callee
  , LM.identUnit calleeKey == astUnit doc
  , LM.identModule calleeKey == "CatchStmEntry" =
      Right (KindWRunImport calleeKey)
classifyBody doc [f0, f1] (AstApp callee [AstVar a0, AstVar a1]) (Just [AstRep "lifted"])
  | isLiftedLocal f0 && isErasedFormal f1
  , a0 == binderIdent f0 && a1 == voidPrimIdentity
  , Just calleeKey <- bindingIdentity callee
  , LM.identUnit calleeKey == astUnit doc
  , LM.identModule calleeKey == astModule doc =
      Right (KindRunForward calleeKey)
classifyBody doc [f0] (AstApp callee [AstVar voidArg]) (Just [AstRep "lifted"])
  | isErasedFormal f0 && voidArg == voidPrimIdentity
  , Just calleeKey <- bindingIdentity callee
  , LM.identUnit calleeKey == astUnit doc
  , LM.identModule calleeKey == astModule doc =
      Right (KindMainTail calleeKey)
classifyBody doc [f0] (AstApp callee [AstVar operand, AstVar voidArg]) (Just [AstRep "lifted"])
  | isErasedFormal f0 && voidArg == voidPrimIdentity
  , Just calleeKey <- bindingIdentity callee
  , calleeKey `elem` importedFunctionKeys doc
  , Just operandKey <- bindingIdentity operand
  , LM.identUnit operandKey == astUnit doc
  , LM.identModule operandKey == astModule doc =
      Right (KindMain6Import calleeKey operandKey)
classifyBody doc [f0] (AstCase (AstApp callee [AstVar voidArg]) _ _ [AstAlt (DataAlt con) [] _]) (Just [AstRep "lifted"])
  | isErasedFormal f0 && voidArg == voidPrimIdentity
  , identName con == "(##)"
  , Just calleeKey <- bindingIdentity callee
  , LM.identUnit calleeKey == astUnit doc
  , LM.identModule calleeKey == astModule doc =
      Right KindMain1Unit
classifyBody doc [f0, f1] body@(AstCase (AstApp scrutFun scrutArgs) _ _ _) (Just [AstRep "lifted"])
  | isLiftedLocal f0 && isErasedFormal f1
  , scrutFun == binderIdent f0 && null scrutArgs =
      case mainGlobalApps doc body of
        (scrutinee : _) -> Right (KindRunContinuation scrutinee)
        [] -> Left "stm-main run continuation scrutinizes no Main worker"
classifyBody doc [f0] body@(AstCase _ _ _ _) (Just [])
  | isErasedFormal f0
  , not (null (mainGlobalApps doc body)) =
      Right KindWMainDriver
classifyBody _ _ _ _ =
  Left "stm-main entry body matches no Main family"

-- | Resolve one @$wrun*@ wrapper to its helper callee through the
-- existing import territory: the shape proof plus membership in the
-- document's declared imported functions (the same gate the R4 lane
-- applies before its declaration lookup). Coordinator-owned import
-- declarations and infos-table positions are resolved downstream by
-- that lane, never here.
mainWRunCallee :: AstDoc -> LM.Identity -> Either String LM.Identity
mainWRunCallee doc wanted = do
  kind <- classifyMainBinding doc wanted
  case kind of
    KindWRunImport callee
      | callee `elem` importedFunctionKeys doc -> Right callee
      | otherwise ->
          Left ("stm-main $wrun callee is not a declared imported function: "
            ++ LM.prettyIdentity callee)
    _ -> Left ("stm-main entry is not a $wrun import wrapper: " ++ LM.identName wanted)

-- | Binding names in the document that contain a primop site anywhere
-- in their body. Empty for the captured @Main.jstg.json@: the Main
-- document carries no primop, so every @$wrun*$\/@run*@ wrapper
-- resolves through REF\/import lowering territory.
mainPrimopOffenders :: AstDoc -> [String]
mainPrimopOffenders doc = concatMap offenders (astItems doc)
  where
    offenders (AstString _ _) = []
    offenders (AstBindGroup _ binds) =
      [ LM.identName key
      | AstBind binder rhs <- binds
      , Just key <- [bindingIdentity (binderIdent binder)]
      , not (null (rhsPrimops rhs))
      ]

-- | True exactly when the document carries no primop site in any
-- binding body: the Main-document application-side admission proof.
mainDocumentHasNoPrimops :: AstDoc -> Bool
mainDocumentHasNoPrimops = null . mainPrimopOffenders

-- ------------------------------------------------------- lowering lanes

-- | The single binding identity selected by one document item.
singleItemKey :: AstItem -> Either String LM.Identity
singleItemKey (AstBindGroup False [AstBind binder _]) =
  case bindingIdentity (binderIdent binder) of
    Just key -> Right key
    Nothing -> Left "stm-main item binder is not a top-level value"
singleItemKey (AstBindGroup True _) =
  Left "stm-main source entry belongs to a recursive binding group"
singleItemKey (AstBindGroup False _) =
  Left "stm-main entry is not a single binding"
singleItemKey (AstString binder _) =
  case bindingIdentity (binderIdent binder) of
    Just key -> Right key
    Nothing -> Left "stm-main item binder is not a top-level value"

-- | Lower one implemented Main tail (@main@, @main6@, @:Main.main@)
-- through the EXISTING REF\/import lane: the method is minted by
-- 'ModuleRefTailLower.lowerRefTailMethod' (R1 owned jump, R4 imported
-- jump) against the caller-supplied coordinator context, never here.
-- Non-tail items refuse as out of scope for this entry point (use
-- 'lowerMainBindingMethod' for the full fail-closed dispatch).
lowerMainTailMethod :: RefContext -> String -> String -> AstDoc -> AstItem -> Either String FinishedMethod
lowerMainTailMethod ctx docHash srcHash doc item = do
  key <- singleItemKey item
  unless (mainTailShape doc key)
    (Left ("stm-main tail lowering admits only Main owned/imported tails: "
      ++ LM.identName key))
  lowerRefTailMethod ctx docHash srcHash doc item

-- | Fail-closed dispatch over every Main family: the three implemented
-- tails delegate to the existing lane; every other family reports its
-- exact owed piece and mints nothing. STM-family continuations name
-- the @CatchStmFrame.push@ geometry (child-transaction nest on push,
-- merge\/abort on return\/unwind) and the @Fiber.w[0]@ signed64 \/
-- @Abi.RETURN=2@ value protocol the S4 lowering must use; neither is
-- invented here.
lowerMainBindingMethod :: RefContext -> String -> String -> AstDoc -> AstItem -> Either String FinishedMethod
lowerMainBindingMethod ctx docHash srcHash doc item = do
  key <- singleItemKey item
  kind <- classifyMainBinding doc key
  case kind of
    KindMainTail _ -> lowerRefTailMethod ctx docHash srcHash doc item
    KindMain6Import _ _ -> lowerRefTailMethod ctx docHash srcHash doc item
    KindWRunImport callee -> Left (owedWRunFormalsMessage key callee)
    KindRunForward callee -> Left (owedRunForwardMessage key callee)
    KindRunContinuation scrut -> Left (owedRunContinuationMessage key scrut)
    KindWMainDriver -> Left (owedWMainMessage key)
    KindMain1Unit -> Left (owedMain1Message key)
    KindTrNameCon -> Left (owedConStaticMessage key)
    KindModuleCon -> Left (owedConStaticMessage key)
    KindStringStatic -> Left (owedStringStaticMessage key)

-- | Assembly re-derivation: re-lower the bound item through the
-- implemented Main lowering and demand exact method equality, so a
-- caller-supplied method can never slip in uncompared. Only the three
-- tail lanes are implemented; every owed family refuses here
-- (mirrors @ModuleStmAppLower.checkStmAppJoin@ and
-- @ModuleStmSeq.checkStmSeqJoin@ over the REF-lane inputs).
checkStmMainJoin :: RefContext -> String -> String -> AstDoc -> AstItem -> FinishedMethod -> Either String ()
checkStmMainJoin ctx docHash srcHash doc item supplied = do
  fresh <- case lowerMainBindingMethod ctx docHash srcHash doc item of
    Right method -> Right method
    Left _ -> Left "stm-main supplied alternative matches no implemented main lowering"
  unless (fresh == supplied)
    (Left "stm-main supplied method disagrees with the re-derived method")

-- ------------------------------------------------------- owed messages

-- | Owed-work message for a proven @$wrun*@ import wrapper: the callee
-- resolves through the existing import territory, but the existing
-- REF\/import lane admits only ord-0 erased @VOID@ formals while the
-- capture carries a second erased formal at ord 1, so the lane
-- declines with @ref tail closure formals are not VOID-only@. The
-- owed piece is that caller-formals pin (GOAL29-D follow-up); the gate
-- itself is never weakened here.
owedWRunFormalsMessage :: LM.Identity -> LM.Identity -> String
owedWRunFormalsMessage entry callee =
  "stm-main $wrun wrapper at " ++ LM.identName entry
  ++ " resolves to the imported entry " ++ LM.identName callee
  ++ " but is not lowered: the existing REF/import lane admits only ord-0"
  ++ " erased VOID formals while this wrapper carries a second erased formal"
  ++ " at ord 1, so the lane declines; admission is owed on the caller-formals"
  ++ " pin (GOAL29-D follow-up), never a weakened gate here"

-- | Owed-work message for a proven @run*@ forward: the lifted formal
-- cannot ride the VOID-only lane and the callee is an owed value
-- continuation, not a proven terminal raise worker.
owedRunForwardMessage :: LM.Identity -> LM.Identity -> String
owedRunForwardMessage entry callee =
  "stm-main run forward at " ++ LM.identName entry
  ++ " forwards its lifted formal to " ++ LM.identName callee
  ++ " but is not lowered: the VOID-only REF lane declines lifted-carrying"
  ++ " callers and the terminal-forward lane admits only proven terminal raise"
  ++ " callees; the target is an owed value continuation whose int result rides"
  ++ " Fiber.w[0] as signed64 with dispatcher status Abi.RETURN=2; entry stays"
  ++ " owed on the S4 value-continuation resume protocol, never silently admitted"

-- | Owed-work message for a proven @run*1@ continuation: the int
-- unbox\/rebox case over the @$wrun*@ application needs a kept-frame
-- resume. Haskell state at the safe point lives on the explicit
-- Haskell stack, never only in Java locals or frames.
owedRunContinuationMessage :: LM.Identity -> LM.Identity -> String
owedRunContinuationMessage entry scrut =
  "stm-main run continuation at " ++ LM.identName entry
  ++ " scrutinizes " ++ LM.identName scrut
  ++ " but is not lowered: case bodies are outside the REF/import lane and the"
  ++ " int unbox/rebox continuation needs the S4 resume protocol that keeps"
  ++ " Haskell state on the explicit Haskell stack (no Java-stack-carried Haskell"
  ++ " state); entry plus continuations stay owed, never silently admitted"

-- | Owed-work message for the @$wmain@ sequencing driver: nested int
-- cases over the four @$wrun*@ workers plus the @hPutStr2@\/@itos@\/
-- @unpackAppendCString#@ print applications need coordinator import
-- tables and the S4 multi-continuation resume protocol.
owedWMainMessage :: LM.Identity -> String
owedWMainMessage entry =
  "stm-main sequencing driver at " ++ LM.identName entry
  ++ " is not lowered: nested int cases over the four $wrun workers plus IO"
  ++ " print applications need coordinator import tables and the S4"
  ++ " multi-continuation resume protocol; entry stays owed, never silently admitted"

-- | Owed-work message for the @main1@ unit continuation over @$wmain@.
owedMain1Message :: LM.Identity -> String
owedMain1Message entry =
  "stm-main unit continuation at " ++ LM.identName entry
  ++ " is not lowered: the unit case over $wmain needs the same owed S4 resume"
  ++ " as its driver; entry stays owed, never silently admitted"

-- | Owed-work message for a proven @TrNameS@\/@Module@ constructor
-- static: facts only. Placement needs coordinator-supplied
-- authoritative import tables plus validated CAF\/address\/constructor
-- static kinds (the explicitly owed 'ModuleRefTailLower' follow-up).
owedConStaticMessage :: LM.Identity -> String
owedConStaticMessage entry =
  "stm-main constructor static at " ++ LM.identName entry
  ++ " has no tail-call method: constructor-static placement needs"
  ++ " coordinator-supplied authoritative import tables plus validated"
  ++ " CAF/address/constructor static kinds; facts only, never a dispatch"

-- | Facts message for an address-bytes string static: carried by the
-- statics table as @RefAddressBytes@, never banked at a lifted
-- position and never a method.
owedStringStaticMessage :: LM.Identity -> String
owedStringStaticMessage entry =
  "stm-main string static at " ++ LM.identName entry
  ++ " is address bytes for the statics table (never banked at a lifted"
  ++ " position); facts only, never a method"
