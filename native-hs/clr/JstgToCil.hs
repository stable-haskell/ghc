-- SPDX-License-Identifier: Apache-2.0
-- | Dual-tier JSTG 2.2 document to CIL assembly lowering.
--
-- Each top-level 'Ast.AstBind' becomes a static method on the module
-- class @\<unit\>.\<Module\>$Code@ (namespace = JSTG unit, type name =
-- JSTG module suffixed with @$Code@). The emitted assembly also
-- carries the 'GhcClrRtsGen.rtsTypeDefs' runtime model, so every
-- 'ConW1'/'ConR2'/'Thunk'/'Pap' reference below resolves locally.
--
-- Tier design (plan section 4.2):
--
-- * @$clrDirect@: a binding whose tail-position self-calls are all
--   scalar ('TInt64'\/'TFloat64') compiles to @\<name\>$clrDirect@
--   with a trailing @(int depth)@ parameter. The prologue throws the
--   dedicated 'GhcClrRtsGen' @BounceException@ once
--   @depth >= 'maxClrDirectDepth'@. When the declared parameters and
--   result are likewise all unboxed scalars, direct self-tail calls
--   compile to a terminal @tail. call@ of the @$clrDirect@ worker
--   itself ('directPrimLoop'); they consume neither stack nor budget.
--   Every other direct self-tail edge keeps the CIL back-edge (see
--   'emitSelfLoop').
-- * @$fiber@: any other depth-set binding compiles to
--   @\<name\>$fiber@ with the same depth parameter and guard. The
--   depth set holds every self-recursive binding plus every helper on
--   a tail cycle with one (see 'tailDepthSet'). Calls from a
--   depth-having method to a depth-set callee target the worker
--   directly with the threaded token (unchanged on tail edges,
--   @depth + 1@ otherwise); tail edges carry the @tail.@ prefix and
--   are method-terminal (see 'endArm'). A same-named wrapper forwards
--   with @depth 0@ for depth-less callers and Pap dispatch, itself
--   with @tail.@ so Pap-mediated tail cycles retain no frame on any
--   hop (See Note [Pap tail transparency]).
-- * Non-recursive bindings outside any tail cycle compile to one
--   plain static method.
--
-- Bounce decision: the bounce is a @newobj BounceException@
-- followed by @throw@ (NOT a @tail. call@ to a @Dispatcher.Bounce@
-- stub). Rationale: a single verifiable sequence that is return-type
-- agnostic (a @tail. call@ to a @void@ stub would not verify in
-- non-@void@ methods), needs no cross-type call-site plumbing, and
-- keeps genuinely stack-consuming (non-tail) nesting bounded by
-- construction: 'maxClrDirectDepth' consuming frames can never
-- accumulate silently, so 'StackOverflowException' cannot surface
-- from lowered recursion. Tail cycles retain no frames and consume
-- no budget, so they neither overflow nor bounce. A future
-- dispatcher loop catches @BounceException@ and resumes on the
-- explicit 'Fiber' stack.
--
-- Day-1 deviations (documented, not hidden): 0-argument
-- @updatable@\/@single-entry@ closures lower strictly (one 'Thunk'
-- allocation shared across uses, settled value published via
-- @Thunk.Publish@ which carries the @Volatile.Write@ release-store);
-- full lazy forcing via @Thunk.Evaluate@ arrives with the dispatcher.
-- Tail-position 2-arity constructors in a @$clrDirect@ loop allocate
-- the mutable @ConTmcR2@ tail cell; all other Day-1 constructors use
-- the immutable @ConR2@. Day-2 general constructors lower through the
-- JSTG constructor table ('ConData' tag plus mixed lanes) with
-- @DataAlt@ tag-switch dispatch, and @$unboxed@ pairs lower onto
-- stack-allocated value-type carriers (see Note [Value-tuple
-- structs]) with @MultiAlt@ lane projection. Partial application
-- builds a @Pap@ value; executing it awaits @Pap.Apply@.
--
-- State tokens (@State#@) are leniently erased: state arguments are
-- dropped (they carry no runtime content) and stateful primops return
-- the all-object value-type pair carrier, so ordinary @MultiAlt@
-- casing threads the nominal state. @MVar#@ takes block while empty (see
-- Note [Blocking MVar Takes] in 'GhcClrRtsGen'); 'tryTakeMVar#' and
-- friends never block.
--
-- 'lowerDocLenient' lowers real GHC modules binding-by-binding,
-- replacing refused bindings (and every cross-module reference) with
-- typed link stubs: the emitted assembly proves structural
-- verifiability (mangling, TyCon tables, Pap, Thunk CAFs), not link
-- or runtime behavior.
module JstgToCil
  ( maxClrDirectDepth
  , lowerDoc
  , lowerDocWithName
  , lowerDocWithEntry
  , indexList
  , totalLast
  , lowerDocLenient
  , lowerBootAssembly
  , lowerBootAssemblyWithEntry
  , lowerDocsStrict
  , lowerDocsWithEntryStrict
  , refusalClass
  , pinvokeModuleEntry
  , isStaticPInvokeCall
  , pinvokeRetType
  , sanitizeName
  , sanitizeNameB7
  , sanitizeNameB7Str
  , conKey
  , conKeyB7
  , tyconKey
  , lowerConShape
  , ConShape (..)
  , vtPairType
  , vtDescOfType
  , vtDesc
  , vtLaneOfType
  , VtLane (..)
  , VtDesc (..)
  , peepholeB3
  , peepholeMethodB3
  , peepholeAssemblyB3
  , peepholeSavingsB3
  , peepholeTier7B3
  , peepholeMethodTier7B3
  , peepholeAssemblyTier7B3
  , peepholeSavingsTier7B3
  , deadLocalsB7
  , pruneDeadLocalsB7
  , tightenTailB7
  , checkTailPrefixB7
  , checkTailContextB7
  , optBodyTier7B3
  , optMethodTier7B3
  , optAssemblyTier7B3
  , dedupSortedB3
  , distinctCountB3
  , concatDiffB3
  , renderIl
  , checkIlAssembly
  , checkCilStackMetadata
  , ilStackPeak
  , checkIlTailParity
  , IlBody (..)
  , IlTryCatch (..)
  , mscorlibExceptionRef
  , mkIlTryCatch
  , mkIlAsyncCatch
  , checkIlTryCatch
  , renderIlTryCatch
  , ilRaiseInstrs
  , mkIlRaiseCatch
  , mkIlStructuredCatch
  , checkIlAtomicInstr
  , checkIlAtomicInstrs
  , ilInterlockedCompareExchangeObj
  , ilInterlockedExchangeObj
  , ilVolatileReadObj
  , ilVolatileWriteObj
  , mutVarCellSite
  , mvarCellSite
  , mvarFullSite
  , ilMutVarAtomicRead
  , ilMutVarAtomicWrite
  , ilMutVarCompareExchange
  , ilMutVarExchange
  , ilMVarAtomicPeek
  , ilMVarAtomicIsEmpty
  , threadYieldSite
  , threadSleepSite
  , ilThreadYield
  , ilThreadDelay
  , rtsForkSite
  , rtsTakeMVarSite
  , rtsPutMVarSite
  , rtsYieldSite
  , clrRtsHookSites
  , hsThreadYieldMethod
  , rtsTypeDefsWithHooks
  , checkClrRtsHooks
  , isFloatCmp
  , lowerFloatCmp
  ) where

import CilAst
  ( CallSite (..)
  , CilAssembly (..)
  , CilEntryPoint (..)
  , CilField (..)
  , CilInstr (..)
  , CilLocal (..)
  , CilMethod (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , CilVersion (..)
  , CilPInvoke (..)
  , ConvKind (..)
  , ElemKind (..)
  , FieldRefSite (..)
  , IndKind (..)
  , Label (..)
  , SwitchPlan (..)
  , denseSwitch
  , staticRodataInstrs
  , mscorlibRef
  , rtConsole
  , rtEnvironment
  , rtException
  , rtStopwatch
  , rtStreamWriter
  , rtString
  , rtStringBuilder
  , rtTextWriter
  , sysConsole
  , sysMath
  , sysMathF
  , sysObject
  , sysInterlocked
  , sysThread
  , sysVolatile
  , version0000
  )
import Control.Monad (foldM, when)
import Data.Char (ord)
import Data.Int (Int32, Int64)
import Data.List (isPrefixOf, isSuffixOf, partition, sortOn, stripPrefix)
import Data.Word (Word32)
import GHC.Float (castWord32ToFloat, castWord64ToDouble, float2Double)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified GhcClrRtsGen as Rts
import qualified Jstg.Ast as Ast

-- Note [Fiber depth budget calibration]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The depth token bounds simultaneously-live CIL frames.
-- See Note [Tail cycles and depth threading].
-- Tail edges reuse the token and
-- direct self-tail calls compile to CIL back-edges, so only genuinely
-- frame-growing (non-tail) nesting consumes budget. The budget must
-- clear the tallest legitimate non-tail spine a canonical program can
-- build while keeping unbounded spines fail-closed (no catcher for
-- 'BounceException' exists until the dispatcher loop lands).
--
-- Calibration (observed live, canonical
-- @benchmarks\/suite\/tier2\/addr-scan-copy:default@): the cold
-- sidecar renderer composes @unlinesSidecar@ (one depth level per
-- output line, entered at the line index) with @appendChars@ (one
-- level per character of the already-assembled line, entered
-- tail-edge at the line index, so the peak is
-- @lineIndex + lineLength + 1@). Six-digit @--seed=1@ seeds peak at
-- depth 63; the nine-digit INV-TEST-004 canary seed
-- (@seed ^ 0x9E3779B9@) lengthens every sample line by three
-- characters and peaks at 66, which aborted the process with an
-- uncaught 'BounceException' (exit 134\/SIGABRT) after stdout had
-- already printed. 512 keeps every realistic rendering spine
-- (sidecar lines in the dozens, assembled lines under a hundred
-- characters, decimal rendering under twenty digits) at 4x+ margin
-- while a 10000-deep spine (canonical @rb-tree-map@) still bounces
-- loudly instead of approaching the host stack: 512 small-locals
-- fiber frames occupy tens of kilobytes, orders of magnitude below
-- .NET thread stacks.
-- | CIL frame-depth budget between Fiber bounces. Guarded methods
-- throw @BounceException@ instead of recursing once @depth@ reaches
-- this value (plan Tier A\/C guard).
-- See Note [Fiber depth budget calibration].
maxClrDirectDepth :: Int
maxClrDirectDepth = 512

-- | Lower a JSTG 2.2 document, naming the assembly after its unit.
lowerDoc :: Ast.AstDoc -> Either String CilAssembly
lowerDoc doc = lowerDocWithName (Ast.astUnit doc) doc

-- | Lower a JSTG 2.2 document into an explicitly named assembly.
lowerDocWithName :: String -> Ast.AstDoc -> Either String CilAssembly
lowerDocWithName = lowerDocWithNameEntry Nothing

-- | Lower a JSTG 2.2 document into an explicitly named assembly with
-- a runnable entry point: a public static @Main(string[])@ method
-- that invokes the linked entry closure (see 'canonEntryMethod').
-- Used for canonical programs ('MstgToCilDll.mstgToDllEntry'); the
-- entry-less assembly stays the default for every other caller.
lowerDocWithEntry :: String -> String -> Ast.AstDoc
  -> Either String CilAssembly
lowerDocWithEntry entry = lowerDocWithNameEntry (Just entry)

-- | Entry-optional worker behind 'lowerDocWithName' and
-- 'lowerDocWithEntry'.
lowerDocWithNameEntry :: Maybe String -> String -> Ast.AstDoc
  -> Either String CilAssembly
lowerDocWithNameEntry ment asmName doc = do
  when (null asmName) (Left "lowerDoc: empty assembly name")
  binds <- collectBinds doc
  ordered <- planBindings binds
  let codeRef = codeTypeRef doc
      conMap = buildConMap (Ast.astTycons doc) (Ast.astConstructors doc)
      tyconMap = buildTyconMap (Ast.astTycons doc)
  table <- buildCallees (Map.fromList [(planKey p, codeRef) | p <- ordered])
    ordered
  (paps, exts, extVals) <- planAssembly [(codeRef, p) | p <- ordered]
    [(codeRef, e) | e <- Ast.astExternals doc]
  let dSet = tailDepthSet ordered
  methodGroups <- mapM (\plan -> do
      ctx <- buildLocalCtx dSet plan
      fst <$> lowerBinding codeRef codeRef table conMap tyconMap False ctx paps exts
        extVals plan)
    ordered
  -- Strict assemblies never build 'PapExt' values, so their
  -- dispatch arms (which would call the undeclared 'ext_' stubs)
  -- are filtered out; the remaining codes are unchanged, and any
  -- future 'PapExt' value still refuses at lowering, never
  -- silently. Lenient mode keeps every arm (see
  -- 'lowerDocLenient').
  papApplies <- lowerPapApplyMethods codeRef
    [t | t <- papTargets paps, not (isPapExtTarget t)]
  entryMains <- case ment of
    Nothing -> return []
    Just entry -> fmap (: []) (canonEntryMethod entry ordered codeRef)
  let methods = sortOn metName (concat methodGroups ++ papApplies ++ entryMains)
  when (null methods) (Left "lowerDoc: no methods generated")
  case ment of
    Nothing -> return ()
    Just _ -> case filter ((== "Main") . metName) methods of
      [_, _] ->
        Left "canonical entry collides with an emitted Main method"
      [_] -> return ()
      _ -> Left "internal: canonical entry method missing"
  let codeDef = CilTypeDef
        { tdNamespace = Ast.astUnit doc
        , tdName = codeTypeName doc
        , tdPublic = True
        , tdSealed = True
        , tdAbstract = False
        , tdExtends = sysObject
        , tdFields = []
        , tdMethods = methods
        }
      entryPoint = case ment of
        Nothing -> Nothing
        Just _ -> Just (CilEntryPoint (Ast.astUnit doc)
          (codeTypeName doc) "Main")
  Right (CilAssembly asmName version0000 (rtsTypeDefsWithHooks ++ [codeDef]) entryPoint)

-- | Synthesize the runnable entry method for a canonical program
-- (see Note [Canonical Handles and Text IO]): @Main@ stashes nothing
-- (the argument vector is read live by the 'getArgs2' builtin),
-- pushes a null for every erased entry parameter, and invokes the
-- linked entry closure. The @:Main@ wrapper wins over a same-named
-- user binding, mirroring link pruning; anything else ambiguous or
-- missing refuses closed.
canonEntryMethod :: String -> [BindingPlan] -> CilTypeRef
  -> Either String CilMethod
canonEntryMethod entry ordered codeRef = do
  plan <- case [p | p <- ordered, bpName p == entry] of
    [] -> Left ("canonical entry not found: " ++ entry)
    [p] -> Right p
    cands -> case [p | p <- cands, binderModule p == Just ":Main"] of
      [p] -> Right p
      _ -> Left ("canonical entry ambiguous: " ++ entry)
  let params = bpParams plan
      ret = bpRet plan
      site = CallSite codeRef (bpEmit plan) False [] ret (map snd params)
      callBody = concatMap defaultFor (map snd params) ++ [ICall site]
      tailPop = if ret == TVoid then [] else [IPop]
  Right (CilMethod "Main" TVoid [("args", TSzArray TString)] True True
    False True [] Nothing (callBody ++ tailPop ++ [IRet]) Nothing False)
  where
    binderModule :: BindingPlan -> Maybe String
    binderModule plan = case bpBind plan of
      Ast.AstBind binder _ -> Ast.identModule (Ast.binderIdent binder)

-- | Lower a document leniently for the boot-archive probe: every
-- binding is attempted; refused bindings (and every cross-module
-- external reference) become typed link stubs, so the emitted
-- assembly always covers the whole module. Returns the assembly plus
-- @(binding, reason)@ refusals in plan order.
lowerDocLenient :: Ast.AstDoc -> Either String (CilAssembly, [(String, String)])
lowerDocLenient doc = do
  when (null (Ast.astUnit doc)) (Left "lowerDoc: empty assembly name")
  binds <- collectBinds doc
  ordered <- planBindings binds
  let codeRef = codeTypeRef doc
      conMap = buildConMap (Ast.astTycons doc) (Ast.astConstructors doc)
      tyconMap = buildTyconMap (Ast.astTycons doc)
  siblings <- buildCallees (Map.fromList [(planKey p, codeRef) | p <- ordered])
    ordered
  extTriples <- mapM (externalCallee codeRef) (Ast.astExternals doc)
  let exts0 = [(key, cal) | (key, cal, _) <- extTriples]
      extStubs = sortOn metName [method | (_, _, method) <- extTriples]
      table = Map.union siblings (Map.fromList exts0)
  (paps, extMap, extVals) <- planAssembly [(codeRef, p) | p <- ordered]
    [(codeRef, e) | e <- Ast.astExternals doc]
  let dSet = tailDepthSet ordered
  lowered <- mapM (tryBinding codeRef table conMap tyconMap paps extMap extVals dSet)
    ordered
  papApplies <- lowerPapApplyMethods codeRef (papTargets paps)
  let methods = sortOn metName (concatMap fst lowered ++ papApplies)
      refusals = [(name, why) | (_, Just (name, why)) <- lowered]
      codeDef = CilTypeDef
        { tdNamespace = Ast.astUnit doc
        , tdName = codeTypeName doc
        , tdPublic = True
        , tdSealed = True
        , tdAbstract = False
        , tdExtends = sysObject
        , tdFields = []
        , tdMethods = dedupeMethods (methods ++ extStubs)
        }
  when (null (methods ++ extStubs)) (Left "lowerDoc: no methods generated")
  Right (CilAssembly (Ast.astUnit doc) version0000
    (rtsTypeDefsWithHooks ++ [codeDef]) Nothing, refusals)
  where
    -- | Attempt one binding; on refusal emit a stub and record why.
    tryBinding :: CilTypeRef -> Map.Map String Callee
      -> Map.Map String ConShape -> Map.Map String [(Integer, String)]
      -> Map.Map String PapTarget -> Map.Map (String, Int) Callee
      -> Map.Map String PapTarget -> Set.Set String -> BindingPlan
      -> Either String ([CilMethod], Maybe (String, String))
    tryBinding codeRef table conMap tyconMap paps exts extVals dSet plan = do
      ctx <- case buildLocalCtx dSet plan of
        Left _ -> Right (LocalCtx Map.empty [])
        Right c -> Right c
      case lowerBinding codeRef codeRef table conMap tyconMap True ctx paps exts
          extVals plan of
        Right (ms, _) -> Right (ms, Nothing)
        -- A refused parent still leaves its lifted locals referenced
        -- (direct calls and the joint Pap dispatcher target the
        -- '<top>$l<n>' methods), so stub every lifted local alongside
        -- the parent: every emitted reference resolves in 'writeDll'.
        Left why -> Right (stubMethod plan
          : [stubMethod p | (_, p, _) <- lcxPlans ctx]
          , Just (bpName plan, why))

-- | Lower a whole boot corpus jointly into one assembly: every
-- document is planned, named, and dispatched in a single callee\/Pap
-- namespace, so cross-module references resolve to the target's home
-- code class instead of refusing as unknown Pap targets. Each
-- binding still lowers into its own module's code class (one class
-- per document, named as in single-document lowering), and every
-- home class carries the joint Pap dispatcher. Returns the merged
-- assembly plus @(binding, reason)@ refusals in plan order; the
-- Phase-2B boot leg requires the refusal list to be empty.
lowerBootAssembly :: String -> [Ast.AstDoc]
  -> Either String (CilAssembly, [(String, String)])
lowerBootAssembly asmName docs = lowerBootAssemblyEntry Nothing asmName docs

-- | Lower a multi-document boot assembly into an explicitly named
-- assembly with a runnable entry point: a public static
-- @Main(string[])@ on a dedicated @<asmName>.Entry@ type that invokes
-- the linked entry closure in its home code class (see Note [Boot
-- Assembly Entry]). Canonical multi-module Tier-2 programs (helper
-- modules plus @Main@) need this: the entry-less assembly stays the
-- default for every other caller.
lowerBootAssemblyWithEntry :: String -> String -> [Ast.AstDoc]
  -> Either String (CilAssembly, [(String, String)])
lowerBootAssemblyWithEntry entry asmName docs =
  lowerBootAssemblyEntry (Just entry) asmName docs

-- | Strict joint lowering of several documents into one assembly
-- (see 'lowerBootAssembly'): any per-binding refusal fails the whole
-- lowering closed instead of emitting a link stub, so a runnable
-- multi-module program never silently executes a stub body. An empty
-- document list or assembly name refuses as well.
lowerDocsStrict :: String -> [Ast.AstDoc] -> Either String CilAssembly
lowerDocsStrict asmName docs = strictJoint Nothing asmName docs

-- | Strict joint lowering with a runnable entry point (see
-- 'lowerBootAssemblyWithEntry' and 'lowerDocsStrict').
lowerDocsWithEntryStrict :: String -> String -> [Ast.AstDoc]
  -> Either String CilAssembly
lowerDocsWithEntryStrict entry asmName docs =
  strictJoint (Just entry) asmName docs

strictJoint :: Maybe String -> String -> [Ast.AstDoc]
  -> Either String CilAssembly
strictJoint ment asmName docs = do
  when (null asmName) (Left "lowerDocsStrict: empty assembly name")
  when (null docs) (Left "lowerDocsStrict: empty document list")
  (asm, refusals) <- lowerBootAssemblyEntry ment asmName docs
  case refusals of
    [] -> Right asm
    _ -> Left ("lowerDocsStrict: joint lowering refused "
      ++ show (length refusals) ++ " binding(s): "
      ++ show (take 3 refusals))

-- | Entry-optional worker behind 'lowerBootAssembly' and
-- 'lowerBootAssemblyWithEntry'.
lowerBootAssemblyEntry :: Maybe String -> String -> [Ast.AstDoc]
  -> Either String (CilAssembly, [(String, String)])
lowerBootAssemblyEntry ment asmName docs = do
  when (null asmName) (Left "lowerDoc: empty assembly name")
  let sorted = sortOn (\d -> (Ast.astUnit d, Ast.astModule d)) docs
  checkDistinct "duplicate boot module: "
    [Ast.astUnit d ++ "." ++ Ast.astModule d | d <- sorted]
  tagged <- mapM tagDoc sorted
  let homeMeta = Map.fromList
        [ (home, (Ast.astUnit d, codeTypeName d, stubsForDoc home d))
        | (home, d, _) <- tagged ]
      plans0 = [b | (_, _, binds) <- tagged, b <- binds]
  plans <- Map.size homeMeta `seq` planBindings plans0
  let bindKeys = [bindKey b | (_, _, binds) <- tagged, b <- binds]
  checkDistinct "duplicate boot binding: " bindKeys
  let homeOf = Map.fromList
        [(bindKey b, home) | (home, _, binds) <- tagged, b <- binds]
  table <- buildCallees homeOf plans
  conMap <- mergeChecked "constructor conflict: "
    [ buildConMap (Ast.astTycons d) (Ast.astConstructors d)
    | (_, d, _) <- tagged ]
  tyconMap <- mergeChecked "tycon conflict: "
    [buildTyconMap (Ast.astTycons d) | (_, d, _) <- tagged]
  planPairs <- mapM (tagPlan homeOf) plans
  let extPairs = [(home, e) | (home, d, _) <- tagged
                            , e <- Ast.astExternals d]
      papHostRef = CilTypeRef Nothing asmName "PapDispatch"
  (paps, extMap, extVals) <- planAssembly planPairs extPairs
  let dSet = tailDepthSet plans
  lowered <- Map.size paps `seq` Map.size conMap `seq` Map.size tyconMap `seq`
    mapM (tryJoint papHostRef table conMap tyconMap paps extMap extVals homeOf dSet)
      plans
  let usedPapCodes = Set.unions [u | (_, _, u, _) <- lowered]
      livePapTargets = [t | t <- papTargets paps
                          , Set.member (papTargetCode t) usedPapCodes]
  papApplies <- lowerPapApplyMethods papHostRef livePapTargets
  let refusals = [(name, why) | (_, _, _, Just (name, why)) <- lowered]
      byHome = Map.fromListWith (++)
        [(home, ms) | (home, ms, _, _) <- lowered]
      codeDef home ms =
        let (ns, nm, stubs) = Map.findWithDefault ("Boot", "Boot$Code", []) home homeMeta
        in CilTypeDef
          { tdNamespace = ns
          , tdName = nm
          , tdPublic = True
          , tdSealed = True
          , tdAbstract = False
          , tdExtends = sysObject
          , tdFields = []
          , tdMethods = dedupeMethods
              (sortOn metName ms ++ stubs)
          }
      papHostDef = CilTypeDef
        { tdNamespace = asmName
        , tdName = "PapDispatch"
        , tdPublic = True
        , tdSealed = True
        , tdAbstract = False
        , tdExtends = sysObject
        , tdFields = []
        , tdMethods = papApplies
        }
      homes = sortOn (\r -> (ctrNamespace r, ctrName r))
        (Map.keys byHome)
      codeDefs = [codeDef home (byHome Map.! home) | home <- homes]
  (entryDefs, entryPoint) <-
    bootEntryDef ment asmName plans homeOf refusals homeMeta
  Right (CilAssembly asmName version0000
    (rtsTypeDefsWithHooks ++ (papHostDef : codeDefs) ++ entryDefs)
    entryPoint, refusals)
  where
    stubsForDoc :: CilTypeRef -> Ast.AstDoc -> [CilMethod]
    stubsForDoc home d =
      let s = case mapM (externalCallee home) (Ast.astExternals d) of
                Right triples -> sortOn metName [m | (_, _, m) <- triples]
                Left _ -> []
      in forceMethods s `seq` s
    forceMethods :: [CilMethod] -> ()
    forceMethods = foldr (\m r -> length (metName m) `seq` length (metLocals m) `seq` length (metBody m) `seq` r) ()
    tagDoc :: Ast.AstDoc
      -> Either String (CilTypeRef, Ast.AstDoc, [Ast.AstBind])
    tagDoc d = return (codeTypeRef d, d, collectBindsAllowEmpty d)
    bindKey :: Ast.AstBind -> String
    bindKey (Ast.AstBind binder _) = identKey (Ast.binderIdent binder)
    tagPlan :: Map.Map String CilTypeRef -> BindingPlan
      -> Either String (CilTypeRef, BindingPlan)
    tagPlan homeOf plan = case Map.lookup (planKey plan) homeOf of
      Just home -> Right (home, plan)
      Nothing -> Left ("internal: no home class for " ++ planKey plan)
    tryJoint :: CilTypeRef -> Map.Map String Callee
      -> Map.Map String ConShape -> Map.Map String [(Integer, String)]
      -> Map.Map String PapTarget -> Map.Map (String, Int) Callee
      -> Map.Map String PapTarget -> Map.Map String CilTypeRef
      -> Set.Set String -> BindingPlan
      -> Either String (CilTypeRef, [CilMethod], Set.Set Int, Maybe (String, String))
    tryJoint papHost table conMap tyconMap paps exts extVals homeOf dSet plan = do
      home <- case Map.lookup (planKey plan) homeOf of
        Just h -> Right h
        Nothing -> Left ("internal: no home class for " ++ planKey plan)
      ctx <- case buildLocalCtx dSet plan of
        Left _ -> Right (LocalCtx Map.empty [])
        Right c -> Right c
      case lowerBinding home papHost table conMap tyconMap True ctx paps exts
          extVals plan of
        Right (ms, used) ->
          forceMethods ms `seq` Set.size used `seq` Right (home, ms, used, Nothing)
        -- As in 'tryBinding': a refused parent's lifted locals stay
        -- referenced (cross-module direct calls and the joint Pap
        -- dispatcher), so stub every lifted local alongside the
        -- parent, keeping 'writeDll' reference-closed.
        Left why ->
          let stubs = stubMethod plan : [stubMethod p | (_, p, _) <- lcxPlans ctx]
          in forceMethods stubs `seq` length why `seq`
               Right (home, stubs, Set.empty, Just (bpName plan, why))
    mergeChecked :: (Ord k, Eq v, Show k) => String -> [Map.Map k v]
      -> Either String (Map.Map k v)
    mergeChecked prefix = foldM insert Map.empty . concatMap Map.toList
      where
        insert acc (k, v) = case Map.lookup k acc of
          Nothing -> Right (Map.insert k v acc)
          Just v2
            | v2 == v -> Right acc
            | otherwise -> Left (prefix ++ show k)

-- Note [Boot Assembly Entry]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'lowerBootAssemblyEntry' with no entry name preserves the legacy
-- entry-less boot assembly byte-for-byte (no extra type, 'Nothing'
-- entry point). With an entry name, the worker resolves the entry
-- binding across the joint plan list exactly like 'canonEntryMethod'
-- (missing or ambiguous refuses closed, preferring a @:Main@
-- binder), then refuses when that binding itself was lowered to a
-- link stub: running the entry against a stub body would silently
-- execute the type default. Otherwise it emits a dedicated
-- @<asmName>.Entry@ type carrying a public static @Main(string[])@
-- that pushes entry-parameter defaults and invokes the entry closure
-- in its home code class. The dedicated type keeps home classes
-- untouched, so an entry never collides with a same-named user
-- method; a module code class already claiming @<asmName>.Entry@
-- refuses closed instead of shadowing it.
--
-- | Synthesize the runnable entry type for a multi-document boot
-- assembly (see Note [Boot Assembly Entry]): the entry-less case
-- contributes no types and no entry point.
bootEntryDef :: Maybe String -> String -> [BindingPlan]
  -> Map.Map String CilTypeRef -> [(String, String)]
  -> Map.Map CilTypeRef (String, String, [CilMethod])
  -> Either String ([CilTypeDef], Maybe CilEntryPoint)
bootEntryDef Nothing _ _ _ _ _ = Right ([], Nothing)
bootEntryDef (Just entry) asmName plans homeOf refusals homeMeta = do
  plan <- case [p | p <- plans, bpName p == entry] of
    [] -> Left ("canonical entry not found: " ++ entry)
    [p] -> Right p
    cands -> case [p | p <- cands, bootBinderModule p == Just ":Main"] of
      [p] -> Right p
      _ -> Left ("canonical entry ambiguous: " ++ entry)
  case lookup entry refusals of
    Just why -> Left ("boot entry refused: " ++ entry ++ ": " ++ why)
    Nothing -> return ()
  home <- case Map.lookup (planKey plan) homeOf of
    Just h -> Right h
    Nothing -> Left ("internal: no home class for " ++ planKey plan)
  when (any (\ (ns, nm, _) -> ns == asmName && nm == bootEntryType)
    (Map.elems homeMeta))
    (Left "boot entry collides with a module code class: Entry")
  let params = bpParams plan
      ret = bpRet plan
      site = CallSite home (bpEmit plan) False [] ret (map snd params)
      callBody = concatMap defaultFor (map snd params) ++ [ICall site]
      tailPop = if ret == TVoid then [] else [IPop]
      mainMeth = CilMethod "Main" TVoid [("args", TSzArray TString)]
        True True False True [] Nothing (callBody ++ tailPop ++ [IRet])
        Nothing False
      entryDef = CilTypeDef
        { tdNamespace = asmName
        , tdName = bootEntryType
        , tdPublic = True
        , tdSealed = True
        , tdAbstract = False
        , tdExtends = sysObject
        , tdFields = []
        , tdMethods = [mainMeth]
        }
  return ([entryDef], Just (CilEntryPoint asmName bootEntryType "Main"))
  where
    bootEntryType = "Entry"
    bootBinderModule p = case bpBind p of
      Ast.AstBind binder _ -> Ast.identModule (Ast.binderIdent binder)

-- | Drop duplicate method names (first wins): real methods precede
-- stubs, and external stubs are deduplicated by name.
dedupeMethods :: [CilMethod] -> [CilMethod]
dedupeMethods = go Map.empty
  where
    go :: Map.Map String () -> [CilMethod] -> [CilMethod]
    go _ [] = []
    go seen (m : rest)
      | Map.member (metName m) seen = go seen rest
      | otherwise = m : go (Map.insert (metName m) () seen) rest

-- | A link stub for a refused binding: same emitted wrapper name and
-- signature, body returns the type default.
stubMethod :: BindingPlan -> CilMethod
stubMethod plan = CilMethod (bpEmit plan) (bpRet plan) (bpParams plan)
  True True False True [] Nothing (stubBody (bpRet plan) ++ [IRet]) Nothing False

-- ------------------------------------------- Phase 2B pre-pass types

-- | One lambda-liftable local function occurrence. 'lfScope' is the
-- lexical scope at the definition site (used to bound the transitive
-- capture closure: only names visible here may join the captures).
data LocalFun = LocalFun
  { lfBind :: Ast.AstBind
  , lfFree :: [String]
  , lfMethod :: String
  , lfKey :: String
  , lfScope :: Set.Set String
  } deriving (Show)

-- | Per-binding local context: lifted signatures plus the extended
-- plans (free variables first, all boxed) for method emission.
data LocalCtx = LocalCtx
  { lcxSigs :: Map.Map String LocalCallee
  , lcxPlans :: [(String, BindingPlan, [String])]
  } deriving (Show)

-- | Build the local context for one planned binding: extend every
-- local plan with its lifted free variables (all boxed to @object@)
-- and record the direct-call signature. Planning a local reuses
-- 'planBinding', so depth guards and worker\/wrapper splits apply to
-- join-point loops exactly as they do at top level. @dSet@ is the
-- document 'tailDepthSet': tail-cycle locals join the depth
-- discipline even when they never call themselves.
buildLocalCtx :: Set.Set String -> BindingPlan -> Either String LocalCtx
buildLocalCtx dSet plan = case bpBind plan of
  Ast.AstBind _ (Ast.AstConRhs _ _ _ _) ->
    Right (LocalCtx Map.empty [])
  Ast.AstBind _ (Ast.AstClosure _ _ _ _ _ _ _) -> do
    -- Lifted-local method names ('<top>$l<n>') are qualified by
    -- the top-level plan key, matching 'planAssembly': the same
    -- binder name recurs across boot modules, so the bare
    -- 'bpName' would collide in the joint namespace.
    let topName = planKey plan
        funs = collectLocalFuns topName (bpBind plan)
    pairs <- mapM (extendLocal dSet topName) funs
    let sigs = Map.fromList [(lfKey lf, sig) | (lf, sig, _) <- pairs]
    return (LocalCtx sigs [(lfKey f, p, lfFree f) | (f, _, p) <- pairs])

-- | Lift one local function: the extended plan (free-variable slots
-- first, all boxed) plus its direct-call signature. Shared by
-- 'buildLocalCtx' and the assembly Pap pre-pass so method names and
-- lifted signatures agree by construction. A tail-cycle local in
-- @dSet@ takes the guarded worker\/wrapper split (see Note [Tail
-- cycles and depth threading]) exactly like a self-recursive one.
extendLocal :: Set.Set String -> String -> LocalFun
  -> Either String (LocalFun, LocalCallee, BindingPlan)
extendLocal dSet topName lf@(LocalFun bind frees method key _) = do
  base0 <- planBinding bind
  let base
        | not (bpDepth base0) && Set.member key dSet =
            base0 { bpDepth = True }
        | otherwise = base0
  -- A recursive local lists itself among its free variables, but the
  -- lifted method must not take itself as a parameter: recursive
  -- references resolve to the method itself (direct calls) or its Pap
  -- code (value positions), so loading the self slot would diverge.
  -- Every other capture rides a leading object parameter as before.
  let captures = [f | f <- frees, f /= key]
      freeParams = [(f, TObject) | f <- captures]
      -- A zero-argument join point ('jumped-to') is still a callable
      -- control-flow target, never an inline value: record it so call
      -- sites direct-call the lifted method instead of building a Pap.
      isJoin = case bind of
        Ast.AstBind _ (Ast.AstClosure update _ _ args _ _ _) ->
          null args && update == "jumped-to"
        _ -> False
      plan = base { bpName = method
                 , bpParams = freeParams ++ bpParams base
                 , bpEmit = sanitizeName method
                 , bpEmitWorker = sanitizeName (method ++ "$w")
                 }
      sig = LocalCallee (bpEmit plan)
        (if bpDepth plan then Just (bpEmitWorker plan) else Nothing)
        (map snd (bpParams plan)) (bpRet plan) (bpDepth plan)
        (Just ("local:" ++ topName ++ "$" ++ key))
        captures
        isJoin
  return (lf, sig, plan)

-- | The method-name supply for lifted locals never collides with
-- guest methods: guest emission sanitizes bare binding names while
-- lifted names always contain a @$l@ segment after the top name.
-- (Documented for the @name-collision@ probe class.)

-- | Collect every closure-with-arguments in a binding body (including
-- nested lets and rec groups) with deterministic
-- @<top>$l<k>@ method names, plus zero-argument join points
-- (@jumped-to@): a join is a callable control-flow target even when
-- it takes no arguments, so it lifts to a method exactly like a
-- function. Every other argument-free closure stays a thunk. Free
-- variables come from the producer's
-- @free@ list filtered to lexically in-scope locals (parameters and
-- enclosing let binders); globals resolve directly and need no
-- capture.
collectLocalFuns :: String -> Ast.AstBind -> [LocalFun]
collectLocalFuns top (Ast.AstBind binder rhs) =
  closeLocalFrees (snd (goBind top binder rhs
    (Set.fromList (paramKeys rhs), 0 :: Int)))
  where
    paramKeys :: Ast.AstRhs -> [String]
    paramKeys (Ast.AstClosure _ _ _ args _ _ _) =
      map (identKey . Ast.binderIdent) args
    paramKeys _ = []
    goBind :: String -> Ast.AstBinder -> Ast.AstRhs
      -> (Set.Set String, Int) -> (Set.Set String, [LocalFun])
    goBind _ _ (Ast.AstConRhs _ _ _ _) _ = (Set.empty, [])
    goBind topName _ (Ast.AstClosure _ _ _ args body _ _) (scope, n) =
      let (scope', _, funs) = goExpr topName body
            (Set.union scope
              (Set.fromList (map (identKey . Ast.binderIdent) args)), n, [])
      in (scope', funs)
    goExpr :: String -> Ast.AstExpr -> (Set.Set String, Int, [LocalFun])
      -> (Set.Set String, Int, [LocalFun])
    goExpr _ (Ast.AstLit _) sc = sc
    goExpr _ (Ast.AstCon _ _ _) sc = sc
    goExpr _ (Ast.AstOp _ _ _ _) sc = sc
    goExpr _ (Ast.AstApp _ _) sc = sc
    goExpr topName (Ast.AstCase scrut cbinder _ alts) (scope, n, funs) =
      -- The scrutinee is scanned in the incoming scope; every arm
      -- body sees the case binder plus its own arm binders. Arm
      -- scopes never leak into sibling arms (the counter and the
      -- collected locals still thread through). Without the arm
      -- binders here, a closure that captures a case-bound variable
      -- (for example @act@ capturing @tv#700@ in @stmCommit@) loses
      -- the capture and its body fails to lower as unbound.
      let (scopeS, nS, funsS) = goExpr topName scrut (scope, n, funs)
          base = Set.insert (identKey (Ast.binderIdent cbinder)) scopeS
          go (sc, nn, fs) (Ast.AstAlt _ binders e) =
            let armScope = Set.union sc (Set.fromList
                  [identKey (Ast.binderIdent b) | b <- binders])
                (_, nn', fs') = goExpr topName e (armScope, nn, fs)
            in (sc, nn', fs')
          -- Total: explicit strict recursion over case arms
          -- (no bare 'foldl'').
          foldAlts acc [] = acc
          foldAlts acc (a : rest) =
            let acc' = go acc a in acc' `seq` foldAlts acc' rest
      in foldAlts (base, nS, funsS) alts
    goExpr topName (Ast.AstTick _ e) sc = goExpr topName e sc
    goExpr topName (Ast.AstLet _ binds body) sc =
      goLet topName binds body sc
    goExpr topName (Ast.AstLetNoEscape _ binds body) sc =
      goLet topName binds body sc
    goLet :: String -> [Ast.AstBind] -> Ast.AstExpr
      -> (Set.Set String, Int, [LocalFun])
      -> (Set.Set String, Int, [LocalFun])
    goLet topName binds body (scope, n, funs) =
      let scope1 = Set.union scope (Set.fromList
            [identKey (Ast.binderIdent b) | Ast.AstBind b _ <- binds])
          (_, n1, funs1) =
            foldBinds (scope1, n, funs) binds
          -- Total: explicit strict recursion over let bindings
          -- (no bare 'foldl'').
          foldBinds acc [] = acc
          foldBinds acc (b : rest) =
            let acc' = goLocal topName scope1 acc b
            in acc' `seq` foldBinds acc' rest
      in goExpr topName body (scope1, n1, funs1)
    goLocal :: String -> Set.Set String
      -> (Set.Set String, Int, [LocalFun])
      -> Ast.AstBind -> (Set.Set String, Int, [LocalFun])
    goLocal topName scope (sc, n, funs) b@(Ast.AstBind lbinder lrhs) =
      case lrhs of
        Ast.AstClosure update _ free args cbody _ _
          | not (null args) || update == "jumped-to" ->
              let key = identKey (Ast.binderIdent lbinder)
                  frees = [identKey v | v <- free
                                       , identKey v `Set.member` scope]
                  lf = LocalFun b frees (topName ++ "$l" ++ show n) key
                    scope
                  -- The body sees the closure's own parameters as
                  -- well: a nested local may capture an argument.
                  argScope = Set.union scope (Set.fromList
                    (map (identKey . Ast.binderIdent) args))
                  (_, n1, funs1) =
                    goExpr topName cbody (argScope, n + 1, funs)
              in (sc, n1, funs1 ++ [lf])
              -- NOTE: the closure body is scanned for NESTED locals
              -- with the extended counter, then this local is appended;
              -- both orders are deterministic.
              -- A thunk (no arguments, not a join point) is never
              -- lifted itself, but its body may still bind local
              -- functions (join points under a shared thunk): scan it
              -- so the let itself does not die later as 'unsupported
              -- local function'. Zero-argument join points take the
              -- lifting arm above instead.
        Ast.AstClosure _ _ _ _ cbody _ _ ->
          let (_, n1, funs1) = goExpr topName cbody (scope, n, funs)
          in (sc, n1, funs1)
        _ -> (sc, n, funs)

-- | Close lifted-local free variables transitively: a local that
-- references a sibling local needs the sibling's captures available
-- in its own method scope (direct calls and inline Paps both reload
-- captures from the referencing scope), so the sibling's frees join
-- the referrer's. Pulled-in names are bounded by the referrer's own
-- definition scope ('lfScope'): names bound inside the referrer
-- (its parameters or body binders) stay out, so previously working
-- nestings keep their signatures. The simultaneous fixpoint is
-- monotone over the finite local key set and sorted throughout, so
-- emission stays deterministic. Self references still filter out
-- later in 'extendLocal'.
closeLocalFrees :: [LocalFun] -> [LocalFun]
closeLocalFrees funs = map close funs
  where
    steps :: Map.Map String (Set.Set String)
    steps = Map.fromListWith Set.union
      [(lfKey lf, Set.fromList (lfFree lf)) | lf <- funs]
    scopes :: Map.Map String (Set.Set String)
    scopes = Map.fromList [(lfKey lf, lfScope lf) | lf <- funs]
    closed :: Map.Map String (Set.Set String)
    closed = iterateClose steps
    iterateClose :: Map.Map String (Set.Set String)
      -> Map.Map String (Set.Set String)
    iterateClose cur =
      let nxt = Map.mapWithKey (expand cur) cur
      in if nxt == cur then cur else iterateClose nxt
    expand :: Map.Map String (Set.Set String)
      -> String -> Set.Set String -> Set.Set String
    expand cur key s =
      let bound = Map.findWithDefault s key scopes
      in Set.unions (s :
           [ Set.intersection
               (Map.findWithDefault Set.empty k cur) bound
           | k <- Set.toList s, Map.member k steps ])
    close :: LocalFun -> LocalFun
    close lf = lf { lfFree = Set.toList
      (Map.findWithDefault (Set.fromList (lfFree lf))
        (lfKey lf) closed) }

-- | Default value code per return type.
stubBody :: CilType -> [CilInstr]
stubBody TVoid = []
stubBody TInt32 = [ILdcI4 0]
stubBody TInt64 = [ILdcI8 0]
stubBody TFloat32 = [ILdcR4 0]
stubBody TFloat64 = [ILdcR8 0]
stubBody _ = [ILdNull]

-- | Callee entry plus stub method for one external table row: @arity@
-- object parameters, return from the row's reps (default 'TObject').
externalCallee :: CilTypeRef -> Ast.AstExternal
  -> Either String (String, Callee, CilMethod)
externalCallee home (Ast.AstExternal ident arity _ _ reps _) = do
  when (arity < 0 || arity > 64) (Left "external arity out of range")
  ret <- case reps of
    Just (rep : _) -> case repType rep of
      Left _ -> Right TObject
      Right ty -> Right ty
    _ -> Right TObject
  let key = identKey ident
      stub = "ext_" ++ sanitizeName key
      n = fromInteger arity :: Int
      params = [("arg" ++ show i, TObject) | i <- [1 .. n]]
      method = CilMethod stub ret params True True False
        True [] Nothing (stubBody ret ++ [IRet]) Nothing False
  Right (key, Callee home stub stub (replicate n TObject) ret False, method)

-- | Assembly Pap\/external pre-pass: deterministic integer codes for
-- every top-level closure or constructor allocation (plan order),
-- every lambda-lifted local (plan order, then fun order), and every
-- external (table order).
-- Returns the Pap target table (keyed by 'papTargetKey'), the
-- per-arity external callee map (declared arities; call sites that
-- observe a different arity fall through to the 'PapExt' path), and
-- the value-position external targets. Local rows reuse
-- 'extendLocal' so lifted signatures agree with 'buildLocalCtx' by
-- construction.
planAssembly :: [(CilTypeRef, BindingPlan)] -> [(CilTypeRef, Ast.AstExternal)]
  -> Either String (Map.Map String PapTarget, Map.Map (String, Int) Callee
                   , Map.Map String PapTarget)
planAssembly taggedPlans taggedExts = do
  let dSet = tailDepthSet [plan | (_, plan) <- taggedPlans]
  localRows <- concat <$> mapM (localTargets dSet) taggedPlans
  extCals <- mapM extCal taggedExts
  let tops = [ PapTop (planKey plan) (bpEmit plan) (map snd (bpParams plan))
                 (bpRet plan) code home
             | ((home, plan), code) <- zip closurePlans [0 ..] ]
      locals = [ PapLocal key (bpEmit plan) (map snd (bpParams plan))
                   (bpRet plan) code home
               | ((key, home, plan), code) <- zip localRows [length tops ..] ]
      extTs = [ PapExt key n (calRet cal) code (calHome cal)
              | ((key, n, cal), code)
                  <- zip extCals [length tops + length locals ..] ]
      paps = Map.fromList [(papTargetKey tgt, tgt)
             | tgt <- tops ++ locals ++ extTs]
      extMap = Map.fromList [((key, n), cal) | (key, n, cal) <- extCals]
      extVals = Map.fromList [(key, tgt) | tgt@(PapExt key _ _ _ _) <- extTs]
  return (paps, extMap, extVals)
  where
    closurePlans = [hp | hp <- taggedPlans, isTopPlan hp]
    -- Value-position globals need a Pap code even when the binding
    -- is a constructor allocation rather than a closure: the wrapper
    -- method already builds the object, so Pap application just
    -- calls it with zero arguments.
    isTopPlan (_, plan) = case bpBind plan of
      Ast.AstBind _ (Ast.AstClosure _ _ _ _ _ _ _) -> True
      Ast.AstBind _ (Ast.AstConRhs _ _ _ _) -> True
    localTargets :: Set.Set String -> (CilTypeRef, BindingPlan)
      -> Either String [(String, CilTypeRef, BindingPlan)]
    localTargets dSet (home, plan) = case bpBind plan of
      Ast.AstBind _ (Ast.AstClosure _ _ _ _ _ _ _) -> do
        -- Local Pap keys are qualified by the top-level plan key
        -- (unit, module, name): bare binder names repeat across
        -- modules, so the joint boot namespace needs the qualifier
        -- while per-binding 'leLocals' lookups keep the bare key.
        let topName = planKey plan
            funs = collectLocalFuns topName (bpBind plan)
        pairs <- mapM (extendLocal dSet topName) funs
        return [(topName ++ "$" ++ lfKey lf, home, p) | (lf, _, p) <- pairs]
      _ -> return []
    extCal :: (CilTypeRef, Ast.AstExternal)
      -> Either String (String, Int, Callee)
    extCal (home, e@(Ast.AstExternal _ arity _ _ _ _)) = do
      (key, cal, _) <- externalCallee home e
      return (key, fromInteger arity, cal)

-- | Classify a lowering refusal for the boot probe. Every
-- out-of-scope feature maps to a stable class; anything else is an
-- internal error the probe must fail on.
refusalClass :: String -> String
refusalClass why
  | has "unknown primop: " = "unknown-primop"
  | has "unknown call target: " = "unknown-call"
  | has "unknown constructor: " = "unknown-constructor"
  | has "unknown tycon: " = "unknown-tycon"
  | has "unsupported constructor payload shape" = "con-shape"
  | has "unsupported unboxed data alternative" = "con-shape"
  | has "unsupported multi arity" = "multi-arity"
  | has "unsupported multi case" = "multi-arity"
  | has "unsupported rep: " = "rep"
  | has "unsupported literal: " = "literal"
  | has "case literal out of range: " = "literal-range"
  | has "int32 literal out of range: " = "literal-range"
  | has "int64 literal out of range: " = "literal-range"
  | has "unsupported primcall: " = "primcall"
  | has "unsupported foreign operation" = "foreign"
  | has "unsupported external call: " = "external-call"
  | has "unsupported local function" = "local-function"
  | has "unsupported higher-order global: " = "higher-order"
  | has "unsupported higher-order constructor: " = "higher-order"
  | has "unsupported poly case" = "poly-case"
  | has "unsupported atomicModify function: " = "higher-order"
  | has "unsupported atomically function: " = "higher-order"
  | has "unsupported catch function: " = "higher-order"
  | has "unsupported retry-handler function: " = "higher-order"
  | has "unsupported mask function: " = "higher-order"
  | has "unsupported runRW function: " = "higher-order"
  | has "partial application of more than 2 arguments unsupported" = "pap-arity"
  | has "pap-cycle: " = "pap-cycle"
  | has "primop arity mismatch: " = "primop-arity"
  | has "representation mismatch" = "repr-mismatch"
  | has "constructor field count mismatch: " = "con-arity"
  | has "unsupported constructor arity: " = "con-arity"
  | has "case binder type mismatch: " = "binder-mismatch"
  | has "case scrutinee must have an integer tag" = "case-tag"
  | has "case scrutinee must be an object" = "case-tag"
  | has "unsupported case scrutinee" = "case-tag"
  | has "case arm type mismatch" = "case-type"
  | has "duplicate default alternative" = "dup-default"
  | has "duplicate parameter in " = "dup-param"
  | has "tagToEnum needs " = "tag-to-enum"
  | has "name collision: " = "name-collision"
  | has "unbound variable: " = "unbound"
  | has "empty binding" = "empty"
  | has "arity mismatch calling: " = "arity"
  | has "void value in non-void method" = "void-value"
  | has "console output needs " = "console-arity"
  | otherwise = "internal-error"
  where
    has :: String -> Bool
    has prefix = take (length prefix) why == prefix

-- ------------------------------------------------------------ shapes

-- | @<Module>$Code@: the single code type of a lowered document,
-- sanitized to a valid CIL identifier (call sites and the type
-- definition share this spelling).
codeTypeName :: Ast.AstDoc -> String
codeTypeName doc = sanitizeName (Ast.astModule doc ++ "$Code")

-- | Local reference to the document's code type.
codeTypeRef :: Ast.AstDoc -> CilTypeRef
codeTypeRef doc = CilTypeRef Nothing (Ast.astUnit doc) (codeTypeName doc)

-- ------------------------------------------------------ runtime refs
-- NOTE: these names are coupled to 'GhcClrRtsGen' by construction;
-- that module exposes exactly (rtsAssemblyName, rtsTypeDefs), so the
-- coupling is re-checked by the writer (unknown local call targets
-- and field parents are refused there).

-- | Local reference to a @GhcClr.Rts@ runtime type.
rtsRef :: String -> CilTypeRef
rtsRef name = CilTypeRef Nothing Rts.rtsAssemblyName name

conW1Ref :: CilTypeRef
conW1Ref = rtsRef "ConW1"

conR2Ref :: CilTypeRef
conR2Ref = rtsRef "ConR2"

conTmcR2Ref :: CilTypeRef
conTmcR2Ref = rtsRef "ConTmcR2"

thunkRef :: CilTypeRef
thunkRef = rtsRef "Thunk"

papRef :: CilTypeRef
papRef = rtsRef "Pap"

conDataRef :: CilTypeRef
conDataRef = rtsRef "ConData"

conDataTagSite :: FieldRefSite
conDataTagSite = FieldRefSite conDataRef "tag" TInt32

-- Note [Total List Indexing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'head', 'tail', 'init', 'last', 'fromJust', 'read', and '(!!)' are
-- banned in this module (INV-QUAL-004): every list lookup goes through
-- 'indexList' (fail-closed 'Maybe') or 'totalLast', and every fold
-- through total explicit strict recursion (complete '[]' \/ '(:)'
-- patterns with a 'seq'-forced accumulator, no bare 'foldl''). The hot
-- 'ConData'
-- lanes are named once ('conDataR0', 'conDataR1', 'conDataX0') and
-- the lane lists are built from them, so no call site indexes at
-- all; variable lane projections ('laneSite' in 'dataArm') resolve
-- through 'indexList' and refuse closed on out-of-range lanes.
-- See Note [Value-tuple structs] for the carrier layout.
indexList :: [a] -> Int -> Maybe a
indexList xs i
  | i < 0 = Nothing
  | otherwise = go xs i
  where
    go :: [a] -> Int -> Maybe a
    go [] _ = Nothing
    go (y : _) 0 = Just y
    go (_ : ys) n = go ys (n - 1)

-- | Total tail element: 'Nothing' on empty input, replacing 'last'.
-- Total: explicit strict recursion over the spine (no bare 'foldl'').
totalLast :: [a] -> Maybe a
totalLast = goLast Nothing
  where
    goLast :: Maybe a -> [a] -> Maybe a
    goLast acc [] = acc
    goLast _ (y : rest) =
      let acc' = Just y in acc' `seq` goLast acc' rest

-- | The hot @r0@ object lane, named once so call sites never index.
conDataR0 :: FieldRefSite
conDataR0 = FieldRefSite conDataRef "r0" TObject

-- | The hot @r1@ object lane, named once so call sites never index.
conDataR1 :: FieldRefSite
conDataR1 = FieldRefSite conDataRef "r1" TObject

-- | The hot @x0@ integer lane, named once so call sites never index.
conDataX0 :: FieldRefSite
conDataX0 = FieldRefSite conDataRef "x0" TInt64

conDataXLanes :: [FieldRefSite]
conDataXLanes =
  [ conDataX0
  , FieldRefSite conDataRef "x1" TInt64
  , FieldRefSite conDataRef "x2" TInt64
  ]

conDataDLane :: FieldRefSite
conDataDLane = FieldRefSite conDataRef "d0" TFloat64

conDataRLanes :: [FieldRefSite]
conDataRLanes =
  [ conDataR0
  , conDataR1
  , FieldRefSite conDataRef "r2" TObject
  , FieldRefSite conDataRef "r3" TObject
  , FieldRefSite conDataRef "r4" TObject
  , FieldRefSite conDataRef "r5" TObject
  , FieldRefSite conDataRef "r6" TObject
  , FieldRefSite conDataRef "r7" TObject
  ]

valueTuple2Ref :: CilTypeRef
valueTuple2Ref = rtsRef "ValueTuple2"

valueTuple2Item1 :: FieldRefSite
valueTuple2Item1 = FieldRefSite valueTuple2Ref "item1" TObject

valueTuple2Item2 :: FieldRefSite
valueTuple2Item2 = FieldRefSite valueTuple2Ref "item2" TObject

valueTuple2Ctor :: CallSite
valueTuple2Ctor =
  CallSite valueTuple2Ref ".ctor" True [] TVoid [TObject, TObject]

-- Note [Value-tuple structs]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Unboxed pairs @(# a, b #)@ lower onto the nine sealed @Vt2*@
-- value types of "GhcClrRtsGen" (see Note [Value-tuple structs]
-- there) instead of the heap-allocated @ValueTuple2@ reference
-- carrier whenever both lanes canonicalize: @VtI64@ lanes hold
-- widened @int64@, @VtF64@ lanes hold @float64@, and @VtObj@ lanes
-- hold @object@ references. Construction is @newobj@ on the value
-- type (no GC-heap allocation); projection is @ldfld@ off the stack
-- value or a struct-typed local. Lane widening and narrowing mirror
-- 'boxCanon'\/'unboxTo' exactly, so values are bit-for-bit identical
-- to the boxed carrier. Higher-order and generic-apply boundaries
-- keep the exact boxed fallback (the struct boxes with @box@
-- wherever a lane must ride @object@), and arities other than two
-- keep the nested @ValueTuple2@ carrier untouched.
--
-- | One value-tuple struct lane: widened @int64@, @float64@, or an
-- @object@ reference.
data VtLane = VtI64 | VtF64 | VtObj
  deriving (Eq, Ord, Show)

-- | Descriptor for one two-lane value-tuple struct: its CIL type,
-- constructor, field sites, and lane kinds.
data VtDesc = VtDesc
  { vtType :: CilType
  , vtCtor :: CallSite
  , vtItem1 :: FieldRefSite
  , vtItem2 :: FieldRefSite
  , vtLane1 :: VtLane
  , vtLane2 :: VtLane
  } deriving (Eq, Show)

-- | Lane code in the @Vt2*@ type name.
vtLaneCode :: VtLane -> Char
vtLaneCode VtI64 = 'I'
vtLaneCode VtF64 = 'F'
vtLaneCode VtObj = 'O'

-- | Lane from its @Vt2*@ type-name code.
vtLaneOfCode :: Char -> Maybe VtLane
vtLaneOfCode 'I' = Just VtI64
vtLaneOfCode 'F' = Just VtF64
vtLaneOfCode 'O' = Just VtObj
vtLaneOfCode _ = Nothing

-- | CIL type of one struct lane: @int64@, @float64@, or @object@.
vtFieldType :: VtLane -> CilType
vtFieldType VtI64 = TInt64
vtFieldType VtF64 = TFloat64
vtFieldType VtObj = TObject

-- | Descriptor for a lane pair (total over the nine combinations).
vtDesc :: VtLane -> VtLane -> VtDesc
vtDesc l1 l2 =
  let ref = rtsRef ("Vt2" ++ [vtLaneCode l1, vtLaneCode l2])
      t1 = vtFieldType l1
      t2 = vtFieldType l2
   in VtDesc
        { vtType = TValueType ref
        , vtCtor = CallSite ref ".ctor" True [] TVoid [t1, t2]
        , vtItem1 = FieldRefSite ref "item1" t1
        , vtItem2 = FieldRefSite ref "item2" t2
        , vtLane1 = l1
        , vtLane2 = l2
        }

-- | Descriptor for a value-tuple struct type: 'Nothing' for every
-- other type (including the boxed @ValueTuple2@ carrier).
vtDescOfType :: CilType -> Maybe VtDesc
vtDescOfType (TValueType ref)
  | ctrAssembly ref == Nothing
  , ctrNamespace ref == Rts.rtsAssemblyName
  , Just [c1, c2] <- stripPrefix "Vt2" (ctrName ref) = do
      l1 <- vtLaneOfCode c1
      l2 <- vtLaneOfCode c2
      return (vtDesc l1 l2)
vtDescOfType _ = Nothing

-- | True for a value-tuple struct type.
isVtStruct :: CilType -> Bool
isVtStruct ty = case vtDescOfType ty of
  Just _ -> True
  Nothing -> False

-- | Canonical struct lane for a lowered value type: 'Nothing' keeps
-- the exact boxed fallback ('boxCanon' still handles such lanes, or
-- refuses exactly as before).
vtLaneOfType :: CilType -> Maybe VtLane
vtLaneOfType TInt32 = Just VtI64
vtLaneOfType TInt64 = Just VtI64
vtLaneOfType TFloat64 = Just VtF64
vtLaneOfType TObject = Just VtObj
vtLaneOfType (TClass _) = Just VtObj
vtLaneOfType TString = Just VtObj
vtLaneOfType _ = Nothing

-- | Canonical struct lane for a representation spelling: 'Nothing'
-- keeps the exact boxed fallback. Mirrors 'repType' followed by
-- 'vtLaneOfType', so plan-time (reps) and build-time (lowered types)
-- select the same carrier.
vtLaneOfRep :: Ast.AstRep -> Maybe VtLane
vtLaneOfRep rep = case Ast.repSpelling rep of
  spelling
    | spelling `elem` ["int", "word", "int64", "word64"
        , "int32", "word32", "int16", "word16"
        , "int8", "word8", "char", "bool"] -> Just VtI64
    | spelling `elem` ["float", "double"] -> Just VtF64
    | spelling `elem` ["lifted", "boxed", "unlifted", "addr"] ->
        Just VtObj
    | otherwise -> Nothing

-- | Struct descriptor for a two-rep result: 'Nothing' keeps the
-- exact boxed fallback (arities other than two, or a non-canonical
-- lane, lower exactly as before).
vtPairType :: [Ast.AstRep] -> Maybe VtDesc
vtPairType [r1, r2] = vtDesc <$> vtLaneOfRep r1 <*> vtLaneOfRep r2
vtPairType _ = Nothing

-- | Widen one lowered lane to its struct field: 'TInt32' widens with
-- @conv.i8@ exactly like 'boxCanon'; canonically boxed integers and
-- doubles unwrap. 'Nothing' keeps the exact boxed fallback.
vtWiden :: VtLane -> (CilType, [CilInstr]) -> Maybe [CilInstr]
vtWiden VtI64 (ty, code) = case ty of
  TInt64 -> Just code
  TInt32 -> Just (code ++ [IConv ConvI8])
  TObject -> Just (code ++ [IUnboxAny TInt64])
  _ -> Nothing
vtWiden VtF64 (ty, code) = case ty of
  TFloat64 -> Just code
  TObject -> Just (code ++ [IUnboxAny TFloat64])
  _ -> Nothing
vtWiden VtObj arg = case boxCanon arg of
  Left _ -> Nothing
  Right code -> Just code

-- | Project one struct field to a wanted binder type: identity, the
-- @conv.i4@ narrowing (mirroring 'unboxTo'), or the canonical box
-- (mirroring 'boxCanon') for object consumers; anything else refuses
-- closed.
vtNarrow :: VtLane -> CilType -> Maybe [CilInstr]
vtNarrow VtI64 want = case want of
  TInt64 -> Just []
  TInt32 -> Just [IConv ConvI4]
  TObject -> Just [IBox TInt64]
  TClass _ -> Just [IBox TInt64, ICastClass want]
  TString -> Just [IBox TInt64, ICastClass want]
  _ -> Nothing
vtNarrow VtF64 want = case want of
  TFloat64 -> Just []
  TObject -> Just [IBox TFloat64]
  TClass _ -> Just [IBox TFloat64, ICastClass want]
  TString -> Just [IBox TFloat64, ICastClass want]
  _ -> Nothing
vtNarrow VtObj want = case unboxTo want [] of
  Left _ -> Nothing
  Right code -> Just code

-- | Build one unboxed pair onto its value-type carrier: 'Nothing'
-- keeps the exact boxed fallback.
vtBuildPair :: (CilType, [CilInstr]) -> (CilType, [CilInstr])
  -> Maybe (CilType, [CilInstr])
vtBuildPair first second = do
  l1 <- vtLaneOfType (fst first)
  l2 <- vtLaneOfType (fst second)
  c1 <- vtWiden l1 first
  c2 <- vtWiden l2 second
  let desc = vtDesc l1 l2
  return (vtType desc, c1 ++ c2 ++ [INewObj (vtCtor desc)])

-- | The all-object pair struct: the carrier every stateful primop
-- pairs into (see Note [Value-tuple structs]).
vt2OODesc :: VtDesc
vt2OODesc = vtDesc VtObj VtObj

byteArrayRef :: CilTypeRef
byteArrayRef = rtsRef "GhcByteArray"

mutVarRef :: CilTypeRef
mutVarRef = rtsRef "GhcMutVar"

mvarRef :: CilTypeRef
mvarRef = rtsRef "GhcMVar"

conW1Ctor :: CallSite
conW1Ctor = CallSite conW1Ref ".ctor" True [] TVoid [TInt64]

conR2Ctor :: CallSite
conR2Ctor = CallSite conR2Ref ".ctor" True [] TVoid [TObject, TObject]

conTmcR2Ctor :: CallSite
conTmcR2Ctor = CallSite conTmcR2Ref ".ctor" True [] TVoid [TObject, TObject]

conDataCtor :: CallSite
conDataCtor = CallSite conDataRef ".ctor" True [] TVoid
  [TInt32, TInt64, TInt64, TInt64, TFloat64
  , TObject, TObject, TObject, TObject
  , TObject, TObject, TObject, TObject
  , TSzArray TObject]

conDataRestSite :: FieldRefSite
conDataRestSite = FieldRefSite conDataRef "rest" (TSzArray TObject)

thunkCtor :: CallSite
thunkCtor = CallSite thunkRef ".ctor" True [] TVoid []

thunkPublish :: CallSite
thunkPublish = CallSite thunkRef "Publish" True [] TVoid [TObject]

thunkEvaluate :: CallSite
thunkEvaluate = CallSite thunkRef "Evaluate" True [] TObject []

-- NOTE: per-thunk blackhole entry\/state callsites were removed as
-- dead code (blackhole revert rides the explicit 'UpdateFrame'
-- stack via 'updateRevertCurrent', which 'raise#' invokes). The RTS
-- 'Thunk' blackhole methods stay defined for the runtime tier.

papCtor :: CallSite
papCtor = CallSite papRef ".ctor" True [] TVoid [TInt32, TSzArray TObject]

papCodeSite :: FieldRefSite
papCodeSite = FieldRefSite papRef "code" TInt32

papArgsSite :: FieldRefSite
papArgsSite = FieldRefSite papRef "args" (TSzArray TObject)

-- NOTE: 'CodeOf'\/'ArgsOf' method callsites and the TMC volatile
-- tail callsites were removed as dead code (Pap lanes lower through
-- the 'papCodeSite'\/'papArgsSite' fields; TMC tails through the
-- 'ConTmcR2' fields directly).

ghcArrayRef :: CilTypeRef
ghcArrayRef = rtsRef "GhcArray"

ghcArrayNew :: CallSite
ghcArrayNew = CallSite ghcArrayRef "New" False []
  (TClass ghcArrayRef) [TInt32, TObject]

ghcArrayLen :: CallSite
ghcArrayLen =
  CallSite ghcArrayRef "Len" False [] TInt32 [TClass ghcArrayRef]

ghcArrayGet :: CallSite
ghcArrayGet = CallSite ghcArrayRef "Get" False []
  TObject [TClass ghcArrayRef, TInt64]

ghcArraySet :: CallSite
ghcArraySet = CallSite ghcArrayRef "Set" False []
  TVoid [TClass ghcArrayRef, TInt64, TObject]

ghcArrayCopy :: CallSite
ghcArrayCopy = CallSite ghcArrayRef "Copy" False [] TVoid
  [TClass ghcArrayRef, TInt64, TClass ghcArrayRef, TInt64, TInt64]

ghcArrayShrink :: CallSite
ghcArrayShrink = CallSite ghcArrayRef "Shrink" False [] TVoid
  [TClass ghcArrayRef, TInt32]

ghcArrayCas :: CallSite
ghcArrayCas = CallSite ghcArrayRef "CompareExchange" False [] TObject
  [TClass ghcArrayRef, TInt64, TObject, TObject]

ghcArrayFreeze :: CallSite
ghcArrayFreeze = CallSite ghcArrayRef "Freeze" False []
  (TClass ghcArrayRef) [TClass ghcArrayRef]

-- | Slice clone (@cloneArray#@ family, see 'GhcClrRtsGen' @Clone@).
ghcArrayClone :: CallSite
ghcArrayClone = CallSite ghcArrayRef "Clone" False []
  (TClass ghcArrayRef) [TClass ghcArrayRef, TInt64, TInt64]

ghcAddrRef :: CilTypeRef
ghcAddrRef = rtsRef "GhcAddr"

ghcAddrNew :: CallSite
ghcAddrNew = CallSite ghcAddrRef "New" False []
  (TClass ghcAddrRef) [TClass byteArrayRef, TInt64]

-- | 'GhcAddr' owning-array field (mirrors 'GhcClrRtsGen').
ghcAddrArrSite :: FieldRefSite
ghcAddrArrSite = FieldRefSite ghcAddrRef "arr" (TClass byteArrayRef)

-- | 'GhcAddr' byte-offset field (mirrors 'GhcClrRtsGen').
ghcAddrOffSite :: FieldRefSite
ghcAddrOffSite = FieldRefSite ghcAddrRef "off" TInt64

ghcBigNatRef :: CilTypeRef
ghcBigNatRef = rtsRef "GhcBigNat"

bigNatFromInt64 :: CallSite
bigNatFromInt64 = CallSite ghcBigNatRef "BigNatFromInt64" False []
  (TClass ghcBigNatRef) [TInt64]

-- NOTE: 'BigNatParse' callsite removed (no primop decodes decimal
-- input; the kernel shows values through 'bigNatShow').

bigNatAdd :: CallSite
bigNatAdd = CallSite ghcBigNatRef "BigNatAdd" False []
  (TClass ghcBigNatRef) [TClass ghcBigNatRef, TClass ghcBigNatRef]

bigNatSub :: CallSite
bigNatSub = CallSite ghcBigNatRef "BigNatSub" False []
  (TClass ghcBigNatRef) [TClass ghcBigNatRef, TClass ghcBigNatRef]

bigNatMul :: CallSite
bigNatMul = CallSite ghcBigNatRef "BigNatMul" False []
  (TClass ghcBigNatRef) [TClass ghcBigNatRef, TClass ghcBigNatRef]

bigNatQuot :: CallSite
bigNatQuot = CallSite ghcBigNatRef "BigNatQuot" False []
  (TClass ghcBigNatRef) [TClass ghcBigNatRef, TClass ghcBigNatRef]

bigNatRem :: CallSite
bigNatRem = CallSite ghcBigNatRef "BigNatRem" False []
  (TClass ghcBigNatRef) [TClass ghcBigNatRef, TClass ghcBigNatRef]

bigNatGcd :: CallSite
bigNatGcd = CallSite ghcBigNatRef "BigNatGcd" False []
  (TClass ghcBigNatRef) [TClass ghcBigNatRef, TClass ghcBigNatRef]

bigNatPowMod :: CallSite
bigNatPowMod = CallSite ghcBigNatRef "BigNatPowMod" False []
  (TClass ghcBigNatRef)
  [TClass ghcBigNatRef, TClass ghcBigNatRef, TClass ghcBigNatRef]

bigNatCmp :: CallSite
bigNatCmp = CallSite ghcBigNatRef "BigNatCmp" False []
  TInt32 [TClass ghcBigNatRef, TClass ghcBigNatRef]

bigNatShow :: CallSite
bigNatShow = CallSite ghcBigNatRef "BigNatShow" False []
  TString [TClass ghcBigNatRef]

bigNatToInt64 :: CallSite
bigNatToInt64 = CallSite ghcBigNatRef "BigNatToInt64" False []
  TInt64 [TClass ghcBigNatRef]

-- | Truncated @(quot, rem)@ pair for 'integerQuotRem#' and friends.
bigNatQuotRem :: CallSite
bigNatQuotRem = CallSite ghcBigNatRef "BigNatQuotRem" False []
  (TClass valueTuple2Ref) [TClass ghcBigNatRef, TClass ghcBigNatRef]

-- | Floored @(div, mod)@ pair for 'integerDivMod#'.
bigNatDivMod :: CallSite
bigNatDivMod = CallSite ghcBigNatRef "BigNatDivMod" False []
  (TClass valueTuple2Ref) [TClass ghcBigNatRef, TClass ghcBigNatRef]

-- | Bit shifts; negative amounts shift the other way.
bigNatShiftL :: CallSite
bigNatShiftL = CallSite ghcBigNatRef "BigNatShiftL" False []
  (TClass ghcBigNatRef) [TClass ghcBigNatRef, TInt64]

bigNatShiftR :: CallSite
bigNatShiftR = CallSite ghcBigNatRef "BigNatShiftR" False []
  (TClass ghcBigNatRef) [TClass ghcBigNatRef, TInt64]

-- | Bitwise word-lifted operations over two carriers.
bigNatAnd :: CallSite
bigNatAnd = CallSite ghcBigNatRef "BigNatAnd" False []
  (TClass ghcBigNatRef) [TClass ghcBigNatRef, TClass ghcBigNatRef]

bigNatOr :: CallSite
bigNatOr = CallSite ghcBigNatRef "BigNatOr" False []
  (TClass ghcBigNatRef) [TClass ghcBigNatRef, TClass ghcBigNatRef]

bigNatXor :: CallSite
bigNatXor = CallSite ghcBigNatRef "BigNatXor" False []
  (TClass ghcBigNatRef) [TClass ghcBigNatRef, TClass ghcBigNatRef]

-- | Truncating conversion to @double@ (floats narrow afterwards).
bigNatToDouble :: CallSite
bigNatToDouble = CallSite ghcBigNatRef "BigNatToDouble" False []
  TFloat64 [TClass ghcBigNatRef]

ghcTVarRef :: CilTypeRef
ghcTVarRef = rtsRef "GhcTVar"

stmTxnRef :: CilTypeRef
stmTxnRef = rtsRef "StmTxn"

stmTVarNew :: CallSite
stmTVarNew = CallSite ghcTVarRef "StmTVarNew" False []
  (TClass ghcTVarRef) [TObject]

-- NOTE: txn-scoped 'StmTVarRead' callsite removed (reads go
-- through the global lane; the transaction log carries rollback).

stmTVarReadGlobal :: CallSite
stmTVarReadGlobal = CallSite ghcTVarRef "StmTVarReadGlobal" False []
  TObject [TClass ghcTVarRef]

stmTVarWrite :: CallSite
stmTVarWrite = CallSite ghcTVarRef "StmTVarWrite" False []
  TVoid [TClass ghcTVarRef, TObject]

-- | The ambient transaction for @retry#@: the RTS hands back the
-- current open transaction, beginning a fresh one when idle.
stmTxnCurrent :: CallSite
stmTxnCurrent = CallSite stmTxnRef "StmTxnCurrent" False []
  (TClass stmTxnRef) []

stmTxnNew :: CallSite
stmTxnNew =
  CallSite stmTxnRef "StmTxnNew" False [] (TClass stmTxnRef) []

stmTxnBegin :: CallSite
stmTxnBegin =
  CallSite stmTxnRef "StmTxnBegin" False [] TVoid [TClass stmTxnRef]

stmTxnCommit :: CallSite
stmTxnCommit =
  CallSite stmTxnRef "StmTxnCommit" False [] TVoid [TClass stmTxnRef]

stmTxnDiscard :: CallSite
stmTxnDiscard =
  CallSite stmTxnRef "StmTxnDiscard" False [] TVoid [TClass stmTxnRef]

stmTxnEnd :: CallSite
stmTxnEnd = CallSite stmTxnRef "StmTxnEnd" False [] TVoid []

stmTxnRetry :: CallSite
stmTxnRetry = CallSite stmTxnRef "StmTxnRetry" False []
  TObject [TClass stmTxnRef]

hsExnRef :: CilTypeRef
hsExnRef = rtsRef "HsExn"

hsExnNew :: CallSite
hsExnNew = CallSite hsExnRef "HsExnNew" False []
  (TClass hsExnRef) [TObject]

hsExnIsExn :: CallSite
hsExnIsExn =
  CallSite hsExnRef "HsExnIsExn" False [] TInt32 [TObject]

hsExnTagOf :: CallSite
hsExnTagOf =
  CallSite hsExnRef "HsExnTagOf" False [] TInt32 [TObject]

hsExnPayloadOf :: CallSite
hsExnPayloadOf =
  CallSite hsExnRef "HsExnPayloadOf" False [] TObject [TObject]

hsWeakRef :: CilTypeRef
hsWeakRef = rtsRef "HsWeak"

hsWeakNew :: CallSite
hsWeakNew =
  CallSite hsWeakRef ".ctor" True [] TVoid [TObject, TObject, TObject]

-- | @deRefWeak#@ RTS pair: @ValueTuple2(target-or-null, alive-flag)@
-- (RTS order; the lowering swaps it to the GHC @(alive, target)@
-- order, see Note [deRefWeak Lane Order]).
hsWeakDeRefPair :: CallSite
hsWeakDeRefPair = CallSite hsWeakRef "DeRefPair" False []
  (TClass valueTuple2Ref) [TClass hsWeakRef]

-- NOTE: single-lane 'DeRef' callsite removed ('deRefWeak#' rides
-- the 'DeRefPair' carrier).

hsWeakDie :: CallSite
hsWeakDie = CallSite hsWeakRef "Die" False []
  TVoid [TClass hsWeakRef]

-- | @HsWeak.finalizer@ lane read by 'lowerFinalizeWeak'.
hsWeakFinalizerSite :: FieldRefSite
hsWeakFinalizerSite = FieldRefSite hsWeakRef "finalizer" TObject

hsGcHandleRef :: CilTypeRef
hsGcHandleRef = rtsRef "HsGcHandle"

gcHandleAlloc :: CallSite
gcHandleAlloc = CallSite hsGcHandleRef "Alloc" False []
  (TClass hsGcHandleRef) [TObject, TInt32]

gcHandleTargetOf :: CallSite
gcHandleTargetOf = CallSite hsGcHandleRef "TargetOf" False []
  TObject [TClass hsGcHandleRef]

gcHandleFree :: CallSite
gcHandleFree = CallSite hsGcHandleRef "Free" False []
  TVoid [TClass hsGcHandleRef]

hsStablePtrRef :: CilTypeRef
hsStablePtrRef = rtsRef "HsStablePtr"

stableNew :: CallSite
stableNew = CallSite hsStablePtrRef "StableNew" False []
  (TClass hsStablePtrRef) [TObject]

stableDeRef :: CallSite
stableDeRef = CallSite hsStablePtrRef "StableDeRef" False []
  TObject [TClass hsStablePtrRef]

stableFree :: CallSite
stableFree = CallSite hsStablePtrRef "StableFree" False []
  TVoid [TClass hsStablePtrRef]

stableKeyOf :: CallSite
stableKeyOf = CallSite hsStablePtrRef "StableKeyOf" False []
  TInt32 [TClass hsStablePtrRef]

hsThreadRef :: CilTypeRef
hsThreadRef = rtsRef "HsThread"

threadCurrent :: CallSite
threadCurrent = CallSite hsThreadRef "Current" False []
  (TClass hsThreadRef) []

threadSpawn :: CallSite
threadSpawn = CallSite hsThreadRef "Spawn" False []
  (TClass hsThreadRef) [TObject]

-- | Explicit CLR RTS capability hook for @fork#@ (INV-RTS-001):
-- Haskell thread creation is an RTS call, never a bare CLR thread.
rtsForkSite :: CallSite
rtsForkSite = threadSpawn

-- | The child-thread top handler (see Note [Concurrency Core
-- Lowering]): @HsThread.ForkIO2@ takes the exception payload and
-- returns the @(null state, HsExn)@ pair the @catch#@ unwinder
-- projects.
forkIO2Site :: CallSite
forkIO2Site = CallSite hsThreadRef "ForkIO2" False []
  (TClass valueTuple2Ref) [TObject]

catchFrameRef :: CilTypeRef
catchFrameRef = rtsRef "CatchFrame"

catchPush :: CallSite
catchPush = CallSite catchFrameRef "CatchPush" False [] TVoid []

catchPop :: CallSite
catchPop = CallSite catchFrameRef "CatchPop" False [] TVoid []

maskFrameRef :: CilTypeRef
maskFrameRef = rtsRef "MaskFrame"

maskDepth :: CallSite
maskDepth = CallSite maskFrameRef "MaskDepth" False [] TInt32 []

maskPush :: CallSite
maskPush = CallSite maskFrameRef "MaskPush" False [] TVoid []

maskPop :: CallSite
maskPop = CallSite maskFrameRef "MaskPop" False [] TObject []

maskEnqueue :: CallSite
maskEnqueue =
  CallSite maskFrameRef "MaskEnqueue" False [] TVoid [TObject]

updateFrameRef :: CilTypeRef
updateFrameRef = rtsRef "UpdateFrame"

updatePush :: CallSite
updatePush =
  CallSite updateFrameRef "UpdatePush" False [] TVoid [TObject]

updatePop :: CallSite
updatePop = CallSite updateFrameRef "UpdatePop" False [] TVoid []

updateRevertCurrent :: CallSite
updateRevertCurrent =
  CallSite updateFrameRef "UpdateRevertCurrent" False [] TVoid []

bounceCtor :: CallSite
bounceCtor = CallSite (rtsRef "BounceException") ".ctor" True [] TVoid []

-- | @[mscorlib]System.BitConverter@: exact IEEE-754 bit
-- reinterpretation for the float\/word cast primops. A 'conv' cannot
-- express a bit-cast, so these ride a BCL call instead. The Day-1
-- model widens @Float#@ to 'TFloat64', so the 32-bit cast narrows
-- through @conv.r4@ first, which is exact for values that widened
-- from @float32@.
bitConverterRef :: CilTypeRef
bitConverterRef = mscorlibRef "System" "BitConverter"

bitConverterD2L :: CallSite
bitConverterD2L =
  CallSite bitConverterRef "DoubleToInt64Bits" False [] TInt64 [TFloat64]

bitConverterF2I :: CallSite
bitConverterF2I =
  CallSite bitConverterRef "SingleToInt32Bits" False [] TInt32 [TFloat32]

bitConverterI2F :: CallSite
bitConverterI2F =
  CallSite bitConverterRef "Int32BitsToSingle" False [] TFloat32 [TInt32]

bitConverterL2D :: CallSite
bitConverterL2D =
  CallSite bitConverterRef "Int64BitsToDouble" False [] TFloat64 [TInt64]

byteArrayNew :: CallSite
byteArrayNew =
  CallSite byteArrayRef "New" False [] (TClass byteArrayRef) [TInt32]

-- | See Note [Pinned Byte Arrays] in "GhcClrRtsGen".
byteArrayNewPinned :: CallSite
byteArrayNewPinned =
  CallSite byteArrayRef "NewPinned" False [] (TClass byteArrayRef) [TInt32]

byteArrayIsPinned :: CallSite
byteArrayIsPinned =
  CallSite byteArrayRef "IsPinned" False [] TInt32 [TClass byteArrayRef]

byteArrayGetLen :: CallSite
byteArrayGetLen =
  CallSite byteArrayRef "GetLen" False [] TInt32 [TClass byteArrayRef]

byteArrayGetWord :: CallSite
byteArrayGetWord = CallSite byteArrayRef "GetWord" False []
  TInt64 [TClass byteArrayRef, TInt64]

byteArraySetWord :: CallSite
byteArraySetWord = CallSite byteArrayRef "SetWord" False [] TVoid
  [TClass byteArrayRef, TInt64, TInt64]

-- | Interlocked word-lane sites (see Note [Atomic IntArray
-- Read-Modify-Write] and Note [Interlocked Word-Lane Atomics] in
-- "GhcClrRtsGen").
byteArrayAtomicRead, byteArrayAtomicWrite, byteArrayAtomicCas,
  byteArrayAtomicFetch :: CallSite
byteArrayAtomicRead = CallSite byteArrayRef "AtomicRead" False []
  TInt64 [TClass byteArrayRef, TInt64]
byteArrayAtomicWrite = CallSite byteArrayRef "AtomicWrite" False [] TVoid
  [TClass byteArrayRef, TInt64, TInt64]
byteArrayAtomicCas = CallSite byteArrayRef "AtomicCas" False []
  TInt64 [TClass byteArrayRef, TInt64, TInt64, TInt64]
byteArrayAtomicFetch = CallSite byteArrayRef "AtomicFetch" False []
  TInt64 [TClass byteArrayRef, TInt64, TInt32, TInt64]

byteArrayGetByte :: CallSite
byteArrayGetByte = CallSite byteArrayRef "GetByte" False []
  TInt64 [TClass byteArrayRef, TInt64]

byteArraySetByte :: CallSite
byteArraySetByte = CallSite byteArrayRef "SetByte" False [] TVoid
  [TClass byteArrayRef, TInt64, TInt64]

-- | Unaligned 32-bit load (see Note [Unboxed Element Lanes]).
byteArrayGetWord32U :: CallSite
byteArrayGetWord32U = CallSite byteArrayRef "GetWord32U" False []
  TInt64 [TClass byteArrayRef, TInt64]

-- | Unaligned 32-bit store (see Note [Unboxed Element Lanes]).
byteArraySetWord32U :: CallSite
byteArraySetWord32U = CallSite byteArrayRef "SetWord32U" False [] TVoid
  [TClass byteArrayRef, TInt64, TInt64]

-- | Object-lane load for 'Addr#'/'StablePtr#' elements (see Note
-- [Unboxed Element Lanes]).
byteArrayGetObj :: CallSite
byteArrayGetObj = CallSite byteArrayRef "GetObj" False []
  TObject [TClass byteArrayRef, TInt64]

-- | Object-lane store for 'Addr#'/'StablePtr#' elements (see Note
-- [Unboxed Element Lanes]).
byteArraySetObj :: CallSite
byteArraySetObj = CallSite byteArrayRef "SetObj" False [] TVoid
  [TClass byteArrayRef, TInt64, TObject]

-- | Byte-exact blit (see Note [Pointer Arithmetic on Interior
-- Addresses]).
byteArrayBlit :: CallSite
byteArrayBlit = CallSite byteArrayRef "Blit" False [] TVoid
  [TClass byteArrayRef, TInt64, TClass byteArrayRef, TInt64, TInt64]

byteArrayCopy :: CallSite
byteArrayCopy = CallSite byteArrayRef "Copy" False [] TVoid
  [TClass byteArrayRef, TInt64, TClass byteArrayRef, TInt64, TInt64]

byteArrayFreeze :: CallSite
byteArrayFreeze = CallSite byteArrayRef "Freeze" False []
  (TClass byteArrayRef) [TClass byteArrayRef]

byteArrayShrink :: CallSite
byteArrayShrink = CallSite byteArrayRef "Shrink" False [] TVoid
  [TClass byteArrayRef, TInt32]

-- | See Note [Resize Mutable Byte Array] in "GhcClrRtsGen".
byteArrayResize :: CallSite
byteArrayResize = CallSite byteArrayRef "Resize" False []
  (TClass byteArrayRef) [TClass byteArrayRef, TInt32]

-- NOTE: object-lane 'GetObj'\/'SetObj' callsites removed (object
-- arrays ride 'GhcArray').

byteArrayFill :: CallSite
byteArrayFill = CallSite byteArrayRef "Fill" False [] TVoid
  [TClass byteArrayRef, TInt64, TInt64, TInt64]

-- NOTE: word32 lanes removed (narrow lanes ride the word\/byte
-- lanes with masking at the use site).

byteArrayGetWordU :: CallSite
byteArrayGetWordU = CallSite byteArrayRef "GetWordU" False []
  TInt64 [TClass byteArrayRef, TInt64]

byteArraySetWordU :: CallSite
byteArraySetWordU = CallSite byteArrayRef "SetWordU" False [] TVoid
  [TClass byteArrayRef, TInt64, TInt64]

-- NOTE: 'Blit' callsite removed (copies ride the memmove-safe
-- 'Copy').

mutVarNew :: CallSite
mutVarNew =
  CallSite mutVarRef "New" False [] (TClass mutVarRef) [TObject]

mutVarRead :: CallSite
mutVarRead = CallSite mutVarRef "Read" False [] TObject [TClass mutVarRef]

mutVarWrite :: CallSite
mutVarWrite = CallSite mutVarRef "Write" False [] TVoid
  [TClass mutVarRef, TObject]

mutVarSwap :: CallSite
mutVarSwap = CallSite mutVarRef "Swap" False [] TObject
  [TClass mutVarRef, TObject]

mutVarCas :: CallSite
mutVarCas = CallSite mutVarRef "CompareExchange" False [] TObject
  [TClass mutVarRef, TObject, TObject]

mvarNew :: CallSite
mvarNew = CallSite mvarRef "New" False [] (TClass mvarRef) [TObject]

mvarNewEmpty :: CallSite
mvarNewEmpty = CallSite mvarRef "NewEmpty" False [] (TClass mvarRef) []

mvarPut :: CallSite
mvarPut = CallSite mvarRef "Put" False [] TVoid
  [TClass mvarRef, TObject]

mvarTake :: CallSite
mvarTake = CallSite mvarRef "Take" False [] TObject [TClass mvarRef]

-- | Explicit CLR RTS capability hooks for @takeMVar#@\/@putMVar#@
-- (INV-RTS-001): blocking lives in the RTS monitor cell, never in
-- lowered code.
rtsTakeMVarSite, rtsPutMVarSite :: CallSite
rtsTakeMVarSite = mvarTake
rtsPutMVarSite = mvarPut

mvarTryTake :: CallSite
mvarTryTake = CallSite mvarRef "TryTake" False []
  (TClass valueTuple2Ref) [TClass mvarRef]

mvarPeek :: CallSite
mvarPeek = CallSite mvarRef "Peek" False [] TObject [TClass mvarRef]

mvarTryPut :: CallSite
mvarTryPut = CallSite mvarRef "TryPut" False [] TInt32
  [TClass mvarRef, TObject]

mvarIsEmpty :: CallSite
mvarIsEmpty = CallSite mvarRef "IsEmpty" False [] TInt32 [TClass mvarRef]

mvarTryRead :: CallSite
mvarTryRead = CallSite mvarRef "TryRead" False []
  (TClass valueTuple2Ref) [TClass mvarRef]

-- | @[mscorlib]System.Threading.Thread.Yield()@: static, bool.
threadYieldSite :: CallSite
threadYieldSite = CallSite sysThread "Yield" False [] TBool []

-- | @[mscorlib]System.Threading.Thread.Sleep(int)@: static, void.
threadSleepSite :: CallSite
threadSleepSite = CallSite sysThread "Sleep" False [] TVoid [TInt32]

-- | Explicit CLR RTS capability hook for @yield#@ (INV-RTS-001):
-- lowered code calls the RTS, never the BCL leaf directly. The RTS
-- body ('hsThreadYieldMethod') owns the BCL 'Thread.Yield' call.
rtsYieldSite :: CallSite
rtsYieldSite = CallSite hsThreadRef "Yield" False [] TVoid []

-- | The four explicit RTS capability hooks: @fork#@, @takeMVar#@,
-- @putMVar#@, @yield#@. Every declaring type is an RTS type.
clrRtsHookSites :: [CallSite]
clrRtsHookSites = [rtsForkSite, rtsTakeMVarSite, rtsPutMVarSite, rtsYieldSite]

-- | RTS-owned @HsThread.Yield@ body (@void@: wrap the BCL leaf,
-- discard its bool result). Static, public, initlocals, matching
-- the sibling 'HsThread.Spawn' shape from 'GhcClrRtsGen'.
hsThreadYieldMethod :: CilMethod
hsThreadYieldMethod = CilMethod "Yield" TVoid [] True True False True []
  Nothing [ICall threadYieldSite, IPop, IRet] Nothing False

-- | RTS type census with the yield hook installed: patch the
-- 'HsThread' definition from 'GhcClrRtsGen' (which predates the
-- hook) by appending 'hsThreadYieldMethod' when absent. Every
-- assembly this module emits carries the hook, so a lowered
-- @yield#@ always resolves to a same-assembly MethodDef the
-- simulator can execute.
rtsTypeDefsWithHooks :: [CilTypeDef]
rtsTypeDefsWithHooks = map patch Rts.rtsTypeDefs
  where
    patch :: CilTypeDef -> CilTypeDef
    patch td
      | tdName td == "HsThread"
        && "Yield" `notElem` map metName (tdMethods td) =
          td { tdMethods = tdMethods td ++ [hsThreadYieldMethod] }
      | tdName td == "HsStablePtr" = patchStablePtr td
      | otherwise = td

-- | Real (verifiable) @HsStablePtr@ bodies installed by
-- 'rtsTypeDefsWithHooks': the @GhcClrRtsGen@ stubs throw the
-- native sentinel, so @makeStablePtr#@ could never execute on a
-- real CLR. The patched shape adds a @target@ root edge, a
-- @freed@ flag, and the static @nextKey@ counter alongside the
-- existing initonly @key@; @StableNew@ mints the next key and
-- publishes the target, @StableDeRef@ reads it back (null once
-- freed), @StableFree@ releases the edge, and @StableKeyOf@
-- projects the key. The simulator still intercepts these names
-- natively ('CilSimOracle' @nativeStable@), so oracle and CLR
-- executions agree by construction.
stableTargetSite :: FieldRefSite
stableTargetSite = FieldRefSite hsStablePtrRef "target" TObject

stableFreedSite :: FieldRefSite
stableFreedSite = FieldRefSite hsStablePtrRef "freed" TInt32

stableKeySite :: FieldRefSite
stableKeySite = FieldRefSite hsStablePtrRef "key" TInt32

stableNextKeySite :: FieldRefSite
stableNextKeySite = FieldRefSite hsStablePtrRef "nextKey" TInt32

stableCtorSite :: CallSite
stableCtorSite =
  CallSite hsStablePtrRef ".ctor" True [] TVoid [TInt32]

stableNewMethod :: CilMethod
stableNewMethod = CilMethod "StableNew" (TClass hsStablePtrRef)
  [("val", TObject)] True True False True [CilLocal TInt32 False] Nothing
  [ ILdSFld stableNextKeySite, IDup, ILdcI4 1, IAdd
  , IStSFld stableNextKeySite, IStLoc 0
  , ILdLoc 0, INewObj stableCtorSite
  , IDup, ILdArg 0, IStFld stableTargetSite
  , IRet ] Nothing False

stableDeRefMethod :: CilMethod
stableDeRefMethod = CilMethod "StableDeRef" TObject
  [("sp", TClass hsStablePtrRef)] True True False True [] Nothing
  [ ILdArg 0, ILdFld stableFreedSite, IBrTrue (Label "stableDeRef$dead")
  , ILdArg 0, ILdFld stableTargetSite, IRet
  , ILabel (Label "stableDeRef$dead"), ILdNull, IRet ] Nothing False

stableFreeMethod :: CilMethod
stableFreeMethod = CilMethod "StableFree" TVoid
  [("sp", TClass hsStablePtrRef)] True True False True [] Nothing
  [ ILdArg 0, ILdcI4 1, IStFld stableFreedSite
  , ILdArg 0, ILdNull, IStFld stableTargetSite
  , IRet ] Nothing False

stableKeyOfMethod :: CilMethod
stableKeyOfMethod = CilMethod "StableKeyOf" TInt32
  [("sp", TClass hsStablePtrRef)] True True False True [] Nothing
  [ILdArg 0, ILdFld stableKeySite, IRet] Nothing False

patchStablePtr :: CilTypeDef -> CilTypeDef
patchStablePtr td =
  td { tdFields = tdFields td ++ [f | f <- addedFields
         , fldName f `notElem` map fldName (tdFields td)]
     , tdMethods = map replaceBody (tdMethods td) }
  where
    addedFields =
      [ CilField "target" TObject False True False
      , CilField "freed" TInt32 False True False
      , CilField "nextKey" TInt32 True True False ]
    replaceBody m = case metName m of
      "StableNew" -> stableNewMethod
      "StableDeRef" -> stableDeRefMethod
      "StableFree" -> stableFreeMethod
      "StableKeyOf" -> stableKeyOfMethod
      _ -> m

-- | @yield#@ fragment: one explicit RTS capability call (void, so
-- no result to pop; the pop lives inside the RTS body).
ilThreadYield :: [CilInstr]
ilThreadYield = [ICall rtsYieldSite]

-- Note [CLR RTS Concurrency Hooks]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @fork#@\/@forkOn#@, @takeMVar#@, @putMVar@ and @yield#@ lower only
-- onto the explicit RTS capability calls in 'clrRtsHookSites'
-- (@INV-RTS-001@: Haskell scheduling, blocking and thread identity
-- are RTS concepts; a bare CLR\/BCL call in lowered code would make
-- the host thread load-bearing). 'checkClrRtsHooks' is the
-- fail-closed gate: the hook sites must name RTS types with exact
-- signatures, and the assembly must carry same-assembly MethodDefs
-- for @HsThread.Spawn@, @HsThread.Yield@ (body wrapping the BCL
-- leaf) and @GhcMVar.Take@\/@Put@. A hand-built assembly missing
-- any hook refuses naming it, never silently pairing.
--
-- Note [RTS Hook Method Signatures]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Presence alone is not pairing: a same-named MethodDef with the
-- wrong return type, parameter types, or instance shape would
-- satisfy a name-only census while every lowered call site in
-- 'clrRtsHookSites' binds to a signature the callee does not
-- declare, so the emitted image is unverifiable (ECMA-335
-- III.4.14 call binding) even though the site shapes check out.
-- 'checkMethod' therefore pins each hook MethodDef to the exact
-- static signature in 'hookMethodShapes' -- the same table the
-- site gate uses, so site and callee cannot drift apart -- and
-- refuses naming the type, method, wanted shape, and found
-- shape. @HsThread.Yield@ keeps its additional body gate (the
-- BCL @Thread.Yield@ wrapper) on top of its signature.

-- | Refuse an assembly whose concurrency primops cannot resolve
-- to explicit RTS capability calls (see Note [CLR RTS Concurrency
-- Hooks]).
checkClrRtsHooks :: CilAssembly -> Either String ()
checkClrRtsHooks asm = do
  mapM_ checkSite clrRtsHookSites
  mapM_ checkMethod hookMethodShapes
  case [m | td <- caTypes asm, tdName td == "HsThread"
          , m <- tdMethods td, metName m == "Yield"] of
    (m : _)
      | metBody m == [ICall threadYieldSite, IPop, IRet] -> Right ()
      | otherwise -> Left ("clr RTS hooks: HsThread.Yield body is not the "
          ++ "BCL Thread.Yield wrapper")
    [] -> Left "clr RTS hooks: missing HsThread.Yield method"
  where
    checkSite :: CallSite -> Either String ()
    checkSite (CallSite ty meth _ _ ret params)
      | ty == hsThreadRef || ty == mvarRef =
          if (meth, ret, params) `elem` hookShapes
            then Right ()
            else Left ("clr RTS hooks: bad RTS hook signature " ++ meth)
      | otherwise = Left ("clr RTS hooks: " ++ meth
          ++ " does not name an RTS capability type")
    hookShapes :: [(String, CilType, [CilType])]
    hookShapes =
      [ ("Spawn", TClass hsThreadRef, [TObject])
      , ("Take", TObject, [TClass mvarRef])
      , ("Put", TVoid, [TClass mvarRef, TObject])
      , ("Yield", TVoid, []) ]
    -- | Exact static MethodDef shape per hook (see Note [RTS Hook
    -- Method Signatures]): declaring type, method name, return
    -- type, and parameter types in declaration order. Derived
    -- from the same shapes 'checkSite' pins the call sites to.
    hookMethodShapes :: [(String, String, CilType, [CilType])]
    hookMethodShapes =
      [ ("HsThread", "Spawn", TClass hsThreadRef, [TObject])
      , ("HsThread", "Yield", TVoid, [])
      , ("GhcMVar", "Take", TObject, [TClass mvarRef])
      , ("GhcMVar", "Put", TVoid, [TClass mvarRef, TObject]) ]
    checkMethod :: (String, String, CilType, [CilType]) -> Either String ()
    checkMethod (tyName, meth, wantRet, wantParams) =
      case [m | td <- caTypes asm, tdName td == tyName
              , m <- tdMethods td, metName m == meth] of
        [] -> Left ("clr RTS hooks: missing RTS method "
          ++ tyName ++ "." ++ meth)
        (m : _)
          | metStatic m && metReturn m == wantRet
              && map snd (metParams m) == wantParams -> Right ()
          | otherwise -> Left ("clr RTS hooks: bad RTS hook method signature "
              ++ tyName ++ "." ++ meth
              ++ " (want static " ++ show wantRet ++ " " ++ show wantParams
              ++ ", got " ++ (if metStatic m then "static " else "instance ")
              ++ show (metReturn m) ++ " " ++ show (map snd (metParams m))
              ++ ")")

-- | @delay#@ fragment: microseconds to milliseconds (@us \\ 1000@,
-- truncated toward zero by @div@), clamped at zero label-free via
-- @x * (x > 0)@ so a negative duration sleeps zero instead of
-- raising @ArgumentOutOfRangeException@ from 'Sleep'.
ilThreadDelay :: (CilType, [CilInstr]) -> Either String [CilInstr]
ilThreadDelay arg = do
  us <- coerceTo TInt64 arg
  Right (us ++ [ILdcI8 1000, IDiv, IDup, ILdcI8 0, ICgt, IConv ConvI8
    , IMul, IConv ConvI4, ICall threadSleepSite])

-- ------------------------------------------------------------ idents

-- | Binding key: unit, module, and name plus ordinal when present.
-- Real GHC documents scope same-named bindings by module (module
-- @Main@'s @main@ versus @:Main@'s @main@), and the reader admits
-- unit\/module exactly on top-level identities, so qualifying the key
-- the way 'conKey' qualifies constructors keeps distinct entities
-- distinct while every local (which never carries unit\/module) keeps
-- its bare key on both definition and use sites.
identKey :: Ast.AstIdent -> String
identKey ident =
  maybe "" (++ ".") (Ast.identUnit ident)
    ++ maybe "" (++ ".") (Ast.identModule ident)
    ++ Ast.identName ident ++ case Ast.identOrdinal ident of
      Nothing -> ""
      Just n -> "#" ++ show n

-- | Qualified constructor key: unit, module, and name. Constructor
-- identities always carry unit and module (enforced by the reader),
-- so same-named constructors from different units never collide.
-- | Qualified constructor key, single-pass via 'conKeyB7'
-- (see Note [Tier7 B3 Name Builders]).
conKey :: Ast.AstIdent -> String
conKey ident = conKeyB7 ident ""

-- Note [Tier7 B3 Name Builders]
-- Tier7 replaces the per-character intermediate-list concatenation in
-- identifier mangling ('sanitizeName') and qualified-key assembly
-- ('conKey') with single-pass 'ShowS' builders ('sanitizeNameB7',
-- 'conKeyB7'): each character is emitted directly onto the output
-- spine, so mangling allocates the result once with no per-character
-- intermediate lists. The legacy entry points are thin wrappers over
-- the builders, so behavior is identical by construction (the Tier7
-- triad pins byte-identity on real GHC symbols, edge cases, and
-- multi-kilobyte inputs). Digit-prefixing is decided from the first
-- raw character alone: 'escB7' maps a leading digit to itself and
-- every other leading character to itself or @_@, so the escaped body
-- starts with a digit exactly when the raw name does.
sanitizeNameB7 :: String -> ShowS
sanitizeNameB7 raw = prefix . body
  where
    prefix :: ShowS
    prefix
      | startsWithDigit raw = showChar '_'
      | otherwise = id
    body :: ShowS
    body
      | null raw = showChar '_'
      | otherwise = foldr escB7 id raw

-- | True when the name starts with an ASCII digit (hence needs the
-- '_' prefix after mangling).
startsWithDigit :: String -> Bool
startsWithDigit [] = False
startsWithDigit (c : _) = c >= '0' && c <= '9'

-- | Escape one character onto a 'ShowS' output.
escB7 :: Char -> ShowS -> ShowS
escB7 c rest
  | c >= 'a' && c <= 'z' = showChar c . rest
  | c >= 'A' && c <= 'Z' = showChar c . rest
  | c >= '0' && c <= '9' = showChar c . rest
  | c `elem` ("_.$`<>-" :: String) = showChar c . rest
  | otherwise = showString "_x" . shows (ord c) . showChar '_' . rest

-- | 'sanitizeNameB7' applied to the empty output (structural pin for
-- the Tier7 triad).
sanitizeNameB7Str :: String -> String
sanitizeNameB7Str raw = sanitizeNameB7 raw ""

-- | Single-pass 'ShowS' qualified-key builder for 'conKey'.
conKeyB7 :: Ast.AstIdent -> ShowS
conKeyB7 ident =
  optDotted (Ast.identUnit ident)
    . optDotted (Ast.identModule ident)
    . showString (Ast.identName ident)
  where
    optDotted :: Maybe String -> ShowS
    optDotted Nothing = id
    optDotted (Just u) = showString u . showChar '.'

-- | Qualified tycon key, same scheme as 'conKey'.
tyconKey :: Ast.AstIdent -> String
tyconKey = conKey

-- | Map an emitted CIL identifier from a GHC symbol: keep ASCII
-- alphanumerics plus @_.`$<>-@, escape anything else as @_xNN_@, and
-- prefix a leading digit. Real GHC external symbols (@$trModule3@,
-- @void#@-style worker names) pass through unchanged; @[]@, @:@,
-- @#@, and control characters become deterministic escapes.
-- | Mangled CIL identifier, single-pass via 'sanitizeNameB7'
-- (see Note [Tier7 B3 Name Builders]).
sanitizeName :: String -> String
sanitizeName raw = sanitizeNameB7 raw ""

-- | Constructor shape from the JSTG constructor table.
data ConShape
  = ConFields Integer [Ast.AstRep]
  | ConTuple Integer Int
  | ConSum Integer Int
  deriving (Eq, Show)

-- | Build the constructor table: qualified key to shape. Field
-- constructors keep their info-table tag; unboxed tuples
-- (@UnboxedLayout "tuple"@, arities 0–16 including the 3–15 wide
-- tuples of the boot corpus) and unboxed sums (@UnboxedLayout "sum"@)
-- keep tag plus arity. Only out-of-@int32@-range tags and arities
-- above 16 are dropped (their uses are refused with the constructor
-- name at lowering time). The nullary unboxed tuple @(##)@ is a
-- 'ConTuple' of arity 0: real GHC emits it, and the carrier holds two
-- null lanes for it. Wired runtime constructors the document omits
-- gain synthesized rows (see Note [Runtime Constructor Fallbacks]).
buildConMap :: [Ast.AstTycon] -> [Ast.AstConstructor]
  -> Map.Map String ConShape
buildConMap tycons cons =
  foldr insertFallback base runtimeConSpecs
  where
    base = foldr insertCon Map.empty cons
    insertCon :: Ast.AstConstructor -> Map.Map String ConShape
      -> Map.Map String ConShape
    insertCon (Ast.AstConstructor con _ tag repArity layout) acc =
      case layout of
        Ast.FieldReps reps
          | tag >= toInteger (minBound :: Int32)
          , tag <= toInteger (maxBound :: Int32) ->
              Map.insert (conKey con) (ConFields tag reps) acc
          | otherwise -> acc
        Ast.UnboxedLayout "tuple"
          | repArity >= 0 && repArity <= 16 ->
              Map.insert (conKey con)
                (ConTuple tag (fromInteger repArity)) acc
          | otherwise -> acc
        Ast.UnboxedLayout "sum"
          | repArity >= 0 && repArity <= 16 ->
              Map.insert (conKey con)
                (ConSum tag (fromInteger repArity)) acc
          | otherwise -> acc
        _ -> acc
    insertFallback :: RuntimeConSpec -> Map.Map String ConShape
      -> Map.Map String ConShape
    insertFallback spec acc =
      let key = rcsUnit spec ++ "." ++ rcsModule spec ++ "."
            ++ rcsName spec
       in if Map.member key acc
            then acc
            else Map.insert key
              (ConFields (resolveRuntimeTag spec)
                (map Ast.AstRep (rcsReps spec))) acc
    resolveRuntimeTag :: RuntimeConSpec -> Integer
    resolveRuntimeTag spec =
      case [ tag
           | Ast.AstTycon tid entries <- tycons
           , Ast.identModule tid == Just (rcsModule spec)
           , Ast.identName tid == rcsTycon spec
           , (c, tag) <- entries
           , Ast.identModule c == Just (rcsModule spec)
           , Ast.identName c == rcsName spec ] of
        (tag : _) -> tag
        [] -> rcsCanonTag spec

-- | One wired runtime constructor: its fixed GHC definition plus the
-- canonical tag, used only when the document's own tables omit it
-- (see Note [Runtime Constructor Fallbacks]).
data RuntimeConSpec = RuntimeConSpec
  { rcsUnit :: String
  , rcsModule :: String
  , rcsTycon :: String
  , rcsName :: String
  , rcsReps :: [String]
  , rcsCanonTag :: Integer
  }

-- Note [Runtime Constructor Fallbacks]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The base-runtime helpers every document unconditionally emits (the
-- @[Char]@-spine builders behind 'unpackCString#', the 'Show'
-- helpers, the boolean verdict boxes) need @(:)@, @[]@, 'True',
-- 'False', and the 'I#'\/'W#'\/'C#' boxes -- but the producer only
-- records constructors the linked bindings name, so a module that
-- never mentions them (a program that only unpacks a string literal)
-- would die with @unknown constructor@ in an unconditional helper.
-- Missing entries are synthesized here with the tag from the
-- document's own tycon table when present, else the GHC-canonical
-- tag (mirroring 'MstgToLlvmBitcode.runtimeConFallbacks' entry for
-- entry: @[]@ 1, @:@ 2, 'False' 1, 'True' 2, 'I#'\/'W#'\/'C#' 1,
-- 'IS' 1, 'IP' 2, 'IN' 3; field counts mirror the fixed GHC data
-- definitions). A present row always wins, so linked programs keep
-- their exact info-table tags and no previously compiling program
-- changes meaning. Genuinely unknown constructors (no row, no
-- fallback) keep refusing loudly through 'conTagOf'.
runtimeConSpecs :: [RuntimeConSpec]
runtimeConSpecs =
  [ RuntimeConSpec "ghc-internal" "GHC.Internal.Types" "List" ":"
      ["lifted", "lifted"] 2
  , RuntimeConSpec "ghc-internal" "GHC.Internal.Types" "List" "[]"
      [] 1
  , RuntimeConSpec "ghc-internal" "GHC.Internal.Types" "Bool" "True"
      [] 2
  , RuntimeConSpec "ghc-internal" "GHC.Internal.Types" "Bool" "False"
      [] 1
  , RuntimeConSpec "ghc-internal" "GHC.Internal.Types" "Int" "I#"
      ["int"] 1
  , RuntimeConSpec "ghc-internal" "GHC.Internal.Types" "Word" "W#"
      ["word"] 1
  , RuntimeConSpec "ghc-internal" "GHC.Internal.Types" "Char" "C#"
      ["word"] 1
  , RuntimeConSpec "ghc-internal" "GHC.Internal.Bignum.Integer" "Integer"
      "IS" ["int"] 1
  , RuntimeConSpec "ghc-internal" "GHC.Internal.Bignum.Integer" "Integer"
      "IP" ["unlifted"] 2
  , RuntimeConSpec "ghc-internal" "GHC.Internal.Bignum.Integer" "Integer"
      "IN" ["unlifted"] 3
  -- The pair tuple: boot documents case on and construct pairs
  -- without recording the wired @(,)@ row, so the observed
  -- @unknown-constructor@ refusals resolve here with GHC's canonical
  -- tag @1@ and two lifted lanes (see Note [Runtime Constructor
  -- Fallbacks]). A present row still wins, so linked programs keep
  -- their exact info-table tags.
  , RuntimeConSpec "ghc-internal" "GHC.Internal.Tuple" "(,)" "(,)"
      ["lifted", "lifted"] 1
  ]

-- | Build the tycon table: qualified key to constructor tags in
-- declaration order (used by @tagToEnum#@).
buildTyconMap :: [Ast.AstTycon] -> Map.Map String [(Integer, String)]
buildTyconMap = foldr insert Map.empty
  where
    insert :: Ast.AstTycon -> Map.Map String [(Integer, String)] -> Map.Map String [(Integer, String)]
    insert (Ast.AstTycon tycon entries) acc =
      Map.insert (tyconKey tycon)
        [(tag, conKey con) | (con, tag) <- entries] acc

-- Note [List ADT Value Constructors]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Canonical GHC STG uses list-ADT (and other nullary) constructors as
-- first-class values: @case ds of wild { [] -> MkSolo# []; ... }@ passes
-- @[]@ as a constructor argument, @eqString [] pre@ passes it as a call
-- argument, and nullary applications scrutinize them. The JSTG reader
-- spells every such value-position reference with binding entity in
-- the value namespace (see @Jstg.Ast.readIdent@: @App.fun@ and @Var@
-- are always 'BindingEntity'), so they reach 'varRef' and the 'AstApp'
-- branch of 'lowerExpr' rather than the 'AstCon' branch. The
-- constructor table itself is complete for every constructor the
-- linked bindings name; wired runtime constructors the bindings omit
-- gain synthesized rows (see Note [Runtime Constructor Fallbacks]),
-- so 'lowerConValue' resolves a value-position reference through the
-- same table ('conKey', which drops the binding ordinal exactly like
-- constructor keys do) and lowers saturated references through
-- 'lowerConShape'. Partially applied constructors stay a loud refusal
-- (defunctionalized 'Pap' values never materialize constructor
-- workers), as do unknown names.
-- See Note [List ADT Value Constructors] at 'varRef' and the 'AstApp'
-- branch of 'lowerExpr'.

-- | Lower a constructor in value position (See Note [List ADT Value
-- Constructors]): a saturated constructor-headed application or a
-- nullary constructor reference allocates through 'lowerConShape'
-- exactly like 'AstCon'. Partial applications and non-'ConFields'
-- shapes are refused loudly; unknown names stay 'unbound variable'.
lowerConValue :: Ast.AstIdent -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerConValue fun args = do
  env <- askEnv
  let key = conKey fun
  case Map.lookup key (leCons env) of
    Nothing
      | Just n <- wiredTupleArity fun, n == length args -> do
          lowered <- mapM lowerArg args
          case lowerConShape key (ConTuple 1 n) lowered of
            Left err -> throwL err
            Right val -> return val
      | otherwise -> throwL ("unbound variable: " ++ identKey fun)
    Just shape@(ConFields _ reps)
      | null args && not (null reps) ->
          throwL ("unsupported higher-order constructor: " ++ key)
      | length args == length reps -> do
          lowered <- mapM lowerArg args
          case lowerConShape key shape lowered of
            Left err -> throwL err
            Right val -> return val
      | otherwise -> throwL ("constructor field count mismatch: " ++ key)
    Just shape@(ConTuple _ n)
      | length args == n -> do
          lowered <- mapM lowerArg args
          case lowerConShape key shape lowered of
            Left err -> throwL err
            Right val -> return val
      | otherwise -> throwL ("constructor field count mismatch: " ++ key)
    Just _ -> throwL ("unsupported higher-order constructor: " ++ key)

-- -------------------------------------------------------------- reps

-- | Map a JSTG representation spelling to its Day-1 CIL type.
-- @Int64@\/@Word64@ (and the 64-bit @int@\/@word@) ride 'TInt64';
-- both float spellings widen to 'TFloat64'; lifted\/boxed\/unlifted
-- and addresses ride 'TObject'; @Char@\/@Bool@-shaped narrow values
-- ride 'TInt32'.
repType :: Ast.AstRep -> Either String CilType
repType rep = case Ast.repSpelling rep of
  "int64" -> Right TInt64
  "word64" -> Right TInt64
  "int" -> Right TInt64
  "word" -> Right TInt64
  "int32" -> Right TInt32
  "word32" -> Right TInt32
  "int16" -> Right TInt32
  "word16" -> Right TInt32
  "int8" -> Right TInt32
  "word8" -> Right TInt32
  "char" -> Right TInt32
  "bool" -> Right TInt32
  "float" -> Right TFloat64
  "double" -> Right TFloat64
  "lifted" -> Right TObject
  "boxed" -> Right TObject
  "unlifted" -> Right TObject
  "addr" -> Right TObject
  other -> Left ("unsupported rep: " ++ other)

-- | True for the scalar direct-tier payback types.
isScalarType :: CilType -> Bool
isScalarType TInt64 = True
isScalarType TFloat64 = True
isScalarType _ = False

-- | True for an unboxed primitive direct loop: the result and at
-- least one declared parameter are scalar ('isScalarType'), and
-- every other declared parameter is scalar or 'TObject' (a join
-- continuation or capture threaded unchanged along the edge, as on
-- the GHC-transformed @$wloop$fiber@ worker). A self-tail edge can
-- then leave the worker through a terminal @tail. call@ of the
-- direct static worker itself instead of a CIL back-edge (see
-- 'lowerKnownCall'). The appended @(int depth)@ worker parameter
-- is machine bookkeeping, not a declared parameter, and rides
-- unchanged on the tail edge.
directPrimLoop :: [CilType] -> CilType -> Bool
directPrimLoop params ret =
  isScalarType ret && any isScalarType params
    && all (\t -> isScalarType t || t == TObject) params

-- | True for CIL value types that need 'IBox' to ride 'TObject'.
isValueType :: CilType -> Bool
isValueType TInt32 = True
isValueType TInt64 = True
isValueType TFloat32 = True
isValueType TFloat64 = True
isValueType TBool = True
isValueType TChar = True
isValueType _ = False

-- | Type of a binder: its (single) representation, defaulting to
-- 'TObject' when the binder carries no reps.
binderType :: Ast.AstBinder -> Either String CilType
binderType binder = case Ast.binderReps binder of
  [] -> Right TObject
  [rep] -> repType rep
  -- Multiple representations: an unboxed-tuple result (or, rarely, a
  -- joined parameter bundle). The value rides the nested
  -- 'ValueTuple2' carrier as an object; lanes project positionally.
  (_ : _) -> Right TObject

-- | Top-level binder display name.
bindName :: Ast.AstBinder -> String
bindName = Ast.identName . Ast.binderIdent

-- ------------------------------------------------------------ literals

-- | Parse a canonical decimal integer spelling (optional leading
-- @-@, no @+@, no leading zeros per the reader's admission rule).
parseDec :: String -> Maybe Integer
parseDec ('-' : rest) = negate <$> parseDigits rest
parseDec text = parseDigits text

-- | Parse a nonempty all-digit string.
-- Total: explicit strict recursion over the digits (no bare 'foldl'').
parseDigits :: String -> Maybe Integer
parseDigits text
  | null text = Nothing
  | all isDigit text = Just (goDigits 0 text)
  | otherwise = Nothing
  where
    goDigits :: Integer -> String -> Integer
    goDigits acc [] = acc
    goDigits acc (c : rest) =
      let acc' = step acc c in acc' `seq` goDigits acc' rest
    step :: Integer -> Char -> Integer
    step acc c = acc * 10 + toInteger (fromEnum c - fromEnum '0')
    isDigit :: Char -> Bool
    isDigit c = c >= '0' && c <= '9'

-- | Decode an even-length lowercase hex string to byte values.
hexBytes :: String -> Maybe [Int]
hexBytes [] = Just []
hexBytes [_] = Nothing
hexBytes (hi : lo : rest) = do
  b <- hexPair hi lo
  more <- hexBytes rest
  Just (b : more)

-- | Total strict big-endian byte accumulation replacing the former
-- 'Data.List.foldl'' sites (INV-QUAL-004): complete '[]' \/ '(:)'
-- patterns with a 'seq'-forced accumulator.
bytesValueBE :: [Int] -> Integer
bytesValueBE = goBytes 0
  where
    goBytes :: Integer -> [Int] -> Integer
    goBytes acc [] = acc
    goBytes acc (b : rest) =
      let acc' = acc * 256 + toInteger b in acc' `seq` goBytes acc' rest

-- | Value of one lowercase hex pair.
hexPair :: Char -> Char -> Maybe Int
hexPair hi lo = do
  h <- hexNibble hi
  l <- hexNibble lo
  Just (h * 16 + l)

-- | Value of one lowercase hex nibble.
hexNibble :: Char -> Maybe Int
hexNibble c
  | c >= '0' && c <= '9' = Just (fromEnum c - fromEnum '0')
  | c >= 'a' && c <= 'f' = Just (fromEnum c - fromEnum 'a' + 10)
  | otherwise = Nothing

-- | Strict UTF-8 decoding of literal bytes (see Note [Static
-- UTF-8/CString Rodata]). Overlong forms, surrogates, truncated
-- sequences, and code points above U+10FFFF refuse ('Nothing');
-- callers fall back to the byte-wise Latin-1 reading so lowering
-- stays total and never crashes on a malformed literal.
decodeUtf8Bytes :: [Int] -> Maybe String
decodeUtf8Bytes [] = Just []
decodeUtf8Bytes (b0 : b1 : b2 : b3 : rest)
  | utf8In 0xF0 0xF4 b0 && utf8Cont b1 && utf8Cont b2 && utf8Cont b3
    && (b0 /= 0xF0 || b1 >= 0x90) && (b0 /= 0xF4 || b1 <= 0x8F) =
      utf8Emit (((b0 - 0xF0) * 64 + (b1 - 0x80)) * 64 * 64
        + (b2 - 0x80) * 64 + (b3 - 0x80)) (decodeUtf8Bytes rest)
decodeUtf8Bytes (b0 : b1 : b2 : rest)
  | utf8In 0xE0 0xEF b0 && utf8Cont b1 && utf8Cont b2
    && (b0 /= 0xE0 || b1 >= 0xA0) && (b0 /= 0xED || b1 <= 0x9F) =
      utf8Emit ((b0 - 0xE0) * 64 * 64 + (b1 - 0x80) * 64 + (b2 - 0x80))
        (decodeUtf8Bytes rest)
decodeUtf8Bytes (b0 : b1 : rest)
  | utf8In 0xC2 0xDF b0 && utf8Cont b1 =
      utf8Emit ((b0 - 0xC0) * 64 + (b1 - 0x80)) (decodeUtf8Bytes rest)
decodeUtf8Bytes (b0 : rest)
  | b0 >= 0 && b0 < 0x80 = (toEnum b0 :) <$> decodeUtf8Bytes rest
  | otherwise = Nothing

-- | Byte-range test for 'decodeUtf8Bytes'.
utf8In :: Int -> Int -> Int -> Bool
utf8In lo hi v = v >= lo && v <= hi

-- | UTF-8 continuation-byte test (0x80..0xBF).
utf8Cont :: Int -> Bool
utf8Cont v = utf8In 0x80 0xBF v

-- | Emit one decoded code point, refusing surrogates and values
-- above U+10FFFF.
utf8Emit :: Int -> Maybe String -> Maybe String
utf8Emit cp ms
  | cp < 0 || cp > 0x10FFFF || utf8In 0xD800 0xDFFF cp = Nothing
  | otherwise = (toEnum cp :) <$> ms

-- | Lower a JSTG literal to its CIL type and loading code.
lowerLiteral :: Ast.AstLiteral -> Either String (CilType, [CilInstr])
lowerLiteral lit = case lit of
  Ast.NumberLiteral typ val -> numberLit typ val
  Ast.CharLiteral val -> do
    n <- maybe (Left ("bad char literal: " ++ val)) Right (parseDec val)
    when (n < 0 || n > 1114111) (Left ("char literal out of range: " ++ val))
    Right (TInt32, [ILdcI4 (fromInteger n)])
  -- Note [Static UTF-8/CString Rodata]
  -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  -- A string literal is an 'Addr#' rodata table, not a managed
  -- string: GHC stores primitive literals as their UTF-8 (or
  -- Latin-1, for @unpackCString#@) byte sequence, and every
  -- address-relative lane ('indexCharOffAddr#', 'plusAddr#',
  -- 'eqAddr#', the byte blits) reads those bytes. Materializing
  -- the literal as a 'GhcByteArray'-backed 'GhcAddr' via
  -- 'staticRodataInstrs' makes all of those lanes exact.
  -- Character-spine consumers ('unpackCString#' family) decode
  -- the same bytes at compile time in 'lowerUnpackW' instead of
  -- casting the address to a string. Invalid hex refuses here,
  -- before any code is emitted.
  Ast.StringLiteral hexText -> do
    bytes <- maybe (Left "bad string literal hex") Right (hexBytes hexText)
    Right (TObject, staticRodataInstrs byteArrayNew byteArraySetByte
      ghcAddrNew bytes)
  Ast.FloatBits bits -> do
    bytes <- maybe (Left "bad float literal bits") Right (hexBytes bits)
    when (length bytes /= 4) (Left "bad float literal width")
    let w = bytesValueBE bytes
    Right (TFloat64, [ILdcR8 (float2Double (castWord32ToFloat (fromInteger w)))])
  Ast.DoubleBits bits -> do
    bytes <- maybe (Left "bad double literal bits") Right (hexBytes bits)
    when (length bytes /= 8) (Left "bad double literal width")
    let w = bytesValueBE bytes
    Right (TFloat64, [ILdcR8 (castWord64ToDouble (fromInteger w))])
  Ast.NullAddrLiteral -> Right (TObject, [ILdNull])
  Ast.RubbishLiteral reps -> case reps of
    (r : _) -> case repType r of
      Right t | t /= TVoid -> Right (t, defaultFor t)
      _ -> Right (TObject, [ILdNull])
    [] -> Right (TObject, [ILdNull])
  Ast.LabelLiteral _ _ -> Right (TObject, [ILdNull])

-- | Lower a number literal according to its JSTG type tag.
-- Unsigned values that overflow the signed lane wrap to two's
-- complement (bitwise identical, so word-typed uses stay exact).
numberLit :: String -> String -> Either String (CilType, [CilInstr])
numberLit typ val = do
  n <- maybe (Left ("bad number literal: " ++ val)) Right (parseDec val)
  case typ of
    _ | typ `elem` ["int", "word", "int64", "word64"] ->
          case wrapTo 64 n of
            Just w -> Right (TInt64, [ILdcI8 (fromInteger w)])
            Nothing -> Left ("int64 literal out of range: " ++ val)
      | typ `elem` ["int32", "word32", "int16", "word16", "int8", "word8"] ->
          case wrapTo 32 n of
            Just w -> Right (TInt32, [ILdcI4 (fromInteger w)])
            Nothing -> Left ("int32 literal out of range: " ++ val)
      | otherwise -> Left ("unsupported literal type: " ++ typ)
  where
    -- | Keep signed in-range values; wrap unsigned values that fit
    -- the lane width to two's complement; refuse the rest.
    wrapTo :: Int -> Integer -> Maybe Integer
    wrapTo bits v
      | v >= lo && v <= hi = Just v
      | v >= 0 && v < 2 ^ bits =
          Just (if v >= 2 ^ (bits - 1) then v - 2 ^ bits else v)
      | otherwise = Nothing
      where
        (lo, hi)
          | bits == 64 = (toInteger (minBound :: Int64), toInteger (maxBound :: Int64))
          | otherwise = (toInteger (minBound :: Int32), toInteger (maxBound :: Int32))

-- ------------------------------------------------------------ primops

-- | Primop shape: binary arithmetic, negation, bitwise complement,
-- fused multiply-add, or a comparison (comparisons normalize to
-- 'TInt64' @0@\/@1@ in every domain; unsigned comparisons use the
-- @.un@ CIL operators with 64-bit wraparound order).
data PrimShape
  = PArith CilInstr
  -- | Checked-overflow binary arithmetic (@add.ovf@ family); the
  -- instruction is the checked form itself.
  | PArithOvf CilInstr
  | PNeg
  -- | Checked negation as @0 - x@ through the named checked
  -- subtraction (there is no @neg.ovf@ opcode).
  | PNegOvf CilInstr
  | PNot
  | PMadd
  | PCmpEq
  | PCmpNe
  | PCmpLt
  | PCmpLe
  | PCmpGt
  | PCmpGe
  | PCmpLtU
  | PCmpLeU
  | PCmpGtU
  | PCmpGeU
  | PDivU
  | PRemU
  -- | Bit shift: the count operand is an @Int#@ lane and CIL
  -- @shl@/@shr@/@shr.un@ take an @int32@ count (ECMA-335 III), so
  -- the count coerces to 'TInt32', never to the 64-bit value lane
  -- (an @i8@ count is unverifiable IL the old @PArith@ lane emitted).
  | PShift CilInstr

-- | Supported primops: GHC @...#@ spellings plus the camel-case
-- aliases a JSTG producer may emit. Unknown names are refused with
-- the primop name (the sibling check and the boot probe's refusal
-- classifier both depend on that message carrying the name).
primTable :: Map.Map String (CilType, PrimShape)
primTable = Map.fromList $
  [ (name, (TInt64, shape))
  | (names, shape) <-
      -- GHC 9.14 spells the 64-bit integer arithmetic primops
      -- @plusInt64#@\/@timesInt64#@ (observed live on the canonical
      -- @collatz@ kernel: @unknown primop: plusInt64#@); the legacy
      -- @addInt64#@\/@mulInt64#@ aliases ride the same lanes.
      [ (["addInt64#", "plusInt64#", "plusInt64", "addInt64", "+#", "plusInt#", "addInt#",
          "plusWord#", "plusWord64#"], PArith IAdd)
      , (["subInt64#", "minusInt64#", "minusInt64", "subInt64", "-#", "minusInt#", "subInt#",
          "minusWord#", "minusWord64#", "subWord64#"], PArith ISub)
      , (["mulInt64#", "timesInt64#", "timesInt64", "mulInt64", "*#", "timesInt#", "mulInt#",
          "timesWord#", "timesWord64#", "mulWord64#"], PArith IMul)
      , (["quotInt64#", "divInt64#", "divInt64", "quotInt64", "quotInt#", "divInt#", "quot#"], PArith IDiv)
      , (["remInt64#", "remInt64", "remInt#", "rem#"], PArith IRem)
      , (["quotWord#", "quotWord64#", "divWord64#", "quotWord32#", "divWord32#", "quotWord16#", "divWord16#", "quotWord8#", "divWord8#"], PDivU)
      , (["remWord#", "remWord64#", "remWord32#", "remWord16#", "remWord8#"], PRemU)
      , (["quotInt32#", "quotInt16#", "quotInt8#"], PArith IDiv)
      , (["remInt32#", "remInt16#", "remInt8#"], PArith IRem)
      , (["negateInt64#", "negateInt64", "negateInt#", "negateWord64#"], PNeg)
      , (["not#", "notI#", "not64#", "notInt64#", "notWord64#"], PNot)
      , (["and#", "andI#", "and64#", "andInt64#", "andWord64#"], PArith IAnd)
      , (["or#", "orI#", "or64#", "orInt64#", "orWord64#"], PArith IOr)
      , (["xor#", "xorI#", "xor64#", "xorInt64#", "xorWord64#"], PArith IXor)
      , (["uncheckedShiftL#", "uncheckedIShiftL#", "uncheckedShiftL64#",
          "uncheckedIShiftL64#", "uncheckedShiftLInt64#", "uncheckedIShiftLInt64#",
          "uncheckedShiftLWord#", "uncheckedIShiftLWord#",
          "uncheckedShiftLWord64#", "uncheckedIShiftLWord64#"], PShift IShl)
      , (["uncheckedShiftRA#", "uncheckedIShiftRA#", "uncheckedShiftRA64#",
          "uncheckedIShiftRA#", "uncheckedIShiftRA64#", "uncheckedShiftRAInt64#",
          "uncheckedIShiftRAInt64#"], PShift IShr)
      -- The Word64 arithmetic-right spelling is logical in GHC
      -- (defined through the RL lane), so it rides 'IShrUn'.
      , (["uncheckedShiftRAWord64#", "uncheckedIShiftRAWord64#",
          "uncheckedShiftRAWord#", "uncheckedIShiftRAWord#",
          "uncheckedShiftRLWord#", "uncheckedIShiftRLWord#",
          "uncheckedShiftRLWord64#", "uncheckedIShiftRLWord64#"], PShift IShrUn)
      , (["uncheckedShiftRL#", "uncheckedIShiftRL#", "uncheckedShiftRL64#",
          "uncheckedIShiftRL#", "uncheckedIShiftRL64#", "uncheckedShiftRLInt64#",
          "uncheckedIShiftRLInt64#"], PShift IShrUn)
      -- Note [Checked Int64/Word64 Primops]
      -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
      -- The @checked*@ family is the CLR checked-arithmetic door
      -- for the 64-bit lanes: signed forms emit @add.ovf@/@sub.ovf@/
      -- @mul.ovf@, unsigned (@Word64@) forms the @.un@ opcodes, and
      -- checked negation is @0 - x@ through the checked subtraction
      -- (ECMA-335 has no @neg.ovf@). Overflow traps with
      -- @OverflowException@ on a real host and refuses in
      -- 'CilSimOracle'; the unchecked spellings above keep wrapping
      -- semantics, so the two families never share an opcode.
      , (["checkedAddInt64#", "checkedPlusInt64#"], PArithOvf IAddOvf)
      , (["checkedSubInt64#", "checkedMinusInt64#"], PArithOvf ISubOvf)
      , (["checkedMulInt64#", "checkedTimesInt64#"], PArithOvf IMulOvf)
      , (["checkedNegateInt64#"], PNegOvf ISubOvf)
      , (["checkedAddWord64#", "checkedPlusWord64#"], PArithOvf IAddOvfUn)
      , (["checkedSubWord64#", "checkedMinusWord64#"], PArithOvf ISubOvfUn)
      , (["checkedMulWord64#", "checkedTimesWord64#"], PArithOvf IMulOvfUn)
      , (["checkedNegateWord64#"], PNegOvf ISubOvfUn)
      , (["eqInt64#", "eqInt64", "eqInt#", "==#",
          "eqWord#", "eqWord64#"], PCmpEq)
      , (["neInt64#", "neInt64", "neInt#", "/=#",
          "neWord#", "neWord64#"], PCmpNe)
      , (["ltInt64#", "ltInt64", "ltInt#", "<#"], PCmpLt)
      , (["leInt64#", "leInt64", "leInt#", "<=#"], PCmpLe)
      , (["gtInt64#", "gtInt64", "gtInt#", ">#"], PCmpGt)
      , (["geInt64#", "geInt64", "geInt#", ">=#"], PCmpGe)
      , (["ltWord#", "ltWord64#"], PCmpLtU)
      , (["leWord#", "leWord64#"], PCmpLeU)
      , (["gtWord#", "gtWord64#"], PCmpGtU)
      , (["geWord#", "geWord64#"], PCmpGeU)
      ]
  , name <- names
  ] ++
  [ (name, (TInt32, shape))
  | (names, shape) <-
      [ (["eqChar#", "eqWord8#", "eqWord16#", "eqWord32#"], PCmpEq)
      , (["neChar#", "neWord8#", "neWord16#", "neWord32#"], PCmpNe)
      , (["ltChar#"], PCmpLt)
      , (["leChar#"], PCmpLe)
      , (["gtChar#"], PCmpGt)
      , (["geChar#"], PCmpGe)
      -- Sub-word integer arithmetic wraps at the lane width (narrow
      -- after the operation); comparisons are exact on narrowed
      -- lanes, which the producer maintains.
      , (["plusInt32#", "addInt32#", "plusInt16#", "addInt16#", "plusInt8#", "addInt8#",
          "plusWord8#", "addWord8#", "plusWord16#", "addWord16#", "plusWord32#", "addWord32#"], PArith IAdd)
      , (["subInt32#", "minusInt32#", "subInt16#", "minusInt16#", "subInt8#", "minusInt8#",
          "subWord8#", "minusWord8#", "subWord16#", "minusWord16#", "subWord32#", "minusWord32#"], PArith ISub)
      , (["timesInt32#", "mulInt32#", "timesInt16#", "mulInt16#", "timesInt8#", "mulInt8#",
          "timesWord8#", "mulWord8#", "timesWord16#", "mulWord16#", "timesWord32#", "mulWord32#"], PArith IMul)
      , (["negateInt32#", "negateInt16#", "negateInt8#"], PNeg)
      , (["andWord8#", "andWord16#", "andWord32#", "andInt32#", "andInt16#", "andInt8#"], PArith IAnd)
      , (["orWord8#", "orWord16#", "orWord32#", "orInt32#", "orInt16#", "orInt8#"], PArith IOr)
      , (["notWord8#", "notWord16#", "notWord32#", "notInt32#", "notInt16#", "notInt8#"], PNot)
      , (["xorWord8#", "xorWord16#", "xorWord32#", "xorInt32#", "xorInt16#", "xorInt8#"], PArith IXor)
      , (["uncheckedShiftRLInt8#", "uncheckedShiftRLInt16#",
          "uncheckedShiftRLInt32#"], PShift IShrUn)
      , (["uncheckedShiftLInt32#", "uncheckedIShiftLInt32#",
          "uncheckedShiftLInt16#", "uncheckedIShiftLInt16#",
          "uncheckedShiftLInt8#", "uncheckedIShiftLInt8#",
          "uncheckedShiftLWord8#", "uncheckedShiftLWord16#",
          "uncheckedShiftLWord32#", "uncheckedIShiftLWord32#"], PShift IShl)
      , (["uncheckedShiftRLWord8#", "uncheckedShiftRLWord16#",
          "uncheckedShiftRLWord32#", "uncheckedIShiftRLWord32#"], PShift IShrUn)
      -- Arithmetic right shift on the signed Int8/16/32 lanes (the
      -- 64-bit spellings ride 'PShift IShr' in the TInt64 table);
      -- Word right-arithmetic spellings are logical in GHC.
      , (["uncheckedShiftRAInt32#", "uncheckedIShiftRAInt32#",
          "uncheckedShiftRAInt16#", "uncheckedIShiftRAInt16#",
          "uncheckedShiftRAInt8#", "uncheckedIShiftRAInt8#"], PShift IShr)
      , (["uncheckedShiftRAWord32#", "uncheckedIShiftRAWord32#",
          "uncheckedShiftRAWord16#", "uncheckedIShiftRAWord16#",
          "uncheckedShiftRAWord8#", "uncheckedIShiftRAWord8#"], PShift IShrUn)
      -- Word8/16/32 values ride the signed 'TInt32' lane (values
      -- at or above 2^31 are negative there), so their ordering
      -- comparisons must use the unsigned @.un@ operators.
      , (["ltInt32#", "ltInt16#", "ltInt8#"], PCmpLt)
      , (["leInt32#", "leInt16#", "leInt8#"], PCmpLe)
      , (["gtInt32#", "gtInt16#", "gtInt8#"], PCmpGt)
      , (["geInt32#", "geInt16#", "geInt8#"], PCmpGe)
      , (["ltWord8#", "ltWord16#", "ltWord32#"], PCmpLtU)
      , (["leWord8#", "leWord16#", "leWord32#"], PCmpLeU)
      , (["gtWord8#", "gtWord16#", "gtWord32#"], PCmpGtU)
      , (["geWord8#", "geWord16#", "geWord32#"], PCmpGeU)
      ]
  , name <- names
  ] ++
  [ (name, (TFloat64, shape))
  | (names, shape) <-
      -- Pinned GHC 9.14 spells 'Double#' addition/subtraction '+##'
      -- and '-##' (the wordish 'plusDouble#' family is legacy-only);
      -- CIL 'add'/'sub' implement IEEE-754 double arithmetic.
      [ (["plusDouble#", "addDouble", "plusFloat#", "+##"], PArith IAdd)
      , (["minusDouble#", "subDouble", "minusFloat#", "-##"], PArith ISub)
      , (["timesDouble#", "mulDouble", "timesFloat#", "*##"], PArith IMul)
      , (["divideDouble#", "divDouble", "divideFloat#", "/##"], PArith IDiv)
      , (["negateDouble#", "negateFloat#"], PNeg)
      , (["fmaddDouble#", "fmaddFloat#", "fmaFloat#", "fmaDouble#"], PMadd)
      , (["eqDouble#", "eqFloat#", "==##"], PCmpEq)
      , (["neDouble#", "neFloat#", "/=##"], PCmpNe)
      , (["ltDouble#", "ltFloat#", "<##"], PCmpLt)
      , (["leDouble#", "leFloat#", "<=##"], PCmpLe)
      , (["gtDouble#", "gtFloat#", ">##"], PCmpGt)
      , (["geDouble#", "geFloat#", ">=##"], PCmpGe)
      ]
  , name <- names
  ]

-- | Single-argument representation conversions with exact CIL
-- conversion sequences (truncating narrowings use the truncating
-- @conv@ operators; widenings sign- or zero-extend according to the
-- source representation). In-place signed narrowings live below
-- (See Note [Signed Narrowing Primops]).
convTable :: Map.Map String (CilType, [CilInstr])
convTable = Map.fromList
  [ ("intToInt32#", (TInt32, [IConv ConvI4]))
  , ("int32ToInt#", (TInt64, [IConv ConvI8]))
  , ("intToInt16#", (TInt32, [IConv ConvI2]))
  , ("int16ToInt#", (TInt64, [IConv ConvI8]))
  , ("intToInt8#", (TInt32, [IConv ConvI1]))
  , ("int8ToInt#", (TInt64, [IConv ConvI8]))
  , ("intToWord8#", (TInt32, [IConv ConvU1]))
  , ("word8ToInt#", (TInt64, [IConv ConvU8]))
  , ("word8ToWord#", (TInt64, [IConv ConvU8]))
  , ("wordToWord8#", (TInt32, [IConv ConvU1]))
  , ("intToWord16#", (TInt32, [IConv ConvU2]))
  , ("word16ToInt#", (TInt64, [IConv ConvU8]))
  , ("word16ToWord#", (TInt64, [IConv ConvU8]))
  , ("wordToWord16#", (TInt32, [IConv ConvU2]))
  , ("intToWord32#", (TInt32, [IConv ConvU4]))
  , ("word32ToInt#", (TInt64, [IConv ConvU8]))
  , ("word32ToWord#", (TInt64, [IConv ConvU8]))
  , ("wordToWord32#", (TInt32, [IConv ConvU4]))
  , ("chr#", (TInt32, [IConv ConvI4]))
  , ("ord#", (TInt64, [IConv ConvI8]))
  -- | Same-width integer\/word reinterpretations are exact bit
  -- identities (narrowing conversions are the entries above).
  , ("int2Word#", (TInt64, []))
  , ("word2Int#", (TInt64, []))
  , ("int64ToInt#", (TInt64, []))
  , ("intToInt64#", (TInt64, []))
  , ("word64ToWord#", (TInt64, []))
  , ("wordToWord64#", (TInt64, []))
  , ("int64ToWord64#", (TInt64, []))
  , ("word64ToInt64#", (TInt64, []))
  , ("intToWord64#", (TInt64, []))
  , ("word64ToInt#", (TInt64, []))
  , ("int2Double#", (TFloat64, [IConv ConvR8]))
  , ("int64ToDouble#", (TFloat64, [IConv ConvR8]))
  , ("word2Double#", (TFloat64, [IConv ConvRUn]))
  , ("word64ToDouble#", (TFloat64, [IConv ConvRUn]))
  , ("double2Int#", (TInt64, [IConv ConvI8]))
  , ("double2Int64#", (TInt64, [IConv ConvI8]))
  , ("double2Word#", (TInt64, [IConv ConvU8]))
  , ("double2Word64#", (TInt64, [IConv ConvU8]))
  , ("int2Float#", (TFloat64, [IConv ConvR4]))
  , ("word2Float#", (TFloat64, [IConv ConvR4]))
  , ("float2Int#", (TInt64, [IConv ConvI8]))
  , ("float2Word#", (TInt64, [IConv ConvU8]))
  , ("float2Double#", (TFloat64, []))
  , ("double2Float#", (TFloat64, [IConv ConvR4]))
  , ("intToFloat#", (TFloat64, [IConv ConvR4]))
  , ("intToDouble#", (TFloat64, [IConv ConvR8]))
  -- | Same-lane reinterpretations between the 8\/16\/32-bit integer
  -- and word representations are exact identities: every lane rides
  -- 'TInt32' and narrowing is established at construction.
  , ("int16ToWord16#", (TInt32, []))
  , ("int32ToWord32#", (TInt32, []))
  , ("int8ToWord8#", (TInt32, []))
  , ("word16ToInt16#", (TInt32, []))
  , ("word32ToInt32#", (TInt32, []))
  , ("word8ToInt8#", (TInt32, []))
  , ("wordToWord8#", (TInt32, [IConv ConvU1]))
  , ("narrow8Word#", (TInt64, [ILdcI8 255, IAnd]))
  , ("narrow16Word#", (TInt64, [ILdcI8 65535, IAnd]))
  , ("narrow32Word#", (TInt64, [ILdcI8 4294967295, IAnd]))
  -- Note [Signed Narrowing Primops]
  -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  -- GHC normalizes every 'Int8#'/'Int16#'/'Int32#' result with the
  -- in-place signed narrowings 'narrow8Int#'/'narrow16Int#'/'narrow32Int#':
  -- truncate the 64-bit lane to the width, then sign-extend back to
  -- the full lane (exactly the LLVM 'narrowInt CSExt' lane in
  -- 'MstgToLlvmBitcode', See Note [Canonical Bit-Manipulation
  -- Lowering] there). The CIL @conv.i1@/@conv.i2@/@conv.i4@
  -- operators are that exact sequence (truncate, then sign-extend to
  -- the native int), so each narrowing is a single truncating
  -- conversion staying in 'TInt64' -- never a mask (masking keeps the
  -- high bits zero, which mis-signs every negative narrow value).
  -- The unsigned 'narrow8/16/32Word#' entries above stay masks for
  -- the same reason. The simulator's 'narrowConvD' agrees
  -- ('conv.i1/i2/i4' sign-extend), so simulator goldens pin the
  -- negative narrow values.
  , ("narrow8Int#", (TInt64, [IConv ConvI1]))
  , ("narrow16Int#", (TInt64, [IConv ConvI2]))
  , ("narrow32Int#", (TInt64, [IConv ConvI4]))
  -- | Float\/word bit-casts reinterpret the IEEE-754 bits (no numeric
  -- conversion): the 64-bit cast calls straight through, while the
  -- 32-bit cast narrows the widened 'TFloat64' back to @float32@
  -- before reinterpreting.
  , ("castDoubleToWord64#", (TInt64, [ICall bitConverterD2L]))
  , ("castFloatToWord32#", (TInt32, [IConv ConvR4, ICall bitConverterF2I]))
  , ("castWord32ToFloat#", (TFloat64, [ICall bitConverterI2F, IConv ConvR8]))
  , ("castWord64ToDouble#", (TFloat64, [ICall bitConverterL2D]))
  -- Checked-overflow conversions (See Note [Checked Int64/Word64
  -- Primops]): narrowing from the 64-bit lane traps out of range;
  -- the float-source forms use the @.un@ opcodes.
  , ("int64ToInt32Checked#", (TInt32, [IConv ConvOvfI4]))
  , ("intToInt32Checked#", (TInt32, [IConv ConvOvfI4]))
  , ("word64ToWord32Checked#", (TInt32, [IConv ConvOvfU4]))
  , ("double2Int64Checked#", (TInt64, [IConv ConvOvfI8Un]))
  , ("double2Word64Checked#", (TInt64, [IConv ConvOvfU8Un]))
  ]

-- | Scalar source lane for a conversion primop applied to a boxed
-- input. The canonical box carrier is always the widened form
-- ('boxCanon' widens integers to @Int64@ and floats to @Double@, and
-- 'laneCoerce' relies on the same carrier for integer captures), so
-- unboxing to this lane always succeeds on genuine conversion
-- inputs; anything else fails closed in 'coerceTo' instead of
-- flowing an object reference into scalar IL.
--
-- Every integer-family conversion unboxes to 'TInt64', on which each
-- 'convTable' sequence is exact (truncating narrowings narrow from
-- the widened carrier). The float/double-family sources unbox to
-- 'TFloat64', and 'castWord32ToFloat#' unboxes to 'TInt32' (its
-- bit-reinterpretation call takes the 32-bit lane; 'coerceTo'
-- narrows the carrier first).
convBoxedSource :: String -> CilType
convBoxedSource name
  | name `elem` floatSources = TFloat64
  | name == "castWord32ToFloat#" = TInt32
  | otherwise = TInt64
  where
    floatSources =
      [ "float2Int#", "float2Word#", "float2Double#"
      , "double2Int#", "double2Int64#", "double2Word#", "double2Word64#"
      , "double2Float#", "castDoubleToWord64#", "castFloatToWord32#"
      ]

-- | True for the erased-state value: the @void#@ token from
-- @GHC.Internal.Prim@ (a value-position use would be a bug; as a
-- trailing argument it carries no runtime content and is dropped
-- before dispatch, so @catch# act h void#@ lowers like a two-argument
-- op). The global @realWorld#@ token is the same erased state in
-- another spelling: library unfoldings (@newSTRef@, @newMVar@,
-- @newEmptyMVar@) thread it explicitly where user-written primop code
-- threads @void#@ (the adapter erases state-typed locals but keeps the
-- global token), so it drops the same way (mirroring
-- @MstgToJvmClass.isVoidToken@ and @isClockStateArg@ below).
-- @NullAddrLiteral@ is a real null address and is never
-- stripped here (the legacy stateful path drops it explicitly).
isVoidStateArg :: Ast.AstArg -> Bool
isVoidStateArg (Ast.AstVar v) =
  Ast.identName v == "void#" || Ast.identName v == "realWorld#"
isVoidStateArg _ = False

-- | Drop trailing erased-state arguments.
stripVoidArgs :: [Ast.AstArg] -> [Ast.AstArg]
stripVoidArgs = reverse . dropWhile isVoidStateArg . reverse

-- | True when the trailing argument is a legacy null state token
-- (kernels thread @NullAddrLiteral@ as state).
hadNullState :: [Ast.AstArg] -> Bool
hadNullState args = case reverse args of
  (Ast.AstLitArg Ast.NullAddrLiteral : _) -> True
  _ -> False

-- | Drop trailing erased-state arguments and one trailing legacy null
-- state token (used only for unknown primops, where the token cannot
-- be a real null address operand of a known shape).
stripNullArgs :: [Ast.AstArg] -> [Ast.AstArg]
stripNullArgs args = case reverse (stripVoidArgs args) of
  (Ast.AstLitArg Ast.NullAddrLiteral : rest) -> reverse rest
  _ -> stripVoidArgs args

-- | Drop one trailing legacy null state token for a known
-- address-relative operation (see Note [Pointer Arithmetic on
-- Interior Addresses]). Kernels thread @NullAddrLiteral@ as state
-- and take it last, exactly like 'lowerStatefulOp', so a trailing
-- null here is never a real address operand: every address-relative
-- lane takes its address first and its offset or length after it.
stripAddrState :: [Ast.AstArg] -> [Ast.AstArg]
stripAddrState args = case reverse args of
  (Ast.AstLitArg Ast.NullAddrLiteral : rest) -> reverse rest
  _ -> args

-- | One-line shape summary for a refused application (see INV-TEST-002):
-- the argument count plus each argument's variable name (or @lit@ for a
-- literal), so the next unlowered shape is diagnosable from the refusal
-- alone instead of requiring a pipeline dump.
argBrief :: Ast.AstArg -> String
argBrief (Ast.AstVar v) = Ast.identName v
argBrief (Ast.AstLitArg _) = "lit"

-- | Lower an unknown primop to a residual typed stub
-- (@PrimStub_<name>__<nargs>@ in the code class): the result type
-- comes from the op's @result_reps@ (default @object@). In strict
-- (kernel) mode this stays a hard error so kernel typos can never
-- silently stub; in lenient (boot) mode it is a counted,
-- deterministic, verifiable link entry for a genuinely native
-- operation.
stubRetType :: [Ast.AstRep] -> CilType
stubRetType reps = case reps of
  [] -> TVoid
  [r] -> either (const TObject) id (repType r)
  (_ : _ : _) -> TObject

stubRetTag :: CilType -> String
stubRetTag TVoid = "v"
stubRetTag TInt32 = "i4"
stubRetTag TInt64 = "i8"
stubRetTag TFloat64 = "r8"
stubRetTag _ = "o"

-- Note [Foreign Clock Calls]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Canonical benchmark drivers (and any Haskell program measuring
-- elapsed time) read the monotonic clock through GHC's RTS helper
-- @getMonotonicNSec :: IO Word64@: the pinned frontend spells it as
-- @ForeignStatic "ccall" "unsafe" "getMonotonicNSec" True@ with a
-- single erased state argument (@void#@\/@realWorld#@) and
-- @result_reps ["word64"]@ (see the @GHC.Internal.Clock@ boot-archive
-- document). The old dispatch dropped the entry label and refused
-- every foreign operation as @unsupported foreign operation: ccall@,
-- so no canonical program using the clock ever lowered.
--
-- The admitted family is exactly the zero-payload monotonic-clock
-- entry points whose C ABI is @(void) -> Word64@: @getMonotonicNSec@
-- (GHC RTS, observed), @clock_gettime@ (POSIX simplified binding),
-- and @ghcjvm_monotonic_ns@ (JVM-hosted RTS twin). Admission is
-- exact-shape (See 'isClockMonotonicCall'): @ccall@, @unsafe@,
-- function, no runtime arguments, single 64-bit integer result. Any
-- other conv, safety, payload shape (notably the real two-argument
-- @(clockid, timespec*)@ @clock_gettime@ out-pointer ABI, which this
-- backend's 'TObject' address model cannot write through), or result
-- rep stays a loud refusal naming the real entry label.
--
-- Lowering reads @System.Diagnostics.Stopwatch.GetTimestamp()@ and
-- scales by @Stopwatch.Frequency@ with exact integer arithmetic
-- (@sec = t \`div\` f@, @ns = sec * 10^9 + (t \`rem\` f) * 10^9 \`div\`
-- f@): monotonic by construction, exact on every platform whose tick
-- frequency is at most 10^9\/s with fewer than ~292 years of
-- counter uptime (all registered .NET targets), and free of the
-- millisecond quantization that would make an
-- @Environment.TickCount64@-based readout useless for benchmark
-- timing. The shared-framework @System.Runtime@ scope already covers
-- the call (see 'CilDllWriter.supportedExts'), and the residual
-- refusal path still classifies as @foreign@ (see 'refusalClass').
-- See Note [Foreign Clock Calls] at the 'Ast.ForeignStatic' dispatch
-- and in 'ClrFfiLowering.clockDowncall'.

-- | Monotonic-clock RTS entry points admitted for direct Stopwatch
-- lowering (See Note [Foreign Clock Calls]): the exact zero-payload
-- @(void) -> Word64@ C ABI members of the family, nothing else.
clockMonotonicLabels :: [String]
clockMonotonicLabels =
  ["getMonotonicNSec", "clock_gettime", "ghcjvm_monotonic_ns"]

-- | Whether the state\/void argument carries no runtime content.
isClockStateArg :: Ast.AstArg -> Bool
isClockStateArg (Ast.AstVar v) =
  Ast.identName v == "void#" || Ast.identName v == "realWorld#"
isClockStateArg _ = False

-- | Exact-shape admission for the foreign monotonic-clock family
-- (See Note [Foreign Clock Calls]).
isClockMonotonicCall :: String -> String -> String -> Bool -> [Ast.AstArg]
  -> [Ast.AstRep] -> Bool
isClockMonotonicCall conv safety label isFunc args reps =
  conv == "ccall"
    && safety == "unsafe"
    && isFunc
    && label `elem` clockMonotonicLabels
    && all isClockStateArg args
    && case reps of
      [rep] ->
        Ast.repSpelling rep == "word64" || Ast.repSpelling rep == "int64"
      _ -> False

-- | Lower an admitted monotonic-clock foreign call to a
-- @Stopwatch@-based nanosecond readout (See Note [Foreign Clock
-- Calls]): the result rides the bare 'TInt64' lane, so the
-- surrounding @MkSolo#@ multi-case binds it directly (see
-- 'multiScalar').
lowerClockMonotonic :: Lower (CilType, [CilInstr])
lowerClockMonotonic = do
  tSlot <- freshSlot TInt64
  fSlot <- freshSlot TInt64
  let getTicks = ICall (CallSite rtStopwatch "GetTimestamp" False [] TInt64 [])
      -- @Stopwatch.Frequency@ is a static readonly field, not a
      -- property: a @get_Frequency@ method MemberRef never resolves
      -- (observed live as MissingMethodException in the timed loop).
      getFreq = ILdSFld (FieldRefSite rtStopwatch "Frequency" TInt64)
      billion = ILdcI8 1000000000
  return
    ( TInt64
    , [ getTicks, IStLoc tSlot, getFreq, IStLoc fSlot
      , ILdLoc tSlot, ILdLoc fSlot, IDiv, billion, IMul
      , ILdLoc tSlot, ILdLoc fSlot, IRem, billion, IMul, ILdLoc fSlot
      , IDiv, IAdd
      ]
    )

-- Note [Foreign Encode-Double Calls]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'rts/StgPrimFloat.c' (pinned @ghc-9.14.1-release@) defines the two
-- small-Integer float-encoding helpers the Bignum backend calls
-- through @ccall@:
--
-- @
-- __word_encodeDouble (W_ j, I_ e) = ldexp ((StgDouble) j, e)
-- __int_encodeDouble (I_ j, I_ e)  = ldexp ((StgDouble) abs j, e)
--                                    with the sign reapplied
-- @
--
-- (both skip the @ldexp@ when the converted mantissa is zero, which
-- is a no-op because @ldexp(0, e) == 0@ on every conforming libc, and
-- both clamp out-of-'int' exponents through @truncExponent@, which is
-- the identity on 64-bit targets with 32-bit @int@). That shape is
-- exactly a lane conversion followed by @ldexp@: the C cast rounds
-- like the 'word2Double#'\/'int2Double#' lanes ('IConv ConvRUn' \/
-- 'IConv ConvR8', the same instructions those primops emit), and
-- @ldexp@ is 'System.Math.ScaleB' on .NET 10. Admission is
-- exact-shape (see 'isEncodeDoubleCall'): @ccall@, @unsafe@,
-- function, one of the two labels, exactly two payload arguments
-- after trailing erased-state tokens drop, and a single @double@
-- result. Any other conv, safety, payload shape, or result rep stays
-- a loud refusal naming the real entry label.
--
-- Lowering clamps the exponent through 'System.Math.Clamp' to the
-- 32-bit @int@ range 'ScaleB' takes, which reproduces
-- 'truncExponent' exactly on LP64 (all registered .NET targets): in
-- range the value passes through untouched, and out of range both
-- the C helper and this lane feed the same clamped exponent to the
-- same mathematical operation. The zero-mantissa guard is skipped as
-- semantics-preserving (see above), and the absolute value wraps on
-- 'minBound' exactly like the C '@__abs@' two's-complement wrap, so
-- no input diverges.

-- | Exact-shape admission for the '__word_encodeDouble' \/
-- '__int_encodeDouble' foreign family (see Note [Foreign
-- Encode-Double Calls]).
isEncodeDoubleCall :: String -> String -> String -> Bool -> [Ast.AstArg]
  -> [Ast.AstRep] -> Bool
isEncodeDoubleCall conv safety label isFunc args reps =
  conv == "ccall"
    && safety == "unsafe"
    && isFunc
    && (label == "__word_encodeDouble" || label == "__int_encodeDouble")
    && length (stripVoidArgs args) == 2
    && case reps of
      [rep] -> Ast.repSpelling rep == "double"
      _ -> False

-- | Lower an admitted encode-double foreign call (see Note [Foreign
-- Encode-Double Calls]): convert the payload with the same lane the
-- matching primop uses, clamp the exponent to 32 bits, and scale
-- with 'System.Math.ScaleB'. The result rides the bare 'TFloat64'
-- lane.
lowerEncodeDouble :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerEncodeDouble label args = case stripVoidArgs args of
  [jA, eA] -> do
    (jty, jcode) <- lowerArg jA
    j <- either throwL return (coerceTo TInt64 (jty, jcode))
    (ety, ecode) <- lowerArg eA
    e <- either throwL return (coerceTo TInt64 (ety, ecode))
    let convR = if label == "__word_encodeDouble"
          then [IConv ConvRUn]
          else [IConv ConvR8]
        clamp = e ++ [ILdcI8 (fromIntegral (minBound :: Int32))
          , ILdcI8 (fromIntegral (maxBound :: Int32)), ICall clampSite
          , IConv ConvI4]
        scale mant = mant ++ clamp ++ [ICall scaleBSite]
    if label == "__word_encodeDouble"
      then return (TFloat64, scale (j ++ convR))
      else do
        jSlot <- freshSlot TInt64
        sSlot <- freshSlot TInt64
        doneL <- freshLabel "canon$encDblDone"
        -- Absolute value through the sign mask (see Note [Foreign
        -- Encode-Double Calls]): @(j ^ s) - s@ with @s = j >> 63@
        -- wraps on 'minBound' like the C two's-complement '@__abs@'.
        let absJ = j ++ [IDup, IStLoc jSlot, IDup, ILdcI4 63, IShr
              , IDup, IStLoc sSlot, IXor, ILdLoc sSlot, ISub] ++ convR
        return (TFloat64,
          absJ ++ scale [] ++ [ILdLoc jSlot]
            -- 'j' was consumed by the absolute value, so reload the
            -- sign from the slot: negate only for negative inputs.
            ++ [ILdcI8 0, IClt, IBrFalse doneL, INeg, ILabel doneL])
  _ -> throwL ("primop arity mismatch: " ++ label)
  where
    clampSite = CallSite sysMath "Clamp" False [] TInt64
      [TInt64, TInt64, TInt64]
    scaleBSite = CallSite sysMath "ScaleB" False [] TFloat64
      [TFloat64, TInt32]

-- Note [Foreign Atan2 Calls]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @GHC.Internal.Float@ binds the two-argument inverse tangent
-- through the C library (@atan2@ for 'Double#', @atan2f@ for
-- 'Float#'): there is no 'atan2Double#' primop in GHC 9.14, so the
-- MSTG document carries a @ForeignStatic@ with exactly those
-- labels. Admission is exact-shape (see 'isAtan2Call'): @ccall@,
-- @unsafe@, function, two payload arguments after trailing
-- erased-state tokens drop, and the single matching-lane result
-- rep (@double@, or @float@). Lowering is 'System.Math.Atan2'
-- (resp. 'System.MathF.Atan2' on narrowed @float32@ lanes widened
-- back to the carrier), whose IEEE-754 quadrant/sign/zero behavior
-- matches libm exactly; any other conv, safety, label, or shape
-- stays the loud foreign refusal.

-- | Exact-shape admission for the @atan2@\/@atan2f@ foreign family
-- (see Note [Foreign Atan2 Calls]).
isAtan2Call :: String -> String -> String -> Bool -> [Ast.AstArg]
  -> [Ast.AstRep] -> Bool
isAtan2Call conv safety label isFunc args reps =
  conv == "ccall"
    && safety == "unsafe"
    && isFunc
    && length (stripVoidArgs args) == 2
    && case (label, reps) of
      ("atan2", [rep]) -> Ast.repSpelling rep == "double"
      ("atan2f", [rep]) -> Ast.repSpelling rep == "float"
      _ -> False

-- | Lower an admitted @atan2@\/@atan2f@ foreign call (see Note
-- [Foreign Atan2 Calls]) to the matching BCL call.
lowerAtan2Call :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerAtan2Call label args = case stripVoidArgs args of
  [yA, xA] -> do
    (yty, ycode) <- lowerArg yA
    y <- either throwL return (coerceTo TFloat64 (yty, ycode))
    (xty, xcode) <- lowerArg xA
    x <- either throwL return (coerceTo TFloat64 (xty, xcode))
    if label == "atan2"
      then return (TFloat64, y ++ x
        ++ [ICall (CallSite sysMath "Atan2" False [] TFloat64
              [TFloat64, TFloat64])])
      else do
        ySlot <- freshSlot TFloat32
        xSlot <- freshSlot TFloat32
        let siteF = CallSite sysMathF "Atan2" False [] TFloat32
              [TFloat32, TFloat32]
        return (TFloat64, y ++ [IConv ConvR4, IStLoc ySlot]
          ++ x ++ [IConv ConvR4, IStLoc xSlot]
          ++ [ILdLoc ySlot, ILdLoc xSlot, ICall siteF, IConv ConvR8])
  _ -> throwL ("primop arity mismatch: " ++ label)

-- Note [C-Memory Foreign Calls]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The C heap family used by @Foreign.Marshal.Alloc@/@Utils@
-- (@malloc@, @calloc@, @realloc@, @free@, @memcpy@, @memmove@) lowers
-- to 'GhcByteArray'-backed 'GhcAddr' values, reusing the interior
-- address model (see Note [Pointer Arithmetic on Interior
-- Addresses]): a C pointer is @(owning array, byte offset)@, so
-- buffer over-reads stay inside one managed array and can never
-- escape the host GC heap. Admission is exact-shape only: @ccall@,
-- @unsafe@, direct function target, and the exact erased-state
-- payload arity with the exact result reps (@["addr"]@ for pointer
-- results, @[]@ for @free@). Anything else (safe variants, unknown
-- labels such as @mmap@, bogus arities) keeps the residual
-- stub\/refusal path, so refusal stays strict and fail-closed.
--
-- Size policy mirrors the C contract through the managed model:
-- @malloc@/@calloc@ of an unrepresentable size (negative, or past
-- @maxBound :: Int32@) and @realloc@ to one return the null address
-- instead of throwing, so the caller's @eqAddr# NULL@ out-of-memory
-- check fires exactly as it does natively. @free@ is a no-op (the
-- host GC reclaims the array); @memcpy@ of a null address with a
-- positive length throws deterministically instead of faulting, and
-- @memmove@ copies through a fresh temporary so overlapping ranges
-- resolve exactly. Pointer results ride the duplicating solo carrier
-- @V2(addr, addr)@ (see Note [Erased-State Result Carrier]) because
-- the @MkSolo#@ consumer projects @item1@.
isCMemoryCall :: String -> String -> String -> Bool -> [Ast.AstArg]
  -> [Ast.AstRep] -> Bool
isCMemoryCall conv safety label isFunc args reps =
  conv == "ccall" && safety == "unsafe" && isFunc && case label of
    "malloc" -> count == 1 && reps == [addrRep]
    "calloc" -> count == 2 && reps == [addrRep]
    "realloc" -> count == 2 && reps == [addrRep]
    "free" -> count == 1 && reps == []
    "memcpy" -> count == 3 && reps == [addrRep]
    "memmove" -> count == 3 && reps == [addrRep]
    _ -> False
  where
    count = length (stripVoidArgs args)
    addrRep = Ast.AstRep "addr"

-- | Lower an admitted C-memory foreign call (see Note [C-Memory
-- Foreign Calls]).
lowerCMemory :: String -> [Ast.AstArg] -> [Ast.AstRep]
  -> Lower (CilType, [CilInstr])
lowerCMemory label args _ = case (label, stripVoidArgs args) of
  ("free", [pA]) -> do
    (_, pcode) <- lowerArg pA
    return (TVoid, pcode ++ [IPop])
  ("malloc", [nA]) ->
    boundedAddr =<< coerceInt64Arg nA
  ("calloc", [aA, bA]) -> do
    a <- coerceInt64Arg aA
    b <- coerceInt64Arg bA
    aSlot <- freshSlot TInt64
    bSlot <- freshSlot TInt64
    tSlot <- freshSlot TInt64
    nullL <- freshLabel "canon$callocNull"
    doneL <- freshLabel "canon$callocDone"
    return (TObject,
      a ++ [IStLoc aSlot]
        ++ b ++ [IStLoc bSlot]
        ++ [ILdLoc aSlot, ILdcI8 0, IClt, IBrTrue nullL]
        ++ [ILdLoc bSlot, ILdcI8 0, IClt, IBrTrue nullL]
        ++ [ILdLoc aSlot, ILdLoc bSlot, IMul, IStLoc tSlot]
        ++ [ILdLoc tSlot, ILdcI8 0, IClt, IBrTrue nullL]
        ++ boundedBody tSlot nullL doneL)
  ("realloc", [pA, nA]) -> do
    (pty, pcode) <- lowerArg pA
    pObj <- either throwL return (coerceTo TObject (pty, pcode))
    n <- coerceInt64Arg nA
    pSlot <- freshSlot TObject
    nSlot <- freshSlot TInt64
    newSlot <- freshSlot (TClass byteArrayRef)
    availSlot <- freshSlot TInt64
    (setup, tArr, tOff) <- decomposeAddr (TObject, [ILdLoc pSlot])
    nullL <- freshLabel "canon$reallocNull"
    doneL <- freshLabel "canon$reallocDone"
    skipL <- freshLabel "canon$reallocSkip"
    availOkL <- freshLabel "canon$reallocAvailOk"
    keepL <- freshLabel "canon$reallocKeep"
    return (TObject,
      pObj ++ [IStLoc pSlot]
        ++ n ++ [IStLoc nSlot]
        ++ checkBounds nSlot nullL
        ++ [ILdLoc nSlot, IConv ConvI4, ICall byteArrayNew
           , IStLoc newSlot]
        ++ setup
        ++ [ILdLoc tArr, IBrFalse skipL]
        ++ [ ILdLoc tArr, ICall byteArrayGetLen, IConv ConvI8
           , ILdLoc tOff, ISub, IStLoc availSlot ]
        ++ [ ILdLoc availSlot, ILdcI8 0, IClt, IBrFalse availOkL
           , ILdcI8 0, IStLoc availSlot, ILabel availOkL ]
        ++ [ ILdLoc availSlot, ILdLoc nSlot, ICgt, IBrFalse keepL
           , ILdLoc nSlot, IStLoc availSlot, ILabel keepL ]
        ++ [ ILdLoc tArr, ILdLoc tOff
           , ILdLoc newSlot, ILdcI8 0, ILdLoc availSlot
           , ICall byteArrayCopy ]
        ++ [ ILabel skipL
           , ILdLoc newSlot, ILdcI8 0, ICall ghcAddrNew
           , IDup, INewObj valueTuple2Ctor
           , IBr doneL, ILabel nullL ]
        ++ [ILdNull, IDup, INewObj valueTuple2Ctor]
        ++ [ILabel doneL])
  (op, [dA, sA, nA]) | op == "memcpy" || op == "memmove" -> do
    (dty, dcode) <- lowerArg dA
    dObj <- either throwL return (coerceTo TObject (dty, dcode))
    (sty, scode) <- lowerArg sA
    sObj <- either throwL return (coerceTo TObject (sty, scode))
    n <- coerceInt64Arg nA
    dSlot <- freshSlot TObject
    sSlot <- freshSlot TObject
    nSlot <- freshSlot TInt64
    tmpSlot <- freshSlot (TClass byteArrayRef)
    (dsetup, dArr, dOff) <- decomposeAddr (TObject, [ILdLoc dSlot])
    (ssetup, sArr, sOff) <- decomposeAddr (TObject, [ILdLoc sSlot])
    skipL <- freshLabel "canon$cmemSkip"
    doneL <- freshLabel "canon$cmemDone"
    nullL <- freshLabel "canon$cmemNull"
    tmpOkL <- freshLabel "canon$cmemTmpOk"
    let copyDirect =
          [ ILdLoc sArr, ILdLoc sOff
          , ILdLoc dArr, ILdLoc dOff, ILdLoc nSlot
          , ICall byteArrayCopy ]
        -- 'memmove' copies through a fresh temporary so overlapping
        -- ranges resolve exactly (see Note [C-Memory Foreign Calls]).
        copyByTmp =
          [ ILdLoc nSlot, ILdcI8 maxI32, ICgt, IBrFalse tmpOkL ]
            ++ throwExn "memmove: size out of range"
            ++ [ ILabel tmpOkL
               , ILdLoc nSlot, IConv ConvI4, ICall byteArrayNew
               , IStLoc tmpSlot
               , ILdLoc sArr, ILdLoc sOff
               , ILdLoc tmpSlot, ILdcI8 0, ILdLoc nSlot
               , ICall byteArrayCopy
               , ILdLoc tmpSlot, ILdcI8 0
               , ILdLoc dArr, ILdLoc dOff, ILdLoc nSlot
               , ICall byteArrayCopy ]
    return (TObject,
      dObj ++ [IStLoc dSlot]
        ++ sObj ++ [IStLoc sSlot]
        ++ n ++ [IStLoc nSlot]
        ++ [ILdLoc nSlot, ILdcI8 0, ICgt, IBrFalse skipL]
        ++ dsetup ++ ssetup
        ++ [ILdLoc dArr, IBrFalse nullL]
        ++ [ILdLoc sArr, IBrFalse nullL]
        ++ (if op == "memmove" then copyByTmp else copyDirect)
        ++ [ ILabel skipL
           , ILdLoc dSlot, IDup, INewObj valueTuple2Ctor
           , IBr doneL, ILabel nullL ]
        ++ throwExn (label ++ " of null address")
        ++ [ILabel doneL])
  _ -> throwL ("primop arity mismatch: " ++ label)
  where
    coerceInt64Arg a = do
      (ty, code) <- lowerArg a
      either throwL return (coerceTo TInt64 (ty, code))
    -- | Bounds guard for a size resting in the slot: negative or
    -- past-32-bit sizes jump to the null-address path.
    checkBounds nSlot nullL =
      [ILdLoc nSlot, ILdcI8 0, IClt, IBrTrue nullL]
        ++ [ILdLoc nSlot, ILdcI8 maxI32, ICgt, IBrTrue nullL]
    -- | Allocate a bounded 'GhcAddr' for the size resting in the
    -- slot: unrepresentable sizes (negative or past 32 bits) take
    -- the null-address path so the caller's out-of-memory check
    -- fires. The pointer rides the duplicating solo carrier (see
    -- Note [Erased-State Result Carrier]).
    boundedBody nSlot nullL doneL =
      checkBounds nSlot nullL
        ++ [ ILdLoc nSlot, IConv ConvI4, ICall byteArrayNew
           , ILdcI8 0, ICall ghcAddrNew
           , IDup, INewObj valueTuple2Ctor
           , IBr doneL, ILabel nullL ]
        ++ [ILdNull, IDup, INewObj valueTuple2Ctor]
        ++ [ILabel doneL]
    -- | Shared bounded allocator for a raw size snippet.
    boundedAddr sizecode = do
      nSlot <- freshSlot TInt64
      nullL <- freshLabel "canon$cmemNull"
      doneL <- freshLabel "canon$cmemDone"
      return (TObject, sizecode ++ [IStLoc nSlot]
        ++ boundedBody nSlot nullL doneL)
    maxI32 = fromIntegral (maxBound :: Int32)

-- Note [Static PInvoke Foreign Calls]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Generic safe\\/unsafe static @ccall@ (function target) lowers to a
-- deterministic unmanaged-leaf 'CilMethod' carrying a 'CilPInvoke'
-- declaration: the writer emits @MethodDef.PinvokeImpl@ plus sorted
-- @ModuleRef@/@ImplMap@ rows (ECMA-335 II.22.20). The clock,
-- encode-double, atan2 and C-memory families keep priority above;
-- everything else falls to 'lowerForeignStub' (strict refusal).
-- Module derivation is label-driven and total: @<module>:<entry>@
-- splits explicitly, a bare entry symbol names the C library @libc@
-- by default. Flags are @NoMangle|CharSetAnsi|CallConvCdecl@
-- (unsafe leaf) plus @SupportsLastError@ for @safe@ (see
-- 'ClrFfiLowering.lowerFfi' and 'CilDllWriter.pinvokeFlagsCdeclSafe').
-- Admission is exact: @ccall@, @safe@\\/@unsafe@, function target,
-- non-empty NUL-free entry, no varargs marker, marshalable scalar
-- result reps ([]\/64-bit\/32-bit integers, @double@). Arguments must
-- lower to blittable scalar lanes. Dynamic targets, varargs markers
-- and data (non-function) targets refuse fail-closed in every mode.

-- | Split a static foreign label into (module, entry).
pinvokeModuleEntry :: String -> (String, String)
pinvokeModuleEntry label = case break (== ':') label of
  (modName, ':' : entry)
    | not (null modName) && not (null entry) -> (modName, entry)
  _ -> ("libc", label)

-- | Blittable scalar lane admitted at a P/Invoke boundary.
isPinType :: CilType -> Bool
isPinType t = case t of
  TInt32 -> True
  TInt64 -> True
  TFloat32 -> True
  TFloat64 -> True
  TNativeInt -> True
  TUInt8 -> True
  _ -> False

-- | Marshalable scalar result type for a P/Invoke leaf.
pinvokeRetType :: [Ast.AstRep] -> Maybe CilType
pinvokeRetType reps = case reps of
  [] -> Just TVoid
  [rep] -> case Ast.repSpelling rep of
    "int64" -> Just TInt64
    "word64" -> Just TInt64
    "int" -> Just TInt64
    "word" -> Just TInt64
    "int32" -> Just TInt32
    "word32" -> Just TInt32
    "int16" -> Just TInt32
    "word16" -> Just TInt32
    "int8" -> Just TInt32
    "word8" -> Just TInt32
    "char" -> Just TInt32
    "bool" -> Just TInt32
    "double" -> Just TFloat64
    _ -> Nothing
  _ -> Nothing

-- | True when a label carries an explicit varargs marker.
hasVarargMarker :: String -> Bool
hasVarargMarker label = "..." `isInfixOf` label where
  isInfixOf needle hay = any (needle `isPrefixOf`) (tails' hay)
  tails' [] = [[]]
  tails' s@(_ : rest) = s : tails' rest

-- | Exact-shape admission for generic static P/Invoke lowering
-- (see Note [Static PInvoke Foreign Calls]).
isStaticPInvokeCall :: String -> String -> String -> Bool -> [Ast.AstRep] -> Bool
isStaticPInvokeCall conv safety label isFunc reps =
  conv == "ccall"
    && (safety == "unsafe" || safety == "safe")
    && isFunc
    && not (null (snd (pinvokeModuleEntry label)))
    && '\0' `notElem` label
    && not (hasVarargMarker label)
    && case pinvokeRetType reps of
      Just ret -> ret == TVoid || isPinType ret
      Nothing -> False

-- | Lower an admitted static @ccall@ to a call of a registered
-- P/Invoke leaf in the code class (see Note [Static PInvoke Foreign
-- Calls]): arguments coerce to their blittable lanes, the leaf
-- carries no body, and identical declarations dedup by method name.
lowerStaticPInvoke :: String -> String -> [Ast.AstArg] -> [Ast.AstRep]
  -> Lower (CilType, [CilInstr])
lowerStaticPInvoke safety label args reps = do
  env <- askEnv
  lowered <- mapM lowerArg (stripVoidArgs args)
  ret <- case pinvokeRetType reps of
    Just r -> return r
    Nothing -> throwL ("unsupported foreign operation: " ++ label)
  params <- case mapM pinParam lowered of
    Left err -> throwL err
    Right here -> return here
  let (modName, entry) = pinvokeModuleEntry label
      flags | safety == "safe" = 0x0243
            | otherwise = 0x0203
      mname = stubName
        ("PInvoke_" ++ stubRetTag ret ++ "_" ++ safety ++ "_")
        entry (length params)
      leaf = CilMethod mname ret
        (zip ["pin" ++ show i | i <- [1 :: Int ..]] params)
        True True False True [] Nothing [] (Just (CilPInvoke modName entry flags)) False
      site = CallSite (leCode env) mname False [] ret params
  requestPInvoke mname leaf
  coerced <- case mapM (uncurry coerceTo) (zip params lowered) of
    Left err -> throwL err
    Right here -> return here
  return (ret, concat coerced ++ [ICall site])
  where
    pinParam (ty, _)
      | isPinType ty = Right ty
      | otherwise = Left ("unsupported foreign operation: " ++ label
          ++ " (unmarshalable PInvoke argument)")

lowerPrimStub :: String -> [Ast.AstRep] -> [(CilType, [CilInstr])] -> Bool
  -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerPrimStub name reps lowered hadNull bare = do
  env <- askEnv
  let ret = stubRetType reps
      stub = stubName ("PrimStub_" ++ stubRetTag ret ++ "_") name (length lowered)
  if leLenient env
    then do
      requestStub stub ret (replicate (length lowered) TObject)
      boxed <- case mapM boxCanon lowered of
        Left err -> throwL err
        Right parts -> return (concat parts)
      let site = CallSite (leCode env) stub False [] ret
            (replicate (length lowered) TObject)
          call = boxed ++ [ICall site]
      if hadNull
        then do
          paired <- case coerceTo TObject (ret, call) of
            Left err -> throwL err
            Right c -> return c
          return (TObject, [ILdNull] ++ paired ++ [INewObj valueTuple2Ctor])
        else return (ret, call)
    else throwL ("unknown primop: " ++ name
      ++ " (" ++ show (length bare)
      ++ " args: " ++ show (map argBrief bare) ++ ")")

-- | Lower a foreign call or GHC RTS @PrimCall@ to a residual typed
-- stub (@ExtStub_<label>__<nargs>@): state arguments are stripped the
-- same way, the result rides @result_reps@. Strict mode refuses.
lowerForeignStub :: String -> [Ast.AstArg] -> [Ast.AstRep]
  -> Lower (CilType, [CilInstr])
lowerForeignStub label args reps = do
  env <- askEnv
  lowered <- mapM lowerArg (stripVoidArgs args)
  let ret = stubRetType reps
      stub = stubName ("ExtStub_" ++ stubRetTag ret ++ "_") label (length lowered)
  if leLenient env
    then do
      requestStub stub ret (replicate (length lowered) TObject)
      boxed <- case mapM boxCanon lowered of
        Left err -> throwL err
        Right parts -> return (concat parts)
      let site = CallSite (leCode env) stub False [] ret
            (replicate (length lowered) TObject)
      return (ret, boxed ++ [ICall site])
    else throwL ("unsupported foreign operation: " ++ label)

-- | Lower a primop application; the result rides the domain type for
-- arithmetic\/negation and 'TInt64' for comparisons. Single-argument
-- conversions consult 'convTable' first.
lowerPrimOp :: String -> [(CilType, [CilInstr])] -> Either String (CilType, [CilInstr])
lowerPrimOp name args = case args of
  [(ty, code)] | Just (res, seqn) <- Map.lookup name convTable ->
    case coerceTo (convDomain name ty) (ty, code) of
      Left err -> Left err
      Right c -> Right (res, c ++ seqn)
  _ -> case Map.lookup name primTable of
    Nothing -> Left ("unknown primop: " ++ name)
    Just (dom, shape) -> case shape of
      PNeg -> case args of
        [(ty, code)] -> do
          c <- coerceTo dom (ty, code)
          Right (dom, c ++ [INeg])
        _ -> Left ("primop arity mismatch: " ++ name)
      PNegOvf instr -> case args of
        [(ty, code)] -> do
          c <- coerceTo dom (ty, code)
          Right (dom, [ILdcI8 0] ++ c ++ [instr])
        _ -> Left ("primop arity mismatch: " ++ name)
      PNot -> case args of
        [(ty, code)] -> do
          c <- coerceTo dom (ty, code)
          Right (dom, c ++ [INot])
        _ -> Left ("primop arity mismatch: " ++ name)
      -- Shift counts are 'Int#': coerce to 'TInt32' (the CIL
      -- @shl@/@shr@ operand width), never to the value lane.
      PShift instr -> case args of
        [(ty1, code1), (ty2, code2)] -> do
          c1 <- coerceTo dom (ty1, code1)
          c2 <- coerceTo TInt32 (ty2, code2)
          Right (dom, c1 ++ c2 ++ [instr])
        _ -> Left ("primop arity mismatch: " ++ name)
      PMadd -> case args of
        [(ty1, code1), (ty2, code2), (ty3, code3)] -> do
          c1 <- coerceTo dom (ty1, code1)
          c2 <- coerceTo dom (ty2, code2)
          c3 <- coerceTo dom (ty3, code3)
          Right (dom, c1 ++ c2 ++ [IMul] ++ c3 ++ [IAdd])
        _ -> Left ("primop arity mismatch: " ++ name)
      _ -> case args of
        [(ty1, code1), (ty2, code2)] -> do
          c1 <- coerceTo dom (ty1, code1)
          c2 <- coerceTo dom (ty2, code2)
          case shape of
            PArith instr -> Right (dom, c1 ++ c2 ++ [instr])
            PArithOvf instr -> Right (dom, c1 ++ c2 ++ [instr])
            PCmpEq -> Right (TInt64, c1 ++ c2 ++ [ICeq, IConv ConvI8])
            PCmpNe -> Right (TInt64, c1 ++ c2 ++ [ICeq, ILdcI4 0, ICeq, IConv ConvI8])
            PCmpLt -> Right (TInt64, c1 ++ c2 ++ [IClt, IConv ConvI8])
            PCmpLe -> Right (TInt64, c1 ++ c2 ++ [ICgt, ILdcI4 0, ICeq, IConv ConvI8])
            PCmpGt -> Right (TInt64, c1 ++ c2 ++ [ICgt, IConv ConvI8])
            PCmpGe -> Right (TInt64, c1 ++ c2 ++ [IClt, ILdcI4 0, ICeq, IConv ConvI8])
            PCmpLtU -> Right (TInt64, c1 ++ c2 ++ [ICltUn, IConv ConvI8])
            PCmpLeU -> Right (TInt64, c1 ++ c2 ++ [ICgtUn, ILdcI4 0, ICeq, IConv ConvI8])
            PCmpGtU -> Right (TInt64, c1 ++ c2 ++ [ICgtUn, IConv ConvI8])
            PCmpGeU -> Right (TInt64, c1 ++ c2 ++ [ICltUn, ILdcI4 0, ICeq, IConv ConvI8])
            PDivU -> Right (dom, c1 ++ c2 ++ [IDivUn])
            PRemU -> Right (dom, c1 ++ c2 ++ [IRemUn])
        _ -> Left ("primop arity mismatch: " ++ name)
  where
    -- | Conversion inputs coerce to the widest type first (64-bit
    -- integers, 64-bit floats), so narrowing inputs widen before the
    -- truncating conversion sequence runs.
    --
    -- A boxed input (notably a lambda-lifted free variable, which
    -- rides lifted-method parameters as @object@ after 'boxCanon'
    -- widening) must unbox to the conversion's scalar source lane,
    -- never pass through as 'TObject': the old catch-all returned
    -- 'TObject', so the conversion sequence -- and its consumer --
    -- received a live object reference where a scalar was claimed
    -- (observed live on @tier1/tail-sum@: the loop seed reached
    -- @xor64#@ boxed, and full-trust execution xored the reference
    -- bits instead of failing). See 'convBoxedSource'.
    convDomain :: String -> CilType -> CilType
    convDomain _ (TClass _) = TObject
    convDomain _ have | isValueType have = have
    convDomain prim _ = convBoxedSource prim

-- | Coerce lowered value code to a wanted CIL type: identity,
-- @int32@ widening, and boxing to 'TObject'. Reference payloads
-- already ride compatibly, and a 'TObject' value coerces to a
-- 'TClass' target through an explicit @castclass@ (the producer
-- guarantees the runtime type, so the check always succeeds).
-- Anything else is refused.
coerceTo :: CilType -> (CilType, [CilInstr]) -> Either String [CilInstr]
coerceTo want (have, code)
  | want == have = Right code
  | otherwise = case (have, want) of
      (TVoid, _) -> Right (code ++ defaultFor want)
      (TInt32, TInt64) -> Right (code ++ [IConv ConvI8])
      (TInt64, TInt32) -> Right (code ++ [IConv ConvI4])
      (TInt32, TFloat64) -> Right (code ++ [IConv ConvR8])
      (TInt64, TFloat64) -> Right (code ++ [IConv ConvR8])
      (TClass _, TObject) -> Right code
      -- 'StreamWriter' derives 'TextWriter' (framework hierarchy), so
      -- a file handle upcasts to the console-handle lane with no code.
      (TClass from, TClass to)
        | from == rtStreamWriter && to == rtTextWriter -> Right code
      (TString, TObject) -> Right code
      (haveTy, TObject) | isValueType haveTy -> Right (code ++ [IBox haveTy])
      (TValueType ref, TObject)
        | Just _ <- vtDescOfType (TValueType ref) ->
            Right (code ++ [IBox (TValueType ref)])
      (TObject, TValueType ref)
        | Just _ <- vtDescOfType (TValueType ref) ->
            Right (code ++ [IUnboxAny (TValueType ref)])
      -- A conversion primop applied to a value-tuple struct projects
      -- its payload lane (always the second lane, mirroring the
      -- 'ValueTuple2' arms below): statically known lane types make
      -- the projection exact.
      (TValueType ref, TInt64)
        | Just desc <- vtDescOfType (TValueType ref)
        , Just suffix <- vtNarrow (vtLane2 desc) TInt64 ->
            Right (code ++ [ILdFld (vtItem2 desc)] ++ suffix)
      (TValueType ref, TInt32)
        | Just desc <- vtDescOfType (TValueType ref)
        , Just suffix <- vtNarrow (vtLane2 desc) TInt32 ->
            Right (code ++ [ILdFld (vtItem2 desc)] ++ suffix)
      (TValueType ref, TFloat64)
        | Just desc <- vtDescOfType (TValueType ref)
        , Just suffix <- vtNarrow (vtLane2 desc) TFloat64 ->
            Right (code ++ [ILdFld (vtItem2 desc)] ++ suffix)
      (TObject, TClass _) -> Right (code ++ [ICastClass want])
      -- Canonical-boxed objects (Pap payloads, spill lanes, Apply
      -- results) unbox back to scalar lanes; producers only place
      -- canonically boxed values on these paths.
      (TObject, TInt64) -> Right (code ++ [IUnboxAny TInt64])
      (TObject, TInt32) -> Right (code ++ [IUnboxAny TInt64, IConv ConvI4])
      (TObject, TFloat64) -> Right (code ++ [IUnboxAny TFloat64])
      (TClass vt, TInt64) | vt == valueTuple2Ref ->
        Right (code ++ [ILdFld valueTuple2Item2, IUnboxAny TInt64])
      (TClass vt, TInt32) | vt == valueTuple2Ref ->
        Right (code ++ [ILdFld valueTuple2Item2, IUnboxAny TInt64, IConv ConvI4])
      (TClass vt, TFloat64) | vt == valueTuple2Ref ->
        Right (code ++ [ILdFld valueTuple2Item2, IUnboxAny TFloat64])
      -- No general @TClass -> scalar@ arm (see Note [Join
      -- continuations as parameters]): a reference-typed value is
      -- never an unboxed scalar, so unboxing it as one can only die
      -- at runtime with 'InvalidCastException'. Reference payloads
      -- that are genuinely integers arrive boxed as 'TObject' (or
      -- through the nested-tuple lane above); anything else refuses
      -- here instead of crashing the target.
      _ -> Left ("representation mismatch in coercion: have "
        ++ show have ++ ", want " ++ show want)

-- ------------------------------------------------------------ planning

-- | Lowering plan for one top-level binding.
data BindingPlan = BindingPlan
  { bpBind :: Ast.AstBind
  , bpName :: String
  , bpParams :: [(String, CilType)]
  , bpRet :: CilType
  , bpWorker :: String
  , bpDepth :: Bool
  , bpDirect :: Bool
  , bpEmit :: String
  , bpEmitWorker :: String
  , bpCont :: Set.Set String
  } deriving (Show)

-- | Callee entry: wrapper name (always callable, never depth-guarded),
-- worker name (the method holding a depth-guarded body; equal to the
-- wrapper for unguarded bindings), signature, and depth discipline.
-- Calls from a depth-having method to a depth-set callee target the
-- worker with the threaded depth token; calls from depth-less
-- methods target the wrapper, which forwards @depth 0@. 'calHome'
-- names
-- the declaring module's code class: in single-document lowering it
-- is the document's own class, while joint boot lowering resolves
-- cross-module calls to the target's home class in the same assembly.
data Callee = Callee
  { calHome :: CilTypeRef
  , calWorker :: String
  , calWrapper :: String
  , calParams :: [CilType]
  , calRet :: CilType
  , calDepth :: Bool
  }

-- | Collect every top-level binding; refuse an empty document.
collectBinds :: Ast.AstDoc -> Either String [Ast.AstBind]
collectBinds doc =
  let binds = concatMap fromItem (Ast.astItems doc)
  in if null binds then Left "empty bindings: no top-level bindings" else Right binds
  where
    fromItem :: Ast.AstItem -> [Ast.AstBind]
    fromItem (Ast.AstBindGroup _ groupBinds) = groupBinds
    fromItem (Ast.AstString binder bytes) =
      [Ast.AstBind binder (stringRhs bytes)]

-- | Static byte-string item as a nullary closure returning the string
-- literal. Real GHC documents carry @Addr#@ blobs (the @$trModule@
-- unit and module names) as 'Ast.AstString' items, and constructor
-- payloads (@TrNameS@) as well as value-position references resolve
-- through the binding. The binder's @addr@ representation rides
-- 'TObject'; the body is the static rodata table of
-- Note [Static UTF-8/CString Rodata].
stringRhs :: String -> Ast.AstRhs
stringRhs bytes = Ast.AstClosure "reentrant" "current" [] []
  (Ast.AstLit (Ast.StringLiteral bytes)) Nothing Nothing

-- | Bindings of a document, tolerating binding-free modules such as
-- @GHC.Internal.Prim@ (primops need no definitions): they join the
-- joint corpus with empty tables instead of refusing the assembly.
collectBindsAllowEmpty :: Ast.AstDoc -> [Ast.AstBind]
collectBindsAllowEmpty d = case collectBinds d of
  Right binds -> binds
  Left _ -> []

-- | Plan every binding (signature, recursion tier, worker name),
-- sorted by name for deterministic emission. Emitted method names are
-- sanitized CIL identifiers; sanitization collisions are resolved with
-- deterministic numeric suffixes.
planBindings :: [Ast.AstBind] -> Either String [BindingPlan]
planBindings binds = do
  let ordered = sortOn planName binds
  plans <- mapM planBinding ordered
  -- Promote tail-cycle helpers (see Note [Tail cycles and depth
  -- threading]) before names are assigned, so worker\/wrapper splits
  -- and disambiguation see the final depth discipline.
  let plansD = map (flipDepth (tailDepthSet plans)) plans
      plansC = applyContMarks plansD
  checkDistinct "name collision: " (map planKey plansC)
  checkDistinct "name collision: " (concatMap workerNames plansC)
  mapM_ checkParams plansC
  let emitted = disambiguate (concatMap emitNames plansC)
  return (assignEmitted plansC emitted)
  where
    planName :: Ast.AstBind -> String
    planName (Ast.AstBind binder _) = identKey (Ast.binderIdent binder)
    workerNames :: BindingPlan -> [String]
    workerNames plan
      | bpDepth plan =
          [ planKey plan ++ if bpDirect plan then "$clrDirect" else "$fiber"
          , planKey plan
          ]
      | otherwise = [planKey plan]
    emitNames :: BindingPlan -> [String]
    emitNames plan
      | bpDepth plan = [sanitizeName (bpName plan), sanitizeName (bpWorker plan)]
      | otherwise = [sanitizeName (bpName plan)]
    checkParams :: BindingPlan -> Either String ()
    checkParams plan = checkDistinct
      ("duplicate parameter in " ++ bpName plan ++ ": ") (map fst (bpParams plan))

-- | Resolve sanitization collisions deterministically: the first
-- occurrence keeps its name, later ones take @_2@, @_3@, ... suffixes
-- in plan order.
disambiguate :: [String] -> [String]
disambiguate = go Map.empty
  where
    go :: Map.Map String Int -> [String] -> [String]
    go _ [] = []
    go seen (name : rest) = case Map.lookup name seen of
      Nothing -> name : go (Map.insert name 1 seen) rest
      Just n -> (name ++ "_" ++ show (n + 1))
        : go (Map.insert name (n + 1) seen) rest

-- | Attach the disambiguated emitted names to each plan, in the same
-- order 'planBindings' listed them.
assignEmitted :: [BindingPlan] -> [String] -> [BindingPlan]
assignEmitted [] [] = []
assignEmitted (plan : plans) names =
  let (emit, emitWorker, rest) = case (bpDepth plan, names) of
        (True, a : b : more) -> (a, b, more)
        (False, a : more) -> (a, a, more)
        _ -> ("_", "_", names)
  in plan { bpEmit = emit, bpEmitWorker = emitWorker }
    : assignEmitted plans rest
assignEmitted _ _ = []

-- | Refuse duplicated names with a message carrying the offender.
checkDistinct :: String -> [String] -> Either String ()
checkDistinct prefix names = go (sortOn id names)
  where
    go :: [String] -> Either String ()
    go [] = Right ()
    go [_] = Right ()
    go (a : rest@(b : _))
      | a == b = Left (prefix ++ a)
      | otherwise = go rest

-- | Plan one binding: signature from binder\/closure reps, recursion
-- tier from the body scan.
planBinding :: Ast.AstBind -> Either String BindingPlan
planBinding bind@(Ast.AstBind binder rhs) = do
  let name = bindName binder
  when (null name) (Left "empty binding name")
  case rhs of
    Ast.AstClosure _ _ _ args body typeReps _ -> do
      params <- mapM paramType args
      ret <- case typeReps of
        Just [rep] -> repType rep
        -- Two-rep results ride their value-type carrier on hot
        -- leaf/direct paths (see Note [Value-tuple structs]); every
        -- other multi-rep result rides the nested carrier as before.
        Just reps@(_ : _) -> case vtPairType reps of
          Just desc -> Right (vtType desc)
          Nothing -> Right TObject
        _ -> binderType binder
      let key = identKey (Ast.binderIdent binder)
          ptypes = Map.fromList (zip (map identKey (map Ast.binderIdent args)) (map snd params))
          tails = tailSelfCalls ptypes key body
          hasSelf = hasSelfApp key body
          depth = hasSelf
          direct = depth && not (null tails) && and tails
          worker
            | not depth = name
            | direct = name ++ "$clrDirect"
            | otherwise = name ++ "$fiber"
      Right (BindingPlan bind name params ret worker depth direct "" "" Set.empty)
    Ast.AstConRhs _ _ _ _ ->
      Right (BindingPlan bind name [] TObject name False False "" "" Set.empty)

-- | Parameter name and type from a closure argument binder (a
-- binder with zero or many reps is refused\/defaulted, see
-- 'binderType'). The key is 'identKey' (unit, module, and name plus
-- ordinal), matching 'varRef', 'scalarArg', and the 'ptypes' map in
-- 'planBinding': a bare 'bindName' would never resolve a parameter
-- use, and would conflate same-named bindings from different modules.
paramType :: Ast.AstBinder -> Either String (String, CilType)
paramType binder = do
  ty <- binderType binder
  return (identKey (Ast.binderIdent binder), ty)

-- Note [Join continuations as parameters]
--
-- GHC worker-transforms recursive loops and lambda-lifts the workers:
-- a nullary join continuation (a @jumped-to@ closure returning an
-- unboxed value) captured by a lifted worker becomes an @Int#@
-- parameter of the lifted binding, and call sites pass the
-- continuation explicitly. The CIL backend materializes a join used
-- as a value as a 'Pap' object ('papForLocal'), while the callee
-- declares an unboxed parameter for it: the caller then coerces the
-- 'Pap' with @unbox.any Int64@ (the unsound @TClass -> scalar@
-- 'coerceTo' arms) and the worker body loads the parameter as an
-- integer instead of jumping. At runtime the unbox dies with
-- 'InvalidCastException' (@Int64@ vs @GhcClr.Rts.Pap@); observed on
-- tier2 @primes@ 'main_$s$wgo$fiber', whose isPrime loop captures
-- the two trial-division continuations as @Int64@ parameters, builds
-- a 'Pap' for each at the call site, and unboxes them into the call.
--
-- The repair re-types, per top-level binding, parameters that only
-- ever receive join continuations to 'TObject' (see
-- 'contParamMarks'): call sites pass the 'Pap' unchanged, and
-- nullary applications of such a parameter in the body dispatch
-- through 'PapApply0' instead of loading an integer (see the
-- continuation branch in 'lowerExpr'). The analysis is purely
-- structural -- use positions plus call-site arguments -- with no
-- benchmark-, symbol-, or name-specific logic. Genuinely ambiguous
-- shapes keep the scalar type and fail closed at compile time: the
-- unsound coercion arms are removed and 'emitApply' refuses scalar
-- function values, mirroring the pre-existing 'lowerHigherOrder'
-- guard. Join continuations captured by lifted locals keep the
-- existing 'TObject' capture convention; a continuation passed
-- through a lifted local into an unboxed slot refuses loudly instead
-- of crashing.
--
-- | Parameter use positions within one binding body, for the
-- continuation analysis (see Note [Join continuations as
-- parameters]). A use is either a nullary application in a value
-- (non-scrutinee) position at the unit's own level, which is
-- compatible with a join jump, or anything else (a value use, a
-- scrutinee, an applied use, a nested-closure occurrence, or a
-- rebinding), which vetoes the continuation reading.
data ParamUse = ParamUse
  { puNullary :: Bool
  , puOther :: Bool
  } deriving (Eq, Show)

-- | Scan result for one unit (a top-level binding body or a lifted
-- local body): per-parameter use positions, call sites, and nullary
-- join binders bound in the unit (with binding counts, so shadowing
-- vetoes the join reading).
data UnitScan = UnitScan
  { usUses :: Map.Map String ParamUse
  , usCalls :: [(String, [Ast.AstArg])]
  , usJoins :: Map.Map String Int
  } deriving (Show)

-- | Whether a nested right-hand side lowers as its own method (and
-- therefore as a separate analysis unit): mirrors the lifting
-- decision in 'collectLocalFuns' -- declared parameters, or a
-- zero-argument join point.
isLiftedRhs :: Ast.AstRhs -> Bool
isLiftedRhs (Ast.AstClosure update _ _ args _ _ _) =
  not (null args) || update == "jumped-to"
isLiftedRhs _ = False

-- | Scan one unit body. @tracked@ holds the unit's own parameter
-- keys; other units' bodies are scanned with an empty set (their
-- calls and join binders still count, but no parameter is tracked).
-- @selfKey@/@paramOrder@ identify the unit's own binding and
-- parameter order, so a self-call passing its own parameter through
-- stays neutral instead of vetoing (see Note [Join continuations as
-- parameters]).
scanUnit :: Set.Set String -> String -> [String] -> Ast.AstExpr
  -> UnitScan
scanUnit tracked selfKey paramOrder body = go False body emptyScan
  where
    emptyScan = UnitScan Map.empty [] Map.empty
    markNullary key s = s
      { usUses = Map.alter bump key (usUses s) }
      where
        bump Nothing = Just (ParamUse True False)
        bump (Just u) = Just (u { puNullary = True })
    markOther key s = s
      { usUses = Map.alter bump key (usUses s) }
      where
        bump Nothing = Just (ParamUse False True)
        bump (Just u) = Just (u { puOther = True })
    isTracked key = Set.member key tracked
    -- Total: one explicit strict recursion replacing every former
    -- 'Data.List.foldl'' site in this scan (INV-QUAL-004): complete
    -- '[]' \/ '(:)' patterns with a 'seq'-forced accumulator.
    foldScanStrict :: (UnitScan -> a -> UnitScan) -> UnitScan -> [a]
      -> UnitScan
    foldScanStrict _ s [] = s
    foldScanStrict f s (x : rest) =
      let s' = f s x in s' `seq` foldScanStrict f s' rest
    -- go scrutinee expr scan
    go :: Bool -> Ast.AstExpr -> UnitScan -> UnitScan
    go _ (Ast.AstLit _) s = s
    go _ (Ast.AstCon _ args _) s = foldArgs args s
    go _ (Ast.AstOp _ args _ _) s = foldArgs args s
    go scrut (Ast.AstApp f args) s =
      let fkey = identKey f
          sCall = s { usCalls = (fkey, args) : usCalls s }
          sFun
            | not (isTracked fkey) = sCall
            | scrut = markOther fkey sCall
            | null args = markNullary fkey sCall
            | otherwise = markOther fkey sCall
      in foldCallArgs fkey args sFun
    go scrut (Ast.AstCase scrutE binder _ alts) s =
      let sScrut = go True scrutE s
          sBind = shadowBinder binder sScrut
      in foldScanStrict (goAlt scrut) sBind alts
    go scrut (Ast.AstTick _ e) s = go scrut e s
    go scrut (Ast.AstLet _ binds body') s =
      goLets scrut binds body' s
    go scrut (Ast.AstLetNoEscape _ binds body') s =
      goLets scrut binds body' s
    -- Arguments of the unit's own call are neutral when they pass
    -- the identically-positioned parameter through; every other
    -- tracked argument occurrence is a value use.
    foldCallArgs fkey args s
      | fkey == selfKey =
          foldScanStrict selfArg s (zip [0 :: Int ..] args)
      | otherwise = foldArgs args s
      where
        selfArg s' (i, Ast.AstVar v)
          -- Total (See Note [Total List Indexing]): the identically-
          -- positioned parameter passes through neutrally; anything
          -- else (including out-of-range positions) falls through.
          | indexList paramOrder i == Just (identKey v) = s'
          | isTracked (identKey v) = markOther (identKey v) s'
          | otherwise = s'
        selfArg s' _ = s'
    goAlt :: Bool -> UnitScan -> Ast.AstAlt -> UnitScan
    goAlt scrut s (Ast.AstAlt _ binders e) =
      go scrut e (foldScanStrict (flip shadowBinder) s binders)
    goLets :: Bool -> [Ast.AstBind] -> Ast.AstExpr -> UnitScan
      -> UnitScan
    goLets scrut binds body' s =
      let sBinds = foldScanStrict shadowBind s binds
      in go scrut body' (foldScanStrict (goRhs scrut) sBinds binds)
    -- Right-hand sides: lifted closures lower (and analyze) as their
    -- own units, so occurrences inside them veto the outer reading;
    -- every other shape lowers inline and shares the outer scope.
    goRhs :: Bool -> UnitScan -> Ast.AstBind -> UnitScan
    goRhs scrut s (Ast.AstBind binder rhs) =
      let s' = noteJoin binder rhs s
      in case rhs of
        Ast.AstClosure _ _ _ _ cbody _ _
          | isLiftedRhs rhs -> vetoNested cbody s'
          | otherwise -> go scrut cbody s'
        Ast.AstConRhs _ _ cargs _ -> foldArgs cargs s'
    -- Occurrences inside a nested lifted body cannot observe the
    -- outer continuation convention: veto every tracked key the
    -- nested body mentions (calls inside it still count, since they
    -- evaluate with whatever the outer parameter holds).
    vetoNested :: Ast.AstExpr -> UnitScan -> UnitScan
    vetoNested e s = veto True e s
      where
        veto _ (Ast.AstApp f args) s' =
          foldArgs args (vetoFun f s')
        veto _ (Ast.AstCase scrutE _ _ alts) s' =
          foldScanStrict vetoAlt (veto True scrutE s') alts
        veto _ (Ast.AstTick _ e') s' = veto True e' s'
        veto _ (Ast.AstLet _ binds body') s' =
          veto True body' (foldScanStrict vetoBind s' binds)
        veto _ (Ast.AstLetNoEscape _ binds body') s' =
          veto True body' (foldScanStrict vetoBind s' binds)
        veto _ _ s' = s'
        vetoFun f s'
          | isTracked (identKey f) = markOther (identKey f) s'
          | otherwise = s'
        vetoAlt s' (Ast.AstAlt _ _ e') = veto True e' s'
        vetoBind s' (Ast.AstBind _ rhs) = case rhs of
          Ast.AstClosure _ _ _ _ cbody _ _ -> veto True cbody s'
          _ -> s'
    noteJoin :: Ast.AstBinder -> Ast.AstRhs -> UnitScan -> UnitScan
    noteJoin binder rhs s = case rhs of
      Ast.AstClosure update _ _ cargs _ _ _
        | null cargs && update == "jumped-to" ->
            let key = identKey (Ast.binderIdent binder)
            in s { usJoins = Map.insertWith (+) key 1 (usJoins s) }
      _ -> s
    shadowBinder :: Ast.AstBinder -> UnitScan -> UnitScan
    shadowBinder binder s =
      let key = identKey (Ast.binderIdent binder)
      in if isTracked key then markOther key s else s
    shadowBind :: UnitScan -> Ast.AstBind -> UnitScan
    shadowBind s (Ast.AstBind binder _) = shadowBinder binder s
    foldArgs :: [Ast.AstArg] -> UnitScan -> UnitScan
    foldArgs args s = foldScanStrict arg s args
      where
        arg s' (Ast.AstVar v) =
          let key = identKey v
          in if isTracked key then markOther key s' else s'
        arg s' (Ast.AstLitArg _) = s'

-- | Decide, per top-level plan, which value-typed parameters must
-- ride 'TObject' because they only ever receive join continuations
-- (see Note [Join continuations as parameters]). The first argument
-- describes every top-level binding (plan key, parameter types,
-- body); the second describes every lifted-local body with its
-- enclosing top-level key. The marking is monotone, so iterating to
-- stability terminates; a self-call passing its own parameter
-- through is neutral, which grounds the common directly
-- self-recursive shape without guessing.
contParamMarks :: [(String, [(String, CilType)], Ast.AstExpr)]
  -> [(String, String, Ast.AstExpr)]
  -> Map.Map String (Set.Set String)
contParamMarks tops locals = fixpoint Map.empty
  where
    topParams :: Map.Map String [(String, CilType)]
    topParams = Map.fromList [(k, ps) | (k, ps, _) <- tops]
    positions :: String -> Map.Map String Int
    positions k = Map.fromList
      (zip (map fst (Map.findWithDefault [] k topParams)) [0 :: Int ..])
    scanned :: [(String, String, UnitScan)]
    scanned =
      [(k, k, scanUnit (Set.fromList (map fst ps)) k (map fst ps) b)
      | (k, ps, b) <- tops] ++
      [(lk, t, scanUnit Set.empty lk [] b) | (lk, t, b) <- locals]
    scanOf :: Map.Map String UnitScan
    scanOf = Map.fromList [(c, s) | (c, _, s) <- scanned]
    topOf :: Map.Map String String
    topOf = Map.fromList [(c, t) | (c, t, _) <- scanned]
    joinsOf :: Map.Map String (Map.Map String Int)
    joinsOf = Map.fromListWith (Map.unionWith (+))
      [(c, usJoins s) | (c, _, s) <- scanned]
    candidates :: String -> [String]
    candidates k = case Map.lookup k topParams of
      Just ps -> [p | (p, ty) <- ps, isValueType ty]
      Nothing -> []
    fixpoint :: Map.Map String (Set.Set String)
      -> Map.Map String (Set.Set String)
    fixpoint marks =
      let marks' = Map.fromList
            [(k, Set.fromList [p | p <- candidates k, keep k p marks])
            | (k, _, _) <- tops]
      in if marks' == marks then marks else fixpoint marks'
    keep :: String -> String -> Map.Map String (Set.Set String) -> Bool
    keep k p marks = case Map.lookup k scanOf of
      Nothing -> False
      Just u -> case Map.lookup p (usUses u) of
        Just (ParamUse True False) -> sitesOk k p marks
        _ -> False
    sitesOk :: String -> String -> Map.Map String (Set.Set String) -> Bool
    sitesOk k p marks =
      all (siteOk k p marks) allSites
      where
        allSites = [(c, f, args)
          | (c, s) <- Map.toList scanOf, (f, args) <- usCalls s]
    siteOk :: String -> String -> Map.Map String (Set.Set String)
      -> (String, String, [Ast.AstArg]) -> Bool
    siteOk k p marks (caller, f, args)
      | f /= k = True
      -- Total (See Note [Total List Indexing]): an out-of-range
      -- position carries no argument, so the site stays neutral.
      | otherwise = case indexList args idx of
          Just (Ast.AstLitArg _) -> False
          Just (Ast.AstVar v) ->
            let vkey = identKey v
            in selfPassthrough vkey || joinArg vkey || markedArg vkey
          Nothing -> True
      where
        idx = Map.findWithDefault (-1) p (positions k)
        -- A self-call passing its own parameter through preserves
        -- whatever flows in, so it neither grounds nor vetoes.
        selfPassthrough vkey = caller == k && vkey == p
        joinArg vkey = case Map.lookup caller joinsOf of
          Just jm -> Map.findWithDefault 0 vkey jm == 1
          Nothing -> False
        markedArg vkey = case Map.lookup caller topOf of
          Just t -> Set.member vkey
            (Map.findWithDefault Set.empty t marks)
          Nothing -> False

-- | Rewrite top-level plans with the continuation analysis: re-type
-- marked parameters to 'TObject' and record them in 'bpCont'.
applyContMarks :: [BindingPlan] -> [BindingPlan]
applyContMarks plans = map rewrite plans
  where
    describe plan = case bpBind plan of
      Ast.AstBind _ (Ast.AstClosure _ _ _ _ cbody _ _) ->
        Just (planKey plan, bpParams plan, cbody)
      _ -> Nothing
    tops = [t | Just t <- map describe plans]
    localBody plan lf = case lfBind lf of
      Ast.AstBind _ (Ast.AstClosure _ _ _ _ cbody _ _) ->
        [(lfKey lf, planKey plan, cbody)]
      _ -> []
    locals = concat
      [localBody plan lf
      | plan <- plans
      , lf <- collectLocalFuns (planKey plan) (bpBind plan)]
    marks = contParamMarks tops locals
    rewrite plan = case Map.lookup (planKey plan) marks of
      Just cs | not (Set.null cs) ->
        plan { bpParams = retype (bpParams plan) cs, bpCont = cs }
      _ -> plan { bpCont = Set.empty }
    retype params cs =
      [(n, if Set.member n cs then TObject else t) | (n, t) <- params]

-- | Build the callee table every call site resolves against, with
-- each entry's home code class: the map must cover every plan key
-- (a missing home is an internal error, never a silent same-class
-- call).
buildCallees :: Map.Map String CilTypeRef -> [BindingPlan]
  -> Either String (Map.Map String Callee)
buildCallees homeOf plans = do
  pairs <- mapM entry plans
  let table = Map.fromList pairs
  when (Map.size table /= length pairs) (Left "name collision: duplicate binding")
  return table
  where
    entry :: BindingPlan -> Either String (String, Callee)
    entry plan = case bpBind plan of
      Ast.AstBind binder _ -> do
        let key = identKey (Ast.binderIdent binder)
        home <- case Map.lookup key homeOf of
          Just h -> Right h
          Nothing -> Left ("internal: no home class for " ++ key)
        Right
          ( key
          , Callee home (bpEmitWorker plan) (bpEmit plan)
              (map snd (bpParams plan)) (bpRet plan) (bpDepth plan)
          )

-- --------------------------------------------- recursion scanning

-- | Tail-position self-calls: one flag per call site, True when every
-- argument is scalar ('TInt64'\/'TFloat64' or a scalar literal).
tailSelfCalls :: Map.Map String CilType -> String -> Ast.AstExpr -> [Bool]
tailSelfCalls ptypes self = go True
  where
    go :: Bool -> Ast.AstExpr -> [Bool]
    go _ (Ast.AstLit _) = []
    go _ (Ast.AstCon _ _ _) = []
    go _ (Ast.AstOp _ _ _ _) = []
    go isTail (Ast.AstApp fun args)
      | isTail && identKey fun == self = [all (scalarArg ptypes) args]
      | otherwise = []
    go isTail (Ast.AstCase scrut _ _ alts) =
      go False scrut ++ concatMap (\(Ast.AstAlt _ _ e) -> go isTail e) alts
    go isTail (Ast.AstLet _ binds body) =
      concatMap fromBind binds ++ go isTail body
    go isTail (Ast.AstLetNoEscape _ binds body) =
      concatMap fromBind binds ++ go isTail body
    go isTail (Ast.AstTick _ e) = go isTail e
    fromBind :: Ast.AstBind -> [Bool]
    fromBind (Ast.AstBind _ rhs) = case rhs of
      Ast.AstClosure _ _ _ _ cbody _ _ -> go False cbody
      Ast.AstConRhs _ _ _ _ -> []

-- | True when the expression applies the named binding anywhere.
hasSelfApp :: String -> Ast.AstExpr -> Bool
hasSelfApp self = go
  where
    go :: Ast.AstExpr -> Bool
    go (Ast.AstLit _) = False
    go (Ast.AstCon _ _ _) = False
    go (Ast.AstOp _ _ _ _) = False
    go (Ast.AstApp fun _) = identKey fun == self
    go (Ast.AstCase scrut _ _ alts) =
      go scrut || any (\(Ast.AstAlt _ _ e) -> go e) alts
    go (Ast.AstLet _ binds body) = any (goBind . unBind) binds || go body
    go (Ast.AstLetNoEscape _ binds body) = any (goBind . unBind) binds || go body
    go (Ast.AstTick _ e) = go e
    unBind :: Ast.AstBind -> Ast.AstRhs
    unBind (Ast.AstBind _ rhs) = rhs
    goBind :: Ast.AstRhs -> Bool
    goBind (Ast.AstClosure _ _ _ _ cbody _ _) = go cbody
    goBind (Ast.AstConRhs _ _ _ _) = False

-- | True for scalar call arguments: scalar literals, or variables
-- whose parameter type is 'TInt64'\/'TFloat64'.
scalarArg :: Map.Map String CilType -> Ast.AstArg -> Bool
scalarArg ptypes arg = case arg of
  Ast.AstLitArg lit -> case lit of
    Ast.NumberLiteral _ _ -> True
    Ast.CharLiteral _ -> True
    Ast.FloatBits _ -> True
    Ast.DoubleBits _ -> True
    _ -> False
  Ast.AstVar v -> case Map.lookup (identKey v) ptypes of
    Just ty -> isScalarType ty
    Nothing -> False

-- --------------------------------------- tail-cycle depth analysis
--
-- Note [Tail cycles and depth threading]
--
-- A depth-guarded worker threads a @(depth)@ token along direct
-- self-calls and throws 'BounceException' at 'maxClrDirectDepth'.
-- That bounds the CIL stack only while every cycle edge threads the
-- token. Two shapes break the budget without ever firing the guard:
--
-- * A worker tail-calls a lifted helper (a join point MstgOpt hoisted
--   to a top-level @$llLift@ worker, or a @let-no-escape@ join the
--   binder keeps local) that tail-calls the worker's wrapper. The
--   wrapper forwards @depth 0@, so each cycle step resets the budget
--   while retaining three CIL frames. The canonical @collatz@ loop
--   (@$wgo$fiber@ @\<-\>@ @$wgo@ @\<-\>@ @$llLift__v_main_Main_u0@)
--   overflows the host stack this way instead of bouncing.
-- * A deep direct self-tail loop (canonical @primes@,
--   @higher-order-pap@) increments the token per step and dies with
--   an unhandled 'BounceException' at the fiber budget, even though
--   every step is a tail call that retains no frame.
--   (See Note [Fiber depth budget calibration].)
--
-- The repair has three coordinated parts (all in this module):
--
-- 1. 'tailDepthSet' computes the depth set: self-recursive bindings
--    plus bindings that reach one through tail calls only (helpers on
--    a tail cycle, however many hops). Bindings that recurse only
--    through non-tail positions (the Day-1\/2 mutual @_aux@ kernels,
--    whose results feed arithmetic) stay out: their discipline is
--    unchanged.
-- 2. Every depth-set member lowers to a worker plus a depth-0
--    wrapper. Calls from a depth-having method to a depth-set callee
--    target the worker directly (never the wrapper): tail edges pass
--    the token unchanged, non-tail edges pass @depth + 1@. Tail edges
--    additionally carry the @tail.@ prefix ('endArm' makes them
--    method-terminal so the prefix verifies). Direct self-tail
--    edges on an unboxed primitive @$clrDirect@ loop
--    ('directPrimLoop') are terminal @tail. call@ edges to the
--    worker itself; every other direct self-tail edge compiles to
--    a CIL back-edge ('emitSelfLoop'), O(1) by construction rather
--    than by JIT cooperation.
-- 3. The guard remains as a fail-closed net for genuinely
--    stack-consuming (non-tail) nesting. Tail cycles never consume
--    budget, so they neither overflow nor bounce; 'fixTailCalls'
--    stays as a verification-hygiene backstop for any @tail.@ prefix
--    the method epilogue does not immediately return from.
--
-- Note [Pap tail transparency]
--
-- A tail cycle routed through a Pap value retains three CIL frames
-- per lap even after the repair above: the fiber applies its Pap
-- with a plain @PapApplyK@ call, the dispatch arm calls the target
-- wrapper with a plain call, and the wrapper calls the worker with a
-- plain call. The canonical @collatz@ per-start loop
-- (@main2$l2$w -> PapApply2 -> $llLift1__..$fiber -> main2$l2@)
-- overflows the host stack this way (observed live at ~2903 laps on
-- one host, ~11700 on another: the threshold is environmental, the
-- accumulation is structural). The repair makes every hop of a
-- 'TObject' Pap cycle method-terminal (see Note [Tail call
-- verification]), with no benchmark-specific logic:
--
-- * 'emitApply' at a method-terminal 'TObject' site emits @tail.@
--   (any other site stays a plain call; 'fixTailCalls' strips the
--   prefix wherever the epilogue does not immediately return from
--   it, so non-terminal shapes are unchanged).
-- * 'lowerPapApplyMethods' exact arms call 'TObject'-returning
--   targets with @tail.@ (no post-call boxing exists, so the prefix
--   verifies); scalar\/@void@ targets keep the plain call plus
--   re-boxing, exactly as before.
-- * 'lowerWorker' wrappers forward to their worker with @tail.@, so
--   the dispatch-to-wrapper hop releases its frame too.
--
-- Every hop releases its frame before entering the next method, so a
-- 'TObject' Pap cycle is O(1) native stack by construction. The
-- depth token still resets through the wrapper (as before); that is
-- sound because no frame accumulates on the cycle, and genuinely
-- consuming (non-tail) edges keep their existing discipline.
--
-- | Call targets of an expression. With @tailOnly@, only
-- tail-position call sites count (case scrutinees, let-bound right
-- sides, and state\/scrutinee positions never do). Bodies of lifted
-- locals (their keys in @lifted@) are separate methods after
-- lifting, so only their uses (as 'AstApp' targets) count, never
-- their bodies; inline thunk bodies evaluate strictly at the bind
-- site and count as non-tail.
callTargets :: Bool -> Set.Set String -> Ast.AstExpr -> Set.Set String
callTargets tailOnly lifted = go True
  where
    go _ (Ast.AstLit _) = Set.empty
    go _ (Ast.AstCon _ _ _) = Set.empty
    go _ (Ast.AstOp _ _ _ _) = Set.empty
    go isTail (Ast.AstApp fun _)
      | tailOnly && not isTail = Set.empty
      | otherwise = Set.singleton (identKey fun)
    go isTail (Ast.AstCase scrut _ _ alts) =
      go False scrut <> mconcat [go isTail e | Ast.AstAlt _ _ e <- alts]
    go isTail (Ast.AstLet _ binds body) =
      goBinds binds <> go isTail body
    go isTail (Ast.AstLetNoEscape _ binds body) =
      goBinds binds <> go isTail body
    go isTail (Ast.AstTick _ e) = go isTail e
    goBinds binds = mconcat [goBind b | b <- binds]
    goBind (Ast.AstBind binder rhs)
      | Set.member (identKey (Ast.binderIdent binder)) lifted = Set.empty
      | otherwise = case rhs of
          Ast.AstClosure _ _ _ _ cbody _ _ -> go False cbody
          _ -> Set.empty

-- | Body of a binding when it is a closure; constructor right-hand
-- sides make no calls.
bodyOfBind :: Ast.AstBind -> Maybe Ast.AstExpr
bodyOfBind (Ast.AstBind _ rhs) = case rhs of
  Ast.AstClosure _ _ _ _ body _ _ -> Just body
  _ -> Nothing

-- | The depth set for one document's plans: self-recursive nodes
-- plus nodes that reach a self-recursive or tail-cyclic node through
-- tail edges only. Computed over top-level bindings and lifted
-- locals uniformly (a lifted join that tail-calls its worker joins,
-- while mutual non-tail @_aux@ kernels stay out).
tailDepthSet :: [BindingPlan] -> Set.Set String
tailDepthSet plans = close seed
  where
    tops = [(planKey p, bpBind p) | p <- plans]
    locs = [(lfKey lf, lfBind lf)
           | (_, b) <- tops, lf <- collectLocalFuns "" b]
    bodies :: Map.Map String [Ast.AstExpr]
    bodies = Map.fromListWith (++)
      ([(k, [b]) | (k, bind) <- tops, Just b <- [bodyOfBind bind]] ++
       [(k, [b]) | (k, bind) <- locs, Just b <- [bodyOfBind bind]])
    lifted = Set.fromList [k | (k, _) <- locs]
    -- Reachable nodes through @edge@ steps (transitive closure).
    reach edge start = go Set.empty [start]
      where
        go seen [] = seen
        go seen (n : rest)
          | Set.member n seen = go seen rest
          | otherwise = case Map.lookup n bodies of
              Nothing -> go (Set.insert n seen) rest
              Just bs ->
                let next = Set.toList (mconcat (map (edge lifted) bs))
                in go (Set.insert n seen) (next ++ rest)
    allReach = reach (callTargets False)
    tailReach = reach (callTargets True)
    -- One-step successors; self-recursion and tail cycles are
    -- reachability back to the node in one or more steps (the
    -- transitive closure itself always contains the start node, so a
    -- direct membership test would seed everything).
    succWith edge n = maybe Set.empty
      (mconcat . map (edge lifted)) (Map.lookup n bodies)
    selfRec n = any (\m -> Set.member n (allReach m))
      (Set.toList (succWith (callTargets False) n))
    tailCyc n = any (\m -> Set.member n (tailReach m))
      (Set.toList (succWith (callTargets True) n))
    -- A node is depth-seeded when it calls itself (any position, as
    -- in 'planBinding') or sits on a tail-only cycle; the set closes
    -- backwards over tail edges so helpers feeding a cycle thread the
    -- token too.
    seed = Set.fromList
      [n | n <- Map.keys bodies, selfRec n || tailCyc n]
    close s =
      let s' = Set.union s (Set.fromList
                [n | n <- Map.keys bodies
                   , not (Set.member n s)
                   , not (Set.null (Set.intersection (tailReach n) s))])
      in if s' == s then s else close s'

-- | Promote a non-self-recursive depth-set member to a guarded
-- worker. Self-recursive bindings already carry the discipline from
-- 'planBinding'; flipped members take the @$fiber@ tier (no scalar
-- self-tail claim) with the worker name the plan namespace expects.
flipDepth :: Set.Set String -> BindingPlan -> BindingPlan
flipDepth ds p
  | bpDepth p = p
  | Set.member (planKey p) ds =
      p { bpDepth = True, bpDirect = False, bpWorker = bpName p ++ "$fiber" }
  | otherwise = p

-- ---------------------------------------------------------- lowering

-- | Lowering environment: code target, callees, constructor and
-- tycon tables, enclosing worker and its depth discipline, in-scope
-- parameters, position flags, and leniency (lenient mode builds a
-- 'Pap' for value-position globals instead of refusing). Phase 2B
-- adds the lambda-lifted local signatures ('leLocals'), the
-- defunctionalized Pap target table ('lePaps'), and the Pap
-- construction guard stack ('lePapStack', rejecting cyclic Pap
-- capture as @pap-cycle@).
data LEnv = LEnv
  { leCode :: CilTypeRef
  , lePapHost :: CilTypeRef
  , leCallees :: Map.Map String Callee
  , leSelfKey :: String
  , leHasDepth :: Bool
  , leDepthIdx :: Word32
  , leParams :: Map.Map String (Word32, CilType)
  , leTail :: Bool
  , leTmc :: Bool
  , leCons :: Map.Map String ConShape
  , leTycons :: Map.Map String [(Integer, String)]
  , leLenient :: Bool
  , leContParams :: Set.Set String
  , leLocals :: Map.Map String LocalCallee
  , lePaps :: Map.Map String PapTarget
  , lePapStack :: [String]
  , leExts :: Map.Map (String, Int) Callee
  , leExtVals :: Map.Map String PapTarget
  , leRet :: CilType
  , leLoop :: Maybe Label
  }

-- | A lambda-lifted local function (join point, loop worker, or local
-- closure): the emitted method name, the worker name for depth-guarded
-- self-recursion, the lifted signature (free-variable slots first, all
-- boxed to @object@, then the declared parameters), the return type,
-- and the Pap target key when the function escapes as a value.
data LocalCallee = LocalCallee
  { lcMethod :: String
  , lcWorker :: Maybe String
  , lcParams :: [CilType]
  , lcRet :: CilType
  , lcDepth :: Bool
  , lcPapKey :: Maybe String
  , lcFreeVars :: [String]
  , lcJoin :: Bool
  } deriving (Eq, Show)

-- | A defunctionalized Pap target: the per-assembly integer code plus
-- the full call signature (parameter types, return type, and the
-- method or stub to invoke) so the per-assembly @PapApplyK@ dispatch
-- can unbox, call, and re-box. External targets key by name plus
-- captured count (the declared external arity omits dictionary
-- arguments at call sites, so the captured count is the honest
-- discriminator); the stub for @(key, m)@ plus @K@ extras is the
-- per-arity @ExtStub@ for @(key, m+K)@.
data PapTarget
  = PapTop String String [CilType] CilType Int CilTypeRef
  | PapExt String Int CilType Int CilTypeRef
  | PapLocal String String [CilType] CilType Int CilTypeRef
  deriving (Eq, Show)

-- | Deterministic target key used for Pap code assignment and the
-- @PapApplyK@ switch.
papTargetKey :: PapTarget -> String
papTargetKey (PapTop k _ _ _ _ _) = "top:" ++ k
papTargetKey (PapExt k n _ _ _) = "ext:" ++ k ++ ":" ++ show n
papTargetKey (PapLocal k _ _ _ _ _) = "local:" ++ k

-- | The integer code carried by the value.
papTargetCode :: PapTarget -> Int
papTargetCode (PapTop _ _ _ _ c _) = c
papTargetCode (PapExt _ _ _ c _) = c
papTargetCode (PapLocal _ _ _ _ c _) = c

-- | The home code class a Pap application dispatches into: the
-- target's declaring module class, so joint boot lowering calls
-- across modules in the same assembly.
papTargetHome :: PapTarget -> CilTypeRef
papTargetHome (PapTop _ _ _ _ _ h) = h
papTargetHome (PapExt _ _ _ _ h) = h
papTargetHome (PapLocal _ _ _ _ _ h) = h

-- | Whether a Pap target names a declared external. Strict
-- single-document assemblies never build 'PapExt' values
-- (value-position and under-applied externals refuse at lowering),
-- so their dispatch arms would call undeclared 'ext_' stubs; the
-- strict path filters them out (see 'lowerDocWithNameEntry').
isPapExtTarget :: PapTarget -> Bool
isPapExtTarget (PapExt _ _ _ _ _) = True
isPapExtTarget _ = False

-- | Lowering state: allocated locals, local variable slots, and a
-- deterministic label supply.
data LSt = LSt
  { lsLocals :: [CilLocal]
  , lsVars :: Map.Map String (Word32, CilType)
  , lsLabels :: Int
  , lsStubs :: Map.Map String (CilType, [CilType])
  , lsUsedPaps :: Set.Set Int
  , lsPInvokes :: Map.Map String CilMethod
  }

-- | Record a residual typed-stub need (@PrimStub_@\/@ExtStub_@ methods
-- are emitted from these requests at the end of each binding): the
-- method name plus its return type and parameter types. First request
-- wins; all requests are deterministic in plan order.
requestStub :: String -> CilType -> [CilType] -> Lower ()
requestStub name ret params = Lower (\_ st ->
  Right ((), st { lsStubs =
    Map.insertWith (\_ old -> old) name (ret, params) (lsStubs st) }))

-- | Record a static P/Invoke leaf need (see Note [Static PInvoke
-- Foreign Calls]): first request wins, deterministic in plan order.
requestPInvoke :: String -> CilMethod -> Lower ()
requestPInvoke name leaf = Lower (\_ st ->
  Right ((), st { lsPInvokes =
    Map.insertWith (\_ old -> old) name leaf (lsPInvokes st) }))

-- | A typed default value for a stub body.
defaultFor :: CilType -> [CilInstr]
defaultFor TVoid = []
defaultFor TInt32 = [ILdcI4 0]
defaultFor TInt64 = [ILdcI8 0]
defaultFor TFloat32 = [ILdcR4 0]
defaultFor TFloat64 = [ILdcR8 0]
defaultFor TBool = [ILdcI4 0]
defaultFor TChar = [ILdcI4 0]
defaultFor _ = [ILdNull]

-- | Build the method definition for a recorded stub request.
stubMethodFor :: (String, (CilType, [CilType])) -> CilMethod
stubMethodFor (name, (ret, params)) =
  CilMethod name ret (zip paramNames params)
    True True False True [] Nothing (defaultFor ret ++ [IRet]) Nothing False
  where
    paramNames = ["stub" ++ show i | i <- [1 .. length params]]

-- | Method-name hygienics for generated stubs: dots become
-- underscores (method names stay single-segment), everything else
-- through 'sanitizeName'.
stubName :: String -> String -> Int -> String
stubName prefix key n =
  prefix ++ map dotU (sanitizeName key) ++ "__" ++ show n
  where
    dotU '.' = '_'
    dotU c = c

-- | Lowering monad: read-only environment, stateful locals, fatal
-- 'Either String' errors.
newtype Lower a = Lower { runLower :: LEnv -> LSt -> Either String (a, LSt) }

instance Functor Lower where
  fmap f (Lower g) = Lower (\env st -> case g env st of
    Left err -> Left err
    Right (a, st1) -> Right (f a, st1))

instance Applicative Lower where
  pure a = Lower (\_ st -> Right (a, st))
  Lower ff <*> Lower fa = Lower (\env st -> case ff env st of
    Left err -> Left err
    Right (f, st1) -> case fa env st1 of
      Left err -> Left err
      Right (a, st2) -> Right (f a, st2))

instance Monad Lower where
  Lower fa >>= k = Lower (\env st -> case fa env st of
    Left err -> Left err
    Right (a, st1) -> runLower (k a) env st1)

-- | Fail lowering with a message.
throwL :: String -> Lower a
throwL err = Lower (\_ _ -> Left err)

-- | Catch a lowering failure and rethrow with suffix context. Suffix
-- (never prefix) keeps 'refusalClass' prefix classification stable
-- while corpus censuses can place the fault.
catchL :: Lower a -> (String -> Lower a) -> Lower a
catchL (Lower fa) h = Lower (\env st -> case fa env st of
  Left err -> runLower (h err) env st
  Right ok -> Right ok)

-- | Annotate any refusal inside a case with the case site (binder
-- plus alternative shapes).
withCaseCtx :: Ast.AstBinder -> Ast.AstAltType -> [Ast.AstAlt]
  -> Lower a -> Lower a
withCaseCtx binder altType alts act =
  catchL act (\why -> throwL (why ++ " [in " ++ tag ++ " case "
    ++ Ast.identName (Ast.binderIdent binder)
    ++ " alts=" ++ show (map altConName alts) ++ "]"))
  where
    tag = case altType of
      Ast.PrimAlt _ -> "prim"
      Ast.AlgAlt _ -> "data"
      Ast.MultiAlt _ -> "multi"
      Ast.PolyAlt -> "poly"

-- | Read the lowering environment.
askEnv :: Lower LEnv
askEnv = Lower (\env st -> Right (env, st))

-- | Run a lowering step under a modified environment.
localEnv :: (LEnv -> LEnv) -> Lower a -> Lower a
localEnv f (Lower g) = Lower (\env st -> g (f env) st)

-- | Clear the tail-position flag while lowering a protected
-- sub-action (see Note [Tail call protected contexts]): calls under
-- an explicit catch frame, transaction scope, or mask frame are never
-- method-terminal, so they must never carry the @tail.@ prefix.
clearProtectedTail :: LEnv -> LEnv
clearProtectedTail e = e { leTail = False }

-- | Allocate a local slot of the given type.
freshSlot :: CilType -> Lower Word32
freshSlot ty = Lower (\_ st ->
  let idx = fromIntegral (length (lsLocals st)) :: Word32
  in Right (idx, st { lsLocals = lsLocals st ++ [CilLocal ty False] }))

-- | Mint a deterministic branch label.
freshLabel :: String -> Lower Label
freshLabel prefix = Lower (\_ st ->
  let n = lsLabels st
  in Right (Label (prefix ++ "$" ++ show n), st { lsLabels = n + 1 }))

-- | Bind a variable key to a local slot.
bindVar :: String -> (Word32, CilType) -> Lower ()
bindVar key slot = Lower (\_ st ->
  Right ((), st { lsVars = Map.insert key slot (lsVars st) }))

-- | Run a top-level lowering step with fresh state.
execLower :: LEnv -> Lower a
  -> Either String (a, [CilLocal], Map.Map String (CilType, [CilType]), Set.Set Int, Map.Map String CilMethod)
execLower env (Lower g) = case g env (LSt [] Map.empty 0 Map.empty Set.empty Map.empty) of
  Left err -> Left err
  Right (a, st) -> Right (a, lsLocals st, lsStubs st, lsUsedPaps st, lsPInvokes st)

-- | Resolve a parameter or let-bound local (nothing else).
localRef :: String -> Lower (Maybe (CilType, [CilInstr]))
localRef key = do
  env <- askEnv
  case Map.lookup key (leParams env) of
    Just (idx, ty) -> return (Just (ty, [ILdArg idx]))
    Nothing -> Lower (\_ st -> case Map.lookup key (lsVars st) of
      Just (idx, ty) -> Right ((Just (ty, [ILdLoc idx])), st)
      Nothing -> Right (Nothing, st))

-- | GHC-generated tycon\/kind-rep metadata globals (@$tc*@" for
-- 'GHC.Internal.Types.TyCon' dictionaries, @$krep*@ for 'KindRep'
-- field descriptions). STG emits these for every user ADT (e.g.
-- @$krep_rEJ@ referencing @$tcInt@ for an @Int@ field), but the
-- CLR runtime has no Typeable\/reflection surface that could
-- observe them, so an external metadata global with no local Pap
-- materializes as an inert null rather than refusing the whole
-- module. Locally defined metadata keeps its real wrapper call.
isMetaGlobal :: Ast.AstIdent -> Bool
isMetaGlobal ident =
  let nm = Ast.identName ident
   in "$tc" `isPrefixOf` nm || "$krep" `isPrefixOf` nm
        || "krep" `isPrefixOf` nm

-- Note [Canonical Num Int Dictionary Application (CLR)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- At -O0 a pinned-GHC @Int@ arithmetic site is the class selector
-- applied to the dictionary: @op $fNumInt x y@ with @op@ a
-- @GHC.Internal.Num@ class-op external (see the JVM twin in
-- @MstgToJvmClass@, Note [Canonical Num Int Dictionary
-- Application]). The canonical @$fNumInt@ methods are total
-- @Int#@ primop wrappers (@+#@/@-#@/@*#@, @negateInt#@,
-- @abs@ as @x >=# 0 ? x : negateInt# x@, @signum@ as
-- @x ># 0 ? 1 : x ==# 0 ? 0 : -1@). When -- and only when -- the
-- head is a canonical @GHC.Internal.Num@ class op and the first
-- supplied argument is the canonical @$fNumInt@ dictionary, the
-- remaining explicit arguments lower on the boxed-@Int@ ABI:
-- unbox each @I#@ cell (its @int@ field rides the 'ConData'
-- @x0@ lane; a canonically boxed @Int64@ capture unboxes
-- directly), run the 64-bit primop lane, and rebox through the
-- document's own @I#@ 'ConFields' shape, so the result is
-- indistinguishable from a constructed @I#@. Any other
-- dictionary, operation (@fromInteger@ takes an @Integer@), or
-- arity keeps the existing path untouched: saturated-only here,
-- under\/over-application refuses loudly by name.
-- See Note [Canonical Num Int Dictionary Application (CLR)].

-- | Qualified constructor key for the boxed-@Int@ cell.
numIntIzhKey :: String
numIntIzhKey = "ghc-internal.GHC.Internal.Types.I#"

-- | Canonical @GHC.Internal.Num@ class op with a total @Int@
-- instance method: explicit-argument count (@+@/@-@/@*@ take two,
-- @negate@/@abs@/@signum@ take one). Identity is the fully
-- qualified canonical name, never a source-level name.
numIntOpOfIdent :: Ast.AstIdent -> Maybe (String, Int)
numIntOpOfIdent ident
  | Ast.identUnit ident == Just "ghc-internal"
    && Ast.identModule ident == Just "GHC.Internal.Num"
    && Ast.identNamespace ident == "v" = case Ast.identName ident of
      "+" -> Just ("+", 2)
      "-" -> Just ("-", 2)
      "*" -> Just ("*", 2)
      "negate" -> Just ("negate", 1)
      "abs" -> Just ("abs", 1)
      "signum" -> Just ("signum", 1)
      _ -> Nothing
  | otherwise = Nothing

-- | The canonical @$fNumInt@ dictionary identity, as the first
-- supplied argument of a class-op application.
isCanonicalNumIntDictApp :: [Ast.AstArg] -> Bool
isCanonicalNumIntDictApp (Ast.AstVar ident : _) =
  Ast.identUnit ident == Just "ghc-internal"
    && Ast.identModule ident == Just "GHC.Internal.Num"
    && Ast.identNamespace ident == "v"
    && Ast.identName ident == "$fNumInt"
isCanonicalNumIntDictApp _ = False

-- | Unbox one boxed-@Int@ operand to a bare 64-bit lane (see Note
-- [Canonical Num Int Dictionary Application (CLR)]): an @I#@
-- 'ConData' cell reads its @x0@ field; a canonically boxed
-- @Int64@ capture ('boxCanon' at Pap\/direct-call sites) unboxes
-- directly; a bare scalar passes through (widened). Anything
-- else refuses by name.
unboxBoxedInt :: (CilType, [CilInstr]) -> Lower [CilInstr]
unboxBoxedInt (TInt64, code) = return code
unboxBoxedInt (TInt32, code) = return (code ++ [IConv ConvI8])
unboxBoxedInt (TClass r, code)
  | r == conDataRef = return (code ++ [ILdFld conDataX0])
unboxBoxedInt (TObject, code) = do
  slot <- freshSlot TObject
  conL <- freshLabel "numInt$con"
  doneL <- freshLabel "numInt$done"
  return (code ++ [IStLoc slot
    , ILdLoc slot, IIsInst (TClass conDataRef), IBrTrue conL
    , ILdLoc slot, IUnboxAny TInt64, IBr doneL
    , ILabel conL, ILdLoc slot, ICastClass (TClass conDataRef)
    , ILdFld conDataX0, ILabel doneL])
unboxBoxedInt (ty, _) =
  throwL ("Num Int operation needs a boxed Int, found " ++ show ty)

-- | Lower a saturated canonical @Num Int@ application (see Note
-- [Canonical Num Int Dictionary Application (CLR)]): unbox the
-- explicit arguments, run the primop lane, rebox as @I#@ through
-- the document's own constructor shape.
lowerNumIntApp :: String -> Int -> Ast.AstIdent -> [Ast.AstArg]
  -> Lower (CilType, [CilInstr])
lowerNumIntApp opName arity fun args = case drop 1 args of
  rest
    | length rest /= arity ->
        throwL ("unsupported Num Int application arity: " ++ identKey fun
          ++ " takes " ++ show arity ++ " explicit arguments, got "
          ++ show (length rest))
    | otherwise -> do
        lowered <- mapM lowerArg rest
        unboxed <- mapM unboxBoxedInt lowered
        result <- numIntCombine opName unboxed
        reboxBoxedInt result
  where
    numIntCombine :: String -> [[CilInstr]] -> Lower [CilInstr]
    numIntCombine name operands = case (name, operands) of
      ("+", [a, b]) -> return (a ++ b ++ [IAdd])
      ("-", [a, b]) -> return (a ++ b ++ [ISub])
      ("*", [a, b]) -> return (a ++ b ++ [IMul])
      ("negate", [a]) -> return (a ++ [INeg])
      ("abs", [a]) -> do
        slot <- freshSlot TInt64
        doneL <- freshLabel "numAbs$done"
        return (a ++ [IStLoc slot
          , ILdLoc slot, ILdcI8 0, IClt, IBrFalse doneL
          , ILdLoc slot, INeg, IStLoc slot
          , ILabel doneL, ILdLoc slot])
      ("signum", [a]) -> do
        slot <- freshSlot TInt64
        posL <- freshLabel "numSg$pos"
        zeroL <- freshLabel "numSg$zero"
        doneL <- freshLabel "numSg$done"
        return (a ++ [IStLoc slot
          , ILdLoc slot, ILdcI8 0, ICgt, IBrTrue posL
          , ILdLoc slot, ILdcI8 0, ICeq, IBrTrue zeroL
          , ILdcI8 (-1), IBr doneL
          , ILabel posL, ILdcI8 1, IBr doneL
          , ILabel zeroL, ILdcI8 0
          , ILabel doneL])
      _ -> throwL ("unsupported Num Int operation: " ++ opName)
    reboxBoxedInt :: [CilInstr] -> Lower (CilType, [CilInstr])
    reboxBoxedInt result = do
      env <- askEnv
      case Map.lookup numIntIzhKey (leCons env) of
        Just shape@(ConFields _ [rep])
          | Ast.repSpelling rep `elem` ["int", "int64"] ->
              case lowerConShape numIntIzhKey shape [(TInt64, result)] of
                Right val -> return val
                Left err -> throwL err
        _ -> throwL "Num Int operation needs the I# constructor shape"

-- | Resolve a variable: parameters (argument slots) first, then
-- let-bound locals, then lambda-lifted locals (an inline 'Pap'
-- capturing the lifted free variables), then value-position globals
-- (a defunctionalized top-level 'Pap' in both modes) and externals
-- (a 'PapExt' token in lenient mode, refused strictly), else unbound
-- names are refused, never silent nulls. Nullary applications take
-- the same path through 'lowerExpr' (the producer encodes a variable
-- use in expression position as a zero-argument 'App').
varRef :: Ast.AstIdent -> Lower (CilType, [CilInstr])
varRef ident = do
  env <- askEnv
  let key = identKey ident
  case Map.lookup key (leParams env) of
    Just (idx, ty) -> return (ty, [ILdArg idx])
    Nothing -> do
      mSlot <- Lower (\_ st -> Right (Map.lookup key (lsVars st), st))
      case mSlot of
        Just (idx, ty) -> return (ty, [ILdLoc idx])
        Nothing -> case Map.lookup key (leLocals env) of
          Just local -> do
            frees <- mapM loadFreeVar (lcFreeVars local)
            papForLocal key local frees
          -- The erased state\/void token (@GHC.Internal.Prim.void#@,
          -- @realWorld#@, and the nullary unboxed tuple @GHC.Internal.
          -- Types.(##)@) carries no runtime content: it lowers to a
          -- null object wherever a value is required (for example the
          -- trailing state argument real boot code passes to @main1@
          -- or @hPutStr2@, or the @(##)@ state token GHC threads
          -- through unboxed-tuple-typed continuations such as the
          -- 'bernoulli' @Rational@ recurrence guards). The empty
          -- tuple has exactly one value, so null loses nothing; case
          -- positions still scrutinize through 'isWiredUnboxedTuple'.
          -- It must be recognized before the callee table, where the
          -- arity-0 @void#@ external would otherwise die as an unknown
          -- Pap target. The argument itself is kept (callers declare
          -- the erased state parameter), only its value is null.
          Nothing
            | Ast.identName ident == "void#"
              || Ast.identName ident == "realWorld#"
              || Ast.identName ident == "(##)" ->
                return (TObject, [ILdNull])
            -- See Note [Canonical Handles and Text IO]: the standard
            -- handles lower to framework 'TextWriter' objects.
            | isStdoutIdent ident ->
                return (TClass rtTextWriter, [ICall consoleOutSite])
            | isStderrIdent ident ->
                return (TClass rtTextWriter, [ICall consoleErrSite])
            | otherwise -> case Map.lookup key (leCallees env) of
            Just cal
              | null (calParams cal) ->
                  let site = CallSite (calHome cal) (calWrapper cal) False [] (calRet cal) []
                   in return (calRet cal, [ICall site])
              -- A home closure in value position lowers to its
              -- top-level 'Pap' in both modes (see 'frameAction'):
              -- the wrapper genuinely exists, so this is not a
              -- lenient-only stub. Declared externals (CAF-like
              -- handles such as @stdout@, constructors such as
              -- @True@) without a top-level 'Pap' resolve through
              -- their external 'PapExt' target only under leniency;
              -- strict mode refuses them as before.
              | otherwise -> case Map.lookup ("top:" ++ key) (lePaps env) of
                  Just tgt -> emitPap tgt []
                  Nothing
                    | leLenient env -> case Map.lookup key (leExtVals env) of
                        Just tgt -> emitPap tgt []
                        Nothing -> throwL ("unknown Pap target: " ++ key)
                    | isMetaGlobal ident -> return (TObject, [ILdNull])
                    | otherwise ->
                        throwL ("unsupported higher-order global: " ++ key)
            -- See Note [List ADT Value Constructors]: a declared
            -- constructor resolves through the constructor table even
            -- when an external row names the same identity
            -- (cross-module constructor references such as
            -- @ghc-internal.GHC.Internal.Types.[]@ are externals AND
            -- constructors; the constructor wins, so a nullary
            -- reference allocates instead of refusing as a
            -- higher-order global). Anything else falls through to
            -- the external and refusal paths.
            Nothing -> case Map.lookup (conKey ident) (leCons env) of
              Just _ -> lowerConValue ident []
              Nothing -> case Map.lookup key (leExtVals env) of
                Just tgt
                  | leLenient env -> emitPap tgt []
                  | isMetaGlobal ident -> return (TObject, [ILdNull])
                  | otherwise -> throwL ("unsupported higher-order global: " ++ key)
                -- See Note [List ADT Value Constructors]: a nullary
                -- constructor reference (e.g. @[]@ passed as a value)
                -- allocates; anything else stays 'unbound variable'.
                Nothing -> lowerConValue ident []

-- | Load one lifted free variable from its enclosing scope slot (or,
-- for a sibling local function, build its 'Pap' inline under the
-- cycle guard).
loadFreeVar :: String -> Lower (CilType, [CilInstr])
loadFreeVar key = do
  env <- askEnv
  case Map.lookup key (leParams env) of
    Just (idx, ty) -> return (ty, [ILdArg idx])
    Nothing -> do
      mSlot <- Lower (\_ st -> Right (Map.lookup key (lsVars st), st))
      case mSlot of
        Just (idx, ty) -> return (ty, [ILdLoc idx])
        Nothing -> case Map.lookup key (leLocals env) of
          Just local
            | key `elem` lePapStack env ->
                return (TObject, [ILdNull])
            | otherwise -> localEnv
                (\e -> e { lePapStack = key : lePapStack e }) $ do
                  frees <- mapM loadFreeVar (lcFreeVars local)
                  let papKey = maybe ("local:" ++ key) id (lcPapKey local)
                  env2 <- askEnv
                  case Map.lookup papKey (lePaps env2) of
                    Nothing -> throwL ("unknown Pap target: " ++ papKey)
                    Just tgt -> emitPap tgt frees
          Nothing -> throwL ("unbound variable: " ++ key)

-- | Box a lowered value to 'TObject'.
boxToObject :: (CilType, [CilInstr]) -> Either String [CilInstr]
boxToObject = coerceTo TObject

-- | Lower a call argument.
lowerArg :: Ast.AstArg -> Lower (CilType, [CilInstr])
lowerArg (Ast.AstVar v) = varRef v
lowerArg (Ast.AstLitArg lit) = case lowerLiteral lit of
  Left err -> throwL err
  Right val -> return val

-- Note [Strict External Calls]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A saturated call to a cross-package ('AstExternal') function reaches
-- the 'AstApp' branch of 'lowerExpr' with its @(key, arity)@ in
-- 'leExts'. Lenient assemblies emit the @ext_@ stub method next to the
-- entry ('lowerDocWithNameEntry' appends 'extStubs'), so 'lowerExtCall'
-- resolves. Strict assemblies never emit those stubs (the methods
-- would carry default bodies, which would silently miscompile the
-- call), so emitting the 'ICall' would dangle to a writer-stage
-- @unknown method ext_...@ refusal that hides the callee. Strict mode
-- therefore refuses loudly here with the callee identity
-- (@unsupported external call: <key>@); value-position external
-- functions stay loud through 'varRef' (@unsupported higher-order
-- global: <key>@) for the same reason. See Note [Strict External
-- Calls] at the 'AstApp' branch of 'lowerExpr'.
--
-- | Lower an expression to its CIL type and value code (exactly one
-- value is left on the evaluation stack, none for 'TVoid').
lowerExpr :: Ast.AstExpr -> Lower (CilType, [CilInstr])
lowerExpr expr = case expr of
  Ast.AstLit lit -> case lowerLiteral lit of
    Left err -> throwL err
    Right val -> return val
  -- See Note [Canonical Handles and Text IO]: canonical base-library
  -- builtins lower before the general call machinery. The guard can
  -- fail, so the general arm below stays reachable.
  Ast.AstApp fun args
    | Just builtin <- matchCanonBuiltin fun args ->
        lowerCanonBuiltin builtin args
    -- See Note [Canonical Num Int Dictionary Application (CLR)]:
    -- a canonical @GHC.Internal.Num@ class op applied to the
    -- @$fNumInt@ dictionary lowers to the real boxed-@Int@
    -- primop lane; any other dictionary keeps the general path.
    | Just (numOp, numArity) <- numIntOpOfIdent fun
      , isCanonicalNumIntDictApp args ->
        lowerNumIntApp numOp numArity fun args
    -- See Note [Frozen Call Stacks and IO Errors]: a
    -- 'withFrozenCallStack' application whose body observes the stack
    -- refuses loudly here with the historical higher-order class
    -- instead of falling through to the Pap machinery (the head is
    -- not a servable Pap and the evidence cannot be materialized).
    | isStackObservingWfc fun args ->
        throwL ("unsupported higher-order global: " ++ identKey fun)
  Ast.AstApp fun args -> do
    env <- askEnv
    let key = identKey fun
    case Ast.identName fun of
      name | name `elem` ["writeLine", "WriteLine", "putStrLn", "putStr", "print"] ->
        case args of
          [single] -> do
            (ty, code) <- lowerArg single
            case ty of
              TString -> return (TVoid, code ++ [ICall consoleSite])
              _ -> throwL "console output needs a string argument"
          _ -> throwL "console output needs exactly one argument"
      _ -> case Map.lookup key (leLocals env) of
        -- Lambda-lifted local: value position builds the Pap, call
        -- position calls the lifted method directly. A nullary join
        -- point is always a saturated call (joins never form values),
        -- so it direct-calls the lifted method instead of building a
        -- Pap; every other nullary use keeps Pap semantics.
        Just local
          | null args, not (lcJoin local) -> do
              frees <- mapM loadFreeVar (lcFreeVars local)
              papForLocal key local frees
          | otherwise -> lowerDirectLocal env fun args local
        Nothing
          -- See Note [Join continuations as parameters]: a nullary
          -- application of a continuation parameter dispatches through
          -- 'PapApply0' instead of loading the parameter as an
          -- integer. In-scope joins still direct-call above; this
          -- covers continuations passed in from another scope.
          | null args, Set.member key (leContParams env) ->
              papApplyCont key
          | otherwise -> do
          mLocal <- localRef key
          case mLocal of
            Just v | null args -> return v
            _ -> case Map.lookup key (leCallees env) of
              Just cal -> lowerKnownCall env fun args cal
              -- See Note [List ADT Value Constructors]: a declared
              -- constructor resolves through the constructor table
              -- even when an external row names the same identity
              -- (cross-module constructor references such as
              -- @ghc-internal.GHC.Internal.Types.[]@ are externals
              -- AND constructors; the constructor wins, so saturated
              -- applications allocate and underapplied ones refuse
              -- loudly instead of emitting a dangling external call).
              -- Anything else falls through to the external and
              -- higher-order ('PapApplyK') paths.
              Nothing -> case Map.lookup (conKey fun) (leCons env) of
                Just _ -> lowerConValue fun args
                -- See Note [Strict External Calls]: strict assemblies
                -- never emit the @ext_@ stub methods, so a saturated
                -- external call refuses loudly here instead of dangling
                -- to a writer-stage @unknown method@ refusal.
                Nothing -> case Map.lookup (key, length args) (leExts env) of
                  Just cal | leLenient env -> lowerExtCall env fun args cal
                  Just _ -> throwL ("unsupported external call: " ++ key)
                  Nothing -> lowerHigherOrder env fun args
    where
      consoleSite :: CallSite
      consoleSite = CallSite sysConsole "WriteLine" False [] TVoid [TString]
  Ast.AstCon con args _ -> do
    env <- askEnv
    lowered <- mapM lowerArg args
    case Map.lookup (conKey con) (leCons env) of
      Just shape -> case lowerConShape (conKey con) shape lowered of
        Left err -> throwL err
        Right val -> return val
      -- See Note [Wired Solo Multi-Case]: a wired unboxed tuple
      -- absent from the constructor table still rides the tuple
      -- carrier (never the legacy 'ConR2' pair), so its
      -- multi-return lanes project positionally.
      Nothing
        | Just n <- wiredTupleArity con, n == length lowered ->
            case lowerConShape (conKey con) (ConTuple 1 n) lowered of
              Left err -> throwL err
              Right val -> return val
        | otherwise -> case conObj (leTmc env && leTail env) lowered of
            Left err -> throwL err
            Right val -> return val
  Ast.AstOp op args reps tycon -> case op of
    Ast.PrimOp name
      | name == "tagToEnum#" -> lowerTagToEnum tycon (stripVoidArgs args)
      | name == "atomicModifyMutVar2#" || name == "atomicModifyMutVar_#" ->
          lowerAtomicModify name (stripVoidArgs args)
      | name == "casIntArray#" ->
          lowerCasIntArray (stripVoidArgs args)
      | name == "casArray#" || name == "casSmallArray#" ->
          lowerCasObjArray name (stripVoidArgs args)
      -- See Note [Sub-word Array Compare-and-Swap]: 'casInt8Array#'
      -- and the 16/32/64 siblings. The address-relative
      -- 'atomicCasWord8Addr#' spelling stays unknown.
      | Just lane <- lookup name casArrayLanes ->
          lowerCasArray name lane (stripAddrState (stripVoidArgs args))
      -- Compare-exchange on a 'GhcMutVar' cell
      -- (see Note [MutVar Compare-Exchange]).
      | name == "casMutVar#" ->
          lowerCasMutVar (stripVoidArgs args)
      | name == "dataToTagSmall#" || name == "dataToTagLarge#"
        || name == "dataToTag#" ->
          lowerDataToTag name (stripVoidArgs args)
      | name == "quotRemInt#" || name == "quotRemWord#"
        || name == "quotRemInt32#" || name == "quotRemInt16#"
        || name == "quotRemInt8#" || name == "quotRemWord32#"
        || name == "quotRemWord16#" || name == "quotRemWord8#" ->
          lowerQuotRem (stripVoidArgs args)
      | name == "plusWord2#" -> lowerPlusWord2 (stripVoidArgs args)
      | name == "timesWord2#" -> lowerTimesWord2 (stripVoidArgs args)
      | name == "timesInt2#" -> lowerTimesInt2 (stripVoidArgs args)
      | name == "mulIntMayOflo#" || name == "mulInt64MayOflo#" ->
          lowerMulIntMayOflo name (stripVoidArgs args)
      | Just w <- lookup name pdepPextWidths ->
          lowerPdepPext name w (stripVoidArgs args)
      | name == "quotRemWord2#" -> lowerQuotRemWord2 (stripVoidArgs args)
      | name == "addWordC#" || name == "subWordC#"
        || name == "addIntC#" || name == "subIntC#" ->
          lowerAddCarry name (stripVoidArgs args)
      | name == "byteSwap64#" ->
          lowerByteSwap64 (stripVoidArgs args)
      | isWordBitOp name ->
          lowerWordBitOp name (stripVoidArgs args)
      | name == "popCnt64#" ->
          lowerPopCnt64 (stripVoidArgs args)
      | name == "clz64#" ->
          lowerClz64 (stripVoidArgs args)
      | name == "ctz64#" ->
          lowerCtz64 (stripVoidArgs args)
      | isFloatCmp name ->
          lowerFloatCmp name (stripVoidArgs args)
      | isFloatTrans name ->
          lowerFloatTrans name (stripVoidArgs args)
      | isFloatDecode name ->
          lowerFloatDecode name (stripVoidArgs args)
      | name == "reallyUnsafePtrEquality#" || name == "sameMutVar#"
        || name == "sameMVar#" || name == "sameTVar#"
        || name == "sameArray#" || name == "sameMutableArray#"
        || name == "sameSmallArray#" || name == "sameSmallMutableArray#"
        || name == "sameMutableByteArray#" || name == "sameByteArray#"
        || name == "eqStablePtr#" ->
          lowerPtrEq name (stripNullArgs args)
      | name == "seq#" -> lowerSeqOp (stripVoidArgs args)
      | name == "touch#" || name == "keepAlive#" ->
          lowerTouchOp name (stripVoidArgs args)
      | name == "noDuplicate#" -> lowerIdentityOp name (stripVoidArgs args)
      | name == "par#" -> lowerParOp (stripVoidArgs args)
      | name == "atomically#" -> lowerAtomically (stripVoidArgs args)
      | name == "catch#" -> lowerCatch (stripVoidArgs args)
      | name == "catchRetry#" || name == "catchSTM#" ->
          lowerCatchRetry (stripVoidArgs args)
      | name == "maskAsyncExceptions#" || name == "maskUninterruptible#" ->
          lowerMask (stripVoidArgs args)
      | name == "unmaskAsyncExceptions#" -> lowerUnmask (stripVoidArgs args)
      | name == "runRW#" -> lowerRunRW (stripVoidArgs args)
      | name == "raiseDivZero#" || name == "raiseOverflow#"
        || name == "raiseUnderflow#" ->
          lowerDivRaise name reps (stripVoidArgs args)
      | isAddrArith name -> lowerAddrArith name (stripVoidArgs args)
      | isAddrCmp name -> lowerAddrCmp name (stripVoidArgs args)
      | isAddrMemOp name ->
          lowerAddrMemOp name (stripAddrState (stripVoidArgs args))
      | isAddrIndexOp name ->
          lowerAddrIndexOp name (stripAddrState (stripVoidArgs args))
      | isStatefulPrimop name ->
          lowerStatefulOp name reps (stripVoidArgs args)
      | isPureArrayPrimop name -> lowerPureArrayOp name (stripVoidArgs args)
      | otherwise -> do
          let bare = stripNullArgs args
          lowered <- mapM lowerArg bare
          case lowerPrimOp name lowered of
            Right val -> return val
            Left _ -> lowerPrimStub name reps lowered (hadNullState args) bare
    Ast.PrimCall label unit ->
      lowerForeignStub (label ++ "@" ++ unit) args reps
    -- See Note [Static PInvoke Foreign Calls]: dynamic targets have
    -- no static ImplMap row and refuse fail-closed in every mode.
    Ast.ForeignDynamic conv safety ->
      throwL ("unsupported foreign dynamic operation: " ++ conv ++ " " ++ safety)
    -- See Note [Foreign Clock Calls]: the monotonic-clock family
    -- lowers to direct @Stopwatch@ calls. See Note [Foreign
    -- Encode-Double Calls]: the Bignum float-encoding helpers lower
    -- through the matching conversion lanes plus 'ScaleB'. See Note
    -- [C-Memory Foreign Calls]: the C heap family lowers to
    -- 'GhcByteArray'-backed addresses. Every other foreign operation
    -- keeps the residual stub\/refusal path.
    Ast.ForeignStatic conv safety label isFunc ->
      if isClockMonotonicCall conv safety label isFunc args reps
        then lowerClockMonotonic
        else if isEncodeDoubleCall conv safety label isFunc args reps
          then lowerEncodeDouble label args
          else if isAtan2Call conv safety label isFunc args reps
            then lowerAtan2Call label args
          else if isCMemoryCall conv safety label isFunc args reps
            then lowerCMemory label args reps
            else if hasVarargMarker label
              then throwL ("unsupported varargs foreign operation: " ++ label)
              else if isStaticPInvokeCall conv safety label isFunc reps
                then lowerStaticPInvoke safety label args reps
                else lowerForeignStub label args reps
  Ast.AstCase scrut binder altType alts ->
    lowerCase scrut binder altType alts
  Ast.AstLet isRec binds body -> lowerLets isRec binds body
  Ast.AstLetNoEscape isRec binds body -> lowerLets isRec binds body
  Ast.AstTick _ body -> lowerExpr body

-- | Construct a 'ConW1'\/'ConR2' (or the mutable 'ConTmcR2' tail
-- cell when the TMC heuristic applies) from lowered arguments.
-- This is the Day-1 legacy path, used when the constructor is absent
-- from the JSTG constructor table.
conObj :: Bool -> [(CilType, [CilInstr])] -> Either String (CilType, [CilInstr])
conObj useTmc lowered = case lowered of
  [] -> Right (TClass conW1Ref, [ILdcI8 0, INewObj conW1Ctor])
  [(ty, code)] -> do
    c <- coerceTo TInt64 (ty, code)
    Right (TClass conW1Ref, c ++ [INewObj conW1Ctor])
  [(ty1, code1), (ty2, code2)] -> do
    c1 <- coerceTo TObject (ty1, code1)
    c2 <- coerceTo TObject (ty2, code2)
    let ctor = if useTmc then conTmcR2Ctor else conR2Ctor
        ref = if useTmc then conTmcR2Ref else conR2Ref
    Right (TClass ref, c1 ++ c2 ++ [INewObj ctor])
  _ -> Left ("unsupported constructor arity: " ++ show (length lowered))

-- | Lane assignment for one constructor field: integer-like reps fill
-- the @x@ lanes, @float@\/@double@ fills the single @d@ lane,
-- lifted\/boxed\/unlifted\/addr fill the @r@ lanes, and anything past
-- those fixed lanes spills in field order as boxed values into the
-- @ConData.rest@ array ('LaneS' carries the spill index). Assignment
-- never fails on a supported rep spelling: wide dictionaries and
-- tuples always fit.
data ConLane = LaneX Int | LaneD | LaneR Int | LaneS Int
  deriving (Eq, Ord, Show)

-- | Assign lanes to constructor fields in order; overflow past three
-- integer, one double, or eight object fields spills boxed into
-- @rest@. Total on supported representations.
assignConLanes :: String -> [Ast.AstRep] -> Either String [ConLane]
assignConLanes key reps = go reps 0 False 0 0
  where
    go :: [Ast.AstRep] -> Int -> Bool -> Int -> Int
      -> Either String [ConLane]
    go [] _ _ _ _ = Right []
    go (rep : rest) nx usedD nr ns = do
      let spelling = Ast.repSpelling rep
      (lane, nx1, usedD1, nr1, ns1) <- case laneClass spelling of
        "int"
          | nx < 3 -> Right (LaneX nx, nx + 1, usedD, nr, ns)
          | otherwise -> Right (LaneS ns, nx, usedD, nr, ns + 1)
        "double"
          | not usedD -> Right (LaneD, nx, True, nr, ns)
          | otherwise -> Right (LaneS ns, nx, usedD, nr, ns + 1)
        "object"
          | nr < 8 -> Right (LaneR nr, nx, usedD, nr + 1, ns)
          | otherwise -> Right (LaneS ns, nx, usedD, nr, ns + 1)
        _ -> Left ("unsupported rep: " ++ spelling ++ " in " ++ key)
      more <- go rest nx1 usedD1 nr1 ns1
      Right (lane : more)

-- | Classify a representation spelling for lane assignment.
laneClass :: String -> String
laneClass spelling
  | spelling `elem` ["int", "int8", "int16", "int32", "int64"
      , "word", "word8", "word16", "word32", "word64"
      , "char", "bool"] = "int"
  | spelling `elem` ["float", "double"] = "double"
  | spelling `elem` ["lifted", "boxed", "unlifted", "addr"] = "object"
  | otherwise = spelling

-- | Coerce a constructor argument to its lane type. Integer lanes
-- sign- or zero-extend narrow inputs according to the field
-- representation; object lanes box value types.
laneCoerce :: Ast.AstRep -> ConLane -> (CilType, [CilInstr])
  -> Either String [CilInstr]
laneCoerce rep lane arg = case lane of
  LaneX _ -> case arg of
    (TInt64, code) -> Right code
    -- A canonically boxed integer capture: integer-typed free
    -- variables ride lifted-method parameters as @object@ (boxed by
    -- 'boxCanon' at direct-call and Pap sites), so unbox the
    -- canonical 64-bit carrier back into the lane. This mirrors the
    -- 'TInt64' arm: the box site already widened narrow values, and
    -- producers only place genuine integers on these paths.
    (TObject, code) -> Right (code ++ [IUnboxAny TInt64])
    (TInt32, code) -> Right (code ++ [IConv widen, IConv ConvI8])
      where
        widen
          | spelling `elem` ["word8", "word16", "word32"] = narrowU
          | spelling `elem` ["word", "word64"] = ConvI8
          | otherwise = narrowS
        narrowS
          | spelling `elem` ["int8", "bool", "char"] = ConvI1
          | spelling == "int16" = ConvI2
          | otherwise = ConvI4
        narrowU
          | spelling == "word8" = ConvU1
          | spelling == "word16" = ConvU2
          | otherwise = ConvU4
    _ -> Left ("case binder type mismatch: int lane needs an integer, found "
      ++ show (fst arg))
    where
      spelling = Ast.repSpelling rep
  LaneD -> case arg of
    (TFloat64, code) -> Right code
    -- A canonically boxed double capture (see the 'LaneX' 'TObject'
    -- arm): unbox the canonical 64-bit carrier into the lane.
    (TObject, code) -> Right (code ++ [IUnboxAny TFloat64])
    (TInt32, code) -> Right (code ++ [IConv ConvR8])
    (TInt64, code) -> Right (code ++ [IConv ConvR8])
    _ -> Left ("case binder type mismatch: double lane needs a number, found "
      ++ show (fst arg))
  LaneR _ -> case arg of
      -- See Note [Canonical Object-Lane Boxing]: the erased state
      -- token still rides null; every other object-lane value uses
      -- the canonical carrier so 'unboxTo' consumers round-trip.
      (TVoid, code) -> Right (code ++ [ILdNull])
      _ -> boxCanon arg
  LaneS _ -> boxCanon arg

-- | Canonical boxing for captured values (Pap payloads, spill
-- lanes, lifted free variables): value types ride their canonical
-- carrier (@int32@ widens to @int64@, @float32@ widens to @float64@)
-- so the matching unbox sites ('unboxTo') round-trip on real CoreCLR.
boxCanon :: (CilType, [CilInstr]) -> Either String [CilInstr]
boxCanon (ty, code) = case ty of
  TInt32 -> Right (code ++ [IConv ConvI8, IBox TInt64])
  TInt64 -> Right (code ++ [IBox TInt64])
  TFloat32 -> Right (code ++ [IConv ConvR8, IBox TFloat64])
  TFloat64 -> Right (code ++ [IBox TFloat64])
  TBool -> Right (code ++ [IBox TBool])
  TChar -> Right (code ++ [IBox TChar])
  TObject -> Right code
  TClass _ -> Right code
  TString -> Right code
  TValueType ref -> case vtDescOfType (TValueType ref) of
    Just _ -> Right (code ++ [IBox (TValueType ref)])
    Nothing -> Left ("cannot box captured value of type: " ++ show ty)
  _ -> Left ("cannot box captured value of type: " ++ show ty)

-- | Inverse of 'boxCanon': project a canonically boxed @object@ lane
-- back to the wanted type. Reference targets ride @castclass@; scalar
-- targets unbox the canonical carrier.
unboxTo :: CilType -> [CilInstr] -> Either String [CilInstr]
unboxTo want code = case want of
  TObject -> Right code
  TClass _ -> Right (code ++ [ICastClass want])
  TString -> Right (code ++ [ICastClass want])
  TInt64 -> Right (code ++ [IUnboxAny TInt64])
  TInt32 -> Right (code ++ [IUnboxAny TInt64, IConv ConvI4])
  TFloat64 -> Right (code ++ [IUnboxAny TFloat64])
  TFloat32 -> Right (code ++ [IUnboxAny TFloat64, IConv ConvR4])
  TBool -> Right (code ++ [IUnboxAny TBool])
  TChar -> Right (code ++ [IUnboxAny TChar])
  TValueType ref -> case vtDescOfType (TValueType ref) of
    Just _ -> Right (code ++ [IUnboxAny (TValueType ref)])
    Nothing -> Left ("cannot unbox captured value to type: " ++ show want)
  _ -> Left ("cannot unbox captured value to type: " ++ show want)

-- | Lower a table-backed constructor application to 'ConData' (or
-- nested 'ValueTuple2' for unboxed tuples of arity 0–16). Wide field
-- constructors spill boxed overflow lanes into @ConData.rest@ in
-- field order; the spill array is built with @dup@ (no temporary
-- slot is needed) and is always freshly allocated, so the encoding is
-- deterministic.
lowerConShape :: String -> ConShape -> [(CilType, [CilInstr])]
  -> Either String (CilType, [CilInstr])
lowerConShape key shape lowered = case shape of
  ConTuple _ arity
    | length lowered /= arity ->
        Left ("constructor field count mismatch: " ++ key)
    -- Hot pairs lower onto their stack-allocated value-type carrier
    -- (see Note [Value-tuple structs]); a non-canonical lane keeps
    -- the exact boxed fallback.
    | arity == 2, [first, second] <- lowered ->
        case vtBuildPair first second of
          Just val -> Right val
          Nothing -> boxedPair
    | arity >= 0 && arity <= 16 -> boxedPair
    | otherwise -> Left ("constructor field count mismatch: " ++ key)
    where
      -- The exact boxed fallback: every lane boxes canonically into
      -- the nested carrier, exactly as before the value-type tier.
      boxedPair :: Either String (CilType, [CilInstr])
      boxedPair = do
        lanes <- mapM boxCanon lowered
        Right (TClass valueTuple2Ref, nested lanes)
      -- Right-nested @ValueTuple2@ with a flat innermost pair, so
      -- arity 0–2 keep the exact Day-1\/2A shapes (@V2(null,null)@,
      -- @V2(p0,null)@, @V2(p0,p1)@) while arities 3–16 nest.
      nested :: [[CilInstr]] -> [CilInstr]
      nested [] = [ILdNull, ILdNull, INewObj valueTuple2Ctor]
      nested [a] = a ++ [ILdNull, INewObj valueTuple2Ctor]
      nested [a, b] = a ++ b ++ [INewObj valueTuple2Ctor]
      nested (a : rest) = a ++ nested rest ++ [INewObj valueTuple2Ctor]
  ConSum tag arity
    | length lowered == arity && arity >= 0 && arity <= 16 -> do
        lanes <- mapM boxToObject lowered
        spill <- buildSpill (drop 8 lanes)
        let fixed = take 8 lanes
            pads = replicate (8 - length fixed) [ILdNull]
        Right (TClass conDataRef,
          [ILdcI4 (fromInteger tag)]
            ++ [ILdcI8 0, ILdcI8 0, ILdcI8 0, ILdcR8 0]
            ++ concat fixed ++ concat pads
            ++ spill
            ++ [INewObj conDataCtor])
    | otherwise -> Left ("constructor field count mismatch: " ++ key)
  ConFields tag reps
    | length lowered /= length reps ->
        Left ("constructor field count mismatch: " ++ key)
    | otherwise -> do
        lanes <- assignConLanes key reps
        laneCodes <- sequence (zipWith3 laneCoerceSpill reps lanes lowered)
        let byLane = Map.fromList (zip lanes laneCodes)
            pickX i = Map.findWithDefault [ILdcI8 0] (LaneX i) byLane
            pickD = Map.findWithDefault [ILdcR8 0] LaneD byLane
            pickR i = Map.findWithDefault [ILdNull] (LaneR i) byLane
            spills = [code | (LaneS _, code) <-
              Map.toList (Map.filterWithKey (\k _ -> isSpill k) byLane)]
        spill <- buildSpill spills
        Right (TClass conDataRef,
          [ILdcI4 (fromInteger tag)]
            ++ pickX 0 ++ pickX 1 ++ pickX 2
            ++ pickD
            ++ pickR 0 ++ pickR 1 ++ pickR 2
            ++ pickR 3 ++ pickR 4 ++ pickR 5
            ++ pickR 6 ++ pickR 7
            ++ spill
            ++ [INewObj conDataCtor])
    where
      isSpill (LaneS _) = True
      isSpill _ = False

-- | Build a freshly allocated @object[]@ holding the boxed spill
-- values in order. The array rides the stack throughout (@dup@
-- per element), so no temporary slot is allocated.
buildSpill :: [[CilInstr]] -> Either String [CilInstr]
buildSpill spills = Right
  ([ILdcI4 (fromIntegral (length spills) :: Int32), INewArr TObject]
    ++ concatMap store (zip [0 ..] spills))
  where
    store (i, code) =
      [IDup, ILdcI4 (fromIntegral (i :: Int) :: Int32)] ++ code
        ++ [IStElem ElemRef]

-- | Coerce a constructor argument to its lane, spilling overflow
-- lanes boxed.
laneCoerceSpill :: Ast.AstRep -> ConLane -> (CilType, [CilInstr])
  -> Either String [CilInstr]
laneCoerceSpill rep lane arg = case lane of
  LaneS _ -> boxCanon arg
  _ -> laneCoerce rep lane arg

-- | Stateful primops: every value argument precedes the trailing
-- state argument. Kernels thread @NullAddrLiteral@ as state and take
-- 'ValueTuple2' @(null state, payload)@ pairs for ordinary 'MultiAlt'
-- casing; boot modules pass the erased @void#@ token and take the
-- payload directly. 'lowerStatefulOp' drops a trailing null token
-- and pairs, otherwise returns the payload direct.
isStatefulPrimop :: String -> Bool
isStatefulPrimop name = name `elem`
  [ "newByteArray#", "newPinnedByteArray#", "newAlignedPinnedByteArray#"
  , "getSizeofMutableByteArray#", "unsafeFreezeByteArray#"
  , "readIntArray#", "readWordArray#", "readWord8Array#"
  , "writeIntArray#", "writeWordArray#", "writeWord8Array#"
  , "indexWord8ArrayAsWord#", "writeWord8ArrayAsWord#"
  , "copyByteArray#", "copyMutableByteArray#", "setByteArray#"
  , "copyMutableByteArrayNonOverlapping#"
  , "shrinkMutableByteArray#", "resizeMutableByteArray#"
  , "fetchAddIntArray#"
  , "fetchSubIntArray#", "fetchAndIntArray#", "fetchOrIntArray#"
  , "fetchXorIntArray#", "fetchNandIntArray#"
  , "atomicReadIntArray#", "atomicWriteIntArray#"
  , "newMutVar#", "readMutVar#", "writeMutVar#", "atomicSwapMutVar#"
  , "newMVar#", "newEmptyMVar#", "putMVar#", "takeMVar#", "tryTakeMVar#"
  , "tryPutMVar#", "readMVar#", "tryReadMVar#", "isEmptyMVar#"
  , "getMaskingState#"
  , "newTVar#", "readTVar#", "readTVarIO#", "writeTVar#"
  , "retry#"
  , "alwaysS#", "nevers#"
  , "newArray#", "newSmallArray#", "readArray#", "writeArray#"
  , "readSmallArray#", "writeSmallArray#", "indexSmallArray#"
  , "thawArray#", "thawSmallArray#"
  , "freezeArray#", "freezeSmallArray#"
  , "cloneMutableArray#", "cloneSmallMutableArray#"
  , "sizeofArray#", "sizeofMutableArray#", "sizeofSmallArray#"
  , "sizeofSmallMutableArray#", "getSizeofSmallMutableArray#"
  , "shrinkSmallMutableArray#"
  , "unsafeFreezeArray#", "unsafeFreezeSmallArray#", "unsafeThawArray#"
  , "unsafeThawSmallArray#"
  , "copyArray#", "copyMutableArray#", "copySmallArray#"
  , "copySmallMutableArray#", "indexArray#"
  , "raise#", "raiseIO#", "throw#"
  , "throwTo#", "killThread#", "yield#", "delay#"
  , "mkWeak#", "mkWeakNoFinalizer#", "deRefWeak#", "finalizeWeak#"
  , "makeHaskellWeak#", "gcHandleAlloc#", "gcHandleTarget#", "gcHandleFree#"
  , "makeStablePtr#", "deRefStablePtr#", "freeStablePtr#"
  , "stablePtrToInt#", "myThreadId#", "fork#", "forkOn#"
  , "labelThread#", "isCurrentThreadBound#"
  , "bigNatAddWord#", "bigNatAndInt#", "bigNatAndNotWord#"
  , "bigNatAndWord#", "bigNatBit#", "bigNatCheck#"
  , "bigNatClearBit#", "bigNatComplementBit#", "bigNatCompareWord#"
  , "bigNatCtz#", "bigNatCtzWord#", "bigNatEq#", "bigNatEqWord#"
  , "bigNatFromAbsInt#", "bigNatFromAddr#", "bigNatFromAddrBE#"
  , "bigNatFromAddrLE#", "bigNatFromByteArray#"
  , "bigNatFromByteArrayBE#", "bigNatFromByteArrayLE#"
  , "bigNatFromWord#", "bigNatFromWord2#", "bigNatFromWord64#"
  , "bigNatFromWordArray#", "bigNatFromWordList#", "bigNatGcdWord#"
  , "bigNatGe#", "bigNatGt#", "bigNatGtWord#", "bigNatIndex#"
  , "bigNatIsOne#", "bigNatIsPowerOf2#", "bigNatIsTwo#"
  , "bigNatIsZero#", "bigNatLcmWord#", "bigNatLcmWordWord#"
  , "bigNatLe#", "bigNatLeWord#", "bigNatLog2#", "bigNatLogBase#"
  , "bigNatLogBaseWord#", "bigNatLt#", "bigNatMulWord#", "bigNatNe#"
  , "bigNatOne#", "bigNatOrWord#", "bigNatPopCount#"
  , "bigNatPowModWord#", "bigNatQuotRem#", "bigNatQuotRemWord#"
  , "bigNatQuotWord#", "bigNatRemWord#", "bigNatSetBit#"
  , "bigNatShiftL#", "bigNatShiftR#", "bigNatShiftRNeg#"
  , "bigNatSize#", "bigNatSizeInBase#", "bigNatSubWord#"
  , "bigNatSubWordUnsafe#", "bigNatTestBit#", "bigNatToAddr#"
  , "bigNatToAddrBE#", "bigNatToAddrLE#", "bigNatToInt#"
  , "bigNatToMutableByteArray#", "bigNatToMutableByteArrayBE#"
  , "bigNatToMutableByteArrayLE#", "bigNatToWord#", "bigNatToWord64#"
  , "bigNatToWordMaybe#", "bigNatXorWord#", "bigNatZero#"
  , "bigNatEncodeDouble#"
  , "integerBit#", "integerCheck#", "integerDecodeDouble#"
  , "integerDivMod#", "integerEncodeDouble#", "integerEncodeFloat#"
  , "integerEq#", "integerFromAddr#", "integerFromBigNat#"
  , "integerFromBigNatNeg#", "integerFromBigNatSign#"
  , "integerFromByteArray#", "integerFromInt#", "integerFromInt64#"
  , "integerFromWord#", "integerFromWord64#", "integerFromWordNeg#"
  , "integerFromWordSign#", "integerGcde#", "integerGe#"
  , "integerGt#", "integerIsNegative#", "integerIsPowerOf2#"
  , "integerLe#", "integerLog2#", "integerLogBase#"
  , "integerLogBaseWord#", "integerLt#", "integerNe#"
  , "integerPopCount#", "integerPowMod#", "integerQuotRem#"
  , "integerRecipMod#", "integerShiftL#", "integerShiftR#"
  , "integerSignum#", "integerSizeInBase#", "integerTestBit#"
  , "integerToAddr#", "integerToBigNatClamp#", "integerToBigNatSign#"
  , "integerToDouble#", "integerToFloat#", "integerToInt#"
  , "integerToInt64#", "integerToMutableByteArray#", "integerToWord#"
  , "integerToWord64#"
  , "naturalBit#", "naturalCheck#", "naturalClearBit#"
  , "naturalComplementBit#", "naturalEncodeDouble#"
  , "naturalEncodeFloat#", "naturalEq#", "naturalFromAddr#"
  , "naturalFromBigNat#", "naturalFromByteArray#", "naturalFromWord#"
  , "naturalFromWord2#", "naturalGe#", "naturalGt#", "naturalLe#"
  , "naturalLog2#", "naturalLogBase#", "naturalLogBaseWord#"
  , "naturalLt#", "naturalNe#", "naturalPopCount#", "naturalQuotRem#"
  , "naturalSetBit#", "naturalShiftL#", "naturalShiftR#"
  , "naturalSizeInBase#", "naturalTestBit#", "naturalToAddr#"
  , "naturalToBigNat#", "naturalToDouble#", "naturalToFloat#"
  , "naturalToMutableByteArray#", "naturalToWord#"
  , "naturalToWordClamp#", "naturalToWordMaybe#"
  , "eqInteger#", "geInteger#", "gtInteger#", "leInteger#"
  , "ltInteger#", "neqInteger#", "wordToNatural#", "clrBigNatShow#"
  ]
  -- Array lanes without an 'Addr#' operand lower through the shared
  -- element-lane arms in 'statefulCode' (see Note [Unboxed Element
  -- Lanes]); address-relative lanes need decomposition and lower
  -- through 'lowerAddrMemOp'.
  || isStatefulElemOp name

-- Note [Erased-State Result Carrier]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The modern pipeline erases the @State#@ token to @void#@ (stripped
-- by the caller before this point), so by the time 'lowerStatefulOp'
-- runs there is no spelling difference left between a kernel-style
-- call (trailing 'NullAddrLiteral') and a pipeline-style call
-- (trailing @void#@): both must produce the same carrier. Every
-- 'multiObject' consumer projects result lanes out of a 'ValueTuple2'
-- ('projectFrom' reads @item1@, then @item2@ for the two-binder
-- case), so returning the raw payload object is never correct: on a
-- raw 'GhcByteArray' the @item1@ load reads the first instance field
-- slot (the @buf@ @object[]@), and the mis-projected array flows into
-- 'copyByteArray#'/'SetByte'/'casIntArray#' consumers whose
-- 'castclass GhcByteArray' then throws 'InvalidCastException' on real
-- CoreCLR (observed on @bytearray-compare-copy:copy@ and
-- @atomic-primops-cas:default@; the simulator models 'castclass' as
-- identity, so only live execution and its field-strict heap model
-- catch it). The payload therefore always rides a carrier, in the
-- duplicating layout @V2(payload, payload)@: the single-binder
-- (dropped-state) consumer reads the payload from @item1@, and the
-- two-binder consumer reads @(state, payload)@ from @(item1, item2)@.
-- Duplicating the payload into the state lane is sound because this
-- backend never inspects state values: every state argument is
-- stripped ('stripVoidArgs', dropped 'NullAddrLiteral') before the
-- primop arms match, so the state lane is only ever threaded and
-- dropped, never compared or stored as data.
--
-- | Lower a stateful primop application. A trailing
-- 'NullAddrLiteral' (the kernel state convention) is dropped and the
-- direct payload is paired with the null state lane; an erased
-- @void#@ call (already stripped) pairs the payload into both
-- carrier lanes (see Note [Erased-State Result Carrier]). Arms return
-- the direct payload plus a pairing flag: 'PairIt' payloads pair
-- under the carrier convention, 'AlreadyPaired' values (unboxed
-- pairs, carriers) never double-pair. Unknown primops delegate to
-- 'lowerPrimStub' (reps-aware residual stubs in lenient mode, hard
-- refusal in strict mode).
lowerStatefulOp :: String -> [Ast.AstRep] -> [Ast.AstArg]
  -> Lower (CilType, [CilInstr])
lowerStatefulOp name reps args = do
  let (vals, hadNull) = case reverse args of
        (Ast.AstLitArg Ast.NullAddrLiteral : rest) -> (reverse rest, True)
        _ -> (args, False)
  lowered <- mapM lowerArg vals
  -- See Note [Canonical Integer Bitwise and Addition]: the boxed
  -- 'Integer' truncations take 'IS'\/'IP'\/'IN' cells, so unbox to
  -- the carrier lane before the primop table (carrier-typed inputs
  -- pass through unchanged, preserving existing behavior).
  lowered' <- case (name, lowered) of
    (n, [v])
      | n `elem` [ "integerToInt#", "integerToWord#"
                 , "integerToInt64#", "integerToWord64#" ] -> do
          u <- unboxInteger v
          return [(TClass ghcBigNatRef, u)]
    _ -> return lowered
  (mode, ty, code) <- if name == "finalizeWeak#"
    then lowerFinalizeWeak lowered'
    else if name == "deRefWeak#"
    then lowerDeRefWeak reps lowered'
    else case statefulCode name lowered' of
      Left _ -> do
        (ty', code') <- lowerPrimStub name reps lowered hadNull vals
        return (AlreadyPaired, ty', code')
      Right res -> return res
  case (mode, hadNull) of
    (AlreadyPaired, _) -> return (ty, code)
    (PairIt, True)
      -- TVoid arms leave nothing on the stack, so the effect code
      -- runs first and the unit pair is built after it. Dropping
      -- 'code' here would silently discard the write itself (the
      -- byteArraySieve zero-fill regression: every 'writeWord8Array#'
      -- vanished and the count read back 0).
      | ty == TVoid -> return (vtType vt2OODesc, code ++ pairUnit)
      | otherwise -> do
          payload <- case coerceTo TObject (ty, code) of
            Left err -> throwL err
            Right c -> return c
          return (vtType vt2OODesc,
            [ILdNull] ++ payload ++ [INewObj (vtCtor vt2OODesc)])
    (PairIt, False)
      -- See Note [Erased-State Result Carrier]: the modern pipeline
      -- erases the state token to 'void#' (stripped before this
      -- point), so the raw payload must still ride a pair carrier
      -- (the all-object value-type carrier, see Note [Value-tuple
      -- structs]): every 'multiObject' consumer projects lanes from
      -- one.
      | ty == TVoid -> return (TVoid, code)
      | otherwise -> do
          payload <- case boxToObject (ty, code) of
            Left err -> throwL err
            Right c -> return c
          return (vtType vt2OODesc, repairDupState payload)
  where
    -- | Pair a payload with the null state lane on the all-object
    -- value-type carrier (see Note [Value-tuple structs]).
    pairNull :: [CilInstr] -> [CilInstr]
    pairNull payload = [ILdNull] ++ payload ++ [INewObj (vtCtor vt2OODesc)]
    -- | Unit payload: both lanes null.
    pairUnit :: [CilInstr]
    pairUnit = pairNull [ILdNull]

-- | Pairing discipline for one stateful arm.
data PairMode = PairIt | AlreadyPaired deriving (Eq, Show)

statefulCode :: String -> [(CilType, [CilInstr])]
  -> Either String (PairMode, CilType, [CilInstr])
statefulCode primop vals = case (primop, vals) of
  ("newByteArray#", [(ty, code)]) -> do
    n <- coerceTo TInt32 (ty, code)
    arr <- boxToObject (TClass byteArrayRef, n ++ [ICall byteArrayNew])
    Right (PairIt, TObject, arr)
  ("newPinnedByteArray#", [(ty, code)]) -> do
    n <- coerceTo TInt32 (ty, code)
    arr <- boxToObject (TClass byteArrayRef, n ++ [ICall byteArrayNewPinned])
    Right (PairIt, TObject, arr)
  ("newAlignedPinnedByteArray#", [(ty, code), _]) -> do
    n <- coerceTo TInt32 (ty, code)
    arr <- boxToObject (TClass byteArrayRef, n ++ [ICall byteArrayNewPinned])
    Right (PairIt, TObject, arr)
  ("getSizeofMutableByteArray#", [(ty, code)]) -> do
    arr <- coerceTo (TClass byteArrayRef) (ty, code)
    len <- coerceTo TInt64 (TInt32, arr ++ [ICall byteArrayGetLen])
    boxed <- boxToObject (TInt64, len)
    Right (PairIt, TObject, boxed)
  ("unsafeFreezeByteArray#", [(ty, code)]) -> do
    arr <- coerceTo (TClass byteArrayRef) (ty, code)
    frozen <- boxToObject
      (TClass byteArrayRef, arr ++ [ICall byteArrayFreeze])
    Right (PairIt, TObject, frozen)
  ("readIntArray#", [(aty, acode), (ity, icode)]) ->
    directBoxed <$> readWordOp byteArrayGetWord aty acode ity icode
  ("readWordArray#", [(aty, acode), (ity, icode)]) ->
    directBoxed <$> readWordOp byteArrayGetWord aty acode ity icode
  ("readWord8Array#", [(aty, acode), (ity, icode)]) ->
    directBoxed <$> readWordOp byteArrayGetByte aty acode ity icode
  ("indexWord8ArrayAsWord#", [(aty, acode), (ity, icode)]) ->
    directBoxed <$> readWordOp byteArrayGetWordU aty acode ity icode
  ("writeIntArray#", [(aty, acode), (ity, icode), (vty, vcode)]) ->
    directUnit <$> writeWordOp byteArraySetWord aty acode ity icode vty vcode
  ("writeWordArray#", [(aty, acode), (ity, icode), (vty, vcode)]) ->
    directUnit <$> writeWordOp byteArraySetWord aty acode ity icode vty vcode
  ("writeWord8Array#", [(aty, acode), (ity, icode), (vty, vcode)]) ->
    directUnit <$> writeWordOp byteArraySetByte aty acode ity icode vty vcode
  ("writeWord8ArrayAsWord#", [(aty, acode), (ity, icode), (vty, vcode)]) ->
    directUnit <$> writeWordOp byteArraySetWordU aty acode ity icode vty vcode
  -- Note [Atomic IntArray Read-Modify-Write]
  -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  -- GHC 9.14 threads the full-word atomic 'MutableByteArray#' family
  -- through Final STG exactly as written: 'atomicWriteIntArray#' for
  -- the atomic store plus the read-modify-write operators
  -- 'fetchAddIntArray#'/'fetchSubIntArray#'/'fetchAndIntArray#'/
  -- 'fetchOrIntArray#'/'fetchXorIntArray#'/'fetchNandIntArray#', each
  -- returning the previously stored value (observed live on the
  -- pinned @ghc -O2@: a direct 'GHC.Exts' kernel keeps every spelling
  -- in @Main.dump-stg-final@, and native execution fixes the oracle
  -- values). The store rides the shared word lane (see
  -- 'writeWordOp'); each read-modify-write boxes the observed word
  -- and rewrites the cell through a re-read plus the ALU operator
  -- ('fetchNandIntArray#' stores @~(old .&. operand)@, verified
  -- against the pinned native run). Every member rides
  -- @System.Threading.Interlocked@ through 'GhcByteArray' (see Note
  -- [Interlocked Word-Lane Atomics] in "GhcClrRtsGen"): 'casIntArray#'
  -- and 'fetch*IntArray#' are compare-exchange loops on the slot's
  -- box, 'atomicReadIntArray#' is a @Volatile.Read@, and
  -- 'atomicWriteIntArray#' an @Interlocked.Exchange@, so they are
  -- atomic against any preemptive writer. The address-relative twins
  -- ('fetch*WordAddr#') keep their single-capability lanes.
  ("fetchAddIntArray#", [a, i, v]) -> fetchAtomic 0 a i v
  ("fetchSubIntArray#", [a, i, v]) -> fetchAtomic 1 a i v
  ("fetchAndIntArray#", [a, i, v]) -> fetchAtomic 2 a i v
  ("fetchOrIntArray#", [a, i, v]) -> fetchAtomic 3 a i v
  ("fetchXorIntArray#", [a, i, v]) -> fetchAtomic 4 a i v
  ("fetchNandIntArray#", [a, i, v]) -> fetchAtomic 5 a i v
  -- | The atomic store is a sequentially consistent exchange of the
  -- word lane (See Note [Atomic IntArray Read-Modify-Write]).
  ("atomicWriteIntArray#", [(aty, acode), (ity, icode), (vty, vcode)]) ->
    directUnit <$> writeWordOp byteArrayAtomicWrite aty acode ity icode vty vcode
  -- | The atomic read is an acquire load of the word lane.
  ("atomicReadIntArray#", [(aty, acode), (ity, icode)]) ->
    directBoxed <$> readWordOp byteArrayAtomicRead aty acode ity icode
  ("copyByteArray#", [(saty, sacode), (soty, socode)
      , (daty, dacode), (doty, docode), (nty, ncode)]) -> do
    src <- coerceTo (TClass byteArrayRef) (saty, sacode)
    soff <- coerceTo TInt64 (soty, socode)
    dst <- coerceTo (TClass byteArrayRef) (daty, dacode)
    doff <- coerceTo TInt64 (doty, docode)
    n <- coerceTo TInt64 (nty, ncode)
    Right (PairIt, TVoid, src ++ soff ++ dst ++ doff ++ n
      ++ [ICall byteArrayCopy])
  ("shrinkMutableByteArray#", [(aty, acode), (nty, ncode)]) -> do
    arr <- coerceTo (TClass byteArrayRef) (aty, acode)
    n <- coerceTo TInt32 (nty, ncode)
    Right (PairIt, TVoid, arr ++ n ++ [ICall byteArrayShrink])
  -- See Note [Resize Mutable Byte Array] in "GhcClrRtsGen": the result
  -- is the (possibly fresh) array, not void.
  ("resizeMutableByteArray#", [(aty, acode), (nty, ncode)]) -> do
    arr <- coerceTo (TClass byteArrayRef) (aty, acode)
    n <- coerceTo TInt32 (nty, ncode)
    res <- boxToObject
      (TClass byteArrayRef, arr ++ n ++ [ICall byteArrayResize])
    Right (PairIt, TObject, res)
  ("newMutVar#", [val]) -> do
    boxed <- boxToObject val
    cell <- boxToObject (TClass mutVarRef, boxed ++ [ICall mutVarNew])
    Right (PairIt, TObject, cell)
  ("readMutVar#", [(ty, code)]) -> do
    mv <- coerceTo (TClass mutVarRef) (ty, code)
    Right (PairIt, TObject, mv ++ [ICall mutVarRead])
  ("writeMutVar#", [(mty, mcode), val]) -> do
    mv <- coerceTo (TClass mutVarRef) (mty, mcode)
    boxed <- boxToObject val
    Right (PairIt, TVoid, mv ++ boxed ++ [ICall mutVarWrite])
  ("atomicSwapMutVar#", [(mty, mcode), val]) -> do
    mv <- coerceTo (TClass mutVarRef) (mty, mcode)
    boxed <- boxToObject val
    swapped <- boxToObject (TObject, mv ++ boxed ++ [ICall mutVarSwap])
    Right (PairIt, TObject, swapped)
  -- See Note [Concurrency Core Lowering]: after state-token erasure
  -- only the initial value remains; no value means the pinned
  -- @newEmptyMVar@ unfolding, so allocate the empty cell. Any other
  -- arity falls through to the honest primop refusal below.
  ("newMVar#", []) -> do
    cell <- boxToObject (TClass mvarRef, [ICall mvarNewEmpty])
    Right (PairIt, TObject, cell)
  ("newMVar#", [val]) -> do
    boxed <- boxToObject val
    cell <- boxToObject (TClass mvarRef, boxed ++ [ICall mvarNew])
    Right (PairIt, TObject, cell)
  ("newEmptyMVar#", []) -> do
    cell <- boxToObject (TClass mvarRef, [ICall mvarNewEmpty])
    Right (PairIt, TObject, cell)
  ("putMVar#", [(mty, mcode), val]) -> do
    mv <- coerceTo (TClass mvarRef) (mty, mcode)
    boxed <- boxToObject val
    Right (PairIt, TVoid, mv ++ boxed ++ [ICall rtsPutMVarSite])
  ("takeMVar#", [(ty, code)]) -> do
    mv <- coerceTo (TClass mvarRef) (ty, code)
    Right (PairIt, TObject, mv ++ [ICall rtsTakeMVarSite])
  ("tryTakeMVar#", [(ty, code)]) -> do
    mv <- coerceTo (TClass mvarRef) (ty, code)
    Right (AlreadyPaired, TObject, mv ++ [ICall mvarTryTake])
  ("tryPutMVar#", [(mty, mcode), val]) -> do
    mv <- coerceTo (TClass mvarRef) (mty, mcode)
    boxed <- boxToObject val
    Right (PairIt, TInt64, mv ++ boxed ++ [ICall mvarTryPut])
  ("readMVar#", [(ty, code)]) -> do
    mv <- coerceTo (TClass mvarRef) (ty, code)
    Right (PairIt, TObject, mv ++ [ICall mvarPeek])
  ("tryReadMVar#", [(ty, code)]) -> do
    mv <- coerceTo (TClass mvarRef) (ty, code)
    Right (AlreadyPaired, TObject, mv ++ [ICall mvarTryRead])
  ("isEmptyMVar#", [(ty, code)]) -> do
    mv <- coerceTo (TClass mvarRef) (ty, code)
    Right (PairIt, TInt64, mv ++ [ICall mvarIsEmpty])
  ("getMaskingState#", []) ->
    Right (PairIt, TInt64, [ICall maskDepth, IConv ConvI8])
  ("newArray#", [(nty, ncode), val]) -> do
    n <- coerceTo TInt32 (nty, ncode)
    ini <- boxToObject val
    arr <- boxToObject (TClass ghcArrayRef, n ++ ini ++ [ICall ghcArrayNew])
    Right (PairIt, TObject, arr)
  ("newSmallArray#", [(nty, ncode), val]) -> do
    n <- coerceTo TInt32 (nty, ncode)
    ini <- boxToObject val
    arr <- boxToObject (TClass ghcArrayRef, n ++ ini ++ [ICall ghcArrayNew])
    Right (PairIt, TObject, arr)
  -- See Note [Small Array Shrink and Compare-Exchange] in
  -- "GhcClrRtsGen".
  ("shrinkSmallMutableArray#", [(aty, acode), (nty, ncode)]) -> do
    arr <- coerceTo (TClass ghcArrayRef) (aty, acode)
    n <- coerceTo TInt32 (nty, ncode)
    Right (PairIt, TVoid, arr ++ n ++ [ICall ghcArrayShrink])
  ("sizeofArray#", [mj]) -> lenOf mj
  ("sizeofMutableArray#", [mj]) -> lenOf mj
  ("sizeofSmallArray#", [mj]) -> lenOf mj
  ("sizeofSmallMutableArray#", [mj]) -> lenOf mj
  ("getSizeofSmallMutableArray#", [mj]) -> lenOf mj
  ("readArray#", [a, i]) -> readArr a i
  ("indexArray#", [a, i]) -> readArr a i
  ("readSmallArray#", [a, i]) -> readArr a i
  ("indexSmallArray#", [a, i]) -> readArr a i
  ("writeArray#", [a, i, v]) -> writeArr a i v
  ("writeSmallArray#", [a, i, v]) -> writeArr a i v
  ("unsafeFreezeArray#", [mj]) -> Right (PairIt, fst mj, snd mj)
  ("unsafeFreezeSmallArray#", [mj]) -> Right (PairIt, fst mj, snd mj)
  ("unsafeThawArray#", [mj]) -> Right (PairIt, fst mj, snd mj)
  ("unsafeThawSmallArray#", [mj]) -> Right (PairIt, fst mj, snd mj)
  -- GHC 9.14 slice shapes @(arr, off, len)@: 'freezeArray#'/
  -- 'thawArray#' and the mutable clones copy exactly that slice
  -- through 'GhcArray.Clone'; the one-argument spellings are the
  -- legacy whole-array kernel shape, kept as the 'Freeze' copy.
  ("freezeArray#", [a, o, n]) -> cloneArr a o n
  ("freezeSmallArray#", [a, o, n]) -> cloneArr a o n
  ("thawArray#", [a, o, n]) -> cloneArr a o n
  ("thawSmallArray#", [a, o, n]) -> cloneArr a o n
  ("cloneMutableArray#", [a, o, n]) -> cloneArr a o n
  ("cloneSmallMutableArray#", [a, o, n]) -> cloneArr a o n
  ("freezeArray#", [mj]) -> freezeArr mj
  ("freezeSmallArray#", [mj]) -> freezeArr mj
  ("thawArray#", [mj]) -> freezeArr mj
  ("thawSmallArray#", [mj]) -> freezeArr mj
  ("cloneMutableArray#", [mj]) -> freezeArr mj
  ("cloneSmallMutableArray#", [mj]) -> freezeArr mj
  ("copyArray#", [s, so, d, do_, n]) -> copyArr s so d do_ n
  ("copyMutableArray#", [s, so, d, do_, n]) -> copyArr s so d do_ n
  ("copySmallArray#", [s, so, d, do_, n]) -> copyArr s so d do_ n
  ("copySmallMutableArray#", [s, so, d, do_, n]) -> copyArr s so d do_ n
  ("setByteArray#", [(aty, acode), (oty, ocode), (lty, lcode)
      , (vty, vcode)]) -> do
    arr <- coerceTo (TClass byteArrayRef) (aty, acode)
    off <- coerceTo TInt64 (oty, ocode)
    len <- coerceTo TInt64 (lty, lcode)
    val <- coerceTo TInt64 (vty, vcode)
    Right (PairIt, TVoid, arr ++ off ++ len ++ val ++ [ICall byteArrayFill])
  -- See Note [ByteArray to Address Copies]: the non-overlapping
  -- spelling shares the overlap-safe blit.
  (copyOp, [(saty, sacode), (soty, socode)
      , (daty, dacode), (doty, docode), (nty, ncode)])
    | copyOp == "copyMutableByteArray#"
      || copyOp == "copyMutableByteArrayNonOverlapping#" -> do
    src <- coerceTo (TClass byteArrayRef) (saty, sacode)
    soff <- coerceTo TInt64 (soty, socode)
    dst <- coerceTo (TClass byteArrayRef) (daty, dacode)
    doff <- coerceTo TInt64 (doty, docode)
    n <- coerceTo TInt64 (nty, ncode)
    Right (PairIt, TVoid, src ++ soff ++ dst ++ doff ++ n
      ++ [ICall byteArrayCopy])
  ("newTVar#", [val]) ->
    directObj <$> typedCall "newTVar#" stmTVarNew [TObject] [val]
  ("readTVar#", [tv]) ->
    directObj <$> typedCall "readTVar#" stmTVarReadGlobal
      [TClass ghcTVarRef] [tv]
  ("readTVarIO#", [tv]) ->
    directObj <$> typedCall "readTVarIO#" stmTVarReadGlobal
      [TClass ghcTVarRef] [tv]
  ("writeTVar#", [tv, val]) ->
    directUnit <$> typedCall "writeTVar#" stmTVarWrite
      [TClass ghcTVarRef, TObject] [tv, val]
  -- The retry sentinel is a control signal, never a value: it must
  -- reach the enclosing 'atomically#'/'catchRetry#' discriminator as
  -- the raw 'HsExn' carrier (see Note [STM Transaction Boundaries]).
  -- Pairing it (the 'PairIt' value convention) would wrap it in a
  -- struct pair the discriminator reads as a pure value, silently
  -- disabling the discard-and-alternative/re-execute arms.
  ("retry#", []) ->
    Right (AlreadyPaired, TObject, [ICall stmTxnCurrent, ICall stmTxnRetry])
  ("raise#", [val]) -> raiseExn val
  ("raiseIO#", [val]) -> raiseExn val
  ("throw#", [val]) -> raiseExn val
  ("throwTo#", [_, val]) -> do
    exn <- boxToObject val
    Right (PairIt, TVoid, exn ++ [ICall maskEnqueue])
  -- See Note [Concurrency Core Lowering]: the single delivery
  -- primitive behind 'throwTo' and 'killThread'.
  ("killThread#", [_, val]) -> do
    exn <- boxToObject val
    Right (PairIt, TVoid, exn ++ [ICall maskEnqueue])
  -- See Note [Concurrency Core Lowering]: the duration rides
  -- 'Thread.Sleep' (microseconds clamped to whole milliseconds).
  ("delay#", [arg]) -> directUnit <$> ilThreadDelay arg
  ("yield#", []) -> Right (PairIt, TVoid, ilThreadYield)
  ("myThreadId#", []) ->
    directObj <$> typedCall "myThreadId#" threadCurrent [] []
  ("fork#", [action]) ->
    directObj <$> typedCall "fork#" rtsForkSite [TObject] [action]
  ("forkOn#", [_, action]) ->
    directObj <$> typedCall "forkOn#" rtsForkSite [TObject] [action]
  ("labelThread#", [_, _]) -> Right (PairIt, TVoid, [])
  ("isCurrentThreadBound#", []) ->
    Right (PairIt, TInt64, [ILdcI4 0, IConv ConvI8])
  ("mkWeak#", [key, val, fin]) -> do
    k <- boxToObject key
    v <- boxToObject val
    f <- boxToObject fin
    weak <- boxToObject (TClass hsWeakRef, k ++ v ++ f ++ [INewObj hsWeakNew])
    Right (PairIt, TObject, weak)
  ("mkWeakNoFinalizer#", [key, val]) -> do
    k <- boxToObject key
    v <- boxToObject val
    weak <- boxToObject (TClass hsWeakRef,
      k ++ v ++ [ILdNull] ++ [INewObj hsWeakNew])
    Right (PairIt, TObject, weak)
  -- 'deRefWeak#' is intercepted in 'lowerStatefulOp' (lane swap,
  -- see Note [deRefWeak Lane Order]).
  -- 'finalizeWeak#' is intercepted in 'lowerStatefulOp' (it needs
  -- the Pap host and fresh slots; see 'lowerFinalizeWeak').
  ("makeHaskellWeak#", [key, val, fin]) -> do
    k <- boxToObject key
    v <- boxToObject val
    f <- boxToObject fin
    weak <- boxToObject (TClass hsWeakRef, k ++ v ++ f ++ [INewObj hsWeakNew])
    Right (PairIt, TObject, weak)
  ("makeHaskellWeak#", [key, val]) -> do
    k <- boxToObject key
    v <- boxToObject val
    weak <- boxToObject (TClass hsWeakRef,
      k ++ v ++ [ILdNull] ++ [INewObj hsWeakNew])
    Right (PairIt, TObject, weak)
  ("gcHandleAlloc#", [target, pinned]) -> do
    t <- boxToObject target
    p <- case pinned of
      (TInt32, pcode) -> Right pcode
      (_, pcode) -> Right (pcode ++ [IConv ConvI4])
    h <- boxToObject (TClass hsGcHandleRef, t ++ p ++ [ICall gcHandleAlloc])
    Right (PairIt, TObject, h)
  ("gcHandleTarget#", [(ty, code)]) -> do
    h <- coerceTo (TClass hsGcHandleRef) (ty, code)
    Right (PairIt, TObject, h ++ [ICall gcHandleTargetOf])
  ("gcHandleFree#", [(ty, code)]) -> do
    h <- coerceTo (TClass hsGcHandleRef) (ty, code)
    Right (PairIt, TVoid, h ++ [ICall gcHandleFree])
  ("makeStablePtr#", [val]) ->
    directObj <$> typedCall "makeStablePtr#" stableNew [TObject] [val]
  ("deRefStablePtr#", [sp]) ->
    directObj <$> typedCall "deRefStablePtr#" stableDeRef
      [TClass hsStablePtrRef] [sp]
  ("freeStablePtr#", [sp]) ->
    directUnit <$> typedCall "freeStablePtr#" stableFree
      [TClass hsStablePtrRef] [sp]
  ("stablePtrToInt#", [sp]) ->
    directWord . (++ [IConv ConvI8]) <$> typedCall "stablePtrToInt#"
      stableKeyOf [TClass hsStablePtrRef] [sp]
  ("bigNatFromWord#", [w]) -> bnFrom w
  ("bigNatFromWord64#", [w]) -> bnFrom w
  ("bigNatFromWord2#", [hi, lo]) -> fromWord2 hi lo
  ("bigNatZero#", []) -> bnConst 0
  ("bigNatOne#", []) -> bnConst 1
  ("bigNatAddWord#", [b, w]) -> bnWordOp bigNatAdd b w
  ("bigNatSubWordUnsafe#", [b, w]) -> bnWordOp bigNatSub b w
  ("bigNatMulWord#", [b, w]) -> bnWordOp bigNatMul b w
  ("bigNatQuotWord#", [b, w]) -> bnWordOp bigNatQuot b w
  ("bigNatRemWord#", [b, w]) -> bnWordRem b w
  ("bigNatQuotRemWord#", [b, w]) -> bnQuotRemWord b w
  ("bigNatQuotRem#", [a, b]) -> bnPairOp bigNatQuotRem a b
  ("integerQuotRem#", [a, b]) -> bnPairOp bigNatQuotRem a b
  ("naturalQuotRem#", [a, b]) -> bnPairOp bigNatQuotRem a b
  ("integerDivMod#", [a, b]) -> bnPairOp bigNatDivMod a b
  ("bigNatEq#", [a, b]) -> bnCmp a b [ILdcI4 0, ICeq]
  ("bigNatNe#", [a, b]) -> bnCmp a b [ILdcI4 0, ICeq, ILdcI4 1, IXor]
  ("bigNatLt#", [a, b]) -> bnCmp a b [ILdcI4 0, IClt]
  ("bigNatLe#", [a, b]) -> bnCmp a b [ILdcI4 1, IClt]
  ("bigNatGt#", [a, b]) -> bnCmp a b [ILdcI4 0, ICgt]
  ("bigNatGe#", [a, b]) -> bnCmp a b [ILdcI4 0, IClt, ILdcI4 1, IXor]
  ("integerEq#", [a, b]) -> bnCmp a b [ILdcI4 0, ICeq]
  ("integerNe#", [a, b]) -> bnCmp a b [ILdcI4 0, ICeq, ILdcI4 1, IXor]
  ("integerLt#", [a, b]) -> bnCmp a b [ILdcI4 0, IClt]
  ("integerLe#", [a, b]) -> bnCmp a b [ILdcI4 1, IClt]
  ("integerGt#", [a, b]) -> bnCmp a b [ILdcI4 0, ICgt]
  ("integerGe#", [a, b]) -> bnCmp a b [ILdcI4 0, IClt, ILdcI4 1, IXor]
  ("naturalEq#", [a, b]) -> bnCmp a b [ILdcI4 0, ICeq]
  ("naturalNe#", [a, b]) -> bnCmp a b [ILdcI4 0, ICeq, ILdcI4 1, IXor]
  ("naturalLt#", [a, b]) -> bnCmp a b [ILdcI4 0, IClt]
  ("naturalLe#", [a, b]) -> bnCmp a b [ILdcI4 1, IClt]
  ("naturalGt#", [a, b]) -> bnCmp a b [ILdcI4 0, ICgt]
  ("naturalGe#", [a, b]) -> bnCmp a b [ILdcI4 0, IClt, ILdcI4 1, IXor]
  ("eqInteger#", [a, b]) -> bnCmp a b [ILdcI4 0, ICeq]
  ("neqInteger#", [a, b]) -> bnCmp a b [ILdcI4 0, ICeq, ILdcI4 1, IXor]
  ("ltInteger#", [a, b]) -> bnCmp a b [ILdcI4 0, IClt]
  ("leInteger#", [a, b]) -> bnCmp a b [ILdcI4 1, IClt]
  ("gtInteger#", [a, b]) -> bnCmp a b [ILdcI4 0, ICgt]
  ("geInteger#", [a, b]) -> bnCmp a b [ILdcI4 0, IClt, ILdcI4 1, IXor]
  ("bigNatCompareWord#", [b, w]) -> bnCmpWord b w []
  ("bigNatEqWord#", [b, w]) -> bnCmpWord b w [ILdcI4 0, ICeq]
  ("bigNatGtWord#", [b, w]) -> bnCmpWord b w [ILdcI4 0, ICgt]
  ("bigNatLeWord#", [b, w]) -> bnCmpWord b w [ILdcI4 1, IClt]
  ("bigNatShiftL#", [b, i]) -> bnShift bigNatShiftL b i
  ("bigNatShiftR#", [b, i]) -> bnShift bigNatShiftR b i
  ("bigNatShiftRNeg#", [b, i]) -> bnShift bigNatShiftR b i
  ("integerShiftL#", [b, i]) -> bnShift bigNatShiftL b i
  ("integerShiftR#", [b, i]) -> bnShift bigNatShiftR b i
  ("naturalShiftL#", [b, i]) -> bnShift bigNatShiftL b i
  ("naturalShiftR#", [b, i]) -> bnShift bigNatShiftR b i
  ("bigNatAndWord#", [b, w]) -> bnWordOp bigNatAnd b w
  ("bigNatAndInt#", [b, w]) -> bnWordOp bigNatAnd b w
  ("bigNatOrWord#", [b, w]) -> bnWordOp bigNatOr b w
  ("bigNatXorWord#", [b, w]) -> bnWordOp bigNatXor b w
  ("bigNatAndNotWord#", [b, w]) -> bnAndNot b w
  ("bigNatTestBit#", [b, i]) -> bnTestBit b i
  ("bigNatBit#", [i]) -> bnBit i
  ("bigNatSetBit#", [b, i]) -> bnSetBit b i
  ("bigNatClearBit#", [b, i]) -> bnClearBit b i
  ("bigNatComplementBit#", [b, i]) -> bnComplementBit b i
  ("bigNatIsZero#", [b]) -> bnIsConst b 0
  ("bigNatIsOne#", [b]) -> bnIsConst b 1
  ("bigNatIsTwo#", [b]) -> bnIsConst b 2
  ("bigNatToWord#", [b]) -> bnToWord b
  ("bigNatToWord64#", [b]) -> bnToWord b
  ("bigNatToInt#", [b]) -> bnToWord b
  ("bigNatIndex#", [b, i]) -> bnIndex b i
  ("bigNatGcdWord#", [b, w]) -> bnWordOp bigNatGcd b w
  ("bigNatLcmWord#", [b, w]) -> bnLcm b w
  ("bigNatLcmWordWord#", [a, b]) -> bnLcmFull a b
  ("bigNatPowModWord#", [b, e, m]) -> bnPowModWord b e m
  ("integerPowMod#", [b, e, m]) -> bnPowMod b e m
  ("integerToDouble#", [b]) -> bnToDouble b
  ("integerToFloat#", [b]) -> bnToFloat b
  ("naturalToDouble#", [b]) -> bnToDouble b
  ("naturalToFloat#", [b]) -> bnToFloat b
  ("integerFromWord#", [w]) -> bnFrom w
  ("integerFromInt#", [w]) -> bnFrom w
  ("integerFromInt64#", [w]) -> bnFrom w
  ("integerFromWord64#", [w]) -> bnFrom w
  ("naturalFromWord#", [w]) -> bnFrom w
  ("wordToNatural#", [w]) -> bnFrom w
  ("naturalFromWord2#", [hi, lo]) -> fromWord2 hi lo
  ("integerFromWordNeg#", [w]) -> bnNegFrom w
  ("integerFromBigNat#", [b]) -> bnPass b
  ("integerFromBigNatNeg#", [b]) -> bnNeg b
  ("naturalFromBigNat#", [b]) -> bnPass b
  ("naturalToBigNat#", [b]) -> bnPass b
  ("integerToInt#", [b]) -> bnToWord b
  ("integerToWord#", [b]) -> bnToWord b
  ("integerToInt64#", [b]) -> bnToWord b
  ("integerToWord64#", [b]) -> bnToWord b
  ("naturalToWord#", [b]) -> bnToWord b
  ("clrBigNatShow#", [b]) ->
    directObj <$> typedCall "clrBigNatShow#" bigNatShow
      [TClass ghcBigNatRef] [b]
  (n, [a, i]) | Just lane <- lookupElemLane n
                , elOp lane == ElRead
                , not (isAddrElemOp lane) -> do
    (ty, code) <- lowerElemRead lane a i
    Right (boxElemRead ty code)
  (n, [a, i, v]) | Just lane <- lookupElemLane n
                   , elOp lane == ElWrite
                   , not (isAddrElemOp lane) ->
    directUnit <$> lowerElemWrite lane a i v
  _ -> Left ("primop arity mismatch: " ++ primop)
  where
    -- | Box an already-lowered word into the direct value lane.
    directBoxed :: [CilInstr] -> (PairMode, CilType, [CilInstr])
    directBoxed code = (PairIt, TObject, code)
    -- | Unit results pair under the kernel convention.
    directUnit :: [CilInstr] -> (PairMode, CilType, [CilInstr])
    directUnit code = (PairIt, TVoid, code)
    -- | Array length (int32 RTS lane) widened to the @Int#@ lane.
    lenOf :: (CilType, [CilInstr]) -> Either String (PairMode, CilType, [CilInstr])
    lenOf mj = directWord . (++ [IConv ConvI8]) <$>
      typedCall "sizeofArray#" ghcArrayLen [TClass ghcArrayRef] [mj]
    -- | Object-array element load.
    readArr :: (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    readArr a i = directObj <$>
      typedCall "readArray#" ghcArrayGet [TClass ghcArrayRef, TInt64] [a, i]
    -- | Object-array element store.
    writeArr :: (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    writeArr a i v = directUnit <$>
      typedCall "writeArray#" ghcArraySet
        [TClass ghcArrayRef, TInt64, TObject] [a, i, v]
    -- | Copying freeze\/thaw\/clone through the RTS copy.
    freezeArr :: (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    freezeArr mj = directObj <$> typedCall "freezeArray#"
      ghcArrayFreeze [TClass ghcArrayRef] [mj]
    -- | Slice clone through 'GhcArray.Clone' @(src, off, len)@.
    cloneArr :: (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    cloneArr a o n = directObj <$> typedCall "cloneArray# slice"
      ghcArrayClone [TClass ghcArrayRef, TInt64, TInt64] [a, o, n]
    -- | Object-array blit with word lanes.
    copyArr :: (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    copyArr s so d do_ n = do
      src <- coerceTo (TClass ghcArrayRef) s
      soff <- coerceTo TInt64 so
      dst <- coerceTo (TClass ghcArrayRef) d
      doff <- coerceTo TInt64 do_
      len <- coerceTo TInt64 n
      Right (PairIt, TVoid, src ++ soff ++ dst ++ doff ++ len
        ++ [ICall ghcArrayCopy])
    -- | Raise: revert the current update frame, then wrap the payload
    -- in an 'HsExn' value the cooperative 'catch#' unwinder tests for.
    raiseExn :: (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    raiseExn val = do
      exn <- boxToObject val
      payload <- boxToObject (TClass hsExnRef,
        [ICall updateRevertCurrent] ++ exn ++ [ICall hsExnNew])
      Right (AlreadyPaired, TObject, payload)
    -- | Lift a word lane into a 'GhcBigNat' carrier.
    liftWord :: (CilType, [CilInstr]) -> Either String [CilInstr]
    liftWord w = typedCall "bigNatFromWord#" bigNatFromInt64 [TInt64] [w]
    -- | Word\/int to carrier.
    bnFrom :: (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnFrom w = directObj <$> liftWord w
    -- | Small constant carrier.
    bnConst :: Integer -> Either String (PairMode, CilType, [CilInstr])
    bnConst n = directObj <$> typedCall "bigNatConst" bigNatFromInt64
      [TInt64] [(TInt64, [ILdcI8 (fromInteger n)])]
    -- | Carrier\/word arithmetic through the RTS binary operation.
    bnWordOp :: CallSite -> (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnWordOp site b w = do
      wb <- liftWord w
      directObj <$> typedCall "bigNatWordOp" site
        [TClass ghcBigNatRef, TClass ghcBigNatRef]
        [b, (TClass ghcBigNatRef, wb)]
    -- | Word remainder: truncate the carrier remainder.
    bnWordRem :: (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnWordRem b w = do
      wb <- liftWord w
      r <- typedCall "bigNatRemWord#" bigNatRem
        [TClass ghcBigNatRef, TClass ghcBigNatRef]
        [b, (TClass ghcBigNatRef, wb)]
      directWord <$> typedCall "bigNatRemWord#" bigNatToInt64
        [TClass ghcBigNatRef] [(TClass ghcBigNatRef, r)]
    -- | Word quot\/rem pair.
    bnQuotRemWord :: (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnQuotRemWord b w = do
      wb <- liftWord w
      q <- typedCall "bigNatQuotRemWord#" bigNatQuot
        [TClass ghcBigNatRef, TClass ghcBigNatRef]
        [b, (TClass ghcBigNatRef, wb)]
      r <- typedCall "bigNatQuotRemWord#" bigNatRem
        [TClass ghcBigNatRef, TClass ghcBigNatRef]
        [b, (TClass ghcBigNatRef, wb)]
      rw <- typedCall "bigNatQuotRemWord#" bigNatToInt64
        [TClass ghcBigNatRef] [(TClass ghcBigNatRef, r)]
      qb <- boxToObject (TClass ghcBigNatRef, q)
      rb <- boxToObject (TInt64, rw)
      Right (AlreadyPaired, TObject, qb ++ rb
        ++ [INewObj valueTuple2Ctor])
    -- | Carrier pair through the RTS pair operation.
    bnPairOp :: CallSite -> (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnPairOp site a b = do
      code <- typedCall "bigNatPairOp" site
        [TClass ghcBigNatRef, TClass ghcBigNatRef] [a, b]
      Right (AlreadyPaired, TObject, code)
    -- | Carrier comparison plus an @int32@ predicate suffix.
    bnCmp :: (CilType, [CilInstr]) -> (CilType, [CilInstr]) -> [CilInstr]
      -> Either String (PairMode, CilType, [CilInstr])
    bnCmp a b suffix = do
      c <- typedCall "bigNatCmp" bigNatCmp
        [TClass ghcBigNatRef, TClass ghcBigNatRef] [a, b]
      Right (PairIt, TInt64, c ++ suffix ++ [IConv ConvI8])
    -- | Carrier\/word comparison.
    bnCmpWord :: (CilType, [CilInstr]) -> (CilType, [CilInstr]) -> [CilInstr]
      -> Either String (PairMode, CilType, [CilInstr])
    bnCmpWord b w suffix = do
      wb <- liftWord w
      c <- typedCall "bigNatCmpWord" bigNatCmp
        [TClass ghcBigNatRef, TClass ghcBigNatRef]
        [b, (TClass ghcBigNatRef, wb)]
      Right (PairIt, TInt64, c ++ suffix ++ [IConv ConvI8])
    -- | Carrier shift.
    bnShift :: CallSite -> (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnShift site b i = directObj <$> typedCall "bigNatShift"
      site [TClass ghcBigNatRef, TInt64] [b, i]
    -- | Single-bit probe: @(b >> i) & 1@.
    bnTestBit :: (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnTestBit b i = do
      sh <- typedCall "bigNatTestBit#" bigNatShiftR
        [TClass ghcBigNatRef, TInt64] [b, i]
      w <- typedCall "bigNatTestBit#" bigNatToInt64
        [TClass ghcBigNatRef] [(TClass ghcBigNatRef, sh)]
      Right (PairIt, TInt64, w ++ [ILdcI8 1, IAnd])
    -- | @2 ^ i@ carrier.
    bnBit :: (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnBit i = do
      one <- liftWord (TInt64, [ILdcI8 1])
      directObj <$> typedCall "bigNatBit#" bigNatShiftL
        [TClass ghcBigNatRef, TInt64] [(TClass ghcBigNatRef, one), i]
    -- | Bit set\/clear\/complement through 'Or'\/'Xor'.
    bnSetBit :: (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnSetBit b i = do
      bit <- bnBitCode i
      directObj <$> typedCall "bigNatSetBit#" bigNatOr
        [TClass ghcBigNatRef, TClass ghcBigNatRef] [b, (TClass ghcBigNatRef, bit)]
    bnClearBit :: (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnClearBit b i = do
      bit <- bnBitCode i
      o <- typedCall "bigNatClearBit#" bigNatOr
        [TClass ghcBigNatRef, TClass ghcBigNatRef] [b, (TClass ghcBigNatRef, bit)]
      directObj <$> typedCall "bigNatClearBit#" bigNatXor
        [TClass ghcBigNatRef, TClass ghcBigNatRef]
        [(TClass ghcBigNatRef, o), (TClass ghcBigNatRef, bit)]
    bnComplementBit :: (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnComplementBit b i = do
      bit <- bnBitCode i
      directObj <$> typedCall "bigNatComplementBit#" bigNatXor
        [TClass ghcBigNatRef, TClass ghcBigNatRef] [b, (TClass ghcBigNatRef, bit)]
    bnBitCode :: (CilType, [CilInstr]) -> Either String [CilInstr]
    bnBitCode i = do
      one <- liftWord (TInt64, [ILdcI8 1])
      typedCall "bigNatBit#" bigNatShiftL
        [TClass ghcBigNatRef, TInt64] [(TClass ghcBigNatRef, one), i]
    -- | @a & ~w == (a | w) ^ w@.
    bnAndNot :: (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnAndNot b w = do
      wb <- liftWord w
      o <- typedCall "bigNatAndNotWord#" bigNatOr
        [TClass ghcBigNatRef, TClass ghcBigNatRef]
        [b, (TClass ghcBigNatRef, wb)]
      directObj <$> typedCall "bigNatAndNotWord#" bigNatXor
        [TClass ghcBigNatRef, TClass ghcBigNatRef]
        [(TClass ghcBigNatRef, o), (TClass ghcBigNatRef, wb)]
    -- | Constant comparison.
    bnIsConst :: (CilType, [CilInstr]) -> Integer
      -> Either String (PairMode, CilType, [CilInstr])
    bnIsConst b n = do
      cb <- typedCall "bigNatIsConst" bigNatFromInt64
        [TInt64] [(TInt64, [ILdcI8 (fromInteger n)])]
      bnCmp b (TClass ghcBigNatRef, cb) [ILdcI4 0, ICeq]
    -- | Truncate to the word lane.
    bnToWord :: (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnToWord b = directWord <$> typedCall "bigNatToWord" bigNatToInt64
      [TClass ghcBigNatRef] [b]
    -- | Limb index: @(b >> (i * 64)) & (2^64 - 1)@ truncated.
    bnIndex :: (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnIndex b i = do
      n <- coerceTo TInt64 i
      sh <- typedCall "bigNatIndex#" bigNatShiftR
        [TClass ghcBigNatRef, TInt64]
        [b, (TInt64, n ++ [ILdcI8 64, IMul])]
      bnToWord (TClass ghcBigNatRef, sh)
    -- | @lcm(a, w) = a * w \/ gcd(a, w)@.
    bnLcm :: (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnLcm b w = do
      wb <- liftWord w
      g <- typedCall "bigNatLcmWord#" bigNatGcd
        [TClass ghcBigNatRef, TClass ghcBigNatRef]
        [b, (TClass ghcBigNatRef, wb)]
      p <- typedCall "bigNatLcmWord#" bigNatMul
        [TClass ghcBigNatRef, TClass ghcBigNatRef]
        [b, (TClass ghcBigNatRef, wb)]
      directObj <$> typedCall "bigNatLcmWord#" bigNatQuot
        [TClass ghcBigNatRef, TClass ghcBigNatRef]
        [(TClass ghcBigNatRef, p), (TClass ghcBigNatRef, g)]
    bnLcmFull :: (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnLcmFull a b = do
      g <- typedCall "bigNatLcmWordWord#" bigNatGcd
        [TClass ghcBigNatRef, TClass ghcBigNatRef] [a, b]
      p <- typedCall "bigNatLcmWordWord#" bigNatMul
        [TClass ghcBigNatRef, TClass ghcBigNatRef] [a, b]
      directObj <$> typedCall "bigNatLcmWordWord#" bigNatQuot
        [TClass ghcBigNatRef, TClass ghcBigNatRef]
        [(TClass ghcBigNatRef, p), (TClass ghcBigNatRef, g)]
    -- | Modular exponentiation.
    bnPowModWord :: (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnPowModWord b e m = do
      eb <- liftWord e
      mb <- liftWord m
      directObj <$> typedCall "bigNatPowModWord#" bigNatPowMod
        [TClass ghcBigNatRef, TClass ghcBigNatRef, TClass ghcBigNatRef]
        [b, (TClass ghcBigNatRef, eb), (TClass ghcBigNatRef, mb)]
    bnPowMod :: (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnPowMod b e m = directObj <$> typedCall "integerPowMod#"
      bigNatPowMod
      [TClass ghcBigNatRef, TClass ghcBigNatRef, TClass ghcBigNatRef] [b, e, m]
    -- | Truncating conversions to floating lanes.
    bnToDouble :: (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnToDouble b = do
      code <- typedCall "bigNatToDouble" bigNatToDouble
        [TClass ghcBigNatRef] [b]
      Right (PairIt, TFloat64, code)
    bnToFloat :: (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnToFloat b = do
      code <- typedCall "bigNatToFloat" bigNatToDouble
        [TClass ghcBigNatRef] [b]
      Right (PairIt, TFloat64, code ++ [IConv ConvR4])
    -- | Negation through @0 - x@.
    bnNegFrom :: (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnNegFrom w = do
      wb <- liftWord w
      z <- typedCall "integerFromWordNeg#" bigNatFromInt64
        [TInt64] [(TInt64, [ILdcI8 0])]
      directObj <$> typedCall "integerFromWordNeg#" bigNatSub
        [TClass ghcBigNatRef, TClass ghcBigNatRef]
        [(TClass ghcBigNatRef, z), (TClass ghcBigNatRef, wb)]
    bnNeg :: (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnNeg b = do
      z <- typedCall "integerFromBigNatNeg#" bigNatFromInt64
        [TInt64] [(TInt64, [ILdcI8 0])]
      directObj <$> typedCall "integerFromBigNatNeg#" bigNatSub
        [TClass ghcBigNatRef, TClass ghcBigNatRef]
        [(TClass ghcBigNatRef, z), b]
    -- | Same-carrier conversion is the identity.
    bnPass :: (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    bnPass v = Right (PairIt, fst v, snd v)
    -- | Two-word assembly @(hi, lo)@: @lo + (hi << 64)@.
    fromWord2 :: (CilType, [CilInstr]) -> (CilType, [CilInstr])
      -> Either String (PairMode, CilType, [CilInstr])
    fromWord2 hi lo = do
      hb <- liftWord hi
      sh <- typedCall "bigNatFromWord2#" bigNatShiftL
        [TClass ghcBigNatRef, TInt64]
        [(TClass ghcBigNatRef, hb), (TInt64, [ILdcI8 64])]
      lb <- liftWord lo
      directObj <$> typedCall "bigNatFromWord2#" bigNatAdd
        [TClass ghcBigNatRef, TClass ghcBigNatRef]
        [(TClass ghcBigNatRef, sh), (TClass ghcBigNatRef, lb)]

-- | Read one word\/byte lane and box it.
readWordOp :: CallSite -> CilType -> [CilInstr] -> CilType -> [CilInstr]
  -> Either String [CilInstr]
readWordOp site aty acode ity icode = do
  arr <- coerceTo (TClass byteArrayRef) (aty, acode)
  i <- coerceTo TInt64 (ity, icode)
  boxToObject (TInt64, arr ++ i ++ [ICall site])

-- | Write one word\/byte lane.
writeWordOp :: CallSite -> CilType -> [CilInstr] -> CilType -> [CilInstr]
  -> CilType -> [CilInstr] -> Either String [CilInstr]
writeWordOp site aty acode ity icode vty vcode = do
  arr <- coerceTo (TClass byteArrayRef) (aty, acode)
  i <- coerceTo TInt64 (ity, icode)
  v <- coerceTo TInt64 (vty, vcode)
  Right (arr ++ i ++ v ++ [ICall site])

-- | Atomic read-modify-write over the word lane (See Note [Atomic
-- IntArray Read-Modify-Write]): box the previously stored value for
-- the pair result, then rewrite the cell through a re-read plus the
-- ALU operator sequence.
fetchAlu :: [CilInstr]
  -> (CilType, [CilInstr]) -> (CilType, [CilInstr])
  -> (CilType, [CilInstr])
  -> Either String (PairMode, CilType, [CilInstr])
fetchAlu ops (aty, acode) (ity, icode) (vty, vcode) = do
  arr <- coerceTo (TClass byteArrayRef) (aty, acode)
  i <- coerceTo TInt64 (ity, icode)
  v <- coerceTo TInt64 (vty, vcode)
  old <- boxToObject (TInt64, arr ++ i ++ [ICall byteArrayGetWord])
  let upd = arr ++ i ++ arr ++ i ++ [ICall byteArrayGetWord]
        ++ v ++ ops ++ [ICall byteArraySetWord]
  Right (PairIt, TObject, old ++ upd)

-- | Interlocked read-modify-write over the word lane (See Note
-- [Atomic IntArray Read-Modify-Write]): one @AtomicFetch@ call whose
-- operator code is 0 add, 1 sub, 2 and, 3 or, 4 xor, 5 nand, and
-- whose result is the previously stored word, boxed for the pair.
fetchAtomic :: Int
  -> (CilType, [CilInstr]) -> (CilType, [CilInstr])
  -> (CilType, [CilInstr])
  -> Either String (PairMode, CilType, [CilInstr])
fetchAtomic opc (aty, acode) (ity, icode) (vty, vcode) = do
  arr <- coerceTo (TClass byteArrayRef) (aty, acode)
  i <- coerceTo TInt64 (ity, icode)
  v <- coerceTo TInt64 (vty, vcode)
  old <- boxToObject (TInt64,
    arr ++ i ++ [ILdcI4 (fromIntegral opc)] ++ v
      ++ [ICall byteArrayAtomicFetch])
  Right (PairIt, TObject, old)

-- | Call a static RTS method, coercing each argument to its declared
-- parameter type.
typedCall :: String -> CallSite -> [CilType] -> [(CilType, [CilInstr])]
  -> Either String [CilInstr]
typedCall primop site wants vals
  | length wants == length vals = do
      parts <- mapM (uncurry coerceTo) (zip wants vals)
      Right (concat parts ++ [ICall site])
  | otherwise = Left ("primop arity mismatch: " ++ primop)

-- | Direct object result (pairs under the kernel convention).
directObj :: [CilInstr] -> (PairMode, CilType, [CilInstr])
directObj code = (PairIt, TObject, code)

-- | Box one element-lane read into the pair result (see Note
-- [Unboxed Element Lanes]): integer lanes ride unboxed, 'Char#' and
-- floating lanes ride their representation lanes, and address/stable
-- lanes ride boxed.
boxElemRead :: CilType -> [CilInstr] -> (PairMode, CilType, [CilInstr])
boxElemRead TInt32 code = (PairIt, TInt32, code)
boxElemRead TFloat64 code = (PairIt, TFloat64, code)
boxElemRead TObject code = (PairIt, TObject, code)
boxElemRead _ code = (PairIt, TInt64, code)

-- | Direct unboxed-word result.
directWord :: [CilInstr] -> (PairMode, CilType, [CilInstr])
directWord code = (PairIt, TInt64, code)

-- Note [Unboxed Element Lanes]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC 9.14 numeric and text code indexes unboxed arrays at every
-- element width: 'Char#', 'WideChar#', 'Double#', 'Float#',
-- 'Int8/16/32/64#', 'Word16/32/64#', 'Addr#', and 'StablePtr#', over
-- frozen 'ByteArray#' ('index*'), mutable 'MutableByteArray#'
-- ('read*'/'write*'), absolute byte offsets ('*Word8ArrayAs*'), and
-- address-relative offsets ('*OffAddr*', including the absolute
-- '*Word8OffAddrAs*' family). The boot-corpus census counts the
-- 'indexWord8OffAddr#' (124), 'writeWord8OffAddr#' (91),
-- 'readWord8OffAddr#' (74), 'indexCharArray#', and 'indexDoubleArray#'
-- sites in 'CString'-style loops, 'Float' rendering, and unboxed
-- vectors: the whole 'AccessOps' family is admitted here (except the
-- SIMD 'X16#'/'X2#' vector lanes, which need vector-lane rep
-- support), never per-use. The array-indexed sub-word CAS family
-- lowers through the same lanes (See Note [Sub-word Array
-- Compare-and-Swap]). The address-relative sub-word family stays
-- refused (See Note [Atomic Address Read-Modify-Write]).
--
-- Every lane shares one core. Width-8 lanes use the word-indexed
-- 'GetWord'/'SetWord' RTS methods (scaled indices pass through;
-- byte offsets shift right by three, exact under GHC's word
-- alignment of 8-byte elements); the object lanes use
-- 'GetObj'/'SetObj' the same way. All other widths use the
-- unaligned-safe byte-offset 'GetWord32U'/'SetWord32U' and
-- 'GetByte'/'SetByte' methods with the scaled offset (@width *
-- index@ for array lanes, the raw index for absolute lanes).
-- Sub-word reads mask and sign- or zero-extend; sub-word writes
-- narrower than 32 bits read-modify-write their aligned word with
-- stack-only juggling (single-capability exact, like
-- 'fetchAddIntArray#'). 'Float#'/'Double#' lanes bit-cast through
-- the exact 'BitConverter' sites; 'Char#'/'WideChar#' lanes ride the
-- zero-extended 32-bit word. Bypass defects fixed alongside: the
-- pre-existing pure 'indexIntArray#'/'indexWordArray#'/
-- 'indexWord8Array#' arms applied 'unbox.any' to an already-unboxed
-- value lane, which CoreCLR rejects (the simulator passes it
-- through); the spurious unbox is gone.

-- | Addressing mode of a byte-addressable element lane (see Note
-- [Unboxed Element Lanes]).
data ElemSrc = ElArray | ElAsWord8 | ElOffAddr | ElOffAddrAs
  deriving (Eq, Show)

-- | Operation of a byte-addressable element lane.
data ElemOp = ElIndex | ElRead | ElWrite
  deriving (Eq, Show)

-- | Value representation of a byte-addressable element lane.
data ElemRep = ElInt | ElWord | ElChar | ElFloat | ElDouble | ElAddr | ElStable
  deriving (Eq, Show)

-- | One byte-addressable element lane: width in bytes, sub-word
-- signedness, value representation, addressing, and operation.
data ElemLane = ElemLane
  { elWidth :: Int
  , elRep :: ElemRep
  , elSrc :: ElemSrc
  , elOp :: ElemOp
  } deriving (Eq, Show)

-- | Element families with their widths, representations, and
-- addressing modes. Signedness rides the representation: 'ElInt'
-- lanes sign-extend, every other lane zero-extends. 'Int'/'Word' scaled lanes already exist
-- ('indexIntArray#' and friends); 'Word8' scaled lanes already
-- exist, so only the two address-relative rows ('OffAddr' and the
-- 'As' family) are generated for it.
elemSpecs :: [(String, Int, ElemRep, [ElemSrc])]
elemSpecs =
  [ ("Char", 4, ElChar, [ElArray, ElAsWord8, ElOffAddr, ElOffAddrAs])
  , ("WideChar", 4, ElChar, [ElArray, ElAsWord8, ElOffAddr, ElOffAddrAs])
  , ("Double", 8, ElDouble, [ElArray, ElAsWord8, ElOffAddr, ElOffAddrAs])
  , ("Float", 4, ElFloat, [ElArray, ElAsWord8, ElOffAddr, ElOffAddrAs])
  , ("Int8", 1, ElInt, [ElArray, ElOffAddr])
  , ("Int16", 2, ElInt, [ElArray, ElAsWord8, ElOffAddr, ElOffAddrAs])
  , ("Word16", 2, ElWord, [ElArray, ElAsWord8, ElOffAddr, ElOffAddrAs])
  , ("Int32", 4, ElInt, [ElArray, ElAsWord8, ElOffAddr, ElOffAddrAs])
  , ("Word32", 4, ElWord, [ElArray, ElAsWord8, ElOffAddr, ElOffAddrAs])
  , ("Int64", 8, ElInt, [ElArray, ElAsWord8, ElOffAddr, ElOffAddrAs])
  , ("Word64", 8, ElWord, [ElArray, ElAsWord8, ElOffAddr, ElOffAddrAs])
  , ("Int", 8, ElInt, [ElOffAddr])
  , ("Word", 8, ElWord, [ElOffAddr])
  , ("Word8", 1, ElWord, [ElOffAddr, ElOffAddrAs])
  , ("Addr", 8, ElAddr, [ElArray, ElAsWord8, ElOffAddr, ElOffAddrAs])
  , ("StablePtr", 8, ElStable, [ElArray, ElAsWord8, ElOffAddr, ElOffAddrAs])
  ]

-- | Primop spelling for one lane operation.
elemName :: ElemOp -> ElemSrc -> String -> String
elemName op src stem = prefix ++ middle
  where
    prefix = case op of
      ElIndex -> "index"
      ElRead -> "read"
      ElWrite -> "write"
    middle = case src of
      ElArray -> stem ++ "Array#"
      ElAsWord8 -> "Word8ArrayAs" ++ stem ++ "#"
      ElOffAddr -> stem ++ "OffAddr#"
      ElOffAddrAs -> "Word8OffAddrAs" ++ stem ++ "#"

-- | Full lane table over every family, addressing mode, and
-- operation (see Note [Unboxed Element Lanes]).
elemLaneTable :: [(String, ElemLane)]
elemLaneTable =
  [ (elemName op src stem, ElemLane w r src op)
  | (stem, w, r, srcs) <- elemSpecs
  , src <- srcs
  , op <- [ElIndex, ElRead, ElWrite]
  ]

-- | Look up one lane by primop spelling.
lookupElemLane :: String -> Maybe ElemLane
lookupElemLane name = lookup name elemLaneTable

-- | True for stateful (read/write) lanes that lower without an
-- 'Addr#' operand (see Note [Unboxed Element Lanes]).
isStatefulElemOp :: String -> Bool
isStatefulElemOp name = case lookupElemLane name of
  Just lane -> elOp lane /= ElIndex && isArrayLane lane
  Nothing -> False
  where
    isArrayLane lane = elSrc lane == ElArray || elSrc lane == ElAsWord8

-- | True for pure (index) lanes that lower without an 'Addr#'
-- operand (see Note [Unboxed Element Lanes]).
isPureElemOp :: String -> Bool
isPureElemOp name = case lookupElemLane name of
  Just lane -> elOp lane == ElIndex && isArrayLane lane
  Nothing -> False
  where
    isArrayLane lane = elSrc lane == ElArray || elSrc lane == ElAsWord8

-- | True for address-relative lanes, which need 'Addr#'
-- decomposition (see Note [Pointer Arithmetic on Interior
-- Addresses]).
isAddrElemOp :: ElemLane -> Bool
isAddrElemOp lane = elSrc lane == ElOffAddr || elSrc lane == ElOffAddrAs

-- | Raw read code for one element lane from lowered array and
-- index/offset codes (see Note [Unboxed Element Lanes]). Leaves the
-- representation lane: 'TInt64' for integer lanes, 'TInt32' for
-- 'Char#', 'TFloat64' for floating lanes, 'TObject' for address and
-- stable lanes.
lowerElemRead :: ElemLane -> (CilType, [CilInstr]) -> (CilType, [CilInstr])
  -> Either String (CilType, [CilInstr])
lowerElemRead lane (aty, acode) (ity, icode) = do
  arr <- coerceTo (TClass byteArrayRef) (aty, acode)
  i <- coerceTo TInt64 (ity, icode)
  elemReadCode lane arr (laneSub lane i)

-- | RTS sub-index for one lane from index/offset code: the scaled or
-- absolute byte offset, a word index for width-8 lanes, or an
-- element index for object lanes (see Note [Unboxed Element
-- Lanes]).
laneSub :: ElemLane -> [CilInstr] -> [CilInstr]
laneSub lane i = sub
  where
    byteOff = case elSrc lane of
      ElArray
        | elWidth lane == 1 -> i
        | otherwise -> i ++ [ILdcI8 (fromIntegral (elWidth lane)), IMul]
      _ -> i
    sub = case elRep lane of
      ElAddr
        | elSrc lane == ElArray -> i
        | otherwise -> byteOff ++ [ILdcI4 3, IShrUn]
      ElStable
        | elSrc lane == ElArray -> i
        | otherwise -> byteOff ++ [ILdcI4 3, IShrUn]
      _ | elWidth lane == 8 && elSrc lane == ElArray -> i
        | elWidth lane == 8 -> byteOff ++ [ILdcI4 3, IShrUn]
        | otherwise -> byteOff

-- | Raw read code for one element lane from array code and an RTS
-- sub-index (see 'laneSub'). Leaves the representation lane.
elemReadCode :: ElemLane -> [CilInstr] -> [CilInstr]
  -> Either String (CilType, [CilInstr])
elemReadCode lane arr sub
  | elRep lane == ElChar && isAddrElemOp lane =
      Right (TInt32, arr ++ sub ++ [ICall byteArrayGetByte, IConv ConvI4])
elemReadCode lane arr sub = do
  let read32 = arr ++ sub ++ [ICall byteArrayGetWord32U]
  case (elWidth lane, elRep lane) of
    (1, ElInt) -> Right (TInt64,
      arr ++ sub ++ [ ICall byteArrayGetByte
                    , ILdcI4 56, IShl, ILdcI4 56, IShr ])
    (1, _) -> Right (TInt64, arr ++ sub ++ [ICall byteArrayGetByte])
    (2, ElInt) -> Right (TInt64,
      read32 ++ [ ILdcI8 0xFFFF, IAnd
                , ILdcI4 48, IShl, ILdcI4 48, IShr ])
    (2, _) -> Right (TInt64, read32 ++ [ILdcI8 0xFFFF, IAnd])
    (4, ElInt) -> Right (TInt64,
      read32 ++ [ILdcI4 32, IShl, ILdcI4 32, IShr])
    (4, ElChar) -> Right (TInt32, read32 ++ [IConv ConvI4])
    (4, ElFloat) -> Right (TFloat64,
      read32 ++ [IConv ConvI4, ICall bitConverterI2F, IConv ConvR8])
    (4, _) -> Right (TInt64, read32)
    (8, ElDouble) -> Right (TFloat64,
      arr ++ sub ++ [ICall byteArrayGetWord, ICall bitConverterL2D])
    (8, ElAddr) -> Right (TObject, arr ++ sub ++ [ICall byteArrayGetObj])
    (8, ElStable) -> Right (TObject, arr ++ sub ++ [ICall byteArrayGetObj])
    (8, _) -> Right (TInt64, arr ++ sub ++ [ICall byteArrayGetWord])
    _ -> Left ("internal: bad element lane: " ++ show lane)

-- | Raw store code for one element lane from lowered array,
-- index/offset, and value codes (see Note [Unboxed Element
-- Lanes]). Leaves the stack empty. Sub-32-bit writes
-- read-modify-write their aligned word with stack-only juggling.
lowerElemWrite :: ElemLane -> (CilType, [CilInstr]) -> (CilType, [CilInstr])
  -> (CilType, [CilInstr]) -> Either String [CilInstr]
lowerElemWrite lane (aty, acode) (ity, icode) (vty, vcode) = do
  arr <- coerceTo (TClass byteArrayRef) (aty, acode)
  i <- coerceTo TInt64 (ity, icode)
  elemWriteCode lane arr (laneSub lane i) (vty, vcode)

-- | Raw store code for one element lane from array code, an RTS
-- sub-index (see 'laneSub'), and the lowered value (see Note
-- [Unboxed Element Lanes]). Leaves the stack empty. Sub-32-bit
-- widths read-modify-write their aligned word; for those widths the
-- sub-index doubles as the byte offset.
elemWriteCode :: ElemLane -> [CilInstr] -> [CilInstr]
  -> (CilType, [CilInstr]) -> Either String [CilInstr]
elemWriteCode lane arr sub (vty, vcode)
  | elRep lane == ElChar && isAddrElemOp lane = do
      v <- coerceTo TInt64 (vty, vcode)
      Right (arr ++ sub ++ v ++ [ICall byteArraySetByte])
elemWriteCode lane arr sub (vty, vcode) =
  case (elWidth lane, elRep lane) of
    (1, _) -> do
      v <- coerceTo TInt64 (vty, vcode)
      Right (arr ++ sub ++ v ++ [ICall byteArraySetByte])
    (2, _) -> do
      v <- coerceTo TInt64 (vty, vcode)
      let base = sub ++ [ILdcI8 (-4), IAnd]
          shift = sub ++ [ILdcI8 2, IAnd, ILdcI4 3, IShl]
          v16 = v ++ [ILdcI8 0xFFFF, IAnd]
          old = arr ++ base ++ [ICall byteArrayGetWord32U]
          newField = v16 ++ shift ++ [IShl]
          maskField = [ILdcI8 0xFFFF] ++ shift ++ [IShl]
          merged = newField ++ old ++ [IXor]
            ++ maskField ++ [IAnd]
            ++ old ++ [IXor]
      Right (arr ++ base ++ merged ++ [ICall byteArraySetWord32U])
    (4, ElChar) -> do
      v <- coerceTo TInt64 (vty, vcode)
      Right (arr ++ sub ++ v ++ [ICall byteArraySetWord32U])
    (4, ElFloat) -> do
      v <- coerceTo TFloat64 (vty, vcode)
      Right (arr ++ sub ++ v ++ [IConv ConvR4, ICall bitConverterF2I]
        ++ [ICall byteArraySetWord32U])
    (4, _) -> do
      v <- coerceTo TInt64 (vty, vcode)
      Right (arr ++ sub ++ v ++ [ICall byteArraySetWord32U])
    (8, ElDouble) -> do
      v <- coerceTo TFloat64 (vty, vcode)
      Right (arr ++ sub ++ v ++ [ICall bitConverterD2L]
        ++ [ICall byteArraySetWord])
    (8, ElAddr) -> do
      v <- coerceTo TObject (vty, vcode)
      Right (arr ++ sub ++ v ++ [ICall byteArraySetObj])
    (8, ElStable) -> do
      v <- coerceTo TObject (vty, vcode)
      Right (arr ++ sub ++ v ++ [ICall byteArraySetObj])
    (8, _) -> do
      v <- coerceTo TInt64 (vty, vcode)
      Right (arr ++ sub ++ v ++ [ICall byteArraySetWord])
    _ -> Left ("internal: bad element lane: " ++ show lane)

-- | Pure (stateless) array primops over frozen arrays.
isPureArrayPrimop :: String -> Bool
isPureArrayPrimop name = name `elem`
  [ "sizeofByteArray#", "indexIntArray#", "indexWordArray#"
  , "cloneArray#", "cloneSmallArray#"
  , "indexWord8Array#", "compareByteArrays#"
  , "byteArrayContents#", "mutableByteArrayContents#"
  , "sizeofMutableByteArray#"
  , "isByteArrayPinned#", "isMutableByteArrayPinned#"
  ] || isPureElemOp name

-- | Lower a pure array primop application.
lowerPureArrayOp :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerPureArrayOp name args
  | name == "compareByteArrays#" = do
      lowered <- mapM lowerArg args
      lowerCompareByteArrays lowered
  | otherwise = do
      lowered <- mapM lowerArg args
      case lowerPure name lowered of
        Left err -> throwL err
        Right val -> return val
  where
    lowerPure :: String -> [(CilType, [CilInstr])]
      -> Either String (CilType, [CilInstr])
    lowerPure primop vals = case (primop, vals) of
      -- Pure immutable slice clones (GHC 9.14 @(arr, off, len)@):
      -- the same 'GhcArray.Clone' copy as the stateful family.
      ("cloneArray#", [(aty, acode), (oty, ocode), (nty, ncode)]) ->
        cloneOf aty acode oty ocode nty ncode
      ("cloneSmallArray#", [(aty, acode), (oty, ocode), (nty, ncode)]) ->
        cloneOf aty acode oty ocode nty ncode
      ("sizeofByteArray#", [(ty, code)]) -> sizeOf ty code
      ("sizeofMutableByteArray#", [(ty, code)]) -> sizeOf ty code
      -- See Note [Pinned Byte Arrays] in "GhcClrRtsGen".
      ("isByteArrayPinned#", [(ty, code)]) -> pinnedOf ty code
      ("isMutableByteArrayPinned#", [(ty, code)]) -> pinnedOf ty code
      -- 'GetWord'/'GetByte' already leave the raw 'TInt64' lane on
      -- the stack, so no 'unbox.any' follows (see Note [Unboxed
      -- Element Lanes]): applying 'unbox.any' to a value-typed
      -- stack slot is unverifiable CIL that CoreCLR rejects while
      -- the simulator passes through.
      ("indexIntArray#", [(aty, acode), (ity, icode)]) ->
        fmap (\c -> (TInt64, c))
          (unboxedWord byteArrayGetWord aty acode ity icode)
      ("indexWordArray#", [(aty, acode), (ity, icode)]) ->
        fmap (\c -> (TInt64, c))
          (unboxedWord byteArrayGetWord aty acode ity icode)
      ("indexWord8Array#", [(aty, acode), (ity, icode)]) ->
        fmap (\c -> (TInt64, c))
          (unboxedWord byteArrayGetByte aty acode ity icode)
      -- 'byteArrayContents#'/'mutableByteArrayContents#' are pure
      -- (see Note [Pointer Arithmetic on Interior Addresses]): the
      -- base address of the array as @(array, 0)@.
      ("byteArrayContents#", [(ty, code)]) -> do
        arr <- coerceTo (TClass byteArrayRef) (ty, code)
        Right (TObject, arr ++ [ILdcI4 0, IConv ConvI8, ICall ghcAddrNew])
      ("mutableByteArrayContents#", [(ty, code)]) -> do
        arr <- coerceTo (TClass byteArrayRef) (ty, code)
        Right (TObject, arr ++ [ILdcI4 0, IConv ConvI8, ICall ghcAddrNew])
      (n, [a, i]) | Just lane <- lookupElemLane n
                    , elOp lane == ElIndex
                    , not (isAddrElemOp lane) ->
        lowerElemRead lane a i
      _ -> Left ("primop arity mismatch: " ++ primop)
    cloneOf aty acode oty ocode nty ncode = do
      arr <- coerceTo (TClass ghcArrayRef) (aty, acode)
      off <- coerceTo TInt64 (oty, ocode)
      len <- coerceTo TInt64 (nty, ncode)
      Right (TObject, arr ++ off ++ len ++ [ICall ghcArrayClone])
    sizeOf ty code = do
      arr <- coerceTo (TClass byteArrayRef) (ty, code)
      n <- coerceTo TInt64 (TInt32, arr ++ [ICall byteArrayGetLen])
      Right (TInt64, n)
    pinnedOf ty code = do
      arr <- coerceTo (TClass byteArrayRef) (ty, code)
      n <- coerceTo TInt64 (TInt32, arr ++ [ICall byteArrayIsPinned])
      Right (TInt64, n)
    -- | Read one lane without boxing (pure uses stay unboxed).
    unboxedWord :: CallSite -> CilType -> [CilInstr] -> CilType -> [CilInstr]
      -> Either String [CilInstr]
    unboxedWord site aty acode ity icode = do
      arr <- coerceTo (TClass byteArrayRef) (aty, acode)
      i <- coerceTo TInt64 (ity, icode)
      Right (arr ++ i ++ [ICall site])

-- | Lower 'compareByteArrays#' (array, offset, array, offset,
-- length): memcmp semantics over unsigned bytes. The first
-- differing position yields its byte difference, exhaustion yields
-- 0. Only the sign is consumed by canonical code, but the
-- magnitude matches the native primop exactly.
lowerCompareByteArrays :: [(CilType, [CilInstr])] -> Lower (CilType, [CilInstr])
lowerCompareByteArrays [(a1ty, a1code), (o1ty, o1code)
  , (a2ty, a2code), (o2ty, o2code), (nty, ncode)] = do
  arr1 <- case coerceTo (TClass byteArrayRef) (a1ty, a1code) of
    Left err -> throwL err
    Right code -> return code
  off1 <- case coerceTo TInt64 (o1ty, o1code) of
    Left err -> throwL err
    Right code -> return code
  arr2 <- case coerceTo (TClass byteArrayRef) (a2ty, a2code) of
    Left err -> throwL err
    Right code -> return code
  off2 <- case coerceTo TInt64 (o2ty, o2code) of
    Left err -> throwL err
    Right code -> return code
  n <- case coerceTo TInt64 (nty, ncode) of
    Left err -> throwL err
    Right code -> return code
  aSlot <- freshSlot (TClass byteArrayRef)
  bSlot <- freshSlot (TClass byteArrayRef)
  aOff <- freshSlot TInt64
  bOff <- freshSlot TInt64
  kSlot <- freshSlot TInt64
  nSlot <- freshSlot TInt64
  dSlot <- freshSlot TInt64
  loopL <- freshLabel "canon$cmpBA"
  doneL <- freshLabel "canon$cmpBADone"
  return (TInt64,
    arr1 ++ [IStLoc aSlot]
      ++ off1 ++ [IStLoc aOff]
      ++ arr2 ++ [IStLoc bSlot]
      ++ off2 ++ [IStLoc bOff]
      ++ n ++ [IStLoc nSlot]
      ++ [ILdcI8 0, IStLoc kSlot, ILdcI8 0, IStLoc dSlot
         , ILabel loopL
         , ILdLoc kSlot, ILdLoc nSlot, ISub
         , ILdcI8 0, ICeq, IBrTrue doneL
         , ILdLoc aSlot, ILdLoc aOff, ILdLoc kSlot, IAdd
         , ICall byteArrayGetByte
         , ILdLoc bSlot, ILdLoc bOff, ILdLoc kSlot, IAdd
         , ICall byteArrayGetByte
         , ISub, IDup, IStLoc dSlot
         , ILdcI8 0, ICeq, IBrFalse doneL
         , ILdLoc kSlot, ILdcI8 1, IAdd, IStLoc kSlot
         , IBr loopL
         , ILabel doneL, ILdLoc dSlot])
lowerCompareByteArrays _ =
  throwL "compareByteArrays# needs exactly (array, offset, array, offset, length)"

-- | Lower @dataToTagSmall#@\/@dataToTagLarge#@: project the 'ConData'
-- info-table tag.
lowerDataToTag :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerDataToTag name args = case args of
  [arg] -> do
    (ty, code) <- lowerArg arg
    case ty of
      TObject -> return (TInt64, code ++ [ILdFld conDataTagSite, IConv ConvI8])
      TClass _ -> return (TInt64, code ++ [ILdFld conDataTagSite, IConv ConvI8])
      _ -> throwL "case scrutinee must be an object"
  _ -> throwL ("primop arity mismatch: " ++ name)

-- | Lower @quotRemInt#@: the quotient and remainder ride a
-- 'ValueTuple2' @(boxed, boxed)@ pair for 'MultiAlt' projection.
lowerQuotRem :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerQuotRem args = case args of
  [a1, a2] -> do
    (ty1, code1) <- lowerArg a1
    (ty2, code2) <- lowerArg a2
    c1 <- case coerceTo TInt64 (ty1, code1) of
      Left err -> throwL err
      Right c -> return c
    c2 <- case coerceTo TInt64 (ty2, code2) of
      Left err -> throwL err
      Right c -> return c
    t1 <- freshSlot TInt64
    t2 <- freshSlot TInt64
    return (TObject,
      c1 ++ [IStLoc t1] ++ c2 ++ [IStLoc t2]
        ++ [ILdLoc t1, ILdLoc t2, IDiv, IBox TInt64
           , ILdLoc t1, ILdLoc t2, IRem, IBox TInt64
           , INewObj valueTuple2Ctor])
  _ -> throwL "primop arity mismatch: quotRemInt#"

-- | Lower two word lanes to raw @int64@ code.
wordPair :: Ast.AstArg -> Ast.AstArg -> Lower ([CilInstr], [CilInstr])
wordPair a1 a2 = do
  (ty1, code1) <- lowerArg a1
  (ty2, code2) <- lowerArg a2
  c1 <- either throwL return (coerceTo TInt64 (ty1, code1))
  c2 <- either throwL return (coerceTo TInt64 (ty2, code2))
  return (c1, c2)

-- | Lower @plusWord2#@: the full add rides one @add@ plus an
-- unsigned @cgt.un@ carry test; the pair is @(carry, sum)@.
lowerPlusWord2 :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerPlusWord2 args = case args of
  [a1, a2] -> do
    (c1, c2) <- wordPair a1 a2
    t1 <- freshSlot TInt64
    t2 <- freshSlot TInt64
    return (TObject,
      c1 ++ [IStLoc t1] ++ c2 ++ [IStLoc t2]
        ++ [ ILdLoc t1, ILdLoc t1, ILdLoc t2, IAdd
           , ICgtUn, IConv ConvI8, IBox TInt64
           , ILdLoc t1, ILdLoc t2, IAdd, IBox TInt64
           , INewObj valueTuple2Ctor ])
  _ -> throwL "primop arity mismatch: plusWord2#"

-- | Lower @timesWord2#@: exact 64x64->128 multiply by 32-bit
-- limbs. Every partial product fits 64 bits, so one @mul@ per limb
-- plus unsigned carry tests reconstruct @(high, low)@ exactly.
lowerTimesWord2 :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerTimesWord2 args = case args of
  [a1, a2] -> do
    (c1, c2) <- wordPair a1 a2
    tA <- freshSlot TInt64
    tB <- freshSlot TInt64
    tALo <- freshSlot TInt64
    tAHi <- freshSlot TInt64
    tBLo <- freshSlot TInt64
    tBHi <- freshSlot TInt64
    tP0 <- freshSlot TInt64
    tP1 <- freshSlot TInt64
    tP2 <- freshSlot TInt64
    tP3 <- freshSlot TInt64
    tMid <- freshSlot TInt64
    tCM <- freshSlot TInt64
    tLo <- freshSlot TInt64
    tCB <- freshSlot TInt64
    let mask = ILdcI8 4294967295
        split t tLo_ tHi_ =
          [ ILdLoc t, mask, IAnd, IStLoc tLo_
          , ILdLoc t, ILdcI4 32, IShrUn, IStLoc tHi_ ]
        prod x y tp = [ILdLoc x, ILdLoc y, IMul, IStLoc tp]
    return (TObject,
      c1 ++ [IStLoc tA] ++ c2 ++ [IStLoc tB]
        ++ split tA tALo tAHi
        ++ split tB tBLo tBHi
        ++ prod tALo tBLo tP0
        ++ prod tAHi tBLo tP1
        ++ prod tALo tBHi tP2
        ++ prod tAHi tBHi tP3
        ++ [ ILdLoc tP1, ILdLoc tP2, IAdd, IStLoc tMid
           , ILdLoc tMid, ILdLoc tP1, ICltUn, IConv ConvI8, IStLoc tCM
           , ILdLoc tP0, ILdLoc tMid, ILdcI4 32, IShl, IAdd, IStLoc tLo
           , ILdLoc tLo, ILdLoc tP0, ICltUn, IConv ConvI8, IStLoc tCB
           , ILdLoc tP3, ILdLoc tMid, ILdcI4 32, IShrUn, IAdd
           , ILdLoc tCM, ILdcI4 32, IShl, IAdd, ILdLoc tCB, IAdd
           , IBox TInt64
           , ILdLoc tLo, IBox TInt64
           , INewObj valueTuple2Ctor ])
  _ -> throwL "primop arity mismatch: timesWord2#"

-- | Lower a single 64-bit word-lane operand to raw @int64@ code,
-- spilled to a fresh temporary the bitwise sequences below reload.
wordLane :: Ast.AstArg -> Lower ([CilInstr], Word32)
wordLane a = do
  (ty, code) <- lowerArg a
  c <- either throwL return (coerceTo TInt64 (ty, code))
  t <- freshSlot TInt64
  return (c ++ [IStLoc t], t)

-- | Parallel population-count sequence over the @int64@ in the given
-- slot, leaving the count on the stack (Hacker's Delight narrowing
-- sums: the widening multiply collects the eight byte sums into the
-- top byte). Verified against pinned native GHC on @0@, @1@,
-- extrema, and limb-boundary values (see the @mb-dotnet@ tier-2
-- triad).
popCntCode :: Word32 -> [CilInstr]
popCntCode t =
  [ ILdLoc t, ILdLoc t, ILdcI4 1, IShrUn
  , ILdcI8 0x5555555555555555, IAnd, ISub, IStLoc t
  , ILdLoc t, ILdcI8 0x3333333333333333, IAnd
  , ILdLoc t, ILdcI4 2, IShrUn, ILdcI8 0x3333333333333333, IAnd
  , IAdd, IStLoc t
  , ILdLoc t, ILdLoc t, ILdcI4 4, IShrUn, IAdd
  , ILdcI8 0x0F0F0F0F0F0F0F0F, IAnd, IStLoc t
  , ILdLoc t, ILdcI8 0x0101010101010101, IMul, ILdcI4 56, IShrUn
  ]

-- | Lower @byteSwap64#@: the eight bytes shift into place, masked
-- and or-ed (mirrors the WasmGC byte-swap lane; the operand spills
-- once to a temporary and reloads, so the multi-use sequence needs
-- no effect analysis).
lowerByteSwap64 :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerByteSwap64 args = case args of
  [a] -> do
    (c, t) <- wordLane a
    return (TInt64,
      c ++ [ILdLoc t, ILdcI4 56, IShrUn]
        ++ [ILdLoc t, ILdcI4 40, IShrUn, ILdcI8 0xFF00, IAnd, IOr]
        ++ [ILdLoc t, ILdcI4 24, IShrUn, ILdcI8 0xFF0000, IAnd, IOr]
        ++ [ILdLoc t, ILdcI4 8, IShrUn, ILdcI8 0xFF000000, IAnd, IOr]
        ++ [ILdLoc t, ILdcI4 8, IShl, ILdcI8 0xFF00000000, IAnd, IOr]
        ++ [ILdLoc t, ILdcI4 24, IShl, ILdcI8 0xFF0000000000, IAnd, IOr]
        ++ [ILdLoc t, ILdcI4 40, IShl, ILdcI8 0xFF000000000000, IAnd, IOr]
        ++ [ILdLoc t, ILdcI4 56, IShl, IOr])
  _ -> throwL "primop arity mismatch: byteSwap64#"

-- | Lower @popCnt64#@: narrowing parallel sums over the spilled lane.
lowerPopCnt64 :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerPopCnt64 args = case args of
  [a] -> do
    (c, t) <- wordLane a
    return (TInt64, c ++ popCntCode t)
  _ -> throwL "primop arity mismatch: popCnt64#"

-- | Lower @clz64#@: spread the highest set bit down through every
-- lower position, then count the zeros above it. The empty input
-- spreads to nothing and counts 64, matching native GHC.
lowerClz64 :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerClz64 args = case args of
  [a] -> do
    (c, t) <- wordLane a
    let spread k = [ILdLoc t, ILdLoc t, ILdcI4 k, IShrUn, IOr, IStLoc t]
    return (TInt64,
      c ++ spread 1 ++ spread 2 ++ spread 4
        ++ spread 8 ++ spread 16 ++ spread 32
        ++ [ILdLoc t, INot, IStLoc t]
        ++ popCntCode t)
  _ -> throwL "primop arity mismatch: clz64#"

-- | Lower @ctz64#@: isolate the lowest set bit, mask below it, and
-- count. The zero input masks to all ones and counts 64, matching
-- native GHC.
lowerCtz64 :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerCtz64 args = case args of
  [a] -> do
    (c, t) <- wordLane a
    return (TInt64,
      c ++ [ILdLoc t, ILdLoc t, INeg, IAnd, ILdcI8 1, ISub, IStLoc t]
        ++ popCntCode t)
  _ -> throwL "primop arity mismatch: ctz64#"

-- Note [Scalar Bit Operations]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC 9.14 spells the native-word bit operations 'clz#'/'ctz#'/
-- 'popCnt#' alongside the 64-bit 'clz64#' family. The boot-corpus
-- census counts 49 'clz#', 21 'popCnt#', and 9 'ctz#' use sites, all
-- on the 64-bit profile where 'Word#' is 64 bits (see INV-COMP-003),
-- so the unsized spellings ride the exact 64-bit lanes. Sub-word
-- variants narrow to their width first: 'clz8#' and friends count
-- into an all-ones upper field and subtract the bias above the width
-- (empty inputs count the full width, matching native GHC);
-- 'ctz8#' and friends set the upper field instead, so no bias
-- correction is needed. 'byteSwap#' swaps the full word exactly like
-- 'byteSwap64#', while 'byteSwap16#'/'byteSwap32#' swap their lanes
-- and mask the result (the specification leaves the upper bits
-- undefined; masking keeps the representative deterministic).
-- The 'bitReverse#' family uses the five-stage interleave reversal,
-- exact on every input, with sub-word results shifted down and
-- masked.
-- 'timesInt2#' widens a signed 64x64-bit multiply through 32-bit
-- limbs exactly like the unsigned 'timesWord2#', then corrects the
-- high word for the operand signs and reports whether the high word
-- is not the sign-extension of the low word. 'quotRemWord2#'
-- divides the 128-bit @(high, low)@ dividend by a 64-bit divisor
-- with Knuth Algorithm D over 32-bit limbs (single-limb divisors
-- take four exact 64-bit steps); a zero divisor or an overflowing
-- quotient fails closed with the division-fault carrier (see
-- Note [Canonical Division Errors]), mirroring the native fault.

-- | Admit the scalar bit-operation spellings (see Note [Scalar Bit
-- Operations]): the native-word forms ride the exact 64-bit lanes.
isWordBitOp :: String -> Bool
isWordBitOp name = name `elem`
  [ "clz#", "ctz#", "popCnt#"
  , "clz8#", "clz16#", "clz32#"
  , "ctz8#", "ctz16#", "ctz32#"
  , "popCnt8#", "popCnt16#", "popCnt32#"
  , "byteSwap#", "byteSwap16#", "byteSwap32#"
  , "bitReverse#", "bitReverse8#", "bitReverse16#"
  , "bitReverse32#", "bitReverse64#"
  ]

-- | Lower one scalar bit operation (see Note [Scalar Bit
-- Operations]). Every arm leaves the raw 'TInt64' lane.
lowerWordBitOp :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerWordBitOp name args
  | name == "clz#" = lowerClz64 args
  | name == "ctz#" = lowerCtz64 args
  | name == "popCnt#" = lowerPopCnt64 args
  | name == "byteSwap#" = lowerByteSwap64 args
  | otherwise = case args of
      [a] -> do
        (c, t) <- wordLane a
        code <- lane t
        return (TInt64, c ++ code)
      _ -> throwL ("primop arity mismatch: " ++ name)
  where
    lane :: Word32 -> Lower [CilInstr]
    lane t = case name of
      -- Population counts narrow to the width first.
      "popCnt8#" -> return
        ([ILdLoc t, ILdcI8 0xFF, IAnd, IStLoc t] ++ popCntCode t)
      "popCnt16#" -> return
        ([ILdLoc t, ILdcI8 0xFFFF, IAnd, IStLoc t] ++ popCntCode t)
      "popCnt32#" -> return
        ([ILdLoc t, ILdcI8 0xFFFFFFFF, IAnd, IStLoc t] ++ popCntCode t)
      -- Leading zeros count into an all-ones upper field, then
      -- subtract the bias above the width.
      "clz8#" -> return (clzNarrow (-256) 56 t)
      "clz16#" -> return (clzNarrow (-65536) 48 t)
      "clz32#" -> return (clzNarrow (-4294967296) 32 t)
      -- Trailing zeros count into an all-ones upper field directly.
      "ctz8#" -> return (ctzNarrow (-256) t)
      "ctz16#" -> return (ctzNarrow (-65536) t)
      "ctz32#" -> return (ctzNarrow (-4294967296) t)
      -- Lane swaps with deterministic (masked) upper bits.
      "byteSwap16#" -> return
        [ ILdLoc t, ILdcI8 0xFF, IAnd, ILdcI4 8, IShl
        , ILdLoc t, ILdcI4 8, IShrUn, ILdcI8 0xFF, IAnd, IOr
        , ILdcI8 0xFFFF, IAnd ]
      "byteSwap32#" -> return
        [ ILdLoc t, ILdcI8 0xFF, IAnd, ILdcI4 24, IShl
        , ILdLoc t, ILdcI8 0xFF00, IAnd, ILdcI4 8, IShl, IOr
        , ILdLoc t, ILdcI4 8, IShrUn, ILdcI8 0xFF00, IAnd, IOr
        , ILdLoc t, ILdcI4 24, IShrUn, ILdcI8 0xFF, IAnd, IOr
        , ILdcI8 0xFFFFFFFF, IAnd ]
      -- Bit reversal: five interleave stages, then shift down.
      "bitReverse#" -> return (reverse64 t)
      "bitReverse64#" -> return (reverse64 t)
      "bitReverse8#" -> return
        (reverse64 t ++ [ILdcI4 56, IShrUn, ILdcI8 0xFF, IAnd])
      "bitReverse16#" -> return
        (reverse64 t ++ [ILdcI4 48, IShrUn, ILdcI8 0xFFFF, IAnd])
      "bitReverse32#" -> return
        (reverse64 t ++ [ILdcI4 32, IShrUn, ILdcI8 0xFFFFFFFF, IAnd])
      -- Unreachable: the 'isWordBitOp' guard admits exactly the
      -- spellings above. Failing closed keeps the function total
      -- without a partial pattern.
      _ -> throwL ("internal: unhandled bit operation: " ++ name)
    -- | Leading-zero count with the upper field set, minus bias.
    clzNarrow :: Int64 -> Int -> Word32 -> [CilInstr]
    clzNarrow upper bias t =
      let spread k = [ILdLoc t, ILdLoc t, ILdcI4 k, IShrUn, IOr, IStLoc t]
      in [ILdLoc t, ILdcI8 upper, IOr, IStLoc t]
        ++ spread 1 ++ spread 2 ++ spread 4
        ++ spread 8 ++ spread 16 ++ spread 32
        ++ [ILdLoc t, INot, IStLoc t] ++ popCntCode t
        ++ [ILdcI8 (fromIntegral bias), ISub]
    -- | Trailing-zero count with the upper field set.
    ctzNarrow :: Int64 -> Word32 -> [CilInstr]
    ctzNarrow upper t =
      [ILdLoc t, ILdcI8 upper, IOr, IStLoc t]
        ++ [ILdLoc t, ILdLoc t, INeg, IAnd, ILdcI8 1, ISub, IStLoc t]
        ++ popCntCode t
    -- | Full-width five-stage interleave bit reversal.
    reverse64 :: Word32 -> [CilInstr]
    reverse64 t =
      let swap sh m =
            [ ILdLoc t, ILdcI8 m, IAnd, ILdcI4 sh, IShl
            , ILdLoc t, ILdcI4 sh, IShrUn, ILdcI8 m, IAnd, IOr
            , IStLoc t ]
      in swap 1 0x5555555555555555
        ++ swap 2 0x3333333333333333
        ++ swap 4 0x0F0F0F0F0F0F0F0F
        ++ swap 8 0x00FF00FF00FF00FF
        ++ swap 16 0x0000FFFF0000FFFF
        ++ [ ILdLoc t, ILdcI4 32, IShl
           , ILdLoc t, ILdcI4 32, IShrUn, IOr ]

-- | Lower @timesInt2#@: signed 64x64->128 multiply through 32-bit
-- limbs (mirroring 'lowerTimesWord2'), with the high word corrected
-- for operand signs (@high -= (a<0 ? b : 0) + (b<0 ? a : 0)@,
-- branchless through 0\/1 masks). The flag reports whether the high
-- word is not the sign-extension of the low word. The triple rides
-- the right-nested carrier (see Note [Scalar Bit Operations]).
lowerTimesInt2 :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerTimesInt2 args = case args of
  [a1, a2] -> do
    (c1, c2) <- wordPair a1 a2
    (body, tHN, tHi, tLo) <- timesInt2Core c1 c2
    return (TObject,
      body
        ++ [ ILdLoc tHN, IBox TInt64
           , ILdLoc tHi, IBox TInt64
           , ILdLoc tLo, IBox TInt64
           , INewObj valueTuple2Ctor, INewObj valueTuple2Ctor ])
  _ -> throwL "primop arity mismatch: timesInt2#"

-- Note [Exact Multiply Overflow Probe]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'mulIntMayOflo#' is only specified as "nonzero if the signed
-- product /may/ overflow" (GHC's own users test @/= 0@), so an exact
-- answer is a valid refinement. 'timesInt2Core' already computes
-- whether the high word of the 128-bit product is not the
-- sign-extension of the low word; that flag is exactly the overflow
-- predicate, reused here instead of a second multiply sequence.
-- No upstream 'mulIntMayOflo#' consumer can distinguish the exact
-- answer from a conservative one other than by the zero/nonzero test.

-- | Lower @mulIntMayOflo#@/@mulInt64MayOflo#@ as the exact
-- 'timesInt2Core' flag (0 or 1); the 64-bit spelling rides the same
-- signed 64x64->128 core (see Note [Exact Multiply Overflow Probe]).
lowerMulIntMayOflo :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerMulIntMayOflo name args = case args of
  [a1, a2] -> do
    (c1, c2) <- wordPair a1 a2
    (body, tHN, _, _) <- timesInt2Core c1 c2
    return (TInt64, body ++ [ILdLoc tHN])
  _ -> throwL ("primop arity mismatch: " ++ name)

-- Note [Parallel Bit Deposit and Extract]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'pdep#'/'pext#' (and the 8/16/32/64-bit spellings) are lowered
-- portably, never to the x86 BMI2 intrinsics, so the CLR output runs
-- on every host. The loop visits the set bits of the mask low to
-- high, one iteration each: @low = mask & -mask@;
-- deposit tests the next source bit @k@ and ors @low@ into the
-- result, extract tests @src & low@ and ors @k@; then @mask &= mask-1@
-- and @k <<= 1@. Sized spellings narrow both operands to their
-- width first, so the result also stays within the width, matching
-- native GHC.

-- | Operand widths (in bits) of the @pdep@/@pext@ spellings.
pdepPextWidths :: [(String, Int)]
pdepPextWidths =
  [ (stem ++ sfx, w)
  | stem <- ["pdep", "pext"]
  , (sfx, w) <- [("#", 64), ("8#", 8), ("16#", 16), ("32#", 32), ("64#", 64)]
  ]

-- | Lower one @pdep@/@pext@ application (see Note [Parallel Bit
-- Deposit and Extract]).
lowerPdepPext :: String -> Int -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerPdepPext name width args = case args of
  [a1, a2] -> do
    (c1, c2) <- wordPair a1 a2
    src <- freshSlot TInt64
    mask <- freshSlot TInt64
    res <- freshSlot TInt64
    k <- freshSlot TInt64
    low <- freshSlot TInt64
    loopL <- freshLabel "pbits$loop"
    doneL <- freshLabel "pbits$done"
    skipL <- freshLabel "pbits$skip"
    let narrow
          | width >= 64 = []
          | otherwise = [ILdcI8 (2 ^ width - 1), IAnd]
        isDeposit = take 4 name == "pdep"
        -- Source bit tested, and bit or-ed into the result.
        (testBit, setBit)
          | isDeposit = (k, low)
          | otherwise = (low, k)
    return (TInt64,
      c1 ++ narrow ++ [IStLoc src] ++ c2 ++ narrow ++ [IStLoc mask]
        ++ [ILdcI8 0, IStLoc res, ILdcI8 1, IStLoc k
           , ILabel loopL
           , ILdLoc mask, ILdcI8 0, ICeq, IBrTrue doneL
           , ILdLoc mask, ILdLoc mask, INeg, IAnd, IStLoc low
           , ILdLoc src, ILdLoc testBit, IAnd, ILdcI8 0, ICeq, IBrTrue skipL
           , ILdLoc res, ILdLoc setBit, IOr, IStLoc res
           , ILabel skipL
           , ILdLoc mask, ILdLoc mask, ILdcI8 1, ISub, IAnd, IStLoc mask
           , ILdLoc k, ILdcI4 1, IShl, IStLoc k
           , IBr loopL
           , ILabel doneL
           , ILdLoc res ])
  _ -> throwL ("primop arity mismatch: " ++ name)

-- | Signed 64x64 -> 128-bit multiply over the two operand codes.
-- Returns code leaving @(isHighNeeded, high, low)@ in the returned
-- slots; shared by 'lowerTimesInt2' and 'lowerMulIntMayOflo' (see
-- Note [Exact Multiply Overflow Probe]).
timesInt2Core :: [CilInstr] -> [CilInstr]
  -> Lower ([CilInstr], Word32, Word32, Word32)
timesInt2Core c1 c2 = do
    tA <- freshSlot TInt64
    tB <- freshSlot TInt64
    tALo <- freshSlot TInt64
    tAHi <- freshSlot TInt64
    tBLo <- freshSlot TInt64
    tBHi <- freshSlot TInt64
    tP0 <- freshSlot TInt64
    tP1 <- freshSlot TInt64
    tP2 <- freshSlot TInt64
    tP3 <- freshSlot TInt64
    tMid <- freshSlot TInt64
    tCM <- freshSlot TInt64
    tLo <- freshSlot TInt64
    tCB <- freshSlot TInt64
    tHiU <- freshSlot TInt64
    tHi <- freshSlot TInt64
    tHN <- freshSlot TInt64
    let mask = ILdcI8 4294967295
        split t tLo_ tHi_ =
          [ ILdLoc t, mask, IAnd, IStLoc tLo_
          , ILdLoc t, ILdcI4 32, IShrUn, IStLoc tHi_ ]
        prod x y tp = [ILdLoc x, ILdLoc y, IMul, IStLoc tp]
    return (
      c1 ++ [IStLoc tA] ++ c2 ++ [IStLoc tB]
        ++ split tA tALo tAHi
        ++ split tB tBLo tBHi
        ++ prod tALo tBLo tP0
        ++ prod tAHi tBLo tP1
        ++ prod tALo tBHi tP2
        ++ prod tAHi tBHi tP3
        ++ [ ILdLoc tP1, ILdLoc tP2, IAdd, IStLoc tMid
           , ILdLoc tMid, ILdLoc tP1, ICltUn, IConv ConvI8, IStLoc tCM
           , ILdLoc tP0, ILdLoc tMid, ILdcI4 32, IShl, IAdd, IStLoc tLo
           , ILdLoc tLo, ILdLoc tP0, ICltUn, IConv ConvI8, IStLoc tCB
           , ILdLoc tP3, ILdLoc tMid, ILdcI4 32, IShrUn, IAdd
           , ILdLoc tCM, ILdcI4 32, IShl, IAdd, ILdLoc tCB, IAdd
           , IStLoc tHiU
           -- Signed correction, branchless.
           , ILdLoc tHiU
           , ILdLoc tA, ILdcI8 0, IClt, IConv ConvI8
           , ILdLoc tB, IMul, ISub
           , ILdLoc tB, ILdcI8 0, IClt, IConv ConvI8
           , ILdLoc tA, IMul, ISub
           , IStLoc tHi
           -- @isHighNeeded = (high /= signExt(low))@.
           , ILdLoc tHi, ILdLoc tLo, ILdcI4 63, IShr, IXor
           , ILdcI8 0, ICeq, ILdcI8 1, IXor, IStLoc tHN
           ]
      , tHN, tHi, tLo)

-- | Lower @quotRemWord2#@: the 128-bit @(high, low)@ dividend divided
-- by a 64-bit divisor through a 128-iteration restoring-division
-- loop over two 64-bit working halves (quotient and remainder stay
-- in 64-bit slots; every step is wrap-exact, so no limb overflow
-- can occur). A zero divisor or a quotient that does not fit 64
-- bits (@high >= divisor@) fails closed with the division-fault
-- carrier (see Note [Scalar Bit Operations]).
lowerQuotRemWord2 :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerQuotRemWord2 args = case args of
  [aHi, aLo, aD] -> do
    (tyHi, codeHi) <- lowerArg aHi
    h <- either throwL return (coerceTo TInt64 (tyHi, codeHi))
    (tyLo, codeLo) <- lowerArg aLo
    lo <- either throwL return (coerceTo TInt64 (tyLo, codeLo))
    (tyD, codeD) <- lowerArg aD
    d <- either throwL return (coerceTo TInt64 (tyD, codeD))
    tHi <- freshSlot TInt64
    tLo <- freshSlot TInt64
    tD <- freshSlot TInt64
    tW <- freshSlot TInt64
    tV <- freshSlot TInt64
    tRem <- freshSlot TInt64
    tQ <- freshSlot TInt64
    tN <- freshSlot TInt64
    tB <- freshSlot TInt64
    tGe <- freshSlot TInt64
    tSub <- freshSlot TInt64
    loopL <- freshLabel "canon$qr2Loop"
    doneL <- freshLabel "canon$qr2Done"
    divZeroL <- freshLabel "canon$qr2DivZero"
    overflowL <- freshLabel "canon$qr2Overflow"
    endL <- freshLabel "canon$qr2End"
    return (TObject,
      h ++ [IStLoc tHi] ++ lo ++ [IStLoc tLo] ++ d ++ [IStLoc tD]
        -- Zero divisor fails closed.
        ++ [ ILdLoc tD, ILdcI8 0, ICeq, IBrTrue divZeroL
           -- Quotient overflow (@high >= divisor@) fails closed.
           , ILdLoc tHi, ILdLoc tD, ICltUn, IBrFalse overflowL
           -- Working halves start as the dividend; 128 iterations
           -- over the significant top bit down to bit zero.
           , ILdLoc tHi, IStLoc tW
           , ILdLoc tLo, IStLoc tV
           , ILdcI8 0, IStLoc tRem
           , ILdcI8 0, IStLoc tQ
           , ILdcI8 128, IStLoc tN
           , ILabel loopL
           -- Loop exit when the counter runs out.
           , ILdLoc tN, ILdcI8 0, ICeq, IBrTrue doneL
           -- Top bit of the working dividend feeds the remainder.
           , ILdLoc tW, ILdcI4 63, IShrUn, IStLoc tB
           , ILdLoc tW, ILdcI4 1, IShl
           , ILdLoc tV, ILdcI4 63, IShrUn, IOr, IStLoc tW
           , ILdLoc tV, ILdcI4 1, IShl, IStLoc tV
           -- Remainder shift with the 65th bit carried in @ge@:
           -- @ge@ is set when the shifted-out bit or the
           -- unsigned comparison fires. @tGe@ is dead at the loop
           -- top, so it stages the carry.
           , ILdLoc tRem, ILdcI4 63, IShrUn, IStLoc tGe
           , ILdLoc tRem, ILdcI4 1, IShl, ILdLoc tB, IOr, IStLoc tRem
           , ILdLoc tRem, ILdLoc tD, ICltUn, IConv ConvI8
           , ILdcI8 1, IXor
           , ILdLoc tGe, IOr, IStLoc tGe
           -- Conditional subtract, branchless through the mask.
           , ILdLoc tRem, ILdLoc tD, ISub, IStLoc tSub
           , ILdcI8 0, ILdLoc tGe, ISub
           , ILdLoc tRem, ILdLoc tSub, IXor, IAnd
           , ILdLoc tRem, IXor, IStLoc tRem
           -- Quotient shift with the decision bit.
           , ILdLoc tQ, ILdcI4 1, IShl, ILdLoc tGe, IOr, IStLoc tQ
           , ILdLoc tN, ILdcI8 1, ISub, IStLoc tN
           , IBr loopL
           , ILabel doneL
           , ILdLoc tQ, IBox TInt64
           , ILdLoc tRem, IBox TInt64
           , INewObj valueTuple2Ctor
           , IBr endL
           -- Fault carriers (see Note [Canonical Division Errors]).
           , ILabel divZeroL ]
        ++ throwExn "canonical divZeroError: arithmetic fault"
        ++ [ ILabel overflowL ]
        ++ throwExn "canonical divZeroError: arithmetic fault"
        ++ [ ILabel endL ])
  _ -> throwL "primop arity mismatch: quotRemWord2#"

-- | Lower @addWordC#@\/@subWordC#@\/@addIntC#@\/@subIntC#@: two-stage
-- add\/subtract with carry, threaded through temporaries. Unsigned
-- carries ride @clt.un@; signed carries ride the sign-bit
-- @((x^s)&(y^s))>>63@ overflow test with the overflow direction
-- read off the result sign. The pair is @(result, carry)@.
-- Note [Unboxed Float Transcendentals and Decoding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC 9.14 numeric code reaches the backend through 'Double#' and
-- 'Float#' (both ride the 'TFloat64' lane, see 'repType'): the
-- transcendental primops, the fused-family compositions, and the
-- mantissa/exponent decoders. The boot-corpus census counts the
-- 'logFloat#' (12), 'decodeDouble_Int64#' (14), and
-- 'decodeFloat_Int#' (13) sites in 'GHC.Internal.Float' and the
-- bignum backend, plus scattered 'exp'/'sin'/'sqrt' uses: the whole
-- scalar-float family is admitted here, never per-benchmark.
--
-- Transcendentals lower to the framework 'System.Math' (double) and
-- 'System.MathF' (single) BCL calls with the exact IEEE-754
-- double/single boundary behavior (signed zeros, infinities, and NaN
-- propagate per the BCL, matching libm on those inputs); interior
-- values may differ from libm in the last ulp, like every managed
-- backend. 'Float#' arguments narrow to @float32@ around each
-- operation, so every step rounds at single precision. The inverse
-- hyperbolics ('asinh', 'acosh', 'atanh') have no BCL entry and
-- lower to exact-arithmetic compositions (@log(x+sqrt(x*x+1))@ and
-- friends); 'expm1'/'log1p' lower to the compensated forms of
-- Note [Compensated expm1 and log1p]; 'fabs' clears the sign bit,
-- which is exact. The 'fma' family composes without hardware
-- fusion, matching this backend's existing 'fmaddDouble#' lane (two
-- roundings, never one).
--
-- The decoders mirror @rts/StgPrimFloat.c@ bit-for-bit
-- ('__decodeDouble_2Int', '__decodeDouble_Int64', '__decodeFloat_Int'
-- at @ghc-9.14@): zero inputs yield zero mantissas and exponents,
-- denormals normalize by left-shifting with exponent carry, and the
-- hidden bit is added exactly when the biased exponent is nonzero.
-- One deliberate deviation: the C routine leaves the sign out-slot
-- unwritten for zero inputs (observed @0x7000404ED1@ versus
-- @0x7000404EE9@ across builds, i.e. uninitialized stack), which no
-- conforming program can observe ('base' guards zero, NaN, and
-- infinity before calling); this backend emits the deterministic
-- sign bit instead. Results ride the right-nested 'ValueTuple2'
-- carrier, so 'MultiAlt' projection works unchanged
-- (see Note [Scalar Bit Operations] for the carrier shape).

-- Note [Compensated expm1 and log1p]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The BCL has no @expm1@\/@log1p@ (@Double.ExpM1@ and @Double.LogP1@ are
-- the naive @exp(x)-1@ and @log(x+1)@), and the naive forms cancel
-- catastrophically for small @x@: @exp(1e-10)-1@ keeps seven correct
-- digits against @expm1@'s sixteen. The lowering uses the standard
-- compensated forms (Kahan; Higham, /Accuracy and Stability of
-- Numerical Algorithms/, 2nd ed., Alg. 1.1 and sec. 1.14.1):
--
-- > expm1 x = let u = exp x in
-- >   if u == 1 then x
-- >   else if u - 1 == -1 then -1          -- saturated (x << 0)
-- >   else if u - 1 == u then u            -- inf or too large to correct
-- >   else (u - 1) * x / log u
-- > log1p x = let u = 1 + x in
-- >   if u == 1 then x
-- >   else if u - 1 == u then log u        -- inf or too large to correct
-- >   else log u * x / (u - 1)
--
-- Both are a few ulp accurate for every finite @x@ and reproduce the
-- signed-zero, infinity and NaN behavior of libm (@expm1 (-0) = -0@,
-- @log1p (-1) = -inf@, @log1p x = NaN@ for @x < -1@). The 'Float#'
-- lane runs the same kernel in double precision and narrows once, so
-- it is correctly rounded to single precision for practical inputs.

-- | Admit the scalar-float transcendental, fused-family, power, and
-- absolute-value spellings (see Note [Unboxed Float Transcendentals
-- and Decoding]). The double power operator spelling is '**##';
-- there is no 'powerDouble#' primop in GHC 9.14.
isFloatTrans :: String -> Bool
isFloatTrans name = name `elem`
  [ "sinDouble#", "cosDouble#", "tanDouble#"
  , "asinDouble#", "acosDouble#", "atanDouble#"
  , "sinhDouble#", "coshDouble#", "tanhDouble#"
  , "asinhDouble#", "acoshDouble#", "atanhDouble#"
  , "expDouble#", "logDouble#", "sqrtDouble#"
  , "expm1Double#", "log1pDouble#", "fabsDouble#"
  , "fmsubDouble#", "fnmaddDouble#", "fnmsubDouble#"
  , "sinFloat#", "cosFloat#", "tanFloat#"
  , "asinFloat#", "acosFloat#", "atanFloat#"
  , "sinhFloat#", "coshFloat#", "tanhFloat#"
  , "asinhFloat#", "acoshFloat#", "atanhFloat#"
  , "expFloat#", "logFloat#", "sqrtFloat#"
  , "expm1Float#", "log1pFloat#", "fabsFloat#"
  , "fmsubFloat#", "fnmaddFloat#", "fnmsubFloat#"
  , "powerFloat#", "**##"
  , "atan2Double#", "atan2Float#"
  ]

-- | Admit the mantissa/exponent decoder spellings (see Note [Unboxed
-- Float Transcendentals and Decoding]).
isFloatDecode :: String -> Bool
isFloatDecode name = name `elem`
  [ "decodeDouble_2Int#", "decodeDouble_Int64#", "decodeFloat_Int#" ]

-- Note [NaN-safe Float Comparisons]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- CIL @ceq@/@clt@/@cgt@ over @float64@ are all false when either
-- operand is NaN (IEEE unordered), which is exactly Haskell's
-- 'Float#'/'Double#' comparison semantics for @==##@, @<##@ and
-- @>##@. The negated spellings are NOT their complements under NaN:
-- @a <=## b@ as @not (a >## b)@ yields 1 for @a = NaN@, and
-- @a >=## b@ as @not (a <## b)@ likewise. 'lowerFloatCmp' therefore
-- expands the <=\/>= forms as the disjunctions @(a < b) || (a == b)@
-- and @(a > b) || (a == b)@: every leg is false under NaN, so both
-- yield 0; equal infinities and @-0.0 == +0.0@ still yield 1 via
-- @ceq@. Operands are spilled to fresh locals first because the
-- disjunction consumes each operand twice and CIL @dup@ only
-- duplicates the stack top (the second operand), never the pair.
-- 'Float#' operands arrive on the widened 'TFloat64' carrier, which
-- preserves ordering, equality and NaN-ness exactly, so one double
-- comparison lane serves both widths. Wrong-arity applications
-- refuse closed (see 'lowerFloatCmp').

-- | Admit the 'Float#'\/'Double#' comparison spellings (see Note
-- [NaN-safe Float Comparisons]).
isFloatCmp :: String -> Bool
isFloatCmp name = name `elem`
  [ "eqDouble#", "eqFloat#", "==##", "neDouble#", "neFloat#", "/=##"
  , "ltDouble#", "ltFloat#", "<##", "leDouble#", "leFloat#", "<=##"
  , "gtDouble#", "gtFloat#", ">##", "geDouble#", "geFloat#", ">=##" ]

-- | Lower one float comparison to a 0\/1 'TInt64' (see Note
-- [NaN-safe Float Comparisons]). Wrong arity refuses closed.
lowerFloatCmp :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerFloatCmp name args = case args of
  [a1, a2] -> do
    (ty1, code1) <- lowerArg a1
    c1 <- either throwL return (coerceTo TFloat64 (ty1, code1))
    (ty2, code2) <- lowerArg a2
    c2 <- either throwL return (coerceTo TFloat64 (ty2, code2))
    s1 <- freshSlot TFloat64
    s2 <- freshSlot TFloat64
    let both :: CilInstr -> [CilInstr]
        both instr = [ILdLoc s1, ILdLoc s2, instr]
        -- 'isFloatCmp' admits exactly these six families; the
        -- fallthrough is the eqDouble# arm, unreachable otherwise.
        seqn
          | name `elem` ["neDouble#", "neFloat#", "/=##"] =
              both ICeq ++ [ILdcI4 0, ICeq]
          | name `elem` ["ltDouble#", "ltFloat#", "<##"] = both IClt
          | name `elem` ["leDouble#", "leFloat#", "<=##"] =
              both IClt ++ both ICeq ++ [IOr]
          | name `elem` ["gtDouble#", "gtFloat#", ">##"] = both ICgt
          | name `elem` ["geDouble#", "geFloat#", ">=##"] =
              both ICgt ++ both ICeq ++ [IOr]
          | otherwise = both ICeq
    return (TInt64, c1 ++ [IStLoc s1] ++ c2 ++ [IStLoc s2]
      ++ seqn ++ [IConv ConvI8])
  _ -> throwL ("primop arity mismatch: " ++ name)

-- | 'System.Math' single-argument call site (exact BCL name).
mathSite :: String -> CallSite
mathSite m = CallSite sysMath m False [] TFloat64 [TFloat64]

-- | 'System.MathF' single-argument call site (exact BCL name).
mathSiteF :: String -> CallSite
mathSiteF m = CallSite sysMathF m False [] TFloat32 [TFloat32]

-- | Direct BCL stem for the twelve transcendentals that exist in
-- both 'System.Math' and 'System.MathF' under the same name.
bclStem :: String -> Maybe String
bclStem name
  | name `elem` ["sinDouble#", "sinFloat#"] = Just "Sin"
  | name `elem` ["cosDouble#", "cosFloat#"] = Just "Cos"
  | name `elem` ["tanDouble#", "tanFloat#"] = Just "Tan"
  | name `elem` ["asinDouble#", "asinFloat#"] = Just "Asin"
  | name `elem` ["acosDouble#", "acosFloat#"] = Just "Acos"
  | name `elem` ["atanDouble#", "atanFloat#"] = Just "Atan"
  | name `elem` ["sinhDouble#", "sinhFloat#"] = Just "Sinh"
  | name `elem` ["coshDouble#", "coshFloat#"] = Just "Cosh"
  | name `elem` ["tanhDouble#", "tanhFloat#"] = Just "Tanh"
  | name `elem` ["expDouble#", "expFloat#"] = Just "Exp"
  | name `elem` ["logDouble#", "logFloat#"] = Just "Log"
  | name `elem` ["sqrtDouble#", "sqrtFloat#"] = Just "Sqrt"
  | otherwise = Nothing

-- | Lower one scalar-float transcendental (see Note [Unboxed Float
-- Transcendentals and Decoding]). Every arm leaves the 'TFloat64'
-- lane; 'Float#' lanes narrow around each operation.
lowerFloatTrans :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerFloatTrans name args = do
  let isDouble = name == "**##" || "Double#" `isSuffixOf` name
  case (isDouble, args) of
    (True, [a]) | isUnary name -> do
      (ty, code) <- lowerArg a
      c <- either throwL return (coerceTo TFloat64 (ty, code))
      singleDouble name c
    (False, [a]) | isUnary name -> do
      (ty, code) <- lowerArg a
      c <- either throwL return (coerceTo TFloat64 (ty, code))
      singleFloat name c
    (True, [a1, a2]) | name == "atan2Double#" -> do
      (ty1, code1) <- lowerArg a1
      c1 <- either throwL return (coerceTo TFloat64 (ty1, code1))
      (ty2, code2) <- lowerArg a2
      c2 <- either throwL return (coerceTo TFloat64 (ty2, code2))
      let atan2Site = CallSite sysMath "Atan2" False [] TFloat64 [TFloat64, TFloat64]
      return (TFloat64, c1 ++ c2 ++ [ICall atan2Site])
    (True, [a1, a2]) | name == "**##" -> do
      (ty1, code1) <- lowerArg a1
      c1 <- either throwL return (coerceTo TFloat64 (ty1, code1))
      (ty2, code2) <- lowerArg a2
      c2 <- either throwL return (coerceTo TFloat64 (ty2, code2))
      let powSite = CallSite sysMath "Pow" False [] TFloat64 [TFloat64, TFloat64]
      return (TFloat64, c1 ++ c2 ++ [ICall powSite])
    (False, [a1, a2]) | name == "atan2Float#" -> do
      (ty1, code1) <- lowerArg a1
      c1 <- either throwL return (coerceTo TFloat64 (ty1, code1))
      (ty2, code2) <- lowerArg a2
      c2 <- either throwL return (coerceTo TFloat64 (ty2, code2))
      t1 <- freshSlot TFloat32
      t2 <- freshSlot TFloat32
      let atan2SiteF = CallSite sysMathF "Atan2" False [] TFloat32 [TFloat32, TFloat32]
      return (TFloat64,
        c1 ++ [IConv ConvR4, IStLoc t1]
          ++ c2 ++ [IConv ConvR4, IStLoc t2]
          ++ [ILdLoc t1, ILdLoc t2, ICall atan2SiteF, IConv ConvR8])
    (False, [a1, a2]) | name == "powerFloat#" -> do
      (ty1, code1) <- lowerArg a1
      c1 <- either throwL return (coerceTo TFloat64 (ty1, code1))
      (ty2, code2) <- lowerArg a2
      c2 <- either throwL return (coerceTo TFloat64 (ty2, code2))
      t1 <- freshSlot TFloat64
      t2 <- freshSlot TFloat64
      let powSiteF = CallSite sysMathF "Pow" False [] TFloat32 [TFloat32, TFloat32]
      return (TFloat64,
        c1 ++ [IConv ConvR4, IStLoc t1]
          ++ c2 ++ [IConv ConvR4, IStLoc t2]
          ++ [ILdLoc t1, ILdLoc t2, ICall powSiteF, IConv ConvR8])
    (_, [a1, a2, a3]) | isFma name -> do
      (ty1, code1) <- lowerArg a1
      c1 <- either throwL return (coerceTo TFloat64 (ty1, code1))
      (ty2, code2) <- lowerArg a2
      c2 <- either throwL return (coerceTo TFloat64 (ty2, code2))
      (ty3, code3) <- lowerArg a3
      c3 <- either throwL return (coerceTo TFloat64 (ty3, code3))
      fmaFamily name isDouble c1 c2 c3
    _ -> throwL ("primop arity mismatch: " ++ name)
  where
    isFma :: String -> Bool
    isFma n = n `elem`
      [ "fmsubDouble#", "fnmaddDouble#", "fnmsubDouble#"
      , "fmsubFloat#", "fnmaddFloat#", "fnmsubFloat#" ]
    -- | One-operand spellings; a binary or ternary spelling applied
    -- to one argument falls through to the arity refusal.
    isUnary :: String -> Bool
    isUnary n = n /= "**##" && n /= "powerFloat#"
      && n /= "atan2Double#" && n /= "atan2Float#" && not (isFma n)
    -- | Single-argument double lane.
    singleDouble :: String -> [CilInstr] -> Lower (CilType, [CilInstr])
    singleDouble n c = case n of
      "fabsDouble#" -> do
        t <- freshSlot TInt64
        return (TFloat64,
          c ++ [ ICall bitConverterD2L, IStLoc t
               , ILdLoc t, ILdcI8 0x7FFFFFFFFFFFFFFF, IAnd
               , ICall bitConverterL2D ])
      "expm1Double#" -> compensated True True c
      "log1pDouble#" -> compensated False True c
      "asinhDouble#" -> asinhBody True c
      "acoshDouble#" -> acoshBody True c
      "atanhDouble#" -> atanhBody True c
      _ | Just m <- bclStem n ->
          return (TFloat64, c ++ [ICall (mathSite m)])
        | otherwise -> throwL ("internal: unhandled float transcendental: " ++ n)
    -- | Single-argument float lane (narrow around each operation).
    singleFloat :: String -> [CilInstr] -> Lower (CilType, [CilInstr])
    singleFloat n c = case n of
      "fabsFloat#" -> do
        t <- freshSlot TInt32
        return (TFloat64,
          c ++ [ IConv ConvR4, ICall bitConverterF2I, IStLoc t
               , ILdLoc t, ILdcI4 0x7FFFFFFF, IAnd
               , ICall bitConverterI2F, IConv ConvR8 ])
      "expm1Float#" -> compensated True False (c ++ rnd False)
      "log1pFloat#" -> compensated False False (c ++ rnd False)
      "asinhFloat#" -> asinhBody False c
      "acoshFloat#" -> acoshBody False c
      "atanhFloat#" -> atanhBody False c
      _ | Just m <- bclStem n ->
          return (TFloat64,
            c ++ [IConv ConvR4, ICall (mathSiteF m), IConv ConvR8])
        | otherwise -> throwL ("internal: unhandled float transcendental: " ++ n)
    -- | Rounding step: identity for doubles, @float32@ round-trip
    -- for floats so every operation rounds at single precision.
    rnd :: Bool -> [CilInstr]
    rnd True = []
    rnd False = [IConv ConvR4, IConv ConvR8]
    logC :: Bool -> [CilInstr]
    logC True = [ICall (mathSite "Log")]
    logC False = [IConv ConvR4, ICall (mathSiteF "Log"), IConv ConvR8]
    sqrtC :: Bool -> [CilInstr]
    sqrtC True = [ICall (mathSite "Sqrt")]
    sqrtC False = [IConv ConvR4, ICall (mathSiteF "Sqrt"), IConv ConvR8]
    -- | Cancellation-free @expm1@ (first argument 'True') and
    -- @log1p@ ('False'); see Note [Compensated expm1 and log1p].
    -- The kernel always runs in double precision; the 'Float#' lane
    -- narrows the finished result once.
    compensated :: Bool -> Bool -> [CilInstr] -> Lower (CilType, [CilInstr])
    compensated isExp isD c = do
      tx <- freshSlot TFloat64
      tu <- freshSlot TFloat64
      tm <- freshSlot TFloat64
      tr <- freshSlot TFloat64
      lX <- freshLabel "cmp$x"
      lN <- freshLabel "cmp$neg1"
      lU <- freshLabel "cmp$u"
      lD <- freshLabel "cmp$done"
      let setR = [IStLoc tr, IBr lD]
          pre | isExp = [ILdLoc tx, ICall (mathSite "Exp"), IStLoc tu]
              | otherwise = [ILdcR8 1, ILdLoc tx, IAdd, IStLoc tu]
          -- u == 1: the correction term vanishes, the result is x.
          unit = [ILdLoc tu, ILdcR8 1, IBeq lX, ILdLoc tu, ILdcR8 1, ISub, IStLoc tm]
          -- expm1 only: exp(x) - 1 == -1 means the result saturated.
          sat | isExp = [ILdLoc tm, ILdcR8 (-1), IBeq lN]
              | otherwise = []
          -- u - 1 == u: u is infinite or too large to correct.
          huge = [ILdLoc tm, ILdLoc tu, IBeq lU]
          core | isExp = [ ILdLoc tm, ILdLoc tx, IMul
                         , ILdLoc tu, ICall (mathSite "Log"), IDiv ]
               | otherwise = [ ILdLoc tu, ICall (mathSite "Log")
                             , ILdLoc tx, IMul, ILdLoc tm, IDiv ]
          atU | isExp = [ILdLoc tu]
              | otherwise = [ILdLoc tu, ICall (mathSite "Log")]
      return (TFloat64,
        c ++ [IStLoc tx] ++ pre ++ unit ++ sat ++ huge ++ core ++ setR
          ++ [ILabel lX, ILdLoc tx] ++ setR
          ++ [ILabel lN, ILdcR8 (-1)] ++ setR
          ++ [ILabel lU] ++ atU ++ setR
          ++ [ILabel lD, ILdLoc tr] ++ rnd isD)
    -- | 'asinh(x) = log(x + sqrt(x*x + 1))'.
    asinhBody :: Bool -> [CilInstr] -> Lower (CilType, [CilInstr])
    asinhBody isD c = do
      t <- freshSlot TFloat64
      return (TFloat64,
        c ++ [IStLoc t]
          ++ [ILdLoc t, IDup, IMul] ++ rnd isD
          ++ [ILdcR8 1, IAdd] ++ rnd isD
          ++ sqrtC isD ++ rnd isD
          ++ [ILdLoc t, IAdd] ++ rnd isD
          ++ logC isD ++ rnd isD)
    -- | 'acosh(x) = log(x + sqrt(x*x - 1))'.
    acoshBody :: Bool -> [CilInstr] -> Lower (CilType, [CilInstr])
    acoshBody isD c = do
      t <- freshSlot TFloat64
      return (TFloat64,
        c ++ [IStLoc t]
          ++ [ILdLoc t, IDup, IMul] ++ rnd isD
          ++ [ILdcR8 1, ISub] ++ rnd isD
          ++ sqrtC isD ++ rnd isD
          ++ [ILdLoc t, IAdd] ++ rnd isD
          ++ logC isD ++ rnd isD)
    -- | 'atanh(x) = log((1+x)/(1-x))/2'.
    atanhBody :: Bool -> [CilInstr] -> Lower (CilType, [CilInstr])
    atanhBody isD c = do
      t <- freshSlot TFloat64
      return (TFloat64,
        c ++ [IStLoc t]
          ++ [ILdcR8 1, ILdLoc t, IAdd] ++ rnd isD
          ++ [ILdcR8 1, ILdLoc t, ISub] ++ rnd isD
          ++ [IDiv] ++ rnd isD
          ++ logC isD
          ++ [ILdcR8 0.5, IMul] ++ rnd isD)
    -- | Fused-family compositions without hardware fusion (see the
    -- Note): 'fmsub(x,y,z) = x*y-z', 'fnmadd(x,y,z) = z-x*y',
    -- 'fnmsub(x,y,z) = -(x*y)-z'.
    fmaFamily :: String -> Bool -> [CilInstr] -> [CilInstr] -> [CilInstr]
      -> Lower (CilType, [CilInstr])
    fmaFamily n isD c1 c2 c3 = do
      t1 <- freshSlot TFloat64
      t2 <- freshSlot TFloat64
      t3 <- freshSlot TFloat64
      let pre = c1 ++ [IStLoc t1] ++ c2 ++ [IStLoc t2] ++ c3 ++ [IStLoc t3]
          prod = [ILdLoc t1, ILdLoc t2, IMul] ++ rnd isD
      case n of
        _ | n == "fmsubDouble#" || n == "fmsubFloat#" ->
              return (TFloat64, pre ++ prod ++ [ILdLoc t3, ISub] ++ rnd isD)
          | n == "fnmaddDouble#" || n == "fnmaddFloat#" ->
              return (TFloat64, pre ++ [ILdLoc t3] ++ prod ++ [ISub] ++ rnd isD)
          | otherwise ->
              return (TFloat64, pre ++ prod ++ [INeg, ILdLoc t3, ISub] ++ rnd isD)

-- Note [IEEE Bit Casts and Decoders]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'castDoubleToWord64#' and 'castWord64ToDouble#' are the identity on
-- the IEEE-754 bits ('BitConverter.DoubleToInt64Bits' and its
-- inverse), so NaN payloads, signaling NaNs and signed zeros survive
-- a round trip. 'decodeDouble_Int64#' and 'decodeFloat_Int#' follow
-- @rts/StgPrimFloat.c@: split the bits, return (0, 0) for either
-- zero, add the hidden bit (bit 52 for doubles, bit 23 for floats)
-- for normals, and left-normalize denormals so the mantissa always
-- has its hidden bit set, with the exponent decremented per shift.
-- Infinities and NaNs take the normal path with biased exponent
-- 0x7FF / 0xFF, exactly as the C routine does. A 'Float#' operand
-- rides the widened 'TFloat64' carrier and narrows with @conv.r4@
-- before its bits are read. Before this note's fix the float decoder
-- skipped the hidden bit for normals, returning mantissas below
-- 2^23, and the 'FloatBits' literal widened through @realToFrac@
-- (a 'Rational' round trip that mangles NaN); it now uses the exact
-- 'float2Double'. Wrong-arity applications of the
-- cast primops refuse closed (strict mode reports @unknown-primop@
-- with the argument count; no stub is emitted).

-- | Lower one mantissa/exponent decoder (see Note [Unboxed Float
-- Transcendentals and Decoding] and Note [IEEE Bit Casts and
-- Decoders]). The bit flow mirrors
-- @rts/StgPrimFloat.c@: split the raw bits, take the zero fast
-- path, add the hidden bit for normals, and normalize denormals by
-- left-shifting with exponent carry. Zero signs are deterministic
-- (see the Note).
lowerFloatDecode :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerFloatDecode name args = case args of
  [a] -> do
    (ty, code) <- lowerArg a
    c <- either throwL return (coerceTo TFloat64 (ty, code))
    case name of
      "decodeDouble_2Int#" -> do
        (pre, (tSign, tHi, tLo, tExp)) <- decodeDoubleBits c
        return (TObject,
          pre ++ [ ILdLoc tSign, IBox TInt64
                 , ILdLoc tHi, IBox TInt64
                 , ILdLoc tLo, IBox TInt64
                 , ILdLoc tExp, IBox TInt64
                 , INewObj valueTuple2Ctor
                 , INewObj valueTuple2Ctor
                 , INewObj valueTuple2Ctor ])
      "decodeDouble_Int64#" -> do
        (pre, (tSign, tHi, tLo, tExp)) <- decodeDoubleBits c
        tMan <- freshSlot TInt64
        return (TObject,
          pre ++ [ ILdLoc tSign
                 , ILdLoc tHi, ILdcI4 32, IShl
                 , ILdLoc tLo, IOr, IMul, IStLoc tMan
                 , ILdLoc tMan, IBox TInt64
                 , ILdLoc tExp, IBox TInt64
                 , INewObj valueTuple2Ctor ])
      "decodeFloat_Int#" -> decodeFloatI c
      _ -> throwL ("internal: unhandled float decoder: " ++ name)
  _ -> throwL ("primop arity mismatch: " ++ name)
  where
    -- | Shared 'Double#' bit decomposition: leaves the normalized
    -- @(sign, manHigh32, manLow32, exp)@ in fresh slots. The sign is
    -- @(bits < 0) ? -1 : 1@ on every input, including zero (see the
    -- Note for the deliberate deviation from the C routine).
    decodeDoubleBits :: [CilInstr]
      -> Lower ([CilInstr], (Word32, Word32, Word32, Word32))
    decodeDoubleBits c = do
      tBits <- freshSlot TInt64
      tSign <- freshSlot TInt64
      tHi <- freshSlot TInt64
      tLo <- freshSlot TInt64
      tExp <- freshSlot TInt64
      zeroL <- freshLabel "canon$decDZero"
      denormL <- freshLabel "canon$decDDenorm"
      normL <- freshLabel "canon$decDNorm"
      joinL <- freshLabel "canon$decDJoin"
      return
        ( c ++ [ICall bitConverterD2L, IStLoc tBits]
          -- Deterministic sign on every input.
          ++ [ ILdcI8 1, ILdLoc tBits, ILdcI8 0, IClt
             , IConv ConvI8, ILdcI8 2, IMul, ISub, IStLoc tSign ]
          -- Split into 32-bit halves.
          ++ [ ILdLoc tBits, ILdcI4 32, IShrUn
             , ILdcI8 0xFFFFFFFF, IAnd, IStLoc tHi
             , ILdLoc tBits, ILdcI8 0xFFFFFFFF, IAnd, IStLoc tLo
             -- Zero fast path (either sign).
             , ILdLoc tLo, ILdcI8 0, ICeq
             , ILdLoc tHi, ILdcI8 0x7FFFFFFF, IAnd
             , ILdcI8 0, ICeq, IAnd, IBrTrue zeroL
             -- Biased exponent minus the 1075 bias.
             , ILdLoc tHi, ILdcI4 20, IShrUn
             , ILdcI8 0x7FF, IAnd, ILdcI8 1075, ISub, IStLoc tExp
             -- Drop sign and exponent, keep the fraction.
             , ILdLoc tHi, ILdcI8 0xFFFFF, IAnd, IStLoc tHi
             -- Denormals (biased exponent zero) normalize.
             , ILdLoc tExp, ILdcI8 (-1075), ICeq, IBrTrue denormL
             -- Normals gain the hidden bit.
             , ILdLoc tHi, ILdcI8 0x100000, IOr, IStLoc tHi
             , IBr joinL
             -- Zero: mantissas and exponent are zero.
             , ILabel zeroL
             , ILdcI8 0, IStLoc tHi
             , ILdcI8 0, IStLoc tLo
             , ILdcI8 0, IStLoc tExp
             , IBr joinL
             -- Denormals: exponent starts at -1074 and the
             -- mantissa shifts left until the hidden bit sets.
             , ILabel denormL
             , ILdcI8 (-1074), IStLoc tExp
             , ILabel normL
             , ILdLoc tHi, ILdcI8 0x100000, IAnd
             , ILdcI8 0, ICeq, IBrFalse joinL
             , ILdLoc tHi, ILdcI4 1, IShl
             , ILdLoc tLo, ILdcI4 31, IShrUn, IOr
             , ILdcI8 0xFFFFFFFF, IAnd, IStLoc tHi
             , ILdLoc tLo, ILdcI4 1, IShl
             , ILdcI8 0xFFFFFFFF, IAnd, IStLoc tLo
             , ILdLoc tExp, ILdcI8 1, ISub, IStLoc tExp
             , IBr normL
             , ILabel joinL ]
        , (tSign, tHi, tLo, tExp) )
    -- | 'decodeFloat_Int#' over the 32-bit pattern.
    decodeFloatI :: [CilInstr] -> Lower (CilType, [CilInstr])
    decodeFloatI c = do
      tBits <- freshSlot TInt32
      tSign <- freshSlot TInt32
      tMan <- freshSlot TInt32
      tExp <- freshSlot TInt32
      zeroL <- freshLabel "canon$decFZero"
      denormL <- freshLabel "canon$decFDenorm"
      normL <- freshLabel "canon$decFNorm"
      joinL <- freshLabel "canon$decFJoin"
      tMan64 <- freshSlot TInt64
      tExp64 <- freshSlot TInt64
      return (TObject,
        c ++ [ IConv ConvR4, ICall bitConverterF2I, IStLoc tBits
             -- Deterministic sign on every input.
             , ILdcI4 1, ILdLoc tBits, ILdcI4 0, IClt
             , ILdcI4 2, IMul, ISub, IStLoc tSign
             -- Zero fast path (either sign).
             , ILdLoc tBits, ILdcI4 0x7FFFFFFF, IAnd
             , ILdcI4 0, ICeq, IBrTrue zeroL
             -- Biased exponent minus the 150 bias.
             , ILdLoc tBits, ILdcI4 23, IShrUn
             , ILdcI4 0xFF, IAnd, ILdcI4 150, ISub, IStLoc tExp
             -- Drop sign and exponent, keep the fraction.
             , ILdLoc tBits, ILdcI4 0x7FFFFF, IAnd, IStLoc tMan
             -- Normals gain the hidden bit; denormals normalize.
             , ILdLoc tExp, ILdcI4 (-150), ICeq, IBrTrue denormL
             -- Normals gain the hidden bit (bit 23).
             , ILdLoc tMan, ILdcI4 0x800000, IOr, IStLoc tMan
             , IBr joinL
             , ILabel denormL
             , ILdcI4 (-149), IStLoc tExp
             , ILabel normL
             , ILdLoc tMan, ILdcI4 0x800000, IAnd
             , ILdcI4 0, ICeq, IBrFalse joinL
             , ILdLoc tMan, ILdcI4 1, IShl, IStLoc tMan
             , ILdLoc tExp, ILdcI4 1, ISub, IStLoc tExp
             , IBr normL
             , ILabel zeroL
             , ILdcI4 0, IStLoc tMan
             , ILdcI4 0, IStLoc tExp
             , ILabel joinL
             -- Signed mantissa with the deterministic sign.
             , ILdLoc tSign, ILdLoc tMan, IMul
             , IConv ConvI8, IStLoc tMan64
             , ILdLoc tExp, IConv ConvI8, IStLoc tExp64
             , ILdLoc tMan64, IBox TInt64
             , ILdLoc tExp64, IBox TInt64
             , INewObj valueTuple2Ctor ])

lowerAddCarry :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerAddCarry name args = case args of
  [a1, a2] -> lowerAddCarry name [a1, a2, Ast.AstLitArg (Ast.NumberLiteral "int" "0")]
  [a1, a2, a3] -> do
    (c1, c2) <- wordPair a1 a2
    (ty3, code3) <- lowerArg a3
    c3 <- either throwL return (coerceTo TInt64 (ty3, code3))
    tA <- freshSlot TInt64
    tB <- freshSlot TInt64
    tC <- freshSlot TInt64
    tS1 <- freshSlot TInt64
    tK1 <- freshSlot TInt64
    tS <- freshSlot TInt64
    tK2 <- freshSlot TInt64
    tN <- freshSlot TInt64
    let signed = name == "addIntC#" || name == "subIntC#"
        sub = name == "subWordC#" || name == "subIntC#"
        -- | One stage: combine @x@ and @y@, store the value in @ts@
        -- and its carry\/borrow in @tk@.
        stage x y ts tk =
          (if sub then [ILdLoc x, ILdLoc y, ISub] else [ILdLoc x, ILdLoc y, IAdd])
            ++ [IStLoc ts] ++ carryOf x y ts tk
        -- | Carry\/borrow of @x +/- y = ts@: unsigned compares for
        -- word lanes, sign-bit overflow plus direction for int lanes
        -- (@k = ov * (1 - 2*neg)@: @+1@ on overflow-up, @-1@ on
        -- overflow-down).
        carryOf x y ts tk
          | signed =
              [ ILdLoc ts, ILdcI8 0, IClt, IConv ConvI8, IStLoc tN ]
                ++ ovBits x y ts
                ++ [ ILdLoc tN, ILdcI8 2, IMul, ILdcI8 1, ISub, INeg
                   , IMul, IStLoc tk ]
          | sub =
              [ ILdLoc x, ILdLoc ts, ICltUn, IConv ConvI8, IStLoc tk ]
          | otherwise =
              [ ILdLoc ts, ILdLoc x, ICltUn, IConv ConvI8, IStLoc tk ]
        -- | Overflow bit of @x +/- y = ts@: @(x^s)&(y^s)@ for add,
        -- @(x^y)&(x^s)@ for subtract, sign-extracted to @0@\/@1@.
        ovBits x y ts
          | sub = [ ILdLoc x, ILdLoc y, IXor, ILdLoc x, ILdLoc ts
                  , IXor, IAnd, ILdcI4 63, IShr, ILdcI8 1, IAnd ]
          | otherwise = [ ILdLoc x, ILdLoc ts, IXor, ILdLoc y
                        , ILdLoc ts, IXor, IAnd, ILdcI4 63, IShr
                        , ILdcI8 1, IAnd ]
    return (TObject,
      c1 ++ [IStLoc tA] ++ c2 ++ [IStLoc tB] ++ c3 ++ [IStLoc tC]
        ++ stage tA tB tS1 tK1
        ++ stage tS1 tC tS tK2
        ++ [ ILdLoc tS, IBox TInt64
           , ILdLoc tK1, ILdLoc tK2, IAdd, IBox TInt64
           , INewObj valueTuple2Ctor ])
  _ -> throwL ("primop arity mismatch: " ++ name)

-- | Lower @touch#@\/@keepAlive#@: evaluate the argument (keeping it
-- alive through the call), discard the value, and hand back a null
-- state token (or run the continuation for 2-arg @keepAlive#@).
lowerTouchOp :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerTouchOp name args = case args of
  [val] -> do
    (vty, code) <- lowerArg val
    let popVal = if vty == TVoid then [] else [IPop]
    return (TObject, code ++ popVal ++ [ILdNull])
  [val, k] | name == "keepAlive#" -> keepAliveGo val k
  [val, _, k] | name == "keepAlive#" -> keepAliveGo val k
  [val, _] -> do
    (vty, code) <- lowerArg val
    let popVal = if vty == TVoid then [] else [IPop]
    return (TObject, code ++ popVal ++ [ILdNull])
  _ -> throwL ("primop arity mismatch: " ++ name)
  where
    keepAliveGo val k = do
      (vty, vcode) <- lowerArg val
      keepBox <- if vty == TVoid
        then return [ILdNull]
        else either throwL return (boxCanon (vty, vcode))
      keepS <- freshSlot TObject
      resS <- freshSlot TObject
      callK <- callStatefulFun "keepAlive" k []
      return (TObject,
        keepBox ++ [IStLoc keepS]
          ++ callK ++ [IStLoc resS]
          ++ [ILdLoc keepS, IPop, ILdLoc resS])

-- | Lower @noDuplicate#@: the identity on the lowered argument, or a
-- null state token when the @State#@ argument was erased.
-- Note [Pointer Arithmetic on Interior Addresses]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'Addr#' values ride 'GhcAddr' objects (an owning byte array plus a
-- byte offset; see the sandbox note on 'GhcAddr' in 'GhcClrRtsGen'):
-- 'byteArrayContents#'/'mutableByteArrayContents#' build @(array, 0)@
-- and 'plusAddr#'/'int2Addr#' extend the pair. The boot-corpus census
-- counts 442 'plusAddr#' sites (pointer loops in 'CString'-style
-- code) plus 'eqAddr#'/'ltAddr#' comparisons and the address-relative
-- memory lanes (124 'indexWord8OffAddr#', 91 'writeWord8OffAddr#', 74
-- 'readWord8OffAddr#'): the whole model is completed here, never
-- per-use.
--
-- Equality compares the @(array, offset)@ pair, which is exact in
-- every case: distinct allocations are never equal, and two
-- derivations of the same address share the pair. Ordering across
-- different arrays has no meaning (native order is unspecified heap
-- order): same-array offsets compare exactly, and cross-array order
-- fails closed instead of fabricating an order. 'minusAddr#' on one
-- array is the exact offset difference (bases cancel) and likewise
-- fails closed across arrays. 'remAddr#' measures from the owning
-- array base, which is exact for null-base addresses from
-- 'int2Addr#' (the 'addr2Int#'/'int2Addr#' round-trip is the
-- identity); interior addresses measure from their array base, which
-- this Note documents because absolute addresses do not exist in the
-- sandbox. The null address decomposes to @(null, 0)@, so
-- null-against-null compares exactly. 'TString'-backed literal
-- addresses are refused: decoding a managed string payload as raw
-- bytes would silently pick an encoding, so those sites stay loud.
-- 'byteArrayContents#'/'mutableByteArrayContents#' are pure (their
-- 'GHC.Prim' types take no state token) and lower in the pure array
-- dispatcher. Address-relative element lanes ('*OffAddr*') reuse the
-- shared element core (see Note [Unboxed Element Lanes]) with the
-- base offset added; 'setAddrRange#' zeroes through 'Fill' (the
-- fill value is not a parameter), and the address copies blit
-- through 'Blit' (which already services the array copies).
-- Argument convention: kernels thread the legacy @NullAddrLiteral@
-- state token last, exactly like 'lowerStatefulOp'; the entry
-- guards drop one trailing null ('stripAddrState') before the lane
-- match, so a trailing null is never mistaken for an address, an
-- offset, or a length (every lane takes its address first).

-- | Admit the pointer-arithmetic spellings (see Note [Pointer
-- Arithmetic on Interior Addresses]). 'atomicExchangeAddrAddr#' is
-- stateful and lowers through 'lowerAddrMemOp'.
isAddrArith :: String -> Bool
isAddrArith name = name `elem`
  [ "plusAddr#", "minusAddr#", "remAddr#", "addr2Int#", "int2Addr#" ]

-- | Admit the address-comparison spellings (see Note [Pointer
-- Arithmetic on Interior Addresses]).
isAddrCmp :: String -> Bool
isAddrCmp name = name `elem`
  [ "eqAddr#", "neAddr#", "ltAddr#", "gtAddr#", "leAddr#", "geAddr#" ]

-- | True for stateful address-relative operations (see Note [Pointer
-- Arithmetic on Interior Addresses] and Note [Atomic Address
-- Read-Modify-Write]).
isAddrMemOp :: String -> Bool
isAddrMemOp name
  | name `elem`
      [ "setAddrRange#", "copyAddrToAddr#"
      , "copyAddrToAddrNonOverlapping#", "copyAddrToByteArray#"
      , "atomicExchangeAddrAddr#"
      , "atomicReadWordAddr#", "atomicWriteWordAddr#"
      , "fetchAddWordAddr#", "fetchSubWordAddr#"
      , "fetchAndWordAddr#", "fetchOrWordAddr#"
      , "fetchXorWordAddr#", "fetchNandWordAddr#"
      , "atomicCasWordAddr#"
      , "atomicCasWord8Addr#", "atomicCasWord16Addr#"
      , "atomicCasWord32Addr#", "atomicCasWord64Addr#"
      , "copyByteArrayToAddr#", "copyMutableByteArrayToAddr#" ] = True
  | otherwise = case lookupElemLane name of
      Just lane -> isAddrElemOp lane && elOp lane /= ElIndex
      Nothing -> False

-- | True for pure address-relative index operations (see Note
-- [Pointer Arithmetic on Interior Addresses]).
isAddrIndexOp :: String -> Bool
isAddrIndexOp name = case lookupElemLane name of
  Just lane -> isAddrElemOp lane && elOp lane == ElIndex
  Nothing -> False

-- | RTS sub-index for an address-relative lane from base-offset and
-- index codes (see Note [Pointer Arithmetic on Interior
-- Addresses]): the base plus the scaled (or absolute, for the
-- 'Word8OffAddrAs' family) index, shifted for word/object lanes.
laneSubOff :: ElemLane -> [CilInstr] -> [CilInstr] -> [CilInstr]
laneSubOff lane base i = sub
  where
    w = elWidth lane
    scaled = case elSrc lane of
      ElOffAddr
        -- Address-relative Char lanes are byte lanes (see Note
        -- [Static UTF-8/CString Rodata]): 'indexCharOffAddr#'
        -- reads one byte at the given byte offset, matching
        -- pinned GHC on primitive literals and CString loops.
        -- Array Char lanes keep their 4-byte element stride.
        | w == 1 || elRep lane == ElChar -> i
        | otherwise -> i ++ [ILdcI8 (fromIntegral w), IMul]
      _ -> i
    byteOff = base ++ scaled ++ [IAdd]
    sub = case elRep lane of
      ElAddr -> byteOff ++ [ILdcI4 3, IShrUn]
      ElStable -> byteOff ++ [ILdcI4 3, IShrUn]
      _ | w == 8 -> byteOff ++ [ILdcI4 3, IShrUn]
        | otherwise -> byteOff

-- | Decompose a lowered 'Addr#' value into setup code plus @(array,
-- offset)@ slots (see Note [Pointer Arithmetic on Interior
-- Addresses]). Null-safe: the null address yields @(null, 0)@.
decomposeAddr :: (CilType, [CilInstr]) -> Lower ([CilInstr], Word32, Word32)
decomposeAddr (ty, code)
  | ty == TString =
      throwL "address arithmetic on a string literal address"
  | otherwise = do
      tArr <- freshSlot TObject
      tOff <- freshSlot TInt64
      nonNullL <- freshLabel "canon$addrNonNull"
      endL <- freshLabel "canon$addrEnd"
      obj <- either throwL return (coerceTo TObject (ty, code))
      return
        ( obj ++ [ IDup, IBrTrue nonNullL
                 , IPop
                 , ILdNull, IStLoc tArr
                 , ILdcI8 0, IStLoc tOff
                 , IBr endL
                 , ILabel nonNullL
                 , ICastClass (TClass ghcAddrRef)
                 , IDup
                 , ILdFld ghcAddrArrSite, IStLoc tArr
                 , ILdFld ghcAddrOffSite, IStLoc tOff
                 , ILabel endL ]
        , tArr, tOff )

-- | Lower one pointer-arithmetic primop (see Note [Pointer
-- Arithmetic on Interior Addresses]). Results ride 'TObject' for
-- addresses and 'TInt64' for integers.
lowerAddrArith :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerAddrArith name args = case (name, args) of
  ("plusAddr#", [a, i]) -> do
    (setup, tArr, tOff) <- decomposeAddr =<< lowerArg a
    (tyI, codeI) <- lowerArg i
    n <- either throwL return (coerceTo TInt64 (tyI, codeI))
    newAddr <- either throwL return
      (boxToObject (TClass ghcAddrRef,
        setup ++ [ ILdLoc tArr, ILdLoc tOff ] ++ n
          ++ [IAdd, ICall ghcAddrNew]))
    return (TObject, newAddr)
  ("minusAddr#", [a1, a2]) -> do
    (setup1, tA1, tO1) <- decomposeAddr =<< lowerArg a1
    (setup2, tA2, tO2) <- decomposeAddr =<< lowerArg a2
    sameL <- freshLabel "canon$addrMinusSame"
    return (TInt64,
      setup1 ++ setup2
        ++ [ ILdLoc tA1, ILdLoc tA2, ICeq, IBrTrue sameL ]
        ++ throwExn "cross-array minusAddr#: meaningless address difference"
        ++ [ ILabel sameL, ILdLoc tO1, ILdLoc tO2, ISub ])
  ("remAddr#", [a, i]) -> do
    (setup, _, tOff) <- decomposeAddr =<< lowerArg a
    (tyI, codeI) <- lowerArg i
    n <- either throwL return (coerceTo TInt64 (tyI, codeI))
    return (TInt64, setup ++ [ILdLoc tOff] ++ n ++ [IRem])
  ("addr2Int#", [a]) -> do
    (setup, _, tOff) <- decomposeAddr =<< lowerArg a
    return (TInt64, setup ++ [ILdLoc tOff])
  ("int2Addr#", [i]) -> do
    (tyI, codeI) <- lowerArg i
    n <- either throwL return (coerceTo TInt64 (tyI, codeI))
    newAddr <- either throwL return
      (boxToObject (TClass ghcAddrRef, [ILdNull] ++ n ++ [ICall ghcAddrNew]))
    return (TObject, newAddr)
  _ -> throwL ("primop arity mismatch: " ++ name)

-- | Lower one address comparison (see Note [Pointer Arithmetic on
-- Interior Addresses]). Equality compares the @(array, offset)@
-- pair and is total; ordering needs one array and fails closed
-- across arrays. Results ride 'TInt64' as @1@\/@0@.
lowerAddrCmp :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerAddrCmp name args = case args of
  [a1, a2] -> do
    (setup1, tA1, tO1) <- decomposeAddr =<< lowerArg a1
    (setup2, tA2, tO2) <- decomposeAddr =<< lowerArg a2
    sameL <- freshLabel "canon$addrOrdSame"
    let eqCode =
          setup1 ++ setup2
            ++ [ ILdLoc tA1, ILdLoc tA2, ICeq
               , ILdLoc tO1, ILdLoc tO2, ICeq, IAnd ]
        ordered cmpCode = return (TInt64,
          setup1 ++ setup2
            ++ [ ILdLoc tA1, ILdLoc tA2, ICeq, IBrTrue sameL ]
            ++ throwExn "cross-array address order: no valid comparison"
            ++ [ ILabel sameL, ILdLoc tO1, ILdLoc tO2 ]
            ++ cmpCode)
    case name of
      "eqAddr#" -> return (TInt64, eqCode)
      "neAddr#" -> return (TInt64, eqCode ++ [ILdcI8 1, IXor])
      "ltAddr#" -> ordered [IClt, IConv ConvI8]
      "gtAddr#" -> ordered [ICgt, IConv ConvI8]
      "leAddr#" -> ordered [ICgt, ILdcI8 1, IXor]
      "geAddr#" -> ordered [IClt, ILdcI8 1, IXor]
      _ -> throwL ("internal: unhandled address comparison: " ++ name)
  _ -> throwL ("primop arity mismatch: " ++ name)

-- Note [ByteArray to Address Copies]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC 9.14 keeps 'copyByteArrayToAddr#' and
-- 'copyMutableByteArrayToAddr#' (@src soff dstAddr n s@) as written in
-- Final STG, the mirror of 'copyAddrToByteArray#'. The destination
-- 'Addr#' decomposes to @(array, byte offset)@ (See Note [Pointer
-- Arithmetic on Interior Addresses]) and the copy rides the shared
-- 'byteArrayBlit' lane, so overlap behaviour matches the other
-- address blits. 'copyMutableByteArrayNonOverlapping#' is the same
-- operation as 'copyMutableByteArray#' with a no-overlap contract
-- and lowers through that arm.
--
-- | Lower one stateful address-relative operation (see Note [Pointer
-- Arithmetic on Interior Addresses]). Results pair the null state
-- lane with the payload under the kernel convention (see
-- 'lowerCasIntArray').
--
-- Note [Atomic Address Read-Modify-Write]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC 9.14 threads the full-word address-atomic 'Addr#' family
-- through Final STG exactly as written: 'atomicReadWordAddr#' for the
-- atomic load, 'atomicWriteWordAddr#' for the atomic store, the
-- read-modify-write operators 'fetchAddWordAddr#'/
-- 'fetchSubWordAddr#'/'fetchAndWordAddr#'/'fetchOrWordAddr#'/
-- 'fetchXorWordAddr#'/'fetchNandWordAddr#' (each returning the
-- previously stored word), and 'atomicCasWordAddr#' comparing the
-- word lane against the expected value (the winner test is
-- @prev == expected@, exactly as the native primop specifies). Unlike
-- the array-indexed family (see Note [Atomic IntArray
-- Read-Modify-Write]), these take no index: the address decomposes
-- to @(array, byte offset)@ (see Note [Pointer Arithmetic on
-- Interior Addresses]) and the word sub-index is @offset >> 3@,
-- exact under GHC's word alignment of 8-byte elements (see Note
-- [Unboxed Element Lanes]). The store rides the shared word lane
-- (see 'writeWordOp'); each read-modify-write boxes the observed
-- word and rewrites the cell through a re-read plus the ALU operator
-- ('fetchNandWordAddr#' stores @~(old .&. operand)@, verified
-- against the pinned native run). Like 'lowerCasIntArray' and the
-- atomic read, the sequence is single-capability exact: this tier
-- has no preemptive scheduler, so no preemptive writer can
-- interleave the read-modify-write; true multi-threaded atomicity (a
-- locked or interlocked word lane) arrives with the scheduler and
-- its memory model, at which point this lowering is the caller of
-- that lane rather than its reimplementation. The sub-word
-- families lower separately (See Note [Sub-word Array
-- Compare-and-Swap] and Note [Sub-word Address Compare-and-Swap]).
lowerAddrMemOp :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerAddrMemOp name args = case (name, args) of
  (op, [aA, iA]) | Just lane <- lookupElemLane op
                 , isAddrElemOp lane
                 , elOp lane == ElRead -> do
    (tyA, codeA) <- lowerArg aA
    (setup, tArr, tOff) <- decomposeAddr (tyA, codeA)
    (tyI, codeI) <- lowerArg iA
    idx <- either throwL return (coerceTo TInt64 (tyI, codeI))
    let arrC = [ILdLoc tArr, ICastClass (TClass byteArrayRef)]
        subC = laneSubOff lane [ILdLoc tOff] idx
    (ty, code) <- either throwL return (elemReadCode lane arrC subC)
    boxed <- either throwL return (boxCanon (ty, code))
    return (TObject, setup ++ repairDupState boxed)
  (op, [aA, iA, vA]) | Just lane <- lookupElemLane op
                     , isAddrElemOp lane
                     , elOp lane == ElWrite -> do
    (tyA, codeA) <- lowerArg aA
    (setup, tArr, tOff) <- decomposeAddr (tyA, codeA)
    (tyI, codeI) <- lowerArg iA
    idx <- either throwL return (coerceTo TInt64 (tyI, codeI))
    (tyV, codeV) <- lowerArg vA
    let arrC = [ILdLoc tArr, ICastClass (TClass byteArrayRef)]
        subC = laneSubOff lane [ILdLoc tOff] idx
    store <- either throwL return (elemWriteCode lane arrC subC (tyV, codeV))
    return (TObject, setup ++ store ++ repairState [ILdNull])
  -- 'setAddrRange#' zeroes @len@ bytes at @addr + off@ (the fill
  -- value is not a parameter; see Note [Pointer Arithmetic on
  -- Interior Addresses]).
  ("setAddrRange#", [dA, offA, lenA]) -> do
    (tyD, codeD) <- lowerArg dA
    (setup, tArr, tOff) <- decomposeAddr (tyD, codeD)
    (tyO, codeO) <- lowerArg offA
    off <- either throwL return (coerceTo TInt64 (tyO, codeO))
    (tyN, codeN) <- lowerArg lenA
    n <- either throwL return (coerceTo TInt64 (tyN, codeN))
    fill <- either throwL return
      (typedCall "setAddrRange#" byteArrayFill
        [TClass byteArrayRef, TInt64, TInt64, TInt64]
        [(TClass byteArrayRef, [ILdLoc tArr])
        , (TInt64, [ILdLoc tOff] ++ off ++ [IAdd])
        , (TInt64, n), (TInt64, [ILdcI8 0])])
    return (TObject, setup ++ fill ++ repairState [ILdNull])
  ("copyAddrToAddr#", [sA, dA, nA]) ->
    lowerAddrBlit "copyAddrToAddr#" sA dA nA
  ("copyAddrToAddrNonOverlapping#", [sA, dA, nA]) ->
    lowerAddrBlit "copyAddrToAddrNonOverlapping#" sA dA nA
  ("copyAddrToByteArray#", [sA, dA, nA1, nA2]) -> do
    (tyS, codeS) <- lowerArg sA
    (setupS, tArrS, tOffS) <- decomposeAddr (tyS, codeS)
    (tyD, codeD) <- lowerArg dA
    dArr <- either throwL return (coerceTo (TClass byteArrayRef) (tyD, codeD))
    (tyN1, codeN1) <- lowerArg nA1
    n1 <- either throwL return (coerceTo TInt64 (tyN1, codeN1))
    (tyN2, codeN2) <- lowerArg nA2
    n2 <- either throwL return (coerceTo TInt64 (tyN2, codeN2))
    blit <- either throwL return
      (typedCall "copyAddrToByteArray#" byteArrayBlit
        [TClass byteArrayRef, TInt64, TClass byteArrayRef, TInt64, TInt64]
        [ (TClass byteArrayRef, [ILdLoc tArrS]), (TInt64, [ILdLoc tOffS])
        , (TClass byteArrayRef, dArr), (TInt64, n1), (TInt64, n2) ])
    return (TObject, setupS ++ blit ++ repairState [ILdNull])
  -- See Note [ByteArray to Address Copies].
  (op, [sA, soA, dA, nA]) | op == "copyByteArrayToAddr#"
                            || op == "copyMutableByteArrayToAddr#" -> do
    (tyS, codeS) <- lowerArg sA
    sArr <- either throwL return (coerceTo (TClass byteArrayRef) (tyS, codeS))
    (tyO, codeO) <- lowerArg soA
    sOff <- either throwL return (coerceTo TInt64 (tyO, codeO))
    (tyD, codeD) <- lowerArg dA
    (setupD, tArrD, tOffD) <- decomposeAddr (tyD, codeD)
    (tyN, codeN) <- lowerArg nA
    n <- either throwL return (coerceTo TInt64 (tyN, codeN))
    blit <- either throwL return
      (typedCall op byteArrayBlit
        [TClass byteArrayRef, TInt64, TClass byteArrayRef, TInt64, TInt64]
        [ (TClass byteArrayRef, sArr), (TInt64, sOff)
        , (TClass byteArrayRef, [ILdLoc tArrD]), (TInt64, [ILdLoc tOffD])
        , (TInt64, n) ])
    return (TObject, setupD ++ blit ++ repairState [ILdNull])
  ("atomicExchangeAddrAddr#", [aA, vA]) -> do
    (tyA, codeA) <- lowerArg aA
    (setup, tArr, tOff) <- decomposeAddr (tyA, codeA)
    (tyV, codeV) <- lowerArg vA
    newVal <- either throwL return (coerceTo TObject (tyV, codeV))
    oldS <- freshSlot TObject
    let sub = [ILdLoc tOff, ILdcI4 3, IShrUn]
        arrObj = (TClass byteArrayRef, [ILdLoc tArr, ICastClass (TClass byteArrayRef)])
    old <- either throwL return
      (typedCall "atomicExchangeAddrAddr#" byteArrayGetObj
        [TClass byteArrayRef, TInt64] [arrObj, (TInt64, sub)])
    setC <- either throwL return
      (typedCall "atomicExchangeAddrAddr#" byteArraySetObj
        [TClass byteArrayRef, TInt64, TObject]
        [arrObj, (TInt64, sub), (TObject, newVal)])
    return (TObject, setup ++ old ++ [IStLoc oldS] ++ setC ++ repairDupState [ILdLoc oldS])
  -- See Note [Atomic Address Read-Modify-Write]: the atomic load
  -- observes the decomposed word lane.
  ("atomicReadWordAddr#", [aA]) -> do
    (tyA, codeA) <- lowerArg aA
    (setup, tArr, tOff) <- decomposeAddr (tyA, codeA)
    readC <- either throwL return
      (readWordOp byteArrayGetWord TObject [ILdLoc tArr]
        TInt64 [ILdLoc tOff, ILdcI4 3, IShrUn])
    return (TObject, setup ++ repairDupState readC)
  -- See Note [Atomic Address Read-Modify-Write]: the atomic store
  -- rides the shared word lane.
  ("atomicWriteWordAddr#", [aA, vA]) -> do
    (tyA, codeA) <- lowerArg aA
    (setup, tArr, tOff) <- decomposeAddr (tyA, codeA)
    (tyV, codeV) <- lowerArg vA
    store <- either throwL return
      (writeWordOp byteArraySetWord TObject [ILdLoc tArr]
        TInt64 [ILdLoc tOff, ILdcI4 3, IShrUn] tyV codeV)
    return (TObject, setup ++ store ++ repairState [ILdNull])
  -- See Note [Atomic Address Read-Modify-Write]: each operator
  -- rewrites the decomposed cell through a re-read plus the ALU
  -- operator and reports the previously stored word.
  ("fetchAddWordAddr#", [aA, vA]) -> fetchAddrAlu [IAdd] aA vA
  ("fetchSubWordAddr#", [aA, vA]) -> fetchAddrAlu [ISub] aA vA
  ("fetchAndWordAddr#", [aA, vA]) -> fetchAddrAlu [IAnd] aA vA
  ("fetchOrWordAddr#", [aA, vA]) -> fetchAddrAlu [IOr] aA vA
  ("fetchXorWordAddr#", [aA, vA]) -> fetchAddrAlu [IXor] aA vA
  ("fetchNandWordAddr#", [aA, vA]) -> fetchAddrAlu [IAnd, INot] aA vA
  -- See Note [Atomic Address Read-Modify-Write]: compare-exchange
  -- over the decomposed word lane (mirrors 'lowerCasIntArray').
  ("atomicCasWordAddr#", [aA, oA, nA]) -> do
    (tyA, codeA) <- lowerArg aA
    (setup, tArr, tOff) <- decomposeAddr (tyA, codeA)
    (tyO, codeO) <- lowerArg oA
    old <- either throwL return (coerceTo TInt64 (tyO, codeO))
    (tyN, codeN) <- lowerArg nA
    new <- either throwL return (coerceTo TInt64 (tyN, codeN))
    skipL <- freshLabel "cas$addrSkip"
    let arrC = [ILdLoc tArr, ICastClass (TClass byteArrayRef)]
        idxC = [ILdLoc tOff, ILdcI4 3, IShrUn]
        body = arrC ++ idxC ++ [ICall byteArrayGetWord]
          ++ [IDup] ++ old ++ [ICeq, IBrFalse skipL]
          ++ arrC ++ idxC ++ new ++ [ICall byteArraySetWord]
          ++ [ILabel skipL]
    boxed <- either throwL return (boxToObject (TInt64, body))
    return (TObject, setup ++ repairDupState boxed)
  -- See Note [Sub-word Address Compare-and-Swap].
  (op, [aA, oA, nA]) | Just lane <- lookup op casAddrLanes -> do
    (tyA, codeA) <- lowerArg aA
    (setup, tArr, tOff) <- decomposeAddr (tyA, codeA)
    (tyO, codeO) <- lowerArg oA
    old <- either throwL return (coerceTo TInt64 (tyO, codeO))
    (tyN, codeN) <- lowerArg nA
    new <- either throwL return (coerceTo TInt64 (tyN, codeN))
    let arrC = [ILdLoc tArr, ICastClass (TClass byteArrayRef)]
        subC = laneSubOff lane [ILdLoc tOff] [ILdcI8 0]
    body <- casLaneBody op lane arrC subC old new
    boxed <- either throwL return (boxToObject (TInt64, body))
    return (TObject, setup ++ repairDupState boxed)
  _ -> throwL ("primop arity mismatch: " ++ name)
  where
    -- | Read-modify-write over the decomposed word lane (see Note
    -- [Atomic Address Read-Modify-Write]).
    fetchAddrAlu :: [CilInstr] -> Ast.AstArg -> Ast.AstArg
      -> Lower (CilType, [CilInstr])
    fetchAddrAlu ops aA vA = do
      (tyA, codeA) <- lowerArg aA
      (setup, tArr, tOff) <- decomposeAddr (tyA, codeA)
      (tyV, codeV) <- lowerArg vA
      (_, _, code) <- either throwL return
        (fetchAlu ops (TObject, [ILdLoc tArr])
          (TInt64, [ILdLoc tOff, ILdcI4 3, IShrUn]) (tyV, codeV))
      return (TObject, setup ++ repairDupState code)
    -- | Blit @len@ bytes between two addresses (see Note [Pointer
    -- Arithmetic on Interior Addresses]).
    lowerAddrBlit :: String -> Ast.AstArg -> Ast.AstArg -> Ast.AstArg
      -> Lower (CilType, [CilInstr])
    lowerAddrBlit what sA dA nA = do
      (tyS, codeS) <- lowerArg sA
      (setupS, tArrS, tOffS) <- decomposeAddr (tyS, codeS)
      (tyD, codeD) <- lowerArg dA
      (setupD, tArrD, tOffD) <- decomposeAddr (tyD, codeD)
      (tyN, codeN) <- lowerArg nA
      n <- either throwL return (coerceTo TInt64 (tyN, codeN))
      blit <- either throwL return
        (typedCall what byteArrayBlit
          [TClass byteArrayRef, TInt64, TClass byteArrayRef, TInt64, TInt64]
          [ (TClass byteArrayRef, [ILdLoc tArrS]), (TInt64, [ILdLoc tOffS])
          , (TClass byteArrayRef, [ILdLoc tArrD]), (TInt64, [ILdLoc tOffD])
          , (TInt64, n) ])
      return (TObject, setupS ++ setupD ++ blit ++ repairState [ILdNull])

-- | Lower one pure address-relative index (see Note [Pointer
-- Arithmetic on Interior Addresses]).
lowerAddrIndexOp :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerAddrIndexOp name args = case args of
  [aA, iA] | Just lane <- lookupElemLane name
           , isAddrElemOp lane
           , elOp lane == ElIndex -> do
    (tyA, codeA) <- lowerArg aA
    (setup, tArr, tOff) <- decomposeAddr (tyA, codeA)
    (tyI, codeI) <- lowerArg iA
    idx <- either throwL return (coerceTo TInt64 (tyI, codeI))
    let arrC = [ILdLoc tArr, ICastClass (TClass byteArrayRef)]
        subC = laneSubOff lane [ILdLoc tOff] idx
    (ty, code) <- either throwL return (elemReadCode lane arrC subC)
    return (ty, setup ++ code)
  _ -> throwL ("primop arity mismatch: " ++ name)

lowerIdentityOp :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerIdentityOp name args = case args of
  [] -> return (TObject, [ILdNull])
  [val] -> lowerArg val
  _ -> throwL ("primop arity mismatch: " ++ name)

-- | Lower @par#@: 1-arg @par# x :: Int#@ evaluates the spark, pops it,
-- and returns @1#@; 2-arg @par# sparked val@ evaluates @sparked@, pops
-- it, and returns @val@.
lowerParOp :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerParOp args = case args of
  [sparked] -> do
    (sty, scode) <- lowerArg sparked
    let popSpark = if sty == TVoid then [] else [IPop]
    return (TInt64, scode ++ popSpark ++ [ILdcI8 1])
  [sparked, val] -> do
    (sty, scode) <- lowerArg sparked
    let popSpark = if sty == TVoid then [] else [IPop]
    (ty, vcode) <- lowerArg val
    return (ty, scode ++ popSpark ++ vcode)
  _ -> throwL "primop arity mismatch: par#"

-- | Lower @seq#@: run the first argument for its effects (popping
-- its value unless it leaves none), then return the second.
lowerSeqOp :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerSeqOp args = case args of
  [first, second] -> do
    (fty, fcode) <- lowerArg first
    let popFirst = if fty == TVoid then [] else [IPop]
    (sty, scode) <- lowerArg second
    return (sty, fcode ++ popFirst ++ scode)
  _ -> throwL "primop arity mismatch: seq#"

-- | Lower reference-identity primops over objects: @ceq@ plus widening.
lowerPtrEq :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerPtrEq name args = case args of
  [a1, a2] -> do
    v1 <- lowerArg a1
    v2 <- lowerArg a2
    c1 <- case boxToObject v1 of
      Left err -> throwL err
      Right c -> return c
    c2 <- case boxToObject v2 of
      Left err -> throwL err
      Right c -> return c
    return (TInt64, c1 ++ c2 ++ [ICeq, IConv ConvI8])
  _ -> throwL ("primop arity mismatch: " ++ name)

-- | Lower @atomicModifyMutVar2#@ and @atomicModifyMutVar_#@: accepts
-- both 2-arg (@State#@ erased) and 3-arg forms, supporting top-level
-- callees, lambda-lifted locals, and higher-order @Pap@ function
-- values. Preserves the @ValueTuple2@-returning kernel convention while
-- handling standard GHC boxed-pair (@atomicModifyMutVar2#@) and
-- single-value (@atomicModifyMutVar_#@) update functions.
lowerAtomicModify :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerAtomicModify name args = case args of
  [mvA, fnArg] -> go mvA fnArg
  [mvA, fnArg, _] -> go mvA fnArg
  _ -> throwL ("primop arity mismatch: " ++ name)
  where
    go mvA fnArg = do
      env <- askEnv
      (mty, mcode) <- lowerArg mvA
      mv <- case coerceTo (TClass mutVarRef) (mty, mcode) of
        Left err -> throwL err
        Right c -> return c
      mvS <- freshSlot TObject
      oldS <- freshSlot TObject
      pS <- freshSlot TObject
      callFn <- invokeOne env fnArg oldS
      if name == "atomicModifyMutVar_#"
        then
          return (TObject,
            mv ++ [IStLoc mvS]
              ++ [ILdLoc mvS, ICall mutVarRead, IStLoc oldS]
              ++ callFn ++ [IStLoc pS]
              ++ [ILdLoc mvS, ILdLoc pS, ICall mutVarWrite]
              ++ [ILdLoc oldS, ILdLoc pS, INewObj valueTuple2Ctor])
        else do
          newS <- freshSlot TObject
          outS <- freshSlot TObject
          vtL <- freshLabel "amod$vt"
          conL <- freshLabel "amod$con"
          nonVtWriteL <- freshLabel "amod$write"
          doneL <- freshLabel "amod$done"
          return (TObject,
            mv ++ [IStLoc mvS]
              ++ [ILdLoc mvS, ICall mutVarRead, IStLoc oldS]
              ++ callFn ++ [IStLoc pS]
              ++ [ ILdLoc pS, IIsInst (TClass valueTuple2Ref), IBrTrue vtL
                 , ILdLoc pS, IIsInst (TClass conDataRef), IBrTrue conL
                 , ILdLoc pS, IStLoc newS, IBr nonVtWriteL
                 , ILabel conL
                 , ILdLoc pS, ICastClass (TClass conDataRef)
                 , ILdFld (FieldRefSite conDataRef "r0" TObject), IStLoc newS
                 , ILabel nonVtWriteL
                 , ILdLoc mvS, ILdLoc newS, ICall mutVarWrite
                 , ILdLoc oldS, ILdLoc pS, INewObj valueTuple2Ctor, IStLoc outS
                 , IBr doneL
                 , ILabel vtL
                 , ILdLoc mvS, ILdLoc pS, ILdFld valueTuple2Item1, ICall mutVarWrite
                 , ILdLoc pS, IStLoc outS
                 , ILabel doneL
                 , ILdLoc outS ])
    invokeOne env fnArg oldS = case fnArg of
      Ast.AstVar f
        | Just cal <- Map.lookup (identKey f) (leCallees env)
        , [pTy] <- calParams cal
        , calRet cal == TObject || isClassRet (calRet cal)
        , Right arg0 <- coerceTo pTy (TObject, [ILdLoc oldS]) -> do
            let site = CallSite (calHome cal) (calWrapper cal) False []
                  (calRet cal) [pTy]
            return (arg0 ++ [ICall site])
        | Just local <- Map.lookup (identKey f) (leLocals env)
        , length (lcParams local) == length (lcFreeVars local) + 1
        , lcRet local == TObject || isClassRet (lcRet local) -> do
            frees <- mapM loadFreeVar (lcFreeVars local)
            let full = frees ++ [(TObject, [ILdLoc oldS])]
            case mapM (uncurry coerceTo) (zip (lcParams local) full) of
              Right ps -> do
                let site = CallSite (leCode env) (lcMethod local) False []
                      (lcRet local) (lcParams local)
                return (concat ps ++ [ICall site])
              Left _ -> viaPap fnArg oldS
      _ -> viaPap fnArg oldS
    isClassRet (TClass _) = True
    isClassRet _ = False
    viaPap fnArg oldS = do
      pap <- lowerArg fnArg
      (_, appCode) <- emitApply 1 pap [(TObject, [ILdLoc oldS])]
      return appCode

-- | Lower @casIntArray# arr i old new@: compare the word lane against
-- the expected value, replacing it only on equality, and return the
-- previously stored value (so the winner test is @prev == old@, exactly
-- as the native primop specifies). The compare-exchange runs through
-- @GhcByteArray.AtomicCas@, an @Interlocked@ loop (see Note
-- [Interlocked Word-Lane Atomics] in "GhcClrRtsGen").
lowerCasIntArray :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerCasIntArray args = case args of
  [arrA, idxA, oldA, newA] -> do
    (aty, acode) <- lowerArg arrA
    (ity, icode) <- lowerArg idxA
    (oty, ocode) <- lowerArg oldA
    (nty, ncode) <- lowerArg newA
    arr <- case coerceTo (TClass byteArrayRef) (aty, acode) of
      Left err -> throwL err
      Right c -> return c
    i <- case coerceTo TInt64 (ity, icode) of
      Left err -> throwL err
      Right c -> return c
    old <- case coerceTo TInt64 (oty, ocode) of
      Left err -> throwL err
      Right c -> return c
    new <- case coerceTo TInt64 (nty, ncode) of
      Left err -> throwL err
      Right c -> return c
    -- One interlocked compare-exchange loop returns the observed
    -- word; the duplicating carrier keeps the payload in both lanes
    -- for the one- and two-binder multi-case shapes (see Note
    -- [Erased-State Result Carrier]).
    let body = arr ++ i ++ old ++ new ++ [ICall byteArrayAtomicCas]
    case boxToObject (TInt64, body) of
      Left err -> throwL err
      Right boxed -> return (TObject, repairDupState boxed)
  _ -> throwL "primop arity mismatch: casIntArray#"

-- | Lower @casArray#@\/@casSmallArray#@ @arr i expected new@ to the
-- @(# flag, value #)@ pair of the native primop: @flag = 0#@ and
-- @value = new@ when the reference compare won, @flag = 1#@ and
-- @value = @ the element actually found otherwise. See Note [Small
-- Array Shrink and Compare-Exchange] in "GhcClrRtsGen".
lowerCasObjArray :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerCasObjArray name args = case args of
  [arrA, idxA, oldA, newA] -> do
    arr <- lowerArg arrA >>= either throwL return . coerceTo (TClass ghcArrayRef)
    i <- lowerArg idxA >>= either throwL return . coerceTo TInt64
    old <- lowerArg oldA >>= either throwL return . boxToObject
    new <- lowerArg newA >>= either throwL return . boxToObject
    tA <- freshSlot (TClass ghcArrayRef)
    tI <- freshSlot TInt64
    tO <- freshSlot TObject
    tN <- freshSlot TObject
    tP <- freshSlot TObject
    tV <- freshSlot TObject
    okL <- freshLabel "casarr$ok"
    doneL <- freshLabel "casarr$done"
    return (TObject,
      arr ++ [IStLoc tA] ++ i ++ [IStLoc tI]
        ++ old ++ [IStLoc tO] ++ new ++ [IStLoc tN]
        ++ [ ILdLoc tA, ILdLoc tI, ILdLoc tO, ILdLoc tN
           , ICall ghcArrayCas, IStLoc tP
           , ILdLoc tP, ILdLoc tO, IBeq okL
           , ILdLoc tP, IStLoc tV, IBr doneL
           , ILabel okL, ILdLoc tN, IStLoc tV
           , ILabel doneL
           , ILdLoc tP, ILdLoc tO, ICeq, ILdcI4 0, ICeq
           , IConv ConvI8, IBox TInt64
           , ILdLoc tV
           , INewObj valueTuple2Ctor ])
  _ -> throwL ("primop arity mismatch: " ++ name)

-- | Narrow array compare-and-swap lanes (See Note [Sub-word Array
-- Compare-and-Swap]). The operation slot is unused: both the read
-- and the store consult width and representation only.
casArrayLanes :: [(String, ElemLane)]
casArrayLanes =
  [ ("casInt8Array#", ElemLane 1 ElInt ElArray ElWrite)
  , ("casInt16Array#", ElemLane 2 ElInt ElArray ElWrite)
  , ("casInt32Array#", ElemLane 4 ElInt ElArray ElWrite)
  , ("casInt64Array#", ElemLane 8 ElInt ElArray ElWrite)
  ]

-- Note [Sub-word Array Compare-and-Swap]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC 9.14 threads the narrow 'MutableByteArray#' compare-and-swap
-- family through Final STG exactly as written: 'casInt8Array#' (byte
-- index, 'Int8#'), 'casInt16Array#' (index in 16-bit units,
-- 'Int16#'), 'casInt32Array#' (index in 32-bit units, 'Int32#'), and
-- 'casInt64Array#' (index in 64-bit units, 'Int64#'). A direct
-- 'GHC.Exts' kernel keeps every spelling in @Main.dump-stg-final@
-- under @ghc -O2@; the full-word 'casIntArray#' arm does not cover
-- them. Each returns the previously stored element, so the winner
-- test is @prev == expected@, exactly as the native primop specifies.
--
-- Index scaling reuses the shared element core (See Note [Unboxed
-- Element Lanes]): 'laneSub' turns an element index into the RTS
-- sub-index, 'elemReadCode' sign-extends the observed lane, and
-- 'elemWriteCode' stores only that lane, so a successful 16-bit CAS
-- leaves the neighbouring bytes intact. The expected operand is
-- sign-extended the same way before @ceq@, which is how 'Int8#' @-5@
-- matches a stored @0xFB@. Like 'lowerCasIntArray', the sequence is
-- single-capability exact: this tier has no preemptive scheduler, so
-- no preemptive writer can interleave the read-compare-write; true
-- multi-threaded atomicity arrives with the scheduler, at which
-- point this lowering is the caller of that lane. The
-- address-relative twins are in Note [Sub-word Address
-- Compare-and-Swap].
--
-- | Lower one narrow array compare-and-swap. The previously stored
-- element, sign-extended, rides the duplicating erased-state carrier.
lowerCasArray :: String -> ElemLane -> [Ast.AstArg]
  -> Lower (CilType, [CilInstr])
lowerCasArray name lane args = case args of
  [arrA, idxA, oldA, newA] -> do
    (aty, acode) <- lowerArg arrA
    (ity, icode) <- lowerArg idxA
    (oty, ocode) <- lowerArg oldA
    (nty, ncode) <- lowerArg newA
    arr <- either throwL return (coerceTo (TClass byteArrayRef) (aty, acode))
    idx <- either throwL return (coerceTo TInt64 (ity, icode))
    old <- either throwL return (coerceTo TInt64 (oty, ocode))
    new <- either throwL return (coerceTo TInt64 (nty, ncode))
    arrS <- freshSlot (TClass byteArrayRef)
    idxS <- freshSlot TInt64
    let arrC = [ILdLoc arrS]
        subC = laneSub lane [ILdLoc idxS]
    body0 <- casLaneBody name lane arrC subC old new
    let body = arr ++ [IStLoc arrS] ++ idx ++ [IStLoc idxS] ++ body0
    boxed <- either throwL return (boxToObject (TInt64, body))
    return (TObject, repairDupState boxed)
  _ -> throwL ("primop arity mismatch: " ++ name)

-- | Address-relative narrow compare-and-swap lanes (See Note
-- [Sub-word Address Compare-and-Swap]); 'Word' representation so the
-- observed element zero-extends like the native 'WordN#' result.
casAddrLanes :: [(String, ElemLane)]
casAddrLanes =
  [ ("atomicCasWord8Addr#", ElemLane 1 ElWord ElOffAddr ElWrite)
  , ("atomicCasWord16Addr#", ElemLane 2 ElWord ElOffAddr ElWrite)
  , ("atomicCasWord32Addr#", ElemLane 4 ElWord ElOffAddr ElWrite)
  , ("atomicCasWord64Addr#", ElemLane 8 ElWord ElOffAddr ElWrite)
  ]

-- Note [Sub-word Address Compare-and-Swap]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC 9.14 keeps 'atomicCasWord8Addr#' and its 16/32/64 siblings
-- (@Addr# -> WordN# -> WordN# -> State# s -> (# State# s, WordN# #)@)
-- in Final STG. They are the address-relative twins of the
-- 'casIntNArray#' family (See Note [Sub-word Array Compare-and-Swap])
-- and share its compare-and-store core, 'casLaneBody'. The address
-- decomposes to (array, byte offset) (See Note [Pointer Arithmetic
-- on Interior Addresses]); 'laneSubOff' at element index 0 scales the
-- byte offset to the RTS sub-index. The lane is 'ElWord', so the
-- observed element zero-extends (a stored @0xFB@ reads back as 251,
-- never -5) and the expected operand is masked to the lane width
-- before @ceq@. A successful narrow store rewrites only its own
-- lane, leaving the neighbouring bytes intact. Like the array
-- family the sequence is single-capability exact.

-- | Shared compare-and-store core: leaves the observed element
-- (lane-extended) on the stack, storing @new@ only on a match.
casLaneBody :: String -> ElemLane -> [CilInstr] -> [CilInstr]
  -> [CilInstr] -> [CilInstr] -> Lower [CilInstr]
casLaneBody name lane arrC subC old new = do
  (rty, readC) <- either throwL return (elemReadCode lane arrC subC)
  when (rty /= TInt64)
    (throwL ("internal: cas lane not int64: " ++ name))
  expC <- narrowExpected (elWidth lane) (elRep lane) old
  writeC <- either throwL return
    (elemWriteCode lane arrC subC (TInt64, new))
  skipL <- freshLabel "cas$laneSkip"
  -- Both paths leave the observed element on the stack. The store
  -- is stack-balanced, so the skipped path and the taken path meet
  -- at one int64 (see 'lowerCasIntArray').
  return (readC ++ [IDup] ++ expC ++ [ICeq, IBrFalse skipL]
    ++ writeC ++ [ILabel skipL])
  where
    -- | Extend the expected word to the lane width exactly as
    -- 'elemReadCode' extends the stored lane, so @ceq@ sees two
    -- full lanes.
    narrowExpected :: Int -> ElemRep -> [CilInstr] -> Lower [CilInstr]
    narrowExpected 8 _ c = return c
    narrowExpected w ElWord c
      | w `elem` [1, 2, 4] =
          return (c ++ [ILdcI8 (2 ^ (8 * w) - 1), IAnd])
    narrowExpected 1 _ c =
      return (c ++ [ILdcI4 56, IShl, ILdcI4 56, IShr])
    narrowExpected 2 _ c =
      return (c ++ [ILdcI8 0xFFFF, IAnd, ILdcI4 48, IShl, ILdcI4 48, IShr])
    narrowExpected 4 _ c =
      return (c ++ [ILdcI4 32, IShl, ILdcI4 32, IShr])
    narrowExpected w _ _ =
      throwL ("internal: bad cas lane width: " ++ show w)

-- Note [MutVar Compare-Exchange]
--
-- @casMutVar# mv expected new@: compare the cell contents against
-- the expected value and store @new@ only on reference equality,
-- returning the previously stored value (so the winner test is
-- @prev == expected@, exactly as the native primop specifies). The
-- comparison is pointer equality on both backends: the native RTS
-- CASes the closure pointer, and the CIL lane uses @ceq@ on the two
-- object references. Kernels that thread the resident closure
-- through @expected@ (read-then-CAS, or the same let-bound variable)
-- agree deterministically; a structurally different @expected@
-- object fails on both.
--
-- The call targets the single canonical 'GhcMutVar.CompareExchange'
-- sequence (read-compare-conditional-write in plain verifiable CIL),
-- mirroring 'lowerCasIntArray': this tier has no preemptive scheduler
-- (@HsThread.Spawn@ verifies the child action but never schedules
-- it), so no preemptive writer can interleave the read-compare-write
-- (see the CAS rationale at 'lowerCasIntArray'). The call leaves
-- exactly the observed cell contents on the stack; the arm pairs it
-- once into both carrier lanes for the one- and two-binder
-- multi-case shapes (see Note [Erased-State Result Carrier]) and
-- declares the struct carrier honestly: the value is pure (never an
-- 'HsExn'), so the struct-typed projection path serves it with no
-- heap traffic. True multi-threaded atomicity (a locked or
-- interlocked cell lane) arrives with the scheduler and its memory
-- model, at which point the RTS method is the lane's implementation
-- rather than its caller.
--
-- Note [FinalizeWeak Finalizer Invocation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @finalizeWeak#@ kills the weak (@HsWeak.Die@, the RTS-owned
-- liveness flip) and then, when the @finalizer@ lane holds a @Pap@,
-- invokes it explicitly through the per-assembly @PapApply0@
-- dispatch on the lowering thread: never on a CLR finalizer thread
-- (@INV-HEAP-003@, @INV-RTS-002@). Null and non-Pap lanes (boxed
-- scalars ride the same object lane in kernels) skip the call via
-- @isinst Pap@, which is also the guard that keeps kernel finalizers
-- allocation-free. See Note [GCHandle Roots].
--
-- Note [deRefWeak Lane Order]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC 9.14 @deRefWeak#@ returns the flat triple
-- @(# State#, Int# alive, a #)@ (the JVM sibling in
-- @JvmPrimopLower@ reads it as @(flag, value)@), so after state
-- erasure the @MultiAlt@ binders are @[alive, target]@. The RTS
-- @HsWeak.DeRefPair@ carrier rides the opposite order
-- @(target, alive)@, which 'multiProjectNested' would project
-- positionally: the alive binder unboxed the target lane and the
-- target binder received the boxed flag (observed in the
-- simulator: @unbox.any@ of the null\/target lane). The lowering
-- therefore swaps the two lanes into a fresh pair. The legacy
-- kernel spelling (primop reps @["lifted"]@, as in the hand-built
-- @CilDllWriterCheck@ program) declares a single lifted result
-- and keeps the RTS order unchanged.
-- See Note [deRefWeak Lane Order].

-- | Lower @deRefWeak# wk@: the @(alive, target)@ pair for the
-- @MultiAlt@ projection (see Note [deRefWeak Lane Order]).
lowerDeRefWeak :: [Ast.AstRep] -> [(CilType, [CilInstr])]
  -> Lower (PairMode, CilType, [CilInstr])
lowerDeRefWeak reps [(ty, code)] = do
  weak <- case coerceTo (TClass hsWeakRef) (ty, code) of
    Left err -> throwL err
    Right c -> return c
  pair <- case reps of
    [Ast.AstRep "lifted"] -> return (weak ++ [ICall hsWeakDeRefPair])
    _ -> do
      slot <- freshSlot TObject
      return (weak ++ [ICall hsWeakDeRefPair, IStLoc slot
        , ILdLoc slot, ILdFld valueTuple2Item2
        , ILdLoc slot, ILdFld valueTuple2Item1
        , INewObj valueTuple2Ctor])
  return (AlreadyPaired, TObject, pair)
lowerDeRefWeak _ _ = throwL "primop arity mismatch: deRefWeak#"

-- | Lower @finalizeWeak# wk@: kill the weak, then invoke a Pap
-- finalizer when one is registered. Result rides the erased-state
-- carrier like every stateful effect (void payload).
lowerFinalizeWeak :: [(CilType, [CilInstr])]
  -> Lower (PairMode, CilType, [CilInstr])
lowerFinalizeWeak [(ty, code)] = do
  weak <- case coerceTo (TClass hsWeakRef) (ty, code) of
    Left err -> throwL err
    Right c -> return c
  wkS <- freshSlot (TClass hsWeakRef)
  finS <- freshSlot TObject
  doneL <- freshLabel "finalizeWeak$done"
  env <- askEnv
  let pap0 = CallSite (lePapHost env) "PapApply0" False []
        TObject [TObject]
      body = weak ++ [IStLoc wkS, ILdLoc wkS, ICall hsWeakDie
        , ILdLoc wkS, ILdFld hsWeakFinalizerSite, IStLoc finS
        , ILdLoc finS, IBrFalse doneL
        , ILdLoc finS, IIsInst (TClass papRef), IBrFalse doneL
        , ILdLoc finS, ICall pap0, IPop
        , ILabel doneL]
  return (PairIt, TVoid, body)
lowerFinalizeWeak _ = throwL "primop arity mismatch: finalizeWeak#"

-- Note [GCHandle Roots]
-- ~~~~~~~~~~~~~~~~~~~~~
-- @gcHandleAlloc#@\/@gcHandleTarget#@\/@gcHandleFree#@ are the
-- internal FFI-rooting primops (the @managedSlice#@ precedent):
-- @Alloc@ registers the target edge on an @HsGcHandle@ for the
-- duration of a foreign call, @TargetOf@ projects it (null after
-- @Free@), and @Free@ drops the edge. See @HsGcHandle@ in
-- 'GhcClrRtsGen' and @INV-FFI-002@.

-- | Lower @casMutVar# mv expected new@: reference-compare the cell
-- against the expected value, replacing it only on equality, and
-- return the previously stored value through the duplicating
-- erased-state carrier.
lowerCasMutVar :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerCasMutVar args = case args of
  [mvA, expA, newA] -> do
    (mty, mcode) <- lowerArg mvA
    (ety, ecode) <- lowerArg expA
    (nty, ncode) <- lowerArg newA
    mv <- case coerceTo (TClass mutVarRef) (mty, mcode) of
      Left err -> throwL err
      Right c -> return c
    expected <- case boxToObject (ety, ecode) of
      Left err -> throwL err
      Right c -> return c
    new <- case boxToObject (nty, ncode) of
      Left err -> throwL err
      Right c -> return c
    let body = mv ++ expected ++ new ++ [ICall mutVarCas]
    case boxToObject (TObject, body) of
      Left err -> throwL err
      Right boxed -> return (vtType vt2OODesc, repairDupState boxed)
  _ -> throwL "primop arity mismatch: casMutVar#"

-- | Call a known function with leading arguments plus a null state
-- lane for a higher-order stateful combinator. Top-level callees go
-- through the wrapper; lambda-lifted locals through their lifted
-- signature (free variables first, loaded from the enclosing scope).
-- Anything else (including Pap values) is refused with a
-- higher-order message the probe classifies.
callStatefulFun :: String -> Ast.AstArg -> [(CilType, [CilInstr])]
  -> Lower [CilInstr]
callStatefulFun what fun leading = case fun of
  Ast.AstVar f -> do
    env <- askEnv
    let key = identKey f
    case Map.lookup key (leCallees env) of
      Just cal -> do
        let wanteds = calParams cal
        if length wanteds == length leading + 1
          then do
            prefix <- case mapM (uncurry coerceTo) (zip wanteds leading) of
              Left _ -> throwL ("unsupported " ++ what ++ " function: " ++ key)
              Right ps -> return (concat ps)
            -- Total (See Note [Total List Indexing]): the state lane
            -- is the final parameter; an empty signature refuses
            -- closed instead of crashing on 'last'.
            stateTy <- case totalLast wanteds of
              Just w -> return w
              Nothing -> throwL ("unsupported " ++ what ++ " function: " ++ key)
            stateArg <- case coerceTo stateTy (TObject, [ILdNull]) of
              Left _ -> throwL ("unsupported " ++ what ++ " function: " ++ key)
              Right c -> return c
            -- A value-tuple struct result normalizes to the legacy
            -- two-object carrier the combinators project (see Note
            -- [Value-tuple structs]); anything else refuses as before.
            normSuffix <- case calRet cal of
              TObject -> return []
              TClass _ -> return []
              TValueType ref
                | Just desc <- vtDescOfType (TValueType ref) ->
                    vtCarrierSuffix what key desc
              other -> case boxPairSuffix other of
                Just suf -> return suf
                Nothing -> throwL ("unsupported " ++ what ++ " function: " ++ key)
            let site = CallSite (calHome cal) (calWrapper cal) False []
                  (calRet cal) wanteds
            return (prefix ++ stateArg ++ [ICall site] ++ normSuffix)
          else fallbackApply
      Nothing -> case Map.lookup key (leLocals env) of
        Just local -> do
          frees <- mapM loadFreeVar (lcFreeVars local)
          let wanteds = lcParams local
              full = frees ++ leading ++ [(TObject, [ILdNull])]
          if length wanteds == length full
            then do
              prefix <- case mapM (uncurry coerceTo) (zip wanteds full) of
                Left _ -> throwL ("unsupported " ++ what ++ " function: " ++ key)
                Right ps -> return (concat ps)
              normSuffix <- case lcRet local of
                TObject -> return []
                TClass _ -> return []
                TValueType ref
                  | Just desc <- vtDescOfType (TValueType ref) ->
                      vtCarrierSuffix what key desc
                other -> case boxPairSuffix other of
                  Just suf -> return suf
                  Nothing -> throwL ("unsupported " ++ what ++ " function: " ++ key)
              let site = CallSite (leCode env) (lcMethod local) False []
                    (lcRet local) wanteds
              return (prefix ++ [ICall site] ++ normSuffix)
            else fallbackApply
        Nothing -> fallbackApply
  _ -> fallbackApply
  where
    fallbackApply = do
      pap <- lowerArg fun
      let extras = leading ++ [(TObject, [ILdNull])]
      (_, code) <- emitApply (length extras) pap extras
      return code

-- | Re-pair a value with the null state lane (kernel convention for
-- unit payloads; payload-carrying sites use 'repairDupState'): the
-- lanes ride the all-object value-type carrier, so no heap
-- allocation remains (see Note [Value-tuple structs]).
repairState :: [CilInstr] -> [CilInstr]
repairState val = [ILdNull] ++ val ++ [INewObj (vtCtor vt2OODesc)]

-- | Re-pair a reference payload into both carrier lanes (see Note
-- [Erased-State Result Carrier]): the single-binder consumer reads
-- the payload from @item1@ and the two-binder consumer reads
-- @(state, payload)@ from @(item1, item2)@. The lanes ride the
-- all-object value-type carrier, so no heap allocation remains (see
-- Note [Value-tuple structs]).
repairDupState :: [CilInstr] -> [CilInstr]
repairDupState val = val ++ [IDup, INewObj (vtCtor vt2OODesc)]

-- | Pair a reference payload into the legacy boxed 'ValueTuple2'
-- carrier (see Note [STM Transaction Boundaries]): the
-- exception-capable STM combinators ('atomically#', 'catch#',
-- 'catchRetry#') promise @object@ results that may carry either a
-- pure pair or a short-circuiting 'HsExn' carrier, so both arms must
-- converge as genuine heap references -- a struct value and a
-- carrier reference never merge on one verifiable stack slot, and
-- class-token projections only hit boxed pairs.
pairBoxed :: [CilInstr] -> [CilInstr]
pairBoxed val = val ++ [IDup, INewObj valueTuple2Ctor]

-- | Normalize a bare scalar-lane call result (an unboxed @Int#@\/
-- @Float#@ action or handler after state erasure) into the legacy
-- @(null state, value)@ pair carrier the stateful combinators
-- project: box the on-stack lane (reference lanes already ride
-- @object@) under a null state lane. Anything else refuses closed
-- at the call site, exactly as before.
boxPairSuffix :: CilType -> Maybe [CilInstr]
boxPairSuffix ty = case ty of
  TInt64 -> Just [ILdNull, IBox TInt64, INewObj valueTuple2Ctor]
  TInt32 -> Just [ILdNull, IBox TInt32, INewObj valueTuple2Ctor]
  TFloat64 -> Just [ILdNull, IBox TFloat64, INewObj valueTuple2Ctor]
  TString -> Just [ILdNull, INewObj valueTuple2Ctor]
  TSzArray _ -> Just [ILdNull, INewObj valueTuple2Ctor]
  _ -> Nothing

-- | Normalize a value-tuple struct call result to the legacy
-- two-object carrier: stash the struct, re-box both lanes in order,
-- and pair them. Stateful combinators project lanes off the result,
-- so they keep working unchanged; the re-boxing mirrors exactly what
-- the boxed carrier held (see Note [Value-tuple structs]).
vtCarrierSuffix :: String -> String -> VtDesc -> Lower [CilInstr]
vtCarrierSuffix what key desc = do
  first <- case vtNarrow (vtLane1 desc) TObject of
    Just code -> return code
    Nothing -> throwL ("unsupported " ++ what ++ " function: " ++ key)
  second <- case vtNarrow (vtLane2 desc) TObject of
    Just code -> return code
    Nothing -> throwL ("unsupported " ++ what ++ " function: " ++ key)
  tmp <- freshSlot (vtType desc)
  return ([IStLoc tmp]
    ++ [ILdLoc tmp, ILdFld (vtItem1 desc)] ++ first
    ++ [ILdLoc tmp, ILdFld (vtItem2 desc)] ++ second
    ++ [INewObj valueTuple2Ctor])

-- Note [Object-Return Carrier Honesty]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A method that promises @object@ but whose body is a value-tuple
-- struct would deliver a bare struct value where every consumer
-- expects a genuine heap reference: class-token projections (@ldfld@
-- on @ValueTuple2.item1\/item2@) miss the struct's field rows in the
-- oracle and on real CoreCLR alike (observed as @uninitialized
-- instance field ... on ... .ctor@ across every STM kernel whose
-- action worker pairs its result, including the previously passing
-- @stmCommit@\/@stmRetry@ shapes). 'normMethodRet' re-pairs those
-- struct results into the legacy boxed 'ValueTuple2' at the method
-- boundary -- the same normalization 'vtCarrierSuffix' performs at
-- struct-typed call sites -- so every @object@-typed value is a
-- genuine reference downstream. Pure struct-typed paths (stateful
-- primop pairs, two-rep workers) keep their zero-heap structs
-- untouched; only the struct-as-object lie is repaired, and any
-- other mismatch keeps the existing 'finishBody' refusal.
normMethodRet :: CilType -> String -> (CilType, [CilInstr])
  -> Lower (CilType, [CilInstr])
normMethodRet ret key (have@(TValueType _), code)
  | ret == TObject
  , Just desc <- vtDescOfType have =
      fmap (\suffix -> (TObject, code ++ suffix))
        (vtCarrierSuffix "method" key desc)
normMethodRet _ _ body = return body

-- | Push the action as an explicit update frame (popped after the
-- call, reverted by 'raise#' on the exception path): the action is
-- Pap'd through its target table entry, or through the lifted
-- local's capture when it is a local function.
frameAction :: String -> Ast.AstArg -> Lower ([CilInstr], [CilInstr])
frameAction what fun = case fun of
  Ast.AstVar f -> do
    env <- askEnv
    let key = identKey f
    pap <- case Map.lookup key (leCallees env) of
      Just _ -> case Map.lookup ("top:" ++ key) (lePaps env) of
        Just tgt -> emitPap tgt []
        Nothing -> lowerArg fun
      Nothing -> case Map.lookup key (leLocals env) of
        Just local -> do
          frees <- mapM loadFreeVar (lcFreeVars local)
          papForLocal key local frees
        Nothing -> lowerArg fun
    let (ty, code) = pap
    pushed <- case coerceTo TObject (ty, code) of
      Left _ -> throwL ("unsupported " ++ what ++ " function: " ++ key)
      Right c -> return c
    return (pushed ++ [ICall updatePush], [ICall updatePop])
  _ -> do
    pap <- lowerArg fun
    pushed <- case coerceTo TObject pap of
      Left _ -> throwL ("unsupported " ++ what ++ " function: value")
      Right c -> return c
    return (pushed ++ [ICall updatePush], [ICall updatePop])

-- Note [STM Transaction Boundaries]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @atomically#@ runs its action under a fresh transaction and commits
-- exactly when the action delivers a pure value: the result carrier
-- is discriminated exactly like 'lowerCatch' ('HsExnIsExn'). A pure
-- value commits (flushing tentative writes) and returns through the
-- boxed pair carrier; any exception discards (rolling tentative
-- writes back) and propagates the carrier itself so an enclosing
-- 'catch#' observes it -- committing on the exception path would
-- both publish partial writes and swallow the exception into a
-- value. A 'retry#' (tag-1) sentinel discards and re-executes from a
-- fresh transaction: the single-capability blocking approximation
-- (no preemptive writer exists on this tier, so a bare top-level
-- retry spins exactly where native code would block). The pure arm
-- pairs into the legacy boxed 'ValueTuple2' (see 'pairBoxed'), never
-- the struct carrier: the result may be an 'HsExn' reference, and a
-- struct value and a carrier reference never merge verifiably.
--
-- | Lower @atomically# act s@: run the action under a fresh
-- transaction, committing on a pure value and aborting (discard plus
-- propagate) on an exception; retry re-executes (see Note [STM
-- Transaction Boundaries]).
lowerAtomically :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerAtomically args = case args of
  [act] -> go act
  [act, _] -> go act
  _ -> throwL "primop arity mismatch: atomically#"
  where
    go act = localEnv clearProtectedTail $ do
      call <- callStatefulFun "atomically" act []
      (push, pop) <- frameAction "atomically" act
      txn <- freshSlot (TClass stmTxnRef)
      r <- freshSlot TObject
      val <- freshSlot TObject
      loopL <- freshLabel "atomically$loop"
      pureL <- freshLabel "atomically$pure"
      exnL <- freshLabel "atomically$exn"
      doneL <- freshLabel "atomically$done"
      return (TObject,
        [ ILabel loopL
        , ICall stmTxnNew, IDup, IStLoc txn, ICall stmTxnBegin ]
          ++ push ++ call ++ pop ++ [IStLoc r]
          ++ [ ILdLoc r, ICall hsExnIsExn, IBrFalse pureL
             , ILdLoc r, ICall hsExnTagOf, ILdcI4 1, ICeq
             , IBrFalse exnL
             , ILdLoc txn, ICall stmTxnDiscard, ICall stmTxnEnd
             , IBr loopL
             , ILabel pureL
             , ILdLoc r, ILdFld valueTuple2Item2, IStLoc val
             , ILdLoc txn, ICall stmTxnCommit, ICall stmTxnEnd ]
          ++ pairBoxed [ILdLoc val] ++ [IBr doneL]
          ++ [ ILabel exnL
             , ILdLoc txn, ICall stmTxnDiscard, ICall stmTxnEnd
             , ILdLoc r, ILabel doneL ])

-- | Peek at the pending-async queue head into @q@ through a balanced
-- @MaskPush@\/@MaskPop@ pair (null when empty). Callers gate on the
-- current masking state; the pair never changes the net depth, so a
-- peek is safe at any safe point.
peekPending :: Word32 -> [CilInstr]
peekPending q = [ICall maskPush, ICall maskPop, IStLoc q]

-- Note [Explicit-Stack Async Delivery]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Async delivery is cooperative (@INV-RTS-001@\/@002@): @throwTo#@
-- only enqueues ('MaskEnqueue'), and pending payloads surface as
-- 'HsExn' carriers at safe points, never through host SEH and never
-- by preemption. The safe points lowered here are: @catch#@ entry
-- and @catch#@ action exit (only while unmasked), @mask*@ exit
-- (@MaskPop@), and @unmask*@ entry\/exit (the unmasked region).
-- @lowerUnmask@ pops every outer mask level for the action (a
-- non-null pop delivers at entry, skipping the action), restores
-- the saved depth on both paths, and surfaces newly queued payloads
-- at exit only when the saved depth was zero. A synchronous carrier
-- result never absorbs a queued payload: @lowerMask@ re-enqueues it
-- (tail-most, so multi-payload FIFO order can rotate) and
-- @lowerCatch@ leaves it queued behind the carrier.
--
-- | Lower @catch# act handler s@: push a catch frame, run the
-- action, and on an 'HsExn' carrier run the handler on the payload.
-- The pure value pairs into the boxed carrier (see Note [STM
-- Transaction Boundaries]): an exception propagating through the
-- handler keeps its carrier shape, so both arms converge as genuine
-- references. See Note [Explicit-Stack Async Delivery] for the
-- entry\/exit pending-delivery checks bracketing the action.
lowerCatch :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerCatch args = case args of
  [act, handler] -> go act handler
  [act, handler, _] -> go act handler
  _ -> throwL "primop arity mismatch: catch#"
  where
    go act handler = localEnv clearProtectedTail $ do
      callA <- callStatefulFun "catch" act []
      (push, pop) <- frameAction "catch" act
      r <- freshSlot TObject
      e <- freshSlot TObject
      v <- freshSlot TObject
      hr <- freshSlot TObject
      -- See Note [Concurrency Core Lowering]: the pinned @forkIO2@
      -- child-thread handler resolves to @HsThread.ForkIO2@; any
      -- other handler keeps the general stateful-function path (and
      -- its honest refusals for arbitrary externals).
      callH <- case handler of
        Ast.AstVar h | isForkIO2Ident h ->
          return ([ILdLoc e] ++ [ICall forkIO2Site])
        _ -> callStatefulFun "catch" handler [(TObject, [ILdLoc e])]
      q <- freshSlot TObject
      noExn <- freshLabel "catch$pure"
      done <- freshLabel "catch$done"
      hPure <- freshLabel "catch$handler$pure"
      hExn <- freshLabel "catch$handler$exn"
      endL <- freshLabel "catch$end"
      runL <- freshLabel "catch$run"
      afterL <- freshLabel "catch$after"
      return (TObject,
        [ICall catchPush]
          -- Entry safe point (unmasked only): a queued async becomes
          -- the action result carrier, so the handler below runs
          -- without executing the action at all.
          ++ [ ICall maskDepth, ILdcI4 0, ICeq, IBrFalse runL ]
          ++ peekPending q
          ++ [ ILdLoc q, IBrFalse runL
             , ILdLoc q, ICall hsExnNew, IStLoc r, IBr afterL
             , ILabel runL ]
          ++ push ++ callA ++ pop ++ [IStLoc r]
          -- Exit safe point: a pure action that queued an async
          -- (throwTo# to this thread) surfaces it instead of its
          -- value; a synchronous carrier keeps priority and the
          -- payload stays queued for the enclosing safe point.
          ++ [ ILdLoc r, ICall hsExnIsExn, IBrTrue afterL
             , ICall maskDepth, ILdcI4 0, ICeq, IBrFalse afterL ]
          ++ peekPending q
          ++ [ ILdLoc q, IBrFalse afterL
             , ILdLoc q, ICall hsExnNew, IStLoc r
             , ILabel afterL, ICall catchPop ]
          ++ [ ILdLoc r, ICall hsExnIsExn, IBrFalse noExn
             , ILdLoc r, ICall hsExnPayloadOf, IStLoc e ]
          -- A handler that itself throws (nested catch#) returns the
          -- raw 'HsExn' carrier, not a pair: discriminate before
          -- projecting, and propagate the carrier untouched so the
          -- enclosing 'catch#' observes the rethrow.
          ++ callH ++ [ IStLoc hr, ILdLoc hr, ICall hsExnIsExn
                      , IBrFalse hPure, ILdLoc hr, IBr hExn
                      , ILabel hPure, ILdLoc hr, ILdFld valueTuple2Item2
                      , IStLoc v, IBr done ]
          ++ [ ILabel noExn, ILdLoc r, ILdFld valueTuple2Item2
             , IStLoc v, ILabel done ]
          ++ pairBoxed [ILdLoc v] ++ [IBr endL, ILabel hExn, ILabel endL, INop])

-- | Lower @catchRetry#@\/@catchSTM# m1 m2 s@: run @m1@ tentatively
-- under a fresh transaction; on the tag-1 retry sentinel discard it
-- (rolling @m1@'s writes back) and run @m2@ instead, otherwise commit
-- it so @m1@'s writes persist. Without the tentative scope @m1@'s
-- writes would commit directly and the discard could never roll them
-- back (the @stmRetry@ leak: @7 + 99 = 106@ instead of @7 + 1 = 8@).
-- A genuine exception in @m1@ (any tag but 1) discards and propagates
-- past @m2@: committing would publish partial writes, and running
-- the alternative would swallow the failure. The @m2@ result is
-- discriminated the same way, so an exception there propagates
-- instead of projecting a value off the carrier. Pure arms pair into
-- the boxed carrier (see Note [STM Transaction Boundaries]).
lowerCatchRetry :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerCatchRetry args = case args of
  [m1, m2] -> go m1 m2
  [m1, m2, _] -> go m1 m2
  _ -> throwL "primop arity mismatch: catchRetry#"
  where
    go m1 m2 = localEnv clearProtectedTail $ do
      call1 <- callStatefulFun "retry-handler" m1 []
      call2 <- callStatefulFun "retry-handler" m2 []
      r <- freshSlot TObject
      txn <- freshSlot (TClass stmTxnRef)
      take1 <- freshLabel "orelse$take1"
      m2ok <- freshLabel "orelse$altok"
      exn1 <- freshLabel "orelse$exn"
      done <- freshLabel "orelse$done"
      return (TObject,
        [ ICall stmTxnNew, IDup, IStLoc txn, ICall stmTxnBegin ]
          ++ call1 ++ [IStLoc r]
          ++ [ ILdLoc r, ICall hsExnIsExn, IBrFalse take1
             , ILdLoc r, ICall hsExnTagOf, ILdcI4 1, ICeq
             , IBrFalse exn1
             , ILdLoc txn, ICall stmTxnDiscard ]
          ++ call2 ++ [IStLoc r]
          ++ [ ILdLoc r, ICall hsExnIsExn, IBrFalse m2ok
             , ILdLoc r, IBr done
             , ILabel m2ok ]
          ++ pairBoxed [ILdLoc r, ILdFld valueTuple2Item2] ++ [IBr done]
          ++ [ ILabel take1
             , ILdLoc txn, ICall stmTxnCommit ]
          ++ pairBoxed [ILdLoc r, ILdFld valueTuple2Item2] ++ [IBr done]
          ++ [ ILabel exn1
             , ILdLoc txn, ICall stmTxnDiscard
             , ILdLoc r, ILabel done ])

-- | Lower @maskAsyncExceptions#@\/@maskUninterruptible# act s@:
-- mask, run the action, then surface a queued async as an 'HsExn'
-- carrier (or the plain value when nothing was queued).
lowerMask :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerMask args = case args of
  [act] -> go act
  [act, _] -> go act
  _ -> throwL "primop arity mismatch: maskAsyncExceptions#"
  where
    go act = localEnv clearProtectedTail $ do
      call <- callStatefulFun "mask" act []
      (push, pop) <- frameAction "mask" act
      r <- freshSlot TObject
      q <- freshSlot TObject
      noQ <- freshLabel "mask$noq"
      pureL <- freshLabel "mask$pure"
      done <- freshLabel "mask$done"
      keepL <- freshLabel "mask$keep"
      return (TObject,
        [ICall maskPush] ++ push ++ call ++ pop ++ [IStLoc r]
          ++ [ ICall maskPop, IStLoc q
             , ILdLoc r, ICall hsExnIsExn, IBrFalse pureL
             -- Synchronous carrier wins, but the popped pending
             -- payload is not absorbed: re-enqueue it for the next
             -- safe point (see Note [Explicit-Stack Async Delivery]).
             , ILdLoc q, IBrFalse keepL, ILdLoc q, ICall maskEnqueue
             , ILabel keepL, ILdLoc r, IBr done
             , ILabel pureL
             , ILdLoc q, IBrFalse noQ
             , ILdLoc q, ICall hsExnNew, IBr done
             , ILabel noQ ]
          -- Pure arm returns the boxed carrier (pairBoxed), like
          -- 'lowerCatch': consumers read ValueTuple2 class fields
          -- off the declared TObject result, never struct lanes.
          ++ pairBoxed [ILdLoc r, ILdFld valueTuple2Item2]
          ++ [ILabel done, INop])

-- | Lower @unmaskAsyncExceptions# act s@: run the action at mask
-- depth zero. The saved depth is popped level by level first (each
-- @MaskPop@ on a queued payload delivers at entry: the depth is
-- restored and the action never runs), the action then executes
-- unmasked so nested safe points deliver, and the saved depth is
-- pushed back on every path. See Note [Explicit-Stack Async
-- Delivery].
lowerUnmask :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerUnmask args = case args of
  [act] -> go act
  [act, _] -> go act
  _ -> throwL "primop arity mismatch: unmaskAsyncExceptions#"
  where
    go act = localEnv clearProtectedTail $ do
      call <- callStatefulFun "mask" act []
      (push, pop) <- frameAction "mask" act
      saved <- freshSlot TInt32
      r <- freshSlot TObject
      q <- freshSlot TObject
      popL <- freshLabel "unmask$pop"
      deliverL <- freshLabel "unmask$deliver"
      pushDL <- freshLabel "unmask$pushd"
      deliverDoneL <- freshLabel "unmask$deliverdone"
      runL <- freshLabel "unmask$run"
      pushL <- freshLabel "unmask$push"
      afterL <- freshLabel "unmask$after"
      pureL <- freshLabel "unmask$pure"
      noSurfL <- freshLabel "unmask$nosurf"
      doneL <- freshLabel "unmask$done"
      return (TObject,
        [ ICall maskDepth, IStLoc saved
        , ILabel popL, ICall maskDepth, ILdcI4 0, ICeq, IBrTrue runL
        , ICall maskPop, IStLoc q, ILdLoc q, IBrTrue deliverL, IBr popL
        , ILabel deliverL
        , ILabel pushDL, ICall maskDepth, ILdLoc saved, IClt
        , IBrFalse deliverDoneL, ICall maskPush, IBr pushDL
        , ILabel deliverDoneL, ILdLoc q, ICall hsExnNew, IBr doneL
        , ILabel runL ]
          ++ push ++ call ++ pop ++ [IStLoc r]
          ++ [ ILabel pushL, ICall maskDepth, ILdLoc saved, IClt
             , IBrFalse afterL, ICall maskPush, IBr pushL
             , ILabel afterL
             , ILdLoc r, ICall hsExnIsExn, IBrFalse pureL
             , ILdLoc r, IBr doneL
             , ILabel pureL
             -- Surface payloads queued during the action only when
             -- the region was entered unmasked (saved depth zero);
             -- inside an outer mask they stay queued for its exit.
             , ILdLoc saved, ILdcI4 0, ICeq, IBrFalse noSurfL ]
          ++ peekPending q
          ++ [ ILdLoc q, IBrFalse noSurfL
             , ILdLoc q, ICall hsExnNew, IBr doneL
             , ILabel noSurfL ]
          ++ pairBoxed [ILdLoc r, ILdFld valueTuple2Item2]
          ++ [IBr doneL, ILabel doneL, INop])

-- | Lower @runRW# act s@: the action's own pair is already the
-- result, so no re-pairing.
lowerRunRW :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerRunRW args = case args of
  [act] -> go act
  [act, _] -> go act
  _ -> throwL "primop arity mismatch: runRW#"
  where
    go act = do
      call <- callStatefulFun "runRW" act []
      return (TObject, call)

-- | Lower @tagToEnum#@: the integer tag selects the nullary
-- constructor with that tag from the tycon table.
lowerTagToEnum :: Maybe Ast.AstIdent -> [Ast.AstArg]
  -> Lower (CilType, [CilInstr])
lowerTagToEnum tycon args = case args of
  [tagA] -> case tycon of
    Nothing -> throwL "tagToEnum needs a tycon annotation"
    Just ty -> do
      env <- askEnv
      entries <- case Map.lookup (tyconKey ty) (leTycons env) of
        Nothing -> throwL ("unknown tycon: " ++ tyconKey ty)
        Just es -> return es
      (tagTy, tagCode) <- lowerArg tagA
      intTag <- case coerceTo TInt32 (tagTy, tagCode) of
        Right c -> return c
        Left _ -> throwL "tagToEnum needs an integer tag"
      arms <- mapM (tagArm env) entries
      slot <- freshSlot TInt32
      endL <- freshLabel "tag$end"
      defL <- freshLabel "tag$default"
      let dispatch = intTag ++ [IStLoc slot]
            ++ concatMap (\(tag, lbl, _) ->
                [ILdLoc slot, ILdcI4 (fromInteger tag), IBeq lbl]) arms
            ++ [IBr defL]
      armCodes <- mapM (tagArmCode endL) arms
      return (TObject, dispatch ++ concat armCodes
        ++ [ILabel defL, ILdNull, IBr endL]
        ++ [ILabel endL, INop])
  _ -> throwL "primop arity mismatch: tagToEnum#"
  where
    -- | One arm: nullary constructor code for the tag.
    tagArm :: LEnv -> (Integer, String)
      -> Lower (Integer, Label, [CilInstr])
    tagArm env (tag, key) = do
      shape <- case Map.lookup key (leCons env) of
        Nothing -> throwL ("unknown constructor: " ++ key)
        Just s -> return s
      let nullaryConData =
            [ ILdcI4 (fromInteger tag)
            , ILdcI8 0, ILdcI8 0, ILdcI8 0, ILdcR8 0
            , ILdNull, ILdNull, ILdNull, ILdNull
            , ILdNull, ILdNull, ILdNull, ILdNull
            , ILdcI4 0, INewArr TObject
            , INewObj conDataCtor ]
      code <- case shape of
        ConFields tag2 []
          | tag2 == tag -> return nullaryConData
        ConSum tag2 0
          | tag2 == tag -> return nullaryConData
        _ -> throwL ("tagToEnum needs nullary constructors: " ++ key)
      lbl <- freshLabel "tag$arm"
      return (tag, lbl, code)
    tagArmCode :: Label -> (Integer, Label, [CilInstr]) -> Lower [CilInstr]
    tagArmCode endL (_, lbl, code) =
      return ([ILabel lbl] ++ code ++ [IBr endL])

-- | Lower a same-module call: coerce arguments and emit @tail.@ for
-- tail-position calls into the depth set (see Note [Tail cycles and
-- depth threading]); a direct self-tail call on a @$clrDirect@
-- worker with unboxed primitive parameters and result
-- ('directPrimLoop') emits @tail. call@ of that worker, and every
-- other direct self-tail call compiles to a CIL back-edge instead.
-- Calls from a depth-having method to a
-- depth-guarded callee target the worker with the threaded token
-- (unchanged on tail edges, @depth + 1@ otherwise); every other call
-- targets the wrapper, which forwards @depth 0@.
-- Under-application builds a defunctionalized 'Pap' (code plus
-- captured arguments); over-application calls the exact prefix and
-- applies the remainder through the per-assembly 'PapApplyK'
-- dispatch.
lowerKnownCall :: LEnv -> Ast.AstIdent -> [Ast.AstArg] -> Callee
  -> Lower (CilType, [CilInstr])
lowerKnownCall env fun args cal = do
  lowered <- mapM lowerArg args
  let wanteds = calParams cal
      key = identKey fun
      isSelf = key == leSelfKey env
      -- Worker targeting needs depth on both sides: depth-set
      -- callees called from depth-less methods still enter through
      -- the depth-0 wrapper, exactly as before.
      workerTarget = calDepth cal && leHasDepth env
      target = if workerTarget then calWorker cal else calWrapper cal
      sigParams = if workerTarget then wanteds ++ [TInt32] else wanteds
      site = CallSite (calHome cal) target False []
        (calRet cal) sigParams
      -- A tail edge retains no frame, so it consumes no budget; the
      -- return must match the enclosing method (otherwise the early
      -- @ret@ 'endArm' emits would carry the wrong type).
      tailEdge = leTail env && workerTarget
        && csReturn site == leRet env
  case compare (length lowered) (length wanteds) of
    LT -> case Map.lookup ("top:" ++ key) (lePaps env) of
      -- A home closure under-applied in call position builds its
      -- Pap exactly like value position (see 'varRef'): the wrapper
      -- genuinely exists, so this is not a lenient-only stub.
      Just tgt -> emitPap tgt lowered
      -- An under-applied declared external resolves through its
      -- external 'PapExt' target (same rule as value position), but
      -- only under leniency; anything else stays loud.
      Nothing | leLenient env -> case Map.lookup key (leExtVals env) of
        Just tgt -> emitPap tgt lowered
        Nothing -> throwL ("unknown Pap target: " ++ key)
      Nothing -> throwL ("unknown Pap target: " ++ key)
    GT -> do
      let (prefix, extra) = splitAt (length wanteds) lowered
      coerced <- case zipWith coerceTo wanteds prefix of
        codes -> case sequence codes of
          Left err -> throwL err
          Right parts -> return (concat parts)
      -- Over-application applies extra arguments after the call, so
      -- the edge is never terminal: it keeps the consuming
      -- discipline and stays a plain call.
      depthCode <- if workerTarget
        then return [ILdArg (leDepthIdx env), ILdcI4 1, IAdd]
        else return []
      tmp <- freshSlot (calRet cal)
      rest <- emitApply (length extra) (calRet cal,
        coerced ++ depthCode ++ [ICall site, IStLoc tmp, ILdLoc tmp]) extra
      return rest
    EQ -> case (leLoop env, tailEdge, isSelf) of
      -- Unboxed primitive loops tail-call the @$clrDirect@ worker
      -- directly (fall through to the general tail edge below);
      -- every other direct self-tail edge is a CIL back-edge.
      (Just loopL, True, True)
        | not (directPrimLoop wanteds (calRet cal)) ->
          (calRet cal,) <$> emitSelfLoop loopL (calRet cal) 0
            wanteds lowered
      _ -> do
        coerced <- case zipWith coerceTo wanteds lowered of
          codes -> case sequence codes of
            Left err -> throwL err
            Right parts -> return (concat parts)
        depthCode <- if workerTarget
          then if tailEdge
            then return [ILdArg (leDepthIdx env)]
            else return [ILdArg (leDepthIdx env), ILdcI4 1, IAdd]
          else return []
        let call = if tailEdge then ITail (ICall site) else ICall site
        return (calRet cal, coerced ++ depthCode ++ [call])

-- | End a case arm: a method-terminal tail call keeps its @tail.@
-- prefix and returns directly (the only verifiable @tail.@ shape, see
-- Note [Tail call verification]); every other arm rejoins the merge
-- label. The call-site gate already requires the call's return to
-- match the enclosing method's return, so the early @ret@ always
-- carries exactly the method result.
endArm :: Label -> [CilInstr] -> [CilInstr]
endArm endL code = case reverse code of
  (ITail _ : _) -> code ++ [IRet]
  _ -> code ++ [IBr endL]

-- | Compile a direct self-tail call as a CIL back-edge: evaluate the
-- declared arguments into fresh temporaries (later arguments may
-- still read the current parameters), store them into the parameter
-- slots, and branch to the method loop head. The depth token is
-- untouched: a loop iteration retains no frame, so it consumes no
-- budget. A dead default value follows the branch so the unreachable
-- fallthrough still verifies.
emitSelfLoop :: Label -> CilType -> Word32 -> [CilType]
  -> [(CilType, [CilInstr])] -> Lower [CilInstr]
emitSelfLoop loopL ret baseIdx wanteds lowered = do
  parts <- case sequence (zipWith coerceTo wanteds lowered) of
    Left err -> throwL err
    Right ps -> return ps
  tmps <- mapM freshSlot wanteds
  let fill = concat [code ++ [IStLoc t] | (code, t) <- zip parts tmps]
      back = concat [[ILdLoc t, IStArg idx]
                    | (t, idx) <- zip tmps [baseIdx ..]]
  return (fill ++ back ++ [IBr loopL] ++ defaultFor ret)

-- | Lower a direct call to a lambda-lifted local function. Free
-- variables ride first (all boxed to @object@), then the declared
-- parameters. Calling convention mirrors 'lowerKnownCall': a
-- depth-set callee reached from a depth-having method targets the
-- worker with the threaded token.
lowerDirectLocal :: LEnv -> Ast.AstIdent -> [Ast.AstArg] -> LocalCallee
  -> Lower (CilType, [CilInstr])
lowerDirectLocal env fun args local = do
  lowered <- mapM lowerArg args
  -- Lambda-lifted signatures carry the captured free variables first;
  -- a direct call supplies the declared arguments while the caller
  -- reloads the captures from its own scope (the STG call leaves them
  -- implicit). Calls from bindings that capture nothing behave
  -- exactly as before.
  freeVals <- mapM loadFreeVar (lcFreeVars local)
  let wanteds = lcParams local
      key = identKey fun
      isSelf = key == leSelfKey env
      nFree = length (lcFreeVars local)
      workerTarget = lcDepth local && leHasDepth env
      target = case (workerTarget, lcWorker local) of
        (True, Just worker) -> worker
        _ -> lcMethod local
      sigParams = if workerTarget then wanteds ++ [TInt32] else wanteds
      site = CallSite (leCode env) target False []
        (lcRet local) sigParams
      full = freeVals ++ lowered
      tailEdge = leTail env && workerTarget
        && csReturn site == leRet env
  if length freeVals > length wanteds
    then throwL ("internal: lifted arity mismatch: " ++ key)
    else case compare (length lowered) (length wanteds - length freeVals) of
      LT -> case lcPapKey local of
        Just papKey -> case Map.lookup papKey (lePaps env) of
          Just tgt -> emitPap tgt full
          Nothing -> throwL ("unknown Pap target: " ++ papKey)
        Nothing -> throwL ("partial application of local function: " ++ key)
      GT -> do
        let (prefix, extra) = splitAt (length wanteds) full
        coerced <- case zipWith coerceTo wanteds prefix of
          codes -> case sequence codes of
            Left err -> throwL err
            Right parts -> return (concat parts)
        -- Over-application applies extra arguments after the call, so
        -- the edge is never terminal: it keeps the consuming
        -- discipline and stays a plain call.
        depthCode <- if workerTarget
          then return [ILdArg (leDepthIdx env), ILdcI4 1, IAdd]
          else return []
        tmp <- freshSlot (lcRet local)
        emitApply (length extra) (lcRet local,
          coerced ++ depthCode ++ [ICall site, IStLoc tmp, ILdLoc tmp]) extra
      EQ -> case (leLoop env, tailEdge, isSelf) of
        -- Loop back-edges only reassign the declared parameters: the
        -- leading capture slots are loop-invariant (the call would
        -- just reload them), so they are skipped here.
        (Just loopL, True, True)
          | not (directPrimLoop (drop nFree wanteds) (lcRet local)) ->
            (lcRet local,) <$> emitSelfLoop loopL (lcRet local)
              (fromIntegral nFree) (drop nFree wanteds) lowered
        _ -> do
          coerced <- case zipWith coerceTo wanteds full of
            codes -> case sequence codes of
              Left err -> throwL err
              Right parts -> return (concat parts)
          depthCode <- if workerTarget
            then if tailEdge
              then return [ILdArg (leDepthIdx env)]
              else return [ILdArg (leDepthIdx env), ILdcI4 1, IAdd]
            else return []
          let call = if tailEdge then ITail (ICall site) else ICall site
          return (lcRet local, coerced ++ depthCode ++ [call])

-- | Build a 'Pap' value for a lambda-lifted local in value position:
-- the code plus the lifted free variables. The Pap construction guard
-- rejects cyclic capture (@pap-cycle@) instead of looping forever.
papForLocal :: String -> LocalCallee -> [(CilType, [CilInstr])]
  -> Lower (CilType, [CilInstr])
papForLocal key local freeVals = do
  env <- askEnv
  if key `elem` lePapStack env
    then return (TObject, [ILdNull])
    else do
      let papKey = maybe ("local:" ++ key) id (lcPapKey local)
      case Map.lookup papKey (lePaps env) of
        Nothing -> throwL ("unknown Pap target: " ++ papKey)
        Just tgt -> localEnv (\e -> e { lePapStack = key : lePapStack e })
          (emitPap tgt freeVals)

-- | Build a defunctionalized 'Pap': the per-assembly code plus a
-- freshly allocated @object[]@ of canonically boxed captures.
emitPap :: PapTarget -> [(CilType, [CilInstr])]
  -> Lower (CilType, [CilInstr])
emitPap tgt captured = do
  Lower (\_ st -> Right ((), st { lsUsedPaps = Set.insert (papTargetCode tgt) (lsUsedPaps st) }))
  boxed <- case mapM boxCanon captured of
    Left err -> throwL err
    Right parts -> return parts
  arr <- buildSpillArray boxed
  return (TClass papRef, [ILdcI4 (fromIntegral (papTargetCode tgt) :: Int32)]
    ++ arr ++ [INewObj papCtor])
  where
    buildSpillArray :: [[CilInstr]] -> Lower [CilInstr]
    buildSpillArray parts = case buildSpill parts of
      Left err -> throwL err
      Right code -> return code

-- | Per-assembly Pap application entry name for @k@ extra arguments
-- (emitted into each code class by the Pap pre-pass; see
-- 'lowerPapApplyMethods').
papApplyName :: Int -> String
papApplyName k = "PapApply" ++ show k

-- | Apply a Pap value to @k@ extra arguments through the per-assembly
-- @PapApplyK@ dispatch (switches on the code, checks the captured
-- count, unboxes, calls, re-boxes; the default arm yields null).
-- Extras are canonically boxed; the result rides 'TObject'. A
-- method-terminal application (tail position returning 'TObject')
-- carries @tail.@ so Pap-mediated tail cycles release the caller
-- frame (see Note [Pap tail transparency]); every other site stays
-- a plain call. 'fixTailCalls' strips the prefix wherever the method
-- epilogue does not immediately return from it, so the non-terminal
-- shape is always a plain call with the same continuation. Inner
-- split links (@k > 'maxPapApply@) feed the outer link, so they
-- never take the tail fast-path.
emitApply :: Int -> (CilType, [CilInstr]) -> [(CilType, [CilInstr])]
  -> Lower (CilType, [CilInstr])
emitApply k pap extras
  | k > maxPapApply
  , (e0 : rest) <- extras = do
      mid <- localEnv (\e -> e { leTail = False }) $
        emitApply 1 pap [e0]
      emitApply (length rest) mid rest
emitApply k (papTy, papCode) extras = do
  -- See Note [Join continuations as parameters]: a statically
  -- scalar (or void) function value is ill-typed IR -- a 'Pap'
  -- position never holds an unboxed scalar. Boxing it and calling
  -- the dispatch would die at runtime with 'InvalidCastException',
  -- so every Pap-application producer refuses here instead.
  case papTy of
    TObject -> return ()
    TClass _ -> return ()
    -- A value-tuple struct in function position is ill-typed IR, but
    -- the boxed carrier lowers the same shape (and dies the same way
    -- at runtime), so the struct boxes and dispatches identically
    -- instead of refusing (see Note [Value-tuple structs]).
    TValueType _
      | Just _ <- vtDescOfType papTy -> return ()
    _ -> throwL ("higher-order apply of scalar value: " ++ show papTy)
  papObj <- case coerceTo TObject (papTy, papCode) of
    Left err -> throwL err
    Right c -> return c
  boxed <- case mapM boxCanon extras of
    Left err -> throwL err
    Right parts -> return parts
  env <- askEnv
  let tailCall = leTail env && leRet env == TObject
      site = CallSite (lePapHost env) (papApplyName k) False []
        TObject (TObject : replicate k TObject)
      call = if tailCall then ITail (ICall site) else ICall site
  return (TObject, papObj ++ concat boxed ++ [call])

-- | Pap targets in code order (deterministic switch emission).
papTargets :: Map.Map String PapTarget -> [PapTarget]
papTargets = sortOn papTargetCode . Map.elems

-- | Maximum extra-argument count with a dedicated dispatch entry.
-- The corpus needs up to six missing arguments.
maxPapApply :: Int
maxPapApply = 6

-- Note [Pap saturation over-application]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- An opaque Pap applied to more extras than its remaining arity
-- (@total > plen@) saturates: the exact prefix call runs first and
-- its (closure) result is applied to the remaining extras through
-- @PapApplyE@ (@E = total - plen@, @1 <= E <= K@ for Paps built by
-- 'emitPap', whose captured count is below @plen@). The saturation
-- hop is method-terminal, so it carries @tail.@ (see Note [Tail call
-- verification]). Only a forged Pap whose excess exceeds the extras
-- supplied (@E > K@, unreachable from 'emitPap' values) yields null.
-- Known over-application never reaches here (direct callers use the
-- GT arm in 'lowerKnownCall'); this arm serves opaque values.
--
-- | Emit the per-assembly @PapApplyK@ dispatch entries (@K = 0..6@):
-- each switches on the Pap code, completes exact applications
-- (unboxing captured and extra lanes per the target signature),
-- rebuilds under-applied Paps with the extended capture, and
-- saturates over-applied Paps (see Note [Pap saturation
-- over-application]). Locals are @total@ (captured plus extras),
-- @code@, the rebuilt array, and the copy index. The first argument
-- is the Pap dispatch host class the saturation hop calls back into.
lowerPapApplyMethods :: CilTypeRef -> [PapTarget] -> Either String [CilMethod]
lowerPapApplyMethods host targets =
  mapM applyMethod [0 .. maxPapApply]
  where
    applyMethod :: Int -> Either String CilMethod
    applyMethod k = do
      body <- dispatch k
      return (CilMethod (papApplyName k) TObject params True True
        False True methodLocals Nothing (body ++ [ILdNull, IRet]) Nothing False)
      where
        params = ("pap", TObject)
          : [("x" ++ show i, TObject) | i <- [0 .. k - 1]]
        methodLocals = [ CilLocal TInt32 False, CilLocal TInt32 False
                       , CilLocal (TSzArray TObject) False
                       , CilLocal TInt32 False ]
    dispatch :: Int -> Either String [CilInstr]
    dispatch k = do
      arms <- mapM (targetArm k) (zip [0 ..] targets)
      return ([ ILdArg 0, ILdFld papArgsSite, ILdLen, IConv ConvI4
        , ILdcI4 (fromIntegral k :: Int32), IAdd, IStLoc 0
        , ILdArg 0, ILdFld papCodeSite, IStLoc 1 ]
        ++ concat arms)
    targetArm :: Int -> (Int, PapTarget) -> Either String [CilInstr]
    targetArm k (i, tgt) = do
      body <- branch k tgt i
      -- A non-matching code skips this arm's body and tries the next
      -- arm: without the skip the beq targets the very next
      -- instruction (a no-op) and every application runs arm 0's
      -- body. Every body path ends in ret, so control never falls
      -- off the end into the next arm.
      return ([ILdLoc 1, ILdcI4 (fromIntegral (papTargetCode tgt) :: Int32)
        , IBeq lbl, IBr next]
        ++ [ILabel lbl] ++ body
        ++ [ILabel next])
      where
        lbl = Label ("apply" ++ show k ++ "$t" ++ show i)
        next = Label ("apply" ++ show k ++ "$t" ++ show i ++ "$next")
    branch :: Int -> PapTarget -> Int -> Either String [CilInstr]
    branch k tgt i = do
      done <- complete k tgt
      sat <- saturatePapApply k tgt i
      return ([ ILdLoc 0, ILdcI4 (fromIntegral plen :: Int32)
        , IBeq (Label exact)
        , ILdLoc 0, ILdcI4 (fromIntegral plen :: Int32)
        , IBlt (Label under) ]
        ++ sat
        ++ [ ILabel (Label under) ]
        ++ rebuild k code
        ++ [ ILabel (Label exact) ] ++ done)
      where
        code = papTargetCode tgt
        plen = targetArity tgt
        exact = "apply" ++ show k ++ "$t" ++ show i ++ "$e"
        under = "apply" ++ show k ++ "$t" ++ show i ++ "$u"
    targetArity :: PapTarget -> Int
    targetArity (PapTop _ _ params _ _ _) = length params
    targetArity (PapLocal _ _ params _ _ _) = length params
    targetArity (PapExt _ n _ _ _) = n
    -- | Rebuild @Pap(code, captured ++ extras)@: copy the captured
    -- lanes, then store each extra at its extended index.
    rebuild :: Int -> Int -> [CilInstr]
    rebuild k code =
      [ ILdLoc 0, INewArr TObject, IStLoc 2
      , ILdcI4 0, IStLoc 3
      , ILabel (Label loop)
      , ILdLoc 3, ILdLoc 0, ILdcI4 (fromIntegral k :: Int32), ISub
      , IBge (Label done)
      , ILdLoc 2, ILdLoc 3
      , ILdArg 0, ILdFld papArgsSite, ILdLoc 3, ILdElem ElemRef
      , IStElem ElemRef
      , ILdLoc 3, ILdcI4 1, IAdd, IStLoc 3
      , IBr (Label loop)
      , ILabel (Label done) ]
        ++ concat
          [ [ ILdLoc 2, ILdLoc 0
            , ILdcI4 (fromIntegral (k - j) :: Int32), ISub
            , ILdArg (fromIntegral (j + 1) :: Word32), IStElem ElemRef ]
          | j <- [0 .. k - 1] ]
        ++ [ ILdcI4 (fromIntegral code :: Int32), ILdLoc 2
           , INewObj papCtor, IRet ]
      where
        loop = "apply" ++ show k ++ "$u" ++ show code ++ "$loop"
        done = "apply" ++ show k ++ "$u" ++ show code ++ "$done"
    -- | Complete an exact application: load captured lanes from the
    -- array plus extras from the arguments (the split is static here
    -- because @total == plen@), unbox per the target signature,
    -- call, and re-box. A 'TObject'-returning target needs no
    -- post-call boxing, so the arm releases the dispatch frame with
    -- @tail.@ (see Note [Pap tail transparency]); every other
    -- signature keeps the plain call with its re-boxing. Each arm
    -- ends in @ret@ directly, which is the only verifiable @tail.@
    -- shape (see Note [Tail call verification]).
    complete :: Int -> PapTarget -> Either String [CilInstr]
    complete k tgt = do
      loads <- concat <$> mapM (uncurry loadLane) (zip [0 ..] params)
      let call = loads ++ [if ret == TObject then ITail (ICall site)
                           else ICall site]
      case ret of
        TVoid -> Right (call ++ [ILdNull, IRet])
        _ -> do
          packed <- boxToObject (ret, call)
          Right (packed ++ [IRet])
      where
        (method, params, ret) = case tgt of
          PapTop _ m ps r _ _ -> (m, ps, r)
          PapLocal _ m ps r _ _ -> (m, ps, r)
          PapExt key n r _ _ ->
            ("ext_" ++ sanitizeName key, replicate n TObject, r)
        -- The dispatch may live in any module class, but the call
        -- targets the declaring module's home class.
        site = CallSite (papTargetHome tgt) method False [] ret params
        captured = length params - k
        loadLane :: Int -> CilType -> Either String [CilInstr]
        loadLane j ty
          | j < captured = unboxTo ty
              [ ILdArg 0, ILdFld papArgsSite
              , ILdcI4 (fromIntegral j :: Int32), ILdElem ElemRef ]
          | otherwise = unboxTo ty
              [ILdArg (fromIntegral (j - captured + 1) :: Word32)]
    -- | Saturate an over-applied Pap (see Note [Pap saturation
    -- over-application]): for each excess @E = total - plen@ in
    -- @[1..K]@, call the target with the captured lanes plus the
    -- first @K-E@ extras, box the closure result, and apply the
    -- remaining extras through a terminal @tail. PapApplyE@ hop.
    -- Excess beyond @K@ (a forged Pap) falls through to null.
    saturatePapApply :: Int -> PapTarget -> Int -> Either String [CilInstr]
    saturatePapApply k tgt i = do
      arms <- mapM satArm [1 .. k]
      return (concat [test e | e <- [1 .. k]] ++ [ILdNull, IRet]
        ++ concat arms)
      where
        plen = targetArity tgt
        satLbl e = "apply" ++ show k ++ "$t" ++ show i ++ "$s" ++ show e
        test e = [ILdLoc 0, ILdcI4 (fromIntegral (plen + e) :: Int32)
                 , IBeq (Label (satLbl e))]
        (method, params, ret) = case tgt of
          PapTop _ m ps r _ _ -> (m, ps, r)
          PapLocal _ m ps r _ _ -> (m, ps, r)
          PapExt key n r _ _ ->
            ("ext_" ++ sanitizeName key, replicate n TObject, r)
        site = CallSite (papTargetHome tgt) method False [] ret params
        satArm :: Int -> Either String [CilInstr]
        satArm e = do
          loads <- concat <$> mapM (uncurry (loadLaneSat cap)) (zip [0 ..] params)
          let call = loads ++ [ICall site]
          packed <- case ret of
            TVoid -> Right (call ++ [ILdNull])
            _ -> boxToObject (ret, call)
          let remArgs = [ILdArg (fromIntegral (k - e + j + 1) :: Word32)
                        | j <- [0 .. e - 1]]
              applySite = CallSite host (papApplyName e) False [] TObject
                (TObject : replicate e TObject)
          return ([ILabel (Label (satLbl e))] ++ packed ++ remArgs
            ++ [ITail (ICall applySite), IRet])
          where
            cap = plen + e - k
            loadLaneSat :: Int -> Int -> CilType -> Either String [CilInstr]
            loadLaneSat capN j ty
              | j < capN = unboxTo ty
                  [ ILdArg 0, ILdFld papArgsSite
                  , ILdcI4 (fromIntegral j :: Int32), ILdElem ElemRef ]
              | otherwise = unboxTo ty
                  [ILdArg (fromIntegral (j - capN + 1) :: Word32)]

-- | Lower an exact-arity external call to its per-arity typed stub
-- ('ext_<name>__<arity>' in the code class). The declared external
-- arity omits dictionary arguments at call sites, so stubs key on
-- the observed arity; each stub returns its declared result type.
lowerExtCall :: LEnv -> Ast.AstIdent -> [Ast.AstArg] -> Callee
  -> Lower (CilType, [CilInstr])
lowerExtCall env fun args cal = do
  lowered <- mapM lowerArg args
  let wanteds = calParams cal
  if length lowered /= length wanteds
    then throwL ("external arity mismatch: " ++ Ast.identName fun)
    else do
      coerced <- case zipWith coerceTo wanteds lowered of
        codes -> case sequence codes of
          Left err -> throwL err
          Right parts -> return (concat parts)
      let site = CallSite (calHome cal) (calWrapper cal) False []
            (calRet cal) wanteds
          -- A method-terminal external call (tail position, return
          -- type matching the enclosing method) carries @tail.@ so
          -- the caller frame is released before entering the stub;
          -- 'fixTailCalls' strips the prefix wherever the epilogue
          -- does not immediately return from it (see Note [Tail call
          -- verification]).
          extTail = leTail env && calRet cal == leRet env
          call = if extTail then ITail (ICall site) else ICall site
      return (calRet cal, coerced ++ [call])

-- | Lower a higher-order call whose target is not a known callee,
-- external, or local (a parameter or @let@-bound function value): the
-- value must be a 'Pap' by construction, so dispatch through the
-- per-assembly 'PapApplyK'. Scalar-typed values in call position are
-- refused.
lowerHigherOrder :: LEnv -> Ast.AstIdent -> [Ast.AstArg]
  -> Lower (CilType, [CilInstr])
lowerHigherOrder _ fun args = do
  -- 'varRef' resolves parameters and @let@ slots and refuses genuinely
  -- unbound names; the value must be a 'Pap' by construction.
  funVal <- lowerArg (Ast.AstVar fun)
  case fst funVal of
    TObject -> return ()
    TClass _ -> return ()
    TValueType ref
      | Just _ <- vtDescOfType (TValueType ref) -> return ()
    _ -> throwL ("higher-order call of scalar value: "
      ++ Ast.identName fun)
  lowered <- mapM lowerArg args
  emitApply (length lowered) funVal lowered

-- | Invoke a continuation parameter: the parameter must hold a 'Pap'
-- object (see Note [Join continuations as parameters]), so a
-- nullary application dispatches through 'PapApply0' and returns the
-- boxed result for the surrounding unification to unbox. Anything
-- else in the slot is a planning/lowering skew and fails closed.
papApplyCont :: String -> Lower (CilType, [CilInstr])
papApplyCont key = do
  env <- askEnv
  idx <- case Map.lookup key (leParams env) of
    Just (i, TObject) -> return i
    Just (i, TClass _) -> return i
    _ -> throwL ("internal: continuation parameter missing: " ++ key)
  emitApply 0 (TObject, [ILdArg idx]) []

-- Note [Canonical Handles and Text IO]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Canonical benchmark drivers ('fib', 'tak', 'rfib', and every future
-- program sharing the 'BenchmarkHarness' IO surface) reach this
-- backend as ordinary base-library external references: the standard
-- handles in value position, 'hPutStr2', 'withFile1',
-- 'hSetBuffering1', 'getArgs2' (through '$wallocaBytesAligned'),
-- 'exitFailure', 'error', 'unpackCString#', 'eqString', 'map', 'zip',
-- and 'runMainIO1'. Matching is exact on (unit, module, name), so
-- user bindings that happen to share an occurrence name never
-- collide; anything outside the table keeps the previous refusal.
--
-- The table is general-purpose, never benchmark-specific: each entry
-- names base-library semantics, mirroring the 'isBaseFn' family of
-- the LLVM backend ('MstgToLlvmBitcode'), and applies to any program
-- using those functions. Representation conventions follow the
-- backend's own object model, so builtins interoperate with home
-- code: 'lifted' binders ride 'TObject'; '(:)' cells are
-- 'ConData' tag 2 whose head lane carries a 'C#' character cell
-- (tag from the table, ordinal in 'x0'), matching generic 'C#'
-- construction and case projection exactly (a boxed-'Int64' head
-- dies in generic readers); tuples are 'ConData' tag 1 with object
-- lanes; multi-case IO results ride the two-object
-- 'ValueTuple2' carrier (state first, payload second), 'Solo#'
-- results ride the value in 'item1', and every multi-case
-- projection in this file already expects exactly that.
--
-- Handles are uniform 'TextWriter' objects: 'stdout'/'stderr' lower
-- to 'Console.Out'/'Console.Error', file handles to 'StreamWriter'.
-- 'let'-bound spines arrive evaluated (nullary right-hand sides run
-- strictly at their 'let', see 'lowerLetRhs'), so spine walks read
-- 'ConData' directly with no thunk forcing. Malformed runtime shapes
-- (a non-list where a spine is required, a read-mode open) throw a
-- framework exception instead of trapping or fabricating output.
-- Modes the program never names are absent from the linked
-- constructor table; 'lowerWithFile' reads those tags with the
-- uninhabited fallback (see 'conTagOr'), so their dispatch arms are
-- dead without refusing the modes the program does open.
-- Anything the table cannot express -- 'bernoulli' 'Rational'
-- layer helpers ('integerAbs', 'integerSignum', shifts,
-- 'integerComplement'), unlisted base functions -- refuses loudly
-- as before.
--
-- | The unit every canonical base-library identity carries.
canonBaseUnit :: String
canonBaseUnit = "ghc-internal"

-- | Exact base-library identity match on (unit, module, name).
isGhcIdent :: String -> String -> Ast.AstIdent -> Bool
isGhcIdent modName name ident =
  Ast.identUnit ident == Just canonBaseUnit
    && Ast.identModule ident == Just modName
    && Ast.identName ident == name

-- | The standard-output handle identity.
isStdoutIdent :: Ast.AstIdent -> Bool
isStdoutIdent = isGhcIdent "GHC.Internal.IO.Handle.FD" "stdout"

-- | The standard-error handle identity.
isStderrIdent :: Ast.AstIdent -> Bool
isStderrIdent = isGhcIdent "GHC.Internal.IO.Handle.FD" "stderr"

-- | An 'ioError'-family raiser (see Note [Frozen Call Stacks and
-- IO Errors]): the pinned @ioError@\/@ioError1@ worker and the
-- underlying @ioException@ raiser.
isIOErrorFn :: Ast.AstIdent -> Bool
isIOErrorFn ident =
  isGhcIdent "GHC.Internal.IO.Exception" "ioError" ident
    || isGhcIdent "GHC.Internal.IO.Exception" "ioError1" ident
    || isGhcIdent "GHC.Internal.IO.Exception" "ioException" ident

-- | A 'withFrozenCallStack' application whose body observes the
-- frozen stack (see Note [Frozen Call Stacks and IO Errors]): the
-- evidence position holds anything and the body position holds a
-- variable that is not an 'ioError'-family raiser, so the frozen
-- evidence can never be materialized. Mirrors the shape guard in
-- 'matchCanonBuiltin'; anything else keeps its existing path.
isStackObservingWfc :: Ast.AstIdent -> [Ast.AstArg] -> Bool
isStackObservingWfc fun args =
  isGhcIdent "GHC.Internal.Stack" "withFrozenCallStack" fun
    && case args of
      _ : Ast.AstVar f : _ -> not (isIOErrorFn f)
      _ -> False

-- | The tuple-selector identities applied by 'map' in canonical code.
isFstIdent :: Ast.AstIdent -> Bool
isFstIdent = isGhcIdent "GHC.Internal.Data.Tuple" "fst"

-- | The tuple-selector identities applied by 'map' in canonical code.
isSndIdent :: Ast.AstIdent -> Bool
isSndIdent = isGhcIdent "GHC.Internal.Data.Tuple" "snd"

-- | The argument-vector worker applied through '$wallocaBytesAligned'.
isGetArgsIdent :: Ast.AstIdent -> Bool
isGetArgsIdent = isGhcIdent "GHC.Internal.System.Environment" "getArgs2"

-- | The child-thread top handler every @forkIO@\/@forkOn@ threads
-- through @catch#@ (see Note [Concurrency Core Lowering]).
isForkIO2Ident :: Ast.AstIdent -> Bool
isForkIO2Ident = isGhcIdent "GHC.Internal.Conc.Sync" "forkIO2"

-- | 'Console.Out' as a handle object. The declared return is the
-- true framework signature ('TextWriter', not 'object'): CoreCLR
-- resolves the MemberRef by exact signature, and an 'object' return
-- dies at runtime with 'MissingMethodException' (observed live on
-- tier1/fib under .NET 10).
consoleOutSite :: CallSite
consoleOutSite = CallSite rtConsole "get_Out" False [] (TClass rtTextWriter) []

-- | 'Console.Error' as a handle object (see 'consoleOutSite': the
-- 'TextWriter' return is load-bearing for MemberRef resolution).
consoleErrSite :: CallSite
consoleErrSite = CallSite rtConsole "get_Error" False [] (TClass rtTextWriter) []

-- | 'TextWriter.Write(string)'.
textWriterWriteSite :: CallSite
textWriterWriteSite = CallSite rtTextWriter "Write" True [] TVoid [TString]

-- | 'TextWriter.WriteLine(string)'.
textWriterWriteLineSite :: CallSite
textWriterWriteLineSite =
  CallSite rtTextWriter "WriteLine" True [] TVoid [TString]

-- | 'Environment.GetCommandLineArgs()'.
getCommandLineArgsSite :: CallSite
getCommandLineArgsSite =
  CallSite rtEnvironment "GetCommandLineArgs" False [] (TSzArray TString) []

-- | 'Environment.Exit(int)'.
environmentExitSite :: CallSite
environmentExitSite =
  CallSite rtEnvironment "Exit" False [] TVoid [TInt32]

-- | 'String.ToCharArray()'.
stringToCharArraySite :: CallSite
stringToCharArraySite =
  CallSite rtString "ToCharArray" True [] (TSzArray TChar) []

-- | 'StringBuilder' construction.
stringBuilderNewSite :: CallSite
stringBuilderNewSite = CallSite rtStringBuilder ".ctor" True [] TVoid []

-- | 'StringBuilder.Append(char)'. The declared return is the
-- true framework signature ('StringBuilder', not 'object'):
-- CoreCLR resolves the MemberRef by exact signature, and an
-- 'object' return dies at runtime with 'MissingMethodException'
-- (observed live on tier1/fib under .NET 10). The result is
-- immediately popped; no consumer coerces it.
stringBuilderAppendSite :: CallSite
stringBuilderAppendSite =
  CallSite rtStringBuilder "Append" True [] (TClass rtStringBuilder) [TChar]

-- | 'StringBuilder.ToString()'.
stringBuilderToStringSite :: CallSite
stringBuilderToStringSite =
  CallSite rtStringBuilder "ToString" True [] TString []

-- | 'StreamWriter(string, append)'.
streamWriterNewSite :: CallSite
streamWriterNewSite =
  CallSite rtStreamWriter ".ctor" True [] TVoid [TString, TBool]

-- | 'StreamWriter.Close()'.
streamWriterCloseSite :: CallSite
streamWriterCloseSite = CallSite rtStreamWriter "Close" True [] TVoid []

-- | 'Exception(string)'.
exceptionNewSite :: CallSite
exceptionNewSite = CallSite rtException ".ctor" True [] TVoid [TString]

-- | Qualified constructor keys for the spine and boolean carriers.
-- Tags come from the linked constructor table ('conTagOf'), with
-- synthesized fallback rows when the document omits them (see Note
-- [Runtime Constructor Fallbacks]).
listNilKey :: String
listNilKey = "ghc-internal.GHC.Internal.Types.[]"

-- | Qualified constructor keys for the spine and boolean carriers.
listConsKey :: String
listConsKey = "ghc-internal.GHC.Internal.Types.:"

-- | Qualified constructor keys for the spine and boolean carriers.
boolTrueKey :: String
boolTrueKey = "ghc-internal.GHC.Internal.Types.True"

-- | Qualified constructor keys for the spine and boolean carriers.
boolFalseKey :: String
boolFalseKey = "ghc-internal.GHC.Internal.Types.False"

-- | Qualified constructor key for 'C#' character cells. Tags come
-- from the linked constructor table ('conTagOf'), with a synthesized
-- fallback row when the document omits it (see Note [Runtime
-- Constructor Fallbacks]).
charConKey :: String
charConKey = "ghc-internal.GHC.Internal.Types.C#"

-- | Qualified 'IOMode' keys for the 'withFile1' open discipline.
iomodeWriteKey :: String
iomodeWriteKey = "ghc-internal.GHC.Internal.IO.IOMode.WriteMode"

-- | Qualified 'IOMode' keys for the 'withFile1' open discipline.
iomodeAppendKey :: String
iomodeAppendKey = "ghc-internal.GHC.Internal.IO.IOMode.AppendMode"

-- | Constructor tag from the linked table (see Note [Canonical
-- Handles and Text IO]): 'ConFields' and 'ConSum' both carry the GHC
-- tag; tuples never serve as tag carriers.
conTagOf :: String -> Lower Integer
conTagOf key = do
  tag <- conTagOr (-1) key
  when (tag == -1) (throwL ("unknown constructor: " ++ key))
  return tag

-- | Constructor tag with an uninhabited fallback (see Note [Canonical
-- Handles and Text IO]): when the constructor is absent from the
-- linked table, no home value can carry its shape (construction and
-- matching both name the constructor), so the fallback tag only
-- needs to match nothing. GHC per-tycon tags are positive
-- (1-based), hence @-1@ never matches a real 'ConData' tag and the
-- corresponding dispatch arm is dead code. Used for open-discipline
-- enumerations such as 'IOMode' where a program may name only the
-- modes it opens.
conTagOr :: Integer -> String -> Lower Integer
conTagOr def key = do
  env <- askEnv
  case Map.lookup key (leCons env) of
    Just (ConFields tag _) -> return tag
    Just (ConSum tag _) -> return tag
    Just (ConTuple _ _) ->
      throwL ("tuple constructor cannot serve as a tag carrier: " ++ key)
    Nothing -> return def

-- | Canonical builtins over the shared driver surface (see Note
-- [Canonical Handles and Text IO], and Note [Canonical Parameter
-- Reading] for the parameter-reading chain).
data CanonBuiltin
  = CanonPutStr
  | CanonSetBuffering
  | CanonWithFile
  | CanonGetArgs
  | CanonExitFailure
  | CanonError
  | CanonThrowIO
  | CanonForkIO2
  | CanonUnpack
  | CanonUnpackUtf8
  | CanonUnpackAppend
  | CanonUnpackAppendUtf8
  | CanonEqString
  | CanonMap
  | CanonZip
  | CanonRunMainIO
  | CanonLookupAssoc
  | CanonReadNumber
  | CanonReadRun
  | CanonReadEither
  | CanonDivZeroError
  | CanonOverflowError
  | CanonIntegerAdd
  | CanonIntegerAnd
  | CanonIntegerOr
  | CanonIntegerXor
  | CanonIntegerMul
  | CanonIntegerMod
  | CanonIntegerTruncate
  | CanonUnsafeTake
  | CanonIntPow
  | CanonIntegerPow
  | CanonTailEmpty
  | CanonCycleEmpty
  | CanonAppend
  | CanonIndex
  | CanonLength
  | CanonIterate
  | CanonHead
  | CanonPopCount64
  | CanonClz64
  | CanonCtz64
  | CanonByteSwap64
  | CanonMaxBoundWord64
  | CanonIntegerSub
  | CanonIntegerDiv
  | CanonIntegerFromWord
  | CanonShowInt
  | CanonShowDouble
  | CanonShowFloat
  | CanonIOError
  deriving (Eq, Show)

-- | Match a call against the canonical builtin table (see Note
-- [Canonical Handles and Text IO]). Matching is exact on identity
-- and arity; anything else is 'Nothing' and falls through to the
-- general call machinery.
matchCanonBuiltin :: Ast.AstIdent -> [Ast.AstArg] -> Maybe CanonBuiltin
matchCanonBuiltin fun args =
  case (Ast.identUnit fun, Ast.identModule fun, Ast.identName fun, args) of
    (Just "ghc-internal", Just "GHC.Internal.IO.Handle.Text", "hPutStr2",
      [_, _, _, _]) -> Just CanonPutStr
    (Just "ghc-internal", Just "GHC.Internal.IO.Handle", "hSetBuffering1",
      [_, _, _]) -> Just CanonSetBuffering
    (Just "ghc-internal", Just "GHC.Internal.IO.Handle.FD", "withFile1",
      [_, _, _, _]) -> Just CanonWithFile
    (Just "ghc-internal", Just "GHC.Internal.Foreign.Marshal.Alloc",
      "$wallocaBytesAligned", [_, _, Ast.AstVar g, _])
      | isGetArgsIdent g -> Just CanonGetArgs
    (Just "ghc-internal", Just "GHC.Internal.System.Exit", "exitFailure",
      [_]) -> Just CanonExitFailure
    (Just "ghc-internal", Just "GHC.Internal.Err", "error", _) ->
      Just CanonError
    (Just "ghc-internal", Just "GHC.Internal.Err", "errorWithoutStackTrace",
      [_]) -> Just CanonError
    -- See Note [Frozen Call Stacks and IO Errors]: a
    -- 'withFrozenCallStack' application whose body is an 'ioError'
    -- raise traps exactly like the bottom itself; the frozen
    -- evidence is never materialized. Any other body shape falls
    -- through to the honest refusal (a body observing the stack,
    -- notably 'getCallStack', cannot be served without a
    -- call-stack representation).
    (Just "ghc-internal", Just "GHC.Internal.Stack", "withFrozenCallStack",
      _ : Ast.AstVar f : _)
      | isIOErrorFn f -> Just CanonIOError
    -- Direct 'ioError'-family raises trap the same way (the
    -- evidence, exception, and state arguments are never lowered,
    -- exactly like the frozen-evidence application above).
    (Just "ghc-internal", Just "GHC.Internal.IO.Exception", fname, _)
      | fname == "ioError" || fname == "ioError1" || fname == "ioException" ->
        Just CanonIOError
    -- See Note [Concurrency Core Lowering]: @throwIO@ carries the two
    -- pinned dictionaries (@HasCallStack@, @Exception@), the payload,
    -- and the erased state token. Anything else falls through to the
    -- honest external-call refusal.
    (Just "ghc-internal", Just "GHC.Internal.IO", "throwIO",
      [_, _, _, _]) -> Just CanonThrowIO
    -- See Note [Concurrency Core Lowering]: an applied @forkIO2@
    -- takes the payload and the erased state token (the
    -- value-position handler shape is resolved in 'lowerCatch').
    (Just "ghc-internal", Just "GHC.Internal.Conc.Sync", "forkIO2",
      [_, _]) -> Just CanonForkIO2
    (Just "ghc-internal", Just "GHC.Internal.CString", "unpackCString#",
      [_]) -> Just CanonUnpack
    (Just "ghc-internal", Just "GHC.Internal.CString", "unpackCStringUtf8#",
      [_]) -> Just CanonUnpackUtf8
    (Just "ghc-internal", Just "GHC.Internal.CString", "unpackAppendCString#",
      [_, _]) -> Just CanonUnpackAppend
    (Just "ghc-internal", Just "GHC.Internal.CString",
      "unpackAppendCStringUtf8#", [_, _]) -> Just CanonUnpackAppendUtf8
    (Just "ghc-internal", Just "GHC.Internal.Base", "eqString", [_, _]) ->
      Just CanonEqString
    -- See Note [Canonical Show Int Rendering]: the @Show Int@
    -- worker that survives @-O1@ in @print@\/@show@ code.
    (Just "ghc-internal", Just "GHC.Internal.Show", fname, [_, _])
      | fname == "$fShowCallStack_itos'" || fname == "$fShow_itos'" ->
        Just CanonShowInt
    -- See Note [Canonical Show Float/Double Rendering]: the
    -- @Show Double@ \/ @Show Float@ signed workers that survive
    -- @-O1@ in @print@\/@show@ code take exactly
    -- @(dict, minExpt, value)@.
    (Just "ghc-internal", Just "GHC.Internal.Float", fname, [_, _, _])
      | fname == "$fShowDouble_$sshowSignedFloat" -> Just CanonShowDouble
      | fname == "$fShowFloat_$sshowSignedFloat" -> Just CanonShowFloat
    (Just "ghc-internal", Just "GHC.Internal.Base", "map", [_, _]) ->
      Just CanonMap
    (Just "ghc-internal", Just "GHC.Internal.List", "zip", [_, _]) ->
      Just CanonZip
    -- See Note [Canonical List Append, Index, Length, and Iterate]:
    -- the general list workers that survive @-O2@ in canonical
    -- code. Matching is exact on identity and arity; anything else
    -- falls through to the honest external-call refusal.
    (Just "ghc-internal", Just "GHC.Internal.Base", "++", [_, _]) ->
      Just CanonAppend
    (Just "ghc-internal", Just "GHC.Internal.List", "!!", [_, _, _]) ->
      Just CanonIndex
    (Just "ghc-internal", Just "GHC.Internal.List", "$w!!", [_, _, _]) ->
      Just CanonIndex
    (Just "ghc-internal", Just "GHC.Internal.List", "$wlenAcc", [_, _]) ->
      Just CanonLength
    (Just "ghc-internal", Just "GHC.Internal.List", "iterate", [_, _]) ->
      Just CanonIterate
    (Just "ghc-internal", Just "GHC.Internal.List", "head", [_]) ->
      Just CanonHead
    -- The @-O2@ specializer variant that survives in 'thread-ring':
    -- same single-spine worker, same lowering; any other arity falls
    -- through to the honest external-call refusal.
    (Just "ghc-internal", Just "GHC.Internal.List", "head1", [_]) ->
      Just CanonHead
    -- See Note [Canonical Word64 Dictionary Methods]: the
    -- dictionary-specialized 'Bits'/'FiniteBits' projections that
    -- survive @-O2@ in canonical code take the boxed 'Word64' (or
    -- the ignored dictionary) and reify the boxed result. Each
    -- reuses its primop lane, so semantics and edge cases
    -- (zero-input counts, byte order) match by construction.
    (Just "ghc-internal", Just "GHC.Internal.Word",
      "$fBitsWord64_$cpopCount", [_]) -> Just CanonPopCount64
    (Just "ghc-internal", Just "GHC.Internal.Word",
      "$fFiniteBitsWord64_$ccountLeadingZeros", [_]) -> Just CanonClz64
    (Just "ghc-internal", Just "GHC.Internal.Word",
      "$fFiniteBitsWord64_$ccountTrailingZeros", [_]) -> Just CanonCtz64
    (Just "ghc-internal", Just "GHC.Internal.Word", "byteSwap64", [_]) ->
      Just CanonByteSwap64
    (Just "ghc-internal", Just "GHC.Internal.Enum",
      "$fBoundedWord_$cmaxBound", [_]) -> Just CanonMaxBoundWord64
    (Just "ghc-internal", Just "GHC.Internal.TopHandler", "runMainIO1",
      [_, _]) -> Just CanonRunMainIO
    -- See Note [Canonical Parameter Reading]: the associative-list
    -- 'lookup' over '[Char]' keys. The dictionary argument proves the
    -- key shape (the pinned @Eq [Char]@ specialization family), so
    -- any other dictionary falls through to the honest refusal.
    (Just "ghc-internal", Just "GHC.Internal.List", "lookup",
      [dictA, _, _])
      | isDictVar isEqListDict dictA -> Just CanonLookupAssoc
    -- See Note [Canonical Parameter Reading]: the pinned read-'Int'
    -- number parser. Any other instance, precision, or continuation
    -- falls through to the honest refusal.
    (Just "ghc-internal", Just "GHC.Internal.Read", "$w$sreadNumber2",
      [dictA, precA, contA])
      | isDictVar (isGhcIdent "GHC.Internal.Read" "$fReadInt2") dictA
      , isDictVar isReadMinPrec precA
      , isDictVar (isGhcIdent "GHC.Internal.Text.Read" "readEither7") contA ->
        Just CanonReadNumber
    -- See Note [Canonical Parameter Reading]: 'ReadP.run' over the
    -- token parser. Non-token parsers throw at runtime (fail closed),
    -- so the shape stays general.
    (Just "ghc-internal", Just "GHC.Internal.Text.ParserCombinators.ReadP",
      "run", [_, _]) -> Just CanonReadRun
    -- See Note [Canonical Parameter Reading]: the general
    -- full-consumption 'readEither' filter over @[(a, String)]@.
    (Just "ghc-internal", Just "GHC.Internal.Text.Read", "readEither8",
      [_]) -> Just CanonReadEither
    -- Division error helpers (see Note [Canonical Division Errors]):
    -- GHC inserts nullary 'overflowError'/'divZeroError' calls on
    -- statically-dead divisor-check branches; any argument shape
    -- throws instead of fabricating a value.
    (Just "ghc-internal", Just "GHC.Internal.Real", "divZeroError",
      _) -> Just CanonDivZeroError
    (Just "ghc-internal", Just "GHC.Internal.Real", "overflowError",
      _) -> Just CanonOverflowError
    -- See Note [Canonical Integer Bitwise and Addition]: the boxed
    -- 'Integer' entry points that survive @-O2@ in 'Integer'-bitwise
    -- canonical code. Matching is exact on identity and arity (two
    -- 'Integer' arguments); anything else falls through to the
    -- honest external-call refusal.
    (Just "ghc-internal", Just "GHC.Internal.Bignum.Integer", "integerAdd",
      [_, _]) -> Just CanonIntegerAdd
    (Just "ghc-internal", Just "GHC.Internal.Bignum.Integer", "integerAnd",
      [_, _]) -> Just CanonIntegerAnd
    (Just "ghc-internal", Just "GHC.Internal.Bignum.Integer", "integerOr",
      [_, _]) -> Just CanonIntegerOr
    (Just "ghc-internal", Just "GHC.Internal.Bignum.Integer", "integerXor",
      [_, _]) -> Just CanonIntegerXor
    (Just "ghc-internal", Just "GHC.Internal.Bignum.Integer", "integerSub",
      [_, _]) -> Just CanonIntegerSub
    (Just "ghc-internal", Just "GHC.Internal.Bignum.Integer", "integerDiv",
      [_, _]) -> Just CanonIntegerDiv
    (Just "ghc-internal", Just "GHC.Internal.Bignum.Integer",
      "integerFromWord#", [_]) -> Just CanonIntegerFromWord
    -- See Note [Canonical Integer Bitwise and Addition]: the boxed
    -- 'Integer' multiply and floored-remainder entry points that
    -- survive @-O2@ in 'Integer'-arithmetic canonical code
    -- ('rb-tree-map' key mixing, 'integer-divmod' residue laws).
    -- Matching is exact on identity and arity (two 'Integer'
    -- arguments); anything else falls through to the honest
    -- external-call refusal.
    (Just "ghc-internal", Just "GHC.Internal.Bignum.Integer", "integerMul",
      [_, _]) -> Just CanonIntegerMul
    (Just "ghc-internal", Just "GHC.Internal.Bignum.Integer", "integerMod",
      [_, _]) -> Just CanonIntegerMod
    -- See Note [Canonical Integer Bitwise and Addition]: the boxed
    -- 'Integer' truncations that survive @-O2@. Each takes exactly
    -- one 'Integer' argument; anything else falls through to the
    -- honest external-call refusal.
    (Just "ghc-internal", Just "GHC.Internal.Bignum.Integer", "integerToInt#",
      [_]) -> Just CanonIntegerTruncate
    (Just "ghc-internal", Just "GHC.Internal.Bignum.Integer", "integerToWord#",
      [_]) -> Just CanonIntegerTruncate
    (Just "ghc-internal", Just "GHC.Internal.Bignum.Integer", "integerToInt64#",
      [_]) -> Just CanonIntegerTruncate
    (Just "ghc-internal", Just "GHC.Internal.Bignum.Integer", "integerToWord64#",
      [_]) -> Just CanonIntegerTruncate
    -- See Note [Canonical List and Power Workers]: the list worker
    -- and the specialized power workers that survive @-O2@ in
    -- canonical code. Matching is exact on identity and arity; the
    -- empty-list error closures match any argument shape (the
    -- 'HasCallStack' dictionary is never evaluated).
    (Just "ghc-internal", Just "GHC.Internal.List", "$wunsafeTake",
      [_, _]) -> Just CanonUnsafeTake
    (Just "ghc-internal", Just "GHC.Internal.Real", "$w$spowImpl",
      [_, _]) -> Just CanonIntPow
    (Just "ghc-internal", Just "GHC.Internal.Real", "$w$spowImpl1",
      [_, _]) -> Just CanonIntegerPow
    (Just "ghc-internal", Just "GHC.Internal.List", "lvl", _) ->
      Just CanonTailEmpty
    (Just "ghc-internal", Just "GHC.Internal.List", "cycle1", _) ->
      Just CanonCycleEmpty
    _ -> Nothing
  where
    isDictVar p (Ast.AstVar v) = p v
    isDictVar _ _ = False

-- | Lower one canonical builtin call (see Note [Canonical Handles
-- and Text IO]).
lowerCanonBuiltin :: CanonBuiltin -> [Ast.AstArg]
  -> Lower (CilType, [CilInstr])
lowerCanonBuiltin builtin args = case builtin of
  CanonPutStr -> lowerPutStr args
  CanonSetBuffering -> lowerSetBuffering args
  CanonWithFile -> lowerWithFile args
  CanonGetArgs -> lowerGetArgs args
  CanonExitFailure -> lowerExitFailure args
  CanonError -> lowerError args
  CanonIOError -> lowerIOError args
  CanonThrowIO -> lowerThrowIO args
  CanonForkIO2 -> lowerForkIO2Applied args
  CanonUnpack -> lowerUnpackW False args
  CanonUnpackUtf8 -> lowerUnpackW True args
  CanonUnpackAppend -> lowerUnpackAppendW False args
  CanonUnpackAppendUtf8 -> lowerUnpackAppendW True args
  CanonEqString -> lowerEqString args
  CanonMap -> lowerMap args
  CanonZip -> lowerZip args
  CanonRunMainIO -> lowerRunMainIO args
  CanonLookupAssoc -> lowerLookupAssoc args
  CanonReadNumber -> lowerReadNumber args
  CanonReadRun -> lowerReadRun args
  CanonReadEither -> lowerReadEither args
  CanonDivZeroError -> lowerDivError "divZeroError" args
  CanonOverflowError -> lowerDivError "overflowError" args
  CanonIntegerAdd -> lowerIntegerBinOp "integerAdd" bigNatAdd args
  CanonIntegerAnd -> lowerIntegerBinOp "integerAnd" bigNatAnd args
  CanonIntegerOr -> lowerIntegerBinOp "integerOr" bigNatOr args
  CanonIntegerXor -> lowerIntegerBinOp "integerXor" bigNatXor args
  CanonIntegerMul -> lowerIntegerBinOp "integerMul" bigNatMul args
  CanonIntegerMod -> lowerIntegerMod args
  CanonIntegerSub -> lowerIntegerBinOp "integerSub" bigNatSub args
  CanonIntegerDiv -> lowerIntegerDivMod "integerDiv" valueTuple2Item1 args
  CanonIntegerFromWord -> lowerIntegerFromWord args
  CanonIntegerTruncate -> lowerIntegerTruncate args
  CanonUnsafeTake -> lowerUnsafeTake args
  CanonIntPow -> lowerIntPow args
  CanonIntegerPow -> lowerIntegerPow args
  CanonTailEmpty -> lowerListEmpty "Prelude.tail: empty list" args
  CanonCycleEmpty -> lowerListEmpty "Prelude.cycle: empty list" args
  CanonAppend -> lowerAppend args
  CanonIndex -> lowerIndex args
  CanonLength -> lowerLength args
  CanonIterate -> lowerIterate args
  CanonHead -> lowerHead args
  CanonPopCount64 -> lowerDictWord64 lowerPopCnt64 args
  CanonClz64 -> lowerDictWord64 lowerClz64 args
  CanonCtz64 -> lowerDictWord64 lowerCtz64 args
  CanonByteSwap64 -> lowerDictWord64W lowerByteSwap64 args
  CanonMaxBoundWord64 -> lowerMaxBoundWord64 args
  CanonShowInt -> lowerShowInt args
  CanonShowDouble -> lowerShowFloatDouble False args
  CanonShowFloat -> lowerShowFloatDouble True args

-- Note [Canonical Integer Bitwise and Addition]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Boxed 'Integer' arithmetic that survives @-O2@ in canonical code
-- ('GHC.Internal.Bignum.Integer' 'integerAdd', 'integerAnd',
-- 'integerOr', 'integerXor', 'integerMul', 'integerMod', each applied
-- to exactly two 'Integer' arguments) lowers through the canonical
-- 'Integer' lane: unbox both 'IS'\/'IP'\/'IN' 'ConData' cells to
-- signed 'GhcBigNat' carriers ('unboxInteger'), apply the RTS method
-- ('BigNatAdd', 'BigNatAnd', 'BigNatOr', 'BigNatXor', 'BigNatMul',
-- 'BigNatDivMod' projected to the remainder), and rebox the carrier
-- to a normalized 'IS'\/'IP'\/'IN' cell ('reboxInteger'). The RTS
-- carrier is a signed bignum whose Haskell-'Integer' oracle
-- semantics ('CilSimOracle' applies '(+)', '(.&.)', '(.|.)', 'xor',
-- '(*)' on 'Integer') match GHC's two's-complement specification
-- exactly, so the lane round-trip is semantics-preserving: small
-- results rebox to 'IS' (zero is always 'IS' @0@), large results to
-- 'IP'\/'IN' with a limb buffer built by the same 'GhcByteArray'
-- machinery every 'ByteArray#' use goes through, and reboxed cells
-- share their layout with generic constructor lowering by
-- construction (same field sites, same spill shape). Carriers
-- execute natively on .NET 10 through 'System.Numerics.BigInteger'
-- (see Note [Live BigNat carriers] in GhcClrRtsGen). Tags resolve
-- from the linked table with canonical fallbacks (@IS 1@, @IP 2@,
-- @IN 3@, mirroring the LLVM backend): a fallback tag is never
-- observed by discrimination, since any alternative naming the
-- constructor needs its table row to lower. Carrier-typed
-- inputs (unboxed 'BigNat#' producers) pass through 'unboxInteger'
-- unchanged; anything else (a non-cell, non-carrier lane, an
-- unexpected constructor layout, or any other arity) fails closed
-- instead of emitting a dangling external call. Any other
-- 'Bignum.Integer' entry point ('integerAbs', 'integerSignum',
-- shifts, 'integerComplement', comparisons other than the primop
-- lane, conversions outside the truncation family, ...) still
-- refuses loudly through the general external-call path.
intISKey, intIPKey, intINKey :: String
intISKey = "ghc-internal.GHC.Internal.Bignum.Integer.IS"
intIPKey = "ghc-internal.GHC.Internal.Bignum.Integer.IP"
intINKey = "ghc-internal.GHC.Internal.Bignum.Integer.IN"

-- | Canonical 'IS'\/'IP'\/'IN' tags. GHC's 'Integer' type carries
-- declaration-order tags (@IS 1@, @IP 2@, @IN 3@, stable across GHC
-- versions); the linked table carries the exact tags whenever the
-- program names the constructor, and the fallback applies only when
-- it does not (mirroring the LLVM backend's constructor fallbacks).
-- A fallback tag is never observed by discrimination: any case
-- alternative naming the constructor needs its table row to lower,
-- so fallback-tagged cells only ever flow through code that never
-- discriminates them (they are produced solely by 'reboxInteger').
intISTag, intIPTag, intINTag :: Integer
intISTag = 1
intIPTag = 2
intINTag = 3

-- | Constructor tag from the linked table with the canonical
-- fallback (see Note [Canonical Integer Bitwise and Addition]).
intConTag :: String -> Integer -> Lower Integer
intConTag key fb = conTagOr fb key

-- | Assert a constructor's single-field lane (see Note [Canonical
-- Integer Bitwise and Addition]): when the linked table names the
-- constructor, the lane follows deterministically
-- ('assignConLanes'), so anything unexpected is a loud refusal,
-- never a guessed field read. When the table omits it, the
-- canonical layout is assumed (@IS Int#@ in 'x0', @IP\/IN
-- ByteArray#@ in 'r0', exactly GHC's definitions): nothing in the
-- link unit can construct or match an unlisted constructor, so the
-- assumption is unobservable except through 'reboxInteger' cells,
-- which are built to that same layout.
assertConLane :: String -> ConLane -> Lower ()
assertConLane key want = do
  env <- askEnv
  case Map.lookup key (leCons env) of
    Nothing -> return ()
    Just (ConFields _ reps) ->
      case assignConLanes key reps of
        Left err -> throwL err
        Right [lane] | lane == want -> return ()
        _ -> throwL ("unexpected Integer constructor layout: " ++ key)
    Just _ ->
      throwL ("Integer constructor is not a field constructor: " ++ key)

-- | Unbox a boxed 'Integer' to a 'GhcBigNat' carrier left on the
-- stack (see Note [Canonical Integer Bitwise and Addition]).
-- Carrier-typed inputs pass through; 'ConData' cells discriminate
-- their tag ('IS' reads the 'x0' word lane, 'IP'\/'IN' fold the
-- 'r0' buffer limbs with 'foldLimbs', negated for 'IN'); anything
-- else throws a loud refusal.
unboxInteger :: (CilType, [CilInstr]) -> Lower [CilInstr]
unboxInteger (TClass r, code)
  | r == ghcBigNatRef = return code
  | r == conDataRef = unboxCell code
  | otherwise =
      throwL "integer operation needs an Integer cell or carrier"
unboxInteger (TObject, code) =
  unboxCell (code ++ [ICastClass (TClass conDataRef)])
unboxInteger _ =
  throwL "integer operation needs an Integer cell or carrier"

-- | Unbox a 'ConData' cell (code leaves the cell on the stack) to a
-- carrier left on the stack (see Note [Canonical Integer Bitwise
-- and Addition]). 'IS' reads the 'x0' word lane; 'IP'\/'IN' fold
-- the 'r0' buffer limbs (Horner accumulation from the top limb
-- down, so no per-limb shift amount is ever computed; each limb
-- word reinterprets as unsigned, adding @2^64@ when negative),
-- negated for 'IN' through 'BigNatSub'; any other tag throws
-- instead of fabricating a value. The buffer length must be whole
-- words; every loop runs on an 'Int32' counter ('Int64' conditions
-- only flow through 'IClt' plus 'IBrTrue', never through 64-bit
-- branch opcodes).
unboxCell :: [CilInstr] -> Lower [CilInstr]
unboxCell cellCode = do
  assertConLane intISKey (LaneX 0)
  assertConLane intIPKey (LaneR 0)
  assertConLane intINKey (LaneR 0)
  isTag <- intConTag intISKey intISTag
  ipTag <- intConTag intIPKey intIPTag
  inTag <- intConTag intINKey intINTag
  cellSlot <- freshSlot TObject
  -- The limb buffer is a 'GhcByteArray' carrier, so its slot carries
  -- the buffer class (matching 'reboxInteger'): the 'GetLen'/'GetWord'
  -- helpers resolve by exact MemberRef signature and the host
  -- verifier rejects an 'object'-typed argument at JIT time with
  -- 'InvalidProgramException'. The 'r0' payload is cast at the single
  -- store below, which fails closed ('InvalidCastException') instead
  -- of mis-verifying when the cell shape is unexpected.
  bufSlot <- freshSlot (TClass byteArrayRef)
  lenSlot <- freshSlot TInt64
  nSlot <- freshSlot TInt32
  iSlot <- freshSlot TInt32
  accSlot <- freshSlot (TClass ghcBigNatRef)
  limbSlot <- freshSlot (TClass ghcBigNatRef)
  twoSlot <- freshSlot (TClass ghcBigNatRef)
  isL <- freshLabel "canon$intIs"
  ipL <- freshLabel "canon$intIp"
  inL <- freshLabel "canon$intIn"
  doneL <- freshLabel "canon$intDone"
  badL <- freshLabel "canon$intBad"
  loopL1 <- freshLabel "canon$intFoldLoop"
  foldDoneL1 <- freshLabel "canon$intFoldDone"
  nonNegL1 <- freshLabel "canon$intFoldNonNeg"
  joinL1 <- freshLabel "canon$intFoldJoin"
  loopL2 <- freshLabel "canon$intFoldLoop"
  foldDoneL2 <- freshLabel "canon$intFoldDone"
  nonNegL2 <- freshLabel "canon$intFoldNonNeg"
  joinL2 <- freshLabel "canon$intFoldJoin"
  let is32 t = ILdcI4 (fromInteger t :: Int32)
      setupBig =
        [ ILdLoc cellSlot, ILdFld (conDataR0)
        , ICastClass (TClass byteArrayRef), IStLoc bufSlot
        , ILdLoc bufSlot, ICall byteArrayGetLen, IConv ConvI8
        , IStLoc lenSlot
        , ILdLoc lenSlot, ILdcI8 7, IAnd, IBrTrue badL
        , ILdLoc lenSlot, ILdcI8 3, IShr, IConv ConvI4, IStLoc nSlot
        , ILdLoc nSlot, IStLoc iSlot
        , ILdcI8 0, ICall bigNatFromInt64, IStLoc accSlot
        , ILdcI8 1, ICall bigNatFromInt64
        , ILdcI8 64, ICall bigNatShiftL, IStLoc twoSlot
        ]
      -- A negative limb word (high bit set) reinterprets as
      -- unsigned by converting first and then adding @2^64@: the
      -- non-negative path converts at @nonNegL@, so each path leaves
      -- exactly one carrier for @joinL@ to spill. Sharing a single
      -- trailing conversion would feed the adder a raw word on one
      -- path (unverifiable call) and double-convert the sum on the
      -- other.
      foldFrag loopL foldDoneL nonNegL joinL =
        [ ILabel loopL
        , ILdLoc iSlot, ILdcI4 0, IBle foldDoneL
        , ILdLoc bufSlot
        , ILdLoc iSlot, ILdcI4 1, ISub, IDup, IStLoc iSlot
        , IConv ConvI8, ICall byteArrayGetWord
        , IDup, ILdcI8 0, IClt, IBrFalse nonNegL
        , ICall bigNatFromInt64, ILdLoc twoSlot, ICall bigNatAdd
        , IBr joinL
        , ILabel nonNegL
        , ICall bigNatFromInt64
        , ILabel joinL
        , IStLoc limbSlot
        , ILdLoc accSlot, ILdcI8 64, ICall bigNatShiftL
        , ILdLoc limbSlot, ICall bigNatAdd, IStLoc accSlot
        , IBr loopL
        , ILabel foldDoneL, ILdLoc accSlot
        ]
  return $
    cellCode ++ [IStLoc cellSlot]
    ++ [ILdLoc cellSlot, ILdFld conDataTagSite, is32 isTag, IBeq isL]
    ++ [ILdLoc cellSlot, ILdFld conDataTagSite, is32 ipTag, IBeq ipL]
    ++ [ILdLoc cellSlot, ILdFld conDataTagSite, is32 inTag, IBeq inL]
    ++ [ILabel badL] ++ throwExn "canonical integer: not an IS/IP/IN cell"
    ++ [ILabel isL
       , ILdLoc cellSlot, ILdFld (conDataX0)
       , ICall bigNatFromInt64, IBr doneL]
    ++ [ILabel ipL] ++ setupBig
    ++ foldFrag loopL1 foldDoneL1 nonNegL1 joinL1 ++ [IBr doneL]
    ++ [ILabel inL] ++ setupBig
    ++ foldFrag loopL2 foldDoneL2 nonNegL2 joinL2
    ++ [ IStLoc accSlot
       , ILdcI8 0, ICall bigNatFromInt64
       , ILdLoc accSlot, ICall bigNatSub, IBr doneL ]
    ++ [ILabel doneL]

-- | Rebox a carrier (code leaves it on the stack) to a normalized
-- 'IS'\/'IP'\/'IN' cell left on the stack (see Note [Canonical
-- Integer Bitwise and Addition]). Exact when the carrier round-trips
-- through 'Int64' (so zero is always 'IS' @0@), otherwise limbs
-- export through 'BigNatToInt64'\/'BigNatShiftR' into a fresh
-- 'GhcByteArray' with the 'IP'\/'IN' tag by sign; the export loop
-- provably runs at least once (anything reaching it has magnitude
-- @>= 2^63@). Cell layout mirrors generic constructor lowering (the
-- same 'ConData' field sites plus an empty spill array), so reboxed
-- cells discriminate exactly like constructed ones.
reboxInteger :: [CilInstr] -> Lower [CilInstr]
reboxInteger carrierCode = do
  isTag <- intConTag intISKey intISTag
  ipTag <- intConTag intIPKey intIPTag
  inTag <- intConTag intINKey intINTag
  cSlot <- freshSlot (TClass ghcBigNatRef)
  loSlot <- freshSlot TInt64
  backSlot <- freshSlot (TClass ghcBigNatRef)
  zeroSlot <- freshSlot (TClass ghcBigNatRef)
  magSlot <- freshSlot (TClass ghcBigNatRef)
  tSlot <- freshSlot (TClass ghcBigNatRef)
  mSlot <- freshSlot (TClass ghcBigNatRef)
  nSlot <- freshSlot TInt32
  iSlot <- freshSlot TInt32
  bufSlot <- freshSlot (TClass byteArrayRef)
  tagSlot <- freshSlot TInt32
  smallL <- freshLabel "canon$intSmall"
  bigL <- freshLabel "canon$intBig"
  negL <- freshLabel "canon$intNeg"
  magL <- freshLabel "canon$intMag"
  doneL <- freshLabel "canon$intReboxDone"
  countL <- freshLabel "canon$intCount"
  countDoneL <- freshLabel "canon$intCountDone"
  fillL <- freshLabel "canon$intFill"
  fillDoneL <- freshLabel "canon$intFillDone"
  let is32 t = ILdcI4 (fromInteger t :: Int32)
      -- An object-lane cell ('IP'\/'IN': the buffer rides 'r0', every
      -- other lane zero\/null).
      conCell tagCode payload =
        tagCode
        ++ [ILdcI8 0, ILdcI8 0, ILdcI8 0, ILdcR8 0]
        ++ payload ++ replicate 7 ILdNull
        ++ [ILdcI4 0, INewArr TObject]
        ++ [INewObj conDataCtor]
      -- The small-Integer cell ('IS'): the value rides the 'x0' word
      -- lane with every object lane null. Sharing 'conCell' here
      -- would plant the word in the 'r0' object lane, which the host
      -- verifier rejects ('InvalidProgramException' at JIT time,
      -- observed on every 'Integer' addition that reboxes small).
      isCell =
        [is32 isTag, ILdLoc loSlot]
        ++ [ILdcI8 0, ILdcI8 0, ILdcR8 0]
        ++ replicate 8 ILdNull
        ++ [ILdcI4 0, INewArr TObject]
        ++ [INewObj conDataCtor]
  return $
    carrierCode ++ [IStLoc cSlot]
    ++ [ILdcI8 0, ICall bigNatFromInt64, IStLoc zeroSlot]
    ++ [ILdLoc cSlot, ICall bigNatToInt64, IStLoc loSlot]
    ++ [ILdLoc loSlot, ICall bigNatFromInt64, IStLoc backSlot]
    ++ [ ILdLoc backSlot, ILdLoc cSlot, ICall bigNatCmp
       , ILdcI4 0, ICeq, IBrTrue smallL, IBr bigL ]
    -- A small result reboxes to 'IS', whose payload rides the 'x0'
    -- word lane (see 'assignConLanes' and the 'IS' reader in
    -- 'unboxCell'): the generic object-lane 'conCell' would plant the
    -- 'int64' in 'r0', which the host verifier rejects at JIT time
    -- with 'InvalidProgramException' and generic readers would project
    -- as zero. The layout mirrors 'charCell' (tag, 'x0' word, zero
    -- lanes, null pads) exactly.
    ++ [ILabel smallL]
    ++ isCell
    ++ [IBr doneL]
    ++ [ ILabel bigL
       , ILdLoc cSlot, ILdLoc zeroSlot, ICall bigNatCmp
       , ILdcI4 0, IClt, IBrTrue negL
       , ILdLoc cSlot, IStLoc magSlot, is32 ipTag, IStLoc tagSlot
       , IBr magL
       , ILabel negL
       , ILdLoc zeroSlot, ILdLoc cSlot, ICall bigNatSub
       , IStLoc magSlot, is32 inTag, IStLoc tagSlot
       , ILabel magL
       , ILdLoc magSlot, IStLoc tSlot
       , ILdLoc magSlot, IStLoc mSlot
       , ILdcI4 0, IStLoc nSlot
       , ILabel countL
       , ILdLoc tSlot, ILdLoc zeroSlot, ICall bigNatCmp
       , ILdcI4 0, ICeq, IBrTrue countDoneL
       , ILdLoc tSlot, ILdcI8 64, ICall bigNatShiftR, IStLoc tSlot
       , ILdLoc nSlot, ILdcI4 1, IAdd, IStLoc nSlot
       , IBr countL
       , ILabel countDoneL
       , ILdLoc nSlot, ILdcI4 3, IShl, ICall byteArrayNew
       , IStLoc bufSlot
       , ILdcI4 0, IStLoc iSlot
       , ILabel fillL
       , ILdLoc iSlot, ILdLoc nSlot, IClt, IBrFalse fillDoneL
       , ILdLoc bufSlot
       , ILdLoc iSlot, IConv ConvI8
       , ILdLoc mSlot, ICall bigNatToInt64
       , ICall byteArraySetWord
       , ILdLoc mSlot, ILdcI8 64, ICall bigNatShiftR, IStLoc mSlot
       , ILdLoc iSlot, ILdcI4 1, IAdd, IStLoc iSlot
       , IBr fillL
       , ILabel fillDoneL]
    ++ conCell [ILdLoc tagSlot] [ILdLoc bufSlot]
    ++ [IBr doneL]
    ++ [ILabel doneL]

-- | Lower a boxed 'Integer' binary operation (see Note [Canonical
-- Integer Bitwise and Addition]): unbox both sides, apply the RTS
-- method, and rebox. The result rides the object lane holding the
-- normalized 'ConData' cell.
lowerIntegerBinOp :: String -> CallSite -> [Ast.AstArg]
  -> Lower (CilType, [CilInstr])
lowerIntegerBinOp _what site [aA, bA] = do
  (aTy, aCode) <- lowerArg aA
  (bTy, bCode) <- lowerArg bA
  aSlot <- freshSlot (TClass ghcBigNatRef)
  bSlot <- freshSlot (TClass ghcBigNatRef)
  cSlot <- freshSlot (TClass ghcBigNatRef)
  ua <- unboxInteger (aTy, aCode)
  ub <- unboxInteger (bTy, bCode)
  cell <- reboxInteger [ILdLoc cSlot]
  return
    ( TObject
    , ua ++ [IStLoc aSlot]
      ++ ub ++ [IStLoc bSlot]
      ++ [ILdLoc aSlot, ILdLoc bSlot, ICall site, IStLoc cSlot]
      ++ cell
    )
lowerIntegerBinOp what _ _ =
  throwL (what ++ " needs exactly two Integer arguments")

-- | Lower the boxed 'Integer' floored remainder (see Note [Canonical
-- Integer Bitwise and Addition] and Note [Live BigNat carriers] in
-- GhcClrRtsGen): unbox both sides, take the floored 'DivMod' pair,
-- project the remainder ('item2'), and rebox. Division by zero
-- throws inside the RTS call (fail closed, matching the native
-- raise); anything but exactly two 'Integer' arguments refuses.
lowerIntegerMod :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerIntegerMod [aA, bA] = do
  (aTy, aCode) <- lowerArg aA
  (bTy, bCode) <- lowerArg bA
  aSlot <- freshSlot (TClass ghcBigNatRef)
  bSlot <- freshSlot (TClass ghcBigNatRef)
  cSlot <- freshSlot (TClass ghcBigNatRef)
  ua <- unboxInteger (aTy, aCode)
  ub <- unboxInteger (bTy, bCode)
  cell <- reboxInteger [ILdLoc cSlot]
  return
    ( TObject
    , ua ++ [IStLoc aSlot]
      ++ ub ++ [IStLoc bSlot]
      ++ [ ILdLoc aSlot, ILdLoc bSlot, ICall bigNatDivMod
         , ILdFld valueTuple2Item2
         , ICastClass (TClass ghcBigNatRef), IStLoc cSlot
         ]
      ++ cell
    )
lowerIntegerMod _ =
  throwL "integerMod needs exactly two Integer arguments"

-- | Lower boxed 'Integer' 'div' (see Note [Canonical Integer
-- Bitwise and Addition]): unbox both sides, apply the RTS
-- 'BigNatDivMod' pair (round-toward-negative-infinity, matching the
-- native 'integerDiv'), project the quotient component carrier, and
-- rebox. Division by zero throws inside the RTS call (fail closed,
-- matching the native raise); anything but exactly two 'Integer'
-- arguments refuses.
lowerIntegerDivMod :: String -> FieldRefSite -> [Ast.AstArg]
  -> Lower (CilType, [CilInstr])
lowerIntegerDivMod _what item [aA, bA] = do
  (aTy, aCode) <- lowerArg aA
  (bTy, bCode) <- lowerArg bA
  aSlot <- freshSlot (TClass ghcBigNatRef)
  bSlot <- freshSlot (TClass ghcBigNatRef)
  tSlot <- freshSlot TObject
  ua <- unboxInteger (aTy, aCode)
  ub <- unboxInteger (bTy, bCode)
  cell <- reboxInteger
    [ ILdLoc tSlot, ILdFld item
    , ICastClass (TClass ghcBigNatRef)
    ]
  return
    ( TObject
    , ua ++ [IStLoc aSlot]
      ++ ub ++ [IStLoc bSlot]
      ++ [ILdLoc aSlot, ILdLoc bSlot, ICall bigNatDivMod, IStLoc tSlot]
      ++ cell
    )
lowerIntegerDivMod what _ _ =
  throwL (what ++ " needs exactly two Integer arguments")

-- | Lower 'integerFromWord#' (unboxed word to 'Integer', see Note
-- [Canonical Integer Bitwise and Addition]): coerce the word to the
-- 'TInt64' lane, lift it into a carrier, and rebox.
lowerIntegerFromWord :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerIntegerFromWord [wA] = do
  (wTy, wCode) <- lowerArg wA
  w64 <- case coerceTo TInt64 (wTy, wCode) of
    Left err -> throwL err
    Right code -> return code
  cSlot <- freshSlot (TClass ghcBigNatRef)
  cell <- reboxInteger [ILdLoc cSlot]
  return
    ( TObject
    , w64 ++ [ICall bigNatFromInt64, IStLoc cSlot]
      ++ cell
    )
lowerIntegerFromWord _ =
  throwL "integerFromWord# needs exactly one word argument"

-- | Lower a boxed 'Integer' truncation (see Note [Canonical Integer
-- Bitwise and Addition]): unbox to the carrier lane and truncate
-- through 'BigNatToInt64', riding the 'Int64' lane exactly like the
-- primop 'bnToWord' family.
lowerIntegerTruncate :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerIntegerTruncate [aA] = do
  (aTy, aCode) <- lowerArg aA
  u <- unboxInteger (aTy, aCode)
  return (TInt64, u ++ [ICall bigNatToInt64])
lowerIntegerTruncate _ =
  throwL "integer truncation needs exactly one Integer argument"

-- Note [Canonical List and Power Workers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- General base-library workers (never benchmark-specific) that
-- survive @-O2@ with no exposed unfolding, so canonical programs
-- reference them as external calls: 'GHC.Internal.List.$wunsafeTake'
-- (@Int#@ count plus spine, the worker of 'take'), the @Int@ and
-- @Integer@ specializations of the '(^)' worker
-- ('GHC.Internal.Real.$w$spowImpl' over two @Int#@ lanes,
-- 'GHC.Internal.Real.$w$spowImpl1' over an 'Integer' base and an
-- @Int#@ exponent), and the floated empty-list error closures
-- ('GHC.Internal.List.lvl' for 'tail', 'GHC.Internal.List.cycle1'
-- for 'cycle', each applied to the 'HasCallStack' dictionary).
-- Matching is exact on (unit, module, name, arity) except the error
-- closures, whose dictionary argument is never evaluated.
--
-- Semantics mirror the pinned library sources exactly:
-- 'unsafeTake' takes the whole spine when the count misses @1@
-- (including non-positive counts) and @[]@ for the empty spine;
-- the power workers implement the square-and-multiply equations of
-- 'powImpl'\/'powImplAcc' (wrapping 'Int64' arithmetic, 'BigNatMul'
-- carriers for 'Integer'), which diverge on out-of-contract
-- exponents exactly like the native workers (an arithmetic shift
-- keeps non-positive exponents looping); the error closures throw
-- the same 'errorEmptyList' message the native library raises, so
-- both sides fail nonzero with empty stdout and never pair. Loops
-- build back-to-front and restore order through 'reverseSpine',
-- matching 'lowerMap'\/'lowerZip' exactly.
--
-- | Lower 'unsafeTake' (unboxed count, spine) to the
-- order-preserving prefix (see Note [Canonical List and Power
-- Workers]).
lowerUnsafeTake :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerUnsafeTake [nA, xsA] = do
  (nTy, nCode) <- lowerArg nA
  n64 <- case coerceTo TInt64 (nTy, nCode) of
    Left err -> throwL err
    Right code -> return code
  (xsTy, xsCode) <- lowerArg xsA
  xsObj <- case coerceTo TObject (xsTy, xsCode) of
    Left err -> throwL err
    Right code -> return code
  nilTag <- conTagOf listNilKey
  consTag <- conTagOf listConsKey
  let nil32 = fromInteger nilTag :: Int32
      cons32 = fromInteger consTag :: Int32
  nodeSlot <- freshSlot TObject
  accSlot <- freshSlot TObject
  mSlot <- freshSlot TInt64
  loopL <- freshLabel "canon$take"
  oneL <- freshLabel "canon$takeOne"
  moreL <- freshLabel "canon$takeMore"
  doneL <- freshLabel "canon$takeDone"
  badL <- freshLabel "canon$takeBad"
  stepL <- freshLabel "canon$takeStep"
  papSlot <- freshSlot TObject
  curSlot <- freshSlot TObject
  newSlot <- freshSlot TObject
  stSlot <- freshSlot TObject
  -- Step one iterate-stepper cell (see Note [Canonical List
  -- Append, Index, Length, and Iterate]): apply the carried
  -- function 'Pap' to the current element through the ordinary
  -- 'PapApply' dispatch, materialize the next spine cell, and
  -- resume the loop so counting stays exact. Stepper cells never
  -- reach the tag checks below.
  (_, stepApp) <- emitApply 1 (TObject, [ILdLoc papSlot])
    [(TObject, [ILdLoc curSlot])]
  stepObj <- case coerceTo TObject (TObject, stepApp) of
    Left err -> throwL err
    Right code -> return code
  -- See Note [Forcing Thunks in Canonical Spine Loops]: the input
  -- spine may carry published 'Thunk' knot cells (cyclic tails).
  forceNode <- forceSpineNode nodeSlot
  let stepper32 = fromInteger iterStepperTag :: Int32
      stepCode =
        [ILdLoc nodeSlot, ILdFld (conDataR0), IStLoc papSlot
        , ILdLoc nodeSlot, ILdFld (conDataR1), IStLoc curSlot]
          ++ stepObj ++ [IStLoc newSlot]
          ++ consCell iterStepperTag [ILdLoc papSlot] [ILdLoc newSlot]
          ++ [IStLoc stSlot]
          ++ consCell consTag [ILdLoc newSlot] [ILdLoc stSlot]
          ++ [IStLoc nodeSlot, IBr loopL]
  let loopCode =
        n64 ++ [IStLoc mSlot]
          ++ xsObj ++ [IStLoc nodeSlot]
          ++ nullaryCon nilTag ++ [IStLoc accSlot]
          ++ [ILabel loopL]
          ++ forceNode
          ++ [ILdLoc nodeSlot, ILdFld conDataTagSite
             , ILdcI4 stepper32, IBneUn stepL]
          ++ stepCode
          ++ [ILabel stepL
             , ILdLoc nodeSlot, ILdFld conDataTagSite
             , ILdcI4 nil32, IBeq doneL
             , ILdLoc nodeSlot, ILdFld conDataTagSite
             , ILdcI4 cons32, IBneUn badL
             , ILdLoc mSlot, ILdcI8 1, ICeq, IBrFalse moreL
             , ILabel oneL]
          ++ consCell consTag [ILdLoc nodeSlot, ILdFld (conDataR0)]
            [ILdLoc accSlot]
          ++ [IStLoc accSlot, IBr doneL
             , ILabel moreL]
          ++ consCell consTag [ILdLoc nodeSlot, ILdFld (conDataR0)]
            [ILdLoc accSlot]
          ++ [IStLoc accSlot
             , ILdLoc nodeSlot, ILdFld (conDataR1), IStLoc nodeSlot
             , ILdLoc mSlot, ILdcI8 1, ISub, IStLoc mSlot
             , IBr loopL
             , ILabel badL]
          ++ throwExn "canonical unsafeTake: malformed spine"
          ++ [ILabel doneL, ILdLoc accSlot]
  (_, revSpine) <- reverseSpine loopCode
  return (TObject, revSpine)
lowerUnsafeTake _ = throwL "unsafeTake needs exactly (count, list)"

-- | Lower the @Int@ power worker (two @Int#@ lanes) through the
-- 'powImpl'\/'powImplAcc' square-and-multiply equations (see Note
-- [Canonical List and Power Workers]).
lowerIntPow :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerIntPow [xA, yA] = do
  (xTy, xCode) <- lowerArg xA
  x64 <- case coerceTo TInt64 (xTy, xCode) of
    Left err -> throwL err
    Right code -> return code
  (yTy, yCode) <- lowerArg yA
  y64 <- case coerceTo TInt64 (yTy, yCode) of
    Left err -> throwL err
    Right code -> return code
  xSlot <- freshSlot TInt64
  ySlot <- freshSlot TInt64
  zSlot <- freshSlot TInt64
  fSlot <- freshSlot TInt32
  (loopCode, doneL) <- powLoop "canon$pow"
    [ILdLoc xSlot, ILdLoc xSlot, IMul, IStLoc xSlot]
    [ILdLoc xSlot, ILdLoc zSlot, IMul, IStLoc xSlot]
    [ILdLoc xSlot, ILdLoc zSlot, IMul]
    xSlot ySlot zSlot fSlot
  return (TInt64, x64 ++ [IStLoc xSlot] ++ y64 ++ [IStLoc ySlot]
    ++ loopCode ++ [ILabel doneL, ILdLoc xSlot])
lowerIntPow _ = throwL "int power needs exactly (base, exponent)"

-- | Lower the @Integer@ power worker ('Integer' base, @Int#@
-- exponent) through the same equations over 'BigNatMul' carriers
-- (see Note [Canonical List and Power Workers]), reboxed to a
-- normalized 'IS'\/'IP'\/'IN' cell.
lowerIntegerPow :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerIntegerPow [xA, yA] = do
  (xTy, xCode) <- lowerArg xA
  ux <- unboxInteger (xTy, xCode)
  (yTy, yCode) <- lowerArg yA
  y64 <- case coerceTo TInt64 (yTy, yCode) of
    Left err -> throwL err
    Right code -> return code
  xSlot <- freshSlot (TClass ghcBigNatRef)
  ySlot <- freshSlot TInt64
  zSlot <- freshSlot (TClass ghcBigNatRef)
  fSlot <- freshSlot TInt32
  cell <- reboxInteger [ILdLoc xSlot]
  (loopCode, doneL) <- powLoop "canon$ipow"
    [ILdLoc xSlot, ILdLoc xSlot, ICall bigNatMul, IStLoc xSlot]
    [ILdLoc xSlot, ILdLoc zSlot, ICall bigNatMul, IStLoc xSlot]
    [ILdLoc xSlot, ILdLoc zSlot, ICall bigNatMul]
    xSlot ySlot zSlot fSlot
  return (TObject, ux ++ [IStLoc xSlot] ++ y64 ++ [IStLoc ySlot]
    ++ loopCode ++ [ILabel doneL] ++ cell)
lowerIntegerPow _ = throwL "integer power needs exactly (base, exponent)"

-- | Shared square-and-multiply loop for the power workers (see Note
-- [Canonical List and Power Workers]): the @even@ arm squares the
-- base and halves the exponent; the @y == 1@ arm folds a carried
-- accumulator (when present) into the base; the remaining odd arm
-- banks the base into the accumulator, then squares and halves.
-- The exponent shifts arithmetically, so out-of-contract
-- non-positive exponents loop exactly like the native workers.
-- 'squareBase', 'foldAcc', and 'bankAcc' are the lane-specific
-- step sequences; the result rides the base slot at 'doneL'.
powLoop :: String -> [CilInstr] -> [CilInstr] -> [CilInstr]
  -> Word32 -> Word32 -> Word32 -> Word32
  -> Lower ([CilInstr], Label)
powLoop prefix squareBase foldAcc bankAcc xSlot ySlot zSlot fSlot = do
  loopL <- freshLabel prefix
  oddL <- freshLabel (prefix ++ "Odd")
  oneL <- freshLabel (prefix ++ "One")
  accL <- freshLabel (prefix ++ "Acc")
  noAccL <- freshLabel (prefix ++ "NoAcc")
  bankL <- freshLabel (prefix ++ "Bank")
  doneL <- freshLabel (prefix ++ "Done")
  let loopCode =
        [ILdcI4 0, IStLoc fSlot
        , ILabel loopL
        , ILdLoc ySlot, ILdcI8 1, IAnd, ILdcI8 0, ICeq
        , IBrFalse oddL]
        ++ squareBase
        ++ [ILdLoc ySlot, ILdcI4 1, IShr, IStLoc ySlot
           , IBr loopL
           , ILabel oddL
           , ILdLoc ySlot, ILdcI8 1, ICeq, IBrFalse accL
           , ILabel oneL
           , ILdLoc fSlot, IBrFalse doneL]
        ++ foldAcc
        ++ [IBr doneL
           , ILabel accL
           , ILdLoc fSlot, IBrFalse noAccL]
        ++ bankAcc
        ++ [IStLoc zSlot, IBr bankL
           , ILabel noAccL
           , ILdLoc xSlot, IStLoc zSlot
           , ILabel bankL]
        ++ squareBase
        ++ [ILdLoc ySlot, ILdcI4 1, IShr, IStLoc ySlot
           , ILdcI4 1, IStLoc fSlot
           , IBr loopL]
  return (loopCode, doneL)

-- | Lower a floated empty-list error closure to a throwing
-- framework exception with the native 'errorEmptyList' message (see
-- Note [Canonical List and Power Workers]). Any argument shape
-- throws: the dictionary carries no content, and the 'TVoid' result
-- unifies out of every case arm exactly like 'lowerError'.
lowerListEmpty :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerListEmpty msg _ = return (TVoid, throwExn msg)

-- Note [Canonical Object-Lane Boxing]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Object lanes ('LaneR', constructor reference fields such as the
-- '(:)' head and tuple payloads) must carry canonically boxed
-- scalars ('boxCanon': 'TInt32' widens to the 'Int64' carrier), so
-- every 'unboxTo' consumer round-trips. Boxing a narrow scalar
-- directly ('IBox' of 'TInt32') produces a box the canonical unbox
-- sites ('IUnboxAny TInt64') reject at runtime. The erased state
-- token carries no content and still rides null.
canonBoxHead :: (CilType, [CilInstr]) -> Lower [CilInstr]
canonBoxHead (TVoid, code) = return (code ++ [ILdNull])
canonBoxHead val =
  case boxCanon val of
    Left err -> throwL err
    Right code -> return code

-- | A nullary 'ConData' cell (see Note [Canonical Handles and Text
-- IO]): tag plus zero lanes, matching 'lowerConShape' exactly.
nullaryCon :: Integer -> [CilInstr]
nullaryCon tag =
  [ILdcI4 (fromInteger tag :: Int32)]
    ++ [ILdcI8 0, ILdcI8 0, ILdcI8 0, ILdcR8 0]
    ++ replicate 8 ILdNull
    ++ [ILdcI4 0, INewArr TObject]
    ++ [INewObj conDataCtor]

-- | A two-object 'ConData' cell: tag, zero int\/double lanes, the
-- head and tail objects, six null pads, and the empty spill array,
-- matching 'lowerConShape' exactly.
consCell :: Integer -> [CilInstr] -> [CilInstr] -> [CilInstr]
consCell tag headCode tailCode =
  [ILdcI4 (fromInteger tag :: Int32)]
    ++ [ILdcI8 0, ILdcI8 0, ILdcI8 0, ILdcR8 0]
    ++ headCode ++ tailCode
    ++ replicate 6 ILdNull
    ++ [ILdcI4 0, INewArr TObject]
    ++ [INewObj conDataCtor]

-- Note [Forcing Thunks in Canonical Spine Loops]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Recursive knot-tying groups ('Rec' bindings such as @xs' = wild1
-- ++ xs'@ in cyclic list code) pre-allocate their slots as empty
-- 'Thunk' cells and publish the evaluated spine into the thunk, so
-- the finished spine still carries the 'Thunk' cell in its tail: the
-- tail IS the published list, reached through one indirection
-- (native GHC forces it silently when the '(:)' match evaluates).
-- A spine loop that reads the tag field off the raw 'Thunk' cell
-- observes arbitrary object-header bytes as a "tag" (full-trust
-- field access performs no class check) and fails closed spuriously
-- with a malformed-spine error on a well-formed cyclic spine
-- (observed live as @canonical unsafeTake: malformed spine@ on
-- tier-1 cyclic column code). Every canonical spine loop
-- ('take', 'map', 'zip', 'append', 'index', 'length') therefore
-- normalizes its node through 'forceSpineNode' at the top of each
-- iteration, before any tag check: 'isinst' gates the step so
-- non-thunk cells pass through untouched, and 'Thunk.Evaluate'
-- returns the published WHNF value (Day-1 strict evaluation
-- publishes every thunk before consumers run, so the loop always
-- terminates on real programs; an unpublished re-entrant read still
-- fails closed at the tag check below instead of looping). Forcing
-- is exactly what native 'case' does, so the normalized walk
-- observes precisely the spine the native semantics define; no
-- benchmark name, constant, or shape is consulted.
--
-- | Normalize a possibly-thunked spine node to WHNF (see Note
-- [Forcing Thunks in Canonical Spine Loops]). Leaves the node's
-- published value in the slot; non-thunk cells are untouched.
forceSpineNode :: Word32 -> Lower [CilInstr]
forceSpineNode nodeSlot = do
  loopL <- freshLabel "canon$force"
  doneL <- freshLabel "canon$forceDone"
  return [ ILabel loopL
         , ILdLoc nodeSlot, IIsInst (TClass thunkRef), IDup
         , IBrFalse doneL
         , ICallVirt thunkEvaluate, IStLoc nodeSlot
         , IBr loopL
         , ILabel doneL, IPop ]

-- | A 'Char' ('C#') cell: tag, the ordinal in 'x0', zero lanes,
-- null pads, and the empty spill array, matching 'assignConLanes'
-- for the 'Char#' 'int' rep and generic 'C#' construction exactly.
-- Generic '[Char]' producers (user '(:)' applications) and
-- consumers (case projection reads 'x0') agree on this shape, so
-- the framework-string unpacker must plant it in the 'r0' head
-- lane: a boxed-'Int64' head dies in generic readers (tag read off
-- the box faults, observed as 'NullReferenceException' on
-- tier1/fib argv in 'splitEqArg').
charCell :: Integer -> [CilInstr] -> [CilInstr]
charCell tag ordCode =
  [ILdcI4 (fromInteger tag :: Int32)]
    ++ ordCode
    ++ [ILdcI8 0, ILdcI8 0, ILdcR8 0]
    ++ replicate 8 ILdNull
    ++ [ILdcI4 0, INewArr TObject]
    ++ [INewObj conDataCtor]

-- | The two-object unboxed-pair carrier for IO results (state first,
-- payload second): 'ValueTuple2(null, payload)'.
wrapUnit2 :: [CilInstr] -> [CilInstr]
wrapUnit2 payload = [ILdNull] ++ payload ++ [INewObj valueTuple2Ctor]

-- | The unit carrier for result-less IO actions (see Note [Canonical
-- Handles and Text IO]): 'ValueTuple2(null, null)'. The '()' payload
-- rides null by the backend's erased-object convention (see
-- 'canonBoxHead' and the 'LaneR' void arm of 'laneCoerce'); no
-- canonical consumer scrutinizes the payload, it is only re-paired
-- by the multi-case projection.
unitCarrier :: [CilInstr]
unitCarrier = wrapUnit2 [ILdNull]

-- | Throw a framework exception with a constant message (the
-- fail-closed path for malformed runtime shapes, see Note
-- [Canonical Handles and Text IO]).
throwExn :: String -> [CilInstr]
throwExn msg = [ILdStr msg, INewObj exceptionNewSite, IThrow]

-- | Render a '[Char]' spine object to a framework string (see Note
-- [Canonical Handles and Text IO]). The argument code leaves the
-- spine object; the result leaves a 'TString'.
spineToString :: [CilInstr] -> Lower (CilType, [CilInstr])
spineToString pushSpine = do
  nilTag <- conTagOf listNilKey
  consTag <- conTagOf listConsKey
  charTag <- conTagOf charConKey
  let nil32 = fromInteger nilTag :: Int32
      cons32 = fromInteger consTag :: Int32
      char32 = fromInteger charTag :: Int32
  -- The builder is statically a 'StringBuilder' (the 'newObj'
  -- result), so both 'callvirt' receivers ('Append', 'ToString')
  -- below verify; the slot never crosses a boxing lane.
  sbSlot <- freshSlot (TClass rtStringBuilder)
  nodeSlot <- freshSlot TObject
  loopL <- freshLabel "canon$str"
  doneL <- freshLabel "canon$strDone"
  badL <- freshLabel "canon$strBad"
  return (TString,
    pushSpine ++ [IStLoc nodeSlot]
      ++ [INewObj stringBuilderNewSite, IStLoc sbSlot]
      ++ [ILabel loopL
         , ILdLoc nodeSlot, ILdFld conDataTagSite
         , ILdcI4 nil32, IBeq doneL
         , ILdLoc nodeSlot, ILdFld conDataTagSite
         , ILdcI4 cons32, IBneUn badL
         -- The head lane carries a 'C#' cell (see 'charCell'):
         -- check the tag, then read the ordinal from 'x0',
         -- matching generic case projection exactly. The check
         -- runs on an empty stack so every 'badL' entry merges
         -- at depth 0 ('sbSlot' is loaded only after the check).
         , ILdLoc nodeSlot, ILdFld (conDataR0)
         , ILdFld conDataTagSite, ILdcI4 char32, IBneUn badL
         , ILdLoc sbSlot
         , ILdLoc nodeSlot, ILdFld (conDataR0)
         , ILdFld (conDataX0), IConv ConvU2
         , ICallVirt stringBuilderAppendSite, IPop
         , ILdLoc nodeSlot, ILdFld (conDataR1), IStLoc nodeSlot
         , IBr loopL
         , ILabel badL]
      ++ throwExn "canonical text output: malformed [Char] spine"
      ++ [ILabel doneL
         , ILdLoc sbSlot, ICallVirt stringBuilderToStringSite])

-- | Build a '[Char]' spine from a framework string (see Note
-- [Canonical Handles and Text IO]). The first code fragment leaves
-- the 'TString'; the second leaves the tail object.
dotnetStringToSpine :: [CilInstr] -> [CilInstr]
  -> Lower (CilType, [CilInstr])
dotnetStringToSpine pushStr pushTail = do
  consTag <- conTagOf listConsKey
  charTag <- conTagOf charConKey
  let cons32 = fromInteger consTag :: Int32
  arrSlot <- freshSlot (TSzArray TChar)
  lenSlot <- freshSlot TInt32
  idxSlot <- freshSlot TInt32
  accSlot <- freshSlot TObject
  loopL <- freshLabel "canon$chars"
  doneL <- freshLabel "canon$charsDone"
  return (TObject,
    pushStr ++ [ICallVirt stringToCharArraySite, IStLoc arrSlot]
      ++ [ILdLoc arrSlot, ILdLen, IConv ConvI4, IStLoc lenSlot]
      ++ pushTail ++ [IStLoc accSlot]
      ++ [ILdLoc lenSlot, ILdcI4 1, ISub, IStLoc idxSlot
         , ILabel loopL
         , ILdLoc idxSlot, ILdcI4 0, IBlt doneL
         , ILdcI4 cons32
         -- See Note [Canonical Object-Lane Boxing]: a @ConData@ cell
         -- lays out @(tag, x0, x1, x2, d0, r0..r7, rest)@ (see
         -- 'lowerConShape' and 'consCell'), so the integer\/double
         -- lanes precede the head\/tail object lanes. The head lane
         -- itself carries a 'C#' character cell (see 'charCell',
         -- matching generic 'C#' construction): a boxed-'Int64'
         -- head dies in generic readers, which case the head as
         -- 'C#' and read the ordinal from 'x0' (observed as
         -- 'NullReferenceException' on tier1/fib argv).
         , ILdcI8 0, ILdcI8 0, ILdcI8 0, ILdcR8 0]
      ++ charCell charTag
           [ILdLoc arrSlot, ILdLoc idxSlot, ILdElem ElemU2, IConv ConvI8]
      ++ [ILdLoc accSlot
         , ILdNull, ILdNull, ILdNull, ILdNull, ILdNull, ILdNull
         , ILdcI4 0, INewArr TObject, INewObj conDataCtor
         , IStLoc accSlot
         , ILdLoc idxSlot, ILdcI4 1, ISub, IStLoc idxSlot
         , IBr loopL
         , ILabel doneL
         , ILdLoc accSlot])

-- | Lower 'hPutStr2' (handle, string, newline flag, state): write
-- the rendered spine through the handle 'TextWriter', honouring the
-- newline flag, and return the unit carrier.
lowerPutStr :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerPutStr [hdlA, strA, nlA, _] = do
  (hdlTy, hdlCode) <- lowerArg hdlA
  -- The receiver of 'TextWriter.Write' is statically a 'TextWriter':
  -- 'Console.Out'/'Console.Error' produce it directly, and file
  -- handles arrive boxed as 'object' and pass through an explicit
  -- 'castclass' (the producer guarantees the runtime type, so the
  -- check always succeeds). An 'object'-typed receiver would resolve
  -- at runtime but fail 'callvirt' verification.
  hdlObj <- case coerceTo (TClass rtTextWriter) (hdlTy, hdlCode) of
    Left err -> throwL err
    Right code -> return code
  (strTy, strCode) <- lowerArg strA
  strObj <- case coerceTo TObject (strTy, strCode) of
    Left err -> throwL err
    Right code -> return code
  (nlTy, nlCode) <- lowerArg nlA
  nlObj <- case coerceTo TObject (nlTy, nlCode) of
    Left err -> throwL err
    Right code -> return code
  trueTag <- conTagOf boolTrueKey
  let true32 = fromInteger trueTag :: Int32
  -- The handle is statically a 'TextWriter' ('hdlObj' above coerced
  -- it into the lane), so the 'Write'/'WriteLine' 'callvirt'
  -- receivers below verify.
  hSlot <- freshSlot (TClass rtTextWriter)
  sSlot <- freshSlot TString
  nlL <- freshLabel "canon$nl"
  doneL <- freshLabel "canon$nlDone"
  (strTy2, strRender) <- spineToString strObj
  strSave <- case coerceTo TString (strTy2, strRender) of
    Left err -> throwL err
    Right code -> return code
  return (TObject,
    hdlObj ++ [IStLoc hSlot]
      ++ strSave ++ [IStLoc sSlot]
      ++ nlObj ++ [ILdFld conDataTagSite
                  , ILdcI4 true32, IBeq nlL
                  , ILdLoc hSlot, ILdLoc sSlot
                  , ICallVirt textWriterWriteSite
                  , IBr doneL
                  , ILabel nlL
                  , ILdLoc hSlot, ILdLoc sSlot
                  , ICallVirt textWriterWriteLineSite
                  , ILabel doneL]
      ++ unitCarrier)
lowerPutStr _ =
  throwL "hPutStr2 needs exactly (handle, string, newline, state)"

-- Note [Canonical Show Int Rendering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- At @-O1@, @print@\/@show@ on an 'Int' simplifies to the base
-- worker @GHC.Internal.Show.$fShowCallStack_itos'@ applied to the
-- unboxed value and a seed spine (@[]@ from @print@). That worker is
-- external to any home program, so the joint lowerer previously
-- stubbed it and the stub's null spine died in 'spineToString' at
-- runtime. The canonical lane renders the decimal text with
-- @System.Int64.ToString()@ (exact for every 'Int64', including
-- negatives and @minBound@) and materializes the digits as a real
-- @[Char]@ spine over the seed via 'dotnetStringToSpine', so the
-- surrounding @hPutStr2@\/@putStrLn@ machinery is unchanged. The
-- numeric argument coerces through the same 'TInt64' lane as the
-- power workers; a boxed non-'Int' cell or any other arity fails
-- closed through 'coerceTo'.

-- | 'System.Object.ToString()' on a boxed 'Int64' (the boxed call
-- verifies where a byref instance call on the raw value would not).
objectToStringSite :: CallSite
objectToStringSite =
  CallSite sysObject "ToString" True [] TString []

-- | Lower @$fShow_itos'@ (value, seed): decimal digits of the value
-- as a @[Char]@ spine over the seed.
lowerShowInt :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerShowInt [numA, seedA] = do
  (numTy, numCode) <- lowerArg numA
  num64 <- case coerceTo TInt64 (numTy, numCode) of
    Left err -> throwL err
    Right code -> return code
  (seedTy, seedCode) <- lowerArg seedA
  seedObj <- case coerceTo TObject (seedTy, seedCode) of
    Left err -> throwL err
    Right code -> return code
  dotnetStringToSpine (num64 ++ [IBox TInt64, ICallVirt objectToStringSite]) seedObj
lowerShowInt _ =
  throwL "show Int worker needs exactly (Int#, seed)"

-- Note [Canonical Show Float/Double Rendering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @print@\/@show@ on @Double@\/@Float@ reaches the external
-- @$fShowDouble_$sshowSignedFloat@ \/ @$fShowFloat_$sshowSignedFloat@
-- workers (@GHC.Internal.Float@, exact @(dict, minExpt, value)@
-- shape): the joint lowerer previously stubbed them, and applying
-- the stub died with a null PAP target at runtime. The canonical
-- lane renders the value with @System.Object.ToString@ on the
-- boxed scalar -- @Double.ToString()@, and @Single.ToString()@
-- after a @conv.r4@ narrowing for @Float@, so each width gets its
-- own shortest-round-trip spelling -- then restores GHC's
-- @FFGeneric@ integral spelling by appending @.0@ when the text
-- carries no fraction, exponent, or non-finite marker (the
-- framework prints integral doubles bare, GHC prints @9.0@). The
-- digits materialize as a real @[Char]@ spine over the empty tail
-- via 'dotnetStringToSpine', so the surrounding
-- @hPutStr2@\/@putStrLn@ machinery is unchanged. Recorded
-- divergence: exponent-form magnitudes keep the framework
-- spelling (@1E+16@) where GHC prints @1.0e16@; the fractional
-- and integral spellings the canonical programs exercise match
-- the pinned oracle exactly. The dictionary and @minExpt@
-- arguments carry no runtime content here and are never lowered.

-- | 'String.Contains(string)': the return token is 'bool' (the
-- framework signature), not 'int32' -- with an 'int32' token the
-- pure verifier accepts the call but the JIT refuses it with
-- @MissingMethodException@ at first execution.
stringContainsSite :: CallSite
stringContainsSite =
  CallSite rtString "Contains" True [] TBool [TString]

-- | 'String.Concat(string, string)'.
stringConcatSite :: CallSite
stringConcatSite =
  CallSite rtString "Concat" False [] TString [TString, TString]

-- | Project a @Double@\\/@Float@ argument (the value lane of
-- @$fShow{Double,Float}_$sshowSignedFloat@; see Note [Canonical
-- Show Float/Double Rendering]) to a raw 'TFloat64' lane.
-- The algebraic @D#@\\/@F#@ value may ride a 'ConData' cell (its
-- double lane is @d0@), a value-tuple carrier, or a canonically
-- boxed scalar; a statically @object@ argument discriminates at
-- runtime with @isinst@, since @unbox.any@ on a 'ConData' cell dies
-- with @InvalidCastException@ (the boxed-scalar arm alone is not
-- sound for cell-carried values).
doubleLaneOf :: (CilType, [CilInstr]) -> Lower [CilInstr]
doubleLaneOf (TClass r, code)
  | r == conDataRef = return (code ++ [ILdFld conDataDLane])
  | r == valueTuple2Ref =
      return (code ++ [ILdFld valueTuple2Item2, IUnboxAny TFloat64])
doubleLaneOf (TObject, code) = do
  objS <- freshSlot TObject
  conL <- freshLabel "showFD$con"
  doneL <- freshLabel "showFD$done"
  return (code ++ [IStLoc objS
    , ILdLoc objS, IIsInst (TClass conDataRef), IBrTrue conL
    , ILdLoc objS, IUnboxAny TFloat64, IBr doneL
    , ILabel conL
    , ILdLoc objS, ICastClass (TClass conDataRef), ILdFld conDataDLane
    , ILabel doneL])
doubleLaneOf (ty, code) =
  either throwL return (coerceTo TFloat64 (ty, code))

lowerShowFloatDouble :: Bool -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerShowFloatDouble isFloat [_, _, valA] = do
  (valTy, valCode) <- lowerArg valA
  num64 <- doubleLaneOf (valTy, valCode)
  slot <- freshSlot TString
  keepL <- freshLabel "canon$showFD$keep"
  doneL <- freshLabel "canon$showFD$done"
  nilTag <- conTagOf listNilKey
  let render
        | isFloat =
            num64 ++ [IConv ConvR4, IBox TFloat32, ICallVirt objectToStringSite]
        | otherwise =
            num64 ++ [IBox TFloat64, ICallVirt objectToStringSite]
      contains needle =
        [ILdLoc slot, ILdStr needle, ICallVirt stringContainsSite, IBrTrue keepL]
  dotnetStringToSpine
    (render ++ [IStLoc slot]
      ++ contains "." ++ contains "E" ++ contains "NaN"
      ++ contains "Infinity"
      ++ [ ILdLoc slot, ILdStr ".0", ICall stringConcatSite, IStLoc slot
         , IBr doneL, ILabel keepL, ILabel doneL, ILdLoc slot ])
    (nullaryCon nilTag)
lowerShowFloatDouble _ _ =
  throwL "show Float/Double worker needs exactly (dict, minExpt, value)"

-- | Lower 'hSetBuffering1' to a no-op returning the unit carrier:
-- the framework writers buffer correctly without mode switches.
lowerSetBuffering :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerSetBuffering [_, _, _] = return (TObject, unitCarrier)
lowerSetBuffering _ =
  throwL "hSetBuffering1 needs exactly (handle, mode, state)"

-- | Lower 'exitFailure' (state): terminate the process with exit
-- code 1. The unit carrier after the call keeps the verifier whole;
-- it never executes.
lowerExitFailure :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerExitFailure [_] =
  return (TObject, [ILdcI4 1, ICall environmentExitSite] ++ unitCarrier)
lowerExitFailure _ = throwL "exitFailure needs exactly (state)"

-- | Lower 'error' to a framework exception carrying the rendered
-- message. The message is the last argument (GHC passes the implicit
-- 'CallStack' first); the 'TVoid' result unifies out of every case
-- arm, and the throwing path never falls through. Base-module
-- diagnostic thunks with no home representation (see Note [Canonical
-- Parameter Reading]) abort with a constant naming the CAF instead
-- of refusing the program: the abort behavior, not the message
-- bytes, is what the differential legs compare.
-- Note [Frozen Call Stacks and IO Errors]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Pinned base wraps every 'ioError' raise in 'withFrozenCallStack'
-- (the @mallocBytes@ out-of-memory bottom is @withFrozenCallStack ev
-- (ioError1 msg) s@): operationally 'withFrozenCallStack' is the
-- identity and its purpose is to supply the frozen call stack as the
-- body's own 'HasCallStack' evidence. The backend never
-- materializes call stacks (consistent with the bottoms that ignore
-- their evidence in 'lowerError' and 'lowerThrowIO'), so an
-- 'ioError'-family body lowers exactly like the bottom itself: trap
-- through the framework exception without lowering any argument.
-- The evidence, exception, and state arguments are never lowered:
-- the payload may name an unmaterializable external CAF (like the
-- allocation-site strings behind 'mallocBytes'), so forcing it
-- would refuse programs whose abort path is perfectly servable.
-- Only 'ioError' bodies lower ('ioError', its worker 'ioError1',
-- and the underlying 'ioException' raiser, mirroring the
-- 'isIoErrorFn' family of the LLVM backend); any other body shape
-- refuses loudly, since a body that must observe the frozen stack
-- (notably 'getCallStack') cannot be served without a call-stack
-- representation, and guessing one would be silent miscompilation.
-- The abort pushes a null scrutinee value before trapping so case
-- scrutinees (notably the @MkSolo#@ dispatch over the allocation
-- result) stay stack-balanced; the value is dead on every path.
-- Native raises 'IOException' where the backend raises the
-- framework 'Exception': the stdout/exit-code contract only covers
-- paths that return, and both sides abort without producing output.
-- | Lower an 'ioError'-family bottom (see Note [Frozen Call Stacks
-- and IO Errors]): trap without lowering any argument.
lowerIOError :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerIOError _ = return (TObject, ILdNull : throwExn "ioError")

lowerError :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerError args = case reverse args of
  [] -> throwL "error needs a message argument"
  (msgA : _) -> catchL renderMsg blameMsg
    where
      renderMsg = do
        (msgTy, msgCode) <- lowerArg msgA
        msgObj <- case coerceTo TObject (msgTy, msgCode) of
          Left err -> throwL err
          Right code -> return code
        (_, strRender) <- spineToString msgObj
        return (TVoid, strRender ++ [INewObj exceptionNewSite, IThrow])
      blameMsg why = case msgA of
        Ast.AstVar v
          | Ast.identUnit v == Just canonBaseUnit ->
              return (TVoid,
                [ ILdStr ("canonical error: " ++ Ast.identName v
                    ++ " (" ++ why ++ ")")
                , INewObj exceptionNewSite, IThrow ])
        _ -> throwL why

-- Note [Concurrency Core Lowering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The Tier-3 concurrency core that survives @-O2@ in canonical code:
-- 'MVar#' cells, sequenced @throwIO@, and the @forkIO2@ child-thread
-- top handler every @forkIO@\/@forkOn@ threads through @catch#@.
-- Matching is exact on identity and arity (mirroring the 'isBaseFn'
-- family of the LLVM backend); anything else falls through to the
-- honest external-call refusal.
--
-- * Erased @newMVar#@: after state-token erasure only the initial
--   value remains, so zero values is exactly the pinned
--   @newEmptyMVar@ unfolding and allocates the empty cell via
--   'GhcMVar.NewEmpty'. A saturated @newMVar# v@ keeps the 'New'
--   path; any other arity refuses loudly.
-- * 'throwIO' carries the two pinned dictionaries (@HasCallStack@,
--   then @Exception@), the payload, and the erased state token. The
--   dictionaries carry no runtime content for the 'HsExn' carrier
--   (the same convention that drops 'HasCallStack' in 'lowerError'
--   and 'Bits' dictionaries in 'lowerDictWord64'), so lowering
--   mirrors 'raiseIO#' exactly: revert the current update frame,
--   wrap the payload in the tag-@0@ carrier, and return it unpaired
--   for the cooperative @catch#@ unwinder to test. Payload forcing
--   follows the tier's 'raiseIO#' convention (no implicit forcing;
--   the pinned library passes WHNF constructors at these sites).
-- * 'forkIO2' (@GHC.Internal.Conc.Sync.forkIO2@,
--   @SomeException -> State# RealWorld -> (# State#, () #)@) is the
--   handler base threads through @catch# [action forkIO2 state]@. It
--   resolves in both positions to @HsThread.ForkIO2@: the applied
--   shape takes the payload plus the erased state token, while the
--   value-position handler shape is intercepted in 'lowerCatch'
--   (general value-position globals keep refusing, since no code
--   exists for arbitrary externals). 'ForkIO2' re-raises the payload
--   as the tag-@0@ carrier paired with the null state lane, exactly
--   what the handler-result projection expects. The action's update
--   frame was already popped before any handler runs, so no revert
--   is needed. Single-capability exact: the handler never executes
--   on this tier (@HsThread.Spawn@ verifies the child but never
--   schedules it), and live programs whose children would run fail
--   closed at the scheduler gate instead of pairing.
-- * 'killThread#' (@ThreadId# -> a -> State# RealWorld -> State#
--   RealWorld@) is the single delivery primitive behind both
--   'throwTo' and 'killThread' (see 'GHC.Internal.Conc.Sync.throwTo',
--   implemented directly over @killThread#@, which is what GHC's
--   inliner exposes in Final STG). After state-token erasure the
--   target thread id carries no schedulable content on this tier
--   (children are verified, never scheduled, @INV-RTS-001@), so the
--   arm drops the target exactly like 'throwTo#' and enqueues the
--   boxed payload through 'MaskEnqueue'; delivery surfaces
--   cooperatively at the next safe point (@MaskPop@, @catch#@ entry)
--   instead of by preemption (@INV-RTS-002@). Any other arity
--   refuses loudly through the stateful fallthrough.
-- * 'delay#' (@Int# -> State# RealWorld -> State# RealWorld@) is the
--   primitive behind 'threadDelay' on the unbound-thread path
--   (verified with the pinned @ghc -O2@: @threadDelay 1000@
--   exposes @case delay# [1000# void#] of s' { (##) -> ... }@ in
--   Final STG). It emits 'Thread.Sleep' over the clamped whole
--   milliseconds ('ilThreadDelay'): sequencing, exceptions, and
--   masking are preserved, and sub-millisecond remainders truncate
--   toward zero exactly as the @div@ lane specifies. The simulator
--   models 'Sleep' as an immediate return (no wall clock), so tier
--   execution stays deterministic. The bound-thread path routes
--   through the @threadDelay1@ RTS call instead, which keeps
--   refusing loudly as an unsupported foreign operation rather than
--   silently miscompiling. Any other arity refuses loudly through
--   the stateful fallthrough.
-- * 'yield#' emits one explicit RTS capability call
--   ('rtsYieldSite' = @HsThread.Yield@, 'ilThreadYield'): the RTS
--   body ('hsThreadYieldMethod') owns the BCL 'Thread.Yield' leaf
--   and pops its bool result, so lowered code never names the BCL
--   scheduling primitive (@INV-RTS-001@ -- the explicit fiber stack
--   still owns Haskell rescheduling; the hint only paces the host
--   thread). See Note [CLR RTS Concurrency Hooks]. The simulator's
--   framework leaf returns @1@ inside the RTS body.
--
-- | Lower @throwIO dictIP dictEx payload s@ (see Note [Concurrency
-- Core Lowering]): mirror 'raiseIO#' over the payload.
lowerThrowIO :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerThrowIO args = case stripVoidArgs args of
  [_, _, exnA] -> do
    (ty, code) <- lowerArg exnA
    exn <- case boxToObject (ty, code) of
      Left err -> throwL err
      Right c -> return c
    payload <- case boxToObject (TClass hsExnRef,
      [ICall updateRevertCurrent] ++ exn ++ [ICall hsExnNew]) of
      Left err -> throwL err
      Right c -> return c
    return (TObject, payload)
  _ -> throwL "throwIO needs two dictionaries and an exception payload"

-- | Lower an applied @forkIO2 payload s@ (see Note [Concurrency Core
-- Lowering]): the state token is erased and the payload routes to
-- @HsThread.ForkIO2@.
lowerForkIO2Applied :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerForkIO2Applied args = case stripVoidArgs args of
  [exnA] -> do
    (ty, code) <- lowerArg exnA
    exn <- case coerceTo TObject (ty, code) of
      Left err -> throwL err
      Right c -> return c
    return (TObject, exn ++ [ICall forkIO2Site])
  _ -> throwL "forkIO2 needs an exception payload"

-- Note [Canonical Division Errors]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHC inserts nullary 'GHC.Internal.Real.overflowError'/'divZeroError'
-- calls on statically-dead divisor-check branches (defensive
-- exhaustiveness around 'div'/'mod'/'quot'/'rem': the supported
-- kernels never take those branches, and the pinned native oracle
-- proves it by exiting 0 on every differential seed). Both lower to
-- a throwing framework exception naming the helper, so a genuine
-- trigger fails loudly instead of continuing with a fabricated
-- value; native raises the same-named error, so both sides fail
-- nonzero and never pair. Any argument shape throws: the helpers
-- carry no payload, and accepting arguments would pretend to
-- evaluate what is skipped. The 'TVoid' result unifies out of every
-- case arm exactly like 'lowerError'.
--
-- | Lower a division error helper to a throwing framework exception
-- (see Note [Canonical Division Errors]): any argument shape throws
-- instead of fabricating a value.
lowerDivError :: String -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerDivError name _ =
  return (TVoid, throwExn ("canonical " ++ name ++ ": arithmetic fault"))

-- Note [Divergence Raisers]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'raiseDivZero#', 'raiseOverflow#', and 'raiseUnderflow#' are the
-- primop spellings GHC emits where the builtins 'divZeroError' and
-- 'overflowError' cannot appear (see Note [Canonical Division
-- Errors]): 'quotRemInt#' guards aside, overflow-checked arithmetic
-- and literal division faults reach the backend through these three
-- names. They throw the same canonical carriers as the builtins
-- ('raiseUnderflow#' takes the matching 'underflowError' carrier);
-- the result lane follows the use-site representation, since the
-- throw never returns.

-- | Lower the divergence-raising primops (see Note [Divergence
-- Raisers]). The void @(##)@ operand, if present, is ignored; the
-- result lane follows the use-site representation.
lowerDivRaise :: String -> [Ast.AstRep] -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerDivRaise name reps _ = do
  lane <- case reps of
    (r : _) -> either throwL return (repType r)
    [] -> return TObject
  let fault = case name of
        "raiseDivZero#" -> "divZeroError"
        "raiseOverflow#" -> "overflowError"
        _ -> "underflowError"
  return (lane, throwExn ("canonical " ++ fault ++ ": arithmetic fault"))

-- | String code for an 'unpackCString#' address argument (see
-- Note [Static UTF-8/CString Rodata]): literal addresses decode
-- their rodata bytes at compile time (strict UTF-8 for the
-- @Utf8@ spellings, byte-wise Latin-1 otherwise, with a Latin-1
-- fallback for malformed UTF-8 so lowering stays total);
-- non-literal string values keep the historical cast lane.
literalStringCode :: Bool -> Ast.AstArg -> Lower [CilInstr]
literalStringCode utf8 (Ast.AstLitArg (Ast.StringLiteral hexText)) = do
  bytes <- either throwL return
    (maybe (Left "bad string literal hex") Right (hexBytes hexText))
  let text
        | utf8 = case decodeUtf8Bytes bytes of
            Just decoded -> decoded
            Nothing -> map toEnum bytes
        | otherwise = map toEnum bytes
  return [ILdStr text]
literalStringCode _ addrA = do
  (addrTy, addrCode) <- lowerArg addrA
  case addrTy of
    TString -> return addrCode
    TObject -> return (addrCode ++ [ICastClass TString])
    _ -> throwL "unpackCString# needs a string literal address"

-- | Lower 'unpackCString#' of a string literal to its '[Char]'
-- spine. Only literal addresses lower (the adaptor materializes
-- every static string as a literal); anything else refuses closed.
lowerUnpackW :: Bool -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerUnpackW utf8 [addrA] = do
  strCode <- literalStringCode utf8 addrA
  nilTag <- conTagOf listNilKey
  dotnetStringToSpine strCode (nullaryCon nilTag)
lowerUnpackW _ _ = throwL "unpackCString# needs exactly (address)"

-- | Lower 'unpackAppendCString#' (literal address plus existing tail)
-- to the address characters consed onto the tail spine.
lowerUnpackAppendW :: Bool -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerUnpackAppendW utf8 [addrA, tailA] = do
  strCode <- literalStringCode utf8 addrA
  (tailTy, tailCode) <- lowerArg tailA
  tailObj <- case coerceTo TObject (tailTy, tailCode) of
    Left err -> throwL err
    Right code -> return code
  dotnetStringToSpine strCode tailObj
lowerUnpackAppendW _ _ =
  throwL "unpackAppendCString# needs exactly (address, tail)"


-- | The qualified pair-constructor key for 'zip' results. The tag
-- comes from the linked table, never from a literal.
pairConsKey :: String
pairConsKey = "ghc-internal.GHC.Internal.Tuple.(,)"

-- | Reverse a spine object (see Note [Canonical Handles and Text
-- IO]). 'map' and 'zip' build results back-to-front, then restore
-- order through this loop.
reverseSpine :: [CilInstr] -> Lower (CilType, [CilInstr])
reverseSpine pushSpine = do
  nilTag <- conTagOf listNilKey
  consTag <- conTagOf listConsKey
  let nil32 = fromInteger nilTag :: Int32
      cons32 = fromInteger consTag :: Int32
  nodeSlot <- freshSlot TObject
  accSlot <- freshSlot TObject
  loopL <- freshLabel "canon$rev"
  doneL <- freshLabel "canon$revDone"
  badL <- freshLabel "canon$revBad"
  return (TObject,
    pushSpine ++ [IStLoc nodeSlot]
      ++ nullaryCon nilTag ++ [IStLoc accSlot]
      ++ [ILabel loopL
         , ILdLoc nodeSlot, ILdFld conDataTagSite
         , ILdcI4 nil32, IBeq doneL
         , ILdLoc nodeSlot, ILdFld conDataTagSite
         , ILdcI4 cons32, IBneUn badL]
      ++ consCell consTag
        [ILdLoc nodeSlot, ILdFld (conDataR0)]
        [ILdLoc accSlot]
      ++ [IStLoc accSlot
         , ILdLoc nodeSlot, ILdFld (conDataR1), IStLoc nodeSlot
         , IBr loopL
         , ILabel badL]
      ++ throwExn "canonical reverse: malformed spine"
      ++ [ILabel doneL, ILdLoc accSlot])

-- | Lower 'eqString' (two spines): walk both together, comparing
-- 'Int64'-boxed characters, and return the linked 'True'/'False'
-- constructor cell.
lowerEqString :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerEqString [xsA, ysA] = do
  (xsTy, xsCode) <- lowerArg xsA
  xsObj <- case coerceTo TObject (xsTy, xsCode) of
    Left err -> throwL err
    Right code -> return code
  (ysTy, ysCode) <- lowerArg ysA
  ysObj <- case coerceTo TObject (ysTy, ysCode) of
    Left err -> throwL err
    Right code -> return code
  nilTag <- conTagOf listNilKey
  consTag <- conTagOf listConsKey
  charTag <- conTagOf charConKey
  trueTag <- conTagOf boolTrueKey
  falseTag <- conTagOf boolFalseKey
  let nil32 = fromInteger nilTag :: Int32
      cons32 = fromInteger consTag :: Int32
      char32 = fromInteger charTag :: Int32
  xSlot <- freshSlot TObject
  ySlot <- freshSlot TObject
  xOrdSlot <- freshSlot TInt64
  loopL <- freshLabel "canon$eq"
  xNilL <- freshLabel "canon$eqXNil"
  falseL <- freshLabel "canon$eqFalse"
  doneL <- freshLabel "canon$eqDone"
  badL <- freshLabel "canon$eqBad"
  return (TClass conDataRef,
    xsObj ++ [IStLoc xSlot]
      ++ ysObj ++ [IStLoc ySlot]
      ++ [ILabel loopL
         , ILdLoc xSlot, ILdFld conDataTagSite
         , ILdcI4 nil32, IBeq xNilL
         , ILdLoc xSlot, ILdFld conDataTagSite
         , ILdcI4 cons32, IBneUn badL
         , ILdLoc ySlot, ILdFld conDataTagSite
         , ILdcI4 cons32, IBneUn falseL
         -- Both head lanes carry 'C#' cells (see 'charCell'):
         -- check each tag, then compare the 'x0' ordinals,
         -- matching generic case projection exactly. The 'x'
         -- ordinal is stashed so every branch merges at depth 0.
         , ILdLoc xSlot, ILdFld (conDataR0)
         , ILdFld conDataTagSite, ILdcI4 char32, IBneUn badL
         , ILdLoc xSlot, ILdFld (conDataR0)
         , ILdFld (conDataX0), IStLoc xOrdSlot
         , ILdLoc ySlot, ILdFld (conDataR0)
         , ILdFld conDataTagSite, ILdcI4 char32, IBneUn badL
         , ILdLoc ySlot, ILdFld (conDataR0)
         , ILdFld (conDataX0)
         , ILdLoc xOrdSlot
         , ICeq, IBrFalse falseL
         , ILdLoc xSlot, ILdFld (conDataR1), IStLoc xSlot
         , ILdLoc ySlot, ILdFld (conDataR1), IStLoc ySlot
         , IBr loopL
         , ILabel xNilL
         , ILdLoc ySlot, ILdFld conDataTagSite
         , ILdcI4 nil32, IBneUn falseL]
      ++ nullaryCon trueTag ++ [IBr doneL]
      ++ [ILabel falseL] ++ nullaryCon falseTag
      ++ [IBr doneL
         , ILabel badL]
      ++ throwExn "canonical eqString: malformed spine"
      ++ [ILabel doneL])
lowerEqString _ = throwL "eqString needs exactly (left, right)"

-- | Apply a 'map' function argument to one element (see Note
-- [Canonical Handles and Text IO]): tuple selectors project
-- directly, home closures call directly, and any other function
-- value (lambda, lifted local) applies through the Pap machinery.
-- External function values outside the selector pair refuse closed
-- instead of calling a default-valued stub.
lowerMapFun :: Ast.AstArg -> [CilInstr]
  -> Lower (CilType, [CilInstr])
lowerMapFun (Ast.AstVar v) pushElem
  | isFstIdent v =
      return (TObject, pushElem ++ [ILdFld (conDataR0)])
  | isSndIdent v =
      return (TObject, pushElem ++ [ILdFld (conDataR1)])
  | otherwise = do
      env <- askEnv
      case Map.lookup (identKey v) (leCallees env) of
        Just cal -> case calParams cal of
          [paramTy] -> do
            argCode <- case coerceTo paramTy (TObject, pushElem) of
              Left err -> throwL err
              Right code -> return code
            let site = CallSite (calHome cal) (calWrapper cal) False []
                  (calRet cal) [paramTy]
            case coerceTo TObject (calRet cal, argCode ++ [ICall site]) of
              Left err -> throwL err
              Right code -> return (TObject, code)
          -- A multi-argument home function mapped over a spine is a
          -- partial application per element (observed live on
          -- @GHC.Internal.Data.NonEmpty.$fApplicativeNonEmpty1@,
          -- whose two parameters take the element later): build the
          -- home 'Pap' and apply one element, so the per-element
          -- result rides the under-applied 'PapApply1' value exactly
          -- like the unknown-function arm below. Nullary functions
          -- cannot take an element and stay a refusal.
          _:_:_ -> case Map.lookup ("top:" ++ identKey v) (lePaps env) of
            Just tgt -> do
              funVal <- emitPap tgt []
              (_, appCode) <- emitApply 1 funVal [(TObject, pushElem)]
              return (TObject, appCode)
            Nothing -> throwL ("unknown Pap target: top:" ++ identKey v)
          _ -> throwL ("map of non-unary home function: "
            ++ Ast.identName v)
        Nothing
          | Map.member (identKey v) (leExtVals env) ->
              throwL ("map of external function needs a builtin: "
                ++ Ast.identName v)
          | otherwise -> do
              funVal <- lowerArg (Ast.AstVar v)
              (_, appCode) <- emitApply 1 funVal [(TObject, pushElem)]
              return (TObject, appCode)
lowerMapFun _ _ = throwL "map needs a variable function"

-- | Lower 'map' (function, spine): apply the function to every
-- element and return the order-preserving result spine.
lowerMap :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerMap [funA, xsA] = do
  (xsTy, xsCode) <- lowerArg xsA
  xsObj <- case coerceTo TObject (xsTy, xsCode) of
    Left err -> throwL err
    Right code -> return code
  nilTag <- conTagOf listNilKey
  consTag <- conTagOf listConsKey
  let nil32 = fromInteger nilTag :: Int32
      cons32 = fromInteger consTag :: Int32
  nodeSlot <- freshSlot TObject
  accSlot <- freshSlot TObject
  loopL <- freshLabel "canon$map"
  doneL <- freshLabel "canon$mapDone"
  badL <- freshLabel "canon$mapBad"
  (resTy, resCode) <- lowerMapFun funA
    [ILdLoc nodeSlot, ILdFld (conDataR0)]
  headCode <- canonBoxHead (resTy, resCode)
  let loopCode =
        xsObj ++ [IStLoc nodeSlot]
          ++ nullaryCon nilTag ++ [IStLoc accSlot]
          ++ [ILabel loopL
             , ILdLoc nodeSlot, ILdFld conDataTagSite
             , ILdcI4 nil32, IBeq doneL
             , ILdLoc nodeSlot, ILdFld conDataTagSite
             , ILdcI4 cons32, IBneUn badL]
          ++ consCell consTag headCode [ILdLoc accSlot]
          ++ [IStLoc accSlot
             , ILdLoc nodeSlot, ILdFld (conDataR1), IStLoc nodeSlot
             , IBr loopL
             , ILabel badL]
          ++ throwExn "canonical map: malformed spine"
          ++ [ILabel doneL, ILdLoc accSlot]
  (_, revSpine) <- reverseSpine loopCode
  return (TObject, revSpine)
lowerMap _ = throwL "map needs exactly (function, list)"

-- | Lower 'zip' (left spine, right spine): pair elements positionally
-- into tuple cells, stopping at the shorter spine, and return the
-- order-preserving result spine.
lowerZip :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerZip [xsA, ysA] = do
  (xsTy, xsCode) <- lowerArg xsA
  xsObj <- case coerceTo TObject (xsTy, xsCode) of
    Left err -> throwL err
    Right code -> return code
  (ysTy, ysCode) <- lowerArg ysA
  ysObj <- case coerceTo TObject (ysTy, ysCode) of
    Left err -> throwL err
    Right code -> return code
  nilTag <- conTagOf listNilKey
  consTag <- conTagOf listConsKey
  pairTag <- conTagOf pairConsKey
  let nil32 = fromInteger nilTag :: Int32
      cons32 = fromInteger consTag :: Int32
  xSlot <- freshSlot TObject
  ySlot <- freshSlot TObject
  accSlot <- freshSlot TObject
  pairSlot <- freshSlot TObject
  loopL <- freshLabel "canon$zip"
  doneL <- freshLabel "canon$zipDone"
  badL <- freshLabel "canon$zipBad"
  let loopCode =
        xsObj ++ [IStLoc xSlot]
          ++ ysObj ++ [IStLoc ySlot]
          ++ nullaryCon nilTag ++ [IStLoc accSlot]
          ++ [ILabel loopL
             , ILdLoc xSlot, ILdFld conDataTagSite
             , ILdcI4 nil32, IBeq doneL
             , ILdLoc ySlot, ILdFld conDataTagSite
             , ILdcI4 nil32, IBeq doneL
             , ILdLoc xSlot, ILdFld conDataTagSite
             , ILdcI4 cons32, IBneUn badL
             , ILdLoc ySlot, ILdFld conDataTagSite
             , ILdcI4 cons32, IBneUn badL]
          ++ consCell pairTag
            [ILdLoc xSlot, ILdFld (conDataR0)]
            [ILdLoc ySlot, ILdFld (conDataR0)]
          ++ [IStLoc pairSlot]
          ++ consCell consTag [ILdLoc pairSlot] [ILdLoc accSlot]
          ++ [IStLoc accSlot
             , ILdLoc xSlot, ILdFld (conDataR1), IStLoc xSlot
             , ILdLoc ySlot, ILdFld (conDataR1), IStLoc ySlot
             , IBr loopL
             , ILabel badL]
          ++ throwExn "canonical zip: malformed spine"
          ++ [ILabel doneL, ILdLoc accSlot]
  (_, revSpine) <- reverseSpine loopCode
  return (TObject, revSpine)
lowerZip _ = throwL "zip needs exactly (left, right)"

-- Note [Canonical List Append, Index, Length, and Iterate]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- General list workers that survive @-O2@ in canonical code
-- ('nqueens' appends candidate spines with '(++)', 'carry-overflow'
-- indexes its corpus with '(!!)' and measures it with 'length',
-- 'word-bitops' generates its inputs with 'take' over 'tail' over
-- 'iterate', 'thread-ring' seeds its ring with 'head'). Each is fully
-- general in the function, elements, and counts -- no benchmark
-- name, constant, or shape is consulted -- and each fails closed on
-- malformed spines exactly like the 'map' and 'zip' lanes (framework
-- exception, never a fabricated value). 'head' projects the cons
-- head lane and throws the pinned 'Prelude.head: empty list' on
-- '[]', matching the native semantics exactly. The @-O2@
-- specializer sibling 'head1' is the same single-spine worker and
-- shares the lane exactly (any other arity refuses as usual).
--
-- 'iterate' needs one more paragraph: the backend evaluates
-- strictly, so an infinite spine cannot be materialized. 'iterate'
-- therefore returns a head-strict spine cell whose tail is an
-- iterate-stepper cell (reserved tag 'iterStepperTag', disjoint
-- from every linked constructor tag exactly like the parser-token
-- tag): stepping the stepper applies the function once and yields
-- the next spine cell, so any bounded consumer observes precisely
-- the prefix the native semantics define. The only consumer that
-- understands steppers is '$wunsafeTake' (it materializes one
-- element per step and counts exactly as before); every other
-- spine consumer meets the reserved tag at its malformed-spine
-- check and throws there. Matching and stepping are function- and
-- element-agnostic: the stepper carries the function 'Pap' built
-- by ordinary value-position lowering, and stepping applies it
-- through the ordinary 'PapApply' dispatch.
iterStepperTag :: Integer
iterStepperTag = -5

-- | Lower '(++)' (left spine, right spine): copy the left spine in
-- two order-preserving passes (reverse-copy, then snoc onto the
-- right spine) and return the concatenated spine.
lowerAppend :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerAppend [xsA, ysA] = do
  (xsTy, xsCode) <- lowerArg xsA
  xsObj <- case coerceTo TObject (xsTy, xsCode) of
    Left err -> throwL err
    Right code -> return code
  (ysTy, ysCode) <- lowerArg ysA
  ysObj <- case coerceTo TObject (ysTy, ysCode) of
    Left err -> throwL err
    Right code -> return code
  nilTag <- conTagOf listNilKey
  consTag <- conTagOf listConsKey
  let nil32 = fromInteger nilTag :: Int32
      cons32 = fromInteger consTag :: Int32
  xSlot <- freshSlot TObject
  rxSlot <- freshSlot TObject
  accSlot <- freshSlot TObject
  loop1L <- freshLabel "canon$appendRev"
  done1L <- freshLabel "canon$appendRevDone"
  bad1L <- freshLabel "canon$appendRevBad"
  loop2L <- freshLabel "canon$appendSnoc"
  done2L <- freshLabel "canon$appendSnocDone"
  bad2L <- freshLabel "canon$appendSnocBad"
  return (TObject,
    xsObj ++ [IStLoc xSlot]
      ++ nullaryCon nilTag ++ [IStLoc rxSlot]
      ++ [ILabel loop1L
         , ILdLoc xSlot, ILdFld conDataTagSite
         , ILdcI4 nil32, IBeq done1L
         , ILdLoc xSlot, ILdFld conDataTagSite
         , ILdcI4 cons32, IBneUn bad1L]
      ++ consCell consTag [ILdLoc xSlot, ILdFld (conDataR0)]
        [ILdLoc rxSlot]
      ++ [IStLoc rxSlot
         , ILdLoc xSlot, ILdFld (conDataR1), IStLoc xSlot
         , IBr loop1L
         , ILabel bad1L]
      ++ throwExn "canonical append: malformed left spine"
      ++ [ILabel done1L]
      ++ ysObj ++ [IStLoc accSlot]
      ++ [ILabel loop2L
         , ILdLoc rxSlot, ILdFld conDataTagSite
         , ILdcI4 nil32, IBeq done2L
         , ILdLoc rxSlot, ILdFld conDataTagSite
         , ILdcI4 cons32, IBneUn bad2L]
      ++ consCell consTag [ILdLoc rxSlot, ILdFld (conDataR0)]
        [ILdLoc accSlot]
      ++ [IStLoc accSlot
         , ILdLoc rxSlot, ILdFld (conDataR1), IStLoc rxSlot
         , IBr loop2L
         , ILabel bad2L]
      ++ throwExn "canonical append: malformed spine"
      ++ [ILabel done2L, ILdLoc accSlot])
lowerAppend _ = throwL "(++) needs exactly (left, right)"

-- | Lower '(!!)' and its '$w!!' worker (call-stack, spine,
-- zero-based index): the leading 'CallStack' argument feeds the
-- partial-function error family only, so it is never lowered;
-- walk the spine, returning the head at the index. Exhaustion
-- throws the native 'index too large' error; a malformed spine
-- throws like the other lanes. The index coerces to 'TInt64', so
-- boxed and unboxed indices share the lane (see 'convDomain').
lowerIndex :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerIndex [_, xsA, iA] = do
  (xsTy, xsCode) <- lowerArg xsA
  xsObj <- case coerceTo TObject (xsTy, xsCode) of
    Left err -> throwL err
    Right code -> return code
  (iTy, iCode) <- lowerArg iA
  i64 <- case coerceTo TInt64 (iTy, iCode) of
    Left err -> throwL err
    Right code -> return code
  nilTag <- conTagOf listNilKey
  consTag <- conTagOf listConsKey
  let nil32 = fromInteger nilTag :: Int32
      cons32 = fromInteger consTag :: Int32
  nodeSlot <- freshSlot TObject
  mSlot <- freshSlot TInt64
  loopL <- freshLabel "canon$index"
  nextL <- freshLabel "canon$indexNext"
  emptyL <- freshLabel "canon$indexEmpty"
  badL <- freshLabel "canon$indexBad"
  doneL <- freshLabel "canon$indexDone"
  return (TObject,
    xsObj ++ [IStLoc nodeSlot]
      ++ i64 ++ [IStLoc mSlot]
      ++ [ILabel loopL
         , ILdLoc nodeSlot, ILdFld conDataTagSite
         , ILdcI4 nil32, IBeq emptyL
         , ILdLoc nodeSlot, ILdFld conDataTagSite
         , ILdcI4 cons32, IBneUn badL
         , ILdLoc mSlot, ILdcI8 0, ICeq, IBrFalse nextL
         , ILdLoc nodeSlot, ILdFld (conDataR0)
         , IBr doneL
         , ILabel nextL
         , ILdLoc mSlot, ILdcI8 1, ISub, IStLoc mSlot
         , ILdLoc nodeSlot, ILdFld (conDataR1), IStLoc nodeSlot
         , IBr loopL
         , ILabel emptyL]
      ++ throwExn "Prelude.!!: index too large"
      ++ [ILabel badL]
      ++ throwExn "canonical index: malformed spine"
      ++ [ILabel doneL])
lowerIndex _ = throwL "(!!) needs exactly (call-stack, spine, index)"

-- | Lower 'head' (spine): project the cons head lane, or throw the
-- pinned 'Prelude.head: empty list' on '[]' (see Note [Canonical
-- List Append, Index, Length, and Iterate]). A malformed spine throws
-- like the other lanes.
lowerHead :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerHead [xsA] = do
  (xsTy, xsCode) <- lowerArg xsA
  xsObj <- case coerceTo TObject (xsTy, xsCode) of
    Left err -> throwL err
    Right code -> return code
  nilTag <- conTagOf listNilKey
  consTag <- conTagOf listConsKey
  let nil32 = fromInteger nilTag :: Int32
      cons32 = fromInteger consTag :: Int32
  nodeSlot <- freshSlot TObject
  emptyL <- freshLabel "canon$headEmpty"
  badL <- freshLabel "canon$headBad"
  doneL <- freshLabel "canon$headDone"
  return (TObject,
    xsObj ++ [IStLoc nodeSlot
      , ILdLoc nodeSlot, ILdFld conDataTagSite
      , ILdcI4 nil32, IBeq emptyL
      , ILdLoc nodeSlot, ILdFld conDataTagSite
      , ILdcI4 cons32, IBneUn badL
      , ILdLoc nodeSlot, ILdFld (conDataR0)
      , IBr doneL
      , ILabel emptyL]
      ++ throwExn "Prelude.head: empty list"
      ++ [ILabel badL]
      ++ throwExn "canonical head: malformed spine"
      ++ [ILabel doneL])
lowerHead _ = throwL "head needs exactly (spine)"

-- | Lower the '$wlenAcc' worker (spine, unboxed accumulator): walk
-- the spine counting into the accumulator and return the 'TInt64'
-- total. A malformed spine throws like the other lanes.
lowerLength :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerLength [xsA, nA] = do
  (xsTy, xsCode) <- lowerArg xsA
  xsObj <- case coerceTo TObject (xsTy, xsCode) of
    Left err -> throwL err
    Right code -> return code
  (nTy, nCode) <- lowerArg nA
  n64 <- case coerceTo TInt64 (nTy, nCode) of
    Left err -> throwL err
    Right code -> return code
  nilTag <- conTagOf listNilKey
  consTag <- conTagOf listConsKey
  let nil32 = fromInteger nilTag :: Int32
      cons32 = fromInteger consTag :: Int32
  nodeSlot <- freshSlot TObject
  accSlot <- freshSlot TInt64
  loopL <- freshLabel "canon$len"
  doneL <- freshLabel "canon$lenDone"
  badL <- freshLabel "canon$lenBad"
  return (TInt64,
    xsObj ++ [IStLoc nodeSlot]
      ++ n64 ++ [IStLoc accSlot]
      ++ [ILabel loopL
         , ILdLoc nodeSlot, ILdFld conDataTagSite
         , ILdcI4 nil32, IBeq doneL
         , ILdLoc nodeSlot, ILdFld conDataTagSite
         , ILdcI4 cons32, IBneUn badL
         , ILdLoc accSlot, ILdcI8 1, IAdd, IStLoc accSlot
         , ILdLoc nodeSlot, ILdFld (conDataR1), IStLoc nodeSlot
         , IBr loopL
         , ILabel badL]
      ++ throwExn "canonical length: malformed spine"
      ++ [ILabel doneL, ILdLoc accSlot])
lowerLength _ = throwL "length needs exactly (spine, accumulator)"

-- Note [Canonical Word64 Dictionary Methods]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The dictionary-specialized 'Bits Word64'/'FiniteBits Word64'
-- projections ('$fBitsWord64_$cpopCount',
-- '$fFiniteBitsWord64_$ccountLeadingZeros',
-- '$fFiniteBitsWord64_$ccountTrailingZeros'), the 'Data.Word'
-- 'byteSwap64' function, and the 'Bounded Word' 'maxBound'
-- projection survive @-O2@ as direct calls on the boxed 'Word64'
-- (or, for 'maxBound', on the ignored dictionary). Each reuses its
-- primop lane ('lowerPopCnt64', 'lowerClz64', 'lowerCtz64',
-- 'lowerByteSwap64'), so bit-level semantics and edge cases match
-- by construction; only the boxing differs ('I#' for the 'Int'
-- results, 'W64#' for 'Word64'). Matching is exact on identity and
-- arity; anything else falls through to the honest refusal.
word64BoxKey :: String
word64BoxKey = "ghc-internal.GHC.Internal.Word.W64#"

-- | Lower a 'Word64 -> Int' dictionary projection by reusing its
-- primop lane and reifying the boxed 'I#' result.
lowerDictWord64 :: ([Ast.AstArg] -> Lower (CilType, [CilInstr]))
  -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerDictWord64 lane [xA] = do
  (_, code) <- lane [xA]
  tag <- conTagOf intBoxKey
  return (TObject, code ++ intLaneCell tag [])
lowerDictWord64 _ _ = throwL "dictionary method needs exactly (word)"

-- | Lower a 'Word64 -> Word64' dictionary function by reusing its
-- primop lane and reifying the boxed 'W64#' result.
lowerDictWord64W :: ([Ast.AstArg] -> Lower (CilType, [CilInstr]))
  -> [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerDictWord64W lane [xA] = do
  (_, code) <- lane [xA]
  tag <- conTagOf word64BoxKey
  return (TObject, code ++ intLaneCell tag [])
lowerDictWord64W _ _ = throwL "dictionary method needs exactly (word)"

-- | Lower the 'Bounded Word' 'maxBound' projection (its dictionary
-- argument is never evaluated): the all-ones 'Word64', reified as
-- a boxed 'W64#' cell.
lowerMaxBoundWord64 :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerMaxBoundWord64 [_] = do
  tag <- conTagOf word64BoxKey
  return (TObject, [ILdcI8 (-1)] ++ intLaneCell tag [])
lowerMaxBoundWord64 _ = throwL "maxBound needs exactly (dictionary)"

-- | Lower 'iterate' (function, seed): the head-strict spine cell
-- whose tail is an iterate-stepper cell (see Note [Canonical List
-- Append, Index, Length, and Iterate]). The function lowers through
-- ordinary value position (a home closure becomes its top-level
-- 'Pap', a lambda or 'Pap' lowers as-is); anything else -- notably
-- an external function value -- refuses closed instead of stepping
-- a default-valued stub. The seed boxes through the canonical
-- carrier so every consumer lane round-trips.
lowerIterate :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerIterate [fA, xA] = do
  (fTy, fCode) <- lowerArg fA
  fObj <- case coerceTo TObject (fTy, fCode) of
    Left err -> throwL err
    Right code -> return code
  (xTy, xCode) <- lowerArg xA
  xBoxed <- canonBoxHead (xTy, xCode)
  consTag <- conTagOf listConsKey
  fSlot <- freshSlot TObject
  xSlot <- freshSlot TObject
  stSlot <- freshSlot TObject
  return (TObject,
    fObj ++ [IStLoc fSlot]
      ++ xBoxed ++ [IStLoc xSlot]
      ++ consCell iterStepperTag [ILdLoc fSlot] [ILdLoc xSlot]
      ++ [IStLoc stSlot]
      ++ consCell consTag [ILdLoc xSlot] [ILdLoc stSlot])
lowerIterate _ = throwL "iterate needs exactly (function, seed)"

-- | Lower 'withFile1' (path spine, mode, action, state): open a
-- framework writer, apply the action Pap to the handle, close the
-- writer, and return the action result in the unit carrier. Only
-- 'WriteMode' and 'AppendMode' open; every other mode throws
-- instead of fabricating a handle.
lowerWithFile :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerWithFile [pathA, modeA, actA, _] = do
  (pathTy, pathCode) <- lowerArg pathA
  pathObj <- case coerceTo TObject (pathTy, pathCode) of
    Left err -> throwL err
    Right code -> return code
  (_, pathRender) <- spineToString pathObj
  (modeTy, modeCode) <- lowerArg modeA
  modeObj <- case coerceTo TObject (modeTy, modeCode) of
    Left err -> throwL err
    Right code -> return code
  -- Modes the program never names are absent from the linked
  -- constructor table; their dispatch arms are dead (see 'conTagOr').
  writeTag <- conTagOr (-1) iomodeWriteKey
  appendTag <- conTagOr (-1) iomodeAppendKey
  let write32 = fromInteger writeTag :: Int32
      append32 = fromInteger appendTag :: Int32
  (actTy, actCode) <- lowerArg actA
  actPap <- case coerceTo TObject (actTy, actCode) of
    Left err -> throwL err
    Right code -> return (TObject, code)
  pSlot <- freshSlot TString
  -- The open writer is statically a 'StreamWriter' (the 'newObj'
  -- result), so the 'Close' 'callvirt' receiver below verifies; the
  -- handle crosses into the action Pap through the boxing lane.
  hSlot <- freshSlot (TClass rtStreamWriter)
  resSlot <- freshSlot TObject
  mSlot <- freshSlot TObject
  writeL <- freshLabel "canon$wfWrite"
  appendL <- freshLabel "canon$wfAppend"
  openL <- freshLabel "canon$wfOpen"
  (_, applyCode) <- emitApply 2 actPap
    [(TClass rtStreamWriter, [ILdLoc hSlot]), (TObject, [ILdNull])]
  -- Both mode comparisons reload the tag from the spilled mode
  -- object, so every arm joins at the entry depth.
  return (TObject,
    pathRender ++ [IStLoc pSlot]
      ++ modeObj ++ [IStLoc mSlot
                    , ILdLoc mSlot, ILdFld conDataTagSite
                    , ILdcI4 write32, IBeq writeL
                    , ILdLoc mSlot, ILdFld conDataTagSite
                    , ILdcI4 append32, IBeq appendL]
      ++ throwExn "canonical withFile: unsupported IOMode"
      ++ [ILabel writeL
         , ILdLoc pSlot, ILdcI4 0
         , INewObj streamWriterNewSite, IStLoc hSlot
         , IBr openL
         , ILabel appendL
         , ILdLoc pSlot, ILdcI4 1
         , INewObj streamWriterNewSite, IStLoc hSlot
         , ILabel openL]
      ++ applyCode ++ [IStLoc resSlot]
      ++ [ILdLoc hSlot, ICallVirt streamWriterCloseSite]
      ++ wrapUnit2 [ILdLoc resSlot])
lowerWithFile _ = throwL "withFile1 needs exactly (path, mode, action, state)"

-- | Lower '$wallocaBytesAligned' applied to 'getArgs2' (see Note
-- [Canonical Handles and Text IO]): the allocation is erased and the
-- live argument vector materializes as a '[String]' spine in the
-- unit carrier. The program name ('argv[0]') is dropped, matching
-- GHC's 'getArgs'.
lowerGetArgs :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerGetArgs [_, _, _, _] = do
  consTag <- conTagOf listConsKey
  nilTag <- conTagOf listNilKey
  arrSlot <- freshSlot (TSzArray TString)
  lenSlot <- freshSlot TInt32
  idxSlot <- freshSlot TInt32
  accSlot <- freshSlot TObject
  loopL <- freshLabel "canon$args"
  doneL <- freshLabel "canon$argsDone"
  -- Each argument vector entry is a standalone nil-terminated
  -- '[Char]' spine; the entry cell then conses it onto the outer
  -- argument spine (see Note [Canonical Handles and Text IO]). The
  -- two accumulators stay distinct: seeding the chars spine with the
  -- outer accumulator would splice characters into the argument
  -- spine, and dropping the tail load starves the constructor.
  (_, elemSpine) <- dotnetStringToSpine
    [ILdLoc arrSlot, ILdLoc idxSlot, ILdElem ElemRef
    , ICastClass TString]
    (nullaryCon nilTag)
  let loopCode =
        [ICall getCommandLineArgsSite, IStLoc arrSlot]
          ++ [ILdLoc arrSlot, ILdLen, IConv ConvI4, IStLoc lenSlot]
          ++ nullaryCon nilTag ++ [IStLoc accSlot]
          -- The loop walks the vector BACKWARD (from @len-1@ down to
          -- @1@, skipping @argv[0]@) because each entry cell is
          -- consed onto the accumulator: a forward walk would
          -- prepend @argv[1]@ last and return the whole vector
          -- reversed (observed live: @prog 385 511@ read back as
          -- @[511, 385]@). A backward walk with prepend keeps
          -- @argv[1]@ at the head, matching GHC's 'getArgs' order.
          ++ [ILdLoc lenSlot, ILdcI4 1, ISub, IStLoc idxSlot
             , ILabel loopL
             , ILdLoc idxSlot, ILdcI4 1, IBlt doneL]
          -- The entry cell conses the argument spine onto the outer
          -- spine in canonical lane order (tag, zero lanes, head,
          -- tail, pads); see 'consCell' and 'lowerConShape'. Emitting
          -- head\/tail before the lanes mis-lanes every argument cell
          -- (object payload in the 'x0' lane), which the host verifier
          -- rejects with 'InvalidProgramException' at JIT time.
          ++ consCell consTag elemSpine [ILdLoc accSlot]
          ++ [IStLoc accSlot
             , ILdLoc idxSlot, ILdcI4 1, ISub, IStLoc idxSlot
             , IBr loopL
             , ILabel doneL]
  -- The loop leaves the accumulator in its slot (net zero); the
  -- carrier load below is the single spine push in 'Solo#' lane
  -- order (value in 'item1', null state token in 'item2'), matching
  -- 'ConTuple 1' construction ('nested') and the single-binder
  -- projection ('tupleProj', 'multiProjectNested'). The '$walloca'
  -- composition returns 'Solo#', not a two-field state pair, so the
  -- 'wrapUnit2' order ('V2(null, acc)') planted the list in the
  -- state lane: every consumer read null and died live with
  -- 'NullReferenceException' (observed on tier1/fib, even with no
  -- arguments). 'withFile1' keeps 'wrapUnit2': its result is a
  -- genuine two-binder state pair whose state rides 'item1'.
  return (TObject,
    loopCode ++ [ILdLoc accSlot, ILdNull, INewObj valueTuple2Ctor])
lowerGetArgs _ =
  throwL "getArgs composition needs (size, align, getArgs, state)"

-- | Lower 'runMainIO1' (action closure, state): invoke the linked
-- entry closure. Home closures call directly with a null state
-- token; any other function value applies through the Pap
-- machinery. Every declared parameter must be the erased object
-- token; anything else refuses closed.
lowerRunMainIO :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerRunMainIO [funA, _] = case funA of
  Ast.AstVar v -> do
    env <- askEnv
    case Map.lookup (identKey v) (leCallees env) of
      Just cal -> do
        mapM_ checkParam (calParams cal)
        let site = CallSite (calHome cal) (calWrapper cal) False []
              (calRet cal) (calParams cal)
        return (calRet cal,
          replicate (length (calParams cal)) ILdNull ++ [ICall site])
      Nothing -> do
        funVal <- lowerArg funA
        emitApply 1 funVal [(TObject, [ILdNull])]
  _ -> throwL "runMainIO needs a closure argument"
  where
    checkParam :: CilType -> Lower ()
    checkParam TObject = return ()
    checkParam ty =
      throwL ("runMainIO of non-action closure with parameter: " ++ show ty)
lowerRunMainIO _ = throwL "runMainIO needs exactly (action, state)"

-- Note [Canonical Parameter Reading]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Canonical benchmarks read @--key=value@ parameters through two
-- polymorphic shapes GHC 9.14 leaves generic: @lookup dict key
-- params@ (with the @Eq [Char]@ specialization dictionary) and
-- @read @Int@ through the higher-order 'ReadP' machine
-- (@$w$sreadNumber2 dict prec cont@ scrutinized by @MkSolo#@,
-- wrapped in 'Look', interpreted by 'ReadP.run', filtered by
-- 'readEither8'). Dictionary arguments are never evaluated (every
-- number-parser argument is a pure value, so skipping them is
-- observationally silent); instead the dictionary identities prove
-- the value shapes, so the lowering is general-purpose and sound,
-- never benchmark-specific:
--
-- * 'lookup' matches any 3-argument application whose dictionary is
--   the @Eq [Char]@ specialization family
--   (@$fEqList_$s$fEqList<n>@ in @GHC.Internal.Classes@); the
--   dictionary proves keys and association keys are '[Char]', so the
--   walk compares character spines and any other dictionary falls
--   through to the honest refusal. Malformed association, pair, or
--   key spines throw a framework exception.
-- * '$w$sreadNumber2' matches the pinned read-'Int' shape
--   @($fReadInt2, minPrec, readEither7)@ (any other instance,
--   precision, or continuation falls through to the honest refusal)
--   and returns a 'ValueTuple2' token whose item1 is a 'ConData'
--   cell carrying a tag (-4) disjoint from every tag the backend
--   produces. The pair carrier (not the bare cell) is load-bearing:
--   the @MkSolo#@ multi-case projects 'ValueTuple2' lanes
--   positionally, so only item1 survives into the 'Look' wrapper.
--   The precision arrives either as the foreign @ReadPrec.minPrec@
--   external or as the manifest-constant home-unit alias (@Prec 0@
--   re-homed under the linking module by StgToMstg, same occurrence
--   name); either form is skipped unevaluated.
-- * 'ReadP.run' forces the parser, checks the 'Look' tag (from the
--   document table) and the token tag (anything else throws: an
--   ill-typed parser cannot arise from GHC code, and a foreign
--   parser has no token semantics), then parses the forced @[Char]@
--   spine with the exact native @read @Int@ lexical rules (leading
--   whitespace @[\t\n\r ]@, optional single @-@ (never @+@),
--   @0x\/@0X@, @0o\/@0O@, @0b\/@0B@ prefixes with at least one valid
--   digit, maximal decimal munch otherwise, value modulo 2^64 with
--   negation wrapping, trailing whitespace skipped) and returns a
--   genuine @[(Int, String)]@ list: one pair with a real 'I#' box
--   and the real input suffix as remainder, or @[]@ when no digits
--   parse.
-- * 'readEither8' is a general full-consumption filter over any
--   @[(a, String)]@ list (keeps pairs with an empty remainder and
--   projects the values): faithful to the base worker, with
--   malformed spines or non-pair heads throwing loudly.
--
-- The observable contract is @maybe def read (lookup key params) ::
-- Int@ for the whole chain: valid inputs parse exactly like native
-- GHC (proven by the differential param-spelling legs), invalid
-- inputs fail on both sides (native raises, the target aborts; both
-- nonzero, never a fabricated value). Diagnostic strings the chain
-- names ('readEither2\/5') are base-module thunks with no home
-- representation: 'lowerError' aborts with a constant naming the CAF
-- instead of refusing the program, so the abort behavior (not the
-- message bytes) stays equivalent.
--
-- | Qualified constructor key for the 'ReadP' parser wrapper 'Look'.
readLookKey :: String
readLookKey = "ghc-internal.GHC.Internal.Text.ParserCombinators.ReadP.Look"

-- | Qualified constructor key for the 'Int' box 'I#'.
intBoxKey :: String
intBoxKey = "ghc-internal.GHC.Internal.Types.I#"

-- | Qualified constructor key for 'Maybe' 'Just'.
justConKey :: String
justConKey = "ghc-internal.GHC.Internal.Maybe.Just"

-- | Qualified constructor key for 'Maybe' 'Nothing'.
nothingConKey :: String
nothingConKey = "ghc-internal.GHC.Internal.Maybe.Nothing"

-- | Parser-token tag (see Note [Canonical Parameter Reading]):
-- disjoint from the uninhabited @-1@ fallback ('conTagOr') and every
-- positive GHC tag the linked table produces.
readTokTag :: Integer
readTokTag = -4

-- | The pinned @Eq [Char]@ specialization family (see Note [Canonical
-- Parameter Reading]): @GHC.Internal.Classes.$fEqList_$s$fEqList<n>@.
isEqListDict :: Ast.AstIdent -> Bool
isEqListDict v =
  Ast.identUnit v == Just canonBaseUnit
    && Ast.identModule v == Just "GHC.Internal.Classes"
    && isSpecSuffix (Ast.identName v)
  where
    prefix = "$fEqList_$s$fEqList"
    isSpecSuffix nm =
      prefix `isPrefixOf` nm
        && let rest = drop (length prefix) nm
            in not (null rest) && all isDecDigit rest
    isDecDigit c = c >= '0' && c <= '9'

-- | The pinned read-@Int@ precision (see Note [Canonical Parameter
-- Reading]): the foreign @ReadPrec.minPrec@ external or the
-- manifest-constant home-unit alias re-homed by StgToMstg.
isReadMinPrec :: Ast.AstIdent -> Bool
isReadMinPrec v
  | Ast.identName v /= "minPrec" = False
  | Ast.identUnit v == Just "main" = True
  | otherwise = Ast.identUnit v == Just canonBaseUnit
      && Ast.identModule v == Just "GHC.Internal.Text.ParserCombinators.ReadPrec"

-- | A single int-lane 'ConData' cell (see 'lowerConShape'
-- 'ConFields'): tag, the value, two zero lanes, a zero double, eight
-- null object lanes, the empty spill array.
intLaneCell :: Integer -> [CilInstr] -> [CilInstr]
intLaneCell tag valCode =
  [ILdcI4 (fromInteger tag :: Int32)]
    ++ valCode ++ [ILdcI8 0, ILdcI8 0, ILdcR8 0]
    ++ replicate 8 ILdNull
    ++ [ILdcI4 0, INewArr TObject]
    ++ [INewObj conDataCtor]

-- | A single object-lane 'ConData' cell (see 'lowerConShape'
-- 'ConSum' of arity 1): tag, zero lanes, the value, seven null pads,
-- the empty spill array.
oneObjCell :: Integer -> [CilInstr] -> [CilInstr]
oneObjCell tag valCode =
  [ILdcI4 (fromInteger tag :: Int32)]
    ++ [ILdcI8 0, ILdcI8 0, ILdcI8 0, ILdcR8 0]
    ++ valCode
    ++ replicate 7 ILdNull
    ++ [ILdcI4 0, INewArr TObject]
    ++ [INewObj conDataCtor]

-- | Lower associative-list 'lookup' over '[Char]' keys (see Note
-- [Canonical Parameter Reading]): walk the association spine,
-- compare each key spine with the sought key, and return the first
-- matching value in 'Just' ('Nothing' on exhaustion). Malformed
-- association, pair, or key spines throw a framework exception.
lowerLookupAssoc :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerLookupAssoc [_dictA, keyA, listA] = do
  (keyTy, keyCode) <- lowerArg keyA
  keyObj <- case coerceTo TObject (keyTy, keyCode) of
    Left err -> throwL err
    Right code -> return code
  (listTy, listCode) <- lowerArg listA
  listObj <- case coerceTo TObject (listTy, listCode) of
    Left err -> throwL err
    Right code -> return code
  nilTag <- conTagOf listNilKey
  consTag <- conTagOf listConsKey
  charTag <- conTagOf charConKey
  pairTag <- conTagOf pairConsKey
  justTag <- conTagOf justConKey
  nothingTag <- conTagOf nothingConKey
  let nil32 = fromInteger nilTag :: Int32
      cons32 = fromInteger consTag :: Int32
      char32 = fromInteger charTag :: Int32
      pair32 = fromInteger pairTag :: Int32
  keySlot <- freshSlot TObject
  nodeSlot <- freshSlot TObject
  pairSlot <- freshSlot TObject
  xSlot <- freshSlot TObject
  ySlot <- freshSlot TObject
  vSlot <- freshSlot TObject
  kOrdSlot <- freshSlot TInt64
  loopL <- freshLabel "canon$lookup"
  eqLoopL <- freshLabel "canon$lookupEq"
  xNilL <- freshLabel "canon$lookupXNil"
  assocNextL <- freshLabel "canon$lookupNext"
  foundL <- freshLabel "canon$lookupFound"
  nilL <- freshLabel "canon$lookupNil"
  doneL <- freshLabel "canon$lookupDone"
  badL <- freshLabel "canon$lookupBad"
  badPairL <- freshLabel "canon$lookupBadPair"
  badKeyL <- freshLabel "canon$lookupBadKey"
  -- Key characters ride 'C#' cells (see 'charCell'): check the
  -- tag, then read the ordinal from 'x0', matching generic case
  -- projection exactly. Each check runs on an empty stack so every
  -- 'badKeyL' entry merges at depth 0 (the 'x' ordinal is stashed
  -- before the 'y' check). A malformed key cell fails closed.
  let headCode slot =
        [ ILdLoc slot, ILdFld (conDataR0)
        , ILdFld conDataTagSite, ILdcI4 char32, IBneUn badKeyL
        , ILdLoc slot, ILdFld (conDataR0)
        , ILdFld (conDataX0)]
  return (TObject,
    keyObj ++ [IStLoc keySlot]
      ++ listObj ++ [IStLoc nodeSlot]
      ++ [ILabel loopL
         , ILdLoc nodeSlot, ILdFld conDataTagSite
         , ILdcI4 nil32, IBeq nilL
         , ILdLoc nodeSlot, ILdFld conDataTagSite
         , ILdcI4 cons32, IBneUn badL
         , ILdLoc nodeSlot, ILdFld (conDataR0), IStLoc pairSlot
         , ILdLoc pairSlot, ILdFld conDataTagSite
         , ILdcI4 pair32, IBneUn badPairL
         , ILdLoc pairSlot, ILdFld (conDataR0), IStLoc xSlot
         , ILdLoc pairSlot, ILdFld (conDataR1), IStLoc vSlot
         , ILdLoc keySlot, IStLoc ySlot
         , ILabel eqLoopL
         , ILdLoc xSlot, ILdFld conDataTagSite
         , ILdcI4 nil32, IBeq xNilL
         , ILdLoc xSlot, ILdFld conDataTagSite
         , ILdcI4 cons32, IBneUn badKeyL
         , ILdLoc ySlot, ILdFld conDataTagSite
         , ILdcI4 nil32, IBeq assocNextL
         , ILdLoc ySlot, ILdFld conDataTagSite
         , ILdcI4 cons32, IBneUn badKeyL]
      ++ headCode xSlot ++ [IStLoc kOrdSlot]
      ++ headCode ySlot ++ [ILdLoc kOrdSlot, ICeq, IBrFalse assocNextL]
      ++ [ILdLoc xSlot, ILdFld (conDataR1), IStLoc xSlot
         , ILdLoc ySlot, ILdFld (conDataR1), IStLoc ySlot
         , IBr eqLoopL
         , ILabel xNilL
         , ILdLoc ySlot, ILdFld conDataTagSite
         , ILdcI4 nil32, ICeq, IBrFalse assocNextL
         , ILabel foundL]
      ++ oneObjCell justTag [ILdLoc vSlot]
      ++ [IBr doneL
         , ILabel assocNextL
         , ILdLoc nodeSlot, ILdFld (conDataR1), IStLoc nodeSlot
         , IBr loopL
         , ILabel nilL]
      ++ nullaryCon nothingTag
      ++ [IBr doneL
         , ILabel badL]
      ++ throwExn "canonical lookup: malformed association spine"
      ++ [ILabel badPairL]
      ++ throwExn "canonical lookup: malformed association pair"
      ++ [ILabel badKeyL]
      ++ throwExn "canonical lookup: malformed key spine"
      ++ [ILabel doneL])
lowerLookupAssoc _ = throwL "lookup needs exactly (dictionary, key, list)"

-- | Lower the pinned read-'Int' number parser (see Note [Canonical
-- Parameter Reading]): every argument is skipped unevaluated and a
-- 'ValueTuple2' token is returned whose item1 is a 'ConData' cell
-- carrying 'readTokTag'. The pair carrier (not the bare cell) is
-- load-bearing: the @MkSolo#@ multi-case projects 'ValueTuple2'
-- lanes positionally, so only item1 survives into the 'Look'
-- wrapper.
lowerReadNumber :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerReadNumber [_, _, _] =
  return (TObject, nullaryCon readTokTag ++ [ILdNull, INewObj valueTuple2Ctor])
lowerReadNumber _ =
  throwL "$w$sreadNumber2 needs exactly (dictionary, precision, continuation)"

-- | Lower 'ReadP.run' over the read-'Int' token parser (see Note
-- [Canonical Parameter Reading]): check the 'Look' wrapper and token
-- tags, then parse the forced '[Char]' spine with the exact native
-- lexical rules, returning a genuine @[(Int, String)]@ singleton or
-- @[]@. Non-'Look' parsers and non-token payloads throw instead of
-- fabricating a parse.
lowerReadRun :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerReadRun [parserA, strA] = do
  (parserTy, parserCode) <- lowerArg parserA
  parserObj <- case coerceTo TObject (parserTy, parserCode) of
    Left err -> throwL err
    Right code -> return code
  (strTy, strCode) <- lowerArg strA
  strObj <- case coerceTo TObject (strTy, strCode) of
    Left err -> throwL err
    Right code -> return code
  lookTag <- conTagOf readLookKey
  nilTag <- conTagOf listNilKey
  consTag <- conTagOf listConsKey
  charTag <- conTagOf charConKey
  pairTag <- conTagOf pairConsKey
  intTag <- conTagOf intBoxKey
  let look32 = fromInteger lookTag :: Int32
      nil32 = fromInteger nilTag :: Int32
      cons32 = fromInteger consTag :: Int32
      char32 = fromInteger charTag :: Int32
      tok32 = fromInteger readTokTag :: Int32
  pSlot <- freshSlot TObject
  nodeSlot <- freshSlot TObject
  tSlot <- freshSlot TObject
  cSlot <- freshSlot TInt64
  hSlot <- freshSlot TInt64
  accSlot <- freshSlot TInt64
  dvSlot <- freshSlot TInt64
  valSlot <- freshSlot TInt64
  countSlot <- freshSlot TInt32
  baseSlot <- freshSlot TInt32
  minusSlot <- freshSlot TInt32
  f16Slot <- freshSlot TInt32
  f8Slot <- freshSlot TInt32
  f2Slot <- freshSlot TInt32
  skip1L <- freshLabel "canon$readSkip1"
  skip1DoneL <- freshLabel "canon$readSkip1Done"
  signConsL <- freshLabel "canon$readSignCons"
  signDoneL <- freshLabel "canon$readSignDone"
  keepL <- freshLabel "canon$readKeep"
  skip2L <- freshLabel "canon$readSkip2"
  skip2DoneL <- freshLabel "canon$readSkip2Done"
  h3negL <- freshLabel "canon$readH3Neg"
  h3doneL <- freshLabel "canon$readH3Done"
  bNot16L <- freshLabel "canon$readBNot16"
  bNot8L <- freshLabel "canon$readBNot8"
  bDecL <- freshLabel "canon$readBDec"
  bDoneL <- freshLabel "canon$readBDone"
  pfxDoneL <- freshLabel "canon$readPfxDone"
  keepNodeL <- freshLabel "canon$readKeepNode"
  digL <- freshLabel "canon$readDigits"
  digDoneL <- freshLabel "canon$readDigitsDone"
  hexL <- freshLabel "canon$readHex"
  hexHi1L <- freshLabel "canon$readHexHi1"
  hexHi2L <- freshLabel "canon$readHexHi2"
  octL <- freshLabel "canon$readOct"
  binL <- freshLabel "canon$readBin"
  binOkL <- freshLabel "canon$readBinOk"
  accumL <- freshLabel "canon$readAccum"
  posL <- freshLabel "canon$readPos"
  valDoneL <- freshLabel "canon$readValDone"
  skip3L <- freshLabel "canon$readSkip3"
  skip3DoneL <- freshLabel "canon$readSkip3Done"
  noParseL <- freshLabel "canon$readNoParse"
  doneL <- freshLabel "canon$readDone"
  badParserL <- freshLabel "canon$readBadParser"
  badTokL <- freshLabel "canon$readBadTok"
  badStrL <- freshLabel "canon$readBadStr"
  let tagOf slot = [ILdLoc slot, ILdFld conDataTagSite]
      -- Parsed characters ride 'C#' cells (see 'charCell'): check
      -- the tag, then read the ordinal from 'x0', matching generic
      -- case projection exactly. Each check leaves a clean stack
      -- so every 'badStrL' entry merges. A malformed digit cell
      -- fails closed.
      headCode slot =
        [ ILdLoc slot, ILdFld (conDataR0)
        , ILdFld conDataTagSite, ILdcI4 char32, IBneUn badStrL
        , ILdLoc slot, ILdFld (conDataR0)
        , ILdFld (conDataX0)]
      tailTo dst src =
        [ILdLoc src, ILdFld (conDataR1), IStLoc dst]
      -- Drop leading whitespace off the node slot (see Note
      -- [Canonical Parameter Reading] for the class).
      skipWs loopLd doneLd =
        [ILabel loopLd]
          ++ tagOf nodeSlot
          ++ [ILdcI4 nil32, IBeq doneLd]
          ++ tagOf nodeSlot
          ++ [ILdcI4 cons32, IBneUn badStrL]
          ++ headCode nodeSlot ++ [IStLoc cSlot]
          ++ [ILdLoc cSlot, ILdcI8 9, ICeq
             , ILdLoc cSlot, ILdcI8 10, ICeq, IOr
             , ILdLoc cSlot, ILdcI8 13, ICeq, IOr
             , ILdLoc cSlot, ILdcI8 32, ICeq, IOr
             , IBrFalse doneLd]
          ++ tailTo nodeSlot nodeSlot
          ++ [IBr loopLd, ILabel doneLd]
  return (TObject,
    parserObj ++ [IStLoc pSlot]
      ++ strObj ++ [IStLoc nodeSlot]
      -- The parser must be a 'Look' application carrying the token.
      ++ tagOf pSlot ++ [ILdcI4 look32, IBneUn badParserL]
      ++ [ILdLoc pSlot, ILdFld (conDataR0)
         , ILdFld conDataTagSite
         , ILdcI4 tok32, IBneUn badTokL]
      ++ [ILdcI8 0, IStLoc accSlot, ILdcI4 0, IStLoc countSlot]
      ++ skipWs skip1L skip1DoneL
      -- Optional single '-' (never '+'): the sign arm is proven
      -- non-nil by the head read, so the tail advance is safe, and
      -- whitespace is skipped again after the sign.
      ++ tagOf nodeSlot ++ [ILdcI4 nil32, IBneUn signConsL
                           , ILdcI4 0, IBr signDoneL
                           , ILabel signConsL]
      ++ headCode nodeSlot ++ [ILdcI8 45, ICeq, ILabel signDoneL
                              , IStLoc minusSlot
                              , ILdLoc minusSlot, IBrFalse keepL]
      ++ tailTo nodeSlot nodeSlot
      ++ skipWs skip2L skip2DoneL
      ++ [ILabel keepL]
      -- Prefix: a leading '0' followed by a base letter selects the
      -- base and consumes both characters; anything else parses
      -- decimal from the current node.
      ++ tagOf nodeSlot ++ [ILdcI4 nil32, IBeq noParseL]
      ++ tagOf nodeSlot ++ [ILdcI4 cons32, IBneUn badStrL]
      ++ headCode nodeSlot ++ [IStLoc cSlot]
      ++ tailTo tSlot nodeSlot
      ++ tagOf tSlot
      ++ [ILdcI4 nil32, IBeq h3negL]
      ++ headCode tSlot ++ [IBr h3doneL
                           , ILabel h3negL, ILdcI8 (-1)
                           , ILabel h3doneL, IStLoc hSlot]
      ++ [ILdLoc cSlot, ILdcI8 48, ICeq
         , ILdLoc hSlot, ILdcI8 120, ICeq
         , ILdLoc hSlot, ILdcI8 88, ICeq, IOr, IAnd, IStLoc f16Slot
         , ILdLoc cSlot, ILdcI8 48, ICeq
         , ILdLoc hSlot, ILdcI8 111, ICeq
         , ILdLoc hSlot, ILdcI8 79, ICeq, IOr, IAnd, IStLoc f8Slot
         , ILdLoc cSlot, ILdcI8 48, ICeq
         , ILdLoc hSlot, ILdcI8 98, ICeq
         , ILdLoc hSlot, ILdcI8 66, ICeq, IOr, IAnd, IStLoc f2Slot
         , ILdLoc f16Slot, IBrFalse bNot16L
         , ILdcI4 16, IBr bDoneL
         , ILabel bNot16L
         , ILdLoc f8Slot, IBrFalse bNot8L
         , ILdcI4 8, IBr bDoneL
         , ILabel bNot8L
         , ILdLoc f2Slot, IBrFalse bDecL
         , ILdcI4 2, IBr bDoneL
         , ILabel bDecL, ILdcI4 10
         , ILabel bDoneL, IStLoc baseSlot
         , ILdLoc f16Slot, ILdLoc f8Slot, IOr
         , ILdLoc f2Slot, IOr, IBrFalse keepNodeL]
      ++ tailTo nodeSlot tSlot
      ++ [IBr pfxDoneL, ILabel keepNodeL, ILabel pfxDoneL]
      -- Maximal digit munch: accumulate modulo 2^64 (CIL arithmetic
      -- wraps) and count digits; the exit node is the remainder.
      ++ [ILabel digL]
      ++ tagOf nodeSlot ++ [ILdcI4 nil32, IBeq digDoneL]
      ++ tagOf nodeSlot ++ [ILdcI4 cons32, IBneUn badStrL]
      ++ headCode nodeSlot ++ [IStLoc cSlot]
      ++ [ILdLoc baseSlot, ILdcI4 16, IBeq hexL
         , ILdLoc baseSlot, ILdcI4 8, IBeq octL
         , ILdLoc baseSlot, ILdcI4 2, IBeq binL
         , ILdLoc cSlot, ILdcI8 48, IClt, IBrTrue digDoneL
         , ILdLoc cSlot, ILdcI8 57, ICgt, IBrTrue digDoneL
         , ILdLoc cSlot, ILdcI8 48, ISub, IStLoc dvSlot, IBr accumL
         , ILabel hexL
         , ILdLoc cSlot, ILdcI8 48, IClt, IBrTrue digDoneL
         , ILdLoc cSlot, ILdcI8 57, ICgt, IBrTrue hexHi1L
         , ILdLoc cSlot, ILdcI8 48, ISub, IStLoc dvSlot, IBr accumL
         , ILabel hexHi1L
         , ILdLoc cSlot, ILdcI8 97, IClt, IBrTrue digDoneL
         , ILdLoc cSlot, ILdcI8 102, ICgt, IBrTrue hexHi2L
         , ILdLoc cSlot, ILdcI8 87, ISub, IStLoc dvSlot, IBr accumL
         , ILabel hexHi2L
         , ILdLoc cSlot, ILdcI8 65, IClt, IBrTrue digDoneL
         , ILdLoc cSlot, ILdcI8 70, ICgt, IBrTrue digDoneL
         , ILdLoc cSlot, ILdcI8 55, ISub, IStLoc dvSlot, IBr accumL
         , ILabel octL
         , ILdLoc cSlot, ILdcI8 48, IClt, IBrTrue digDoneL
         , ILdLoc cSlot, ILdcI8 55, ICgt, IBrTrue digDoneL
         , ILdLoc cSlot, ILdcI8 48, ISub, IStLoc dvSlot, IBr accumL
         , ILabel binL
         , ILdLoc cSlot, ILdcI8 48, ICeq, IBrTrue binOkL
         , ILdLoc cSlot, ILdcI8 49, ICeq, IBrFalse digDoneL
         , ILabel binOkL
         , ILdLoc cSlot, ILdcI8 48, ISub, IStLoc dvSlot, IBr accumL
         , ILabel accumL
         , ILdLoc accSlot, ILdLoc baseSlot, IConv ConvI8, IMul
         , ILdLoc dvSlot, IAdd, IStLoc accSlot
         , ILdLoc countSlot, ILdcI4 1, IAdd, IStLoc countSlot]
      ++ tailTo nodeSlot nodeSlot
      ++ [IBr digL, ILabel digDoneL]
      -- No digits: no parse. Otherwise apply the sign (wrapping),
      -- skip trailing whitespace, and build the singleton pair.
      ++ [ILdLoc countSlot, IBrFalse noParseL
         , ILdLoc minusSlot, IBrFalse posL
         , ILdcI8 0, ILdLoc accSlot, ISub, IBr valDoneL
         , ILabel posL, ILdLoc accSlot
         , ILabel valDoneL, IStLoc valSlot]
      ++ skipWs skip3L skip3DoneL
      ++ consCell consTag
           (consCell pairTag
             (intLaneCell intTag [ILdLoc valSlot])
             [ILdLoc nodeSlot])
           (nullaryCon nilTag)
      ++ [IBr doneL
         , ILabel noParseL]
      ++ nullaryCon nilTag
      ++ [IBr doneL
         , ILabel badParserL]
      ++ throwExn "canonical read @Int: parser is not a Look application"
      ++ [ILabel badTokL]
      ++ throwExn "canonical read @Int: parser carries no read token"
      ++ [ILabel badStrL]
      ++ throwExn "canonical read @Int: malformed character spine"
      ++ [ILabel doneL])
lowerReadRun _ = throwL "ReadP.run needs exactly (parser, string)"

-- | Lower the general full-consumption 'readEither' filter (see Note
-- [Canonical Parameter Reading]): walk the @[(a, String)]@ spine,
-- keep the values of pairs with an empty remainder, and return the
-- kept values (reversed back into order). Malformed spines,
-- non-pair heads, and non-list remainders throw instead of
-- fabricating a result.
lowerReadEither :: [Ast.AstArg] -> Lower (CilType, [CilInstr])
lowerReadEither [pairsA] = do
  (pairsTy, pairsCode) <- lowerArg pairsA
  pairsObj <- case coerceTo TObject (pairsTy, pairsCode) of
    Left err -> throwL err
    Right code -> return code
  nilTag <- conTagOf listNilKey
  consTag <- conTagOf listConsKey
  pairTag <- conTagOf pairConsKey
  let nil32 = fromInteger nilTag :: Int32
      cons32 = fromInteger consTag :: Int32
      pair32 = fromInteger pairTag :: Int32
  inSlot <- freshSlot TObject
  accSlot <- freshSlot TObject
  pSlot <- freshSlot TObject
  aSlot <- freshSlot TObject
  remSlot <- freshSlot TObject
  loopL <- freshLabel "canon$either"
  keepL <- freshLabel "canon$eitherKeep"
  advanceL <- freshLabel "canon$eitherAdvance"
  revL <- freshLabel "canon$eitherRev"
  badPairsL <- freshLabel "canon$eitherBadPairs"
  badPairL <- freshLabel "canon$eitherBadPair"
  doneL <- freshLabel "canon$eitherDone"
  let tagOf slot = [ILdLoc slot, ILdFld conDataTagSite]
  (_, revCode) <- reverseSpine [ILdLoc accSlot]
  return (TObject,
    pairsObj ++ [IStLoc inSlot]
      ++ nullaryCon nilTag ++ [IStLoc accSlot]
      ++ [ILabel loopL]
      ++ tagOf inSlot ++ [ILdcI4 nil32, IBeq revL]
      ++ tagOf inSlot ++ [ILdcI4 cons32, IBneUn badPairsL]
      ++ [ILdLoc inSlot, ILdFld (conDataR0), IStLoc pSlot
         , ILdLoc pSlot, ILdFld conDataTagSite
         , ILdcI4 pair32, IBneUn badPairL
         , ILdLoc pSlot, ILdFld (conDataR1), IStLoc remSlot
         , ILdLoc remSlot, ILdFld conDataTagSite
         , ILdcI4 nil32, IBeq keepL
         , ILdLoc remSlot, ILdFld conDataTagSite
         , ILdcI4 cons32, IBeq advanceL]
      ++ throwExn "canonical readEither: malformed remainder"
      ++ [ILabel keepL
         , ILdLoc pSlot, ILdFld (conDataR0), IStLoc aSlot]
      ++ consCell consTag [ILdLoc aSlot] [ILdLoc accSlot]
      ++ [IStLoc accSlot
         , ILabel advanceL
         , ILdLoc inSlot, ILdFld (conDataR1), IStLoc inSlot
         , IBr loopL
         , ILabel revL]
      ++ revCode
      ++ [IBr doneL
         , ILabel badPairsL]
      ++ throwExn "canonical readEither: malformed pair spine"
      ++ [ILabel badPairL]
      ++ throwExn "canonical readEither: non-pair element"
      ++ [ILabel doneL])
lowerReadEither _ = throwL "readEither needs exactly (pairs)"

-- | Lower a case split by its alternative type: 'PrimAlt' compares
-- integer tags down a 'Beq' chain, 'AlgAlt' switches on the 'ConData'
-- info-table tag and projects payload lanes into the arm binders,
-- 'MultiAlt' projects 'ValueTuple2' lanes positionally, and 'PolyAlt'
-- binds the scrutinee and continues. Every arm (including the
-- default) balances the stack before rejoining. A missing
-- 'DefaultAlt' falls back to a type-default null: exhaustive matches
-- never take it, and the producer guarantees exhaustiveness or a
-- default. The case binder names the scrutinee value (STG semantics),
-- so it is stored to a fresh local that arm bodies resolve through
-- 'varRef'.
lowerCase :: Ast.AstExpr -> Ast.AstBinder -> Ast.AstAltType
  -> [Ast.AstAlt] -> Lower (CilType, [CilInstr])
lowerCase scrut binder altType alts =
  withCaseCtx binder altType alts (dispatch altType)
  where
    dispatch (Ast.PrimAlt _) = lowerPrimCase scrut binder alts
    dispatch (Ast.AlgAlt tycon) = lowerDataCase scrut binder tycon alts
    dispatch (Ast.MultiAlt _) = lowerMultiCase scrut binder alts
    dispatch Ast.PolyAlt = lowerPolyCase scrut binder alts

-- | Lower a primitive tag-switch case: the scrutinee is evaluated
-- once to an integer tag and compared down a 'Beq' chain. A missing
-- default falls back to the type-default null (see 'lowerCase').
unifyCaseTypes :: [CilType] -> CilType
unifyCaseTypes raw = case filter (/= TVoid) raw of
  [] -> TVoid
  -- Total: explicit strict recursion over the case types
  -- (no bare 'foldl'').
  (t : ts) -> goUnify t ts
  where
    goUnify :: CilType -> [CilType] -> CilType
    goUnify acc [] = acc
    goUnify acc (b : rest) =
      let acc' = step acc b in acc' `seq` goUnify acc' rest
    step a b
      | a == b = a
      | (a == TInt32 && b == TInt64) || (a == TInt64 && b == TInt32) = TInt64
      | otherwise = TObject

isWiredUnboxedTuple :: Ast.AstIdent -> Bool
isWiredUnboxedTuple con =
  let nm = Ast.identName con
   in nm == "MkSolo#" || nm == "(##)" || ("(#" `isPrefixOf` nm && "#)" `isSuffixOf` nm)

-- Note [Wired Solo Multi-Case]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The MSTG bridge registers @MkSolo#@ (and sibling wired unboxed
-- tuples the document spells with field reps) as a plain
-- @ConFields@ constructor, so the table-backed tuple acceptance in
-- 'acceptUnboxed' \/ 'multiVoid' refused every @MkSolo#@ multi-case
-- over a boxed pair carrier -- exactly the shape of an erased-state
-- @IORef@ sequence (@newMutVar#@ \/ @writeMutVar#@ \/ @readMutVar#@
-- binds, and user @IO@ binds over @catch#@ results). A wired
-- unboxed tuple has exactly one constructor, so its arm is accepted
-- by name-derived arity (see 'wiredTupleArity') regardless of the
-- table shape; the arity guard keeps positional lane projection
-- sound, and every non-wired shape keeps the loud refusal.

-- | Lane arity of a wired unboxed tuple constructor, derived from
-- its spelling: @MkSolo#@ is the solo @(# a #)@ (1), @(##)@ is the
-- empty tuple (0), and @(# a, b, ... #)@ counts its comma-separated
-- lanes. 'Nothing' for every non-wired constructor (see Note
-- [Wired Solo Multi-Case]).
wiredTupleArity :: Ast.AstIdent -> Maybe Int
wiredTupleArity con
  | nm == "MkSolo#" = Just 1
  | nm == "(##)" = Just 0
  | "(#" `isPrefixOf` nm && "#)" `isSuffixOf` nm =
      let inner = drop 2 (take (length nm - 2) nm)
       in Just (if null inner then 0 else 1 + length (filter (== ',') inner))
  | otherwise = Nothing
  where
    nm = Ast.identName con

lowerPrimCase :: Ast.AstExpr -> Ast.AstBinder -> [Ast.AstAlt]
  -> Lower (CilType, [CilInstr])
lowerPrimCase scrut binder alts = do
  env <- askEnv
  (sty0, scode0) <- localEnv (\e -> e { leTail = False }) (lowerExpr scrut)
  let (litAlts, defAlts) = partitionAlts alts
  when (length defAlts > 1) (throwL ("duplicate default alternative in "
    ++ leSelfKey env ++ " case " ++ Ast.identName (Ast.binderIdent binder)
    ++ " alts=" ++ show (map altConName alts)))
  let (sty1, scode1) = if sty0 == TVoid then (TObject, scode0 ++ [ILdNull]) else (sty0, scode0)
  (sty, scode) <- case (not (null litAlts), sty1) of
    (True, TObject) -> case coerceTo TInt64 (sty1, scode1) of
      Right c -> return (TInt64, c)
      Left _ -> throwL "case scrutinee must have an integer tag"
    (True, TClass _) -> case coerceTo TInt64 (sty1, scode1) of
      Right c -> return (TInt64, c)
      Left _ -> throwL "case scrutinee must have an integer tag"
    _ -> return (sty1, scode1)
  slot <- freshSlot sty
  wantBinderTy <- either (const (return sty)) return (binderType binder)
  if wantBinderTy /= sty && wantBinderTy /= TVoid
    then case coerceTo wantBinderTy (sty, [ILdLoc slot]) of
      Right bc -> do
        bSlot <- freshSlot wantBinderTy
        bindVar (identKey (Ast.binderIdent binder)) (bSlot, wantBinderTy)
        primBody slot sty (scode ++ [IStLoc slot] ++ bc ++ [IStLoc bSlot]) litAlts defAlts
      Left _ -> do
        bindVar (identKey (Ast.binderIdent binder)) (slot, sty)
        primBody slot sty (scode ++ [IStLoc slot]) litAlts defAlts
    else do
      bindVar (identKey (Ast.binderIdent binder)) (slot, sty)
      primBody slot sty (scode ++ [IStLoc slot]) litAlts defAlts
  where
    primBody slot sty storePrefix litAlts defAlts = do
      let bound = storePrefix ++ [ILdLoc slot]
      let isInt = sty == TInt32 || sty == TInt64
          objBind = not isInt
      when (objBind && (not (null litAlts) || length defAlts /= 1))
        (throwL "case scrutinee must have an integer tag")
      litArms <- mapM (litArm sty) litAlts
      when (distinctCountB3 [cmpTag cmp | (_, cmp, _) <- litArms]
            /= length litArms)
        (throwL "duplicate literal alternative in case")
      endL <- freshLabel "case$end"
      defL <- freshLabel "case$default"
      defPopL <- freshLabel "case$defpop"
      (defTy0, defCode0) <- case defAlts of
        (d : _) -> lowerAltBody d
        [] -> return (TVoid, [])
      loweredArms <- mapM (\(lbl, cmp, alt) -> do (ty, code) <- lowerAltBody alt; return (lbl, cmp, ty, code)) litArms
      let caseTy =
            let cand = unifyCaseTypes ([defTy0 | not (null defAlts)] ++ [ty | (_, _, ty, _) <- loweredArms])
             in if cand == TVoid && null defAlts && null loweredArms then TObject else cand
      defCode <- case coerceTo caseTy (defTy0, defCode0) of
        Left _ -> throwL ("case arm type mismatch: have " ++ show defTy0 ++ ", want " ++ show caseTy)
        Right c -> return c
      -- See Note [ADT Switch Dispatch]: dense literal tags (a
      -- contiguous range in any arm order, any base) ride one
      -- @ISwitch@ after subtracting the base (which pops the
      -- scrutinee, so arms/default drop their @IPop@); an 'TInt64'
      -- scrutinee first range-guards @[base,base+n)@ so a wrapping
      -- 'conv' can never alias a large tag onto a dense arm.
      let tagged = [(t, lbl) | (lbl, cmp, _, _) <- loweredArms
                    , Just t <- [cmpTag cmp]]
          plan0 = denseSwitch tagged
          primPlan = case plan0 of
            Just plan
              | sty == TInt64
              , spBase plan + toInteger (length (spLabels plan))
                  > toInteger (maxBound :: Int64) -> Nothing
            other -> other
          usePrimSwitch = not objBind && case primPlan of
            Just _ -> True
            Nothing -> False
          (switchBase, switchLabels) = case primPlan of
            Just plan -> (spBase plan, spLabels plan)
            Nothing -> (0, [])
          primSub
            | usePrimSwitch && switchBase /= 0 =
                (if sty == TInt64
                   then [ILdcI8 (fromInteger switchBase)]
                   else [ILdcI4 (fromInteger switchBase)]) ++ [ISub]
            | otherwise = []
          -- Guard branches land on 'defPopL' (which pops the still
          -- stacked scrutinee) so every edge into 'defL' merges at
          -- depth 0, exactly as the switch fallthrough arrives.
          primGuard
            | usePrimSwitch && sty == TInt64 =
                [ IDup, ILdcI8 (fromInteger switchBase), IBlt defPopL
                , IDup, ILdcI8 (fromInteger
                    (switchBase + toInteger (length switchLabels))), IBge defPopL ]
            | otherwise = []
      armCodes <- mapM (\(lbl, _cmp, ty, code) ->
        case coerceTo caseTy (ty, code) of
          Left _ -> throwL ("case arm type mismatch: have " ++ show ty ++ ", want " ++ show caseTy)
          Right c -> return (([ILabel lbl] ++ [IPop | not usePrimSwitch])
            ++ endArm endL c)) loweredArms
      let dispatch
            | objBind = []
            | usePrimSwitch = bound ++ primGuard ++ primSub
                ++ [ISwitch switchLabels, IBr defL]
            | otherwise = bound
                ++ concatMap (\(lbl, cmp, _, _) -> [IDup] ++ cmp ++ [IBeq lbl]) loweredArms
                ++ [IBr defL]
          suffix
            | objBind = defCode
            | otherwise = dispatch ++ concat armCodes
                ++ [ILabel defPopL | usePrimSwitch && sty == TInt64]
                ++ [IPop | usePrimSwitch && sty == TInt64]
                ++ ([ILabel defL] ++ [IPop | not usePrimSwitch])
                ++ endArm endL defCode
                ++ [ILabel endL, INop]
      if objBind
        then return (caseTy, storePrefix ++ suffix)
        else return (caseTy, suffix)

-- | Lower an algebraic case: switch on the 'ConData' tag and project
-- each arm's payload lanes into its binders. Missing defaults fall
-- back to the type-default null (see 'lowerCase'). Tuple arms are
-- structural (the nested carrier stores no tag): a lone tuple arm
-- group takes the value directly; mixing tuple arms with tagged arms
-- is refused. An integer scrutinee dispatches on the value itself
-- (the @dataToTag#@-inlined shape); projecting binders out of an
-- integer is refused.
lowerDataCase :: Ast.AstExpr -> Ast.AstBinder -> Ast.AstIdent
  -> [Ast.AstAlt] -> Lower (CilType, [CilInstr])
lowerDataCase scrut binder _tycon alts = do
  env <- askEnv
  (sty, scode) <- localEnv (\e -> e { leTail = False }) (lowerExpr scrut)
  -- An erased-state scrutinee (a stateful primop returning 'TVoid',
  -- cased on the 0-lane unboxed unit @(# #)@): the effect code runs
  -- for its effects and the lone 0-binder arm continues. The state
  -- binder carries no runtime content, so it is bound to null.
  case sty of
    TVoid -> dataVoid scode
    _ -> dataNonVoid env sty scode
  where
    -- | A void scrutinee pairs no lanes: accept the single 0-binder
    -- arm (a default or the @(# #)@ unit constructor) and continue.
    dataVoid :: [CilInstr] -> Lower (CilType, [CilInstr])
    dataVoid scode = do
      (arm, binders) <- case alts of
        [single@(Ast.AstAlt Ast.DefaultAlt bs _)] -> return (single, bs)
        [single@(Ast.AstAlt (Ast.DataAlt con) bs _)] -> do
          env <- askEnv
          case Map.lookup (conKey con) (leCons env) of
            Just (ConTuple _ _) -> return (single, bs)
            Nothing | isWiredUnboxedTuple con -> return (single, bs)
            _ -> return (single, bs)
        (single@(Ast.AstAlt _ bs _) : _) -> return (single, bs)
        [] -> throwL "unsupported case scrutinee"
      slot <- freshSlot TObject
      bindVar (identKey (Ast.binderIdent binder)) (slot, TObject)
      bindPrefixes <- fmap concat $ mapM (\b -> do
        want <- either throwL return (binderType b)
        let bSlotTy = if want == TVoid then TObject else want
        bSlot <- freshSlot bSlotTy
        bindVar (identKey (Ast.binderIdent b)) (bSlot, bSlotTy)
        return (defaultFor bSlotTy ++ [IStLoc bSlot])) binders
      (defTy, defCode) <- lowerAltBody arm
      return (defTy, scode ++ [ILdNull, IStLoc slot] ++ bindPrefixes ++ defCode)
    dataNonVoid env sty scode = do
      intScrut <- case sty of
        TObject -> return False
        TClass _ -> return False
        TValueType ref
          | Just _ <- vtDescOfType (TValueType ref) -> return False
        TInt32 -> return True
        TInt64 -> return True
        _ -> throwL "case scrutinee must be an object"
      -- A value-tuple struct scrutinee keeps its own type in the slot
      -- (see Note [Value-tuple structs]); every other object
      -- scrutinee rides the 'TObject' slot exactly as before.
      let slotTy = if intScrut then sty else case vtDescOfType sty of
            Just _ -> sty
            Nothing -> TObject
      slot <- freshSlot slotTy
      bindVar (identKey (Ast.binderIdent binder)) (slot, slotTy)
      objCode <- case coerceTo slotTy (sty, scode) of
        Left err -> throwL err
        Right c -> return c
      let (dataAlts, defAlts) = partitionData alts
      when (length defAlts > 1) (throwL "duplicate default alternative")
      dataArms <- mapM (dataArm env) dataAlts
      let (tupArms, tagArms) =
            partition (\(_, tag, _, _) -> tag == -1) dataArms
      when (not (null tupArms) && not (null tagArms))
        (throwL "mixed tuple and tagged data alternatives")
      -- A value-tuple struct carries exactly two lanes and no tag: a
      -- tagged arm or a non-pair tuple arm over it refuses closed
      -- instead of misprojecting (see Note [Value-tuple structs]).
      when (isVtStruct sty && not (null tagArms))
        (throwL "unsupported unboxed data alternative")
      when (isVtStruct sty
        && any ((/= 2) . length . projBinders) tupArms)
        (throwL "unsupported unboxed data alternative")
      when (distinctCountB3 (map (length . projOf) tupArms) > 1)
        (throwL "multiple tuple arities need arity dispatch")
      when (intScrut && not (null tupArms))
        (throwL "tuple alternative over integer scrutinee")
      when (distinctCountB3 (map (\(_, tag, _, _) -> tag) tagArms)
            /= length tagArms)
        (throwL "duplicate constructor tag in case")
      mapM_ (checkIntArm intScrut) tagArms
      endL <- freshLabel "data$end"
      defL <- freshLabel "data$default"
      defPopL <- freshLabel "data$defpop"
      (defTy0, defCode0) <- case defAlts of
        (d : _) -> lowerAltBody d
        [] -> return (TVoid, [])
      rawArms <- mapM (lowerDataArmRaw slot (vtDescOfType slotTy)) dataArms
      let caseTy =
            let cand = unifyCaseTypes ([defTy0 | not (null defAlts)] ++ [ty | (_, _, ty, _) <- rawArms])
             in if cand == TVoid && null defAlts && null rawArms then TObject else cand
      defCode <- case coerceTo caseTy (defTy0, defCode0) of
        Left _ -> throwL ("case arm type mismatch: have " ++ show defTy0 ++ ", want " ++ show caseTy)
        Right c -> return c
      armCodes <- mapM (\(lbl, prefixes, ty, code) ->
        case coerceTo caseTy (ty, code) of
          Left _ -> throwL ("case arm type mismatch: have " ++ show ty ++ ", want " ++ show caseTy)
          Right c -> return ([ILabel lbl] ++ prefixes ++ endArm endL c)) rawArms
      let tagOf = if intScrut then [ILdLoc slot]
                  else [ILdLoc slot, ILdFld conDataTagSite]
          dispatch
            | not (null tupArms) = objCode ++ [IStLoc slot]
                ++ [IBr (case tupArms of
                    (firstArm : _) -> armLabel firstArm
                    [] -> defL)]
            -- Structured ADT branching (see Note [ADT Switch
            -- Dispatch]): dense tags (a contiguous range in any arm
            -- order, any base) ride one @switch@ after subtracting
            -- the base instead of a @beq@ chain; sparse tags keep
            -- the per-tag compare chain.
            | useSwitch = objCode ++ [IStLoc slot] ++ tagOf ++ intGuard
                ++ swSub ++ [ISwitch swLabels, IBr defL]
            | otherwise = objCode ++ [IStLoc slot]
                ++ concatMap (\(lbl, tag, _, _) ->
                    tagOf ++ [ILdcI4 (fromInteger tag), IBeq lbl]) dataArms
                ++ [IBr defL]
          plan0 = denseSwitch [(tag, lbl) | (lbl, tag, _, _) <- tagArms]
          plan = case plan0 of
            Just p
              | intScrut && slotTy == TInt64
              , spBase p + toInteger (length (spLabels p))
                  > toInteger (maxBound :: Int64) -> Nothing
            other -> other
          useSwitch = case plan of
            Just _ -> True
            Nothing -> False
          (swBase, swLabels) = case plan of
            Just p -> (spBase p, spLabels p)
            Nothing -> (0, [])
          swSub
            | useSwitch && swBase /= 0 =
                (if intScrut && slotTy == TInt64
                   then [ILdcI8 (fromInteger swBase)]
                   else [ILdcI4 (fromInteger swBase)]) ++ [ISub]
            | otherwise = []
          -- An 'TInt64' integer scrutinee range-guards
          -- @[base,base+n)@ before the switch (see 'lowerPrimCase');
          -- object tags are 'TInt32' fields and need no guard.
          intGuard
            | useSwitch && intScrut && slotTy == TInt64 =
                [ IDup, ILdcI8 (fromInteger swBase), IBlt defPopL
                , IDup, ILdcI8 (fromInteger
                    (swBase + toInteger (length swLabels))), IBge defPopL ]
            | otherwise = []
      return (caseTy, dispatch ++ concat armCodes
        ++ [ILabel defPopL | useSwitch && intScrut && slotTy == TInt64]
        ++ [IPop | useSwitch && intScrut && slotTy == TInt64]
        ++ [ILabel defL] ++ endArm endL defCode
        ++ [ILabel endL, INop])
      where
        armLabel (lbl, _, _, _) = lbl
        projOf (_, _, projs, _) = projs
        projBinders (_, _, projs, _) = map snd projs
        checkIntArm isInt (_, _, projs, _) =
          when (isInt && not (null projs))
            (throwL "cannot project binders out of an integer scrutinee")

-- | Split alternatives into @(data arms, default arms)@: literal arms
-- in an algebraic case are refused at arm resolution.
partitionData :: [Ast.AstAlt] -> ([Ast.AstAlt], [Ast.AstAlt])
partitionData = foldr step ([], [])
  where
    step :: Ast.AstAlt -> ([Ast.AstAlt], [Ast.AstAlt]) -> ([Ast.AstAlt], [Ast.AstAlt])
    step alt@(Ast.AstAlt con _ _) (datas, defs) = case con of
      Ast.DefaultAlt -> (datas, alt : defs)
      Ast.DataAlt _ -> (alt : datas, defs)
      Ast.LitAlt _ -> (alt : datas, defs)

-- | Projection source for one case binder: a direct 'ConData'
-- lane, a boxed spill slot in @ConData.rest@, or a positional lane of
-- a right-nested @ValueTuple2@ (tuple arms).
data ProjSrc
  = ProjDirect FieldRefSite
  | ProjSpill Int
  | ProjTup Int
  deriving (Eq, Show)

-- | Resolve one data arm: branch label, constructor tag, per-binder
-- projections, and the alternative body. Spill lanes project out of
-- @ConData.rest@; unboxed sums match by tag with object payloads;
-- unboxed tuples are structural (no tag is stored in the nested
-- carrier), so tuple arms carry tag @-1@ and bypass tag dispatch.
dataArm :: LEnv -> Ast.AstAlt
  -> Lower (Label, Integer, [(ProjSrc, Ast.AstBinder)], Ast.AstAlt)
dataArm env alt@(Ast.AstAlt con binders _) = case con of
  Ast.DataAlt conIdent -> do
    let key = conKey conIdent
    shape <- case Map.lookup key (leCons env) of
      Nothing
        | isWiredUnboxedTuple conIdent -> return (ConTuple 1 (length binders))
        | otherwise -> throwL ("unknown constructor: " ++ key)
      Just s -> return s
    case shape of
      ConTuple _ n
        | length binders == n -> do
            lbl <- freshLabel "data$arm"
            return (lbl, -1, zip (map ProjTup [1 .. n]) binders, alt)
        | otherwise ->
            throwL ("constructor field count mismatch: " ++ key)
      ConSum tag n
        | length binders /= n ->
            throwL ("constructor field count mismatch: " ++ key)
        | not (tag >= toInteger (minBound :: Int32)
            && tag <= toInteger (maxBound :: Int32)) ->
            throwL ("unsupported constructor payload shape: " ++ key)
        | otherwise -> do
            lbl <- freshLabel "data$arm"
            let sites = map ProjDirect (take n conDataRLanes)
                  ++ map ProjSpill (take (max 0 (n - 8)) [0 ..])
            return (lbl, tag, zip sites binders, alt)
      ConFields tag reps
        | length binders /= length reps ->
            throwL ("constructor field count mismatch: " ++ key)
        | not (tag >= toInteger (minBound :: Int32)
            && tag <= toInteger (maxBound :: Int32)) ->
            throwL ("unsupported constructor payload shape: " ++ key)
        | otherwise -> do
            lanes <- case assignConLanes key reps of
              Left err -> throwL err
              Right ls -> return ls
            -- Total (See Note [Total List Indexing]): out-of-range
            -- lanes refuse closed instead of crashing on '(!!)'.
            sites <- mapM laneSite lanes
            lbl <- freshLabel "data$arm"
            return (lbl, tag, zip sites binders, alt)
  Ast.LitAlt _ -> throwL "unsupported case scrutinee"
  Ast.DefaultAlt -> throwL "unsupported case scrutinee"
  where
    laneSite :: ConLane -> Lower ProjSrc
    laneSite (LaneX i) = case indexList conDataXLanes i of
      Just s -> return (ProjDirect s)
      Nothing -> throwL ("constructor lane out of range: x" ++ show i)
    laneSite LaneD = return (ProjDirect conDataDLane)
    laneSite (LaneR i) = case indexList conDataRLanes i of
      Just s -> return (ProjDirect s)
      Nothing -> throwL ("constructor lane out of range: r" ++ show i)
    laneSite (LaneS k) = return (ProjSpill k)

-- | Lower one data arm's projections plus body before case-result unification.
lowerDataArmRaw :: Word32 -> Maybe VtDesc
  -> (Label, Integer, [(ProjSrc, Ast.AstBinder)], Ast.AstAlt)
  -> Lower (Label, [CilInstr], CilType, [CilInstr])
lowerDataArmRaw slot structDesc (lbl, _tag, projs, alt) = do
  prefixes <- case (structDesc, projs) of
    (Just desc, (ProjTup _, _) : _) -> do
      let binders = map snd projs
      tupleProjStruct slot desc binders
    _ -> case projs of
      (ProjTup _ , _) : _ -> do
        let binders = map snd projs
        tupleProj slot binders
      _ -> concat <$> mapM project projs
  (ty, code) <- case alt of
    Ast.AstAlt _ _ body -> lowerExpr body
  return (lbl, prefixes, ty, code)
  where
    -- | Positional projection of both lanes out of a value-tuple
    -- struct: the struct carries exactly two lanes (see Note
    -- [Value-tuple structs]).
    tupleProjStruct :: Word32 -> VtDesc -> [Ast.AstBinder] -> Lower [CilInstr]
    tupleProjStruct node desc binders = case binders of
      [b1, b2] -> do
        first <- projectStructTup node (vtItem1 desc) (vtLane1 desc) b1
        second <- projectStructTup node (vtItem2 desc) (vtLane2 desc) b2
        return (first ++ second)
      _ -> throwL "unsupported unboxed data alternative"
    projectStructTup :: Word32 -> FieldRefSite -> VtLane -> Ast.AstBinder
      -> Lower [CilInstr]
    projectStructTup node site lane binder = do
      want <- case binderType binder of
        Left err -> throwL err
        Right ty -> return ty
      got <- case vtNarrow lane want of
        Nothing -> throwL ("case binder type mismatch: "
          ++ Ast.identName (Ast.binderIdent binder))
        Just ins -> return ins
      local <- freshSlot want
      bindVar (identKey (Ast.binderIdent binder)) (local, want)
      return ([ILdLoc node, ILdFld site] ++ got ++ [IStLoc local])
    -- | Positional projection shared with 'lowerMultiCase'.
    tupleProj :: Word32 -> [Ast.AstBinder] -> Lower [CilInstr]
    tupleProj node binders = case binders of
      [] -> return []
      [b] -> projectTup node valueTuple2Item1 b
      (b1 : rest) -> do
        first <- projectTup node valueTuple2Item1 b1
        deeper <- walkTup node rest
        return (first ++ deeper)
    walkTup :: Word32 -> [Ast.AstBinder] -> Lower [CilInstr]
    walkTup _ [] = return []
    walkTup node [b] = projectTup node valueTuple2Item2 b
    walkTup node (b : rest) = do
      next <- freshSlot TObject
      here <- projectTup next valueTuple2Item1 b
      deeper <- walkTup next rest
      return ([ILdLoc node, ILdFld valueTuple2Item2, IStLoc next]
        ++ here ++ deeper)
    projectTup :: Word32 -> FieldRefSite -> Ast.AstBinder
      -> Lower [CilInstr]
    projectTup node site binder = do
      want <- case binderType binder of
        Left err -> throwL err
        Right ty -> return ty
      got <- case unboxTo want [] of
        Left _ -> throwL ("case binder type mismatch: "
          ++ Ast.identName (Ast.binderIdent binder))
        Right ins -> return ins
      local <- freshSlot want
      bindVar (identKey (Ast.binderIdent binder)) (local, want)
      return ([ILdLoc node, ILdFld site] ++ got ++ [IStLoc local])
    project :: (ProjSrc, Ast.AstBinder) -> Lower [CilInstr]
    project (ProjTup _, _) =
      throwL "internal: tuple projection escaped its arm"
    project (site, binder) = do
      want <- case binderType binder of
        Left err -> throwL err
        Right ty -> return ty
      (have, load) <- case site of
        ProjDirect fr -> return (frFieldType fr, [ILdLoc slot, ILdFld fr])
        ProjSpill k -> return (TObject,
          [ILdLoc slot, ILdFld conDataRestSite
          , ILdcI4 (fromIntegral k :: Int32), ILdElem ElemRef])
      got <- case coerceLane want have of
        Left err -> throwL err
        Right c -> return c
      local <- freshSlot want
      bindVar (identKey (Ast.binderIdent binder)) (local, want)
      return (load ++ got ++ [IStLoc local])
    -- | The lane value rides the field type; coerce to the binder.
    -- Spill lanes ('TObject', canonically boxed) unbox through
    -- 'unboxTo'; direct lanes keep their exact legacy paths.
    coerceLane :: CilType -> CilType -> Either String [CilInstr]
    coerceLane TInt64 TInt64 = Right []
    coerceLane TInt32 TInt64 = Right [IConv ConvI4]
    coerceLane TFloat64 TFloat64 = Right []
    coerceLane TObject TObject = Right []
    coerceLane want TObject = unboxTo want []
    coerceLane want have
      | want == have = Right []
      | otherwise = Left ("case binder type mismatch: lane holds "
          ++ show have ++ ", binder wants " ++ show want)

-- | Name an alternative constructor for diagnostics.
altConName :: Ast.AstAlt -> String
altConName (Ast.AstAlt con _ _) = case con of
  Ast.DefaultAlt -> "default"
  Ast.LitAlt _ -> "lit"
  Ast.DataAlt c -> "data:" ++ Ast.identName c

-- | Split alternatives into @(literal arms, default arms)@ for
-- primitive cases.
partitionAlts :: [Ast.AstAlt] -> ([Ast.AstAlt], [Ast.AstAlt])
partitionAlts = foldr step ([], [])
  where
    step :: Ast.AstAlt -> ([Ast.AstAlt], [Ast.AstAlt]) -> ([Ast.AstAlt], [Ast.AstAlt])
    step alt@(Ast.AstAlt con _ _) (lits, defs) = case con of
      Ast.DefaultAlt -> (lits, alt : defs)
      _ -> (alt : lits, defs)

-- | Extract the integer tag of a literal arm, emitting the width
-- the scrutinee needs. Word64-range literals wrap to two's
-- complement (the comparison is bitwise, so dispatch stays exact).
litArm :: CilType -> Ast.AstAlt -> Lower (Label, [CilInstr], Ast.AstAlt)
litArm sty alt@(Ast.AstAlt con _ _) = case con of
  Ast.LitAlt (Ast.NumberLiteral _ val) -> intTag val
  Ast.LitAlt (Ast.CharLiteral val) -> intTag val
  Ast.LitAlt _ -> throwL "unsupported case literal"
  Ast.DataAlt _ -> throwL "unsupported case scrutinee"
  Ast.DefaultAlt -> throwL "unsupported case scrutinee"
  where
    intTag :: String -> Lower (Label, [CilInstr], Ast.AstAlt)
    intTag val = case parseTag val of
      Just n -> do
        lbl <- freshLabel "case$arm"
        case sty of
          TInt32
            | n >= toInteger (minBound :: Int32)
            , n <= toInteger (maxBound :: Int32) ->
                return (lbl, [ILdcI4 (fromInteger n)], alt)
            | otherwise -> throwL ("case literal out of range: " ++ val)
          TInt64 -> return (lbl, [ILdcI8 (fromInteger n)], alt)
          _ -> throwL "case scrutinee must have an integer tag"
      Nothing -> throwL ("case literal out of range: " ++ val)
    -- | Parse a decimal literal, wrapping unsigned 64-bit values to
    -- two's complement.
    parseTag :: String -> Maybe Integer
    parseTag val = case parseDec val of
      Just n -> Just n
      Nothing -> case reads val of
        [(v, "")] | v >= 0 && v < 2 ^ (64 :: Int) ->
          Just (if v > toInteger (maxBound :: Int64) then v - 2 ^ (64 :: Int) else v)
        _ -> Nothing

-- | Integer value of a literal-arm compare constant, if any.
cmpTag :: [CilInstr] -> Maybe Integer
cmpTag [ILdcI4 n] = Just (toInteger n)
cmpTag [ILdcI8 n] = Just (toInteger n)
cmpTag _ = Nothing

-- | Lower one arm body.
lowerAltBody :: Ast.AstAlt -> Lower (CilType, [CilInstr])
lowerAltBody (Ast.AstAlt _ _ body) = lowerExpr body

-- Note [Multi-Alt Unboxed Sums]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A @MultiAlt@ case with two or more data arms is an unboxed sum
-- @(# a | b | c #)@: every alternative binds that constructor's lanes
-- and the scrutinee is the tagged 'ConData' cell 'lowerConShape'
-- builds for 'ConSum'. 'multiSumLower' resolves each arm through
-- 'dataArm' (tag plus 'ConData' lane projections, exactly as
-- 'lowerDataCase') and dispatches on the tag field; the strict
-- single-arm tuple rule (see Note [Wired Solo Multi-Case]) is
-- unchanged for every other shape, and mixed tuple/sum/field arms
-- keep refusing as @unsupported multi case@.
--
-- | Lower an unboxed-tuple case: project the 'ValueTuple2' lanes
-- positionally into the arm binders. Missing defaults fall back to
-- the type-default null (see 'lowerCase'). Real GHC names the single
-- arm's unboxed constructor ('(#,#)', 'MkSolo#', '(##)'); that arm is
-- accepted when the constructor table confirms the shape.
lowerMultiCase :: Ast.AstExpr -> Ast.AstBinder -> [Ast.AstAlt]
  -> Lower (CilType, [CilInstr])
lowerMultiCase scrut binder alts = do
  (sty, scode) <- localEnv (\e -> e { leTail = False }) (lowerExpr scrut)
  case sty of
    TObject -> multiObject sty scode
    TClass _ -> multiObject sty scode
    TValueType ref
      | Just _ <- vtDescOfType (TValueType ref) -> multiObject sty scode
    TInt32 -> multiScalar sty scode
    TInt64 -> multiScalar sty scode
    TFloat64 -> multiScalar sty scode
    -- An erased-state scrutinee (a stateful primop returning 'TVoid',
    -- cased on the 0-lane unboxed unit @(# #)@): the effect code runs
    -- for its effects and the lone 0-binder arm continues. The state
    -- binder carries no runtime content, so it is bound to null.
    TVoid -> multiVoid scode
    _ -> throwL "case scrutinee must be an object"
  where
    -- | A void scrutinee pairs no lanes: bind any arm binders to their
    -- typed defaults and continue.
    multiVoid :: [CilInstr] -> Lower (CilType, [CilInstr])
    multiVoid scode = do
      (arm, binders) <- case alts of
        [single@(Ast.AstAlt Ast.DefaultAlt bs _)] -> return (single, bs)
        [single@(Ast.AstAlt (Ast.DataAlt con) bs _)] -> do
          env <- askEnv
          case Map.lookup (conKey con) (leCons env) of
            Just (ConTuple _ _) -> return (single, bs)
            _
              | Just n <- wiredTupleArity con
              , length bs == n -> return (single, bs)
            _ -> throwL "unsupported multi case"
        _ -> throwL "unsupported multi case"
      slot <- freshSlot TObject
      bindVar (identKey (Ast.binderIdent binder)) (slot, TObject)
      bindPrefixes <- fmap concat $ mapM (\b -> do
        want <- either throwL return (binderType b)
        let bSlotTy = if want == TVoid then TObject else want
        bSlot <- freshSlot bSlotTy
        bindVar (identKey (Ast.binderIdent b)) (bSlot, bSlotTy)
        return (defaultFor bSlotTy ++ [IStLoc bSlot])) binders
      (defTy, defCode) <- lowerAltBody arm
      return (defTy, scode ++ [ILdNull, IStLoc slot] ++ bindPrefixes ++ defCode)
    -- | An object scrutinee rides the 'ValueTuple2' carrier: project
    -- its lanes positionally into the arm binders. When the scrutinee
    -- evaluates to an unwrapped 'HsExn' carrier, short-circuit past
    -- the continuation so raised/surfaced exceptions unwind cleanly.
    multiObject :: CilType -> [CilInstr] -> Lower (CilType, [CilInstr])
    multiObject sty scode = do
      -- A value-tuple struct scrutinee stays in its own type: no box,
      -- no heap traffic on the hot path (see Note [Value-tuple
      -- structs]).
      let structDesc = vtDescOfType sty
          slotTy = case structDesc of
            Just _ -> sty
            Nothing -> TObject
      slot <- freshSlot slotTy
      bindVar (identKey (Ast.binderIdent binder)) (slot, slotTy)
      objCode <- case structDesc of
        Just _ -> return scode
        Nothing -> case coerceTo TObject (sty, scode) of
          Left err -> throwL err
          Right c -> return c
      -- Multi-alternative unboxed sums (@(# a | b | c #)@, see Note
      -- [Multi-Alt Unboxed Sums]): two or more 'ConSum' arms dispatch
      -- on the 'ConData' tag; every other shape keeps the strict
      -- single-arm rule below.
      env <- askEnv
      case (multiSumArms env alts, structDesc) of
        (Just _, Nothing) -> multiSumLower slot objCode
        _ -> multiObjectSingle slot structDesc objCode
    multiObjectSingle :: Word32 -> Maybe VtDesc -> [CilInstr]
      -> Lower (CilType, [CilInstr])
    multiObjectSingle slot structDesc objCode = do
      arm <- case alts of
        [single@(Ast.AstAlt Ast.DefaultAlt binders _)] ->
          return (single, binders)
        [single@(Ast.AstAlt (Ast.DataAlt con) binders _)] ->
          acceptUnboxed single con binders
        -- See Note [Canonical Parameter Reading]: GHC pairs an
        -- exhaustive single-constructor unboxed arm with a dead
        -- default (defensive exhaustiveness). The unboxed carrier
        -- has exactly one constructor, so the default never fires
        -- and the unboxed arm lowers alone. Table-backed data
        -- constructors keep the strict single-arm rule.
        [first@(Ast.AstAlt (Ast.DataAlt con) binders _),
         Ast.AstAlt Ast.DefaultAlt _ _] ->
          acceptUnboxed first con binders
        [Ast.AstAlt Ast.DefaultAlt _ _,
         second@(Ast.AstAlt (Ast.DataAlt con) binders _)] ->
          acceptUnboxed second con binders
        [_] -> throwL "unsupported multi case"
        _ -> throwL "unsupported multi case"
      let arity = length (snd arm)
      when (arity > 16)
        (throwL ("unsupported multi arity: " ++ show arity))
      notExnL <- freshLabel "multi$ok"
      endL <- freshLabel "multi$end"
      prefixes <- case structDesc of
        Just desc -> multiProjectStruct slot desc (snd arm)
        Nothing -> multiProjectNested slot (snd arm)
      (defTy0, defCode0) <- lowerAltBody (fst arm)
      let retTy = case defTy0 of
            TClass _ -> TObject
            _ -> defTy0
      defCode <- either throwL return (coerceTo retTy (defTy0, defCode0))
      -- The 'HsExn' short-circuit only applies to reference
      -- carriers: a value-tuple struct scrutinee is never an
      -- 'HsExn' carrier, and loading it as an object argument to
      -- 'hsExnIsExn' is unverifiable IL the JIT rejects
      -- (@InvalidProgramException@) even though the pure-Haskell
      -- verifier accepts the shape.
      let exnGuard =
            case structDesc of
              Just _ -> []
              Nothing
                | retTy == TObject ->
                    [ ILdLoc slot, ICall hsExnIsExn, IBrFalse notExnL
                    , ILdLoc slot, IBr endL
                    , ILabel notExnL
                    ]
              Nothing -> []
      return (retTy, objCode ++ [IStLoc slot]
        ++ exnGuard ++ prefixes ++ endArm endL defCode
        ++ [ILabel endL, INop])
      where
        -- | Accept one unboxed arm exactly as the strict single-arm
        -- rule did (see Note [Canonical Parameter Reading]): a
        -- linked tuple of matching arity, or a wired unboxed tuple
        -- absent from the table. Anything else refuses as before.
        acceptUnboxed single con binders = do
          env <- askEnv
          case Map.lookup (conKey con) (leCons env) of
            Just (ConTuple _ n)
              | length binders == n -> return (single, binders)
            _
              | Just n <- wiredTupleArity con
              , length binders == n -> return (single, binders)
            _ -> throwL "unsupported multi case"
    -- | The data arms of a multi-alternative unboxed-sum case:
    -- 'Just' exactly when there are at least two data arms (plus at
    -- most one default) and every data constructor resolves to a
    -- 'ConSum' shape. Any tuple, field, literal, or unknown arm
    -- keeps the strict single-arm refusal.
    multiSumArms :: LEnv -> [Ast.AstAlt] -> Maybe [Ast.AstAlt]
    multiSumArms env as =
      let (datas, defs) = partitionData as
       in if length datas >= 2 && length defs <= 1 && all isSum datas
            then Just datas
            else Nothing
      where
        isSum :: Ast.AstAlt -> Bool
        isSum (Ast.AstAlt (Ast.DataAlt con) _ _) =
          case Map.lookup (conKey con) (leCons env) of
            Just (ConSum _ _) -> True
            _ -> False
        isSum _ = False
    -- | Lower a multi-alternative unboxed-sum case (see Note
    -- [Multi-Alt Unboxed Sums]): resolve each arm through 'dataArm'
    -- (tag plus 'ConData' lane projections), dispatch on the tag
    -- field with a dense-switch table when the tags are contiguous
    -- (see Note [ADT Switch Dispatch]) and a compare chain
    -- otherwise, and unify arm types exactly as 'lowerDataCase'.
    multiSumLower :: Word32 -> [CilInstr] -> Lower (CilType, [CilInstr])
    multiSumLower slot objCode = do
      env <- askEnv
      let (dataAlts, defAlts) = partitionData alts
      when (length defAlts > 1) (throwL "duplicate default alternative")
      dataArms <- mapM (dataArm env) dataAlts
      when (distinctCountB3 (map (\(_, tag, _, _) -> tag) dataArms)
            /= length dataArms)
        (throwL "duplicate constructor tag in case")
      endL <- freshLabel "multi$sum$end"
      defL <- freshLabel "multi$sum$default"
      (defTy0, defCode0) <- case defAlts of
        (d : _) -> lowerAltBody d
        [] -> return (TVoid, [])
      rawArms <- mapM (lowerDataArmRaw slot Nothing) dataArms
      let caseTy =
            let cand = unifyCaseTypes ([defTy0 | not (null defAlts)] ++ [ty | (_, _, ty, _) <- rawArms])
             in if cand == TVoid && null defAlts && null rawArms then TObject else cand
      defCode <- case coerceTo caseTy (defTy0, defCode0) of
        Left _ -> throwL ("case arm type mismatch: have " ++ show defTy0 ++ ", want " ++ show caseTy)
        Right c -> return c
      armCodes <- mapM (\(lbl, prefixes, ty, code) ->
        case coerceTo caseTy (ty, code) of
          Left _ -> throwL ("case arm type mismatch: have " ++ show ty ++ ", want " ++ show caseTy)
          Right c -> return ([ILabel lbl] ++ prefixes ++ endArm endL c)) rawArms
      let tagOf = [ILdLoc slot, ILdFld conDataTagSite]
          plan = denseSwitch [(tag, lbl) | (lbl, tag, _, _) <- dataArms]
          (swBase, swLabels) = case plan of
            Just p -> (spBase p, spLabels p)
            Nothing -> (0, [])
          useSw = case plan of
            Just _ -> True
            Nothing -> False
          swSub
            | useSw && swBase /= 0 = [ILdcI4 (fromInteger swBase), ISub]
            | otherwise = []
          dispatch
            | useSw = objCode ++ [IStLoc slot] ++ tagOf ++ swSub
                ++ [ISwitch swLabels, IBr defL]
            | otherwise = objCode ++ [IStLoc slot]
                ++ concatMap (\(lbl, tag, _, _) ->
                    tagOf ++ [ILdcI4 (fromInteger tag), IBeq lbl]) dataArms
                ++ [IBr defL]
      return (caseTy, dispatch ++ concat armCodes
        ++ [ILabel defL] ++ endArm endL defCode
        ++ [ILabel endL, INop])
    -- | A scalar scrutinee in a multi case is the unboxed solo value
    -- itself: foreign-call and state-hack results ride bare lanes,
    -- not the 'ValueTuple2' carrier, so a single arm just binds it.
    multiScalar :: CilType -> [CilInstr] -> Lower (CilType, [CilInstr])
    multiScalar sty scode = do
      slot <- freshSlot sty
      bindVar (identKey (Ast.binderIdent binder)) (slot, sty)
      let bound = scode ++ [IStLoc slot]
      case alts of
        [Ast.AstAlt Ast.DefaultAlt [] body] -> do
          (ty, code) <- lowerExpr body
          return (ty, bound ++ code)
        [Ast.AstAlt (Ast.DataAlt _) [] body] -> do
          (ty, code) <- lowerExpr body
          return (ty, bound ++ code)
        [Ast.AstAlt _ (b : bs) body] -> do
          want <- case binderType b of
            Left err -> throwL err
            Right t -> return t
          c <- case coerceTo want (sty, [ILdLoc slot]) of
            Left _ -> throwL ("case binder type mismatch: "
              ++ Ast.identName (Ast.binderIdent b))
            Right ins -> return ins
          local <- freshSlot want
          bindVar (identKey (Ast.binderIdent b)) (local, want)
          restBinds <- fmap concat $ mapM (\bi -> do
            wi <- either throwL return (binderType bi)
            let wSlotTy = if wi == TVoid then TObject else wi
            ls <- freshSlot wSlotTy
            bindVar (identKey (Ast.binderIdent bi)) (ls, wSlotTy)
            return (defaultFor wSlotTy ++ [IStLoc ls])) bs
          (ty, code) <- lowerExpr body
          return (ty, bound ++ c ++ [IStLoc local] ++ restBinds ++ code)
        _ -> throwL "unsupported multi case"

-- | Project positional lanes out of the right-nested @ValueTuple2@
-- carrier, mirroring 'lowerConShape' construction. Lane 1 rides
-- @item1@ of the root; each further lane descends one @item2@ node,
-- taking @item1@, except the last lane, which @is@ the final @item2@
-- (the innermost pair stays flat). The current node rides a fresh
-- slot per level. Arity 0–2 keep the exact Day-1\/2A flat shapes.
multiProjectNested :: Word32 -> [Ast.AstBinder] -> Lower [CilInstr]
multiProjectNested slot binders = case binders of
  [] -> return []
  [b] -> projectFrom slot valueTuple2Item1 b
  (b1 : rest) -> do
    first <- projectFrom slot valueTuple2Item1 b1
    deeper <- walkSlot slot rest
    return (first ++ deeper)
  where
    walkSlot :: Word32 -> [Ast.AstBinder] -> Lower [CilInstr]
    walkSlot _ [] = return []
    walkSlot node [b] = projectFrom node valueTuple2Item2 b
    walkSlot node (b : rest) = do
      next <- freshSlot TObject
      here <- projectFrom next valueTuple2Item1 b
      deeper <- walkSlot next rest
      return ([ILdLoc node, ILdFld valueTuple2Item2, IStLoc next]
        ++ here ++ deeper)

-- | Project one carrier lane into an arm binder, unboxing canonically
-- boxed values back to scalar lanes.
projectFrom :: Word32 -> FieldRefSite -> Ast.AstBinder -> Lower [CilInstr]
projectFrom node site laneBinder = do
  let laneName = Ast.identName (Ast.binderIdent laneBinder)
  want <- case binderType laneBinder of
    Left err -> throwL err
    Right ty -> return ty
  got <- case unboxTo want [] of
    Left _ -> throwL ("case binder type mismatch: " ++ laneName)
    Right ins -> return ins
  local <- freshSlot want
  bindVar (identKey (Ast.binderIdent laneBinder)) (local, want)
  return ([ILdLoc node, ILdFld site] ++ got ++ [IStLoc local])

-- | Project lanes out of a value-tuple struct scrutinee: two binders
-- take both lanes positionally; a single binder (the @MkSolo#@ arm
-- 'acceptUnboxed' admitted, see Note [Wired Solo Multi-Case]) takes
-- lane 2, the payload lane of the erased-state carrier (lane 1 is
-- the null state placeholder paired by the @PairIt@ discipline).
-- Any other binder count refuses closed (see Note
-- [Value-tuple structs]).
multiProjectStruct :: Word32 -> VtDesc -> [Ast.AstBinder]
  -> Lower [CilInstr]
multiProjectStruct slot desc binders = case binders of
  [b1, b2] -> do
    first <- projectStructFrom slot (vtItem1 desc) (vtLane1 desc) b1
    second <- projectStructFrom slot (vtItem2 desc) (vtLane2 desc) b2
    return (first ++ second)
  [b] -> projectStructFrom slot (vtItem2 desc) (vtLane2 desc) b
  _ -> throwL "unsupported multi case"

-- | Project one struct lane into an arm binder, narrowing exactly as
-- the boxed carrier would (see 'vtNarrow').
projectStructFrom :: Word32 -> FieldRefSite -> VtLane -> Ast.AstBinder
  -> Lower [CilInstr]
projectStructFrom node site lane laneBinder = do
  let laneName = Ast.identName (Ast.binderIdent laneBinder)
  want <- case binderType laneBinder of
    Left err -> throwL err
    Right ty -> return ty
  got <- case vtNarrow lane want of
    Nothing -> throwL ("case binder type mismatch: " ++ laneName)
    Just ins -> return ins
  local <- freshSlot want
  bindVar (identKey (Ast.binderIdent laneBinder)) (local, want)
  return ([ILdLoc node, ILdFld site] ++ got ++ [IStLoc local])

-- | Lower a polymorphic case: exactly one default arm binds the
-- scrutinee value and continues.
lowerPolyCase :: Ast.AstExpr -> Ast.AstBinder -> [Ast.AstAlt]
  -> Lower (CilType, [CilInstr])
lowerPolyCase scrut binder alts = do
  (sty0, scode0) <- localEnv (\e -> e { leTail = False }) (lowerExpr scrut)
  let (sty, scode) = if sty0 == TVoid then (TObject, scode0 ++ [ILdNull]) else (sty0, scode0)
  slot <- freshSlot sty
  bindVar (identKey (Ast.binderIdent binder)) (slot, sty)
  case alts of
    [] -> return (TVoid, scode ++ [IStLoc slot])
    [Ast.AstAlt Ast.DefaultAlt _ body] -> do
      (ty, code) <- lowerExpr body
      return (ty, scode ++ [IStLoc slot] ++ code)
    _ -> throwL "unsupported poly case"

-- | Lower a (non-)escaping let group sequentially. When @isRec@ holds,
-- pre-allocate slots for constructor and 0-arg closure bindings in this
-- group so self- and mutually-recursive knot-tying groups (@repeat@,
-- @fromRat'@) resolve every group binder without colliding with outer
-- shadowed names, then evaluate each right-hand side into its slot.
lowerLets :: Bool -> [Ast.AstBind] -> Ast.AstExpr -> Lower (CilType, [CilInstr])
lowerLets isRec binds body = do
  prePairs <- if isRec then mapM preAllocLet binds else return []
  let preMap = Map.fromList [p | (Just p, _) <- prePairs]
      preCode = concat [c | (_, c) <- prePairs]
  go preMap preCode binds
  where
    preAllocLet (Ast.AstBind binder rhs) = do
      let key = identKey (Ast.binderIdent binder)
      env <- askEnv
      case rhs of
        Ast.AstConRhs _ con cargs _ ->
          case preConType env con cargs of
            Nothing -> return (Nothing, [])
            Just slotTy -> do
              slot <- freshSlot slotTy
              bindVar key (slot, slotTy)
              return (Just (key, (slot, slotTy)), [ILdNull, IStLoc slot])
        Ast.AstClosure update _ _ [] _ _ _
          | update `elem` ["updatable", "single-entry"] -> do
              slot <- freshSlot TObject
              bindVar key (slot, TObject)
              return (Just (key, (slot, TObject)), [INewObj thunkCtor, IStLoc slot])
          | otherwise -> do
              -- A lifted zero-argument join point is a top-level
              -- method, not a slot value: pre-allocating a null slot
              -- here would shadow the method, so uses would load null
              -- instead of calling it. Non-lifted zero-argument
              -- closures still pre-allocate as before.
              case Map.lookup key (leLocals env) of
                Just _ -> return (Nothing, [])
                Nothing -> do
                  slot <- freshSlot TObject
                  bindVar key (slot, TObject)
                  return (Just (key, (slot, TObject)), [ILdNull, IStLoc slot])
        _ -> return (Nothing, [])
    preConType env con cargs =
      case Map.lookup (conKey con) (leCons env) of
        Just (ConTuple _ _) -> Nothing
        Just _ -> Just (TClass conDataRef)
        Nothing -> case length cargs of
          0 -> Just (TClass conW1Ref)
          1 -> Just (TClass conW1Ref)
          2 -> Just (TClass conR2Ref)
          _ -> Nothing
    go _ acc [] = do
      (bty, bcode) <- lowerExpr body
      return (bty, acc ++ bcode)
    go preMap acc (Ast.AstBind binder rhs : rest) = do
      prefix <- lowerLetRhs preMap binder rhs
      go preMap (acc ++ prefix) rest

-- | Lower one let-bound right-hand side to code that binds the
-- variable and leaves the stack empty for the code that follows.
lowerLetRhs :: Map.Map String (Word32, CilType) -> Ast.AstBinder -> Ast.AstRhs -> Lower [CilInstr]
lowerLetRhs preMap binder rhs = do
  let key = identKey (Ast.binderIdent binder)
  case rhs of
    Ast.AstClosure update _ _ args cbody _ _
      | not (null args) || update == "jumped-to" -> do
          -- Lambda-lifted local: the method is emitted at top level by
          -- the per-binding local context, so the let itself binds no
          -- value. Direct calls bypass the slot; value uses build the
          -- Pap inline through 'varRef'. This covers zero-argument
          -- join points as well as functions: a join must be callable
          -- at its use sites, so it is lifted to a method instead of
          -- falling through to the strict inline-value arms below
          -- (which would execute an effectful or diverging join body
          -- unconditionally at the let site).
          env <- askEnv
          case Map.lookup key (leLocals env) of
            Just _ -> return []
            Nothing -> throwL "unsupported local function"
      | update `elem` ["updatable", "single-entry"] -> do
          -- Single-entry lazy diamond: ONE shared 'Thunk' allocation
          -- (single-entry => evaluated at most once by the RTS CAS
          -- in 'Thunk.Evaluate'), settled value published with the
          -- 'Volatile.Write' release-store. Day 1 evaluates the body
          -- strictly here; full lazy forcing arrives with the
          -- dispatcher loop that serves 'Thunk.Evaluate'.
          case Map.lookup key preMap of
            Just (slot, _) -> do
              (vty, vcode) <- localEnv noTail (lowerExpr cbody)
              boxed <- case coerceTo TObject (vty, vcode) of
                Left err -> throwL err
                Right code -> return code
              return ([ILdLoc slot] ++ boxed
                ++ [ICallVirt thunkPublish, ILdLoc slot, ICallVirt thunkEvaluate, IStLoc slot])
            Nothing -> do
              slot <- freshSlot TObject
              bindVar key (slot, TObject)
              (vty, vcode) <- localEnv noTail (lowerExpr cbody)
              boxed <- case coerceTo TObject (vty, vcode) of
                Left err -> throwL err
                Right code -> return code
              return ([INewObj thunkCtor, IDup] ++ boxed
                ++ [ICallVirt thunkPublish, ICallVirt thunkEvaluate, IStLoc slot])
      | otherwise -> do
          (vty0, vcode0) <- localEnv noTail (lowerExpr cbody)
          let (vty, vcode) = if vty0 == TVoid then (TObject, vcode0 ++ [ILdNull]) else (vty0, vcode0)
          case Map.lookup key preMap of
            Just (slot, slotTy) -> do
              coerced <- case coerceTo slotTy (vty, vcode) of
                Left err -> throwL err
                Right code -> return code
              return (coerced ++ [IStLoc slot])
            Nothing -> do
              slot <- freshSlot vty
              bindVar key (slot, vty)
              return (vcode ++ [IStLoc slot])
    Ast.AstConRhs _ con cargs _ -> do
      env <- askEnv
      lowered <- mapM lowerArg cargs
      (cty, ccode) <- case Map.lookup (conKey con) (leCons env) of
        Just shape -> case lowerConShape (conKey con) shape lowered of
          Left err -> throwL err
          Right val -> return val
        Nothing -> case conObj False lowered of
          Left err -> throwL err
          Right val -> return val
      case Map.lookup key preMap of
        Just (slot, slotTy) -> do
          coerced <- case coerceTo slotTy (cty, ccode) of
            Left err -> throwL err
            Right code -> return code
          return (coerced ++ [IStLoc slot])
        Nothing -> do
          slot <- freshSlot cty
          bindVar key (slot, cty)
          return (ccode ++ [IStLoc slot])
  where
    noTail :: LEnv -> LEnv
    noTail e = e { leTail = False, leTmc = False }

-- ------------------------------------------------------- methods

-- | Top-level key of a planned binding.
planKey :: BindingPlan -> String
planKey plan = case bpBind plan of
  Ast.AstBind binder _ -> identKey (Ast.binderIdent binder)

-- | Parameter slots by variable key.
paramSlots :: [(String, CilType)] -> Map.Map String (Word32, CilType)
paramSlots params = Map.fromList
  (zipWith (\(name, ty) idx -> (name, (idx, ty))) params [0 ..])

-- | Lower one planned binding to its method(s): a single static
-- method, or a depth-guarded worker plus a depth-0 wrapper. Method
-- names are the sanitized emission names from the plan.
lowerBinding :: CilTypeRef -> CilTypeRef -> Map.Map String Callee
  -> Map.Map String ConShape -> Map.Map String [(Integer, String)]
  -> Bool -> LocalCtx -> Map.Map String PapTarget
  -> Map.Map (String, Int) Callee -> Map.Map String PapTarget
  -> BindingPlan -> Either String ([CilMethod], Set.Set Int)
lowerBinding codeRef papHost table conMap tyconMap lenient ctx paps exts extVals plan = do
  (main, u0) <- lowerPlan codeRef papHost table conMap tyconMap lenient ctx paps exts
    extVals plan (planKey plan)
  restPairs <- mapM
    (\(key, p, _) -> lowerPlan codeRef papHost table conMap tyconMap lenient ctx
      paps exts extVals p key)
    (lcxPlans ctx)
  let rest = concatMap fst restPairs
      used = Set.unions (u0 : map snd restPairs)
  return (main ++ rest, used)

-- | Lower one planned binding (top-level or lifted local) to its
-- method(s): a single static method, or a depth-guarded worker plus a
-- depth-0 wrapper. @selfKey@ names the binding for direct
-- self-recursion (the top-level key, or the local binder key).
lowerPlan :: CilTypeRef -> CilTypeRef -> Map.Map String Callee
  -> Map.Map String ConShape -> Map.Map String [(Integer, String)]
  -> Bool -> LocalCtx -> Map.Map String PapTarget
  -> Map.Map (String, Int) Callee -> Map.Map String PapTarget
  -> BindingPlan -> String -> Either String ([CilMethod], Set.Set Int)
lowerPlan codeRef papHost table conMap tyconMap lenient ctx paps exts extVals plan selfKey =
  case bpBind plan of
  Ast.AstBind _ (Ast.AstConRhs _ con cargs _) -> do
    let env = mkEnv Map.empty False TObject Nothing
    (body, methodLocals, stubs, used, pinvokes) <- execLower env (do
      lowered <- mapM lowerArg cargs
      shaped <- case Map.lookup (conKey con) conMap of
        Just shape -> either throwL return
          (lowerConShape (conKey con) shape lowered)
        Nothing -> either throwL return (conObj False lowered)
      normMethodRet TObject (bpEmit plan) shaped)
    finalCode <- finishBody TObject body
    -- All lowered methods are static: call sites carry @hasThis =
    -- False@ and argument 0 is the first parameter (no @this@).
    -- Residual typed stubs requested during lowering are appended.
    Right ((CilMethod (bpEmit plan) TObject [] True True False
      True methodLocals Nothing (finalCode ++ [IRet]) Nothing False
      : map stubMethodFor (Map.toList stubs) ++ map snd (Map.toList pinvokes)), used)
  Ast.AstBind _ (Ast.AstClosure _ _ _ _ cbody _ _) -> do
    let params = bpParams plan
        ptypes = paramSlots params
    if bpDepth plan
      then lowerWorker codeRef papHost table conMap tyconMap lenient ctx paps
        exts extVals plan selfKey params ptypes cbody
      else do
        let loopL = Label (bpEmit plan ++ "$loop")
            env = mkEnv ptypes False (bpRet plan) (Just loopL)
        (rawBody, methodLocals, stubs, used, pinvokes) <- execLower env
          (lowerExpr cbody >>= normMethodRet (bpRet plan) (bpEmit plan))
        finalCode <- finishBody (bpRet plan) rawBody
        Right ((CilMethod (bpEmit plan) (bpRet plan) params True True False
          True methodLocals Nothing ([ILabel loopL] ++ finalCode ++ [IRet]) Nothing False
          : map stubMethodFor (Map.toList stubs) ++ map snd (Map.toList pinvokes)), used)
  where
    mkEnv :: Map.Map String (Word32, CilType) -> Bool -> CilType
      -> Maybe Label -> LEnv
    mkEnv ptypes hasDepth ret loop = LEnv codeRef papHost table selfKey
      hasDepth 0 ptypes True False conMap tyconMap lenient (bpCont plan)
      (lcxSigs ctx) paps [] exts extVals ret loop

-- | Lower a depth-guarded worker plus its depth-0 wrapper. The guard
-- throws 'BounceException' at the budget; direct self-tail calls in
-- the body compile to CIL back-edges and other tail edges carry
-- @tail.@ (see Note [Tail cycles and depth threading]).
lowerWorker :: CilTypeRef -> CilTypeRef -> Map.Map String Callee
  -> Map.Map String ConShape -> Map.Map String [(Integer, String)]
  -> Bool -> LocalCtx -> Map.Map String PapTarget
  -> Map.Map (String, Int) Callee -> Map.Map String PapTarget
  -> BindingPlan -> String
  -> [(String, CilType)] -> Map.Map String (Word32, CilType)
  -> Ast.AstExpr -> Either String ([CilMethod], Set.Set Int)
lowerWorker codeRef papHost table conMap tyconMap lenient ctx paps exts extVals
    plan selfKey params ptypes body = do
  let depthIdx = fromIntegral (length params) :: Word32
      workerParams = params ++ [("depth", TInt32)]
      loopL = Label (bpEmitWorker plan ++ "$loop")
      env = LEnv codeRef papHost table selfKey True depthIdx ptypes
        True (bpDirect plan) conMap tyconMap lenient (bpCont plan)
        (lcxSigs ctx) paps [] exts
        extVals (bpRet plan) (Just loopL)
  (rawBody, methodLocals, stubs, used, pinvokes) <- execLower env
    (lowerExpr body >>= normMethodRet (bpRet plan) (bpEmit plan))
  finalCode <- finishBody (bpRet plan) rawBody
  let guard =
        [ ILdArg depthIdx
        , ILdcI4 (fromIntegral maxClrDirectDepth :: Int32)
        , IBlt (Label "depth$ok")
        , INewObj bounceCtor
        , IThrow
        , ILabel (Label "depth$ok")
        ]
      worker = CilMethod (bpEmitWorker plan) (bpRet plan) workerParams
        True True False True methodLocals Nothing
        (guard ++ [ILabel loopL] ++ finalCode ++ [IRet])
        Nothing False
      callSite = CallSite codeRef (bpEmitWorker plan) False []
        (bpRet plan) (map snd workerParams)
      -- The wrapper forwards with @tail.@ so a Pap-dispatch arm (or
      -- any depth-less caller) that tail-calls the wrapper retains no
      -- frame across the hop: wrapper, dispatch, and worker edges are
      -- all method-terminal releases, which keeps Pap-mediated tail
      -- cycles (see Note [Pap tail transparency]) O(1). 'finishBody'
      -- keeps the prefix (it is immediately returned from, so it
      -- verifies for any return type including @void@).
      forward = concatMap (\(idx, _) -> [ILdArg idx])
        (zip [0 ..] params) ++ [ILdcI4 0, ITail (ICall callSite)]
  wrapCode <- finishBody (bpRet plan) (bpRet plan, forward)
  let wrapper = CilMethod (bpEmit plan) (bpRet plan) params True True False
        True [] Nothing (wrapCode ++ [IRet]) Nothing False
  Right ((worker : wrapper : map stubMethodFor (Map.toList stubs) ++ map snd (Map.toList pinvokes)), used)

-- Note [Tail call verification]
-- A @tail.@-prefixed call verifies only when @ret@ is the very next
-- instruction (ECMA-335 I.12.4.2.8.2.3): any intervening branch,
-- label, or nop fails host verification with
-- @InvalidProgramException@ at JIT time. Lowering marks tail-position
-- calls into the depth set with 'ITail' (see Note [Tail cycles and
-- depth threading]), and every case-alt merge site ends such an arm
-- with @ret@ directly ('endArm') instead of branching to the merge
-- label (the old forwarding sleds, observed live in the tak\/collatz
-- workers). 'fixTailCalls' strips the prefix from every @tail.@ call
-- the method epilogue does not immediately return from; a plain call
-- with the same continuation is semantically identical, only the
-- unverifiable prefix is gone. Direct self-tail calls never reach
-- this normalizer: they compile to a CIL back-edge ('emitSelfLoop')
-- at the call site.
fixTailCalls :: [CilInstr] -> [CilInstr]
fixTailCalls [] = []
fixTailCalls [ITail c] = [ITail c]
fixTailCalls (ITail c : IRet : rest) = ITail c : IRet : fixTailCalls rest
fixTailCalls (ITail c : rest) = c : fixTailCalls rest
fixTailCalls (i : rest) = i : fixTailCalls rest

-- | Coerce a lowered body to the declared method return: identity,
-- 'IBox'\/widening, @void@-to-@object@ via 'ILdNull' (unit), and a
-- balancing 'IPop' when a @void@ method leaves a stray value.
-- See Note [Tail call verification].
finishBody :: CilType -> (CilType, [CilInstr]) -> Either String [CilInstr]
finishBody ret (have, code)
  | have == ret = Right (fixTailCalls code)
  | ret == TVoid = Right (fixTailCalls (code ++ [IPop]))
  -- An erased body cannot materialize a struct result: refuse closed
  -- instead of storing null into a value-type slot (see Note
  -- [Value-tuple structs]).
  | have == TVoid, isVtStruct ret = Left "representation mismatch in method result"
  | have == TVoid = Right (fixTailCalls (code ++ defaultFor ret))
  | otherwise = case coerceTo ret (have, code) of
      Left _ -> Left "representation mismatch in method result"
      Right coerced -> Right (fixTailCalls coerced)

-- ------------------------------------------------------------ B3 peephole
--
-- Note [B3 CIL Peephole]
-- B3 simplifies redundant CIL sequences the lowerer emits along
-- generic paths (constant spill/reload scaffolding, widened-then-
-- narrowed conversions, box/unbox round-trips around canonical
-- carriers, and branches to the immediately following label). Every
-- rule is semantics-preserving on the CIL evaluation stack:
--
-- * 'INop' carries no semantics and is dropped;
-- * @dup@ followed by @pop@ leaves the stack unchanged;
-- * two identical @conv@ steps compute the same value as one;
-- * @box T@ followed by @unbox.any T@ round-trips the same value;
-- * an unconditional or conditional branch to the immediately
--   following label falls through either way, so the branch is dead.
--
-- Prefix wrappers ('IVolatile', 'ITail') are preserved: only a
-- wrapped 'INop' collapses (the wrapper has no instruction to
-- qualify). Label targets other than the immediately following
-- label are never rewritten, so control flow is unchanged.

-- | Single-pass B3 peephole simplification over a method body.
peepholeB3 :: [CilInstr] -> [CilInstr]
peepholeB3 [] = []
peepholeB3 (INop : rest) = peepholeB3 rest
peepholeB3 (IVolatile INop : rest) = peepholeB3 rest
peepholeB3 (ITail INop : rest) = peepholeB3 rest
peepholeB3 (IDup : IPop : rest) = peepholeB3 rest
peepholeB3 (IConv k1 : IConv k2 : rest)
  | k1 == k2 = peepholeB3 (IConv k1 : rest)
peepholeB3 (IBox t1 : IUnboxAny t2 : rest)
  | t1 == t2 = peepholeB3 rest
peepholeB3 (IBr l1 : ILabel l2 : rest)
  | l1 == l2 = peepholeB3 (ILabel l2 : rest)
peepholeB3 (IBrTrue l1 : ILabel l2 : rest)
  | l1 == l2 = peepholeB3 (ILabel l2 : rest)
peepholeB3 (IBrFalse l1 : ILabel l2 : rest)
  | l1 == l2 = peepholeB3 (ILabel l2 : rest)
peepholeB3 (i : rest) = i : peepholeB3 rest

-- | B3 peephole over one method body.
peepholeMethodB3 :: CilMethod -> CilMethod
peepholeMethodB3 m = m { metBody = peepholeB3 (metBody m) }

-- | B3 peephole over every method of an assembly.
peepholeAssemblyB3 :: CilAssembly -> CilAssembly
peepholeAssemblyB3 asm =
  asm { caTypes = map optType (caTypes asm) }
  where
    optType :: CilTypeDef -> CilTypeDef
    optType td = td { tdMethods = map peepholeMethodB3 (tdMethods td) }

-- | Instructions saved by the B3 peephole (never negative on the
-- same input: the pass only removes instructions).
peepholeSavingsB3 :: [CilInstr] -> [CilInstr] -> Int
peepholeSavingsB3 before after = length before - length after

-- ------------------------------------------------------------ Tier7 B3

-- Note [Tier7 B3 CIL Peephole]
-- Tier7 extends the B3 peephole with four deterministic,
-- benchmark-agnostic families (INV-QUAL-006: no benchmark-name
-- special-casing anywhere in this section):
--
-- * dead stack traffic: @ldloc@\/@stloc@ of the same local is a stack
--   no-op; @dup@\/@stloc@\/@pop@ spill scaffolding collapses to one
--   store; @stloc@\/@ldloc@\/@stloc@ of the same local keeps the final
--   store only;
-- * box\/unbox: @box T@ followed by @castclass T@ always succeeds, so
--   the cast is dead; a discarded @isinst@ still pops the object, so
--   only the pop survives; an empty @switch@ table always falls
--   through after popping the value, so it is a pop;
-- * branches: every conditional branch to the immediately following
--   label falls through either way, so Tier7 keeps the popped
--   condition values explicitly (@brtrue@\/@brfalse@ become one @pop@,
--   the two-operand comparisons @beq@, @bge[.un]@, @bgt[.un]@,
--   @ble[.un]@, @blt[.un]@, @bne.un@ become two @pop@s): the stack
--   depth at every successor is unchanged, so the writer's @ret@
--   stack check stays green and the method stays straight-line for
--   AOT. Each collapsed two-operand comparison adds exactly one
--   instruction (two @pop@s for one branch); the triad pins the exact
--   per-rule delta. Labels that differ are never rewritten, so control
--   flow is unchanged;
-- * dead locals: 'pruneDeadLocalsB7' drops unreferenced local slots
--   and renumbers the survivors densely (fail-closed on out-of-range
--   indices).
--
-- 'peepholeTier7B3' iterates the single pass to a fixpoint. Every
-- rewrite strictly decreases @(branch-count, length, switch-count)@
-- lexicographically: branch collapses consume the branch and create
-- no new ones; length-preserving @switch [] -> pop@ strictly decreases
-- the switch count; every other rule removes at least one
-- instruction. Iteration therefore terminates with a fixpoint the
-- single pass alone need not reach (a rewrite can complete a pattern
-- with an already-emitted prefix, e.g. @ldloc v, dup, stloc v, pop@).
--
-- 'localUses' is fully enumerated over 'CilInstr' with no catch-all:
-- adding a constructor breaks the Tier7 gate build
-- (@-Wincomplete-uni-patterns@ with @-Werror@) until the analysis is
-- extended. 'rewriteInstr' carries a named fallback that asserts via
-- 'localUses' that the instruction holds no local, failing closed
-- (@Left@) instead of silently skipping a future local-carrying form.

-- | Local slot indices loaded or stored by one instruction.
localUses :: CilInstr -> [Word32]
localUses (ILdLoc v) = [v]
localUses (IStLoc v) = [v]
localUses (ILdLocA v) = [v]
localUses (IVolatile inner) = localUses inner
localUses (ITail inner) = localUses inner
localUses INop = []
localUses (ILdcI4 _) = []
localUses (ILdcI8 _) = []
localUses (ILdcR4 _) = []
localUses (ILdcR8 _) = []
localUses (ILdStr _) = []
localUses ILdNull = []
localUses (ILdArg _) = []
localUses (IStArg _) = []
localUses (ILdArgA _) = []
localUses (ILdInd _) = []
localUses (IStInd _) = []
localUses (ILdFld _) = []
localUses (ILdFldA _) = []
localUses (IStFld _) = []
localUses (ILdSFld _) = []
localUses (IStSFld _) = []
localUses (INewObj _) = []
localUses (ICall _) = []
localUses (ICallVirt _) = []
localUses (ILdftn _) = []
localUses IRet = []
localUses IAdd = []
localUses ISub = []
localUses IMul = []
localUses IAddOvf = []
localUses ISubOvf = []
localUses IMulOvf = []
localUses IAddOvfUn = []
localUses ISubOvfUn = []
localUses IMulOvfUn = []
localUses IDiv = []
localUses IDivUn = []
localUses IRem = []
localUses IRemUn = []
localUses IAnd = []
localUses IOr = []
localUses IXor = []
localUses IShl = []
localUses IShr = []
localUses IShrUn = []
localUses INeg = []
localUses INot = []
localUses ICeq = []
localUses ICgt = []
localUses ICgtUn = []
localUses IClt = []
localUses ICltUn = []
localUses (IConv _) = []
localUses (IBr _) = []
localUses (IBrTrue _) = []
localUses (IBrFalse _) = []
localUses (IBeq _) = []
localUses (IBge _) = []
localUses (IBgeUn _) = []
localUses (IBgt _) = []
localUses (IBgtUn _) = []
localUses (IBle _) = []
localUses (IBleUn _) = []
localUses (IBlt _) = []
localUses (IBltUn _) = []
localUses (IBneUn _) = []
localUses (ISwitch _) = []
localUses IDup = []
localUses IPop = []
localUses (IBox _) = []
localUses (IUnboxAny _) = []
localUses (ICastClass _) = []
localUses (IIsInst _) = []
localUses (INewArr _) = []
localUses ILdLen = []
localUses (ILdElemA _) = []
localUses (ILdElem _) = []
localUses (IStElem _) = []
localUses IThrow = []
localUses (ILabel _) = []

-- | Tier7 peephole to a fixpoint (see Note [Tier7 B3 CIL Peephole]).
peepholeTier7B3 :: [CilInstr] -> [CilInstr]
peepholeTier7B3 body = converge body
  where
    converge :: [CilInstr] -> [CilInstr]
    converge cur =
      let next = passTier7B3 cur
      in if next == cur then cur else converge next

-- | One Tier7 peephole pass over a method body.
passTier7B3 :: [CilInstr] -> [CilInstr]
passTier7B3 [] = []
passTier7B3 (ILdLoc v : IStLoc w : rest)
  | v == w = passTier7B3 rest
passTier7B3 (IDup : IStLoc v : IPop : rest) =
  passTier7B3 (IStLoc v : rest)
passTier7B3 (IStLoc v : ILdLoc w : IStLoc u : rest)
  | v == w && w == u = passTier7B3 (IStLoc v : rest)
passTier7B3 (IBox t1 : ICastClass t2 : rest)
  | t1 == t2 = passTier7B3 (IBox t1 : rest)
passTier7B3 (IIsInst _t : IPop : rest) =
  passTier7B3 (IPop : rest)
passTier7B3 (ISwitch [] : rest) =
  passTier7B3 (IPop : rest)
passTier7B3 (IBeq l1 : ILabel l2 : rest)
  | l1 == l2 = passTier7B3 (IPop : IPop : ILabel l2 : rest)
passTier7B3 (IBge l1 : ILabel l2 : rest)
  | l1 == l2 = passTier7B3 (IPop : IPop : ILabel l2 : rest)
passTier7B3 (IBgeUn l1 : ILabel l2 : rest)
  | l1 == l2 = passTier7B3 (IPop : IPop : ILabel l2 : rest)
passTier7B3 (IBgt l1 : ILabel l2 : rest)
  | l1 == l2 = passTier7B3 (IPop : IPop : ILabel l2 : rest)
passTier7B3 (IBgtUn l1 : ILabel l2 : rest)
  | l1 == l2 = passTier7B3 (IPop : IPop : ILabel l2 : rest)
passTier7B3 (IBle l1 : ILabel l2 : rest)
  | l1 == l2 = passTier7B3 (IPop : IPop : ILabel l2 : rest)
passTier7B3 (IBleUn l1 : ILabel l2 : rest)
  | l1 == l2 = passTier7B3 (IPop : IPop : ILabel l2 : rest)
passTier7B3 (IBlt l1 : ILabel l2 : rest)
  | l1 == l2 = passTier7B3 (IPop : IPop : ILabel l2 : rest)
passTier7B3 (IBltUn l1 : ILabel l2 : rest)
  | l1 == l2 = passTier7B3 (IPop : IPop : ILabel l2 : rest)
passTier7B3 (IBneUn l1 : ILabel l2 : rest)
  | l1 == l2 = passTier7B3 (IPop : IPop : ILabel l2 : rest)
passTier7B3 (IBrTrue l1 : ILabel l2 : rest)
  | l1 == l2 = passTier7B3 (IPop : ILabel l2 : rest)
passTier7B3 (IBrFalse l1 : ILabel l2 : rest)
  | l1 == l2 = passTier7B3 (IPop : ILabel l2 : rest)
passTier7B3 (i : rest) = i : passTier7B3 rest

-- | Tier7 peephole over one method body (B3, then Tier7, then Tail
-- tightening; see Note [Tier7 B3 Tail Prefix]).
optBodyTier7B3 :: [CilInstr] -> [CilInstr]
optBodyTier7B3 = tightenTailB7 . peepholeTier7B3 . peepholeB3

-- | Tier7 peephole over one method (body only; locals untouched).
peepholeMethodTier7B3 :: CilMethod -> CilMethod
peepholeMethodTier7B3 m = m { metBody = optBodyTier7B3 (metBody m) }

-- | Tier7 peephole over every method of an assembly (body only).
peepholeAssemblyTier7B3 :: CilAssembly -> CilAssembly
peepholeAssemblyTier7B3 asm =
  asm { caTypes = map optType (caTypes asm) }
  where
    optType :: CilTypeDef -> CilTypeDef
    optType td = td { tdMethods = map peepholeMethodTier7B3 (tdMethods td) }

-- | Exact instruction delta of the Tier7 peephole on the same input
-- (before minus after). Dead-traffic, box, single-pop, and
-- unconditional rules never increase the count; each collapsed
-- two-operand comparison adds exactly one instruction (two @pop@s for
-- one branch), pinned by the triad.
peepholeSavingsTier7B3 :: [CilInstr] -> [CilInstr] -> Int
peepholeSavingsTier7B3 before after = length before - length after

-- | Indices of declared locals never referenced by the body, in
-- ascending order (deterministic).
deadLocalsB7 :: CilMethod -> [Word32]
deadLocalsB7 m =
  [ idx
  | (idx, _loc) <- zip [0 ..] (metLocals m)
  , Set.notMember idx used
  ]
  where
    used = Set.fromList (concatMap localUses (metBody m))

-- | Drop dead local slots and renumber the survivors densely.
-- Fail-closed: an out-of-range local index, a use the remapping
-- misses, or a local-carrying instruction without an explicit case
-- is refused with @Left@ instead of silently miscompiled.
pruneDeadLocalsB7 :: CilMethod -> Either String CilMethod
pruneDeadLocalsB7 m = do
  checkRanges (metBody m)
  if null (deadLocalsB7 m)
    then Right m
    else do
      body <- rewriteBody mapping (metBody m)
      return (m { metLocals = keptLocals, metBody = body })
  where
    usedAsc :: [Word32]
    usedAsc = Set.toAscList
      (Set.fromList (concatMap localUses (metBody m)))
    mapping :: Map.Map Word32 Word32
    mapping = Map.fromList (zip usedAsc [0 ..])
    keptLocals :: [CilLocal]
    keptLocals =
      [ loc
      | (idx, loc) <- zip [0 ..] (metLocals m)
      , Set.member idx (Set.fromList usedAsc)
      ]
    nLocals :: Word32
    nLocals = fromIntegral (length (metLocals m))
    checkRanges :: [CilInstr] -> Either String ()
    checkRanges [] = Right ()
    checkRanges (i : rest) = do
      checkInstr i
      checkRanges rest
    checkInstr :: CilInstr -> Either String ()
    checkInstr instr =
      let bad = [ v | v <- localUses instr, v >= nLocals ]
      in if null bad
        then Right ()
        else Left "tier7: local index out of range"
    rewriteBody
      :: Map.Map Word32 Word32 -> [CilInstr] -> Either String [CilInstr]
    rewriteBody _mp [] = Right []
    rewriteBody mp (i : rest) = do
      j <- rewriteInstr mp i
      js <- rewriteBody mp rest
      return (j : js)
    rewriteInstr
      :: Map.Map Word32 Word32 -> CilInstr -> Either String CilInstr
    rewriteInstr mp instr = case instr of
      ILdLoc v -> ILdLoc <$> applyLocal mp v
      IStLoc v -> IStLoc <$> applyLocal mp v
      ILdLocA v -> ILdLocA <$> applyLocal mp v
      IVolatile inner -> IVolatile <$> rewriteInstr mp inner
      ITail inner -> ITail <$> rewriteInstr mp inner
      _other ->
        if null (localUses _other)
          then Right _other
          else Left "tier7: local-carrying instruction needs an explicit case"
    applyLocal :: Map.Map Word32 Word32 -> Word32 -> Either String Word32
    applyLocal mp v = case Map.lookup v mp of
      Just w -> Right w
      Nothing -> Left "tier7: local remapping misses a live index"

-- Note [Tier7 B3 Tail Prefix]
-- A call carrying the Tail prefix verifies only when the prefix wraps
-- a managed call and @ret@ is the very next instruction (ECMA-335
-- I.12.4.2.8.2.3); NativeAOT\/ILC and the JIT reject anything else
-- with @InvalidProgramException@ at load time, after expensive
-- compilation work. 'fixTailCalls' already strips the prefix from
-- non-terminal Tail calls, but it keeps the prefix on non-call
-- instructions before @ret@ (still unverifiable). 'tightenTailB7'
-- normalizes strictly: only a Tail call immediately returned from
-- keeps the prefix; every other prefix unwraps to the plain
-- instruction, which is semantically identical.
-- 'checkTailPrefixB7' is the fail-closed gate: the prefix on a
-- non-call, or not immediately returned from, is refused with @Left@.

-- | Strip every unverifiable Tail prefix (semantics-preserving:
-- the plain instruction computes the same value).
tightenTailB7 :: [CilInstr] -> [CilInstr]
tightenTailB7 [] = []
tightenTailB7 (ITail inner : IRet : rest) =
  case inner of
    ICall _ -> ITail inner : IRet : tightenTailB7 rest
    ICallVirt _ -> ITail inner : IRet : tightenTailB7 rest
    _other -> _other : IRet : tightenTailB7 rest
tightenTailB7 (ITail inner : rest) = inner : tightenTailB7 rest
tightenTailB7 (i : rest) = i : tightenTailB7 rest

-- | Fail-closed Tail gate: every prefix must wrap @call@ or
-- @callvirt@ and be immediately returned from.
checkTailPrefixB7 :: [CilInstr] -> Either String ()
checkTailPrefixB7 [] = Right ()
checkTailPrefixB7 (ITail inner : IRet : rest) = do
  checkTailCallee inner
  checkTailPrefixB7 rest
checkTailPrefixB7 (ITail _inner : _rest) =
  Left "tier7: non-terminal or misplaced tail prefix"
checkTailPrefixB7 (_i : rest) = checkTailPrefixB7 rest

-- | A verifiable Tail callee is a managed call site.
checkTailCallee :: CilInstr -> Either String ()
checkTailCallee (ICall _) = Right ()
checkTailCallee (ICallVirt _) = Right ()
checkTailCallee _other = Left "tier7: tail prefix on non-call"

-- Note [Tail call protected contexts]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A @tail.@ prefix is verifiable only outside protected regions and
-- only when the callee's return type matches the caller's (ECMA-335
-- I.12.4.2.8.2.3 requires @ret@ to immediately follow the call, and
-- a tail call must not discard a live handler frame or cross a
-- return-type boundary: the early @ret@ 'endArm' emits would carry
-- the wrong value). Lowering therefore clears 'leTail' while lowering
-- the protected sub-actions of @catch#@, @catchRetry#@\/@catchSTM#@,
-- @maskAsyncExceptions#@\/@maskUninterruptible#@, and @atomically#@
-- (their results always flow into pop\/handler dispatch, never
-- directly to @ret@), and 'checkTailContextB7' fail-closed refuses
-- any 'ITail' that still violates the context rule in a finished
-- method body: a non-call callee, a prefix that is not immediately
-- returned from, or a callee whose return type differs from the
-- enclosing method's return.
-- | Fail-closed tail-context gate: every prefix must wrap @call@ or
-- @callvirt@, be immediately returned from, and return exactly the
-- enclosing method's result type.
checkTailContextB7 :: CilType -> [CilInstr] -> Either String ()
checkTailContextB7 ret = go
  where
    go :: [CilInstr] -> Either String ()
    go [] = Right ()
    go (ITail inner : IRet : rest) = do
      checkTailCallee inner
      checkTailReturn inner
      go rest
    go (ITail _inner : _rest) =
      Left "tier7: non-terminal or misplaced tail prefix"
    go (_i : rest) = go rest
    checkTailReturn :: CilInstr -> Either String ()
    checkTailReturn (ICall site)
      | csReturn site == ret = Right ()
      | otherwise = Left ("tier7: tail call return type mismatch: call returns "
          ++ show (csReturn site) ++ " in method returning " ++ show ret)
    checkTailReturn (ICallVirt site)
      | csReturn site == ret = Right ()
      | otherwise = Left ("tier7: tail call return type mismatch: call returns "
          ++ show (csReturn site) ++ " in method returning " ++ show ret)
    checkTailReturn _other = Right ()

-- | Full Tier7 method optimization: fail-closed tail-context gate,
-- then body peephole plus Tail tightening, then dead-local pruning.
-- Fail-closed on corrupt local indices and on invalid tail prefixes
-- (see Note [Tail call protected contexts]).
optMethodTier7B3 :: CilMethod -> Either String CilMethod
optMethodTier7B3 m = do
  checkTailContextB7 (metReturn m) (metBody m)
  pruneDeadLocalsB7 (m { metBody = optBodyTier7B3 (metBody m) })

-- | Full Tier7 assembly optimization. Fail-closed per method.
optAssemblyTier7B3 :: CilAssembly -> Either String CilAssembly
optAssemblyTier7B3 asm = do
  tds <- mapM optType (caTypes asm)
  return (asm { caTypes = tds })
  where
    optType :: CilTypeDef -> Either String CilTypeDef
    optType td = do
      ms <- mapM optMethodTier7B3 (tdMethods td)
      return (td { tdMethods = ms })

-- ------------------------------------------------------------ B3 live driver
--
-- Note [B3 CLR Live Driver Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The B3 live-driver slice replaces the remaining quadratic @(++)@,
-- 'nub', and 'elem' scans plus repeated traversals across the CLR
-- live-driver path (lowering, RTS census, ILC descriptors, daemon
-- routing, bundle emission, JSON telemetry, target probes, oracle
-- dispatch, and PE verification) with strict 'Map'/'IntMap'/'Set'
-- single-pass folds, difference-list/'ShowS' builders, and sorted
-- linear merges, behind byte-identical legacy shapes
-- (INV-QUAL-006: no benchmark-name special-casing anywhere in this
-- section; no path below inspects benchmark inputs at all):
--
-- * this module: 'dedupSortedB3' (sorted 'Set' census instead of
--   quadratic 'nub'), 'distinctCountB3' (single-pass 'Set.size'
--   instead of @length . nub@, inlined at the tuple-arity check),
--   'concatDiffB3' (difference-list splice with no intermediate
--   @(++)@ chain);
-- * 'GhcClrRtsGen': one strict 'foldl'' census triple
--   ('rtsCensusB3') plus its single-pass projections
--   ('countRtsMethodsB3', 'countRtsInstrsB3');
-- * 'ClrIlcPipeline': B3 entries over the Tier-8\/Tier-11 linear
--   cores ('sortedNubB3', 'parseRidB3', 'minusSortedB3',
--   'intersectSortedB3', 'rootDescriptorXmlB3Text');
-- * 'ClrLiveExeEmitter': the builder-applied note block
--   ('bundleNotesTextB3') and the fused single-construction entry
--   ('emitRealKernelB3');
-- * 'ClrPerfJsonEmitter': single-pass 'ShowS' report rendering
--   ('renderFullReportB3', 'renderDashboardPreviewB3',
--   'renderDotnetB3');
-- * 'ClrCompilerDaemon': the B3 routing entries
--   ('stripRoutingB3', 'normalizeDaemonRequestB3') plus the
--   single-pass cache construction/drain ('daemonCacheFromListB3',
--   'daemonCacheToListB3');
-- * 'ClrCompilerMain': the B3 driver entries ('parseClrArgsB3',
--   'clrInfoTextB3', 'runtimeConfigJsonB3');
-- * 'ClrTargetInfo': the builder-applied defines block
--   ('renderCppDefinesB3') and the B3 leak probe
--   ('clrLeakedHostMacrosB3');
-- * 'CilSimOracle': the single-pass dispatch-key builder
--   ('methodKeyB3') with its strict dispatch index
--   ('dispatchIndexB3', 'lookupDispatchB3');
-- * 'PeCliVerifier': sorted census helpers ('dedupSortedB3',
--   'allDistinctB3', 'countDistinctB3') replacing pairwise scans.

-- | Sorted unique elements in @O(N log N)@: the strict 'Set' census
-- in ascending order (see Note [B3 CLR Live Driver Perf]). The
-- output is exactly @sort (nub xs)@ with no quadratic 'nub'.
dedupSortedB3 :: Ord a => [a] -> [a]
dedupSortedB3 = Set.toAscList . Set.fromList

-- | Distinct element count in one strict pass (see Note [B3 CLR
-- Live Driver Perf]): exactly @length (nub xs)@ with no quadratic
-- 'nub'. Used at the tuple-arity check.
distinctCountB3 :: Ord a => [a] -> Int
distinctCountB3 = Set.size . Set.fromList

-- | Difference-list splice of chunk lists (see Note [B3 CLR Live
-- Driver Perf]): @concatDiffB3 xss rest@ renders every chunk exactly
-- once with no intermediate @(++)@ chain. Applied to the empty
-- output it is exactly @concat xss@.
concatDiffB3 :: [[a]] -> [a] -> [a]
concatDiffB3 xss rest = foldr (++) rest xss

-- ------------------------------------------------- Ecma-335 .il text
--
-- Note [IL Text Emission and Stack Discipline]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'renderIl' renders a lowered assembly as ilasm source text
-- (ECMA-335 partition VI, ilasm grammar): one @.assembly@ block
-- carrying the four-part version, one @.assembly extern@ block per
-- referenced external assembly, one @.class@ block per type
-- definition (fields plus methods), and one @.method@ block per
-- method carrying its computed @.maxstack@, typed @.locals init@,
-- and labelled instruction stream. The renderer covers the whole
-- Day-1 instruction set the binary writer accepts -- allocation,
-- calls (including the per-assembly @PapApplyK@ dispatchers),
-- branches, arithmetic, conversions, arrays, objects, @throw@, and
-- the @volatile.@\/@tail.@ prefixes -- so every assembly 'writeDll'
-- (from @CilDllWriter@) accepts also renders, and the rendered text
-- carries the same runtime helpers the binary does: the @GhcMVar@
-- blocking-take cell, the @CatchFrame@\/@Fault@ exception helpers,
-- and the @Pap@ partial-application dispatchers.
--
-- Protected regions are a text-level construct of this module
-- (see Note [IL Protected Regions]): 'renderIlTryCatch' emits
-- @try@\/@catch@ blocks for 'IlTryCatch' values the binary model
-- cannot name, while whole-method rendering above stays over the
-- 'CilAst' instruction set, whose exception flow is the
-- cooperative @CatchFrame@ machinery plus @newobj@\/@throw@.
-- Emitting protected regions the model cannot name would be
-- fabrication, not fidelity, so whole-method rendering fabricates
-- none; regions are emitted only from 'IlTryCatch' values whose
-- fields name the try body, catch type, and handler explicitly.
--
-- Float text is shortest-round-trip decimal (@show@); the binary
-- path carries exact bits. Non-finite (@NaN@\/infinite) float
-- constants are refused: they have no ilasm spelling.
--
-- Failing closed: 'renderIl' runs 'checkIlAssembly' first and
-- refuses (@Left@) on an empty assembly name, an unquotable
-- identifier, a duplicate field name or method signature within
-- one type (W296), an empty method body, an unknown or duplicate
-- branch label, a stack underflow, an unbalanced merge (two predecessors
-- joining with different depths), a @ret@ carrying the wrong
-- height, a pinned @.maxstack@ disagreeing with the computed peak,
-- a peak above @0xFFFF@, an out-of-range local or argument index,
-- a native @pinvokeimpl@ method carrying a body, or a dangling
-- @.entrypoint@. 'ilStackPeak' exposes the peak computation alone
-- so tests can agree it with the binary writer and verifier
-- independently of rendering.

-- | Render a lowered assembly as ilasm source text (ECMA-335 VI).
-- Runs the full 'checkIlAssembly' gate before producing any text.
renderIl :: CilAssembly -> Either String String
renderIl asm = do
  checkIlAssembly asm
  externs <- ilExternTexts asm
  header <- ilAssemblyHeader asm
  types <- mapM (ilTypeDefText asm) (caTypes asm)
  return (unlines (header : externs ++ types))

-- | Fail-closed structural gate for '.il' rendering: names,
-- duplicate types, extern references, per-method bodies, branch
-- targets, operand ranges, and stack discipline.
checkIlAssembly :: CilAssembly -> Either String ()
checkIlAssembly asm = do
  case ilIdent (caName asm) of
    Left err -> Left ("il: assembly name: " ++ err)
    Right _ -> return ()
  checkIlDupTypes (caTypes asm)
  _ <- ilExternNames asm
  mapM_ (checkIlTypeDef asm) (caTypes asm)
  case caEntryPoint asm of
    Nothing -> return ()
    Just ep -> do
      _ <- ilIdent (epNamespace ep)
      _ <- ilIdent (epType ep)
      _ <- ilIdent (epMethod ep)
      case filter (ilTypeHasEntry ep) (caTypes asm) of
        [] -> Left "il: dangling entrypoint"
        _ -> return ()

-- | Two type definitions may not share a namespace\/name pair: the
-- text form could not name them distinctly.
checkIlDupTypes :: [CilTypeDef] -> Either String ()
checkIlDupTypes = go Set.empty
  where
    go :: Set.Set (String, String) -> [CilTypeDef] -> Either String ()
    go _ [] = return ()
    go seen (td : rest) =
      let key = (tdNamespace td, tdName td)
      in if Set.member key seen
        then Left ("il: duplicate type name: " ++ tdNamespace td
          ++ "." ++ tdName td)
        else go (Set.insert key seen) rest

-- | Member uniqueness within one type (W296): two fields may not
-- share a name and two methods may not share a signature -- the
-- name plus parameter types, with staticness (the calling
-- convention) distinguishing otherwise-identical signatures and
-- the return type never distinguishing them (ECMA-335 overloads
-- differ in parameters, not in return type alone). Pre-W296 the
-- gate checked duplicate /types/ but let duplicate members render
-- as two same-named /same-signature ilasm definitions, which no
-- assembler accepts. Overloads differing in parameter types (or
-- staticness) stay legal. First repeat fails closed, naming the
-- type and the repeated member.
checkIlDupMembers :: CilTypeDef -> Either String ()
checkIlDupMembers td = do
  checkIlDupFieldNames Set.empty (tdFields td)
  checkIlDupMethodSigs Set.empty (tdMethods td)
  where
    holder = tdNamespace td ++ "." ++ tdName td
    checkIlDupFieldNames _ [] = return ()
    checkIlDupFieldNames seen (f : rest)
      | Set.member (fldName f) seen =
          Left ("il: duplicate field name: " ++ fldName f ++ " in " ++ holder)
      | otherwise = checkIlDupFieldNames (Set.insert (fldName f) seen) rest
    checkIlDupMethodSigs _ [] = return ()
    checkIlDupMethodSigs seen (m : rest)
      | Set.member sig seen =
          Left ("il: duplicate method signature: " ++ metName m
            ++ " in " ++ holder)
      | otherwise = checkIlDupMethodSigs (Set.insert sig seen) rest
      where
        sig = (metName m, metStatic m, map snd (metParams m))

-- | The entry method lives in the named type definition.
ilTypeHasEntry :: CilEntryPoint -> CilTypeDef -> Bool
ilTypeHasEntry ep td =
  epNamespace ep == tdNamespace td
  && epType ep == tdName td
  && any ((== epMethod ep) . metName) (tdMethods td)

-- | Structural gate for one type definition.
checkIlTypeDef :: CilAssembly -> CilTypeDef -> Either String ()
checkIlTypeDef asm td = do
  case ilIdent (tdNamespace td) of
    Left err -> Left ("il: type namespace: " ++ err)
    Right _ -> return ()
  case ilIdent (tdName td) of
    Left err -> Left ("il: type name: " ++ err)
    Right _ -> return ()
  _ <- ilTypeRefText (tdExtends td)
  checkIlDupMembers td
  mapM_ checkIlField (tdFields td)
  mapM_ (checkIlMethod asm td) (tdMethods td)

-- | Fields carry a name and a non-void type.
checkIlField :: CilField -> Either String ()
checkIlField f = do
  when (null (fldName f)) (Left "il: empty field name")
  _ <- ilIdent (fldName f)
  case fldType f of
    TVoid -> Left ("il: void field type: " ++ fldName f)
    _ -> return ()
  _ <- ilTypeText (fldType f)
  return ()

-- | Structural gate for one method: names, operand types, branch
-- targets, operand ranges, and stack discipline. Native
-- @pinvokeimpl@ leaves carry no body by construction.
checkIlMethod :: CilAssembly -> CilTypeDef -> CilMethod -> Either String ()
checkIlMethod asm td m = do
  case ilIdent (metName m) of
    Left err -> Left ("il: method name: " ++ err)
    Right _ -> return ()
  mapM_ checkIlParam (metParams m)
  mapM_ checkIlLocal (metLocals m)
  case metPInvoke m of
    Just _ -> do
      when (not (null (metBody m)))
        (Left ("il: pinvoke method with body: " ++ metName m))
      _ <- ilPInvokeText (metPInvoke m)
      return ()
    Nothing -> do
      _ <- ilCheckedPeak m
      checkIlTailParity m
      lmap <- ilLabelMap (metBody m)
      checkIlAtomicInstrs (metBody m)
      mapM_ (checkIlTargets lmap) (metBody m)
      mapM_ (checkIlOperands m) (metBody m)
      _ <- ilEntryHere asm td m
      return ()

-- | Method parameters carry a renderable type; empty names are
-- replaced positionally at render time (the binary writer ignores
-- them), so only the type is gated here.
checkIlParam :: (String, CilType) -> Either String ()
checkIlParam (nm, ty) = do
  case ty of
    TVoid -> Left "il: void parameter type"
    _ -> return ()
  case nm of
    [] -> return ()
    _ -> case ilIdent nm of
      Left err -> Left ("il: parameter name: " ++ err)
      Right _ -> return ()

-- | Locals carry a non-void type; @pinned@ is only meaningful on
-- by-reference carriers (see Note [IL Text Emission and Stack
-- Discipline]).
checkIlLocal :: CilLocal -> Either String ()
checkIlLocal loc = case locType loc of
  TVoid -> Left "il: void local type"
  TByRef _ -> do
    _ <- ilTypeText (locType loc)
    return ()
  _ -> do
    when (locPinned loc) (Left "il: pinned non-byref local")
    _ <- ilTypeText (locType loc)
    return ()

-- | Every branch target in the body (reachable or not) must be a
-- defined label. Prefix wrappers are transparent to targeting.
checkIlTargets :: Map.Map String Int -> CilInstr -> Either String ()
checkIlTargets lmap instr = mapM_ require (ilTargets instr)
  where
    require :: String -> Either String ()
    require t = case Map.lookup t lmap of
      Just _ -> return ()
      Nothing -> Left ("il: unknown label: " ++ t)

-- | Branch targets of one instruction, through prefix wrappers.
ilTargets :: CilInstr -> [String]
ilTargets instr = case instr of
  IBr (Label t) -> [t]
  IBrTrue (Label t) -> [t]
  IBrFalse (Label t) -> [t]
  IBeq (Label t) -> [t]
  IBge (Label t) -> [t]
  IBgeUn (Label t) -> [t]
  IBgt (Label t) -> [t]
  IBgtUn (Label t) -> [t]
  IBle (Label t) -> [t]
  IBleUn (Label t) -> [t]
  IBlt (Label t) -> [t]
  IBltUn (Label t) -> [t]
  IBneUn (Label t) -> [t]
  ISwitch ls -> [t | Label t <- ls]
  IVolatile inner -> ilTargets inner
  ITail inner -> ilTargets inner
  _ -> []

-- | Local and argument operand ranges against the enclosing
-- signature. Prefix wrappers carry the same operands.
checkIlOperands :: CilMethod -> CilInstr -> Either String ()
checkIlOperands m instr = case instr of
  ILdLoc v -> checkLocal v
  IStLoc v -> checkLocal v
  ILdLocA v -> checkLocal v
  ILdArg v -> checkArg v
  IStArg v -> checkArg v
  ILdArgA v -> checkArg v
  IVolatile inner -> checkIlOperands m inner
  ITail inner -> checkIlOperands m inner
  _ -> return ()
  where
    nLocals = length (metLocals m)
    nArgs = length (metParams m) + (if metStatic m then 0 else 1)
    checkLocal v
      | v < fromIntegral nLocals = return ()
      | otherwise = Left ("il: local index out of range in " ++ metName m)
    checkArg v
      | v < fromIntegral nArgs = return ()
      | otherwise = Left ("il: argument index out of range in " ++ metName m)

-- | Whether the entry point resolves to this method (rendered as
-- @.entrypoint@); the dangling case is refused in
-- 'checkIlAssembly'.
ilEntryHere :: CilAssembly -> CilTypeDef -> CilMethod -> Either String Bool
ilEntryHere asm td m = case caEntryPoint asm of
  Nothing -> return False
  Just ep -> return (epNamespace ep == tdNamespace td
    && epType ep == tdName td
    && epMethod ep == metName m)

-- | Validated identifier: bare when every character is ilasm-safe
-- (and the first is not a digit), single-quoted otherwise.
-- Control characters, DEL, and quotes are unquotable and refused.
ilIdent :: String -> Either String String
ilIdent s
  | null s = Left "il: empty identifier"
  | any ilBadChar s = Left ("il: unquotable identifier: " ++ s)
  | ilBareFirst c0 && all ilBareChar cs = Right s
  | otherwise = Right ("'" ++ s ++ "'")
  where
    c0 = case s of
      [] -> '_'
      (c : _) -> c
    cs = case s of
      [] -> []
      (_ : rest) -> rest
    ilBadChar c = c == '\'' || c == '\n' || c == '\r'
      || ord c < 32 || ord c == 127
    ilBareFirst c = ilAlpha c || c == '_' || c == '$'
      || c == '.' || c == '<' || c == '>'
    ilBareChar c = ilAlpha c || ilDigit c || c == '_'
      || c == '.' || c == '$' || c == '`' || c == '<'
      || c == '>' || c == '/' || c == '-'

-- | ASCII letters.
ilAlpha :: Char -> Bool
ilAlpha c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')

-- | ASCII digits.
ilDigit :: Char -> Bool
ilDigit c = c >= '0' && c <= '9'

-- | Double-quoted string literal with ECMA-335 escapes. Control
-- characters without a short escape are refused; non-ASCII rides
-- @\\u@ escapes so the output is pure ASCII.
ilStringLit :: String -> Either String String
ilStringLit s = do
  parts <- mapM ilCharEscape s
  return ("\"" ++ concat parts ++ "\"")

-- | One character of a string literal.
ilCharEscape :: Char -> Either String String
ilCharEscape '"' = Right "\\\""
ilCharEscape '\\' = Right "\\\\"
ilCharEscape '\n' = Right "\\n"
ilCharEscape '\r' = Right "\\r"
ilCharEscape '\t' = Right "\\t"
ilCharEscape c
  | ord c < 32 || ord c == 127 =
      Left "il: control character in string literal"
  | ord c < 128 = Right [c]
  | otherwise = Right (ilUnicodeEscape c)

-- | @\\uXXXX@ (with a surrogate pair above the BMP).
ilUnicodeEscape :: Char -> String
ilUnicodeEscape c
  | ord c < 65536 = "\\u" ++ ilHex4 (ord c)
  | otherwise = "\\u" ++ ilHex4 hi ++ "\\u" ++ ilHex4 lo
  where
    n = ord c - 65536
    hi = 55296 + (n `div` 1024)
    lo = 56320 + (n `mod` 1024)

-- | Four uppercase hex digits (low 16 bits).
ilHex4 :: Int -> String
ilHex4 n =
  [ ilHexDigit ((n `div` 4096) `mod` 16)
  , ilHexDigit ((n `div` 256) `mod` 16)
  , ilHexDigit ((n `div` 16) `mod` 16)
  , ilHexDigit (n `mod` 16)
  ]

-- | One uppercase hex digit.
ilHexDigit :: Int -> Char
ilHexDigit d
  | d >= 0 && d <= 9 = toEnum (ord '0' + d)
  | d >= 10 && d <= 15 = toEnum (ord 'A' + d - 10)
  | otherwise = '?'

-- | Comma-joined fragment list.
ilJoin :: String -> [String] -> String
ilJoin _ [] = ""
ilJoin _ [x] = x
ilJoin sep (x : xs) = x ++ sep ++ ilJoin sep xs

-- | Render one CIL type in ilasm syntax.
ilTypeText :: CilType -> Either String String
ilTypeText TVoid = Right "void"
ilTypeText TInt32 = Right "int32"
ilTypeText TInt64 = Right "int64"
ilTypeText TNativeInt = Right "native int"
ilTypeText TFloat32 = Right "float32"
ilTypeText TFloat64 = Right "float64"
ilTypeText TBool = Right "bool"
ilTypeText TChar = Right "char"
ilTypeText TUInt8 = Right "unsigned int8"
ilTypeText TString = Right "string"
ilTypeText TObject = Right "object"
ilTypeText (TClass r) = fmap ("class " ++) (ilTypeRefText r)
ilTypeText (TValueType r) = fmap ("valuetype " ++) (ilTypeRefText r)
ilTypeText (TSzArray t) = fmap (++ "[]") (ilTypeText t)
ilTypeText (TByRef t) = fmap (++ "&") (ilTypeText t)
ilTypeText (TGenericInst t args) = do
  base <- ilGenericBase t
  rendered <- mapM ilTypeText args
  return (base ++ "<" ++ ilJoin ", " rendered ++ ">")
ilTypeText (TMVar w) = Right ("!" ++ show w)

-- | Generic instantiations apply to class and value types only.
ilGenericBase :: CilType -> Either String String
ilGenericBase (TClass r) = fmap ("class " ++) (ilTypeRefText r)
ilGenericBase (TValueType r) = fmap ("valuetype " ++) (ilTypeRefText r)
ilGenericBase _ = Left "il: generic instantiation of scalar type"

-- | Render one type reference: external assemblies ride brackets.
ilTypeRefText :: CilTypeRef -> Either String String
ilTypeRefText r = do
  asm <- case ctrAssembly r of
    Nothing -> Right ""
    Just a -> do
      q <- ilIdent a
      return ("[" ++ q ++ "]")
  ns <- ilIdent (ctrNamespace r)
  nm <- ilIdent (ctrName r)
  case ctrNamespace r of
    [] -> return (asm ++ nm)
    _ -> return (asm ++ ns ++ "." ++ nm)

-- | Every type reference mentioned anywhere in the assembly.
ilTypeRefs :: CilAssembly -> [CilTypeRef]
ilTypeRefs asm = concatMap ilTypeDefRefs (caTypes asm)
  where
    ilTypeDefRefs td =
      tdExtends td : concatMap (ilTypeRefsOf . fldType) (tdFields td)
      ++ concatMap ilMethodRefs (tdMethods td)
    ilMethodRefs m = ilTypeRefsOf (metReturn m)
      ++ concatMap (ilTypeRefsOf . snd) (metParams m)
      ++ concatMap (ilTypeRefsOf . locType) (metLocals m)
      ++ concatMap ilInstrRefs (metBody m)
    ilInstrRefs instr = case instr of
      INewObj site -> [csType site]
      ICall site -> [csType site]
      ICallVirt site -> [csType site]
      ILdftn site -> [csType site]
      ILdFld s -> [frType s]
      ILdFldA s -> [frType s]
      IStFld s -> [frType s]
      ILdSFld s -> [frType s]
      IStSFld s -> [frType s]
      IBox t -> ilTypeRefsOf t
      IUnboxAny t -> ilTypeRefsOf t
      ICastClass t -> ilTypeRefsOf t
      IIsInst t -> ilTypeRefsOf t
      INewArr t -> ilTypeRefsOf t
      ILdElemA t -> ilTypeRefsOf t
      IVolatile inner -> ilInstrRefs inner
      ITail inner -> ilInstrRefs inner
      _ -> []

-- | Type references nested in one CIL type.
ilTypeRefsOf :: CilType -> [CilTypeRef]
ilTypeRefsOf (TClass r) = [r]
ilTypeRefsOf (TValueType r) = [r]
ilTypeRefsOf (TSzArray t) = ilTypeRefsOf t
ilTypeRefsOf (TByRef t) = ilTypeRefsOf t
ilTypeRefsOf (TGenericInst t args) =
  ilTypeRefsOf t ++ concatMap ilTypeRefsOf args
ilTypeRefsOf _ = []

-- | Sorted unique external assembly names referenced anywhere.
ilExternNames :: CilAssembly -> Either String [String]
ilExternNames asm = do
  let names = dedupSortedB3 [a | Just a <- map ctrAssembly (ilTypeRefs asm)]
  mapM_ ilIdent names
  return names

-- | @.assembly extern@ blocks for every referenced assembly.
ilExternTexts :: CilAssembly -> Either String [String]
ilExternTexts asm = do
  names <- ilExternNames asm
  quoted <- mapM ilIdent names
  return (map (\q -> ".assembly extern " ++ q ++ "\n{\n}") quoted)

-- | The @.assembly@ identity block with its four-part version.
ilAssemblyHeader :: CilAssembly -> Either String String
ilAssemblyHeader asm = do
  name <- ilIdent (caName asm)
  let ver = caVersion asm
      comps = [verMajor ver, verMinor ver, verBuild ver, verRevision ver]
  mapM_ ilVersionComp comps
  return (".assembly " ++ name ++ "\n{\n  .ver "
    ++ ilJoin ":" (map show comps) ++ "\n}")
  where
    ilVersionComp v
      | v <= 65535 = return ()
      | otherwise = Left "il: assembly version component out of range"

-- | One @.class@ block with its fields and methods.
ilTypeDefText :: CilAssembly -> CilTypeDef -> Either String String
ilTypeDefText asm td = do
  ns <- ilIdent (tdNamespace td)
  nm <- ilIdent (tdName td)
  base <- ilTypeRefText (tdExtends td)
  fields <- mapM ilFieldText (tdFields td)
  methods <- mapM (ilMethodText asm td) (tdMethods td)
  let vis = if tdPublic td then "public" else "private"
      seal = if tdSealed td then " sealed" else ""
      abstr = if tdAbstract td then " abstract" else ""
  return (unlines ([".class " ++ vis ++ " auto ansi" ++ seal ++ abstr
    ++ " " ++ ns ++ "." ++ nm
    , "       extends " ++ base
    , "{"] ++ fields ++ methods ++ ["}"]))

-- | One @.field@ declaration.
ilFieldText :: CilField -> Either String String
ilFieldText f = do
  ty <- case fldType f of
    TVoid -> Left ("il: void field type: " ++ fldName f)
    t -> ilTypeText t
  nm <- ilIdent (fldName f)
  let vis = if fldPublic f then "public" else "private"
      stat = if fldStatic f then " static" else ""
      frozen = if fldInitOnly f then " initonly" else ""
  return ("  .field " ++ vis ++ stat ++ frozen ++ " " ++ ty ++ " " ++ nm)

-- | One @.method@ block with @.maxstack@, typed @.locals init@,
-- and the labelled instruction stream. Native @pinvokeimpl@
-- leaves render as declarations with an empty body.
ilMethodText :: CilAssembly -> CilTypeDef -> CilMethod -> Either String String
ilMethodText asm td m = do
  ret <- ilTypeText (metReturn m)
  name <- ilIdent (metName m)
  params <- mapM ilParamRender (zip [0 ..] (metParams m))
  isEntry <- ilEntryHere asm td m
  let vis = if metPublic m then "public" else "private"
      inst = if metStatic m then "static" else "instance"
      virt = if metVirtual m then " virtual" else ""
      sig = ".method " ++ vis ++ " hidebysig " ++ inst ++ virt ++ " "
        ++ ret ++ " " ++ name ++ "(" ++ ilJoin ", " params ++ ")"
  case metPInvoke m of
    Just _ -> do
      pinvoke <- ilPInvokeText (metPInvoke m)
      case pinvoke of
        Nothing -> Left "il: internal pinvoke rendering"
        Just decl ->
          return (unlines [sig ++ " " ++ decl ++ " cil managed", "{", "}"])
    Nothing -> do
      peak <- ilCheckedPeak m
      lmap <- ilLabelMap (metBody m)
      body <- mapM (ilBodyLine lmap) (metBody m)
      locals <- ilLocalsLine (metLocals m)
      let uco = if metUnmanagedCallersOnly m
            then ["    // unmanagedcallersonly"] else []
          entry = if isEntry then ["    .entrypoint"] else []
          localLines = case locals of
            Nothing -> []
            Just line -> [line]
      return (unlines ([sig ++ " cil managed", "{"]
        ++ entry ++ (("    .maxstack " ++ show peak) : localLines)
        ++ uco ++ body ++ ["}"]))

-- | One rendered parameter; empty names become positional @A_i@.
ilParamRender :: (Int, (String, CilType)) -> Either String String
ilParamRender (i, (nm, ty)) = do
  t <- case ty of
    TVoid -> Left "il: void parameter type"
    _ -> ilTypeText ty
  n <- case nm of
    [] -> Right ("A_" ++ show i)
    _ -> ilIdent nm
  return (t ++ " " ++ n)

-- | The typed @.locals init@ line, or nothing for a locals-free body.
ilLocalsLine :: [CilLocal] -> Either String (Maybe String)
ilLocalsLine [] = return Nothing
ilLocalsLine ls = do
  rendered <- mapM ilLocalRender (zip [0 ..] ls)
  return (Just ("    .locals init (" ++ ilJoin ", " rendered ++ ")"))

-- | One typed local with its positional name.
ilLocalRender :: (Int, CilLocal) -> Either String String
ilLocalRender (i, loc) = do
  t <- case locType loc of
    TVoid -> Left "il: void local type"
    _ -> ilTypeText (locType loc)
  case locType loc of
    TByRef _
      | locPinned loc -> Right (t ++ " pinned V_" ++ show i)
      | otherwise -> Right (t ++ " V_" ++ show i)
    _
      | locPinned loc -> Left "il: pinned non-byref local"
      | otherwise -> Right (t ++ " V_" ++ show i)

-- | Native leaf declaration: @pinvokeimpl("mod" as "entry" ...)@.
-- Charset and calling convention decode from the ECMA-335 II.23.1.8
-- @PInvokeMap@ bits without bit operations.
ilPInvokeText :: Maybe CilPInvoke -> Either String (Maybe String)
ilPInvokeText Nothing = return Nothing
ilPInvokeText (Just decl) = do
  lib <- ilStringLit (piModule decl)
  entry <- ilStringLit (piEntry decl)
  charset <- case ((fromIntegral (piFlags decl) :: Int) `div` 2) `mod` 4 of
    0 -> Right ""
    1 -> Right "ansi "
    2 -> Right "unicode "
    3 -> Right "auto "
    _ -> Left "il: internal charset decoding"
  conv <- case ((fromIntegral (piFlags decl) :: Int) `div` 256) `mod` 8 of
    1 -> Right "winapi"
    2 -> Right "cdecl"
    3 -> Right "stdcall"
    4 -> Right "thiscall"
    5 -> Right "fastcall"
    _ -> Left "il: unknown pinvoke calling convention"
  return (Just ("pinvokeimpl(" ++ lib ++ " as " ++ entry
    ++ " " ++ charset ++ conv ++ ")"))

-- | One body line: labels at column zero, instructions indented.
ilBodyLine :: Map.Map String Int -> CilInstr -> Either String String
ilBodyLine lmap instr = case instr of
  ILabel (Label n) -> case Map.lookup n lmap of
    Nothing -> Left "il: internal label error"
    Just i -> Right (ilLabelName i ++ ":")
  _ -> do
    text <- ilInstrText lmap instr
    return ("    " ++ text)

-- | Deterministic label spelling from definition order.
ilLabelName :: Int -> String
ilLabelName i = "L" ++ show i

-- | Label definition order; duplicates are refused.
ilLabelMap :: [CilInstr] -> Either String (Map.Map String Int)
ilLabelMap = go 0 Map.empty
  where
    go :: Int -> Map.Map String Int -> [CilInstr] -> Either String (Map.Map String Int)
    go _ acc [] = Right acc
    go idx acc (ILabel (Label n) : rest)
      | Map.member n acc = Left ("il: duplicate label: " ++ n)
      | otherwise = go idx (Map.insert n idx acc) rest
    go idx acc (_ : rest) = go (idx + 1) acc rest

-- | Render one instruction (labels handled in 'ilBodyLine').
ilInstrText :: Map.Map String Int -> CilInstr -> Either String String
ilInstrText lmap instr = case instr of
  ILabel (Label n) -> case Map.lookup n lmap of
    Nothing -> Left "il: internal label error"
    Just i -> Right (ilLabelName i ++ ":")
  INop -> Right "nop"
  ILdcI4 v -> Right ("ldc.i4 " ++ show v)
  ILdcI8 v -> Right ("ldc.i8 " ++ show v)
  ILdcR4 f
    | isNaN f || isInfinite f -> Left "il: non-finite float32 constant"
    | otherwise -> Right ("ldc.r4 " ++ show f)
  ILdcR8 d
    | isNaN d || isInfinite d -> Left "il: non-finite float64 constant"
    | otherwise -> Right ("ldc.r8 " ++ show d)
  ILdStr s -> fmap ("ldstr " ++) (ilStringLit s)
  ILdNull -> Right "ldnull"
  ILdArg v -> Right ("ldarg " ++ show v)
  ILdLoc v -> Right ("ldloc " ++ show v)
  IStLoc v -> Right ("stloc " ++ show v)
  IStArg v -> Right ("starg " ++ show v)
  ILdArgA v -> Right ("ldarga " ++ show v)
  ILdLocA v -> Right ("ldloca " ++ show v)
  ILdInd k -> Right (ilIndLoad k)
  IStInd k -> Right (ilIndStore k)
  ILdFld s -> fmap ("ldfld " ++) (ilFieldRefText s)
  ILdFldA s -> fmap ("ldflda " ++) (ilFieldRefText s)
  IStFld s -> fmap ("stfld " ++) (ilFieldRefText s)
  ILdSFld s -> fmap ("ldsfld " ++) (ilFieldRefText s)
  IStSFld s -> fmap ("stsfld " ++) (ilFieldRefText s)
  INewObj site -> fmap ("newobj " ++) (ilCtorText site)
  ICall site -> fmap ("call " ++) (ilMethodRefText site)
  ICallVirt site -> fmap ("callvirt " ++) (ilMethodRefText site)
  ILdftn site -> fmap ("ldftn " ++) (ilMethodRefText site)
  IRet -> Right "ret"
  IAdd -> Right "add"
  ISub -> Right "sub"
  IMul -> Right "mul"
  IAddOvf -> Right "add.ovf"
  ISubOvf -> Right "sub.ovf"
  IMulOvf -> Right "mul.ovf"
  IAddOvfUn -> Right "add.ovf.un"
  ISubOvfUn -> Right "sub.ovf.un"
  IMulOvfUn -> Right "mul.ovf.un"
  IDiv -> Right "div"
  IDivUn -> Right "div.un"
  IRem -> Right "rem"
  IRemUn -> Right "rem.un"
  IAnd -> Right "and"
  IOr -> Right "or"
  IXor -> Right "xor"
  IShl -> Right "shl"
  IShr -> Right "shr"
  IShrUn -> Right "shr.un"
  INeg -> Right "neg"
  INot -> Right "not"
  ICeq -> Right "ceq"
  ICgt -> Right "cgt"
  ICgtUn -> Right "cgt.un"
  IClt -> Right "clt"
  ICltUn -> Right "clt.un"
  IConv k -> Right (ilConvText k)
  IBr t -> fmap ("br " ++) (ilBranch lmap t)
  IBrTrue t -> fmap ("brtrue " ++) (ilBranch lmap t)
  IBrFalse t -> fmap ("brfalse " ++) (ilBranch lmap t)
  IBeq t -> fmap ("beq " ++) (ilBranch lmap t)
  IBge t -> fmap ("bge " ++) (ilBranch lmap t)
  IBgeUn t -> fmap ("bge.un " ++) (ilBranch lmap t)
  IBgt t -> fmap ("bgt " ++) (ilBranch lmap t)
  IBgtUn t -> fmap ("bgt.un " ++) (ilBranch lmap t)
  IBle t -> fmap ("ble " ++) (ilBranch lmap t)
  IBleUn t -> fmap ("ble.un " ++) (ilBranch lmap t)
  IBlt t -> fmap ("blt " ++) (ilBranch lmap t)
  IBltUn t -> fmap ("blt.un " ++) (ilBranch lmap t)
  IBneUn t -> fmap ("bne.un " ++) (ilBranch lmap t)
  ISwitch ls -> do
    names <- mapM (ilBranch lmap) ls
    return ("switch (" ++ ilJoin ", " names ++ ")")
  IDup -> Right "dup"
  IPop -> Right "pop"
  IBox t -> do
    _ <- ilBoxable t "box"
    fmap ("box " ++) (ilTypeText t)
  IUnboxAny t -> do
    _ <- ilBoxable t "unbox.any"
    fmap ("unbox.any " ++) (ilTypeText t)
  ICastClass t -> do
    _ <- ilBoxable t "castclass"
    fmap ("castclass " ++) (ilTypeText t)
  IIsInst t -> do
    _ <- ilBoxable t "isinst"
    fmap ("isinst " ++) (ilTypeText t)
  INewArr t -> fmap ("newarr " ++) (ilArrElem t "newarr")
  ILdLen -> Right "ldlen"
  ILdElemA t -> fmap ("ldelema " ++) (ilArrElem t "ldelema")
  ILdElem k -> Right (ilElemLoad k)
  IStElem k -> Right (ilElemStore k)
  IThrow -> Right "throw"
  IVolatile inner -> fmap ("volatile.\n    " ++) (ilInstrText lmap inner)
  ITail inner -> fmap ("tail. " ++) (ilInstrText lmap inner)

-- | Only object-like types convert through box\/cast\/isinst.
ilBoxable :: CilType -> String -> Either String ()
ilBoxable TVoid op = Left ("il: " ++ op ++ " of void")
ilBoxable _ _ = return ()

-- | Array creations address non-void element types.
ilArrElem :: CilType -> String -> Either String String
ilArrElem TVoid op = Left ("il: " ++ op ++ " of void")
ilArrElem t _ = ilTypeText t

-- | One branch target through the label map.
ilBranch :: Map.Map String Int -> Label -> Either String String
ilBranch lmap (Label t) = case Map.lookup t lmap of
  Nothing -> Left ("il: unknown label: " ++ t)
  Just i -> Right (ilLabelName i)

-- | Indirect load spellings.
ilIndLoad :: IndKind -> String
ilIndLoad IndI1 = "ldind.i1"
ilIndLoad IndU1 = "ldind.u1"
ilIndLoad IndI2 = "ldind.i2"
ilIndLoad IndU2 = "ldind.u2"
ilIndLoad IndI4 = "ldind.i4"
ilIndLoad IndU4 = "ldind.u4"
ilIndLoad IndI8 = "ldind.i8"
ilIndLoad IndI = "ldind.i"
ilIndLoad IndR4 = "ldind.r4"
ilIndLoad IndR8 = "ldind.r8"
ilIndLoad IndRef = "ldind.ref"

-- | Indirect store spellings.
ilIndStore :: IndKind -> String
ilIndStore IndI1 = "stind.i1"
ilIndStore IndU1 = "stind.u1"
ilIndStore IndI2 = "stind.i2"
ilIndStore IndU2 = "stind.u2"
ilIndStore IndI4 = "stind.i4"
ilIndStore IndU4 = "stind.u4"
ilIndStore IndI8 = "stind.i8"
ilIndStore IndI = "stind.i"
ilIndStore IndR4 = "stind.r4"
ilIndStore IndR8 = "stind.r8"
ilIndStore IndRef = "stind.ref"

-- | Array element load spellings.
ilElemLoad :: ElemKind -> String
ilElemLoad ElemI1 = "ldelem.i1"
ilElemLoad ElemU1 = "ldelem.u1"
ilElemLoad ElemI2 = "ldelem.i2"
ilElemLoad ElemU2 = "ldelem.u2"
ilElemLoad ElemI4 = "ldelem.i4"
ilElemLoad ElemU4 = "ldelem.u4"
ilElemLoad ElemI8 = "ldelem.i8"
ilElemLoad ElemR4 = "ldelem.r4"
ilElemLoad ElemR8 = "ldelem.r8"
ilElemLoad ElemRef = "ldelem.ref"
ilElemLoad ElemI = "ldelem.i"

-- | Array element store spellings.
ilElemStore :: ElemKind -> String
ilElemStore ElemI1 = "stelem.i1"
ilElemStore ElemU1 = "stelem.u1"
ilElemStore ElemI2 = "stelem.i2"
ilElemStore ElemU2 = "stelem.u2"
ilElemStore ElemI4 = "stelem.i4"
ilElemStore ElemU4 = "stelem.u4"
ilElemStore ElemI8 = "stelem.i8"
ilElemStore ElemR4 = "stelem.r4"
ilElemStore ElemR8 = "stelem.r8"
ilElemStore ElemRef = "stelem.ref"
ilElemStore ElemI = "stelem.i"

-- | Conversion spellings (unchecked only, per the Day-1 model).
ilConvText :: ConvKind -> String
ilConvText ConvI1 = "conv.i1"
ilConvText ConvU1 = "conv.u1"
ilConvText ConvI2 = "conv.i2"
ilConvText ConvU2 = "conv.u2"
ilConvText ConvI4 = "conv.i4"
ilConvText ConvU4 = "conv.u4"
ilConvText ConvI8 = "conv.i8"
ilConvText ConvU8 = "conv.u8"
ilConvText ConvR4 = "conv.r4"
ilConvText ConvR8 = "conv.r8"
ilConvText ConvRUn = "conv.r.un"
ilConvText ConvOvfI4 = "conv.ovf.i4"
ilConvText ConvOvfU4 = "conv.ovf.u4"
ilConvText ConvOvfI8 = "conv.ovf.i8"
ilConvText ConvOvfU8 = "conv.ovf.u8"
ilConvText ConvOvfI4Un = "conv.ovf.i4.un"
ilConvText ConvOvfU4Un = "conv.ovf.u4.un"
ilConvText ConvOvfI8Un = "conv.ovf.i8.un"
ilConvText ConvOvfU8Un = "conv.ovf.u8.un"

-- | Field reference: @type [asm]ns.T::name@.
ilFieldRefText :: FieldRefSite -> Either String String
ilFieldRefText s = do
  ty <- case frFieldType s of
    TVoid -> Left "il: void field reference type"
    t -> ilTypeText t
  tr <- ilTypeRefText (frType s)
  nm <- ilIdent (frName s)
  return (ty ++ " " ++ tr ++ "::" ++ nm)

-- | Managed method reference with its full signature. Generic
-- instantiations ride angle brackets on the name.
ilMethodRefText :: CallSite -> Either String String
ilMethodRefText site = do
  ret <- ilTypeText (csReturn site)
  typ <- ilTypeRefText (csType site)
  name <- ilIdent (csMethod site)
  params <- mapM ilTypeText (csParams site)
  gen <- case csGenericArgs site of
    [] -> Right ""
    args -> do
      rendered <- mapM ilTypeText args
      return ("<" ++ ilJoin ", " rendered ++ ">")
  let inst = if csHasThis site then "instance " else ""
  return (inst ++ ret ++ " " ++ typ ++ "::" ++ name ++ gen
    ++ "(" ++ ilJoin ", " params ++ ")")

-- | Constructor reference for @newobj@: @instance void T::.ctor(...)@.
ilCtorText :: CallSite -> Either String String
ilCtorText site = do
  case csReturn site of
    TVoid -> return ()
    _ -> Left "il: newobj with non-void return"
  typ <- ilTypeRefText (csType site)
  name <- ilIdent (csMethod site)
  params <- mapM ilTypeText (csParams site)
  gen <- case csGenericArgs site of
    [] -> Right ""
    _ -> Left "il: generic newobj"
  return ("instance void " ++ typ ++ "::" ++ name ++ gen
    ++ "(" ++ ilJoin ", " params ++ ")")

-- Note [CIL Stack Metadata]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- 'ilCheckedPeak' proves one method's abstract stack balance, and
-- it refuses a pinned @metMaxStack@ that disagrees with the
-- computed peak. What it never gated was the pin itself: a
-- negative pin, or one above the fat header's two-byte @MaxStack@
-- field, surfaced only as a generic mismatch (or, at emission, as
-- a silently truncated field). 'checkCilStackMetadata' is the
-- assembly-wide IL-layer gate the resume door
-- ("ClrFromMstg") runs next to the RTS-hook census: every managed
-- method's pin must lie in @0..65535@ and agree with its computed
-- peak via 'ilCheckedPeak'. PInvoke leaves carry no body, so
-- they skip the balance proof by construction -- but a pin they
-- nevertheless carry is still range-checked (see Note [PInvoke
-- Pin Range]).

-- | Assembly-wide stack-metadata gate (see Note [CIL Stack
-- Metadata]): every managed method's pinned @metMaxStack@, when
-- present, fits the two-byte header field, and its abstract stack
-- balances with the pin agreeing.
checkCilStackMetadata :: CilAssembly -> Either String ()
checkCilStackMetadata asm = mapM_ checkTypeDef (caTypes asm)
  where
    checkTypeDef :: CilTypeDef -> Either String ()
    checkTypeDef td = mapM_ checkMethod (tdMethods td)
    checkMethod :: CilMethod -> Either String ()
    checkMethod m = do
      -- See Note [PInvoke Pin Range]: the pin range gate runs for
      -- every method, PInvoke leaves included; only the balance
      -- proof is managed-only.
      case metMaxStack m of
        Just pin
          | pin < 0 || pin > 65535 ->
              Left ("il: pinned maxstack out of range in " ++ metName m
                ++ ": " ++ show pin ++ " (want 0..65535)")
        _ -> Right ()
      case metPInvoke m of
        Just _ -> Right ()
        Nothing -> ilCheckedPeak m >> Right ()

-- Note [PInvoke Pin Range]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkCilStackMetadata' used to range-check a pinned
-- @metMaxStack@ only on managed methods: the PInvoke case
-- returned before the gate, so a PInvoke leaf carrying an
-- out-of-range (or negative) pin passed the assembly-wide
-- metadata gate cleanly even though no two-byte fat-header
-- field could ever hold that pin. PInvoke leaves still skip
-- the balance proof (they carry no body), but the pin range
-- now runs first for every method shape.

-- | Checked peak for one method: computed height agrees with a
-- pinned @.maxstack@ and fits the two-byte header field.
ilCheckedPeak :: CilMethod -> Either String Int
ilCheckedPeak m = do
  peak <- ilStackPeak m
  case metMaxStack m of
    Just h
      | h == peak -> return ()
      | otherwise -> Left ("il: maxstack mismatch in " ++ metName m)
    Nothing -> return ()
  when (peak > 65535) (Left ("il: maxstack overflow in " ++ metName m))
  return peak

-- | Fail-closed evaluation-stack peak for one method body: stack
-- underflow, a @ret@ carrying the wrong height, an unbalanced join,
-- or a bad branch target is @Left@. Mirrors the binary writer's
-- worklist discipline over the same per-instruction effects, so a
-- peak computed here agrees with the encoded method header.
ilStackPeak :: CilMethod -> Either String Int
ilStackPeak m = do
  let (defs, real) = ilStripLabels (metBody m)
  when (null real) (Left "il: empty method body")
  let n = length real
      arr = Map.fromDistinctAscList (zip [0 ..] real)
      hasRet = case metReturn m of
        TVoid -> False
        _ -> True
  ilFlow arr defs n hasRet (Map.singleton 0 0) [0] 0
  where
    ilFlow :: Map.Map Int CilInstr -> Map.Map String Int -> Int -> Bool
      -> Map.Map Int Int -> [Int] -> Int -> Either String Int
    ilFlow arr defs n hasRet depths work peak = case work of
      [] -> Right peak
      (idx : rest)
        | idx < 0 || idx >= n -> Left "il: bad branch target"
        | otherwise -> case Map.lookup idx depths of
            Nothing -> ilFlow arr defs n hasRet depths rest peak
            Just depth -> case Map.lookup idx arr of
              Nothing -> Left "il: internal instruction index"
              Just instr -> do
                let (pops, pushes, ends) = ilEffect instr
                when (depth < pops) (Left "il: stack underflow")
                let after = depth - pops
                    peak' = max peak (after + pushes)
                case instr of
                  IRet
                    | after == (if hasRet then 1 else 0) ->
                        ilFlow arr defs n hasRet depths rest peak'
                    | otherwise -> Left "il: stack mismatch at ret"
                  IThrow -> ilFlow arr defs n hasRet depths rest peak'
                  IBr (Label t) ->
                    ilJump arr defs n hasRet depths rest peak' t after
                  IBrTrue (Label t) ->
                    ilBranch2 arr defs n hasRet depths rest peak' idx t after
                  IBrFalse (Label t) ->
                    ilBranch2 arr defs n hasRet depths rest peak' idx t after
                  IBeq (Label t) ->
                    ilBranch2 arr defs n hasRet depths rest peak' idx t after
                  IBge (Label t) ->
                    ilBranch2 arr defs n hasRet depths rest peak' idx t after
                  IBgeUn (Label t) ->
                    ilBranch2 arr defs n hasRet depths rest peak' idx t after
                  IBgt (Label t) ->
                    ilBranch2 arr defs n hasRet depths rest peak' idx t after
                  IBgtUn (Label t) ->
                    ilBranch2 arr defs n hasRet depths rest peak' idx t after
                  IBle (Label t) ->
                    ilBranch2 arr defs n hasRet depths rest peak' idx t after
                  IBleUn (Label t) ->
                    ilBranch2 arr defs n hasRet depths rest peak' idx t after
                  IBlt (Label t) ->
                    ilBranch2 arr defs n hasRet depths rest peak' idx t after
                  IBltUn (Label t) ->
                    ilBranch2 arr defs n hasRet depths rest peak' idx t after
                  IBneUn (Label t) ->
                    ilBranch2 arr defs n hasRet depths rest peak' idx t after
                  ISwitch ls -> do
                    (d1, w1) <- ilMergeFall n (idx + 1) after depths rest
                    (d2, w2) <- ilMergeLabels defs ls after d1 w1
                    ilFlow arr defs n hasRet d2 w2 peak'
                  _
                    | ends -> ilFlow arr defs n hasRet depths rest peak'
                    | otherwise -> do
                        (d1, w1) <- ilMergeFall n (idx + 1) (after + pushes)
                          depths rest
                        ilFlow arr defs n hasRet d1 w1 peak'
    ilJump arr defs n hasRet depths work peak' t d = do
      (d1, w1) <- ilMergeTarget defs t d depths work
      ilFlow arr defs n hasRet d1 w1 peak'
    ilBranch2 arr defs n hasRet depths work peak' idx t d = do
      (d1, w1) <- ilMergeFall n (idx + 1) d depths work
      (d2, w2) <- ilMergeTarget defs t d d1 w1
      ilFlow arr defs n hasRet d2 w2 peak'

-- | Merge the fall-through edge: past-the-end is refused.
ilMergeFall :: Int -> Int -> Int -> Map.Map Int Int -> [Int]
  -> Either String (Map.Map Int Int, [Int])
ilMergeFall n target d depths work
  | target >= n = Left "il: fall-through past last instruction"
  | otherwise = ilMergeAt target d depths work

-- | Merge one named label edge: unknown labels are refused.
ilMergeTarget :: Map.Map String Int -> String -> Int
  -> Map.Map Int Int -> [Int]
  -> Either String (Map.Map Int Int, [Int])
ilMergeTarget defs t d depths work = case Map.lookup t defs of
  Nothing -> Left "il: unknown label"
  Just ti -> ilMergeAt ti d depths work

-- | Merge a list of label edges (switch dispatch).
ilMergeLabels :: Map.Map String Int -> [Label] -> Int
  -> Map.Map Int Int -> [Int]
  -> Either String (Map.Map Int Int, [Int])
ilMergeLabels _ [] _ ds w = Right (ds, w)
ilMergeLabels defs (Label t : ts) d ds w = do
  (ds1, w1) <- ilMergeTarget defs t d ds w
  ilMergeLabels defs ts d ds1 w1

-- | Join one edge: a second arrival with a different depth is an
-- unbalanced stack and is refused.
ilMergeAt :: Int -> Int -> Map.Map Int Int -> [Int]
  -> Either String (Map.Map Int Int, [Int])
ilMergeAt target d ds w = case Map.lookup target ds of
  Nothing -> Right (Map.insert target d ds, target : w)
  Just d0
    | d0 == d -> Right (ds, w)
    | otherwise -> Left "il: unbalanced stack at merge"

-- | Label-stripped body with definition order, mirroring the
-- binary writer's layout pass.
ilStripLabels :: [CilInstr] -> (Map.Map String Int, [CilInstr])
ilStripLabels = go 0 Map.empty []
  where
    go :: Int -> Map.Map String Int -> [CilInstr] -> [CilInstr]
      -> (Map.Map String Int, [CilInstr])
    go _ defs acc [] = (defs, reverse acc)
    go idx defs acc (ILabel (Label n) : rest) =
      go idx (Map.insert n idx defs) acc rest
    go idx defs acc (instr : rest) = go (idx + 1) defs (instr : acc) rest

-- | Per-instruction stack effect @(pops, pushes, terminal)@,
-- mirroring the binary writer over the same instruction set.
ilEffect :: CilInstr -> (Int, Int, Bool)
ilEffect instr = case instr of
  ILabel _ -> (0, 0, False)
  INop -> (0, 0, False)
  ILdcI4 _ -> (0, 1, False)
  ILdcI8 _ -> (0, 1, False)
  ILdcR4 _ -> (0, 1, False)
  ILdcR8 _ -> (0, 1, False)
  ILdStr _ -> (0, 1, False)
  ILdNull -> (0, 1, False)
  ILdArg _ -> (0, 1, False)
  ILdLoc _ -> (0, 1, False)
  IStLoc _ -> (1, 0, False)
  IStArg _ -> (1, 0, False)
  ILdArgA _ -> (0, 1, False)
  ILdLocA _ -> (0, 1, False)
  ILdInd _ -> (1, 1, False)
  IStInd _ -> (2, 0, False)
  ILdFld _ -> (1, 1, False)
  ILdFldA _ -> (1, 1, False)
  IStFld _ -> (2, 0, False)
  ILdSFld _ -> (0, 1, False)
  IStSFld _ -> (1, 0, False)
  INewObj site -> (length (csParams site), 1, False)
  ICall site -> (ilCallPops site, ilCallPushes site, False)
  ICallVirt site -> (ilCallPops site, ilCallPushes site, False)
  ILdftn _ -> (0, 1, False)
  IRet -> (0, 0, True)
  IAdd -> (2, 1, False)
  ISub -> (2, 1, False)
  IMul -> (2, 1, False)
  IAddOvf -> (2, 1, False)
  ISubOvf -> (2, 1, False)
  IMulOvf -> (2, 1, False)
  IAddOvfUn -> (2, 1, False)
  ISubOvfUn -> (2, 1, False)
  IMulOvfUn -> (2, 1, False)
  IDiv -> (2, 1, False)
  IDivUn -> (2, 1, False)
  IRem -> (2, 1, False)
  IRemUn -> (2, 1, False)
  IAnd -> (2, 1, False)
  IOr -> (2, 1, False)
  IXor -> (2, 1, False)
  IShl -> (2, 1, False)
  IShr -> (2, 1, False)
  IShrUn -> (2, 1, False)
  INeg -> (1, 1, False)
  INot -> (1, 1, False)
  ICeq -> (2, 1, False)
  ICgt -> (2, 1, False)
  ICgtUn -> (2, 1, False)
  IClt -> (2, 1, False)
  ICltUn -> (2, 1, False)
  IConv _ -> (1, 1, False)
  IBr _ -> (0, 0, True)
  IBrTrue _ -> (1, 0, False)
  IBrFalse _ -> (1, 0, False)
  IBeq _ -> (2, 0, False)
  IBge _ -> (2, 0, False)
  IBgeUn _ -> (2, 0, False)
  IBgt _ -> (2, 0, False)
  IBgtUn _ -> (2, 0, False)
  IBle _ -> (2, 0, False)
  IBleUn _ -> (2, 0, False)
  IBlt _ -> (2, 0, False)
  IBltUn _ -> (2, 0, False)
  IBneUn _ -> (2, 0, False)
  ISwitch _ -> (1, 0, False)
  IDup -> (1, 2, False)
  IPop -> (1, 0, False)
  IBox _ -> (1, 1, False)
  IUnboxAny _ -> (1, 1, False)
  ICastClass _ -> (1, 1, False)
  IIsInst _ -> (1, 1, False)
  INewArr _ -> (1, 1, False)
  ILdLen -> (1, 1, False)
  ILdElemA _ -> (2, 1, False)
  ILdElem _ -> (2, 1, False)
  IStElem _ -> (3, 0, False)
  IThrow -> (1, 0, True)
  IVolatile inner -> ilEffect inner
  ITail inner -> ilEffect inner
  where
    ilCallPops :: CallSite -> Int
    ilCallPops site = length (csParams site)
      + (if csHasThis site then 1 else 0)
    ilCallPushes :: CallSite -> Int
    ilCallPushes site = case csReturn site of
      TVoid -> 0
      _ -> 1

-- ------------------------------------------------- Tail parity + SEH text
--
-- Note [ADT Switch Dispatch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'lowerDataCase' dispatches a tagged sum by its @ConData.tag@: when
-- the arm tags form a dense contiguous range (any base, any arm
-- order; planned by 'denseSwitch' in "CilAst"), the tag minus the
-- range base rides one @ISwitch@ instead of a @beq@ chain -- @switch@
-- pops the tag once and falls through to the default branch for
-- out-of-range tags, so the merge discipline is unchanged. Sparse
-- tags (hand-built JSTG, @dataToTag#@ scrutinees) keep the per-tag
-- compare chain, which tolerates gaps the dense switch cannot name.
-- Dense primitive literal cases ('lowerPrimCase'), integer-tagged
-- algebraic cases, and multi-alternative unboxed sums
-- ('multiSumLower', see Note [Multi-Alt Unboxed Sums]) ride the same
-- one-@switch@ dispatch; a 64-bit scrutinee first range-guards
-- @[base,base+n)@ to the default so no wrapping conversion can alias
-- a large tag. Duplicated arm tags refuse closed in every dispatch
-- (an unreachable duplicate is invalid input, never first-wins).
--
-- Note [Tail Call Parity]
-- ~~~~~~~~~~~~~~~~~~~~~~~
-- The binary prefix and the text prefix must agree exactly: a
-- 'ITail' renders (and encodes) only as @tail. call@/@tail. callvirt@
-- in method-terminal position -- immediately before @ret@, with the
-- callee return type equal to the method return type and nothing but
-- the call arguments on the stack. 'checkIlTailParity' enforces that
-- shape over the label-stripped body; 'checkIlAssembly' runs it, so
-- 'renderIl' refuses a stray or non-terminal @tail.@ instead of
-- emitting text the verifier would reject. A @tail.@ prefix inside a
-- protected region is refused by 'checkIlTryCatch' (ECMA-335 III:
-- @tail.@ is not permitted in a try handler or filter).
--
-- Note [IL Protected Regions]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'CilAst' deliberately models no SEH (handler state lives on the
-- explicit Haskell @Fiber@ stack for the binary path), so protected
-- regions are a text-emission construct of this module:
-- 'IlTryCatch' bundles a try body, a catch type, a catch body, and
-- the unified result type, and 'renderIlTryCatch' emits the ilasm
-- protected-region spelling
-- @try { ... } catch [mscorlib]System.Exception { ... }@ (with
-- @leave@ exits to a fresh end label). 'mkIlAsyncCatch' is the
-- async-action/handler spelling of the same region (the @catch#@
-- shape: run the action, deliver a thrown exception to the handler).
-- 'checkIlTryCatch' is the structural stack-balance verifier for a
-- region: the try body is entered at the region entry depth and must
-- leave exactly the result arity above it, the catch body is entered
-- at depth 1 (the exception object, ECMA-335 III handler entry) and
-- must leave exactly the result arity, branches may target only
-- labels defined inside their own fragment, and @ret@/@tail.@ are
-- refused inside fragments. A region whose try body has no reachable
-- fallthrough (every path throws) needs no leave edge and skips the
-- try-exit depth check. Regions nest through 'IlBody'.
--
-- | The catch type of an async/catch region: @[mscorlib]System.Exception@.
mscorlibExceptionRef :: CilTypeRef
mscorlibExceptionRef = mscorlibRef "System" "Exception"

-- | A protected-region body: a flat instruction fragment, or one
-- nested try/catch region (see Note [IL Protected Regions]).
data IlBody
  = IlInstrs [CilInstr]
  | IlTryCatchBody IlTryCatch
  deriving (Eq, Show)

-- | One @try ... catch T { ... }@ region with its unified result type.
data IlTryCatch = IlTryCatch
  { iltcTry :: IlBody
  , iltcCatchType :: CilTypeRef
  , iltcCatch :: IlBody
  , iltcResult :: CilType
  } deriving (Eq, Show)

-- | Build a region catching @[mscorlib]System.Exception@ from flat
-- try and catch instruction fragments.
mkIlTryCatch :: [CilInstr] -> [CilInstr] -> CilType -> IlTryCatch
mkIlTryCatch tryBody catchBody result = IlTryCatch
  (IlInstrs tryBody) mscorlibExceptionRef (IlInstrs catchBody) result

-- | Build an async-action/handler region (the @catch#@ shape): the
-- try body is the action, the catch body is the handler, entered
-- with the thrown exception on the stack.
mkIlAsyncCatch :: [CilInstr] -> [CilInstr] -> CilType -> IlTryCatch
mkIlAsyncCatch = mkIlTryCatch

-- | Result arity on the evaluation stack: 0 for @void@, 1 otherwise.
ilResultArity :: CilType -> Int
ilResultArity TVoid = 0
ilResultArity _ = 1

-- | Tail-prefix parity gate for one method body (see Note [Tail Call
-- Parity]): every 'ITail' wraps a call/callvirt in terminal position
-- with a matching return type and an argument-only stack.
checkIlTailParity :: CilMethod -> Either String ()
checkIlTailParity m = go (snd (ilStripLabels (metBody m)))
  where
    go [] = return ()
    go (ITail inner : rest) = do
      site <- case inner of
        ICall s -> return s
        ICallVirt s -> return s
        _ -> Left ("il: tail. prefix on non-call in " ++ metName m)
      case rest of
        (IRet : _) -> return ()
        _ -> Left ("il: tail. call not immediately before ret in "
          ++ metName m)
      when (csReturn site /= metReturn m)
        (Left ("il: tail. call return mismatch in " ++ metName m))
      go rest
    go (_ : rest) = go rest

-- | Structural stack-balance check for one protected region; returns
-- the region stack peak (see Note [IL Protected Regions]).
checkIlTryCatch :: IlTryCatch -> Either String Int
checkIlTryCatch region = do
  _ <- ilTypeRefText (iltcCatchType region)
  (mExit, peak) <- ilBodyFlow 0 (IlTryCatchBody region)
  when (mExit /= Just (ilResultArity (iltcResult region)))
    (Left "il: protected region exit depth mismatch")
  return peak

-- | Flow one body at @entry@ depth; returns @(reachable exit depth,
-- peak)@. 'Nothing' means no reachable fallthrough (every path
-- throws). A nested region's catch body is entered at depth 1
-- regardless of the enclosing depth, and a region with a reachable
-- try fallthrough exits at @entry + arity@.
ilBodyFlow :: Int -> IlBody -> Either String (Maybe Int, Int)
ilBodyFlow entry body = case body of
  IlInstrs instrs -> ilFragmentExit entry instrs
  IlTryCatchBody region -> do
    _ <- ilTypeRefText (iltcCatchType region)
    let arity = ilResultArity (iltcResult region)
    (mTryExit, tryPeak) <- ilBodyFlow entry (iltcTry region)
    case mTryExit of
      Just d | d /= entry + arity ->
        Left "il: try body exit depth mismatch"
      _ -> return ()
    (mCatchExit, catchPeak) <- ilBodyFlow 1 (iltcCatch region)
    case mCatchExit of
      Just d | d /= arity -> Left "il: catch body exit depth mismatch"
      _ -> return ()
    return (Just (entry + arity), max tryPeak catchPeak)

-- | Fragment flow returning the reachable fallthrough exit depth, if any.
ilFragmentExit :: Int -> [CilInstr] -> Either String (Maybe Int, Int)
ilFragmentExit entry instrs = do
  let (_defs, real) = ilStripLabels instrs
  mapM_ ilFragmentInstrShape real
  ilMVarCellGuard real
  when (null real && entry == 0) (Left "il: empty protected fragment")
  flow (Map.singleton 0 entry) [0] 0 Nothing
  where
    ilFragmentInstrShape :: CilInstr -> Either String ()
    ilFragmentInstrShape instr = case instr of
      IRet -> Left "il: ret inside protected region"
      ITail _ -> Left "il: tail. call inside protected region"
      IVolatile inner -> do
        checkIlAtomicInstr instr
        ilFragmentInstrShape inner
      _ -> checkIlAtomicInstr instr
    flow :: Map.Map Int Int -> [Int] -> Int -> Maybe Int
      -> Either String (Maybe Int, Int)
    flow depths work peak mExit = case work of
      [] -> return (mExit, peak)
      (idx : rest)
        | idx < 0 -> Left "il: bad branch target in protected region"
        | otherwise -> case Map.lookup idx depths of
            Nothing -> flow depths rest peak mExit
            Just depth -> case realAt idx of
              Nothing -> case mExit of
                Nothing -> flow depths rest peak (Just depth)
                Just d
                  | d == depth -> flow depths rest peak mExit
                  | otherwise -> Left "il: protected fragment exit mismatch"
              Just instr -> stepFlow depths rest peak mExit idx depth instr
    realAt :: Int -> Maybe CilInstr
    realAt idx = indexListOrd (snd (ilStripLabels instrs)) idx
    stepFlow :: Map.Map Int Int -> [Int] -> Int -> Maybe Int -> Int -> Int
      -> CilInstr -> Either String (Maybe Int, Int)
    stepFlow depths rest peak mExit idx depth instr =
      let (defs, _) = ilStripLabels instrs
          (pops, pushes, ends) = ilEffect instr
      in if depth < pops
        then Left "il: stack underflow in protected region"
        else
          let after = depth - pops
              peak' = max peak (after + pushes)
          in case instr of
            IThrow -> flow depths rest peak' mExit
            IBr (Label t) -> do
              (d1, w1) <- ilMergeTarget defs t after depths rest
              flow d1 w1 peak' mExit
            ISwitch ls -> do
              (d1, w1) <- ilMergeAt (idx + 1) after depths rest
              (d2, w2) <- ilMergeLabels defs ls after d1 w1
              flow d2 w2 peak' mExit
            IBrTrue (Label t) -> branch2 t peak'
            IBrFalse (Label t) -> branch2 t peak'
            IBeq (Label t) -> branch2 t peak'
            IBge (Label t) -> branch2 t peak'
            IBgeUn (Label t) -> branch2 t peak'
            IBgt (Label t) -> branch2 t peak'
            IBgtUn (Label t) -> branch2 t peak'
            IBle (Label t) -> branch2 t peak'
            IBleUn (Label t) -> branch2 t peak'
            IBlt (Label t) -> branch2 t peak'
            IBltUn (Label t) -> branch2 t peak'
            IBneUn (Label t) -> branch2 t peak'
            _
              | ends -> flow depths rest peak' mExit
              | otherwise -> do
                  (d1, w1) <- ilMergeAt (idx + 1) (after + pushes)
                    depths rest
                  flow d1 w1 peak' mExit
      where
        branch2 :: String -> Int -> Either String (Maybe Int, Int)
        branch2 t peak' = do
          let (defs, _) = ilStripLabels instrs
              (pops, _, _) = ilEffect instr
              after = depth - pops
          (d1, w1) <- ilMergeAt (idx + 1) after depths rest
          (d2, w2) <- ilMergeTarget defs t after d1 w1
          flow d2 w2 peak' mExit

-- | Total ordinal indexing for fragment flow (no partial @(!!)@).
indexListOrd :: [a] -> Int -> Maybe a
indexListOrd xs i = go i xs
  where
    go :: Int -> [a] -> Maybe a
    go _ [] = Nothing
    go 0 (y : _) = Just y
    go k (_ : ys) = if k > 0 then go (k - 1) ys else Nothing

-- | Render one protected region as ilasm @try@/@catch@ text (see
-- Note [IL Protected Regions]); the region is stack-checked first.
renderIlTryCatch :: IlTryCatch -> Either String String
renderIlTryCatch region = do
  _ <- checkIlTryCatch region
  (linesOut, _) <- ilBodyText 0 0 (IlTryCatchBody region)
  return (unlines linesOut)

-- | Render a body at a label/eh counter base; returns lines and the
-- next counter. Fragment labels are offset by @base@ so nested
-- fragments cannot collide in one method text.
ilBodyText :: Int -> Int -> IlBody -> Either String ([String], Int)
ilBodyText base counter body = case body of
  IlInstrs instrs -> do
    lmap0 <- ilLabelMap instrs
    let lmap = Map.map (base +) lmap0
    rendered <- mapM (ilFragmentLine lmap) instrs
    return (rendered, max counter (base + length instrs))
  IlTryCatchBody region -> do
    catchTy <- ilTypeRefText (iltcCatchType region)
    let endName = "Leh" ++ show counter
        ind = "    " 
    (tryLines, c1) <- ilBodyTextOn (counter + 1) (iltcTry region)
    (catchLines, c2) <- ilBodyTextOn (c1 + 1) (iltcCatch region)
    return ( [ ind ++ ".try"
             , ind ++ "{"
             ] ++ tryLines
             ++ [ ind ++ "leave.s " ++ endName
                , ind ++ "}"
                , ind ++ "catch " ++ catchTy
                , ind ++ "{"
                ] ++ catchLines
             ++ [ ind ++ "leave.s " ++ endName
                , ind ++ "}"
                , endName ++ ":"
                , ind ++ "nop"
                ]
             , c2 + 1)
  where
    ilBodyTextOn :: Int -> IlBody -> Either String ([String], Int)
    ilBodyTextOn c b = do
      (ls, c') <- ilBodyText c c b
      return (map ("    " ++) ls, c')

-- | One fragment line inside a protected region.
ilFragmentLine :: Map.Map String Int -> CilInstr -> Either String String
ilFragmentLine lmap instr = case instr of
  ILabel (Label n) -> case Map.lookup n lmap of
    Nothing -> Left "il: internal label error"
    Just i -> Right (ilLabelName i ++ ":")
  _ -> fmap ("    " ++) (ilInstrText lmap instr)

-- ------------------------------------------------- Atomic IL + structured EH
--
-- Note [Atomic IL Fragments and Structured Raise/Catch]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The binary primop paths keep their cooperative carriers
-- ('lowerCatch' walks the explicit catch-frame stack, 'raise#'
-- returns an 'HsExn' carrier, 'casMutVar#' calls the canonical
-- 'GhcMutVar.CompareExchange'): @CilAst@ models no SEH for the
-- binary writer (see Note [IL Protected Regions]), the sim oracle
-- executes the RTS bodies, and INV-STACK-001..005 keep Haskell
-- exception state on the explicit fiber stack, never in CIL SEH.
-- This section adds the structured text-level spellings over the
-- same 'IlTryCatch' regions, plus the atomic fragment spellings a
-- region (or a whole method) may contain, gated fail-closed:
--
-- * 'ilRaiseInstrs' appends @throw@ to a payload fragment (the
--   structured @raise#@ spelling); 'mkIlRaiseCatch' builds the
--   region whose try body is that raise fragment, and
--   'mkIlStructuredCatch' is the general action/handler region (the
--   @catch#@ shape). 'checkIlTryCatch' remains the stack-balance
--   verifier: the try body must leave exactly the result arity
--   (or throw on every path), the catch body is entered at depth 1
--   with the exception object, and unbalanced merges, underflow,
--   outside-fragment labels, @ret@ and @tail.@ inside fragments
--   refuse.
--
-- * Atomic fragments target the RTS cells directly:
--   'ilMutVarAtomicRead'\/'ilMutVarAtomicWrite' are the @volatile.@
--   field lanes of @GhcMutVar.cell@ (acquire load \/ release store,
--   mirroring 'GhcMutVar.Read'\/'Write'); 'ilMutVarCompareExchange'
--   and 'ilMutVarExchange' take the field address (@ldflda cell@)
--   and call @Interlocked.CompareExchange<object>@ \/
--   @Exchange<object>@ with the location first, new value second,
--   comparand last, leaving the previously stored value -- the
--   direct-CIL spelling of @casMutVar#@\/@atomicSwapMutVar#@
--   (stack effect: @mv, addr, new, expected@ at peak 4 over the
--   incoming fragment, returning one object). The four framework
--   callsites mirror the RTS Thunk sites exactly: generic
--   instantiation @<object>@ over the open 'TMVar' 0 definition and
--   a by-reference (@ref@) location parameter -- a by-value
--   declaration resolves to no method on CoreCLR.
--
-- * 'GhcMVar' is a two-field cell (@cell@ + @full@) whose invariant
--   is monitor-mediated in the RTS (see Note [Blocking MVar Takes]
--   in "GhcClrRtsGen"): only the @volatile.@ lanes are fragment-
--   spelled here ('ilMVarAtomicPeek', 'ilMVarAtomicIsEmpty'), and
--   'ilMVarCellGuard' refuses a bare Interlocked CAS\/exchange on
--   the @GhcMVar.cell@ field address -- a cell-only atomic would
--   publish a payload while @full@ still reads empty (or vice
--   versa), silently desyncing the pair. Full\/empty transitions
--   stay with the 'GhcMVar' monitor methods.
--
-- * 'checkIlAtomicInstr'\/'checkIlAtomicInstrs' is the fail-closed
--   gate, wired into 'checkIlMethod' (whole-method rendering via
--   'checkIlAssembly', so 'renderIl' refuses malformed atomic
--   traffic in any emitted assembly, RTS helpers included) and
--   into protected-region fragments ('ilFragmentInstrShape' plus
--   'ilMVarCellGuard' in 'ilFragmentExit'). It refuses: a
--   @volatile.@ prefix on anything but a memory-access instruction
--   (@ldfld@\/@stfld@\/@ldsfld@\/@stsfld@\/@ldind.*@\/@stind.*@ --
--   ECMA-335 admits @volatile.@ only there, never on @call@);
--   any @Interlocked.CompareExchange@\/@Exchange@ or
--   @Volatile.Read@\/@Write@ callsite that is not exactly the
--   canonical generic-<object> by-ref shape (by-value locations
--   die at runtime with @MissingMethodException@); and any other
--   @Interlocked@\/@Volatile@ method name, which this tier does
--   not model. External verification (INV-QUAL-002) runs over the
--   emitted text when @ilasm@\/@ilverify@ are available; the
--   structural stack verifier plus the binary writer's checks are
--   the always-on oracle.

-- | Field site of the 'GhcMutVar' object cell.
mutVarCellSite :: FieldRefSite
mutVarCellSite = FieldRefSite mutVarRef "cell" TObject

-- | Field site of the 'GhcMVar' payload cell.
mvarCellSite :: FieldRefSite
mvarCellSite = FieldRefSite mvarRef "cell" TObject

-- | Field site of the 'GhcMVar' full\/empty flag.
mvarFullSite :: FieldRefSite
mvarFullSite = FieldRefSite mvarRef "full" TInt32

-- | @Interlocked.CompareExchange<object>@: location (@ref object@),
-- new value, comparand; returns the previous value. Mirrors the
-- RTS Thunk claiming site (see Note [Atomic IL Fragments and
-- Structured Raise/Catch]).
ilInterlockedCompareExchangeObj :: CallSite
ilInterlockedCompareExchangeObj = CallSite sysInterlocked "CompareExchange"
  False [TObject] (TMVar 0) [TByRef (TMVar 0), TMVar 0, TMVar 0]

-- | @Interlocked.Exchange<object>@: location (@ref object@), new
-- value; returns the previous value.
ilInterlockedExchangeObj :: CallSite
ilInterlockedExchangeObj = CallSite sysInterlocked "Exchange"
  False [TObject] (TMVar 0) [TByRef (TMVar 0), TMVar 0]

-- | @Volatile.Read<object>@: acquire load of a @ref object@ cell.
ilVolatileReadObj :: CallSite
ilVolatileReadObj = CallSite sysVolatile "Read"
  False [TObject] (TMVar 0) [TByRef (TMVar 0)]

-- | @Volatile.Write<object>@: release store into a @ref object@
-- cell.
ilVolatileWriteObj :: CallSite
ilVolatileWriteObj = CallSite sysVolatile "Write"
  False [TObject] TVoid [TByRef (TMVar 0), TMVar 0]

-- | @MutVar#@ acquire read fragment: @mv@ then @volatile.@ load of
-- the cell (the 'GhcMutVar.Read' lane).
ilMutVarAtomicRead :: [CilInstr] -> [CilInstr]
ilMutVarAtomicRead mvCode =
  mvCode ++ [IVolatile (ILdFld mutVarCellSite)]

-- | @MutVar#@ release write fragment: @mv@, value, then @volatile.@
-- store of the cell (the 'GhcMutVar.Write' lane).
ilMutVarAtomicWrite :: [CilInstr] -> [CilInstr] -> [CilInstr]
ilMutVarAtomicWrite mvCode valCode =
  mvCode ++ valCode ++ [IVolatile (IStFld mutVarCellSite)]

-- | Direct @casMutVar#@ fragment: the cell field address, the new
-- value, then the expected value, into
-- @Interlocked.CompareExchange<object>@; leaves the previously
-- stored value (the winner test is @prev == expected@).
ilMutVarCompareExchange :: [CilInstr] -> [CilInstr] -> [CilInstr]
  -> [CilInstr]
ilMutVarCompareExchange mvCode expectedCode newCode =
  mvCode ++ [ILdFldA mutVarCellSite] ++ newCode ++ expectedCode
  ++ [ICall ilInterlockedCompareExchangeObj]

-- | Direct @atomicSwapMutVar#@ fragment: the cell field address
-- and the new value into @Interlocked.Exchange<object>@; leaves
-- the previously stored value.
ilMutVarExchange :: [CilInstr] -> [CilInstr] -> [CilInstr]
ilMutVarExchange mvCode newCode =
  mvCode ++ [ILdFldA mutVarCellSite] ++ newCode
  ++ [ICall ilInterlockedExchangeObj]

-- | @MVar#@ peek fragment: @volatile.@ load of the payload cell
-- (the 'GhcMVar.Peek' lane; the @full@ flag decides validity).
ilMVarAtomicPeek :: [CilInstr] -> [CilInstr]
ilMVarAtomicPeek mvCode =
  mvCode ++ [IVolatile (ILdFld mvarCellSite)]

-- | @MVar#@ emptiness fragment: @volatile.@ load of the @full@
-- flag (the 'GhcMVar.IsEmpty' lane).
ilMVarAtomicIsEmpty :: [CilInstr] -> [CilInstr]
ilMVarAtomicIsEmpty mvCode =
  mvCode ++ [IVolatile (ILdFld mvarFullSite)]

-- | Structured @raise#@ fragment: push the payload, then @throw@.
-- Every path through the fragment throws, so a region whose try
-- body is exactly this fragment needs no try-exit leave edge (see
-- 'ilBodyFlow').
ilRaiseInstrs :: [CilInstr] -> [CilInstr]
ilRaiseInstrs payloadCode = payloadCode ++ [IThrow]

-- | Build a raise\/catch region: the try body is the structured
-- @raise#@ fragment over @payloadCode@, the catch body is the
-- handler fragment entered with the thrown exception on the stack.
mkIlRaiseCatch :: [CilInstr] -> [CilInstr] -> CilType -> IlTryCatch
mkIlRaiseCatch payloadCode handlerCode result = IlTryCatch
  (IlInstrs (ilRaiseInstrs payloadCode)) mscorlibExceptionRef
  (IlInstrs handlerCode) result

-- | Build a structured action\/handler region (the @catch#@ shape):
-- the try body is the action fragment, the catch body is the
-- handler entered with the thrown exception. Identical in shape to
-- 'mkIlTryCatch'; the name marks the concurrency/exception use,
-- where the action fragment typically carries atomic fragments
-- such as 'ilMutVarCompareExchange'.
mkIlStructuredCatch :: [CilInstr] -> [CilInstr] -> CilType -> IlTryCatch
mkIlStructuredCatch = mkIlTryCatch

-- | Fail-closed atomic gate for one instruction (see Note
-- [Atomic IL Fragments and Structured Raise/Catch]): @volatile.@
-- only on memory accesses, canonical Interlocked\/Volatile
-- signatures only, everything else untouched passes.
checkIlAtomicInstr :: CilInstr -> Either String ()
checkIlAtomicInstr instr = case instr of
  IVolatile inner -> case inner of
    ILdFld _ -> Right ()
    IStFld _ -> Right ()
    ILdSFld _ -> Right ()
    IStSFld _ -> Right ()
    ILdInd _ -> Right ()
    IStInd _ -> Right ()
    _ -> Left "il: volatile. prefix on non-memory-access instruction"
  ICall site -> checkIlAtomicSite site
  ICallVirt site -> checkIlAtomicSite site
  _ -> return ()

-- | Canonical-shape gate for one call site: framework
-- @Interlocked@\/@Volatile@ types must match the four canonical
-- generic-<object> by-ref shapes exactly; any other method on
-- those types refuses closed.
checkIlAtomicSite :: CallSite -> Either String ()
checkIlAtomicSite site
  | csType site == sysInterlocked = case csMethod site of
      "CompareExchange"
        | site == ilInterlockedCompareExchangeObj -> Right ()
        | otherwise ->
            Left "il: Interlocked.CompareExchange signature mismatch"
      "Exchange"
        | site == ilInterlockedExchangeObj -> Right ()
        | otherwise ->
            Left "il: Interlocked.Exchange signature mismatch"
      name -> Left ("il: unsupported Interlocked method: " ++ name)
  | csType site == sysVolatile = case csMethod site of
      "Read"
        | site == ilVolatileReadObj -> Right ()
        | otherwise -> Left "il: Volatile.Read signature mismatch"
      "Write"
        | site == ilVolatileWriteObj -> Right ()
        | otherwise -> Left "il: Volatile.Write signature mismatch"
      name -> Left ("il: unsupported Volatile method: " ++ name)
  | otherwise = Right ()

-- | Fail-closed atomic gate for an instruction sequence: every
-- instruction passes 'checkIlAtomicInstr', and a bare Interlocked
-- CAS\/exchange on the 'GhcMVar' cell field address refuses (the
-- cell\/full pair is monitor-mediated; see 'ilMVarCellGuard').
checkIlAtomicInstrs :: [CilInstr] -> Either String ()
checkIlAtomicInstrs instrs = do
  mapM_ checkIlAtomicInstr instrs
  ilMVarCellGuard instrs

-- | Refuse an Interlocked CAS\/Exchange fed by the 'GhcMVar' cell
-- field address later in the same fragment: the two-field MVar
-- invariant cannot be updated by a cell-only atomic. Conservative
-- and fail-closed: the address and the call need not be adjacent.
ilMVarCellGuard :: [CilInstr] -> Either String ()
ilMVarCellGuard = go False
  where
    go :: Bool -> [CilInstr] -> Either String ()
    go _ [] = Right ()
    go seenCell (instr : rest)
      | seenCell && ilIsInterlockedCall instr =
          Left ("il: MVar cell atomic update refused: cell/full pair "
            ++ "is monitor-mediated (GhcMVar)")
      | otherwise = go (seenCell || instr == ILdFldA mvarCellSite) rest
    ilIsInterlockedCall :: CilInstr -> Bool
    ilIsInterlockedCall (ICall site) =
      csType site == sysInterlocked
    ilIsInterlockedCall (ICallVirt site) =
      csType site == sysInterlocked
    ilIsInterlockedCall _ = False
