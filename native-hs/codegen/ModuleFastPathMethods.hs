-- SPDX-License-Identifier: Apache-2.0
-- | Fast-path codegen contract for the pure-Haskell classfile writer
-- (Wave 18 Track W18-2a, @INV-COMP-006@).
--
-- This module is the single source of truth for the scalar fast paths
-- the JVM reference compiler owns
-- (@jvm/compiler/src/ghcjvm/compiler/{Codegen,OptimisticEval,PureWorkerLowering,ImportDirectLowering}@,
-- @jvm/rts/src/ghcjvm/rts/{ApplyBootstrap,ImportBootstrap,Info}@) and which
-- 'ClassFileWriter' replays byte-identically:
--
--   * 'ApplyBootstrap' @invokedynamic@ unknown-apply sites (ADR 0012 §1a),
--   * 'ImportBootstrap' @invokedynamic@ known cross-module @$direct@
--     calls (ADR 0012 §1c, @ImportDirectLowering.importSite@),
--   * admitted scalar @b\<N\>$direct@ worker entrypoints and
--     'saturatedDirectOk' call gating ('Info.directEntry' shapes),
--   * total Tier-1 'OptimisticEval' 'classifyTier1Rhs' for non-recursive
--     @let@ thunks (provably total\/cheap bindings only),
--   * bounded straight-line @b\<N\>$pure@ unboxed scalar clones.
--
-- NOTE on placement: the sibling @plan-model\/ModuleLexicalThunkMethods@
-- module owns lexical-thunk lowering; to keep GHC's @-i@ search
-- unambiguous this contract lives here under a distinct module name
-- and is imported by 'ClassFileWriter' and 'FinishedMethod' as the
-- single source of truth (no duplicated tables). Only @base@ is
-- imported, so this module compiles in both the Stage-1 (real
-- packages) and Stage-2 (shim) worlds.
module ModuleFastPathMethods
  ( -- * ApplyBootstrap invokedynamic (ADR 0012 §1a)
    applyBootstrapOwner
  , allowedBootstraps
  , admittedIndySites
  , isApplyBootstrap
  , bootstrapBsmDescriptor
  , applySiteDescriptor
  , bootstrapForApply
  , applySiteName
  , refInvokeStaticKind
    -- * ImportBootstrap invokedynamic (ADR 0012 §1c)
  , importBootstrapOwner
  , importBootstrapMethod
  , importBootstrapDescriptor
  , importSiteName
  , isImportBootstrap
  , importSiteOk
    -- * Wave 22B compile-time linking (LinkerCondyBootstrap + CafBootstrap + direct workers)
  , cafBootstrapOwner
  , cafBootstrapMethod
  , cafBootstrapDescriptor
  , isCafBootstrap
  , cafSiteOk
  , linkerCondyBootstrapOwner
  , linkerCondyBootstrapMethod
  , linkerCondyBootstrapDescriptor
  , isLinkerCondyBootstrap
  , linkerCondySiteOk
  , isDirectWorkerName
  , isDirectWorkerDescriptor
    -- * Scalar $direct entrypoints (Info.directEntry shapes)
  , runDirectShapes
  , isDirectShape
  , directMethodName
  , isBaseWorkerName
  , isDirectMethodName
  , workerSuffix
  , directDescriptor
  , isDirectDescriptor
  , saturatedDirectOk
    -- * Unboxed $pure clones (PureWorkerLowering)
  , pureMethodName
  , isPureMethodName
  , pureWordDescriptor
  , pureRefDescriptor
  , isPureDescriptor
  , isPureSignature
    -- * Multi-result $unboxed siblings (Wave 23 carriers)
  , unboxedMethodName
  , isUnboxedMethodName
  , unboxedCarrierNames
  , unboxedDescriptor
  , isUnboxedDescriptor
  , isUnboxedSignature
    -- * Total primops (OptimisticEval TOTAL_PRIMOPS)
  , totalPrimops
  , totalPrimopSetB3
  , isTotalPrimop
  , isPartialPrimop
    -- * Tier-1 optimistic let classification
  , RhsShape (..)
  , Tier1Verdict (..)
  , classifyTier1Rhs
  ) where

import Data.List (isPrefixOf, isSuffixOf)
import qualified Data.Set as Set

-- Note [B3 Codegen Atoms Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- O(N log N) slice (@perf/native-codegen-atoms-b3@): the Tier-1
-- classifier below tested every primop application against the
-- 'totalPrimops' whitelist with a linear scan ('isTotalPrimop', O(P)
-- per query over P whitelisted primops). 'totalPrimopSetB3' indexes the
-- same whitelist once in a strict 'Set.Set' and 'isTotalPrimop' is now
-- one O(log P) membership test with identical verdicts: the whitelist
-- contents and every refusal reason are unchanged.
-- See Note [B3 Codegen Atoms Perf].

-- ------------------------------------------------------------ invokedynamic

-- | RTS owner of every guest @invokedynamic@ bootstrap (ADR 0012 §1a).
applyBootstrapOwner :: String
applyBootstrapOwner = "ghcjvm/rts/ApplyBootstrap"

-- | The exact bootstrap allowlist 'Loader' enforces.
allowedBootstraps :: [String]
allowedBootstraps =
  [ "bootstrapVoid"
  , "bootstrapRef"
  , "bootstrapWord"
  , "bootstrapRR"
  , "bootstrapRW"
  , "bootstrapWR"
  , "bootstrapWW"
  ]

-- | True for owner+method pairs the loader allowlists.
isApplyBootstrap :: String -> String -> Bool
isApplyBootstrap owner bsm =
  owner == applyBootstrapOwner && bsm `elem` allowedBootstraps

-- | The admitted @(bootstrap, site, siteDesc)@ triples, mirroring
-- @Codegen.MT_APPLY_*@ and @ApplyBootstrap.ALLOWED_BOOTSTRAPS@.
-- This is the single source of truth shared by the carrier
-- ('FinishedMethod.checkOp') and the emitter ('ClassFileWriter').
admittedIndySites :: [(String, String, String)]
admittedIndySites =
  [ ("bootstrapVoid", "applyVoid", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I")
  , ("bootstrapRef", "applyRef", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I")
  , ("bootstrapWord", "applyWord", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I")
  , ("bootstrapRR", "applyRR", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;)I")
  , ("bootstrapRW", "applyRW", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;J)I")
  , ("bootstrapWR", "applyWR", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;JLjava/lang/Object;)I")
  , ("bootstrapWW", "applyWW", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;JJ)I")
  ]

-- | @REF_invokeStatic@ constant-pool kind for bootstrap handles.
refInvokeStaticKind :: Int
refInvokeStaticKind = 6

-- ------------------------------------------------------------ ImportBootstrap

-- | RTS owner of every cross-module @$direct@ @invokedynamic@ bootstrap
-- (ADR 0012 §1c, @ImportDirectLowering.importSite@).
importBootstrapOwner :: String
importBootstrapOwner = "ghcjvm/rts/ImportBootstrap"

-- | The single bootstrap method name 'Loader' allowlists.
importBootstrapMethod :: String
importBootstrapMethod = "bootstrap"

-- | Linkage descriptor of the import bootstrap:
-- @(Lookup,String,MethodType,String,String,String,int)->CallSite@.
-- Byte-identical to @ImportBootstrap.BOOTSTRAP_DESC@, @Loader#'s
-- @IMPORT_BOOTSTRAP_DESCS@ entry, and @ImportDirectLowering#'s
-- @BsmHolder.TYPE@; any drift refuses at load time.
importBootstrapDescriptor :: String
importBootstrapDescriptor =
  "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;I)Ljava/lang/invoke/CallSite;"

-- | Invocation name of every cross-module @$direct@ site, mirroring
-- @ImportDirectLowering.importSite@: observational only, the callee
-- coordinates ride the four static bootstrap arguments.
importSiteName :: String
importSiteName = "runDirect"

-- | True for owner+method pairs the loader allowlists.
isImportBootstrap :: String -> String -> Bool
isImportBootstrap owner bsm =
  owner == importBootstrapOwner && bsm == importBootstrapMethod

-- | True for valid cross-module @$direct@ import coordinates plus
-- call-site descriptor: nonempty @(unit, module, symbol)@, arity within
-- the JVM method descriptor parameter limit (@0..255@, mirroring
-- @ImportDirectLowering.importSite#'s refusal boundary), and an admitted
-- scalar lane signature (identical to the matching
-- @Info.invokeDirect*@ trampoline).
importSiteOk :: String -> String -> String -> Int -> String -> Bool
importSiteOk unit module_ symbol arity desc =
  not (null unit)
    && not (null module_)
    && not (null symbol)
    && arity >= 0
    && arity <= 255
    && isDirectDescriptor desc

-- ------------------------------------------------------------ Wave 22B linking
-- | RTS owner of every mutable-CAF @invokedynamic@ bootstrap (Wave 22B,
-- ADR 0012 §1a, INV-RTS-003). Byte-identical to
-- @CafBootstrap.BOOTSTRAP_DESC@ and @Loader#'s @CAF_BOOTSTRAP_DESCS@ entry.
cafBootstrapOwner :: String
cafBootstrapOwner = "ghcjvm/rts/CafBootstrap"

-- | The single bootstrap method name 'Loader' allowlists.
cafBootstrapMethod :: String
cafBootstrapMethod = "bootstrap"

-- | Linkage descriptor of the CAF bootstrap:
-- @(Lookup,String,MethodType,String,String,String)->CallSite@.
cafBootstrapDescriptor :: String
cafBootstrapDescriptor =
  "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;)Ljava/lang/invoke/CallSite;"

-- | True for owner+method pairs the loader allowlists.
isCafBootstrap :: String -> String -> Bool
isCafBootstrap owner bsm =
  owner == cafBootstrapOwner && bsm == cafBootstrapMethod

-- | True for valid CAF coordinates plus the exact @()Object@ call-site type.
-- CAFs never resolve via condy (JVMS §5.4.3.6 sticky-exception rule).
cafSiteOk :: String -> String -> String -> String -> Bool
cafSiteOk unit module_ symbol siteDesc =
  not (null unit)
    && not (null module_)
    && not (null symbol)
    && siteDesc == "()Ljava/lang/Object;"

-- | RTS owner of every settled-immutable @CONSTANT_Dynamic@ bootstrap
-- (Wave 22B, ADR 0012 §1a, INV-RTS-003). Byte-identical to
-- @LinkerCondyBootstrap.BOOTSTRAP_DESC@ and @Loader#'s
-- @CONDY_BOOTSTRAP_DESCS@ entry. Mutable CAFs never resolve here.
linkerCondyBootstrapOwner :: String
linkerCondyBootstrapOwner = "ghcjvm/rts/LinkerCondyBootstrap"

-- | The single bootstrap method name 'Loader' allowlists.
linkerCondyBootstrapMethod :: String
linkerCondyBootstrapMethod = "bootstrap"

-- | Linkage descriptor of the linker-condy bootstrap:
-- @(Lookup,String,Class,String,String,String)->Object@.
linkerCondyBootstrapDescriptor :: String
linkerCondyBootstrapDescriptor =
  "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/Class;Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;)Ljava/lang/Object;"

-- | True for owner+method pairs the loader allowlists.
isLinkerCondyBootstrap :: String -> String -> Bool
isLinkerCondyBootstrap owner bsm =
  owner == linkerCondyBootstrapOwner && bsm == linkerCondyBootstrapMethod

-- | True for valid settled-immutable condy coordinates plus an allowlisted
-- value type (@Object@ manifest non-CAF statics, @Con@ nullary singletons,
-- @Info@ descriptors). Any other type refuses fail-closed.
linkerCondySiteOk :: String -> String -> String -> String -> Bool
linkerCondySiteOk unit module_ symbol valueType =
  not (null unit)
    && not (null module_)
    && not (null symbol)
    && valueType `elem`
      [ "Ljava/lang/Object;"
      , "Lghcjvm/rts/Con;"
      , "Lghcjvm/rts/Info;"
      ]

-- | True for statically-bound cross-module worker names the loader
-- allowlists: @b\<N\>$direct\/$pure\/$pureRec\/$unboxed\/$jvmDirect@.
-- Separate modular compilation is preserved: the native writer keeps
-- emitting legacy table loads plus @ImportBootstrap@ sites by default
-- ('Loader' accepts both shapes), and only an explicit export-metadata
-- binding opts into a direct @invokestatic@ to one of these names.
isDirectWorkerName :: String -> Bool
isDirectWorkerName name
  | "$direct" `isSuffixOf` name = isBaseWorkerName (take (length name - 7) name)
  | "$pureRec" `isSuffixOf` name = isBaseWorkerName (take (length name - 8) name)
  | "$jvmDirect" `isSuffixOf` name = isBaseWorkerName (take (length name - 10) name)
  | "$unboxed" `isSuffixOf` name = isBaseWorkerName (take (length name - 8) name)
  | "$pure" `isSuffixOf` name = isBaseWorkerName (take (length name - 5) name)
  | otherwise = False

-- | True for Fiber-led worker descriptors the loader allowlists.
-- All workers lead with @Fiber@; the rest is lane-shaped.
isDirectWorkerDescriptor :: String -> Bool
isDirectWorkerDescriptor desc =
  "(Lghcjvm/rts/Fiber;" `isPrefixOf` desc

-- | Linkage descriptor of every bootstrap:
-- @(Lookup,String,MethodType)->CallSite@.
bootstrapBsmDescriptor :: String
bootstrapBsmDescriptor =
  "(Ljava/lang/invoke/MethodHandles$Lookup;Ljava/lang/String;Ljava/lang/invoke/MethodType;)Ljava/lang/invoke/CallSite;"

-- | Call-site descriptor of one unknown-apply entrypoint, mirroring
-- @Codegen.MT_APPLY_*@. @Nothing@ for unknown entrypoints.
applySiteDescriptor :: String -> Maybe String
applySiteDescriptor site = case site of
  "applyVoid" -> Just "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)I"
  "applyRef" -> Just "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
  "applyWord" -> Just "(Lghcjvm/rts/Fiber;Ljava/lang/Object;J)I"
  "applyRR" -> Just "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;Ljava/lang/Object;)I"
  "applyRW" -> Just "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;J)I"
  "applyWR" -> Just "(Lghcjvm/rts/Fiber;Ljava/lang/Object;JLjava/lang/Object;)I"
  "applyWW" -> Just "(Lghcjvm/rts/Fiber;Ljava/lang/Object;JJ)I"
  _ -> Nothing

-- | Bootstrap method for one unknown-apply entrypoint name.
bootstrapForApply :: String -> Maybe String
bootstrapForApply site = case site of
  "applyVoid" -> Just "bootstrapVoid"
  "applyRef" -> Just "bootstrapRef"
  "applyWord" -> Just "bootstrapWord"
  "applyRR" -> Just "bootstrapRR"
  "applyRW" -> Just "bootstrapRW"
  "applyWR" -> Just "bootstrapWR"
  "applyWW" -> Just "bootstrapWW"
  _ -> Nothing

-- | Canonical call-site name for a word\/ref lane pair, mirroring
-- @Codegen.indyApply@ selection. @Nothing@ outside the seven shapes.
applySiteName :: Int -> Int -> Maybe String
applySiteName nwords nrefs = case (nwords, nrefs) of
  (0, 1) -> Just "applyVoid"
  (0, 2) -> Just "applyRef"
  (1, 1) -> Just "applyWord"
  (0, 3) -> Just "applyRR"
  (1, 2) -> Just "applyRW"
  (2, 1) -> Just "applyWR"
  (2, 2) -> Just "applyWW"
  _ -> Nothing

-- ------------------------------------------------------------ $direct shapes

-- | Scalar lane shapes with a @Code.runDirect*@ override and matching
-- @Info.invokeDirect*@ trampoline, mirroring @Codegen.RUN_DIRECT_SHAPES@.
runDirectShapes :: [(Int, Int)]
runDirectShapes =
  [(0, 0), (1, 0), (2, 0), (3, 0), (0, 1), (0, 2), (0, 3), (1, 1), (2, 1), (1, 2)]

-- | True for admitted scalar @b\<N\>$direct@ shapes (@wordArgs <= 3@,
-- @refArgs <= 3@ on the 'runDirectShapes' table).
isDirectShape :: Int -> Int -> Bool
isDirectShape nwords nrefs = (nwords, nrefs) `elem` runDirectShapes

-- | Method name of the scalar worker for base label @b\<N\>@.
directMethodName :: String -> String
directMethodName base = base ++ "$direct"

-- | True for @b\<N\>$direct@ names with a nonempty base label.
isDirectMethodName :: String -> Bool
isDirectMethodName name =
  "$direct" `isSuffixOf` name && validBase (take (length name - 7) name)
  where
    validBase ('b' : rest) = not (null rest) && all validWorkerChar rest
    validBase _ = False

-- | @b\<N\>@ base worker names.
isBaseWorkerName :: String -> Bool
isBaseWorkerName ('b' : rest) = not (null rest) && all validWorkerChar rest
isBaseWorkerName _ = False

validWorkerChar :: Char -> Bool
validWorkerChar c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9') || c == '_' || c == '$'

-- | Method type of a scalar @\$direct@ entry:
-- @(Fiber, words.., refs..) -> int@, mirroring @Codegen.directMt@.
directDescriptor :: Int -> Int -> String
directDescriptor nwords nrefs =
  "(Lghcjvm/rts/Fiber;" ++ replicate nwords 'J'
    ++ concat (replicate nrefs "Ljava/lang/Object;") ++ ")I"

-- | True for descriptors of exactly the 'directDescriptor' shape with
-- an admitted lane pair.
isDirectDescriptor :: String -> Bool
isDirectDescriptor desc = case parseDirectDesc desc of
  Just (nwords, nrefs) -> isDirectShape nwords nrefs
  Nothing -> False

-- | Split @(Fiber,J..,Object..)I@ into @(wordLanes, refLanes)@.
parseDirectDesc :: String -> Maybe (Int, Int)
parseDirectDesc desc = do
  rest1 <- stripPrefix "(Lghcjvm/rts/Fiber;" desc
  (lanes, rest2) <- Just (spanLanes rest1)
  rest3 <- stripPrefix ")I" rest2
  if null rest3 then Just lanes else Nothing
  where
    spanLanes :: String -> ((Int, Int), String)
    spanLanes s =
      let (nwords, r1) = span (== 'J') s
          (nrefs, r2) = spanObjects r1
      in ((length nwords, nrefs), r2)
    spanObjects :: String -> (Int, String)
    spanObjects s
      | "Ljava/lang/Object;" `isPrefixOf` s =
          let (n, rest) = spanObjects (drop 18 s) in (n + 1, rest)
      | otherwise = (0, s)

-- | Saturated intra-module direct-call gate, mirroring
-- @Codegen@ lines 8888-8943: the callee is a @FUNCTION@ whose
-- recorded scalar lanes exactly match the call-site lanes.
saturatedDirectOk :: String -> Int -> Int -> Int -> Int -> Bool
saturatedDirectOk kind wordArgs refArgs callWords callRefs =
  kind == "function"
    && wordArgs == callWords
    && refArgs == callRefs
    && isDirectShape callWords callRefs

-- ------------------------------------------------------------ $pure clones

-- | Method name of the unboxed clone for base label @b\<N\>@.
pureMethodName :: String -> String
pureMethodName base = base ++ "$pure"

-- | True for @b\<N\>$pure@ names with a nonempty base label.
isPureMethodName :: String -> Bool
isPureMethodName name =
  "$pure" `isSuffixOf` name && validBase (take (length name - 5) name)
  where
    validBase ('b' : rest) = not (null rest) && all validWorkerChar rest
    validBase _ = False

-- | Split a worker name into its base label plus fast-path suffix:
-- @b\<N\> -> ("b\<N\>", "")@, @b\<N\>$direct@, @b\<N\>$pure@ and
-- @b\<N\>$unboxed@ to their base plus suffix. Anything else is 'Nothing'.
workerSuffix :: String -> Maybe (String, String)
workerSuffix name
  | isDirectMethodName name = Just (take (length name - 7) name, "$direct")
  | isUnboxedMethodName name = Just (take (length name - 8) name, "$unboxed")
  | isPureMethodName name = Just (take (length name - 5) name, "$pure")
  | isBaseWorkerName name = Just (name, "")
  | otherwise = Nothing

-- | Word-result @\$pure@ descriptor: @(Fiber,long...)long@.
pureWordDescriptor :: Int -> Int -> String
pureWordDescriptor nwords nrefs =
  "(Lghcjvm/rts/Fiber;" ++ replicate nwords 'J'
    ++ concat (replicate nrefs "Ljava/lang/Object;") ++ ")J"

-- | Reference-result @\$pure@ descriptor: @(Fiber,...)Object@.
pureRefDescriptor :: Int -> Int -> String
pureRefDescriptor nwords nrefs =
  "(Lghcjvm/rts/Fiber;" ++ replicate nwords 'J'
    ++ concat (replicate nrefs "Ljava/lang/Object;") ++ ")Ljava/lang/Object;"

-- | True for either @\$pure@ descriptor shape with an admitted lane
-- count (@<= 6@ formals, mirroring @PureWorkerLowering.pureSig@).
isPureDescriptor :: String -> Bool
isPureDescriptor desc =
  case parsePureDesc desc of
    Just (nwords, nrefs) -> nwords + nrefs <= 6
    Nothing -> False

parsePureDesc :: String -> Maybe (Int, Int)
parsePureDesc desc = do
  rest1 <- stripPrefix "(Lghcjvm/rts/Fiber;" desc
  let (nwords, r1) = span (== 'J') rest1
      (nrefs, r2) = spanObjects r1
  rest3 <- stripSuffix ")J" r2 `orElse` stripSuffix ")Ljava/lang/Object;" r2
  if null rest3 then Just (length nwords, nrefs) else Nothing
  where
    spanObjects :: String -> (Int, String)
    spanObjects s
      | "Ljava/lang/Object;" `isPrefixOf` s =
          let (n, rest) = spanObjects (drop 18 s) in (n + 1, rest)
      | otherwise = (0, s)
    orElse :: Maybe a -> Maybe a -> Maybe a
    orElse (Just x) _ = Just x
    orElse Nothing y = y

-- | True for admitted @\$pure@ formal lanes: at most six
-- machine-word\/opaque-64\/reference formals and exactly one
-- non-void result, mirroring @PureWorkerLowering.pureSig@.
isPureSignature :: [String] -> String -> Bool
isPureSignature formalKinds resultKind =
  length formalKinds <= 6
    && all (`elem` ["INT", "WORD", "INT64", "WORD64", "LIFTED", "UNLIFTED"]) formalKinds
    && resultKind `elem` ["INT", "WORD", "INT64", "WORD64", "LIFTED", "UNLIFTED"]

-- ------------------------------------------------- multi-result $unboxed

-- | Method name of the multi-result sibling for base label @b\<N\>@.
unboxedMethodName :: String -> String
unboxedMethodName base = base ++ "$unboxed"

-- | True for @b\<N\>$unboxed@ names with a nonempty base label.
isUnboxedMethodName :: String -> Bool
isUnboxedMethodName name =
  "$unboxed" `isSuffixOf` name && validBase (take (length name - 8) name)
  where
    validBase ('b' : rest) = not (null rest) && all validWorkerChar rest
    validBase _ = False

-- | The eight admitted carrier simple names, mirroring
-- @PureWorkerLowering.CARRIER_SHAPES@ (doubles only in trailing
-- positions; at most four scalar and two reference lanes).
unboxedCarrierNames :: [String]
unboxedCarrierNames =
  ["RetWW", "RetWWW", "RetWWWW", "RetWD", "RetDD", "RetWR", "RetW2R1", "RetRR"]

-- | Carrier simple name for one lane list, or 'Nothing' outside the
-- admitted shapes. Lane tokens are the JSTG kinds (@INT@\/@WORD@\/@INT64@
-- \/@WORD64@ ride a long, @DOUBLE@ rides a double, @LIFTED@\/@UNLIFTED@
-- ride a reference); anything else refuses, mirroring
-- @PureWorkerLowering.carrierLane@.
unboxedCarrierFor :: [String] -> Maybe String
unboxedCarrierFor [w1, w2]
  | all isWordKind [w1, w2] = Just "RetWW"
unboxedCarrierFor [w1, w2, w3]
  | all isWordKind [w1, w2, w3] = Just "RetWWW"
unboxedCarrierFor [w1, w2, w3, w4]
  | all isWordKind [w1, w2, w3, w4] = Just "RetWWWW"
unboxedCarrierFor [w, "DOUBLE"]
  | isWordKind w = Just "RetWD"
unboxedCarrierFor ["DOUBLE", "DOUBLE"] = Just "RetDD"
unboxedCarrierFor [w, r]
  | isWordKind w && isRefKind r = Just "RetWR"
unboxedCarrierFor [w1, w2, r]
  | isWordKind w1 && isWordKind w2 && isRefKind r = Just "RetW2R1"
unboxedCarrierFor [r1, r2]
  | isRefKind r1 && isRefKind r2 = Just "RetRR"
unboxedCarrierFor _ = Nothing

-- | Lane predicates shared by every 'unboxedCarrierFor' equation (top
-- level so all equations scope them; a per-equation @where@ would bind
-- only its own equation).
isWordKind :: String -> Bool
isWordKind k = k `elem` ["INT", "WORD", "INT64", "WORD64"]

isRefKind :: String -> Bool
isRefKind k = k `elem` ["LIFTED", "UNLIFTED"]

-- | @b\<N\>$unboxed@ descriptor for admitted formal/result lanes:
-- @(Fiber,formals..[int[]])Lghcjvm/rts/UnboxedRet$\<Carrier\>;@,
-- mirroring @Codegen.unboxedMt@ (guarded leaves thread the trailing
-- @int[]@ abort cell).
unboxedDescriptor :: [String] -> [String] -> Bool -> Maybe String
unboxedDescriptor formalKinds resultKinds needsAbort = do
  carrier <- unboxedCarrierFor resultKinds
  formals <- mapM laneDesc formalKinds
  let abort = if needsAbort then "[I" else ""
  Just ("(Lghcjvm/rts/Fiber;" ++ concat formals ++ abort
    ++ ")Lghcjvm/rts/UnboxedRet$" ++ carrier ++ ";")
  where
    laneDesc "INT" = Just "J"
    laneDesc "WORD" = Just "J"
    laneDesc "INT64" = Just "J"
    laneDesc "WORD64" = Just "J"
    laneDesc "DOUBLE" = Just "D"
    laneDesc "FLOAT" = Just "F"
    laneDesc "LIFTED" = Just "Ljava/lang/Object;"
    laneDesc "UNLIFTED" = Just "Ljava/lang/Object;"
    laneDesc _ = Nothing

-- | True for @\$unboxed@ descriptors of exactly the 'unboxedDescriptor'
-- shape with admitted lanes (at most six formals, mirroring
-- @PureWorkerLowering.pureFormals@, and one admitted carrier return).
isUnboxedDescriptor :: String -> Bool
isUnboxedDescriptor desc = case parseUnboxedDesc desc of
  Just (nformals, carrier) ->
    nformals <= 6 && carrier `elem` unboxedCarrierNames
  Nothing -> False

parseUnboxedDesc :: String -> Maybe (Int, String)
parseUnboxedDesc desc = do
  rest1 <- stripPrefix "(Lghcjvm/rts/Fiber;" desc
  let (nformals, r1) = spanFormals rest1
  r2 <- stripPrefix ")Lghcjvm/rts/UnboxedRet$" r1
  carrier <- stripSuffix ";" r2
  if null carrier then Nothing else Just (nformals, carrier)
  where
    spanFormals :: String -> (Int, String)
    spanFormals s =
      let (nprims, r1) = span (`elem` "JDF") s
          (nobjs, r2) = spanObjects r1
          (nabort, r3) = case stripPrefix "[I" r2 of
            Just rest -> (1, rest)
            Nothing -> (0, r2)
      in (length nprims + nobjs + nabort, r3)
    spanObjects :: String -> (Int, String)
    spanObjects s
      | "Ljava/lang/Object;" `isPrefixOf` s =
          let (n, rest) = spanObjects (drop 18 s) in (n + 1, rest)
      | otherwise = (0, s)

-- | True for admitted @\$unboxed@ signatures: at most six raw-worker
-- formals (word\/opaque-64\/float\/reference, mirroring
-- @PureWorkerLowering.pureFormals@) and one admitted carrier result,
-- mirroring @PureWorkerLowering.unboxedSig@.
isUnboxedSignature :: [String] -> [String] -> Bool
isUnboxedSignature formalKinds resultKinds =
  length formalKinds <= 6
    && all
      (`elem` ["INT", "WORD", "INT64", "WORD64", "DOUBLE", "FLOAT", "LIFTED", "UNLIFTED"])
      formalKinds
    && unboxedCarrierFor resultKinds /= Nothing

-- ------------------------------------------------------------ total primops

-- | Provably total, terminating, non-throwing, side-effect-free
-- primops, mirroring @OptimisticEval.TOTAL_PRIMOPS@: integer\/word\/
-- float\/char\/double add, sub, mul, neg, abs, bitwise ops, unchecked
-- shifts, comparisons, bit-cast and narrowing\/widening conversions.
totalPrimops :: [String]
totalPrimops =
  [ "+#", "-#", "*#", "negateInt#", "notI#", "andI#", "orI#", "xorI#"
  , "uncheckedIShiftL#", "uncheckedIShiftRA#", "uncheckedIShiftRL#"
  , "==#", "/=#", "<#", "<=#", ">#", ">=#", "int2Word#", "chr#"
  , "plusWord#", "minusWord#", "timesWord#", "and#", "or#", "xor#", "not#"
  , "uncheckedShiftL#", "uncheckedShiftRL#"
  , "eqWord#", "neWord#", "ltWord#", "leWord#", "gtWord#", "geWord#", "word2Int#"
  , "ord#", "eqChar#", "neChar#"
  , "plusFloat#", "minusFloat#", "timesFloat#", "negateFloat#", "fabsFloat#"
  , "eqFloat#", "neFloat#", "ltFloat#", "leFloat#", "gtFloat#", "geFloat#"
  , "castFloatToWord32#", "castWord32ToFloat#"
  , "+##", "-##", "*##", "negateDouble#", "fabsDouble#"
  , "==##", "/=##", "<##", "<=##", ">##", ">=##"
  , "castDoubleToWord64#", "castWord64ToDouble#"
  , "plusInt8#", "subInt8#", "timesInt8#", "negateInt8#"
  , "andInt8#", "orInt8#", "xorInt8#", "notInt8#"
  , "uncheckedShiftLInt8#", "uncheckedShiftRAInt8#", "uncheckedShiftRLInt8#"
  , "eqInt8#", "neInt8#", "ltInt8#", "leInt8#", "gtInt8#", "geInt8#"
  , "plusInt16#", "subInt16#", "timesInt16#", "negateInt16#"
  , "andInt16#", "orInt16#", "xorInt16#", "notInt16#"
  , "uncheckedShiftLInt16#", "uncheckedShiftRAInt16#", "uncheckedShiftRLInt16#"
  , "eqInt16#", "neInt16#", "ltInt16#", "leInt16#", "gtInt16#", "geInt16#"
  , "plusInt32#", "subInt32#", "timesInt32#", "negateInt32#"
  , "andInt32#", "orInt32#", "xorInt32#", "notInt32#"
  , "uncheckedShiftLInt32#", "uncheckedShiftRAInt32#", "uncheckedShiftRLInt32#"
  , "eqInt32#", "neInt32#", "ltInt32#", "leInt32#", "gtInt32#", "geInt32#"
  , "plusInt64#", "subInt64#", "timesInt64#", "negateInt64#"
  , "and64#", "or64#", "xor64#", "not64#"
  , "uncheckedIShiftL64#", "uncheckedIShiftRL64#", "uncheckedIShiftRA64#"
  , "eqInt64#", "neInt64#", "ltInt64#", "leInt64#", "gtInt64#", "geInt64#"
  , "plusWord8#", "subWord8#", "timesWord8#"
  , "andWord8#", "orWord8#", "xorWord8#", "notWord8#"
  , "uncheckedShiftLWord8#", "uncheckedShiftRLWord8#"
  , "eqWord8#", "neWord8#", "ltWord8#", "leWord8#", "gtWord8#", "geWord8#"
  , "plusWord16#", "subWord16#", "timesWord16#"
  , "andWord16#", "orWord16#", "xorWord16#", "notWord16#"
  , "uncheckedShiftLWord16#", "uncheckedShiftRLWord16#"
  , "eqWord16#", "neWord16#", "ltWord16#", "leWord16#", "gtWord16#", "geWord16#"
  , "plusWord32#", "subWord32#", "timesWord32#"
  , "andWord32#", "orWord32#", "xorWord32#", "notWord32#"
  , "uncheckedShiftLWord32#", "uncheckedShiftRLWord32#"
  , "eqWord32#", "neWord32#", "ltWord32#", "leWord32#", "gtWord32#", "geWord32#"
  , "plusWord64#", "subWord64#", "timesWord64#"
  , "uncheckedShiftLWord64#", "uncheckedShiftRLWord64#"
  , "eqWord64#", "neWord64#", "ltWord64#", "leWord64#", "gtWord64#", "geWord64#"
  , "intToInt8#", "intToInt16#", "intToInt32#", "intToInt64#"
  , "int8ToInt#", "int16ToInt#", "int32ToInt#", "int64ToInt#"
  , "wordToWord8#", "wordToWord16#", "wordToWord32#", "wordToWord64#"
  , "word8ToWord#", "word16ToWord#", "word32ToWord#", "word64ToWord#"
  , "int8ToWord8#", "int16ToWord16#", "int32ToWord32#", "int64ToWord64#"
  , "word8ToInt8#", "word16ToInt16#", "word32ToInt32#", "word64ToInt64#"
  , "narrow8Int#", "narrow16Int#", "narrow32Int#"
  , "narrow8Word#", "narrow16Word#", "narrow32Word#"
  ]

-- | The 'totalPrimops' whitelist as a strict membership set, built
-- once: O(P log P) for P whitelisted primops, O(log P) per query.
-- See Note [B3 Codegen Atoms Perf].
totalPrimopSetB3 :: Set.Set String
totalPrimopSetB3 = Set.fromList totalPrimops

-- | True for whitelisted total primops.
-- See Note [B3 Codegen Atoms Perf].
isTotalPrimop :: String -> Bool
isTotalPrimop name = name `Set.member` totalPrimopSetB3

-- | True for primops that are never total: division\/remainder\/
-- quotients, @raise#@ and friends, and @tagToEnum#@ (needs a range
-- proof the emitter cannot reuse). Mirrors the 'OptimisticEval'
-- refusal boundary.
isPartialPrimop :: String -> Bool
isPartialPrimop name =
  name == "raise#"
    || "raise" `isPrefixOf` name
    || name == "tagToEnum#"
    || any (`isInfixOf'` name) ["div", "Div", "rem", "Rem", "quot", "Quot", "Mod", "mod"]
  where
    isInfixOf' :: String -> String -> Bool
    isInfixOf' needle haystack = any (needle `isPrefixOf`) (tails haystack)
    tails :: [a] -> [[a]]
    tails [] = [[]]
    tails s@(_ : rest) = s : tails rest

-- ------------------------------------------------------------ Tier-1 lets

-- | Minimal right-hand-side shapes the Tier-1 classifier observes:
-- boxed constructors over argument shapes, unboxed literals,
-- already-evaluated local aliases, total primop applications, and
-- bounded @case@ dispatches. Anything else is 'RhsOther' (lazy).
data RhsShape
  = RhsCon String [RhsShape]
  | RhsLit
  | RhsLocalRef String
  | RhsPrim String [RhsShape]
  | RhsCase RhsShape [(Int, RhsShape)] (Maybe RhsShape)
  | RhsOther
  deriving (Eq, Show)

-- | Tier-1 verdict: unbox the binding inline (no @Thunk@ allocation)
-- or keep it lazy with a refusal reason.
data Tier1Verdict
  = Tier1Unbox
  | Tier1Lazy String
  deriving (Eq, Show)

-- | Total Tier-1 classification for one non-recursive @let@ binding:
-- the first argument lists already-evaluated (available) names, the
-- second lists the @let@-bound names themselves (self-references
-- refuse). Statically unboxable shapes are boxed constructors over
-- available arguments, aliases of evaluated locals, unboxed literals,
-- and bounded exhaustive primitive @case@s with an explicit @default@
-- over whitelisted total primops. Partial primops (@div@\/@quot@\/
-- @rem@, @raise#@), missing defaults, and self-references stay lazy.
classifyTier1Rhs :: [String] -> [String] -> RhsShape -> Tier1Verdict
classifyTier1Rhs available self shape = go shape
  where
    go :: RhsShape -> Tier1Verdict
    go (RhsCon _ args) = allOk args
    go RhsLit = Tier1Unbox
    go (RhsLocalRef name)
      | name `elem` self = Tier1Lazy "self-reference"
      | name `elem` available = Tier1Unbox
      | otherwise = Tier1Lazy "unproven-selector"
    go (RhsPrim op args)
      | isPartialPrimop op = Tier1Lazy "partial-primop"
      | not (isTotalPrimop op) = Tier1Lazy "non-total-shape"
      | otherwise = allOk args
    go (RhsCase scrut alts def) = case def of
      Nothing -> Tier1Lazy "no-default"
      Just defShape
        | length alts > 16 -> Tier1Lazy "unbounded-case"
        | otherwise -> case go scrut of
            Tier1Lazy why -> Tier1Lazy why
            Tier1Unbox -> case allOk (map snd alts) of
              Tier1Lazy why -> Tier1Lazy why
              Tier1Unbox -> go defShape
    go RhsOther = Tier1Lazy "non-total-shape"
    allOk :: [RhsShape] -> Tier1Verdict
    allOk [] = Tier1Unbox
    allOk (a : rest) = case go a of
      Tier1Lazy why -> Tier1Lazy why
      Tier1Unbox -> allOk rest

-- ------------------------------------------------------------ helpers

stripPrefix :: String -> String -> Maybe String
stripPrefix [] rest = Just rest
stripPrefix _ [] = Nothing
stripPrefix (p : ps) (c : cs)
  | p == c = stripPrefix ps cs
  | otherwise = Nothing

stripSuffix :: String -> String -> Maybe String
stripSuffix suffix str
  | suffix `isSuffixOf` str = Just (take (length str - length suffix) str)
  | otherwise = Nothing

-- | Worker-label characters are validated by 'isBaseWorkerName',
-- 'isDirectMethodName' and 'isPureMethodName' above.
