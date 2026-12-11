-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE LambdaCase #-}
-- | Unified STG/MSTG phase pipe: @StgToMstg -> MstgOpt@ phase table.
--
-- The pipe has four phases, reached in order:
--
-- * 'PhaseHs': Haskell sources (@.hs@\/@.lhs@). Lowered by the pinned-GHC
--   @GHC.StgToMstg@ producer (post-unarise STG, in the GHC driver) or, in
--   pure Haskell with zero @.hs-boot@ files, by the DeclSCC unit frontend
--   ('lowerHsSources', via @DeclSccToMstg.compileDeclUnit@). Either route
--   yields a normalized 'MstgModule' whose per-SCC work list ('huSccKeys')
--   is already in dependency order.
-- * 'PhaseMstg': a normalized @MSTG 3.0@ module decoded from @.mstg@\/
--   @.mstg.sexpr@ (canonical S-expression, 'thawText') or adapted from
--   @.jstg@\/@.jstg.json@ ('decodeJstgBytes', via @MstgBridge.fromJstgDoc@).
--   @.mstg@ and @.mstg.sexpr@ are two spellings of the same canonical
--   bytes, and @.bmstg@ is the binary projection of the same module:
--   'roundTripMstgBytes' re-freezes through 'thawAnyLossless' and
--   demands byte identity on either leg (w289-g10).
-- * 'PhaseMstgOpt': the shared 6-pass 'MstgOpt' pipeline
--   ('runMstgOptPhase', lint boundary on) under the caller's target
--   profile.
-- * 'PhaseLink': per-target objects, owned by @UnifiedMultiTargetLink@.
--
-- Stops mirror the native driver: @-E@ stops after preprocessing, @-c@
-- stops after per-module @.mstg@ objects, @-ddump-mstg-core@ dumps the
-- post-optimization module and continues, @--mstg-out DIR@ writes per-module
-- @.mstg@ files (and stops unless @-o@ is also given), and @-o FILE@
-- links. Only @base@, @bytestring@ and @containers@ are used
-- (INV-COMP-006).
--
-- Note [B3 PkgCas Slices Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Batch 137 linearizes this pipe to @O(N log N)@: 'sccLayerDigest'
-- groups member bytes in one strict left fold with per-digest cons
-- (the same reversed-per-key order @Map.fromListWith (++)@ yields,
-- never per-step '(++)'), then concatenates once. Digests and
-- failure behavior are byte-identical.
module UnifiedMstgPhasePipe
  ( Phase (..)
  , phaseName
  , phaseProducer
  , phaseSucc
  , phaseTable
  , InputLang (..)
  , inputLangFor
  , resolveInputLang
  , phaseForInput
  , PipeOptions (..)
  , defaultPipeOptions
  , parsePipeArgs
  , StopRequest (..)
  , planStops
  , decodeMstgBytes
  , decodeBmstgBytes
  , decodeJstgBytes
  , decodeInputBytes
  , roundTripMstgBytes
  , runMstgOptPhase
  , runMstgOptPhaseLint
  , eliminateDeadBindings
  , inlineSmallWrappers
  , foldDuplicateBindings
  , specializeKnownConstructors
  , cleanupOptModule
  , mstgOutputName
  , moduleKey
  , moduleDepKeys
  , topoModules
  , topoModulesChecked
  , checkModuleKeys
  , flattenTopoLayers
  , CasStore (..)
  , CasStats (..)
  , emptyCasStore
  , casDigestModule
  , casLookup
  , casInsert
  , casProbe
  , casStoreModules
  , sccLayerDigest
  , encodeBmstgBytes
  , normalizeBmstgBinderUniques
  , decodeBmstgBytesChecked
  , maxBmstgInputBytes
  , bmstgLengthChecked
  , decodeBmstgBytesCheckedSafe
  , decodeBmstgStreamCheckedSafe
  , casEpochKey
  , casLookupEpoch
  , casInsertEpoch
  , casProbeEpoch
  , CasDagModulePlan (..)
  , casDagUnitId
  , casDagPlanModules
  , casLookupDagKey
  , casStoreDagModules
  , casProbeDag
  , OptTier (..)
  , optTierName
  , optTierLevel
  , optTierForArg
  , optSelectionForTier
  , optTierOfSelection
  , defaultOptTier
  , optTierTarget
  , casEpochKeyOpt
  , casLookupEpochOpt
  , casInsertEpochOpt
  , casProbeEpochOpt
  , casDagPlanModulesOpt
  , casStoreDagModulesOpt
  , casProbeDagOpt
  , moduleSignatureBytes
  , casSigDagPlanModulesOpt
  , casStoreSigDagModulesOpt
  , casProbeSigDagOpt
  , StagePipeOpts (..)
  , defaultStagePipeOpts
  , parseStagePipeArgs
  , decodeBmstgStreamChecked
  , readBmstgStdinChecked
  , writeBmstgStdoutBytes
  , writeBytesStdout
  , HsUnit (..)
  , lowerHsSources
  , BackendStage (..)
  , resolveStageBackend
  , planStageBackend
  , checkStageModuleBackend
  ) where

import Control.Exception (SomeException, evaluate, try)
import qualified Data.ByteString as BS
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (isPrefixOf, isSuffixOf, sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Word (Word8)
import qualified Data.Set as Set
import qualified DeclSccToMstg as Decl
import Jstg.Ast (bootArchiveAstEnvelope, readAstDocWithEnvelope)
import Jstg.Json (parseJson)
import MstgAst
import MstgTotal (indexList)
import MstgBridge (fromJstgDoc)
import MstgCasHasher (hashRaw, hashToHex)
import MstgCodec (freezeBinary, freezeText, thawAny, thawAnyLossless, thawBinary, thawText, utf8ToString)
import System.IO (hFlush, hSetBinaryMode, stdin, stdout)
import MstgDriverPipeline (driverOutputName, parseOptMstg, resolvePasses)
import MstgLint (lintModule, malformedBinderInput)
import MstgOpt (MstgOptEnv (..), defaultOptEnv, runMstgPipeline)
import GHC.Driver.Backend (UnifiedBackend (..), backendName)
import UnifiedBackendPipeline
  ( backendEmitArtifact
  , backendTargetSpelling
  , parseBackendTargetsStrict
  )
import PkgCasFormat (pkgCasOptLevelTag)
import PkgCasWriter (CasDagPlan (..), CasDagSpec (..), CasFingerprint (..), CasIfaceDagSpec (..), casKeyHex, casTargetKey, planCasDag, planCasDagIface)

-- ---------------------------------------------------------------------------
-- Phase table: StgToMstg -> MstgOpt
-- ---------------------------------------------------------------------------

-- | The four unified pipeline phases, in execution order.
data Phase
  = PhaseHs
  | PhaseMstg
  | PhaseMstgOpt
  | PhaseLink
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Short phase name used in dumps and diagnostics.
phaseName :: Phase -> String
phaseName PhaseHs = "StgToMstg"
phaseName PhaseMstg = "Mstg"
phaseName PhaseMstgOpt = "MstgOpt"
phaseName PhaseLink = "Link"

-- | What produces the phase value.
phaseProducer :: Phase -> String
phaseProducer PhaseHs =
  "GHC.StgToMstg post-unarise STG producer, or the pure DeclSCC unit frontend"
phaseProducer PhaseMstg =
  "canonical MSTG 3.0 decode (.mstg/.mstg.sexpr thawText, .jstg adapter)"
phaseProducer PhaseMstgOpt =
  "shared 6-pass MstgOpt pipeline under the target profile (lint boundary on)"
phaseProducer PhaseLink =
  "UnifiedMultiTargetLink per-target objects (JAR, PE32+ DLL, WasmGC, Mach-O)"

-- | The next phase, if any.
phaseSucc :: Phase -> Maybe Phase
phaseSucc PhaseHs = Just PhaseMstg
phaseSucc PhaseMstg = Just PhaseMstgOpt
phaseSucc PhaseMstgOpt = Just PhaseLink
phaseSucc PhaseLink = Nothing

-- | The full table: every phase with its producer. The table is total
-- over 'Phase' (minBound..maxBound).
phaseTable :: [(Phase, String)]
phaseTable = [(phase, phaseProducer phase) | phase <- [minBound .. maxBound]]

-- ---------------------------------------------------------------------------
-- Input languages and suffix table
-- ---------------------------------------------------------------------------

-- | Admitted input languages.
data InputLang
  = LangHs
  | LangLhs
  | LangMstg
  | LangBmstg
  | LangMstgSexpr
  | LangJstg
  deriving (Eq, Show)

-- | Language implied by a file suffix. @.mstg.sexpr@ is checked before
-- @.mstg@; @.jstg.json@ before @.jstg@.
inputLangFor :: FilePath -> Either String InputLang
inputLangFor path
  | ".mstg.sexpr" `isSuffixOf` path = Right LangMstgSexpr
  | ".bmstg" `isSuffixOf` path = Right LangBmstg
  | ".mstg" `isSuffixOf` path = Right LangMstg
  | ".jstg.json" `isSuffixOf` path = Right LangJstg
  | ".jstg" `isSuffixOf` path = Right LangJstg
  | ".lhs" `isSuffixOf` path = Right LangLhs
  | ".hs" `isSuffixOf` path = Right LangHs
  | otherwise = Left ("unknown input suffix (want .hs/.lhs/.mstg/.bmstg/.mstg.sexpr/.jstg/.jstg.json): " ++ path)

-- | Resolve the effective input language: an explicit @-x@ override wins,
-- otherwise the file suffix decides. @-x mstg@ covers both @.mstg@
-- spellings plus @.bmstg@ for transition compatibility.
resolveInputLang :: Maybe String -> FilePath -> Either String InputLang
resolveInputLang override path = case override of
  Nothing -> inputLangFor path
  Just lang -> case lang of
    "hs" -> Right LangHs
    "lhs" -> Right LangLhs
    "mstg" -> Right LangMstg
    "bmstg" -> Right LangBmstg
    "jstg" -> Right LangJstg
    _ -> Left ("unknown -x language (want hs|lhs|mstg|bmstg|jstg): " ++ lang)

-- | The phase an input language enters at. Haskell sources enter at
-- 'PhaseHs' (they still need the StgToMstg\/DeclSCC producer); every
-- serialized IR enters at 'PhaseMstg'.
phaseForInput :: InputLang -> Phase
phaseForInput LangHs = PhaseHs
phaseForInput LangLhs = PhaseHs
phaseForInput LangMstg = PhaseMstg
phaseForInput LangBmstg = PhaseMstg
phaseForInput LangMstgSexpr = PhaseMstg
phaseForInput LangJstg = PhaseMstg

-- ---------------------------------------------------------------------------
-- Driver options and stop planning
-- ---------------------------------------------------------------------------

-- | Pure pipe options: language override, stop flags, dumps, outputs and
-- the @--opt-mstg@ pass selection (outer 'Nothing' = flag absent, which
-- selects the default pipeline).
data PipeOptions = PipeOptions
  { poLangOverride :: Maybe String
  , poStopPreprocess :: Bool
  , poStopObjects :: Bool
  , poDumpMstgCore :: Bool
  , poMstgOut :: Maybe FilePath
  , poOut :: Maybe FilePath
  , poOptSel :: Maybe (Maybe [String])
  } deriving (Eq, Show)

-- | Defaults: no override, link to @a.out@ with the default pipeline.
defaultPipeOptions :: PipeOptions
defaultPipeOptions = PipeOptions
  { poLangOverride = Nothing
  , poStopPreprocess = False
  , poStopObjects = False
  , poDumpMstgCore = False
  , poMstgOut = Nothing
  , poOut = Nothing
  , poOptSel = Nothing
  }

-- | Parse pipe flags plus input paths. Unknown @-@ flags are refused;
-- an empty option operand (@--mstg-out=@, @-o ""@, @-x ""@, ...) is a
-- corrupt phase option and fails closed; the first @--@ ends flag
-- parsing. @--opt-mstg[=passes]@ reuses the shared
-- @MstgDriverPipeline@ spelling.
parsePipeArgs :: [String] -> Either String (PipeOptions, [FilePath])
parsePipeArgs = go defaultPipeOptions []
  where
    go opts paths [] = Right (opts, reverse paths)
    go opts paths ("--" : rest) = Right (opts, reverse paths ++ rest)
    go opts paths (arg : rest)
      | arg == "-E" = go (opts {poStopPreprocess = True}) paths rest
      | arg == "-c" = go (opts {poStopObjects = True}) paths rest
      | arg == "-ddump-mstg-core" = go (opts {poDumpMstgCore = True}) paths rest
      | arg == "--mstg-out" = need1NonEmpty "--mstg-out" rest $ \val more ->
          go (opts {poMstgOut = Just val}) paths more
      | "--mstg-out=" `isPrefixOf` arg =
          let val = drop (length "--mstg-out=") arg
          in if null val
            then Left "empty argument to flag --mstg-out"
            else go (opts {poMstgOut = Just val}) paths rest
      | arg == "--jstg-out" = need1NonEmpty "--jstg-out" rest $ \val more ->
          go (opts {poMstgOut = Just val}) paths more
      | "--jstg-out=" `isPrefixOf` arg =
          let val = drop (length "--jstg-out=") arg
          in if null val
            then Left "empty argument to flag --jstg-out"
            else go (opts {poMstgOut = Just val}) paths rest
      | arg == "-o" = need1NonEmpty "-o" rest $ \val more ->
          go (opts {poOut = Just val}) paths more
      | arg == "-x" = need1NonEmpty "-x" rest $ \val more ->
          go (opts {poLangOverride = Just val}) paths more
      | "-x" `isPrefixOf` arg && length arg > 2 =
          go (opts {poLangOverride = Just (drop 2 arg)}) paths rest
      -- @--opt[=passes]@ is the short pipe alias of @--opt-mstg@
      -- (@--emit-bmstg -> --opt -> --target@); @--opt=@ empty fails
      -- closed via 'parseOptMstg' on the normalized spelling.
      | arg == "--opt-mstg" || "--opt-mstg=" `isPrefixOf` arg
          || arg == "--opt" || "--opt=" `isPrefixOf` arg =
          case parseOptMstg (if "--opt-mstg" `isPrefixOf` arg then arg
                               else "--opt-mstg" ++ drop 5 arg) of
            Left why -> Left why
            Right sel -> go (opts {poOptSel = Just sel}) paths rest
      -- @-O0@/@-O1@/@-O2@ (and the GHC @-O@ = @-O1@ spelling) select the
      -- opt tier through the shared pass selection; the last tier or
      -- @--opt-mstg@ flag wins. Any other @-O...@ spelling fails closed
      -- instead of silently degrading to the default pipeline (see
      -- Note [Opt-tier CAS isolation]).
      | Just tier <- optTierForArg arg =
          go (opts {poOptSel = Just (optSelectionForTier tier)}) paths rest
      | "-O" `isPrefixOf` arg =
          Left ("unsupported opt tier flag: " ++ arg ++ " (want -O0, -O1 or -O2)")
      -- @--opt-O<n>@ is the long spelling of the @-O<n>@ tier door
      -- (@--opt-O2 --emit-bmstg -@ composes like @-O2 --emit-bmstg -@);
      -- any other @--opt-O...@ spelling fails closed, never degrades.
      | "--opt-O" `isPrefixOf` arg =
          Left ("unsupported opt tier flag: " ++ arg ++ " (want -O0, -O1 or -O2)")
      | "-" `isPrefixOf` arg = Left ("unknown pipe flag: " ++ arg)
      | otherwise = go opts (arg : paths) rest
    need1 _ [] _ = Left "missing argument to flag"
    need1 _ (val : more) k = k val more
    -- | Like 'need1' but an empty operand is a corrupt phase option:
    -- fail closed instead of recording an empty output directory,
    -- object path, or language override.
    need1NonEmpty flag rest k = need1 flag rest $ \val more ->
      if null val
        then Left ("empty argument to flag " ++ flag)
        else k val more

-- | Planned actions for one compilation, in execution order.
data StopRequest
  = StopPreprocess
  | StopObjects
  | DumpMstgCore
  | WriteMstgOut FilePath
  | LinkOut FilePath
  deriving (Eq, Show)

-- | Decide the plan from the options. @-E@ wins over everything (stop
-- after preprocessing, no MSTG exists yet); @-c@ stops after per-module
-- objects. @-ddump-mstg-core@ is a dump, not a stop: it is emitted and
-- the compile continues. @--mstg-out DIR@ without @-o@ stops after the
-- write; with @-o@ it writes and then links.
planStops :: PipeOptions -> [StopRequest]
planStops opts
  | poStopPreprocess opts = [StopPreprocess]
  | poStopObjects opts = [StopObjects]
  | otherwise = dumps ++ outs
  where
    dumps = [DumpMstgCore | poDumpMstgCore opts]
    outs = case (poMstgOut opts, poOut opts) of
      (Just dir, Just out) -> [WriteMstgOut dir, LinkOut out]
      (Just dir, Nothing) -> [WriteMstgOut dir]
      (Nothing, Just out) -> [LinkOut out]
      (Nothing, Nothing) -> [LinkOut "a.out"]

-- ---------------------------------------------------------------------------
-- Decoding: .mstg / .mstg.sexpr / .jstg
-- ---------------------------------------------------------------------------

-- | Decode canonical MSTG S-expression bytes. Both @.mstg@ and
-- @.mstg.sexpr@ spellings decode here: they are the same canonical
-- bytes ('freezeText'). The 'maxBmstgInputBytes' bound runs before
-- the thaw (w294-g01), matching 'decodeBmstgBytes': previously this
-- door (and 'decodeJstgBytes' below) thawed unbounded text, so an
-- oversized @.mstg@ stream materialized in the tokenizer before
-- any refusal, bypassing the bound every binary door enforces.
decodeMstgBytes :: BS.ByteString -> Either String MstgModule
decodeMstgBytes bytes = bmstgLengthChecked (BS.length bytes) >> thawText bytes

-- | Adapt a @.jstg@\/@.jstg.json@ document to MSTG under the target
-- profile. JSTG inputs are admitted under the finite boot-archive
-- envelope, exactly like the Phase-0 driver. The same length bound
-- runs first (w294-g01, see 'decodeMstgBytes').
decodeJstgBytes :: TargetProfile -> BS.ByteString -> Either String MstgModule
decodeJstgBytes profile bytes = do
  bmstgLengthChecked (BS.length bytes)
  text <- utf8ToString bytes
  val <- parseJson text
  doc <- readAstDocWithEnvelope bootArchiveAstEnvelope val
  fromJstgDoc profile doc

-- | Fail closed unless the module passes the lint boundary. Decoding is
-- the phase entry, so validation happens here, before any class is
-- written or any optimization runs.
lintChecked :: MstgModule -> Either String MstgModule
lintChecked mm = case lintModule mm of
  Left errs -> Left (unlines (map show errs))
  Right _ -> Right mm

-- | Decode one @.bmstg@ binary module (fails closed on any thaw error).
-- The stream-size bound runs before the thaw, so an oversized frame is
-- refused on its length alone and never reaches the cursor; see Note
-- [Bounded .bmstg front doors].
decodeBmstgBytes :: BS.ByteString -> Either String MstgModule
decodeBmstgBytes bytes = bmstgLengthChecked (BS.length bytes) >> thawBinary bytes

-- | Decode one input file to a normalized module. @.hs@\/@.lhs@ inputs
-- never reach this function: they enter at 'PhaseHs' ('lowerHsSources').
decodeInputBytes
  :: TargetProfile -> InputLang -> BS.ByteString -> Either String MstgModule
decodeInputBytes profile lang bytes =
  (case lang of
    LangHs -> Left "decode: .hs inputs need the StgToMstg/DeclSCC producer (PhaseHs)"
    LangLhs -> Left "decode: .lhs inputs need the StgToMstg/DeclSCC producer (PhaseHs)"
    LangMstg -> decodeMstgBytes bytes
    LangBmstg -> decodeBmstgBytes bytes
    LangMstgSexpr -> decodeMstgBytes bytes
    LangJstg -> decodeJstgBytes profile bytes)
    >>= lintChecked

-- | Canonical lossless round trip (w289-g10): thaw through the
-- shared auto-detecting door 'thawAnyLossless', demanding byte
-- identity with the input on either projection. A canonical
-- @.mstg@\/@.mstg.sexpr@ text stream and a canonical @.bmstg@
-- binary stream both satisfy this exactly, so a stage can re-enter
-- whichever projection the previous pipe stage emitted; empty,
-- truncated-magic, non-canonical, truncated-payload and
-- trailing-byte streams are refused fail-closed. The returned
-- flag is always 'True' on success (kept for the established
-- call shape): acceptance itself is the canonicality verdict.
roundTripMstgBytes :: BS.ByteString -> Either String (MstgModule, Bool)
roundTripMstgBytes bytes = do
  -- W291-g04: the size bound runs before the thaw, on either leg, so
  -- this re-entry door matches every other bounded front door in
  -- this pipe (Note [Bounded .bmstg front doors]); an oversized
  -- stream refuses on its length alone and never reaches the cursor
  -- or the text tokenizer.
  bmstgLengthChecked (BS.length bytes)
  mm <- thawAnyLossless bytes
  Right (mm, True)

-- See Note [W289 lossless pipe re-entry] in "MstgCodec": this door
-- previously thawed text only ('thawText' + 'freezeText' check),
-- so a canonical @.bmstg@ stream from @--dump-bmstg -@ was refused
-- by the unified phase pipe even though the binary codec round
-- trips it losslessly. Sharing 'thawAnyLossless' makes the unified
-- pipe and @ghc-ir-pipe@ accept exactly the same re-entry streams.

-- ---------------------------------------------------------------------------
-- Lint-guarded cleanup: dead bindings + small-wrapper inlining
-- ---------------------------------------------------------------------------

-- | Drop dead local @Let@ bindings (see Note [Lint-Guarded Cleanup]).
-- Top-level binders are roots here and never drop in this phase.
eliminateDeadBindings :: MstgModule -> MstgModule
eliminateDeadBindings mm
  | malformedBinderInput mm = mm
  | otherwise = mm {mstgItems = map cleanItem (mstgItems mm)}
  where
    cleanItem (MBindGroup rec binds) = MBindGroup rec (map cleanBind binds)
    cleanItem item = item
    cleanBind (MstgBind b rhs) = MstgBind b (cleanRhs rhs)
    cleanRhs (MClosure u c free args body tr dd) = MClosure u c free args (cleanExpr body) tr dd
    cleanRhs (MThunk body) = MThunk (cleanExpr body)
    cleanRhs (MSingleEntry body) = MSingleEntry (cleanExpr body)
    cleanRhs rhs = rhs
    cleanExpr = \case
      MCase scrut b ty alts -> MCase (cleanExpr scrut) b ty [MstgAlt con bs (cleanExpr bd) | MstgAlt con bs bd <- alts]
      MLet rec binds body -> cleanLet MLet rec binds body
      MLetNoEscape rec binds body -> cleanLet MLetNoEscape rec binds body
      MTick s body -> MTick s (cleanExpr body)
      MSpeculativeEval n fast fb -> MSpeculativeEval n (cleanExpr fast) (cleanExpr fb)
      MTmcLoop hole input nil con ef tf -> MTmcLoop hole input (cleanExpr nil) con ef tf
      MSimdCountedLoop n idx bound body -> MSimdCountedLoop n idx bound (cleanExpr body)
      MChargeBytes n body -> MChargeBytes n (cleanExpr body)
      e -> e
    cleanLet mk rec binds body = case [b | b@(MstgBind binder _) <- binds, binderIdent binder `Set.member` live] of
      [] -> cleanExpr body
      kept -> mk rec (map cleanBind kept) (cleanExpr body)
      where
        live = closeLive (freeVarsExprSet body)
        closeLive seed =
          let seed2 = Set.unions (seed : [freeVarsRhsSet rhs | MstgBind binder rhs <- binds, binderIdent binder `Set.member` seed])
           in if Set.size seed2 == Set.size seed then seed else closeLive seed2

-- | Inline exact forwarding wrappers (see Note [Lint-Guarded Cleanup]):
-- a non-recursive top-level @f a1..an = g a1..an@ (empty capture row,
-- callee a declared top binder or external, never itself, never a
-- two-cycle) retargets each unshadowed @MApp f args@ site at matching
-- arity to @MApp g args@. Arguments pass through untouched.
inlineSmallWrappers :: MstgModule -> MstgModule
inlineSmallWrappers mm
  | malformedBinderInput mm = mm
  | otherwise = mm {mstgItems = map cleanItem (mstgItems mm)}
  where
    tops = [(binderIdent b, rhs) | MBindGroup _ binds <- mstgItems mm, MstgBind b rhs <- binds]
    declared = Set.fromList (map fst tops ++ [ident | MstgExternal ident _ _ _ _ _ <- mstgExternals mm])
    isGlobal ident = case (miUnit ident, miModule ident) of (Just _, Just _) -> True; _ -> False
    candOf (wid, MClosure _ _ [] args (MApp callee callArgs) _ _)
      | not (null args), isGlobal wid, isGlobal callee, callee /= wid
      , callee `Set.member` declared
      , callArgs == [MVarArg (binderIdent a) | a <- args] = Just (wid, (callee, length args))
    candOf _ = Nothing
    raw = Map.fromList (mapMaybe candOf tops)
    wrappers = Map.filterWithKey (\wid (callee, _) -> fmap fst (Map.lookup callee raw) /= Just wid) raw
    cleanItem (MBindGroup rec binds) = MBindGroup rec (map cleanBind binds)
    cleanItem item = item
    cleanBind (MstgBind b rhs) = MstgBind b (cleanRhs (Set.singleton (binderIdent b)) rhs)
    cleanRhs blocked (MClosure u c free args body tr dd) = MClosure u c free args (cleanExpr (blocked `Set.union` Set.fromList (map binderIdent args)) body) tr dd
    cleanRhs blocked (MThunk body) = MThunk (cleanExpr blocked body)
    cleanRhs blocked (MSingleEntry body) = MSingleEntry (cleanExpr blocked body)
    cleanRhs _ rhs = rhs
    cleanExpr blocked = \case
      MApp fun args
        | fun `Set.notMember` blocked
        , Just (callee, arity) <- Map.lookup fun wrappers
        , length args == arity -> MApp callee args
      MCase scrut b ty alts -> MCase (cleanExpr blocked scrut) b ty [MstgAlt con bs (cleanExpr (extend bs blocked) bd) | MstgAlt con bs bd <- alts]
      MLet rec binds body -> MLet rec (map (cleanBindUnder blocked rec binds) binds) (cleanExpr (extendBinds binds blocked) body)
      MLetNoEscape rec binds body -> MLetNoEscape rec (map (cleanBindUnder blocked rec binds) binds) (cleanExpr (extendBinds binds blocked) body)
      MTick s body -> MTick s (cleanExpr blocked body)
      MSpeculativeEval n fast fb -> MSpeculativeEval n (cleanExpr blocked fast) (cleanExpr blocked fb)
      MTmcLoop hole input nil con ef tf -> MTmcLoop hole input (cleanExpr (extend [hole] blocked) nil) con ef tf
      MSimdCountedLoop n idx bound body -> MSimdCountedLoop n idx bound (cleanExpr (extend [idx] blocked) body)
      MChargeBytes n body -> MChargeBytes n (cleanExpr blocked body)
      e -> e
    extend bs blocked = blocked `Set.union` Set.fromList (map binderIdent bs)
    extendBinds binds blocked = extend [b | MstgBind b _ <- binds] blocked
    cleanBindUnder blocked rec binds (MstgBind binder rhs) =
      MstgBind binder (cleanRhs (blocked `Set.union` if rec then extendBinds binds (Set.singleton (binderIdent binder)) else Set.singleton (binderIdent binder)) rhs)

-- | Fold duplicate local bindings (common-subexpression elimination at
-- binding granularity, see Note [Lint-Guarded Cleanup]): a local
-- binding whose right-hand side is structurally equal to an earlier
-- kept binding in the same 'MLet'\/'MLetNoEscape' group, or to a kept
-- binding of an enclosing group still in scope (same binder reps, no
-- reference to the folding group, no tick\/charge\/weak\/foreign
-- effect), drops, and every unshadowed use of its binder is retargeted
-- at the keeper. Top-level binders are roots and never fold.
foldDuplicateBindings :: MstgModule -> MstgModule
foldDuplicateBindings mm
  | malformedBinderInput mm = mm
  | otherwise = mm {mstgItems = map cleanItem (mstgItems mm)}
  where
    cleanItem (MBindGroup rec binds) = MBindGroup rec (map (cleanBind Map.empty) binds)
    cleanItem item = item
    cleanBind env (MstgBind b rhs) = MstgBind b (cleanRhs env rhs)
    cleanRhs env (MClosure u c free args body tr dd) = MClosure u c free args (cleanExpr env body) tr dd
    cleanRhs env (MThunk body) = MThunk (cleanExpr env body)
    cleanRhs env (MSingleEntry body) = MSingleEntry (cleanExpr env body)
    cleanRhs _ rhs = rhs
    cleanExpr env = \case
      MCase scrut b ty alts -> MCase (cleanExpr env scrut) b ty [MstgAlt con bs (cleanExpr env bd) | MstgAlt con bs bd <- alts]
      MLet rec binds body -> foldLet MLet env rec binds body
      MLetNoEscape rec binds body -> foldLet MLetNoEscape env rec binds body
      MTick s body -> MTick s (cleanExpr env body)
      MSpeculativeEval n fast fb -> MSpeculativeEval n (cleanExpr env fast) (cleanExpr env fb)
      MTmcLoop hole input nil con ef tf -> MTmcLoop hole input (cleanExpr env nil) con ef tf
      MSimdCountedLoop n idx bound body -> MSimdCountedLoop n idx bound (cleanExpr env body)
      MChargeBytes n body -> MChargeBytes n (cleanExpr env body)
      e -> e
    -- Enclosing-group index: (rhs, binder reps) -> keeper identity.
    -- Entries flow only into the body scope of the binding group, so
    -- a keeper is always in scope where a fold retargets uses to it
    -- (same-identity shadowing is malformed and guarded above).
    entriesOf binds = Map.fromList [((rhs, binderReps b), binderIdent b) | MstgBind b rhs <- binds]
    foldLet mk env rec binds body =
      let rhsEnv = if rec then Map.union (entriesOf binds) env else env
          binds0 = map (cleanBind rhsEnv) binds
          (binds1, ren1) = withinFold binds0
          binds2 = [MstgBind b (renameRhs ren1 Set.empty rhs) | MstgBind b rhs <- binds1]
          body1 = renameExpr ren1 Set.empty (cleanExpr (Map.union (entriesOf binds2) env) body)
          (binds3, ren2) = crossFold env binds2
          body2 = renameExpr ren2 Set.empty body1
          binds4 = [MstgBind b (renameRhs ren2 Set.empty rhs) | MstgBind b rhs <- binds3]
       in if null binds4 then body2 else mk rec binds4 body2
    withinFold binds =
      let groupIds = Set.fromList [binderIdent b | MstgBind b _ <- binds]
          foldable rhs = fxFreeRhs rhs && Set.null (freeVarsRhsStrict rhs `Set.intersection` groupIds)
          step (accKept, seen, accRen) bind@(MstgBind binder rhs)
            | not (foldable rhs) = (bind : accKept, seen, accRen)
            | otherwise = case Map.lookup (rhs, binderReps binder) seen of
                Just keeper -> (accKept, seen, (binderIdent binder, keeper) : accRen)
                Nothing -> (bind : accKept, Map.insert (rhs, binderReps binder) (binderIdent binder) seen, accRen)
          (keptRev, _, renRev) = foldl step ([], Map.empty, []) binds
       in (reverse keptRev, Map.fromList renRev)
    crossFold env binds =
      let groupIds = Set.fromList [binderIdent b | MstgBind b _ <- binds]
          foldableBind (MstgBind _ rhs) =
            fxFreeRhs rhs && Set.null (freeVarsRhsStrict rhs `Set.intersection` groupIds)
          step (accKept, accRen) bind@(MstgBind binder rhs)
            | foldableBind bind = case Map.lookup (rhs, binderReps binder) env of
                Just keeper
                  | keeper `Set.notMember` groupIds -> (accKept, (binderIdent binder, keeper) : accRen)
                _ -> (bind : accKept, accRen)
            | otherwise = (bind : accKept, accRen)
          (keptRev, renRev) = foldl step ([], []) binds
       in (reverse keptRev, Map.fromList renRev)
    -- Effect-free for sharing: no tick, charge, weak-pointer or
    -- foreign\/prim-call node anywhere in the right-hand side.
    fxFreeRhs rhs = case rhs of
      MClosure _ _ _ _ body _ _ -> fxFreeExpr body
      MConRhs _ _ args _ -> all fxFreeArg args
      MThunk body -> fxFreeExpr body
      MSingleEntry body -> fxFreeExpr body
      MSelector _ _ scrut -> fxFreeArg scrut
    fxFreeArg (MVarArg _) = True
    fxFreeArg (MLitArg _) = True
    fxFreeExpr = \case
      MTick _ _ -> False
      MChargeBytes _ _ -> False
      MMakeHaskellWeak _ _ _ -> False
      MOp (MPrimOp _) args _ _ -> all fxFreeArg args
      MOp _ _ _ _ -> False
      MApp _ args -> all fxFreeArg args
      MCon _ args -> all fxFreeArg args
      MCase scrut _ _ alts -> fxFreeExpr scrut && all fxFreeAlt alts
      MLet _ binds body -> all fxFreeBind binds && fxFreeExpr body
      MLetNoEscape _ binds body -> all fxFreeBind binds && fxFreeExpr body
      MSpeculativeEval _ fast fb -> fxFreeExpr fast && fxFreeExpr fb
      MTmcLoop _ input nil _ _ _ -> fxFreeArg input && fxFreeExpr nil
      MSimdCountedLoop _ _ bound body -> fxFreeArg bound && fxFreeExpr body
      MDirectCall _ args _ -> all fxFreeArg args
      MPureRecCall _ args _ _ -> all fxFreeArg args
      MUnboxedReturn _ args -> all fxFreeArg args
      MAllocCon _ _ args -> all fxFreeArg args
      MAllocSelector _ _ scrut -> fxFreeArg scrut
      MRegionVirtualCon _ args -> all fxFreeArg args
      MManagedSlice a b c -> all fxFreeArg [a, b, c]
      _ -> True
    fxFreeAlt (MstgAlt _ _ body) = fxFreeExpr body
    fxFreeBind (MstgBind _ rhs) = fxFreeRhs rhs
    renId ren blocked ident
      | ident `Set.member` blocked = ident
      | otherwise = Map.findWithDefault ident ident ren
    renArg ren blocked arg = case arg of
      MVarArg v -> MVarArg (renId ren blocked v)
      MLitArg lit -> MLitArg lit
    extend bs blocked = blocked `Set.union` Set.fromList (map binderIdent bs)
    extendBinds binds blocked = extend [b | MstgBind b _ <- binds] blocked
    dedupeFree = go Set.empty
      where
        go _ [] = []
        go seen (x : xs)
          | x `Set.member` seen = go seen xs
          | otherwise = x : go (Set.insert x seen) xs
    renameRhs ren blocked rhs = case rhs of
      MClosure u c free args body tr dd ->
        MClosure u c (dedupeFree (map (renId ren blocked) free)) args
          (renameExpr ren (extend args blocked) body) tr dd
      MConRhs c con args ticks -> MConRhs c con (map (renArg ren blocked) args) ticks
      MThunk body -> MThunk (renameExpr ren blocked body)
      MSingleEntry body -> MSingleEntry (renameExpr ren blocked body)
      MSelector field con scrut -> MSelector field con (renArg ren blocked scrut)
    renameBinds ren blocked binds =
      [MstgBind b (renameRhs ren (extendBinds binds blocked) rhs) | MstgBind b rhs <- binds]
    renameExpr ren blocked = \case
      MVar v -> MVar (renId ren blocked v)
      MApp fun args -> MApp (renId ren blocked fun) (map (renArg ren blocked) args)
      MCon con args -> MCon con (map (renArg ren blocked) args)
      MOp op args reps tycon -> MOp op (map (renArg ren blocked) args) reps tycon
      MCase scrut b ty alts ->
        MCase (renameExpr ren blocked scrut) b ty
          [MstgAlt con bs (renameExpr ren (extend (b : bs) blocked) bd) | MstgAlt con bs bd <- alts]
      MLet rec binds body -> MLet rec (renameBinds ren blocked binds) (renameExpr ren (extendBinds binds blocked) body)
      MLetNoEscape rec binds body ->
        MLetNoEscape rec (renameBinds ren blocked binds) (renameExpr ren (extendBinds binds blocked) body)
      MTick s body -> MTick s (renameExpr ren blocked body)
      MDirectCall fun args reps -> MDirectCall (renId ren blocked fun) (map (renArg ren blocked) args) reps
      MPureRecCall fun args depth reps ->
        MPureRecCall (renId ren blocked fun) (map (renArg ren blocked) args) depth reps
      MUnboxedReturn con args -> MUnboxedReturn con (map (renArg ren blocked) args)
      MAllocCon mode con args -> MAllocCon mode con (map (renArg ren blocked) args)
      MAllocSelector field con scrut -> MAllocSelector field con (renArg ren blocked scrut)
      MSpeculativeEval n fast fb -> MSpeculativeEval n (renameExpr ren blocked fast) (renameExpr ren blocked fb)
      MRegionVirtualCon con args -> MRegionVirtualCon con (map (renArg ren blocked) args)
      MTmcLoop hole input nil cons ef tf ->
        MTmcLoop hole (renArg ren blocked input) (renameExpr ren (extend [hole] blocked) nil)
          (renId ren blocked cons) (renId ren blocked ef) (renId ren blocked tf)
      MManagedSlice a b c -> MManagedSlice (renArg ren blocked a) (renArg ren blocked b) (renArg ren blocked c)
      MSimdCountedLoop n idx bound body ->
        MSimdCountedLoop n idx (renArg ren blocked bound) (renameExpr ren (extend [idx] blocked) body)
      MMakeHaskellWeak k v fin -> MMakeHaskellWeak (renArg ren blocked k) (renArg ren blocked v) (fmap (renArg ren blocked) fin)
      MChargeBytes n body -> MChargeBytes n (renameExpr ren blocked body)
      e -> e

-- | Specialize cases on known constructors (see Note [Lint-Guarded
-- Cleanup]): a case whose scrutinee is a manifest constructor
-- ('MCon'\/'MAllocCon'\/'MRegionVirtualCon'\/'MUnboxedReturn'), or a
-- variable bound in an enclosing let or at top level to a manifest
-- constructor right-hand side, folds to the matching alternative with
-- field binders substituted by the constructor arguments
-- (capture-avoiding; abandoned on capture risk, arity mismatch, or
-- when neither a matching nor a default alternative exists). A still
-- referenced case binder is rebound by a lazy let over the scrutinee
-- value. This runs in the lint-guarded cleanup, so it also applies to
-- zero-pass (@--opt-mstg=none@) compiles.
specializeKnownConstructors :: MstgModule -> MstgModule
specializeKnownConstructors mm
  | malformedBinderInput mm = mm
  | otherwise = mm {mstgItems = map specItem (mstgItems mm)}
  where
    topEnv = knownEnv [b | MBindGroup _ binds <- mstgItems mm, b <- binds]
    specItem (MBindGroup rec binds) =
      MBindGroup rec (map (specBind (groupEnv rec binds topEnv)) binds)
    specItem item = item
    specBind env (MstgBind b rhs) = MstgBind b (specRhs env rhs)
    specRhs env (MClosure u c free args body tr dd) =
      MClosure u c free args (specExpr (withoutBinders env args) body) tr dd
    specRhs env (MThunk body) = MThunk (specExpr env body)
    specRhs env (MSingleEntry body) = MSingleEntry (specExpr env body)
    specRhs _ rhs = rhs
    withoutBinders env bs = Map.withoutKeys env (Set.fromList (map binderIdent bs))
    withoutBinds env binds = withoutIds env [binderIdent b | MstgBind b _ <- binds]
    withoutIds env ids = Map.withoutKeys env (Set.fromList ids)
    groupEnv rec binds env
      | rec = Map.union (knownEnv binds) env
      | otherwise = withoutBinds env binds
    knownEnv binds = Map.fromList [kv | MstgBind b rhs <- binds, kv <- knownOf (binderIdent b) rhs]
    knownOf ident rhs = case rhs of
      MConRhs _ con args _ -> [(ident, (con, args))]
      MThunk body -> knownExpr ident body
      MSingleEntry body -> knownExpr ident body
      _ -> []
    knownExpr ident = \case
      MCon con args -> [(ident, (con, args))]
      MAllocCon _ con args -> [(ident, (con, args))]
      MRegionVirtualCon con args -> [(ident, (con, args))]
      MUnboxedReturn con args -> [(ident, (con, args))]
      _ -> []
    specExpr env = \case
      MCase scrut b ty alts -> specCase env scrut b ty alts
      MLet rec binds body -> specLet MLet env rec binds body
      MLetNoEscape rec binds body -> specLet MLetNoEscape env rec binds body
      MTick s body -> MTick s (specExpr env body)
      MSpeculativeEval n fast fb -> MSpeculativeEval n (specExpr env fast) (specExpr env fb)
      MTmcLoop hole input nil con ef tf -> MTmcLoop hole input (specExpr (withoutBinders env [hole]) nil) con ef tf
      MSimdCountedLoop n idx bound body -> MSimdCountedLoop n idx bound (specExpr (withoutBinders env [idx]) body)
      MChargeBytes n body -> MChargeBytes n (specExpr env body)
      e -> e
    specLet mk env rec binds body =
      let binds' = map (specBind (groupEnv rec binds env)) binds
          bodyEnv = Map.union (knownEnv binds') (withoutBinds env binds)
       in mk rec binds' (specExpr bodyEnv body)
    specCase env scrut binder altTy alts =
      let scrut' = specExpr env scrut
          alts' = [MstgAlt con bs (specExpr (withoutIds env (binderIdent binder : map binderIdent bs)) bd) | MstgAlt con bs bd <- alts]
          fallback = MCase scrut' binder altTy alts'
       in case (altTy, knownScrut env scrut') of
            (MAlgAlt _, Just (con, args, valueExpr)) -> foldKnown binder valueExpr con args alts' fallback
            _ -> fallback
    knownScrut env scrut = case scrut of
      MCon con args -> Just (con, args, scrut)
      MAllocCon _ con args -> Just (con, args, scrut)
      MRegionVirtualCon con args -> Just (con, args, scrut)
      MUnboxedReturn con args -> Just (con, args, scrut)
      MVar v -> case Map.lookup v env of
        Just (con, args) -> Just (con, args, MVar v)
        Nothing -> Nothing
      _ -> Nothing
    foldKnown binder valueExpr con args alts fallback =
      case [(bs, rhs) | MstgAlt (MDataAlt c) bs rhs <- alts, c == con, length bs == length args] of
        ((bs, rhs) : _) ->
          -- A matching alternative exists: never fall through to a
          -- default arm on guard or capture failure (wrong branch).
          if length (Set.fromList (map binderIdent bs)) /= length bs
            then fallback
            else case substArgs (zip (map binderIdent bs) args) rhs of
              Nothing -> fallback
              Just rhs2 -> rebindCase binder valueExpr rhs2 fallback
        [] -> case [rhs | MstgAlt MDefaultAlt [] rhs <- alts] of
                (rhs : _) -> rebindCase binder valueExpr rhs fallback
                [] -> fallback
    rebindCase binder valueExpr body fallback
      | binderIdent binder `Set.notMember` freeVarsExprSet body = body
      | binderIdent binder `Set.member` freeVarsExprSet valueExpr = fallback
      | otherwise = MLet False [MstgBind binder (MThunk valueExpr)] body
    -- Capture-avoiding substitution of case field binders by the
    -- constructor arguments: 'Nothing' abandons the fold when a
    -- replacement variable is rebound at an occurrence site (mirrors
    -- 'MstgOpt' case-of-known-constructor substitution).
    substArgs pairs = go Set.empty
      where
        pairMap = Map.fromList pairs
        dangerous = Set.fromList [v | (_, MVarArg v) <- pairs]
        targets = Set.fromList (map fst pairs)
        go blocked expr = case expr of
          MVar v
            | v `Set.member` blocked -> Just expr
            | otherwise -> case Map.lookup v pairMap of
                Just (MVarArg v2)
                  | v2 `Set.member` blocked -> Nothing
                  | otherwise -> Just (MVar v2)
                Just (MLitArg lit) -> Just (MLit lit)
                Nothing -> Just expr
          MLit _ -> Just expr
          MApp fun args -> MApp <$> substFun blocked fun <*> mapM (substA blocked) args
          MCon con args -> MCon con <$> mapM (substA blocked) args
          MOp op args reps tycon -> MOp op <$> mapM (substA blocked) args <*> pure reps <*> pure tycon
          MCase scrut b ty alts ->
            MCase <$> go blocked scrut <*> pure b <*> pure ty
              <*> mapM (substAlt (extendB b blocked)) alts
          MLet rec binds body ->
            MLet rec <$> mapM (substBind blocked) binds <*> go (extendBindsS binds blocked) body
          MLetNoEscape rec binds body ->
            MLetNoEscape rec <$> mapM (substBind blocked) binds <*> go (extendBindsS binds blocked) body
          MTick tick body -> MTick tick <$> go blocked body
          MDirectCall fun args reps -> MDirectCall <$> substFun blocked fun <*> mapM (substA blocked) args <*> pure reps
          MPureRecCall fun args depth reps ->
            MPureRecCall <$> substFun blocked fun <*> mapM (substA blocked) args <*> pure depth <*> pure reps
          MUnboxedReturn con args -> MUnboxedReturn con <$> mapM (substA blocked) args
          MAllocCon mode con args -> MAllocCon mode con <$> mapM (substA blocked) args
          MAllocSelector field con scrut -> MAllocSelector field con <$> substA blocked scrut
          MSpeculativeEval budget fast fallback ->
            MSpeculativeEval budget <$> go blocked fast <*> go blocked fallback
          MRegionVirtualCon con args -> MRegionVirtualCon con <$> mapM (substA blocked) args
          MTmcLoop hole input nil cons elemFn tailFn ->
            MTmcLoop hole <$> substA blocked input <*> go (extendB hole blocked) nil
              <*> pure cons <*> substFun blocked elemFn <*> substFun blocked tailFn
          MManagedSlice a b c -> MManagedSlice <$> substA blocked a <*> substA blocked b <*> substA blocked c
          MSimdCountedLoop w idx bound body ->
            MSimdCountedLoop w idx <$> substA blocked bound <*> go (extendB idx blocked) body
          MMakeHaskellWeak k v fin ->
            MMakeHaskellWeak <$> substA blocked k <*> substA blocked v <*> traverse (substA blocked) fin
          MChargeBytes n body -> MChargeBytes n <$> go blocked body
        substFun blocked2 fun
          | fun `Set.member` blocked2 = Just fun
          | otherwise = case Map.lookup fun pairMap of
              Just (MVarArg v2)
                | v2 `Set.member` blocked2 -> Nothing
                | otherwise -> Just v2
              _ -> Just fun
        substA blocked2 arg = case arg of
          MVarArg v
            | v `Set.member` blocked2 -> Just arg
            | otherwise -> case Map.lookup v pairMap of
                Just (MVarArg v2)
                  | v2 `Set.member` blocked2 -> Nothing
                  | otherwise -> Just (MVarArg v2)
                Just litArg@(MLitArg _) -> Just litArg
                Nothing -> Just arg
          MLitArg _ -> Just arg
        extendB binder blocked2 =
          if binderIdent binder `Set.member` dangerous || binderIdent binder `Set.member` targets
            then Set.insert (binderIdent binder) blocked2
            else blocked2
        extendBindsS binds blocked2 = foldr extendB blocked2 [binder | MstgBind binder _ <- binds]
        substAlt blocked2 (MstgAlt con binders rhs) =
          MstgAlt con binders <$> go (foldr extendB blocked2 binders) rhs
        substBind blocked2 (MstgBind binder rhs) =
          MstgBind binder <$> substRhs (extendB binder blocked2) rhs
        substRhs blocked2 rhs = case rhs of
          MClosure u c free args body tr dd ->
            MClosure u c <$> mapM (substFree blocked2) free <*> pure args
              <*> go (foldr extendB blocked2 args) body <*> pure tr <*> pure dd
          MConRhs c con args ticks -> MConRhs c con <$> mapM (substA blocked2) args <*> pure ticks
          MThunk body -> MThunk <$> go blocked2 body
          MSingleEntry body -> MSingleEntry <$> go blocked2 body
          MSelector field con scrut -> MSelector field con <$> substA blocked2 scrut
        substFree blocked2 v
          | v `Set.member` blocked2 = Just v
          | otherwise = case Map.lookup v pairMap of
              Just (MVarArg v2)
                | v2 `Set.member` blocked2 -> Nothing
                | otherwise -> Just v2
              _ -> Just v

-- | Abort note guard: all cleanups are lint-guarded -- a malformed
-- binder module ('malformedBinderInput': shadowing or rep drift) is
-- returned unchanged, and under @-dmstg-lint@ the pipeline then refuses
-- it before pass 0. 'cleanupOptModule' composes wrapper inlining,
-- duplicate-binding folding, constructor specialization, then
-- dead-binding elimination; it is idempotent on clean modules.
cleanupOptModule :: MstgModule -> MstgModule
cleanupOptModule mm = eliminateDeadBindings (specializeKnownConstructors (foldDuplicateBindings (inlineSmallWrappers mm)))

-- Note [Lint-Guarded Cleanup]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Dead-binding elimination mirrors the peephole rule in 'MstgOpt'
-- (every 'MstgRhs' is a lazy effect-free value, so an unreachable
-- binding drops without observable change; liveness closes over
-- retained sibling right-hand sides, so dead mutual-recursion drops
-- whole). It runs here so zero-pass selections (@--opt-mstg=none@) and
-- non-optimizing multi-target compiles still shrink local lets.
-- Wrapper inlining is shape-only: exact in-order forwarding, empty
-- capture, declared callee, arity at the site, no shadowing -- never
-- keyed on binder names, so it cannot special-case a benchmark.
-- Duplicate-binding folding is likewise shape-only: structurally
-- equal right-hand sides in one local group, equal binder reps, no
-- group self-reference, no effectful node. Constructor specialization
-- folds only manifest-constructor scrutinees (direct or let\/top
-- bound) to the matching alternative under capture-avoiding
-- substitution, abandoning the fold on any doubt. All four cleanups
-- are re-checked by the @-dmstg-lint@ boundary after composing.

-- | Run the 'PhaseMstgOpt' pipeline: the selected passes (default: the
-- full 6-pass pipeline) under the target profile with the lint boundary
-- on. Any violation fails closed with the offending scope.
runMstgOptPhase
  :: TargetProfile -> Maybe [String] -> MstgModule -> Either String MstgModule
runMstgOptPhase profile sel mm = runMstgOptPhaseLint profile sel True mm

-- | 'runMstgOptPhase' with an explicit lint switch (@-dmstg-lint@ on,
-- @-fno-mstg-lint@ off). Lint off still runs the selected passes; only
-- the pre\/post-pass boundary is skipped.
runMstgOptPhaseLint
  :: TargetProfile -> Maybe [String] -> Bool -> MstgModule -> Either String MstgModule
runMstgOptPhaseLint profile sel lintOn mm = do
  passes <- resolvePasses sel
  case runMstgPipeline ((defaultOptEnv profile) {envLint = lintOn}) passes (cleanupOptModule mm) of
    Right optimized -> Right optimized
    Left errs -> Left (unlines (map show errs))

-- | Output file name for a decoded module inside @--mstg-out@: the input
-- base name with a @.mstg@ extension (shared Phase-0 spelling).
mstgOutputName :: FilePath -> FilePath -> FilePath
mstgOutputName = driverOutputName

-- ---------------------------------------------------------------------------
-- Multi-module DeclSCC topo
-- ---------------------------------------------------------------------------

-- | Link identity of one module: its owning unit and module names.
moduleKey :: MstgModule -> (String, String)
moduleKey mm = (mstgUnit mm, mstgName mm)

-- | Inter-module dependency keys of one module: every @(unit, module)@
-- pair named by a qualified top-level reference (value, constructor,
-- tycon or external identity) other than the module's own key. Local
-- binders carry no unit\/module and never contribute.
moduleDepKeys :: MstgModule -> Set.Set (String, String)
moduleDepKeys mm = Set.delete (moduleKey mm) (Set.unions (itemRefs ++ tableRefs))
  where
    itemRefs =
      [ refKeys (freeVarsRhsSet rhs)
      | item <- mstgItems mm
      , MstgBind _ rhs <- bindsOf item
      ]
    tableRefs =
      [ Set.fromList (mapMaybe refUnitModule idents)
      | idents <-
          [ [con, tycon] | MstgDataCon con tycon _ _ _ <- mstgDataCons mm ]
            ++ [ [ident] | MstgTyCon ident _ <- mstgTyCons mm ]
            ++ [ [ident] | MstgExternal ident _ _ _ _ _ <- mstgExternals mm ]
      ]
    bindsOf (MBindGroup _ binds) = binds
    bindsOf (MStringItem _ _) = []
    refKeys = Set.fromList . mapMaybe refUnitModule . Set.toList
    refUnitModule ident = case (miUnit ident, miModule ident) of
      (Just unit, Just name) -> Just (unit, name)
      _ -> Nothing

-- | Layered topological order over modules: dependencies first, each
-- layer sorted by module key. Strongly connected modules (a cross-module
-- DeclSCC cycle) share one layer, sorted internally. Duplicate link keys
-- keep the canonically smallest module (by frozen @.bmstg@ bytes), so
-- the result is invariant under input permutation even then. Total:
-- layers cover exactly the input modules. Link entry points that must
-- refuse duplicates instead use 'topoModulesChecked'.
topoModules :: [MstgModule] -> [[MstgModule]]
topoModules mms = map (map (byKey Map.!)) layerKeys
  where
    pairs = dedupeFirst [(moduleKey mm, mm) | mm <- sortOn (\mm -> (moduleKey mm, encodeBmstgBytes mm)) mms]
    byKey = Map.fromList pairs
    keys = Map.keys byKey
    inKeys = Set.fromList keys
    deps key =
      sort
        [ dep
        | dep <- Set.toList (moduleDepKeys (byKey Map.! key))
        , dep `Set.member` inKeys
        , dep /= key
        ]
    sccs = stronglyConnComp [(key, key, deps key) | key <- keys]
    tagged = zip [0 :: Int ..] sccs
    members (AcyclicSCC key) = [key]
    members (CyclicSCC group) = group
    idxOf = Map.fromList [(key, idx) | (idx, scc) <- tagged, key <- members scc]
    -- See Note [Total indexing over guarded lists] in MstgTotal:
    -- callers only pass positions drawn from 'tagged' itself, so the
    -- fallback is unreachable; it keeps the function total instead of
    -- throwing on a corrupt index.
    at idx = case indexList tagged idx of
      Just (_, scc) -> scc
      Nothing -> CyclicSCC []
    sccDeps idx =
      Set.toList
        ( Set.fromList
            [ idxOf Map.! dep
            | key <- members (at idx)
            , dep <- deps key
            , (idxOf Map.! dep) /= idx
            ]
        )
    -- Condensation depths by bounded relaxation: each pass recomputes
    -- every depth from the previous pass only (no lazy knot), depths
    -- grow monotonically along condensation edges, and the longest
    -- dependency chain has fewer than 'n' edges, so the map stabilizes
    -- after at most 'n' passes over 'n' SCCs.
    depths :: Map.Map Int Int
    depths = relax (Map.fromList [(idx, 0) | (idx, _) <- tagged])
    relax current =
      let next = Map.mapWithKey (\idx _ -> depthStep current idx) current
       in if next == current then current else relax next
    depthStep current idx = case sccDeps idx of
      [] -> 0
      (d : ds) -> 1 + maxDepthOn current d ds
    -- Total strict maximum over the non-empty dependency depth list:
    -- the head seeds the accumulator and the tail folds with a
    -- seq-forced strict comparison, so no partial maximum remains.
    maxDepthOn current d ds = goMax (current Map.! d) ds
      where
        goMax acc [] = acc
        goMax acc (x : xs) =
          let v = current Map.! x
              acc' = if v > acc then v else acc
           in acc' `seq` goMax acc' xs
    keyDepth key = depths Map.! (idxOf Map.! key)
    ordered = sort [(keyDepth key, key) | key <- keys]
    layerKeys = groupLayers ordered
    groupLayers [] = []
    groupLayers ((depth, key) : rest) =
      let (same, more) = span (\(depth2, _) -> depth2 == depth) rest
       in (key : map snd same) : groupLayers more
    dedupeFirst [] = []
    dedupeFirst ((key, mm) : rest) =
      (key, mm) : [(key2, mm2) | (key2, mm2) <- dedupeFirst rest, key2 /= key]

-- | Refuse modules with an empty unit or name, and duplicate
-- @(unit, name)@ link keys, fail-closed. Offenders and duplicates are
-- reported in sorted key order, independent of input order.
checkModuleKeys :: [MstgModule] -> Either String ()
checkModuleKeys mms = case offenders of
  (bad : _) ->
    Left ("pipe: module with missing unit or name: " ++ show bad ++ " (refusing rather than keying an unkeyed module)")
  [] -> case dupes of
    ((unit, name) : _) ->
      Left ("pipe: duplicate module: " ++ unit ++ "/" ++ name ++ " enters the link twice (refusing rather than shadowing one silently)")
    [] -> Right ()
  where
    offenders = sort [(mstgUnit mm, mstgName mm) | mm <- mms, null (mstgUnit mm) || null (mstgName mm)]
    dupes = Map.keys (Map.filter (> 1) counts)
    counts :: Map.Map (String, String) Int
    counts = goCounts Map.empty mms
    goCounts acc [] = acc
    goCounts acc (mm : rest) =
      let acc' = Map.insertWith (+) (moduleKey mm) 1 acc
       in acc' `seq` goCounts acc' rest

-- | Checked layered topological order: 'checkModuleKeys' first, then
-- 'topoModules'. Duplicate keys and missing units refuse instead of
-- being silently deduped.
topoModulesChecked :: [MstgModule] -> Either String [[MstgModule]]
topoModulesChecked mms = do
  checkModuleKeys mms
  pure (topoModules mms)

-- | Link order: dependencies before dependents.
flattenTopoLayers :: [[MstgModule]] -> [MstgModule]
flattenTopoLayers = concat

-- ---------------------------------------------------------------------------
-- Content-addressed module cache
-- ---------------------------------------------------------------------------

-- | In-memory CAS: canonical @.bmstg@ bytes keyed by content digest.
-- The caller performs file IO; this store is pure. @--reuse-abi@
-- reuses entries whose digest matches; @--regen-codegen@ re-emits and
-- refreshes them.
newtype CasStore = CasStore {unCasStore :: Map.Map String BS.ByteString}
  deriving (Eq, Show)

-- | Hit\/miss accounting for one probe batch.
data CasStats = CasStats
  { casHits :: Int
  , casMisses :: Int
  } deriving (Eq, Show)

-- | The empty store.
emptyCasStore :: CasStore
emptyCasStore = CasStore Map.empty

-- | Content digest of one module: OS SHA-256 ('MstgCasHasher', never
-- hand-written crypto) over the deterministic binary freeze. Two
-- modules share a digest exactly when their canonical bytes agree,
-- regardless of which file or worktree they came from.
casDigestModule :: MstgModule -> String
casDigestModule = hashToHex . hashRaw . encodeBmstgBytes

-- | Look up a module's canonical bytes by content digest.
casLookup :: CasStore -> MstgModule -> Maybe BS.ByteString
casLookup (CasStore store) mm = Map.lookup (casDigestModule mm) store

-- | Insert a module's canonical bytes under its content digest.
casInsert :: CasStore -> MstgModule -> CasStore
casInsert (CasStore store) mm =
  CasStore (Map.insert (casDigestModule mm) (encodeBmstgBytes mm) store)

-- | Split modules into cache misses (need emission) with hit\/miss
-- accounting. Byte-identical reuse: a hit means the stored bytes equal
-- what a fresh emission would freeze.
casProbe :: CasStore -> [MstgModule] -> ([MstgModule], CasStats)
casProbe store mms = (misses, CasStats hits (length misses))
  where
    misses = [mm | mm <- mms, casLookup store mm == Nothing]
    hits = length mms - length misses

-- | Insert a batch of freshly emitted modules: explicit strict tail
-- recursion with a seq-forced store (was a lazy left fold).
casStoreModules :: CasStore -> [MstgModule] -> CasStore
casStoreModules store [] = store
casStoreModules store (mm : rest) =
  let store' = casInsert store mm
   in store' `seq` casStoreModules store' rest

-- | Freeze one module to canonical @.bmstg@ bytes for a pipe stage
-- (@ghc --dump-mstg-stdout | ghc --from-mstg@): the freeze is the
-- whole contract, decoding re-thaws and demands byte identity.
-- Canonical means 'normalizeBmstgBinderUniques' applied first, so the
-- bytes (and every CAS key derived from them) do not depend on the
-- source uniques the producer happened to assign.
encodeBmstgBytes :: MstgModule -> BS.ByteString
encodeBmstgBytes = freezeBinary . normalizeBmstgBinderUniques

-- Note [Canonical binder uniques in .bmstg]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A local binder's 'miOrdinal' is its source unique: two compiles of
-- the same source (or the same AST through producers that number
-- binders differently) differ only in those ordinals, consistently at
-- binders and references. 'normalizeBmstgBinderUniques' renumbers
-- every local ident (no unit\/module, ordinal present) to a fresh
-- ordinal assigned in first-encounter order over the freeze-order
-- traversal, keyed by the whole original ident. Alpha-equivalent
-- modules therefore normalize identically, renaming a binder (a name
-- change, not a unique change) still differs, and normalization is
-- idempotent. Top-level idents (unit\/module present, or no ordinal)
-- are untouched: their identity is the qualified name, not a unique.
-- Header JVal payloads are unmodeled envelope text and are not
-- traversed. The traversal mirrors the 'MstgCodec' freeze order
-- exactly (dataCons, tyCons, externals, items; binder before RHS;
-- scrutinee, binder, alt-type, alternatives), which is what makes
-- the assignment reproducible. Hand-rolled state (base only).
data NormState = NormState (Map.Map MstgIdent Integer) Integer

newtype Renorm a = Renorm (NormState -> (a, NormState))

instance Functor Renorm where
  fmap f (Renorm g) = Renorm (\s -> let (a, s') = g s in (f a, s'))

instance Applicative Renorm where
  pure a = Renorm (\s -> (a, s))
  Renorm gf <*> Renorm ga = Renorm (\s -> let (f, s1) = gf s; (a, s2) = ga s1 in (f a, s2))

instance Monad Renorm where
  Renorm g >>= f = Renorm (\s -> let (a, s') = g s; Renorm h = f a in h s')

runRenorm :: Renorm a -> NormState -> (a, NormState)
runRenorm (Renorm g) s = g s

renormIdent :: MstgIdent -> Renorm MstgIdent
renormIdent ident = case miOrdinal ident of
  Just _ | isLocalIdent ident -> Renorm $ \(NormState seen next) ->
    case Map.lookup ident seen of
      Just fresh -> (identFresh fresh, NormState seen next)
      Nothing -> (identFresh next, NormState (Map.insert ident next seen) (next + 1))
    where
      identFresh fresh = MstgIdent (miUnit ident) (miModule ident) (miNamespace ident)
        (miName ident) (miParent ident) (Just fresh)
  _ -> pure ident

renormBinder :: MstgBinder -> Renorm MstgBinder
renormBinder (MstgBinder ident reps exported) =
  MstgBinder <$> renormIdent ident <*> pure reps <*> pure exported

renormArg :: MstgArg -> Renorm MstgArg
renormArg (MVarArg ident) = MVarArg <$> renormIdent ident
renormArg (MLitArg lit) = pure (MLitArg lit)

renormLists :: (a -> Renorm b) -> [a] -> Renorm [b]
renormLists _ [] = pure []
renormLists f (x : xs) = do
  y <- f x; ys <- renormLists f xs; pure (y : ys)

renormAltType :: MstgAltType -> Renorm MstgAltType
renormAltType MPolyAlt = pure MPolyAlt
renormAltType (MMultiAlt n) = pure (MMultiAlt n)
renormAltType (MAlgAlt ident) = MAlgAlt <$> renormIdent ident
renormAltType (MPrimAlt rep) = pure (MPrimAlt rep)

renormAltCon :: MstgAltCon -> Renorm MstgAltCon
renormAltCon MDefaultAlt = pure MDefaultAlt
renormAltCon (MDataAlt ident) = MDataAlt <$> renormIdent ident
renormAltCon (MLitAlt lit) = pure (MLitAlt lit)

renormAlt :: MstgAlt -> Renorm MstgAlt
renormAlt (MstgAlt con binders body) = do
  con' <- renormAltCon con; binders' <- renormLists renormBinder binders
  body' <- renormExpr body; pure (MstgAlt con' binders' body')

renormExpr :: MstgExpr -> Renorm MstgExpr
renormExpr expr = case expr of
  MApp fun args -> MApp <$> renormIdent fun <*> renormLists renormArg args
  MVar ident -> MVar <$> renormIdent ident
  MLit lit -> pure (MLit lit)
  MCon con args -> MCon <$> renormIdent con <*> renormLists renormArg args
  MOp op args reps tycon -> do
    args' <- renormLists renormArg args; tycon' <- renormMaybeIdent tycon
    pure (MOp op args' reps tycon')
  MCase scrut binder altType alts -> do
    scrut' <- renormExpr scrut; binder' <- renormBinder binder
    altType' <- renormAltType altType; alts' <- renormLists renormAlt alts
    pure (MCase scrut' binder' altType' alts')
  MLet rec binds body -> renormLet MLet rec binds body
  MLetNoEscape rec binds body -> renormLet MLetNoEscape rec binds body
  MTick tick body -> MTick tick <$> renormExpr body
  MDirectCall fun args reps -> MDirectCall <$> renormIdent fun <*> renormLists renormArg args <*> pure reps
  MPureRecCall fun args depth reps -> do
    fun' <- renormIdent fun; args' <- renormLists renormArg args
    pure (MPureRecCall fun' args' depth reps)
  MUnboxedReturn con args -> MUnboxedReturn <$> renormIdent con <*> renormLists renormArg args
  MAllocCon mode con args -> MAllocCon mode <$> renormIdent con <*> renormLists renormArg args
  MAllocSelector field con scrut -> do
    con' <- renormIdent con; scrut' <- renormArg scrut
    pure (MAllocSelector field con' scrut')
  MSpeculativeEval budget fast fallback -> do
    fast' <- renormExpr fast; fallback' <- renormExpr fallback
    pure (MSpeculativeEval budget fast' fallback')
  MRegionVirtualCon con args -> MRegionVirtualCon <$> renormIdent con <*> renormLists renormArg args
  MTmcLoop hole input nil cons elemFn tailFn -> do
    hole' <- renormBinder hole; input' <- renormArg input; nil' <- renormExpr nil
    cons' <- renormIdent cons; elemFn' <- renormIdent elemFn; tailFn' <- renormIdent tailFn
    pure (MTmcLoop hole' input' nil' cons' elemFn' tailFn')
  MManagedSlice owner off len -> do
    owner' <- renormArg owner; off' <- renormArg off; len' <- renormArg len
    pure (MManagedSlice owner' off' len')
  MSimdCountedLoop width idx bound body -> do
    idx' <- renormBinder idx; bound' <- renormArg bound; body' <- renormExpr body
    pure (MSimdCountedLoop width idx' bound' body')
  MMakeHaskellWeak key val fin -> do
    key' <- renormArg key; val' <- renormArg val; fin' <- renormMaybeArg fin
    pure (MMakeHaskellWeak key' val' fin')
  MChargeBytes n body -> MChargeBytes n <$> renormExpr body
  where
    renormMaybeIdent Nothing = pure Nothing
    renormMaybeIdent (Just ident) = Just <$> renormIdent ident
    renormMaybeArg Nothing = pure Nothing
    renormMaybeArg (Just arg) = Just <$> renormArg arg
    renormLet mk rec binds body = do
      binds' <- renormLists renormBind binds; body' <- renormExpr body
      pure (mk rec binds' body')

renormRhs :: MstgRhs -> Renorm MstgRhs
renormRhs rhs = case rhs of
  MClosure update ccs free args body typeReps deadEnd -> do
    free' <- renormLists renormIdent free; args' <- renormLists renormBinder args
    body' <- renormExpr body
    pure (MClosure update ccs free' args' body' typeReps deadEnd)
  MConRhs ccs con args ticks -> do
    con' <- renormIdent con; args' <- renormLists renormArg args
    pure (MConRhs ccs con' args' ticks)
  MThunk body -> MThunk <$> renormExpr body
  MSingleEntry body -> MSingleEntry <$> renormExpr body
  MSelector field con scrut -> do
    con' <- renormIdent con; scrut' <- renormArg scrut
    pure (MSelector field con' scrut')

renormBind :: MstgBind -> Renorm MstgBind
renormBind (MstgBind binder rhs) = do
  binder' <- renormBinder binder; rhs' <- renormRhs rhs
  pure (MstgBind binder' rhs')

renormItem :: MstgItem -> Renorm MstgItem
renormItem (MBindGroup rec binds) = MBindGroup rec <$> renormLists renormBind binds
renormItem (MStringItem binder bytes) = MStringItem <$> renormBinder binder <*> pure bytes

renormDataCon :: MstgDataCon -> Renorm MstgDataCon
renormDataCon (MstgDataCon con tycon tag arity layout) = do
  con' <- renormIdent con; tycon' <- renormIdent tycon
  pure (MstgDataCon con' tycon' tag arity layout)

renormTyCon :: MstgTyCon -> Renorm MstgTyCon
renormTyCon (MstgTyCon tycon ctors) = do
  tycon' <- renormIdent tycon; ctors' <- renormLists renormCtor ctors
  pure (MstgTyCon tycon' ctors')
  where
    renormCtor (con, tag) = do con' <- renormIdent con; pure (con', tag)

renormExternal :: MstgExternal -> Renorm MstgExternal
renormExternal (MstgExternal ident arity lf details reps deadEnd) =
  MstgExternal <$> renormIdent ident <*> pure arity <*> pure lf <*> pure details
    <*> pure reps <*> pure deadEnd

-- | Canonicalize source binder uniques (see Note [Canonical binder
-- uniques in .bmstg]): alpha-equivalent modules normalize to the
-- same module, hence to the same 'encodeBmstgBytes' and CAS digest.
normalizeBmstgBinderUniques :: MstgModule -> MstgModule
normalizeBmstgBinderUniques mm = fst (runRenorm go (NormState Map.empty 0))
  where
    go = do
      dataCons' <- renormLists renormDataCon (mstgDataCons mm)
      tyCons' <- renormLists renormTyCon (mstgTyCons mm)
      externals' <- renormLists renormExternal (mstgExternals mm)
      items' <- renormLists renormItem (mstgItems mm)
      pure (MstgModule (mstgUnit mm) (mstgName mm) (mstgTarget mm)
        (mstgJstgVersion mm) (mstgHeader mm) (mstgAdvisory mm)
        dataCons' tyCons' externals' items')

-- | Hard input-size bound for one @.bmstg@\/@.mstg@ pipe stream
-- (INV-QUAL-003): a bit-flipped length field or an unbounded stdin
-- producer must fail closed before the thaw allocates in proportion
-- to a claimed length, never after. 256 MiB is orders of magnitude
-- above any single-module corpus frame while keeping one stage's
-- resident input bounded and auditable.
maxBmstgInputBytes :: Int
maxBmstgInputBytes = 268435456

-- | Refuse a claimed stream length past 'maxBmstgInputBytes' (pure
-- in the length so the refusal itself allocates nothing).
bmstgLengthChecked :: Int -> Either String ()
bmstgLengthChecked n
  | n < 0 = Left "bmstg pipe: negative stream length"
  | n > maxBmstgInputBytes =
      Left
        ( "bmstg pipe: stream length " ++ show n
            ++ " exceeds bound " ++ show maxBmstgInputBytes
        )
  | otherwise = Right ()

-- Note [Normalized .bmstg decode for deterministic fanout]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The checked doors return 'normalizeBmstgBinderUniques' of the thawed
-- module, not the module as thawed. Alpha-variant producers (same source,
-- different local uniques) freeze to different @.bmstg@ bytes, and some
-- backends (WasmGC measured at w276-s8d) embed those uniques in their
-- artifacts, so fanning out the as-thawed module is not deterministic
-- across producers. Acceptance is unchanged in kind: the input must be
-- the canonical freeze of the thawed module or of its normalization
-- ('encodeBmstgBytes' output); anything else still refuses. Normalizing
-- on decode makes every downstream stage (opt, encode, per-target
-- compile) a function of the alpha-equivalence class only.

-- | Checked @.bmstg@ decode for pipe stages: size bound, then thaw
-- (magic\/version, truncation and trailing bytes fail closed in
-- 'thawBinary'), demand the canonical re-freeze equals the input,
-- pass the lint boundary, and return the binder-normalized module
-- (see Note [Normalized .bmstg decode for deterministic fanout]).
-- Module\/ADT\/target metadata rides in the freeze, so a checked
-- round trip loses nothing across stages.
decodeBmstgBytesChecked :: BS.ByteString -> Either String MstgModule
decodeBmstgBytesChecked bytes = do
  bmstgLengthChecked (BS.length bytes)
  mm <- thawBinary bytes
  let normalized = normalizeBmstgBinderUniques mm
  if freezeBinary mm == bytes || freezeBinary normalized == bytes
    then lintChecked normalized
    else Left "bmstg pipe: re-frozen bytes differ from input (not canonical)"

-- | Exception-safe 'decodeBmstgBytesChecked': any crash (index,
-- overflow, pattern failure) inside the pure thaw\/freeze\/lint on
-- corrupt bytes becomes a refusal, never a process crash. The guard
-- deep-forces the verdict (see Note [Bounded .bmstg front doors])
-- before it is returned, so no deferred thunk can crash later.
decodeBmstgBytesCheckedSafe :: BS.ByteString -> IO (Either String MstgModule)
decodeBmstgBytesCheckedSafe bytes =
  guardBmstgDecode (decodeBmstgBytesChecked bytes)

-- | Exception-safe 'decodeBmstgStreamChecked' (see
-- 'decodeBmstgBytesCheckedSafe').
decodeBmstgStreamCheckedSafe :: BS.ByteString -> IO (Either String MstgModule)
decodeBmstgStreamCheckedSafe bytes =
  guardBmstgDecode (decodeBmstgStreamChecked bytes)

-- Note [Bounded .bmstg front doors]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every @.bmstg@ entry in this pipe fails closed on hostile bytes:
-- 'decodeBmstgBytes' applies the 'maxBmstgInputBytes' length bound
-- before 'thawBinary' (whose cursor refuses cyclic\/oversized ULEB128,
-- truncation, trailing bytes and over-deep nesting), and the
-- exception-safe front doors additionally deep-force their verdict
-- through 'guardBmstgDecode'. Forcing only to WHNF would let a lazy
-- crash in a deferred module field escape the guard and surface in
-- the caller as a process crash, so the measure below freezes the
-- module both ways inside the protected 'evaluate'.
guardBmstgDecode :: Either String MstgModule -> IO (Either String MstgModule)
guardBmstgDecode result = do
  r <- try (evaluate (measure result)) :: IO (Either SomeException Int)
  case r of
    Left e -> return (Left ("bmstg pipe: decode refused after exception: " ++ show e))
    Right _ -> return result
  where
    measure (Left e) = length e
    measure (Right mm) = BS.length (freezeBinary mm) + BS.length (freezeText mm)

-- | INV-COMP-008 epoch key for one (fingerprint, target, module):
-- hex 'casTargetKey' over the module's canonical @.bmstg@ bytes.
-- A stale epoch or a different target derives a different key.
casEpochKey :: CasFingerprint -> String -> MstgModule -> String
casEpochKey fp target mm =
  casKeyHex (casTargetKey fp target (mstgUnit mm ++ "/" ++ mstgName mm) (encodeBmstgBytes mm) [])

-- | Epoch-scoped lookup: a hit binds fingerprint, schema, target
-- and exact module bytes; anything else is a miss, never a serve.
casLookupEpoch :: CasFingerprint -> String -> CasStore -> MstgModule -> Maybe BS.ByteString
casLookupEpoch fp target (CasStore store) mm = Map.lookup (casEpochKey fp target mm) store

-- | Insert bytes under their epoch key.
casInsertEpoch :: CasFingerprint -> String -> CasStore -> MstgModule -> BS.ByteString -> CasStore
casInsertEpoch fp target (CasStore store) mm bytes =
  CasStore (Map.insert (casEpochKey fp target mm) bytes store)

-- | Split modules into epoch misses with hit\/miss accounting.
casProbeEpoch :: CasFingerprint -> String -> CasStore -> [MstgModule] -> ([MstgModule], CasStats)
casProbeEpoch fp target store mms = (misses, CasStats hits (length misses))
  where
    misses = [mm | mm <- mms, casLookupEpoch fp target store mm == Nothing]
    hits = length mms - length misses

-- ------------------------------------------------------------ DAG epoch cache

-- | Stable DAG unit id of one module (@\<unit\>/\<name\>@, the same
-- spelling 'casEpochKey' uses for the whole-module key).
casDagUnitId :: MstgModule -> String
casDagUnitId mm = mstgUnit mm ++ "/" ++ mstgName mm

-- | One module paired with its 'CasDagPlan' (effective key, effective
-- dependency keys, topological depth).
data CasDagModulePlan = CasDagModulePlan
  { cdmpModule :: MstgModule
  , cdmpPlan :: CasDagPlan
  } deriving (Eq, Show)

-- | Plan a multi-module batch: dependencies are the in-batch
-- 'moduleDepKeys' of each module (out-of-batch references are bound
-- by the fingerprint epoch, not by source keys), sources are the
-- canonical freezes. Duplicate module keys, an empty target, and
-- (via 'planCasDag') structurally broken batches fail closed; the
-- result pairs each input module (input order) with its plan, whose
-- depth records the dependencies-first topological layer.
casDagPlanModules :: CasFingerprint -> String -> [MstgModule] -> Either String [CasDagModulePlan]
casDagPlanModules fp target mms = do
  plans <- planCasDag fp target [specOf mm | mm <- mms]
  let byUnit = Map.fromList [(cdpUnitId p, p) | p <- plans]
  mapM
    ( \mm -> case Map.lookup (casDagUnitId mm) byUnit of
        Just p -> Right (CasDagModulePlan mm p)
        Nothing -> Left ("cas-dag: no plan for module " ++ casDagUnitId mm))
    mms
  where
    inBatch = Set.fromList (map moduleKey mms)
    specOf mm = CasDagSpec
      { cdsUnitId = casDagUnitId mm
      , cdsSource = encodeBmstgBytes mm
      , cdsDeps =
          [ mstgUnit' ++ "/" ++ mstgName'
          | (mstgUnit', mstgName') <- Set.toList (moduleDepKeys mm)
          , (mstgUnit', mstgName') `Set.member` inBatch
          ]
      }

-- | DAG-epoch lookup by planned key hex; a hit binds fingerprint,
-- target, exact module bytes, and the transitive dependency closure.
casLookupDagKey :: CasStore -> String -> Maybe BS.ByteString
casLookupDagKey (CasStore store) keyHex = Map.lookup keyHex store

-- | Insert a whole batch under its DAG keys (canonical freezes as
-- values): explicit strict tail recursion with a seq-forced store.
casStoreDagModules :: CasFingerprint -> String -> CasStore -> [MstgModule] -> Either String CasStore
casStoreDagModules fp target store mms = do
  planned <- casDagPlanModules fp target mms
  let step acc [] = acc
      step (CasStore acc) (CasDagModulePlan mm p : rest) =
        let acc' = Map.insert (cdpKeyHex p) (encodeBmstgBytes mm) acc
         in acc' `seq` step (CasStore acc') rest
  Right (step store planned)

-- | Split a batch into DAG-epoch misses with hit\/miss accounting:
-- an edited leaf misses itself and every transitive dependent, an
-- untouched unrelated module still hits.
casProbeDag :: CasFingerprint -> String -> CasStore -> [MstgModule] -> Either String ([MstgModule], CasStats)
casProbeDag fp target store mms = do
  planned <- casDagPlanModules fp target mms
  let keyOf = Map.fromList [(casDagUnitId (cdmpModule p), cdpKeyHex (cdmpPlan p)) | p <- planned]
      misses =
        [ mm
        | mm <- mms
        , case Map.lookup (casDagUnitId mm) keyOf of
            Just hex -> casLookupDagKey store hex == Nothing
            Nothing -> True
        ]
  Right (misses, CasStats (length mms - length misses) (length misses))

-- ------------------------------------------------------------ opt tiers

-- Note [Opt-tier CAS isolation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The optimization tier (@-O0@\/@-O1@\/@-O2@) changes the optimized
-- module bytes, so it is part of the cache identity (INV-COMP-008):
-- an entry stored under one tier must never serve another. The plain
-- epoch\/DAG keys above bind fingerprint, target and exact module
-- bytes, but a caller-built fingerprint may carry @cfOptLevel = 0@
-- regardless of the tier actually run, so the tiered keys here bind
-- the tier three times over: 'optTierTarget' suffixes the target string fed
-- to 'casTargetKey', @cfOptLevel@ is overridden with the tier
-- level, and 'PkgCasFormat.pkgCasOptLevelTag' is bound as a key
-- component of the epoch key. Any one alone separates the tiers;
-- together they stay separated even if one binding site is bypassed.
-- Switching tiers is
-- a clean miss (rebuild), never an error and never a stale serve.
-- The tier also selects the pass pipeline through 'optSelectionForTier'
-- (@-O0@: no passes; @-O1@: the cheap peephole pass only; @-O2@: the
-- default full pipeline), so the stored optimized bytes themselves
-- differ, not merely their keys.

-- | Optimization tier selectable by @-O0@\/@-O1@\/@-O2@.
data OptTier = Opt0 | Opt1 | Opt2 deriving (Eq, Ord, Show)

-- | Tier spelling used in target suffixes and diagnostics.
optTierName :: OptTier -> String
optTierName Opt0 = "-O0"
optTierName Opt1 = "-O1"
optTierName Opt2 = "-O2"

-- | Tier level bound into the CAS fingerprint profile.
optTierLevel :: OptTier -> Word8
optTierLevel Opt0 = 0
optTierLevel Opt1 = 1
optTierLevel Opt2 = 2

-- | The tier an @-O@ flag spelling selects: @-O@ alone is the GHC
-- @-O1@ spelling, and the long @--opt-O<n>@ spellings (@--opt-O@ is
-- @--opt-O1@) select the same tiers; anything else (@-O3@, @-Ofast@,
-- @--opt-O3@, ...) is 'Nothing'.
optTierForArg :: String -> Maybe OptTier
optTierForArg "-O" = Just Opt1
optTierForArg "-O0" = Just Opt0
optTierForArg "-O1" = Just Opt1
optTierForArg "-O2" = Just Opt2
optTierForArg "--opt-O" = Just Opt1
optTierForArg "--opt-O0" = Just Opt0
optTierForArg "--opt-O1" = Just Opt1
optTierForArg "--opt-O2" = Just Opt2
optTierForArg _ = Nothing

-- | Pass selection for a tier, in the 'PipeOptions' @poOptSel@ shape
-- (outer 'Just' records that a tier flag was given).
optSelectionForTier :: OptTier -> Maybe [String]
optSelectionForTier Opt0 = Just ["none"]
optSelectionForTier Opt1 = Just ["peephole"]
optSelectionForTier Opt2 = Nothing

-- | The tier a pass selection came from, when it is exactly one of
-- the tier spellings; 'Nothing' for custom pass lists. The absent
-- selection (flag never given) is the default @-O2@ pipeline.
optTierOfSelection :: Maybe (Maybe [String]) -> Maybe OptTier
optTierOfSelection Nothing = Just Opt2
optTierOfSelection (Just Nothing) = Just Opt2
optTierOfSelection (Just (Just [])) = Just Opt0
optTierOfSelection (Just (Just ["none"])) = Just Opt0
optTierOfSelection (Just (Just ["peephole"])) = Just Opt1
optTierOfSelection (Just (Just _)) = Nothing

-- | The tier when no @-O@ flag is given: the previous default
-- (full pipeline) behaviour, named @-O2@.
defaultOptTier :: OptTier
defaultOptTier = Opt2

-- | Target string namespaced by tier, e.g. @jvm25\/-O0@.
optTierTarget :: String -> OptTier -> String
optTierTarget target tier = target ++ "/" ++ optTierName tier

-- | Tier-bound epoch key: see Note [Opt-tier CAS isolation].
casEpochKeyOpt :: CasFingerprint -> String -> OptTier -> MstgModule -> String
casEpochKeyOpt fp target tier mm =
  casKeyHex (casTargetKey (fp {cfOptLevel = optTierLevel tier})
    (optTierTarget target tier) (casDagUnitId mm) (encodeBmstgBytes mm)
    [pkgCasOptLevelTag (optTierLevel tier)])

-- | Tier-scoped lookup: a hit under a different tier is a miss.
casLookupEpochOpt :: CasFingerprint -> String -> OptTier -> CasStore -> MstgModule -> Maybe BS.ByteString
casLookupEpochOpt fp target tier (CasStore store) mm =
  Map.lookup (casEpochKeyOpt fp target tier mm) store

-- | Insert bytes under their tier-bound epoch key.
casInsertEpochOpt :: CasFingerprint -> String -> OptTier -> CasStore -> MstgModule -> BS.ByteString -> CasStore
casInsertEpochOpt fp target tier (CasStore store) mm bytes =
  CasStore (Map.insert (casEpochKeyOpt fp target tier mm) bytes store)

-- | Split modules into tier-scoped epoch misses with hit\/miss counts.
casProbeEpochOpt :: CasFingerprint -> String -> OptTier -> CasStore -> [MstgModule] -> ([MstgModule], CasStats)
casProbeEpochOpt fp target tier store mms =
  (misses, CasStats hits (length misses))
  where
    misses = [mm | mm <- mms, casLookupEpochOpt fp target tier store mm == Nothing]
    hits = length mms - length misses

-- | DAG plan under a tier-namespaced target (see
-- Note [Opt-tier CAS isolation]).
casDagPlanModulesOpt :: CasFingerprint -> String -> OptTier -> [MstgModule] -> Either String [CasDagModulePlan]
casDagPlanModulesOpt fp target tier =
  casDagPlanModules (fp {cfOptLevel = optTierLevel tier}) (optTierTarget target tier)

-- | Insert a batch under its tier-bound DAG keys.
casStoreDagModulesOpt :: CasFingerprint -> String -> OptTier -> CasStore -> [MstgModule] -> Either String CasStore
casStoreDagModulesOpt fp target tier store mms =
  casStoreDagModules (fp {cfOptLevel = optTierLevel tier}) (optTierTarget target tier) store mms

-- | Split a batch into tier-scoped DAG misses with hit\/miss counts.
casProbeDagOpt :: CasFingerprint -> String -> OptTier -> CasStore -> [MstgModule] -> Either String ([MstgModule], CasStats)
casProbeDagOpt fp target tier store mms =
  casProbeDag (fp {cfOptLevel = optTierLevel tier}) (optTierTarget target tier) store mms

-- Note [Signature-selective CAS reuse]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The whole-module DAG keys above bind a dependent to its
-- dependencies' whole-module keys, so any upstream edit (even a
-- body-only one that cannot change downstream code) misses every
-- dependent and forces a full -O2 re-optimization there.
-- 'moduleSignatureBytes' projects a module onto its signature:
-- unit/name, data-constructor and type-constructor tables,
-- externals, top-level binder identities with their reps and
-- exported flags, closure capture/argument shapes with type reps,
-- and constructor-rhs arities; every body expression is stubbed to
-- one constant and header/advisory envelopes are dropped. The
-- cas*SigDag*Opt keys then run 'planCasDagIface' (Note
-- [ModIface-Selective DAG Keys] in PkgCasWriter) under the tier
-- namespace: an unchanged or body-only-edited upstream module keeps
-- its signature key, so downstream dependents still hit and skip
-- 'runMstgOptPhase'; a signature edit changes the interface key and
-- deterministically misses the edited module and every transitive
-- dependent, while unrelated modules still hit. A probe miss is the
-- exact roster that must re-enter the -O2 pipeline; hits are reused
-- bytes, never re-optimized.

-- | Canonical bytes of a module's signature projection (see
-- Note [Signature-selective CAS reuse]). Body-only edits are
-- invisible here; binder, rep, table, or shape edits are not.
moduleSignatureBytes :: MstgModule -> BS.ByteString
moduleSignatureBytes mm =
  encodeBmstgBytes mm
    { mstgHeader = []
    , mstgAdvisory = []
    , mstgItems = map sigItem (mstgItems mm)
    }
  where
    stubExpr = MLit (NumberLit "int" "0")
    sigRhs (MClosure upd ccs free args _body typeReps deadEnd) =
      MClosure upd ccs free args stubExpr typeReps deadEnd
    sigRhs (MConRhs con ident args names) =
      MConRhs con ident (map (const (MLitArg (NumberLit "int" "0"))) args) names
    sigRhs (MThunk _body) = MThunk stubExpr
    sigRhs (MSingleEntry _body) = MSingleEntry stubExpr
    sigRhs (MSelector idx con _scrut) = MSelector idx con (MLitArg (NumberLit "int" "0"))
    sigItem (MBindGroup recursive binds) =
      MBindGroup recursive [MstgBind binder (sigRhs rhs) | MstgBind binder rhs <- binds]
    sigItem (MStringItem binder text) = MStringItem binder text

-- | Signature-selective DAG plan under a tier-namespaced target
-- (see Note [Signature-selective CAS reuse]).
casSigDagPlanModulesOpt :: CasFingerprint -> String -> OptTier -> [MstgModule] -> Either String [CasDagModulePlan]
casSigDagPlanModulesOpt fp target tier mms = do
  plans <- planCasDagIface (fp {cfOptLevel = optTierLevel tier}) (optTierTarget target tier)
    [specOf mm | mm <- mms]
  let byUnit = Map.fromList [(cdpUnitId p, p) | p <- plans]
  mapM
    ( \mm -> case Map.lookup (casDagUnitId mm) byUnit of
        Just p -> Right (CasDagModulePlan mm p)
        Nothing -> Left ("cas-sig-dag: no plan for module " ++ casDagUnitId mm))
    mms
  where
    inBatch = Set.fromList (map moduleKey mms)
    specOf mm = CasIfaceDagSpec
      { cidsUnitId = casDagUnitId mm
      , cidsSource = encodeBmstgBytes mm
      , cidsIface = moduleSignatureBytes mm
      , cidsDeps =
          [ unit' ++ "/" ++ name'
          | (unit', name') <- Set.toList (moduleDepKeys mm)
          , (unit', name') `Set.member` inBatch
          ]
      }

-- | Insert a batch under its signature-selective tier-bound DAG keys.
casStoreSigDagModulesOpt :: CasFingerprint -> String -> OptTier -> CasStore -> [MstgModule] -> Either String CasStore
casStoreSigDagModulesOpt fp target tier store mms = do
  planned <- casSigDagPlanModulesOpt fp target tier mms
  let step acc [] = acc
      step (CasStore acc) (CasDagModulePlan mm p : rest) =
        let acc' = Map.insert (cdpKeyHex p) (encodeBmstgBytes mm) acc
         in acc' `seq` step (CasStore acc') rest
  Right (step store planned)

-- | Split a batch into signature-selective misses: the exact roster
-- needing -O2 re-optimization. Unchanged and body-only-edited
-- upstreams hit for their dependents; signature edits miss every
-- transitive dependent. Structurally broken batches (including the
-- empty batch) fail closed via 'planCasDagIface'.
casProbeSigDagOpt :: CasFingerprint -> String -> OptTier -> CasStore -> [MstgModule] -> Either String ([MstgModule], CasStats)
casProbeSigDagOpt fp target tier store mms = do
  planned <- casSigDagPlanModulesOpt fp target tier mms
  let keyOf = Map.fromList [(casDagUnitId (cdmpModule p), cdpKeyHex (cdmpPlan p)) | p <- planned]
      misses =
        [ mm
        | mm <- mms
        , case Map.lookup (casDagUnitId mm) keyOf of
            Just hex -> casLookupDagKey store hex == Nothing
            Nothing -> True
        ]
  Right (misses, CasStats (length mms - length misses) (length misses))

-- | Digest of one topo layer: OS SHA-256 over the member canonical
-- bytes concatenated in ascending digest order, so layer order and file
-- layout never affect the key. ('MstgModule' has no 'Ord'; the
-- 'Map' keys carry the order.)
sccLayerDigest :: [MstgModule] -> String
sccLayerDigest mms = hashToHex (hashRaw (BS.concat orderedBytes))
  where
    -- One strict left fold with per-digest cons yields exactly the
    -- per-key order @Map.fromListWith (++)@ produces (later members
    -- first), in @O(N log N)@ total with no per-step '(++)'
    -- (see Note [B3 PkgCas Slices Perf]).
    byDigest = insertMany Map.empty mms
    insertMany acc [] = acc
    insertMany acc (mm : rest) =
      let acc' = insertOne acc mm
       in acc' `seq` insertMany acc' rest
    insertOne acc mm =
      let key = casDigestModule mm
          bytes = encodeBmstgBytes mm
      in Map.insert key (bytes : Map.findWithDefault [] key acc) acc
    orderedBytes = concat (Map.elems byDigest)

-- ---------------------------------------------------------------------------
-- Haskell sources: DeclSCC producer (PhaseHs)
-- ---------------------------------------------------------------------------

-- | One lowered Haskell unit: the lint-clean merged module plus the
-- per-SCC work list in dependency order. @huSccKeys@ are the
-- deterministic @scc:occ1+occ2@ keys; @huSccHashes@ pairs each key with
-- its @(H_sem, H_mstg)@ content hashes, which are the CAS identity of
-- the SCC across file splits and rebuilds.
data HsUnit = HsUnit
  { huModule :: MstgModule
  , huSccKeys :: [String]
  , huSccHashes :: [(String, String, String)]
  , huSccCount :: Int
  , huModuleCount :: Int
  } deriving (Eq, Show)

-- | Lower @.hs@\/@.lhs@ sources through the pure DeclSCC unit frontend:
-- parse, typecheck and lower the whole unit with zero @.hs-boot@ files,
-- dissolving cross-file cycles into single SCC binding groups. The
-- resulting module is lint-clean by construction ('DeclSccToMstg'
-- refuses otherwise). The 'Int' argument is the frontend worker count.
lowerHsSources :: Int -> [(FilePath, String)] -> IO (Either String HsUnit)
lowerHsSources jobs files = do
  result <- Decl.compileDeclUnit jobs files
  case result of
    Left err -> return (Left ("PhaseHs DeclSCC: " ++ err))
    Right unit -> return (Right HsUnit
      { huModule = Decl.duModule unit
      , huSccKeys = map Decl.swKey (Decl.duSccWork unit)
      , huSccHashes =
          [ (Decl.swKey work, Decl.swHsem work, Decl.swHmstg work)
          | work <- Decl.duSccWork unit
          ]
      , huSccCount = length (Decl.duSccWork unit)
      , huModuleCount = length (Decl.duModules unit)
      })

-- ---------------------------------------------------------------------------
-- Composable pipe stages: --from-mstg[-] / --dump-bmstg[-] / --to-target
-- ---------------------------------------------------------------------------

-- | Stage flags layered over 'PipeOptions': @--from-mstg@ (optionally
-- with a separate or @=@-attached @-@ operand, meaning stdin) reads one
-- stdin @.mstg@\/@.bmstg@ stream, auto-detected ('thawAny' semantics);
-- @--dump-bmstg -@ / @-ddump-bmstg@, @--dump-mstg -@ / @-ddump-mstg@ and
-- the @--dump-*-stdout@ spellings write the canonical freeze to stdout;
-- @--to-target=@ selects the single backend emitted by the stage
-- (@jvm@, @llvm-bc@, @wasmgc@, @clr@, or a canonical name; stored raw
-- here and resolved fail-closed by 'resolveStageBackend' through
-- @UnifiedBackendPipeline@, see Note [W284 Backend Stage Binding]).
-- Stages compose as
-- @ghc --dump-bmstg - \| ghc --from-mstg - --to-target=jvm@.
-- Short pipe spellings are aliases: @--emit-bmstg@ for
-- @--dump-bmstg@, @--opt[=passes]@ for @--opt-mstg@, @--target@ for
-- @--to-target@, so @--emit-bmstg - \| --from-mstg - --opt --target=jvm@
-- composes identically to the long spellings.
data StagePipeOpts = StagePipeOpts
  { spoFromMstgStdout :: Bool
  , spoDumpStdout :: Bool
  , spoDumpBinary :: Bool
  , spoPipeOpts :: PipeOptions
  , spoToTarget :: Maybe String
  } deriving (Eq, Show)

-- | Defaults: no stdin re-entry, no stdout dump, no target selection.
defaultStagePipeOpts :: StagePipeOpts
defaultStagePipeOpts = StagePipeOpts False False False defaultPipeOptions Nothing

-- | Parse stage flags (extracted before the base parser, which
-- refuses unknown @-@ flags) plus the ordinary pipe flags and inputs.
-- A lone @-@ operand of @--from-mstg@ \/ @--dump-bmstg@ \/ @--dump-mstg@
-- is consumed as the stdin\/stdout marker, never collected as an input
-- path; empty @=@ operands and a missing @--to-target@ operand fail
-- closed. After @--@ nothing is extracted.
parseStagePipeArgs :: [String] -> Either String (StagePipeOpts, [FilePath])
parseStagePipeArgs args = do
  (acc, rest) <- extract defaultStagePipeOpts args
  (po, paths) <- parsePipeArgs rest
  Right (acc {spoPipeOpts = po}, paths)
  where
    extract acc [] = Right (acc, [])
    extract acc ("--" : rest) = (\(a, rs) -> (a, "--" : rs)) <$> extract acc rest
    extract acc (arg : rest)
      -- @--target@ is the short pipe alias of @--to-target@.
      -- See Note [W287 Stage Backend Spelling Parity]: the unified
      -- @-fbackend@\/@--backend@ spellings are stage aliases too,
      -- and every spelling feeds 'noteStageTarget'.
      | arg == "--to-target" || arg == "--target"
        || arg == "-fbackend" || arg == "--backend" = case rest of
          [] -> Left ("missing argument to flag " ++ arg)
          (val : more) -> noteStageTarget acc val more
      | "--to-target=" `isPrefixOf` arg || "--target=" `isPrefixOf` arg =
          let val = drop 1 (dropWhile (/= '=') arg)
          in noteStageTarget acc val rest
      | "-fbackend=" `isPrefixOf` arg =
          noteStageTarget acc (drop (length "-fbackend=") arg) rest
      | "--backend=" `isPrefixOf` arg =
          noteStageTarget acc (drop (length "--backend=") arg) rest
      | arg == "--from-mstg" = case rest of
          ("-" : more) -> extract (acc {spoFromMstgStdout = True}) more
          _ -> extract (acc {spoFromMstgStdout = True}) rest
      | "--from-mstg=" `isPrefixOf` arg =
          let val = drop (length "--from-mstg=") arg
          in if null val
            then Left "empty argument to flag --from-mstg"
            else if val == "-"
              then extract (acc {spoFromMstgStdout = True}) rest
              else (\(a, rs) -> (a {spoFromMstgStdout = False}, val : rs))
                     <$> extract acc rest
      -- @--emit-bmstg@ is the pipe alias of @--dump-bmstg@ (stdout).
      | arg == "--dump-bmstg" || arg == "-ddump-bmstg" || arg == "--emit-bmstg" = case rest of
          ("-" : more) -> noteDump acc True more
          _ -> noteDump acc True rest
      | "--dump-bmstg=" `isPrefixOf` arg || "--emit-bmstg=" `isPrefixOf` arg =
          let val = drop 1 (dropWhile (/= '=') arg)
          in if val == "-"
            then noteDump acc True rest
            else Left ("refused --dump-bmstg operand " ++ show val ++ " (want - for stdout)")
      | arg == "--dump-mstg" || arg == "-ddump-mstg" = case rest of
          ("-" : more) -> noteDump acc False more
          _ -> noteDump acc False rest
      | "--dump-mstg=" `isPrefixOf` arg =
          let val = drop (length "--dump-mstg=") arg
          in if val == "-"
            then noteDump acc False rest
            else Left ("refused --dump-mstg operand " ++ show val ++ " (want - for stdout)")
      | arg == "--dump-mstg-stdout" =
          noteDump acc False rest
      | arg == "--dump-bmstg-stdout" =
          noteDump acc True rest
      | otherwise = (\(a, rs) -> (a, arg : rs)) <$> extract acc rest
    -- See Note [W287 Stage Backend Spelling Parity]: one stage, one
    -- backend and one dump format. Identical repeats are benign;
    -- distinct selections fail closed instead of last-wins.
    noteStageTarget acc val more
      | null val = Left "empty argument to flag --to-target"
      | otherwise = case spoToTarget acc of
          Nothing -> extract (acc {spoToTarget = Just val}) more
          Just prev
            | prev == val -> extract acc more
            | otherwise ->
                Left
                  ( "conflicting stage targets: '" ++ prev ++ "' vs '"
                      ++ val ++ "' (a pipe stage emits exactly one backend)"
                  )
    noteDump acc binary more
      | spoDumpStdout acc && spoDumpBinary acc /= binary =
          Left "conflicting stage dump formats: --dump-bmstg and --dump-mstg both select stdout (at most one dump format)"
      | otherwise =
          extract (acc {spoDumpStdout = True, spoDumpBinary = binary}) more

-- ---------------------------------------------------------------------------
-- Backend selection over serializable stages
-- ---------------------------------------------------------------------------

-- | One resolved pipe-stage backend selection: the registry leg, its
-- canonical in-tree @--target@ spelling, the exact 'TargetProfile'
-- for that spelling, and the emission artifact extension. Produced
-- only by 'resolveStageBackend' (fail-closed); a raw @spoToTarget@
-- string is never a selection. See Note [W284 Backend Stage Binding].
data BackendStage = BackendStage
  { bsBackend :: UnifiedBackend
  , bsSpelling :: String
  , bsProfile :: TargetProfile
  , bsArtifact :: String
  } deriving (Eq, Show)

-- | Resolve one @--to-target@ spelling to its backend stage through
-- the unified registry ('parseBackendTargetsStrict' in
-- @UnifiedBackendPipeline@: backend names, @--target@ spellings and
-- GHC @-f@ codegen switches all resolve there, aliases counting as
-- the same leg). The pipe alias @llvm-bc@ (the
-- @StgMultiTargetPipeline@ spelling) maps to the @llvm@ leg first.
-- Fails closed on an empty, @all@, or unknown spelling; the native
-- leg (@ncg@\/@-fasm@\/@aarch64-apple-darwin@) has no in-tree MSTG
-- emission artifact ('backendEmitArtifact') and is refused rather
-- than misrouted. The profile is taken at the canonical spelling,
-- so 'targetProfileFor'\\'s unknown-id fallback can never silently
-- re-profile a stage. See Note [W284 Backend Stage Binding].
resolveStageBackend :: String -> Either String BackendStage
resolveStageBackend spelling
  | null spelling = Left "stage: empty --to-target (a pipe stage emits exactly one backend)"
  | spelling == "all" =
      Left "stage: --to-target=all refused (a pipe stage emits exactly one backend)"
  | otherwise = do
      leg <- resolveLeg spelling
      artifact <- backendEmitArtifact leg
      let canonical = backendTargetSpelling leg
      Right BackendStage
        { bsBackend = leg
        , bsSpelling = canonical
        , bsProfile = targetProfileFor canonical
        , bsArtifact = artifact
        }
  where
    resolveLeg "llvm-bc" = Right BackendLLVM
    resolveLeg other = case parseBackendTargetsStrict [other] of
      Right [leg] -> Right leg
      Right _ -> Left ("stage: --to-target refused: " ++ show other)
      Left err -> Left ("stage: " ++ err)

-- | Plan the backend for one stage: an intermediate @ghc | ghc@
-- stage without @--to-target@ (a @--dump-bmstg@\/@--opt@ hop)
-- plans 'Nothing' and passes the serialized module on untouched;
-- a terminal stage plans exactly one backend. See Note [W284
-- Backend Stage Binding].
planStageBackend :: StagePipeOpts -> Either String (Maybe BackendStage)
planStageBackend opts = case spoToTarget opts of
  Nothing -> Right Nothing
  Just spelling -> Just <$> resolveStageBackend spelling

-- | Agree a decoded module with a planned stage: the module\\'s
-- target spelling must resolve to the stage\\'s leg, so a @jvm25@
-- module is never emitted through a @clr@ stage (or vice versa)
-- and an unknown module target fails closed instead of inheriting
-- the stage profile. See Note [W284 Backend Stage Binding].
checkStageModuleBackend :: BackendStage -> MstgModule -> Either String ()
checkStageModuleBackend stage mm =
  case resolveStageBackend (mstgTarget mm) of
    Left err ->
      Left
        ( "stage: module " ++ mstgName mm ++ " target " ++ show (mstgTarget mm)
            ++ " does not resolve (" ++ err ++ ")"
        )
    Right moduleStage
      | bsBackend moduleStage == bsBackend stage -> Right ()
      | otherwise ->
          Left
            ( "stage: cross-backend mismatch: module target "
                ++ show (mstgTarget mm) ++ " resolves to " ++ backendName (bsBackend moduleStage)
                ++ " but the stage selected " ++ backendName (bsBackend stage)
                ++ " (refusing rather than emitting one leg's object under another leg's ABI)"
            )

-- Note [W284 Backend Stage Binding]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The composable pipe (@ghc | ghc | ghc@) previously stored
-- @--to-target@ raw in 'spoToTarget' and left validation to an
-- unrelated module, while 'targetProfileFor' silently defaults any
-- unknown spelling to the JVM profile: together a typo could
-- re-profile (and mis-emit) a stage instead of failing. This binding
-- closes the seam in the pipe itself: 'resolveStageBackend' is the
-- single fail-closed door from a stage spelling to (leg, canonical
-- spelling, exact profile, artifact) through the unified registry
-- in @UnifiedBackendPipeline@, 'planStageBackend' lets intermediate
-- stages pass with no backend, and 'checkStageModuleBackend'
-- refuses cross-leg emission. The native leg is refused at this
-- door (no in-tree artifact), never defaulted to @jvm25@\/@jar@.
-- See Note [W284 Backend Stage Binding].

-- Note [W287 Stage Backend Spelling Parity]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The composable pipe stage previously accepted only
-- @--to-target@\/@--target@ for its terminal backend and silently
-- took the last spelling and the last dump format. It now also
-- accepts the unified @-fbackend=\<name\>@\/@--backend=\<name\>@
-- spellings (space and @=@ forms, storing the raw name for
-- 'resolveStageBackend', so @-fbackend=ncg@ still refuses at that
-- door), and 'noteStageTarget'\/'noteDump' make one stage emit
-- exactly one backend in exactly one dump format: identical
-- repeats are benign, distinct selections fail closed.
-- See Note [W287 Stage Backend Spelling Parity].

-- | The exact eight-byte binary pipe magic (see 'MstgCodec.binaryMagic').
bmstgPipeMagic :: BS.ByteString
bmstgPipeMagic = BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47, 0x03, 0x00, 0x00]

-- | Does this stream select the binary leg at the unified pipe door?
-- A leading @BMSTG@ selects binary, and so does every nonempty proper
-- prefix of the full magic (w291-g04, mirroring
-- @MstgCodec.losslessBinaryLeg@): a truncated pipe header such as
-- @BMS@ must refuse on the binary door with the magic diagnostic,
-- never fall through to the text leg. Canonical text streams start
-- with @(@, never with a magic prefix, so this cannot steal a text
-- input. Total on all inputs.
isBmstgPipePrefix :: BS.ByteString -> Bool
isBmstgPipePrefix bs =
  BS.take 5 bs == BS.pack [0x42, 0x4D, 0x53, 0x54, 0x47]
    || BS.take (BS.length bs) bmstgPipeMagic == bs

-- | Checked stream decode for pipe re-entry (the single stdin door):
-- an empty stream fails closed; a leading @BMSTG@ (or a truncated
-- magic prefix, see 'isBmstgPipePrefix') selects the binary codec
-- and anything else is canonical @.mstg@ text ('thawAny'); in both
-- cases the re-freeze must equal the input byte-for-byte, the module
-- must pass the deterministic lint boundary, and the returned module
-- is binder-normalized (see Note [Normalized .bmstg decode for
-- deterministic fanout]) before any backend or optimizer sees it.
decodeBmstgStreamChecked :: BS.ByteString -> Either String MstgModule
decodeBmstgStreamChecked bytes = do
  bmstgLengthChecked (BS.length bytes)
  if BS.null bytes
    then Left "bmstg pipe: empty stream"
    else
      if isBmstgPipePrefix bytes
        then decodeBmstgBytesChecked bytes
        else do
          mm <- thawAny bytes
          if freezeText mm == bytes
            then lintChecked (normalizeBmstgBinderUniques mm)
            else Left "bmstg pipe: re-frozen .mstg bytes differ from input (not canonical)"

-- | Read the stdin stream in binary mode (bounded: past
-- 'maxBmstgInputBytes' the stage refuses and stops consuming, so
-- an unbounded producer can neither OOM nor quadratic-append the
-- stage) and decode it exception-safely. Chunks are consed and
-- concatenated once. Truncated input fails in the thaw, never
-- partially.
readBmstgStdinChecked :: IO (Either String MstgModule)
readBmstgStdinChecked = do
  hSetBinaryMode stdin True
  accE <- go 0 []
  case accE of
    Left err -> return (Left err)
    Right chunks -> decodeBmstgStreamCheckedSafe (BS.concat (reverse chunks))
  where
    go total chunks = do
      chunk <- BS.hGet stdin 65536
      if BS.null chunk
        then return (Right chunks)
        else
          let total' = total + BS.length chunk
          in if total' > maxBmstgInputBytes
              then
                return
                  ( Left
                      ( "bmstg pipe: stream exceeds bound "
                          ++ show maxBmstgInputBytes
                          ++ " bytes"
                      )
                  )
              else go total' (chunk : chunks)

-- | Write exact bytes to stdout in binary mode and flush, so a target
-- artifact (@-o -@) or a @.bmstg@ dump (@--dump-bmstg -@) reaches the
-- next pipe stage byte-clean, with no text-mode translation.
writeBytesStdout :: BS.ByteString -> IO ()
writeBytesStdout bytes = do
  hSetBinaryMode stdout True
  BS.hPut stdout bytes
  hFlush stdout

-- | Write a canonical @.bmstg@ stream to stdout (@--dump-bmstg -@).
writeBmstgStdoutBytes :: BS.ByteString -> IO ()
writeBmstgStdoutBytes = writeBytesStdout
