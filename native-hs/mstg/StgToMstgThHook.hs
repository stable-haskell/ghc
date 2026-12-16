-- SPDX-License-Identifier: Apache-2.0
{-# LANGUAGE GHC2021 #-}
-- | @StgToMstg@ Template Haskell splice-expansion hook.
--
-- This module is the single integration point between @PureTH@ (the
-- hermetic, @IO@-free Template Haskell subset in @native-hs\/mstg@)
-- and the @.hs -> StgToMstg@ compilation pipeline (this directory).
--
-- For one Haskell source text the hook:
--
-- 1. detects whether the module needs splice expansion at all by
--    scanning @{-# LANGUAGE ... #-}@ pragmas for @TemplateHaskell@ or
--    @QuasiQuotes@ ('thNeededForSource');
-- 2. builds the explicit reification environment from
--    @-- \@pureth-decs <decs>@ lines ('parseDecs' \/ 'envFromDecs');
-- 3. expands every @-- \@pureth-splice <unit>@ line by running the
--    fail-closed impurity gate ('checkSpliceUnit'), evaluating pure
--    integer splices in-process through 'evalSplice' (BCOv2 reference
--    interpreter, fixed 64-bit semantics, deterministic fuel), and
--    caching results keyed by the epoch-scoped
--    @(splice_H_sem, env_H_sem)@ ('epochSpliceKey' under 'tpEpoch');
-- 4. runs macro directives (@-- \@pureth-derive makeLenses:Foo@,
--    @deriveJSON:Foo@) and reification probes (@-- \@pureth-reify Foo@)
--    purely through 'PureThDerive' \/ 'reify';
-- 5. lowers every evaluated splice to its own 'MstgModule' via
--    'buildSpliceModule', restamped to the fixture module and the
--    policy target, and lint-checks it ('lintModule', fail closed).
--
-- Hermeticity: the hook never spawns a subprocess. There are no
-- @iserv@ \/ @ghc-iserv@ round-trips and no target-VM invocations;
-- under a poisoned @PATH@ every expansion still succeeds because
-- evaluation stays inside 'BcoV2Interp'. The impurity gate fails
-- closed on @runIO@ (and every other effect) unless 'tpAllowRunIO'
-- explicitly waives @CatRunIO@; even then nothing executes @IO@:
-- a waived @runIO@ payload still fails closed at lowering with
-- 'UnsupportedExp', because the hermetic integer evaluator cannot run
-- effects. Permission changes the failure kind (gate refusal becomes
-- lowering refusal), never into execution.
--
-- Build-context constraint: this module must stay free of the GHC API
-- (@GHC.*@). It lives in @native-hs\/mstg@ but compiles inside
-- the @pure-th@ @--make@ closure (@-i@ over @pure-th@, @bcov2@,
-- @mstg-ir@, @jstg@, @jstg@, @jstg@), exactly like the
-- @PureThPipelineCheck@ binary that drives it.
module StgToMstgThHook
  ( ThPolicy (..)
  , defaultThPolicy
  , permissiveRunIOPolicy
  , ThHookState (..)
  , emptyThHookState
  , ThHookError (..)
  , renderThHookError
  , EvaluatedSplice (..)
  , cacheLookupValid
  , evictHookKeys
  , ThHookModule (..)
  , runThHookOnSource
  , runThHookOnSourceWithEnv
  , runThHookOnSources
  , mergeReifyEnv
  , parseDirectiveName
  , sourcePackageName
  , isSourcePackageId
  , resolveUnitId
  , thNeededForSource
  , hasTemplateHaskell
  , hasTemplateHaskellQuotes
  , hasQuasiQuotes
  , moduleNameFromSource
  , thHookStatsLine
  ) where

import Data.Char (isDigit, isSpace)
import Data.List (find, intercalate)
import Data.Maybe (mapMaybe)
import MstgAst (MstgModule (..))
import MstgLint (LintError, lintModule)
import PureThAst
  ( Dec
  , Exp
  , Name (..)
  , mkNameQ
  , renderDec
  )
import PureThBcoV2Eval
  ( EvalConfig (..)
  , SpliceError (..)
  , SpliceResult (..)
  , buildSpliceModule
  , defaultEvalConfig
  , evalSplice
  , expandUnit
  , spliceCheckBounds
  , spliceCheckGate
  )
import PureThCasCache
  ( CasEntry (..)
  , CasKey
  , Epoch
  , SpliceCache
  , blankPart
  , cacheInsertEpochChecked
  , cacheLookup
  , cacheLookupEpochTarget
  , cachePruneToKeys
  , emptyCache
  , epochSpliceKey
  , validCasKey
  )
import PureThCrossTarget (spliceDecl, standardEpoch)
import PureThDerive (deriveJSON, makeLenses)
import PureThImpurityGate
  ( GateResult (..)
  , ImpurityCategory (..)
  , ImpurityDiagnosis (..)
  , checkDecs
  , checkSpliceUnit
  , diagCategory
  , renderDiagnosis
  )
import PureThParser (ParseError (..), SpliceUnit (..), parseDecs, parseSpliceUnit)
import PureThReify
  ( ClassEntry (..)
  , ReifyEnv (..)
  , TyConEntry (..)
  , emptyReifyEnv
  , envFromDecs
  , reify
  )

-- ---------------------------------------------------------------------------
-- Policy and state
-- ---------------------------------------------------------------------------

-- | Hook policy: whether @CatRunIO@ gate refusals are waived, which
-- target triple splice modules are stamped with, and how much
-- deterministic BCOv2 fuel each splice evaluation may consume.
data ThPolicy = ThPolicy
  { tpAllowRunIO :: Bool
  , tpTarget :: String
  , tpFuel :: Int
  , tpEpoch :: Epoch
  } deriving (Eq, Show)

-- | Default policy: fail closed on @runIO@, JVM target, generous fuel
-- (mirrors 'defaultEvalConfig').
defaultThPolicy :: ThPolicy
defaultThPolicy = ThPolicy
  { tpAllowRunIO = False
  , tpTarget = "jvm-unknown-java25-ghc"
  , tpFuel = 100000
  , tpEpoch = standardEpoch
  }

-- | Explicitly @runIO@-permissive policy. The static gate waives
-- @CatRunIO@ only; evaluation stays hermetic (see module header).
permissiveRunIOPolicy :: ThPolicy
permissiveRunIOPolicy = defaultThPolicy { tpAllowRunIO = True }

-- | Threaded hook state: the content-addressed splice cache plus
-- counters proving reuse (hits) versus re-evaluation (evals).
data ThHookState = ThHookState
  { thsCache :: SpliceCache
  , thsEvals :: Int
  , thsHits :: Int
  , thsWaivedRunIO :: Int
  , thsModules :: Int
  } deriving (Eq, Show)

-- | Empty hook state: cold cache, zero counters.
emptyThHookState :: ThHookState
emptyThHookState = ThHookState
  { thsCache = emptyCache
  , thsEvals = 0
  , thsHits = 0
  , thsWaivedRunIO = 0
  , thsModules = 0
  }

-- | One-line @evals\/hits\/waived\/modules@ summary for check output.
thHookStatsLine :: ThHookState -> String
thHookStatsLine st =
  "evals=" ++ show (thsEvals st)
    ++ " hits=" ++ show (thsHits st)
    ++ " waivedRunIO=" ++ show (thsWaivedRunIO st)
    ++ " modules=" ++ show (thsModules st)

-- ---------------------------------------------------------------------------
-- Errors and results
-- ---------------------------------------------------------------------------

-- | Hook failures (closed, deterministic, positioned where possible).
data ThHookError
  = ThParse String
  | ThGate [ImpurityDiagnosis]
  | ThEval SpliceError
  | ThDerive String
  | ThReify String
  | ThLint [LintError]
  deriving (Eq, Show)

-- | Render a hook error for check diagnostics.
renderThHookError :: ThHookError -> String
renderThHookError e = case e of
  ThParse msg -> "parse error: " ++ msg
  ThGate ds -> "impurity gate refused: " ++ show (length ds) ++ " diagnostic(s): "
    ++ unwords (map renderDiagnosis ds)
  ThEval err -> "splice evaluation failed: " ++ show err
  ThDerive msg -> "macro derivation failed: " ++ msg
  ThReify msg -> "reification failed: " ++ msg
  ThLint errs -> "MSTG lint failed: " ++ show (length errs) ++ " error(s): "
    ++ unwords (map show errs)

-- | One evaluated top-level splice occurrence.
data EvaluatedSplice = EvaluatedSplice
  { esLine :: Int
  , esValue :: Integer
  , esKey :: CasKey
  , esCacheHit :: Bool
  , esModule :: MstgModule
  } deriving (Eq, Show)

-- | Everything the hook derived from one Haskell source text.
data ThHookModule = ThHookModule
  { thmName :: String
  , thmNeededHook :: Bool
  , thmSplices :: [EvaluatedSplice]
  , thmDecls :: [Dec]
  , thmExpanded :: [(Int, String)]
  , thmMstg :: [MstgModule]
  -- | Reify environment after this module (staged persistence:
  -- declarations from earlier splices/derives and earlier modules
  -- in a 'runThHookOnSources' chain remain reifiable later).
  , thmEnv :: ReifyEnv
  } deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Source detection
-- ---------------------------------------------------------------------------

-- | All @LANGUAGE@ extensions enabled by @{-# LANGUAGE ... #-}@ pragmas.
languageExtensions :: String -> [String]
languageExtensions src = concatMap pragmaExts (pragmaBodies src)
  where
    pragmaBodies s = case dropUntilPragma s of
      Nothing -> []
      Just rest -> case breakOnEnd rest of
        Nothing -> []
        Just (body, after) -> body : pragmaBodies after
    dropUntilPragma s = case stripPrefix "{-#" s of
      Just rest -> Just rest
      Nothing -> case s of
        [] -> Nothing
        (_ : more) -> dropUntilPragma more
    breakOnEnd s = case stripPrefix "#-}" s of
      Just after -> Just ([], after)
      Nothing -> case s of
        [] -> Nothing
        (c : more) -> case breakOnEnd more of
          Nothing -> Nothing
          Just (body, after) -> Just (c : body, after)
    pragmaExts body = case words (map commaToSpace body) of
      ("LANGUAGE" : exts) -> exts
      _ -> []
    commaToSpace ',' = ' '
    commaToSpace c = c
    stripPrefix [] ys = Just ys
    stripPrefix _ [] = Nothing
    stripPrefix (x : xs) (y : ys)
      | x == y = stripPrefix xs ys
      | otherwise = Nothing

-- | True when the source enables @TemplateHaskell@.
hasTemplateHaskell :: String -> Bool
hasTemplateHaskell src = "TemplateHaskell" `elem` languageExtensions src

-- | True when the source enables @QuasiQuotes@.
hasQuasiQuotes :: String -> Bool
hasQuasiQuotes src = "QuasiQuotes" `elem` languageExtensions src

-- | True when the source enables @TemplateHaskellQuotes@: quoted
-- (@[|..|@/@[||..||@) code without splice authority (SI34 shape).
-- Such modules still route through the hook: their quotes persist
-- across stages/modules and must be detected/reified, even though
-- 'hasTemplateHaskell' stays False.
hasTemplateHaskellQuotes :: String -> Bool
hasTemplateHaskellQuotes src = "TemplateHaskellQuotes" `elem` languageExtensions src

-- | True when the module needs splice expansion: any TH-family
-- pragma present (@TemplateHaskell@, @TemplateHaskellQuotes@,
-- or @QuasiQuotes@).
thNeededForSource :: String -> Bool
thNeededForSource src =
  hasTemplateHaskell src || hasTemplateHaskellQuotes src || hasQuasiQuotes src

-- ---------------------------------------------------------------------------
-- Unit-id resolution (T10279 shape)
-- ---------------------------------------------------------------------------

-- | Split a unit-id into @-@-separated segments.
unitSegments :: String -> [String]
unitSegments s = case break (== '-') s of
  (seg, []) -> [seg]
  (seg, _ : rest) -> seg : unitSegments rest

-- | True when a segment looks like a dotted numeric version
-- (starts with a digit, then only digits and dots).
isVersionSegment :: String -> Bool
isVersionSegment [] = False
isVersionSegment (c : cs) = isDigit c && all (\x -> isDigit x || x == '.') cs

-- | The source package name of a unit-id: segments before the first
-- version segment, rejoined. Bare names pass through unchanged
-- (@rts-1.0.3@ -> @rts@, @ghc-internal-9.1300.0@ -> @ghc-internal@,
-- @rts-1.0.3-threaded-debug@ -> @rts@, @rts@ -> @rts@).
sourcePackageName :: String -> String
sourcePackageName uid = intercalate "-" (takeWhile (not . isVersionSegment) (unitSegments uid))

-- | True when the id has a version segment after a non-empty name
-- (i.e. it looks like a source package name-version, not a unit-id).
isSourcePackageId :: String -> Bool
isSourcePackageId uid =
  case span (not . isVersionSegment) (unitSegments uid) of
    (nameSegs, _ver : _) -> not (null nameSegs)
    _ -> False

-- | Resolve a wanted unit-id against candidate real unit-ids:
-- exact match wins; otherwise the candidate equal to the bare
-- source package name; otherwise the first candidate (list order)
-- with the same source package name. Nothing (fail closed) on a
-- blank wanted id, no candidates, or no package-name match.
resolveUnitId :: String -> [String] -> Maybe String
resolveUnitId wanted candidates
  | null wanted || null candidates = Nothing
  | wanted `elem` candidates = Just wanted
  | otherwise =
      let bare = sourcePackageName wanted
          samePkg = [c | c <- candidates, sourcePackageName c == bare, not (null bare)]
      in case find (== bare) samePkg of
           Just c -> Just c
           Nothing -> case samePkg of
             (c : _) -> Just c
             [] -> Nothing

-- | Name variants for directive lookup, in order: the name as
-- written, its unit-normalized form (first module segment treated
-- as a source-package id, e.g. @rts-1.0.3.T@ -> @rts.T@), then the
-- bare occurrence name. Lookup fails closed when none match.
nameVariants :: Name -> [Name]
nameVariants n = dedup [n, normalized, mkNameQ Nothing (nameBase n)]
  where
    normalized = case nameModule n of
      Nothing -> n
      Just m -> mkNameQ (Just (normalizeUnitSegment m)) (nameBase n)
    normalizeUnitSegment m = case break (== '.') m of
      (first, rest) | isSourcePackageId first -> sourcePackageName first ++ rest
      _ -> m
    dedup [] = []
    dedup (x : xs) = x : dedup (filter (/= x) xs)

-- | Reify with unit/qualifier fallback ('nameVariants'); the
-- original (as-written name) error is reported when every
-- variant fails, so refusal stays fail-closed and attributable.
reifyWithFallback :: ReifyEnv -> Name -> Either String String
reifyWithFallback env n = attempt (nameVariants n)
  where
    attempt [] = Left ("UnknownName " ++ show n)
    attempt (v : vs) = case reify env v of
      Right info -> Right (show info)
      Left err -> case vs of
        [] -> Left (show err)
        _ -> attempt vs

-- | Merge a newer reify environment over an older one (staged
-- persistence): new registrations shadow old ones, instances on a
-- shared tycon/class concatenate (new first), and old-only entries
-- survive. Deterministic; later splices/modules see earlier
-- declarations (OneShotTH/SI34 stage persistence).
mergeReifyEnv :: ReifyEnv -> ReifyEnv -> ReifyEnv
mergeReifyEnv new old = ReifyEnv
  { envTyCons = mergeTy (envTyCons new) (envTyCons old)
  , envClasses = mergeCls (envClasses new) (envClasses old)
  , envVars = envVars new ++ envVars old
  , envDataCons = envDataCons new ++ envDataCons old
  }
  where
    mergeTy [] oldEntries = oldEntries
    mergeTy ((nm, e) : rest) oldEntries =
      case lookup nm oldEntries of
        Just oe -> (nm, e { tyConInstances = tyConInstances e ++ tyConInstances oe })
          : mergeTy rest (filter ((/= nm) . fst) oldEntries)
        Nothing -> (nm, e) : mergeTy rest oldEntries
    mergeCls [] oldEntries = oldEntries
    mergeCls ((nm, c) : rest) oldEntries =
      case lookup nm oldEntries of
        Just oc -> (nm, c { classInstances = classInstances c ++ classInstances oc })
          : mergeCls rest (filter ((/= nm) . fst) oldEntries)
        Nothing -> (nm, c) : mergeCls rest oldEntries

-- | The module name from a @module Name where@ header, or a fallback
-- (usually the file basename) when the source has no header.
moduleNameFromSource :: String -> String -> String
moduleNameFromSource src fallback =
  case mapMaybe moduleHeader (lines src) of
    (name : _) -> name
    [] -> fallback
  where
    moduleHeader line = case words line of
      ("module" : name : _) -> Just (takeWhile (/= '(') name)
      _ -> Nothing

-- ---------------------------------------------------------------------------
-- Directives
-- ---------------------------------------------------------------------------

-- | One machine-readable hook directive with its source line number
-- (the occurrence position reported by gate diagnostics).
data Directive
  = DDecs Int String
  | DSplice Int String
  | DDerive Int String
  | DReify Int String
  deriving (Eq, Show)

-- | Extract hook directives from Haskell comment lines:
-- @-- \@pureth-decs \<decs\>@, @-- \@pureth-splice \<unit\>@,
-- @-- \@pureth-derive makeLenses:Foo | deriveJSON:Foo@,
-- @-- \@pureth-reify Foo@.
extractDirectives :: String -> [Directive]
extractDirectives src = mapMaybe parseLine (zip [1 ..] (lines src))
  where
    parseLine (n, line) = case commentBody line of
      Just body -> case words body of
        ("@pureth-decs" : rest) -> Just (DDecs n (unwords rest))
        ("@pureth-splice" : rest) -> Just (DSplice n (unwords rest))
        ("@pureth-derive" : rest) -> Just (DDerive n (unwords rest))
        ("@pureth-reify" : rest) -> Just (DReify n (unwords rest))
        _ -> Nothing
      Nothing -> Nothing
    commentBody line =
      let stripped = dropWhile isSpace line
      in case stripped of
        ('-' : '-' : rest) -> Just (dropWhile isSpace rest)
        _ -> Nothing

-- | Parse a possibly module-qualified name in a directive payload.
parseDirectiveName :: String -> Name
parseDirectiveName raw =
  let s = trim raw
  in case break (== '.') (reverse s) of
    (rb, []) -> mkNameQ Nothing (reverse rb)
    (rb, _ : rm) -> mkNameQ (Just (reverse rm)) (reverse rb)
  where
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

-- ---------------------------------------------------------------------------
-- Policy-aware gating
-- ---------------------------------------------------------------------------

-- | Run the static impurity gate under the policy: @CatRunIO@
-- diagnoses are waived (and counted) only when 'tpAllowRunIO' holds.
-- Every other category always fails closed.
gateUnit :: ThPolicy -> (Int, Int) -> SpliceUnit -> (Either [ImpurityDiagnosis] (), Int)
gateUnit pol ctx unit = case checkSpliceUnit ctx unit of
  GateClean -> (Right (), 0)
  GateRefused ds
    | tpAllowRunIO pol ->
        let waived = filter ((== CatRunIO) . diagCategory) ds
            rest = filter ((/= CatRunIO) . diagCategory) ds
        in (if null rest then Right () else Left rest, length waived)
    | otherwise -> (Left ds, 0)

-- | Gate derived\/quoted declarations under the same policy.
gateDecs :: ThPolicy -> (Int, Int) -> [Dec] -> (Either [ImpurityDiagnosis] (), Int)
gateDecs pol ctx ds = case checkDecs ctx ds of
  GateClean -> (Right (), 0)
  GateRefused diags
    | tpAllowRunIO pol ->
        let waived = filter ((== CatRunIO) . diagCategory) diags
            rest = filter ((/= CatRunIO) . diagCategory) diags
        in (if null rest then Right () else Left rest, length waived)
    | otherwise -> (Left diags, 0)

-- | Evaluation configuration for one occurrence site.
evalConfigFor :: ThPolicy -> (Int, Int) -> EvalConfig
evalConfigFor pol occ =
  defaultEvalConfig { ecFuel = tpFuel pol, ecTarget = tpTarget pol, ecOccurrence = occ }

-- | In @runIO@-permissive mode the static gate is waived but the
-- hermetic evaluator still refuses effects: map a waiver-only
-- 'GateRefusals' from the inner evaluator to a closed 'UnsupportedExp'
-- so permission observably changes the failure kind (gate refusal
-- becomes lowering refusal) without ever executing @IO@.
mapPermittedErr :: ThPolicy -> Exp -> SpliceError -> ThHookError
mapPermittedErr pol _ err = case (tpAllowRunIO pol, err) of
  (True, GateRefusals ds)
    | not (null ds) && all ((== CatRunIO) . diagCategory) ds ->
        ThEval (UnsupportedExp "runIO payload waived through the gate but cannot evaluate hermetically")
  _ -> ThEval err

-- ---------------------------------------------------------------------------
-- Expansion
-- ---------------------------------------------------------------------------

-- | Expand one Haskell source text through the @PureTH@ hook.
-- Threading: the input state supplies the CAS cache; the output state
-- accounts every evaluation, hit, waiver, and emitted module.
runThHookOnSource
  :: ThPolicy
  -> ThHookState
  -> String
  -> String
  -> (Either ThHookError ThHookModule, ThHookState)
runThHookOnSource pol st modName src =
  runThHookOnSourceWithEnv pol emptyReifyEnv st modName src

-- | 'runThHookOnSource' over a supplied base environment: this
-- module's @\@pureth-decs@ merge over the base, and declarations
-- produced by earlier splices/derives in this module join the
-- environment for later directives. The resulting environment is
-- in 'thmEnv' for the next module in a chain.
runThHookOnSourceWithEnv
  :: ThPolicy
  -> ReifyEnv
  -> ThHookState
  -> String
  -> String
  -> (Either ThHookError ThHookModule, ThHookState)
runThHookOnSourceWithEnv pol baseEnv st modName src =
  let dirs = extractDirectives src
  in case buildEnv dirs of
    Left err -> (Left err, st)
    Right env -> go dirs env st [] id [] []
  where
    buildEnv dirs = case mapMaybe decsPayload dirs of
      [] -> Right baseEnv
      -- Decs lines are @;@-joined: the surface parser separates
      -- declarations with semicolons, not newlines.
      payloads -> case parseDecs (intercalate "; " payloads) of
        Left pe -> Left (ThParse (parsePos pe ++ ": " ++ peMsg pe))
        Right ds -> Right (mergeReifyEnv (envFromDecs ds) baseEnv)
    decsPayload (DDecs _ p) = Just p
    decsPayload _ = Nothing
    parsePos pe = show (peLine pe) ++ ":" ++ show (peCol pe)
    cfgAt line = evalConfigFor pol (line, 1)
    -- Note [B3 StgToMstgThHook Perf]
    -- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    -- Batch 133 keeps hook folding linear: expanded declarations
    -- accumulate as a difference list (@[Dec] -> [Dec]@, O(1) snoc
    -- per directive, applied once at 'thmDecls') instead of
    -- @(decls ++ decs)@ re-copying the whole declaration prefix per
    -- directive (O(D^2) over a D-directive module). Splice,
    -- expansion-text, and MSTG stacks already cons with one final
    -- 'reverse'. Directive order and outputs are unchanged.
    --
    -- No new flags, no benchmark-specific behavior: expanded modules
    -- and MSTG outputs are byte-identical to the pre-B3
    -- implementation.
    go [] envFinal stAcc splices decls expanded mstgs =
      let stOut = stAcc { thsModules = thsModules stAcc + 1 }
          modOut = ThHookModule
            { thmName = modName
            , thmNeededHook = thNeededForSource src
            , thmSplices = reverse splices
            , thmDecls = decls []
            , thmExpanded = reverse expanded
            , thmMstg = reverse mstgs
            , thmEnv = envFinal
            }
      in (Right modOut, stOut)
    go (d : ds) env stAcc splices decls expanded mstgs = case d of
      DDecs _ _ -> go ds env stAcc splices decls expanded mstgs
      DReify line payload ->
        case reifyWithFallback env (parseDirectiveName payload) of
          Left err -> (Left (ThReify err), stAcc)
          Right info ->
            go ds env stAcc splices decls ((line, info) : expanded) mstgs
      DDerive line payload ->
        case deriveMacro env payload of
          Left err -> (Left (ThDerive err), stAcc)
          Right decs -> case gateDecs pol (line, 1) decs of
            (Left diags, _) -> (Left (ThGate diags), stAcc)
            (Right (), waived) ->
              let stNext = stAcc { thsWaivedRunIO = thsWaivedRunIO stAcc + waived }
                  text = unlines (map renderDec decs)
                  env' = mergeReifyEnv (envFromDecs decs) env
              in go ds env' stNext splices (decls . (decs ++)) ((line, text) : expanded) mstgs
      DSplice line payload ->
        case parseSpliceUnit payload of
          Left pe -> (Left (ThParse (show line ++ ":" ++ show (peCol pe) ++ ": " ++ peMsg pe)), stAcc)
          Right unit -> case gateUnit pol (line, 1) unit of
            (Left diags, _) -> (Left (ThGate diags), stAcc)
            (Right (), waived) ->
              let stGated = stAcc { thsWaivedRunIO = thsWaivedRunIO stAcc + waived }
              in expandSplicedUnit ds env stGated splices decls expanded mstgs line unit

    expandSplicedUnit ds env stAcc splices decls expanded mstgs line unit =
      case unit of
        UnitSplice _ e -> case cachedEval (tpEpoch pol) (cfgAt line) env stAcc e of
          (Left err, stNext) -> (Left (mapPermittedErr pol e err), stNext)
          (Right (value, key, hit), stNext) ->
            case spliceModule modName (tpTarget pol) line (cfgAt line) e of
              Left err -> (Left err, stNext)
              Right m ->
                let dec = spliceDeclFor line value
                    ev = EvaluatedSplice line value key hit m
                    env' = mergeReifyEnv (envFromDecs [dec]) env
                in go ds env' stNext (ev : splices) (decls . (dec :))
                     ((line, show value) : expanded) (m : mstgs)
        UnitQuoteDec decs -> case gateDecs pol (line, 1) decs of
          (Left diags, _) -> (Left (ThGate diags), stAcc)
          (Right (), waived) ->
            let stNext = stAcc { thsWaivedRunIO = thsWaivedRunIO stAcc + waived }
                text = unlines (map renderDec decs)
                env' = mergeReifyEnv (envFromDecs decs) env
            in go ds env' stNext splices (decls . (decs ++)) ((line, text) : expanded) mstgs
        _ -> case expandUnit (cfgAt line) unit of
          Left err -> (Left (ThEval (UnsupportedExp err)), stAcc)
          Right text -> go ds env stAcc splices decls ((line, text) : expanded) mstgs

-- | Validated cache lookup: a stored entry is reusable only when it
-- was evaluated for the caller's target triple. An entry cached under
-- another target is a stale TH stub and deterministically misses, so
-- the caller re-evaluates hermetically under the current target
-- instead of silently reusing a foreign-target value.
cacheLookupValid :: EvalConfig -> CasKey -> SpliceCache -> Maybe CasEntry
cacheLookupValid cfg key cache
  | blankPart (ecTarget cfg) = Nothing
  | not (validCasKey key) = Nothing
  | otherwise = case cacheLookup key cache of
      Just entry
        | ceTarget entry == ecTarget cfg && not (blankPart (ceTarget entry)) -> Just entry
        | otherwise -> Nothing
      Nothing -> Nothing

-- | Evaluate one splice expression through the @(splice_H_sem,
-- env_H_sem)@ cache: hits reuse the stored value with zero
-- re-evaluation, misses run BCOv2 in-process and populate the cache.
-- The lookup is target-validated ('cacheLookupValid'): a stale
-- cross-target stub misses and is refreshed by re-evaluation.
cachedEval
  :: Epoch
  -> EvalConfig
  -> ReifyEnv
  -> ThHookState
  -> Exp
  -> (Either SpliceError (Integer, CasKey, Bool), ThHookState)
cachedEval epoch cfg env st e =
  -- Bounds (fuel, blank target, depth) and the impurity gate run
  -- BEFORE any cache probe, mirroring 'evalEpochCached': a
  -- hand-poisoned entry can never launder an over-deep, negative-
  -- fuel, blank-target, or impure splice, and refusals leave the
  -- cache and counters unchanged. The probe and insert are
  -- epoch-scoped (INV-COMP-008): a retired-epoch entry misses and
  -- re-evaluates under the live epoch key.
  case spliceCheckBounds cfg e of
    Left err -> (Left err, st)
    Right () -> case spliceCheckGate cfg e of
      Left err -> (Left err, st)
      Right () -> probe
  where
    key = epochSpliceKey epoch e env
    probe = case cacheLookupEpochTarget epoch (ecTarget cfg) e env (thsCache st) of
      Just entry -> case cacheLookupValid cfg key (thsCache st) of
        Just _ -> (Right (ceValue entry, key, True), st { thsHits = thsHits st + 1 })
        Nothing -> miss
      Nothing -> miss
    miss = case evalSplice cfg e of
      Left err -> (Left err, st)
      Right r ->
        let entry = CasEntry (srValue r) (ecTarget cfg)
        in case cacheInsertEpochChecked epoch e env entry (thsCache st) of
             Left cerr -> (Left (InterpFailed ("cache insert refused: " ++ show cerr)), st)
             Right cache' ->
               (Right (srValue r, key, False),
                st { thsCache = cache', thsEvals = thsEvals st + 1 })

-- | Evict hook-cache entries outside the live key set (for example
-- every retired-epoch key after a 'tpEpoch' rotation): the counters
-- and hit history are preserved, only unreachable entries leave.
-- Deterministic and order-free via 'cachePruneToKeys', so a repeated
-- prune with the same live set is a no-op. See Note
-- [INV-COMP-008 epoch keying] in 'PureThCasCache'.
evictHookKeys :: [CasKey] -> ThHookState -> ThHookState
evictHookKeys liveKeys st =
  st { thsCache = cachePruneToKeys liveKeys (thsCache st) }

-- | Lower one evaluated splice to its lint-clean 'MstgModule',
-- restamped to the fixture module and the policy target.
spliceModule :: String -> String -> Int -> EvalConfig -> Exp -> Either ThHookError MstgModule
spliceModule modName target line cfg e = case buildSpliceModule cfg e of
  Left err -> Left (ThEval err)
  Right m ->
    let stamped = m
          { mstgUnit = modName
          , mstgName = modName ++ ".SpliceL" ++ show line
          , mstgTarget = target
          }
    in case lintModule stamped of
      Right () -> Right stamped
      Left errs -> Left (ThLint errs)

-- | Splice a computed integer back as a top-level surface declaration
-- ('PureThCrossTarget.spliceDecl' shapes the declaration).
spliceDeclFor :: Int -> Integer -> Dec
spliceDeclFor line value = spliceDecl ("spliceL" ++ show line) value

-- | Run one macro directive (@makeLenses:Foo@, @deriveJSON:Foo@).
-- The target name resolves through 'nameVariants' (unit-normalized,
-- then bare) exactly like reify; unknown names fail closed.
deriveMacro :: ReifyEnv -> String -> Either String [Dec]
deriveMacro env payload = case break (== ':') payload of
  ("makeLenses", ':' : name) -> firstOk (map (\v -> makeLenses env 1 v) (nameVariants (parseDirectiveName name)))
  ("deriveJSON", ':' : name) -> firstOk (map (\v -> deriveJSON env v) (nameVariants (parseDirectiveName name)))
  _ -> Left ("unknown derive directive: " ++ payload
    ++ " (want makeLenses:<Name> or deriveJSON:<Name>)")
  where
    firstOk [] = Left "unknown name"
    firstOk (Right decs : _) = Right decs
    firstOk (Left err : rest) = case rest of
      [] -> Left (show err)
      _ -> firstOk rest

-- | Expand several module sources in order, threading one shared CAS
-- cache and one staged reify environment across all of them
-- ('thmEnv' of each module seeds the next). Short-circuits on the
-- first failure.
runThHookOnSources
  :: ThPolicy
  -> ThHookState
  -> [(String, String)]
  -> (Either ThHookError [ThHookModule], ThHookState)
runThHookOnSources pol st mods = goSources emptyReifyEnv st mods
  where
    goSources _ stAcc [] = (Right [], stAcc)
    goSources env stAcc ((modName, src) : rest) =
      case runThHookOnSourceWithEnv pol env stAcc modName src of
        (Left err, stNext) -> (Left err, stNext)
        (Right m, stNext) -> case goSources (thmEnv m) stNext rest of
          (Left err, stFinal) -> (Left err, stFinal)
          (Right ms, stFinal) -> (Right (m : ms), stFinal)
