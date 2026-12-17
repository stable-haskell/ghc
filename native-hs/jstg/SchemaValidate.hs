-- SPDX-License-Identifier: Apache-2.0
-- | Closed structural checker for schemas/jstg-v2.schema.json, SHA256
-- 840136148b7124c029c24a406103bbae27c04aa0a3d91cf5877179ddf357c2fd.
-- The caller binds those exact schema bytes before passing the parsed schema
-- first, then the document. This module does not hash bytes, check canonical
-- JSON, validate the profile/header contract, or implement semantic V3--V9.
-- Unsupported schema constructs and resource limits refuse with Uncovered.
--
-- Note [W160 real-STG shape audit]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The closed evaluator admits every real GHC 9.14 STG shape the w160
-- audit verified -- recursive let-no-escape join points with jumped-to
-- and single-entry closures, unarised multi-rep binders with multi
-- alt-types and unboxed constructor table entries, tagToEnum# carrying
-- result_tycon, dataToTag# without it -- through its GENERIC constructs
-- only: the letExpr e enum covers both let tags, the closure update
-- enum covers all four updates, opExpr carries the optional
-- result_tycon on any op, and the certified oneOf dispatch (see
-- certify) spans every pinned group. No shape-specific case exists, so
-- unknown op shapes keep failing here (Fail) while the tagToEnum#
-- coupling stays a V6.6 and reader concern. Refusal strings are
-- unchanged. See Note [W160 join-point scoping] in ScopeValidate.
module SchemaValidate
  ( validateSchema
  , validateSchemaWithStats
  , validateBootSchema
  , validateBootSchemaWithStats
  , SchemaStats (..)
  , SchemaPhase (..)
  , strictLeft
  ) where

import Data.Char (ord)
import Data.List (isPrefixOf, nub, sortOn)
import Data.Ratio ((%), denominator)
import Jstg.Json (JVal (..))
import Text.Read (readMaybe)
import Validate (Verdict (..), hasDuplicateKeys)

data Mode = Every | ExactlyOne
data Task = Eval Int JVal JVal | Push Bool | Collect Int Mode | Negate
          | Branch Int (Maybe JVal) (Maybe JVal) JVal

-- | Furthest validation phase entered. Preparation/document-bound refusals
-- have zero evaluator counters; this does not count either preflight walk.
data SchemaPhase = SchemaPreparation | DocumentBounds | SchemaEvaluation
  deriving (Eq, Show)

-- | Optional work counters, not a second verdict or a timing model. Scheduled
-- work counts ONLY newly constructed task prefixes (including Push/Collect),
-- never the length of the pending worklist. False-basic work is immediate
-- scheduling, not an attribution of all descendant work or a root-cause claim.
-- Fuel consumed counts the original decrements; dispatched tasks additionally
-- include a task that terminates with an error before its decrement.
data SchemaStats = SchemaStats
  { ssPhase :: !SchemaPhase
  , ssFuelConsumed :: !Int
  , ssFuelExhausted :: !Bool
  , ssTasksDispatched :: !Int
  , ssTasksScheduled :: !Int
  , ssEvalTasks :: !Int
  , ssPushTasks :: !Int
  , ssCollectEveryTasks :: !Int
  , ssCollectOneTasks :: !Int
  , ssNegateTasks :: !Int
  , ssBranchTasks :: !Int
  , ssRefEvalsScheduled :: !Int
  , ssAllOfGroups :: !Int
  , ssAllOfBranchesScheduled :: !Int
  , ssOneOfGroups :: !Int
  , ssOneOfBranchesScheduled :: !Int
  , ssFalseBasicEvents :: !Int
  , ssFalseBasicTasksScheduled :: !Int
  , ssFalseBasicRefEvalsScheduled :: !Int
  , ssMaxEvalDepth :: !Int
  -- Observed const-only Eval events after assertions, and immediate wrapper
  -- tasks ACTUALLY SCHEDULED. Fused events schedule no wrappers; these are not
  -- complete descendant/executed-work counts or saved-time measurements.
  , ssConstOnlyEvalEvents :: !Int
  , ssConstOnlyTrueEvents :: !Int
  , ssConstOnlyFalseEvents :: !Int
  , ssConstOnlyWrapperTasksScheduled :: !Int
  -- Actual terminal Eval events that wrote a result without scheduling either
  -- wrapper. This counts the chosen path, not saved time or complete work.
  , ssConstOnlyFusedEvents :: !Int
  -- Fresh body-schema Eval prefixes for the exact pinned let/tick fragments,
  -- not completed $ref targets/subtrees or elapsed-time measurements.
  , ssLetBodyTagMatchSchedules :: !Int
  , ssLetBodyTagMismatchSchedules :: !Int
  , ssLetBodyTagMissingSchedules :: !Int
  , ssLetBodyTagIllTypedSchedules :: !Int
  , ssTickBodyTagMatchSchedules :: !Int
  , ssTickBodyTagMismatchSchedules :: !Int
  , ssTickBodyTagMissingSchedules :: !Int
  , ssTickBodyTagIllTypedSchedules :: !Int
  -- Bounded exact-JVal-value observations for the pinned seven-ref expr
  -- fragment. These are NOT raw-occurrence identities or reusable proofs.
  -- Cost/depth ranges describe completed inclusive evaluations; overlapping
  -- frames are never added into a saved-work/time total.
  , ssExprObservedStarts :: !Int
  , ssExprObservedValues :: !Int
  , ssExprInProgressReentries :: !Int
  , ssExprPostCompletionReentries :: !Int
  , ssExprCompletedEvaluations :: !Int
  , ssExprCompletedValues :: !Int
  , ssExprCompletedTrue :: !Int
  , ssExprCompletedFalse :: !Int
  , ssExprIncompleteEvaluations :: !Int
  , ssExprCompletedTaskMin :: !Int
  , ssExprCompletedTaskMax :: !Int
  , ssExprCompletedRelativeDepthMin :: !Int
  , ssExprCompletedRelativeDepthMax :: !Int
  , ssExprValuesWithCostVariation :: !Int
  , ssExprValuesWithDepthVariation :: !Int
  , ssExprRepeatedBooleanDifferences :: !Int
  , ssExprObservationSaturated :: !Bool
  , ssExprObservationBoundaryMisses :: !Int
  -- Actual one-Eval reuse and completed-entry depth-guard fallbacks.
  , ssExprMemoHits :: !Int
  , ssExprMemoDepthFallbacks :: !Int
  -- Actual one-Eval certified discriminated oneOf dispatches.
  , ssDispatchHits :: !Int
  } deriving (Eq, Show)

-- The private trace has no Show instance and never leaves this module. One
-- immutable definition environment applies to the entire run. Equality here
-- is EXACT JVal structural equality (including object field/number-token
-- spelling), not occurrence identity, schema-independent equivalence, or
-- permission to reuse a Boolean at another depth/resource position.
data PairProof = PairProof !Bool !Int !Int !Int !Int
data PairEntry = PairEntry JVal !Int !(Maybe PairProof)
data PairFrame = PairFrame
  { pfEntry :: !Int, pfRestPending :: !Int, pfStartDispatch :: !Int
  , pfEntryDepth :: !Int, pfPeakDepth :: !Int }
data PairObserver = PairObserver
  { poEntries :: [(Int, PairEntry)], poEntryCount :: !Int
  , poFrames :: [PairFrame], poFrameCount :: !Int, poStopped :: !Bool }

-- The production memo is separate from the Count-only physical observer.
-- Its peak is LOGICAL: it includes depths represented by completed hits.
-- Nothing is shared between validation calls; the definition environment is
-- fixed by prepare for the entire call. No incomplete result is reusable.
data MemoResult = MemoResult !Bool !Int
data MemoEntry = MemoEntry JVal !Int !(Maybe MemoResult)
-- Entry key, rest-pending boundary, entry depth, LOGICAL absolute peak.
data MemoFrame = MemoFrame !Int !Int !Int !Int
-- Value table/count, open frames/count, stop-reuse flag, actual pending tasks.
data MemoState = MemoState [(Int, MemoEntry)] !Int [MemoFrame] !Int !Bool !Int

emptyMemo :: MemoState
emptyMemo = MemoState [] 0 [] 0 False 1

data Counters = Quiet | Count !SchemaStats !PairObserver

emptyStats :: SchemaStats
emptyStats = SchemaStats
  { ssPhase = SchemaPreparation
  , ssFuelConsumed = 0
  , ssFuelExhausted = False
  , ssTasksDispatched = 0
  , ssTasksScheduled = 0
  , ssEvalTasks = 0
  , ssPushTasks = 0
  , ssCollectEveryTasks = 0
  , ssCollectOneTasks = 0
  , ssNegateTasks = 0
  , ssBranchTasks = 0
  , ssRefEvalsScheduled = 0
  , ssAllOfGroups = 0
  , ssAllOfBranchesScheduled = 0
  , ssOneOfGroups = 0
  , ssOneOfBranchesScheduled = 0
  , ssFalseBasicEvents = 0
  , ssFalseBasicTasksScheduled = 0
  , ssFalseBasicRefEvalsScheduled = 0
  , ssMaxEvalDepth = 0
  , ssConstOnlyEvalEvents = 0
  , ssConstOnlyTrueEvents = 0
  , ssConstOnlyFalseEvents = 0
  , ssConstOnlyWrapperTasksScheduled = 0
  , ssConstOnlyFusedEvents = 0
  , ssLetBodyTagMatchSchedules = 0
  , ssLetBodyTagMismatchSchedules = 0
  , ssLetBodyTagMissingSchedules = 0
  , ssLetBodyTagIllTypedSchedules = 0
  , ssTickBodyTagMatchSchedules = 0
  , ssTickBodyTagMismatchSchedules = 0
  , ssTickBodyTagMissingSchedules = 0
  , ssTickBodyTagIllTypedSchedules = 0
  , ssExprObservedStarts = 0
  , ssExprObservedValues = 0
  , ssExprInProgressReentries = 0
  , ssExprPostCompletionReentries = 0
  , ssExprCompletedEvaluations = 0
  , ssExprCompletedValues = 0
  , ssExprCompletedTrue = 0
  , ssExprCompletedFalse = 0
  , ssExprIncompleteEvaluations = 0
  , ssExprCompletedTaskMin = 0
  , ssExprCompletedTaskMax = 0
  , ssExprCompletedRelativeDepthMin = 0
  , ssExprCompletedRelativeDepthMax = 0
  , ssExprValuesWithCostVariation = 0
  , ssExprValuesWithDepthVariation = 0
  , ssExprRepeatedBooleanDifferences = 0
  , ssExprObservationSaturated = False
  , ssExprObservationBoundaryMisses = 0
  , ssExprMemoHits = 0
  , ssExprMemoDepthFallbacks = 0
  , ssDispatchHits = 0
  }

emptyObserver :: PairObserver
emptyObserver = PairObserver [] 0 [] 0 False

-- | Ordinary production entry: no counters are updated or emitted. Both entry
-- points use the SAME evaluator, scheduling order and unchanged resource caps.
validateSchema :: JVal -> JVal -> Verdict
validateSchema schema doc = fst (validateWith Quiet bounded schema doc)

-- | Explicit diagnostic entry. Verdict equality with 'validateSchema' is an
-- obligation; no fuel, node, depth, schema or unsupported-feature limit changes.
validateSchemaWithStats :: JVal -> JVal -> (Verdict, SchemaStats)
validateSchemaWithStats schema doc =
  case validateWith (Count emptyStats emptyObserver) bounded schema doc of
    (verdict, Count stats _) -> (verdict, stats)
    (verdict, Quiet) -> (verdict, emptyStats) -- Quiet cannot arise from Count.

-- | Boot-schema production entry for 'FullValidation.validateBootPipelineStages'
-- ONLY: the SAME walker, evaluator, scheduling order, depth-4096, string/number
-- and fuel rules as 'validateSchema'; only the document node fuel differs
-- ('bootDocNodeBound'). No other caller may select this entry.
validateBootSchema :: JVal -> JVal -> Verdict
validateBootSchema schema doc = fst (validateWith Quiet boundedBoot schema doc)

-- | Explicit diagnostic entry for the boot-schema stage. Verdict equality with
-- 'validateBootSchema' is an obligation, exactly as for the ordinary pair.
validateBootSchemaWithStats :: JVal -> JVal -> (Verdict, SchemaStats)
validateBootSchemaWithStats schema doc =
  case validateWith (Count emptyStats emptyObserver) boundedBoot schema doc of
    (verdict, Count stats _) -> (verdict, stats)
    (verdict, Quiet) -> (verdict, emptyStats) -- Quiet cannot arise from Count.

-- | Ordinary production document domain: 200000 nodes. Unchanged.
docNodeBound :: Int
docNodeBound = 200000

-- | PRIVATE boot document domain bound: 2097152 nodes. The retained boot
-- corpus largest document carries 1184160 nodes, which exceeds the ordinary
-- domain but fits here. Not exported; reachable only through
-- 'validateBootSchema'/'validateBootSchemaWithStats'.
bootDocNodeBound :: Int
bootDocNodeBound = 2097152

validateWith :: Counters -> (JVal -> Either String ()) -> JVal -> JVal -> (Verdict, Counters)
validateWith counters boundDoc schema doc = case prepare schema of
  Left reason -> (Uncovered ("schema: " ++ reason), counters)
  Right defs ->
    let checked = phase DocumentBounds counters
    in case boundDoc doc of
      Left reason -> (Uncovered reason, checked)
      Right () ->
        let started = seed (phase SchemaEvaluation checked)
            cert = certify defs
            (result, observed) = run cert defs 2000000 [Eval 0 schema doc] [] emptyMemo started
            verdict = case result of
              Left reason -> Uncovered reason
              Right True -> Pass
              Right False -> Fail "schema: document violates the bound JSTG schema"
        in (verdict, observed)

phase :: SchemaPhase -> Counters -> Counters
phase _ Quiet = Quiet
phase value (Count stats observer) = Count (stats { ssPhase = value }) observer

seed :: Counters -> Counters
seed Quiet = Quiet
seed (Count stats observer) = Count (stats { ssTasksScheduled = 1 }) observer

-- Strict records keep enabled counters constant-space. Quiet does not inspect
-- task/group counts; diagnostics never walk the accumulated pending worklist.
countTask :: Task -> Counters -> Counters
countTask _ Quiet = Quiet
countTask task (Count original observer) =
  let (stats, traced) = observeTask task original observer
  in Count (category (stats { ssTasksDispatched = ssTasksDispatched stats + 1 })) traced
  where
    category value = case task of
      Eval depth schema doc -> countBodySchedule depth schema doc
        (value { ssEvalTasks = ssEvalTasks value + 1
               , ssMaxEvalDepth = max depth (ssMaxEvalDepth value) })
      Push _ -> value { ssPushTasks = ssPushTasks value + 1 }
      Collect _ Every -> value { ssCollectEveryTasks = ssCollectEveryTasks value + 1 }
      Collect _ ExactlyOne -> value { ssCollectOneTasks = ssCollectOneTasks value + 1 }
      Negate -> value { ssNegateTasks = ssNegateTasks value + 1 }
      Branch _ _ _ _ -> value { ssBranchTasks = ssBranchTasks value + 1 }


-- Diagnostic-only recognition of the COMPLETE two local schema fragments in
-- caller-bound 840136148b7124c029c24a406103bbae27c04aa0a3d91cf5877179ddf357c2fd.
-- No schema/doc paths, pending worklists or document subtrees are
-- walked. Matching inspects this bounded fixed schema fragment; the document
-- lookup is only its immediate body/e fields. Object-field order is irrelevant.
--
-- These fragments always use ordinary property expansion, whose assertions
-- are total after prepare. countTask runs only with positive fuel; depth must
-- also pass before a body prefix can be scheduled. Thus a present body counts
-- one fresh Eval of {$ref:expr}, even when the e discriminator is false. It
-- does NOT count execution of that target, descendants, saved work or time.
countBodySchedule :: Int -> JVal -> JVal -> SchemaStats -> SchemaStats
countBodySchedule depth (JObj fields) (JObj values) stats
  | depth <= 8192, Just _ <- lookup "body" values
  , Just branch <- bodyBranch fields = case (branch, lookup "e" values) of
      (True, Just (JStr tag)) | tag `elem` ["let", "let-no-escape"] ->
        stats { ssLetBodyTagMatchSchedules = ssLetBodyTagMatchSchedules stats + 1 }
      (True, Just (JStr _)) -> stats { ssLetBodyTagMismatchSchedules = ssLetBodyTagMismatchSchedules stats + 1 }
      (True, Nothing) -> stats { ssLetBodyTagMissingSchedules = ssLetBodyTagMissingSchedules stats + 1 }
      (True, Just _) -> stats { ssLetBodyTagIllTypedSchedules = ssLetBodyTagIllTypedSchedules stats + 1 }
      (False, Just (JStr "tick")) -> stats { ssTickBodyTagMatchSchedules = ssTickBodyTagMatchSchedules stats + 1 }
      (False, Just (JStr _)) -> stats { ssTickBodyTagMismatchSchedules = ssTickBodyTagMismatchSchedules stats + 1 }
      (False, Nothing) -> stats { ssTickBodyTagMissingSchedules = ssTickBodyTagMissingSchedules stats + 1 }
      (False, Just _) -> stats { ssTickBodyTagIllTypedSchedules = ssTickBodyTagIllTypedSchedules stats + 1 }
countBodySchedule _ _ _ stats = stats

bodyBranch :: [(String, JVal)] -> Maybe Bool
bodyBranch fields = case lookup "properties" fields of
  Just (JObj properties) | lookup "body" properties == Just (schemaRef "expr") ->
    if equal (JObj fields) letBodySchema then Just True
    else if equal (JObj fields) tickBodySchema then Just False else Nothing
  _ -> Nothing

schemaRef :: String -> JVal
schemaRef name = JObj [("$ref", JStr ("#/$defs/" ++ name))]

-- Exact diagnostic signatures, NOT alternate schemas used for validation.
-- Their only effect is selecting a counter bucket in Count mode. Tests take
-- the corresponding fragments independently from the caller's bound schema.
-- The let signature carries the pinned schema's 2.3-draft opt-fact
-- properties (tag_sig, one_shot, strictness, cpr) so the fragment stays
-- COMPLETE under the W17-1 schema; values are never read here.
letBodySchema :: JVal
letBodySchema = JObj
  [("type", JStr "object"), ("additionalProperties", JBool False)
  ,("required", JArr (map JStr ["binds", "body", "e", "rec"]))
  ,("properties", JObj
    [("e", JObj [("enum", JArr (map JStr ["let", "let-no-escape"]))])
    ,("rec", JObj [("type", JStr "boolean")])
    ,("binds", JObj [("type", JStr "array"), ("minItems", JNum "1")
      ,("items", JObj [("type", JStr "object"), ("additionalProperties", JBool False)
        ,("required", JArr (map JStr ["binder", "rhs"]))
        ,("properties", JObj [("binder", schemaRef "binder"), ("rhs", schemaRef "rhs")
          ,("tag_sig", schemaRef "optTagSig"), ("one_shot", schemaRef "optOneShot")
          ,("strictness", schemaRef "optStrictness"), ("cpr", schemaRef "optCpr")])])])
    ,("body", schemaRef "expr")])]

tickBodySchema :: JVal
tickBodySchema = JObj
  [("type", JStr "object"), ("additionalProperties", JBool False)
  ,("required", JArr (map JStr ["body", "e", "tick"]))
  ,("properties", JObj [("e", JObj [("const", JStr "tick")])
    ,("tick", schemaRef "tickKind"), ("body", schemaRef "expr")])]

-- Exact signature only; definitions remain the same immutable environment
-- throughout run. No annotations/sibling schemas are inferred equivalent.
exprPairSchema :: JVal
exprPairSchema = JObj [("oneOf", JArr (map schemaRef
  ["appExpr", "litExpr", "conExpr", "opExpr", "caseExpr", "letExpr", "tickExpr"]))]

-- Both retained value entries and open frames have an independent 4096 cap.
-- Saturation stops opening observations; existing frames may still finish.
-- It never refuses, removes work, supplies a Boolean, or alters evaluator fuel.
observeTask :: Task -> SchemaStats -> PairObserver -> (SchemaStats, PairObserver)
observeTask (Eval depth schema doc) stats original =
  let observer = original { poFrames = raisePeak depth (poFrames original) }
  in if poStopped observer || depth > 8192 || schema /= exprPairSchema
     then (stats, observer)
     else if poFrameCount observer >= 4096
       then saturated stats observer
       else case findValue doc (poEntries observer) of
         Just (key, entry) -> open key entry False stats observer
         Nothing | poEntryCount observer >= 4096 -> saturated stats observer
         Nothing -> open (poEntryCount observer) (PairEntry doc 0 Nothing) True stats observer
  where
    open key (PairEntry value active proof) fresh current observer =
      let frame = PairFrame key (ssTasksScheduled current - ssTasksDispatched current - 1)
                    (ssTasksDispatched current) depth depth
          entry = PairEntry value (active + 1) proof
          entries = if fresh then (key, entry) : poEntries observer
                    else replaceEntry key entry (poEntries observer)
          completedBefore = case proof of Just _ -> True; Nothing -> False
      in (current
           { ssExprObservedStarts = ssExprObservedStarts current + 1
           , ssExprObservedValues = ssExprObservedValues current + if fresh then 1 else 0
           , ssExprInProgressReentries = ssExprInProgressReentries current + if active > 0 then 1 else 0
           , ssExprPostCompletionReentries = ssExprPostCompletionReentries current
               + if active == 0 && completedBefore then 1 else 0
           }, observer
           { poEntries = entries, poEntryCount = poEntryCount observer + if fresh then 1 else 0
           , poFrames = frame : poFrames observer, poFrameCount = poFrameCount observer + 1 })
    saturated current observer =
      (current { ssExprObservationSaturated = True }, observer { poStopped = True })
observeTask _ stats observer = (stats, observer)

raisePeak :: Int -> [PairFrame] -> [PairFrame]
raisePeak _ [] = []
raisePeak depth (frame : rest) = frame { pfPeakDepth = max depth (pfPeakDepth frame) } : rest

findValue :: JVal -> [(Int, PairEntry)] -> Maybe (Int, PairEntry)
findValue _ [] = Nothing
findValue value ((key, entry@(PairEntry other _ _)) : rest)
  | value == other = Just (key, entry)
  | otherwise = findValue value rest

replaceEntry :: Int -> PairEntry -> [(Int, PairEntry)] -> [(Int, PairEntry)]
replaceEntry _ _ [] = []
replaceEntry key entry ((other, old) : rest)
  | key == other = (key, entry) : rest
  | otherwise = let changed = replaceEntry key entry rest
                in changed `seq` ((other, old) : changed)

-- Called before dispatch (including fuel exhaustion) and at the end. The
-- original numeric counters give pending work WITHOUT walking its list. An
-- Eval's complete expansion contributes exactly one Boolean; when pending
-- reaches its saved rest boundary, the stack top is that completed result.
-- No marker is inserted into Task, and in-progress entries never supply a
-- successful result. Error exits mark any unclosed observations incomplete.
settlePairs :: [Bool] -> Counters -> Counters
settlePairs _ Quiet = Quiet
settlePairs results (Count stats observer) = close stats observer
  where
    pending = ssTasksScheduled stats - ssTasksDispatched stats
    close current state = case poFrames state of
      frame : rest
        | pending == pfRestPending frame -> case (results, lookup (pfEntry frame) (poEntries state)) of
            (value : _, Just entry) ->
              let cost = ssTasksDispatched current - pfStartDispatch frame
                  relative = pfPeakDepth frame - pfEntryDepth frame
                  (counted, completed) = completePair value cost relative current entry
                  changed = state
                    { poEntries = replaceEntry (pfEntry frame) completed (poEntries state)
                    , poFrames = raisePeak (pfPeakDepth frame) rest
                    , poFrameCount = poFrameCount state - 1 }
              in counted `seq` close counted changed
            _ -> lostBoundary current state
        | pending < pfRestPending frame -> lostBoundary current state
      _ -> Count current state
    -- A diagnostic invariant failure cannot change the validator's outcome.
    -- Drop only the private trace and report incomplete/unknown observation.
    lostBoundary current state = Count (current
      { ssExprObservationBoundaryMisses = ssExprObservationBoundaryMisses current + 1
      , ssExprIncompleteEvaluations = ssExprIncompleteEvaluations current + poFrameCount state
      }) (emptyObserver { poStopped = True })

completePair :: Bool -> Int -> Int -> SchemaStats -> PairEntry -> (SchemaStats, PairEntry)
completePair value cost relative stats (PairEntry doc active previous) =
  let first = case previous of Nothing -> True; Just _ -> False
      (proof, costVar, depthVar, boolDiff) = case previous of
        Nothing -> (PairProof value cost cost relative relative, False, False, False)
        Just (PairProof before low high shallow deep) ->
          let low' = min low cost; high' = max high cost
              shallow' = min shallow relative; deep' = max deep relative
          in (PairProof before low' high' shallow' deep', low == high && low' /= high',
              shallow == deep && shallow' /= deep', before /= value)
      firstCompletion = ssExprCompletedEvaluations stats == 0
      counted = stats
        { ssExprCompletedEvaluations = ssExprCompletedEvaluations stats + 1
        , ssExprCompletedValues = ssExprCompletedValues stats + if first then 1 else 0
        , ssExprCompletedTrue = ssExprCompletedTrue stats + if value then 1 else 0
        , ssExprCompletedFalse = ssExprCompletedFalse stats + if value then 0 else 1
        , ssExprCompletedTaskMin = if firstCompletion then cost else min cost (ssExprCompletedTaskMin stats)
        , ssExprCompletedTaskMax = max cost (ssExprCompletedTaskMax stats)
        , ssExprCompletedRelativeDepthMin = if firstCompletion then relative
            else min relative (ssExprCompletedRelativeDepthMin stats)
        , ssExprCompletedRelativeDepthMax = max relative (ssExprCompletedRelativeDepthMax stats)
        , ssExprValuesWithCostVariation = ssExprValuesWithCostVariation stats + if costVar then 1 else 0
        , ssExprValuesWithDepthVariation = ssExprValuesWithDepthVariation stats + if depthVar then 1 else 0
        , ssExprRepeatedBooleanDifferences = ssExprRepeatedBooleanDifferences stats + if boolDiff then 1 else 0 }
  in (counted, PairEntry doc (active - 1) (Just proof))

-- Memo lookup is independent of the optional physical-work observer. The
-- counter sees a hit as its actual one Eval unit, never the skipped expansion.
countMemoChoice :: Maybe Bool -> Bool -> Counters -> Counters
countMemoChoice _ _ Quiet = Quiet
countMemoChoice cached fallback (Count stats observer) = Count (stats
  { ssExprMemoHits = ssExprMemoHits stats + (case cached of Just _ -> 1; Nothing -> 0)
  , ssExprMemoDepthFallbacks = ssExprMemoDepthFallbacks stats + if fallback then 1 else 0
  }) observer

-- Positive fuel is checked by run before this query. Depth is checked here
-- before eligibility and again by the ordinary Eval arm. A completed value
-- is queried BEFORE marking this invocation active. In-progress entries do
-- not yield a Boolean even if they retain an older completed observation.
memoBefore :: Task -> MemoState -> (Maybe Bool, Bool, MemoState)
memoBefore (Eval depth schema doc) original =
  let raised@(MemoState entries count frames frameCount stopped pending) = memoRaisePeak depth original
      miss existing fallback
        | (count >= 4096 && noExisting existing) || frameCount >= 4096 =
            -- Stop reuse, not ancestor tracking. Existing frames still see
            -- every actual Eval and carry logical peaks from previous hits.
            (Nothing, fallback, MemoState entries count frames frameCount True pending)
        | otherwise =
            let (key, activeEntry, fresh) = case existing of
                  Nothing -> (count, MemoEntry doc 1 Nothing, True)
                  Just (key', MemoEntry value active completed) ->
                    (key', MemoEntry value (active + 1) completed, False)
                changed = if fresh then (key, activeEntry) : entries
                          else replaceMemoEntry key activeEntry entries
                frame = MemoFrame key (pending - 1) depth depth
            in (Nothing, fallback, MemoState changed (count + if fresh then 1 else 0)
                  (frame : frames) (frameCount + 1) stopped pending)
  in if stopped || depth > 8192 || schema /= exprPairSchema then (Nothing, False, raised)
     else case findMemoValue doc entries of
       Just entry@(_, MemoEntry _ 0 (Just (MemoResult value relative)))
         | depth + relative <= 8192 ->
             -- Represented depths MUST reach the active ancestor, even when
             -- no actual child Eval is dispatched. Peaks compose transitively.
             (Just value, False, memoRaisePeak (depth + relative) raised)
         | otherwise -> miss (Just entry) True
       existing -> miss existing False
  where
    noExisting Nothing = True
    noExisting (Just _) = False
memoBefore _ memo = (Nothing, False, memo)

memoRaisePeak :: Int -> MemoState -> MemoState
memoRaisePeak depth (MemoState entries count frames frameCount stopped pending) =
  let raised = case frames of
        MemoFrame key boundary start peak : rest -> MemoFrame key boundary start (max peak depth) : rest
        [] -> []
  in MemoState entries count raised frameCount stopped pending

findMemoValue :: JVal -> [(Int, MemoEntry)] -> Maybe (Int, MemoEntry)
findMemoValue _ [] = Nothing
findMemoValue doc ((key, entry@(MemoEntry value _ _)) : rest)
  | doc == value = Just (key, entry)
  | otherwise = findMemoValue doc rest

replaceMemoEntry :: Int -> MemoEntry -> [(Int, MemoEntry)] -> [(Int, MemoEntry)]
replaceMemoEntry _ _ [] = []
replaceMemoEntry key entry ((other, value) : rest)
  | key == other = (key, entry) : rest
  | otherwise = let changed = replaceMemoEntry key entry rest
                in changed `seq` ((other, value) : changed)

-- The physical pending integer accounts for ALL newly constructed Task
-- prefixes, including conditional Branch continuations. Equality with the
-- saved rest boundary closes one WHOLE Eval result, never its first Push.
-- No Task is added to mark entry or completion. A local False is as reusable
-- as True, but an error/fuel/depth exit never closes its unfinished frames.
settleMemo :: [Bool] -> MemoState -> MemoState
settleMemo results original@(MemoState entries count frames frameCount stopped pending) =
  case frames of
    MemoFrame key boundary start peak : rest
      | boundary == pending -> case (results, lookup key entries) of
          (value : _, Just (MemoEntry doc active previous)) ->
            let relative = peak - start
                recorded = case previous of
                  Just (MemoResult _ oldPeak) -> MemoResult value (max oldPeak relative)
                    -- Same value/environment cannot acquire another Boolean.
                    -- The comparison below disables further reuse if it does.
                  Nothing -> MemoResult value relative
                disagreement = case previous of
                  Just (MemoResult before _) -> before /= value
                  Nothing -> False
                changed = replaceMemoEntry key (MemoEntry doc (active - 1) (Just recorded)) entries
                parent = memoRaisePeak peak (MemoState changed count rest (frameCount - 1)
                           (stopped || disagreement) pending)
            in recorded `seq` settleMemo results parent
          _ -> unknownBoundary
      | pending < boundary -> unknownBoundary
    _ -> original
  where
    -- An unknown diagnostic/continuation boundary cannot license reuse.
    -- Fall back to the same evaluator with no memo for the rest of this call.
    unknownBoundary = MemoState [] 0 [] 0 True pending

memoAdvance :: Int -> MemoState -> MemoState
memoAdvance added (MemoState entries count frames frameCount stopped pending) =
  MemoState entries count frames frameCount stopped (pending - 1 + added)

countExpansion :: Bool -> [(String, JVal)] -> [[Task]] -> [[Task]] -> Counters -> Counters
countExpansion _ _ _ _ Quiet = Quiet
countExpansion basic fields refs groups (Count stats observer) = Count (stats
  { ssTasksScheduled = ssTasksScheduled stats + scheduled
  , ssRefEvalsScheduled = ssRefEvalsScheduled stats + refCount
  , ssAllOfGroups = ssAllOfGroups stats + length allBranches
  , ssAllOfBranchesScheduled = ssAllOfBranchesScheduled stats + sum allBranches
  , ssOneOfGroups = ssOneOfGroups stats + length oneBranches
  , ssOneOfBranchesScheduled = ssOneOfBranchesScheduled stats + sum oneBranches
  , ssFalseBasicEvents = ssFalseBasicEvents stats + if basic then 0 else 1
  , ssFalseBasicTasksScheduled = ssFalseBasicTasksScheduled stats + if basic then 0 else scheduled
  , ssFalseBasicRefEvalsScheduled = ssFalseBasicRefEvalsScheduled stats + if basic then 0 else refCount
  , ssConstOnlyEvalEvents = ssConstOnlyEvalEvents stats + constOnly
  , ssConstOnlyTrueEvents = ssConstOnlyTrueEvents stats + if basic then constOnly else 0
  , ssConstOnlyFalseEvents = ssConstOnlyFalseEvents stats + if basic then 0 else constOnly
  , ssConstOnlyWrapperTasksScheduled = ssConstOnlyWrapperTasksScheduled stats + 2 * constOnly
  }) observer
  where
    -- Narrow observation whitelist: all other supported fields, including
    -- $ref/type/properties/items/not/if/allOf/oneOf, are NOT terminal const.
    -- prepare has already checked every annotation/$defs and the whole raw
    -- input. Quiet skips this diagnostic scan; Eval selects fusion separately.
    constOnly = if terminalConst fields then 1 else 0
    scheduled = 2 + sum (map length groups)
    refCount = length refs
    allBranches = [length values | ("allOf", JArr values) <- fields]
    oneBranches = [length values | ("oneOf", JArr values) <- fields]

-- Certified Push-elided conjunction (bounded-work optimization).
--
-- When basic assertions already hold, Push True is the identity for the outer
-- AND: True && AND(groups) == AND(groups). Dropping that single Push saves
-- one task per object while every group Eval, inner Collect/Negate/Branch,
-- depth check, memo hook, failure string and barrier order stays identical.
-- Only active under certification with basic True; basic False keeps the
-- generic Push/Collect so a later Uncovered still overrides the local Fail.
-- Every remaining task keeps its unit cost and the two-million-task cap.
countPushElided :: Bool -> [(String, JVal)] -> [[Task]] -> [[Task]] -> Counters -> Counters
countPushElided _ _ _ _ Quiet = Quiet
countPushElided _ fields refs groups (Count stats observer) = Count (stats
  { ssTasksScheduled = ssTasksScheduled stats + scheduled
  , ssRefEvalsScheduled = ssRefEvalsScheduled stats + refCount
  , ssAllOfGroups = ssAllOfGroups stats + length allBranches
  , ssAllOfBranchesScheduled = ssAllOfBranchesScheduled stats + sum allBranches
  , ssOneOfGroups = ssOneOfGroups stats + length oneBranches
  , ssOneOfBranchesScheduled = ssOneOfBranchesScheduled stats + sum oneBranches
  , ssFalseBasicEvents = ssFalseBasicEvents stats
  , ssFalseBasicTasksScheduled = ssFalseBasicTasksScheduled stats
  , ssFalseBasicRefEvalsScheduled = ssFalseBasicRefEvalsScheduled stats
  , ssConstOnlyEvalEvents = ssConstOnlyEvalEvents stats + constOnly
  , ssConstOnlyTrueEvents = ssConstOnlyTrueEvents stats + constOnly
  , ssConstOnlyFalseEvents = ssConstOnlyFalseEvents stats
  , ssConstOnlyWrapperTasksScheduled = ssConstOnlyWrapperTasksScheduled stats + 2 * constOnly
  , ssDispatchHits = ssDispatchHits stats + 1
  }) observer
  where
    constOnly = if terminalConst fields then 1 else 0
    scheduled = 1 + sum (map length groups)
    refCount = length refs
    allBranches = [length values | ("allOf", JArr values) <- fields]
    oneBranches = [length values | ("oneOf", JArr values) <- fields]

-- Certified single-child conjunction: basic True plus exactly one child Eval
-- means the child verdict IS the conjunction verdict (True && x == x),
-- including Uncovered propagation. Scheduling that single Eval directly
-- saves both Push and the outer Collect. Basic False keeps generic.
countSingleElided :: Bool -> [(String, JVal)] -> [[Task]] -> [[Task]] -> Counters -> Counters
countSingleElided _ _ _ _ Quiet = Quiet
countSingleElided _ fields refs groups (Count stats observer) = Count (stats
  { ssTasksScheduled = ssTasksScheduled stats + scheduled
  , ssRefEvalsScheduled = ssRefEvalsScheduled stats + refCount
  , ssAllOfGroups = ssAllOfGroups stats + length allBranches
  , ssAllOfBranchesScheduled = ssAllOfBranchesScheduled stats + sum allBranches
  , ssOneOfGroups = ssOneOfGroups stats + length oneBranches
  , ssOneOfBranchesScheduled = ssOneOfBranchesScheduled stats + sum oneBranches
  , ssFalseBasicEvents = ssFalseBasicEvents stats
  , ssFalseBasicTasksScheduled = ssFalseBasicTasksScheduled stats
  , ssFalseBasicRefEvalsScheduled = ssFalseBasicRefEvalsScheduled stats
  , ssConstOnlyEvalEvents = ssConstOnlyEvalEvents stats + constOnly
  , ssConstOnlyTrueEvents = ssConstOnlyTrueEvents stats + constOnly
  , ssConstOnlyFalseEvents = ssConstOnlyFalseEvents stats
  , ssConstOnlyWrapperTasksScheduled = ssConstOnlyWrapperTasksScheduled stats + 2 * constOnly
  , ssDispatchHits = ssDispatchHits stats + 1
  }) observer
  where
    constOnly = if terminalConst fields then 1 else 0
    scheduled = sum (map length groups)
    refCount = length refs
    allBranches = [length values | ("allOf", JArr values) <- fields]
    oneBranches = [length values | ("oneOf", JArr values) <- fields]

countBranch :: Counters -> Counters
countBranch Quiet = Quiet
countBranch (Count stats observer) = Count (stats { ssTasksScheduled = ssTasksScheduled stats + 1 }) observer

-- A reference-only schema contributes no boolean constraint of its own.
-- Dispatch its target directly instead of wrapping it in True && target.
-- The target remains an ordinary Eval: depth checks, reachable cycles and
-- refusals retain their order. Preparation still checks every unused schema.
-- Only the removed Push/Collect tasks cease consuming fuel; every remaining
-- task retains its unit cost and the two-million-task cap is unchanged.
tailReference :: [(String, JVal)] -> [(String, JVal)] -> Maybe JVal
tailReference defs fields
  | all ((`elem` ["$ref", "$defs", "$schema", "$id", "title", "description"]) . fst) fields
  , Just (JStr name) <- lookup "$ref" fields = lookup (drop 8 name) defs
  | otherwise = Nothing

countTailReference :: Counters -> Counters
countTailReference Quiet = Quiet
countTailReference (Count stats observer) = Count (stats
  { ssTasksScheduled = ssTasksScheduled stats + 1
  , ssRefEvalsScheduled = ssRefEvalsScheduled stats + 1
  }) observer

countDispatch :: Bool -> Counters -> Counters
countDispatch _ Quiet = Quiet
countDispatch isRef (Count stats observer) = Count (stats
  { ssTasksScheduled = ssTasksScheduled stats + 1
  , ssRefEvalsScheduled = ssRefEvalsScheduled stats + if isRef then 1 else 0
  , ssDispatchHits = ssDispatchHits stats + 1
  }) observer

-- Certified discriminated oneOf dispatch (bounded-work optimization).
--
-- Several pinned oneOf groups carry pairwise-disjoint discriminators: a
-- string tag field ('expr'/'e', 'lit'/'l', 'op'/'k' plus 'target' for the
-- foreign pair, 'item'/'rhs'/'kind', 'altCon'/'c', 'altType'/'t') or a
-- key-presence shape ('arg' var/lit, 'bindingIdentity' module/unit/ord and
-- the 'topBinder' id subset). Evaluating every branch of such a group is
-- pure overhead: at most one branch can succeed, and every skipped branch
-- fails on shallow grounds (a top-level const/enum assertion or a
-- required/additionalProperties assertion) with no recursive $ref expansion
-- on keys the document does not carry. 'certify' derives, from THIS run's
-- bound definition environment, the exact group schemas and their branch
-- conjunctions; a group is certified only when every branch resolves, every
-- conjunction extracts from the branch shape, and every pair is provably
-- exclusive. Anything else keeps the generic expansion. Run dispatches a
-- matching object document directly to its single branch when exactly one
-- conjunction holds, otherwise generic. Only skipped-branch tasks disappear;
-- every remaining task keeps its unit cost and the two-million-task cap,
-- depth checks, memo hooks, failure strings, and barrier order are unchanged.
data DisPred = DEqOneOf ![String] | DPresent | DAbsent deriving (Eq, Show)
type DisConj = [(String, DisPred)]
data DisSite = DisSite !JVal ![(DisConj, Bool, JVal)]
-- Certified sites plus the optionally certified exact parentRule fragment
-- (a three-key if/then/else with shallow required/not/const checks only).
data DisCert = DisCert ![DisSite] !(Maybe JVal)

disHolds :: [(String, JVal)] -> DisConj -> Bool
disHolds values = all check
  where
    check (key, DEqOneOf tags) = case lookup key values of
      Just (JStr tag) -> tag `elem` tags
      _ -> False
    check (key, DPresent) = case lookup key values of
      Just _ -> True
      Nothing -> False
    check (key, DAbsent) = case lookup key values of
      Nothing -> True
      Just _ -> False

-- Bounded certification caps (fail-closed to the generic expansion).
-- The pinned schema carries at most 8 branches per site and small tag sets
-- (lit 8 branches, expr 7); key-presence sites span at most 7 keys. Caps sit
-- far above pinned sizes and only refuse certification for arbitrary large
-- schemas, never for the pinned run. Certification runs once per validation
-- outside evaluator fuel, so caps bound that pre-pass to small constants.
certMaxDefs, certMaxBranches, certMaxTags, certMaxKeys, certMaxConjLen :: Int
certMaxDefs = 64
certMaxBranches = 16
certMaxTags = 32
certMaxKeys = 16
certMaxConjLen = 8

disExclusive :: DisConj -> DisConj -> Bool
disExclusive c1 c2
  | length c1 > certMaxConjLen || length c2 > certMaxConjLen = False
  | otherwise = any clash [(p1, p2) | p1 <- c1, p2 <- c2, fst p1 == fst p2]
  where
    clash ((_, DEqOneOf a), (_, DEqOneOf b))
      | length a > certMaxTags || length b > certMaxTags = False
      | otherwise = not (any (`elem` b) a)
    clash ((_, DPresent), (_, DAbsent)) = True
    clash ((_, DAbsent), (_, DPresent)) = True
    clash ((_, DEqOneOf _), (_, DAbsent)) = True
    clash ((_, DAbsent), (_, DEqOneOf _)) = True
    clash _ = False

pairwiseExclusive :: [DisConj] -> Bool
pairwiseExclusive conjs
  | length conjs > certMaxBranches = False
  | any ((> certMaxConjLen) . length) conjs = False
  | otherwise = go conjs
  where
    go [] = True
    go (conj : rest) = all (disExclusive conj) rest && go rest

pureOneOf :: JVal -> Maybe [JVal]
pureOneOf (JObj [("oneOf", JArr branches)]) = Just branches
pureOneOf _ = Nothing

resolveBranch :: [(String, JVal)] -> JVal -> Maybe (Bool, JVal)
resolveBranch defs (JObj [("$ref", JStr name)])
  | "#/$defs/" `isPrefixOf` name
  , Just target <- lookup (drop 8 name) defs
  , JObj _ <- target = Just (True, target)
resolveBranch _ branch@(JObj _) = Just (False, branch)
resolveBranch _ _ = Nothing

strTags :: JVal -> Maybe [String]
strTags (JObj [("const", JStr tag)]) = Just [tag]
strTags (JObj [("enum", JArr values)])
  | length values > certMaxTags = Nothing
  | otherwise = mapM tagOf values
  where
    tagOf (JStr tag) = Just tag
    tagOf _ = Nothing
strTags _ = Nothing

multiConj :: String -> [String] -> JVal -> Maybe DisConj
multiConj primary extras (JObj branchFields) = do
  JObj props <- lookup "properties" branchFields
  disc <- lookup primary props
  tags <- strTags disc
  rest <- mapM (extra props) extras
  pure ((primary, DEqOneOf tags) : concat rest)
  where
    extra props field = case lookup field props of
      Nothing -> Just []
      Just disc -> do
        tags <- strTags disc
        Just [(field, DEqOneOf tags)]
multiConj _ _ _ = Nothing

-- Skip-safety: a dispatched branch is evaluated alone, so every skipped
-- branch must fail shallowly on this document without unconditional
-- applicator work ($ref/allOf/oneOf/not/if expand regardless of document
-- keys and could hide an Uncovered behind a Fail). Key-gated property/array
-- children only run for keys the document carries, so leaf branches (basic
-- assertions plus key-gated children only) are safe to skip. A bare-$ref
-- branch is safe exactly when its resolved target is a leaf. Anything else
-- refuses certification and keeps the generic expansion.
shallowBranch :: (Bool, JVal) -> Bool
shallowBranch (True, JObj targetFields) =
  null [key | key <- map fst targetFields, key `elem` shallowKeys]
  where shallowKeys = ["$ref", "allOf", "oneOf", "not", "if"]
shallowBranch (False, JObj branchFields) =
  null [key | key <- map fst branchFields, key `elem` shallowKeys]
  where shallowKeys = ["$ref", "allOf", "oneOf", "not", "if"]
shallowBranch _ = False

-- Certified parentRule allOf tolerance (bounded-work optimization).
--
-- globalBinding/internalBinding/localBinding each conjoin the exact certified
-- parentRule fragment via a singleton allOf. That fragment evaluates without
-- recursion ($ref-free required/not/const checks plus a depth guard at the
-- same depth as the dispatched Eval), so a skipped branch cannot hide an
-- Uncovered behind the matching branch verdict: shared property $refs are
-- key-gated (absent keys never evaluate), and the parentRule depth outcome
-- is identical at identical depth. Anything other than exactly
-- allOf [$ref parentRule] refuses and keeps the generic expansion.
parentAllOf :: [(String, JVal)] -> Bool
parentAllOf fields = case lookup "allOf" fields of
  Just (JArr [JObj [("$ref", JStr name)]]) -> name == "#/$defs/parentRule"
  _ -> False

shallowBranchAllowingParent :: Maybe JVal -> (Bool, JVal) -> Bool
shallowBranchAllowingParent Nothing branch = shallowBranch branch
shallowBranchAllowingParent (Just _) (True, JObj targetFields)
  | parentAllOf targetFields =
      null [key | key <- map fst targetFields, key `elem` ["$ref", "oneOf", "not", "if"]]
shallowBranchAllowingParent (Just _) (False, JObj branchFields)
  | parentAllOf branchFields =
      null [key | key <- map fst branchFields, key `elem` ["$ref", "oneOf", "not", "if"]]
shallowBranchAllowingParent _ branch = shallowBranch branch

multiSite :: String -> [String] -> [(String, JVal)] -> Maybe DisSite
multiSite group (primary : extras) defs = do
  if length defs > certMaxDefs then Nothing else do
    groupSchema <- lookup group defs
    branches <- pureOneOf groupSchema
    if length branches > certMaxBranches || length branches < 2 then Nothing else do
      resolved <- mapM (resolveBranch defs) branches
      if not (all shallowBranch resolved) then Nothing else do
        conjs <- mapM (multiConj primary extras . snd) resolved
        if any ((> certMaxConjLen) . length) conjs then Nothing else do
          let alts = zipWith (\(isRef, branch) conj -> (conj, isRef, branch)) resolved conjs
          if pairwiseExclusive (map (\(conj, _, _) -> conj) alts)
            then Just (DisSite groupSchema alts)
            else Nothing
multiSite _ [] _ = Nothing

reqKeys :: JVal -> Maybe [String]
reqKeys (JObj fields) = case lookup "required" fields of
  Just (JArr values) -> mapM keyOf values
  _ -> Nothing
  where
    keyOf (JStr key) = Just key
    keyOf _ = Nothing
reqKeys _ = Nothing

keySiteOn :: JVal -> [(String, JVal)] -> Maybe DisSite
keySiteOn groupSchema defs = do
  if length defs > certMaxDefs then Nothing else do
    branches <- pureOneOf groupSchema
    if length branches > certMaxBranches || length branches < 2 then Nothing else do
      resolved <- mapM (resolveBranch defs) branches
      if not (all shallowBranch resolved) then Nothing else do
        reqs <- mapM (reqKeys . snd) resolved
        let universe = nub (concat reqs)
        if length universe > certMaxKeys || any ((> certMaxKeys) . length) reqs
          then Nothing
          else do
            let conj req = [(key, DPresent) | key <- req]
                  ++ [(key, DAbsent) | key <- universe, key `notElem` req]
                conjs = map conj reqs
                alts = zipWith (\(isRef, branch) c -> (c, isRef, branch)) resolved conjs
            if pairwiseExclusive conjs then Just (DisSite groupSchema alts) else Nothing

keySite :: String -> [(String, JVal)] -> Maybe DisSite
keySite name defs = lookup name defs >>= (`keySiteOn` defs)

keySiteOnWithParent :: Maybe JVal -> JVal -> [(String, JVal)] -> Maybe DisSite
keySiteOnWithParent parent groupSchema defs = do
  if length defs > certMaxDefs then Nothing else do
    branches <- pureOneOf groupSchema
    if length branches > certMaxBranches || length branches < 2 then Nothing else do
      resolved <- mapM (resolveBranch defs) branches
      if not (all (shallowBranchAllowingParent parent) resolved) then Nothing else do
        reqs <- mapM (reqKeys . snd) resolved
        let universe = nub (concat reqs)
        if length universe > certMaxKeys || any ((> certMaxKeys) . length) reqs
          then Nothing
          else do
            let conj req = [(key, DPresent) | key <- req]
                  ++ [(key, DAbsent) | key <- universe, key `notElem` req]
                conjs = map conj reqs
                alts = zipWith (\(isRef, branch) c -> (c, isRef, branch)) resolved conjs
            if pairwiseExclusive conjs then Just (DisSite groupSchema alts) else Nothing

-- Certified bindingIdentity/topBinder.id sites: the three/two $ref branches
-- carry the exact parentRule allOf, tolerated above. Key-presence
-- discriminators (ord/module/unit) remain pairwise exclusive; dispatch still
-- requires basic True and exactly one conjunction, otherwise generic.
bindingIdentityParentSite :: [(String, JVal)] -> Maybe DisSite
bindingIdentityParentSite defs = do
  groupSchema <- lookup "bindingIdentity" defs
  keySiteOnWithParent (certParent defs) groupSchema defs

topBinderIdParentSite :: [(String, JVal)] -> Maybe DisSite
topBinderIdParentSite defs = do
  JObj topFields <- lookup "topBinder" defs
  JObj props <- lookup "properties" topFields
  idSchema <- lookup "id" props
  keySiteOnWithParent (certParent defs) idSchema defs

certify :: [(String, JVal)] -> DisCert
certify defs
  | length defs > certMaxDefs = DisCert [] Nothing
  | otherwise = DisCert [site | Just site <- map ($ defs) builders] (certParent defs)
  where
    builders =
      [ multiSite "expr" ["e"], multiSite "lit" ["l"]
      , multiSite "op" ["k", "target"], multiSite "item" ["kind"]
      , multiSite "rhs" ["kind"], multiSite "altCon" ["c"]
      , multiSite "altType" ["t"], keySite "arg"
      , bindingIdentityParentSite, topBinderIdParentSite
      ]

-- Exact parentRule shape: if/then/else over shallow required/not/const
-- checks with no $ref, so the whole fragment evaluates without recursion.
-- Any deviation (extra keys, different shapes) refuses certification and
-- keeps the generic expansion.
certParent :: [(String, JVal)] -> Maybe JVal
certParent defs = do
  if length defs > certMaxDefs then Nothing else do
    rule@(JObj fields) <- lookup "parentRule" defs
    if length fields /= 3 then Nothing else do
      JObj elseFields <- lookup "else" fields
      JObj ifFields <- lookup "if" fields
      JObj thenFields <- lookup "then" fields
      -- Exact nested key sets: duplicate keys are already refused by bounded,
      -- so lengths plus successful lookups pin the exact shapes. A then with
      -- an extra not:{} (length 2) or an else/if with extra keys refuses here
      -- and keeps the generic expansion, which fails such documents.
      if length elseFields /= 1 || length ifFields /= 2 || length thenFields /= 1
        then Nothing
        else case (lookup "not" elseFields, lookup "properties" ifFields
             , lookup "required" ifFields, lookup "required" thenFields) of
          (Just reqParent, Just (JObj props), Just (JArr [JStr nsKey])
           , Just (JArr [JStr parentKey]))
            | nsKey == "ns" && parentKey == "parent"
            , reqParent == JObj [("required", JArr [JStr "parent"])]
            , props == [("ns", JObj [("const", JStr "f")])] -> Just rule
          _ -> Nothing

-- Direct parentRule verdict for object documents. The generic expansion
-- conjoins no local assertions with the conditional: the condition holds
-- exactly when ns is the string "f", and the branches test parent presence.
-- Non-object documents keep the generic path (required is vacuous there).
parentDirect :: JVal -> Maybe Bool
parentDirect (JObj values) =
  let cond = case lookup "ns" values of Just (JStr "f") -> True; _ -> False
      hasParent = case lookup "parent" values of Just _ -> True; Nothing -> False
  in Just (if cond then hasParent else not hasParent)
parentDirect _ = Nothing

certParentRule :: DisCert -> Maybe JVal
certParentRule (DisCert _ rule) = rule

certActive :: DisCert -> Bool
certActive (DisCert sites parent) = not (null sites) || hasParent parent
  where
    hasParent (Just _) = True
    hasParent Nothing = False

countCertHit :: Counters -> Counters
countCertHit Quiet = Quiet
countCertHit (Count stats observer) = Count (stats
  { ssDispatchHits = ssDispatchHits stats + 1 }) observer

-- Depth-exact $ref-child resolution. A bare-$ref child scheduled at
-- depth+1 would tail-dispatch its target at depth+2; scheduling the
-- resolved target there directly saves both admin tasks with identical
-- verdicts and identical depth checks (the skipped entry check fails
-- exactly when the fused one does). Non-$ref schemas keep depth+1.
-- Only active under certification; generic runs keep the two-step path.
fuseChild :: DisCert -> [(String, JVal)] -> Int -> JVal -> (Int, JVal)
fuseChild cert defs depth (JObj [("$ref", JStr name)])
  | certActive cert, "#/$defs/" `isPrefixOf` name
  , Just target <- lookup (drop 8 name) defs = (depth + 2, target)
fuseChild _ _ depth schema = (depth + 1, schema)

childEval :: DisCert -> [(String, JVal)] -> Int -> JVal -> JVal -> Task
childEval cert defs depth schema doc = Eval childDepth childSchema doc
  where (childDepth, childSchema) = fuseChild cert defs depth schema

-- Singleton-allOf fusion. [Eval, Collect 1 Every] is the identity wrapper
-- for one branch; dropping the Collect saves its task while the
-- resolved branch Eval keeps its depth (depth+2 for $ref targets, exactly
-- as the tail step would). Only active under certification.
fuseAllOf :: DisCert -> [(String, JVal)] -> Int -> [Task] -> [Task]
fuseAllOf cert defs depth [Eval _ (JObj [("$ref", JStr name)]) doc, Collect 1 Every]
  | certActive cert, "#/$defs/" `isPrefixOf` name
  , Just target <- lookup (drop 8 name) defs = [Eval (depth + 2) target doc]
fuseAllOf _ _ _ group = group

dispatchBranch :: DisCert -> [(String, JVal)] -> JVal -> Maybe (Bool, JVal)
dispatchBranch (DisCert sites _) fields (JObj values) =
  case [site | site@(DisSite group _) <- sites, JObj fields == group] of
    [DisSite _ alts] ->
      case [(isRef, branch) | (conj, isRef, branch) <- alts, disHolds values conj] of
        [match] -> Just match
        _ -> Nothing
    _ -> Nothing
dispatchBranch _ _ _ = Nothing


-- Exact measured terminal whitelist. Preparation has checked ALL schemas
-- (including unused $defs), and bounded has checked ALL raw document data
-- before run. Every sibling constraint/applicator/reference is excluded.
terminalConst :: [(String, JVal)] -> Bool
terminalConst fields = case lookup "const" fields of
  Just _ -> all ((`elem` ["const", "$defs", "$schema", "$id", "title", "description"]) . fst) fields
  _ -> False

countConstFusion :: Bool -> Counters -> Counters
countConstFusion _ Quiet = Quiet
countConstFusion basic (Count stats observer) = Count (stats
  { ssConstOnlyEvalEvents = ssConstOnlyEvalEvents stats + 1
  , ssConstOnlyTrueEvents = ssConstOnlyTrueEvents stats + if basic then 1 else 0
  , ssConstOnlyFalseEvents = ssConstOnlyFalseEvents stats + if basic then 0 else 1
  , ssFalseBasicEvents = ssFalseBasicEvents stats + if basic then 0 else 1
  , ssConstOnlyFusedEvents = ssConstOnlyFusedEvents stats + 1
  }) observer

finish :: Int -> Either String Bool -> Counters -> (Either String Bool, Counters)
finish _ result Quiet = (result, Quiet)
finish fuel result (Count stats observer) = (result, Count (stats
  { ssFuelConsumed = 2000000 - fuel
  , ssFuelExhausted = case result of
      Left "schema evaluation step bound exceeded" -> True
      _ -> False
  , ssExprIncompleteEvaluations = ssExprIncompleteEvaluations stats + poFrameCount observer
  }) emptyObserver)

-- Both walks have explicit worklists. Bounds cover nodes, nesting, individual
-- strings/numbers and evaluation steps, including all applicator branches.
bounded :: JVal -> Either String ()
bounded = boundedFuel docNodeBound

boundedBoot :: JVal -> Either String ()
boundedBoot = boundedFuel bootDocNodeBound

-- See Note [W169 strict key-scan scale] in Validate.
boundedFuel :: Int -> JVal -> Either String ()
boundedFuel limit root = walk limit [(0 :: Int, root)]
  where
    walk :: Int -> [(Int, JVal)] -> Either String ()
    walk _ [] = Right ()
    walk fuel ((depth, value) : rest)
      | fuel <= 0 || depth > 4096 = Left "input node/depth bound exceeded"
      | otherwise = case value of
          JObj fields
            | hasDuplicateKeys (map fst fields) -> Left "duplicate JSON keys require canonical-reader rejection"
            | any (badString . fst) fields -> Left "object key exceeds string/scalar bound"
            | otherwise -> next (map snd fields)
          JArr values -> next values
          JStr value' | badString value' -> Left "string exceeds string/scalar bound"
          JNum raw -> number raw >> walk (fuel - 1) rest
          _ -> walk (fuel - 1) rest
      where
        next children = walk (fuel - 1) (map (\x -> (depth + 1, x)) children ++ rest)
    -- The 1048576 bound is a UTF-8 BYTE bound (1 MiB of encoded text),
    -- not a character bound: a string of 262145 astral characters is
    -- 1048580 UTF-8 bytes and must refuse here, where 'length' counted
    -- 262145 characters and admitted it. ASCII strings, the only shape
    -- the historical boundary vector exercised, count identically.
    badString value = utf8Bytes value > 1048576 || any (\c -> ord c >= 0xd800 && ord c <= 0xdfff) value
    utf8Bytes :: String -> Int
    utf8Bytes = sum . map charBytes
    charBytes :: Char -> Int
    charBytes c
      | ord c < 0x80 = 1
      | ord c < 0x800 = 2
      | ord c < 0x10000 = 3
      | otherwise = 4

prepare :: JVal -> Either String [(String, JVal)]
prepare root = do
  bounded root
  fields <- object root
  defs <- case lookup "$defs" fields of
    Just value -> object value
    Nothing -> Left "bound schema must contain $defs"
  walk defs 20000 [root]
  pure defs
  where
    walk :: [(String, JVal)] -> Int -> [JVal] -> Either String ()
    walk _ _ [] = Right ()
    walk defs fuel (node : rest)
      | fuel <= 0 = Left "schema node bound exceeded"
      | otherwise = do
          fields <- object node
          children <- concat <$> mapM (keyword defs) fields
          walk defs (fuel - 1) (children ++ rest)

keyword :: [(String, JVal)] -> (String, JVal) -> Either String [JVal]
keyword defs (key, value)
  | key `elem` ["$schema", "$id", "title", "description"] = string value >> pure []
  | key `elem` ["properties", "$defs"] = map snd <$> object value
  | key == "$ref" = do
      name <- string value
      if "#/$defs/" `isPrefixOf` name && drop 8 name `elem` map fst defs
        then pure [] else Left "unsupported/unresolved $ref"
  | key == "type" = do
      name <- string value
      if name `elem` ["object", "array", "string", "integer", "boolean"]
        then pure [] else Left "unsupported type"
  | key == "pattern" = do
      pattern' <- string value
      if pattern' `elem` patterns then pure [] else Left "unsupported pattern"
  | key == "required" = do
      names <- array value >>= mapM string
      if length names == length (nub names) then pure [] else Left "duplicate required entries"
  | key == "enum" = do
      values <- array value
      if null values || not (distinct values) then Left "invalid enum" else pure []
  | key == "const" = pure []
  | key `elem` ["minimum", "maximum"] = numeric value >> pure []
  | key `elem` ["minItems", "minLength"] = do
      n <- numeric value
      if n >= 0 && denominator n == 1 then pure [] else Left "invalid nonnegative limit"
  | key `elem` ["additionalProperties", "uniqueItems"] = case value of
      JBool _ -> pure []
      _ -> Left ("unsupported " ++ key)
  | key `elem` ["items", "not", "if", "then", "else"] = pure [value]
  | key `elem` ["allOf", "oneOf"] = do
      branches <- array value
      if null branches then Left "empty applicator" else pure branches
  | otherwise = Left ("unsupported keyword " ++ key)

run :: DisCert -> [(String, JVal)] -> Int -> [Task] -> [Bool] -> MemoState -> Counters -> (Either String Bool, Counters)
run _ _ fuel [] [result] memo counters =
  settleMemo [result] memo `seq` finish fuel (Right result) (settlePairs [result] counters)
run _ _ fuel [] _ memo counters =
  settleMemo [] memo `seq` finish fuel (Left "invalid evaluation stack") (settlePairs [] counters)
run cert defs fuel (task : rest) results memo counters
  | fuel <= 0 = settleMemo results memo `seq`
      finish fuel (Left "schema evaluation step bound exceeded") (settlePairs results counters)
  | otherwise =
      -- Query the production memo BEFORE the Count-only observer opens its
      -- current Eval frame. Neither observation can self-disable a memo hit.
      let observed = countTask task (countMemoChoice cached depthFallback (settlePairs results counters))
      in prepared `seq` observed `seq` case task of
        Push value -> next 0 rest (value : results) observed
        Negate -> case results of
          value : more -> next 0 rest (not value : more) observed
          _ -> finish fuel (Left "invalid negation stack") observed
        Collect count mode ->
          let (values, more) = splitAt count results
              value = case mode of Every -> and values; ExactlyOne -> length (filter id values) == 1
          in if length values == count then next 0 rest (value : more) observed
             else finish fuel (Left "invalid applicator stack") observed
        Branch depth yes no doc -> case results of
          condition : more -> case if condition then yes else no of
            Just schema -> next 1 (childEval cert defs depth schema doc : rest) more (countBranch observed)
            Nothing -> next 1 (Push True : rest) more (countBranch observed)
          _ -> finish fuel (Left "invalid conditional stack") observed
        Eval depth (JObj fields) doc
          | depth > 8192 -> finish fuel (Left "schema evaluation depth bound exceeded") observed
          | otherwise -> case assertions fields doc of
              Left reason -> finish fuel (Left reason) observed
              Right basic
                -- A hit is one actual Eval unit with one LOCAL Boolean and
                -- no child tasks. Its represented logical depth was checked
                -- before eligibility; false is never a global Fail shortcut.
                | Just value <- cached -> next 0 rest (value : results) observed
                -- One ordinary Eval unit writes the same boolean result as
                -- Push basic; Collect 1 Every, without constructing either.
                -- No target or child can occur under this exact whitelist.
                | terminalConst fields -> next 0 rest (basic : results) (countConstFusion basic observed)
                | basic, Just target <- tailReference defs fields ->
                    next 1 (Eval (depth + 1) target doc : rest) results (countTailReference observed)
                -- Certified discriminated oneOf: exactly one branch can
                -- succeed, so evaluate it directly. Anything ambiguous or
                -- uncertified keeps the generic expansion below with
                -- identical verdicts.
                | basic, Just (isRef, branch) <- dispatchBranch cert fields doc ->
                    next 1 (Eval (depth + (if isRef then 2 else 1)) branch doc : rest) results (countDispatch isRef observed)
                -- Certified parentRule: the whole conditional is shallow,
                -- so write its verdict directly. The depth guard covers the
                -- deepest generic nesting (two levels); anything deeper
                -- refuses with the identical bound string.
                | basic, Just rule <- certParentRule cert
                , JObj fields == rule
                , Just value <- parentDirect doc ->
                    if depth + 2 > 8192
                      then finish fuel (Left "schema evaluation depth bound exceeded") observed
                      else next 0 rest (value : results) (countCertHit observed)
                | otherwise ->
                    let children = propertyTasks cert defs depth fields doc
                          ++ arrayTasks cert defs depth fields doc
                        ref = case lookup "$ref" fields of
                          Just (JStr name) -> maybe [] (\s -> [[Eval (depth + 1) s doc]]) (lookup (drop 8 name) defs)
                          _ -> []
                        groups = ref ++ children
                          ++ map (fuseAllOf cert defs depth) (applicators cert defs depth fields doc)
                    in if certActive cert && null groups
                       then next 0 rest (basic : results) (countCertHit observed)
                       else case (certActive cert && basic, groups) of
                         (True, [[single]]) ->
                           let elided = countSingleElided basic fields ref groups observed
                           in next 1 ([single] ++ rest) results elided
                         (True, _) ->
                           let tasks = concat groups ++ [Collect (length groups) Every]
                               elided = countPushElided basic fields ref groups observed
                           in next (1 + sum (map length groups)) (tasks ++ rest) results elided
                         _ ->
                           let tasks = Push basic : concat groups ++ [Collect (1 + length groups) Every]
                               expanded = countExpansion basic fields ref groups observed
                           in next (2 + sum (map length groups)) (tasks ++ rest) results expanded
        Eval _ _ _ -> finish fuel (Left "unsupported non-object schema") observed
  where
    (cached, depthFallback, prepared) = memoBefore task (settleMemo results memo)
    -- Count ONLY newly built prefixes, including Branch-selected tasks. The
    -- inherited rest list is never scanned. Fuel still decrements once for
    -- each actual dispatched task, including every completed memo hit.
    next added tasks values observed = observed `seq`
      run cert defs (fuel - 1) tasks values (memoAdvance added prepared) observed

propertyTasks :: DisCert -> [(String, JVal)] -> Int -> [(String, JVal)] -> JVal -> [[Task]]
propertyTasks cert defs depth fields (JObj values) = case lookup "properties" fields of
  Just (JObj properties) ->
    [[childEval cert defs depth schema value] | (key, schema) <- properties, Just value <- [lookup key values]]
  _ -> []
propertyTasks _ _ _ _ _ = []

arrayTasks :: DisCert -> [(String, JVal)] -> Int -> [(String, JVal)] -> JVal -> [[Task]]
arrayTasks cert defs depth fields (JArr values) = case lookup "items" fields of
  Just schema -> [[childEval cert defs depth schema value] | value <- values]
  _ -> []
arrayTasks _ _ _ _ _ = []

applicators :: DisCert -> [(String, JVal)] -> Int -> [(String, JVal)] -> JVal -> [[Task]]
applicators cert defs depth fields doc = concatMap group fields ++ conditional
  where
    group (key, JArr schemas) | key `elem` ["allOf", "oneOf"] =
      [map (\s -> childEval cert defs depth s doc) schemas ++ [Collect (length schemas) (if key == "oneOf" then ExactlyOne else Every)]]
    group ("not", schema) = [[childEval cert defs depth schema doc, Negate]]
    group _ = []
    conditional = case lookup "if" fields of
      Just condition -> [[childEval cert defs depth condition doc, Branch depth (lookup "then" fields) (lookup "else" fields) doc]]
      Nothing -> []

assertions :: [(String, JVal)] -> JVal -> Either String Bool
assertions fields doc = and <$> mapM check fields
  where
    check ("type", JStr name) = pure (case (name, doc) of
      ("object", JObj _) -> True
      ("array", JArr _) -> True
      ("string", JStr _) -> True
      ("boolean", JBool _) -> True
      ("integer", JNum raw) -> either (const False) ((== 1) . denominator) (number raw)
      _ -> False)
    check ("const", value) = pure (equal value doc)
    check ("enum", JArr values) = pure (any (`equal` doc) values)
    check ("required", JArr names) = pure (case doc of
      JObj values -> all (\name -> case name of JStr key -> key `elem` map fst values; _ -> False) names
      _ -> True)
    check ("additionalProperties", JBool False) = pure (case doc of
      JObj values -> let properties = case lookup "properties" fields of Just (JObj ps) -> map fst ps; _ -> []
                     in all ((`elem` properties) . fst) values
      _ -> True)
    check ("uniqueItems", JBool True) = pure (case doc of JArr values -> distinct values; _ -> True)
    check ("minItems", n) = pure (case doc of JArr values -> maybe False (fromIntegral (length values) >=) (num n); _ -> True)
    check ("minLength", n) = pure (case doc of JStr value -> maybe False (fromIntegral (length value) >=) (num n); _ -> True)
    check ("minimum", n) = pure (case doc of JNum _ -> maybe False id ((>=) <$> num doc <*> num n); _ -> True)
    check ("maximum", n) = pure (case doc of JNum _ -> maybe False id ((<=) <$> num doc <*> num n); _ -> True)
    check ("pattern", JStr pattern') = pure (case doc of JStr value -> matches pattern' value; _ -> True)
    check _ = pure True -- preflight has already refused every unknown keyword

object :: JVal -> Either String [(String, JVal)]
object (JObj fields) = Right fields
object _ = Left "expected schema object"
array :: JVal -> Either String [JVal]
array (JArr values) = Right values
array _ = Left "expected schema array"
string :: JVal -> Either String String
string (JStr value) = Right value
string _ = Left "expected schema string"
numeric :: JVal -> Either String Rational
numeric (JNum raw) = number raw
numeric _ = Left "expected schema number"
num :: JVal -> Maybe Rational
num value = either (const Nothing) Just (numeric value)

-- Match the protected WholeSchema's json.loads numeric model: integer tokens
-- are arbitrary precision; decimal/exponent tokens are binary64. Comparing
-- their exact resulting rationals keeps booleans distinct from numbers.
number :: String -> Either String Rational
number raw
  | length raw > 512 = Left "numeric text bound exceeded"
  | otherwise = do
      let (sign, body) = case raw of '-' : minusBody -> (-1, minusBody); _ -> (1, raw)
          (whole, rest) = span digit body
          (fraction, exponentPart) = case rest of '.' : more -> let (ds, rest') = span digit more in (ds, rest'); _ -> ("", rest)
          validWhole = whole == "0" || (not (null whole) && take 1 whole /= "0")
          validFraction = case rest of '.' : _ -> not (null fraction); _ -> True
      exponent' <- case exponentPart of
        [] -> Right 0
        e : more | e `elem` "eE" -> let (s, ds) = case more of '-' : xs -> (-1, xs); '+' : xs -> (1, xs); _ -> (1, more)
                    in if not (null ds) && all digit ds && length ds <= 4 then Right (s * decimal ds) else Left "invalid/bounded exponent"
        _ -> Left "invalid JSON number"
      if not validWhole || not validFraction || abs exponent' > 4096
        then Left "invalid/bounded JSON number"
        else if any (`elem` ".eE") raw
          then case readMaybe raw :: Maybe Double of
            Just value | not (isInfinite value || isNaN value) -> Right (toRational value)
            _ -> Left "nonfinite/unsupported binary64 JSON number"
          else Right ((sign * decimal whole) % 1)
  where
    decimal :: String -> Integer
    decimal = strictLeft (\n c -> 10 * n + fromIntegral (ord c - ord '0')) 0

-- | Total strict left fold (replaces the former bare qualified strict fold).
-- Explicit strict recursion with complete '[]' / '(:)' patterns;
-- values are byte-identical on every input.
strictLeft :: (b -> a -> b) -> b -> [a] -> b
strictLeft f = go
  where
    go acc [] = acc
    go acc (x : rest) =
      let acc' = f acc x
      in acc' `seq` go acc' rest

equal :: JVal -> JVal -> Bool
equal (JNum a) (JNum b) = number a == number b
equal (JObj a) (JObj b) = let x = sortOn fst a; y = sortOn fst b
  in map fst x == map fst y && and (zipWith (\(_, v) (_, w) -> equal v w) x y)
equal (JArr a) (JArr b) = length a == length b && and (zipWith equal a b)
equal a b = a == b

distinct :: [JVal] -> Bool
distinct [] = True
distinct (value : rest) = not (any (equal value) rest) && distinct rest

patterns :: [String]
patterns = ["^([0-9a-f]{2})*$", "^[0-9a-f]{8}$", "^[0-9a-f]{16}$", "^[0-9a-f]{32}$",
  "^(0|-?[1-9][0-9]*)$", "^(0|[1-9][0-9]*)$", repPattern]

repPattern :: String
repPattern = "^(lifted|unlifted|boxed|int|int8|int16|int32|int64|word|word8|word16|word32|word64|addr|float|double|vec:(0|[1-9][0-9]*):(int8|int16|int32|int64|word8|word16|word32|word64|float|double))$"

digit :: Char -> Bool
digit c = c >= '0' && c <= '9'
natural :: String -> Bool
natural "0" = True
natural (c : rest) = c >= '1' && c <= '9' && all digit rest
natural [] = False

-- jsonschema's Python re.search treats $ as before ONE final LF as well as
-- end-of-string. Preserve that structural behavior; canonical/semantic checks
-- may reject the same document for other reasons.
matches :: String -> String -> Bool
matches pattern' source = test source || case reverse source of '\n' : rest -> test (reverse rest); _ -> False
  where
    test value
      | pattern' == "^([0-9a-f]{2})*$" = even (length value) && all hex value
      | pattern' == "^[0-9a-f]{8}$" = length value == 8 && all hex value
      | pattern' == "^[0-9a-f]{16}$" = length value == 16 && all hex value
      | pattern' == "^[0-9a-f]{32}$" = length value == 32 && all hex value
      | pattern' == "^(0|-?[1-9][0-9]*)$" = natural value || case value of '-' : rest -> rest /= "0" && natural rest; _ -> False
      | pattern' == "^(0|[1-9][0-9]*)$" = natural value
      | pattern' == repPattern = value `elem` scalar || case splitColon value of ["vec", n, rep] -> natural n && rep `elem` lanes; _ -> False
      | otherwise = False
    hex c = digit c || c >= 'a' && c <= 'f'
    scalar = ["lifted", "unlifted", "boxed", "int", "int8", "int16", "int32", "int64", "word", "word8", "word16", "word32", "word64", "addr", "float", "double"]
    lanes = ["int8", "int16", "int32", "int64", "word8", "word16", "word32", "word64", "float", "double"]
    splitColon value = case break (== ':') value of (part, ':' : rest) -> part : splitColon rest; (part, _) -> [part]
