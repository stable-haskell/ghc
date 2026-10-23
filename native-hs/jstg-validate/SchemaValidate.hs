-- SPDX-License-Identifier: Apache-2.0
-- | Closed structural checker for schemas/jstg-v2.schema.json, SHA256
-- 28acda00391db9e195c5201fa640b32a423f1b4690c31374768de2cac6cffb11.
-- The caller binds those exact schema bytes before passing the parsed schema
-- first, then the document. This module does not hash bytes, check canonical
-- JSON, validate the profile/header contract, or implement semantic V3--V9.
-- Unsupported schema constructs and resource limits refuse with Uncovered.
module SchemaValidate
  ( validateSchema
  , validateSchemaWithStats
  , validateBootSchema
  , validateBootSchemaWithStats
  , SchemaStats (..)
  , SchemaPhase (..)
  ) where

import Data.Char (ord)
import Data.List (isPrefixOf, nub, sortOn)
import Data.Ratio ((%), denominator)
import Jstg.Json (JVal (..))
import Text.Read (readMaybe)
import Validate (Verdict (..))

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
            (result, observed) = run defs 2000000 [Eval 0 schema doc] [] emptyMemo started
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
-- caller-bound 28acda00. No schema/doc paths, pending worklists or document subtrees are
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
        ,("properties", JObj [("binder", schemaRef "binder"), ("rhs", schemaRef "rhs")])])])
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

boundedFuel :: Int -> JVal -> Either String ()
boundedFuel limit root = walk limit [(0 :: Int, root)]
  where
    walk :: Int -> [(Int, JVal)] -> Either String ()
    walk _ [] = Right ()
    walk fuel ((depth, value) : rest)
      | fuel <= 0 || depth > 4096 = Left "input node/depth bound exceeded"
      | otherwise = case value of
          JObj fields
            | length fields /= length (nub (map fst fields)) -> Left "duplicate JSON keys require canonical-reader rejection"
            | any (badString . fst) fields -> Left "object key exceeds string/scalar bound"
            | otherwise -> next (map snd fields)
          JArr values -> next values
          JStr value' | badString value' -> Left "string exceeds string/scalar bound"
          JNum raw -> number raw >> walk (fuel - 1) rest
          _ -> walk (fuel - 1) rest
      where
        next children = walk (fuel - 1) (map (\x -> (depth + 1, x)) children ++ rest)
    badString value = length value > 1048576 || any (\c -> ord c >= 0xd800 && ord c <= 0xdfff) value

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

run :: [(String, JVal)] -> Int -> [Task] -> [Bool] -> MemoState -> Counters -> (Either String Bool, Counters)
run _ fuel [] [result] memo counters =
  settleMemo [result] memo `seq` finish fuel (Right result) (settlePairs [result] counters)
run _ fuel [] _ memo counters =
  settleMemo [] memo `seq` finish fuel (Left "invalid evaluation stack") (settlePairs [] counters)
run defs fuel (task : rest) results memo counters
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
            Just schema -> next 1 (Eval (depth + 1) schema doc : rest) more (countBranch observed)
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
                | otherwise ->
                    let children = propertyTasks depth fields doc ++ arrayTasks depth fields doc
                        ref = case lookup "$ref" fields of
                          Just (JStr name) -> maybe [] (\s -> [[Eval (depth + 1) s doc]]) (lookup (drop 8 name) defs)
                          _ -> []
                        groups = ref ++ children ++ applicators depth fields doc
                        tasks = Push basic : concat groups ++ [Collect (1 + length groups) Every]
                        expanded = countExpansion basic fields ref groups observed
                    in next (2 + sum (map length groups)) (tasks ++ rest) results expanded
        Eval _ _ _ -> finish fuel (Left "unsupported non-object schema") observed
  where
    (cached, depthFallback, prepared) = memoBefore task (settleMemo results memo)
    -- Count ONLY newly built prefixes, including Branch-selected tasks. The
    -- inherited rest list is never scanned. Fuel still decrements once for
    -- each actual dispatched task, including every completed memo hit.
    next added tasks values observed = observed `seq`
      run defs (fuel - 1) tasks values (memoAdvance added prepared) observed

propertyTasks :: Int -> [(String, JVal)] -> JVal -> [[Task]]
propertyTasks depth fields (JObj values) = case lookup "properties" fields of
  Just (JObj properties) -> [[Eval (depth + 1) schema value] | (key, schema) <- properties, Just value <- [lookup key values]]
  _ -> []
propertyTasks _ _ _ = []

arrayTasks :: Int -> [(String, JVal)] -> JVal -> [[Task]]
arrayTasks depth fields (JArr values) = case lookup "items" fields of
  Just schema -> [[Eval (depth + 1) schema value] | value <- values]
  _ -> []
arrayTasks _ _ _ = []

applicators :: Int -> [(String, JVal)] -> JVal -> [[Task]]
applicators depth fields doc = concatMap group fields ++ conditional
  where
    group (key, JArr schemas) | key `elem` ["allOf", "oneOf"] =
      [map (\s -> Eval (depth + 1) s doc) schemas ++ [Collect (length schemas) (if key == "oneOf" then ExactlyOne else Every)]]
    group ("not", schema) = [[Eval (depth + 1) schema doc, Negate]]
    group _ = []
    conditional = case lookup "if" fields of
      Just condition -> [[Eval (depth + 1) condition doc, Branch depth (lookup "then" fields) (lookup "else" fields) doc]]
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
          (fraction, exponentPart) = case rest of '.' : more -> let (ds, tail') = span digit more in (ds, tail'); _ -> ("", rest)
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
    decimal = foldl (\n c -> 10 * n + fromIntegral (ord c - ord '0')) 0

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
