-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Goal29 single-word non-tail frame projection at @native-plan-v1.11@.
--
-- This is the first consumer of the frozen source-shape matcher
-- 'IntNonTailCallShape': one worker payload owns TWO Haskell-planned
-- bodies (entry plus symbolic @return_point@ resume), NOT a
-- return-only pair. The matcher admits the source shape; the final
-- callee @Info@ (FUNCTION, arity 1, one word, no refs) arrives
-- through the caller-supplied full-identity entry-map lookup, exactly
-- like the v1.5 tail-call lane. Supplied hashes assert provenance;
-- this module does not hash inputs.
--
-- Haskell owns both bodies, the capture layout, physical locals, and
-- control. The Java replay adapter only mechanically binds the fresh
-- resume block label, builds the supplied descriptor, and replays the
-- checked ops: it never calls @Codegen.returnBlock@ lowering for the
-- resume and never guesses locals from reference material. The RTS
-- ABI is unchanged.
--
-- Wire form: one @non-tail-call-frame-v1@ payload holding the two
-- canonical @Plan@ JSON objects (@entry@ plus @resume@, keys sorted)
-- sharing worker, method, hashes, and the v1.11 admission. Per-body
-- 'PlanModel.validatePlan' plus the pair linkage below must pass
-- before any replay.
module IntNonTailCallFrame
  ( NonTailCallPlan (..)
  , frameKind
  , frameEntryLabel
  , frameResumeLabel
  , frameReserveWords
  , frameReserveRefs
  , frameReturnContinue
  , frameReturnDone
  , projectIntNonTailCallFrame
  , validateNonTailCallPlan
  , encodeNonTailCallPlan
  , decodeNonTailCallPlan
  ) where

import Control.Monad (unless)
import Data.List (nub, sort)
import IntNonTailCallShape (IntNonTailCallFacts (..), matchIntNonTailCallShape)
import Jstg.Ast
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV111)
import PlanModel

-- | The two planned bodies plus their shared headers. @fCallee@ is the
-- resolved final callee binding carried inside @fEntry@.
data NonTailCallPlan = NonTailCallPlan
  { fWorker :: WorkerIdent
  , fMethod :: MethodRef
  , fDocHash :: String
  , fSrcHash :: String
  , fCallee :: TargetBinding
  , fEntry :: Plan
  , fResume :: Plan
  , fAdmission :: Admission
  } deriving (Eq, Show)

-- | Exact wrapper @kind@ literal.
frameKind :: String
frameKind = "non-tail-call-frame-v1"

-- | Frozen symbolic body labels. The Java adapter binds both to fresh
-- block labels at replay: @entry@ to the method entry block and
-- @return_point@ to the fresh symbolic RETURN_POINT block. The
-- Haskell side never emits raw block indices.
frameEntryLabel :: String
frameEntryLabel = "entry"

-- | Frozen symbolic resume label shared by the entry
-- @resume_info@ reference and the resume body lead label.
frameResumeLabel :: String
frameResumeLabel = "return_point"

-- | Frozen @reserve@ request: one word slot (saved x) plus one
-- reference slot (the resume Info), issued BEFORE any push, bank, or
-- next mutation. Failure returns @reserveFailed()@ immediately with
-- no frame or transfer mutation.
frameReserveWords :: Int
frameReserveWords = 1

-- | Frozen reference half of the @reserve@ request.
frameReserveRefs :: Int
frameReserveRefs = 1

-- | Frozen CONTINUE status returned by the entry transfer.
frameReturnContinue :: Integer
frameReturnContinue = 0

-- | Frozen RETURN status returned by the resume body (one word
-- result rides the bank).
frameReturnDone :: Integer
frameReturnDone = 2

boundedName :: String -> Bool
boundedName [] = False
boundedName value = length (take 1048577 value) <= 1048576

canonicalMethod :: String -> Bool
canonicalMethod ('b' : digits) = not (null digits)
  && length (take 11 digits) <= 10 && all (\c -> c >= '0' && c <= '9') digits
  && (digits == "0" || take 1 digits /= "0")
  && (length digits < 10 || digits <= "2147483647")
canonicalMethod _ = False

bankLabel :: String -> Bool
bankLabel ('b' : digits@(first : _)) =
  length (take 11 digits) <= 10 && all (\c -> c >= '0' && c <= '9') digits
    && (digits == "0" || first /= '0')
    && (length digits < 10 || digits <= "2147483647")
bankLabel _ = False

-- | The resolved callee must agree with every field of the original
-- App identity, then satisfy the same recorded-shape rules as the
-- v1.5 tail target (canonical bank label under the caller owner,
-- @owner.class@ entry, caller unit\/module) plus non-selfhood in
-- both method and worker identity. Cross-module callees refuse here:
-- the frozen entry uses the own-module info-table load.
checkCallee :: MethodSpec -> AstIdent -> TargetBinding -> Either String ()
checkCallee method identity target = do
  unless (tbEntity target == "binding" && identEntity identity == BindingEntity
      && Just (tbUnit target) == identUnit identity
      && Just (tbModule target) == identModule identity
      && tbName target == identName identity && tbNs target == identNamespace identity
      && tbParent target == identParent identity && tbOrd target == identOrdinal identity)
    (Left "resolved callee does not match every original App identity field")
  unless (tbParent target == Nothing && tbNs target == "v"
      && mOwner (tbMethod target) == msOwner method && bankLabel (mName (tbMethod target))
      && mName (tbMethod target) /= msName method
      && tbClassEntry target == msOwner method ++ ".class")
    (Left "resolved callee owner, canonical bank label or recorded class mismatch")

-- | Exact frozen entry body. Reads x\/y from the word bank, reserves
-- (1,1) first with immediate reserve-failed return, then pushes saved
-- x, pushes the bound resume Info, writes bank w0 = y, transfers to
-- the exact callee, and returns CONTINUE 0.
entryCode :: TargetBinding -> [Op]
entryCode target =
  [ OLabel frameEntryLabel [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  , OALoad 1, OGetField, OLdcInt 1, OLALoad, OLStore 4
  , OALoad 1, OLdcInt 1, OLdcInt 1, OReserve frameReserveWords frameReserveRefs
  , OIfeq "reserve_failed"
  , OGoto "entry_ok"
  , OLabel "reserve_failed" [0, 1, 2, 4]
  , OALoad 1, OReserveFailed, OIReturn
  , OLabel "entry_ok" [0, 1, 2, 4]
  , OALoad 1, OLLoad 2, OPushW
  , OALoad 1, OALoad 0, OResumeInfo frameResumeLabel, OPushInfo
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore
  , OALoad 1, OALoad 0, OGetCalleeInfo target, OPutNext
  , OLdcInt frameReturnContinue, OIReturn ]

-- | Exact frozen resume body. Pops the return Info, pops saved x,
-- reads bank w0 (the call result), adds, writes bank w0, and returns
-- RETURN 2.
resumeCode :: [Op]
resumeCode =
  [ OLabel frameResumeLabel [0, 1]
  , OALoad 1, OPopInfo
  , OALoad 1, OPopW, OLStore 2
  , OALoad 1, OGetField, OLdcInt 0, OLALoad
  , OLLoad 2, OLAdd
  , OLStore 6
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore
  , OLdcInt frameReturnDone, OIReturn ]

-- | Strict original-source projection: the frozen matcher admits the
-- worker shape, the caller-supplied entry-map lookup resolves the
-- final callee, and both frozen bodies are built verbatim. No Auto
-- import, target discovery, name whitelist, callee inlining,
-- allocation, generalized frame, or fallback lives here.
projectIntNonTailCallFrame :: WantedWorker -> MethodSpec -> String -> String
  -> (AstIdent -> Either String TargetBinding) -> AstDoc -> Either String NonTailCallPlan
projectIntNonTailCallFrame wanted method docHash sourceHash resolve doc = do
  let worker = WorkerIdent (wwUnit wanted) (wwModule wanted) (wwName wanted) (wwNs wanted)
  admission <- emitAdmissionV111 worker docHash sourceHash
  unless (wwNs wanted == "v") (Left "wanted namespace must be v")
  unless (boundedName (wwUnit wanted) && boundedName (wwModule wanted)
      && boundedName (wwName wanted)) (Left "wanted identity has an unbounded field")
  unless (astVersion doc == "2.2-draft" && astUnit doc == wwUnit wanted
      && astModule doc == wwModule wanted) (Left "document identity/version differs")
  unless (msBankX method == 0 && msBankY method == 1) (Left "banks must be exactly X0/Y1")
  unless (msOwner method == "hs/" ++ wwUnit wanted ++ "/"
      ++ map (\c -> if c == '.' then '/' else c) (wwModule wanted))
    (Left "method owner differs from exact worker unit/module law")
  unless (canonicalMethod (msName method)) (Left "method must be canonical b<label>")
  facts <- matchIntNonTailCallShape wanted doc
  target <- case resolve (calleeIdentity facts) of
    Left why -> Left ("callee lookup refused: " ++ why)
    Right found -> Right found
  checkCallee method (calleeIdentity facts) target
  let bound = MethodRef (msOwner method) (msName method)
      entry = Plan worker bound docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
        (entryCode target) admission
      resume = Plan worker bound docHash sourceHash
        exactReserved [SlotDecl 2 2 TyLong, SlotDecl 6 2 TyLong]
        resumeCode admission
      plan = NonTailCallPlan worker bound docHash sourceHash target entry resume admission
  validateNonTailCallPlan plan
  Right plan

-- | Pair linkage plus per-body validation. Shared worker, method,
-- hashes, and admission across both bodies; v1.11 gate; exactly one
-- callee binding in the entry equal to @fCallee@; the entry resume
-- reference equals the resume lead label. Runs after per-body
-- 'validatePlan', which already locks both frozen sequences.
validateNonTailCallPlan :: NonTailCallPlan -> Either String ()
validateNonTailCallPlan plan = do
  let admission = fAdmission plan
  unless (aGate admission == planGateV111) (Left "frame admission gate is not native-plan-v1.11")
  unless (aWorker admission == fWorker plan) (Left "frame admission worker differs")
  unless (aDocHash admission == fDocHash plan && aSrcHash admission == fSrcHash plan)
    (Left "frame admission hashes differ")
  mapM_ (checkHalf (fWorker plan) (fMethod plan)
    (fDocHash plan) (fSrcHash plan) admission) [fEntry plan, fResume plan]
  case [tb | OGetCalleeInfo tb <- pCode (fEntry plan)] of
    [found] ->
      unless (found == fCallee plan) (Left "frame entry callee differs from resolved callee")
    _ -> Left "frame entry has not exactly one callee binding"
  unless (null [() | OGetCalleeInfo _ <- pCode (fResume plan)])
    (Left "frame resume carries a callee binding")
  case pCode (fResume plan) of
    (OLabel resumeLead _ : _) ->
      case [name | OResumeInfo name <- pCode (fEntry plan)] of
        [reference] -> unless (reference == resumeLead)
          (Left "frame entry resume reference differs from resume lead label")
        _ -> Left "frame entry has not exactly one resume reference"
    _ -> Left "frame resume does not lead with a label"
  validatePlan (fEntry plan)
  validatePlan (fResume plan)
  where
    checkHalf worker bound docHash sourceHash admission half = do
      unless (pWorker half == worker) (Left "frame body worker differs")
      unless (pMethod half == bound) (Left "frame body method differs")
      unless (pDocHash half == docHash && pSrcHash half == sourceHash)
        (Left "frame body hashes differ")
      unless (pAdmission half == admission) (Left "frame body admission differs")

-- | Canonical wrapper JSON text. Key order is sorted by
-- construction (@entry@, @kind@, @resume@); both halves are
-- canonical 'encodePlan' outputs.
encodeNonTailCallPlan :: NonTailCallPlan -> String
encodeNonTailCallPlan plan =
  "{\"entry\":" ++ encodePlan (fEntry plan)
    ++ ",\"kind\":\"" ++ frameKind
    ++ "\",\"resume\":" ++ encodePlan (fResume plan) ++ "}"

-- | Strict wrapper decode: exact keys, exact kind, both halves via
-- 'decodePlan', then full pair linkage. Anything else refuses.
decodeNonTailCallPlan :: JVal -> Either String NonTailCallPlan
decodeNonTailCallPlan val = do
  kvs <- case val of
    JObj entries -> Right entries
    _ -> Left "expected object for non-tail-call frame"
  let names = map fst kvs
  unless (length (nub names) == length names) (Left "duplicated key in frame wrapper")
  unless (sort names == ["entry", "kind", "resume"]) (Left "key mismatch in frame wrapper")
  entry <- case lookup "entry" kvs of
    Just found -> decodePlan found
    Nothing -> Left "missing field: entry"
  case lookup "kind" kvs of
    Just (JStr found) ->
      unless (found == frameKind) (Left "frame kind mismatch")
    _ -> Left "frame kind is not a string"
  resume <- case lookup "resume" kvs of
    Just found -> decodePlan found
    Nothing -> Left "missing field: resume"
  callee <- case [tb | OGetCalleeInfo tb <- pCode entry] of
    [found] -> Right found
    _ -> Left "frame entry has not exactly one callee binding"
  let plan = NonTailCallPlan (pWorker entry) (pMethod entry)
        (pDocHash entry) (pSrcHash entry) callee entry resume (pAdmission entry)
  validateNonTailCallPlan plan
  Right plan
