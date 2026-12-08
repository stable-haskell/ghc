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
  , InfoDescriptor (..)
  , frameKind
  , frameEntryLabel
  , frameResumeLabel
  , frameReserveWords
  , frameReserveRefs
  , frameReturnContinue
  , frameReturnDone
  , entryInfoDescriptor
  , resumeInfoDescriptor
  , projectIntNonTailCallFrame
  , validateNonTailCallPlan
  , encodeNonTailCallPlan
  , encodeNonTailCallPlanBuilder
  , decodeNonTailCallPlan
  , encodeInfoDescriptor
  , encodeInfoDescriptorBuilder
  , decodeInfoDescriptor
  , hasNoDupsOn
  ) where

import Control.Monad (unless)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import IntNonTailCallShape (IntNonTailCallFacts (..), matchIntNonTailCallShape)
import Jstg.Ast
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanLower (emitAdmissionV111)
import PlanModel

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
-- See Note [B3 Native Plan Int64 Perf] in Int64Arithmetic.
hasNoDupsOn :: Ord a => [a] -> Bool
hasNoDupsOn = go Set.empty
  where
    go _ [] = True
    go seen (x : xs)
      | x `Set.member` seen = False
      | otherwise = let seen' = Set.insert x seen in seen' `seq` go seen' xs

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
encodeNonTailCallPlanBuilder :: NonTailCallPlan -> ShowS
encodeNonTailCallPlanBuilder plan =
  ("{\"entry\":" ++)
    . (encodePlan (fEntry plan) ++)
    . (",\"entry_info\":" ++)
    . (encodeInfoDescriptor (fEntryInfo plan) ++)
    . (",\"kind\":\"" ++)
    . (frameKind ++)
    . ("\",\"resume\":" ++)
    . (encodePlan (fResume plan) ++)
    . (",\"resume_info\":" ++)
    . (encodeInfoDescriptor (fResumeInfo plan) ++)
    . ("}" ++)

-- See Note [B3 Plan Int Arith Perf] in IntArithmetic.
encodeInfoDescriptorBuilder :: InfoDescriptor -> ShowS
encodeInfoDescriptorBuilder d =
  ("{\"arity\":" ++)
    . shows (idArity d)
    . (",\"kind\":\"" ++)
    . (idKind d ++)
    . ("\",\"refs\":" ++)
    . shows (idRefs d)
    . (",\"saved_refs\":" ++)
    . shows (idSavedRefs d)
    . (",\"saved_words\":" ++)
    . shows (idSavedWords d)
    . (",\"words\":" ++)
    . shows (idWords d)
    . ("}" ++)

-- | The two planned bodies plus their shared headers. @fCallee@ is the
-- resolved final callee binding carried inside @fEntry@.
data NonTailCallPlan = NonTailCallPlan
  { fWorker :: WorkerIdent
  , fMethod :: MethodRef
  , fDocHash :: String
  , fSrcHash :: String
  , fCallee :: TargetBinding
  , fEntry :: Plan
  , fEntryInfo :: InfoDescriptor
  , fResume :: Plan
  , fResumeInfo :: InfoDescriptor
  , fAdmission :: Admission
  } deriving (Eq, Show)

-- | Haskell-owned Info descriptor (Goal29 v1.11 amendment): the exact
-- RTS @Info@ the Java side must build for each planned body, attested
-- by the producer and bound by the consumer -- never inferred from
-- roles, op shapes, or the @(Fiber)I@ method descriptor (that text is
-- the block method signature, not Info metadata, and stays unchanged).
-- @idWords@\/@idRefs@ are the incoming lane counts (@wordArgs@\/
-- @refArgs@); @idSavedWords@\/@idSavedRefs@ are the frame slots the
-- return point preserves, excluding the Info itself. The extra return
-- Info reference (one ref) is accounted by the frozen @reserve@
-- request, reserved separately from either descriptor.
data InfoDescriptor = InfoDescriptor
  { idKind :: String
  , idArity :: Int
  , idWords :: Int
  , idRefs :: Int
  , idSavedWords :: Int
  , idSavedRefs :: Int
  } deriving (Eq, Show)

-- | Frozen entry descriptor: @FUNCTION@, arity 2, two incoming words
-- (x, y), no refs, no saved frame slots.
entryInfoDescriptor :: InfoDescriptor
entryInfoDescriptor = InfoDescriptor "FUNCTION" 2 2 0 0 0

-- | Frozen resume descriptor: @RETURN_POINT@, arity 1, one incoming
-- word (the call result), no incoming refs, one saved word (x), no
-- saved refs.
resumeInfoDescriptor :: InfoDescriptor
resumeInfoDescriptor = InfoDescriptor "RETURN_POINT" 1 1 0 1 0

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

-- See Note [B3 Native Plan Int64 Perf] in Int64Arithmetic.
canonicalMethod :: String -> Bool
canonicalMethod ('b' : digits) = case digits of
  "0" -> True
  (first : _) -> first >= '1' && first <= '9' && withinBounds (countDigits 0 digits)
  [] -> False
  where
    -- Single strict pass fusing the old bounded @length . take 11@ +
    -- @all@ + @length@ traversals: counts ASCII digits, saturating
    -- above 10, so longer or non-digit tails refuse in one pass.
    countDigits :: Int -> String -> Int
    countDigits n [] = n
    countDigits n (c : rest)
      | n > 10 = n
      | c < '0' || c > '9' = 11
      | otherwise = let n' = n + 1 in n' `seq` countDigits n' rest
    withinBounds :: Int -> Bool
    withinBounds n = n <= 10 && (n < 10 || digits <= "2147483647")
canonicalMethod _ = False

-- See Note [B3 Native Plan Int64 Perf] in Int64Arithmetic.
-- Single strict pass fusing the old bounded @length . take 11@ +
-- @all@ + @length@ bank-label checks: counts ASCII digits,
-- saturating above 10, keeping the @"0"@, leading-zero and
-- @"2147483647"@ verdicts byte-identical.
bankLabel :: String -> Bool
bankLabel ('b' : digits) = case digits of
  "0" -> True
  (first : _) -> first >= '1' && first <= '9' && withinBounds (countDigits 0 digits)
  [] -> False
  where
    countDigits :: Int -> String -> Int
    countDigits n [] = n
    countDigits n (c : rest)
      | n > 10 = n
      | c < '0' || c > '9' = 11
      | otherwise = let n' = n + 1 in n' `seq` countDigits n' rest
    withinBounds :: Int -> Bool
    withinBounds n = n <= 10 && (n < 10 || digits <= "2147483647")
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
      plan = NonTailCallPlan worker bound docHash sourceHash target
        entry entryInfoDescriptor resume resumeInfoDescriptor admission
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
  unless (fEntryInfo plan == entryInfoDescriptor)
    (Left "frame entry info descriptor differs from frozen FUNCTION arity2/W2/R0")
  unless (fResumeInfo plan == resumeInfoDescriptor)
    (Left "frame resume info descriptor differs from frozen RETURN_POINT incomingW1/R0 savedW1/R0")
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
-- construction (@entry@, @entry_info@, @kind@, @resume@,
-- @resume_info@); both halves are canonical 'encodePlan' outputs and
-- both descriptors are canonical 'encodeInfoDescriptor' outputs.
encodeNonTailCallPlan :: NonTailCallPlan -> String
encodeNonTailCallPlan plan = encodeNonTailCallPlanBuilder plan ""

-- | Strict wrapper decode: exact keys, exact kind, both halves via
-- 'decodePlan', both descriptors via 'decodeInfoDescriptor', then
-- full pair linkage (which pins both descriptors to their frozen
-- values). Anything else refuses.
decodeNonTailCallPlan :: JVal -> Either String NonTailCallPlan
decodeNonTailCallPlan val = do
  kvs <- case val of
    JObj entries -> Right entries
    _ -> Left "expected object for non-tail-call frame"
  let names = map fst kvs
      nameSet = Set.fromList names
      kvsMap = Map.fromList kvs
  unless (hasNoDupsOn names) (Left "duplicated key in frame wrapper")
  unless (nameSet == Set.fromList ["entry", "entry_info", "kind", "resume", "resume_info"])
    (Left "key mismatch in frame wrapper")
  entry <- case Map.lookup "entry" kvsMap of
    Just found -> decodePlan found
    Nothing -> Left "missing field: entry"
  entryInfo <- case Map.lookup "entry_info" kvsMap of
    Just found -> decodeInfoDescriptor "frame.entry_info" found
    Nothing -> Left "missing field: entry_info"
  case Map.lookup "kind" kvsMap of
    Just (JStr found) ->
      unless (found == frameKind) (Left "frame kind mismatch")
    _ -> Left "frame kind is not a string"
  resume <- case Map.lookup "resume" kvsMap of
    Just found -> decodePlan found
    Nothing -> Left "missing field: resume"
  resumeInfo <- case Map.lookup "resume_info" kvsMap of
    Just found -> decodeInfoDescriptor "frame.resume_info" found
    Nothing -> Left "missing field: resume_info"
  callee <- case [tb | OGetCalleeInfo tb <- pCode entry] of
    [found] -> Right found
    _ -> Left "frame entry has not exactly one callee binding"
  let plan = NonTailCallPlan (pWorker entry) (pMethod entry)
        (pDocHash entry) (pSrcHash entry) callee entry entryInfo
        resume resumeInfo (pAdmission entry)
  validateNonTailCallPlan plan
  Right plan

-- | Canonical descriptor JSON text. Key order is sorted by
-- construction (@arity@, @kind@, @refs@, @saved_refs@,
-- @saved_words@, @words@); every count renders as a bare integer.
encodeInfoDescriptor :: InfoDescriptor -> String
encodeInfoDescriptor d = encodeInfoDescriptorBuilder d ""

-- | Strict descriptor decode: exact keys, exact kind text, and every
-- count range-checked (0..64) BEFORE narrowing to @Int@, so negative
-- and oversized wire values refuse here rather than wrapping. The
-- frozen field values themselves are pinned by
-- 'validateNonTailCallPlan', not here: decode admits any
-- well-formed descriptor and validation refuses mutation.
decodeInfoDescriptor :: String -> JVal -> Either String InfoDescriptor
decodeInfoDescriptor ctx val = do
  kvs <- case val of
    JObj entries -> Right entries
    _ -> Left ("expected object at " ++ ctx)
  let names = map fst kvs
      nameSet = Set.fromList names
      kvsMap = Map.fromList kvs
  unless (hasNoDupsOn names) (Left ("duplicated key at " ++ ctx))
  unless (nameSet == Set.fromList ["arity", "kind", "refs", "saved_refs", "saved_words", "words"])
    (Left ("key mismatch at " ++ ctx))
  kind <- case Map.lookup "kind" kvsMap of
    Just (JStr found)
      | found == "FUNCTION" || found == "RETURN_POINT" -> Right found
      | otherwise -> Left ("unknown info kind at " ++ ctx)
    _ -> Left ("info kind is not a string at " ++ ctx)
  arity <- decodeInfoCount (ctx ++ ".arity") kvsMap "arity"
  wordCount <- decodeInfoCount (ctx ++ ".words") kvsMap "words"
  refCount <- decodeInfoCount (ctx ++ ".refs") kvsMap "refs"
  savedWords <- decodeInfoCount (ctx ++ ".saved_words") kvsMap "saved_words"
  savedRefs <- decodeInfoCount (ctx ++ ".saved_refs") kvsMap "saved_refs"
  Right (InfoDescriptor kind arity wordCount refCount savedWords savedRefs)

-- | One bounded descriptor count: plain JSON integer syntax, then the
-- 0..64 frame-scale range check on @Integer@ BEFORE 'fromInteger',
-- so negative or 2^64-scale wire values refuse instead of narrowing.
decodeInfoCount :: String -> Map.Map String JVal -> String -> Either String Int
decodeInfoCount ctx counts name =
  case Map.lookup name counts of
    Just (JNum raw)
      | validInfoIntText raw ->
          case parseInfoInteger raw of
            Just n | n >= 0 && n <= 64 -> Right (fromInteger n)
                   | otherwise -> Left ("info count out of range at " ++ ctx)
            Nothing -> Left ("malformed integer at " ++ ctx ++ ": " ++ raw)
      | otherwise -> Left ("malformed integer at " ++ ctx ++ ": " ++ raw)
    Just _ -> Left ("expected integer at " ++ ctx)
    Nothing -> Left ("missing field: " ++ name)

-- | Total decimal parse for a guarded wire count. The caller admits
-- the plain JSON integer shape first via 'validInfoIntText'
-- (@-?(0|[1-9][0-9]*)@); this explicit strict recursion then computes
-- the same 'Integer' the old bare 'read' produced, failing closed
-- ('Nothing') on any other shape instead of throwing. @-0@ parses to
-- @0@ exactly as before; over-long digit runs stay 'Integer'-exact so
-- the 0..64 range check refuses them rather than wrapping.
parseInfoInteger :: String -> Maybe Integer
parseInfoInteger ('-' : rest) = case parseNat rest of
  Just n -> Just (negate n)
  Nothing -> Nothing
parseInfoInteger text = parseNat text

parseNat :: String -> Maybe Integer
parseNat "0" = Just 0
parseNat (c : rest)
  | c >= '1' && c <= '9' = go (digitVal c) rest
  | otherwise = Nothing
  where
    digitVal d = toInteger (fromEnum d - fromEnum '0')
    go :: Integer -> String -> Maybe Integer
    go acc [] = Just acc
    go acc (d : ds)
      | d >= '0' && d <= '9' =
          let acc' = acc * 10 + digitVal d in acc' `seq` go acc' ds
      | otherwise = Nothing
parseNat _ = Nothing

-- | Plain JSON integer syntax (no fraction, exponent, or leading
-- zeros): @-?(0|[1-9][0-9]*)@. Local restatement of the plan-model
-- rule so this module needs no new shared import.
validInfoIntText :: String -> Bool
validInfoIntText [] = False
validInfoIntText ('-' : rest) = validInfoDigits rest
validInfoIntText text = validInfoDigits text

validInfoDigits :: String -> Bool
validInfoDigits [] = False
validInfoDigits "0" = True
validInfoDigits (c : rest) = c >= '1' && c <= '9' && all isInfoDigit rest

isInfoDigit :: Char -> Bool
isInfoDigit c = c >= '0' && c <= '9'
