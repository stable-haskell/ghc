-- SPDX-License-Identifier: Apache-2.0
-- | Self-check for 'PlanModel' and 'PlanLower'.
--
-- Run from @native-hs/plan-model@ (fixtures resolve relatively):
--
-- > ghc --make PlanModelCheck.hs -o /tmp/planmodelcheck -i. -i../jstg-reader -i../jstg-lowerer
-- > /tmp/planmodelcheck
--
-- Accept leg: the two-raw-int MVP worker (signed @<#@ branch,
-- @+#@\/@-#@\/@*#@ arms) lowers, validates, encodes byte-equal to
-- @fixtures/accept-mvp.json@, and round-trips through the strict
-- decoder. Negative legs (plan-level mutations, JSON-text
-- mutations, lowering refusals, and the two refuse fixtures) must
-- each refuse with no valid plan. Exit non-zero on any
-- unexpected verdict.
module Main where

import Data.Either (isLeft, isRight)
import Data.List (isPrefixOf)
import Jstg.Json (parseJson)
import PlanLower
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

acceptSpec :: MvpSpec
acceptSpec =
  MvpSpec
    (WorkerIdent "main" "BranchDemo" "$wcmpAdd" "v")
    (MethodRef "hs/main/BranchDemo" "b0")
    (replicate 64 'a')
    (replicate 64 'b')
    1
    2
    (OArg ArgX, OArg ArgY)
    (AMul (AAdd (ALeaf (OArg ArgX)) (ALeaf (OLit "2"))) (ALeaf (OArg ArgY)))
    (ASub (ALeaf (OArg ArgY)) (ALeaf (OLit "1")))

-- | First-occurrence substring replacement; Nothing when absent.
replaceOnce :: String -> String -> String -> Maybe String
replaceOnce _ _ [] = Nothing
replaceOnce needle repl hay@(c : cs)
  | needle `isPrefixOf` hay = Just (repl ++ drop (length needle) hay)
  | otherwise = fmap (c :) (replaceOnce needle repl cs)

-- | Full pipeline verdict for plan JSON text: parse, strict
-- decode, structural validation.
pipeline :: String -> Either String Plan
pipeline text =
  case parseJson text of
    Left err -> Left ("unparsable: " ++ err)
    Right val ->
      case decodePlan val of
        Left why -> Left ("decode refused: " ++ why)
        Right plan ->
          case validatePlan plan of
            Left why -> Left ("validate refused: " ++ why)
            Right () -> Right plan

main :: IO ()
main = do
  golden <- readFile "fixtures/accept-mvp.json"
  extraKey <- readFile "fixtures/refuse-extra-key.json"
  backward <- readFile "fixtures/refuse-backward.json"
  plan <- acceptLower
  fails <-
    fmap sum
      (sequence
         [ checkStructure plan
         , checkGolden plan golden
         , checkFixtureRefuses "refuse-extra-key" extraKey
         , checkFixtureRefuses "refuse-backward" backward
         , checkPlanNegatives plan
         , checkJsonNegatives golden
         , checkLowerNegatives
         , checkCanonical
         , checkGateV11 plan golden
         , checkGateV12 plan golden
         ])
  if fails /= 0
    then do
      hPutStrLn stderr (show fails ++ " plan-model check(s) failed")
      exitFailure
    else putStrLn "PlanModelCheck: all checks passed"

acceptLower :: IO Plan
acceptLower =
  case lowerMvpWorker acceptSpec of
    Left why -> do
      hPutStrLn stderr ("FAIL accept spec refused: " ++ why)
      exitFailure
    Right plan ->
      case validatePlan plan of
        Left why -> do
          hPutStrLn stderr ("FAIL lowered plan invalid: " ++ why)
          exitFailure
        Right () -> do
          putStrLn "PASS accept worker lowered and validated"
          return plan

-- | The lowered shape is pinned: instruction/slot/label counts,
-- join Initersection, admission gate, bank indices.
checkStructure :: Plan -> IO Int
checkStructure plan = do
  let wantCode = 47
      wantSlots = [2, 4, 6, 8, 10, 12]
      wantLabels = ["entry", "l_then", "l_join"]
      gotLabels = [n | OLabel n _ <- pCode plan]
      gotSlots = [sStart s | s <- pSlots plan]
      gotJoin = [d | OLabel n d <- pCode plan, n == "l_join"]
      ok =
        length (pCode plan) == wantCode
        && gotSlots == wantSlots
        && gotLabels == wantLabels
        && gotJoin == [[0, 1, 2, 4, 6, 8, 10]]
        && OLCmp `elem` pCode plan
        && OIflt "l_then" `elem` pCode plan
        && aGate (pAdmission plan) == "native-plan-v1"
        && OLdcInt 1 `elem` pCode plan
        && OLdcInt 2 `elem` pCode plan
  if ok
    then do
      putStrLn "PASS lowered structure pinned (47 ops, slots, labels, join set, gate)"
      return 0
    else do
      hPutStrLn stderr ("FAIL lowered structure drifted: " ++ show (length (pCode plan), gotSlots, gotLabels, gotJoin))
      return 1

-- | Encoder output is byte-equal to the owned golden fixture and
-- the golden decodes back to the identical plan.
checkGolden :: Plan -> String -> IO Int
checkGolden plan golden = do
  a <-
    if encodePlan plan /= golden
      then do
        hPutStrLn stderr "FAIL encoding differs from fixtures/accept-mvp.json"
        return 1
      else do
        putStrLn "PASS encoding byte-equal to fixtures/accept-mvp.json"
        return 0
  b <- case pipeline golden of
    Left why -> do
      hPutStrLn stderr ("FAIL golden rejected by pipeline: " ++ why)
      return 1
    Right back ->
      if back == plan
        then putStrLn "PASS golden round-trips through strict decode" >> return 0
        else do
          hPutStrLn stderr "FAIL golden round-trip mismatch"
          return 1
  return (a + b)

checkFixtureRefuses :: String -> String -> IO Int
checkFixtureRefuses label text =
  case pipeline text of
    Left _ -> putStrLn ("PASS fixture refused: " ++ label) >> return 0
    Right _ -> do
      hPutStrLn stderr ("FAIL fixture accepted: " ++ label)
      return 1

-- | Plan-level mutations: each must fail 'validatePlan'.
checkPlanNegatives :: Plan -> IO Int
checkPlanNegatives plan = fmap sum (mapM checkOne negatives)
  where
    mutateJoin f = plan {pCode = map f (pCode plan)}
    renameJoin (OLabel n d)
      | n == "l_join" = OLabel "l_then" d
    renameJoin op = op
    dropJoinInit (OLabel n _)
      | n == "l_join" = OLabel n [0, 1, 2, 4, 6]
    dropJoinInit op = op
    widenLoad (OLLoad 2) = OLLoad 14
    widenLoad op = op
    negatives :: [(String, Plan)]
    negatives =
      [ ("dup-label", mutateJoin renameJoin)
      , ("init-mismatch", mutateJoin dropJoinInit)
      , ( "uninit-load"
          , (mutateJoin widenLoad)
              {pSlots = pSlots plan ++ [SlotDecl 14 2 TyLong]}
          )
      , ("two-ireturns", plan {pCode = pCode plan ++ [OIReturn]})
      , ( "overlap-slots"
          , plan {pSlots = pSlots plan ++ [SlotDecl 3 2 TyLong]}
          )
      , ( "bad-owner"
          , plan {pMethod = (pMethod plan) {mOwner = "Closure"}}
          )
      , ( "bad-gate"
          , plan
              { pAdmission = (pAdmission plan) {aGate = "native-plan-v0"}
              }
          )
      ]
    checkOne (label, mutated) =
      case validatePlan mutated of
        Left _ -> putStrLn ("PASS plan negative refused: " ++ label) >> return 0
        Right _ -> do
          hPutStrLn stderr ("FAIL plan negative accepted: " ++ label)
          return 1

-- | JSON-text mutations of the golden: each must fail the
-- parse\/decode\/validate pipeline.
checkJsonNegatives :: String -> IO Int
checkJsonNegatives golden = fmap sum (mapM checkOne negatives)
  where
    negatives :: [(String, String -> Maybe String)]
    negatives =
      [ ("unknown-op", replaceOnce "\"op\":\"ladd\"" "\"op\":\"iadd\"")
      , ("bad-ldc-long", replaceOnce "\"value\":\"1\"" "\"value\":\"01\"")
      , ( "ldc-int-range"
          , replaceOnce "\"value\":2" "\"value\":2147483648"
          )
      , ("regions-nonempty", replaceOnce "\"regions\":[]" "\"regions\":[0]")
      , ("meta-nonempty", replaceOnce "\"source_meta\":{}" "\"source_meta\":{\"a\":1}")
      , ( "bad-profile"
          , replaceOnce "mplan-blockInt-v1" "mplan-blockInt-v2"
          )
      , ( "bad-getfield"
          , replaceOnce "ghcjvm/rts/Fiber" "ghcjvm/rts/Nope"
          )
      , ("undef-target", replaceOnce "\"target\":\"l_join\"" "\"target\":\"nope\"")
      , ( "dup-key"
          , replaceOnce "{\"admission\":" "{\"admission\":0,\"admission\":"
          )
      ]
    checkOne (label, mutate) =
      case mutate golden of
        Nothing -> do
          hPutStrLn stderr ("FAIL negative has no mutation site: " ++ label)
          return 1
        Just text ->
          case pipeline text of
            Left _ -> putStrLn ("PASS json negative refused: " ++ label) >> return 0
            Right _ -> do
              hPutStrLn stderr ("FAIL json negative accepted: " ++ label)
              return 1

-- | Lowering refusals: malformed specs emit nothing.
checkLowerNegatives :: IO Int
checkLowerNegatives = fmap sum (mapM checkOne negatives)
  where
    badLit = acceptSpec {specThen = ALeaf (OLit "01")}
    bigLit = acceptSpec {specThen = ALeaf (OLit "9223372036854775808")}
    badDoc = acceptSpec {specDocHash = "zz"}
    badBank = acceptSpec {specBankX = -1}
    bigBank = acceptSpec {specBankY = 2147483648}
    badWorker = acceptSpec {specWorker = (specWorker acceptSpec) {wName = ""}}
    negatives =
      [ ("noncanonical-literal", badLit)
      , ("out-of-range-literal", bigLit)
      , ("bad-doc-hash", badDoc)
      , ("negative-bank", badBank)
      , ("huge-bank", bigBank)
      , ("empty-worker-name", badWorker)
      ]
    checkOne (label, spec) =
      case lowerMvpWorker spec of
        Left _ -> putStrLn ("PASS lowering refused: " ++ label) >> return 0
        Right _ -> do
          hPutStrLn stderr ("FAIL lowering emitted: " ++ label)
          return 1

-- | Canonical-int64 spot checks (LowerAddLiteral lineage).
checkCanonical :: IO Int
checkCanonical = fmap sum (mapM checkOne vectors)
  where
    vectors :: [(String, Bool)]
    vectors =
      [ ("0", True)
      , ("2", True)
      , ("-7", True)
      , ("9223372036854775807", True)
      , ("-9223372036854775808", True)
      , ("-0", False)
      , ("01", False)
      , ("+1", False)
      , (" 1", False)
      , ("1.0", False)
      , ("9223372036854775808", False)
      , ("", False)
      ]
    checkOne (text, want) =
      let got =
            case checkCanonicalInt64 text of
              Left _ -> False
              Right _ -> True
      in if got == want
           then putStrLn ("PASS canonical-int64 " ++ show text) >> return 0
           else do
             hPutStrLn stderr ("FAIL canonical-int64 " ++ show text)
             return 1

-- | v1.1 gate legs (accepted ADR26 amendment): per-gate opcode
-- vocabulary over manually-built typed plans plus raw-decode probes.
-- All three bitwise ops are covered, never land only: v1 carrying any
-- of them refuses at RAW DECODE in the historical unknown-op class,
-- asserted on 'decodePlan' directly so a validate-only refusal cannot
-- hide; v1.1 accepts each at decode, encode, and manual typed
-- validation; unknown gates refuse with any code but still decode
-- old-ops-only plans structurally, with refusal at validation; the
-- v1.1 emitter keeps v1 bindings.
checkGateV11 :: Plan -> String -> IO Int
checkGateV11 plan golden = fmap sum (sequence legs)
  where
    withGate gate p =
      p {pAdmission = (pAdmission p) {aGate = gate}}
    hasBitSite = any (== OLAdd) (pCode plan)
    v9Old = withGate "native-plan-v9" plan
    v11Old = withGate planGateV11 plan
    roundtripV11old =
      case parseJson (encodePlan v11Old) of
        Left _ -> False
        Right val ->
          case decodePlan val of
            Left _ -> False
            Right back ->
              back == v11Old
              && aGate (pAdmission back) == planGateV11
              && isRight (validatePlan back)
    v9landJson =
      replaceOnce "\"op\":\"ladd\"" "\"op\":\"land\"" golden
        >>= replaceOnce "\"gate\":\"native-plan-v1\"" "\"gate\":\"native-plan-v9\""
    variants :: [(Op, String)]
    variants = [(OLAnd, "land"), (OLOr, "lor"), (OLXor, "lxor")]
    rawDecode :: String -> Either String Plan
    rawDecode text =
      case parseJson text of
        Left err -> Left ("unparsable: " ++ err)
        Right val -> decodePlan val
    perOp (bop, name) =
      let toBit OLAdd = bop
          toBit op = op
          bitCode = map toBit (pCode plan)
          v1Bit = plan {pCode = bitCode}
          v11Bit = withGate planGateV11 v1Bit
          v1json = replaceOnce "\"op\":\"ladd\"" ("\"op\":\"" ++ name ++ "\"") golden
          v11json = v1json >>= replaceOnce "\"gate\":\"native-plan-v1\"" "\"gate\":\"native-plan-v1.1\""
          roundtrip =
            case parseJson (encodePlan v11Bit) of
              Left _ -> False
              Right val ->
                case decodePlan val of
                  Left _ -> False
                  Right back ->
                    back == v11Bit
                    && aGate (pAdmission back) == planGateV11
                    && isRight (validatePlan back)
      in [ check ("v1-" ++ name ++ "-validate-refused")
              (hasBitSite && isLeft (validatePlan v1Bit))
          , check ("v11-" ++ name ++ "-validate-accepted")
              (hasBitSite && isRight (validatePlan v11Bit))
          , check ("v1-" ++ name ++ "-decode-refuses")
              (maybe False (== Left ("unknown op: " ++ name)) (rawDecode <$> v1json))
          , check ("v11-" ++ name ++ "-pipeline-accepted")
              (maybe False isRight (pipeline <$> v11json))
          , check ("v11-" ++ name ++ "-roundtrip-gate") roundtrip
          ]
    emitterV11 =
      case ( emitAdmission w docH srcH
           , emitAdmissionV11 w docH srcH
           ) of
        (Right a1, Right a11) ->
          aWorker a11 == aWorker a1
          && aDocHash a11 == aDocHash a1
          && aSrcHash a11 == aSrcHash a1
          && aGate a1 == planGate
          && aGate a11 == planGateV11
        _ -> False
      where
        w = specWorker acceptSpec
        docH = specDocHash acceptSpec
        srcH = specSrcHash acceptSpec
    splitUnknown =
      case rawDecode <$> replaceOnce "\"gate\":\"native-plan-v1\"" "\"gate\":\"native-plan-v0\"" golden of
        Just (Right back) -> (True, isLeft (validatePlan back))
        _ -> (False, False)
    legs =
      concatMap perOp variants
        ++ [ check "unknown-gate-typed-refused" (isLeft (validatePlan v9Old))
           , check "json-unknown-gate-decodes" (fst splitUnknown)
           , check "json-unknown-gate-validates-refuses" (snd splitUnknown)
           , check "v11-oldops-roundtrip-gate" roundtripV11old
           , check "v9-land-decode-refuses"
               (maybe False (== Left "unknown op: land") (rawDecode <$> v9landJson))
           , check "v11-emitter-bindings" emitterV11
           ]
    check label verdict =
      if verdict
        then putStrLn ("PASS gate-v11 " ++ label) >> return 0
        else do
          hPutStrLn stderr ("FAIL gate-v11 " ++ label)
          return 1

-- | v1.2 gate legs (frozen shift seam): per-gate opcode vocabulary
-- plus the bounded-count guard over manually-built typed plans and
-- raw-decode probes. All three shift ops are covered, never lshl
-- only: older gates carrying any of them refuse at RAW DECODE in the
-- historical unknown-op class, asserted on 'decodePlan' directly so
-- a validate-only refusal cannot hide; v1.2 accepts each at decode,
-- encode, and manual typed validation; unknown gates refuse shifts
-- at decode while old-ops-only plans still decode structurally with
-- refusal at validation; v1.2 old-ops-only and v1.2 bitwise plans
-- round-trip with their gates retained; every shift requires its
-- immediately-preceding @ldc_int@ 0..63 count (range, presence, and
-- label/branch-split adversarials) and LONG,INT->LONG stack shape
-- (REF/ missing-value adversarials) under a passing v1.2 gate, so
-- the flow check is what refuses; the v1.2 emitter keeps v1
-- bindings. Existing v1/v1.1 legs above stay byte-untouched.
checkGateV12 :: Plan -> String -> IO Int
checkGateV12 plan golden = fmap sum (sequence legs)
  where
    shiftWorker = WorkerIdent "main" "ShiftDemo" "$wshl" "v"
    shiftMethod = MethodRef "hs/main/ShiftDemo" "b0"
    shiftDoc = replicate 64 'a'
    shiftSrc = replicate 64 'b'
    shiftSlots = [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
    shiftCode middle sop =
      [OLabel "entry" [0, 1]]
        ++ [OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2]
        ++ middle
        ++ [sop, OLStore 4]
        ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]
    shiftPlanWith middle sop gate =
      Plan shiftWorker shiftMethod shiftDoc shiftSrc
        exactReserved shiftSlots (shiftCode middle sop)
        (Admission shiftWorker shiftDoc shiftSrc gate)
    shiftPlan sop count = shiftPlanWith [OLLoad 2, OLdcInt count] sop
    rawDecode :: String -> Either String Plan
    rawDecode text =
      case parseJson text of
        Left err -> Left ("unparsable: " ++ err)
        Right val -> decodePlan val
    variants :: [(Op, String)]
    variants = [(OLShl, "lshl"), (OLShr, "lshr"), (OLUShr, "lushr")]
    perOp (sop, name) =
      let good = shiftPlan sop 3 planGateV12
          v1Shift = shiftPlan sop 3 planGate
          v11Shift = shiftPlan sop 3 planGateV11
          v1json = replaceOnce "\"op\":\"ladd\"" ("\"op\":\"" ++ name ++ "\"") golden
          v11json = v1json >>= replaceOnce "\"gate\":\"native-plan-v1\"" "\"gate\":\"native-plan-v1.1\""
          v9json = v1json >>= replaceOnce "\"gate\":\"native-plan-v1\"" "\"gate\":\"native-plan-v9\""
          roundtrip =
            case parseJson (encodePlan good) of
              Left _ -> False
              Right val ->
                case decodePlan val of
                  Left _ -> False
                  Right back ->
                    back == good
                    && aGate (pAdmission back) == planGateV12
                    && isRight (validatePlan back)
      in [ check ("v12-" ++ name ++ "-validate-accepted") (isRight (validatePlan good))
         , check ("v12-" ++ name ++ "-pipeline-accepted") (isRight (pipeline (encodePlan good)))
         , check ("v12-" ++ name ++ "-roundtrip-gate") roundtrip
         , check ("v12-" ++ name ++ "-count0-accepted")
             (isRight (validatePlan (shiftPlan sop 0 planGateV12)))
         , check ("v12-" ++ name ++ "-count63-accepted")
             (isRight (validatePlan (shiftPlan sop 63 planGateV12)))
         , check ("v1-" ++ name ++ "-validate-refused") (isLeft (validatePlan v1Shift))
         , check ("v11-" ++ name ++ "-validate-refused") (isLeft (validatePlan v11Shift))
         , check ("v1-" ++ name ++ "-decode-refuses")
             (maybe False (== Left ("unknown op: " ++ name)) (rawDecode <$> v1json))
         , check ("v11-" ++ name ++ "-decode-refuses")
             (maybe False (== Left ("unknown op: " ++ name)) (rawDecode <$> v11json))
         , check ("v9-" ++ name ++ "-decode-refuses")
             (maybe False (== Left ("unknown op: " ++ name)) (rawDecode <$> v9json))
         , check ("v12-" ++ name ++ "-count64-refused")
             (isLeft (validatePlan (shiftPlan sop 64 planGateV12)))
         , check ("v12-" ++ name ++ "-countneg-refused")
             (isLeft (validatePlan (shiftPlan sop (-1) planGateV12)))
         , check ("v12-" ++ name ++ "-missing-count-refused")
             (isLeft (validatePlan (shiftPlanWith [OLLoad 2, OLLoad 2] sop planGateV12)))
         , check ("v12-" ++ name ++ "-label-split-refused")
             (isLeft (validatePlan (shiftPlanWith [OLLoad 2, OLdcInt 3, OLabel "split" [0, 1, 2]] sop planGateV12)))
         , check ("v12-" ++ name ++ "-ref-value-refused")
             (isLeft (validatePlan (shiftPlanWith [OALoad 1, OLdcInt 3] sop planGateV12)))
         , check ("v12-" ++ name ++ "-missing-value-refused")
             (isLeft (validatePlan (shiftPlanWith [OLdcInt 3] sop planGateV12)))
         ]
    withGate gate p =
      p {pAdmission = (pAdmission p) {aGate = gate}}
    v12Old = withGate planGateV12 plan
    roundtripV12old =
      case parseJson (encodePlan v12Old) of
        Left _ -> False
        Right val ->
          case decodePlan val of
            Left _ -> False
            Right back ->
              back == v12Old
              && aGate (pAdmission back) == planGateV12
              && isRight (validatePlan back)
    v12BitOk bop =
      let toBit OLAdd = bop
          toBit op = op
          bitPlan = withGate planGateV12 (plan {pCode = map toBit (pCode plan)})
      in isRight (validatePlan bitPlan)
    emitterV12 =
      case ( emitAdmission w docH srcH
           , emitAdmissionV12 w docH srcH
           ) of
        (Right a1, Right a12) ->
          aWorker a12 == aWorker a1
          && aDocHash a12 == aDocHash a1
          && aSrcHash a12 == aSrcHash a1
          && aGate a1 == planGate
          && aGate a12 == planGateV12
        _ -> False
      where
        w = specWorker acceptSpec
        docH = specDocHash acceptSpec
        srcH = specSrcHash acceptSpec
    legs =
      concatMap perOp variants
        ++ [ check "v12-oldops-roundtrip-gate" roundtripV12old
           , check "v12-land-accepted" (v12BitOk OLAnd)
           , check "v12-lor-accepted" (v12BitOk OLOr)
           , check "v12-lxor-accepted" (v12BitOk OLXor)
           , check "v12-emitter-bindings" emitterV12
           ]
    check label verdict =
      if verdict
        then putStrLn ("PASS gate-v12 " ++ label) >> return 0
        else do
          hPutStrLn stderr ("FAIL gate-v12 " ++ label)
          return 1
