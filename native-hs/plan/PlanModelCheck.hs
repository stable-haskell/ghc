-- SPDX-License-Identifier: Apache-2.0
-- | Self-check for 'PlanModel' and 'PlanLower'.
--
-- Run from the repository root (fixture paths are repo-root-relative):
--
-- > ghc --make native-hs/plan/PlanModelCheck.hs -o /tmp/planmodelcheck -inative-hs/plan -inative-hs/jstg-reader -inative-hs/jstg-lowerer
-- > /tmp/planmodelcheck
--
-- Accept leg: the two-raw-int MVP worker (signed @<#@ branch,
-- @+#@\/@-#@\/@*#@ arms) lowers, validates, encodes byte-equal to
-- @native-hs/plan/fixtures/plan-model/accept-mvp.json@, and round-trips through the strict
-- decoder. Negative legs (plan-level mutations, JSON-text
-- mutations, lowering refusals, and the two refuse fixtures) must
-- each refuse with no valid plan. Exit non-zero on any
-- unexpected verdict.
module Main where

import Data.Either (isLeft, isRight)
import Data.List (isInfixOf, isPrefixOf)
import Jstg.Json (JVal (..), parseJson)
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
  golden <- readFile "native-hs/plan/fixtures/plan-model/accept-mvp.json"
  extraKey <- readFile "native-hs/plan/fixtures/plan-model/refuse-extra-key.json"
  backward <- readFile "native-hs/plan/fixtures/plan-model/refuse-backward.json"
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
         , checkGateV14 plan
         , checkGateV15 plan
         , checkGateV16 plan
         , checkGateV17 plan
         , checkGateV18 plan
         , checkGateV19 plan
         , checkGateV110 plan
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
        hPutStrLn stderr "FAIL encoding differs from native-hs/plan/fixtures/plan-model/accept-mvp.json"
        return 1
      else do
        putStrLn "PASS encoding byte-equal to native-hs/plan/fixtures/plan-model/accept-mvp.json"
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

-- | ADR 0028's typed stack seam. These are physical-plan controls, not a
-- source-envelope or floating-point oracle. Existing fixtures and v1 checks
-- above remain unchanged. Source projection and native/JVM edges are separate.
checkGateV14 :: Plan -> IO Int
checkGateV14 old = fmap sum (mapM check vectors)
  where
    withGate gate p = p {pAdmission = (pAdmission p) {aGate = gate}}
    slots = [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
    readBank bank slot = [OALoad 1, OGetField, OLdcInt bank, OLALoad, OLStore slot]
    prefix = [OLabel "entry" [0, 1]] ++ readBank 0 2 ++ readBank 1 4
    suffix = [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
    make body = (withGate planGateV14 old) {pSlots = slots, pCode = prefix ++ body ++ suffix}
    floatLoad slot = [OLLoad slot, OL2I, OIntBitsToFloat]
    doubleLoad slot = [OLLoad slot, OLongBitsToDouble]
    floatReturn = [OFloatToRawIntBits, OI2L, OLdcLong 4294967295, OLAnd, OLStore 6]
    floatInputs = floatLoad 2 ++ floatLoad 4
    doubleInputs = doubleLoad 2 ++ doubleLoad 4
    floatBody = floatInputs ++ [OFAdd] ++ floatReturn
    doubleBody = doubleInputs ++ [ODAdd, ODoubleToRawLongBits, OLStore 6]
    floatPlan = make floatBody
    doublePlan = make doubleBody
    accepted p = isRight (validatePlan p)
    refused body = isLeft (validatePlan (make body))
    raw p = parseJson (encodePlan p) >>= decodePlan
    roundtrip p = raw p == Right p && pipeline (encodePlan p) == Right p
    fpOps =
      [ (OIntBitsToFloat, "int_bits_to_float")
      , (OFloatToRawIntBits, "float_to_raw_int_bits")
      , (OLongBitsToDouble, "long_bits_to_double")
      , (ODoubleToRawLongBits, "double_to_raw_long_bits")
      , (OFAdd, "fadd"), (ODAdd, "dadd"), (OI2L, "i2l")
      ]
    oldGates = [planGate, planGateV11, planGateV12, planGateV13]
    bare name = "{\"op\":\"" ++ name ++ "\"}"
    rawMutation p needle replacement = case replaceOnce needle replacement (encodePlan p) of
      Nothing -> False
      Just text -> isLeft (parseJson text >>= decodePlan)
    -- Each opcode is checked directly at raw decode, independent of stack
    -- validation. The invalid stack in this one-op carrier cannot mask a gate
    -- or extra-key refusal behind an unrelated later flow error.
    perOp (op, name) =
      let carrier = make [op]
          encoded = bare name `isInfixOf` encodePlan carrier
          flowControl = if op == OI2L
            then ("v14-out-of-context-i2l", validatePlan (make [op, OLStore 6]) ==
              Left "i2l outside the adjacent float_to_raw_int_bits/i2l/ldc_long 4294967295/land/lstore template")
            else ("v14-underflow-" ++ name, refused [op, OLStore 6])
      in [ ("v14-bare-codec-" ++ name, encoded && raw carrier == Right carrier)
         , ("v14-extra-operand-" ++ name,
             rawMutation carrier (bare name) ("{\"op\":\"" ++ name ++ "\",\"slot\":2}"))
         , ("v14-duplicate-key-" ++ name,
             rawMutation carrier (bare name) ("{\"op\":\"" ++ name ++ "\",\"op\":\"" ++ name ++ "\"}"))
         , flowControl
         ] ++ concat
           [ [ (gate ++ "-raw-refuses-" ++ name,
                 raw (withGate gate carrier) == Left ("unknown op: " ++ name))
             , (gate ++ "-typed-refuses-" ++ name,
                 validatePlan (withGate gate carrier) == Left "FP op requires gate native-plan-v1.4")
             ] | gate <- oldGates ]
           ++ [("unknown-raw-refuses-" ++ name,
                 raw (withGate "native-plan-future" carrier) == Left ("unknown op: " ++ name))]
    -- Avoid depending on a new parser or any altered golden for type refusal.
    fpLocal kind =
      let changeSlots ("slots", JArr (JObj first : rest)) =
            ("slots", JArr (JObj (map changeType first) : rest))
          changeSlots pair = pair
          changeType ("type", _) = ("type", JStr kind)
          changeType pair = pair
      in case parseJson (encodePlan floatPlan) of
        Right (JObj fields) -> decodePlan (JObj (map changeSlots fields))
        Left why -> Left why
        _ -> Left "encoded plan is not an object"
    shiftOps = [(OLShl, "lshl"), (OLShr, "lshr"), (OLUShr, "lushr")]
    perShift (op, name) =
      let dyn = make [OLLoad 2, OLLoad 4, OL2I, op, OLStore 6]
          literal n = make [OLLoad 2, OLdcInt n, op, OLStore 6]
      in [ ("v14-dynamic-" ++ name, roundtrip dyn)
         , ("v13-dynamic-" ++ name, roundtrip (withGate planGateV13 dyn))
         , ("v14-literal0-" ++ name, roundtrip (literal 0))
         , ("v14-literal63-" ++ name, roundtrip (literal 63))
         , ("v14-literal64-refuses-" ++ name, isLeft (validatePlan (literal 64)))
         , ("v14-literalneg-refuses-" ++ name, isLeft (validatePlan (literal (-1))))
         , ("v14-ref-count-refuses-" ++ name, refused [OLLoad 2, OALoad 1, op, OLStore 6])
         , ("v14-uninitialized-count-refuses-" ++ name,
             isLeft (validatePlan (dyn {pCode = [OLabel "entry" [0, 1]] ++
               [OLdcLong 0, OLLoad 4, OL2I, op, OLStore 6] ++ suffix})))
         ]
    originalVocabulary =
      [(OLAnd, "land"), (OLOr, "lor"), (OLXor, "lxor")]
      ++ shiftOps ++ [(OL2I, "l2i")]
    unknownOld = withGate "native-plan-future" old
    emptyJoin = prefix ++ floatLoad 2 ++ [OLabel "split" [0, 1, 2, 4]]
      ++ floatLoad 4 ++ [OFAdd] ++ floatReturn ++ suffix
    skipResult = prefix ++ [OLdcInt 0, OIfeq "join"] ++ floatBody
      ++ [OLabel "join" [0, 1, 2, 4, 6]] ++ suffix
    extraLabels :: Int -> [Op]
    extraLabels n =
      [OLabel ("extra" ++ show i) [0, 1, 2, 4, 6] | i <- [1 .. n]]
    codeAtCap = prefix ++ floatBody ++ concat (replicate 17 [OLLoad 6, OLStore 6]) ++ suffix
    badBodies =
      [ ("I-to-F-ref", [OALoad 1, OIntBitsToFloat, OLStore 6])
      , ("I-to-F-long", [OLLoad 2, OIntBitsToFloat, OLStore 6])
      , ("J-to-D-int", [OLdcInt 0, OLongBitsToDouble, ODoubleToRawLongBits, OLStore 6])
      , ("F-to-I-double", doubleLoad 2 ++ floatReturn)
      , ("D-to-J-float", floatLoad 2 ++ [ODoubleToRawLongBits, OLStore 6])
      , ("fadd-double-category2", doubleInputs ++ [OFAdd] ++ floatReturn)
      , ("dadd-float-category1", floatInputs ++ [ODAdd, ODoubleToRawLongBits, OLStore 6])
      , ("fadd-one-value", floatLoad 2 ++ [OFAdd] ++ floatReturn)
      , ("dadd-one-value", doubleLoad 2 ++ [ODAdd, ODoubleToRawLongBits, OLStore 6])
      , ("fadd-mixed-types", floatLoad 2 ++ doubleLoad 4 ++ [OFAdd] ++ floatReturn)
      , ("dadd-mixed-types", doubleLoad 2 ++ floatLoad 4 ++ [ODAdd, ODoubleToRawLongBits, OLStore 6])
      , ("float-not-long-local", floatLoad 2 ++ [OLStore 6])
      , ("double-not-long-local", doubleLoad 2 ++ [OLStore 6])
      , ("upper-TOP-not-loadable", floatLoad 3 ++ floatLoad 4 ++ [OFAdd] ++ floatReturn)
      , ("l2i-not-general-conversion", [OLLoad 2, OL2I, OIStore 6])
      , ("l2i-float-input-needs-lload", [OLdcLong 0, OL2I, OIntBitsToFloat] ++ floatReturn)
      , ("l2i-label-split", [OLLoad 2, OL2I, OLabel "split" [0, 1, 2, 4], OIntBitsToFloat] ++ floatReturn)
      , ("float-return-missing-mask", floatInputs ++ [OFAdd, OFloatToRawIntBits, OI2L, OLAnd, OLStore 6])
      , ("float-return-missing-land", floatInputs ++ [OFAdd, OFloatToRawIntBits, OI2L, OLdcLong 4294967295, OLStore 6])
      , ("float-return-wrong-op", floatInputs ++ [OFAdd, OFloatToRawIntBits, OI2L, OLdcLong 4294967295, OLOr, OLStore 6])
      , ("float-return-ref-mask", floatInputs ++ [OFAdd, OFloatToRawIntBits, OI2L, OALoad 1, OLAnd, OLStore 6])
      , ("float-return-loaded-mask", floatInputs ++ [OFAdd, OFloatToRawIntBits, OI2L, OLLoad 4, OLAnd, OLStore 6])
      , ("float-return-int-store", floatInputs ++ [OFAdd, OFloatToRawIntBits, OI2L, OLdcLong 4294967295, OLAnd, OIStore 6])
      , ("float-return-label-split", floatInputs ++ [OFAdd, OFloatToRawIntBits, OI2L, OLabel "split" [0, 1, 2, 4], OLdcLong 4294967295, OLAnd, OLStore 6])
      , ("i2l-general-int", [OLdcInt 0, OI2L, OLStore 6])
      , ("i2l-without-float-bits", [OLdcInt 0, OI2L, OLdcLong 4294967295, OLAnd, OLStore 6])
      ]
    badMasks = [0, -1, 4294967294, 4294967296]
    emitter =
      let w = pWorker old
          doc = pDocHash old
          src = pSrcHash old
      in case (emitAdmission w doc src, emitAdmissionV14 w doc src) of
        (Right original, Right fp) -> fp == (original {aGate = planGateV14})
        _ -> False
    vectors = concatMap perOp fpOps ++ concatMap perShift shiftOps
      ++ [("unknown-preserves-raw-refusal-" ++ name,
            raw (withGate "native-plan-future" (make [op])) == Left ("unknown op: " ++ name))
          | (op, name) <- originalVocabulary]
      ++ [("bad-template-" ++ name, refused body) | (name, body) <- badBodies]
      ++ [("float-return-mask-refuses-" ++ show mask,
            refused (floatInputs ++ [OFAdd, OFloatToRawIntBits, OI2L, OLdcLong mask, OLAnd, OLStore 6]))
          | mask <- badMasks]
      ++ [ ("float-30-physical-ops", length (pCode floatPlan) == 30 && roundtrip floatPlan)
         , ("double-25-physical-ops", length (pCode doublePlan) == 25 && roundtrip doublePlan)
         , ("v14-oldops-roundtrip", roundtrip (withGate planGateV14 old))
         , ("unknown-oldops-structural-only", raw unknownOld == Right unknownOld && isLeft (validatePlan unknownOld))
         , ("no-float-locals", isLeft (fpLocal "float"))
         , ("no-double-locals", isLeft (fpLocal "double"))
         , ("nonempty-FP-join-refused", isLeft (validatePlan (floatPlan {pCode = emptyJoin})))
         , ("result-definite-init-intersection", isLeft (validatePlan (floatPlan {pCode = skipResult})))
         , ("slot-cap16-accepted", accepted (floatPlan {pSlots = slots ++ [SlotDecl 14 2 TyLong]}))
         , ("slot-cap-unchanged", isLeft (validatePlan (floatPlan {pSlots = slots ++ [SlotDecl 16 2 TyLong]})))
         , ("instruction-cap64-accepted", length codeAtCap == 64 && accepted (floatPlan {pCode = codeAtCap}))
         , ("instruction-cap65-refused", isLeft (validatePlan (floatPlan {pCode = prefix ++ floatBody ++ concat (replicate 17 [OLLoad 6, OLStore 6]) ++ extraLabels 1 ++ suffix})))
         , ("label-cap16-accepted", accepted (floatPlan {pCode = prefix ++ floatBody ++ extraLabels 15 ++ suffix}))
         , ("label-cap17-refused", isLeft (validatePlan (floatPlan {pCode = prefix ++ floatBody ++ extraLabels 16 ++ suffix})))
         , ("float-canonicalizing-bitcast-unknown", rawMutation floatPlan "float_to_raw_int_bits" "float_to_int_bits")
         , ("double-canonicalizing-bitcast-unknown", rawMutation doublePlan "double_to_raw_long_bits" "double_to_long_bits")
         , ("admission-v14-bindings", emitter)
         , ("admission-v14-bad-hash", isLeft (emitAdmissionV14 (pWorker old) "bad" (pSrcHash old)))
         , ("admission-v14-empty-worker", isLeft (emitAdmissionV14 ((pWorker old) {wName = ""}) (pDocHash old) (pSrcHash old)))
         , ("v13-l2i-diagnostic-retained", validatePlan (withGate planGateV13 (make [OLLoad 2, OL2I, OIStore 6])) == Left "l2i outside the adjacent lload/l2i/shift template")
         ]
    check (label, verdict) =
      if verdict
        then putStrLn ("PASS gate-v14 " ++ label) >> return 0
        else hPutStrLn stderr ("FAIL gate-v14 " ++ label) >> return 1


-- | Proposed v1.6 FP comparison gate (frozen typed contract Goal29).
-- Raw/codec and gate-vocabulary controls only; the four strand ops
-- carry no lowering, writer, or fixture evidence in this slice.
-- Refusal carriers hold the single op alone, so old-gate diagnostics
-- name the op itself rather than a prelude load. Valid carriers use
-- the Int-predicate return convention: cascade arms store LONG 0/1 to
-- slot 6 through the canonical w0 bank write, ending
-- @ldc_int 2, ireturn@; multi-test cascades recompute per arm.
checkGateV16 :: Plan -> IO Int
checkGateV16 old = fmap sum (mapM check vectors)
  where
    withGate gate p = p {pAdmission = (pAdmission p) {aGate = gate}}
    slots = [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
    readBank bank slot = [OALoad 1, OGetField, OLdcInt bank, OLALoad, OLStore slot]
    prefix = [OLabel "entry" [0, 1]] ++ readBank 0 2 ++ readBank 1 4
    suffix = [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
    floatLoad slot = [OLLoad slot, OL2I, OIntBitsToFloat]
    doubleLoad slot = [OLLoad slot, OLongBitsToDouble]
    make body = (withGate planGateV16 old) {pSlots = slots, pCode = prefix ++ body ++ suffix}
    raw p = parseJson (encodePlan p) >>= decodePlan
    bare name = "{\"op\":\"" ++ name ++ "\"}"
    rawMutation p needle replacement = case replaceOnce needle replacement (encodePlan p) of
      Nothing -> False
      Just text -> isLeft (parseJson text >>= decodePlan)
    refused body = isLeft (validatePlan (make body))
    accepted p = isRight (validatePlan p)
    cmpOps = [OFCmpG, OFCmpL, ODCmpG, ODCmpL]
    opName OFCmpG = "fcmpg"
    opName OFCmpL = "fcmpl"
    opName ODCmpG = "dcmpg"
    opName ODCmpL = "dcmpl"
    opName _ = "not-a-cmp-op"
    oldGates = [planGate, planGateV11, planGateV12, planGateV13, planGateV14, planGateV15]
    perOp op =
      let name = opName op
          carrier = make [op]
          encoded = bare name `isInfixOf` encodePlan carrier
      in [ ("v16-bare-codec-" ++ name, encoded && raw carrier == Right carrier)
         , ("v16-extra-operand-" ++ name,
             rawMutation carrier (bare name) ("{\"op\":\"" ++ name ++ "\",\"slot\":2}"))
         , ("v16-duplicate-key-" ++ name,
             rawMutation carrier (bare name) ("{\"op\":\"" ++ name ++ "\",\"op\":\"" ++ name ++ "\"}"))
         ] ++ concat
           [ [ (gate ++ "-raw-refuses-" ++ name,
                 raw (withGate gate carrier) == Left ("unknown op: " ++ name))
             , (gate ++ "-typed-refuses-" ++ name,
                 validatePlan (withGate gate carrier) == Left "comparison op requires gate native-plan-v1.6")
             ] | gate <- oldGates ]
           ++ [("unknown-raw-refuses-" ++ name,
                 raw (withGate "native-plan-future" carrier) == Left ("unknown op: " ++ name))]
    floatLt = floatLoad 2 ++ floatLoad 4
      ++ [ OFCmpG, OIflt "lt_t", OLdcLong 0, OLStore 6, OGoto "lt_j"
         , OLabel "lt_t" [0, 1, 2, 4], OLdcLong 1, OLStore 6
         , OLabel "lt_j" [0, 1, 2, 4, 6] ]
    floatLe = floatLoad 2 ++ floatLoad 4 ++ [OFCmpG, OIflt "le_n"]
      ++ floatLoad 2 ++ floatLoad 4 ++ [OFCmpG, OIfeq "le_z"]
      ++ [ OLdcLong 0, OLStore 6, OGoto "le_j"
         , OLabel "le_n" [0, 1, 2, 4], OLdcLong 1, OLStore 6, OGoto "le_j"
         , OLabel "le_z" [0, 1, 2, 4], OLdcLong 1, OLStore 6
         , OLabel "le_j" [0, 1, 2, 4, 6] ]
    floatEq = floatLoad 2 ++ floatLoad 4
      ++ [ OFCmpG, OIfeq "eq_t", OLdcLong 0, OLStore 6, OGoto "eq_j"
         , OLabel "eq_t" [0, 1, 2, 4], OLdcLong 1, OLStore 6
         , OLabel "eq_j" [0, 1, 2, 4, 6] ]
    doubleNe = doubleLoad 2 ++ doubleLoad 4
      ++ [ ODCmpG, OIfeq "ne_t", OLdcLong 1, OLStore 6, OGoto "ne_j"
         , OLabel "ne_t" [0, 1, 2, 4], OLdcLong 0, OLStore 6
         , OLabel "ne_j" [0, 1, 2, 4, 6] ]
    doubleGe = doubleLoad 2 ++ doubleLoad 4
      ++ [ ODCmpL, OIflt "ge_t", OLdcLong 1, OLStore 6, OGoto "ge_j"
         , OLabel "ge_t" [0, 1, 2, 4], OLdcLong 0, OLStore 6
         , OLabel "ge_j" [0, 1, 2, 4, 6] ]
    floatGe = floatLoad 2 ++ floatLoad 4
      ++ [ OFCmpL, OIflt "fge_t", OLdcLong 1, OLStore 6, OGoto "fge_j"
         , OLabel "fge_t" [0, 1, 2, 4], OLdcLong 0, OLStore 6
         , OLabel "fge_j" [0, 1, 2, 4, 6] ]
    doubleGt = doubleLoad 2 ++ doubleLoad 4 ++ [ODCmpL, OIflt "gt_n"]
      ++ doubleLoad 2 ++ doubleLoad 4 ++ [ODCmpL, OIfeq "gt_z"]
      ++ [ OLdcLong 1, OLStore 6, OGoto "gt_j"
         , OLabel "gt_n" [0, 1, 2, 4], OLdcLong 0, OLStore 6, OGoto "gt_j"
         , OLabel "gt_z" [0, 1, 2, 4], OLdcLong 0, OLStore 6
         , OLabel "gt_j" [0, 1, 2, 4, 6] ]
    valids =
      [ ("float-Lt", floatLt), ("float-Le", floatLe), ("float-Eq", floatEq)
      , ("float-Ge", floatGe)
      , ("double-Ne", doubleNe), ("double-Ge", doubleGe), ("double-Gt", doubleGt)
      ]
    ltArms t =
      [ OIflt t, OLdcLong 0, OLStore 6, OGoto (t ++ "_j")
      , OLabel t [0, 1, 2, 4], OLdcLong 1, OLStore 6
      , OLabel (t ++ "_j") [0, 1, 2, 4, 6] ]
    badStacks =
      [ ("fcmpg-double-loads", doubleLoad 2 ++ doubleLoad 4 ++ [OFCmpG] ++ ltArms "x0")
      , ("fcmpl-long-loads", [OLLoad 2, OLLoad 4, OFCmpL] ++ ltArms "x1")
      , ("dcmpg-float-loads", floatLoad 2 ++ floatLoad 4 ++ [ODCmpG] ++ ltArms "x2")
      , ("dcmpl-single-value", floatLoad 2 ++ [ODCmpL] ++ ltArms "x3")
      , ("fcmpg-no-values", [OFCmpG] ++ ltArms "x4")
      ]
    tailWorker = WorkerIdent "main" "Main" "tailcaller" "v"
    tailMethod = MethodRef "hs/main/Main" "b8"
    tailOwner = mOwner tailMethod
    tailTarget = TargetBinding "binding" "main" "Main" "callee" "v" Nothing Nothing
      (MethodRef tailOwner "b9") (tailOwner ++ ".class")
    tailPlan = (withGate planGateV16 old)
      { pWorker = tailWorker
      , pMethod = tailMethod
      , pSlots = [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
      , pCode =
          [ OLabel "entry" [0, 1]
          , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
          , OLLoad 2, OLdcLong 2, OLAdd, OLStore 4
          , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore
          , OALoad 1, OALoad 0, OGetOwnInfo tailTarget, OPutNext, OLdcInt 0, OIReturn
          ]
      , pAdmission = (pAdmission old) {aWorker = tailWorker, aGate = planGateV16}
      }
    vectors = concatMap perOp cmpOps
      ++ [("v16-valid-" ++ name, accepted (make body)) | (name, body) <- valids]
      ++ [("v16-bad-stack-" ++ name, verdict) | (name, verdict) <- map (\(n, b) -> (n, refused b)) badStacks]
      ++ [("v16-tail-refuses", validatePlan tailPlan == Left "tail ops require gate native-plan-v1.5")]
      ++ [("v16-tail-raw-refuses", raw (withGate planGateV16 tailPlan) == Left "unknown op: get_own_info")]
      ++ [("v16-oldops-roundtrip", raw (withGate planGateV16 old) == Right (withGate planGateV16 old))]
    check (label, verdict) =
      if verdict
        then putStrLn ("PASS gate-v16 " ++ label) >> return 0
        else hPutStrLn stderr ("FAIL gate-v16 " ++ label) >> return 1

-- | Additive v1.8 division seam (Goal29 step5): the v1.7 grammar
-- plus @fdiv@/@ddiv@. Failing-first on the pre-seam parent: without
-- the division guards, the v14/v15/v16/v17 raw and typed legs below
-- FAIL because division is admitted wherever the FP family passes;
-- after the guards they PASS. Refusal carriers hold the single op
-- alone, so old-gate diagnostics name the op itself. Valid carriers
-- mirror the v1.4 FP bodies. All execution is UNRUN here.
checkGateV18 :: Plan -> IO Int
checkGateV18 old = fmap sum (mapM check vectors)
  where
    withGate gate p = p {pAdmission = (pAdmission p) {aGate = gate}}
    slots = [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
    readBank bank slot = [OALoad 1, OGetField, OLdcInt bank, OLALoad, OLStore slot]
    prefix = [OLabel "entry" [0, 1]] ++ readBank 0 2 ++ readBank 1 4
    suffix = [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
    floatLoad slot = [OLLoad slot, OL2I, OIntBitsToFloat]
    doubleLoad slot = [OLLoad slot, OLongBitsToDouble]
    make body = (withGate planGateV18 old) {pSlots = slots, pCode = prefix ++ body ++ suffix}
    raw p = parseJson (encodePlan p) >>= decodePlan
    bare name = "{\"op\":\"" ++ name ++ "\"}"
    rawMutation p needle replacement = case replaceOnce needle replacement (encodePlan p) of
      Nothing -> False
      Just text -> isLeft (parseJson text >>= decodePlan)
    refused body = isLeft (validatePlan (make body))
    accepted p = isRight (validatePlan p)
    divOps = [(OFDiv, "fdiv"), (ODDiv, "ddiv")]
    oldGates = [planGate, planGateV11, planGateV12, planGateV13]
    midGates = [planGateV14, planGateV15, planGateV16, planGateV17]
    perOp (op, name) =
      let carrier = make [op]
          encoded = bare name `isInfixOf` encodePlan carrier
      in [ ("v18-bare-codec-" ++ name, encoded && raw carrier == Right carrier)
         , ("v18-extra-operand-" ++ name,
             rawMutation carrier (bare name) ("{\"op\":\"" ++ name ++ "\",\"slot\":2}"))
         , ("v18-duplicate-key-" ++ name,
             rawMutation carrier (bare name) ("{\"op\":\"" ++ name ++ "\",\"op\":\"" ++ name ++ "\"}"))
         ] ++ concat
           [ [ (gate ++ "-raw-refuses-" ++ name,
                 raw (withGate gate carrier) == Left ("unknown op: " ++ name))
             , (gate ++ "-typed-refuses-" ++ name,
                 validatePlan (withGate gate carrier) == Left "FP op requires gate native-plan-v1.4")
             ] | gate <- oldGates ]
           ++ concat
           [ [ (gate ++ "-raw-refuses-" ++ name,
                 raw (withGate gate carrier) == Left ("unknown op: " ++ name))
             , (gate ++ "-typed-refuses-" ++ name,
                 validatePlan (withGate gate carrier) == Left "division op requires gate native-plan-v1.8")
             ] | gate <- midGates ]
           ++ [("unknown-raw-refuses-" ++ name,
                 raw (withGate "native-plan-future" carrier) == Left ("unknown op: " ++ name))]
    floatInputs = floatLoad 2 ++ floatLoad 4
    doubleInputs = doubleLoad 2 ++ doubleLoad 4
    floatReturn = [OFloatToRawIntBits, OI2L, OLdcLong 4294967295, OLAnd, OLStore 6]
    floatDivBody = floatInputs ++ [OFDiv] ++ floatReturn
    doubleDivBody = doubleInputs ++ [ODDiv, ODoubleToRawLongBits, OLStore 6]
    floatDivPlan = make floatDivBody
    doubleDivPlan = make doubleDivBody
    badStacks =
      [ ("fdiv-double-category2", doubleInputs ++ [OFDiv] ++ floatReturn)
      , ("ddiv-float-category1", floatInputs ++ [ODDiv, ODoubleToRawLongBits, OLStore 6])
      , ("fdiv-one-value", floatLoad 2 ++ [OFDiv] ++ floatReturn)
      , ("ddiv-one-value", doubleLoad 2 ++ [ODDiv, ODoubleToRawLongBits, OLStore 6])
      ]
    tailWorker = WorkerIdent "main" "Main" "tailcaller" "v"
    tailMethod = MethodRef "hs/main/Main" "b7"
    tailOwner = mOwner tailMethod
    tailTarget = TargetBinding "binding" "main" "Main" "callee" "v" Nothing Nothing
      (MethodRef tailOwner "b9") (tailOwner ++ ".class")
    tailPlan = (withGate planGateV18 old)
      { pWorker = tailWorker
      , pMethod = tailMethod
      , pSlots = [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
      , pCode =
          [ OLabel "entry" [0, 1]
          , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
          , OLLoad 2, OLdcLong 2, OLAdd, OLStore 4
          , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore
          , OALoad 1, OALoad 0, OGetOwnInfo tailTarget, OPutNext, OLdcInt 0, OIReturn
          ]
      , pAdmission = (pAdmission old) {aWorker = tailWorker, aGate = planGateV18}
      }
    vectors = concatMap perOp divOps
      ++ [("v18-valid-float-div", accepted floatDivPlan)]
      ++ [("v18-valid-double-div", accepted doubleDivPlan)]
      ++ [("v18-roundtrip-float-div", raw floatDivPlan == Right floatDivPlan)]
      ++ [("v18-roundtrip-double-div", raw doubleDivPlan == Right doubleDivPlan)]
      ++ [("v18-bad-stack-" ++ name, refused body) | (name, body) <- badStacks]
      ++ [("v18-tail-refuses", validatePlan tailPlan == Left "tail ops require gate native-plan-v1.5")]
      ++ [("v18-tail-raw-refuses", raw (withGate planGateV18 tailPlan) == Left "unknown op: get_own_info")]
      ++ [("v18-oldops-roundtrip", raw (withGate planGateV18 old) == Right (withGate planGateV18 old))]
      ++ [("v18-mul-still-valid", validatePlan (make (floatLoad 2 ++ floatLoad 4 ++ [OFMul] ++ floatReturn)) == Right ())]
    check (label, verdict) =
      if verdict
        then putStrLn ("PASS gate-v18 " ++ label) >> return 0
        else hPutStrLn stderr ("FAIL gate-v18 " ++ label) >> return 1

-- | Additive v1.9 conversion seam (Goal29 step5): the v1.8 grammar
-- plus @f2d@/@d2f@. Failing-first on the pre-seam parent: without
-- the conversion guards, the v14-v18 raw and typed legs below FAIL
-- because conversions decode wherever the FP family passes; after
-- the guards they PASS. Refusal carriers hold the single op alone,
-- so old-gate diagnostics name the op itself. Valid carriers mirror
-- the v1.4 FP bodies; the D2F carrier reuses the floatmask return
-- template, which additionally proves the l2i/i2l template allowlist
-- admits v1.9. Transition-level boundaries only: value-level RNE,
-- signed-zero, subnormal, and overflow semantics are NOT proven here;
-- they are owed to capture/native qualification, still UNRUN.
checkGateV19 :: Plan -> IO Int
checkGateV19 old = fmap sum (mapM check vectors)
  where
    withGate gate p = p {pAdmission = (pAdmission p) {aGate = gate}}
    slots = [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
    readBank bank slot = [OALoad 1, OGetField, OLdcInt bank, OLALoad, OLStore slot]
    prefix = [OLabel "entry" [0, 1]] ++ readBank 0 2 ++ readBank 1 4
    suffix = [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
    floatLoad slot = [OLLoad slot, OL2I, OIntBitsToFloat]
    doubleLoad slot = [OLLoad slot, OLongBitsToDouble]
    make body = (withGate planGateV19 old) {pSlots = slots, pCode = prefix ++ body ++ suffix}
    raw p = parseJson (encodePlan p) >>= decodePlan
    bare name = "{\"op\":\"" ++ name ++ "\"}"
    rawMutation p needle replacement = case replaceOnce needle replacement (encodePlan p) of
      Nothing -> False
      Just text -> isLeft (parseJson text >>= decodePlan)
    refused body = isLeft (validatePlan (make body))
    accepted p = isRight (validatePlan p)
    convOps = [(OFF2d, "f2d"), (OD2f, "d2f")]
    oldGates = [planGate, planGateV11, planGateV12, planGateV13]
    midGates = [planGateV14, planGateV15, planGateV16, planGateV17, planGateV18]
    perOp (op, name) =
      let carrier = make [op]
          encoded = bare name `isInfixOf` encodePlan carrier
      in [ ("v19-bare-codec-" ++ name, encoded && raw carrier == Right carrier)
         , ("v19-extra-operand-" ++ name,
             rawMutation carrier (bare name) ("{\"op\":\"" ++ name ++ "\",\"slot\":2}"))
         , ("v19-duplicate-key-" ++ name,
             rawMutation carrier (bare name) ("{\"op\":\"" ++ name ++ "\",\"op\":\"" ++ name ++ "\"}"))
         ] ++ concat
           [ [ (gate ++ "-raw-refuses-" ++ name,
                 raw (withGate gate carrier) == Left ("unknown op: " ++ name))
             , (gate ++ "-typed-refuses-" ++ name,
                 validatePlan (withGate gate carrier) == Left "FP op requires gate native-plan-v1.4")
             ] | gate <- oldGates ]
           ++ concat
           [ [ (gate ++ "-raw-refuses-" ++ name,
                 raw (withGate gate carrier) == Left ("unknown op: " ++ name))
             , (gate ++ "-typed-refuses-" ++ name,
                 validatePlan (withGate gate carrier) == Left "conversion op requires gate native-plan-v1.9")
             ] | gate <- midGates ]
           ++ [("unknown-raw-refuses-" ++ name,
                 raw (withGate "native-plan-future" carrier) == Left ("unknown op: " ++ name))]
    floatInputs = floatLoad 2 ++ floatLoad 4
    doubleInputs = doubleLoad 2 ++ doubleLoad 4
    floatReturn = [OFloatToRawIntBits, OI2L, OLdcLong 4294967295, OLAnd, OLStore 6]
    doubleReturn = [ODoubleToRawLongBits, OLStore 6]
    floatConvBody = floatLoad 2 ++ [OFF2d] ++ doubleReturn
    doubleConvBody = doubleLoad 2 ++ [OD2f] ++ floatReturn
    floatConvPlan = make floatConvBody
    doubleConvPlan = make doubleConvBody
    badStacks =
      [ ("f2d-double-category", doubleInputs ++ [OFF2d] ++ doubleReturn)
      , ("d2f-float-category", floatInputs ++ [OD2f] ++ floatReturn)
      , ("f2d-underflow", [OFF2d] ++ doubleReturn)
      , ("d2f-underflow", [OD2f] ++ floatReturn)
      ]
    vectors = concatMap perOp convOps
      ++ [("v19-valid-f2d", accepted floatConvPlan)]
      ++ [("v19-valid-d2f", accepted doubleConvPlan)]
      ++ [("v19-roundtrip-f2d", raw floatConvPlan == Right floatConvPlan)]
      ++ [("v19-roundtrip-d2f", raw doubleConvPlan == Right doubleConvPlan)]
      ++ [("v19-bad-stack-" ++ name, refused body) | (name, body) <- badStacks]
      ++ [("v19-div-still-valid", validatePlan (make (floatInputs ++ [OFDiv] ++ floatReturn)) == Right ())]
      ++ [("v19-mul-still-valid", validatePlan (make (floatInputs ++ [OFMul] ++ floatReturn)) == Right ())]
      ++ [("v19-oldops-roundtrip", raw (withGate planGateV19 old) == Right (withGate planGateV19 old))]
    check (label, verdict) =
      if verdict
        then putStrLn ("PASS gate-v19 " ++ label) >> return 0
        else hPutStrLn stderr ("FAIL gate-v19 " ++ label) >> return 1

-- | Additive v1.10 sqrt seam (Goal29 step5): the v1.9 grammar plus
-- @dsqrt@. Failing-first on the pre-seam parent: without the sqrt
-- guards, the v14-v19 raw and typed legs below FAIL because sqrt
-- decodes wherever the FP family passes; after the guards they PASS.
-- Refusal carriers hold the single op alone, so old-gate diagnostics
-- name the op itself. Valid carriers mirror the v1.9 conversion
-- bodies; the float carrier composes the existing OFF2d/OD2f ops
-- around ODSqrt, which additionally proves v1.10 inherits the v1.9
-- conversion vocabulary. Transition-level boundaries only:
-- value-level sqrt semantics are NOT proven here; they are owed to
-- capture/native qualification, still UNRUN.
checkGateV110 :: Plan -> IO Int
checkGateV110 old = fmap sum (mapM check vectors)
  where
    withGate gate p = p {pAdmission = (pAdmission p) {aGate = gate}}
    slots = [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
    readBank bank slot = [OALoad 1, OGetField, OLdcInt bank, OLALoad, OLStore slot]
    prefix = [OLabel "entry" [0, 1]] ++ readBank 0 2 ++ readBank 1 4
    suffix = [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
    floatLoad slot = [OLLoad slot, OL2I, OIntBitsToFloat]
    doubleLoad slot = [OLLoad slot, OLongBitsToDouble]
    make body = (withGate planGateV110 old) {pSlots = slots, pCode = prefix ++ body ++ suffix}
    raw p = parseJson (encodePlan p) >>= decodePlan
    bare name = "{\"op\":\"" ++ name ++ "\"}"
    rawMutation p needle replacement = case replaceOnce needle replacement (encodePlan p) of
      Nothing -> False
      Just text -> isLeft (parseJson text >>= decodePlan)
    refused body = isLeft (validatePlan (make body))
    accepted p = isRight (validatePlan p)
    sqrtOps = [(ODSqrt, "dsqrt")]
    oldGates = [planGate, planGateV11, planGateV12, planGateV13]
    midGates = [planGateV14, planGateV15, planGateV16, planGateV17, planGateV18, planGateV19]
    perOp (op, name) =
      let carrier = make [op]
          encoded = bare name `isInfixOf` encodePlan carrier
      in [ ("v110-bare-codec-" ++ name, encoded && raw carrier == Right carrier)
         , ("v110-extra-operand-" ++ name,
             rawMutation carrier (bare name) ("{\"op\":\"" ++ name ++ "\",\"slot\":2}"))
         , ("v110-duplicate-key-" ++ name,
             rawMutation carrier (bare name) ("{\"op\":\"" ++ name ++ "\",\"op\":\"" ++ name ++ "\"}"))
         ] ++ concat
           [ [ (gate ++ "-raw-refuses-" ++ name,
                 raw (withGate gate carrier) == Left ("unknown op: " ++ name))
             , (gate ++ "-typed-refuses-" ++ name,
                 validatePlan (withGate gate carrier) == Left "FP op requires gate native-plan-v1.4")
             ] | gate <- oldGates ]
           ++ concat
           [ [ (gate ++ "-raw-refuses-" ++ name,
                 raw (withGate gate carrier) == Left ("unknown op: " ++ name))
             , (gate ++ "-typed-refuses-" ++ name,
                 validatePlan (withGate gate carrier) == Left "sqrt op requires gate native-plan-v1.10")
             ] | gate <- midGates ]
           ++ [("unknown-raw-refuses-" ++ name,
                 raw (withGate "native-plan-future" carrier) == Left ("unknown op: " ++ name))]
    floatInputs = floatLoad 2 ++ floatLoad 4
    doubleInputs = doubleLoad 2 ++ doubleLoad 4
    floatReturn = [OFloatToRawIntBits, OI2L, OLdcLong 4294967295, OLAnd, OLStore 6]
    doubleReturn = [ODoubleToRawLongBits, OLStore 6]
    doubleSqrtBody = doubleLoad 2 ++ [ODSqrt] ++ doubleReturn
    floatSqrtBody = floatLoad 2 ++ [OFF2d, ODSqrt, OD2f] ++ floatReturn
    doubleSqrtPlan = make doubleSqrtBody
    floatSqrtPlan = make floatSqrtBody
    badStacks =
      [ ("dsqrt-float-category", floatInputs ++ [ODSqrt] ++ doubleReturn)
      , ("dsqrt-underflow", [ODSqrt] ++ doubleReturn)
      ]
    vectors = concatMap perOp sqrtOps
      ++ [("v110-valid-dsqrt", accepted doubleSqrtPlan)]
      ++ [("v110-valid-float-sqrt", accepted floatSqrtPlan)]
      ++ [("v110-double-code-23", length (pCode doubleSqrtPlan) == 23)]
      ++ [("v110-float-code-29", length (pCode floatSqrtPlan) == 29)]
      ++ [("v110-roundtrip-dsqrt", raw doubleSqrtPlan == Right doubleSqrtPlan)]
      ++ [("v110-roundtrip-float-sqrt", raw floatSqrtPlan == Right floatSqrtPlan)]
      ++ [("v110-bad-stack-" ++ name, refused body) | (name, body) <- badStacks]
      ++ [("v110-ddiv-still-valid", validatePlan (make (doubleInputs ++ [ODDiv] ++ doubleReturn)) == Right ())]
      ++ [("v110-f2d-still-valid", validatePlan (make (floatLoad 2 ++ [OFF2d] ++ doubleReturn)) == Right ())]
      ++ [("v110-oldops-roundtrip", raw (withGate planGateV110 old) == Right (withGate planGateV110 old))]
    check (label, verdict) =
      if verdict
        then putStrLn ("PASS gate-v110 " ++ label) >> return 0
        else hPutStrLn stderr ("FAIL gate-v110 " ++ label) >> return 1

-- | Additive v1.7 multiply seam (Goal29 step5): the v1.6 grammar
-- plus @fmul@/@dmul@. Failing-first on the pre-seam parent: on
-- 4dfa55e57 the v14/v15/v16 raw and typed legs below FAIL because
-- multiply is admitted under legacy gates; after the vocabulary
-- guards they PASS. Refusal carriers hold the single op alone, so
-- old-gate diagnostics name the op itself. Valid carriers mirror the
-- v1.4 FP bodies. All execution is UNRUN here.
checkGateV17 :: Plan -> IO Int
checkGateV17 old = fmap sum (mapM check vectors)
  where
    withGate gate p = p {pAdmission = (pAdmission p) {aGate = gate}}
    slots = [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
    readBank bank slot = [OALoad 1, OGetField, OLdcInt bank, OLALoad, OLStore slot]
    prefix = [OLabel "entry" [0, 1]] ++ readBank 0 2 ++ readBank 1 4
    suffix = [OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn]
    floatLoad slot = [OLLoad slot, OL2I, OIntBitsToFloat]
    doubleLoad slot = [OLLoad slot, OLongBitsToDouble]
    make body = (withGate planGateV17 old) {pSlots = slots, pCode = prefix ++ body ++ suffix}
    raw p = parseJson (encodePlan p) >>= decodePlan
    bare name = "{\"op\":\"" ++ name ++ "\"}"
    rawMutation p needle replacement = case replaceOnce needle replacement (encodePlan p) of
      Nothing -> False
      Just text -> isLeft (parseJson text >>= decodePlan)
    refused body = isLeft (validatePlan (make body))
    accepted p = isRight (validatePlan p)
    mulOps = [(OFMul, "fmul"), (ODMul, "dmul")]
    oldGates = [planGate, planGateV11, planGateV12, planGateV13]
    midGates = [planGateV14, planGateV15, planGateV16]
    perOp (op, name) =
      let carrier = make [op]
          encoded = bare name `isInfixOf` encodePlan carrier
      in [ ("v17-bare-codec-" ++ name, encoded && raw carrier == Right carrier)
         , ("v17-extra-operand-" ++ name,
             rawMutation carrier (bare name) ("{\"op\":\"" ++ name ++ "\",\"slot\":2}"))
         , ("v17-duplicate-key-" ++ name,
             rawMutation carrier (bare name) ("{\"op\":\"" ++ name ++ "\",\"op\":\"" ++ name ++ "\"}"))
         ] ++ concat
           [ [ (gate ++ "-raw-refuses-" ++ name,
                 raw (withGate gate carrier) == Left ("unknown op: " ++ name))
             , (gate ++ "-typed-refuses-" ++ name,
                 validatePlan (withGate gate carrier) == Left "FP op requires gate native-plan-v1.4")
             ] | gate <- oldGates ]
           ++ concat
           [ [ (gate ++ "-raw-refuses-" ++ name,
                 raw (withGate gate carrier) == Left ("unknown op: " ++ name))
             , (gate ++ "-typed-refuses-" ++ name,
                 validatePlan (withGate gate carrier) == Left "multiply op requires gate native-plan-v1.7")
             ] | gate <- midGates ]
           ++ [("unknown-raw-refuses-" ++ name,
                 raw (withGate "native-plan-future" carrier) == Left ("unknown op: " ++ name))]
    floatInputs = floatLoad 2 ++ floatLoad 4
    doubleInputs = doubleLoad 2 ++ doubleLoad 4
    floatReturn = [OFloatToRawIntBits, OI2L, OLdcLong 4294967295, OLAnd, OLStore 6]
    floatMulBody = floatInputs ++ [OFMul] ++ floatReturn
    doubleMulBody = doubleInputs ++ [ODMul, ODoubleToRawLongBits, OLStore 6]
    floatMulPlan = make floatMulBody
    doubleMulPlan = make doubleMulBody
    badStacks =
      [ ("fmul-double-category2", doubleInputs ++ [OFMul] ++ floatReturn)
      , ("dmul-float-category1", floatInputs ++ [ODMul, ODoubleToRawLongBits, OLStore 6])
      , ("fmul-one-value", floatLoad 2 ++ [OFMul] ++ floatReturn)
      , ("dmul-one-value", doubleLoad 2 ++ [ODMul, ODoubleToRawLongBits, OLStore 6])
      ]
    tailWorker = WorkerIdent "main" "Main" "tailcaller" "v"
    tailMethod = MethodRef "hs/main/Main" "b8"
    tailOwner = mOwner tailMethod
    tailTarget = TargetBinding "binding" "main" "Main" "callee" "v" Nothing Nothing
      (MethodRef tailOwner "b9") (tailOwner ++ ".class")
    tailPlan = (withGate planGateV17 old)
      { pWorker = tailWorker
      , pMethod = tailMethod
      , pSlots = [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
      , pCode =
          [ OLabel "entry" [0, 1]
          , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
          , OLLoad 2, OLdcLong 2, OLAdd, OLStore 4
          , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore
          , OALoad 1, OALoad 0, OGetOwnInfo tailTarget, OPutNext, OLdcInt 0, OIReturn
          ]
      , pAdmission = (pAdmission old) {aWorker = tailWorker, aGate = planGateV17}
      }
    vectors = concatMap perOp mulOps
      ++ [("v17-valid-float-mul", accepted floatMulPlan)]
      ++ [("v17-valid-double-mul", accepted doubleMulPlan)]
      ++ [("v17-roundtrip-float-mul", raw floatMulPlan == Right floatMulPlan)]
      ++ [("v17-roundtrip-double-mul", raw doubleMulPlan == Right doubleMulPlan)]
      ++ [("v17-bad-stack-" ++ name, refused body) | (name, body) <- badStacks]
      ++ [("v17-tail-refuses", validatePlan tailPlan == Left "tail ops require gate native-plan-v1.5")]
      ++ [("v17-tail-raw-refuses", raw (withGate planGateV17 tailPlan) == Left "unknown op: get_own_info")]
      ++ [("v17-oldops-roundtrip", raw (withGate planGateV17 old) == Right (withGate planGateV17 old))]
    check (label, verdict) =
      if verdict
        then putStrLn ("PASS gate-v17 " ++ label) >> return 0
        else hPutStrLn stderr ("FAIL gate-v17 " ++ label) >> return 1

-- | ADR 0029 v1.5's single saturated tail-transfer model. These are
-- serialization and plan-validation controls only; the target binding is
-- synthetic and is not evidence of JSTG capture or Codegen resolution.
checkGateV15 :: Plan -> IO Int
checkGateV15 old = fmap sum (mapM check vectors)
  where
    callerWorker = WorkerIdent "main" "Main" "caller" "v"
    callerMethod = MethodRef "hs/main/Main" "b7"
    owner = mOwner callerMethod
    target = TargetBinding "binding" "main" "Main" "callee" "v" Nothing Nothing
      (MethodRef owner "b9") (owner ++ ".class")
    slots = [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
    codeFor tb =
      [ OLabel "entry" [0, 1]
      , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
      , OLLoad 2, OLdcLong 2, OLAdd, OLStore 4
      , OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore
      , OALoad 1, OALoad 0, OGetOwnInfo tb, OPutNext, OLdcInt 0, OIReturn
      ]
    makeWith tb = old
      { pWorker = callerWorker
      , pMethod = callerMethod
      , pSlots = slots
      , pCode = codeFor tb
      , pAdmission = (pAdmission old) {aWorker = callerWorker, aGate = planGateV15}
      }
    plan = makeWith target
    withCode code = plan {pCode = code}
    withGate gate p = p {pAdmission = (pAdmission p) {aGate = gate}}
    roundtrip p = (parseJson (encodePlan p) >>= decodePlan) == Right p
    rawRefuses text = case parseJson text of
      Left _ -> True
      Right value -> isLeft (decodePlan value)
    rawValidatedRefuses text = case rawPlan text of
      Left _ -> True
      Right decoded -> isLeft (validatePlan decoded)
    rawPlan text = parseJson text >>= decodePlan
    rawEdit needle replacement p = replaceOnce needle replacement (encodePlan p)
    valid = isRight (validatePlan plan)
    identityNeedle = "\"identity\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"callee\",\"ns\":\"v\",\"unit\":\"main\"}"
    oldGates = [planGate, planGateV11, planGateV12, planGateV13, planGateV14]
    oldGateCases = concat
      [ [ (gate ++ "-typed-refuses-v15-ops", isLeft (validatePlan (withGate gate plan)))
        , (gate ++ "-raw-refuses-get-own-info", rawPlan (encodePlan (withGate gate plan)) == Left "unknown op: get_own_info")
        ] | gate <- oldGates ]
    terminal = drop 15 (pCode plan)
    targetOrdinal p = case [tbOrd tb | OGetOwnInfo tb <- pCode p] of
      [value] -> value
      _ -> Nothing
    splitAtCode n code = let (left, right) = splitAt n code in left ++ [OLabel "split" [0, 1, 2, 4]] ++ right
    removeAt n code = take n code ++ drop (n + 1) code
    replaceAt n value code = take n code ++ [value] ++ drop (n + 1) code
    addFiller count code =
      let (prefix, suffix) = splitAt 10 code
      in prefix ++ [OLabel "budget" [0, 1, 2, 4]]
           ++ concat (replicate count [OLLoad 4, OLStore 4]) ++ suffix
    addFillerWithoutLabel count code =
      let (prefix, suffix) = splitAt 10 code
      in prefix ++ concat (replicate count [OLLoad 4, OLStore 4]) ++ suffix
    identityMutation replacement = rawEdit identityNeedle replacement plan
    validRawTarget text = case rawPlan text of
      Right decoded -> isRight (validatePlan decoded)
      Left _ -> False
    withRawOrd number = identityMutation
      ("\"identity\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"callee\",\"ns\":\"v\",\"ord\":" ++ number ++ ",\"unit\":\"main\"}")
    exactKeysCases =
      [ ("identity-missing-entity", identityMutation "\"identity\":{\"module\":\"Main\",\"name\":\"callee\",\"ns\":\"v\",\"unit\":\"main\"}")
      , ("identity-duplicate-entity", identityMutation "\"identity\":{\"entity\":\"binding\",\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"callee\",\"ns\":\"v\",\"unit\":\"main\"}")
      , ("identity-null-entity", identityMutation "\"identity\":{\"entity\":null,\"module\":\"Main\",\"name\":\"callee\",\"ns\":\"v\",\"unit\":\"main\"}")
      , ("identity-parent-null", identityMutation "\"identity\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"callee\",\"ns\":\"v\",\"parent\":null,\"unit\":\"main\"}")
      , ("identity-parent-empty", identityMutation "\"identity\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"callee\",\"ns\":\"v\",\"parent\":\"\",\"unit\":\"main\"}")
      , ("identity-parent-string", identityMutation "\"identity\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"callee\",\"ns\":\"v\",\"parent\":\"P\",\"unit\":\"main\"}")
      , ("identity-entity-wrong", identityMutation "\"identity\":{\"entity\":\"function\",\"module\":\"Main\",\"name\":\"callee\",\"ns\":\"v\",\"unit\":\"main\"}")
      , ("identity-ns-wrong", identityMutation "\"identity\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"callee\",\"ns\":\"f\",\"unit\":\"main\"}")
      , ("identity-name-empty", identityMutation "\"identity\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"\",\"ns\":\"v\",\"unit\":\"main\"}")
      , ("identity-unknown-key", identityMutation "\"identity\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"callee\",\"ns\":\"v\",\"unit\":\"main\",\"x\":0}")
      ]
    targetClass = "\"class_entry\":\"" ++ owner ++ ".class\""
    targetWire = "\"target\":{\"class_entry\":\"" ++ owner
      ++ ".class\",\"identity\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"callee\",\"ns\":\"v\",\"unit\":\"main\"},\"method\":{\"name\":\"b9\",\"owner\":\"" ++ owner ++ "\"}}"
    ownInfoWire = "\"op\":\"get_own_info\"," ++ targetWire
    putNextWire = "\"op\":\"put_next\""
    rawTargetEdit needle replacement = rawEdit needle replacement plan
    invalidIds = [
      ("identity-ord-null", withRawOrd "null"), ("identity-ord-bool", withRawOrd "true"),
      ("identity-ord-float", withRawOrd "1.0"), ("identity-ord-negative", withRawOrd "-1"),
      ("identity-ord-range", withRawOrd "2147483648"), ("identity-ord-leading-zero", withRawOrd "01")]
    rawOpCases =
      [ ("get-own-info-extra-key", rawEdit "\"op\":\"get_own_info\",\"target\":" "\"op\":\"get_own_info\",\"extra\":0,\"target\":" plan)
      , ("get-own-info-missing-target", rawEdit ownInfoWire "\"op\":\"get_own_info\"" plan)
      , ("get-own-info-null-target", rawEdit targetWire "\"target\":null" plan)
      , ("get-own-info-duplicate-op", rawEdit "\"op\":\"get_own_info\"" "\"op\":\"get_own_info\",\"op\":\"get_own_info\"" plan)
      , ("put-next-extra-key", rawEdit putNextWire "\"op\":\"put_next\",\"extra\":0" plan)
      , ("put-next-duplicate-op", rawEdit putNextWire "\"op\":\"put_next\",\"op\":\"put_next\"" plan)
      ]
    targetMutationCases =
      [ ("target-extra-key", rawTargetEdit targetClass (targetClass ++ ",\"extra\":0"))
      , ("target-method-extra-key", rawTargetEdit "\"method\":{\"name\":\"b9\",\"owner\":"
          "\"method\":{\"extra\":0,\"name\":\"b9\",\"owner\":")
      , ("target-method-missing-name", rawTargetEdit "\"method\":{\"name\":\"b9\"," "\"method\":{")
      , ("target-method-missing-owner", rawTargetEdit ("\"method\":{\"name\":\"b9\",\"owner\":\"" ++ owner ++ "\"}") "\"method\":{\"name\":\"b9\"}")
      , ("target-method-duplicate-owner", rawTargetEdit ("\"method\":{\"name\":\"b9\",\"owner\":\"" ++ owner)
          ("\"method\":{\"name\":\"b9\",\"owner\":\"" ++ owner ++ "\",\"owner\":\"" ++ owner))
      , ("target-class-missing", rawTargetEdit (targetClass ++ ",") "")
      , ("target-class-null", rawTargetEdit targetClass "\"class_entry\":null")
      , ("target-wrong-owner", rawTargetEdit ("\"method\":{\"name\":\"b9\",\"owner\":\"" ++ owner ++ "\"}")
          "\"method\":{\"name\":\"b9\",\"owner\":\"hs/other/Owner\"}")
      , ("target-wrong-class", rawTargetEdit (owner ++ ".class") "hs/main/Other.class")
      , ("target-self-method", rawTargetEdit "\"name\":\"b9\"" "\"name\":\"b7\"")
      , ("target-label-too-large", rawTargetEdit "\"name\":\"b9\"" "\"name\":\"b2147483648\"")
      , ("target-label-leading-zero", rawTargetEdit "\"name\":\"b9\"" "\"name\":\"b01\"")
      , ("target-label-non-ascii-digit", rawTargetEdit "\"name\":\"b9\"" "\"name\":\"b١\"")
      ]
    inheritedFloatCode = insertManyAt 10
      [ OLLoad 4, OL2I, OIntBitsToFloat, OFloatToRawIntBits, OI2L
      , OLdcLong 4294967295, OLAnd, OLStore 6
      ] (pCode plan)
    inheritedFloatPlan = plan
      { pSlots = slots ++ [SlotDecl 6 2 TyLong]
      , pCode = inheritedFloatCode
      }
    identityContextCases =
      [ ("identity-unit-context", identityMutation "\"identity\":{\"entity\":\"binding\",\"module\":\"Main\",\"name\":\"callee\",\"ns\":\"v\",\"unit\":\"other\"}")
      , ("identity-module-context", identityMutation "\"identity\":{\"entity\":\"binding\",\"module\":\"Other\",\"name\":\"callee\",\"ns\":\"v\",\"unit\":\"main\"}")
      ]
    typedTargets =
      [ ("typed-parent-refused", target {tbParent = Just "parent"})
      , ("typed-empty-entity-refused", target {tbEntity = ""})
      , ("typed-ns-refused", target {tbNs = "f"})
      , ("typed-empty-unit-refused", target {tbUnit = ""})
      , ("typed-empty-module-refused", target {tbModule = ""})
      , ("typed-empty-name-refused", target {tbName = ""})
      , ("typed-unit-context-refused", target {tbUnit = "other"})
      , ("typed-module-context-refused", target {tbModule = "Other"})
      , ("typed-entity-kind-refused", target {tbEntity = "function"})
      , ("typed-ord-negative-refused", target {tbOrd = Just (-1)})
      , ("typed-ord-range-refused", target {tbOrd = Just 2147483648})
      , ("typed-owner-refused", target {tbMethod = MethodRef "hs/other/Owner" "b9"})
      , ("typed-class-refused", target {tbClassEntry = "hs/main/Other.class"})
      , ("typed-self-refused", target {tbMethod = MethodRef owner (mName callerMethod)})
      ]
    mutations =
      [ ("wrong-w0-bank-one", replaceAt 12 (OLdcInt 1) (pCode plan))
      , ("missing-fiber-load", removeAt 15 (pCode plan))
      , ("missing-code-load", removeAt 16 (pCode plan))
      , ("info-outside-terminal", insertManyAt 10 [OALoad 1, OALoad 0, OGetOwnInfo target, OPutNext] (pCode plan))
      , ("duplicate-info-put-pair", insertManyAt 15 [OALoad 1, OALoad 0, OGetOwnInfo target, OPutNext] (pCode plan))
      , ("return-two-instead-of-continue-zero", replaceAt 19 (OLdcInt 2) (pCode plan))
      , ("split-transfer-template", splitAtCode 18 (pCode plan))
      , ("missing-w0-write", removeAt 14 (pCode plan))
      , ("w0-write-from-uninitialized-long", removeAt 9 (pCode plan))
      ]
    insertManyAt n values code = take n code ++ values ++ drop n code
    budget64 = addFiller 20 (pCode plan)
    budget65 = addFillerWithoutLabel 21 (pCode plan)
    vectors =
      [ ("v15-exact-plan-valid", valid)
      , ("v15-21-serialized-23-expanded", length (pCode plan) == 21
          && length (pCode plan) + 2 * length [() | OGetOwnInfo _ <- pCode plan] == 23)
      , ("v15-slots-and-terminal", pSlots plan == slots && pWorker plan == callerWorker
          && pMethod plan == callerMethod && terminal ==
          [OALoad 1, OALoad 0, OGetOwnInfo target, OPutNext, OLdcInt 0, OIReturn])
      , ("v15-canonical-roundtrip", valid && roundtrip plan)
      , ("v15-inherits-v14-float-roundtrip-template", isRight (validatePlan inheritedFloatPlan))
      , ("v15-inherited-float-mask-mutation-refused", isLeft (validatePlan
          (inheritedFloatPlan {pCode = replaceAt 15 (OLdcLong 4294967294) inheritedFloatCode})))
      , ("v15-canonical-target-label-max-valid", isRight (validatePlan
          (makeWith (target {tbMethod = MethodRef owner "b2147483647"}))))
      , ("v15-canonical-target-label-max-wire-valid", maybe False validRawTarget
          (rawTargetEdit "\"name\":\"b9\"" "\"name\":\"b2147483647\"" plan))
      , ("v15-optional-ord-presence-zero", let withZero = makeWith (target {tbOrd = Just 0})
          in isRight (validatePlan withZero) && encodePlan withZero /= encodePlan plan
             && roundtrip withZero && rawPlan (encodePlan plan) == Right plan)
      , ("v15-optional-ord-zero-wire-valid", maybe False (\text -> case rawPlan text of
          Right decoded -> isRight (validatePlan decoded) && targetOrdinal decoded == Just 0
          Left _ -> False) (withRawOrd "0"))
      , ("v15-ord-max-valid", isRight (validatePlan (makeWith (target {tbOrd = Just 2147483647}))))
      , ("v15-ord-max-wire-valid", maybe False (\text -> case rawPlan text of
          Right decoded -> isRight (validatePlan decoded) && targetOrdinal decoded == Just 2147483647
          Left _ -> False) (withRawOrd "2147483647"))
      , ("v15-parent-not-laundered-by-encoder", let malformed = makeWith (target {tbParent = Just "P"})
          in isLeft (validatePlan malformed) && "\"parent\"" `isInfixOf` encodePlan malformed
             && rawRefuses (encodePlan malformed))
      , ("v15-expanded-cap64-valid", length budget64 == 62
          && length budget64 + 2 == 64 && isRight (validatePlan (withCode budget64)))
      , ("v15-expanded-cap65-refused-under-serialized64", length budget65 == 63
          && length budget65 <= limitMaxInstructions && isLeft (validatePlan (withCode budget65)))
      ]
      ++ [ ("v15-target-binding-" ++ label, isLeft (validatePlan (makeWith tb))) | (label, tb) <- typedTargets ]
      ++ [ ("v15-refusal-" ++ label, isLeft (validatePlan (withCode code))) | (label, code) <- mutations ]
      ++ [ ("v15-raw-refusal-" ++ label, maybe False rawRefuses text) | (label, text) <- exactKeysCases ]
      ++ [ ("v15-raw-refusal-" ++ label, maybe False rawRefuses text) | (label, text) <- invalidIds ]
      ++ [ ("v15-raw-op-refusal-" ++ label, maybe False rawRefuses text) | (label, text) <- rawOpCases ]
      ++ [ ("v15-context-refusal-" ++ label, maybe False rawValidatedRefuses text) | (label, text) <- identityContextCases ]
      ++ [ ("v15-target-refusal-" ++ label, maybe False rawValidatedRefuses text) | (label, text) <- targetMutationCases ]
      ++ [ ("v15-old-gate-" ++ label, verdict) | (label, verdict) <- oldGateCases ]
    check (label, verdict) =
      if verdict
        then putStrLn ("PASS gate-v15 " ++ label) >> return 0
        else hPutStrLn stderr ("FAIL gate-v15 " ++ label) >> return 1
