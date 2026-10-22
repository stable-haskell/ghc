-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE LambdaCase #-}
-- | Synthetic source-plan check with an independent unsigned-division oracle.
-- Original GHC and native/JAR qualification remain UNRUN.
module Main (main) where

import Data.Either (isLeft)
import Data.List (isInfixOf)
import Data.Word (Word64)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import WordQuotRem (projectWordQuotRemPlan)

wantedQ, wantedR :: WantedWorker
wantedQ = WantedWorker "main" "Main" "rawQuotWord" "v"
wantedR = WantedWorker "main" "Main" "rawRemWord" "v"

method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

topQ, topR, formalA, formalB :: AstIdent
topQ = AstIdent BindingEntity (Just "main") (Just "Main") "v"
  "rawQuotWord" Nothing Nothing
topR = AstIdent BindingEntity (Just "main") (Just "Main") "v"
  "rawRemWord" Nothing Nothing
formalA = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
formalB = AstIdent BindingEntity Nothing Nothing "v" "y" Nothing (Just 1)

binderA, binderB :: AstBinder
binderA = AstBinder formalA [AstRep "word"] Nothing
binderB = AstBinder formalB [AstRep "word"] Nothing

documentFor :: String -> AstIdent -> AstDoc
documentFor primop topID = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind
    (AstBinder topID [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" [] [binderA, binderB]
      (AstOp (PrimOp primop) [AstVar formalA, AstVar formalB] [AstRep "word"] Nothing)
      (Just [AstRep "word"]) Nothing)]] [] [] []

quotDoc, remDoc :: AstDoc
quotDoc = documentFor "quotWord#" topQ
remDoc = documentFor "remWord#" topR

projectQ, projectR :: AstDoc -> Either String Plan
projectQ = projectWordQuotRemPlan wantedQ method docHash sourceHash
projectR = projectWordQuotRemPlan wantedR method docHash sourceHash

acceptedQ, acceptedR :: AstDoc -> (Plan -> Bool) -> Bool
acceptedQ doc predicate = case projectQ doc of
  Right plan -> validatePlan plan == Right () && predicate plan
  Left _ -> False
acceptedR doc predicate = case projectR doc of
  Right plan -> validatePlan plan == Right () && predicate plan
  Left _ -> False

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Right decoded -> decoded == plan && validatePlan decoded == Right ()
  Left _ -> False

mapTop :: (AstBinder -> AstBinder) -> AstDoc -> AstDoc
mapTop change doc = doc {astItems = map item (astItems doc)}
  where
    item (AstBindGroup recursive binds) =
      AstBindGroup recursive [AstBind (change binder) rhs | AstBind binder rhs <- binds]
    item (AstString binder bytes) = AstString (change binder) bytes

mapRhs :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
mapRhs change doc = doc {astItems = map item (astItems doc)}
  where
    item (AstBindGroup recursive binds) =
      AstBindGroup recursive [AstBind binder (change rhs) | AstBind binder rhs <- binds]
    item other = other

mapFormals :: ([AstBinder] -> [AstBinder]) -> AstDoc -> AstDoc
mapFormals change = mapRhs transform
  where
    transform rhs@AstClosure {} = rhs {closureArgs = change (closureArgs rhs)}
    transform other = other

setBody :: AstExpr -> AstDoc -> AstDoc
setBody expression = mapRhs transform
  where
    transform rhs@AstClosure {} = rhs {closureBody = expression}
    transform other = other

setOperands :: String -> [AstIdent] -> AstDoc -> AstDoc
setOperands primop idents = setBody
  (AstOp (PrimOp primop) (map AstVar idents) [AstRep "word"] Nothing)

changeGate :: String -> Plan -> Plan
changeGate gate plan = plan {pAdmission = (pAdmission plan) {aGate = gate}}

expectedCode :: Op -> Integer -> Integer -> [Op]
expectedCode physical dividendBank divisorBank =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt dividendBank, OLALoad, OLStore 2
  , OALoad 1, OGetField, OLdcInt divisorBank, OLALoad, OLStore 4
  , OLLoad 2, OLLoad 4, physical, OLStore 6
  , OALoad 1, OGetField, OLdcInt 0, OLLoad 6, OLAStore, OLdcInt 2, OIReturn
  ]

data StackValue = Fiber | Bank | Index Integer | WordValue Word64
  deriving (Eq, Show)

-- Interpret only the fixed plan vocabulary emitted by this projector.
-- The two inputs are the bank0/bank1 values (first/second formal),
-- not dividend/divisor: reversed operands pin the distinction.
physical :: Plan -> Word64 -> Word64 -> Maybe Word64
physical plan bank0 bank1 = go (pCode plan) [] [] bank0 bank1 0
  where
    go [OIReturn] [Index 2] _ _ _ result = Just result
    go (OLabel _ _ : rest) stack locals zero one result =
      go rest stack locals zero one result
    go (OALoad 1 : rest) stack locals zero one result =
      go rest (Fiber : stack) locals zero one result
    go (OGetField : rest) (Fiber : stack) locals zero one result =
      go rest (Bank : stack) locals zero one result
    go (OLdcInt index : rest) stack locals zero one result =
      go rest (Index index : stack) locals zero one result
    go (OLALoad : rest) (Index 0 : Bank : stack) locals zero one result =
      go rest (WordValue zero : stack) locals zero one result
    go (OLALoad : rest) (Index 1 : Bank : stack) locals zero one result =
      go rest (WordValue one : stack) locals zero one result
    go (OLStore slot : rest) (WordValue value : stack) locals zero one result =
      go rest stack ((slot, value) : filter ((/= slot) . fst) locals)
        zero one result
    go (OLLoad slot : rest) stack locals zero one result = do
      value <- lookup slot locals
      go rest (WordValue value : stack) locals zero one result
    go (op : rest) (WordValue second : WordValue first : stack) locals
        zero one result
      | op == OLUDiv && second /= 0 =
          go rest (WordValue (first `div` second) : stack) locals
            zero one result
      | op == OLURem && second /= 0 =
          go rest (WordValue (first `rem` second) : stack) locals
            zero one result
    go (OLAStore : rest) (WordValue value : Index 0 : Bank : stack) locals
        zero one _ =
      go rest stack locals zero one value
    go _ _ _ _ _ _ = Nothing

-- Independent oracle: unbounded Integer mathematics, never the 64-bit
-- machine op, then narrowed back to the exact Word64 bit pattern.
referenceQ, referenceR :: Word64 -> Word64 -> Word64
referenceQ dividend divisor =
  fromInteger (toInteger dividend `div` toInteger divisor)
referenceR dividend divisor =
  fromInteger (toInteger dividend `rem` toInteger divisor)

fixturePairs :: [(Word64, Word64)]
fixturePairs =
  [ (0, 1), (1, 1), (maxBound, 1), (maxBound, maxBound)
  , (maxBound, 2), (0x8000000000000000, 2), (0x8000000000000000, 3)
  , (0x0123456789abcdef, 0xfedcba987654321), (0xfedcba9876543210, 17)
  , (0x5555555555555555, 0xaaaaaaaaaaaaaaaa), (7, 3), (100, 7)
  , (0x8000000000000000, 0x100000000), (maxBound, 10)
  ] ++ [((2 :: Word64) ^ (b :: Int), mask) | b <- [0 .. 63]
       , mask <- [1, 3, 0xffffffff, maxBound]]

positiveChecks :: [(String, Bool)]
positiveChecks =
  [ ("exact v1.13 fixed 22-op quot plan", acceptedQ quotDoc (\p ->
      pCode p == expectedCode OLUDiv 0 1 && length (pCode p) == 22))
  , ("exact v1.13 fixed 22-op rem plan", acceptedR remDoc (\p ->
      pCode p == expectedCode OLURem 0 1 && length (pCode p) == 22))
  , ("quot worker emits no rem op", acceptedQ quotDoc (\p ->
      OLUDiv `elem` pCode p && OLURem `notElem` pCode p))
  , ("rem worker emits no quot op", acceptedR remDoc (\p ->
      OLURem `elem` pCode p && OLUDiv `notElem` pCode p))
  , ("quot validates and raw-encodes/decodes identically", acceptedQ quotDoc roundTrip)
  , ("rem validates and raw-encodes/decodes identically", acceptedR remDoc roundTrip)
  , ("quot full provenance and target bindings", acceptedQ quotDoc (\p ->
      pWorker p == WorkerIdent "main" "Main" "rawQuotWord" "v"
        && pMethod p == MethodRef "hs/main/Main" "b7"
        && pDocHash p == docHash && pSrcHash p == sourceHash
        && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV113))
  , ("rem full provenance and target bindings", acceptedR remDoc (\p ->
      pWorker p == WorkerIdent "main" "Main" "rawRemWord" "v"
        && pMethod p == MethodRef "hs/main/Main" "b7"
        && pDocHash p == docHash && pSrcHash p == sourceHash
        && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV113))
  , ("current unprofiled closure marker remains valid", acceptedQ
      (mapRhs (\case r@AstClosure {} -> r {closureCcs = "current"}
                    other -> other) quotDoc)
      roundTrip)
  , ("slots, reserved pair, and unchanged instruction cap", acceptedQ quotDoc (\p ->
      pSlots p == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        && pReserved p == exactReserved && limitMaxInstructions == 64
        && length (pCode p) <= limitMaxInstructions))
  , ("compute triple pins LONG,LONG->LONG quot shape", acceptedQ quotDoc (\p ->
      [OLLoad 2, OLLoad 4, OLUDiv, OLStore 6] `isInfixOf` pCode p))
  , ("compute triple pins LONG,LONG->LONG rem shape", acceptedR remDoc (\p ->
      [OLLoad 2, OLLoad 4, OLURem, OLStore 6] `isInfixOf` pCode p))
  , ("zero divisor traps instead of producing a value", acceptedQ quotDoc (\p ->
      physical p 7 0 == Nothing) && acceptedR remDoc (\p ->
      physical p 7 0 == Nothing))
  ]

boundaryChecks :: [(String, Bool)]
boundaryChecks =
  [ ("swapped declaration order still projects with declaration banks",
      acceptedQ (setOperands "quotWord#" [formalB, formalA] (mapFormals reverse quotDoc))
        (\p -> pCode p == expectedCode OLUDiv 0 1))
  , ("reversed operands preserve AST order in swapped banks",
      acceptedQ (setOperands "quotWord#" [formalB, formalA] quotDoc)
        (\p -> pCode p == expectedCode OLUDiv 1 0))
  , ("reversed rem operands preserve AST order in swapped banks",
      acceptedR (setOperands "remWord#" [formalB, formalA] remDoc)
        (\p -> pCode p == expectedCode OLURem 1 0))
  , ("repeated dividend formal projects from one bank",
      acceptedQ (setOperands "quotWord#" [formalA, formalA] quotDoc)
        (\p -> pCode p == expectedCode OLUDiv 0 0))
  , ("repeated divisor formal projects from one bank",
      acceptedR (setOperands "remWord#" [formalB, formalB] remDoc)
        (\p -> pCode p == expectedCode OLURem 1 1))
  , ("reversed quot order computes divisor-over-dividend", acceptedQ
      (setOperands "quotWord#" [formalB, formalA] quotDoc)
      (\p -> physical p 3 7 == Just (referenceQ 7 3)))
  , ("body primop selects quot emission under either worker name", acceptedR
      (setOperands "quotWord#" [formalA, formalB] remDoc)
      (\p -> OLUDiv `elem` pCode p && OLURem `notElem` pCode p))
  , ("body primop selects rem emission under either worker name", acceptedQ
      (setOperands "remWord#" [formalA, formalB] quotDoc)
      (\p -> OLURem `elem` pCode p && OLUDiv `notElem` pCode p))
  ]

refusalChecks :: [(String, Bool)]
refusalChecks =
  [ ("wanted namespace", isLeft (projectWordQuotRemPlan
      (wantedQ {wwNs = "f"}) method docHash sourceHash quotDoc))
  , ("top identity namespace", isLeft (projectQ (mapTop
      (\b -> b {binderIdent = topQ {identNamespace = "f"}}) quotDoc)))
  , ("wanted worker name", isLeft (projectWordQuotRemPlan
      (wantedQ {wwName = "other"}) method docHash sourceHash quotDoc))
  , ("wrong method owner", isLeft (projectWordQuotRemPlan wantedQ
      (method {msOwner = "other/Owner"}) docHash sourceHash quotDoc))
  , ("wrong bank", isLeft (projectWordQuotRemPlan wantedQ
      (method {msBankX = 1}) docHash sourceHash quotDoc))
  , ("noncanonical method target", isLeft (projectWordQuotRemPlan wantedQ
      (method {msName = "b07"}) docHash sourceHash quotDoc))
  , ("bad document hash", isLeft (projectWordQuotRemPlan wantedQ method
      "short" sourceHash quotDoc))
  , ("bad source hash", isLeft (projectWordQuotRemPlan wantedQ method
      docHash "short" quotDoc))
  , ("signed plusWord# belongs to its own family", isLeft (projectQ
      (setOperands "plusWord#" [formalA, formalB] quotDoc)))
  , ("signed quotInt# belongs to its own family", isLeft (projectQ
      (setOperands "quotInt#" [formalA, formalB] quotDoc)))
  , ("signed remInt# belongs to its own family", isLeft (projectR
      (setOperands "remInt#" [formalA, formalB] remDoc)))
  , ("quotRemWord# multi-result is out of scope", isLeft (projectQ
      (setOperands "quotRemWord#" [formalA, formalB] quotDoc)))  , ("dividend is not a declared formal", isLeft (projectQ
      (setOperands "quotWord#"
        [formalA {identName = "missing", identOrdinal = Just 9}, formalB] quotDoc)))
  , ("divisor is not a declared formal", isLeft (projectR
      (setOperands "remWord#"
        [formalA, formalB {identName = "missing", identOrdinal = Just 9}] remDoc)))
  , ("ordinal-free dividend operand refuses", isLeft (projectQ
      (setOperands "quotWord#" [formalA {identOrdinal = Nothing}, formalB] quotDoc)))
  , ("non-Word dividend formal refuses non-LONG stack", isLeft (projectQ (mapFormals
      (\args -> case args of
        (first : rest) -> first {binderReps = [AstRep "int"]} : rest
        other -> other) quotDoc)))
  , ("non-Word divisor formal refuses non-LONG stack", isLeft (projectR (mapFormals
      (\args -> case args of
        [first, second] -> [first, second {binderReps = [AstRep "word64"]}]
        other -> other) remDoc)))
  , ("non-Word closure result refuses", isLeft (projectQ (mapRhs
      (\case r@AstClosure {} -> r {closureTypeReps = Just [AstRep "word64"]}
             other -> other) quotDoc)))
  , ("non-Word body result refuses", isLeft (projectR (setBody
      (AstOp (PrimOp "remWord#") [AstVar formalA, AstVar formalB] [AstRep "int"] Nothing)
      remDoc)))
  , ("one-argument closure refuses", isLeft (projectQ (mapFormals
      (const [binderA]) quotDoc)))
  , ("three-argument closure refuses", isLeft (projectQ (mapFormals
      (++ [binderA]) quotDoc)))
  , ("capturing closure refuses", isLeft (projectQ (mapRhs
      (\case r@AstClosure {} -> r {closureFree = [formalA]}; other -> other) quotDoc)))
  , ("profiling closure refuses", isLeft (projectQ (mapRhs
      (\case r@AstClosure {} -> r {closureCcs = "caf"}; other -> other) quotDoc)))
  , ("non-reentrant closure refuses", isLeft (projectQ (mapRhs
      (\case r@AstClosure {} -> r {closureUpdate = "single-entry"}; other -> other)
      quotDoc)))
  , ("dead-end closure refuses", isLeft (projectQ (mapRhs
      (\case r@AstClosure {} -> r {closureDeadEnd = Just True}; other -> other)
      quotDoc)))
  , ("body is not direct", isLeft (projectQ (setBody
      (AstTick "source" (AstOp (PrimOp "quotWord#")
        [AstVar formalA, AstVar formalB] [AstRep "word"] Nothing)) quotDoc)))
  , ("unary body refuses", isLeft (projectQ (setBody
      (AstOp (PrimOp "quotWord#") [AstVar formalA] [AstRep "word"] Nothing) quotDoc)))
  , ("wrong version", isLeft (projectQ (quotDoc {astVersion = "2.1"})))
  , ("wrong unit", isLeft (projectQ (quotDoc {astUnit = "other"})))
  , ("wrong module", isLeft (projectQ (quotDoc {astModule = "Other"})))
  , ("older v1.12 gate refuses typed ludiv", case projectQ quotDoc of
      Right plan -> isLeft (validatePlan (changeGate planGateV112 plan))
      Left _ -> False)
  , ("v1.2 refuses raw ludiv", case projectQ quotDoc of
      Right plan -> isLeft (parseJson (encodePlan (changeGate planGateV12 plan))
        >>= decodePlan)
      Left _ -> False)
  , ("unchanged 64-op hard cap", case projectQ quotDoc of
      Right plan -> isLeft (validatePlan (plan
        {pCode = pCode plan ++ replicate 65 (OLdcLong 0)}))
      Left _ -> False)
  ]

swapPhysical :: Op -> Plan -> Plan
swapPhysical op plan = plan {pCode = map swap (pCode plan)}
  where
    swap OLUDiv = op
    swap OLURem = op
    swap other = other

-- NARROW inherited WORD vocabulary: the frozen v1.2 bitwise seam
-- (land/lor/lxor) keeps the LONG,LONG->LONG compute shape, so it
-- stays raw-valid and encode/decode-identical under planGateV113.
-- The shift seam (lshl/lshr/lushr) needs a StkInt count on top of
-- the LONG (requireCount 0..63): the shiftFixture below replaces
-- the compute divisor load with an OLdcInt count literal, keeping
-- the bank-read prologues and result template, and asserts full
-- validate+roundtrip at counts 0/63 plus refusal at 64 and at an
-- invalid LONG count. Every other family (FP, conv, frame, tail,
-- lreverse) refuses the v1.13 gate.
inheritedBitOps :: [(String, Op)]
inheritedBitOps =
  [ ("land", OLAnd), ("lor", OLOr), ("lxor", OLXor)
  ]

inheritedShiftOps :: [(String, Op)]
inheritedShiftOps =
  [ ("lshl", OLShl), ("lshr", OLShr), ("lushr", OLUShr)
  ]

-- Valid LONG,INT shift fixture: the compute divisor load becomes an
-- OLdcInt count literal, satisfying the requireCount 0..63 contract;
-- the two bank-read prologues and the result template stay untouched.
shiftFixture :: Op -> Integer -> Plan -> Plan
shiftFixture op count plan = plan {pCode = map fix (pCode plan)}
  where
    fix OLUDiv = op
    fix OLURem = op
    fix (OLLoad 4) = OLdcInt count
    fix other = other

refusedFamilyOps :: [(String, Op)]
refusedFamilyOps =
  [ ("fadd", OFAdd), ("dadd", ODAdd)
  , ("f2d", OFF2d), ("d2f", OD2f), ("dsqrt", ODSqrt), ("i2l", OI2L)
  , ("l2i", OL2I)
  , ("push_w", OPushW), ("pop_w", OPopW)
  , ("put_next", OPutNext)
  , ("lreverse", OLReverse)
  ]

narrowVocabChecks :: [(String, Bool)]
narrowVocabChecks = case (projectQ quotDoc, projectR remDoc) of
  (Right quotPlan, Right remPlan) ->
    [ ("v1.13 keeps inherited WORD " ++ name ++ " raw-valid on quot",
        validAndRoundTrip (swapPhysical op quotPlan))
    | (name, op) <- inheritedBitOps
    ] ++
    [ ("v1.13 keeps inherited WORD " ++ name ++ " raw-valid on rem",
        validAndRoundTrip (swapPhysical op remPlan))
    | (name, op) <- inheritedBitOps
    ] ++
    [ ("v1.13 keeps inherited shift " ++ name ++ " count " ++ show count ++ " valid on quot",
        validAndRoundTrip (shiftFixture op count quotPlan))
    | (name, op) <- inheritedShiftOps, count <- [0, 63]
    ] ++
    [ ("v1.13 keeps inherited shift " ++ name ++ " count " ++ show count ++ " valid on rem",
        validAndRoundTrip (shiftFixture op count remPlan))
    | (name, op) <- inheritedShiftOps, count <- [0, 63]
    ] ++
    [ ("v1.13 refuses inherited shift " ++ name ++ " count 64",
        isLeft (validatePlan (shiftFixture op 64 quotPlan)))
    | (name, op) <- inheritedShiftOps
    ] ++
    [ ("v1.13 refuses inherited shift " ++ name ++ " LONG count",
        isLeft (validatePlan (swapPhysical op quotPlan)))
    | (name, op) <- inheritedShiftOps
    ] ++
    [ ("v1.13 refuses out-of-family " ++ name,
        isLeft (validatePlan (swapPhysical op quotPlan)))
    | (name, op) <- refusedFamilyOps
    ]
  _ -> [("base plans project before narrow vocab", False)]
  where
    validAndRoundTrip plan = validatePlan plan == Right () && roundTrip plan

modelChecks :: [(String, Bool)]
modelChecks = case (projectQ quotDoc, projectR remDoc) of
  (Right quotPlan, Right remPlan) ->
    [ ("independent unsigned quot oracle " ++ show dividend ++ "/" ++ show divisor,
        physical quotPlan dividend divisor == Just (referenceQ dividend divisor))
    | (dividend, divisor) <- fixturePairs
    ] ++
    [ ("independent unsigned rem oracle " ++ show dividend ++ "%" ++ show divisor,
        physical remPlan dividend divisor == Just (referenceR dividend divisor))
    | (dividend, divisor) <- fixturePairs
    ]
  _ -> [("base plans project before model", False)]

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ boundaryChecks ++ refusalChecks
        ++ narrowVocabChecks ++ modelChecks
  mapM_ (\(name, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  if all snd checks
    then putStrLn ("Native unsigned Word quot/rem: " ++ show (length checks) ++ " controls passed")
    else exitFailure
