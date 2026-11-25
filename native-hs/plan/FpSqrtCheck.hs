-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
{-# LANGUAGE LambdaCase #-}
-- | Synthetic typed-source and physical-plan checks, not capture oracles.
-- Compile with the pinned GHC -Wall -Werror -hide-all-packages -package base,
-- importing this directory, plan-model, jstg-ast, jstg-reader, jstg-lowerer
-- and worker-encoder. Main runs without a frontend or JVM. Actual compilation,
-- checker execution and fresh fixture native/JAR qualification remain UNRUN.
-- Declared table: 22 positive + 164 refusal + 48 model + 21 mutation
-- + 12 fixed semantic + 2 bank discrimination = 269.
module Main (main) where

import Data.Bits ((.&.))
import Data.Either (isLeft)
import Data.Int (Int32)
import Data.Word (Word32, Word64)
import FpSqrt (projectFpSqrtPlan)
import GHC.Float (castDoubleToWord64, castFloatToWord32, castWord32ToFloat, castWord64ToDouble)
import Jstg.Ast
import Jstg.Json (parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

data Lane = SqrtFloat | SqrtDouble deriving (Eq, Show)

lanes :: [Lane]
lanes = [SqrtFloat, SqrtDouble]
representation :: Lane -> String
representation SqrtFloat = "float"
representation SqrtDouble = "double"
-- Same-lane result: unlike conversion, the closure result IS the formal rep.
output :: Lane -> String
output = representation
otherRep :: Lane -> String
otherRep SqrtFloat = "double"
otherRep SqrtDouble = "float"
operation :: Lane -> String
operation SqrtFloat = "sqrtFloat#"
operation SqrtDouble = "sqrtDouble#"
otherOperation :: Lane -> String
otherOperation SqrtFloat = "sqrtDouble#"
otherOperation SqrtDouble = "sqrtFloat#"
wanted :: WantedWorker
wanted = WantedWorker "main" "Main" "rawSqrt" "v"
method :: MethodSpec
method = MethodSpec "hs/main/Main" "b7" 0 1
docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'
topID, formalID :: AstIdent
topID = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawSqrt" Nothing Nothing
formalID = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
formal :: Lane -> AstBinder
formal lane = AstBinder formalID [AstRep (representation lane)] Nothing
body :: Lane -> AstExpr
body lane = AstOp (PrimOp (operation lane)) [AstVar formalID] [AstRep (output lane)] Nothing
document :: Lane -> AstDoc
document lane = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder topID [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" [] [formal lane] (body lane)
      (Just [AstRep (output lane)]) Nothing)]] [] [] []
project :: AstDoc -> Either String Plan
project = projectFpSqrtPlan wanted method docHash sourceHash
accepted :: AstDoc -> (Plan -> Bool) -> Bool
accepted doc test = case project doc of
  Right plan -> validatePlan plan == Right () && test plan
  Left _ -> False
roundTrip :: Plan -> Bool
roundTrip plan = (parseJson (encodePlan plan) >>= decodePlan) == Right plan

mapTop :: (AstBinder -> AstBinder) -> AstDoc -> AstDoc
mapTop change doc = doc {astItems = map item (astItems doc)}
  where
    item (AstBindGroup rec binds) = AstBindGroup rec [AstBind (change b) rhs | AstBind b rhs <- binds]
    item (AstString b bytes) = AstString (change b) bytes
mapRhs :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
mapRhs change doc = doc {astItems = map item (astItems doc)}
  where
    item (AstBindGroup rec binds) = AstBindGroup rec [AstBind b (change rhs) | AstBind b rhs <- binds]
    item other = other
mapFormal :: (AstBinder -> AstBinder) -> AstDoc -> AstDoc
mapFormal change = mapRhs transform
  where
    transform rhs@AstClosure {} = rhs {closureArgs = map change (closureArgs rhs)}
    transform other = other
setBody :: AstExpr -> AstDoc -> AstDoc
setBody expression = mapRhs transform
  where
    transform rhs@AstClosure {} = rhs {closureBody = expression}
    transform other = other
changeFormalID :: (AstIdent -> AstIdent) -> AstDoc -> AstDoc
changeFormalID change = mapFormal (\b -> b {binderIdent = change (binderIdent b)})
changeBothIDs :: (AstIdent -> AstIdent) -> AstDoc -> AstDoc
changeBothIDs change = mapRhs transform
  where
    transform rhs@AstClosure {closureBody = AstOp op [AstVar ident] reps tycon} =
      rhs {closureArgs = [b {binderIdent = change (binderIdent b)} | b <- closureArgs rhs],
           closureBody = AstOp op [AstVar (change ident)] reps tycon}
    transform other = other

expectedCode :: Lane -> [Op]
expectedCode lane =
  [OLabel "entry" [0,1], OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2]
  ++ (case lane of
       SqrtFloat -> [OLLoad 2, OL2I, OIntBitsToFloat, OFF2d, ODSqrt, OD2f, OFloatToRawIntBits, OI2L
         , OLdcLong 4294967295, OLAnd, OLStore 4]
       SqrtDouble -> [OLLoad 2, OLongBitsToDouble, ODSqrt, ODoubleToRawLongBits, OLStore 4])
  ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]

positiveChecks :: [(String, Bool)]
positiveChecks = concatMap checks lanes
  where
    checks lane =
      [(show lane ++ " exact serialized operations", accepted doc (\p -> pCode p == expectedCode lane))
      ,(show lane ++ " codec and layout", accepted doc (\p -> roundTrip p
          && pSlots p == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong] && pReserved p == exactReserved
          && length (pCode p) == (if lane == SqrtFloat then 24 else 18)))
      ,(show lane ++ " provenance and actual target", accepted doc (\p -> pWorker p == WorkerIdent "main" "Main" "rawSqrt" "v"
          && pMethod p == MethodRef "hs/main/Main" "b7" && pDocHash p == docHash && pSrcHash p == sourceHash
          && pAdmission p == Admission (pWorker p) docHash sourceHash planGateV110))
      ,(show lane ++ " top optional ordinal present zero", accepted
          (mapTop (\b -> b {binderIdent = topID {identOrdinal = Just 0}}) doc) roundTrip)
      ,(show lane ++ " top maximum ordinal", accepted
          (mapTop (\b -> b {binderIdent = topID {identOrdinal = Just 2147483647}}) doc) roundTrip)
      ,(show lane ++ " formal maximum ordinal", accepted
          (changeBothIDs (\i -> i {identOrdinal = Just 2147483647}) doc) roundTrip)
      ,(show lane ++ " formal name not guessed", accepted
          (changeBothIDs (\i -> i {identName = "different_local"}) doc) roundTrip)
      ,(show lane ++ " exported true", accepted (mapTop (\b -> b {binderExported = Just True}) doc) roundTrip)
      ,(show lane ++ " current nonprofiling marker", accepted
          (mapRhs (\case r@AstClosure {} -> r {closureCcs = "current"}; _ -> error "closure mutation expected AstClosure") doc) roundTrip)
      ,(show lane ++ " maximum canonical method", case projectFpSqrtPlan wanted
          (method {msName = "b2147483647"}) docHash sourceHash doc of
          Right plan -> roundTrip plan; Left _ -> False)
      ,(show lane ++ " uppercase hash contract", case projectFpSqrtPlan wanted method
          (replicate 64 'A') (replicate 64 'B') doc of Right plan -> roundTrip plan; Left _ -> False)]
      where doc = document lane

identityMutations :: [(String, AstIdent -> AstIdent)]
identityMutations =
  [("entity", \i -> i {identEntity = TyconEntity})
  ,("namespace", \i -> i {identNamespace = "f"})
  ,("parent", \i -> i {identParent = Just ""})
  ,("unit", \i -> i {identUnit = Just "other"})
  ,("module", \i -> i {identModule = Just "Elsewhere"})
  ,("name", \i -> i {identName = "alias"})
  ,("absent ordinal", \i -> i {identOrdinal = Nothing})
  ,("different ordinal", \i -> i {identOrdinal = Just 1})
  ,("negative ordinal", \i -> i {identOrdinal = Just (-1)})
  ,("overflow ordinal", \i -> i {identOrdinal = Just 2147483648})]

refusalChecks :: [(String, Bool)]
refusalChecks = concatMap checks lanes
  where
    checks lane =
      [(show lane ++ " operand fullID " ++ label, isLeft (project
          (setBody (AstOp (PrimOp (operation lane)) [AstVar (change formalID)] resultReps Nothing) doc)))
        | (label, change) <- identityMutations]
      ++ [(show lane ++ " invalid same malformed formal " ++ label, isLeft (project (changeBothIDs change doc)))
        | (label, change) <- identityMutations, label `notElem` ["name", "different ordinal"]]
      ++ [(show lane ++ " top identity " ++ label, isLeft (project
          (mapTop (\b -> b {binderIdent = change topID}) doc)))
        | (label, change) <- identityMutations, label `notElem` ["absent ordinal", "different ordinal"]]
      ++ [(show lane ++ " envelope " ++ label, isLeft (project changed)) | (label, changed) <-
        [("missing worker", doc {astItems = []})
        ,("duplicate worker", doc {astItems = astItems doc ++ astItems doc})
        ,("top ordinal cannot disambiguate", doc {astItems = astItems doc
            ++ astItems (mapTop (\b -> b {binderIdent = topID {identOrdinal = Just 0}}) doc)})
        ,("string alias", doc {astItems = [AstString (AstBinder topID [AstRep "lifted"] (Just False)) "00"]})
        ,("wrong document module", doc {astModule = "Other"})
        ,("wrong document unit", doc {astUnit = "other"})
        ,("wrong version", doc {astVersion = "2.1"})
        ,("top not lifted", mapTop (\b -> b {binderReps = reps}) doc)
        ,("top missing exported", mapTop (\b -> b {binderExported = Nothing}) doc)
        ,("top parent", mapTop (\b -> b {binderIdent = topID {identParent = Just "p"}}) doc)
        ,("top invalid ordinal", mapTop (\b -> b {binderIdent = topID {identOrdinal = Just (-1)}}) doc)
        ,("formal absent ordinal", changeFormalID (\i -> i {identOrdinal = Nothing}) doc)
        ,("formal exported", mapFormal (\b -> b {binderExported = Just False}) doc)
        ,("formal wrong rep", mapFormal (\b -> b {binderReps = [AstRep "word"]}) doc)
        ,("closure wrong rep", mapRhs (\case r@AstClosure {} -> r {closureTypeReps = Just [AstRep "word"]}; _ -> error "closure mutation expected AstClosure") doc)
        ,("closure swapped-lane rep", mapRhs (\case r@AstClosure {} -> r {closureTypeReps = Just [AstRep (otherRep lane)]}; _ -> error "closure mutation expected AstClosure") doc)
        ,("closure missing rep", mapRhs (\case r@AstClosure {} -> r {closureTypeReps = Nothing}; _ -> error "closure mutation expected AstClosure") doc)
        ,("zero arguments", mapRhs (\case r@AstClosure {} -> r {closureArgs = []}; _ -> error "closure mutation expected AstClosure") doc)
        ,("dummy second argument", mapRhs (\case r@AstClosure {} -> r {closureArgs = [formal lane, formal lane]}; _ -> error "closure mutation expected AstClosure") doc)
        ,("capture", mapRhs (\case r@AstClosure {} -> r {closureFree = [formalID]}; _ -> error "closure mutation expected AstClosure") doc)
        ,("updatable", mapRhs (\case r@AstClosure {} -> r {closureUpdate = "updatable"}; _ -> error "closure mutation expected AstClosure") doc)
        ,("dead end", mapRhs (\case r@AstClosure {} -> r {closureDeadEnd = Just True}; _ -> error "closure mutation expected AstClosure") doc)
        ,("malformed false dead end", mapRhs (\case r@AstClosure {} -> r {closureDeadEnd = Just False}; _ -> error "closure mutation expected AstClosure") doc)
        ,("profile CAF", mapRhs (\case r@AstClosure {} -> r {closureCcs = "caf"}; _ -> error "closure mutation expected AstClosure") doc)
        ,("profile singleton", mapRhs (\case r@AstClosure {} -> r {closureCcs = "singleton"}; _ -> error "closure mutation expected AstClosure") doc)
        ,("unknown context", mapRhs (\case r@AstClosure {} -> r {closureCcs = "unknown"}; _ -> error "closure mutation expected AstClosure") doc)
        ,("tick", setBody (AstTick "source" (body lane)) doc)
        ,("call", setBody (AstApp topID [AstVar formalID]) doc)
        ,("let", setBody (AstLet False [] (body lane)) doc)
        ,("case", setBody (AstCase (body lane) (formal lane) (PrimAlt (AstRep (representation lane))) []) doc)
        ,("literal", setBody (AstLit (FloatBits "00000000")) doc)
        ,("literal argument", setBody (AstOp (PrimOp (operation lane)) [AstLitArg (FloatBits "00000000")] resultReps Nothing) doc)
        ,("foreign", setBody (AstOp (PrimCall "unit" (operation lane)) [AstVar formalID] resultReps Nothing) doc)
        ,("swapped lane op", setBody (AstOp (PrimOp (otherOperation lane)) [AstVar formalID] resultReps Nothing) doc)
        ,("wrong result", setBody (AstOp (PrimOp (operation lane)) [AstVar formalID] [AstRep "word"] Nothing) doc)
        ,("result tycon", setBody (AstOp (PrimOp (operation lane)) [AstVar formalID] resultReps (Just topID)) doc)
        ,("empty group", doc {astItems = [AstBindGroup True []]})
        ,("malformed nonrecursive group", doc {astItems = [AstBindGroup False (concat [bs | AstBindGroup _ bs <- astItems doc] ++ concat [bs | AstBindGroup _ bs <- astItems doc])]})
        ,("selection suffix exceeds bound", doc {astItems = astItems doc ++ replicate 65537 (AstString (AstBinder (topID {identName = "other"}) [AstRep "addr"] (Just False)) "")})]]
      ++ [(show lane ++ " unsupported op " ++ name, isLeft (project
          (setBody (AstOp (PrimOp name) [AstVar formalID] resultReps Nothing) doc)))
        | name <- ["plusFloat#", "plusDouble#", "+##", "-##", "negateFloat#", "negateDouble#",
            "float2Double#", "double2Float#"]]
      ++ [(show lane ++ " target " ++ name, isLeft (projectFpSqrtPlan wanted changed docHash sourceHash doc))
        | (name, changed) <- [("bankX", method {msBankX = 1}), ("bankY", method {msBankY = 0}),
            ("owner", method {msOwner = "Other"}), ("leading zero", method {msName = "b00"}),
            ("overflow", method {msName = "b2147483648"}), ("nonascii", method {msName = "b١"})]]
      ++ [(show lane ++ " bad document hash", isLeft (projectFpSqrtPlan wanted method "short" sourceHash doc))
         ,(show lane ++ " bad source hash", isLeft (projectFpSqrtPlan wanted method docHash "short" doc))
         ,(show lane ++ " wanted namespace", isLeft (projectFpSqrtPlan
             (wanted {wwNs = "f"}) method docHash sourceHash doc))]
      where
        doc = document lane
        reps = [AstRep (representation lane)]
        resultReps = [AstRep (output lane)]

-- Execute the complete emitted LONG/bank traffic, with a real transient
-- operand stack and separate locals/word bank. This is not the source model.
-- Lane values ride untagged Word32/Word64 bit carriers; sqrt uses the host
-- IEEE operation only to prove plan wiring, never as a semantic proof.
data Value = Fiber | Bank | Count Integer | LWord Word64 | IWord Word32 | FWord Word32 | DWord Word64 deriving (Eq, Show)
physical :: Plan -> Word64 -> Maybe Word64
physical plan input = physicalBanks plan input 0
-- Explicit two-word bank file: bank 0 and bank 1 both readable; any other
-- bank index, like any other shape violation, is Nothing.
physicalBanks :: Plan -> Word64 -> Word64 -> Maybe Word64
physicalBanks plan word0 word1 = go (pCode plan) [] [] (word0, word1)
  where
    go :: [Op] -> [Value] -> [(Int, Word64)] -> (Word64, Word64) -> Maybe Word64
    go [OIReturn] [Count 2] _ (result, _) = Just result
    go (OLabel _ _ : rest) stack locals result = go rest stack locals result
    go (OALoad 1 : rest) stack locals result = go rest (Fiber : stack) locals result
    go (OGetField : rest) (Fiber : stack) locals result = go rest (Bank : stack) locals result
    go (OLdcInt n : rest) stack locals result = go rest (Count n : stack) locals result
    go (OLALoad : rest) (Count n : Bank : stack) locals result = do
      word <- pickBank n result
      go rest (LWord word : stack) locals result
    go (OLdcLong n : rest) stack locals result = go rest (LWord (fromInteger n) : stack) locals result
    go (OLStore slot : rest) (LWord n : stack) locals result = go rest stack ((slot, n) : filter ((/= slot) . fst) locals) result
    go (OLLoad slot : rest) stack locals result = do
      n <- lookup slot locals
      go rest (LWord n : stack) locals result
    go (OL2I : rest) (LWord n : stack) locals result = go rest (IWord (fromIntegral n) : stack) locals result
    go (OIntBitsToFloat : rest) (IWord n : stack) locals result = go rest (FWord n : stack) locals result
    go (OFF2d : rest) (FWord b : stack) locals result = go rest (DWord (widenRef b) : stack) locals result
    go (ODSqrt : rest) (DWord b : stack) locals result = go rest (DWord (sqrtRef b) : stack) locals result
    go (ODoubleToRawLongBits : rest) (DWord b : stack) locals result = go rest (LWord b : stack) locals result
    go (OLongBitsToDouble : rest) (LWord b : stack) locals result = go rest (DWord b : stack) locals result
    go (OD2f : rest) (DWord b : stack) locals result = go rest (FWord (narrowRef b) : stack) locals result
    go (OFloatToRawIntBits : rest) (FWord b : stack) locals result = go rest (IWord b : stack) locals result
    go (OI2L : rest) (IWord n : stack) locals result =
      go rest (LWord (fromIntegral (fromIntegral n :: Int32)) : stack) locals result
    go (OLAnd : rest) (LWord right : LWord left : stack) locals result =
      go rest (LWord (left .&. right) : stack) locals result
    go (OLAStore : rest) (LWord n : Count index : Bank : stack) locals banks =
      case storeBank index n banks of
        Just updated -> go rest stack locals updated
        Nothing -> Nothing
    go _ _ _ _ = Nothing
    pickBank 0 (bank0, _) = Just bank0
    pickBank 1 (_, bank1) = Just bank1
    pickBank _ _ = Nothing
    storeBank 0 n (_, bank1) = Just (n, bank1)
    storeBank 1 n (bank0, _) = Just (bank0, n)
    storeBank _ _ _ = Nothing

-- Host IEEE operations as the wiring reference. Square root is exact for
-- perfect squares and correctly rounded once otherwise. Compare non-NaNs
-- exactly. NaNs are observed ONLY as NaNs, matching the explicit
-- source-family convention, never as native raw payload/sign bits.
widenRef :: Word32 -> Word64
widenRef w = castDoubleToWord64 (realToFrac (castWord32ToFloat w) :: Double)
narrowRef :: Word64 -> Word32
narrowRef w = castFloatToWord32 (realToFrac (castWord64ToDouble w) :: Float)
sqrtRef :: Word64 -> Word64
sqrtRef w = castDoubleToWord64 (sqrt (castWord64ToDouble w))
nan32 :: Word32 -> Bool
nan32 word = let n = toInteger word
  in n `div` 8388608 `mod` 256 == 255 && n `mod` 8388608 /= 0
nan64 :: Word64 -> Bool
nan64 word = let n = toInteger word
  in n `div` 4503599627370496 `mod` 2048 == 2047 && n `mod` 4503599627370496 /= 0
-- The reference OUTPUT is computed once per input; the expected value is
-- then classified, never the input. Negative finite and infinite inputs
-- produce NaN outputs too, so branching on the input NaN class is wrong.
-- NaN outputs are class-only (no payload/sign claim); non-NaN outputs are
-- exact raw bits, which preserves both signed zeros. The float lane is
-- zero-extended, so the upper 32 bits must be zero on every path.
agrees :: Lane -> Word64 -> Word64 -> Bool
agrees SqrtFloat input result
  | nan32 ref = nan32 (fromIntegral result) && result < 4294967296
  | otherwise = result == fromIntegral ref
  where ref = narrowRef (sqrtRef (widenRef (fromIntegral input)))
agrees SqrtDouble input result
  | nan64 ref = nan64 result
  | otherwise = result == ref
  where ref = sqrtRef input

-- The frozen FIRST fixture words per lane; no stored oracle beyond the
-- direct host sqrt wiring reference above.
originalPairs :: Lane -> [Word64]
originalPairs SqrtFloat =
  [0x00000000, 0x80000000, 0x00000001, 0x007FFFFF
  ,0x00800000, 0x00800001, 0x3F7FFFFF, 0x3E800000
  ,0x3F800000, 0x40800000, 0x41100000, 0x3F000000
  ,0x40000000, 0x41200000, 0x3F800001, 0x7F7FFFFF
  ,0x7F800000, 0xBF800000, 0xC0000000, 0xFF7FFFFF
  ,0xFF800000, 0x7FC12345, 0x7F800001, 0xFFC12345]
originalPairs SqrtDouble =
  [0x0000000000000000, 0x8000000000000000, 0x0000000000000001, 0x000FFFFFFFFFFFFF
  ,0x0010000000000000, 0x0010000000000001, 0x3FEFFFFFFFFFFFFF, 0x3FD0000000000000
  ,0x3FF0000000000000, 0x4010000000000000, 0x4022000000000000, 0x3FE0000000000000
  ,0x4000000000000000, 0x4024000000000000, 0x3FF0000000000001, 0x7FEFFFFFFFFFFFFF
  ,0x7FF0000000000000, 0xBFF0000000000000, 0xC000000000000000, 0xFFEFFFFFFFFFFFFF
  ,0xFFF0000000000000, 0x7FF8123456789ABC, 0x7FF0000000000001, 0xFFF8123456789ABC]

modelChecks :: [(String, Bool)]
modelChecks =
  [(show lane ++ " complete physical/IEEE " ++ show word, accepted (document lane)
      (\plan -> maybe False (agrees lane word) (physical plan word)))
    | lane <- lanes, word <- originalPairs lane]

-- Fixed independent literal oracle: hand-written exact bit pairs, never
-- computed by the host sqrt under test. Perfect squares, both signed
-- zeros, plus-infinity, and the negative-domain NaN are asserted per
-- lane; NaN outputs are class-only. This is plan-wiring evidence, not a
-- native-equivalence claim.
fixedPairs :: Lane -> [(Word64, Either () Word64)]
fixedPairs SqrtFloat =
  [(0x40800000, Right 0x40000000), (0x41100000, Right 0x40400000)
  ,(0x00000000, Right 0x00000000), (0x80000000, Right 0x80000000)
  ,(0x7F800000, Right 0x7F800000), (0xBF800000, Left ())]
fixedPairs SqrtDouble =
  [(0x4010000000000000, Right 0x4000000000000000)
  ,(0x4022000000000000, Right 0x4008000000000000)
  ,(0x0000000000000000, Right 0x0000000000000000)
  ,(0x8000000000000000, Right 0x8000000000000000)
  ,(0x7FF0000000000000, Right 0x7FF0000000000000)
  ,(0xBFF0000000000000, Left ())]
checkFixed :: Lane -> (Word64, Either () Word64) -> Bool
checkFixed lane (input, expected) = accepted (document lane) test
  where
    test plan = case (physical plan input, expected) of
      (Just actual, Right bits) -> actual == bits
      (Just actual, Left ()) -> case lane of
        SqrtFloat -> nan32 (fromIntegral actual) && actual < 4294967296
        SqrtDouble -> nan64 actual
      _ -> False
semanticChecks :: [(String, Bool)]
semanticChecks =
  [(show lane ++ " fixed semantic " ++ show input, checkFixed lane pair)
    | lane <- lanes, pair@(input, _) <- fixedPairs lane]

-- Two-word bank discrimination: bank 0 holds raw four, bank 1 holds raw
-- nine; the bank-0 plan must produce raw two and the bank-1 variant raw
-- three. Both results must succeed AND differ; a Nothing on either side
-- fails the control instead of hiding an untested mutant.
bankWitness :: Lane -> (Word64, Word64, Word64, Word64)
bankWitness SqrtFloat = (0x40800000, 0x41100000, 0x40000000, 0x40400000)
bankWitness SqrtDouble =
  (0x4010000000000000, 0x4022000000000000, 0x4000000000000000, 0x4008000000000000)
bankChecks :: [(String, Bool)]
bankChecks = concatMap checks lanes
  where
    checks lane = case project (document lane) of
      Left _ -> [(show lane ++ " base must admit", False)]
      Right plan ->
        let (four, nine, two, three) = bankWitness lane
            read0 = physicalBanks plan four nine
            read1 = physicalBanks (edit 3 (OLdcInt 1) plan) four nine
        in [(show lane ++ " bank0 reads four as two and bank1 reads nine as three",
            read0 == Just two && read1 == Just three && read0 /= read1)]

edit :: Int -> Op -> Plan -> Plan
edit index instruction p = p {pCode = take index (pCode p) ++ [instruction] ++ drop (index + 1) (pCode p)}
mutationChecks :: [(String, Bool)]
mutationChecks = concatMap checks lanes
  where
    checks lane = case project (document lane) of
      Left _ -> [(show lane ++ " base must admit", False)]
      Right plan ->
        [(show lane ++ " v1 gate refuses sqrt", isLeft (validatePlan (gate planGate plan)))
        ,(show lane ++ " v1 raw gate refuses sqrt", isLeft (parseJson (encodePlan (gate planGate plan)) >>= decodePlan))
        ,(show lane ++ " unknown gate refuses sqrt", isLeft (parseJson (encodePlan (gate "native-plan-future" plan)) >>= decodePlan))
        ,(show lane ++ " v19 gate refuses sqrt", isLeft (validatePlan (gate planGateV19 plan)))
        ,(show lane ++ " v19 raw gate refuses sqrt", isLeft (parseJson (encodePlan (gate planGateV19 plan)) >>= decodePlan))
        ,(show lane ++ " reserved mutation refused", isLeft (validatePlan (plan {pReserved = []})))
        ,(show lane ++ " overlapping slots refused", isLeft (validatePlan (plan {pSlots = [SlotDecl 2 2 TyLong, SlotDecl 3 2 TyLong]})))
        ,(show lane ++ " uninitialized local refused", isLeft (validatePlan (change (\op -> if op == OLLoad 2 then OLLoad 8 else op) plan)))
        ,(show lane ++ " non-RETURN2 refused", isLeft (validatePlan (plan {pCode = take (length (pCode plan) - 2) (pCode plan) ++ [OLdcInt 0, OIReturn]})))
        ,(show lane ++ " wrong input bank semantic mutant", discriminates lane (edit 3 (OLdcInt 1) plan))]
        ++ [(show lane ++ " missing zeroextension breaks the i2l template", isLeft (validatePlan
          (plan {pCode = filter (\op -> op /= OLdcLong 4294967295 && op /= OLAnd) (pCode plan)}))) | lane == SqrtFloat]
    gate name plan = plan {pAdmission = (pAdmission plan) {aGate = name}}
    change transform plan = plan {pCode = map transform (pCode plan)}
    discriminates lane plan = validatePlan plan == Right ()
      && any (\word -> maybe True (not . agrees lane word) (physical plan word)) (originalPairs lane)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  let checks = positiveChecks ++ refusalChecks ++ modelChecks ++ mutationChecks
        ++ semanticChecks ++ bankChecks
  mapM_ (\(name, ok) -> putStrLn ((if ok then "PASS " else "FAIL ") ++ name)) checks
  if and (map snd checks)
    then putStrLn ("FP sqrt: " ++ show (length checks) ++ " controls passed")
    else exitFailure
